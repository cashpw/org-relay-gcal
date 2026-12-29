;;; org-relay-gcal.el --- Google Calendar v3 backend for org-relay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org-relay "0.1.0") (plz "0.9"))
;; Keywords: outlines, calendar, comm
;; URL: https://github.com/cashpw/org-relay-gcal
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Google Calendar API v3 backend plugin for `org-relay'.
;;
;; Construct a backend with `org-relay-gcal-create' and pass it as
;; `:backend' to `org-relay-source-create'.  Syncs one Google Calendar
;; per source over a rolling day window using `singleEvents=true'
;; expansion, supports two-way editing (or `:read-only t' pull-only
;; mode), reconciles vanished in-window occurrences via a disposable
;; `:seen' cursor, and accepts a caller-supplied bearer token string
;; or thunk so OAuth2 flows stay outside the plugin.
;;
;; This package uses only `org-relay''s public API and lazy-loads `plz'
;; inside the HTTP transport adapter.

;;; Code:

(require 'cl-lib)
(require 'parse-time)
(require 'subr-x)
(require 'url-util)
(require 'org-relay-backend)
(require 'org-relay-model)

(declare-function plz "plz" (method url &rest rest))
(declare-function plz-error-p "plz" (object))
(declare-function plz-error-response "plz" (cl-x))
(declare-function plz-error-message "plz" (cl-x))
(declare-function plz-error-curl-error "plz" (cl-x))
(declare-function plz-response-status "plz" (cl-x))
(declare-function plz-response-headers "plz" (cl-x))
(declare-function plz-response-body "plz" (cl-x))

;;; Section 1: Constants, variables, and backend struct

(defconst org-relay-gcal--api-base
  "https://www.googleapis.com/calendar/v3"
  "Base URL for Google Calendar API v3 endpoints.")

(defconst org-relay-gcal--max-results 250
  "Page size sent in `maxResults' queries to `events.list'.")

(defconst org-relay-gcal--max-pages 200
  "Safety cap on pagination iterations during `events.list'.")

(defconst org-relay-gcal--max-reconcile-gets 25
  "Maximum number of vanished in-window IDs reconciled per pull.")

(defvar org-relay-gcal--timezone nil
  "Timezone override for local window bounds and all-day epoch bounds.
When nil, Emacs's current local timezone is used.  Bind dynamically
in tests for deterministic behavior.")

(defconst org-relay-gcal--date-regexp
  (rx bos
      (group (= 4 digit)) "-" (group (= 2 digit)) "-" (group (= 2 digit))
      eos)
  "Regexp matching canonical all-day date strings.")

(defconst org-relay-gcal--rate-limit-reasons
  '("rateLimitExceeded"
    "userRateLimitExceeded"
    "dailyLimitExceeded"
    "quotaExceeded"
    "calendarUsageLimitsExceeded")
  "Google Calendar API error reasons classified as `:rate-limited' on HTTP 403.")

(defconst org-relay-gcal--read-only-roles
  '("reader" "freeBusyReader")
  "Google Calendar `accessRole' values indicating read-only calendar access.")

(cl-defstruct (org-relay-gcal
               (:constructor org-relay-gcal--make)
               (:copier nil))
  "Google Calendar API v3 backend struct for `org-relay'."
  token
  calendar-id
  days-back
  days-forward
  event-types
  read-only
  http-fn
  now-fn)

(cl-defun org-relay-gcal-create
    (&key token
          (calendar-id "primary")
          (days-back 7)
          (days-forward 30)
          (event-types '("default" "outOfOffice" "fromGmail"))
          (read-only nil)
          (http-fn #'org-relay-gcal--plz-request)
          (now-fn #'current-time))
  "Create a Google Calendar API v3 `org-relay-gcal' backend.
TOKEN is a non-empty OAuth2 bearer access token string or a
zero-argument function returning one.  CALENDAR-ID is a non-empty
Google Calendar ID string (default \"primary\").  DAYS-BACK and
DAYS-FORWARD are non-negative integers defining the rolling sync
window around now (defaults 7 and 30).  EVENT-TYPES is a list of
non-empty Google `eventType' strings to include on `events.list', or
nil for all types.  When READ-ONLY is non-nil, mark the backend
read-only.  HTTP-FN overrides the transport adapter for testing.
NOW-FN overrides `current-time'."
  (unless (or (functionp token)
              (and (stringp token) (not (string-blank-p token))))
    (error "Option `:token' must be a non-empty string or 0-arg function"))
  (unless (and (stringp calendar-id) (not (string-blank-p calendar-id)))
    (error "Option `:calendar-id' must be a non-empty string"))
  (unless (and (integerp days-back) (>= days-back 0))
    (error "Option `:days-back' must be a non-negative integer"))
  (unless (and (integerp days-forward) (>= days-forward 0))
    (error "Option `:days-forward' must be a non-negative integer"))
  (unless (and (proper-list-p event-types)
               (cl-every (lambda (et)
                           (and (stringp et) (not (string-blank-p et))))
                         event-types))
    (error "Option `:event-types' must be nil or a list of non-empty strings"))
  (unless (functionp http-fn)
    (error "Option `:http-fn' must be a function"))
  (unless (functionp now-fn)
    (error "Option `:now-fn' must be a function"))
  (org-relay-gcal--make
   :token token
   :calendar-id (string-trim calendar-id)
   :days-back days-back
   :days-forward days-forward
   :event-types (copy-sequence event-types)
   :read-only (not (null read-only))
   :http-fn http-fn
   :now-fn now-fn))

;;; Section 2: Date, timezone, and DST-safe calendar helpers

(defun org-relay-gcal--local-zone ()
  "Return normalized local timezone for window and all-day epoch bounds.
Uses `org-relay-gcal--timezone' when bound, or nil for Emacs's local
timezone.  Converts numeric offset strings into integer seconds east
of UTC."
  (let ((zone org-relay-gcal--timezone))
    (cond
     ((null zone) nil)
     ((or (eq zone t) (equal zone "UTC") (equal zone "Z") (equal zone "z")) t)
     ((and (stringp zone)
           (string-match
            (rx bos (group (in "+-"))
                (group (= 2 digit)) (opt ":") (group (= 2 digit)) eos)
            zone))
      (let ((sign (if (string= (match-string 1 zone) "-") -1 1))
            (hours (string-to-number (match-string 2 zone)))
            (mins (string-to-number (match-string 3 zone))))
        (* sign (+ (* hours 3600) (* mins 60)))))
     (t zone))))

(defun org-relay-gcal--parse-ymd (ymd)
  "Parse \"YYYY-MM-DD\" string YMD into `(YEAR MONTH DAY)', or nil."
  (when (and (stringp ymd) (string-match org-relay-gcal--date-regexp ymd))
    (let ((y (string-to-number (match-string 1 ymd)))
          (m (string-to-number (match-string 2 ymd)))
          (d (string-to-number (match-string 3 ymd))))
      (when (and (<= 1 m 12) (<= 1 d 31))
        (list y m d)))))

(defun org-relay-gcal--ymd-add (year month day delta-days)
  "Step YEAR MONTH DAY by DELTA-DAYS using DST-safe noon-UTC arithmetic.
Return `(YEAR MONTH DAY)'."
  ;; Noon UTC gives a 12-hour margin around midnight so stepping by exact
  ;; 86400-second POSIX days never slips across calendar date boundaries.
  (let* ((noon (encode-time (list 0 0 12 day month year nil -1 t)))
         (shifted (time-add noon (* delta-days 86400)))
         (dec (decode-time shifted t)))
    (list (nth 5 dec) (nth 4 dec) (nth 3 dec))))

(defun org-relay-gcal--date-add (ymd delta-days)
  "Add DELTA-DAYS to \"YYYY-MM-DD\" string YMD and return \"YYYY-MM-DD\"."
  (pcase-let ((`(,y ,m ,d) (org-relay-gcal--parse-ymd ymd)))
    (when y
      (pcase-let ((`(,ny ,nm ,nd)
                   (org-relay-gcal--ymd-add y m d delta-days)))
        (format "%04d-%02d-%02d" ny nm nd)))))

(defun org-relay-gcal--midnight-epoch (year month day zone)
  "Encode 00:00:00 for YEAR, MONTH, and DAY in ZONE as integer UTC epoch."
  (time-convert
   (encode-time (list 0 0 0 day month year nil -1 zone))
   'integer))

(defun org-relay-gcal--date-midnight-epoch (ymd zone)
  "Encode \"YYYY-MM-DD\" string YMD at 00:00:00 in ZONE as integer epoch."
  (pcase-let ((`(,y ,m ,d) (org-relay-gcal--parse-ymd ymd)))
    (when y
      (org-relay-gcal--midnight-epoch y m d zone))))

(defun org-relay-gcal--window-bounds (backend zone)
  "Compute half-open `(WINDOW-START . WINDOW-END)' epoch bounds for BACKEND.
Encodes local midnight in ZONE using DST-safe calendar arithmetic."
  (let* ((dec (decode-time (funcall (org-relay-gcal-now-fn backend)) zone))
         (y (nth 5 dec))
         (m (nth 4 dec))
         (d (nth 3 dec))
         (start-ymd (org-relay-gcal--ymd-add
                     y m d (- (org-relay-gcal-days-back backend))))
         (end-ymd (org-relay-gcal--ymd-add
                   y m d (1+ (org-relay-gcal-days-forward backend)))))
    (cons (org-relay-gcal--midnight-epoch
           (nth 0 start-ymd) (nth 1 start-ymd) (nth 2 start-ymd) zone)
          (org-relay-gcal--midnight-epoch
           (nth 0 end-ymd) (nth 1 end-ymd) (nth 2 end-ymd) zone))))

(defun org-relay-gcal--format-utc-rfc3339 (epoch)
  "Format integer UTC EPOCH seconds as an RFC3339 UTC timestamp string."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" (seconds-to-time epoch) t))

(defun org-relay-gcal--parse-datetime (str)
  "Parse Google Calendar RFC3339 `dateTime' STR to integer UTC epoch, or nil.
Guards on \"T\" presence and `ignore-errors' so bare dates never throw."
  (when (and (stringp str) (string-match-p "[Tt]" str))
    (when-let* ((ts (ignore-errors (parse-iso8601-time-string str))))
      (time-convert ts 'integer))))

;;; Section 3: Pure inbound and outbound JSON mappers

(defun org-relay-gcal--self-response-status (event)
  "Return `responseStatus' for the `self: true' attendee in EVENT, or nil."
  (let ((attendees (gethash "attendees" event)))
    (when (listp attendees)
      (cl-loop for att in attendees
               when (and (hash-table-p att)
                         (eq (gethash "self" att) t))
               return (gethash "responseStatus" att)))))

(defun org-relay-gcal--event-status (event)
  "Derive canonical `org-relay-item' status from Google Calendar EVENT."
  (let ((ev-status (gethash "status" event))
        (self-resp (org-relay-gcal--self-response-status event)))
    (cond
     ((equal ev-status "cancelled") :cancelled)
     ((equal self-resp "declined") :declined)
     ((or (equal self-resp "tentative")
          (equal ev-status "tentative"))
      :tentative)
     ((equal self-resp "needsAction") :needs-action)
     (t :open))))

(defun org-relay-gcal--normalize-location (loc)
  "Normalize Google Calendar LOC to a trimmed single-line string, or nil.
Collapses embedded line breaks into \", \" so property writes never
trip `:multiline-property'."
  (when (stringp loc)
    (let ((trimmed (string-trim loc)))
      (unless (string-empty-p trimmed)
        (replace-regexp-in-string "[ \t]*[\r\n]+[ \t]*" ", " trimmed)))))

(defun org-relay-gcal--extract-conference-url (event)
  "Return primary video conference URL from EVENT, or nil.
Prefers the first \"video\" entry in `conferenceData.entryPoints',
falling back to `hangoutLink'."
  (let* ((conf (gethash "conferenceData" event))
         (entries (and (hash-table-p conf) (gethash "entryPoints" conf)))
         (video-uri
          (when (listp entries)
            (cl-loop for ep in entries
                     when (and (hash-table-p ep)
                               (equal (gethash "entryPointType" ep) "video"))
                     for uri = (gethash "uri" ep)
                     when (and (stringp uri) (not (string-blank-p uri)))
                     return uri))))
    (or video-uri
        (let ((hangout (gethash "hangoutLink" event)))
          (when (and (stringp hangout) (not (string-blank-p hangout)))
            hangout)))))

(defun org-relay-gcal--read-only-fields (backend event access-role)
  "Compute `read-only-fields' (`:all' or nil) for EVENT on BACKEND.
ACCESS-ROLE is the top-level `accessRole' from `events.list', or nil."
  (let ((event-type (gethash "eventType" event))
        (organizer (gethash "organizer" event)))
    (when (or (org-relay-gcal-read-only backend)
              (member access-role org-relay-gcal--read-only-roles)
              (and (stringp event-type) (not (string= event-type "default")))
              (eq (gethash "locked" event) t)
              (and (hash-table-p organizer)
                   (not (eq (gethash "self" organizer) t))))
      :all)))

(defun org-relay-gcal--parse-event-times (event)
  "Parse Google Calendar EVENT `start' and `end' into `(START . END)'."
  (let* ((start-obj (gethash "start" event))
         (end-obj (gethash "end" event))
         (start-date (and (hash-table-p start-obj) (gethash "date" start-obj)))
         (start-dt (and (hash-table-p start-obj) (gethash "dateTime" start-obj)))
         (end-date (and (hash-table-p end-obj) (gethash "date" end-obj)))
         (end-dt (and (hash-table-p end-obj) (gethash "dateTime" end-obj)))
         (start
          (cond
           ((org-relay-gcal--parse-ymd start-date)
            (cons :date start-date))
           ((when-let* ((ep (org-relay-gcal--parse-datetime start-dt)))
              (cons :time ep)))))
         (end
          (cond
           ((org-relay-gcal--parse-ymd end-date)
            (let ((inclusive (org-relay-gcal--date-add end-date -1)))
              (unless (and (consp start) (eq (car start) :date)
                           (not (string< (cdr start) inclusive)))
                (cons :date inclusive))))
           ((when-let* ((ep (org-relay-gcal--parse-datetime end-dt)))
              (cons :time ep))))))
    (cons start end)))

(defun org-relay-gcal--event-bounds (event zone)
  "Return `(START-EPOCH . END-EPOCH)' half-open bounds for EVENT in ZONE.
All-day events encode raw `start.date' and exclusive `end.date' at
00:00:00 in ZONE.  Return nil when EVENT lacks a valid start."
  (let* ((start-obj (gethash "start" event))
         (end-obj (gethash "end" event))
         (start-date (and (hash-table-p start-obj) (gethash "date" start-obj)))
         (end-date (and (hash-table-p end-obj) (gethash "date" end-obj)))
         (start-dt (and (hash-table-p start-obj) (gethash "dateTime" start-obj)))
         (end-dt (and (hash-table-p end-obj) (gethash "dateTime" end-obj))))
    (cond
     ((org-relay-gcal--parse-ymd start-date)
      (let* ((s (org-relay-gcal--date-midnight-epoch start-date zone))
             (e-date (if (org-relay-gcal--parse-ymd end-date)
                         end-date
                       (org-relay-gcal--date-add start-date 1)))
             (e (org-relay-gcal--date-midnight-epoch e-date zone)))
        (when (and s e)
          (cons s e))))
     ((when-let* ((s (org-relay-gcal--parse-datetime start-dt)))
        (let ((e (or (org-relay-gcal--parse-datetime end-dt) s)))
          (cons s e)))))))

(defun org-relay-gcal--event->item (backend event access-role)
  "Convert parsed Google Calendar EVENT hash table into an `org-relay-item'.
BACKEND provides `calendar-id' and `read-only'.  ACCESS-ROLE is the
top-level `accessRole' string from `events.list', or nil."
  (pcase-let*
      ((id (gethash "id" event))
       (etag (gethash "etag" event))
       (summary (gethash "summary" event))
       (desc (gethash "description" event))
       (html-link (gethash "htmlLink" event))
       (location (org-relay-gcal--normalize-location (gethash "location" event)))
       (conf-url (org-relay-gcal--extract-conference-url event))
       (`(,start . ,end) (org-relay-gcal--parse-event-times event))
       (extras
        (delq nil
              (list (when location (cons 'location location))
                    (when (and (stringp html-link) (not (string-blank-p html-link)))
                      (cons 'html-link html-link))
                    (when conf-url (cons 'conference-url conf-url))))))
    (org-relay-item-create
     :remote-id (when (and (stringp id) (not (string-empty-p id))) id)
     :revision (when (and (stringp etag) (not (string-empty-p etag))) etag)
     :read-only-fields (org-relay-gcal--read-only-fields backend event access-role)
     :container-id (org-relay-gcal-calendar-id backend)
     :title (if (and (stringp summary) (not (string-blank-p summary)))
                summary
              "(No title)")
     :status (org-relay-gcal--event-status event)
     :start start
     :end end
     :body (when (and (stringp desc) (not (string-empty-p desc))) desc)
     :extras extras)))

(defun org-relay-gcal--validate-time-range (start end)
  "Validate canonical START and END before outbound writes.
Signals `org-relay-item-error' with `:missing-start' when START is
nil, or `:invalid-range' when types mix or END precedes START."
  (unless start
    (signal 'org-relay-item-error
            (list "Google Calendar event is missing required start timestamp"
                  :reason :missing-start)))
  (let ((start-ok (or (and (consp start) (eq (car start) :date)
                           (org-relay-gcal--parse-ymd (cdr start)))
                      (and (consp start) (eq (car start) :time)
                           (integerp (cdr start))))))
    (unless start-ok
      (signal 'org-relay-item-error
              (list (format "Invalid Google Calendar start timestamp: %S" start)
                    :reason :invalid-range
                    :start start))))
  (when end
    (let ((end-ok (or (and (consp end) (eq (car end) :date)
                           (org-relay-gcal--parse-ymd (cdr end)))
                      (and (consp end) (eq (car end) :time)
                           (integerp (cdr end))))))
      (unless (and end-ok (eq (car start) (car end)))
        (signal 'org-relay-item-error
                (list "Google Calendar start and end timestamps cannot mix date and time"
                      :reason :invalid-range
                      :start start
                      :end end)))
      (when (if (eq (car start) :date)
                (string< (cdr end) (cdr start))
              (< (cdr end) (cdr start)))
        (signal 'org-relay-item-error
                (list "Google Calendar event end timestamp precedes start timestamp"
                      :reason :invalid-range
                      :start start
                      :end end))))))

(defun org-relay-gcal--encode-time-pair (start end remote-item patch-p)
  "Encode validated START and END into `(START-HT . END-HT)' JSON hash tables.
When START is timed and END is nil, preserves REMOTE-ITEM's timed
duration (when REMOTE-ITEM is timed) or defaults to 3600 seconds.
When PATCH-P is non-nil, includes explicit `:null' keys to clear
opposite date/dateTime fields on `PATCH'."
  (org-relay-gcal--validate-time-range start end)
  (let ((start-ht (make-hash-table :test #'equal))
        (end-ht (make-hash-table :test #'equal)))
    (if (eq (car start) :date)
        (let* ((d1 (cdr start))
               (d2 (org-relay-gcal--date-add (or (and end (cdr end)) d1) 1)))
          (puthash "date" d1 start-ht)
          (puthash "date" d2 end-ht)
          (when patch-p
            (puthash "dateTime" :null start-ht)
            (puthash "timeZone" :null start-ht)
            (puthash "dateTime" :null end-ht)
            (puthash "timeZone" :null end-ht)))
      (let* ((s (cdr start))
             (e (cond
                 (end (cdr end))
                 ((and remote-item
                       (consp (org-relay-item-start remote-item))
                       (eq (car (org-relay-item-start remote-item)) :time)
                       (integerp (cdr (org-relay-item-start remote-item)))
                       (consp (org-relay-item-end remote-item))
                       (eq (car (org-relay-item-end remote-item)) :time)
                       (integerp (cdr (org-relay-item-end remote-item))))
                  (+ s (max 0 (- (cdr (org-relay-item-end remote-item))
                                 (cdr (org-relay-item-start remote-item))))))
                 (t (+ s 3600)))))
        (puthash "dateTime" (org-relay-gcal--format-utc-rfc3339 s) start-ht)
        (puthash "dateTime" (org-relay-gcal--format-utc-rfc3339 e) end-ht)
        (when patch-p
          (puthash "date" :null start-ht)
          (puthash "date" :null end-ht))))
    (cons start-ht end-ht)))

(defun org-relay-gcal--build-create-payload (item)
  "Build Google Calendar `POST' JSON payload hash table from ITEM."
  (pcase-let* ((`(,start-ht . ,end-ht)
                (org-relay-gcal--encode-time-pair
                 (org-relay-item-start item)
                 (org-relay-item-end item)
                 nil nil))
               (ht (make-hash-table :test #'equal))
               (body (org-relay-item-body item))
               (loc (org-relay-item-field item 'location)))
    (puthash "summary" (or (org-relay-item-title item) "") ht)
    (puthash "start" start-ht ht)
    (puthash "end" end-ht ht)
    (when body
      (puthash "description" body ht))
    (when loc
      (puthash "location" loc ht))
    ht))

(defun org-relay-gcal--build-patch-payload (item remote-item changed-fields)
  "Build Google Calendar `PATCH' JSON payload from ITEM for CHANGED-FIELDS.
REMOTE-ITEM supplies prior timed duration when `end' becomes nil."
  (let ((ht (make-hash-table :test #'equal)))
    (when (memq 'title changed-fields)
      (puthash "summary" (or (org-relay-item-title item) "") ht))
    (when (memq 'body changed-fields)
      (puthash "description" (or (org-relay-item-body item) "") ht))
    (when (memq 'location changed-fields)
      (puthash "location" (or (org-relay-item-field item 'location) "") ht))
    (when (or (memq 'start changed-fields) (memq 'end changed-fields))
      (pcase-let ((`(,start-ht . ,end-ht)
                   (org-relay-gcal--encode-time-pair
                    (org-relay-item-start item)
                    (org-relay-item-end item)
                    remote-item t)))
        (puthash "start" start-ht ht)
        (puthash "end" end-ht ht)))
    ht))

;;; Section 4: HTTP transport, token resolution, and error classification

(defun org-relay-gcal--plz-request (method url headers body)
  "Execute synchronous HTTP METHOD to URL via lazy-loaded `plz'.
HEADERS is an alist of request headers.  BODY is nil or a string
encoded to UTF-8 bytes and sent with `:body-type' set to `binary'.
Return `(:status INT :headers ALIST :body STRING)' or signal
`org-relay-source-error' on curl transport failure."
  (unless (or (fboundp 'plz) (require 'plz nil t))
    (signal 'org-relay-source-error
            (list "Package `plz' is required for `org-relay-gcal' HTTP calls"
                  :reason :missing-dependency)))
  (let ((args (list :headers headers :as 'response :then 'sync)))
    (when body
      (let ((bytes (if (multibyte-string-p body)
                       (encode-coding-string body 'utf-8)
                     body)))
        (setq args (append args (list :body bytes :body-type 'binary)))))
    (let ((resp
           (condition-case err
               (apply #'plz method url args)
             (plz-error
              (let ((err-obj (cl-find-if #'plz-error-p (cdr err))))
                (or (and err-obj (plz-error-response err-obj))
                    (let* ((curl-err (and err-obj (plz-error-curl-error err-obj)))
                           (msg (or (and curl-err
                                         (format "curl error %s: %s"
                                                 (car curl-err) (cdr curl-err)))
                                    (and err-obj (plz-error-message err-obj))
                                    "HTTP transport failure")))
                      (signal 'org-relay-source-error
                              (list (format "Google Calendar HTTP transport error (%s %s): %s"
                                            (upcase (symbol-name method)) url msg)
                                    :reason :transport
                                    :method method
                                    :url url
                                    :curl-error curl-err)))))))))
      (list :status (plz-response-status resp)
            :headers (plz-response-headers resp)
            :body (plz-response-body resp)))))

(defun org-relay-gcal--resolve-token (backend)
  "Evaluate and validate bearer access token for BACKEND.
Trims surrounding whitespace and rejects empty tokens or embedded CR/LF
characters with `org-relay-source-error' (`:reason :invalid-token')
without ever echoing token content."
  (let* ((raw (org-relay-gcal-token backend))
         (tok (if (functionp raw) (funcall raw) raw)))
    (unless (and (stringp tok) (not (string-blank-p tok)))
      (signal 'org-relay-source-error
              (list "Google Calendar API token is missing or empty"
                    :reason :invalid-token)))
    (let ((trimmed (string-trim tok)))
      (when (string-match-p "[\r\n]" trimmed)
        (signal 'org-relay-source-error
                (list "Google Calendar API token contains invalid newline characters"
                      :reason :invalid-token)))
      trimmed)))

(defun org-relay-gcal--encode-query (params)
  "Encode query PARAMS alist `((KEY . VALUE) ...)' via `url-hexify-string'."
  (mapconcat (lambda (pair)
               (concat (url-hexify-string (car pair))
                       "="
                       (url-hexify-string (cdr pair))))
             params
             "&"))

(defun org-relay-gcal--parse-json (body)
  "Parse JSON string BODY into hash tables and lists, or return nil if blank."
  (when (and (stringp body) (not (string-blank-p body)))
    (condition-case err
        (json-parse-string body
                           :object-type 'hash-table
                           :array-type 'list
                           :null-object nil
                           :false-object :false)
      (error
       (signal 'org-relay-source-error
               (list (format "Invalid JSON response from Google Calendar: %s"
                             (error-message-string err))
                     :reason :invalid-json))))))

(defun org-relay-gcal--parse-error-body (body)
  "Extract `(MESSAGE . REASON)' from Google Calendar HTTP error BODY.
MESSAGE is a concise non-empty string; REASON is `error.errors[0].reason'
when present, else nil."
  (let* ((parsed (ignore-errors (org-relay-gcal--parse-json body)))
         (err-obj (and (hash-table-p parsed) (gethash "error" parsed)))
         (msg (cond
               ((and (hash-table-p err-obj)
                     (stringp (gethash "message" err-obj))
                     (not (string-blank-p (gethash "message" err-obj))))
                (string-trim (gethash "message" err-obj)))
               ((and (stringp err-obj) (not (string-blank-p err-obj)))
                (string-trim err-obj))
               ((and (stringp body) (not (string-blank-p body)))
                (let ((trimmed (string-trim body)))
                  (substring trimmed 0 (min (length trimmed) 200))))
               (t "No error details")))
         (errors-list (and (hash-table-p err-obj) (gethash "errors" err-obj)))
         (first-err (and (listp errors-list) (car errors-list)))
         (raw-reason (and (hash-table-p first-err) (gethash "reason" first-err)))
         (reason (when (and (stringp raw-reason)
                            (not (string-blank-p raw-reason)))
                   raw-reason)))
    (cons msg reason)))

(defun org-relay-gcal--signal-http-error (op method path status body)
  "Classify and signal HTTP STATUS error for OP on METHOD PATH with BODY."
  (pcase-let* ((`(,err-msg . ,api-reason)
                (org-relay-gcal--parse-error-body body))
               (`(,err-type . ,reason)
                (cond
                 ((eql status 401)
                  (cons 'org-relay-source-error :auth))
                 ((or (eql status 429)
                      (and (eql status 403)
                           (member api-reason org-relay-gcal--rate-limit-reasons)))
                  (cons 'org-relay-source-error :rate-limited))
                 ((eql status 403)
                  (cons (if (memq op '(create update delete))
                            'org-relay-item-error
                          'org-relay-source-error)
                        :forbidden))
                 ((memq status '(400 422))
                  (cons 'org-relay-item-error :validation))
                 ((and (integerp status) (<= 500 status 599))
                  (cons 'org-relay-source-error :server-error))
                 (t
                  (cons 'org-relay-source-error :http-error)))))
    (signal err-type
            (list (format "Google Calendar HTTP error %S on %s %s: %s"
                          status (upcase (symbol-name method)) path err-msg)
                  :reason reason
                  :status status
                  :api-reason api-reason
                  :method method
                  :path path))))

(cl-defun org-relay-gcal--request
    (backend op method path &key query headers payload allow-statuses)
  "Send an authenticated Google Calendar API v3 request on BACKEND.
OP is one of `pull', `get', `create', `update', or `delete' for error
classification.  METHOD is an HTTP verb symbol; PATH starts with
\"/\".  QUERY is an alist of `(KEY . VALUE)' strings percent-encoded
via `url-hexify-string'.  HEADERS are extra request headers.  PAYLOAD
is an Elisp JSON object serialized with `json-serialize'.
ALLOW-STATUSES lists non-2xx HTTP status codes returned directly."
  (let* ((base (concat org-relay-gcal--api-base path))
         (qs (when query (org-relay-gcal--encode-query query)))
         (url (if (and qs (not (string-empty-p qs)))
                  (concat base "?" qs)
                base))
         (token (org-relay-gcal--resolve-token backend))
         (body (when payload (json-serialize payload)))
         (req-headers
          (append (list (cons "Authorization" (concat "Bearer " token))
                        (cons "Accept" "application/json"))
                  (when body
                    (list (cons "Content-Type"
                                "application/json; charset=utf-8")))
                  headers))
         (resp (funcall (org-relay-gcal-http-fn backend)
                        method url req-headers body))
         (status (plist-get resp :status))
         (resp-headers (plist-get resp :headers))
         (resp-body (plist-get resp :body)))
    (cond
     ((and (integerp status) (memq status allow-statuses))
      (list :status status :headers resp-headers :body resp-body :data nil))
     ((and (integerp status) (<= 200 status 299))
      (list :status status
            :headers resp-headers
            :body resp-body
            :data (unless (= status 204)
                    (org-relay-gcal--parse-json resp-body))))
     (t
      (org-relay-gcal--signal-http-error op method path status resp-body)))))

;;; Section 5: Path helpers, raw event fetch, and cursor validation

(defun org-relay-gcal--events-path (backend &optional remote-id)
  "Build URL-encoded events collection or single-event path for BACKEND.
When REMOTE-ID is non-nil, validate it and append its encoded segment."
  (let ((cal (url-hexify-string (org-relay-gcal-calendar-id backend))))
    (if (null remote-id)
        (format "/calendars/%s/events" cal)
      (unless (and (stringp remote-id) (not (string-empty-p remote-id)))
        (signal 'org-relay-item-error
                (list (format "Invalid Google Calendar event ID: %S" remote-id)
                      :reason :invalid-id
                      :value remote-id)))
      (format "/calendars/%s/events/%s" cal (url-hexify-string remote-id)))))

(defun org-relay-gcal--ensure-writable (backend)
  "Signal `org-relay-source-error' if BACKEND is configured `:read-only'."
  (when (org-relay-gcal-read-only backend)
    (signal 'org-relay-source-error
            (list "Google Calendar backend is read-only"
                  :reason :unsupported))))

(defun org-relay-gcal--fetch-raw-event (backend remote-id op)
  "Fetch raw JSON hash table for REMOTE-ID on BACKEND for operation OP.
Return `:not-found' on HTTP 404, 410, or HTTP 200 with
`status == \"cancelled\"'."
  (let* ((resp (org-relay-gcal--request
                backend op 'get
                (org-relay-gcal--events-path backend remote-id)
                :allow-statuses '(404 410)))
         (status (plist-get resp :status))
         (data (plist-get resp :data)))
    (cond
     ((memq status '(404 410)) :not-found)
     ((not (hash-table-p data))
      (signal 'org-relay-source-error
              (list "Unexpected non-object JSON response from Google Calendar"
                    :reason :invalid-json)))
     ((equal (gethash "status" data) "cancelled") :not-found)
     (t data))))

(defun org-relay-gcal--valid-cursor-p (cursor backend)
  "Return non-nil when CURSOR is a valid plist matching BACKEND's window config."
  (and (listp cursor)
       (proper-list-p cursor)
       (zerop (% (length cursor) 2))
       (plist-member cursor :calendar-id)
       (plist-member cursor :event-types)
       (plist-member cursor :seen)
       (equal (plist-get cursor :calendar-id)
              (org-relay-gcal-calendar-id backend))
       (equal (plist-get cursor :event-types)
              (org-relay-gcal-event-types backend))
       (listp (plist-get cursor :seen))))

(defun org-relay-gcal--list-window-events (backend w-start w-end)
  "Paginate `events.list' on BACKEND over `[W-START, W-END)'.
Return `(ID-ORDER . EVENTS-BY-ID)' where EVENTS-BY-ID maps each unique
event ID to `(EVENT-HASH-TABLE . ACCESS-ROLE)' with last-seen winning."
  (let ((path (org-relay-gcal--events-path backend))
        (base-query
         (append
          (list (cons "singleEvents" "true")
                (cons "showDeleted" "true")
                (cons "timeMin" (org-relay-gcal--format-utc-rfc3339 w-start))
                (cons "timeMax" (org-relay-gcal--format-utc-rfc3339 w-end))
                (cons "maxResults" (number-to-string org-relay-gcal--max-results)))
          (mapcar (lambda (et) (cons "eventTypes" et))
                  (org-relay-gcal-event-types backend))))
        (events-by-id (make-hash-table :test #'equal))
        (id-order nil)
        (page-token nil)
        (page-count 0)
        (done nil))
    (while (not done)
      (setq page-count (1+ page-count))
      (when (> page-count org-relay-gcal--max-pages)
        (signal 'org-relay-source-error
                (list (format "Google Calendar pagination exceeded %d pages"
                              org-relay-gcal--max-pages)
                      :reason :pagination-limit
                      :path path)))
      (let* ((query (if page-token
                        (append base-query (list (cons "pageToken" page-token)))
                      base-query))
             (resp (org-relay-gcal--request backend 'pull 'get path :query query))
             (data (plist-get resp :data)))
        (unless (hash-table-p data)
          (signal 'org-relay-source-error
                  (list "Unexpected non-object JSON response from Google Calendar list"
                        :reason :invalid-json)))
        (let ((access-role (gethash "accessRole" data))
              (raw-items (gethash "items" data))
              (next-tok (gethash "nextPageToken" data)))
          (dolist (ev raw-items)
            (when (hash-table-p ev)
              (let ((id (gethash "id" ev)))
                (when (and (stringp id) (not (string-empty-p id)))
                  (unless (gethash id events-by-id)
                    (push id id-order))
                  (puthash id (cons ev access-role) events-by-id)))))
          (if (and (stringp next-tok) (not (string-empty-p next-tok)))
              (setq page-token next-tok)
            (setq done t)))))
    (cons (nreverse id-order) events-by-id)))

;;; Section 6: `org-relay-backend' protocol methods

(cl-defmethod org-relay-backend-read-only-p ((backend org-relay-gcal))
  "Return non-nil when BACKEND is configured `:read-only'."
  (not (null (org-relay-gcal-read-only backend))))

(cl-defmethod org-relay-backend-owned-fields ((_backend org-relay-gcal))
  "Return default owned fields for Google Calendar events."
  '(title start end body))

(cl-defmethod org-relay-backend-supported-statuses ((_backend org-relay-gcal))
  "Return nil because Google Calendar events map to non-TODO Org headings."
  nil)

(cl-defmethod org-relay-backend-pull ((backend org-relay-gcal) cursor)
  "Pull Google Calendar events for BACKEND in its rolling window.
Uses CURSOR's `:seen' tuples to reconcile up to 25 vanished in-window
events via `org-relay-backend-get', preserving any overflow tuples for
subsequent syncs."
  (pcase-let*
      ((zone (org-relay-gcal--local-zone))
       (`(,w-start . ,w-end) (org-relay-gcal--window-bounds backend zone))
       (`(,id-order . ,events-by-id)
        (org-relay-gcal--list-window-events backend w-start w-end))
       (active-items nil)
       (deleted-ids nil)
       (next-seen nil)
       (active-set (make-hash-table :test #'equal))
       (deleted-set (make-hash-table :test #'equal)))
    (dolist (id id-order)
      (pcase-let ((`(,ev . ,access-role) (gethash id events-by-id)))
        (if (equal (gethash "status" ev) "cancelled")
            (progn
              (puthash id t deleted-set)
              (push id deleted-ids))
          (puthash id t active-set)
          (push (org-relay-gcal--event->item backend ev access-role)
                active-items)
          (when-let* ((bounds (org-relay-gcal--event-bounds ev zone)))
            (push (list id (car bounds) (cdr bounds)) next-seen)))))
    (setq active-items (nreverse active-items)
          deleted-ids (nreverse deleted-ids)
          next-seen (nreverse next-seen))
    (let ((extra-items nil)
          (extra-deleted nil)
          (overflow-seen nil))
      (when (org-relay-gcal--valid-cursor-p cursor backend)
        (let ((checked (make-hash-table :test #'equal))
              (reconciled 0))
          (dolist (entry (plist-get cursor :seen))
            (pcase entry
              (`(,(and (pred stringp) id)
                 ,(and (pred integerp) s)
                 ,(and (pred integerp) e))
               (when (and (not (gethash id active-set))
                          (not (gethash id deleted-set))
                          (not (gethash id checked))
                          (> e w-start)
                          (< s w-end))
                 (puthash id t checked)
                 (if (< reconciled org-relay-gcal--max-reconcile-gets)
                     (progn
                       (setq reconciled (1+ reconciled))
                       (condition-case nil
                           (let ((got (org-relay-backend-get backend id)))
                             (cond
                              ((eq got :not-found)
                               (push id extra-deleted))
                              ((org-relay-item-p got)
                               (push got extra-items))))
                         (org-relay-item-error nil)))
                   (push (list id s e) overflow-seen))))))))
      (list :kind :delta
            :items (append active-items (nreverse extra-items))
            :deleted-ids (append deleted-ids (nreverse extra-deleted))
            :next-cursor
            (list :calendar-id (org-relay-gcal-calendar-id backend)
                  :event-types (copy-sequence (org-relay-gcal-event-types backend))
                  :seen (append next-seen (nreverse overflow-seen)))))))

(cl-defmethod org-relay-backend-get ((backend org-relay-gcal) remote-id)
  "Fetch one event REMOTE-ID from Google Calendar BACKEND."
  (let ((raw (org-relay-gcal--fetch-raw-event backend remote-id 'get)))
    (if (eq raw :not-found)
        :not-found
      (org-relay-gcal--event->item backend raw nil))))

(cl-defmethod org-relay-backend-create ((backend org-relay-gcal) item)
  "Create standalone Google Calendar event ITEM on BACKEND."
  (org-relay-gcal--ensure-writable backend)
  (let* ((payload (org-relay-gcal--build-create-payload item))
         (resp (org-relay-gcal--request
                backend 'create 'post
                (org-relay-gcal--events-path backend)
                :query '(("sendUpdates" . "none"))
                :payload payload))
         (data (plist-get resp :data)))
    (unless (hash-table-p data)
      (signal 'org-relay-source-error
              (list "Unexpected non-object JSON response from Google Calendar create"
                    :reason :invalid-json)))
    (org-relay-gcal--event->item backend data nil)))

(cl-defmethod org-relay-backend-update
    ((backend org-relay-gcal) item remote-item changed-fields)
  "Push CHANGED-FIELDS from ITEM onto REMOTE-ITEM in Google Calendar BACKEND."
  (org-relay-gcal--ensure-writable backend)
  (let ((payload (org-relay-gcal--build-patch-payload
                  item remote-item changed-fields)))
    (if (= (hash-table-count payload) 0)
        remote-item
      (let* ((remote-id (org-relay-item-remote-id remote-item))
             (rev (org-relay-item-revision remote-item))
             (headers (when (and (stringp rev) (not (string-empty-p rev)))
                        (list (cons "If-Match" rev))))
             (resp (org-relay-gcal--request
                    backend 'update 'patch
                    (org-relay-gcal--events-path backend remote-id)
                    :query '(("sendUpdates" . "none"))
                    :headers headers
                    :payload payload
                    :allow-statuses '(404 410 412)))
             (status (plist-get resp :status))
             (data (plist-get resp :data)))
        (cond
         ((= status 412) :conflict)
         ((memq status '(404 410)) :not-found)
         ((not (hash-table-p data))
          (signal 'org-relay-source-error
                  (list "Unexpected non-object JSON response from Google Calendar update"
                        :reason :invalid-json)))
         ((equal (gethash "status" data) "cancelled") :not-found)
         (t (org-relay-gcal--event->item backend data nil)))))))

(cl-defmethod org-relay-backend-delete
    ((backend org-relay-gcal) remote-id &optional revision)
  "Delete standalone event or cancel recurring instance REMOTE-ID on BACKEND.
When REVISION is non-empty, sends `If-Match' and signals
`org-relay-item-error' (`:reason :conflict') on HTTP 412.  Treats
already-deleted or cancelled events as `:ok'."
  (org-relay-gcal--ensure-writable backend)
  (let ((raw (org-relay-gcal--fetch-raw-event backend remote-id 'delete)))
    (if (eq raw :not-found)
        :ok
      (let* ((rec-id (gethash "recurringEventId" raw))
             (recurring-p (and (stringp rec-id) (not (string-empty-p rec-id))))
             (headers (when (and (stringp revision)
                                 (not (string-empty-p revision)))
                        (list (cons "If-Match" revision))))
             (path (org-relay-gcal--events-path backend remote-id))
             (resp
              (if recurring-p
                  (let ((payload (make-hash-table :test #'equal)))
                    (puthash "status" "cancelled" payload)
                    (org-relay-gcal--request
                     backend 'delete 'patch path
                     :query '(("sendUpdates" . "none"))
                     :headers headers
                     :payload payload
                     :allow-statuses '(404 410 412)))
                (org-relay-gcal--request
                 backend 'delete 'delete path
                 :query '(("sendUpdates" . "none"))
                 :headers headers
                 :allow-statuses '(404 410 412)))))
        (when (= (plist-get resp :status) 412)
          (signal 'org-relay-item-error
                  (list (format "Google Calendar revision conflict deleting event `%s'"
                                remote-id)
                        :reason :conflict
                        :status 412
                        :remote-id remote-id)))
        :ok))))

(provide 'org-relay-gcal)

;;; org-relay-gcal.el ends here
