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

(defconst org-relay-gcal--connect-timeout 5
  "TCP/TLS connection timeout in seconds for `plz' requests.")

(defconst org-relay-gcal--http-timeout 30
  "Total HTTP request timeout in seconds for `plz' requests.")

(defvar org-relay-gcal--run-tokens
  (make-hash-table :test #'eq :weakness 'key)
  "Weak-key table mapping active `org-relay-gcal' backends to run tokens.
Entries are populated between `org-relay-backend-begin-run' and
`org-relay-backend-end-run' so secrets never appear in struct slots.")

(defvar org-relay-gcal--timezone nil
  "Timezone override for local window bounds and all-day epoch bounds.
When nil, Emacs's current local timezone is used.  Bind dynamically
in tests for deterministic behavior.")

(defconst org-relay-gcal--rate-limit-reasons
  '("rateLimitExceeded"
    "userRateLimitExceeded"
    "dailyLimitExceeded"
    "quotaExceeded"
    "calendarUsageLimitsExceeded")
  "Google Calendar API error reasons classified as `:rate-limited' on HTTP 403.")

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
  async-http-fn
  now-fn)

(cl-defun org-relay-gcal-create
    (&key token
          (calendar-id "primary")
          (days-back 7)
          (days-forward 30)
          (event-types '("default" "outOfOffice" "fromGmail"))
          (read-only nil)
          (http-fn #'org-relay-gcal--plz-request)
          (async-http-fn nil)
          (now-fn #'current-time))
  "Create a Google Calendar API v3 `org-relay-gcal' backend.
TOKEN is a non-empty OAuth2 bearer access token string or a
zero-argument function returning one.  CALENDAR-ID is a non-empty
Google Calendar ID string (default \"primary\").  DAYS-BACK and
DAYS-FORWARD are non-negative integers defining the rolling sync
window around now (defaults 7 and 30).  EVENT-TYPES is a list of
non-empty Google `eventType' strings to include on `events.list', or
nil for all types.  When READ-ONLY is non-nil, mark the backend
read-only.  HTTP-FN overrides the synchronous transport adapter for
testing.  ASYNC-HTTP-FN optionally overrides the asynchronous
transport adapter for testing.  NOW-FN overrides `current-time'."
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
  (unless (or (null async-http-fn) (functionp async-http-fn))
    (error "Option `:async-http-fn' must be nil or a function"))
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
   :async-http-fn async-http-fn
   :now-fn now-fn))

;;; Section 2: Date, timezone, and DST-safe calendar helpers

(defun org-relay-gcal--parse-ymd (ymd)
  "Parse \"YYYY-MM-DD\" string YMD into `(YEAR MONTH DAY)', or nil."
  (when (and (stringp ymd)
             (string-match
              (rx bos (group (= 4 digit)) "-" (group (= 2 digit))
                  "-" (group (= 2 digit)) eos)
              ymd))
    (let ((y (string-to-number (match-string 1 ymd)))
          (m (string-to-number (match-string 2 ymd)))
          (d (string-to-number (match-string 3 ymd))))
      (when (and (<= 1 m 12) (<= 1 d 31))
        (list y m d)))))

(defun org-relay-gcal--ymd-add (ymd delta-days)
  "Step `(YEAR MONTH DAY)' list YMD by DELTA-DAYS via noon-UTC arithmetic.
Return `(YEAR MONTH DAY)'."
  ;; Noon UTC gives a 12-hour margin around midnight so stepping by exact
  ;; 86400-second POSIX days never slips across calendar date boundaries.
  (pcase-let* ((`(,y ,m ,d) ymd)
               (noon (encode-time (list 0 0 12 d m y nil -1 t)))
               (dec (decode-time (time-add noon (* delta-days 86400)) t)))
    (list (nth 5 dec) (nth 4 dec) (nth 3 dec))))

(defun org-relay-gcal--date-add (ymd delta-days)
  "Add DELTA-DAYS to \"YYYY-MM-DD\" string YMD and return \"YYYY-MM-DD\"."
  (when-let* ((parsed (org-relay-gcal--parse-ymd ymd)))
    (apply #'format "%04d-%02d-%02d"
           (org-relay-gcal--ymd-add parsed delta-days))))

(defun org-relay-gcal--midnight-epoch (ymd zone)
  "Encode 00:00:00 for `(YEAR MONTH DAY)' YMD in ZONE as integer UTC epoch."
  (pcase-let ((`(,y ,m ,d) ymd))
    (time-convert (encode-time (list 0 0 0 d m y nil -1 zone)) 'integer)))

(defun org-relay-gcal--window-bounds (backend zone)
  "Compute half-open `(WINDOW-START . WINDOW-END)' epoch bounds for BACKEND.
Encodes local midnight in ZONE using DST-safe calendar arithmetic."
  (let* ((dec (decode-time (funcall (org-relay-gcal-now-fn backend)) zone))
         (today (list (nth 5 dec) (nth 4 dec) (nth 3 dec))))
    (cons (org-relay-gcal--midnight-epoch
           (org-relay-gcal--ymd-add today (- (org-relay-gcal-days-back backend)))
           zone)
          (org-relay-gcal--midnight-epoch
           (org-relay-gcal--ymd-add today (1+ (org-relay-gcal-days-forward backend)))
           zone))))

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

(defun org-relay-gcal--event-status (event)
  "Derive canonical `org-relay-item' status from Google Calendar EVENT."
  (let* ((ev-status (gethash "status" event))
         (attendees (gethash "attendees" event))
         (self-resp
          (when (listp attendees)
            (cl-loop for att in attendees
                     when (and (hash-table-p att)
                               (eq (gethash "self" att) t))
                     return (gethash "responseStatus" att)))))
    (cond
     ((equal ev-status "cancelled") :cancelled)
     ((equal self-resp "declined") :declined)
     ((or (equal self-resp "tentative")
          (equal ev-status "tentative"))
      :tentative)
     ((equal self-resp "needsAction") :needs-action)
     (t :open))))

(defun org-relay-gcal--extract-conference-url (event)
  "Return primary video conference URL from EVENT, or nil.
Prefers the first \"video\" entry in `conferenceData.entryPoints',
falling back to `hangoutLink'."
  (let* ((conf (gethash "conferenceData" event))
         (entries (and (hash-table-p conf) (gethash "entryPoints" conf))))
    (or (when (listp entries)
          (cl-loop for ep in entries
                   when (and (hash-table-p ep)
                             (equal (gethash "entryPointType" ep) "video"))
                   for uri = (gethash "uri" ep)
                   when (and (stringp uri) (not (string-blank-p uri)))
                   return uri))
        (let ((hangout (gethash "hangoutLink" event)))
          (when (and (stringp hangout) (not (string-blank-p hangout)))
            hangout)))))

(defun org-relay-gcal--read-only-fields (backend event access-role)
  "Compute `read-only-fields' (`:all' or nil) for EVENT on BACKEND.
ACCESS-ROLE is the top-level `accessRole' from `events.list', or nil."
  (let ((event-type (gethash "eventType" event))
        (organizer (gethash "organizer" event)))
    (when (or (org-relay-gcal-read-only backend)
              (member access-role '("reader" "freeBusyReader"))
              (and (stringp event-type) (not (string= event-type "default")))
              (eq (gethash "locked" event) t)
              (and (hash-table-p organizer)
                   (not (eq (gethash "self" organizer) t))))
      :all)))

(defun org-relay-gcal--parse-event-times (event)
  "Parse Google Calendar EVENT `start' and `end' into `(START . END)'."
  (let* ((start-obj (gethash "start" event))
         (end-obj (gethash "end" event))
         (start
          (when (hash-table-p start-obj)
            (let ((d (gethash "date" start-obj)))
              (if (org-relay-gcal--parse-ymd d)
                  (cons :date d)
                (when-let* ((ep (org-relay-gcal--parse-datetime
                                 (gethash "dateTime" start-obj))))
                  (cons :time ep))))))
         (end
          (when (hash-table-p end-obj)
            (let ((d (gethash "date" end-obj)))
              (if (org-relay-gcal--parse-ymd d)
                  (let ((inclusive (org-relay-gcal--date-add d -1)))
                    (unless (and (consp start) (eq (car start) :date)
                                 (not (string< (cdr start) inclusive)))
                      (cons :date inclusive)))
                (when-let* ((ep (org-relay-gcal--parse-datetime
                                 (gethash "dateTime" end-obj))))
                  (cons :time ep)))))))
    (cons start end)))

(defun org-relay-gcal--event-bounds (event zone)
  "Return `(START-EPOCH . END-EPOCH)' half-open bounds for EVENT in ZONE.
All-day events encode raw `start.date' and exclusive `end.date' at
00:00:00 in ZONE.  Return nil when EVENT lacks a valid start."
  (let ((start-obj (gethash "start" event))
        (end-obj (gethash "end" event)))
    (when (hash-table-p start-obj)
      (if-let* ((s-ymd (org-relay-gcal--parse-ymd (gethash "date" start-obj))))
          (let ((e-ymd (or (and (hash-table-p end-obj)
                                (org-relay-gcal--parse-ymd
                                 (gethash "date" end-obj)))
                           (org-relay-gcal--ymd-add s-ymd 1))))
            (cons (org-relay-gcal--midnight-epoch s-ymd zone)
                  (org-relay-gcal--midnight-epoch e-ymd zone)))
        (when-let* ((s (org-relay-gcal--parse-datetime
                        (gethash "dateTime" start-obj))))
          (cons s (or (and (hash-table-p end-obj)
                           (org-relay-gcal--parse-datetime
                            (gethash "dateTime" end-obj)))
                      s)))))))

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
       ;; Collapse line breaks so `:map (:properties ...)' never trips
       ;; `:multiline-property'.
       (raw-loc (gethash "location" event))
       (location (when (stringp raw-loc)
                   (let ((trimmed (string-trim raw-loc)))
                     (unless (string-empty-p trimmed)
                       (replace-regexp-in-string
                        "[ \t]*[\r\n]+[ \t]*" ", " trimmed)))))
       (conf-url (org-relay-gcal--extract-conference-url event))
       (attendees (gethash "attendees" event))
       (attendee-count
        (if (or (proper-list-p attendees) (vectorp attendees))
            (cl-count-if (lambda (att)
                           (and (hash-table-p att)
                                (not (eq (gethash "resource" att) t))))
                         attendees)
          0))
       (`(,start . ,end) (org-relay-gcal--parse-event-times event))
       (extras
        (delq nil
              (list (when location (cons 'location location))
                    (when (and (stringp html-link) (not (string-blank-p html-link)))
                      (cons 'html-link html-link))
                    (when conf-url (cons 'conference-url conf-url))
                    (cons 'attendee-count attendee-count)))))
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

(defun org-relay-gcal--encode-time-pair (start end remote-item patch-p)
  "Validate and encode START and END into `(START-OBJ . END-OBJ)' JSON alists.
Signals `org-relay-item-error' with `:missing-start' or `:invalid-range'
on invalid bounds.  When START is timed and END is nil, preserves
REMOTE-ITEM's timed duration or defaults to 3600 seconds.  When PATCH-P
is non-nil, includes explicit `:null' keys for the opposite time kind."
  (unless start
    (signal 'org-relay-item-error
            (list "Google Calendar event is missing required start timestamp"
                  :reason :missing-start)))
  (pcase start
    (`(:date . ,(and (pred org-relay-gcal--parse-ymd) d1))
     (let ((d2 (pcase end
                 ('nil d1)
                 (`(:date . ,(and (pred org-relay-gcal--parse-ymd) d)) d)
                 (_ (signal 'org-relay-item-error
                            (list "Google Calendar start and end timestamps cannot mix date and time"
                                  :reason :invalid-range
                                  :start start
                                  :end end))))))
       (when (string< d2 d1)
         (signal 'org-relay-item-error
                 (list "Google Calendar event end timestamp precedes start timestamp"
                       :reason :invalid-range
                       :start start
                       :end end)))
       (let ((nulls (when patch-p '((dateTime . :null) (timeZone . :null)))))
         (cons `((date . ,d1) ,@nulls)
               `((date . ,(org-relay-gcal--date-add d2 1)) ,@nulls)))))
    (`(:time . ,(and (pred integerp) s))
     (let ((e (pcase end
                ('nil (pcase (and remote-item
                                  (cons (org-relay-item-start remote-item)
                                        (org-relay-item-end remote-item)))
                        (`((:time . ,(and (pred integerp) rs))
                           . (:time . ,(and (pred integerp) re)))
                         (+ s (max 0 (- re rs))))
                        (_ (+ s 3600))))
                (`(:time . ,(and (pred integerp) e-in)) e-in)
                (_ (signal 'org-relay-item-error
                           (list "Google Calendar start and end timestamps cannot mix date and time"
                                 :reason :invalid-range
                                 :start start
                                 :end end))))))
       (when (< e s)
         (signal 'org-relay-item-error
                 (list "Google Calendar event end timestamp precedes start timestamp"
                       :reason :invalid-range
                       :start start
                       :end end)))
       (let ((nulls (when patch-p '((date . :null)))))
         (cons `((dateTime . ,(org-relay-gcal--format-utc-rfc3339 s)) ,@nulls)
               `((dateTime . ,(org-relay-gcal--format-utc-rfc3339 e)) ,@nulls)))))
    (_
     (signal 'org-relay-item-error
             (list (format "Invalid Google Calendar start timestamp: %S" start)
                   :reason :invalid-range
                   :start start)))))

;;; Section 4: HTTP transport, token resolution, and error classification

(defun org-relay-gcal--plz-ensure ()
  "Ensure `plz' is loaded or signal `org-relay-source-error'."
  (unless (or (fboundp 'plz) (require 'plz nil t))
    (signal 'org-relay-source-error
            (list "Package `plz' is required for `org-relay-gcal' HTTP calls"
                  :reason :missing-dependency))))

(defun org-relay-gcal--plz-common-args (headers body)
  "Build shared `plz' keyword arguments for HEADERS and optional BODY."
  (let ((args (list :headers headers
                    :as 'response
                    :connect-timeout org-relay-gcal--connect-timeout
                    :timeout org-relay-gcal--http-timeout
                    :noquery t)))
    (when body
      (let ((bytes (if (multibyte-string-p body)
                       (encode-coding-string body 'utf-8)
                     body)))
        (setq args (append args (list :body bytes :body-type 'binary)))))
    args))

(defun org-relay-gcal--plz-transport-error (method url err-obj)
  "Build an `org-relay-source-error' condition for `plz' failure ERR-OBJ.
METHOD and URL identify the failed request."
  (let* ((curl-err (and err-obj (plz-error-curl-error err-obj)))
         (msg (or (and curl-err
                       (format "curl error %s: %s"
                               (car curl-err) (cdr curl-err)))
                  (and err-obj (plz-error-message err-obj))
                  "HTTP transport failure")))
    (list 'org-relay-source-error
          (format "Google Calendar HTTP transport error (%s %s): %s"
                  (upcase (symbol-name method)) url msg)
          :reason :transport
          :method method
          :url url
          :curl-error curl-err)))

(defun org-relay-gcal--generic-transport-error (method url err)
  "Build a sanitized `org-relay-source-error' condition for generic ERR.
METHOD and URL identify the request; ERR payload text is omitted so
`plz' error arguments cannot leak `Authorization' headers."
  (let ((sym (if (and (consp err) (symbolp (car err)))
                 (car err)
               'error)))
    (list 'org-relay-source-error
          (format "Google Calendar HTTP transport error (%s %s): transport failure (%s)"
                  (upcase (symbol-name method)) url sym)
          :reason :transport
          :method method
          :url url)))

(defun org-relay-gcal--plz-request (method url headers body)
  "Execute synchronous HTTP METHOD to URL via lazy-loaded `plz'.
HEADERS is an alist of request headers.  BODY is nil or a string
encoded to UTF-8 bytes and sent with `:body-type' set to `binary'.
Return `(:status INT :headers ALIST :body STRING)' or signal
`org-relay-source-error' on transport failure."
  (org-relay-gcal--plz-ensure)
  (let* ((args (append (org-relay-gcal--plz-common-args headers body)
                       (list :then 'sync)))
         (resp
          (condition-case err
              (apply #'plz method url args)
            (plz-error
             (let ((err-obj (cl-find-if #'plz-error-p (cdr err))))
               (or (and err-obj (plz-error-response err-obj))
                   (let ((cond-data (org-relay-gcal--plz-transport-error
                                     method url err-obj)))
                     (signal (car cond-data) (cdr cond-data))))))
            (error
             (let ((cond-data (org-relay-gcal--generic-transport-error
                               method url err)))
               (signal (car cond-data) (cdr cond-data)))))))
    (list :status (plz-response-status resp)
          :headers (plz-response-headers resp)
          :body (plz-response-body resp))))

(defun org-relay-gcal--plz-request-async
    (method url headers body on-success on-error)
  "Execute asynchronous HTTP METHOD to URL via lazy-loaded `plz'.
HEADERS is an alist of request headers and BODY is nil or a string
encoded to UTF-8 bytes with `:body-type' set to `binary'.  Invokes
ON-SUCCESS with `(:status INT :headers ALIST :body STRING)' for HTTP
responses (including non-2xx responses extracted from `plz-error'), or
ON-ERROR with an `org-relay-source-error' condition list on transport
failure.  Return a zero-argument cancel thunk or nil."
  (let ((ensure-err nil))
    (condition-case err
        (org-relay-gcal--plz-ensure)
      (error (setq ensure-err err)))
    (if ensure-err
        (progn
          (funcall on-error ensure-err)
          nil)
      (let* ((cancelled nil)
             (settled nil)
             (proc nil)
             (deliver-response
              (lambda (resp)
                (funcall on-success
                         (list :status (plz-response-status resp)
                               :headers (plz-response-headers resp)
                               :body (plz-response-body resp)))))
             (deliver-plz-error
              (lambda (plz-err)
                (let* ((err-obj (and (plz-error-p plz-err) plz-err))
                       (err-resp (and err-obj (plz-error-response err-obj))))
                  (if err-resp
                      (funcall deliver-response err-resp)
                    (funcall on-error
                             (org-relay-gcal--plz-transport-error
                              method url err-obj))))))
             (then-fn
              (lambda (resp)
                (unless (or cancelled settled)
                  (setq settled t)
                  (if (plz-error-p resp)
                      (funcall deliver-plz-error resp)
                    (funcall deliver-response resp)))))
             (else-fn
              (lambda (plz-err)
                (unless (or cancelled settled)
                  (setq settled t)
                  (funcall deliver-plz-error plz-err))))
             (args (append (org-relay-gcal--plz-common-args headers body)
                           (list :then then-fn :else else-fn)))
             (launch-resp nil)
             (launch-err nil))
        (condition-case err
            (setq proc (apply #'plz method url args))
          (plz-error
           (let ((err-obj (cl-find-if #'plz-error-p (cdr err))))
             (if (and err-obj (plz-error-response err-obj))
                 (setq launch-resp (plz-error-response err-obj))
               (setq launch-err (org-relay-gcal--plz-transport-error
                                 method url err-obj)))))
          (org-relay-source-error
           (setq launch-err err))
          (error
           (setq launch-err (org-relay-gcal--generic-transport-error
                             method url err))))
        (cond
         (launch-resp
          (unless (or cancelled settled)
            (setq settled t)
            (funcall deliver-response launch-resp))
          nil)
         (launch-err
          (unless (or cancelled settled)
            (setq settled t)
            (funcall on-error launch-err))
          nil)
         (settled nil)
         (t
          (lambda ()
            (unless cancelled
              (setq cancelled t)
              (when (and (processp proc) (process-live-p proc))
                (let ((pbuf (process-buffer proc)))
                  (set-process-sentinel proc #'ignore)
                  (delete-process proc)
                  (when (buffer-live-p pbuf)
                    (let (kill-buffer-query-functions)
                      (kill-buffer pbuf)))))))))))))

(defun org-relay-gcal--resolve-token (backend)
  "Evaluate and validate bearer access token for BACKEND.
When a sync run is active (between `org-relay-backend-begin-run' and
`org-relay-backend-end-run'), caches the validated token in
`org-relay-gcal--run-tokens' for the duration of the run.  Wraps
thunk errors into `org-relay-source-error' (`:reason :auth') without
echoing raw error text, trims surrounding whitespace, and rejects
empty tokens or embedded CR/LF characters with `:reason :invalid-token'
without ever echoing token content."
  (let ((cached (gethash backend org-relay-gcal--run-tokens)))
    (if (stringp cached)
        cached
      (let* ((raw (org-relay-gcal-token backend))
             (tok (if (functionp raw)
                      (condition-case err
                          (funcall raw)
                        (org-relay-source-error
                         (signal (car err) (cdr err)))
                        (error
                         (signal
                          'org-relay-source-error
                          (list
                           (format "Google Calendar API token resolution failed (%s)"
                                   (if (and (consp err) (symbolp (car err)))
                                       (car err)
                                     'error))
                           :reason :auth))))
                    raw)))
        (unless (and (stringp tok) (not (string-blank-p tok)))
          (signal 'org-relay-source-error
                  (list "Google Calendar API token is missing or empty"
                        :reason :invalid-token)))
        (let ((trimmed (string-trim tok)))
          (when (string-match-p "[\r\n]" trimmed)
            (signal 'org-relay-source-error
                    (list "Google Calendar API token contains invalid newline characters"
                          :reason :invalid-token)))
          (when (eq cached :pending)
            (puthash backend trimmed org-relay-gcal--run-tokens))
          trimmed)))))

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

(defun org-relay-gcal--signal-http-error (op method path status body)
  "Classify and signal HTTP STATUS error for OP on METHOD PATH with BODY."
  (pcase-let* ((parsed (ignore-errors (org-relay-gcal--parse-json body)))
               (err-obj (and (hash-table-p parsed) (gethash "error" parsed)))
               (raw-msg (and (hash-table-p err-obj) (gethash "message" err-obj)))
               (err-msg (cond
                         ((and (stringp raw-msg) (not (string-blank-p raw-msg)))
                          (string-trim raw-msg))
                         ((and (stringp err-obj) (not (string-blank-p err-obj)))
                          (string-trim err-obj))
                         ((and (stringp body) (not (string-blank-p body)))
                          (let ((trimmed (string-trim body)))
                            (substring trimmed 0 (min (length trimmed) 200))))
                         (t "No error details")))
               (errors-list (and (hash-table-p err-obj) (gethash "errors" err-obj)))
               (first-err (and (listp errors-list) (car errors-list)))
               (raw-reason (and (hash-table-p first-err) (gethash "reason" first-err)))
               (api-reason (when (and (stringp raw-reason)
                                      (not (string-blank-p raw-reason)))
                             raw-reason))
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

(defun org-relay-gcal--prepare-request (backend path query headers payload)
  "Build `(URL REQ-HEADERS BODY)' for a Google Calendar request on BACKEND.
PATH starts with \"/\".  QUERY is an alist of query parameters,
HEADERS are extra request headers, and PAYLOAD is an Elisp JSON
object or nil."
  (let* ((base (concat org-relay-gcal--api-base path))
         (url (if query
                  (concat base "?"
                          (mapconcat (lambda (pair)
                                       (concat (url-hexify-string (car pair))
                                               "="
                                               (url-hexify-string (cdr pair))))
                                     query "&"))
                base))
         (token (org-relay-gcal--resolve-token backend))
         (body (when payload (json-serialize payload)))
         (req-headers
          (append (list (cons "Authorization" (concat "Bearer " token))
                        (cons "Accept" "application/json"))
                  (when body
                    (list (cons "Content-Type"
                                "application/json; charset=utf-8")))
                  headers)))
    (list url req-headers body)))

(defun org-relay-gcal--classify-response (op method path allow-statuses resp)
  "Validate and decode HTTP response plist RESP for OP on METHOD PATH.
ALLOW-STATUSES lists non-2xx HTTP status codes returned directly.
Return `(:status INT :data HASH-TABLE-OR-NIL)' or signal an
`org-relay-error'."
  (let ((status (plist-get resp :status))
        (resp-body (plist-get resp :body)))
    (cond
     ((and (integerp status) (memq status allow-statuses))
      (list :status status :data nil))
     ((and (integerp status) (<= 200 status 299))
      (if (and (eq op 'delete) (not (eq method 'get)))
          (list :status status :data nil)
        (let ((data (unless (= status 204)
                      (org-relay-gcal--parse-json resp-body))))
          (unless (hash-table-p data)
            (signal 'org-relay-source-error
                    (list (format "Unexpected non-object JSON response from Google Calendar (%s)"
                                  op)
                          :reason :invalid-json)))
          (list :status status :data data))))
     (t
      (org-relay-gcal--signal-http-error op method path status resp-body)))))

(cl-defun org-relay-gcal--request
    (backend op method path &key query headers payload allow-statuses)
  "Send an authenticated Google Calendar API v3 request on BACKEND.
OP is one of `pull', `get', `create', `update', or `delete' for error
classification.  METHOD is an HTTP verb symbol; PATH starts with
\"/\".  QUERY is an alist of `(KEY . VALUE)' strings percent-encoded
via `url-hexify-string'.  HEADERS are extra request headers.  PAYLOAD
is an Elisp JSON object serialized with `json-serialize'.
ALLOW-STATUSES lists non-2xx HTTP status codes returned directly."
  (pcase-let* ((`(,url ,req-headers ,body)
                (org-relay-gcal--prepare-request
                 backend path query headers payload))
               (resp (funcall (org-relay-gcal-http-fn backend)
                              method url req-headers body)))
    (org-relay-gcal--classify-response
     op method path allow-statuses resp)))

(cl-defun org-relay-gcal--request-async
    (backend op method path on-success on-error
             &key query headers payload allow-statuses)
  "Asynchronously send a Google Calendar API v3 request on BACKEND.
OP, METHOD, PATH, QUERY, HEADERS, PAYLOAD, and ALLOW-STATUSES match
`org-relay-gcal--request'.  Invokes ON-SUCCESS with
`(:status INT :data HASH-TABLE-OR-NIL)' or ON-ERROR with signaled
error data.  Uses `:async-http-fn' when set, `plz' asynchronously
when `:http-fn' is the default adapter, or wraps custom synchronous
`:http-fn' callbacks cleanly.  Return a zero-argument cancel thunk
or nil."
  (let ((prep nil)
        (prep-err nil))
    (condition-case err
        (setq prep (org-relay-gcal--prepare-request
                    backend path query headers payload))
      (error (setq prep-err err)))
    (if prep-err
        (progn
          (funcall on-error prep-err)
          nil)
      (pcase-let*
          ((`(,url ,req-headers ,body) prep)
           (cancelled nil)
           (settled nil)
           (async-fn (org-relay-gcal-async-http-fn backend))
           (http-fn (org-relay-gcal-http-fn backend))
           (handle-resp
            (lambda (resp)
              (unless (or cancelled settled)
                (setq settled t)
                (let ((classified nil)
                      (class-err nil))
                  (condition-case err
                      (setq classified
                            (org-relay-gcal--classify-response
                             op method path allow-statuses resp))
                    (error (setq class-err err)))
                  (if class-err
                      (funcall on-error class-err)
                    (funcall on-success classified))))))
           (handle-err
            (lambda (err)
              (unless (or cancelled settled)
                (setq settled t)
                (funcall on-error err))))
           (wrap-cancel
            (lambda (inner-cancel)
              (unless settled
                (lambda ()
                  (unless cancelled
                    (setq cancelled t)
                    (when (functionp inner-cancel)
                      (funcall inner-cancel))))))))
        (cond
         (async-fn
          (let ((inner-cancel nil)
                (launch-err nil))
            (condition-case err
                (setq inner-cancel
                      (funcall async-fn method url req-headers body
                               handle-resp handle-err))
              (error (setq launch-err err)))
            (if launch-err
                (progn
                  (funcall handle-err launch-err)
                  nil)
              (funcall wrap-cancel inner-cancel))))
         ((eq http-fn #'org-relay-gcal--plz-request)
          (funcall wrap-cancel
                   (org-relay-gcal--plz-request-async
                    method url req-headers body handle-resp handle-err)))
         (t
          (let ((resp nil)
                (sync-err nil))
            (condition-case err
                (setq resp (funcall http-fn method url req-headers body))
              (error (setq sync-err err)))
            (if sync-err
                (funcall handle-err sync-err)
              (funcall handle-resp resp))
            nil)))))))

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
         (data (plist-get resp :data)))
    (if (or (memq (plist-get resp :status) '(404 410))
            (equal (gethash "status" data) "cancelled"))
        :not-found
      data)))

(defun org-relay-gcal--valid-cursor-p (cursor backend)
  "Return non-nil when CURSOR is a valid plist matching BACKEND's window config."
  (when-let* ((len (proper-list-p cursor)))
    (and (zerop (% len 2))
         (plist-member cursor :event-types)
         (plist-member cursor :seen)
         (equal (plist-get cursor :calendar-id)
                (org-relay-gcal-calendar-id backend))
         (equal (plist-get cursor :event-types)
                (org-relay-gcal-event-types backend))
         (listp (plist-get cursor :seen)))))

(defun org-relay-gcal--window-list-query (backend w-start w-end)
  "Build base `events.list' query alist for BACKEND over `[W-START, W-END)'."
  (append
   (list (cons "singleEvents" "true")
         (cons "showDeleted" "true")
         (cons "timeMin" (org-relay-gcal--format-utc-rfc3339 w-start))
         (cons "timeMax" (org-relay-gcal--format-utc-rfc3339 w-end))
         (cons "maxResults" (number-to-string org-relay-gcal--max-results)))
   (mapcar (lambda (et) (cons "eventTypes" et))
           (org-relay-gcal-event-types backend))))

(defun org-relay-gcal--accumulate-page-events (data id-order events-by-id)
  "Accumulate events from `events.list' page DATA into EVENTS-BY-ID.
ID-ORDER is the reversed list of first-seen event IDs; returns the
updated reversed ID-ORDER with last-seen `(EVENT . ACCESS-ROLE)'
winning in EVENTS-BY-ID."
  (let ((access-role (gethash "accessRole" data)))
    (dolist (ev (gethash "items" data))
      (when (hash-table-p ev)
        (let ((id (gethash "id" ev)))
          (when (and (stringp id) (not (string-empty-p id)))
            (unless (gethash id events-by-id)
              (push id id-order))
            (puthash id (cons ev access-role) events-by-id))))))
  id-order)

(defun org-relay-gcal--list-window-events (backend w-start w-end)
  "Paginate `events.list' on BACKEND over `[W-START, W-END)'.
Return `(ID-ORDER . EVENTS-BY-ID)' where EVENTS-BY-ID maps each unique
event ID to `(EVENT-HASH-TABLE . ACCESS-ROLE)' with last-seen winning."
  (let ((path (org-relay-gcal--events-path backend))
        (base-query (org-relay-gcal--window-list-query backend w-start w-end))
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
             (data (plist-get (org-relay-gcal--request
                               backend 'pull 'get path :query query)
                              :data))
             (next-tok (gethash "nextPageToken" data)))
        (setq id-order
              (org-relay-gcal--accumulate-page-events
               data id-order events-by-id))
        (if (and (stringp next-tok) (not (string-empty-p next-tok)))
            (setq page-token next-tok)
          (setq done t))))
    (cons (nreverse id-order) events-by-id)))

(defun org-relay-gcal--list-window-events-async
    (backend w-start w-end max-pages on-success on-error)
  "Asynchronously paginate `events.list' on BACKEND over `[W-START, W-END)'.
MAX-PAGES caps pagination iterations.  Invokes ON-SUCCESS with
`(ID-ORDER . EVENTS-BY-ID)' or ON-ERROR with signaled error data.
Uses an iterative trampoline so synchronous mock callbacks run in O(1)
stack depth.  Return a zero-argument cancel thunk or nil."
  (let ((path (org-relay-gcal--events-path backend))
        (base-query (org-relay-gcal--window-list-query backend w-start w-end))
        (events-by-id (make-hash-table :test #'equal))
        (id-order nil)
        (page-token nil)
        (page-count 0)
        (done nil)
        (cancelled nil)
        (current-cancel nil)
        (in-step nil)
        (pending-next nil))
    (cl-labels
        ((step ()
           (if in-step
               (setq pending-next t)
             (setq in-step t
                   pending-next t)
             (unwind-protect
                 (while (and pending-next (not cancelled) (not done))
                   (setq pending-next nil
                         page-count (1+ page-count))
                   (if (> page-count max-pages)
                       (progn
                         (setq done t
                               current-cancel nil)
                         (funcall
                          on-error
                          (list 'org-relay-source-error
                                (format "Google Calendar pagination exceeded %d pages"
                                        max-pages)
                                :reason :pagination-limit
                                :path path)))
                     (let* ((query (if page-token
                                       (append base-query
                                               (list (cons "pageToken" page-token)))
                                     base-query))
                            (req-done nil))
                       (let ((c (org-relay-gcal--request-async
                                 backend 'pull 'get path
                                 (lambda (resp)
                                   (unless (or cancelled done req-done)
                                     (setq req-done t
                                           current-cancel nil)
                                     (let* ((data (plist-get resp :data))
                                            (next-tok (gethash "nextPageToken" data)))
                                       (setq id-order
                                             (org-relay-gcal--accumulate-page-events
                                              data id-order events-by-id))
                                       (if (and (stringp next-tok)
                                                (not (string-empty-p next-tok)))
                                           (progn
                                             (setq page-token next-tok)
                                             (step))
                                         (setq done t)
                                         (funcall on-success
                                                  (cons (nreverse id-order)
                                                        events-by-id))))))
                                 (lambda (err)
                                   (unless (or cancelled done req-done)
                                     (setq req-done t
                                           done t
                                           current-cancel nil)
                                     (funcall on-error err)))
                                 :query query)))
                         (when (and (not cancelled) (not done) (not req-done))
                           (setq current-cancel c))))))
               (setq in-step nil)))))
      (step)
      (unless (or cancelled done)
        (lambda ()
          (unless (or cancelled done)
            (setq cancelled t)
            (let ((c current-cancel))
              (setq current-cancel nil)
              (when (functionp c)
                (funcall c)))))))))

(defun org-relay-gcal--partition-window-events
    (backend zone w-start w-end id-order events-by-id cursor
             &optional max-reconcile)
  "Partition pulled window events and CURSOR `:seen' tuples for BACKEND.
ZONE, W-START, and W-END define the sync window; ID-ORDER and
EVENTS-BY-ID come from `events.list'; MAX-RECONCILE caps vanished IDs
to reconcile (default `org-relay-gcal--max-reconcile-gets').  Return a
plist with `:active-items', `:deleted-ids', `:next-seen',
`:vanished-ids', and `:overflow-seen'."
  (let ((limit (or max-reconcile org-relay-gcal--max-reconcile-gets))
        (active-items nil)
        (deleted-ids nil)
        (next-seen nil)
        (vanished-ids nil)
        (overflow-seen nil))
    (dolist (id id-order)
      (pcase-let ((`(,ev . ,access-role) (gethash id events-by-id)))
        (if (equal (gethash "status" ev) "cancelled")
            (push id deleted-ids)
          (push (org-relay-gcal--event->item backend ev access-role)
                active-items)
          (when-let* ((bounds (org-relay-gcal--event-bounds ev zone)))
            (push (list id (car bounds) (cdr bounds)) next-seen)))))
    (when (org-relay-gcal--valid-cursor-p cursor backend)
      (let ((reconciled 0))
        (dolist (entry (plist-get cursor :seen))
          (pcase entry
            (`(,(and (pred stringp) id)
               ,(and (pred integerp) s)
               ,(and (pred integerp) e))
             ;; `events-by-id' holds every active and cancelled ID from this
             ;; pull; mark checked vanished IDs in place to dedup `:seen'.
             (when (and (not (gethash id events-by-id))
                        (> e w-start)
                        (< s w-end))
               (puthash id t events-by-id)
               (if (< reconciled limit)
                   (progn
                     (setq reconciled (1+ reconciled))
                     (push id vanished-ids))
                 (push (list id s e) overflow-seen))))))))
    (list :active-items (nreverse active-items)
          :deleted-ids (nreverse deleted-ids)
          :next-seen (nreverse next-seen)
          :vanished-ids (nreverse vanished-ids)
          :overflow-seen (nreverse overflow-seen))))

(defun org-relay-gcal--build-pull-result
    (backend active-items extra-items deleted-ids extra-deleted
             next-seen overflow-seen)
  "Assemble the `:delta' pull result plist for BACKEND.
Merges ACTIVE-ITEMS with EXTRA-ITEMS, DELETED-IDS with EXTRA-DELETED,
and NEXT-SEEN with OVERFLOW-SEEN into `:next-cursor'."
  (list :kind :delta
        :items (append active-items extra-items)
        :deleted-ids (append deleted-ids extra-deleted)
        :next-cursor
        (list :calendar-id (org-relay-gcal-calendar-id backend)
              :event-types (copy-sequence (org-relay-gcal-event-types backend))
              :seen (append next-seen overflow-seen))))

(defun org-relay-gcal--reconcile-vanished-async
    (backend vanished-ids on-success on-error)
  "Asynchronously reconcile VANISHED-IDS on BACKEND via `get-async'.
Swallows `org-relay-item-error' and propagates `org-relay-source-error'
and other errors to ON-ERROR.  Invokes ON-SUCCESS with
`(EXTRA-ITEMS EXTRA-DELETED)'.  Uses an iterative trampoline so
synchronous mock callbacks run in O(1) stack depth.  Return a
zero-argument cancel thunk or nil."
  (let ((remaining (copy-sequence vanished-ids))
        (extra-items nil)
        (extra-deleted nil)
        (done nil)
        (cancelled nil)
        (current-cancel nil)
        (in-step nil)
        (pending-next nil))
    (cl-labels
        ((step ()
           (if in-step
               (setq pending-next t)
             (setq in-step t
                   pending-next t)
             (unwind-protect
                 (while (and pending-next (not cancelled) (not done))
                   (setq pending-next nil)
                   (if (null remaining)
                       (progn
                         (setq done t
                               current-cancel nil)
                         (funcall on-success
                                  (nreverse extra-items)
                                  (nreverse extra-deleted)))
                     (let ((id (pop remaining))
                           (req-done nil))
                       (let ((c (org-relay-backend-get-async
                                 backend id
                                 (lambda (got)
                                   (unless (or cancelled done req-done)
                                     (setq req-done t
                                           current-cancel nil)
                                     (cond
                                      ((eq got :not-found)
                                       (push id extra-deleted))
                                      ((org-relay-item-p got)
                                       (push got extra-items)))
                                     (step)))
                                 (lambda (err)
                                   (unless (or cancelled done req-done)
                                     (setq req-done t
                                           current-cancel nil)
                                     (if (and (consp err)
                                              (symbolp (car err))
                                              (memq 'org-relay-item-error
                                                    (get (car err)
                                                         'error-conditions)))
                                         (step)
                                       (setq done t)
                                       (funcall on-error err)))))))
                         (when (and (not cancelled) (not done) (not req-done))
                           (setq current-cancel c))))))
               (setq in-step nil)))))
      (step)
      (unless (or cancelled done)
        (lambda ()
          (unless (or cancelled done)
            (setq cancelled t)
            (let ((c current-cancel))
              (setq current-cancel nil)
              (when (functionp c)
                (funcall c)))))))))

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

(cl-defmethod org-relay-backend-begin-run ((backend org-relay-gcal))
  "Enable per-run bearer token caching for BACKEND."
  (puthash backend :pending org-relay-gcal--run-tokens)
  nil)

(cl-defmethod org-relay-backend-end-run ((backend org-relay-gcal))
  "Clear any cached per-run bearer token for BACKEND."
  (remhash backend org-relay-gcal--run-tokens)
  nil)

(cl-defmethod org-relay-backend-pull ((backend org-relay-gcal) cursor)
  "Pull Google Calendar events for BACKEND in its rolling window.
Uses CURSOR's `:seen' tuples to reconcile up to 25 vanished in-window
events via `org-relay-backend-get', preserving any overflow tuples for
subsequent syncs."
  (let ((own-run (null (gethash backend org-relay-gcal--run-tokens))))
    (when own-run
      (org-relay-backend-begin-run backend))
    (unwind-protect
        (pcase-let*
            ((zone org-relay-gcal--timezone)
             (`(,w-start . ,w-end) (org-relay-gcal--window-bounds backend zone))
             (`(,id-order . ,events-by-id)
              (org-relay-gcal--list-window-events backend w-start w-end))
             (part (org-relay-gcal--partition-window-events
                    backend zone w-start w-end id-order events-by-id cursor
                    org-relay-gcal--max-reconcile-gets))
             (extra-items nil)
             (extra-deleted nil))
          (dolist (id (plist-get part :vanished-ids))
            (condition-case nil
                (let ((got (org-relay-backend-get backend id)))
                  (cond
                   ((eq got :not-found) (push id extra-deleted))
                   ((org-relay-item-p got) (push got extra-items))))
              (org-relay-item-error nil)))
          (org-relay-gcal--build-pull-result
           backend
           (plist-get part :active-items) (nreverse extra-items)
           (plist-get part :deleted-ids) (nreverse extra-deleted)
           (plist-get part :next-seen) (plist-get part :overflow-seen)))
      (when own-run
        (org-relay-backend-end-run backend)))))

(cl-defmethod org-relay-backend-pull-async
    ((backend org-relay-gcal) cursor on-success on-error)
  "Asynchronously pull Google Calendar events for BACKEND at CURSOR.
Paginates `events.list' and sequentially reconciles up to 25 vanished
in-window events via `org-relay-backend-get-async'.  Invokes
ON-SUCCESS with the `:delta' pull plist or ON-ERROR with error data.
Return a zero-argument cancel thunk or nil."
  (let* ((zone org-relay-gcal--timezone)
         (max-pages org-relay-gcal--max-pages)
         (max-reconcile org-relay-gcal--max-reconcile-gets)
         (own-run (null (gethash backend org-relay-gcal--run-tokens)))
         (finished nil)
         (current-cancel nil))
    (cl-labels
        ((end-own-run ()
           (when own-run
             (setq own-run nil)
             (org-relay-backend-end-run backend)))
         (succeed (res)
           (unless finished
             (setq finished t
                   current-cancel nil)
             (end-own-run)
             (funcall on-success res)))
         (fail (err)
           (unless finished
             (setq finished t
                   current-cancel nil)
             (end-own-run)
             (funcall on-error err)))
         (finish-list (w-start w-end list-res)
           (let ((part nil)
                 (part-err nil))
             (condition-case err
                 (setq part
                       (org-relay-gcal--partition-window-events
                        backend zone w-start w-end
                        (car list-res) (cdr list-res)
                        cursor max-reconcile))
               (error (setq part-err err)))
             (if part-err
                 (fail part-err)
               (let ((active-items (plist-get part :active-items))
                     (deleted-ids (plist-get part :deleted-ids))
                     (next-seen (plist-get part :next-seen))
                     (vanished-ids (plist-get part :vanished-ids))
                     (overflow-seen (plist-get part :overflow-seen)))
                 (if (null vanished-ids)
                     (succeed
                      (org-relay-gcal--build-pull-result
                       backend active-items nil deleted-ids nil
                       next-seen overflow-seen))
                   (let* ((rec-done nil)
                          (rc (org-relay-gcal--reconcile-vanished-async
                               backend vanished-ids
                               (lambda (extra-items extra-deleted)
                                 (unless (or finished rec-done)
                                   (setq rec-done t
                                         current-cancel nil)
                                   (succeed
                                    (org-relay-gcal--build-pull-result
                                     backend active-items extra-items
                                     deleted-ids extra-deleted
                                     next-seen overflow-seen))))
                               (lambda (err)
                                 (unless (or finished rec-done)
                                   (setq rec-done t
                                         current-cancel nil)
                                   (fail err))))))
                     (when (and (not finished) (not rec-done))
                       (setq current-cancel rc)))))))))
      (when own-run
        (org-relay-backend-begin-run backend))
      (let ((launched nil))
        (unwind-protect
            (let ((bounds nil)
                  (bounds-err nil))
              (condition-case err
                  (setq bounds (org-relay-gcal--window-bounds backend zone))
                (error (setq bounds-err err)))
              (if bounds-err
                  (fail bounds-err)
                (let* ((w-start (car bounds))
                       (w-end (cdr bounds))
                       (list-done nil)
                       (lc (org-relay-gcal--list-window-events-async
                            backend w-start w-end max-pages
                            (lambda (list-res)
                              (unless (or finished list-done)
                                (setq list-done t
                                      current-cancel nil)
                                (finish-list w-start w-end list-res)))
                            (lambda (err)
                              (unless (or finished list-done)
                                (setq list-done t
                                      current-cancel nil)
                                (fail err))))))
                  (when (and (not finished) (not list-done))
                    (setq current-cancel lc))))
              (setq launched t))
          (unless (or launched finished)
            (end-own-run))))
      (unless finished
        (lambda ()
          (unless finished
            (setq finished t)
            (let ((c current-cancel))
              (setq current-cancel nil)
              (unwind-protect
                  (when (functionp c)
                    (funcall c))
                (end-own-run)))))))))

(cl-defmethod org-relay-backend-get ((backend org-relay-gcal) remote-id)
  "Fetch one event REMOTE-ID from Google Calendar BACKEND."
  (let ((raw (org-relay-gcal--fetch-raw-event backend remote-id 'get)))
    (if (eq raw :not-found)
        :not-found
      (org-relay-gcal--event->item backend raw nil))))

(cl-defmethod org-relay-backend-get-async
    ((backend org-relay-gcal) remote-id on-success on-error)
  "Asynchronously fetch event REMOTE-ID from Google Calendar BACKEND.
Invokes ON-SUCCESS with an `org-relay-item' or `:not-found', or
ON-ERROR with signaled error data.  Return a zero-argument cancel
thunk or nil."
  (let ((path nil)
        (path-err nil))
    (condition-case err
        (setq path (org-relay-gcal--events-path backend remote-id))
      (error (setq path-err err)))
    (if path-err
        (progn
          (funcall on-error path-err)
          nil)
      (org-relay-gcal--request-async
       backend 'get 'get path
       (lambda (resp)
         (let ((result nil)
               (map-err nil))
           (condition-case err
               (let ((status (plist-get resp :status))
                     (data (plist-get resp :data)))
                 (setq result
                       (if (or (memq status '(404 410))
                               (equal (gethash "status" data) "cancelled"))
                           :not-found
                         (org-relay-gcal--event->item backend data nil))))
             (error (setq map-err err)))
           (if map-err
               (funcall on-error map-err)
             (funcall on-success result))))
       on-error
       :allow-statuses '(404 410)))))

(cl-defmethod org-relay-backend-create ((backend org-relay-gcal) item)
  "Create standalone Google Calendar event ITEM on BACKEND."
  (org-relay-gcal--ensure-writable backend)
  (pcase-let* ((`(,start-obj . ,end-obj)
                (org-relay-gcal--encode-time-pair
                 (org-relay-item-start item)
                 (org-relay-item-end item)
                 nil nil))
               (payload
                (delq nil
                      (list (cons 'summary (or (org-relay-item-title item) ""))
                            (cons 'start start-obj)
                            (cons 'end end-obj)
                            (when-let* ((body (org-relay-item-body item)))
                              (cons 'description body))
                            (when-let* ((loc (org-relay-item-field item 'location)))
                              (cons 'location loc)))))
               (resp (org-relay-gcal--request
                      backend 'create 'post
                      (org-relay-gcal--events-path backend)
                      :query '(("sendUpdates" . "none"))
                      :payload payload)))
    (org-relay-gcal--event->item backend (plist-get resp :data) nil)))

(cl-defmethod org-relay-backend-update
    ((backend org-relay-gcal) item remote-item changed-fields)
  "Push CHANGED-FIELDS from ITEM onto REMOTE-ITEM in Google Calendar BACKEND."
  (org-relay-gcal--ensure-writable backend)
  (let ((payload
         (delq nil
               (append
                (list (when (memq 'title changed-fields)
                        (cons 'summary (or (org-relay-item-title item) "")))
                      (when (memq 'body changed-fields)
                        (cons 'description (or (org-relay-item-body item) "")))
                      (when (memq 'location changed-fields)
                        (cons 'location
                              (or (org-relay-item-field item 'location) ""))))
                (when (or (memq 'start changed-fields)
                          (memq 'end changed-fields))
                  (pcase-let ((`(,start-obj . ,end-obj)
                               (org-relay-gcal--encode-time-pair
                                (org-relay-item-start item)
                                (org-relay-item-end item)
                                remote-item t)))
                    (list (cons 'start start-obj)
                          (cons 'end end-obj))))))))
    (if (null payload)
        remote-item
      (let* ((remote-id (org-relay-item-remote-id remote-item))
             (rev (org-relay-item-revision remote-item))
             (resp (org-relay-gcal--request
                    backend 'update 'patch
                    (org-relay-gcal--events-path backend remote-id)
                    :query '(("sendUpdates" . "none"))
                    :headers (when (and (stringp rev) (not (string-empty-p rev)))
                               (list (cons "If-Match" rev)))
                    :payload payload
                    :allow-statuses '(404 410 412)))
             (status (plist-get resp :status))
             (data (plist-get resp :data)))
        (cond
         ((= status 412) :conflict)
         ((or (memq status '(404 410))
              (equal (gethash "status" data) "cancelled"))
          :not-found)
         (t (org-relay-gcal--event->item backend data nil)))))))

(cl-defmethod org-relay-backend-delete
    ((backend org-relay-gcal) remote-id &optional revision)
  "Delete standalone event or cancel recurring instance REMOTE-ID on BACKEND.
When REVISION is non-empty, sends `If-Match' and signals
`org-relay-item-error' (`:reason :conflict') on HTTP 412.  Treats
already-deleted or cancelled events as `:ok'."
  (org-relay-gcal--ensure-writable backend)
  (let ((own-run (null (gethash backend org-relay-gcal--run-tokens))))
    (when own-run
      (org-relay-backend-begin-run backend))
    (unwind-protect
        (let ((raw (org-relay-gcal--fetch-raw-event backend remote-id 'delete)))
          (if (eq raw :not-found)
              :ok
            (let* ((rec-id (gethash "recurringEventId" raw))
                   (recurring-p (and (stringp rec-id) (not (string-empty-p rec-id))))
                   (resp (org-relay-gcal--request
                          backend 'delete (if recurring-p 'patch 'delete)
                          (org-relay-gcal--events-path backend remote-id)
                          :query '(("sendUpdates" . "none"))
                          :headers (when (and (stringp revision)
                                              (not (string-empty-p revision)))
                                     (list (cons "If-Match" revision)))
                          :payload (when recurring-p '((status . "cancelled")))
                          :allow-statuses '(404 410 412))))
              (when (= (plist-get resp :status) 412)
                (signal 'org-relay-item-error
                        (list (format "Google Calendar revision conflict deleting event `%s'"
                                      remote-id)
                              :reason :conflict
                              :status 412
                              :remote-id remote-id)))
              :ok)))
      (when own-run
        (org-relay-backend-end-run backend)))))

(provide 'org-relay-gcal)

;;; org-relay-gcal.el ends here
