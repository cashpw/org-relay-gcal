;;; org-relay-gcal-test.el --- ERT tests for org-relay-gcal -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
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

;; Literate ERT suite for `org-relay-gcal' covering Google Calendar API
;; v3 wire mapping, DST-safe rolling windows, disposable `:seen' cursor
;; reconciliation, outbound `create'/`update'/`delete' semantics, error
;; classification, end-to-end `org-relay-sync-source' journeys, and
;; gated `plz' adapter behavior.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'org-relay)
(require 'org-relay-gcal)
(require 'org-relay-test-helpers)

(declare-function make-plz-response "plz" (&rest rest))
(declare-function make-plz-error "plz" (&rest rest))

;;; Section 1: Inline Google Calendar v3 JSON builders and mock HTTP harness

(defconst org-relay-gcal-test--recorded-event-json
  "{\"kind\":\"calendar#event\",\"etag\":\"\\\"3456789012345000\\\"\",\"id\":\"ev_100\",\"status\":\"confirmed\",\"htmlLink\":\"https://www.google.com/calendar/event?eid=ev100\",\"summary\":\"Quarterly planning\",\"description\":\"Bring roadmap\\n\\n- Q1 goals\",\"location\":\"  Building 4\\r\\n  Room 201  \",\"organizer\":{\"email\":\"me@example.com\",\"self\":true},\"start\":{\"dateTime\":\"2026-12-28T10:00:00-08:00\",\"timeZone\":\"America/Los_Angeles\"},\"end\":{\"dateTime\":\"2026-12-28T11:30:00-08:00\",\"timeZone\":\"America/Los_Angeles\"},\"attendees\":[{\"email\":\"peer@example.com\",\"responseStatus\":\"declined\"},{\"email\":\"me@example.com\",\"self\":true,\"responseStatus\":\"accepted\"}],\"hangoutLink\":\"https://meet.google.com/fallback-link\",\"conferenceData\":{\"entryPoints\":[{\"entryPointType\":\"phone\",\"uri\":\"tel:+1-555-0100\"},{\"entryPointType\":\"video\",\"uri\":\"https://meet.google.com/abc-defg-hij\"}]},\"eventType\":\"default\"}"
  "Verbatim recorded Google Calendar API v3 event JSON payload.")

(defun org-relay-gcal-test--utc-time (year month day &optional hour minute second)
  "Construct an Emacs Lisp time value in UTC for deterministic `:now-fn'."
  (encode-time (list (or second 0) (or minute 0) (or hour 0)
                     day month year nil -1 t)))

(defun org-relay-gcal-test--resp (status &optional body)
  "Build a mock HTTP response plist with STATUS and optional BODY."
  (list :status status :headers nil :body (or body "")))

(cl-defun org-relay-gcal-test--event-obj
    (&key (id "ev1")
          (etag "\"etag-1\"")
          (status "confirmed")
          (summary "Meeting")
          description
          location
          html-link
          start-date
          end-date
          start-dt
          end-dt
          (event-type "default")
          locked
          (organizer '((email . "me@example.com") (self . t)))
          attendees
          conference-data
          hangout-link
          recurring-event-id)
  "Build a Google Calendar v3 event hash table suitable for `json-serialize'."
  (cl-flet ((alist->ht (alist)
              (let ((sub (make-hash-table :test #'equal)))
                (dolist (cell alist sub)
                  (puthash (symbol-name (car cell)) (cdr cell) sub)))))
    (let ((ht (make-hash-table :test #'equal)))
      (puthash "kind" "calendar#event" ht)
      (when id (puthash "id" id ht))
      (when etag (puthash "etag" etag ht))
      (when status (puthash "status" status ht))
      (when summary (puthash "summary" summary ht))
      (when description (puthash "description" description ht))
      (when location (puthash "location" location ht))
      (when html-link (puthash "htmlLink" html-link ht))
      (when (or start-date start-dt)
        (puthash "start"
                 (alist->ht (delq nil (list (when start-date (cons 'date start-date))
                                            (when start-dt (cons 'dateTime start-dt)))))
                 ht))
      (when (or end-date end-dt)
        (puthash "end"
                 (alist->ht (delq nil (list (when end-date (cons 'date end-date))
                                            (when end-dt (cons 'dateTime end-dt)))))
                 ht))
      (when event-type (puthash "eventType" event-type ht))
      (when locked (puthash "locked" locked ht))
      (when organizer (puthash "organizer" (alist->ht organizer) ht))
      (when attendees (puthash "attendees" (vconcat (mapcar #'alist->ht attendees)) ht))
      (when conference-data (puthash "conferenceData" conference-data ht))
      (when hangout-link (puthash "hangoutLink" hangout-link ht))
      (when recurring-event-id (puthash "recurringEventId" recurring-event-id ht))
      ht)))

(defun org-relay-gcal-test--event-json (&rest args)
  "Serialize a Google Calendar v3 event JSON string from keyword ARGS."
  (json-serialize (apply #'org-relay-gcal-test--event-obj args)))

(cl-defun org-relay-gcal-test--list-json
    (items &key (access-role "owner") next-page-token)
  "Serialize a Google Calendar `events.list' envelope for ITEMS."
  (json-serialize
   (delq nil
         (list '(kind . "calendar#events")
               (when access-role (cons 'accessRole access-role))
               (cons 'items (vconcat items))
               (when next-page-token (cons 'nextPageToken next-page-token))))))

(defun org-relay-gcal-test--error-json (code message &optional reason)
  "Serialize a Google Calendar JSON error response for CODE, MESSAGE, REASON."
  (json-serialize
   `((error . ,(delq nil
                     (list (cons 'code code)
                           (cons 'message message)
                           (when reason
                             (cons 'errors
                                   (vector `((domain . "calendar")
                                             (reason . ,reason)
                                             (message . ,message)))))))))))

(defun org-relay-gcal-test--parse-query (qs)
  "Parse raw query string QS into an alist of `(KEY . VAL)' pairs."
  (when (and qs (not (string-empty-p qs)))
    (mapcar (lambda (part)
              (let ((eq-pos (string-search "=" part)))
                (if eq-pos
                    (cons (url-unhex-string (substring part 0 eq-pos))
                          (url-unhex-string (substring part (1+ eq-pos))))
                  (cons (url-unhex-string part) ""))))
            (split-string qs "&" t))))

(cl-defun org-relay-gcal-test--mock-backend
    (handler &key (token "test-gcal-token")
             (calendar-id "primary")
             (days-back 7)
             (days-forward 30)
             (event-types '("default" "outOfOffice" "fromGmail"))
             (read-only nil)
             (now (org-relay-gcal-test--utc-time 2026 12 28 12 0 0))
             now-fn)
  "Create `(BACKEND . GET-CALLS)' wired to recording HTTP HANDLER.
HANDLER receives `(METHOD PATH QUERY HEADERS BODY JSON)' and returns a
response plist `(:status INT :headers ALIST :body STRING)'."
  (let ((calls nil))
    (cons
     (org-relay-gcal-create
      :token token
      :calendar-id calendar-id
      :days-back days-back
      :days-forward days-forward
      :event-types event-types
      :read-only read-only
      :now-fn (or now-fn (lambda () now))
      :http-fn
      (lambda (method req-url headers body)
        (should (string-prefix-p "https://www.googleapis.com/calendar/v3/"
                                 req-url))
        (let* ((pq (url-path-and-query (url-generic-parse-url req-url)))
               (full-path (car pq))
               (path (string-remove-prefix "/calendar/v3" full-path))
               (raw-qs (cdr pq))
               (query (org-relay-gcal-test--parse-query raw-qs))
               (json (when (and (stringp body) (not (string-blank-p body)))
                       (json-parse-string body
                                          :object-type 'hash-table
                                          :array-type 'list
                                          :null-object :null
                                          :false-object :false))))
          (push (list :method method
                      :url req-url
                      :full-path full-path
                      :path path
                      :raw-query raw-qs
                      :query query
                      :headers headers
                      :authorization (cdr (assoc "Authorization" headers))
                      :content-type (cdr (assoc "Content-Type" headers))
                      :if-match (cdr (assoc "If-Match" headers))
                      :body body
                      :json json
                      :json-keys (when (hash-table-p json)
                                   (hash-table-keys json)))
                calls)
          (funcall handler method path query headers body json))))
     (lambda () (reverse calls)))))

;;; Section 2: Constructor validation, token thunk, and secret safety

(ert-deftest org-relay-gcal-create-validates-options ()
  "Constructor validates all options and enforces protocol defaults."
  (should-error (org-relay-gcal-create))
  (should-error (org-relay-gcal-create :token ""))
  (should-error (org-relay-gcal-create :token "   "))
  (should-error (org-relay-gcal-create :token 42))
  (should-error (org-relay-gcal-create :token "tok" :calendar-id ""))
  (should-error (org-relay-gcal-create :token "tok" :calendar-id "  "))
  (should-error (org-relay-gcal-create :token "tok" :days-back -1))
  (should-error (org-relay-gcal-create :token "tok" :days-back "7"))
  (should-error (org-relay-gcal-create :token "tok" :days-forward -2))
  (should-error (org-relay-gcal-create :token "tok" :event-types "default"))
  (should-error (org-relay-gcal-create :token "tok" :event-types '("default" "")))
  (should-error (org-relay-gcal-create :token "tok" :event-types '(default)))
  (should-error (org-relay-gcal-create :token "tok" :http-fn 'not-a-fn))
  (should-error (org-relay-gcal-create :token "tok" :now-fn 'not-a-fn))
  (let* ((default-be (org-relay-gcal-create :token "tok"))
         (custom-be (org-relay-gcal-create
                     :token (lambda () "tok")
                     :calendar-id "  work@example.com  "
                     :days-back 0
                     :days-forward 0
                     :event-types nil
                     :read-only t)))
    (should (equal (org-relay-gcal-calendar-id default-be) "primary"))
    (should (equal (org-relay-gcal-days-back default-be) 7))
    (should (equal (org-relay-gcal-days-forward default-be) 30))
    (should (equal (org-relay-gcal-event-types default-be)
                   '("default" "outOfOffice" "fromGmail")))
    (should-not (org-relay-backend-read-only-p default-be))
    (should (equal (org-relay-backend-owned-fields default-be)
                   '(title start end body)))
    (should (null (org-relay-backend-supported-statuses default-be)))
    (should (null (org-relay-backend-list-containers default-be)))
    (should (equal (org-relay-gcal-calendar-id custom-be) "work@example.com"))
    (should (null (org-relay-gcal-event-types custom-be)))
    (should (eq (org-relay-backend-read-only-p custom-be) t))))

(ert-deftest org-relay-gcal-token-thunk-per-request-trim-and-no-leak ()
  "Token thunk evaluates per request, trims whitespace, rejects CR/LF, and never leaks."
  (pcase-let*
      ((seq (list "  ya29.first-secret\n" "ya29.rotated-secret"))
       (process-environment
        (cons "ORG_RELAY_GCAL_TEST_SECRET=ya29.env-super-secret"
              process-environment))
       (`(,be . ,calls)
        (org-relay-gcal-test--mock-backend
         (lambda (&rest _)
           (org-relay-gcal-test--resp
            200 (org-relay-gcal-test--event-json
                 :id "e1"
                 :start-dt "2026-12-28T10:00:00Z"
                 :end-dt "2026-12-28T11:00:00Z")))
         :token (lambda () (pop seq))))
       (env-be (org-relay-gcal-create
                :token (lambda () (getenv "ORG_RELAY_GCAL_TEST_SECRET")))))
    ;; Printed struct never exposes lazy secret.
    (should-not (string-search "ya29.env-super-secret" (prin1-to-string env-be)))
    ;; Per-request evaluation + outer whitespace/newline trimming.
    (should (org-relay-item-p (org-relay-backend-get be "e1")))
    (should (org-relay-item-p (org-relay-backend-get be "e1")))
    (should (org-relay-test-calls-p (funcall calls)
              :count 2
              :nth '(0 :authorization "Bearer ya29.first-secret")
              :nth '(1 :authorization "Bearer ya29.rotated-secret")))
    ;; Empty or embedded CR/LF tokens signal :invalid-token with zero leakage.
    (dolist (bad-tok (list nil "" "   "
                           "ya29.secret-a\r\nX-Inject: evil"
                           "ya29.secret-b\nmore"
                           "ya29.secret-c\rmore"))
      (pcase-let*
          ((`(,bad-be . ,bad-calls)
            (org-relay-gcal-test--mock-backend
             (lambda (&rest _) (error "Should not call HTTP"))
             :token (lambda () bad-tok)))
           (err (should-error (org-relay-backend-get bad-be "e1")
                              :type 'org-relay-source-error))
           (rendered (prin1-to-string err)))
        (should (eq (plist-get (cddr err) :reason) :invalid-token))
        (should (org-relay-test-calls-p (funcall bad-calls) :count 0))
        (should-not (string-search "ya29.secret" rendered))
        (should-not (string-search "X-Inject" rendered))))))

;;; Section 3: Inbound mapping, status precedence, extras, and writability

(ert-deftest org-relay-gcal-maps-recorded-event-json ()
  "Verbatim recorded Google Calendar v3 JSON maps all slots and extras."
  (pcase-let*
      ((`(,be . ,_calls)
        (org-relay-gcal-test--mock-backend
         (lambda (&rest _)
           (org-relay-gcal-test--resp 200 org-relay-gcal-test--recorded-event-json))))
       (item (org-relay-backend-get be "ev_100")))
    (should (org-relay-test-item-p item
              :remote-id "ev_100"
              :revision "\"3456789012345000\""
              :read-only-fields nil
              :container-id "primary"
              :title "Quarterly planning"
              :status :open
              :priority nil
              :tags nil
              :due nil
              :start (org-relay-test-time 2026 12 28 18 0)
              :end (org-relay-test-time 2026 12 28 19 30)
              :body "Bring roadmap\n\n- Q1 goals"))
    (should (equal (org-relay-item-field item 'location)
                   "Building 4, Room 201"))
    (should (equal (org-relay-item-field item 'html-link)
                   "https://www.google.com/calendar/event?eid=ev100"))
    (should (equal (org-relay-item-field item 'conference-url)
                   "https://meet.google.com/abc-defg-hij"))
    (should (eql (org-relay-item-field item 'attendee-count) 2))))

(ert-deftest org-relay-gcal-maps-all-day-blank-title-hangout-and-guards ()
  "All-day exclusive ends, blank summary fallback, hangoutLink, and bare dateTime guard work."
  (let* ((be (org-relay-gcal-create :token "tok" :calendar-id "team@example.com"))
         (one-day (org-relay-gcal--event->item
                   be
                   (org-relay-gcal-test--event-obj
                    :id "d1" :summary "   " :description "" :location " \n "
                    :start-date "2026-12-28" :end-date "2026-12-29"
                    :hangout-link "https://meet.google.com/only-hangout")
                   nil))
         (multi-day (org-relay-gcal--event->item
                     be
                     (org-relay-gcal-test--event-obj
                      :id "d2" :summary nil
                      :start-date "2024-02-28" :end-date "2024-03-01")
                     nil))
         (bare-dt (org-relay-gcal--event->item
                   be
                   (org-relay-gcal-test--event-obj
                    :id "d3" :summary "Malformed dt"
                    :start-dt "2026-12-28" :end-dt "not-a-timestamp")
                   nil)))
    (should (org-relay-test-item-p one-day
              :remote-id "d1"
              :container-id "team@example.com"
              :title "(No title)"
              :start (org-relay-test-date "2026-12-28")
              :end nil
              :body nil))
    (should (null (org-relay-item-field one-day 'location)))
    (should (equal (org-relay-item-field one-day 'conference-url)
                   "https://meet.google.com/only-hangout"))
    (should (org-relay-test-item-p multi-day
              :title "(No title)"
              :start (org-relay-test-date "2024-02-28")
              :end (org-relay-test-date "2024-02-29")))
    (should (org-relay-test-item-p bare-dt
              :start nil
              :end nil))))

(ert-deftest org-relay-gcal-attendee-count-excludes-resources ()
  "Inbound `attendee-count' counts non-resource hash tables and stays read-only outbound."
  (let ((be (org-relay-gcal-create :token "tok")))
    (cl-flet ((from-json (json)
                (org-relay-gcal--event->item
                 be (org-relay-gcal--parse-json json) nil)))
      ;; Solo event without "attendees" always records (attendee-count . 0).
      (let ((solo (from-json (org-relay-gcal-test--event-json
                              :id "solo"
                              :start-date "2026-12-28"
                              :end-date "2026-12-29"))))
        (should (equal (assq 'attendee-count (org-relay-item-extras solo))
                       '(attendee-count . 0)))
        (should (eql (org-relay-item-field solo 'attendee-count) 0)))
      ;; 2 people (one explicit resource:false) + 1 conference room (resource:true) -> 2.
      (let ((multi (from-json
                    (org-relay-gcal-test--event-json
                     :id "multi"
                     :start-date "2026-12-28"
                     :end-date "2026-12-29"
                     :attendees '(((email . "a@example.com") (responseStatus . "accepted"))
                                  ((email . "b@example.com") (resource . :false))
                                  ((email . "room-1@resource.calendar.google.com")
                                   (resource . t)))))))
        (should (eql (org-relay-item-field multi 'attendee-count) 2)))
      ;; 1 self + 1 conference room -> 1.
      (let ((self-and-room
             (from-json
              (org-relay-gcal-test--event-json
               :id "self-room"
               :start-date "2026-12-28"
               :end-date "2026-12-29"
               :attendees '(((email . "me@example.com") (self . t)
                             (responseStatus . "accepted"))
                            ((email . "room-2@resource.calendar.google.com")
                             (resource . t)))))))
        (should (eql (org-relay-item-field self-and-room 'attendee-count) 1)))
      ;; Non-hash-table entries in "attendees" are ignored cleanly.
      (let ((malformed
             (from-json
              "{\"id\":\"m1\",\"status\":\"confirmed\",\"summary\":\"Mixed\",\"start\":{\"date\":\"2026-12-28\"},\"end\":{\"date\":\"2026-12-29\"},\"attendees\":[null,\"bad\",{\"email\":\"a@example.com\"},{\"email\":\"room@example.com\",\"resource\":true}]}")))
        (should (eql (org-relay-item-field malformed 'attendee-count) 1)))))
  ;; Outbound create/update never send "attendees" and update short-circuits on attendee-count.
  (pcase-let*
      ((`(,be . ,calls)
        (org-relay-gcal-test--mock-backend
         (lambda (&rest _)
           (org-relay-gcal-test--resp
            200 (org-relay-gcal-test--event-json
                 :id "ev-out"
                 :start-date "2026-12-28"
                 :end-date "2026-12-29")))))
       (item (org-relay-item-create
              :remote-id "ev-out"
              :revision "\"v1\""
              :title "Focus"
              :start (org-relay-test-date "2026-12-28")
              :extras '((attendee-count . 3)))))
    (should (org-relay-item-p (org-relay-backend-create be item)))
    (should (eq (org-relay-backend-update be item item '(attendee-count)) item))
    (should (org-relay-test-calls-p (funcall calls)
              :count 1
              :nth '(0 :method post
                       :json-keys (:set ("summary" "start" "end")))))))

(ert-deftest org-relay-gcal-status-precedence-from-event-and-self-attendee ()
  "Event status and self attendee responseStatus follow exact precedence rules."
  (let ((be (org-relay-gcal-create :token "tok")))
    (cl-flet ((ev-status (status attendees)
                (org-relay-item-status
                 (org-relay-gcal--event->item
                  be
                  (org-relay-gcal--parse-json
                   (org-relay-gcal-test--event-json
                    :status status :attendees attendees
                    :start-date "2026-12-28" :end-date "2026-12-29"))
                  nil))))
      (should (eq (ev-status "cancelled" '(((self . t) (responseStatus . "accepted"))))
                  :cancelled))
      (should (eq (ev-status "tentative" '(((self . t) (responseStatus . "declined"))))
                  :declined))
      (should (eq (ev-status "confirmed" '(((self . t) (responseStatus . "tentative"))))
                  :tentative))
      (should (eq (ev-status "tentative" nil)
                  :tentative))
      (should (eq (ev-status "confirmed" '(((self . t) (responseStatus . "needsAction"))))
                  :needs-action))
      (should (eq (ev-status "confirmed" '(((self . :false) (responseStatus . "declined"))
                                           ((self . t) (responseStatus . "accepted"))))
                  :open)))))

(ert-deftest org-relay-gcal-read-only-fields-writability-matrix ()
  "Writability evaluates read-only, accessRole, eventType, locked, and organizer.self."
  (let ((rw (org-relay-gcal-create :token "tok"))
        (ro (org-relay-gcal-create :token "tok" :read-only t)))
    (cl-flet ((ro-fields (be role &rest ev-args)
                (org-relay-item-read-only-fields
                 (org-relay-gcal--event->item
                  be
                  (apply #'org-relay-gcal-test--event-obj
                         :start-date "2026-12-28" :end-date "2026-12-29"
                         ev-args)
                  role))))
      (should (null (ro-fields rw "owner")))
      (should (null (ro-fields rw "writer")))
      (should (null (ro-fields rw nil)))
      (should (eq (ro-fields ro "owner") :all))
      (should (eq (ro-fields rw "reader") :all))
      (should (eq (ro-fields rw "freeBusyReader") :all))
      ;; Non-default eventType -> :all; absent eventType -> nil.
      (should (eq (ro-fields rw "owner" :event-type "outOfOffice") :all))
      (should (eq (ro-fields rw "owner" :event-type "fromGmail") :all))
      (should (null (ro-fields rw "owner" :event-type nil)))
      ;; Locked -> :all; locked:false -> nil.
      (should (eq (ro-fields rw "owner" :locked t) :all))
      (should (null (ro-fields rw "owner" :locked :false)))
      ;; Organizer present without self:true -> :all; absent organizer -> nil.
      (should (eq (ro-fields rw "owner" :organizer '((email . "boss@example.com"))) :all))
      (should (eq (ro-fields rw "owner" :organizer '((email . "boss@example.com") (self . :false)))
                  :all))
      (should (null (ro-fields rw "owner" :organizer nil))))))

;;; Section 4: Windowed `:delta' pull, DST bounds, URL encoding, pagination

(ert-deftest org-relay-gcal-pull-dst-safe-window-and-query-encoding ()
  "Pull computes DST-safe local midnight bounds and percent-encodes paths and queries."
  (let ((org-relay-gcal--timezone "America/Los_Angeles"))
    ;; 2026-03-08 is US spring-forward (PST -08:00 -> PDT -07:00).
    ;; 2026-03-01 is PST (-08:00) -> 08:00:00Z; 2026-04-08 is PDT (-07:00) -> 07:00:00Z.
    (pcase-let*
        ((page 0)
         (`(,be . ,calls)
          (org-relay-gcal-test--mock-backend
           (lambda (&rest _)
             (setq page (1+ page))
             (org-relay-gcal-test--resp
              200 (if (= page 1)
                      (org-relay-gcal-test--list-json
                       nil :next-page-token "tok+1/2=3")
                    (org-relay-gcal-test--list-json nil))))
           :calendar-id "team#ops@group.calendar.google.com"
           :days-back 7
           :days-forward 30
           :now (org-relay-gcal-test--utc-time 2026 3 8 18 0 0)))
         (res (org-relay-backend-pull be nil)))
      (should (eq (plist-get res :kind) :delta))
      (should (null (plist-get res :items)))
      (should (null (plist-get res :deleted-ids)))
      ;; Non-nil cursor plist even when window is empty.
      (should (equal (plist-get res :next-cursor)
                     '(:calendar-id "team#ops@group.calendar.google.com"
                       :event-types ("default" "outOfOffice" "fromGmail")
                       :seen nil)))
      (should (org-relay-test-calls-p (funcall calls)
                :count 2
                :nth '(0 :method get
                         :path "/calendars/team%23ops%40group.calendar.google.com/events"
                         :raw-query (:substr "timeMin=2026-03-01T08%3A00%3A00Z")
                         :query (:set (("singleEvents" . "true")
                                       ("showDeleted" . "true")
                                       ("timeMin" . "2026-03-01T08:00:00Z")
                                       ("timeMax" . "2026-04-08T07:00:00Z")
                                       ("maxResults" . "250")
                                       ("eventTypes" . "default")
                                       ("eventTypes" . "outOfOffice")
                                       ("eventTypes" . "fromGmail"))))
                :nth '(1 :raw-query (:substr "pageToken=tok%2B1%2F2%3D3")))))
    ;; `:event-types nil' omits `eventTypes' query params completely.
    (pcase-let*
        ((`(,all-be . ,all-calls)
          (org-relay-gcal-test--mock-backend
           (lambda (&rest _)
             (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json nil)))
           :event-types nil
           :days-back 7
           :days-forward 7
           ;; 2026-11-01 is US fall-back (PDT -07:00 -> PST -08:00).
           ;; 2026-10-25 is PDT (-07:00) -> 07:00:00Z; 2026-11-09 is PST (-08:00) -> 08:00:00Z.
           :now (org-relay-gcal-test--utc-time 2026 11 1 18 0 0))))
      (org-relay-backend-pull all-be nil)
      (should (org-relay-test-calls-p (funcall all-calls)
                :count 1
                :nth '(0 :raw-query (:not (:substr "eventTypes"))
                         :query (:set (("singleEvents" . "true")
                                       ("showDeleted" . "true")
                                       ("timeMin" . "2026-10-25T07:00:00Z")
                                       ("timeMax" . "2026-11-09T08:00:00Z")
                                       ("maxResults" . "250")))))))))

(ert-deftest org-relay-gcal-pull-paginates-dedups-last-seen-and-caps-pages ()
  "Pull deduplicates across pages (last-seen wins), propagates accessRole, and caps pages."
  (let ((org-relay-gcal--timezone "UTC"))
    (pcase-let*
        ((`(,be . ,calls)
          (org-relay-gcal-test--mock-backend
           (lambda (_method _path query &rest _)
             (pcase (cdr (assoc "pageToken" query))
               ('nil
                (org-relay-gcal-test--resp
                 200 (org-relay-gcal-test--list-json
                      (list (org-relay-gcal-test--event-obj
                             :id "e1" :summary "Old E1"
                             :start-dt "2026-12-28T10:00:00Z"
                             :end-dt "2026-12-28T11:00:00Z")
                            (org-relay-gcal-test--event-obj
                             :id "e2" :summary "Active then cancelled"
                             :start-dt "2026-12-28T12:00:00Z"
                             :end-dt "2026-12-28T13:00:00Z")
                            (org-relay-gcal-test--event-obj
                             :id "e3" :status "cancelled" :summary nil))
                      :access-role "reader"
                      :next-page-token "p2")))
               ("p2"
                (org-relay-gcal-test--resp
                 200 (org-relay-gcal-test--list-json
                      (list (org-relay-gcal-test--event-obj
                             :id "e1" :summary "New E1"
                             :start-dt "2026-12-28T10:00:00Z"
                             :end-dt "2026-12-28T11:00:00Z")
                            (org-relay-gcal-test--event-obj
                             :id "e2" :status "cancelled" :summary nil)
                            (org-relay-gcal-test--event-obj
                             :id "e3" :summary "Revived E3"
                             :start-date "2026-12-29"
                             :end-date "2026-12-30"))
                      :access-role "reader")))))))
         (res (org-relay-backend-pull be nil))
         (items (plist-get res :items))
         (seen (plist-get (plist-get res :next-cursor) :seen)))
      (should (org-relay-test-calls-p (funcall calls) :count 2))
      (should (equal (mapcar #'org-relay-item-remote-id items) '("e1" "e3")))
      (should (org-relay-test-item-p (nth 0 items)
                :remote-id "e1" :title "New E1" :read-only-fields :all))
      (should (org-relay-test-item-p (nth 1 items)
                :remote-id "e3" :title "Revived E3" :read-only-fields :all))
      (should (equal (plist-get res :deleted-ids) '("e2")))
      (should (equal (mapcar #'car seen) '("e1" "e3"))))
    ;; Pagination safety cap signals :pagination-limit.
    (let ((org-relay-gcal--max-pages 3))
      (pcase-let*
          ((`(,loop-be . ,loop-calls)
            (org-relay-gcal-test--mock-backend
             (lambda (&rest _)
               (org-relay-gcal-test--resp
                200 (org-relay-gcal-test--list-json
                     nil :next-page-token "forever")))))
           (err (should-error (org-relay-backend-pull loop-be nil)
                              :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :pagination-limit))
        (should (org-relay-test-calls-p (funcall loop-calls) :count 3))))))

;;; Section 5: Vanished-ID reconciliation and `:seen' cursor semantics

(ert-deftest org-relay-gcal-pull-reconciles-vanished-deleted-and-rescheduled ()
  "Vanished in-window IDs reconcile via GET while aged/out-of-window IDs make 0 GETs."
  (let* ((org-relay-gcal--timezone "UTC")
         (t-start (cdr (org-relay-test-time 2026 12 21 0 0)))
         (t-end (cdr (org-relay-test-time 2027 1 28 0 0)))
         (prior-cursor
          (list :calendar-id "primary"
                :event-types '("default" "outOfOffice" "fromGmail")
                :seen
                (list
                 ;; Ended exactly at window-start -> aged out, 0 GETs.
                 (list "ev-aged" (- t-start 3600) t-start)
                 ;; Starts exactly at window-end -> outside shrunk window, 0 GETs.
                 (list "ev-shrunk" t-end (+ t-end 3600))
                 ;; In-window vanished -> GET returns 404 -> :deleted-ids.
                 (list "ev-gone" (+ t-start 3600) (+ t-start 7200))
                 ;; In-window vanished -> GET returns active future event -> :items, not :seen.
                 (list "ev-moved" (+ t-start 7200) (+ t-start 10800))))))
    (pcase-let*
        ((`(,be . ,calls)
          (org-relay-gcal-test--mock-backend
           (lambda (_method path &rest _)
             (pcase path
               ("/calendars/primary/events"
                (org-relay-gcal-test--resp
                 200 (org-relay-gcal-test--list-json
                      (list (org-relay-gcal-test--event-obj
                             :id "ev-stay" :summary "Still here"
                             :start-dt "2026-12-28T10:00:00Z"
                             :end-dt "2026-12-28T11:00:00Z")))))
               ("/calendars/primary/events/ev-gone"
                (org-relay-gcal-test--resp
                 404 (org-relay-gcal-test--error-json 404 "Not Found")))
               ("/calendars/primary/events/ev-moved"
                (org-relay-gcal-test--resp
                 200 (org-relay-gcal-test--event-json
                      :id "ev-moved" :summary "Moved to March"
                      :start-dt "2027-03-10T10:00:00Z"
                      :end-dt "2027-03-10T11:00:00Z")))
               (_ (error "Unexpected path %s" path))))))
         (res (org-relay-backend-pull be prior-cursor))
         (next-seen (plist-get (plist-get res :next-cursor) :seen)))
      (should (equal (mapcar #'org-relay-item-remote-id (plist-get res :items))
                     '("ev-stay" "ev-moved")))
      (should (equal (plist-get res :deleted-ids) '("ev-gone")))
      ;; Only active events from events.list enter :seen (ev-moved excluded).
      (should (equal (mapcar #'car next-seen) '("ev-stay")))
      ;; Exactly 1 list + 2 GETs (0 GETs for ev-aged / ev-shrunk).
      (should (org-relay-test-calls-p (funcall calls)
                :count 3
                :nth '(0 :path "/calendars/primary/events")
                :nth '(1 :path "/calendars/primary/events/ev-gone")
                :nth '(2 :path "/calendars/primary/events/ev-moved"))))))

(ert-deftest org-relay-gcal-pull-cursor-validation-and-error-handling ()
  "Mismatched cursor skips reconciliation; item-error is dropped; source-error propagates."
  (let* ((org-relay-gcal--timezone "UTC")
         (in-s (cdr (org-relay-test-time 2026 12 28 10 0)))
         (in-e (cdr (org-relay-test-time 2026 12 28 11 0))))
    ;; Mismatched calendar-id or event-types -> 0 GETs.
    (dolist (bad-cursor
             (list nil
                   '(:calendar-id "other"
                     :event-types ("default" "outOfOffice" "fromGmail")
                     :seen (("v1" 1798452000 1798455600)))
                   '(:calendar-id "primary"
                     :event-types ("default")
                     :seen (("v1" 1798452000 1798455600)))
                   '(not-a-plist)))
      (pcase-let*
          ((`(,be . ,calls)
            (org-relay-gcal-test--mock-backend
             (lambda (&rest _)
               (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json nil))))))
        (org-relay-backend-pull be bad-cursor)
        (should (org-relay-test-calls-p (funcall calls) :count 1))))
    ;; Item error (400) on vanished GET is caught and dropped from :seen.
    (pcase-let*
        ((`(,be . ,_calls)
          (org-relay-gcal-test--mock-backend
           (lambda (_m path &rest _)
             (if (equal path "/calendars/primary/events")
                 (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json nil))
               (org-relay-gcal-test--resp
                400 (org-relay-gcal-test--error-json 400 "Bad id"))))))
         (cursor (list :calendar-id "primary"
                       :event-types '("default" "outOfOffice" "fromGmail")
                       :seen (list (list "bad-id" in-s in-e))))
         (res (org-relay-backend-pull be cursor)))
      (should (null (plist-get res :items)))
      (should (null (plist-get res :deleted-ids)))
      (should (null (plist-get (plist-get res :next-cursor) :seen))))
    ;; Source error (500) on vanished GET propagates out of pull.
    (pcase-let*
        ((`(,be . ,_calls)
          (org-relay-gcal-test--mock-backend
           (lambda (_m path &rest _)
             (if (equal path "/calendars/primary/events")
                 (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json nil))
               (org-relay-gcal-test--resp
                500 (org-relay-gcal-test--error-json 500 "Backend down"))))))
         (cursor (list :calendar-id "primary"
                       :event-types '("default" "outOfOffice" "fromGmail")
                       :seen (list (list "ev-1" in-s in-e)))))
      (should-error (org-relay-backend-pull be cursor)
                    :type 'org-relay-source-error))))

(ert-deftest org-relay-gcal-pull-reconcile-caps-25-gets-and-preserves-overflow ()
  "Pull caps vanished-ID reconciliation at 25 GETs and carries overflow to next pull."
  (let* ((org-relay-gcal--timezone "UTC")
         (in-s (cdr (org-relay-test-time 2026 12 28 10 0)))
         (in-e (cdr (org-relay-test-time 2026 12 28 11 0)))
         (all-ids (cl-loop for i from 1 to 30 collect (format "v%02d" i)))
         (cursor0 (list :calendar-id "primary"
                        :event-types '("default" "outOfOffice" "fromGmail")
                        :seen (mapcar (lambda (id) (list id in-s in-e))
                                      all-ids))))
    (pcase-let*
        ((`(,be . ,calls)
          (org-relay-gcal-test--mock-backend
           (lambda (_m path &rest _)
             (if (equal path "/calendars/primary/events")
                 (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json nil))
               (org-relay-gcal-test--resp
                404 (org-relay-gcal-test--error-json 404 "Not Found"))))))
         (r1 (org-relay-backend-pull be cursor0))
         (c1 (plist-get r1 :next-cursor))
         (r2 (org-relay-backend-pull be c1))
         (c2 (plist-get r2 :next-cursor)))
      (should (= (length (plist-get r1 :deleted-ids)) 25))
      (should (= (length (plist-get c1 :seen)) 5))
      (should (equal (mapcar #'car (plist-get c1 :seen))
                     '("v26" "v27" "v28" "v29" "v30")))
      (should (equal (plist-get r2 :deleted-ids)
                     '("v26" "v27" "v28" "v29" "v30")))
      (should (null (plist-get c2 :seen)))
      ;; Pull 1: 1 list + 25 gets; Pull 2: 1 list + 5 gets = 32 calls total.
      (should (org-relay-test-calls-p (funcall calls) :count 32)))))

;;; Section 6: `get', `create', `update', and `delete' wire contracts

(ert-deftest org-relay-gcal-get-handles-active-404-410-and-200-cancelled ()
  "Get returns `:not-found' on 404, 410, and HTTP 200 with `status == \"cancelled\"'."
  (pcase-let*
      ((`(,be . ,_calls)
        (org-relay-gcal-test--mock-backend
         (lambda (_m path &rest _)
           (pcase path
             ("/calendars/primary/events/ok"
              (org-relay-gcal-test--resp
               200 (org-relay-gcal-test--event-json
                    :id "ok" :etag "\"rev-1\"" :summary "Active"
                    :start-date "2026-12-28" :end-date "2026-12-29")))
             ("/calendars/primary/events/missing"
              (org-relay-gcal-test--resp 404 "{}"))
             ("/calendars/primary/events/gone"
              (org-relay-gcal-test--resp 410 "{}"))
             ("/calendars/primary/events/cancelled"
              (org-relay-gcal-test--resp
               200 (org-relay-gcal-test--event-json
                    :id "cancelled" :status "cancelled" :summary nil))))))))
    (should (org-relay-test-item-p (org-relay-backend-get be "ok")
              :remote-id "ok" :revision "\"rev-1\"" :title "Active"))
    (should (eq (org-relay-backend-get be "missing") :not-found))
    (should (eq (org-relay-backend-get be "gone") :not-found))
    (should (eq (org-relay-backend-get be "cancelled") :not-found))))

(ert-deftest org-relay-gcal-create-timed-all-day-and-validation ()
  "Create validates start/end, sends sendUpdates=none, and omits :null keys on POST."
  (pcase-let*
      ((`(,be . ,calls)
        (org-relay-gcal-test--mock-backend
         (lambda (_m _p _q _h _b json)
           (let ((s (gethash "start" json))
                 (e (gethash "end" json)))
             (org-relay-gcal-test--resp
              200 (org-relay-gcal-test--event-json
                   :id "new-1" :etag "\"e-new\""
                   :summary (gethash "summary" json)
                   :description (gethash "description" json)
                   :location (gethash "location" json)
                   :start-date (gethash "date" s)
                   :end-date (gethash "date" e)
                   :start-dt (gethash "dateTime" s)
                   :end-dt (gethash "dateTime" e))))))))
    ;; Validation failures make 0 HTTP calls.
    (let ((err-missing (should-error
                        (org-relay-backend-create
                         be (org-relay-item-create :title "No start"))
                        :type 'org-relay-item-error)))
      (should (eq (plist-get (cddr err-missing) :reason) :missing-start)))
    (dolist (bad (list (cons (org-relay-test-date "2026-12-28")
                             (org-relay-test-time 2026 12 28 10 0))
                       (cons (org-relay-test-time 2026 12 28 22 0)
                             (org-relay-test-time 2026 12 28 2 0))
                       (cons (org-relay-test-date "2026-12-29")
                             (org-relay-test-date "2026-12-28"))))
      (let ((err (should-error
                  (org-relay-backend-create
                   be (org-relay-item-create :title "Bad"
                                             :start (car bad) :end (cdr bad)))
                  :type 'org-relay-item-error)))
        (should (eq (plist-get (cddr err) :reason) :invalid-range))))
    (should (org-relay-test-calls-p (funcall calls) :count 0))
    ;; Timed create with nil end defaults to +3600s and omits nil description/location.
    (let ((saved-timed
           (org-relay-backend-create
            be (org-relay-item-create
                :title "Coffee"
                :start (org-relay-test-time 2026 12 28 15 0)
                :end nil))))
      (should (org-relay-test-item-p saved-timed
                :remote-id "new-1"
                :start (org-relay-test-time 2026 12 28 15 0)
                :end (org-relay-test-time 2026 12 28 16 0))))
    ;; All-day multi-day create sends exclusive end.date + location, never :null keys.
    (let ((saved-day
           (org-relay-backend-create
            be (org-relay-item-create
                :title "Offsite"
                :start (org-relay-test-date "2026-12-28")
                :end (org-relay-test-date "2026-12-30")
                :body "Bring badge"
                :extras '((location . "HQ"))))))
      (should (org-relay-test-item-p saved-day
                :start (org-relay-test-date "2026-12-28")
                :end (org-relay-test-date "2026-12-30")
                :body "Bring badge"))
      (should (equal (org-relay-item-field saved-day 'location) "HQ")))
    (let* ((recorded (funcall calls))
           (c0 (nth 0 recorded))
           (c1 (nth 1 recorded)))
      (should (org-relay-test-calls-p recorded
                :count 2
                :nth '(0 :method post
                         :path "/calendars/primary/events"
                         :query (("sendUpdates" . "none"))
                         :json-keys (:set ("summary" "start" "end")))
                :nth '(1 :method post
                         :path "/calendars/primary/events"
                         :query (("sendUpdates" . "none"))
                         :json-keys (:set ("summary" "start" "end"
                                           "description" "location")))))
      ;; POST never sends :null keys inside start/end.
      (should (equal (hash-table-keys (gethash "start" (plist-get c0 :json)))
                     '("dateTime")))
      (should (equal (hash-table-keys (gethash "start" (plist-get c1 :json)))
                     '("date")))
      (should (equal (gethash "date" (gethash "end" (plist-get c1 :json)))
                     "2026-12-31")))))

(ert-deftest org-relay-gcal-update-patch-etag-nulls-duration-and-short-circuit ()
  "Update handles empty short-circuit, If-Match, clear rules, :null switches, duration, 412/404."
  (pcase-let*
      ((mode :ok)
       (`(,be . ,calls)
        (org-relay-gcal-test--mock-backend
         (lambda (_m _p _q _h _b json)
           (pcase mode
             (:conflict (org-relay-gcal-test--resp 412 "{}"))
             (:not-found (org-relay-gcal-test--resp 404 "{}"))
             (:gone (org-relay-gcal-test--resp 410 "{}"))
             (:cancelled
              (org-relay-gcal-test--resp
               200 (org-relay-gcal-test--event-json
                    :id "e1" :status "cancelled" :summary nil)))
             (:ok
              (let ((s (gethash "start" json))
                    (e (gethash "end" json)))
                (org-relay-gcal-test--resp
                 200 (org-relay-gcal-test--event-json
                      :id "e1" :etag "\"v2\""
                      :summary (or (gethash "summary" json) "Sync")
                      :description (gethash "description" json)
                      :location (gethash "location" json)
                      :start-date (and s (not (eq (gethash "date" s) :null))
                                       (gethash "date" s))
                      :end-date (and e (not (eq (gethash "date" e) :null))
                                     (gethash "date" e))
                      :start-dt (and s (not (eq (gethash "dateTime" s) :null))
                                     (gethash "dateTime" s))
                      :end-dt (and e (not (eq (gethash "dateTime" e) :null))
                                   (gethash "dateTime" e))))))))))
       (remote-timed (org-relay-item-create
                      :remote-id "e1" :revision "\"v1\"" :title "Sync"
                      :start (org-relay-test-time 2026 12 28 10 0)
                      :end (org-relay-test-time 2026 12 28 10 45)
                      :body "Notes" :extras '((location . "Room A"))))
       (remote-allday (org-relay-item-create
                       :remote-id "e1" :revision "\"v1\"" :title "Holiday"
                       :start (org-relay-test-date "2026-12-28") :end nil)))
    ;; Empty payload short-circuits with 0 HTTP calls returning remote-item.
    (should (eq (org-relay-backend-update be remote-timed remote-timed nil)
                remote-timed))
    (should (eq (org-relay-backend-update be remote-timed remote-timed '(tags priority))
                remote-timed))
    ;; Validation failures on update make 0 HTTP calls.
    (let ((err-miss (should-error
                     (org-relay-backend-update
                      be (org-relay-item-create :remote-id "e1" :start nil)
                      remote-timed '(start))
                     :type 'org-relay-item-error))
          (err-rev (should-error
                    (org-relay-backend-update
                     be (org-relay-item-create
                         :remote-id "e1"
                         :start (org-relay-test-time 2026 12 28 22 0)
                         :end (org-relay-test-time 2026 12 28 2 0))
                     remote-timed '(start end))
                    :type 'org-relay-item-error)))
      (should (eq (plist-get (cddr err-miss) :reason) :missing-start))
      (should (eq (plist-get (cddr err-rev) :reason) :invalid-range)))
    (should (org-relay-test-calls-p (funcall calls) :count 0))
    ;; Clear body & location on PATCH -> explicit "" + verbatim If-Match.
    (let ((cleared (org-relay-item-create
                    :remote-id "e1" :title "Renamed" :body nil :extras nil)))
      (org-relay-backend-update be cleared remote-timed '(title body location)))
    ;; Timed duration preserved (45 min) when end is nil; includes "date": null.
    (let* ((resched (org-relay-item-create
                     :remote-id "e1" :title "Sync"
                     :start (org-relay-test-time 2026 12 28 14 0) :end nil))
           (saved (org-relay-backend-update be resched remote-timed '(start end))))
      (should (org-relay-test-item-p saved
                :start (org-relay-test-time 2026 12 28 14 0)
                :end (org-relay-test-time 2026 12 28 14 45))))
    ;; Timed -> all-day PATCH sends explicit dateTime:null and timeZone:null.
    (let ((to-day (org-relay-item-create
                   :remote-id "e1" :title "Sync"
                   :start (org-relay-test-date "2026-12-29") :end nil)))
      (org-relay-backend-update be to-day remote-timed '(start end)))
    ;; All-day -> timed with nil end defaults to +3600s and sends date:null.
    (let* ((to-time (org-relay-item-create
                     :remote-id "e1" :title "Holiday"
                     :start (org-relay-test-time 2026 12 29 9 0) :end nil))
           (saved (org-relay-backend-update be to-time remote-allday '(start))))
      (should (org-relay-test-item-p saved
                :start (org-relay-test-time 2026 12 29 9 0)
                :end (org-relay-test-time 2026 12 29 10 0))))
    (let* ((recorded (funcall calls))
           (c0 (nth 0 recorded))
           (c1 (nth 1 recorded))
           (c2 (nth 2 recorded))
           (c3 (nth 3 recorded)))
      (should (org-relay-test-calls-p recorded
                :count 4
                :nth '(0 :method patch
                         :path "/calendars/primary/events/e1"
                         :query (("sendUpdates" . "none"))
                         :if-match "\"v1\""
                         :json-keys (:set ("summary" "description" "location")))))
      (should (equal (gethash "description" (plist-get c0 :json)) ""))
      (should (equal (gethash "location" (plist-get c0 :json)) ""))
      (should (eq (gethash "date" (gethash "start" (plist-get c1 :json))) :null))
      (should (eq (gethash "date" (gethash "end" (plist-get c1 :json))) :null))
      (should (eq (gethash "dateTime" (gethash "start" (plist-get c2 :json))) :null))
      (should (eq (gethash "timeZone" (gethash "start" (plist-get c2 :json))) :null))
      (should (equal (gethash "date" (gethash "end" (plist-get c2 :json))) "2026-12-30"))
      (should (eq (gethash "date" (gethash "start" (plist-get c3 :json))) :null)))
    ;; Status mapping on PATCH: 412 -> :conflict; 404/410/200-cancelled -> :not-found.
    (let ((edited (org-relay-item-create :remote-id "e1" :title "Edit")))
      (setq mode :conflict)
      (should (eq (org-relay-backend-update be edited remote-timed '(title)) :conflict))
      (dolist (m '(:not-found :gone :cancelled))
        (setq mode m)
        (should (eq (org-relay-backend-update be edited remote-timed '(title))
                    :not-found))))))

(ert-deftest org-relay-gcal-delete-standalone-recurring-idempotent-and-412 ()
  "Delete inspects raw GET, cancels recurring instances via PATCH, deletes standalone via DELETE."
  (pcase-let*
      ((write-status 204)
       (`(,be . ,calls)
        (org-relay-gcal-test--mock-backend
         (lambda (method path _q _h _b json)
           (pcase (list method path)
             ('(get "/calendars/primary/events/solo")
              (org-relay-gcal-test--resp
               200 (org-relay-gcal-test--event-json
                    :id "solo" :start-date "2026-12-28" :end-date "2026-12-29")))
             ('(get "/calendars/primary/events/master_20261229T170000Z")
              (org-relay-gcal-test--resp
               200 (org-relay-gcal-test--event-json
                    :id "master_20261229T170000Z"
                    :recurring-event-id "master"
                    :start-dt "2026-12-29T17:00:00Z"
                    :end-dt "2026-12-29T18:00:00Z")))
             ('(get "/calendars/primary/events/already-404")
              (org-relay-gcal-test--resp 404 "{}"))
             ('(get "/calendars/primary/events/already-410")
              (org-relay-gcal-test--resp 410 "{}"))
             ('(get "/calendars/primary/events/already-cancelled")
              (org-relay-gcal-test--resp
               200 (org-relay-gcal-test--event-json
                    :id "already-cancelled" :status "cancelled" :summary nil)))
             ('(delete "/calendars/primary/events/solo")
              (org-relay-gcal-test--resp write-status))
             ('(patch "/calendars/primary/events/master_20261229T170000Z")
              (should (equal (gethash "status" json) "cancelled"))
              (org-relay-gcal-test--resp
               write-status
               (when (= write-status 200)
                 (org-relay-gcal-test--event-json
                  :id "master_20261229T170000Z" :status "cancelled")))))))))
    ;; Idempotent on 404, 410, and 200 cancelled (0 write calls).
    (should (eq (org-relay-backend-delete be "already-404") :ok))
    (should (eq (org-relay-backend-delete be "already-410") :ok))
    (should (eq (org-relay-backend-delete be "already-cancelled") :ok))
    ;; Standalone delete with revision sends DELETE + If-Match + sendUpdates=none.
    (should (eq (org-relay-backend-delete be "solo" "\"rev-solo\"") :ok))
    ;; Recurring instance cancel sends PATCH {"status":"cancelled"} + If-Match.
    (setq write-status 200)
    (should (eq (org-relay-backend-delete be "master_20261229T170000Z" "\"rev-rec\"") :ok))
    ;; 412 on DELETE and recurring PATCH -> org-relay-item-error :conflict.
    (setq write-status 412)
    (dolist (id '("solo" "master_20261229T170000Z"))
      (let ((err (should-error (org-relay-backend-delete be id "\"stale\"")
                               :type 'org-relay-item-error)))
        (should (eq (plist-get (cddr err) :reason) :conflict))))
    (should (org-relay-test-calls-p (funcall calls)
              :sequence '(get get get get delete get patch get delete get patch)
              :nth '(4 :method delete
                       :path "/calendars/primary/events/solo"
                       :query (("sendUpdates" . "none"))
                       :if-match "\"rev-solo\"")
              :nth '(6 :method patch
                       :path "/calendars/primary/events/master_20261229T170000Z"
                       :query (("sendUpdates" . "none"))
                       :if-match "\"rev-rec\""
                       :json-keys ("status")))))
  ;; Read-only backend fails fast with :unsupported and 0 HTTP calls.
  (pcase-let* ((`(,ro . ,ro-calls)
                (org-relay-gcal-test--mock-backend
                 (lambda (&rest _) (error "Should not call HTTP"))
                 :read-only t))
               (item (org-relay-item-create
                      :remote-id "e1" :title "X"
                      :start (org-relay-test-date "2026-12-28"))))
    (dolist (thunk (list (lambda () (org-relay-backend-create ro item))
                         (lambda () (org-relay-backend-update ro item item '(title)))
                         (lambda () (org-relay-backend-delete ro "e1"))))
      (let ((err (should-error (funcall thunk) :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :unsupported))))
    (should (org-relay-test-calls-p (funcall ro-calls) :count 0))))

;;; Section 7: Google JSON error parsing and HTTP error classification

(ert-deftest org-relay-gcal-http-error-classification-table ()
  "HTTP errors map accurately to source vs item errors and canonical reasons."
  (let ((resp-status 500)
        (resp-body ""))
    (pcase-let*
        ((`(,be . ,_calls)
          (org-relay-gcal-test--mock-backend
           (lambda (&rest _) (org-relay-gcal-test--resp resp-status resp-body))))
         (item (org-relay-item-create
                :remote-id "e1" :title "X"
                :start (org-relay-test-date "2026-12-28"))))
      ;; 401 -> source :auth.
      (setq resp-status 401
            resp-body (org-relay-gcal-test--error-json 401 "Invalid Credentials" "authError"))
      (let ((err (should-error (org-relay-backend-get be "e1")
                               :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :auth))
        (should (string-search "Invalid Credentials" (cadr err))))
      ;; 429 and all five 403 quota reasons -> source :rate-limited.
      (dolist (pair (list (cons 429 "rateLimitExceeded")
                          (cons 403 "rateLimitExceeded")
                          (cons 403 "userRateLimitExceeded")
                          (cons 403 "dailyLimitExceeded")
                          (cons 403 "quotaExceeded")
                          (cons 403 "calendarUsageLimitsExceeded")))
        (setq resp-status (car pair)
              resp-body (org-relay-gcal-test--error-json
                         (car pair) "Slow down" (cdr pair)))
        (let ((err (should-error (org-relay-backend-update be item item '(title))
                                 :type 'org-relay-source-error)))
          (should (eq (plist-get (cddr err) :reason) :rate-limited))
          (should (equal (plist-get (cddr err) :api-reason) (cdr pair)))))
      ;; Other 403 -> source :forbidden on pull/get, item :forbidden on create/update/delete.
      (setq resp-status 403
            resp-body (org-relay-gcal-test--error-json 403 "Forbidden" "forbidden"))
      (dolist (fn (list (lambda () (org-relay-backend-pull be nil))
                        (lambda () (org-relay-backend-get be "e1"))))
        (let ((err (should-error (funcall fn) :type 'org-relay-source-error)))
          (should (eq (plist-get (cddr err) :reason) :forbidden))))
      (dolist (fn (list (lambda () (org-relay-backend-create be item))
                        (lambda () (org-relay-backend-update be item item '(title)))
                        (lambda () (org-relay-backend-delete be "e1"))))
        (let ((err (should-error (funcall fn) :type 'org-relay-item-error)))
          (should (eq (plist-get (cddr err) :reason) :forbidden))))
      ;; 400 and 422 -> item :validation.
      (dolist (code '(400 422))
        (setq resp-status code
              resp-body (org-relay-gcal-test--error-json code "Invalid value" "invalid"))
        (let ((err (should-error (org-relay-backend-create be item)
                                 :type 'org-relay-item-error)))
          (should (eq (plist-get (cddr err) :reason) :validation))))
      ;; 5xx with non-JSON fallback -> source :server-error.
      (dolist (code '(500 502 503))
        (setq resp-status code
              resp-body "<html>Bad Gateway</html>")
        (let ((err (should-error (org-relay-backend-pull be nil)
                                 :type 'org-relay-source-error)))
          (should (eq (plist-get (cddr err) :reason) :server-error))
          (should (string-search "Bad Gateway" (cadr err)))))
      ;; Empty / non-object HTTP 200 on list -> source :invalid-json.
      (setq resp-status 200
            resp-body "")
      (let ((err (should-error (org-relay-backend-pull be nil)
                               :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :invalid-json))))))

;;; Section 8: End-to-end `org-relay-sync-source' integration journeys

(ert-deftest org-relay-gcal-e2e-import-aging-vanished-and-rescheduled ()
  "E2E sync covers declined skip, aging noop, vanished master deletion, and rescheduled move."
  (let* ((org-relay-gcal--timezone "UTC")
         (now (org-relay-gcal-test--utc-time 2026 12 28 12 0 0))
         (server (make-hash-table :test #'equal))
         (in-window-list '("ev-old" "ev-vanish" "ev-move" "ev-declined")))
    (puthash "ev-old"
             (org-relay-gcal-test--event-obj
              :id "ev-old" :etag "\"1\"" :summary "December Kickoff"
              :start-date "2026-12-22" :end-date "2026-12-23"
              :location "Main Hall"
              :hangout-link "https://meet.google.com/kickoff")
             server)
    (puthash "ev-vanish"
             (org-relay-gcal-test--event-obj
              :id "ev-vanish" :etag "\"1\"" :summary "Standup"
              :recurring-event-id "master-standup"
              :start-dt "2027-01-10T10:00:00Z" :end-dt "2027-01-10T10:30:00Z")
             server)
    (puthash "ev-move"
             (org-relay-gcal-test--event-obj
              :id "ev-move" :etag "\"1\"" :summary "Dentist"
              :start-date "2027-01-12" :end-date "2027-01-13")
             server)
    (puthash "ev-declined"
             (org-relay-gcal-test--event-obj
              :id "ev-declined" :etag "\"1\"" :summary "Optional Sync"
              :attendees '(((self . t) (responseStatus . "declined")))
              :start-date "2027-01-11" :end-date "2027-01-12")
             server)
    (pcase-let*
        ((`(,gcal-be . ,calls)
          (org-relay-gcal-test--mock-backend
           (lambda (_method path &rest _)
             (if (equal path "/calendars/primary/events")
                 (org-relay-gcal-test--resp
                  200 (org-relay-gcal-test--list-json
                       (delq nil (mapcar (lambda (id) (gethash id server))
                                         in-window-list))))
               (let* ((id (string-remove-prefix "/calendars/primary/events/" path))
                      (ev (gethash id server)))
                 (if ev
                     (org-relay-gcal-test--resp 200 (json-serialize ev))
                   (org-relay-gcal-test--resp 404 "{}")))))
           :now-fn (lambda () now))))
      (org-relay-test-with-scenario
          (:files '(("calendar.org" ""))
           :source-name 'gcal
           :backend gcal-be
           :remote-delete-policy :delete
           :owned-fields '(title start end body location conference-url)
           :map '(:properties ((location . "LOCATION")
                               (conference-url . "CONFERENCE_URL"))))
        (let ((cal (org-relay-test-vault-file vault "calendar.org")))
          (setf (org-relay-source-target source) cal)
          ;; Sync 1: imports 3 active events, skips declined invite.
          (let ((r1 (org-relay-sync-source 'gcal)))
            (should (org-relay-test-report-p r1
                      :source-name 'gcal
                      :clean t
                      :op-counts '(:import 3)
                      :applied-count 3)))
          (should (org-relay-test-heading-p (list cal :title "December Kickoff")
                    :todo nil
                    :scheduled "<2026-12-22 Tue>"
                    :prop '("LOCATION" . "Main Hall")
                    :prop '("CONFERENCE_URL" . "https://meet.google.com/kickoff")
                    :relay-ref "gcal/ev-old"))
          (should (org-relay-test-heading-p (list cal :title "Optional Sync")
                    :exists nil))
          ;; Advance time to 2027-01-05: ev-old (2026-12-22) ages behind window-start (2026-12-29).
          ;; Master of ev-vanish is deleted (no tombstone); ev-move is rescheduled to March.
          (setq now (org-relay-gcal-test--utc-time 2027 1 5 12 0 0)
                in-window-list '("ev-declined"))
          (remhash "ev-vanish" server)
          (puthash "ev-move"
                   (org-relay-gcal-test--event-obj
                    :id "ev-move" :etag "\"2\"" :summary "Dentist"
                    :start-date "2027-03-15" :end-date "2027-03-16")
                   server)
          (let ((r2 (org-relay-sync-source 'gcal)))
            (should (org-relay-test-report-p r2
                      :source-name 'gcal
                      :clean t
                      :op-counts '(:noop 1 :remote-deleted 1 :update 1)
                      :applied-count 2)))
          ;; ev-old stayed untouched with 0 GETs; ev-vanish deleted; ev-move updated.
          (should (org-relay-test-heading-p (list cal :title "December Kickoff")
                    :relay-ref "gcal/ev-old"))
          (should (org-relay-test-heading-p (list cal :title "Standup")
                    :exists nil))
          (should (org-relay-test-heading-p (list cal :title "Dentist")
                    :scheduled "<2027-03-15 Mon>"
                    :relay-ref "gcal/ev-move"))
          (let ((after-r2 (length (funcall calls))))
            ;; Sync 1: 1 list. Sync 2: 1 list + 2 GETs (ev-vanish, ev-move; 0 for ev-old).
            (should (= after-r2 4))
            ;; Sync 3: clean noop with ONLY 1 list call (0 GETs for ev-move or ev-old).
            (let ((r3 (org-relay-sync-source 'gcal)))
              (should (org-relay-test-report-p r3
                        :clean t
                        :op-counts '(:noop 2)
                        :applied-count 0)))
            (should (= (length (funcall calls)) 5))))))))

(ert-deftest org-relay-gcal-e2e-reschedule-duration-all-day-switch-and-412-retry ()
  "E2E sync covers C-c C-s duration preservation, all-day <-> timed PATCH, and 412 retry."
  (let* ((orig-tz (getenv "TZ"))
         (org-relay-gcal--timezone "UTC")
         (etag-seq 1)
         (fail-next-patch-412 nil)
         (ev (org-relay-gcal-test--event-obj
              :id "mtg-1" :etag "\"rev-1\"" :summary "1:1"
              :description "Agenda"
              :start-dt "2026-12-28T10:00:00Z"
              :end-dt "2026-12-28T10:30:00Z")))
    (unwind-protect
        (progn
          (set-time-zone-rule "UTC")
          (pcase-let*
              ((`(,gcal-be . ,calls)
                (org-relay-gcal-test--mock-backend
                 (lambda (method path _q headers _b json)
                   (pcase (list method path)
                     ('(get "/calendars/primary/events")
                      (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json (list ev))))
                     ('(get "/calendars/primary/events/mtg-1")
                      (org-relay-gcal-test--resp 200 (json-serialize ev)))
                     ('(patch "/calendars/primary/events/mtg-1")
                      (if fail-next-patch-412
                          (progn
                            (setq fail-next-patch-412 nil)
                            (puthash "description" "Remote note added" ev)
                            (setq etag-seq (1+ etag-seq))
                            (puthash "etag" (format "\"rev-%d\"" etag-seq) ev)
                            (org-relay-gcal-test--resp 412 "{}"))
                        (should (equal (cdr (assoc "If-Match" headers))
                                       (gethash "etag" ev)))
                        (maphash
                         (lambda (k v)
                           (if (member k '("start" "end"))
                               (let ((clean (make-hash-table :test #'equal)))
                                 (maphash (lambda (tk tv)
                                            (unless (eq tv :null)
                                              (puthash tk tv clean)))
                                          v)
                                 (puthash k clean ev))
                             (puthash k v ev)))
                         json)
                        (setq etag-seq (1+ etag-seq))
                        (puthash "etag" (format "\"rev-%d\"" etag-seq) ev)
                        (org-relay-gcal-test--resp 200 (json-serialize ev)))))))))
            (org-relay-test-with-scenario
                (:files '(("cal.org" ""))
                 :source-name 'gcal
                 :backend gcal-be)
              (let ((cal (org-relay-test-vault-file vault "cal.org")))
                (setf (org-relay-source-target source) cal)
                (cl-flet ((replace-in-cal (from to)
                            (with-current-buffer (find-file-noselect cal)
                              (goto-char (point-min))
                              (re-search-forward from)
                              (replace-match to)
                              (save-buffer))))
                  ;; Import 10:00-10:30 meeting.
                  (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                            :clean t :op-counts '(:import 1)))
                  (should (org-relay-test-heading-p (list cal :title "1:1")
                            :scheduled "<2026-12-28 Mon 10:00-10:30>"))
                  ;; Reschedule via C-c C-s (drops end time -> <2026-12-28 Mon 14:00>).
                  (replace-in-cal "<2026-12-28 Mon 10:00-10:30>" "<2026-12-28 Mon 14:00>")
                  (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                            :clean t :op-counts '(:update 1)))
                  ;; Backend preserved 30-min duration and core reconciled Org back to 14:00-14:30.
                  (should (org-relay-test-heading-p (list cal :title "1:1")
                            :scheduled "<2026-12-28 Mon 14:00-14:30>"))
                  ;; Convert timed -> all-day.
                  (replace-in-cal "<2026-12-28 Mon 14:00-14:30>" "<2026-12-29 Tue>")
                  (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                            :clean t :op-counts '(:update 1)))
                  (should (equal (gethash "date" (gethash "start" ev)) "2026-12-29"))
                  (should (equal (gethash "date" (gethash "end" ev)) "2026-12-30"))
                  ;; Convert all-day -> timed with concurrent 412 (remote added note -> retries cleanly).
                  (setq fail-next-patch-412 t)
                  (replace-in-cal "<2026-12-29 Tue>" "<2026-12-29 Tue 09:00-10:00>")
                  (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                            :clean t :op-counts '(:update 1)))
                  (should (org-relay-test-heading-p (list cal :title "1:1")
                            :scheduled "<2026-12-29 Tue 09:00-10:00>"
                            :body "Remote note added"))
                  ;; Verify PATCH count: 1 (reschedule) + 1 (to all-day) + 2 (412 + retry).
                  (should (org-relay-test-calls-p
                           (org-relay-test-calls-for (funcall calls) 'patch)
                           :count 4)))))))
      (set-time-zone-rule orig-tz))))

(ert-deftest org-relay-gcal-e2e-delete-at-point-and-read-only-guard ()
  "E2E delete-at-point handles standalone vs recurring; read-only blocks writes."
  (let* ((org-relay-gcal--timezone "UTC")
         (solo (org-relay-gcal-test--event-obj
                :id "solo-1" :summary "Lunch"
                :start-date "2026-12-28" :end-date "2026-12-29"))
         (rec (org-relay-gcal-test--event-obj
               :id "ser_20261229" :recurring-event-id "ser"
               :summary "Daily Standup"
               :start-date "2026-12-29" :end-date "2026-12-30")))
    (pcase-let*
        ((`(,rw-be . ,rw-calls)
          (org-relay-gcal-test--mock-backend
           (lambda (method path _q _h _b json)
             (pcase (list method path)
               ('(get "/calendars/primary/events")
                (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json (list solo rec))))
               ('(get "/calendars/primary/events/solo-1")
                (org-relay-gcal-test--resp 200 (json-serialize solo)))
               ('(get "/calendars/primary/events/ser_20261229")
                (org-relay-gcal-test--resp 200 (json-serialize rec)))
               ('(delete "/calendars/primary/events/solo-1")
                (org-relay-gcal-test--resp 204))
               ('(patch "/calendars/primary/events/ser_20261229")
                (should (equal (gethash "status" json) "cancelled"))
                (org-relay-gcal-test--resp
                 200 (org-relay-gcal-test--event-json
                      :id "ser_20261229" :status "cancelled"))))))))
      (org-relay-test-with-scenario
          (:files '(("cal.org" ""))
           :source-name 'gcal
           :backend rw-be)
        (let ((cal (org-relay-test-vault-file vault "cal.org")))
          (setf (org-relay-source-target source) cal)
          (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                    :clean t :op-counts '(:import 2)))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
            (with-current-buffer (find-file-noselect cal)
              (goto-char (point-min))
              (re-search-forward "^\\* Lunch")
              (should (eq (org-relay-delete-at-point) :ok))
              (re-search-forward "^\\* Daily Standup")
              (should (eq (org-relay-delete-at-point) :ok))))
          (should (org-relay-test-heading-p (list cal :title "Lunch") :relay-ref nil))
          (should (org-relay-test-heading-p (list cal :title "Daily Standup") :relay-ref nil))
          (should (org-relay-test-calls-p (funcall rw-calls)
                    :sequence '(get get delete get patch))))))
    ;; Read-only mode: skips local edits with warning; push-new and delete fail fast.
    (pcase-let*
        ((`(,ro-be . ,ro-calls)
          (org-relay-gcal-test--mock-backend
           (lambda (method path &rest _)
             (should (and (eq method 'get) (equal path "/calendars/primary/events")))
             (org-relay-gcal-test--resp 200 (org-relay-gcal-test--list-json (list solo))))
           :read-only t)))
      (org-relay-test-with-scenario
          (:files '(("cal.org" ""))
           :source-name 'gcal-ro
           :backend ro-be)
        (let ((cal (org-relay-test-vault-file vault "cal.org")))
          (setf (org-relay-source-target source) cal)
          (should (org-relay-test-report-p (org-relay-sync-source 'gcal-ro)
                    :clean t :op-counts '(:import 1)))
          (with-current-buffer (find-file-noselect cal)
            (goto-char (point-min))
            (re-search-forward "Lunch")
            (replace-match "Local Edit")
            (save-buffer))
          (let ((r2 (org-relay-sync-source 'gcal-ro)))
            (should (org-relay-test-report-p r2
                      :errors nil :op-counts '(:noop 1) :applied-count 0))
            (should (plist-get r2 :warnings)))
          (with-current-buffer (find-file-noselect cal)
            (goto-char (point-min))
            (re-search-forward "^\\* Local Edit")
            (should-error (org-relay-delete-at-point)
                          :type 'org-relay-source-error)
            (goto-char (point-max))
            (insert "\n* New Heading\nSCHEDULED: <2026-12-30 Wed>\n")
            (forward-line -2)
            (should-error (org-relay-push-new-at-point 'gcal-ro)
                          :type 'org-relay-source-error))
          (should (org-relay-test-calls-p (funcall ro-calls)
                    :none '(post patch delete))))))))

(ert-deftest org-relay-gcal-e2e-seen-overflow-converges-over-two-syncs ()
  "28 vanished in-window events converge cleanly across two consecutive sync runs."
  (let* ((org-relay-gcal--timezone "UTC")
         (present-p t)
         (events (cl-loop for i from 1 to 28
                          collect (org-relay-gcal-test--event-obj
                                   :id (format "bulk-%02d" i)
                                   :summary (format "Bulk %02d" i)
                                   :start-date "2026-12-28"
                                   :end-date "2026-12-29"))))
    (pcase-let*
        ((`(,gcal-be . ,_calls)
          (org-relay-gcal-test--mock-backend
           (lambda (_m path &rest _)
             (if (equal path "/calendars/primary/events")
                 (org-relay-gcal-test--resp
                  200 (org-relay-gcal-test--list-json (when present-p events)))
               (org-relay-gcal-test--resp 404 "{}"))))))
      (org-relay-test-with-scenario
          (:files '(("cal.org" ""))
           :source-name 'gcal
           :backend gcal-be
           :remote-delete-policy :delete)
        (setf (org-relay-source-target source)
              (org-relay-test-vault-file vault "cal.org"))
        (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                  :clean t :op-counts '(:import 28) :applied-count 28))
        (setq present-p nil)
        ;; Sync 2 reconciles first 25 vanished events and persists 3 overflow tuples.
        (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                  :clean t
                  :op-counts '(:remote-deleted 25 :noop 3)
                  :applied-count 25))
        ;; Sync 3 reconciles remaining 3 vanished events and empties :seen on disk.
        (should (org-relay-test-report-p (org-relay-sync-source 'gcal)
                  :clean t
                  :op-counts '(:remote-deleted 3)
                  :applied-count 3))
        (let* ((saved (with-temp-buffer
                        (insert-file-contents org-relay-cursor-file)
                        (read (current-buffer))))
               (gcal-cursor (alist-get 'gcal saved)))
          (should (equal gcal-cursor
                         '(:calendar-id "primary"
                           :event-types ("default" "outOfOffice" "fromGmail")
                           :seen nil))))))))

;;; Section 9: Gated real-`plz' adapter tests

(ert-deftest org-relay-gcal-plz-adapter-binary-utf8-and-bodyless ()
  "Real `plz' adapter encodes UTF-8 bytes with `:body-type binary' and skips body on GET."
  (skip-unless (require 'plz nil t))
  (let* ((captured nil)
         (payload-str "{\"summary\":\"Café\",\"description\":\"line1\\nline2\"}"))
    (cl-letf (((symbol-function 'plz)
               (lambda (method url &rest args)
                 (setq captured (list :method method :url url :args args))
                 (make-plz-response
                  :version 1.1
                  :status 200
                  :headers '((content-type . "application/json"))
                  :body "{\"id\":\"e1\",\"summary\":\"Café\"}"))))
      (let* ((resp (org-relay-gcal--plz-request
                    'patch
                    "https://www.googleapis.com/calendar/v3/calendars/primary/events/e1"
                    '(("Content-Type" . "application/json; charset=utf-8"))
                    payload-str))
             (args (plist-get captured :args))
             (sent-body (plist-get args :body)))
        (should (eq (plist-get args :as) 'response))
        (should (eq (plist-get args :then) 'sync))
        (should (eq (plist-get args :body-type) 'binary))
        (should-not (multibyte-string-p sent-body))
        (should (equal (decode-coding-string sent-body 'utf-8) payload-str))
        (should (equal (plist-get resp :status) 200)))
      ;; Body-less GET omits :body and :body-type.
      (org-relay-gcal--plz-request
       'get "https://www.googleapis.com/calendar/v3/calendars/primary/events/e1"
       nil nil)
      (let ((get-args (plist-get captured :args)))
        (should-not (plist-member get-args :body))
        (should-not (plist-member get-args :body-type))))))

(ert-deftest org-relay-gcal-plz-adapter-maps-http-and-curl-errors ()
  "Real `plz' adapter extracts HTTP errors and maps curl failures without token leakage."
  (skip-unless (require 'plz nil t))
  (let ((be (org-relay-gcal-create :token "ya29.plz-secret-tok"))
        (remote (org-relay-item-create
                 :remote-id "e1" :revision "\"old\"" :title "Sync"
                 :start (org-relay-test-date "2026-12-28"))))
    ;; HTTP 412 via plz-http-error -> :conflict on update.
    (cl-letf (((symbol-function 'plz)
               (lambda (&rest _)
                 (signal 'plz-http-error
                         (list "HTTP error"
                               (make-plz-error
                                :response (make-plz-response
                                           :status 412
                                           :headers nil
                                           :body "{\"error\":{\"code\":412,\"message\":\"Precondition Failed\"}}")))))))
      (should (eq (org-relay-backend-update
                   be (org-relay-item-create :remote-id "e1" :title "New")
                   remote '(title))
                  :conflict)))
    ;; Curl failure via plz-curl-error -> org-relay-source-error :transport, zero token leak.
    (cl-letf (((symbol-function 'plz)
               (lambda (&rest _)
                 (signal 'plz-curl-error
                         (list "Curl error"
                               (make-plz-error
                                :curl-error '(7 . "Failed to connect to host.")))))))
      (let ((err (should-error (org-relay-backend-get be "e1")
                               :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :transport))
        (should (equal (plist-get (cddr err) :curl-error)
                       '(7 . "Failed to connect to host.")))
        (should-not (string-search "ya29.plz-secret-tok"
                                   (prin1-to-string err)))))))

(provide 'org-relay-gcal-test)

;;; org-relay-gcal-test.el ends here
