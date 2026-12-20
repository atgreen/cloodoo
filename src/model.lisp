;;; model.lisp
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2026 Anthony Green <green@moxielogic.com>

(in-package #:cloodoo)

;;── Cryptographically Secure Random ────────────────────────────────────────────

(defun secure-random-bytes (n)
  "Return N cryptographically random bytes using ironclad's portable CSPRNG."
  (ironclad:random-data n))

(defun secure-random (limit)
  "Return a cryptographically random non-negative integer below LIMIT.
   Applies rejection sampling to avoid modulo bias."
  (let* ((byte-count (max 1 (ceiling (integer-length limit) 8)))
         (mask (1- (ash 1 (* byte-count 8)))))
    (loop
      (let* ((bytes (secure-random-bytes byte-count))
             (value (loop for byte across bytes
                          for shift from 0 by 8
                          sum (ash byte shift))))
        (let ((candidate (logand value mask)))
          (when (< candidate limit)
            (return candidate)))))))

;;── Constants ──────────────────────────────────────────────────────────────────

(defconstant +priority-high+ :high)
(defconstant +priority-medium+ :medium)
(defconstant +priority-low+ :low)

(defconstant +status-pending+ :pending)
(defconstant +status-in-progress+ :in-progress)
(defconstant +status-completed+ :completed)
(defconstant +status-waiting+ :waiting)
(defconstant +status-cancelled+ :cancelled)
(defconstant +status-deleted+ :deleted)

;;── TODO Class ─────────────────────────────────────────────────────────────────

(defclass todo ()
  ((id
    :initarg :id
    :accessor todo-id
    :type string
    :documentation "Unique identifier for the TODO.")
   (title
    :initarg :title
    :accessor todo-title
    :type string
    :documentation "Short description of the TODO.")
   (description
    :initarg :description
    :initform nil
    :accessor todo-description
    :type (or null string)
    :documentation "Optional longer notes.")
   (priority
    :initarg :priority
    :initform +priority-medium+
    :accessor todo-priority
    :type keyword
    :documentation "Priority level: :high, :medium, or :low.")
   (status
    :initarg :status
    :initform +status-pending+
    :accessor todo-status
    :type keyword
    :documentation "Status: :pending, :in-progress, or :completed.")
   (scheduled-date
    :initarg :scheduled-date
    :initform nil
    :accessor todo-scheduled-date
    :type (or null lt:timestamp)
    :documentation "Date when work on this task is scheduled to begin (SCHEDULED in org-mode).")
   (due-date
    :initarg :due-date
    :initform nil
    :accessor todo-due-date
    :type (or null lt:timestamp)
    :documentation "Date by which this task must be completed (DEADLINE in org-mode).")
   (tags
    :initarg :tags
    :initform nil
    :accessor todo-tags
    :type list
    :documentation "List of tag strings.")
   (location-info
    :initarg :location-info
    :initform nil
    :accessor todo-location-info
    :type (or null list)
    :documentation "Location/business info plist with :name :address :phone :map-url :website.")
   (url
    :initarg :url
    :initform nil
    :accessor todo-url
    :type (or null string)
    :documentation "URL associated with this TODO (e.g., email link).")
   (attachment-hashes
    :initarg :attachment-hashes
    :initform nil
    :accessor todo-attachment-hashes
    :type (or null list)
    :documentation "List of attachment hashes (SHA256) referencing attachments table.")
   (created-at
    :initarg :created-at
    :accessor todo-created-at
    :type lt:timestamp
    :documentation "Timestamp of creation.")
   (completed-at
    :initarg :completed-at
    :initform nil
    :accessor todo-completed-at
    :type (or null lt:timestamp)
    :documentation "Timestamp when completed.")
   (enriching-p
    :initarg :enriching-p
    :initform nil
    :accessor todo-enriching-p
    :type boolean
    :documentation "True if this TODO is currently being enriched by the LLM.")
   (device-id
    :initarg :device-id
    :initform nil
    :accessor todo-device-id
    :type (or null string)
    :documentation "UUID of the device that created/modified this TODO.")
   (repeat-interval
    :initarg :repeat-interval
    :initform nil
    :accessor todo-repeat-interval
    :type (or null integer)
    :documentation "Number of units between repetitions (e.g., 2 for every 2 days).")
   (repeat-unit
    :initarg :repeat-unit
    :initform nil
    :accessor todo-repeat-unit
    :type (or null keyword)
    :documentation "Unit for repetition: :day, :week, :month, :year."))
  (:documentation "A TODO item."))

(defun generate-id ()
  "Generate a unique ID from wall-clock time and CSPRNG randomness.
   internal-real-time is process-relative and RANDOM's state is baked into a
   dumped image, so neither is unique across process invocations; universal
   time plus a cryptographically random suffix is."
  (format nil "~A-~A"
          (get-universal-time)
          (secure-random 1000000000)))

(defun parse-tags (input)
  "Parse tags from INPUT, splitting on whitespace and commas.
   INPUT can be a string, a list of strings, or nil.
   Returns a flat list of non-empty tag strings."
  (cond
    ((null input) nil)
    ((stringp input)
     ;; Split string on whitespace and commas using regex
     (let ((result nil))
       (dolist (part (cl-ppcre:split "[\\s,]+" input))
         (when (> (length part) 0)
           (push part result)))
       (nreverse result)))
    ((listp input)
     ;; Process each element and flatten
     (let ((result nil))
       (dolist (item input)
         (dolist (tag (parse-tags item))
           (push tag result)))
       (nreverse result)))
    (t nil)))

(defun make-todo (title &key description priority scheduled-date due-date tags location-info url device-id repeat-interval repeat-unit)
  "Create a new TODO item with the given properties."
  (make-instance 'todo
                 :id (generate-id)
                 :title title
                 :description description
                 :priority (or priority +priority-medium+)
                 :scheduled-date scheduled-date
                 :due-date due-date
                 :tags tags
                 :location-info location-info
                 :url url
                 :device-id device-id
                 :repeat-interval repeat-interval
                 :repeat-unit repeat-unit
                 :created-at (lt:now)))

(defmethod print-object ((todo todo) stream)
  (print-unreadable-object (todo stream :type t :identity t)
    (format stream "~A [~A] ~A"
            (todo-id todo)
            (todo-priority todo)
            (todo-title todo))))

;;── Repeating Task Helpers ────────────────────────────────────────────────────

(defun calculate-next-occurrence (todo)
  "Calculate next scheduled date based on repeat interval and unit.
   Returns a timestamp for the next occurrence, or NIL if not a repeating task."
  (let ((interval (todo-repeat-interval todo))
        (unit (todo-repeat-unit todo)))
    (when (and interval unit (> interval 0))
      (let ((base (or (todo-scheduled-date todo) (lt:now))))
        (case unit
          (:day (lt:timestamp+ base interval :day))
          (:week (lt:timestamp+ base (* interval 7) :day))
          (:month (lt:timestamp+ base interval :month))
          (:year (lt:timestamp+ base interval :year))
          (otherwise nil))))))

(defun reschedule-to-next-occurrence (todo)
  "Move a repeating TODO to its next occurrence and reopen it, shifting any due
   date by the same interval.  Returns the new scheduled date, or NIL (leaving
   TODO untouched) if it does not repeat."
  (let ((next-date (calculate-next-occurrence todo)))
    (when next-date
      (setf (todo-scheduled-date todo) next-date)
      (when (todo-due-date todo)
        (let ((interval (todo-repeat-interval todo))
              (due (todo-due-date todo)))
          (setf (todo-due-date todo)
                (case (todo-repeat-unit todo)
                  (:day (lt:timestamp+ due interval :day))
                  (:week (lt:timestamp+ due (* interval 7) :day))
                  (:month (lt:timestamp+ due interval :month))
                  (:year (lt:timestamp+ due interval :year))
                  (otherwise due)))))
      (setf (todo-status todo) +status-pending+)
      (setf (todo-completed-at todo) nil))
    next-date))

;;── Sync Refresh Message ──────────────────────────────────────────────────────

(tui:defmessage sync-refresh-msg ()
  :print-name sync-refresh
  :documentation "Message sent to trigger a TUI redraw after sync data arrives.")

(tui:defmessage sync-reload-msg ()
  :print-name sync-reload
  :documentation "Message sent to trigger reloading todos from database in main thread.")
