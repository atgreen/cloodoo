;;; mcp.lisp
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2026 Anthony Green <green@moxielogic.com>

(in-package #:cloodoo)

;;── MCP Endpoint ───────────────────────────────────────────────────────────────
;;;
;;; A Model Context Protocol server over Streamable HTTP, so remote AI agents
;;; can read and edit a user's TODOs.  It lives on the sync server's HTTPS
;;; acceptor at POST /mcp.  Each request carries "Authorization: Bearer
;;; <token>"; the token names the user, and every tool is scoped to that user.
;;; Writes are broadcast to the user's connected devices like any sync change.
;;;
;;; The server is stateless: no sessions, and replies are plain JSON (never an
;;; SSE stream).

;;── API Tokens ─────────────────────────────────────────────────────────────────

(defun hash-api-token (token)
  "Hex SHA-256 of TOKEN.  Only this hash is ever stored."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    :sha256 (flexi-streams:string-to-octets token :external-format :utf-8))))

(defun generate-api-token ()
  "A fresh random API token: \"cld_\" followed by 256 random bits in hex."
  (format nil "cld_~(~{~2,'0x~}~)" (coerce (secure-random-bytes 32) 'list)))

(defun create-api-token (user-id &key name)
  "Create an API token for USER-ID.  Returns the plaintext token (shown once,
   never stored) and the token's id."
  (let ((token (generate-api-token)))
    (values token (db-create-api-token (hash-api-token token) user-id :name name))))

(defun api-token-user (token)
  "The user id that live TOKEN belongs to, or NIL."
  (when (and (stringp token) (plusp (length token)))
    (db-api-token-user (hash-api-token token))))

(defun revoke-api-token (id)
  "Revoke API token ID.  Returns T if a live token was revoked."
  (db-revoke-api-token id))

(defun bearer-token (authorization)
  "The token in an \"Authorization: Bearer <token>\" header value, or NIL."
  (when (stringp authorization)
    (let ((parts (str:split-omit-nulls #\Space (str:trim authorization))))
      (when (and (= 2 (length parts))
                 (string-equal "Bearer" (first parts)))
        (second parts)))))

;;── JSON Helpers ───────────────────────────────────────────────────────────────

(defun json-object (&rest keys-and-values)
  "A JSON object (hash table) from alternating string keys and values."
  (let ((object (make-hash-table :test #'equal)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key object) value))
    object))

(defun json-or-null (value)
  "VALUE, or JSON null when VALUE is NIL."
  (or value 'null))

(defun format-date (timestamp)
  "TIMESTAMP as a YYYY-MM-DD string in UTC (how cloodoo stores calendar dates)."
  (when timestamp
    (lt:format-timestring nil timestamp
                          :format '((:year 4) #\- (:month 2) #\- (:day 2))
                          :timezone lt:+utc-zone+)))

(defun keyword-json (keyword)
  "A status, priority or unit KEYWORD as its lowercase JSON string."
  (string-downcase (symbol-name keyword)))

(defun todo-json (todo)
  "TODO as a JSON object for MCP clients."
  (let ((location (todo-location-info todo)))
    (json-object
     "id" (todo-id todo)
     "title" (todo-title todo)
     "description" (json-or-null (todo-description todo))
     "priority" (keyword-json (todo-priority todo))
     "status" (keyword-json (todo-status todo))
     "scheduled_date" (json-or-null (format-date (todo-scheduled-date todo)))
     "due_date" (json-or-null (format-date (todo-due-date todo)))
     "tags" (coerce (todo-tags todo) 'vector)
     "url" (json-or-null (todo-url todo))
     "repeat" (if (todo-repeat-interval todo)
                  (json-object "interval" (todo-repeat-interval todo)
                               "unit" (keyword-json (todo-repeat-unit todo)))
                  'null)
     "location" (if location
                    (json-object "name" (json-or-null (getf location :name))
                                 "address" (json-or-null (getf location :address))
                                 "phone" (json-or-null (getf location :phone))
                                 "website" (json-or-null (getf location :website)))
                    'null)
     "created_at" (lt:format-rfc3339-timestring nil (todo-created-at todo))
     "completed_at" (json-or-null (and (todo-completed-at todo)
                                       (lt:format-rfc3339-timestring
                                        nil (todo-completed-at todo)))))))

;;── Tool Arguments ─────────────────────────────────────────────────────────────

(define-condition mcp-tool-error (error)
  ((message :initarg :message :reader mcp-tool-error-message))
  (:report (lambda (condition stream)
             (write-string (mcp-tool-error-message condition) stream)))
  (:documentation "A tool call the agent should fix: bad arguments or an unknown TODO."))

(defun tool-error (format-control &rest format-arguments)
  "Fail the current tool call with a message the agent will see."
  (error 'mcp-tool-error :message (apply #'format nil format-control format-arguments)))

(defun argument (arguments key)
  "The value of KEY in ARGUMENTS and whether it was supplied.  JSON null and
   the empty string count as supplied-but-empty (NIL), which clears a field."
  (multiple-value-bind (value present) (gethash key arguments)
    (values (if (or (eql value 'null) (equal value "")) nil value)
            present)))

(defun string-argument (arguments key &key required)
  "KEY's value as a string (or NIL), failing if it is some other type."
  (let ((value (argument arguments key)))
    (cond ((stringp value) value)
          ((and (null value) required) (tool-error "'~A' is required." key))
          ((null value) nil)
          (t (tool-error "'~A' must be a string." key)))))

(defun enum-argument (arguments key choices)
  "KEY's value as a keyword, failing unless it is one of the string CHOICES."
  (let ((value (string-argument arguments key)))
    (when value
      (unless (member value choices :test #'string-equal)
        (tool-error "'~A' must be one of: ~{~A~^, ~}." key choices))
      (intern (string-upcase value) :keyword))))

(defun date-argument (arguments key)
  "KEY's value parsed as a date: YYYY-MM-DD, RFC 3339, or a word such as
   \"today\", \"tomorrow\" or \"friday\"."
  (let ((value (string-argument arguments key)))
    (when value
      (or (if (> (length value) 10)
              (ignore-errors (lt:parse-timestring value))
              (parse-due-date value))
          (tool-error "'~A' is not a date I understand: ~S.  Use YYYY-MM-DD." key value)))))

(defun tags-argument (arguments key)
  "KEY's value as a list of tag strings."
  (let ((value (argument arguments key)))
    (when (and value (not (and (vectorp value) (not (stringp value)) (every #'stringp value))))
      (tool-error "'~A' must be an array of strings." key))
    (remove-duplicates (remove "" (map 'list #'str:trim value) :test #'string=)
                       :test #'string-equal :from-end t)))

(defun limit-argument (arguments key default)
  "KEY's value as a positive integer, or DEFAULT."
  (let ((value (argument arguments key)))
    (cond ((null value) default)
          ((and (integerp value) (plusp value)) value)
          (t (tool-error "'~A' must be a positive integer." key)))))

;;── Reading and Writing a User's TODOs ─────────────────────────────────────────

(defun find-user-todo (user-id todo-id)
  "USER-ID's TODO with TODO-ID, failing the tool call if there is none."
  (or (and (stringp todo-id) (first (db-load-user-todos user-id :todo-id todo-id)))
      (tool-error "No TODO with id ~S." todo-id)))

(defun store-user-todo (user-id todo)
  "Save TODO for USER-ID and push it to the user's connected devices."
  (let ((timestamp (now-iso)))
    (unless (db-save-todo todo :valid-from timestamp :user-id user-id)
      (tool-error "TODO ~A changed on another device just now; read it again and retry."
                  (todo-id todo)))
    (broadcast-change (make-sync-upsert-message-with-timestamp (get-device-id) todo timestamp)
                      nil user-id)
    todo))

(defparameter *open-statuses* '(:pending :in-progress :waiting)
  "Statuses of TODOs that still need doing.")

(defparameter *status-names* '("pending" "in-progress" "waiting" "completed" "cancelled")
  "Statuses an agent may set or filter by.")

(defparameter *priority-names* '("high" "medium" "low"))

(defparameter *repeat-unit-names* '("day" "week" "month" "year"))

(defun status-filter (name)
  "A predicate on TODO status for the list_todos STATUS argument NAME."
  (cond ((or (null name) (string-equal name "open"))
         (lambda (status) (member status *open-statuses*)))
        ((string-equal name "all")
         (lambda (status) (not (eql status :deleted))))
        ((member name *status-names* :test #'string-equal)
         (let ((wanted (intern (string-upcase name) :keyword)))
           (lambda (status) (eql status wanted))))
        (t (tool-error "'status' must be one of: open, all, ~{~A~^, ~}." *status-names*))))

(defun todo-matches-text-p (todo text)
  "True if TEXT occurs, ignoring case, in TODO's title or description."
  (or (search text (todo-title todo) :test #'char-equal)
      (and (todo-description todo)
           (search text (todo-description todo) :test #'char-equal))))

(defun apply-repeat-arguments (todo arguments)
  "Set TODO's repetition from the repeat_interval and repeat_unit ARGUMENTS."
  (multiple-value-bind (interval interval-given) (argument arguments "repeat_interval")
    (let ((unit (enum-argument arguments "repeat_unit" *repeat-unit-names*)))
      (when interval-given
        (unless (or (null interval) (and (integerp interval) (plusp interval)))
          (tool-error "'repeat_interval' must be a positive integer, or null to stop repeating."))
        (setf (todo-repeat-interval todo) interval)
        (unless interval (setf (todo-repeat-unit todo) nil)))
      (when unit (setf (todo-repeat-unit todo) unit))
      (when (and (todo-repeat-interval todo) (null (todo-repeat-unit todo)))
        (tool-error "'repeat_unit' is required with 'repeat_interval'.")))))

;;── Tools ──────────────────────────────────────────────────────────────────────

(defun tool-list-todos (arguments user-id)
  "List USER-ID's TODOs filtered by status, tag and text."
  (let* ((wanted-status (status-filter (string-argument arguments "status")))
         (tag (string-argument arguments "tag"))
         (text (string-argument arguments "query"))
         (limit (limit-argument arguments "limit" 100))
         (matches (remove-if-not
                   (lambda (todo)
                     (and (funcall wanted-status (todo-status todo))
                          (or (null tag) (member tag (todo-tags todo) :test #'string-equal))
                          (or (null text) (todo-matches-text-p todo text))))
                   (db-load-user-todos user-id))))
    (json-object "todos" (map 'vector #'todo-json (subseq matches 0 (min limit (length matches))))
                 "total_matching" (length matches))))

(defun tool-get-todo (arguments user-id)
  "One of USER-ID's TODOs by id."
  (todo-json (find-user-todo user-id (string-argument arguments "id" :required t))))

(defun tool-add-todo (arguments user-id)
  "Create a TODO for USER-ID."
  (let ((todo (make-todo (str:trim (string-argument arguments "title" :required t))
                         :description (string-argument arguments "description")
                         :priority (enum-argument arguments "priority" *priority-names*)
                         :scheduled-date (date-argument arguments "scheduled_date")
                         :due-date (date-argument arguments "due_date")
                         :tags (tags-argument arguments "tags")
                         :url (string-argument arguments "url")
                         :device-id (get-device-id))))
    (apply-repeat-arguments todo arguments)
    (todo-json (store-user-todo user-id todo))))

(defun tool-update-todo (arguments user-id)
  "Change the given fields of one of USER-ID's TODOs."
  (let ((todo (find-user-todo user-id (string-argument arguments "id" :required t))))
    (flet ((given-p (key) (nth-value 1 (gethash key arguments))))
      (when (given-p "title")
        (setf (todo-title todo) (str:trim (string-argument arguments "title" :required t))))
      (when (given-p "description")
        (setf (todo-description todo) (string-argument arguments "description")))
      (when (given-p "priority")
        (setf (todo-priority todo)
              (or (enum-argument arguments "priority" *priority-names*) +priority-medium+)))
      (when (given-p "status")
        (let ((status (or (enum-argument arguments "status" *status-names*)
                          (tool-error "'status' cannot be empty."))))
          (setf (todo-completed-at todo)
                (when (member status '(:completed :cancelled))
                  (or (todo-completed-at todo) (lt:now)))
                (todo-status todo) status)))
      (when (given-p "scheduled_date")
        (setf (todo-scheduled-date todo) (date-argument arguments "scheduled_date")))
      (when (given-p "due_date")
        (setf (todo-due-date todo) (date-argument arguments "due_date")))
      (when (given-p "tags")
        (setf (todo-tags todo) (tags-argument arguments "tags")))
      (when (given-p "url")
        (setf (todo-url todo) (string-argument arguments "url"))))
    (apply-repeat-arguments todo arguments)
    (todo-json (store-user-todo user-id todo))))

(defun tool-complete-todo (arguments user-id)
  "Complete one of USER-ID's TODOs, or advance it if it repeats."
  (let ((todo (find-user-todo user-id (string-argument arguments "id" :required t))))
    (unless (reschedule-to-next-occurrence todo)
      (setf (todo-status todo) +status-completed+
            (todo-completed-at todo) (lt:now)))
    (todo-json (store-user-todo user-id todo))))

(defun tool-delete-todo (arguments user-id)
  "Move one of USER-ID's TODOs to the trash, as the TUI does."
  (let ((todo (find-user-todo user-id (string-argument arguments "id" :required t))))
    (setf (todo-status todo) +status-deleted+
          (todo-completed-at todo) (lt:now))
    (store-user-todo user-id todo)
    (json-object "deleted" (todo-id todo))))

;;── List Tools ─────────────────────────────────────────────────────────────────
;;;
;;; User-defined lists (Groceries, Movies, ...).  List ids are not unique
;;; across users (everyone's Groceries list is "groceries"), so every lookup
;;; here goes through the user-scoped loaders.

(defun boolean-argument (arguments key default)
  "KEY's value as a boolean, or DEFAULT when it is absent or null."
  (multiple-value-bind (value present) (gethash key arguments)
    (cond ((or (not present) (eql value 'null)) default)
          ((member value '(t nil)) value)
          (t (tool-error "'~A' must be true or false." key)))))

(defun list-item-json (item)
  "List ITEM as a JSON object for MCP clients."
  (json-object "id" (list-item-id item)
               "list_id" (list-item-list-id item)
               "title" (list-item-title item)
               "section" (json-or-null (list-item-section item))
               "checked" (list-item-checked item)
               "notes" (json-or-null (list-item-notes item))))

(defun list-json (list-def items)
  "LIST-DEF as a JSON object, with item counts from its ITEMS."
  (json-object "id" (list-def-id list-def)
               "name" (list-def-name list-def)
               "description" (json-or-null (list-def-description list-def))
               "sections" (coerce (list-def-sections list-def) 'vector)
               "open_items" (count nil items :key #'list-item-checked)
               "total_items" (length items)))

(defun user-lists (user-id)
  "USER-ID's lists, creating the built-in Groceries list if it is missing."
  (ensure-default-lists :user-id user-id)
  (db-load-user-lists user-id))

(defun find-user-list (user-id reference)
  "USER-ID's list whose id or name (ignoring case) is REFERENCE."
  (let ((lists (user-lists user-id)))
    (or (find reference lists :key #'list-def-id :test #'equal)
        (find reference lists :key #'list-def-name :test #'string-equal)
        (tool-error "No list named ~S. Lists: ~{~A~^, ~}."
                    reference (mapcar #'list-def-name lists)))))

(defun find-user-list-item (user-id item-id)
  "USER-ID's list item with ITEM-ID, failing the tool call if there is none."
  (or (and (stringp item-id) (first (db-load-user-list-items user-id :item-id item-id)))
      (tool-error "No list item with id ~S." item-id)))

(defun canonical-section (list-def section)
  "SECTION spelled as LIST-DEF spells it, if it names one of the list's sections."
  (when section
    (or (find section (list-def-sections list-def) :test #'string-equal)
        (str:trim section))))

(defvar *list-sorter* 'suggest-list-sections
  "Function of (titles list-def) returning the section cloodoo's LLM picks for
   each title, or NIL when it can't.  Tests rebind it to avoid the network.")

(defun sort-into-sections (list-def titles)
  "The section cloodoo's LLM picks for each of TITLES on LIST-DEF, spelled as
   the list spells it (NIL where none fits), or NIL when the list has no
   sections or the LLM is unavailable."
  (let ((sections (list-def-sections list-def)))
    (when (and sections titles)
      (let ((picked (funcall *list-sorter* titles list-def)))
        (when (= (length picked) (length titles))
          (mapcar (lambda (section)
                    (and section (find section sections :test #'string-equal)))
                  picked))))))

(defun store-user-list-item (user-id item)
  "Save list ITEM for USER-ID and push it to the user's connected devices."
  (unless (let ((*suppress-change-notifications* t))
            (db-save-list-item item :user-id user-id))
    (tool-error "Could not save the item; its list may have just been deleted."))
  (broadcast-list-change (make-sync-list-item-upsert-message (get-device-id) item) nil user-id)
  item)

(defun tool-list-lists (arguments user-id)
  "USER-ID's lists with their sections and item counts."
  (declare (ignore arguments))
  (let ((items (db-load-user-list-items user-id)))
    (json-object "lists"
                 (map 'vector
                      (lambda (list-def)
                        (list-json list-def
                                   (remove (list-def-id list-def) items
                                           :key #'list-item-list-id :test-not #'equal)))
                      (user-lists user-id)))))

(defun tool-get-list (arguments user-id)
  "One of USER-ID's lists with its items."
  (let* ((list-def (find-user-list user-id (string-argument arguments "list" :required t)))
         (items (db-load-user-list-items user-id :list-id (list-def-id list-def)))
         (shown (if (boolean-argument arguments "include_checked" t)
                    items
                    (remove t items :key #'list-item-checked))))
    (json-object "list" (list-json list-def items)
                 "items" (map 'vector #'list-item-json shown))))

(defun tool-add-list-item (arguments user-id)
  "Put an item on one of USER-ID's lists.  An item with the same title is
   reused (and unchecked) rather than duplicated."
  (let* ((list-def (find-user-list user-id (string-argument arguments "list" :required t)))
         (title (str:trim (string-argument arguments "title" :required t)))
         (suggested (canonical-section list-def (string-argument arguments "section")))
         (notes (string-argument arguments "notes"))
         (existing (find title (db-load-user-list-items user-id :list-id (list-def-id list-def))
                         :key #'list-item-title :test #'string-equal)))
    (flet ((section-for (current)
             ;; cloodoo's LLM decides; the caller's section is the fallback.
             (or (first (sort-into-sections list-def (list title)))
                 suggested
                 current)))
      (cond ((and existing (not (list-item-checked existing)))
             (let ((result (list-item-json existing)))
               (setf (gethash "already_on_list" result) t)
               result))
            (existing
             (setf (list-item-checked existing) nil
                   (list-item-section existing) (or (list-item-section existing)
                                                    (section-for nil)))
             (when notes (setf (list-item-notes existing) notes))
             (list-item-json (store-user-list-item user-id existing)))
            (t
             (list-item-json
              (store-user-list-item user-id (make-list-item (list-def-id list-def) title
                                                            :section (section-for nil)
                                                            :notes notes
                                                            :device-id (get-device-id)))))))))

(defparameter *sort-batch-size* 40
  "How many items one LLM call sorts.")

(defun tool-sort-list (arguments user-id)
  "Re-sort every item on one of USER-ID's lists into the section cloodoo's LLM picks."
  (let* ((list-def (find-user-list user-id (string-argument arguments "list" :required t)))
         (items (db-load-user-list-items user-id :list-id (list-def-id list-def)))
         (moved '()))
    (unless (list-def-sections list-def)
      (tool-error "~A has no sections to sort into." (list-def-name list-def)))
    (loop for batch on items by (lambda (rest) (nthcdr *sort-batch-size* rest))
          for chunk = (subseq batch 0 (min *sort-batch-size* (length batch)))
          for sections = (sort-into-sections list-def (mapcar #'list-item-title chunk))
          do (unless sections
               (tool-error "cloodoo's LLM could not sort the list~@[; ~D item~:P were moved before it failed~]."
                           (and moved (length moved))))
             (loop for item in chunk
                   for section in sections
                   unless (or (null section)
                              (equal section (list-item-section item)))
                     do (push (json-object "id" (list-item-id item)
                                           "title" (list-item-title item)
                                           "from" (json-or-null (list-item-section item))
                                           "to" section)
                              moved)
                        (setf (list-item-section item) section)
                        (store-user-list-item user-id item)))
    (json-object "list" (list-def-name list-def)
                 "items" (length items)
                 "moved" (coerce (nreverse moved) 'vector))))

(defun tool-update-list-item (arguments user-id)
  "Check, uncheck or edit one of USER-ID's list items."
  (let ((item (find-user-list-item user-id (string-argument arguments "id" :required t))))
    (flet ((given-p (key) (nth-value 1 (gethash key arguments))))
      (when (given-p "title")
        (setf (list-item-title item) (str:trim (string-argument arguments "title" :required t))))
      (when (given-p "section")
        (setf (list-item-section item)
              (canonical-section (find-user-list user-id (list-item-list-id item))
                                 (string-argument arguments "section"))))
      (when (given-p "notes")
        (setf (list-item-notes item) (string-argument arguments "notes")))
      (when (given-p "checked")
        (setf (list-item-checked item)
              (boolean-argument arguments "checked" (list-item-checked item)))))
    (list-item-json (store-user-list-item user-id item))))

(defun tool-remove-list-item (arguments user-id)
  "Take an item off one of USER-ID's lists."
  (let ((item (find-user-list-item user-id (string-argument arguments "id" :required t))))
    (let ((*suppress-change-notifications* t))
      (db-delete-list-item (list-item-id item) :user-id user-id))
    (broadcast-list-change (make-sync-list-item-delete-message (get-device-id) (list-item-id item))
                           nil user-id)
    (json-object "removed" (list-item-id item))))

(defun string-schema (description &optional choices)
  "A JSON Schema string, limited to CHOICES when given."
  (if choices
      (json-object "type" "string" "description" description
                   "enum" (coerce choices 'vector))
      (json-object "type" "string" "description" description)))

(defun object-schema (required &rest properties)
  "A JSON Schema object with PROPERTIES (alternating names and schemas)."
  (json-object "type" "object"
               "properties" (apply #'json-object properties)
               "required" (coerce required 'vector)
               "additionalProperties" nil))

(defparameter *date-help*
  "Date as YYYY-MM-DD (also accepts today, tomorrow or a weekday name).")

(defun todo-field-schemas ()
  "Schemas for the TODO fields shared by add_todo and update_todo."
  (list "description" (string-schema "Longer notes.")
        "priority" (string-schema "Priority." *priority-names*)
        "scheduled_date" (string-schema (format nil "When to start. ~A" *date-help*))
        "due_date" (string-schema (format nil "Deadline. ~A" *date-help*))
        "tags" (json-object "type" "array" "items" (json-object "type" "string")
                            "description" "Tags, e.g. [\"work\", \"errand\"].")
        "url" (string-schema "A related link.")
        "repeat_interval" (json-object "type" "integer" "minimum" 1
                                       "description" "Repeat every N units (with repeat_unit).")
        "repeat_unit" (string-schema "Unit for repeat_interval." *repeat-unit-names*)))

(defun id-schema ()
  "The JSON Schema for a TODO id argument."
  (string-schema "The TODO's id, from list_todos."))

(defun mcp-tools ()
  "Every tool as (name description input-schema handler)."
  (list
   (list "list_todos"
         "List the user's TODOs, newest first. By default only open ones (pending, in-progress, waiting)."
         (object-schema '()
                        "status" (string-schema "Which TODOs: open (default), all, or one status."
                                                (list* "open" "all" *status-names*))
                        "tag" (string-schema "Only TODOs with this tag.")
                        "query" (string-schema "Only TODOs whose title or description contains this text.")
                        "limit" (json-object "type" "integer" "minimum" 1
                                             "description" "Maximum TODOs to return (default 100)."))
         #'tool-list-todos)
   (list "get_todo" "Get one TODO by id."
         (object-schema '("id") "id" (id-schema))
         #'tool-get-todo)
   (list "add_todo" "Add a TODO. It syncs to the user's devices right away."
         (apply #'object-schema '("title") "title" (string-schema "Short summary of the task.")
                (todo-field-schemas))
         #'tool-add-todo)
   (list "update_todo"
         "Change a TODO. Only the fields given change; pass null or \"\" to clear a field."
         (apply #'object-schema '("id") "id" (id-schema)
                "title" (string-schema "Short summary of the task.")
                "status" (string-schema "Status." *status-names*)
                (todo-field-schemas))
         #'tool-update-todo)
   (list "complete_todo"
         "Mark a TODO done. A repeating TODO is instead moved to its next occurrence."
         (object-schema '("id") "id" (id-schema))
         #'tool-complete-todo)
   (list "delete_todo" "Delete a TODO. It goes to the trash, where the user can restore it."
         (object-schema '("id") "id" (id-schema))
         #'tool-delete-todo)
   (list "list_lists"
         "List the user's lists (Groceries and any others they made), with sections and item counts."
         (object-schema '())
         #'tool-list-lists)
   (list "get_list" "Get a list's items, ordered by section."
         (object-schema '("list")
                        "list" (list-reference-schema)
                        "include_checked" (json-object "type" "boolean"
                                                       "description" "Include checked-off items (default true)."))
         #'tool-get-list)
   (list "add_list_item"
         (str:concat "Put an item on a list. cloodoo sorts it into the list's sections itself. "
                     "If an item with the same title is there already, it is reused (and unchecked if it was checked).")
         (object-schema '("list" "title")
                        "list" (list-reference-schema)
                        "title" (string-schema "The item, e.g. \"Milk (2%)\".")
                        "section" (string-schema "Usually leave this out: cloodoo picks the section. Used only when cloodoo can't.")
                        "notes" (string-schema "Optional notes."))
         #'tool-add-list-item)
   (list "update_list_item"
         "Check off, uncheck or edit a list item. Only the fields given change."
         (object-schema '("id")
                        "id" (string-schema "The item's id, from get_list.")
                        "checked" (json-object "type" "boolean" "description" "Checked off or not.")
                        "title" (string-schema "New text for the item.")
                        "section" (string-schema "New section; null or \"\" clears it.")
                        "notes" (string-schema "New notes; null or \"\" clears them."))
         #'tool-update-list-item)
   (list "sort_list"
         "Re-sort every item on a list into the section cloodoo picks. Returns the items that moved."
         (object-schema '("list") "list" (list-reference-schema))
         #'tool-sort-list)
   (list "remove_list_item" "Take an item off its list."
         (object-schema '("id") "id" (string-schema "The item's id, from get_list."))
         #'tool-remove-list-item)))

(defun list-reference-schema ()
  "The JSON Schema for an argument naming a list."
  (string-schema "The list's name (e.g. \"Groceries\") or id."))

(defun call-tool (name arguments user-id)
  "Run tool NAME with ARGUMENTS for USER-ID; return an MCP CallToolResult."
  (flet ((failure (message)
           (json-object "content" (vector (json-object "type" "text" "text" message))
                        "isError" t)))
    (let ((tool (find name (mcp-tools) :key #'first :test #'equal)))
      (if (null tool)
          (failure (format nil "Unknown tool ~S." name))
          (handler-case
              (let ((data (funcall (fourth tool)
                                   (if (hash-table-p arguments)
                                       arguments
                                       (make-hash-table :test #'equal))
                                   user-id)))
                (llog:info "MCP tool call" :user user-id :tool name)
                (json-object "content" (vector (json-object "type" "text"
                                                            "text" (jzon:stringify data)))
                             "structuredContent" data))
            (mcp-tool-error (e)
              (failure (mcp-tool-error-message e))))))))

;;── JSON-RPC ───────────────────────────────────────────────────────────────────

(defparameter *mcp-protocol-versions* '("2025-06-18" "2025-03-26" "2024-11-05")
  "MCP protocol versions this server speaks, newest first.")

(defun rpc-result (id result)
  "A JSON-RPC success response."
  (json-object "jsonrpc" "2.0" "id" id "result" result))

(defun rpc-error (id code message)
  "A JSON-RPC error response."
  (json-object "jsonrpc" "2.0" "id" (json-or-null id)
               "error" (json-object "code" code "message" message)))

(defun mcp-initialize-result (params)
  "The result of the MCP initialize handshake, agreeing a protocol version."
  (let ((requested (and (hash-table-p params) (gethash "protocolVersion" params))))
    (json-object
     "protocolVersion" (if (member requested *mcp-protocol-versions* :test #'equal)
                           requested
                           (first *mcp-protocol-versions*))
     "capabilities" (json-object "tools" (json-object "listChanged" nil))
     "serverInfo" (json-object "name" "cloodoo" "version" +version+)
     "instructions" "Tools for reading and editing the user's cloodoo TODO list. Changes sync to the user's phone and desktop immediately.")))

(defun mcp-handle-message (message user-id)
  "Answer one JSON-RPC MESSAGE from USER-ID.  Returns the response object, or
   NIL for a notification (which gets no response)."
  (if (not (and (hash-table-p message) (stringp (gethash "method" message))))
      (rpc-error (and (hash-table-p message) (gethash "id" message))
                 -32600 "Invalid request")
      (multiple-value-bind (id request-p) (gethash "id" message)
        (let ((method (gethash "method" message))
              (params (gethash "params" message)))
          (handler-case
              (let ((response
                      (cond ((str:starts-with-p "notifications/" method) nil)
                            ((string= method "initialize")
                             (rpc-result id (mcp-initialize-result params)))
                            ((string= method "ping")
                             (rpc-result id (json-object)))
                            ((string= method "tools/list")
                             (rpc-result id (json-object
                                             "tools"
                                             (map 'vector
                                                  (lambda (tool)
                                                    (json-object "name" (first tool)
                                                                 "description" (second tool)
                                                                 "inputSchema" (third tool)))
                                                  (mcp-tools)))))
                            ((string= method "tools/call")
                             (if (and (hash-table-p params) (stringp (gethash "name" params)))
                                 (rpc-result id (call-tool (gethash "name" params)
                                                           (gethash "arguments" params)
                                                           user-id))
                                 (rpc-error id -32602 "tools/call needs a tool name")))
                            (t (rpc-error id -32601 (format nil "Method not found: ~A" method))))))
                (and request-p response))
            (error (e)
              (llog:error "MCP request failed" :method method :error (princ-to-string e))
              (and request-p (rpc-error id -32603 "Internal error"))))))))

(defun mcp-handle-body (body user-id)
  "Answer a JSON-RPC request BODY (a string) from USER-ID.  Returns the JSON
   response text, or NIL when nothing needs a reply."
  (let ((message (handler-case (jzon:parse (or body ""))
                   (error () (return-from mcp-handle-body
                               (jzon:stringify (rpc-error nil -32700 "Parse error")))))))
    (if (and (vectorp message) (not (stringp message)))
        ;; A batch (allowed by the 2025-03-26 protocol)
        (let ((responses (remove nil (map 'list (lambda (m) (mcp-handle-message m user-id))
                                          message))))
          (when responses (jzon:stringify (coerce responses 'vector))))
        (let ((response (mcp-handle-message message user-id)))
          (when response (jzon:stringify response))))))

;;── HTTP Route ─────────────────────────────────────────────────────────────────

(easy-routes:defroute mcp-endpoint ("/mcp" :method :post) ()
  "MCP Streamable HTTP endpoint, authenticated by a bearer API token."
  (let ((user-id (api-token-user (bearer-token (hunchentoot:header-in* :authorization)))))
    (cond ((null user-id)
           (setf (hunchentoot:return-code*) hunchentoot:+http-authorization-required+
                 (hunchentoot:header-out :www-authenticate) "Bearer realm=\"cloodoo\""
                 (hunchentoot:content-type*) "application/json")
           (jzon:stringify (rpc-error nil -32001 "Missing or invalid bearer token")))
          (t
           (let ((reply (mcp-handle-body (hunchentoot:raw-post-data :force-text t) user-id)))
             (cond (reply
                    (setf (hunchentoot:content-type*) "application/json")
                    reply)
                   (t
                    (setf (hunchentoot:return-code*) 202)
                    "")))))))

(easy-routes:defroute mcp-endpoint-get ("/mcp" :method :get) ()
  "This server offers no server-to-client event stream."
  (setf (hunchentoot:return-code*) hunchentoot:+http-method-not-allowed+
        (hunchentoot:header-out :allow) "POST")
  "")
