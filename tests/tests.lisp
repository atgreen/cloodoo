;;; tests.lisp
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2026 Anthony Green <green@moxielogic.com>

(defpackage #:cloodoo-tests
  (:use #:cl #:fiveam)
  (:export #:run-tests))

(in-package #:cloodoo-tests)

(def-suite cloodoo-tests
  :description "Tests for the Cloodoo TODO system.")

(in-suite cloodoo-tests)

;;── Test Database Helper ──────────────────────────────────────────────────────

(defmacro with-test-db (&body body)
  "Execute BODY with a fresh in-memory test database.
   Suppresses change notifications and prevents re-entrant initialization."
  (let ((db-var (gensym "DB"))
        (db-path (gensym "PATH")))
    `(let* ((,db-path (merge-pathnames
                       (format nil "cloodoo-test-~A.db" (random 1000000))
                       (uiop:temporary-directory)))
            (,db-var (sqlite:connect (namestring ,db-path))))
       ;; Enable WAL mode and foreign keys like production
       (sqlite:execute-non-query ,db-var "PRAGMA journal_mode=WAL")
       (sqlite:execute-non-query ,db-var "PRAGMA busy_timeout=5000")
       (sqlite:execute-non-query ,db-var "PRAGMA foreign_keys=ON")
       (let ((cloodoo::*db* ,db-var)
             (cloodoo::*db-initializing* t)
             (cloodoo::*suppress-change-notifications* t))
         (unwind-protect
              (progn
                (cloodoo::init-db)
                ,@body)
           (sqlite:disconnect ,db-var)
           (when (probe-file ,db-path)
             (delete-file ,db-path))
           ;; Clean up WAL/SHM files
           (let ((wal (merge-pathnames (format nil "~A-wal" (pathname-name ,db-path))
                                       (uiop:temporary-directory)))
                 (shm (merge-pathnames (format nil "~A-shm" (pathname-name ,db-path))
                                       (uiop:temporary-directory))))
             (when (probe-file wal) (delete-file wal))
             (when (probe-file shm) (delete-file shm))))))))

;;── Model Tests ────────────────────────────────────────────────────────────────

(test make-todo-test
  "Test creating a new TODO."
  (let ((todo (cloodoo:make-todo "Test task")))
    (is (string= "Test task" (cloodoo:todo-title todo)))
    (is (eq cloodoo:+priority-medium+ (cloodoo:todo-priority todo)))
    (is (eq cloodoo:+status-pending+ (cloodoo:todo-status todo)))
    (is (null (cloodoo:todo-description todo)))
    (is (null (cloodoo:todo-due-date todo)))
    (is (null (cloodoo:todo-tags todo)))))

(test make-todo-with-priority-test
  "Test creating a TODO with custom priority."
  (let ((todo (cloodoo:make-todo "High priority task"
                                 :priority cloodoo:+priority-high+)))
    (is (eq cloodoo:+priority-high+ (cloodoo:todo-priority todo)))))

(test make-todo-with-description-test
  "Test creating a TODO with description."
  (let ((todo (cloodoo:make-todo "Task with notes"
                                :description "These are my notes")))
    (is (string= "These are my notes" (cloodoo:todo-description todo)))))

(test make-todo-with-tags-test
  "Test creating a TODO with tags."
  (let ((todo (cloodoo:make-todo "Tagged task"
                                :tags '("work" "urgent"))))
    (is (equal '("work" "urgent") (cloodoo:todo-tags todo)))))

;;── List Model Tests ──────────────────────────────────────────────────────────

(test make-list-definition-test
  "Test creating a new list definition."
  (let ((list-def (cloodoo:make-list-definition "Movies"
                    :description "Movies to watch"
                    :sections '("Action" "Comedy" "Drama"))))
    (is (stringp (cloodoo:list-def-id list-def)))
    (is (string= "Movies" (cloodoo:list-def-name list-def)))
    (is (string= "Movies to watch" (cloodoo:list-def-description list-def)))
    (is (equal '("Action" "Comedy" "Drama") (cloodoo:list-def-sections list-def)))
    (is (typep (cloodoo:list-def-created-at list-def) 'local-time:timestamp))))

(test make-list-item-test
  "Test creating a new list item."
  (let ((item (cloodoo:make-list-item "list-123" "Milk"
                :section "Dairy"
                :notes "2% preferred")))
    (is (stringp (cloodoo:list-item-id item)))
    (is (string= "list-123" (cloodoo:list-item-list-id item)))
    (is (string= "Milk" (cloodoo:list-item-title item)))
    (is (string= "Dairy" (cloodoo:list-item-section item)))
    (is (null (cloodoo:list-item-checked item)))
    (is (string= "2% preferred" (cloodoo:list-item-notes item)))))

;;── List Database CRUD Tests ──────────────────────────────────────────────────

(test list-definition-crud-test
  "Test CRUD operations for list definitions."
  (with-test-db
    ;; Create
    (let ((list-def (cloodoo:make-list-definition "Books"
                      :description "Books to read"
                      :sections '("Fiction" "Non-fiction"))))
      (cloodoo::db-save-list-definition list-def)

      ;; Read all
      (let ((loaded (cloodoo::db-load-list-definitions)))
        (is (= 1 (length loaded)))
        (is (string= "Books" (cloodoo:list-def-name (first loaded))))
        (is (string= "Books to read" (cloodoo:list-def-description (first loaded))))
        (is (equal '("Fiction" "Non-fiction") (cloodoo:list-def-sections (first loaded)))))

      ;; Find by name (case-insensitive)
      (let ((found (cloodoo::db-find-list-by-name "books")))
        (is (not (null found)))
        (is (string= "Books" (cloodoo:list-def-name found))))

      (let ((found (cloodoo::db-find-list-by-name "BOOKS")))
        (is (not (null found))))

      ;; Find by name - not found
      (let ((missing (cloodoo::db-find-list-by-name "Nonexistent")))
        (is (null missing)))

      ;; Find by ID
      (let ((found (cloodoo::db-find-list-by-id (cloodoo:list-def-id list-def))))
        (is (not (null found)))
        (is (string= "Books" (cloodoo:list-def-name found))))

      ;; Update
      (let ((updated (make-instance 'cloodoo:list-definition
                       :id (cloodoo:list-def-id list-def)
                       :name "Reading List"
                       :description "Updated description"
                       :sections '("Fiction" "Non-fiction" "Textbooks")
                       :created-at (cloodoo:list-def-created-at list-def))))
        (cloodoo::db-save-list-definition updated)
        (let ((reloaded (cloodoo::db-load-list-definitions)))
          (is (= 1 (length reloaded)))
          (is (string= "Reading List" (cloodoo:list-def-name (first reloaded))))
          (is (string= "Updated description" (cloodoo:list-def-description (first reloaded))))
          (is (equal '("Fiction" "Non-fiction" "Textbooks")
                     (cloodoo:list-def-sections (first reloaded))))))

      ;; Delete
      (cloodoo::db-delete-list-definition (cloodoo:list-def-id list-def))
      (let ((after-delete (cloodoo::db-load-list-definitions)))
        (is (= 0 (length after-delete)))))))

(test list-item-crud-test
  "Test CRUD operations for list items."
  (with-test-db
    ;; Create parent list
    (let ((list-def (cloodoo:make-list-definition "Grocery"
                      :sections '("Produce" "Dairy"))))
      (cloodoo::db-save-list-definition list-def)
      (let ((list-id (cloodoo:list-def-id list-def)))

        ;; Create items
        (let ((item1 (cloodoo:make-list-item list-id "Milk" :section "Dairy"))
              (item2 (cloodoo:make-list-item list-id "Apples" :section "Produce"))
              (item3 (cloodoo:make-list-item list-id "Bread")))
          (cloodoo::db-save-list-item item1)
          (cloodoo::db-save-list-item item2)
          (cloodoo::db-save-list-item item3)

          ;; Load items for list
          (let ((items (cloodoo::db-load-list-items list-id)))
            (is (= 3 (length items)))
            ;; All should be unchecked
            (is (every (lambda (i) (null (cloodoo:list-item-checked i))) items)))

          ;; Check an item
          (cloodoo::db-check-list-item (cloodoo:list-item-id item1) t)
          (let ((items (cloodoo::db-load-list-items list-id)))
            (let ((milk (find "Milk" items :key #'cloodoo:list-item-title :test #'string=)))
              (is (not (null milk)))
              (is (eq t (cloodoo:list-item-checked milk)))))

          ;; Uncheck
          (cloodoo::db-check-list-item (cloodoo:list-item-id item1) nil)
          (let ((items (cloodoo::db-load-list-items list-id)))
            (let ((milk (find "Milk" items :key #'cloodoo:list-item-title :test #'string=)))
              (is (null (cloodoo:list-item-checked milk)))))

          ;; Delete an item
          (cloodoo::db-delete-list-item (cloodoo:list-item-id item3))
          (let ((items (cloodoo::db-load-list-items list-id)))
            (is (= 2 (length items)))
            (is (null (find "Bread" items :key #'cloodoo:list-item-title :test #'string=)))))))))

(test list-item-section-grouping-test
  "Test that items are correctly grouped by section."
  (with-test-db
    (let ((list-def (cloodoo:make-list-definition "Test List"
                      :sections '("A" "B" "C"))))
      (cloodoo::db-save-list-definition list-def)
      (let ((list-id (cloodoo:list-def-id list-def)))
        ;; Add items in different sections
        (cloodoo::db-save-list-item (cloodoo:make-list-item list-id "Item-A1" :section "A"))
        (cloodoo::db-save-list-item (cloodoo:make-list-item list-id "Item-B1" :section "B"))
        (cloodoo::db-save-list-item (cloodoo:make-list-item list-id "Item-A2" :section "A"))
        (cloodoo::db-save-list-item (cloodoo:make-list-item list-id "No-Section"))

        ;; Use build-list-detail-flat-items
        (let* ((items (cloodoo::db-load-list-items list-id))
               (flat (cloodoo::build-list-detail-flat-items list-def items))
               (section-names (mapcar #'second
                                      (remove-if-not (lambda (e) (eq (first e) :section)) flat)))
               (item-titles (mapcar (lambda (e) (cloodoo:list-item-title (second e)))
                                    (remove-if-not (lambda (e) (eq (first e) :item)) flat))))
          ;; Sections should appear in defined order, only those with items
          (is (equal '("A" "B" "Other") section-names))
          ;; Items should be grouped under their sections
          (is (= 4 (length item-titles)))
          ;; A items come first, then B, then Other
          (is (string= "No-Section" (fourth item-titles))))))))

(test list-name-uniqueness-test
  "Test that list names are unique (case-insensitive).
   Saving a same-named list supersedes the existing one (two-device merge
   semantics) rather than signaling, so only one current row survives."
  (with-test-db
    (let ((list1 (cloodoo:make-list-definition "Grocery")))
      (cloodoo::db-save-list-definition list1)
      (let ((list2 (cloodoo:make-list-definition "grocery")))
        (is-true (cloodoo::db-save-list-definition list2))
        (let ((current (cloodoo::db-load-list-definitions)))
          (is (= 1 (length current)))
          (is (string= "grocery" (cloodoo::list-def-name (first current))))
          (is (string= (cloodoo::list-def-id list2)
                       (cloodoo::list-def-id (first current)))))))))

(test todo-to-list-item-atomic-test
  "Test atomic conversion of a TODO to a list item."
  (with-test-db
    ;; Create a list
    (let ((list-def (cloodoo:make-list-definition "Grocery"
                      :sections '("Dairy"))))
      (cloodoo::db-save-list-definition list-def)
      ;; Create a TODO
      (let ((todo (cloodoo:make-todo "buy milk")))
        (cloodoo::db-save-todo todo)
        ;; Verify TODO exists
        (let ((todos (cloodoo::db-load-todos)))
          (is (= 1 (length todos))))

        ;; Convert to list item
        (let ((result (cloodoo::db-convert-todo-to-list-item
                       (cloodoo:todo-id todo)
                       (cloodoo:list-def-id list-def)
                       "Milk"
                       :section "Dairy")))
          (is (not (null result))))

        ;; TODO should be closed (no longer in active set)
        (let ((todos (cloodoo::db-load-todos)))
          (is (= 0 (length todos))))

        ;; List item should exist
        (let ((items (cloodoo::db-load-list-items (cloodoo:list-def-id list-def))))
          (is (= 1 (length items)))
          (is (string= "Milk" (cloodoo:list-item-title (first items))))
          (is (string= "Dairy" (cloodoo:list-item-section (first items)))))))))

;;── Export Tests ──────────────────────────────────────────────────────────────

(test export-list-test
  "Test exporting a list as formatted text."
  (with-test-db
    (let ((list-def (cloodoo:make-list-definition "Grocery"
                      :sections '("Produce" "Dairy"))))
      (cloodoo::db-save-list-definition list-def)
      (let ((list-id (cloodoo:list-def-id list-def)))
        ;; Add items
        (let ((item1 (cloodoo:make-list-item list-id "Milk" :section "Dairy"))
              (item2 (cloodoo:make-list-item list-id "Apples" :section "Produce")))
          (cloodoo::db-save-list-item item1)
          (cloodoo::db-save-list-item item2)
          ;; Check one item
          (cloodoo::db-check-list-item (cloodoo:list-item-id item1) t)
          ;; Export
          (let* ((items (cloodoo::db-load-list-items list-id))
                 (output (with-output-to-string (s)
                           (cloodoo::export-list list-def items :stream s))))
            ;; Should contain list name
            (is (search "Grocery" output))
            ;; Should contain section headers
            (is (search "PRODUCE" output))
            (is (search "DAIRY" output))
            ;; Should contain items with checkboxes
            (is (search "[x] Milk" output))
            (is (search "[ ] Apples" output))))))))

;;── Multi-User Isolation Tests ────────────────────────────────────────────────

(test multi-user-todo-isolation-test
  "Test that todos saved with different user_ids are isolated."
  (with-test-db
    ;; Save a todo as alice
    (let ((alice-todo (cloodoo:make-todo "Alice's task")))
      (cloodoo::db-save-todo alice-todo :user-id "alice")
      ;; Save a todo as bob
      (let ((bob-todo (cloodoo:make-todo "Bob's task")))
        (cloodoo::db-save-todo bob-todo :user-id "bob")
        ;; Query as alice - should only see alice's todo
        (let ((alice-rows (cloodoo::db-load-current-rows-since "1970-01-01T00:00:00Z"
                                                                :user-id "alice")))
          (is (= 1 (length alice-rows)))
          (is (string= "Alice's task" (gethash "title" (first alice-rows)))))
        ;; Query as bob - should only see bob's todo
        (let ((bob-rows (cloodoo::db-load-current-rows-since "1970-01-01T00:00:00Z"
                                                              :user-id "bob")))
          (is (= 1 (length bob-rows)))
          (is (string= "Bob's task" (gethash "title" (first bob-rows)))))
        ;; Query without user-id - should see both
        (let ((all-rows (cloodoo::db-load-current-rows-since "1970-01-01T00:00:00Z")))
          (is (= 2 (length all-rows))))))))

(test multi-user-todo-delete-isolation-test
  "Test that deleting a todo with user_id only affects that user's data."
  (with-test-db
    (let ((alice-todo (cloodoo:make-todo "Shared title")))
      (cloodoo::db-save-todo alice-todo :user-id "alice")
      (let ((bob-todo (cloodoo:make-todo "Shared title")))
        (cloodoo::db-save-todo bob-todo :user-id "bob")
        ;; Delete alice's todo
        (cloodoo::db-delete-todo (cloodoo:todo-id alice-todo) :user-id "alice")
        ;; Bob's todo should still exist
        (let ((bob-rows (cloodoo::db-load-current-rows-since "1970-01-01T00:00:00Z"
                                                              :user-id "bob")))
          (is (= 1 (length bob-rows))))
        ;; Alice should have nothing
        (let ((alice-rows (cloodoo::db-load-current-rows-since "1970-01-01T00:00:00Z"
                                                                :user-id "alice")))
          (is (= 0 (length alice-rows))))))))

(test multi-user-list-isolation-test
  "Test that list definitions are isolated by user_id."
  (with-test-db
    ;; Create a list as alice
    (let ((alice-list (cloodoo:make-list-definition "Grocery"
                        :sections '("Produce" "Dairy"))))
      (cloodoo::db-save-list-definition alice-list :user-id "alice")
      ;; Create a list as bob
      (let ((bob-list (cloodoo:make-list-definition "Movies")))
        (cloodoo::db-save-list-definition bob-list :user-id "bob")
        ;; Query list defs as alice
        (let ((alice-lists (cloodoo::db-load-current-list-rows-since
                             "1970-01-01T00:00:00Z" :user-id "alice")))
          (is (= 1 (length alice-lists)))
          (is (string= "Grocery" (gethash "name" (first alice-lists)))))
        ;; Query list defs as bob
        (let ((bob-lists (cloodoo::db-load-current-list-rows-since
                           "1970-01-01T00:00:00Z" :user-id "bob")))
          (is (= 1 (length bob-lists)))
          (is (string= "Movies" (gethash "name" (first bob-lists)))))))))

(test multi-user-enrichment-inputs-test
  "Enrichment on a multi-user server sees only the TODO owner's lists and context."
  (with-test-db
    (cloodoo::db-save-list-definition (cloodoo:make-list-definition "Hardware") :user-id "alice")
    (cloodoo::db-save-list-definition (cloodoo:make-list-definition "Movies") :user-id "bob")
    (cloodoo::db-save-setting "user_context" "Alice lives in Toronto." :user-id "alice")
    (cloodoo::db-save-setting "user_context" "Bob lives in Ottawa." :user-id "bob")
    (is (string= "Alice lives in Toronto." (cloodoo::load-user-context :user-id "alice")))
    (is (string= "Bob lives in Ottawa." (cloodoo::load-user-context :user-id "bob")))
    (let ((prompt (cloodoo::format-list-definitions-for-prompt "alice")))
      (is (search "Hardware" prompt))
      (is (not (search "Movies" prompt))))
    (is (cloodoo::db-find-list-by-name "movies" :user-id "bob"))
    (is (null (cloodoo::db-find-list-by-name "movies" :user-id "alice")))))

(test multi-user-list-item-save-scoped-test
  "Saving one user's list item never closes out or skips another user's item with the same id."
  (with-test-db
    (let ((alice-list (cloodoo:make-list-definition "Shopping"))
          (bob-list (cloodoo:make-list-definition "Shopping")))
      (cloodoo::db-save-list-definition alice-list :user-id "alice")
      (cloodoo::db-save-list-definition bob-list :user-id "bob")
      (let* ((alice-item (cloodoo:make-list-item (cloodoo:list-def-id alice-list) "Milk"))
             (bob-item (cloodoo:make-list-item (cloodoo:list-def-id bob-list) "Milk")))
        (setf (cloodoo:list-item-id bob-item) (cloodoo:list-item-id alice-item))
        (is (cloodoo::db-save-list-item alice-item :user-id "alice"))
        ;; bob can't attach an item to alice's list
        (is (null (cloodoo::db-save-list-item
                   (cloodoo:make-list-item (cloodoo:list-def-id alice-list) "Spy")
                   :user-id "bob")))
        ;; bob's identical item with alice's id is stored, not skipped as unchanged
        (is (cloodoo::db-save-list-item bob-item :user-id "bob"))
        (is (= 1 (length (cloodoo::db-load-user-list-items "alice"))))
        (is (= 1 (length (cloodoo::db-load-user-list-items "bob"))))))))

(test multi-user-default-lists-test
  "Creating a second user's Groceries list (same id, same name) leaves the first user's alone."
  (with-test-db
    (cloodoo::ensure-default-lists :user-id "alice")
    (cloodoo::ensure-default-lists :user-id "bob")
    (cloodoo::db-save-list-definition (cloodoo:make-list-definition "Movies") :user-id "bob")
    (is (cloodoo::db-find-list-by-id "groceries" :user-id "alice"))
    (is (cloodoo::db-find-list-by-id "groceries" :user-id "bob"))
    (cloodoo::db-save-list-definition (cloodoo:make-list-definition "Movies") :user-id "alice")
    (is (cloodoo::db-find-list-by-name "Movies" :user-id "bob"))
    (is (cloodoo::db-find-list-by-name "Movies" :user-id "alice"))))

(test multi-user-list-item-isolation-test
  "Test that list items are isolated by user_id."
  (with-test-db
    (let ((list-def (cloodoo:make-list-definition "Shared List")))
      ;; Each user has their own copy of the list, as with the built-in Groceries
      (cloodoo::db-save-list-definition list-def :user-id "alice")
      (cloodoo::db-save-list-definition list-def :user-id "bob")
      (let ((list-id (cloodoo:list-def-id list-def)))
        ;; Add item as alice
        (let ((alice-item (cloodoo:make-list-item list-id "Alice's item")))
          (cloodoo::db-save-list-item alice-item :user-id "alice")
          ;; Add item as bob
          (let ((bob-item (cloodoo:make-list-item list-id "Bob's item")))
            (cloodoo::db-save-list-item bob-item :user-id "bob")
            ;; Query items as alice
            (let ((alice-items (cloodoo::db-load-current-list-item-rows-since
                                 "1970-01-01T00:00:00Z" :user-id "alice")))
              (is (= 1 (length alice-items)))
              (is (string= "Alice's item" (gethash "title" (first alice-items)))))
            ;; Query items as bob
            (let ((bob-items (cloodoo::db-load-current-list-item-rows-since
                               "1970-01-01T00:00:00Z" :user-id "bob")))
              (is (= 1 (length bob-items)))
              (is (string= "Bob's item" (gethash "title" (first bob-items)))))))))))

(test multi-user-settings-isolation-test
  "Test that settings are isolated by user_id."
  (with-test-db
    ;; Save setting for alice
    (cloodoo::db-save-setting "theme" "dark" :user-id "alice")
    ;; Save setting for bob
    (cloodoo::db-save-setting "theme" "light" :user-id "bob")
    ;; Load alice's settings
    (let ((alice-settings (cloodoo::db-load-all-settings :user-id "alice")))
      (is (= 1 (hash-table-count alice-settings)))
      (is (string= "dark" (getf (gethash "theme" alice-settings) :value))))
    ;; Load bob's settings
    (let ((bob-settings (cloodoo::db-load-all-settings :user-id "bob")))
      (is (= 1 (hash-table-count bob-settings)))
      (is (string= "light" (getf (gethash "theme" bob-settings) :value))))
    ;; Load setting with timestamp for alice
    (multiple-value-bind (value updated-at)
        (cloodoo::db-load-setting-with-timestamp "theme" :user-id "alice")
      (is (string= "dark" value))
      (is (not (null updated-at))))))

(test migration-default-user-id-test
  "Test that existing data gets user_id = 'default' after migration."
  (with-test-db
    ;; Save a todo without user-id (standalone mode)
    (let ((todo (cloodoo:make-todo "Legacy task")))
      (cloodoo::db-save-todo todo)
      ;; Query with user-id "default" should find it
      (let ((rows (cloodoo::db-load-current-rows-since "1970-01-01T00:00:00Z"
                                                        :user-id "default")))
        (is (= 1 (length rows)))
        (is (string= "Legacy task" (gethash "title" (first rows))))))))

(test attachment-only-update-test
  "A save that only changes attachment-hashes must persist and load back.
   Regression: the unchanged-check omitted attachment_hashes, silently
   dropping attachment-only updates (cloodoo-vvl)."
  (with-test-db
    (let ((todo (cloodoo:make-todo "With attachment")))
      (cloodoo::db-save-todo todo)
      (setf (cloodoo::todo-attachment-hashes todo) (list "abc123"))
      (is-true (cloodoo::db-save-todo todo))
      (let ((loaded (find (cloodoo:todo-id todo) (cloodoo::db-load-todos)
                          :key #'cloodoo:todo-id :test #'string=)))
        (is (equal '("abc123") (cloodoo::todo-attachment-hashes loaded)))))))

;;── Theme Tests ────────────────────────────────────────────────────────────────

(test theme-terminal-passthrough-test
  "The terminal theme passes plain ANSI SGR codes through."
  (cloodoo::activate-theme "terminal")
  (is (string= "31" (cloodoo::theme-fg :red)))
  (is (string= "90" (cloodoo::theme-fg :bright-black)))
  (is (string= "46" (cloodoo::theme-bg :cyan))))

(test theme-unknown-falls-back-test
  "An unknown theme name activates the terminal theme."
  (let ((theme (cloodoo::activate-theme "no-such-theme")))
    (is (string= "terminal" (cloodoo::color-theme-name theme)))
    (is (string= "31" (cloodoo::theme-fg :red))))
  (cloodoo::activate-theme "terminal"))

(test theme-hex-resolves-truecolor-test
  "Hex palettes resolve to truecolor SGR codes when COLORTERM says so."
  (let ((old (uiop:getenv "COLORTERM")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "COLORTERM") "truecolor")
           (cloodoo::activate-theme "dracula")
           ;; Dracula red #ff5555 -> 38;2;255;85;85
           (is (string= "38;2;255;85;85" (cloodoo::theme-fg :red)))
           (is (string= "48;2;255;85;85" (cloodoo::theme-bg :red))))
      (setf (uiop:getenv "COLORTERM") (or old ""))
      (cloodoo::activate-theme "terminal"))))

(test theme-mono-disables-color-test
  "The mono theme returns NIL for every slot (no color emitted)."
  (cloodoo::activate-theme "mono")
  (is (null (cloodoo::theme-fg :red)))
  (is (null (cloodoo::theme-bg :cyan)))
  (cloodoo::activate-theme "terminal"))

(test theme-cycle-wraps-test
  "Cycling advances through all themes, persists, and wraps around."
  (with-test-db
    (cloodoo::activate-theme "terminal")
    (let ((n (length cloodoo::*themes*)))
      (dotimes (i (1- n))
        (cloodoo::cycle-theme))
      (is (string= "mono" (cloodoo::color-theme-name cloodoo::*current-theme*)))
      (is (string= "mono" (cloodoo::db-load-setting "theme")))
      (cloodoo::cycle-theme)
      (is (string= "terminal"
                   (cloodoo::color-theme-name cloodoo::*current-theme*))))
    (cloodoo::activate-theme "terminal")))

;;── Undo/Redo Tests ───────────────────────────────────────────────────────────

(test db-todo-version-roundtrip-test
  "Historical versions are loadable by (id, valid_from)."
  (with-test-db
    (let ((todo (cloodoo:make-todo "Version one")))
      (cloodoo::save-todo todo)
      (let ((vf1 (cloodoo::db-current-valid-from (cloodoo:todo-id todo))))
        (is (stringp vf1))
        (setf (cloodoo:todo-title todo) "Version two")
        (cloodoo::save-todo todo)
        (let ((vf2 (cloodoo::db-current-valid-from (cloodoo:todo-id todo))))
          (is (not (equal vf1 vf2)))
          (let ((old (cloodoo::db-load-todo-version (cloodoo:todo-id todo) vf1)))
            (is (not (null old)))
            (is (string= "Version one" (cloodoo:todo-title old)))))))))

(test undo-redo-roundtrip-test
  "Undo restores the prior version; redo restores the undone one."
  (with-test-db
    (let ((model (make-instance 'cloodoo::app-model))
          (todo (cloodoo:make-todo "Original title")))
      (cloodoo::save-todo todo)
      (push todo (cloodoo::model-todos model))
      (setf (cloodoo:todo-status todo) :completed)
      (cloodoo::save-todo-recording-undo model todo)
      (is (= 1 (length (cloodoo::model-undo-stack model))))
      (let ((restored (cloodoo::undo-last-change model)))
        (is (not (null restored)))
        (is (eq :pending (cloodoo:todo-status restored))))
      (is (= 0 (cloodoo::model-undo-cursor model)))
      (let ((redone (cloodoo::redo-last-undo model)))
        (is (not (null redone)))
        (is (eq :completed (cloodoo:todo-status redone))))
      (is (= 1 (cloodoo::model-undo-cursor model))))))

(test undo-new-edit-drops-redo-test
  "A new edit after undo truncates the redo tail."
  (with-test-db
    (let ((model (make-instance 'cloodoo::app-model))
          (todo (cloodoo:make-todo "Task")))
      (cloodoo::save-todo todo)
      (push todo (cloodoo::model-todos model))
      (setf (cloodoo:todo-priority todo) :high)
      (cloodoo::save-todo-recording-undo model todo)
      (cloodoo::undo-last-change model)
      (let ((current (first (cloodoo::model-todos model))))
        (setf (cloodoo:todo-priority current) :low)
        (cloodoo::save-todo-recording-undo model current))
      (is (= (cloodoo::model-undo-cursor model)
             (length (cloodoo::model-undo-stack model))))
      (is (null (cloodoo::redo-last-undo model))))))

(test undo-restores-deleted-test
  "Undo brings a soft-deleted todo back to its prior status."
  (with-test-db
    (let ((model (make-instance 'cloodoo::app-model))
          (todo (cloodoo:make-todo "Doomed")))
      (cloodoo::save-todo todo)
      (push todo (cloodoo::model-todos model))
      (setf (cloodoo:todo-status todo) :deleted)
      (cloodoo::save-todo-recording-undo model todo)
      (let ((restored (cloodoo::undo-last-change model)))
        (is (not (null restored)))
        (is (eq :pending (cloodoo:todo-status restored)))))))

;;── ID Generation ──────────────────────────────────────────────────────────────

(test generate-id-ignores-random-state-test
  "IDs must not depend on *random-state*: a dumped image bakes the state, so
   RANDOM-based ids repeat across process invocations (cloodoo-b1g)."
  (let* ((state (make-random-state nil))
         (suffix (lambda (id) (subseq id (1+ (position #\- id :from-end t)))))
         (id1 (let ((*random-state* (make-random-state state)))
                (cloodoo::generate-id)))
         (id2 (let ((*random-state* (make-random-state state)))
                (cloodoo::generate-id))))
    (is (string/= (funcall suffix id1) (funcall suffix id2)))))

(test generate-id-unique-burst-test
  "Rapidly generated IDs are all distinct."
  (let ((ids (loop repeat 200 collect (cloodoo::generate-id))))
    (is (= (length ids) (length (remove-duplicates ids :test #'string=))))))

;;── Sync Timestamp Clamping ────────────────────────────────────────────────────

(test clamp-change-timestamp-test
  "Sane timestamps pass through; missing, garbage, and far-future ones are
   replaced with server time so they can't win LWW forever (cloodoo-2bh)."
  (let ((recent (cloodoo::now-iso))
        (past "2020-01-01T00:00:00Z")
        (future (local-time:format-rfc3339-timestring
                 nil (local-time:timestamp+ (local-time:now) 1 :hour))))
    (is (string= recent (cloodoo::clamp-change-timestamp recent)))
    (is (string= past (cloodoo::clamp-change-timestamp past)))
    (is (string/= future (cloodoo::clamp-change-timestamp future)))
    (is (stringp (cloodoo::clamp-change-timestamp nil)))
    (is (stringp (cloodoo::clamp-change-timestamp "")))
    (is (string/= "not-a-date" (cloodoo::clamp-change-timestamp "not-a-date")))))

;;── Timestamp Comparison ───────────────────────────────────────────────────────

(test timestamp-string-compare-test
  "Timestamp strings compare as times, not lexicographically (cloodoo-by2):
   14:30+02:00 is 12:30Z, earlier than 12:45Z, though it sorts after it."
  (is-true (cloodoo::timestamp-string< "2026-09-12T14:30:00.000000+02:00"
                                       "2026-09-12T12:45:00.000000Z"))
  (is-false (cloodoo::timestamp-string< "2026-09-12T12:45:00.000000Z"
                                        "2026-09-12T14:30:00.000000+02:00"))
  ;; Unparseable input falls back to lexicographic rather than erroring
  (is-true (cloodoo::timestamp-string< "abc" "abd"))
  ;; now-iso must emit UTC so SQL-side lexicographic ordering stays sound
  (is (char= #\Z (char (cloodoo::now-iso) (1- (length (cloodoo::now-iso)))))))

;;── Pairing Security ───────────────────────────────────────────────────────────

(test pairing-token-single-use-test
  "Consuming a pairing token twice must fail the second time (cloodoo-0an)."
  (with-test-db
    (cloodoo::db-store-pairing-request "tok1" "dev" "pass" (get-universal-time)
                                       (+ (get-universal-time) 600))
    (is (not (null (cloodoo::db-consume-pairing-request "tok1"))))
    (is (null (cloodoo::db-consume-pairing-request "tok1")))))

(test pairing-passphrase-proof-test
  "The proof is a stable hash that differs from the raw passphrase
   (cloodoo-st8), and comparison is exact (cloodoo-wfi)."
  (let ((proof (cloodoo::pairing-passphrase-proof "alpha-bravo")))
    (is (string= proof (cloodoo::pairing-passphrase-proof "alpha-bravo")))
    (is (string/= proof "alpha-bravo"))
    (is (= 64 (length proof)))
    (is-true (cloodoo::passphrase-equal-p "abc" "abc"))
    (is-false (cloodoo::passphrase-equal-p "abc" "abd"))
    (is-false (cloodoo::passphrase-equal-p nil "abc"))))

(test pairing-passphrase-entropy-test
  "Generated passphrases have six words (cloodoo-wfi)."
  (is (= 6 (1+ (count #\- (cloodoo::generate-passphrase))))))

;;── DB Integrity ───────────────────────────────────────────────────────────────

(test db-save-todo-user-scoping-test
  "An id collision across users must not close out the other user's row
   (cloodoo-ab0)."
  (with-test-db
    (let ((todo-a (cloodoo:make-todo "Alice's task"))
          (todo-b (cloodoo:make-todo "Bob's task")))
      (setf (cloodoo:todo-id todo-b) (cloodoo:todo-id todo-a))
      (cloodoo::db-save-todo todo-a :user-id "alice")
      (cloodoo::db-save-todo todo-b :user-id "bob")
      ;; Both users' rows must still be current
      (cloodoo::with-db (db)
        (is (= 2 (sqlite:execute-single db
                   "SELECT COUNT(*) FROM todos WHERE id = ? AND valid_to IS NULL"
                   (cloodoo:todo-id todo-a))))))))

(test db-check-list-item-preserves-nulls-test
  "Toggling a list item keeps NULL section/notes and its device_id
   (cloodoo-0v9)."
  (with-test-db
    (let* ((list-def (cloodoo:make-list-definition "Groceries"))
           (item (cloodoo:make-list-item (cloodoo:list-def-id list-def) "Milk"
                                         :device-id "dev-42")))
      (cloodoo::db-save-list-definition list-def)
      (cloodoo::db-save-list-item item)
      (is-true (cloodoo::db-check-list-item (cloodoo:list-item-id item) t))
      (cloodoo::with-db (db)
        (destructuring-bind (section notes device-id checked)
            (first (sqlite:execute-to-list db
                     "SELECT section, notes, device_id, checked FROM list_items
                      WHERE id = ? AND valid_to IS NULL"
                     (cloodoo:list-item-id item)))
          (is (null section))
          (is (null notes))
          (is (equal "dev-42" device-id))
          (is (= 1 checked)))))))

(test migrate-inline-to-blobs-terminates-test
  "Rows with empty-string inline content are cleared, not rescanned forever
   (cloodoo-1bf)."
  (with-test-db
    (cloodoo::with-db (db)
      (sqlite:execute-non-query db
        "INSERT INTO todos (id, title, description, created_at, valid_from)
         VALUES ('m1', 'Empty desc', '', '2026-01-01T00:00:00Z', '2026-01-01T00:00:00Z')")
      (cloodoo::migrate-inline-to-blobs db)
      (is (zerop (sqlite:execute-single db
                   "SELECT COUNT(*) FROM todos
                    WHERE description IS NOT NULL AND description_hash IS NULL"))))))

;;── Proto Round-Trip Tests ─────────────────────────────────────────────────────

(defun encode-date (year month day)
  "Timestamp at noon local time on the given date (noon avoids DST edges)."
  (local-time:encode-timestamp 0 0 0 12 day month year))

(defun roundtrip-todo-via-proto (todo &optional (device-id "test-device"))
  "Convert TODO to a sync upsert message and back to a todo instance.
   Returns (values converted-todo todo-change)."
  (let* ((msg (cloodoo::make-sync-upsert-message-with-timestamp
               device-id todo (cloodoo::now-iso)))
         (change (cloodoo::proto-msg-change msg))
         (data (cloodoo::proto-todo-change-upsert change)))
    (values (cloodoo::proto-to-todo data) change)))

(test proto-todo-roundtrip-full-test
  "Every synced field survives todo -> proto -> todo conversion."
  (let ((scheduled (encode-date 2026 3 15))
        (due (encode-date 2026 3 20))
        (created (encode-date 2026 3 1))
        (completed (encode-date 2026 3 21))
        (todo (cloodoo:make-todo "Round trip"
                :description "Full description"
                :priority :high
                :tags '("work" "sync")
                :url "https://example.com/task"
                :repeat-interval 2
                :repeat-unit :week)))
    (setf (cloodoo::todo-scheduled-date todo) scheduled
          (cloodoo:todo-due-date todo) due
          (cloodoo:todo-created-at todo) created
          (cloodoo:todo-completed-at todo) completed
          (cloodoo:todo-status todo) :in-progress
          (cloodoo::todo-attachment-hashes todo) '("hash-a" "hash-b")
          (cloodoo::todo-enriching-p todo) t)
    (multiple-value-bind (back change) (roundtrip-todo-via-proto todo "dev-99")
      (is (string= (cloodoo:todo-id todo) (cloodoo:todo-id back)))
      (is (string= "Round trip" (cloodoo:todo-title back)))
      (is (string= "Full description" (cloodoo:todo-description back)))
      (is (eq :high (cloodoo:todo-priority back)))
      (is (eq :in-progress (cloodoo:todo-status back)))
      (is (local-time:timestamp= scheduled (cloodoo::todo-scheduled-date back)))
      (is (local-time:timestamp= due (cloodoo:todo-due-date back)))
      (is (local-time:timestamp= created (cloodoo:todo-created-at back)))
      (is (local-time:timestamp= completed (cloodoo:todo-completed-at back)))
      (is (equal '("work" "sync") (cloodoo:todo-tags back)))
      (is (string= "https://example.com/task" (cloodoo::todo-url back)))
      (is (= 2 (cloodoo::todo-repeat-interval back)))
      (is (eq :week (cloodoo::todo-repeat-unit back)))
      (is (equal '("hash-a" "hash-b") (cloodoo::todo-attachment-hashes back)))
      (is (eq t (cloodoo::todo-enriching-p back)))
      ;; device-id travels on the TodoChange envelope, not TodoData
      (is (string= "dev-99" (cloodoo::proto-todo-change-device-id change))))))

(test proto-todo-roundtrip-empty-fields-test
  "Nil/empty optional fields normalize cleanly through proto and back."
  (let ((back (roundtrip-todo-via-proto (cloodoo:make-todo "Bare"))))
    (is (string= "Bare" (cloodoo:todo-title back)))
    (is (null (cloodoo:todo-description back)))
    (is (null (cloodoo:todo-tags back)))
    (is (null (cloodoo::todo-scheduled-date back)))
    (is (null (cloodoo:todo-due-date back)))
    (is (null (cloodoo:todo-completed-at back)))
    (is (null (cloodoo::todo-url back)))
    (is (null (cloodoo::todo-repeat-interval back)))
    (is (null (cloodoo::todo-repeat-unit back)))
    (is (null (cloodoo::todo-attachment-hashes back)))
    (is (eq :medium (cloodoo:todo-priority back)))
    (is (eq :pending (cloodoo:todo-status back)))))

(test proto-todo-wire-roundtrip-test
  "TodoData survives actual wire serialization, not just object conversion."
  (let ((todo (cloodoo:make-todo "Wire trip"
                :description "desc"
                :priority :low
                :tags '("a" "b")
                :repeat-interval 1
                :repeat-unit :day)))
    (setf (cloodoo:todo-created-at todo) (encode-date 2026 2 2))
    (let* ((msg (cloodoo::make-sync-upsert-message-with-timestamp
                 "dev" todo (cloodoo::now-iso)))
           (data (cloodoo::proto-todo-change-upsert (cloodoo::proto-msg-change msg)))
           (bytes (ag-proto:serialize-to-bytes data))
           (back (cloodoo::proto-to-todo
                  (ag-proto:deserialize-from-bytes 'cloodoo::proto-todo-data bytes))))
      (is (string= (cloodoo:todo-id todo) (cloodoo:todo-id back)))
      (is (string= "Wire trip" (cloodoo:todo-title back)))
      (is (string= "desc" (cloodoo:todo-description back)))
      (is (eq :low (cloodoo:todo-priority back)))
      (is (equal '("a" "b") (cloodoo:todo-tags back)))
      (is (= 1 (cloodoo::todo-repeat-interval back)))
      (is (eq :day (cloodoo::todo-repeat-unit back))))))

(test proto-todo-location-info-roundtrip-test
  "Location info survives todo -> proto -> todo (cloodoo-pmx)."
  (let* ((todo (cloodoo:make-todo "Where"
                 :location-info '(:name "Cafe" :address "1 Main St")))
         (loc (cloodoo::todo-location-info (roundtrip-todo-via-proto todo))))
    (is (not (null loc)))
    (is (string= "Cafe" (getf loc :name)))
    (is (string= "1 Main St" (getf loc :address)))))

(test proto-list-definition-roundtrip-test
  "List definitions survive proto conversion, including nil description."
  (let ((created (encode-date 2026 4 2))
        (list-def (cloodoo:make-list-definition "Movies"
                    :description "To watch"
                    :sections '("Action" "Drama"))))
    (setf (cloodoo:list-def-created-at list-def) created)
    (let ((back (cloodoo::proto-to-list-definition
                 (cloodoo::list-definition-to-proto list-def))))
      (is (string= (cloodoo:list-def-id list-def) (cloodoo:list-def-id back)))
      (is (string= "Movies" (cloodoo:list-def-name back)))
      (is (string= "To watch" (cloodoo:list-def-description back)))
      (is (equal '("Action" "Drama") (cloodoo:list-def-sections back)))
      (is (local-time:timestamp= created (cloodoo:list-def-created-at back)))))
  ;; nil description and no sections normalize back to nil
  (let* ((bare (cloodoo:make-list-definition "Bare"))
         (back (cloodoo::proto-to-list-definition
                (cloodoo::list-definition-to-proto bare))))
    (is (null (cloodoo:list-def-description back)))
    (is (null (cloodoo:list-def-sections back)))))

(test proto-list-item-roundtrip-test
  "List items survive proto conversion, including checked state and nils."
  (let ((created (encode-date 2026 4 3))
        (item (cloodoo:make-list-item "list-1" "Milk"
                :section "Dairy"
                :notes "2% preferred")))
    (setf (cloodoo:list-item-created-at item) created
          (cloodoo:list-item-checked item) t)
    (let ((back (cloodoo::proto-to-list-item
                 (cloodoo::list-item-to-proto item))))
      (is (string= (cloodoo:list-item-id item) (cloodoo:list-item-id back)))
      (is (string= "list-1" (cloodoo:list-item-list-id back)))
      (is (string= "Milk" (cloodoo:list-item-title back)))
      (is (string= "Dairy" (cloodoo:list-item-section back)))
      (is (string= "2% preferred" (cloodoo:list-item-notes back)))
      (is (eq t (cloodoo:list-item-checked back)))
      (is (local-time:timestamp= created (cloodoo:list-item-created-at back)))))
  ;; unchecked item with nil section/notes stays nil
  (let* ((bare (cloodoo:make-list-item "list-1" "Eggs"))
         (back (cloodoo::proto-to-list-item
                (cloodoo::list-item-to-proto bare))))
    (is (null (cloodoo:list-item-section back)))
    (is (null (cloodoo:list-item-notes back)))
    (is (null (cloodoo:list-item-checked back)))))

;;── Temporal DB Invariant Tests ────────────────────────────────────────────────

(test temporal-single-current-row-test
  "After several updates exactly one row per id is current, and historical
   rows chain: each valid_to equals the successor's valid_from."
  (with-test-db
    (let ((todo (cloodoo:make-todo "v1")))
      (cloodoo::db-save-todo todo)
      (setf (cloodoo:todo-title todo) "v2")
      (cloodoo::db-save-todo todo)
      (setf (cloodoo:todo-title todo) "v3")
      (cloodoo::db-save-todo todo)
      (cloodoo::with-db (db)
        (let ((id (cloodoo:todo-id todo)))
          (is (= 3 (sqlite:execute-single db
                     "SELECT COUNT(*) FROM todos WHERE id = ?" id)))
          (is (= 1 (sqlite:execute-single db
                     "SELECT COUNT(*) FROM todos WHERE id = ? AND valid_to IS NULL" id)))
          (is (string= "v3" (sqlite:execute-single db
                              "SELECT title FROM todos WHERE id = ? AND valid_to IS NULL" id)))
          (let ((rows (sqlite:execute-to-list db
                        "SELECT valid_from, valid_to FROM todos
                         WHERE id = ? ORDER BY valid_from" id)))
            (loop for ((nil closed-at) (successor-from nil)) on rows
                  while successor-from
                  do (is (equal closed-at successor-from)))))))))

(test temporal-stale-update-rejected-test
  "A save carrying an older valid-from than the current row returns NIL and
   leaves the current row untouched."
  (with-test-db
    (let ((todo (cloodoo:make-todo "Fresh")))
      (cloodoo::db-save-todo todo)
      (let ((id (cloodoo:todo-id todo))
            (current-vf (cloodoo::db-current-valid-from (cloodoo:todo-id todo))))
        (setf (cloodoo:todo-title todo) "Stale")
        (is (null (cloodoo::db-save-todo todo
                    :valid-from "2020-01-01T00:00:00.000000Z")))
        (cloodoo::with-db (db)
          (is (= 1 (sqlite:execute-single db
                     "SELECT COUNT(*) FROM todos WHERE id = ?" id)))
          (is (string= "Fresh" (sqlite:execute-single db
                                 "SELECT title FROM todos WHERE id = ? AND valid_to IS NULL" id))))
        (is (equal current-vf (cloodoo::db-current-valid-from id)))))))

(test temporal-newer-valid-from-accepted-test
  "A save with an explicit valid-from newer than current is accepted and
   becomes the current row."
  (with-test-db
    (let ((todo (cloodoo:make-todo "Old")))
      (cloodoo::db-save-todo todo :valid-from "2026-01-01T00:00:00.000000Z")
      (setf (cloodoo:todo-title todo) "New")
      (is-true (cloodoo::db-save-todo todo
                 :valid-from "2026-06-01T00:00:00.000000Z"))
      (cloodoo::with-db (db)
        (is (string= "New" (sqlite:execute-single db
                             "SELECT title FROM todos WHERE id = ? AND valid_to IS NULL"
                             (cloodoo:todo-id todo)))))
      (is (string= "2026-06-01T00:00:00.000000Z"
                   (cloodoo::db-current-valid-from (cloodoo:todo-id todo)))))))

(test temporal-delete-closes-out-test
  "db-delete-todo closes out rows rather than deleting them: row count is
   preserved, no current row remains, and history stays queryable."
  (with-test-db
    (let ((todo (cloodoo:make-todo "Doomed")))
      (cloodoo::db-save-todo todo)
      (setf (cloodoo:todo-title todo) "Doomed v2")
      (cloodoo::db-save-todo todo)
      (cloodoo::db-delete-todo (cloodoo:todo-id todo))
      (cloodoo::with-db (db)
        (let ((id (cloodoo:todo-id todo)))
          (is (= 2 (sqlite:execute-single db
                     "SELECT COUNT(*) FROM todos WHERE id = ?" id)))
          (is (= 0 (sqlite:execute-single db
                     "SELECT COUNT(*) FROM todos WHERE id = ? AND valid_to IS NULL" id)))))
      (is (null (find (cloodoo:todo-id todo) (cloodoo::db-load-todos)
                      :key #'cloodoo:todo-id :test #'string=))))))

;;── ISO Week Number Tests ──────────────────────────────────────────────────────

(test iso-week-number-test
  "ISO 8601 week numbers (cloodoo-t39): Monday-based weeks; week 1 contains
   the year's first Thursday.  Cross-checked against `date +%G-W%V`."
  ;; 2026-01-01 is a Thursday -> week 1
  (is (= 1 (cloodoo::iso-week-number (encode-date 2026 1 1))))
  ;; 2026-01-04 is a Sunday, still week 1
  (is (= 1 (cloodoo::iso-week-number (encode-date 2026 1 4))))
  ;; 2026-01-05 is a Monday -> week 2
  (is (= 2 (cloodoo::iso-week-number (encode-date 2026 1 5))))
  ;; 2026-12-28 is a Monday -> week 53 (2026 has 53 ISO weeks)
  (is (= 53 (cloodoo::iso-week-number (encode-date 2026 12 28))))
  ;; 2027-01-01 is a Friday -> belongs to week 53 of 2026
  (is (= 53 (cloodoo::iso-week-number (encode-date 2027 1 1))))
  ;; 2025-12-29 is a Monday -> belongs to week 1 of 2026
  (is (= 1 (cloodoo::iso-week-number (encode-date 2025 12 29)))))

(test iso-weeks-in-year-test
  "Years have 53 ISO weeks iff Jan 1 is a Thursday, or a Wednesday in a
   leap year; otherwise 52."
  (is (= 53 (cloodoo::iso-weeks-in-year 2026)))  ; Jan 1 Thursday
  (is (= 52 (cloodoo::iso-weeks-in-year 2025)))  ; Jan 1 Wednesday, not leap
  (is (= 53 (cloodoo::iso-weeks-in-year 2020)))  ; Jan 1 Wednesday, leap
  (is (= 52 (cloodoo::iso-weeks-in-year 2023)))) ; Jan 1 Sunday

;;── Org-Agenda Export Tests ────────────────────────────────────────────────────

(defun make-export-fixture-todos ()
  "Fixed todos covering statuses, priorities, tags, an overdue date, a URL."
  (let ((overdue (cloodoo:make-todo "Overdue report"
                   :priority :high
                   :tags '("work")
                   :scheduled-date (encode-date 2020 1 1)))
        (done (cloodoo:make-todo "Shipped feature" :priority :medium))
        (doing (cloodoo:make-todo "Refactor module"
                 :priority :low
                 :tags '("home")))
        (bare (cloodoo:make-todo "Read RFC" :url "https://example.com/rfc")))
    (setf (cloodoo:todo-status done) :completed
          (cloodoo:todo-status doing) :in-progress)
    (list overdue done doing bare)))

(test export-todos-text-test
  "Date-grouped export shows status keywords, priority markers, the overdue
   indicator, and footer statistics."
  (let ((output (with-output-to-string (s)
                  (cloodoo::export-todos-text (make-export-fixture-todos)
                                              :stream s))))
    (is (search "Week-agenda (W" output))
    (is (search "TODO [#A] Overdue report" output))
    (is (search "DONE [#B] Shipped feature" output))
    (is (search "DOING [#C] Refactor module" output))
    (is (search "TODO [#B] Read RFC" output))
    ;; Overdue scheduled indicator: "Sched.<days>x:" (days is today-relative,
    ;; so only assert the stable prefix and suffix)
    (is (search "Sched." output))
    (is (search "x:" output))
    ;; A date header is emitted for the scheduled group.  The rendered date
    ;; is timezone-dependent — off by one day in zones behind UTC
    ;; (cloodoo-d3m) — so accept either rendering until that is fixed.
    (is (or (search "1 January 2020" output)
            (search "31 December 2019" output)))
    (is (search "Total: 4  Completed: 1  Overdue: 1" output))))

(test export-todos-text-by-tag-test
  "Tag-grouped export shows tag headers, an Untagged group, and URLs."
  (let ((output (with-output-to-string (s)
                  (cloodoo::export-todos-text (make-export-fixture-todos)
                                              :stream s :by-tag t))))
    (is (search ":work:" output))
    (is (search ":home:" output))
    (is (search "Untagged:" output))
    (is (search "TODO [#A] Overdue report" output))
    (is (search "Read RFC https://example.com/rfc" output))
    (is (search "Total: 4  Completed: 1  Overdue: 1" output))))

(test export-todos-text-custom-title-test
  "The :title keyword replaces the default header."
  (let ((output (with-output-to-string (s)
                  (cloodoo::export-todos-text '() :stream s :title "My Agenda"))))
    (is (search "My Agenda (W" output))
    (is (search "Total: 0  Completed: 0  Overdue: 0" output))))

;;── Natural-Language Title Dates ───────────────────────────────────────────────

(test extract-title-date-test
  "Trailing date words schedule quick captures offline (cloodoo-zig)."
  ;; Trailing day name is extracted
  (multiple-value-bind (title date) (cloodoo::extract-title-date "renew passport friday")
    (is (string= "renew passport" title))
    (is (not (null date)))
    (is (= 5 (local-time:timestamp-day-of-week date))))
  ;; Tomorrow
  (multiple-value-bind (title date) (cloodoo::extract-title-date "pay rent tomorrow")
    (is (string= "pay rent" title))
    (is (local-time:timestamp= date
                               (local-time:timestamp+ (cloodoo::local-today) 1 :day))))
  ;; A bare date word is a title, not a date
  (multiple-value-bind (title date) (cloodoo::extract-title-date "friday")
    (is (string= "friday" title))
    (is (null date)))
  ;; No date word: unchanged
  (multiple-value-bind (title date) (cloodoo::extract-title-date "buy milk")
    (is (string= "buy milk" title))
    (is (null date))))

;;── Org Export & Attachment Ownership ──────────────────────────────────────────

(test export-todos-org-test
  "True org-mode export: keyword declaration, headings, planning, tags
   (cloodoo-16h)."
  (let* ((todo (cloodoo:make-todo "Write report"
                 :priority :high
                 :description (format nil "Two lines~%of notes")
                 :tags '("work")))
         (out (with-output-to-string (s)
                (setf (cloodoo::todo-scheduled-date todo)
                      (encode-date 2026 9 14))
                (cloodoo::export-todos-org (list todo) :stream s))))
    (is (search "#+TODO: TODO STRT WAIT | DONE CNCL" out))
    (is (search "* TODO [#A] Write report :work:" out))
    (is (search "SCHEDULED: <2026-09-14" out))
    (is (search "  Two lines" out))
    (is (search "  of notes" out))))

(test attachment-owner-scoping-test
  "Attachment ownership is per user (cloodoo-75q)."
  (with-test-db
    (cloodoo::db-record-attachment-owner "hash-1" :user-id "alice")
    (is-true (cloodoo::db-attachment-owned-p "hash-1" :user-id "alice"))
    (is-false (cloodoo::db-attachment-owned-p "hash-1" :user-id "bob"))
    (is-false (cloodoo::db-attachment-owned-p "hash-2" :user-id "alice"))))

;;── Mouse Zone Hit-Testing ─────────────────────────────────────────────────────

(test mouse-zone-click-selects-row-test
  "Clicking a rendered todo row selects it via zone hit-testing, end to
   end: render marks zones, zone-scan records bounds, the click handler
   hit-tests them (cloodoo-bi2)."
  (with-test-db
    (tuition:init-global-zone-manager)
    (let ((model (make-instance 'cloodoo::app-model)))
      (dolist (title '("First" "Second" "Third"))
        (let ((todo (cloodoo:make-todo title)))
          (cloodoo::save-todo todo)
          (push todo (cloodoo::model-todos model))))
      (cloodoo::invalidate-visible-todos-cache model)
      ;; Render the frame; zone-scan inside tui:view records row bounds
      (tuition:view model)
      (let ((zone (tuition:zone-get (cloodoo::row-zone-id 1))))
        (is (not (null zone)))
        (when zone
          (let ((click (make-instance 'tuition:mouse-click-msg
                                      :button :left
                                      :x (1+ (tuition::zone-info-start-x zone))
                                      :y (+ (tuition::zone-info-start-y zone) 2))))
            (tuition:update-message model click)
            (is (= 1 (cloodoo::model-cursor model)))))))))

(test shifted-arrows-change-selected-todo-priority-test
  "Shift+Up and Shift+Down adjust the selected todo's priority using the
   modifier-bearing arrow events emitted by Tuition (cloodoo-5u3)."
  (with-test-db
    (let ((model (make-instance 'cloodoo::app-model))
          (todo (cloodoo:make-todo "Prioritize me" :priority :low)))
      (cloodoo::save-todo todo)
      (push todo (cloodoo::model-todos model))
      (cloodoo::invalidate-visible-todos-cache model)
      (tuition:update-message
       model
       (tuition:make-key-press-msg :code :up :mod tuition:+mod-shift+))
      (is (eq :medium (cloodoo:todo-priority todo)))
      (tuition:update-message
       model
       (tuition:make-key-press-msg :code :down :mod tuition:+mod-shift+))
      (is (eq :low (cloodoo:todo-priority todo))))))

;;── Trash & Batch Marks ────────────────────────────────────────────────────────

(test trash-restore-test
  "Soft-deleted todos appear in the trash and restore to :pending
   (cloodoo-4d8)."
  (with-test-db
    (let ((model (make-instance 'cloodoo::app-model))
          (todo (cloodoo:make-todo "Doomed")))
      (cloodoo::save-todo todo)
      (push todo (cloodoo::model-todos model))
      (setf (cloodoo:todo-status todo) :deleted
            (cloodoo::todo-completed-at todo) (local-time:now))
      (cloodoo::save-todo todo)
      (let ((trashed (cloodoo::trashed-todos model)))
        (is (= 1 (length trashed)))
        (let ((restored (first trashed)))
          (setf (cloodoo:todo-status restored) cloodoo:+status-pending+
                (cloodoo::todo-completed-at restored) nil)
          (cloodoo::commit-todo-edit model restored)
          (is (zerop (length (cloodoo::trashed-todos model))))
          (is (eq :pending (cloodoo:todo-status restored))))))))

(test batch-target-todos-test
  "Batch operations target the marked todos when marks exist, else the
   cursor todo (cloodoo-woa)."
  (with-test-db
    (let ((model (make-instance 'cloodoo::app-model))
          (a (cloodoo:make-todo "A"))
          (b (cloodoo:make-todo "B"))
          (c (cloodoo:make-todo "C")))
      (dolist (todo (list a b c))
        (cloodoo::save-todo todo)
        (push todo (cloodoo::model-todos model)))
      (cloodoo::invalidate-visible-todos-cache model)
      ;; No marks: the cursor todo
      (is (= 1 (length (cloodoo::batch-target-todos model))))
      ;; Marks win over the cursor
      (setf (gethash (cloodoo:todo-id a) (cloodoo::model-marked-ids model)) t
            (gethash (cloodoo:todo-id c) (cloodoo::model-marked-ids model)) t)
      (let ((targets (cloodoo::batch-target-todos model)))
        (is (= 2 (length targets)))
        (is (member "A" targets :key (function cloodoo:todo-title) :test (function string=)))
        (is (member "C" targets :key (function cloodoo:todo-title) :test (function string=)))))))

(test single-selected-tag-test
  "Exactly one selected filter tag is returned; zero or several yield NIL.
   Drives the add-form defaulting: filtering on one tag pre-fills it
   on new tasks (cloodoo-agn)."
  (let ((selected (make-hash-table :test #'equal)))
    (is (null (cloodoo::single-selected-tag selected)))
    (setf (gethash "work" selected) t)
    (is (string= "work" (cloodoo::single-selected-tag selected)))
    (setf (gethash "home" selected) t)
    (is (null (cloodoo::single-selected-tag selected)))))

;;── API Tokens & MCP Endpoint ─────────────────────────────────────────────────

(defun mcp-call (user-id method &optional params (id 1))
  "Send one JSON-RPC request to the MCP handler as USER-ID; return the parsed reply."
  (let ((request (make-hash-table :test #'equal)))
    (setf (gethash "jsonrpc" request) "2.0"
          (gethash "method" request) method)
    (when id (setf (gethash "id" request) id))
    (when params (setf (gethash "params" request) params))
    (let ((reply (cloodoo::mcp-handle-body (com.inuoe.jzon:stringify request) user-id)))
      (and reply (com.inuoe.jzon:parse reply)))))

(defun mcp-tool (user-id tool &rest args)
  "Call MCP TOOL with ARGS (a plist of JSON keys and values); return the parsed result."
  (let ((params (make-hash-table :test #'equal))
        (arguments (make-hash-table :test #'equal)))
    (loop for (key value) on args by #'cddr
          do (setf (gethash key arguments) value))
    (setf (gethash "name" params) tool
          (gethash "arguments" params) arguments)
    (gethash "result" (mcp-call user-id "tools/call" params))))

(defun mcp-tool-data (result)
  "The structured payload of a successful tool RESULT."
  (gethash "structuredContent" result))

(test api-token-lifecycle-test
  "A created token resolves to its user until it is revoked; only its hash is stored."
  (with-test-db
    (multiple-value-bind (token id) (cloodoo::create-api-token "alice" :name "muse")
      (is (str:starts-with-p "cld_" token))
      (is (string= "alice" (cloodoo::api-token-user token)))
      (is (null (cloodoo::api-token-user "cld_not-a-real-token")))
      (is (null (cloodoo::api-token-user nil)))
      (is (null (find token (cloodoo::db-list-api-tokens)
                      :key (lambda (row) (getf row :token-hash)) :test #'equal)))
      (is (cloodoo::revoke-api-token id))
      (is (null (cloodoo::api-token-user token))))))

(test bearer-token-parsing-test
  "Only a well-formed Bearer Authorization header yields a token."
  (is (string= "abc" (cloodoo::bearer-token "Bearer abc")))
  (is (string= "abc" (cloodoo::bearer-token "bearer   abc ")))
  (is (null (cloodoo::bearer-token "Basic abc")))
  (is (null (cloodoo::bearer-token "Bearer ")))
  (is (null (cloodoo::bearer-token nil))))

(test mcp-initialize-test
  "initialize advertises tools; notifications get no reply; unknown methods error."
  (with-test-db
    (let ((params (make-hash-table :test #'equal)))
      (setf (gethash "protocolVersion" params) "2025-06-18")
      (let ((result (gethash "result" (mcp-call "alice" "initialize" params))))
        (is (string= "2025-06-18" (gethash "protocolVersion" result)))
        (is (hash-table-p (gethash "tools" (gethash "capabilities" result))))
        (is (string= "cloodoo" (gethash "name" (gethash "serverInfo" result))))))
    (is (null (mcp-call "alice" "notifications/initialized" nil nil)))
    (is (= -32601 (gethash "code" (gethash "error" (mcp-call "alice" "no/such-method")))))
    (is (= -32700 (gethash "code" (gethash "error"
                                           (com.inuoe.jzon:parse
                                            (cloodoo::mcp-handle-body "{not json" "alice"))))))))

(test mcp-tools-list-test
  "tools/list names every tool and gives each an input schema."
  (with-test-db
    (let* ((tools (gethash "tools" (gethash "result" (mcp-call "alice" "tools/list"))))
           (names (map 'list (lambda (tool) (gethash "name" tool)) tools)))
      (dolist (expected '("list_todos" "get_todo" "add_todo" "update_todo"
                          "complete_todo" "delete_todo" "list_lists" "get_list"
                          "add_list_item" "update_list_item" "remove_list_item"))
        (is (member expected names :test #'string=)))
      (is (every (lambda (tool) (hash-table-p (gethash "inputSchema" tool))) tools)))))

(test mcp-add-and-list-todos-test
  "add_todo stores a TODO for the caller that list_todos then returns."
  (with-test-db
    (let* ((added (mcp-tool-data (mcp-tool "alice" "add_todo"
                                           "title" "Buy milk"
                                           "priority" "high"
                                           "due_date" "2027-01-05"
                                           "tags" #("errand"))))
           (id (gethash "id" added)))
      (is (string= "Buy milk" (gethash "title" added)))
      (is (string= "high" (gethash "priority" added)))
      (is (string= "2027-01-05" (gethash "due_date" added)))
      (let ((todos (gethash "todos" (mcp-tool-data (mcp-tool "alice" "list_todos")))))
        (is (= 1 (length todos)))
        (is (string= id (gethash "id" (aref todos 0)))))
      (is (= 1 (length (gethash "todos" (mcp-tool-data
                                         (mcp-tool "alice" "list_todos" "tag" "errand"))))))
      (is (= 0 (length (gethash "todos" (mcp-tool-data
                                         (mcp-tool "alice" "list_todos" "query" "bread")))))))))

(test mcp-user-isolation-test
  "One user's token can neither see nor change another user's TODOs."
  (with-test-db
    (let ((id (gethash "id" (mcp-tool-data (mcp-tool "alice" "add_todo" "title" "Secret")))))
      (is (= 0 (length (gethash "todos" (mcp-tool-data (mcp-tool "bob" "list_todos"))))))
      (is (eq t (gethash "isError" (mcp-tool "bob" "get_todo" "id" id))))
      (is (eq t (gethash "isError" (mcp-tool "bob" "complete_todo" "id" id))))
      (is (eq t (gethash "isError" (mcp-tool "bob" "delete_todo" "id" id))))
      (is (string= "pending"
                   (gethash "status" (mcp-tool-data (mcp-tool "alice" "get_todo" "id" id))))))))

(test mcp-update-complete-delete-test
  "update_todo changes only the given fields; complete and delete work by id."
  (with-test-db
    (let ((id (gethash "id" (mcp-tool-data (mcp-tool "alice" "add_todo"
                                                     "title" "Draft report"
                                                     "description" "Q4 numbers")))))
      (let ((updated (mcp-tool-data (mcp-tool "alice" "update_todo"
                                              "id" id "title" "Final report"
                                              "priority" "low"))))
        (is (string= "Final report" (gethash "title" updated)))
        (is (string= "low" (gethash "priority" updated)))
        (is (string= "Q4 numbers" (gethash "description" updated))))
      (let ((done (mcp-tool-data (mcp-tool "alice" "complete_todo" "id" id))))
        (is (string= "completed" (gethash "status" done)))
        (is (stringp (gethash "completed_at" done))))
      (is (= 0 (length (gethash "todos" (mcp-tool-data (mcp-tool "alice" "list_todos"))))))
      (is (= 1 (length (gethash "todos" (mcp-tool-data
                                         (mcp-tool "alice" "list_todos" "status" "completed"))))))
      (is (not (gethash "isError" (mcp-tool "alice" "delete_todo" "id" id))))
      (is (= 0 (length (gethash "todos" (mcp-tool-data
                                         (mcp-tool "alice" "list_todos" "status" "all")))))))))

(test mcp-complete-repeating-todo-test
  "Completing a repeating TODO reschedules it instead of closing it."
  (with-test-db
    (let* ((todo (cloodoo:make-todo "Water plants" :repeat-interval 1 :repeat-unit :week
                                    :scheduled-date (local-time:parse-timestring "2027-01-04"))))
      (cloodoo::db-save-todo todo :user-id "alice")
      (let ((result (mcp-tool-data (mcp-tool "alice" "complete_todo"
                                             "id" (cloodoo:todo-id todo)))))
        (is (string= "pending" (gethash "status" result)))
        (is (string= "2027-01-11" (gethash "scheduled_date" result)))))))

(test mcp-tool-argument-errors-test
  "Bad tool arguments come back as tool errors, not crashes."
  (with-test-db
    (is (eq t (gethash "isError" (mcp-tool "alice" "add_todo"))))
    (is (eq t (gethash "isError" (mcp-tool "alice" "add_todo" "title" "x" "priority" "urgent"))))
    (is (eq t (gethash "isError" (mcp-tool "alice" "add_todo" "title" "x" "due_date" "someday"))))
    (is (eq t (gethash "isError" (mcp-tool "alice" "no_such_tool"))))))

(test mcp-list-lists-test
  "list_lists shows the user's lists, including the built-in Groceries list."
  (with-test-db
    (let* ((lists (gethash "lists" (mcp-tool-data (mcp-tool "alice" "list_lists"))))
           (groceries (find "groceries" lists :key (lambda (l) (gethash "id" l)) :test #'equal)))
      (is (not (null groceries)))
      (is (string= "Groceries" (gethash "name" groceries)))
      (is (find "Dairy & Eggs" (gethash "sections" groceries) :test #'equal))
      (is (= 0 (gethash "open_items" groceries))))))

(test mcp-add-list-item-test
  "add_list_item finds the list by name or id, normalizes the section, and
   doesn't duplicate an item already on the list."
  (with-test-db
    (let* ((added (mcp-tool-data (mcp-tool "alice" "add_list_item" "list" "groceries"
                                           "title" "Milk" "section" "dairy & eggs")))
           (id (gethash "id" added)))
      (is (string= "Milk" (gethash "title" added)))
      (is (string= "Dairy & Eggs" (gethash "section" added)))
      (is (null (gethash "checked" added)))
      (let ((again (mcp-tool-data (mcp-tool "alice" "add_list_item" "list" "Groceries"
                                            "title" "milk"))))
        (is (string= id (gethash "id" again)))
        (is (eq t (gethash "already_on_list" again))))
      (let ((items (gethash "items" (mcp-tool-data (mcp-tool "alice" "get_list"
                                                             "list" "Groceries")))))
        (is (= 1 (length items))))
      (is (eq t (gethash "isError" (mcp-tool "alice" "add_list_item"
                                             "list" "No Such List" "title" "x")))))))

(test mcp-check-and-remove-list-item-test
  "Checking hides an item from the open view; re-adding unchecks it; remove deletes it."
  (with-test-db
    (let ((id (gethash "id" (mcp-tool-data (mcp-tool "alice" "add_list_item"
                                                     "list" "groceries" "title" "Eggs")))))
      (is (eq t (gethash "checked" (mcp-tool-data (mcp-tool "alice" "update_list_item"
                                                            "id" id "checked" t)))))
      (is (= 0 (length (gethash "items" (mcp-tool-data
                                         (mcp-tool "alice" "get_list" "list" "groceries"
                                                   "include_checked" nil))))))
      (is (= 1 (length (gethash "items" (mcp-tool-data
                                         (mcp-tool "alice" "get_list" "list" "groceries"))))))
      (let ((readded (mcp-tool-data (mcp-tool "alice" "add_list_item"
                                              "list" "groceries" "title" "eggs"))))
        (is (string= id (gethash "id" readded)))
        (is (null (gethash "checked" readded))))
      (is (not (gethash "isError" (mcp-tool "alice" "remove_list_item" "id" id))))
      (is (= 0 (length (gethash "items" (mcp-tool-data
                                         (mcp-tool "alice" "get_list" "list" "groceries")))))))))

(test mcp-list-user-isolation-test
  "Every user has a list with id \"groceries\"; one user's items stay invisible to another."
  (with-test-db
    (let ((id (gethash "id" (mcp-tool-data (mcp-tool "alice" "add_list_item"
                                                     "list" "groceries" "title" "Secret")))))
      (is (= 0 (length (gethash "items" (mcp-tool-data
                                         (mcp-tool "bob" "get_list" "list" "groceries"))))))
      (is (eq t (gethash "isError" (mcp-tool "bob" "update_list_item" "id" id "checked" t))))
      (is (eq t (gethash "isError" (mcp-tool "bob" "remove_list_item" "id" id))))
      (is (= 1 (length (gethash "items" (mcp-tool-data
                                         (mcp-tool "alice" "get_list" "list" "groceries")))))))))

;;; A stand-in for cloodoo's LLM: Milk and Eggs are dairy, Apples are produce,
;;; anything else gets no section.
(defun fake-list-sorter (titles list-def)
  (declare (ignore list-def))
  (mapcar (lambda (title)
            (cond ((member title '("Milk" "Eggs") :test #'string-equal) "dairy & eggs")
                  ((string-equal title "Apples") "Produce")))
          titles))

(test mcp-add-list-item-sorted-by-llm-test
  "cloodoo's LLM picks the section; the caller's section is only a fallback."
  (with-test-db
    (let ((cloodoo::*list-sorter* 'fake-list-sorter))
      (is (string= "Dairy & Eggs"
                   (gethash "section" (mcp-tool-data (mcp-tool "alice" "add_list_item"
                                                               "list" "groceries" "title" "Milk"
                                                               "section" "Frozen")))))
      (is (string= "Frozen"
                   (gethash "section" (mcp-tool-data (mcp-tool "alice" "add_list_item"
                                                               "list" "groceries" "title" "Ice Cream"
                                                               "section" "frozen"))))))
    (let ((cloodoo::*list-sorter* (constantly nil)))
      (is (string= "Produce"
                   (gethash "section" (mcp-tool-data (mcp-tool "alice" "add_list_item"
                                                               "list" "groceries" "title" "Kiwi"
                                                               "section" "produce"))))))))

(test mcp-sort-list-test
  "sort_list moves every item, checked or not, into the section the LLM picks."
  (with-test-db
    (let ((cloodoo::*list-sorter* (constantly nil)))
      (mcp-tool "alice" "add_list_item" "list" "groceries" "title" "Milk" "section" "Frozen")
      (mcp-tool "alice" "add_list_item" "list" "groceries" "title" "Apples")
      (let ((id (gethash "id" (mcp-tool-data (mcp-tool "alice" "add_list_item"
                                                       "list" "groceries" "title" "Eggs")))))
        (mcp-tool "alice" "update_list_item" "id" id "checked" t)))
    (is (eq t (gethash "isError" (mcp-tool "alice" "sort_list" "list" "groceries"))))
    (let* ((cloodoo::*list-sorter* 'fake-list-sorter)
           (result (mcp-tool-data (mcp-tool "alice" "sort_list" "list" "Groceries")))
           (items (gethash "items" (mcp-tool-data (mcp-tool "alice" "get_list"
                                                            "list" "groceries")))))
      (is (= 3 (gethash "items" result)))
      (is (= 3 (length (gethash "moved" result))))
      (flet ((section-of (title)
               (gethash "section" (find title items :key (lambda (i) (gethash "title" i))
                                                    :test #'string=))))
        (is (string= "Dairy & Eggs" (section-of "Milk")))
        (is (string= "Dairy & Eggs" (section-of "Eggs")))
        (is (string= "Produce" (section-of "Apples"))))
      (is (= 0 (length (gethash "moved" (mcp-tool-data
                                         (mcp-tool "alice" "sort_list" "list" "groceries")))))))))

;;── Run Tests ──────────────────────────────────────────────────────────────────

(defun run-tests ()
  "Run all tests."
  (run! 'cloodoo-tests))
