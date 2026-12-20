;;; cli.lisp
;;;
;;; SPDX-License-Identifier: MIT
;;;
;;; Copyright (C) 2026 Anthony Green <green@moxielogic.com>

(in-package #:cloodoo)

;;── Date Parsing ──────────────────────────────────────────────────────────────

(defun parse-priority-option (string)
  "Parse a CLI priority string, erroring clearly on anything else: silently
   interning e.g. :URGENT would sort below :low forever (cloodoo-oun)."
  (or (find string '(:high :medium :low) :test #'string-equal)
      (error "Invalid priority ~S — expected high, medium, or low" string)))

(defun parse-status-option (string)
  "Parse a CLI status string, erroring clearly on anything else (cloodoo-oun)."
  (or (find string '(:pending :in-progress :completed :waiting :cancelled)
            :test #'string-equal)
      (error "Invalid status ~S — expected pending, in-progress, completed, ~
              waiting, or cancelled" string)))

;;; parse-due-date / next-weekday / parse-flexible-date moved to
;;; components.lisp so the TUI can use them too (cloodoo-zig).

;;── CLI Commands using clingon ─────────────────────────────────────────────────

(defun make-add-command ()
  "Create the 'add' subcommand."
  (let ((priority-opt (clingon:make-option
                       :string
                       :short-name #\p
                       :long-name "priority"
                       :key :priority
                       :initial-value "medium"
                       :description "Priority: high, medium, low"))
        (due-opt (clingon:make-option
                  :string
                  :short-name #\d
                  :long-name "due"
                  :key :due
                  :description "Due date (YYYY-MM-DD, 'today', 'tomorrow', or day name)"))
        (tags-opt (clingon:make-option
                   :list
                   :short-name #\t
                   :long-name "tag"
                   :key :tags
                   :description "Tag (can be repeated)"))
        (desc-opt (clingon:make-option
                   :string
                   :short-name #\n
                   :long-name "note"
                   :key :note
                   :description "Optional description/notes"))
        (schedule-opt (clingon:make-option
                       :string
                       :short-name #\s
                       :long-name "schedule"
                       :key :schedule
                       :description "Scheduled date (YYYY-MM-DD, 'today', 'tomorrow', or day name)"))
        (attachment-opt (clingon:make-option
                         :filepath
                         :short-name #\a
                         :long-name "attachment"
                         :key :attachment
                         :description "Attach a file (screenshot, document, etc.)")))
    (clingon:make-command
     :name "add"
     :description "Add a new TODO"
     :usage "TITLE"
     :options (list priority-opt due-opt schedule-opt tags-opt desc-opt attachment-opt)
     :handler (lambda (cmd)
                (let ((args (clingon:command-arguments cmd))
                      (priority (clingon:getopt cmd :priority))
                      (due (clingon:getopt cmd :due))
                      (schedule (clingon:getopt cmd :schedule))
                      (tags (clingon:getopt cmd :tags))
                      (note (clingon:getopt cmd :note))
                      (attachment-path (clingon:getopt cmd :attachment)))
                  (if args
                      (let* ((raw-title (format nil "~{~A~^ ~}" args))
                             (due-date (when due (parse-due-date due)))
                             (explicit-scheduled (when schedule (parse-due-date schedule)))
                             ;; 'cloodoo add renew passport friday' schedules
                             ;; itself unless dates were given (cloodoo-zig)
                             (title raw-title)
                             (scheduled-date explicit-scheduled))
                        (unless (or schedule due)
                          (multiple-value-bind (clean-title title-date)
                              (extract-title-date raw-title)
                            (when title-date
                              (setf title clean-title
                                    scheduled-date title-date))))
                        (let* (
                             (todo (progn
                                     ;; Warn on dates that silently parsed to
                                     ;; nothing instead of saving without them
                                     ;; (cloodoo-oun)
                                     (when (and due (null due-date))
                                       (format t "~A Could not parse due date ~S — saving without it~%"
                                               (tui:colored "⚠" :fg (theme-fg :yellow)) due))
                                     (when (and schedule (null scheduled-date))
                                       (format t "~A Could not parse schedule date ~S — saving without it~%"
                                               (tui:colored "⚠" :fg (theme-fg :yellow)) schedule))
                                     (make-todo title
                                             :priority (parse-priority-option priority)
                                             :due-date due-date
                                             :scheduled-date scheduled-date
                                             :description note
                                             :tags (parse-tags tags)))))
                        ;; Handle attachment if provided
                        (when (and attachment-path (probe-file attachment-path))
                          (with-db (db)
                            (let ((hash (store-attachment db attachment-path)))
                              (setf (todo-attachment-hashes todo) (list hash)))))
                        (save-todo todo)
                        (format t "~A Added: ~A~%"
                               (tui:colored "✓" :fg (theme-fg :green))
                               title)
                        (when attachment-path
                          (if (probe-file attachment-path)
                              (format t "  Attachment: ~A~%" (file-namestring attachment-path))
                              (format t "  ~A Attachment file not found: ~A~%"
                                     (tui:colored "⚠" :fg (theme-fg :yellow)) attachment-path)))
                        (when scheduled-date
                          (format t "  Scheduled: ~A~%"
                                 (lt:format-timestring nil scheduled-date
                                                      :format '(:long-weekday ", " :long-month " " :day ", " :year))))
                        (when due-date
                          (format t "  Due: ~A~%"
                                 (lt:format-timestring nil due-date
                                                      :format '(:long-weekday ", " :long-month " " :day ", " :year))))
                        ;; Auto-sync TODO + attachments to server if paired
                        (handler-case
                            (when (cli-sync-todo todo)
                              (format t "  ~A Synced to server~%"
                                      (tui:colored "✓" :fg (theme-fg :green))))
                          (error (e)
                            (declare (ignore e))
                            (format t "  ~A Could not sync to server~%"
                                    (tui:colored "⚠" :fg (theme-fg :yellow)))))))
                      (format t "Error: Please provide a title for the TODO~%")))))))

(defun make-list-command ()
  "Create the 'list' subcommand."
  (let ((status-opt (clingon:make-option
                     :string
                     :short-name #\s
                     :long-name "status"
                     :key :status
                     :description "Filter by status: pending, in-progress, completed"))
        (priority-opt (clingon:make-option
                       :string
                       :short-name #\p
                       :long-name "priority"
                       :key :priority
                       :description "Filter by priority: high, medium, low"))
        (all-opt (clingon:make-option
                  :flag
                  :short-name #\a
                  :long-name "all"
                  :key :all
                  :description "Show all TODOs including completed"))
        (json-opt (clingon:make-option
                   :flag
                   :long-name "json"
                   :key :json
                   :description "Output a stable JSON array for scripting")))
    (clingon:make-command
     :name "list"
     :description "List TODOs"
     :options (list status-opt priority-opt all-opt json-opt)
     :handler (lambda (cmd)
                (let* ((status-filter (clingon:getopt cmd :status))
                       (priority-filter (clingon:getopt cmd :priority))
                       (show-all (clingon:getopt cmd :all))
                       (json-output (clingon:getopt cmd :json))
                       (todos (load-todos))
                       (filtered todos))
                  ;; Apply filters
                  (when status-filter
                    (let ((status-key (parse-status-option status-filter)))
                      (setf filtered (remove-if-not
                                     (lambda (item) (eq (todo-status item) status-key))
                                     filtered))))
                  (when priority-filter
                    (let ((priority-key (parse-priority-option priority-filter)))
                      (setf filtered (remove-if-not
                                     (lambda (item) (eq (todo-priority item) priority-key))
                                     filtered))))
                  ;; Unless --all, hide completed by default
                  (unless show-all
                    (setf filtered (remove-if
                                   (lambda (item) (eql (todo-status item) :completed))
                                   filtered)))
                  ;; Sort by priority
                  (setf filtered (sort (copy-list filtered)
                                      (lambda (a b)
                                        (> (priority-order (todo-priority a))
                                           (priority-order (todo-priority b))))))
                  ;; Stable JSON output for scripting/waybar (cloodoo-6jt):
                  ;; an array of objects in the same shape the native
                  ;; messaging host emits, no ANSI, no count footer
                  (cond (json-output
                         (jzon:stringify (map 'vector #'todo-to-hash-table filtered)
                                         :stream *standard-output* :pretty t)
                         (terpri))
                        (filtered
                        (format t "~%")
                        (dolist (todo filtered)
                          (format t "~A ~A ~A"
                                 (org-status-colored (todo-status todo))
                                 (org-priority-colored (todo-priority todo))
                                 (todo-title todo))
                          (when (todo-due-date todo)
                            (format t " ~A" (format-due-date-cli (todo-due-date todo))))
                          (format t "~%"))
                        (format t "~%~A~%"
                               (tui:colored (format nil "~D item~:P" (length filtered))
                                           :fg (theme-fg :bright-black))))
      (t (format t "~%No items found.~%~%"))))))))

(defun make-done-command ()
  "Create the 'done' subcommand to mark a TODO as completed."
  (clingon:make-command
   :name "done"
   :description "Mark a TODO as completed"
   :usage "SEARCH_TERM"
   :handler (lambda (cmd)
              (let* ((args (clingon:command-arguments cmd))
                     (search-term (when args (format nil "~{~A~^ ~}" args)))
                     (todos (load-todos)))
                (if search-term
                    (let ((matches (remove-if-not
                                   (lambda (item)
                                     (search (string-downcase search-term)
                                            (string-downcase (todo-title item))))
                                   todos)))
                      (cond
                        ((null matches)
                         (format t "No TODO found matching '~A'~%" search-term))
                        ((= (length matches) 1)
                         (let ((todo (first matches)))
                           (setf (todo-status todo) :completed)
                           (setf (todo-completed-at todo) (lt:now))
                           (save-todo todo)
                           (format t "~A Completed: ~A~%"
                                  (tui:colored "✓" :fg (theme-fg :green))
                                  (todo-title todo))))
                        (t
                         (format t "Multiple matches found:~%")
                         (dolist (todo matches)
                           (format t "  - ~A~%" (todo-title todo)))
                         (format t "Please be more specific.~%"))))
                    (format t "Usage: cloodoo done SEARCH_TERM~%"))))))

(defun make-stats-command ()
  "Create the 'stats' subcommand."
  (clingon:make-command
   :name "stats"
   :description "Show TODO statistics"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (let* ((todos (load-todos))
                     (total (length todos))
                     (pending (count-if (lambda (item) (eql (todo-status item) :pending)) todos))
                     (in-progress (count-if (lambda (item) (eql (todo-status item) :in-progress)) todos))
                     (completed (count-if (lambda (item) (eql (todo-status item) :completed)) todos))
                     (high (count-if (lambda (item) (eql (todo-priority item) :high)) todos))
                     (overdue (count-if (lambda (item)
                                         (and (todo-due-date item)
                                              (not (eql (todo-status item) :completed))
                                              (lt:timestamp< (todo-due-date item) (lt:now))))
                                       todos)))
                (format t "~%~A~%~%"
                       (tui:bold (tui:colored "  CLOODOO STATS  " :fg (theme-fg :black) :bg (theme-bg :cyan))))
                (format t "  Total TODOs:    ~D~%" total)
                (format t "  Pending:        ~A~%"
                       (tui:colored (format nil "~D" pending) :fg (theme-fg :white)))
                (format t "  In Progress:    ~A~%"
                       (tui:colored (format nil "~D" in-progress) :fg (theme-fg :cyan)))
                (format t "  Completed:      ~A~%"
                       (tui:colored (format nil "~D" completed) :fg (theme-fg :green)))
                (format t "~%")
                (format t "  High Priority:  ~A~%"
                       (tui:colored (format nil "~D" high) :fg (theme-fg :red)))
                (when (> overdue 0)
                  (format t "  Overdue:        ~A~%"
                         (tui:bold (tui:colored (format nil "~D" overdue) :fg (theme-fg :red)))))
                (format t "~%")))))

(defun make-compact-command ()
  "Create the 'compact' subcommand."
  (let ((yes-opt (clingon:make-option
                  :flag
                  :short-name #\y
                  :long-name "yes"
                  :key :yes
                  :description "Skip confirmation prompt")))
    (clingon:make-command
     :name "compact"
     :description "Remove old versions from the database to reclaim space"
     :options (list yes-opt)
     :handler (lambda (cmd)
                (block nil ; lint:suppress redundant-block
                  (let ((skip-confirm (clingon:getopt cmd :yes)))
                    (ensure-db-initialized)
                    (with-db (db)
                    ;; Count before
                    (let ((before (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM todos")))
                          (current (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM todos WHERE valid_to IS NULL"))))
                      (format t "Current todos: ~D~%" current)
                      (format t "Total rows before: ~D~%" before)
                      (format t "Old versions to remove: ~D~%~%" (- before current))
                      (when (= before current)
                        (format t "Nothing to compact.~%")
                        (return))
                      ;; Ask for confirmation unless --yes flag
                      (unless skip-confirm
                        (format t "This will permanently delete ~D old versions.~%" (- before current))
                        (format t "This cannot be undone. Continue? [y/N] ")
                        (finish-output)
                        (let ((response (read-line *standard-input* nil "")))
                          (unless (member response '("y" "Y" "yes" "Yes" "YES") :test #'string=)
                            (format t "Aborted.~%")
                            (return))))
                      ;; Delete superseded rows
                      (sqlite:execute-non-query db "DELETE FROM todos WHERE valid_to IS NOT NULL")
                      ;; Remove orphaned blobs (no longer referenced by any row)
                      (sqlite:execute-non-query db "
                        DELETE FROM blobs WHERE hash NOT IN (
                          SELECT description_hash FROM todos WHERE description_hash IS NOT NULL
                          UNION
                          SELECT location_info_hash FROM todos WHERE location_info_hash IS NOT NULL)")
                      ;; Vacuum to reclaim space
                      (sqlite:execute-non-query db "VACUUM")
                      ;; Count after
                      (let ((after (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM todos"))))
                        (format t "~%Total rows after: ~D~%" after)
                        (format t "Removed ~D old versions.~%" (- before after)))))))))))

(defun sql-escape-string (str)
  "Escape a string for SQL insertion (single quotes doubled)."
  (if (or (null str) (eql str :null))
      "NULL"
      (format nil "'~A'" (str:replace-all "'" "''" str))))

(defun make-dump-command ()
  "Create the 'dump' subcommand."
  (clingon:make-command
   :name "dump"
   :description "Dump the SQLite database as SQL statements"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (ensure-db-initialized)
              (format t "-- Cloodoo database dump~%")
              (format t "-- Generated: ~A~%~%" (lt:format-rfc3339-timestring nil (lt:now)))
              (format t "BEGIN TRANSACTION;~%~%")
              ;; Output schema
              (format t "-- Table: todos~%")
              (format t "CREATE TABLE IF NOT EXISTS todos (
  row_id INTEGER PRIMARY KEY AUTOINCREMENT,
  id TEXT NOT NULL,
  title TEXT NOT NULL,
  description TEXT,
  priority TEXT NOT NULL DEFAULT 'medium',
  status TEXT NOT NULL DEFAULT 'pending',
  scheduled_date TEXT,
  due_date TEXT,
  tags TEXT,
  location_info TEXT,
  url TEXT,
  created_at TEXT NOT NULL,
  completed_at TEXT,
  valid_from TEXT NOT NULL,
  valid_to TEXT,
  device_id TEXT,
  repeat_interval INTEGER,
  repeat_unit TEXT,
  enriching_p INTEGER DEFAULT 0
);~%~%")
              (format t "-- Table: tag_presets~%")
              (format t "CREATE TABLE IF NOT EXISTS tag_presets (
  slot INTEGER PRIMARY KEY,
  tags TEXT
);~%~%")
              (with-db (db)
                ;; Dump todos data
                (format t "-- Data: todos~%")
                (let ((rows (sqlite:execute-to-list db "
                  SELECT t.id, t.title,
                         COALESCE(b1.content, t.description) as description,
                         t.priority, t.status,
                         t.scheduled_date, t.due_date, t.tags,
                         COALESCE(b2.content, t.location_info) as location_info,
                         t.url, t.created_at, t.completed_at,
                         t.valid_from, t.valid_to, t.device_id, t.repeat_interval,
                         t.repeat_unit, t.enriching_p
                  FROM todos t
                  LEFT JOIN blobs b1 ON t.description_hash = b1.hash
                  LEFT JOIN blobs b2 ON t.location_info_hash = b2.hash
                  WHERE t.valid_to IS NULL
                  ORDER BY t.created_at")))
                  (dolist (row rows)
                    (destructuring-bind (id title description priority status
                                         scheduled-date due-date tags
                                         location-info url created-at completed-at
                                         valid-from valid-to device-id repeat-interval repeat-unit enriching-p) row
                      (format t "INSERT INTO todos (id, title, description, priority, status, scheduled_date, due_date, tags, location_info, url, created_at, completed_at, valid_from, valid_to, device_id, repeat_interval, repeat_unit, enriching_p) VALUES (~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A, ~A);~%" ; lint:suppress max-line-length
                              (sql-escape-string id)
                              (sql-escape-string title)
                              (sql-escape-string description)
                              (sql-escape-string priority)
                              (sql-escape-string status)
                              (sql-escape-string scheduled-date)
                              (sql-escape-string due-date)
                              (sql-escape-string tags)
                              (sql-escape-string location-info)
                              (sql-escape-string url)
                              (sql-escape-string created-at)
                              (sql-escape-string completed-at)
                              (sql-escape-string valid-from)
                              (sql-escape-string valid-to)
                              (sql-escape-string device-id)
                              (if (or (null repeat-interval) (eql repeat-interval :null)) "NULL" repeat-interval)
                              (sql-escape-string repeat-unit)
                              (if (or (null enriching-p) (eql enriching-p :null)) "0" enriching-p))))
                  (format t "~%-- ~D todos exported~%~%" (length rows)))
                ;; Dump tag_presets data
                (format t "-- Data: tag_presets~%")
                (let ((presets (sqlite:execute-to-list db "SELECT slot, tags FROM tag_presets ORDER BY slot")))
                  (dolist (preset presets)
                    (format t "INSERT INTO tag_presets (slot, tags) VALUES (~A, ~A);~%"
                            (first preset)
                            (sql-escape-string (second preset))))
                  (format t "~%-- ~D presets exported~%~%" (length presets))))
              (format t "COMMIT;~%"))))

(defun make-sync-server-command ()
  "Create the 'sync-server' subcommand for gRPC streaming sync."
  (let ((port-opt (clingon:make-option
                   :integer
                   :short-name #\p
                   :long-name "port"
                   :key :port
                   :initial-value 50051
                   :description "gRPC port to listen on"))
        (bind-opt (clingon:make-option
                   :string
                   :short-name #\b
                   :long-name "bind"
                   :key :bind
                   :initial-value "0.0.0.0"
                   :description "Address to bind to"))
        (no-tls-opt (clingon:make-option
                     :flag
                     :long-name "no-tls"
                     :key :no-tls
                     :description "Disable TLS (for testing)"))
        (hostname-opt (clingon:make-option
                       :string
                       :long-name "hostname"
                       :key :hostname
                       :description "Public hostname for ACME HTTPS and pairing URLs"))
        (no-http-opt (clingon:make-option
                      :flag
                      :long-name "no-http"
                      :key :no-http
                      :description "Do not start the HTTP/HTTPS server")))
    (clingon:make-command
     :name "sync-server"
     :description "Start gRPC streaming sync server for real-time sync"
     :options (list port-opt bind-opt no-tls-opt hostname-opt no-http-opt)
     :handler (lambda (cmd)
                (let ((port (clingon:getopt cmd :port))
                      (address (clingon:getopt cmd :bind))
                      (no-tls (clingon:getopt cmd :no-tls))
                      (hostname (clingon:getopt cmd :hostname))
                      (no-http (clingon:getopt cmd :no-http)))
                  (start-grpc-sync-server :port port :host address :require-tls (not no-tls))
                  ;; Start HTTP/HTTPS server unless --no-http
                  (unless no-http
                    (when hostname
                      (setf *server-hostname* hostname))
                    (if hostname
                        (start-server :hostname hostname)
                        (start-server :address "0.0.0.0")))
                  ;; Keep running until interrupted
                  (handler-case
                      (loop (sleep 1))
                    (#+sbcl sb-sys:interactive-interrupt
                     #+ccl ccl:interrupt-signal-condition
                     #-(or sbcl ccl) error ()
                     (format t "~%Shutting down...~%")
                     (stop-server)
                     (stop-grpc-sync-server))))))))

(defun make-sync-connect-command ()
  "Create the 'sync-connect' subcommand to connect TUI to a remote sync server."
  (let ((host-opt (clingon:make-option
                   :string
                   :short-name #\h
                   :long-name "host"
                   :key :host
                   :initial-value "localhost"
                   :description "Sync server host address"))
        (port-opt (clingon:make-option
                   :integer
                   :short-name #\p
                   :long-name "port"
                   :key :port
                   :initial-value 50051
                   :description "Sync server gRPC port"))
        (cert-opt (clingon:make-option
                   :string
                   :long-name "client-cert"
                   :key :client-cert
                   :description "Path to client certificate for mTLS"))
        (key-opt (clingon:make-option
                  :string
                  :long-name "client-key"
                  :key :client-key
                  :description "Path to client private key for mTLS")))
    (clingon:make-command
     :name "sync-connect"
     :description "Start TUI and connect to a remote sync server"
     :options (list host-opt port-opt cert-opt key-opt)
     :handler (lambda (cmd)
                (let ((host (clingon:getopt cmd :host))
                      (port (clingon:getopt cmd :port))
                      (client-cert (clingon:getopt cmd :client-cert))
                      (client-key (clingon:getopt cmd :client-key)))
                  ;; Initialize enrichment
                  (init-enrichment)
                  ;; Run with error handling that logs backtraces
                  (handler-bind ((error (lambda (e)
                                          (log-error-with-backtrace e)
                                          (signal e))))
                    #+sbcl
                    (handler-bind ((warning #'muffle-warning))
                      (let* ((model (make-initial-model)))
                        ;; Start sync client connection
                        (start-sync-client host port :model model
                                           :client-certificate client-cert
                                           :client-key client-key)
                        ;; Start TUI
                        (unwind-protect
                             (let ((program (tui:make-program model)))
                               (tui:run program))
                          ;; Cleanup sync client on exit
                          (stop-sync-client))))
                    #-sbcl
                    (let* ((model (make-initial-model)))
                      (start-sync-client host port :model model
                                           :client-certificate client-cert
                                           :client-key client-key)
                      (unwind-protect
                           (let ((program (tui:make-program model)))
                             (tui:run program))
                        (stop-sync-client)))))))))

(defun make-sync-upload-attachments-command ()
  "Create the 'sync-upload-attachments' subcommand to upload all local attachments to the sync server."
  (clingon:make-command
   :name "sync-upload-attachments"
   :description "Upload all local attachments to the sync server"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              ;; The handler runs long after make-sync-upload-attachments-command
              ;; has returned; return-from that block would signal a control
              ;; error at runtime (cloodoo-jw4)
              (block nil
              (format t "~%Connecting to sync server to upload attachments...~%~%")
              (handler-case
                  (progn
                    ;; Find paired sync config
                    (multiple-value-bind (host port server-id)
                        (find-paired-sync-config)
                      (unless server-id
                        (format t "~A No paired sync server found.~%"
                                (tui:colored "✗" :fg (theme-fg :red)))
                        (format t "Pair with a server first using QR code pairing.~%")
                        (return nil))

                      (let ((cert-path (namestring (paired-client-cert-file server-id)))
                            (key-path (namestring (paired-client-key-file server-id))))

                        (unless (and (probe-file cert-path) (probe-file key-path))
                          (format t "~A Client certificates not found.~%"
                                  (tui:colored "✗" :fg (theme-fg :red)))
                          (format t "Certificates missing for paired server ~A~%" server-id)
                          (return nil))

                      ;; Connect to sync server
                      (format t "Connecting to ~A:~A...~%" host port)
                      (start-sync-client host port
                                         :client-certificate cert-path
                                         :client-key key-path)

                      ;; Wait for connection
                      (sleep 1)

                      (unless (sync-client-connected-p)
                        (format t "~A Failed to connect to sync server~%"
                                (tui:colored "✗" :fg (theme-fg :red)))
                        (stop-sync-client)
                        (return nil))

                      (format t "~A Connected!~%~%" (tui:colored "✓" :fg (theme-fg :green)))

                      ;; Upload all attachments
                      (let ((result (upload-all-attachments-to-server)))
                        (if result
                            (progn
                              (format t "~%~A Upload complete!~%"
                                      (tui:colored "✓" :fg (theme-fg :green)))
                              (format t "  Uploaded: ~A~%" (getf result :uploaded))
                              (when (plusp (getf result :failed))
                                (format t "  ~A Failed: ~A~%"
                                        (tui:colored "⚠" :fg (theme-fg :yellow))
                                        (getf result :failed))))
                            (format t "~A Failed to upload attachments~%"
                                    (tui:colored "✗" :fg (theme-fg :red)))))

                        ;; Disconnect
                        (stop-sync-client))))
                (error (e)
                  (format t "~A Error: ~A~%"
                          (tui:colored "✗" :fg (theme-fg :red)) e)))))))

(defun make-sync-reset-command ()
  "Create the 'sync-reset' subcommand to force a multi-way resync."
  (let ((since-opt (clingon:make-option
                    :string
                    :short-name #\s
                    :long-name "since"
                    :key :since
                    :initial-value "full"
                    :description "Reset to timestamp (ISO 8601) or 'full' for complete resync")))
    (clingon:make-command
     :name "sync-reset"
     :description "Force a multi-way resync by resetting the last sync timestamp"
     :options (list since-opt)
     :handler (lambda (cmd)
                (block nil
                  (let ((since (clingon:getopt cmd :since)))
                  (format t "~%Connecting to sync server to broadcast reset...~%~%")
                  (handler-case
                      (progn
                        ;; Find paired sync config
                        (multiple-value-bind (host port server-id)
                            (find-paired-sync-config)
                          (unless server-id
                            (format t "~A No paired sync server found.~%"
                                    (tui:colored "✗" :fg (theme-fg :red)))
                            (format t "Pair with a server first using QR code pairing.~%")
                            (return))

                          (let ((cert-path (namestring (paired-client-cert-file server-id)))
                                (key-path (namestring (paired-client-key-file server-id))))

                            (unless (and (probe-file cert-path) (probe-file key-path))
                              (format t "~A Client certificates not found.~%"
                                      (tui:colored "✗" :fg (theme-fg :red)))
                              (format t "Certificates missing for paired server ~A~%" server-id)
                              (return))

                          ;; Connect to sync server
                          (format t "Connecting to ~A:~A...~%" host port)
                          (let* ((channel (ag-grpc:make-channel host port
                                                                :tls t
                                                                :tls-client-certificate cert-path
                                                                :tls-client-key key-path))
                                 (stub (make-todo-sync-stub channel))
                                 (stream (todo-sync-sync-stream stub)))

                            (unwind-protect
                                 (progn
                                   ;; Send init message
                                   (let ((init-msg (make-sync-init-message (get-device-id) "" (now-iso))))
                                     (ag-grpc:stream-send stream init-msg))

                                   ;; Wait for ACK
                                   (let ((ack-msg (ag-grpc:stream-read-message stream)))
                                     (unless (and ack-msg (eql (proto-msg-case ack-msg) :ack))
                                       (format t "~A Failed to get ACK from server~%"
                                               (tui:colored "✗" :fg (theme-fg :red)))
                                       (return)))

                                   (format t "~A Connected!~%~%" (tui:colored "✓" :fg (theme-fg :green)))

                                   ;; Send reset message
                                   (let* ((reset-to (if (string-equal since "full") "" since))
                                          (reset-msg (make-sync-reset-message (get-device-id) reset-to)))
                                     (ag-grpc:stream-send stream reset-msg)
                                     (if (string-equal since "full")
                                         (format t "~A Full sync reset broadcasted to all devices!~%~%"
                                                 (tui:colored "✓" :fg (theme-fg :green)))
                                         (format t "~A Sync reset broadcasted (since: ~A)~%~%"
                                                 (tui:colored "✓" :fg (theme-fg :green)) since))
                                     (format t "All connected devices will resync on their next connection.~%~%"))

                                   ;; Give the message time to be sent
                                   (sleep 0.5))

                              ;; Cleanup
                              (ignore-errors
                                (ag-grpc:stream-close-send stream)
                                (ag-grpc:channel-close channel)))))))
                    (error (e)
                      (format t "~A Error: ~A~%"
                              (tui:colored "✗" :fg (theme-fg :red)) e)))))))))

;;── Certificate Management Commands ────────────────────────────────────────────

(defun make-cert-init-command ()
  "Create the 'cert init' subcommand."
  (let ((force-opt (clingon:make-option
                    :flag
                    :short-name #\f
                    :long-name "force"
                    :key :force
                    :description "Force re-initialization (WARNING: invalidates all existing certificates)"))
        (days-opt (clingon:make-option
                   :integer
                   :short-name #\d
                   :long-name "days"
                   :key :days
                   :initial-value 3650
                   :description "CA certificate validity in days (default: 10 years)")))
    (clingon:make-command
     :name "init"
     :description "Initialize the Certificate Authority for mTLS"
     :options (list force-opt days-opt)
     :handler (lambda (cmd)
                (let ((force (clingon:getopt cmd :force))
                      (days (clingon:getopt cmd :days)))
                  (handler-case
                      (progn
                        (init-ca :force force :days days)
                        (init-server-cert :days (min days 365))
                        (format t "~%~A mTLS certificates initialized!~%"
                                (tui:colored "✓" :fg (theme-fg :green)))
                        (format t "~%You can now issue client certificates with:~%")
                        (format t "  cloodoo cert issue DEVICE_NAME~%~%"))
                    (error (e)
                      (format t "~A Error: ~A~%"
                              (tui:colored "✗" :fg (theme-fg :red)) e))))))))

(defun make-cert-issue-command ()
  "Create the 'cert issue' subcommand."
  (let ((days-opt (clingon:make-option
                   :integer
                   :short-name #\d
                   :long-name "days"
                   :key :days
                   :initial-value 365
                   :description "Certificate validity in days"))
        (port-opt (clingon:make-option
                   :integer
                   :short-name #\p
                   :long-name "port"
                   :key :port
                   :initial-value 9876
                   :description "HTTP server port for pairing URL"))
        (host-opt (clingon:make-option
                   :string
                   :short-name #\H
                   :long-name "host"
                   :key :host
                   :description "Hostname or IP for pairing URL (overrides auto-detection)"))
        (tls-opt (clingon:make-option
                  :flag
                  :long-name "tls"
                  :key :tls
                  :description "Use HTTPS with Let's Encrypt (requires --host with a domain name)"))
        (no-server-opt (clingon:make-option
                        :flag
                        :long-name "no-server"
                        :key :no-server
                        :description "Don't start pairing server, just create certificate")))
    (clingon:make-command
     :name "issue"
     :description "Issue a client certificate for a device"
     :usage "DEVICE_NAME"
     :options (list days-opt port-opt host-opt tls-opt no-server-opt)
     :handler (lambda (cmd)
                (let ((args (clingon:command-arguments cmd))
                      (days (clingon:getopt cmd :days))
                      (port (clingon:getopt cmd :port))
                      (host (clingon:getopt cmd :host))
                      (tls (clingon:getopt cmd :tls))
                      (no-server (clingon:getopt cmd :no-server)))
                  (if args
                      (let ((device-name (first args)))
                        (handler-case
                            (if no-server
                                ;; Just create the cert, no pairing server
                                (let ((passphrase (issue-client-cert device-name :days days)))
                                  (format t "~%~A Certificate created for '~A'~%"
                                          (tui:colored "✓" :fg (theme-fg :green)) device-name)
                                  (format t "~%Cert: ~A~%" (namestring (client-cert-file device-name)))
                                  (format t "Key:  ~A~%" (namestring (client-key-file device-name)))
                                  (format t "Passphrase: ~A~%~%" passphrase))
                                ;; Create cert and start pairing server
                                (let* ((request (create-pairing-request device-name))
                                       (token (pairing-request-token request))
                                       (passphrase (pairing-request-passphrase request))
                                       (ips (unless host (detect-local-ips)))
                                       (primary-ip
                                         (cond
                                           ;; --host flag provided
                                           (host host)
                                           ;; No IPs found
                                           ((null ips) "localhost")
                                           ;; Only one IP - use it
                                           ((null (rest ips)) (first ips))
                                           ;; Multiple IPs - let user choose
                                           (t (format t "~%Available network addresses:~%")
                                              (loop for ip in ips
                                                    for i from 1
                                                    do (format t "  ~A) ~A~A~%"
                                                               i ip
                                                               (if (str:starts-with-p "100." ip)
                                                                   (tui:colored " (VPN)" :fg (theme-fg :cyan))
                                                                   "")))
                                              (format t "~%Select address [1]: ")
                                              (force-output)
                                              (let* ((input (str:trim (read-line)))
                                                     (choice (if (zerop (length input))
                                                                 1
                                                                 (parse-integer input :junk-allowed t))))
                                                (if (and choice (>= choice 1) (<= choice (length ips)))
                                                    (nth (1- choice) ips)
                                                    (first ips))))))
                                       (effective-port (if tls (if (= port 9876) 443 port) port))
                                       (scheme (if tls "https" "http"))
                                       (port-str (if (or (and tls (= effective-port 443))
                                                         (and (not tls) (= effective-port 80)))
                                                     ""
                                                     (format nil ":~A" effective-port)))
                                       (url (format nil "~A://~A~A/pair/~A" scheme primary-ip port-str token)))
                                  (format t "~%~A Certificate created for '~A'~%"
                                          (tui:colored "✓" :fg (theme-fg :green)) device-name)
                                  (format t "~%Scan this QR code in the Cloodoo app, or run on the client:~%")
                                  (format t "  ~A~%~%" (tui:colored (format nil "cloodoo cert pair ~A" url) :fg (theme-fg :cyan)))
                                  ;; Try to generate QR code
                                  (let ((qr (generate-qr-ascii url)))
                                    (when qr
                                      (format t "~A~%" qr)))
                                  (format t "~A Link expires in 10 minutes.~%"
                                          (tui:colored "!" :fg (theme-fg :yellow)))
                                  (format t "~%Passphrase: ~A~%~%"
                                          (tui:bold (tui:colored passphrase :fg (theme-fg :green))))
                                  ;; Start server for pairing
                                  (if tls
                                      (start-server :port effective-port :address "0.0.0.0"
                                                    :hostname host)
                                      (start-server :port port :address "0.0.0.0"))
                                  (format t "Waiting for device to connect...~%")
                                  (format t "(Press Ctrl+C when done)~%~%")
                                  ;; Wait until interrupted or token consumed
                                  (handler-case
                                      (loop
                                        (sleep 2)
                                        (cleanup-expired-pairings)
                                        ;; Check if token was consumed (cert downloaded)
                                        (unless (get-pairing-request token)
                                          (format t "~%~A Device '~A' has downloaded its certificate.~%"
                                                  (tui:colored "✓" :fg (theme-fg :green)) device-name)
                                          (return)))
                                    (#+sbcl sb-sys:interactive-interrupt
                                     #+ccl ccl:interrupt-signal-condition
                                     #-(or sbcl ccl) error ()
                                     (format t "~%")))
                                  (stop-server)))
                          (usocket:address-in-use-error ()
                            (format t "~A Port ~A is already in use.~%"
                                    (tui:colored "✗" :fg (theme-fg :red)) port)
                            (format t "  Use --port to specify a different port, or stop the existing server.~%"))
                          (error (e)
                            (format t "~A Error: ~A~%"
                                    (tui:colored "✗" :fg (theme-fg :red)) e))))
                      (format t "Usage: cloodoo cert issue DEVICE_NAME~%")))))))

(defun make-cert-list-command ()
  "Create the 'cert list' subcommand."
  (clingon:make-command
   :name "list"
   :description "List all issued client certificates"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (if (ca-initialized-p)
                  (let ((certs (list-client-certs)))
                    (cond (certs
                          (format t "~%~A~%~%"
                                  (tui:bold "Issued Certificates"))
                          (format t "  ~30A ~12A ~A~%"
                                  "DEVICE" "STATUS" "ISSUED")
                          (format t "  ~30A ~12A ~A~%"
                                  "------" "------" "------")
                          (dolist (cert certs)
                            (let ((name (getf cert :name))
                                  (revoked (getf cert :revoked-p))
                                  (issued (getf cert :issued-at)))
                              (format t "  ~30A ~12A ~A~%"
                                      name
                                      (if revoked
                                          (tui:colored "REVOKED" :fg (theme-fg :red))
                                          (tui:colored "active" :fg (theme-fg :green)))
                                      (lt:format-timestring
                                       nil (lt:universal-to-timestamp issued)
                                       :format '(:year "-" (:month 2) "-" (:day 2))))))
                          (format t "~%"))
      (t (format t "~%No certificates issued yet.~%~%"))))
                  (format t "~%CA not initialized. Run 'cloodoo cert init' first.~%~%")))))

(defun make-cert-revoke-command ()
  "Create the 'cert revoke' subcommand."
  (clingon:make-command
   :name "revoke"
   :description "Revoke a client certificate"
   :usage "DEVICE_NAME"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if args
                    (let ((device-name (first args)))
                      (handler-case
                          (progn
                            (revoke-client-cert device-name)
                            (format t "~%~A Certificate for '~A' has been revoked.~%~%"
                                    (tui:colored "✓" :fg (theme-fg :green)) device-name))
                        (error (e)
                          (format t "~A Error: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) e))))
                    (format t "Usage: cloodoo cert revoke DEVICE_NAME~%"))))))

(defun make-cert-pair-command ()
  "Create the 'cert pair' subcommand."
  (clingon:make-command
   :name "pair"
   :description "Pair with a remote server to receive a client certificate"
   :usage "URL"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (cond (args (let ((url (first args)))
                      (handler-case
                          (pair-with-server url)
                        (error (e)
                          (format t "~A Error: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) e)))))
      (t
                      (format t "Usage: cloodoo cert pair URL~%~%")
                      (format t "Example: cloodoo cert pair http://192.168.1.100:9876/pair/abc123~%")))))))

(defun sanitize-device-id (device-id)
  "Sanitize a device ID to prevent path traversal attacks.
   Removes path separators and parent directory references."
  (unless device-id
    (error "Server did not return a device_id"))
  (let ((sanitized (str:replace-all "/" "" (str:replace-all "\\" "" device-id))))
    ;; Also reject if it contains .. or is empty after sanitization
    (when (or (zerop (length sanitized))
              (search ".." sanitized))
      (error "Invalid device_id received from server: ~A" device-id))
    sanitized))

(defun http-get (url)
  "GET a URL, returning (values body status-code) without signaling on HTTP errors."
  (handler-bind ((dex:http-request-failed
                   (lambda (e)
                     (return-from http-get
                       (values (dex:response-body e) (dex:response-status e))))))
    (dex:get url)))

(defun http-post (url &key content content-type)
  "POST to a URL, returning (values body status-code) without signaling on HTTP errors."
  (handler-bind ((dex:http-request-failed
                   (lambda (e)
                     (return-from http-post
                       (values (dex:response-body e) (dex:response-status e))))))
    (apply #'dex:post url
           (append
            (when content (list :content content))
            (when content-type (list :headers `(("content-type" . ,content-type))))))))

(defun parse-pairing-url (url)
  "Parse a pairing URL into (values host port token tls-p).
URL format: http[s]://HOST[:PORT]/pair/TOKEN"
  (let* ((tls-p (str:starts-with-p "https://" url))
         (without-scheme (cond ((str:starts-with-p "https://" url) (subseq url 8))
                               ((str:starts-with-p "http://" url) (subseq url 7))
                               (t url)))
         (path-start (position #\/ without-scheme))
         (host-port (subseq without-scheme 0 path-start))
         (path (when path-start (subseq without-scheme path-start)))
         (colon-pos (position #\: host-port))
         (host (if colon-pos (subseq host-port 0 colon-pos) host-port))
         (port (if colon-pos
                   (parse-integer (subseq host-port (1+ colon-pos)))
                   (if tls-p 443 9876)))
         (token (when (and path (str:starts-with-p "/pair/" path))
                  (subseq path 6))))
    (unless token
      (error "Invalid pairing URL. Expected format: https://HOST/pair/TOKEN"))
    (values host port token tls-p)))

(defun pair-with-server (url)
  "Execute the pairing flow: fetch info, download PEM cert/key, store locally."
  (multiple-value-bind (host port token tls-p) (parse-pairing-url url)
    (let ((base-url (format nil "~A://~A~A" (if tls-p "https" "http") host
                            (if (or (and tls-p (= port 443))
                                    (and (not tls-p) (= port 9876)))
                                "" (format nil ":~A" port)))))

      ;; Step 1: Get pairing info
      (format t "~%Connecting to ~A...~%" base-url)
      (multiple-value-bind (body status)
          (http-get (format nil "~A/pair/~A" base-url token))
        (unless (= status 200)
          (error "Pairing token not found or expired (HTTP ~A)" status))
        (let* ((info (jzon:parse body))
               (device-name (gethash "device_name" info))
               (expires-in (gethash "expires_in" info)))
          (format t "~A Server is offering certificate for '~A'~%"
                  (tui:colored "✓" :fg (theme-fg :green)) device-name)
          (format t "  Expires in ~A seconds~%~%" expires-in)

          ;; Step 2: Get server device ID for storage path
          (multiple-value-bind (dev-body dev-status)
              (http-get (format nil "~A/api/pair/status" base-url))
            (unless (= dev-status 200)
              (error "Failed to get server device info (HTTP ~A)" dev-status))
            (let* ((dev-info (jzon:parse dev-body))
                   (server-device-id (sanitize-device-id (gethash "device_id" dev-info))))

              ;; Step 3: Prompt for passphrase
              (format t "Enter passphrase: ")
              (force-output)
              (let ((passphrase (str:trim (read-line))))
                (when (zerop (length passphrase))
                  (error "Passphrase cannot be empty"))

                ;; Step 4: Download cert and key as PEM.  Send a SHA-256
                ;; proof of the passphrase, not the passphrase itself, so
                ;; plain-HTTP pairing doesn't leak the decryption secret
                ;; (cloodoo-st8).  Older servers only understand the raw
                ;; passphrase, so fall back once if the proof is rejected.
                (format t "Downloading certificate...~%")
                (multiple-value-bind (pem-body pem-status)
                    (http-post (format nil "~A/pair/~A/pem" base-url token)
                               :content (jzon:stringify
                                         (alexandria:plist-hash-table
                                          (list "passphrase_proof"
                                                (pairing-passphrase-proof passphrase))
                                          :test #'equal))
                               :content-type "application/json")
                  (when (= pem-status 403)
                    (format t "Server predates hashed pairing; sending passphrase directly.~%")
                    (multiple-value-setq (pem-body pem-status)
                      (http-post (format nil "~A/pair/~A/pem" base-url token)
                                 :content (jzon:stringify
                                           (alexandria:plist-hash-table
                                            (list "passphrase" passphrase)
                                            :test #'equal))
                                 :content-type "application/json")))
                  (unless (= pem-status 200)
                    (error "Failed to download certificate (HTTP ~A). Token may have expired."
                           pem-status))

                  ;; Response is encrypted — decrypt with the passphrase
                  (let* ((encrypted-data (jzon:parse pem-body))
                         (pem-data (jzon:parse
                                    (decrypt-with-passphrase encrypted-data passphrase)))
                         (cert-pem (gethash "cert" pem-data))
                         (key-pem (gethash "key" pem-data))
                         (ca-pem (gethash "ca_cert" pem-data))
                         (cert-path (paired-client-cert-file server-device-id))
                         (key-path (paired-client-key-file server-device-id))
                         (ca-path (paired-ca-cert-file server-device-id)))

                    ;; Save cert
                    (ensure-directories-exist cert-path)
                    (with-open-file (stream cert-path :direction :output
                                                      :if-exists :supersede)
                      (write-string cert-pem stream))

                    ;; Save key with restricted permissions
                    (with-open-file (stream key-path :direction :output
                                                     :if-exists :supersede)
                      (write-string key-pem stream))
                    (uiop:run-program (list "chmod" "600" (namestring key-path))
                                      :ignore-error-status t)

                    ;; Save CA cert for mTLS verification
                    (when ca-pem
                      (with-open-file (stream ca-path :direction :output
                                                      :if-exists :supersede)
                        (write-string ca-pem stream)))

                    ;; Save sync config for auto-connect
                    (let ((sync-config-path (paired-sync-config-file server-device-id)))
                      (with-open-file (stream sync-config-path :direction :output
                                                               :if-exists :supersede
                                                               :if-does-not-exist :create)
                        (let ((config (make-hash-table :test #'equal)))
                          (setf (gethash "host" config) host)
                          (setf (gethash "port" config) 50051)
                          (jzon:stringify config :stream stream))))

                    ;; Success
                    (format t "~%~A Pairing complete!~%"
                            (tui:colored "✓" :fg (theme-fg :green)))
                    (format t "~%Certificate stored in:~%")
                    (format t "  ~A~%" (namestring cert-path))
                    (format t "  ~A~%" (namestring key-path))
                    (when ca-pem
                      (format t "  ~A~%" (namestring ca-path)))
                    (format t "~%Cloodoo will auto-connect to this server on next launch.~%~%")))))))))))

(defun make-cert-command ()
  "Create the 'cert' command group."
  (clingon:make-command
   :name "cert"
   :description "Manage mTLS certificates for secure sync"
   :usage "[command]"
   :handler (lambda (cmd)
              ;; Default: show help
              (clingon:print-usage cmd t))
   :sub-commands (list (make-cert-init-command)
                       (make-cert-issue-command)
                       (make-cert-pair-command)
                       (make-cert-list-command)
                       (make-cert-revoke-command))))

;;── Enrichment Command ─────────────────────────────────────────────────────────

(defun make-enrich-pending-command ()
  "Create the 'enrich-pending' subcommand for background enrichment."
  (clingon:make-command
   :name "enrich-pending"
   :description "Enrich TODOs that are pending enrichment (internal use)"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (let* ((todos (load-todos))
                     (pending (remove-if-not #'todo-enriching-p todos))
                     (local-enrichment-needed nil))
                (when pending
                  (dolist (todo pending)
                    ;; Try sync first - if successful, server will enrich
                    (let ((sync-pushed (sync-push-todo todo)))
                      (unless sync-pushed
                        ;; Sync failed, need local enrichment
                        (push todo local-enrichment-needed))))
                  ;; Do local enrichment for TODOs that couldn't sync
                  (when local-enrichment-needed
                    (init-enrichment)
                    (dolist (todo (nreverse local-enrichment-needed))
                      (handler-case
                          (let ((enriched (enrich-todo-input (todo-title todo)
                                                              (todo-description todo))))
                            (when enriched
                              (when (getf enriched :title)
                                (setf (todo-title todo) (getf enriched :title)))
                              (when (getf enriched :description)
                                (setf (todo-description todo) (getf enriched :description)))
                              (when (getf enriched :priority)
                                (setf (todo-priority todo) (getf enriched :priority)))
                              (when (getf enriched :category)
                                (let ((tag (category-to-tag (getf enriched :category))))
                                  (when tag
                                    (setf (todo-tags todo) (list tag)))))
                              (when (getf enriched :scheduled-date)
                                (setf (todo-scheduled-date todo) (getf enriched :scheduled-date)))
                              (when (getf enriched :due-date)
                                (setf (todo-due-date todo) (getf enriched :due-date)))
                              (when (getf enriched :location-info)
                                (setf (todo-location-info todo) (getf enriched :location-info)))))
                        (error (e)
                          (declare (ignore e))))
                      ;; Clear enriching flag regardless of success/failure
                      (setf (todo-enriching-p todo) nil)
                      (save-todo todo))))))))

;;── Native Messaging for Browser Extension ────────────────────────────────────

(defun native-host-log (format-string &rest args)
  "Write debug log for native messaging host."
  (let ((log-file (merge-pathnames "native-host.log" (cache-directory))))
    (ensure-directories-exist log-file)
    (with-open-file (stream log-file
                            :direction :output
                            :if-exists :append
                            :if-does-not-exist :create)
      (format stream "[~A] " (lt:format-timestring nil (lt:now) :format '(:hour ":" :min ":" :sec)))
      (apply #'format stream format-string args)
      (terpri stream))))

(defun read-native-message (input-stream)
  "Read a native messaging message from INPUT-STREAM.
   Format: 4-byte little-endian length + JSON payload.
   Times out after 5 seconds."
  (handler-case
      (sb-sys:with-deadline (:seconds 5)
        ;; Read 4-byte length prefix
        (let ((b0 (read-byte input-stream nil nil))
              (b1 (read-byte input-stream nil nil))
              (b2 (read-byte input-stream nil nil))
              (b3 (read-byte input-stream nil nil)))
          (when (and b0 b1 b2 b3)
            (let ((length (+ b0 (ash b1 8) (ash b2 16) (ash b3 24))))
              ;; Safety check: Chrome limits messages to 1MB
              (when (and (> length 0) (< length 1048576))
                (let ((json-bytes (make-array length :element-type '(unsigned-byte 8))))
                  (read-sequence json-bytes input-stream)
                  ;; Convert UTF-8 bytes to string and parse JSON
                  (let ((json-string (flexi-streams:octets-to-string json-bytes :external-format :utf-8)))
                    (jzon:parse json-string))))))))
    (sb-sys:deadline-timeout ()
      (native-host-log "Timeout waiting for message")
      nil)))

(defun write-native-message (data output-stream)
  "Write a native messaging response to OUTPUT-STREAM.
   Format: 4-byte little-endian length + JSON payload."
  (let* ((json-string (jzon:stringify data))
         (json-bytes (flexi-streams:string-to-octets json-string :external-format :utf-8))
         (length (length json-bytes)))
    ;; Write 4-byte length prefix (little-endian)
    (write-byte (logand length #xff) output-stream)
    (write-byte (logand (ash length -8) #xff) output-stream)
    (write-byte (logand (ash length -16) #xff) output-stream)
    (write-byte (logand (ash length -24) #xff) output-stream)
    ;; Write UTF-8 JSON payload as bytes
    (write-sequence json-bytes output-stream)
    (force-output output-stream)))

(defun db-todo-exists-p (id)
  "Check if a current (non-superseded) TODO with the given ID exists."
  (with-db (db)
    (let ((result (sqlite:execute-single db
                    "SELECT 1 FROM todos WHERE id = ? AND valid_to IS NULL" id)))
      (not (null result)))))

(defun sync-push-todo (todo)
  "Push a single todo to the sync server as a one-shot gRPC operation.
   Connects, performs the SyncStream handshake, sends the upsert, and disconnects.
   Used by the native host to immediately sync browser extension TODOs.
   Returns T on success, NIL on failure.  Errors are logged but never propagated."
  (handler-case
      (multiple-value-bind (host port server-id) (find-paired-sync-config)
        (unless host
          (native-host-log "No sync config found, skipping sync push")
          (return-from sync-push-todo nil))
        (native-host-log "Sync push to ~A:~A" host port)
        (let* ((cert-file (paired-client-cert-file server-id))
               (key-file (paired-client-key-file server-id))
               (use-tls (and (probe-file cert-file) (probe-file key-file)))
               (channel nil)
               (stream nil))
          ;; Disable ENABLE_PUSH (deprecated in RFC 9113, gRPC doesn't use server push)
          (let ((push-setting (assoc ag-http2::+settings-enable-push+
                                     ag-http2::*default-settings*)))
            (when push-setting
              (setf (rest push-setting) 0)))
          (unwind-protect
               (progn
                 ;; Connect to sync server
                 (setf channel
                       (if use-tls
                           (ag-grpc:make-channel host port
                                                 :tls t
                                                 :tls-client-certificate (namestring cert-file)
                                                 :tls-client-key (namestring key-file))
                           (ag-grpc:make-channel host port :tls nil)))
                 (let ((stub (make-todo-sync-stub channel)))
                   (setf stream (todo-sync-sync-stream stub)))
                 ;; Send SyncInit with since=now to minimize pending changes
                 (let ((now (now-iso)))
                   (ag-grpc:stream-send stream
                     (make-sync-init-message (get-device-id) now now)))
                 ;; Read SyncAck
                 (let ((ack-msg (ag-grpc:stream-read-message stream)))
                   (unless (and ack-msg (eql (proto-msg-case ack-msg) :ack))
                     (native-host-log "Sync push: no ACK received")
                     (return-from sync-push-todo nil))
                   (let* ((ack (proto-msg-ack ack-msg))
                          (error-msg (proto-ack-error ack))
                          (pending (proto-ack-pending-changes ack)))
                     (when (and error-msg (plusp (length error-msg)))
                       (native-host-log "Sync push rejected: ~A" error-msg)
                       (return-from sync-push-todo nil))
                     ;; Drain any pending changes the server sends
                     (dotimes (i pending)
                       (ag-grpc:stream-read-message stream))))
                 ;; Send the upsert
                 (ag-grpc:stream-send stream
                   (make-sync-upsert-message (get-device-id) todo))
                 (native-host-log "Sync push: sent todo ~A" (todo-id todo))
                 ;; Give server time to receive and process the message before closing
                 (sleep 0.5)
                 t)
            ;; Cleanup
            (when stream
              (handler-case (ag-grpc:stream-close-send stream) (error () nil)))
            (when channel
              (handler-case (ag-grpc:channel-close channel) (error () nil))))))
    (error (e)
      (native-host-log "Sync push failed (non-fatal): ~A" e)
      nil)))

(defun handle-native-create-todo (message)
  "Handle a createTodo message from the browser extension.
   Creates the TODO immediately and returns, then spawns background enrichment.
   If client_id is provided and a todo with that ID already exists, returns
   success without creating a duplicate (idempotent)."
  (let* ((todo-data (gethash "todo" message))
         (title (gethash "title" todo-data))
         (client-id (let ((cid (gethash "client_id" todo-data)))
                      (when (and cid (stringp cid) (plusp (length cid))) cid)))
         (description (let ((d (gethash "description" todo-data)))
                        (unless (or (null d) (eq d 'null)) d)))
         (priority-str (or (gethash "priority" todo-data) "medium"))
         (priority (intern (string-upcase priority-str) :keyword))
         (scheduled-date-str (gethash "scheduled_date" todo-data))
         (scheduled-date (when (and scheduled-date-str (not (eq scheduled-date-str 'null)) (stringp scheduled-date-str))
                           (handler-case (lt:parse-timestring scheduled-date-str)
                             (error () nil))))
         (tags-raw (gethash "tags" todo-data))
         (tags (when (and tags-raw (not (eq tags-raw 'null)))
                 (parse-tags (if (stringp tags-raw)
                                 tags-raw
                                 (coerce tags-raw 'list)))))
         (url (let ((u (gethash "url" todo-data)))
                (unless (or (null u) (eq u 'null)) u))))
    ;; Idempotency: if client_id provided and todo already exists, return success
    (when (and client-id (db-todo-exists-p client-id))
      (native-host-log "TODO already exists for client_id ~A, skipping" client-id)
      (let ((response (make-hash-table :test #'equal)))
        (setf (gethash "success" response) t)
        (setf (gethash "duplicate" response) t)
        (return-from handle-native-create-todo response)))
    (if title
        ;; Create TODO immediately with raw data, mark for async enrichment
        (let ((todo (make-todo title
                               :description description
                               :priority priority
                               :scheduled-date scheduled-date
                               :tags tags
                               :url url)))
          ;; Use client-provided ID for idempotency instead of the generated one
          (when client-id
            (setf (todo-id todo) client-id))
          ;; Mark as needing enrichment
          (setf (todo-enriching-p todo) t)
          (save-todo todo)
          (native-host-log "Created TODO: ~A (pending enrichment)" title)
          ;; Push to sync server - if successful, server will enrich
          (let ((sync-pushed (sync-push-todo todo)))
            ;; Only spawn local enrichment if sync push failed
            (unless sync-pushed
              (handler-case
                  (let ((exe-path (get-cloodoo-executable)))
                    (native-host-log "Sync unavailable, spawning local enrichment: ~A enrich-pending" exe-path)
                    (uiop:launch-program (list exe-path "enrich-pending")
                                         :output nil
                                         :error-output nil))
                (error (e)
                  (native-host-log "Enrichment spawn failed (non-fatal): ~A" e)))))
          ;; Return success immediately
          (let ((response (make-hash-table :test #'equal)))
            (setf (gethash "success" response) t)
            (setf (gethash "enriching" response) t)
            (setf (gethash "todo" response) (todo-to-hash-table todo))
            response))
        ;; Return error if no title
        (let ((response (make-hash-table :test #'equal)))
          (setf (gethash "success" response) nil)
          (setf (gethash "error" response) "Missing title")
          response))))

(defun dom-samples-directory ()
  "Return the directory for storing DOM samples for analysis."
  (ensure-cache-directory)
  (merge-pathnames "dom-samples/" (cache-directory)))

(defun handle-native-record-dom (message)
  "Handle a recordDom message from the browser extension.
   Saves the DOM/HTML content for later analysis to improve extraction."
  (let* ((url (gethash "url" message))
         (html (gethash "html" message))
         (site (gethash "site" message))  ; e.g., 'gmail', 'outlook'
         (extraction-result (gethash "extractionResult" message)))
    (if (and url html)
        (handler-case
            (let* ((samples-dir (dom-samples-directory))
                   (timestamp (lt:format-timestring nil (lt:now)
                                :format '(:year :month :day "-" :hour :min :sec)))
                   ;; Sanitize site name: remove path separators and limit to alphanumeric+dash
                   (safe-site (if site
                                  (remove-if-not (lambda (c) (or (alphanumericp c) (char= c #\-)))
                                                 site)
                                  "unknown"))
                   (filename (format nil "~A-~A.html" safe-site timestamp))
                   (filepath (merge-pathnames filename samples-dir))
                   (meta-filepath (merge-pathnames (format nil "~A-~A.json" safe-site timestamp)
                                                   samples-dir)))
              ;; Ensure directory exists
              (ensure-directories-exist filepath)
              ;; Write HTML content
              (with-open-file (stream filepath
                                      :direction :output
                                      :if-exists :supersede
                                      :if-does-not-exist :create
                                      :external-format :utf-8)
                (write-string html stream))
              ;; Write metadata
              (with-open-file (stream meta-filepath
                                      :direction :output
                                      :if-exists :supersede
                                      :if-does-not-exist :create
                                      :external-format :utf-8)
                (let ((meta (make-hash-table :test #'equal)))
                  (setf (gethash "url" meta) url)
                  (setf (gethash "site" meta) safe-site)
                  (setf (gethash "timestamp" meta) timestamp)
                  (setf (gethash "extractionResult" meta) extraction-result)
                  (write-string (jzon:stringify meta) stream)))
              (native-host-log "Saved DOM sample: ~A" filename)
              (let ((response (make-hash-table :test #'equal)))
                (setf (gethash "success" response) t)
                (setf (gethash "filename" response) filename)
                response))
          (error (e)
            (native-host-log "Error saving DOM: ~A" e)
            (let ((response (make-hash-table :test #'equal)))
              (setf (gethash "success" response) nil)
              (setf (gethash "error" response) (format nil "~A" e))
              response)))
        ;; Missing required fields
        (let ((response (make-hash-table :test #'equal)))
          (setf (gethash "success" response) nil)
          (setf (gethash "error" response) "Missing url or html")
          response))))

(defun handle-native-get-tags (message)
  "Handle a getTags message from the browser extension.
   Returns a list of all unique tags used across todos."
  (declare (ignore message))
  (handler-case
      (let* ((todos (load-todos))
             (all-tags (make-hash-table :test #'equal)))
        ;; Collect unique tags from all todos
        (dolist (todo todos)
          (dolist (tag (todo-tags todo))
            (when (and tag (stringp tag))
              (setf (gethash tag all-tags) t))))
        ;; Convert to sorted list
        (let ((tags-list (sort (loop for tag being the hash-keys of all-tags
                                     collect tag)
                               #'string<)))
          (let ((response (make-hash-table :test #'equal)))
            (setf (gethash "success" response) t)
            (setf (gethash "tags" response) (coerce tags-list 'vector))
            response)))
    (error (e)
      (native-host-log "Error getting tags: ~A" e)
      (let ((response (make-hash-table :test #'equal)))
        (setf (gethash "success" response) nil)
        (setf (gethash "error" response) (format nil "~A" e))
        response))))

(defun make-native-host-command ()
  "Create the 'native-host' subcommand for browser extension native messaging."
  (clingon:make-command
   :name "native-host"
   :description "Native messaging host for browser extension (internal use)"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              ;; CRITICAL: Save original stdout fd and redirect standard *standard-output*
              ;; to stderr to prevent any log messages from polluting the binary protocol.
              ;; Chrome expects only 4-byte length prefix + JSON on stdout (fd 1).
              (let ((original-stdout-fd (sb-posix:dup 1))) ; Save original stdout
                (unwind-protect
                    (progn
                      ;; Redirect the Lisp *standard-output* to stderr
                      (setf *standard-output* *error-output*)
                      (native-host-log "Native host started")
                      ;; Use SBCL's file descriptor streams for binary I/O
                      ;; Use the saved original stdout fd for output
                      (let ((input-stream (sb-sys:make-fd-stream 0
                                                :input t
                                                :element-type '(unsigned-byte 8)
                                                :buffering :full
                                                :name "stdin-binary"))
                            (output-stream (sb-sys:make-fd-stream original-stdout-fd
                                                 :output t
                                                 :element-type '(unsigned-byte 8)
                                                 :buffering :none
                                                 :name "stdout-binary")))
                (unwind-protect
                    (handler-case
                        (progn
                          (native-host-log "Reading message...")
                          (let ((message (read-native-message input-stream)))
                            (native-host-log "Message received: ~A" (if message "yes" "nil"))
                            (when message
                              (let* ((action (gethash "action" message))
                                     (_ (native-host-log "Action: ~A" action))
                                     (response
                                       (cond
                                         ((string= action "createTodo")
                                          (native-host-log "Creating TODO...")
                                          (handle-native-create-todo message))
                                         ((string= action "ping")
                                          (native-host-log "Ping received")
                                          (let ((r (make-hash-table :test #'equal)))
                                            (setf (gethash "success" r) t)
                                            (setf (gethash "pong" r) t)
                                            r))
                                         ((string= action "recordDom")
                                          (native-host-log "Recording DOM sample...")
                                          (handle-native-record-dom message))
                                         ((string= action "getTags")
                                          (native-host-log "Getting tags...")
                                          (handle-native-get-tags message))
                                         (t
                                          (native-host-log "Unknown action: ~A" action)
                                          (let ((r (make-hash-table :test #'equal)))
                                            (setf (gethash "success" r) nil)
                                            (setf (gethash "error" r) "Unknown action")
                                            r)))))
                                (declare (ignore _))
                                (native-host-log "Sending response...")
                                (write-native-message response output-stream)
                                (native-host-log "Response sent")))))
                      (error (e)
                        (native-host-log "ERROR: ~A" e)
                        (let ((r (make-hash-table :test #'equal)))
                          (setf (gethash "success" r) nil)
                          (setf (gethash "error" r) (format nil "~A" e))
                          (write-native-message r output-stream))))
                  ;; Cleanup streams (inner unwind-protect)
                  (native-host-log "Cleaning up and exiting")
                  (when input-stream (close input-stream))
                  (when output-stream (close output-stream)))))
                  ;; Cleanup saved stdout fd (outer unwind-protect)
                  (sb-posix:close original-stdout-fd)))
              ;; Explicitly exit to prevent clingon from doing anything else
              (uiop:quit 0))))

;;── Install Native Messaging Host ─────────────────────────────────────────────

(defun get-cloodoo-executable ()
  "Get the path to the cloodoo executable."
  (or
   ;; Best option: the currently running executable (works when compiled)
   (let ((self (namestring sb-ext:*runtime-pathname*)))
     (when (and self (probe-file self)) self))
   ;; Check if we're running from a known location
   (let ((exe (merge-pathnames "cloodoo" (uiop:getcwd))))
     (when (probe-file exe) (namestring exe)))
   ;; Check the git/cloodoo build directory
   (let ((exe (merge-pathnames "git/cloodoo/cloodoo" (user-homedir-pathname))))
     (when (probe-file exe) (namestring exe)))
   ;; Check common install locations
   (let ((exe "/usr/local/bin/cloodoo"))
     (when (probe-file exe) exe))
   (let ((exe (merge-pathnames "bin/cloodoo" (user-homedir-pathname))))
     (when (probe-file exe) (namestring exe)))
   ;; Fall back to just "cloodoo" and hope it's in PATH
   "cloodoo"))

(defun native-messaging-manifest (extension-id)
  "Generate the native messaging host manifest JSON."
  (let ((manifest (make-hash-table :test #'equal))
        (exe-path (get-cloodoo-executable)))
    (setf (gethash "name" manifest) "com.cloodoo.native")
    (setf (gethash "description" manifest) "Cloodoo TODO manager native messaging host")
    (setf (gethash "path" manifest) exe-path)
    (setf (gethash "type" manifest) "stdio")
    (setf (gethash "allowed_origins" manifest)
          (if extension-id
              (vector (format nil "chrome-extension://~A/" extension-id))
              ;; Allow any extension during development
              (vector "chrome-extension://*/")))
    manifest))

(defun get-native-host-dirs ()
  "Get native messaging host directories for all supported browsers.
   Returns a list of (browser-name directory-path manifest-type) triples.
   manifest-type is :chrome or :firefox (they use different JSON keys)."
  (let ((os (uiop:operating-system))
        (home (user-homedir-pathname))
        (dirs nil))
    (cond
      ;; Linux
      ((or (search "linux" (string-downcase os))
           (eql os :linux))
       (let ((chrome-dir (merge-pathnames ".config/google-chrome/NativeMessagingHosts/" home))
             (chrome-beta-dir (merge-pathnames ".config/google-chrome-beta/NativeMessagingHosts/" home))
             (chrome-unstable-dir (merge-pathnames ".config/google-chrome-unstable/NativeMessagingHosts/" home))
             (chromium-dir (merge-pathnames ".config/chromium/NativeMessagingHosts/" home))
             (firefox-dir (merge-pathnames ".mozilla/native-messaging-hosts/" home)))
         (when (probe-file (merge-pathnames ".config/google-chrome/" home))
           (push (list "Google Chrome" chrome-dir :chrome) dirs))
         (when (probe-file (merge-pathnames ".config/google-chrome-beta/" home))
           (push (list "Google Chrome Beta" chrome-beta-dir :chrome) dirs))
         (when (probe-file (merge-pathnames ".config/google-chrome-unstable/" home))
           (push (list "Google Chrome Unstable" chrome-unstable-dir :chrome) dirs))
         (when (probe-file (merge-pathnames ".config/chromium/" home))
           (push (list "Chromium" chromium-dir :chrome) dirs))
         (when (probe-file (merge-pathnames ".mozilla/" home))
           (push (list "Firefox" firefox-dir :firefox) dirs))
         ;; If no browsers detected, default to Chromium
         (unless dirs
           (push (list "Chromium" chromium-dir :chrome) dirs))))
      ;; macOS
      ((or (search "darwin" (string-downcase os))
           (eql os :darwin)
           (search "macos" (string-downcase os)))
       (push (list "Google Chrome"
                   (merge-pathnames "Library/Application Support/Google/Chrome/NativeMessagingHosts/" home)
                   :chrome)
             dirs)
       (push (list "Google Chrome Beta"
                   (merge-pathnames "Library/Application Support/Google/Chrome Beta/NativeMessagingHosts/" home)
                   :chrome)
             dirs)
       (push (list "Google Chrome Dev"
                   (merge-pathnames "Library/Application Support/Google/Chrome Dev/NativeMessagingHosts/" home)
                   :chrome)
             dirs)
       (push (list "Chromium"
                   (merge-pathnames "Library/Application Support/Chromium/NativeMessagingHosts/" home)
                   :chrome)
             dirs)
       (push (list "Firefox"
                   (merge-pathnames "Library/Application Support/Mozilla/NativeMessagingHosts/" home)
                   :firefox)
             dirs))
      ;; Windows
      ((or (search "windows" (string-downcase os))
           (search "win" (string-downcase os))
           (eql os :windows))
       (push (list "Chrome/Chromium"
                   (merge-pathnames "AppData/Local/Cloodoo/" home)
                   :chrome)
             dirs))
      ;; Default
      (t
       (push (list "Chromium"
                   (merge-pathnames ".config/chromium/NativeMessagingHosts/" home)
                   :chrome)
             dirs)))
    (nreverse dirs)))

(defun create-native-host-wrapper (wrapper-path cloodoo-path)
  "Create a wrapper script that invokes 'cloodoo native-host'."
  (let ((os (uiop:operating-system)))
    (cond
      ;; Windows batch file
      ((or (search "windows" (string-downcase os))
           (search "win" (string-downcase os)))
       (with-open-file (stream wrapper-path
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
         (format stream "@echo off~%")
         (format stream "\"~A\" native-host~%" cloodoo-path)))
      ;; Unix shell script
      (t
       (with-open-file (stream wrapper-path
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
         (format stream "#!/bin/sh~%")
         (format stream "exec \"~A\" native-host~%" cloodoo-path))
       ;; Make executable
       (uiop:run-program (list "chmod" "+x" (namestring wrapper-path))
                        :ignore-error-status t)))))

(defun make-install-native-host-command ()
  "Create the 'setup-extension' subcommand."
  (let ((extension-id-opt (clingon:make-option
                           :string
                           :short-name #\e
                           :long-name "extension-id"
                           :key :extension-id
                           :description "Chrome extension ID (default: the id pinned by the key in manifest.json)"
                           :initial-value "lkagblncncheiiddbnpnoodghgjgagde")))
    (clingon:make-command
     :name "setup-extension"
     :aliases '("install-native-host")
     :description "Set up the browser extension for Chrome, Chromium, and Firefox"
     :options (list extension-id-opt)
     :handler (lambda (cmd)
                (let* ((extension-id (clingon:getopt cmd :extension-id))
                       (browser-dirs (get-native-host-dirs))
                       (cloodoo-exe (get-cloodoo-executable))
                       (is-windows (search "win" (string-downcase (uiop:operating-system))))
                       (wrapper-name (if is-windows
                                         "cloodoo-native-host.bat"
                                         "cloodoo-native-host"))
                       (installed-count 0))
                  (dolist (entry browser-dirs)
                    (destructuring-bind (browser-name host-dir manifest-type) entry
                      (let ((wrapper-path (merge-pathnames wrapper-name host-dir))
                            (manifest-file (merge-pathnames "com.cloodoo.native.json" host-dir)))
                        ;; Ensure directory exists
                        (ensure-directories-exist host-dir)
                        ;; Create wrapper script
                        (create-native-host-wrapper wrapper-path cloodoo-exe)
                        ;; Create manifest with correct format for this browser
                        (let ((manifest (make-hash-table :test #'equal)))
                          (setf (gethash "name" manifest) "com.cloodoo.native")
                          (setf (gethash "description" manifest) "Cloodoo TODO manager native messaging host")
                          (setf (gethash "path" manifest) (namestring wrapper-path))
                          (setf (gethash "type" manifest) "stdio")
                          (case manifest-type
                            (:chrome
                             (setf (gethash "allowed_origins" manifest)
                                   (vector (format nil "chrome-extension://~A/" extension-id))))
                            (:firefox
                             (setf (gethash "allowed_extensions" manifest)
                                   (vector "cloodoo@moxielogic.com"))))
                          ;; Write manifest
                          (with-open-file (stream manifest-file
                                                  :direction :output
                                                  :if-exists :supersede
                                                  :if-does-not-exist :create)
                            (jzon:stringify manifest :stream stream :pretty t)))
                        (format t "~A ~A~%" (tui:colored "✓" :fg (theme-fg :green)) browser-name)
                        (format t "  Manifest: ~A~%" manifest-file)
                        (incf installed-count))))
                  (format t "~%Wrapper script: ~A~%" (merge-pathnames wrapper-name
                                                        (second (first browser-dirs))))
                  (format t "Cloodoo path:   ~A~%" cloodoo-exe)
                  (format t "Extension ID:   ~A~%" extension-id)
                  (format t "~%Installed for ~D browser~:P.~%" installed-count)
                  ;; Windows-specific instructions
                  (when is-windows
                    (format t "~%~A Windows Registry Setup Required:~%"
                           (tui:colored "!" :fg (theme-fg :yellow)))
                    (format t "Run this in an elevated Command Prompt:~%~%")
                    (format t "  REG ADD \"HKCU\\Software\\Google\\Chrome\\NativeMessagingHosts\\com.cloodoo.native\" /ve /t REG_SZ /d \"~A\" /f~%~%"
                           (namestring (merge-pathnames "com.cloodoo.native.json"
                                                        (second (first browser-dirs))))))
                  (format t "~%Restart your browser for changes to take effect.~%"))))))

;;── Export Command ─────────────────────────────────────────────────────────────

(defun make-notify-command ()
  "Create the 'notify' subcommand: desktop notifications for due and
   overdue TODOs, meant to run from the packaged systemd user timer
   (cloodoo-6he)."
  (clingon:make-command
   :name "notify"
   :description "Send desktop notifications for due and overdue TODOs"
   :handler
   (lambda (cmd)
     (declare (ignore cmd))
     (let* ((todos (load-todos))
            (today (local-today))
            (tomorrow (lt:timestamp+ today 1 :day))
            (notify-send (ignore-errors
                           (string-trim '(#\Newline #\Space)
                                        (uiop:run-program '("which" "notify-send")
                                                          :output :string))))
            (actionable
              (remove-if-not
               (lambda (todo)
                 (and (member (todo-status todo) '(:pending :in-progress))
                      (or (and (todo-due-date todo)
                               (lt:timestamp< (todo-due-date todo) tomorrow))
                          (and (todo-scheduled-date todo)
                               (lt:timestamp< (todo-scheduled-date todo) tomorrow)))))
               todos)))
       (dolist (todo actionable)
         (let* ((due (todo-due-date todo))
                (overdue (and due (lt:timestamp< due today)))
                (summary (format nil "~A~A"
                                 (if overdue "OVERDUE: " "")
                                 (todo-title todo))))
           (if (and notify-send (plusp (length notify-send)))
               (ignore-errors
                 (uiop:run-program
                  (list "notify-send"
                        "--app-name=cloodoo"
                        (format nil "--urgency=~A" (if overdue "critical" "normal"))
                        summary)))
               (format t "~A~%" summary))))
       (when (and actionable notify-send (plusp (length notify-send)))
         (format t "Notified ~D TODO~:P~%" (length actionable)))))))

(defun make-review-command ()
  "Create the 'review' subcommand: weekly review from temporal history
   (cloodoo-n9n)."
  (clingon:make-command
   :name "review"
   :description "Weekly review: completed, slipped, and completion streak"
   :handler
   (lambda (cmd)
     (declare (ignore cmd))
     (let* ((todos (load-todos))
            (today (local-today))
            (week-ago (lt:timestamp- today 7 :day))
            (completed-this-week
              (remove-if-not
               (lambda (todo)
                 (and (eql (todo-status todo) :completed)
                      (todo-completed-at todo)
                      (lt:timestamp>= (todo-completed-at todo) week-ago)))
               todos))
            (slipped
              (remove-if-not
               (lambda (todo)
                 (and (member (todo-status todo) '(:pending :in-progress))
                      (todo-scheduled-date todo)
                      (lt:timestamp< (todo-scheduled-date todo) today)))
               todos))
            ;; Completion streak from full temporal history: distinct local
            ;; dates with at least one completion, counted back from today
            (completion-days (db-completion-dates))
            (streak (loop for offset from 0
                          for day = (lt:format-timestring
                                     nil (lt:timestamp- today offset :day)
                                     :format '(:year "-" (:month 2) "-" (:day 2)))
                          while (member day completion-days :test #'string=)
                          count t)))
       (format t "~%~A~%~%"
               (tui:bold (tui:colored "  WEEKLY REVIEW  "
                                      :fg (theme-fg :black) :bg (theme-bg :cyan))))
       (format t "  ~A completed in the last 7 days:~%"
               (tui:colored (format nil "~D" (length completed-this-week))
                            :fg (theme-fg :green)))
       (dolist (todo completed-this-week)
         (format t "    ~A ~A~%"
                 (tui:colored "✓" :fg (theme-fg :green))
                 (todo-title todo)))
       (format t "~%  ~A slipped (scheduled but not done):~%"
               (tui:colored (format nil "~D" (length slipped))
                            :fg (theme-fg :yellow)))
       (dolist (todo slipped)
         (format t "    ~A ~A ~A~%"
                 (tui:colored "!" :fg (theme-fg :yellow))
                 (todo-title todo)
                 (tui:colored
                  (lt:format-timestring nil (todo-scheduled-date todo)
                                        :format '("(" :short-month " " :day ")"))
                  :fg (theme-fg :bright-black))))
       (format t "~%  Completion streak: ~A~%~%"
               (tui:colored (format nil "~D day~:P" streak)
                            :fg (theme-fg :cyan)))))))

(defun make-export-command ()
  "Create the 'export' subcommand for exporting TODOs to text or PDF."
  (let ((output-opt (clingon:make-option
                     :filepath
                     :short-name #\o
                     :long-name "output"
                     :key :output
                     :description "Output file path (default: agenda.txt or agenda.pdf)"))
        (org-opt (clingon:make-option
                  :flag
                  :long-name "org"
                  :key :org
                  :description "Export as a true org-mode file (round-trips with import)"))
        (pdf-opt (clingon:make-option
                  :flag
                  :long-name "pdf"
                  :key :pdf
                  :description "Export to PDF instead of text"))
        (by-tag-opt (clingon:make-option
                     :flag
                     :short-name #\t
                     :long-name "by-tag"
                     :key :by-tag
                     :description "Group by tags instead of by date"))
        (title-opt (clingon:make-option
                    :string
                    :long-name "title"
                    :key :title
                    :initial-value "Week-agenda"
                    :description "Title for the agenda"))
        (status-opt (clingon:make-option
                     :string
                     :short-name #\s
                     :long-name "status"
                     :key :status
                     :description "Filter by status: pending, in-progress, completed"))
        (priority-opt (clingon:make-option
                       :string
                       :short-name #\p
                       :long-name "priority"
                       :key :priority
                       :description "Filter by priority: high, medium, low"))
        (all-opt (clingon:make-option
                  :flag
                  :short-name #\a
                  :long-name "all"
                  :key :all
                  :description "Include completed TODOs")))
    (clingon:make-command
     :name "export"
     :description "Export TODOs in org-agenda format (text or PDF)"
     :options (list output-opt org-opt pdf-opt by-tag-opt title-opt status-opt priority-opt all-opt)
     :handler (lambda (cmd)
                (let* ((output (clingon:getopt cmd :output))
                       (org-mode-output (clingon:getopt cmd :org))
                       (pdf-mode (clingon:getopt cmd :pdf))
                       (by-tag (clingon:getopt cmd :by-tag))
                       (title (clingon:getopt cmd :title))
                       (status-filter (clingon:getopt cmd :status))
                       (priority-filter (clingon:getopt cmd :priority))
                       (show-all (clingon:getopt cmd :all))
                       (todos (load-todos))
                       (filtered todos))

                  ;; Apply filters
                  (when status-filter
                    (let ((status-key (parse-status-option status-filter)))
                      (setf filtered (remove-if-not
                                     (lambda (item) (eq (todo-status item) status-key))
                                     filtered))))
                  (when priority-filter
                    (let ((priority-key (parse-priority-option priority-filter)))
                      (setf filtered (remove-if-not
                                     (lambda (item) (eq (todo-priority item) priority-key))
                                     filtered))))

                  ;; Unless --all, hide completed by default
                  (unless show-all
                    (setf filtered (remove-if
                                   (lambda (item) (eql (todo-status item) :completed))
                                   filtered)))

                  ;; Determine output file
                  (let ((output-file (or output
                                       (cond (pdf-mode "agenda.pdf")
                                             (org-mode-output "agenda.org")
                                             (t "agenda.txt")))))

                    ;; Export
                    (cond
                      (org-mode-output
                       ;; True org-mode export (cloodoo-16h)
                       (with-open-file (stream output-file :direction :output :if-exists :supersede)
                         (export-todos-org filtered :stream stream))
                       (format t "~A Exported ~D TODO~:P to ~A~%"
                              (tui:colored "✓" :fg (theme-fg :green))
                              (length filtered)
                              output-file))
                      (pdf-mode
                       ;; PDF export
                       (cond
                         ((export-todos-pdf filtered output-file :title title :by-tag by-tag)
                          (format t "~A Exported ~D TODO~:P to ~A~%"
                                 (tui:colored "✓" :fg (theme-fg :green))
                                 (length filtered)
                                 output-file))
                         (t
                          (format t "~A No PDF converter found (wkhtmltopdf, pandoc, or enscript).~%"
                                 (tui:colored "✗" :fg (theme-fg :red)))
                          (format t "  Falling back to text export...~%")
                          (let ((text-file (format nil "~A.txt" (pathname-name output-file))))
                            (with-open-file (stream text-file :direction :output :if-exists :supersede)
                              (export-todos-text filtered :stream stream :title title :by-tag by-tag))
                            (format t "~A Exported ~D TODO~:P to ~A~%"
                                   (tui:colored "✓" :fg (theme-fg :green))
                                   (length filtered)
                                   text-file)))))
                      (t
                       ;; Text export
                       (with-open-file (stream output-file :direction :output :if-exists :supersede)
                         (export-todos-text filtered :stream stream :title title :by-tag by-tag))
                       (format t "~A Exported ~D TODO~:P to ~A~%"
                              (tui:colored "✓" :fg (theme-fg :green))
                              (length filtered)
                              output-file)))))))))

;;── Context Commands ──────────────────────────────────────────────────────────

(defun make-context-show-command ()
  "Create the 'context show' subcommand."
  (clingon:make-command
   :name "show"
   :description "Display current user context"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (let ((context (load-user-context)))
                (cond
                  (context
                   (format t "~%~A~%~%" (tui:bold "User Context:"))
                   (format t "~A~%" context))
                  (t
                   (format t "~%No user context configured.~%")))))))

(defun make-context-edit-command ()
  "Create the 'context edit' subcommand."
  (clingon:make-command
   :name "edit"
   :description "Edit user context in $EDITOR"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (let* ((editor (or (uiop:getenv "EDITOR") "vi"))
                     (temp-file (merge-pathnames "cloodoo-context-edit.txt"
                                                (uiop:temporary-directory)))
                     (current-context (load-user-context)))
                ;; Write current context to temp file
                (with-open-file (out temp-file :direction :output
                                     :if-exists :supersede)
                  (write-string (or current-context *default-user-context*) out))
                ;; Open in editor
                (let ((status (uiop:run-program (list editor (namestring temp-file))
                                                :ignore-error-status t)))
                  (if (zerop status)
                      (progn
                        ;; Read back and save
                        (let ((new-context (uiop:read-file-string temp-file)))
                          (save-user-context new-context)
                          (format t "~A User context saved~%"
                                  (tui:colored "✓" :fg (theme-fg :green))))
                        ;; Clean up temp file
                        (when (probe-file temp-file)
                          (delete-file temp-file)))
                      (format t "~A Editor exited with error~%"
                              (tui:colored "✗" :fg (theme-fg :red)))))))))

(defun make-context-set-command ()
  "Create the 'context set' subcommand."
  (clingon:make-command
   :name "set"
   :description "Set user context from command line"
   :usage "<text>"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (cond
                  (args
                   (let ((text (format nil "~{~A~^ ~}" args)))
                     (save-user-context text)
                     (format t "~A User context set~%"
                             (tui:colored "✓" :fg (theme-fg :green)))))
                  (t
                   (format t "~A Error: no text provided~%"
                           (tui:colored "✗" :fg (theme-fg :red)))
                   (format t "Usage: cloodoo context set <text>~%")))))))

(defun make-context-command ()
  "Create the 'context' command with subcommands."
  (clingon:make-command
   :name "context"
   :description "Manage user context for LLM enrichment"
   :usage "[show|edit|set]"
   :handler (lambda (cmd)
              ;; Default: show context
              (let ((show-cmd (make-context-show-command)))
                (funcall (clingon:command-handler show-cmd) show-cmd)))
   :sub-commands (list (make-context-show-command)
                       (make-context-edit-command)
                       (make-context-set-command))))

;;── Lists Commands ────────────────────────────────────────────────────────────

(defun make-lists-show-command ()
  "Create the 'lists show' subcommand."
  (clingon:make-command
   :name "show"
   :description "Show items on a list, grouped by section"
   :usage "NAME"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if args
                    (let* ((name (format nil "~{~A~^ ~}" args))
                           (list-def (db-find-list-by-name name)))
                      (if list-def
                          (let ((items (db-load-list-items (list-def-id list-def))))
                            (export-list list-def items))
                          (format t "~A List not found: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) name)))
                    (format t "Error: Please provide a list name~%"))))))

(defun make-lists-add-command ()
  "Create the 'lists add' subcommand."
  (let ((section-opt (clingon:make-option
                      :string
                      :short-name #\s
                      :long-name "section"
                      :key :section
                      :description "Section within the list"))
        (notes-opt (clingon:make-option
                    :string
                    :short-name #\n
                    :long-name "notes"
                    :key :notes
                    :description "Optional notes for the item")))
    (clingon:make-command
     :name "add"
     :description "Add an item to a list"
     :usage "LIST-NAME ITEM-TITLE"
     :options (list section-opt notes-opt)
     :handler (lambda (cmd)
                (let ((args (clingon:command-arguments cmd))
                      (section (clingon:getopt cmd :section))
                      (notes (clingon:getopt cmd :notes)))
                  (if (>= (length args) 2)
                      (let* ((list-name (first args))
                             (item-title (format nil "~{~A~^ ~}" (rest args)))
                             (list-def (db-find-list-by-name list-name)))
                        (if list-def
                            (let ((item (make-list-item (list-def-id list-def) item-title
                                                        :section section
                                                        :notes notes)))
                              (db-save-list-item item)
                              (format t "~A Added to ~A: ~A~%"
                                      (tui:colored "✓" :fg (theme-fg :green))
                                      (list-def-name list-def) item-title))
                            (format t "~A List not found: ~A~%"
                                    (tui:colored "✗" :fg (theme-fg :red)) list-name)))
                      (format t "Error: Usage: cloodoo lists add LIST-NAME ITEM-TITLE~%")))))))

(defun make-lists-check-command ()
  "Create the 'lists check' subcommand."
  (clingon:make-command
   :name "check"
   :description "Check off an item on a list"
   :usage "LIST-NAME ITEM-TITLE"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if (>= (length args) 2)
                    (let* ((list-name (first args))
                           (item-title (format nil "~{~A~^ ~}" (rest args)))
                           (list-def (db-find-list-by-name list-name)))
                      (if list-def
                          (let ((item (db-find-list-item-by-title (list-def-id list-def) item-title)))
                            (if item
                                (progn
                                  (db-check-list-item (list-item-id item)
                                                      (not (list-item-checked item)))
                                  (format t "~A ~A: ~A~%"
                                          (tui:colored "✓" :fg (theme-fg :green))
                                          (if (list-item-checked item) "Unchecked" "Checked")
                                          item-title))
                                (format t "~A Item not found: ~A~%"
                                        (tui:colored "✗" :fg (theme-fg :red)) item-title)))
                          (format t "~A List not found: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) list-name)))
                    (format t "Error: Usage: cloodoo lists check LIST-NAME ITEM-TITLE~%"))))))

(defun make-lists-create-command ()
  "Create the 'lists create' subcommand."
  (let ((desc-opt (clingon:make-option
                   :string
                   :short-name #\d
                   :long-name "description"
                   :key :description
                   :description "List description (LLM hint for auto-detection)"))
        (sections-opt (clingon:make-option
                       :string
                       :short-name #\s
                       :long-name "sections"
                       :key :sections
                       :description "Comma-separated section names")))
    (clingon:make-command
     :name "create"
     :description "Create a new list"
     :usage "NAME"
     :options (list desc-opt sections-opt)
     :handler (lambda (cmd)
                (let ((args (clingon:command-arguments cmd))
                      (description (clingon:getopt cmd :description))
                      (sections-str (clingon:getopt cmd :sections)))
                  (if args
                      (let* ((name (format nil "~{~A~^ ~}" args))
                             (existing (db-find-list-by-name name)))
                        (if existing
                            (format t "~A List already exists: ~A~%"
                                    (tui:colored "✗" :fg (theme-fg :red)) name)
                            (let* ((sections (when sections-str
                                              (mapcar (lambda (s) (str:trim s))
                                                      (str:split #\, sections-str))))
                                   (list-def (make-list-definition name
                                                                   :description description
                                                                   :sections sections)))
                              (db-save-list-definition list-def)
                              (format t "~A Created list: ~A~%"
                                      (tui:colored "✓" :fg (theme-fg :green)) name)
                              (when sections
                                (format t "  Sections: ~{~A~^, ~}~%" sections)))))
                      (format t "Error: Please provide a list name~%")))))))

(defun make-lists-edit-command ()
  "Create the 'lists edit' subcommand."
  (let ((desc-opt (clingon:make-option
                   :string
                   :short-name #\d
                   :long-name "description"
                   :key :description
                   :description "New description"))
        (sections-opt (clingon:make-option
                       :string
                       :short-name #\s
                       :long-name "sections"
                       :key :sections
                       :description "New comma-separated section names")))
    (clingon:make-command
     :name "edit"
     :description "Edit a list's description or sections"
     :usage "NAME"
     :options (list desc-opt sections-opt)
     :handler (lambda (cmd)
                (let ((args (clingon:command-arguments cmd))
                      (new-desc (clingon:getopt cmd :description))
                      (sections-str (clingon:getopt cmd :sections)))
                  (if args
                      (let* ((name (format nil "~{~A~^ ~}" args))
                             (list-def (db-find-list-by-name name)))
                        (if list-def
                            (let ((updated (make-instance 'list-definition
                                                          :id (list-def-id list-def)
                                                          :name (list-def-name list-def)
                                                          :description (or new-desc
                                                                           (list-def-description list-def))
                                                          :sections (if sections-str
                                                                        (mapcar (lambda (s) (str:trim s))
                                                                                (str:split #\, sections-str))
                                                                        (list-def-sections list-def))
                                                          :created-at (list-def-created-at list-def))))
                              (db-save-list-definition updated)
                              (format t "~A Updated list: ~A~%"
                                      (tui:colored "✓" :fg (theme-fg :green)) name))
                            (format t "~A List not found: ~A~%"
                                    (tui:colored "✗" :fg (theme-fg :red)) name)))
                      (format t "Error: Please provide a list name~%")))))))

(defun make-lists-delete-command ()
  "Create the 'lists delete' subcommand."
  (clingon:make-command
   :name "delete"
   :description "Delete a list and all its items"
   :usage "NAME"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if args
                    (let* ((name (format nil "~{~A~^ ~}" args))
                           (list-def (db-find-list-by-name name)))
                      (cond
                        ((null list-def)
                         (format t "~A List not found: ~A~%"
                                 (tui:colored "✗" :fg (theme-fg :red)) name))
                        ((groceries-list-p (list-def-id list-def))
                         (format t "~A The Groceries list cannot be deleted.~%"
                                 (tui:colored "✗" :fg (theme-fg :red))))
                        (t
                         (db-delete-list-definition (list-def-id list-def))
                         (format t "~A Deleted list: ~A~%"
                                 (tui:colored "✓" :fg (theme-fg :green)) name))))
                    (format t "Error: Please provide a list name~%"))))))

(defun make-lists-move-to-todo-command ()
  "Create the 'lists move-to-todo' subcommand."
  (clingon:make-command
   :name "move-to-todo"
   :description "Move a list item back to the todo inbox"
   :usage "LIST-NAME ITEM-TITLE"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if (>= (length args) 2)
                    (let* ((list-name (first args))
                           (item-title (format nil "~{~A~^ ~}" (rest args)))
                           (list-def (db-find-list-by-name list-name)))
                      (if list-def
                          (let ((item (db-find-list-item-by-title (list-def-id list-def) item-title)))
                            (if item
                                (let ((todo (make-todo (list-item-title item)
                                                       :description (list-item-notes item))))
                                  (save-todo todo)
                                  (db-delete-list-item (list-item-id item))
                                  (format t "~A Moved to todo inbox: ~A~%"
                                          (tui:colored "✓" :fg (theme-fg :green))
                                          (list-item-title item)))
                                (format t "~A Item not found: ~A~%"
                                        (tui:colored "✗" :fg (theme-fg :red)) item-title)))
                          (format t "~A List not found: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) list-name)))
                    (format t "Error: Usage: cloodoo lists move-to-todo LIST-NAME ITEM-TITLE~%"))))))

(defun make-lists-command ()
  "Create the 'lists' command group."
  (clingon:make-command
   :name "lists"
   :description "Manage user-defined lists (grocery, movies, etc.)"
   :usage "[command]"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              ;; Default: show all lists
              (let ((lists (db-load-list-definitions)))
                (if lists
                    (progn
                      (format t "~%")
                      (dolist (list-def lists)
                        (let ((items (db-load-list-items (list-def-id list-def)))
                              (unchecked 0)
                              (checked 0))
                          (dolist (item items)
                            (if (list-item-checked item)
                                (incf checked)
                                (incf unchecked)))
                          (format t "  ~A"
                                  (tui:colored (list-def-name list-def) :fg (theme-fg :cyan)))
                          (format t " (~D item~:P" (length items))
                          (when (> checked 0)
                            (format t ", ~D checked" checked))
                          (format t ")~%")
                          (when (list-def-description list-def)
                            (format t "    ~A~%"
                                    (tui:colored (list-def-description list-def)
                                                 :fg (theme-fg :bright-black))))))
                      (format t "~%"))
                    (format t "~%No lists defined. Create one with: cloodoo lists create NAME~%~%"))))
   :sub-commands (list (make-lists-show-command)
                       (make-lists-add-command)
                       (make-lists-check-command)
                       (make-lists-create-command)
                       (make-lists-edit-command)
                       (make-lists-delete-command)
                       (make-lists-move-to-todo-command))))

;;── User Management Commands ──────────────────────────────────────────────────

(defun make-user-create-command ()
  "Create the 'user create' subcommand."
  (let ((days-opt (clingon:make-option
                   :integer
                   :short-name #\d
                   :long-name "days"
                   :key :days
                   :initial-value 365
                   :description "Certificate validity in days"))
        (port-opt (clingon:make-option
                   :integer
                   :short-name #\p
                   :long-name "port"
                   :key :port
                   :initial-value 9876
                   :description "HTTP server port for pairing URL"))
        (host-opt (clingon:make-option
                   :string
                   :short-name #\H
                   :long-name "host"
                   :key :host
                   :description "Hostname or IP for pairing URL (overrides auto-detection)"))
        (tls-opt (clingon:make-option
                  :flag
                  :long-name "tls"
                  :key :tls
                  :description "Use HTTPS with Let's Encrypt (requires --host with a domain name)"))
        (no-server-opt (clingon:make-option
                        :flag
                        :long-name "no-server"
                        :key :no-server
                        :description "Don't start pairing server, just create certificate")))
    (clingon:make-command
     :name "create"
     :description "Create a new user (issues a client certificate with CN = username)"
     :usage "USERNAME"
     :options (list days-opt port-opt host-opt tls-opt no-server-opt)
     :handler (lambda (cmd)
                ;; block nil: return-from the enclosing (long-gone) function
                ;; block would be a runtime control error (cloodoo-jw4)
                (block nil
                (let ((args (clingon:command-arguments cmd))
                      (days (clingon:getopt cmd :days))
                      (port (clingon:getopt cmd :port))
                      (host (clingon:getopt cmd :host))
                      (tls (clingon:getopt cmd :tls))
                      (no-server (clingon:getopt cmd :no-server)))
                  (if args
                      (let ((username (first args)))
                        ;; Ensure CA is initialized
                        (unless (ca-initialized-p)
                          (format t "~A CA not initialized. Run 'cloodoo cert init' first.~%"
                                  (tui:colored "✗" :fg (theme-fg :red)))
                          (return nil))
                        (let ((cert-exists (client-cert-exists-p username)))
                        (handler-case
                            (if no-server
                                (if cert-exists
                                    (progn
                                      (format t "~%~A User '~A' already exists.~%"
                                              (tui:colored "✓" :fg (theme-fg :green)) username)
                                      (format t "~%Cert: ~A~%" (namestring (client-cert-file username)))
                                      (format t "Key:  ~A~%~%" (namestring (client-key-file username))))
                                    (let ((passphrase (issue-client-cert username :days days)))
                                      (format t "~%~A User '~A' created.~%"
                                              (tui:colored "✓" :fg (theme-fg :green)) username)
                                      (format t "~%Cert: ~A~%" (namestring (client-cert-file username)))
                                      (format t "Key:  ~A~%" (namestring (client-key-file username)))
                                      (format t "Passphrase: ~A~%~%" passphrase)))
                                ;; Create user and start pairing server
                                (let* ((request (if cert-exists
                                                    (create-pairing-request-existing username)
                                                    (create-pairing-request username)))
                                       (token (pairing-request-token request))
                                       (passphrase (pairing-request-passphrase request))
                                       (ips (unless host (detect-local-ips)))
                                       (primary-ip
                                         (cond
                                           (host host)
                                           ((null ips) "localhost")
                                           ((null (rest ips)) (first ips))
                                           (t (format t "~%Available network addresses:~%")
                                              (loop for ip in ips
                                                    for i from 1
                                                    do (format t "  ~A) ~A~A~%"
                                                               i ip
                                                               (if (str:starts-with-p "100." ip)
                                                                   (tui:colored " (VPN)" :fg (theme-fg :cyan))
                                                                   "")))
                                              (format t "~%Select address [1]: ")
                                              (force-output)
                                              (let* ((input (str:trim (read-line)))
                                                     (choice (if (zerop (length input))
                                                                 1
                                                                 (parse-integer input :junk-allowed t))))
                                                (if (and choice (>= choice 1) (<= choice (length ips)))
                                                    (nth (1- choice) ips)
                                                    (first ips))))))
                                       (effective-port (if tls (if (= port 9876) 443 port) port))
                                       (scheme (if tls "https" "http"))
                                       (port-str (if (or (and tls (= effective-port 443))
                                                         (and (not tls) (= effective-port 80)))
                                                     ""
                                                     (format nil ":~A" effective-port)))
                                       (url (format nil "~A://~A~A/pair/~A" scheme primary-ip port-str token)))
                                  (format t "~%~A User '~A' ~A.~%"
                                          (tui:colored "✓" :fg (theme-fg :green)) username
                                          (if cert-exists "ready to pair" "created"))
                                  (format t "~%Scan this QR code in the Cloodoo app to pair:~%")
                                  (format t "  ~A~%~%" (tui:colored (format nil "cloodoo cert pair ~A" url) :fg (theme-fg :cyan)))
                                  (let ((qr (generate-qr-ascii url)))
                                    (when qr
                                      (format t "~A~%" qr)))
                                  (format t "~A Link expires in 10 minutes.~%"
                                          (tui:colored "!" :fg (theme-fg :yellow)))
                                  (format t "~%Passphrase: ~A~%~%"
                                          (tui:bold (tui:colored passphrase :fg (theme-fg :green))))
                                  (handler-case
                                      (if tls
                                          (start-server :port effective-port :address "0.0.0.0"
                                                        :hostname host)
                                          (start-server :port port :address "0.0.0.0"))
                                    (error ()
                                      ;; Server already running (e.g. persistent sync-server)
                                      nil))
                                  (format t "Waiting for device to connect...~%")
                                  (format t "(Press Ctrl+C when done)~%~%")
                                  (handler-case
                                      (loop
                                        (sleep 2)
                                        (cleanup-expired-pairings)
                                        (let ((req (get-pairing-request token)))
                                          (when (null req)
                                            (format t "~%~A User '~A' has paired a device.~%"
                                                    (tui:colored "✓" :fg (theme-fg :green)) username)
                                            ;; Give the POST handler time to finish sending the response
                                            (sleep 3)
                                            (return))))
                                    (#+sbcl sb-sys:interactive-interrupt
                                     #+ccl ccl:interrupt-signal-condition
                                     #-(or sbcl ccl) error ()
                                     (format t "~%")))
                                  (ignore-errors (stop-server))))
                          (error (e)
                            (format t "~A Error: ~A~%"
                                    (tui:colored "✗" :fg (theme-fg :red)) e)))))
                      (format t "Usage: cloodoo user create USERNAME~%"))))))))

(defun make-user-list-command ()
  "Create the 'user list' subcommand."
  (clingon:make-command
   :name "list"
   :description "List all users (issued client certificates)"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (if (ca-initialized-p)
                  (let ((certs (list-client-certs)))
                    (cond (certs
                           (format t "~%~A~%~%"
                                   (tui:bold "Users"))
                           (format t "  ~30A ~12A ~A~%"
                                   "USERNAME" "STATUS" "CREATED")
                           (format t "  ~30A ~12A ~A~%"
                                   "--------" "------" "-------")
                           (dolist (cert certs)
                             (let ((name (getf cert :name))
                                   (revoked (getf cert :revoked-p))
                                   (issued (getf cert :issued-at)))
                               (format t "  ~30A ~12A ~A~%"
                                       name
                                       (if revoked
                                           (tui:colored "REVOKED" :fg (theme-fg :red))
                                           (tui:colored "active" :fg (theme-fg :green)))
                                       (lt:format-timestring
                                        nil (lt:universal-to-timestamp issued)
                                        :format '(:year "-" (:month 2) "-" (:day 2))))))
                           (format t "~%"))
                          (t (format t "~%No users created yet.~%~%"))))
                  (format t "~%CA not initialized. Run 'cloodoo cert init' first.~%~%")))))

(defun make-user-delete-command ()
  "Create the 'user delete' subcommand."
  (clingon:make-command
   :name "delete"
   :description "Delete a user (revoke their client certificate)"
   :usage "USERNAME"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if args
                    (let ((username (first args)))
                      (handler-case
                          (progn
                            (revoke-client-cert username)
                            (format t "~%~A User '~A' has been deleted (certificate revoked).~%~%"
                                    (tui:colored "✓" :fg (theme-fg :green)) username))
                        (error (e)
                          (format t "~A Error: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) e))))
                    (format t "Usage: cloodoo user delete USERNAME~%"))))))

(defun make-user-migrate-data-command ()
  "Create the 'user migrate-data' subcommand."
  (clingon:make-command
   :name "migrate-data"
   :description "Migrate all data from one user_id to another (e.g., 'default' to your username)"
   :usage "FROM_USER_ID TO_USERNAME"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if (>= (length args) 2)
                    (let ((from-id (first args))
                          (to-id (second args)))
                      (format t "~%Migrating data from '~A' to '~A'...~%" from-id to-id)
                      (handler-case
                          (let ((counts (db-migrate-user-data from-id to-id)))
                            (format t "~%~A Migration complete:~%"
                                    (tui:colored "✓" :fg (theme-fg :green)))
                            (format t "  Todos:            ~D rows~%"
                                    (getf counts :todos))
                            (format t "  List definitions:  ~D rows~%"
                                    (getf counts :list-definitions))
                            (format t "  List items:        ~D rows~%"
                                    (getf counts :list-items))
                            (format t "  Settings:          ~D rows~%~%"
                                    (getf counts :settings)))
                        (error (e)
                          (format t "~A Error: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) e))))
                    (format t "Usage: cloodoo user migrate-data FROM_USER_ID TO_USERNAME~%~%~
                              Example: cloodoo user migrate-data default alice~%"))))))

;;── User Recovery-Codes Subcommand ────────────────────────────────────────────

(defun make-user-recovery-codes-command ()
  "Create the 'user recovery-codes' subcommand."
  (clingon:make-command
   :name "recovery-codes"
   :description "Generate new recovery codes for a user"
   :usage "USER_ID"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if args
                    (let ((user-id (first args)))
                      (handler-case
                          (let* ((codes (generate-recovery-codes 8))
                                 (hashes (mapcar #'hash-recovery-code codes)))
                            (db-store-recovery-codes user-id hashes)
                            (format t "~%~A Recovery codes generated for '~A':~%~%"
                                    (tui:colored "✓" :fg (theme-fg :green)) user-id)
                            (dolist (code codes)
                              (format t "  ~A~%" code))
                            (format t "~%Save these codes somewhere safe!~%~%"))
                        (error (e)
                          (format t "~A Error: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) e))))
                    (format t "Usage: cloodoo user recovery-codes USER_ID~%"))))))

(defun make-user-command ()
  "Create the 'user' command group."
  (clingon:make-command
   :name "user"
   :description "Manage users for multi-user sync"
   :usage "[command]"
   :handler (lambda (cmd)
              (clingon:print-usage cmd t))
   :sub-commands (list (make-user-create-command)
                       (make-user-list-command)
                       (make-user-delete-command)
                       (make-user-migrate-data-command)
                       (make-user-recovery-codes-command))))

;;── Invite Command Group ─────────────────────────────────────────────────────

(defun make-invite-create-command ()
  "Create the 'invite create' subcommand."
  (let ((uses-opt (clingon:make-option
                   :integer
                   :short-name #\n
                   :long-name "uses"
                   :key :uses
                   :initial-value 1
                   :description "Maximum number of uses"))
        (expires-opt (clingon:make-option
                      :string
                      :long-name "expires"
                      :key :expires
                      :description "Expiry duration (e.g., 24h, 7d)"))
        (note-opt (clingon:make-option
                   :string
                   :long-name "note"
                   :key :note
                   :description "Note about this invite")))
    (clingon:make-command
     :name "create"
     :description "Generate a new invite code"
     :options (list uses-opt expires-opt note-opt)
     :handler (lambda (cmd)
                (let ((uses (clingon:getopt cmd :uses))
                      (expires-str (clingon:getopt cmd :expires))
                      (note (clingon:getopt cmd :note)))
                  (handler-case
                      (let* ((code (generate-pairing-token))
                             (expires-at (when expires-str
                                           (parse-duration-to-iso expires-str))))
                        (db-create-invite-code code :max-uses uses
                                                     :expires-at expires-at
                                                     :note note)
                        (format t "~%~A Invite code created.~%~%"
                                (tui:colored "✓" :fg (theme-fg :green)))
                        (if *server-hostname*
                            (format t "  URL: https://~A/register?invite=~A~%"
                                    *server-hostname* code)
                            (format t "  Code: ~A~%" code))
                        (format t "  Max uses: ~D~%" uses)
                        (when expires-at
                          (format t "  Expires: ~A~%" expires-at))
                        (when note
                          (format t "  Note: ~A~%" note))
                        (format t "~%"))
                    (error (e)
                      (format t "~A Error: ~A~%"
                              (tui:colored "✗" :fg (theme-fg :red)) e))))))))

(defun parse-duration-to-iso (duration-str)
  "Parse a duration string like '24h', '7d', '30m' to an ISO 8601 timestamp from now."
  (let* ((len (length duration-str))
         (unit (char duration-str (1- len)))
         (amount (parse-integer (subseq duration-str 0 (1- len)))))
    (let ((seconds (case unit
                     (#\m (* amount 60))
                     (#\h (* amount 3600))
                     (#\d (* amount 86400))
                     (otherwise (error "Unknown duration unit '~C'. Use m, h, or d." unit)))))
      (lt:format-rfc3339-timestring
       nil (lt:adjust-timestamp (lt:now) (:offset :sec seconds))))))

(defun make-invite-list-command ()
  "Create the 'invite list' subcommand."
  (clingon:make-command
   :name "list"
   :description "List all invite codes"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (let ((invites (db-list-invite-codes)))
                (if invites
                    (progn
                      (format t "~%~A ~D invite code~:P:~%~%"
                              (tui:colored "●" :fg (theme-fg :blue)) (length invites))
                      (dolist (inv invites)
                        (format t "  ~A  uses: ~D/~D  created: ~A~A~A~%"
                                (getf inv :code)
                                (getf inv :use-count) (getf inv :max-uses)
                                (getf inv :created-at)
                                (let ((exp (getf inv :expires-at)))
                                  (if (and exp (not (eql exp :null)))
                                      (format nil "  expires: ~A" exp)
                                      ""))
                                (let ((note (getf inv :note)))
                                  (if (and note (not (eql note :null)))
                                      (format nil "  (~A)" note)
                                      ""))))
                      (format t "~%"))
                    (format t "~%No invite codes.~%~%"))))))

(defun make-invite-revoke-command ()
  "Create the 'invite revoke' subcommand."
  (clingon:make-command
   :name "revoke"
   :description "Revoke an invite code (prevent further uses)"
   :usage "CODE"
   :handler (lambda (cmd)
              (let ((args (clingon:command-arguments cmd)))
                (if args
                    (let ((code (first args)))
                      (handler-case
                          (progn
                            ;; Set max_uses = use_count to prevent further uses
                            (with-db (db)
                              (sqlite:execute-non-query db "
                                UPDATE invite_codes SET max_uses = use_count WHERE code = ?" code))
                            (format t "~%~A Invite code '~A' revoked.~%~%"
                                    (tui:colored "✓" :fg (theme-fg :green)) code))
                        (error (e)
                          (format t "~A Error: ~A~%"
                                  (tui:colored "✗" :fg (theme-fg :red)) e))))
                    (format t "Usage: cloodoo invite revoke CODE~%"))))))

(defun make-invite-command ()
  "Create the 'invite' command group."
  (clingon:make-command
   :name "invite"
   :description "Manage invite codes for self-service registration"
   :usage "[command]"
   :handler (lambda (cmd)
              (clingon:print-usage cmd t))
   :sub-commands (list (make-invite-create-command)
                       (make-invite-list-command)
                       (make-invite-revoke-command))))

;;── Token Command Group ──────────────────────────────────────────────────────

(defun make-token-create-command ()
  "Create the 'token create' subcommand."
  (let ((name-opt (clingon:make-option
                   :string
                   :long-name "name"
                   :key :name
                   :description "What the token is for (e.g. muse)"))
        (host-opt (clingon:make-option
                   :string
                   :long-name "host"
                   :key :host
                   :description "Server hostname, to print the MCP endpoint URL")))
    (clingon:make-command
     :name "create"
     :description "Create an API token for the MCP endpoint (shown once)"
     :usage "USER_ID"
     :options (list name-opt host-opt)
     :handler (lambda (cmd)
                (let ((user-id (first (clingon:command-arguments cmd)))
                      (host (clingon:getopt cmd :host)))
                  (if (null user-id)
                      (format t "Usage: cloodoo token create USER_ID [--name NAME] [--host HOST]~%")
                      (multiple-value-bind (token id)
                          (create-api-token user-id :name (clingon:getopt cmd :name))
                        (format t "~%~A API token ~D created for '~A'.~%~%"
                                (tui:colored "✓" :fg (theme-fg :green)) id user-id)
                        (format t "  Token:  ~A~%" token)
                        (when host
                          (format t "  MCP:    https://~A/mcp~%" host))
                        (format t "  Header: Authorization: Bearer <token>~%~%")
                        (format t "This is the only time the token is shown. ~
                                   Revoke it with: cloodoo token revoke ~D~%~%" id))))))))

(defun make-token-list-command ()
  "Create the 'token list' subcommand."
  (clingon:make-command
   :name "list"
   :description "List API tokens"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              (let ((tokens (db-list-api-tokens)))
                (cond ((null tokens)
                       (format t "~%No API tokens.~%~%"))
                      (t
                       (format t "~%")
                       (dolist (token tokens)
                         (format t "  ~3D  ~A~@[ (~A)~]  created: ~A  last used: ~A~@[  REVOKED ~A~]~%"
                                 (getf token :id) (getf token :user-id) (getf token :name)
                                 (getf token :created-at)
                                 (or (getf token :last-used-at) "never")
                                 (getf token :revoked-at)))
                       (format t "~%")))))))

(defun make-token-revoke-command ()
  "Create the 'token revoke' subcommand."
  (clingon:make-command
   :name "revoke"
   :description "Revoke an API token"
   :usage "ID"
   :handler (lambda (cmd)
              (let* ((arg (first (clingon:command-arguments cmd)))
                     (id (and arg (parse-integer arg :junk-allowed t))))
                (cond ((null id)
                       (format t "Usage: cloodoo token revoke ID  (see: cloodoo token list)~%"))
                      ((revoke-api-token id)
                       (format t "~%~A API token ~D revoked.~%~%"
                               (tui:colored "✓" :fg (theme-fg :green)) id))
                      (t
                       (format t "~A No live API token with id ~D.~%"
                               (tui:colored "✗" :fg (theme-fg :red)) id)))))))

(defun make-token-command ()
  "Create the 'token' command group."
  (clingon:make-command
   :name "token"
   :description "Manage API tokens for the MCP endpoint"
   :usage "[command]"
   :handler (lambda (cmd)
              (clingon:print-usage cmd t))
   :sub-commands (list (make-token-create-command)
                       (make-token-list-command)
                       (make-token-revoke-command))))

(defun make-app ()
  "Create and return the command-line application."
  (clingon:make-command
   :name "cloodoo"
   :version +version+
   :description "Personal TODO system with a modern TUI"
   :authors (list "Anthony Green <green@moxielogic.com>")
   :license "MIT"
   :usage "[command]"
   :handler (lambda (cmd)
              (declare (ignore cmd))
              ;; Default: launch TUI
              (start-tui))
   :sub-commands (list (make-add-command)
                       (make-list-command)
                       (make-done-command)
                       (make-stats-command)
                       (make-review-command)
                       (make-notify-command)
                       (make-export-command)
                       (make-dump-command)
                       (make-compact-command)
                       (make-context-command)
                       (make-lists-command)
                       (make-sync-server-command)
                       (make-sync-connect-command)
                       (make-sync-upload-attachments-command)
                       (make-sync-reset-command)
                       (make-cert-command)
                       (make-user-command)
                       (make-invite-command)
                       (make-token-command)
                       (make-enrich-pending-command)
                       (make-native-host-command)
                       (make-install-native-host-command))))
