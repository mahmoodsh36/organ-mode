(defpackage :organ
  (:use :cl :lem :lem/transient)
  (:import-from :organ/roam
   :*organ-files*
   :*agenda-include-tags* :*agenda-exclude-tags*
   :*roam-cache-enabled* :roam-cache-invalidate
   :*roam-cache-auto-rescan* :*roam-cache-rescan-interval*
   :current-roamer :*roam-titles-include-id*
   :roam-rescan :roam-cache-auto-rescan-toggle)
  (:export
   :*organ-files*
   :*agenda-timestamp-range* :*agenda-include-done* :*agenda-first-repeat-only*
   :*agenda-include-undated* :*agenda-exclude-tags* :*agenda-include-tags*
   :*organ-keymap*
   :*roam-list-nodes-format* :*roam-titles-include-id*
   :*roam-cache-enabled* :roam-cache-invalidate
   :*roam-cache-auto-rescan* :*roam-cache-rescan-interval*
   :current-roamer))

(in-package :organ)

(defvar *agenda-timestamp-range*
  nil
  "a `cltpt/agenda:time-range' constraining the agenda view, or nil for the default range.")

(defvar *agenda-include-done*
  nil
  "when non-nil, include tasks in a terminal (done) state in the agenda view.")

(defvar *agenda-first-repeat-only*
  nil
  "when non-nil, show only the first occurrence of each repeating task in the agenda view.")

(defvar *agenda-include-undated*
  t
  "when non-nil (default), show tasks with no timestamp.")

;; custom infix type for prompting a timestamp range via two date inputs.
(defclass lem/transient::timestamp-range (lem/transient::infix)
  ())

(defmethod lem:prefix-suffix ((prefix lem/transient::timestamp-range))
  (lambda ()
    (lem:with-last-read-key-sequence
        (let ((begin-ts (organ/popup-calendar:popup-calendar-prompt "begin date: ")))
          (when begin-ts
            (let ((end-ts (organ/popup-calendar:popup-calendar-prompt
                           "end date (optional): "
                           begin-ts)))
              (setf (lem/transient:prefix-value prefix)
                    (cltpt/agenda:make-time-range
                     :begin begin-ts
                     :end end-ts))))))))

(defmethod lem/transient:prefix-render ((prefix lem/transient::timestamp-range)
                                        &optional matched-depth)
  (let* ((key-str (lem/transient::prefix-effective-display-key prefix))
         (range (lem/transient:prefix-value prefix))
         (desc (lem/transient::get-description prefix))
         (value-str (cond
                      ((null range) "none")
                      ((cltpt/agenda:time-range-end range)
                       (format nil "~A -- ~A"
                               (organ/utils:format-timestamp
                                (cltpt/agenda:time-range-begin range))
                               (organ/utils:format-timestamp
                                (cltpt/agenda:time-range-end range))))
                      (t (format nil "~A --"
                                 (organ/utils:format-timestamp
                                  (cltpt/agenda:time-range-begin range)))))))
    (lem/transient:make-layout-item
     :key (lem/transient:make-key-with-highlight key-str matched-depth)
     :description (list (cons desc nil)
                        (cons " " nil)
                        (cons "[" 'lem/transient:transient-bracket-attribute)
                        (cons value-str 'lem/transient:transient-value-attribute)
                        (cons "]" 'lem/transient:transient-bracket-attribute)))))

(define-transient *organ-keymap*
  :display-style :row
  :description "keys for organ-mode that can be invoked from outside the mode itself."
  (:keymap
   :display-style :row
   (:keymap
    :display-style :column
    (:keymap
     :description "agenda actions"
     (:key "a" :suffix 'agenda-open :description "open agenda"))
    (:keymap
     :description "agenda options"
     (:key "d"
      :type 'toggle
      :description "display DONE tasks"
      :variable '*agenda-include-done*)
     (:key "u"
      :type 'toggle
      :description "show only first repeat"
      :variable '*agenda-first-repeat-only*)
     (:key "U"
      :type 'toggle
      :description "show undated"
      :variable '*agenda-include-undated*)
     (:key "R"
      :type 'timestamp-range
      :description "timestamp range"
      :variable '*agenda-timestamp-range*)))
   (:keymap
    :display-style :column
    (:keymap
     :description "roam actions"
     (:key "r" :suffix 'roam-find :description "browse nodes")
     (:key "i" :suffix 'roam-insert-link :description "insert link")
     (:key "l" :suffix 'roam-list-nodes :description "list nodes")
     (:key "g" :suffix 'roam-rescan :description "rescan nodes")
     (:key "t" :suffix 'roam-cache-auto-rescan-toggle :description "toggle periodic rescan"))
    (:keymap
     :description "roam options"
     (:key "c"
      :type 'toggle
      :description "cache nodes"
      :variable '*roam-cache-enabled*)
     (:key "I"
      :type 'toggle
      :description "id as title"
      :variable '*roam-titles-include-id*)
     (:key "f" :suffix 'test :description "roam files (not yet implemented)" :active-p nil)))))

(lem:define-key lem:*global-keymap* "C-c r" *organ-keymap*)

(defun roam-node-title (node)
  (or (cltpt/roam:node-title node) (cltpt/roam:node-id node)))

(defun roam-node-titles (node)
  (let ((titles (cltpt/roam:node-titles node))
        (id (cltpt/roam:node-id node)))
    (if *roam-titles-include-id*
        (cond ((and titles id)
               (append titles (list id)))
              (titles titles)
              (id (list id)))
        titles)))

(defun roam-node-completion-items (nodes details)
  (let ((start (lem/prompt-window::current-prompt-start-point)))
    (loop for node in nodes
          for detail in details
          collect (lem/completion-mode:make-completion-item
                   :label (roam-node-title node)
                   :detail detail
                   :start start))))

(defun prompt-for-roam-node (prompt)
  "prompt for one of the titled nodes in the current roamer, return it."
  (unless *organ-files*
    (lem:editor-error "you must customize *organ-files* first."))
  (let* ((rmr (current-roamer))
         (pairs
           (loop for node in (cltpt/roam:roamer-nodes rmr)
                 for titles = (roam-node-titles node)
                 when titles
                   append (loop for title in titles
                                collect (cons node title))))
         (type-width
           (loop for (node . title) in pairs
                 when (cltpt/roam:node-text-obj node)
                   maximize (length (symbol-name
                                     (class-name
                                      (class-of
                                       (cltpt/roam:node-text-obj node)))))))
         (details
           (loop for (node . title) in pairs
                 collect (format nil
                                 "~v@<~@[~A~]~>  ~A"
                                 type-width
                                 (when (cltpt/roam:node-text-obj node)
                                   (symbol-name
                                    (class-name
                                     (class-of
                                      (cltpt/roam:node-text-obj node)))))
                                 (file-namestring (cltpt/roam:node-file node)))))
         (choice-str
           (lem:prompt-for-string
            prompt
            ;; the items are rebuilt on each keystroke: they carry points into the prompt,
            ;; and its end moves as it is typed into. we have to do it this way because
            ;; currently lem is dumb about entries with spaces in them.
            :completion-function (lambda (x)
                                   (let ((start (lem/prompt-window::current-prompt-start-point)))
                                     (lem:completion-strings
                                      x
                                      (loop for (node . title) in pairs
                                            for detail in details
                                            collect (lem/completion-mode:make-completion-item
                                                     :label title
                                                     :detail detail
                                                     :start start))
                                      :key #'lem/completion-mode:completion-item-label)))
            ;; refuse text that isnt a node title
            :test-function (lambda (x)
                             (find x pairs :key #'cdr :test #'string=))))
         (choice-pair (find choice-str pairs :key #'cdr :test #'string=)))
    (if (null choice-pair)
        (lem:editor-error "no node titled ~S." choice-str)
        (car choice-pair))))

(defun open-roam-node (node)
  "switch to NODE's file and move to its position."
  (when node
    (let* ((dest-file (cltpt/roam:node-file node))
           (text-obj (cltpt/roam:node-text-obj node))
           (buffer (when dest-file (lem:find-file-buffer dest-file))))
      (when buffer
        (lem:switch-to-buffer buffer)
        (when (and text-obj (not (typep text-obj 'cltpt/base:document)))
          (lem:move-to-position (lem:current-point)
                                (1+ (cltpt/base:text-object-begin-in-root text-obj))))))))

(lem:define-command roam-find () ()
  (open-roam-node (prompt-for-roam-node "roam-find (node) ")))

(lem:define-command roam-insert-link () ()
  "prompt for a roam node and insert a link to it at point."
  (let* ((choice (prompt-for-roam-node "roam-insert-link "))
         (id (cltpt/roam:node-id choice)))
    (if id
        (let ((title (cltpt/roam:node-title choice)))
          (lem:insert-string (lem:current-point)
                             (if title
                                 (format nil "[[blk:~A][~A]]" id title)
                                 (format nil "[[blk:~A]]" id))))
        (lem:editor-error "node ~S has no id." (roam-node-title choice)))))

(defvar *roam-list-nodes-format*
  "%(getf cl-user::*file-info* :title) (%(getf cl-user::*file-info* :filename))"
  "format string for displaying nodes in `roam-list-nodes'.
uses `cltpt:convert-simple-format' with :title, :root-title, :id, :file, :filename, etc.")

(defun find-parent-roam-node (node all-nodes-set)
  "find the nearest ancestor of NODE's text-obj that is also a roam node in ALL-NODES-SET (a hash-table)."
  (let ((text-obj (cltpt/roam:node-text-obj node)))
    (when text-obj
      (loop for parent = (cltpt/base:text-object-parent text-obj)
              then (cltpt/base:text-object-parent parent)
            while parent
            do (let ((parent-node (cltpt/base:text-object-property parent :roam-node)))
                 (when (and parent-node
                            (gethash parent-node all-nodes-set))
                   (return parent-node)))))))

(defun build-roam-outline-forest (rmr)
  "build a tree of outline nodes from a roamer's nodes using text-object parent relationships."
  (let* ((nodes (cltpt/roam:roamer-nodes rmr))
         (node-to-outline (make-hash-table :test 'eq))
         (all-nodes-set (make-hash-table :test 'eq)))
    ;; build lookup set
    (dolist (node nodes)
      (setf (gethash node all-nodes-set) t))
    ;; create outline nodes
    (dolist (node nodes)
      (setf (gethash node node-to-outline)
            (organ/outline-mode:create-outline-node
             (cltpt/roam:node-info-format-str node *roam-list-nodes-format*)
             :children nil)))
    ;; build parent-child relationships
    (let ((roots))
      (dolist (node nodes)
        (let* ((parent-roam-node (find-parent-roam-node node all-nodes-set))
               (outline-node (gethash node node-to-outline))
               (parent-outline (when parent-roam-node
                                 (gethash parent-roam-node node-to-outline))))
          (if parent-outline
              (push outline-node
                    (organ/outline-mode:outline-node-children parent-outline))
              (push outline-node roots))))
      ;; reverse children to preserve original order
      (maphash
       (lambda (key outline-node)
         (setf (organ/outline-mode:outline-node-children outline-node)
               (nreverse (organ/outline-mode:outline-node-children outline-node))))
       node-to-outline)
      (values (nreverse roots) node-to-outline))))

(lem:define-command roam-list-nodes () ()
  (if *organ-files*
      (let* ((rmr (current-roamer)))
        (multiple-value-bind (forest node-to-outline)
            (build-roam-outline-forest rmr)
          (let ((outline-to-node (make-hash-table :test 'eq)))
            (maphash
             (lambda (roam-node outline-node)
               (setf (gethash outline-node outline-to-node) roam-node))
             node-to-outline)
            (organ/outline-mode:open-outline
             forest
             :action-function
             (lambda (outline-node)
               (open-roam-node (gethash outline-node outline-to-node)))))))
      (lem:message "you must customize *organ-files* first.")))

(lem:define-command agenda-open () ()
  (if *organ-files*
      (let* ((rmr (current-roamer))
             (agenda (cltpt/agenda:from-roamer rmr :include-tags *agenda-include-tags* :exclude-tags *agenda-exclude-tags*))
             (range *agenda-timestamp-range*))
        (organ/agenda-mode:agenda-mode-open
         agenda
         :begin-ts (when range (cltpt/agenda:time-range-begin range))
         :end-ts (when range (cltpt/agenda:time-range-end range))
         :include-done *agenda-include-done*
         :first-repeat-only *agenda-first-repeat-only*
         :include-undated *agenda-include-undated*)
        (lem:message "loaded agenda."))
      (lem:message "you must customize *organ-files* first.")))