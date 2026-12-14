;;; monk-file.el --- File resources for Monk  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov

;; Author: Teodor Zlatanov <tzz@lifelogs.com>
;; Keywords: tools, unix, files

;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;;; Commentary:

;; Resources: `monk-directory', `monk-symlink', `monk-file',
;; `monk-line-in-file', `monk-absent'.
;;
;; All paths are interpreted on the target machine.  A leading `~'
;; expands to the home directory of the login user, or of root when
;; :sudo is set.

;;; Code:

(require 'monk)
(require 'diff)

(defconst monk-file-default-mode #o644
  "Mode for files when the policy gives none.")

(defconst monk-directory-default-mode #o755
  "Mode for directories when the policy gives none.")

(defconst monk-diff-switches "-u"
  "Switches for `diff-no-select' when Monk renders a content diff.")

;;;; Shared helpers

(defun monk--mode-string (mode)
  "Return MODE as an octal string."
  (format "%04o" mode))

(cl-defgeneric monk-file-read (machine path &optional sudo)
  "Return the content of PATH on MACHINE as a string, or nil when absent.
When SUDO is non-nil, read as root.")

(cl-defgeneric monk-file-write (machine path content &optional sudo mode)
  "Write CONTENT to PATH on MACHINE.  Set MODE when non-nil.
When SUDO is non-nil, write as root.")

(cl-defgeneric monk--ownership-changes (machine full owner group sudo)
  "Return ownership changes for FULL on MACHINE against OWNER and GROUP.")

(cl-defgeneric monk--apply-ownership (machine path owner group sudo)
  "Set OWNER and GROUP on PATH of MACHINE.")

(cl-defmethod monk-file-read ((m monk-machine) path &optional sudo)
  (let ((full (monk-machine-path m path sudo)))
    (when (file-exists-p full)
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8-unix))
          (insert-file-contents full))
        (buffer-string)))))

(cl-defmethod monk-file-write ((m monk-machine) path content &optional sudo mode)
  (let ((full (monk-machine-path m path sudo)))
    (let ((parent (file-name-directory full)))
      (when (and parent (not (file-directory-p parent)))
        (make-directory parent t)))
    (with-temp-file full
      (let ((coding-system-for-write 'utf-8-unix))
        (insert content)))
    (when mode
      (set-file-modes full mode))
    full))

(defun monk--unified-diff (old new label)
  "Return a unified diff between strings OLD and NEW labeled LABEL.
Uses the `diff' library, so `diff-command' and the user's settings
apply.  The two header lines name a/LABEL and b/LABEL instead of the
temporary files."
  (let ((old-file (make-temp-file "monk-old"))
        (new-file (make-temp-file "monk-new"))
        ;; The diff process needs a directory that exists on the
        ;; controller.  The caller's `default-directory' can be a remote
        ;; path or a `~' that HOME no longer resolves.
        (default-directory (file-name-as-directory
                            (expand-file-name temporary-file-directory))))
    (unwind-protect
        (progn
          (with-temp-file old-file (insert (or old "")))
          (with-temp-file new-file (insert new))
          (let ((buffer (diff-no-select old-file new-file monk-diff-switches t
                                        (generate-new-buffer " *monk-diff*"))))
            (unwind-protect
                (with-current-buffer buffer
                  (goto-char (point-min))
                  ;; Keep the hunks only: drop the command line at the
                  ;; top and the "Diff finished" trailer.
                  (let ((start (or (and (re-search-forward "^--- " nil t) (line-beginning-position))
                                   (point-max)))
                        (end (or (and (goto-char (point-max))
                                      (re-search-backward "^\\(Diff finished\\|diff .* finished\\)" nil t)
                                      (line-beginning-position))
                                 (point-max))))
                    (let ((text (buffer-substring-no-properties start end)))
                      (setq text (replace-regexp-in-string
                                  (concat "\\`--- " (regexp-quote old-file) "[^\n]*")
                                  (concat "--- a/" label) text t t))
                      (setq text (replace-regexp-in-string
                                  (concat "^\\+\\+\\+ " (regexp-quote new-file) "[^\n]*")
                                  (concat "+++ b/" label) text t t))
                      (string-trim-right text "\n+"))))
              (kill-buffer buffer))))
      (delete-file old-file)
      (delete-file new-file))))

(defun monk--parent-directories-to-create (full)
  "Return the missing ancestors of FULL, shallowest first."
  (let ((missing nil)
        (dir (file-name-directory (directory-file-name full))))
    (while (and dir (not (file-directory-p dir)))
      (push dir missing)
      (setq dir (file-name-directory (directory-file-name dir))))
    missing))

;;;; directory

(defclass monk-directory-resource (monk-resource)
  ((mode :initarg :mode
         :initform nil
         :documentation "Octal integer mode, or nil to leave the mode alone.")
   (owner :initarg :owner
          :initform nil
          :documentation "Owner user name, or nil to leave the owner alone.")
   (group :initarg :group
          :initform nil
          :documentation "Group name, or nil to leave the group alone."))
  "A directory that must exist.")

(cl-defmethod monk-check ((r monk-directory-resource) (m monk-machine))
  (let* ((full (monk-machine-path m (oref r name) (oref r sudo)))
         (changes nil))
    (cond
     ((not (file-exists-p full))
      (setq changes (plist-put changes :create t)))
     ((not (file-directory-p full))
      (signal 'monk-resource-error
              (list (format "%s exists and is not a directory" (oref r name)))))
     (t
      (when (and (oref r mode)
                 (/= (logand (file-modes full) #o7777) (oref r mode)))
        (setq changes (plist-put changes :mode
                                 (list (file-modes full) (oref r mode)))))
      (let ((ownership (monk--ownership-changes m full (oref r owner) (oref r group)
                                                (oref r sudo))))
        (when ownership
          (setq changes (append changes ownership))))))
    changes))

(cl-defmethod monk-repair ((r monk-directory-resource) (m monk-machine) changes)
  (let ((full (monk-machine-path m (oref r name) (oref r sudo)))
        (notes nil))
    (when (plist-get changes :create)
      (make-directory full t)
      (when (oref r mode)
        (set-file-modes full (oref r mode)))
      (push "created" notes))
    (when (plist-get changes :mode)
      (set-file-modes full (oref r mode))
      (push (format "mode %s" (monk--mode-string (oref r mode))) notes))
    (when (or (plist-get changes :owner) (plist-get changes :group)
              (and (plist-get changes :create) (or (oref r owner) (oref r group))))
      (monk--apply-ownership m (monk-machine-local-path full)
                             (oref r owner) (oref r group) (oref r sudo))
      (push "ownership" notes))
    (string-join (nreverse notes) ", ")))

(cl-defmethod monk-resource-paths ((r monk-directory-resource))
  (list (oref r name)))

(monk-define-resource monk-directory monk-directory-resource
  "Ensure directory PATH exists, with the given mode and ownership."
  ((path :type path :doc "The directory."))
  ((mode :type mode :doc "Octal mode, for example #o700.  Nil leaves it alone.")
   (owner :type string :doc "User name.")
   (group :type string :doc "Group name.")))

;;;; ownership helpers

(cl-defmethod monk--ownership-changes ((_m monk-machine) full owner group _sudo)
  "Return :owner and :group changes for FULL against OWNER and GROUP.
Reads names through `file-attributes', which TRAMP answers for remote
and sudo paths, so no `stat' runs and BSD/GNU differences vanish."
  (when (or owner group)
    (let* ((attributes (file-attributes full 'string))
           (current-owner (file-attribute-user-id attributes))
           (current-group (file-attribute-group-id attributes))
           (changes nil))
      (when (and owner (not (equal owner current-owner)))
        (setq changes (plist-put changes :owner (list current-owner owner))))
      (when (and group (not (equal group current-group)))
        (setq changes (plist-put changes :group (list current-group group))))
      changes)))

(cl-defmethod monk--apply-ownership ((m monk-machine) path owner group sudo)
  "Set OWNER and GROUP on PATH of M.  SUDO runs it as root.
Emacs has `tramp-set-file-uid-gid', but it takes numeric ids and the
policy names users; resolving a name to an id needs a process on the
target anyway, so this stays one `chown' call."
  (monk-exec-string m "chown"
                    (concat (or owner "") (and group (concat ":" group)))
                    path :sudo sudo))

;;;; symlink

(defclass monk-symlink-resource (monk-resource)
  ((target :initarg :target
           :type string
           :documentation "Path the link points to.  A leading ~ expands on the target.")
   (force :initarg :force
          :initform t
          :documentation "Replace an existing file or link at the link path."))
  "A symbolic link at NAME that points to TARGET.")

(cl-defmethod monk--symlink-target ((r monk-symlink-resource) (m monk-machine))
  "Return the target of R as the link text on M.
A leading `~' is expanded on M, because `make-symbolic-link' stores
the text verbatim and a literal `~' in a link is dangling."
  (monk-machine-expand m (oref r target) (oref r sudo)))

(cl-defmethod monk-check ((r monk-symlink-resource) (m monk-machine))
  (let* ((full (monk-machine-path m (oref r name) (oref r sudo)))
         (target (monk--symlink-target r m))
         (current (file-symlink-p full)))
    (cond
     ((equal current target) nil)
     (current
      (list :retarget (list current target)))
     ((file-exists-p full)
      (unless (oref r force)
        (signal 'monk-resource-error
                (list (format "%s exists and is not a link" (oref r name)))))
      (list :replace (list (if (file-directory-p full) 'directory 'file) target)))
     (t
      (list :create target)))))

(cl-defmethod monk-repair ((r monk-symlink-resource) (m monk-machine) changes)
  (let ((full (monk-machine-path m (oref r name) (oref r sudo)))
        (target (monk--symlink-target r m)))
    (dolist (dir (monk--parent-directories-to-create full))
      (make-directory dir)
      (set-file-modes dir #o700))
    (cond
     ((plist-get changes :replace)
      (if (eq 'directory (car (plist-get changes :replace)))
          (delete-directory full t)
        (delete-file full)))
     ((plist-get changes :retarget)
      (delete-file full)))
    (make-symbolic-link target full)
    (format "-> %s" target)))

(cl-defmethod monk-resource-paths ((r monk-symlink-resource))
  "Return the link of R and its target.
The watcher wants both, so that a replaced target re-checks the link."
  (list (oref r name) (oref r target)))

(monk-define-resource monk-symlink monk-symlink-resource
  "Ensure PATH is a symbolic link to TARGET."
  ((path :type path :doc "The link.")
   (target :type path :doc "What it points to.  A leading ~ expands on the machine."))
  ((force :type boolean :default t :doc "Replace a file or directory in the way.")))

;;;; file

(defclass monk-file-resource (monk-resource)
  ((content :initarg :content
            :initform nil
            :documentation "Desired content string.  Mutually exclusive with source.")
   (source :initarg :source
           :initform nil
           :documentation "Controller-side file to copy.  Mutually exclusive with content.")
   (mode :initarg :mode
         :initform nil
         :documentation "Octal integer mode, or nil for `monk-file-default-mode' on create.")
   (owner :initarg :owner :initform nil)
   (group :initarg :group :initform nil))
  "A file whose full content Monk owns.")

(cl-defmethod monk--file-desired-content ((r monk-file-resource))
  "Return the desired content of R."
  (cond
   ((oref r content) (oref r content))
   ((oref r source)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents (expand-file-name (oref r source))))
      (buffer-string)))
   (t (signal 'monk-resource-error
              (list (format "%s has neither :content nor :source" (oref r name)))))))

(cl-defmethod monk-check ((r monk-file-resource) (m monk-machine))
  (let* ((full (monk-machine-path m (oref r name) (oref r sudo)))
         (desired (monk--file-desired-content r))
         (current (monk-file-read m (oref r name) (oref r sudo)))
         (changes nil))
    ;; A symlink where the file belongs is replaced, whatever it points
    ;; at: a write through the link would change the link's target, a
    ;; file this resource does not own (a checkout, say).  Puppet's
    ;; rule for `ensure => file'.
    (when (file-symlink-p full)
      (setq changes (plist-put changes :symlink (file-symlink-p full))))
    (cond
     ((null current)
      (setq changes (plist-put changes :create t)))
     ((not (equal current desired))
      (setq changes (plist-put changes :content t))))
    (when (and current (oref r mode)
               (/= (logand (file-modes full) #o7777) (oref r mode)))
      (setq changes (plist-put changes :mode (list (file-modes full) (oref r mode)))))
    (when current
      (setq changes (append changes
                            (monk--ownership-changes m full (oref r owner) (oref r group)
                                                     (oref r sudo)))))
    changes))

(defun monk--attribute-diff (path changes)
  "Return an attributes entry for PATH from the :mode :owner :group of CHANGES."
  (let (before after)
    (dolist (key '(:mode :owner :group))
      (let ((pair (plist-get changes key)))
        (when (and (consp pair) (= 2 (length pair)))
          (push (cons (intern (substring (symbol-name key) 1)) (car pair)) before)
          (push (cons (intern (substring (symbol-name key) 1)) (cadr pair)) after))))
    (and after (monk-diff-attributes path (nreverse before) (nreverse after)))))

(cl-defmethod monk-diff ((r monk-file-resource) (m monk-machine) changes)
  (delq nil
        (list (and (or (plist-get changes :create) (plist-get changes :content))
                   (monk-diff-content (monk-file-read m (oref r name) (oref r sudo))
                                      (monk--file-desired-content r)
                                      (oref r name)))
              (monk--attribute-diff (oref r name) changes))))

(cl-defmethod monk-diff ((r monk-directory-resource) (_m monk-machine) changes)
  (let ((entry (monk--attribute-diff (oref r name) changes)))
    (and entry (list entry))))

(cl-defmethod monk-repair ((r monk-file-resource) (m monk-machine) changes)
  (let ((notes nil))
    (when (plist-get changes :symlink)
      ;; the link itself, never its target
      (delete-file (monk-machine-path m (oref r name) (oref r sudo)))
      (push (format "replaced symlink to %s" (plist-get changes :symlink)) notes))
    (when (or (plist-get changes :create) (plist-get changes :content) (plist-get changes :symlink))
      (monk-file-write m (oref r name) (monk--file-desired-content r) (oref r sudo)
                       (or (oref r mode)
                           (and (or (plist-get changes :create) (plist-get changes :symlink))
                                monk-file-default-mode)))
      (unless (plist-get changes :symlink)
        (push (if (plist-get changes :create) "created" "content") notes)))
    (when (plist-get changes :mode)
      (set-file-modes (monk-machine-path m (oref r name) (oref r sudo)) (oref r mode))
      (push (format "mode %s" (monk--mode-string (oref r mode))) notes))
    (when (or (plist-get changes :owner) (plist-get changes :group)
              (and (plist-get changes :create) (or (oref r owner) (oref r group))))
      (monk--apply-ownership m (monk-machine-local-path
                                (monk-machine-path m (oref r name) (oref r sudo)))
                             (oref r owner) (oref r group) (oref r sudo))
      (push "ownership" notes))
    (string-join (nreverse notes) ", ")))

(cl-defmethod monk-resource-paths ((r monk-file-resource))
  (list (oref r name)))

(monk-define-resource monk-file monk-file-resource
  "Ensure PATH has the given content, mode, and ownership."
  ((path :type path :doc "The file."))
  ((content :type string :doc "Exact content.")
   (source :type path :doc "Local file whose content is copied.")
   (mode :type mode :doc "Octal mode.  Nil leaves it alone.")
   (owner :type string :doc "User name.")
   (group :type string :doc "Group name."))
  :one-of (content source)
  :exclusive ((content source)))

;;;; line-in-file

(defclass monk-line-in-file-resource (monk-resource)
  ((path :initarg :path
         :type string
         :documentation "The file to edit.  The name slot carries a suffix.")
   (line :initarg :line
         :type string
         :documentation "The line that must be present, without newline.")
   (regexp :initarg :regexp
           :initform nil
           :documentation "Regexp that identifies the line to replace.
When nil, match the literal line.")
   (state :initarg :state
          :initform 'present
          :documentation "One of `present' or `absent'.")
   (insert-after :initarg :insert-after
                 :initform nil
                 :documentation "Regexp.  Insert after the last match, else at end.")
   (insert-before :initarg :insert-before
                  :initform nil
                  :documentation "Regexp.  Insert before the first match, else at end.")
   (create :initarg :create
           :initform nil
           :documentation "Create the file when it does not exist."))
  "A single line that must be present or absent in a file.")

(cl-defun monk-edit-line (current line &key regexp (state 'present)
                                  insert-after insert-before)
  "Return CURRENT text with LINE made present or absent.
REGEXP identifies the line to replace.  When nil, match LINE
literally.  STATE is `present' or `absent'.  INSERT-AFTER and
INSERT-BEFORE are regexps that place a new line.  Without them, or
without a match, append at the end."
  (let ((regexp (or regexp (concat "^" (regexp-quote line) "$"))))
    (with-temp-buffer
      (insert (or current ""))
      (pcase state
        ('absent
         (goto-char (point-min))
         (while (re-search-forward regexp nil t)
           (delete-region (line-beginning-position)
                          (min (point-max) (1+ (line-end-position))))
           (unless (bolp) (forward-line 1))))
        ('present
         (goto-char (point-min))
         (let ((found nil)
               (literal (concat "^" (regexp-quote line) "$")))
           (while (and (not found) (re-search-forward regexp nil t))
             (setq found t)
             (delete-region (line-beginning-position) (line-end-position))
             (insert line))
           ;; The regexp identifies the old line.  After one repair the
           ;; new line often no longer matches it, so a literal hit
           ;; also counts as present.
           (unless found
             (goto-char (point-min))
             (setq found (re-search-forward literal nil t)))
           (unless found
             (cond
              ((and insert-before
                    (progn (goto-char (point-min))
                           (re-search-forward insert-before nil t)))
               (goto-char (line-beginning-position))
               (insert line "\n"))
              ((and insert-after
                    (progn (goto-char (point-max))
                           (re-search-backward insert-after nil t)))
               (goto-char (line-end-position))
               (insert "\n" line))
              (t
               (goto-char (point-max))
               (unless (or (bobp) (bolp)) (insert "\n"))
               (insert line "\n"))))))
        (other (signal 'monk-resource-error
                       (list (format "Unknown line state %S" other)))))
      (buffer-string))))

(cl-defmethod monk--line-in-file-compute ((r monk-line-in-file-resource) current)
  "Return the new content of the file for R given CURRENT content."
  (monk-edit-line current (oref r line)
                  :regexp (oref r regexp)
                  :state (oref r state)
                  :insert-after (oref r insert-after)
                  :insert-before (oref r insert-before)))

(cl-defmethod monk-check ((r monk-line-in-file-resource) (m monk-machine))
  (let ((current (monk-file-read m (oref r path) (oref r sudo))))
    (cond
     ((and (null current) (eq (oref r state) 'absent)) nil)
     ((and (null current) (not (oref r create)))
      (signal 'monk-resource-error
              (list (format "%s does not exist and :create is nil" (oref r path)))))
     (t
      (let ((new (monk--line-in-file-compute r current)))
        (unless (equal new current)
          (list :content t :create (null current))))))))

(cl-defmethod monk-diff ((r monk-line-in-file-resource) (m monk-machine) _changes)
  (let ((current (monk-file-read m (oref r path) (oref r sudo))))
    (list (monk-diff-content current (monk--line-in-file-compute r current) (oref r path)))))

(cl-defmethod monk-repair ((r monk-line-in-file-resource) (m monk-machine) changes)
  (let ((current (monk-file-read m (oref r path) (oref r sudo))))
    (monk-file-write m (oref r path) (monk--line-in-file-compute r current)
                     (oref r sudo)
                     (and (plist-get changes :create) monk-file-default-mode))
    (format "%s line" (if (eq (oref r state) 'absent) "removed" "set"))))

(cl-defmethod monk-resource-paths ((r monk-line-in-file-resource))
  (list (oref r path)))

(monk-define-resource monk-line-in-file monk-line-in-file-resource
  "Ensure LINE is present in PATH, or absent with :state absent.
The resource name is PATH followed by # and the regexp or line, so
one file can hold several line resources."
  ((path :type path :doc "The file.")
   (line :type string :doc "The line, without newline."))
  ((regexp :type string :doc "Match this line instead of LINE itself; replace it with LINE.")
   (state :type symbol :default present :choices (present absent))
   (insert-after :type string :doc "Regexp of the line to insert after; EOF is the default.")
   (insert-before :type string :doc "Regexp of the line to insert before.")
   (create :type boolean :doc "Create the file when it is missing."))
  ;; With :no-log the line must not be in the name either: the name
  ;; goes into every event and history row.  A hash keeps it unique.
  :name-form (format "%s#%s" path
                     (cond ((plist-get rest :no-log)
                            (concat "no-log-" (substring (sha1 (or (plist-get args :regexp) line)) 0 8)))
                           (t (or (plist-get args :regexp) line)))))

;;;; absent

(defclass monk-absent-resource (monk-resource)
  ()
  "A path that must not exist.")

(cl-defmethod monk-check ((r monk-absent-resource) (m monk-machine))
  (let ((full (monk-machine-path m (oref r name) (oref r sudo))))
    (when (or (file-exists-p full) (file-symlink-p full))
      (list :remove (cond ((file-symlink-p full) 'symlink)
                          ((file-directory-p full) 'directory)
                          (t 'file))))))

(cl-defmethod monk-repair ((r monk-absent-resource) (m monk-machine) changes)
  (let ((full (monk-machine-path m (oref r name) (oref r sudo))))
    (if (eq 'directory (plist-get changes :remove))
        (delete-directory full t)
      (delete-file full))
    (format "removed %s" (plist-get changes :remove))))

(cl-defmethod monk-resource-paths ((r monk-absent-resource))
  (list (oref r name)))

(monk-define-resource monk-absent monk-absent-resource
  "Ensure PATH does not exist."
  ((path :type path :doc "File, link, or directory to remove."))
  ())

(monk-note-load 'monk-file)
(provide 'monk-file)
;;; monk-file.el ends here
