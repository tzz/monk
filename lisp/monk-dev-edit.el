;;; monk-dev-edit.el --- Edit a projects file  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov

;; Author: Teodor Zlatanov <tzz@lifelogs.com>
;; Keywords: tools, vc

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

;; An editor for the projects a policy keeps in a file (the Projects
;; file section of monk-dev.el): `(monk-dev-edit VARIABLE FILE)' opens
;; `*monk-projects*' on the list VARIABLE holds, or on the file when
;; the variable is empty.  Each project is a fold: its name and
;; remote, its note, then one line per checkout with the classes, the
;; path, the branch, and pills for what else the line says.  The keys
;; change the list in memory and the header says `unsaved' until `s'
;; writes the file and sets the variable, so a plan right after sees
;; the change and the agent, which loads the file, picks it up on its
;; next look.  Order matters, since Emacs loads the checkouts in it,
;; so M-up and M-down move a project or a checkout.
;;
;;   a add project   c add checkout   e edit a field   r rename   d delete
;;   M-up M-down move   s save   g revert   . file   TAB fold   n p move   q

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'monk-dev)
(require 'monk-ui)

(defconst monk-dev-edit-buffer-name "*monk-projects*"
  "The buffer `monk-dev-edit' draws the projects in.")

(defconst monk-dev-edit-checkout-fields
  '((classes . "Classes (a class, a list, or t)")
    (path . "Path on the machine")
    (branch . "Branch")
    (load-path . "Subdirectories for load-path, a string or a list, \"\" the checkout")
    (after . "Shell commands run after HEAD moved, a list of strings")
    (worktree-of . "Main checkout this one is a worktree of, or nil")
    (pull . "Update on a converge")
    (push . "U pushes it"))
  "The fields of a checkout line `e' offers, with their prompts.")

(defconst monk-dev-edit-project-fields
  '((name . "Project name")
    (remote . "Remote URL")
    (note . "Note"))
  "The fields of a project line `e' offers, with their prompts.")

(defgroup monk-dev-edit nil
  "The editor of a projects file."
  :group 'monk-dev
  :prefix "monk-dev-edit-")

(defface monk-dev-edit-project '((t :inherit monk-ui-machine)) "A project name.")
(defface monk-dev-edit-classes '((t :inherit monk-ui-key)) "The classes of a checkout line.")
(defface monk-dev-edit-pill '((t :inherit monk-ui-skipped)) "A detail pill on a checkout line.")
(defface monk-dev-edit-note '((t :inherit font-lock-comment-face)) "A project's note.")

(defvar-local monk-dev-edit--projects nil
  "The list being edited: a copy, until `s' makes it the variable's value.")

(defvar-local monk-dev-edit--variable nil
  "The variable the projects belong to.")

(defvar-local monk-dev-edit--file nil
  "The file `s' writes.")

(defvar-local monk-dev-edit--dirty nil
  "Non-nil when the list in memory differs from the file.")

(defvar monk-dev-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "TAB") #'monk-ui-toggle-fold)
    (define-key map (kbd "<tab>") #'monk-ui-toggle-fold)
    (define-key map (kbd "n") #'monk-dev-edit-next)
    (define-key map (kbd "p") #'monk-dev-edit-previous)
    (define-key map (kbd "a") #'monk-dev-edit-add-project)
    (define-key map (kbd "c") #'monk-dev-edit-add-checkout)
    (define-key map (kbd "e") #'monk-dev-edit-field)
    (define-key map (kbd "RET") #'monk-dev-edit-field)
    (define-key map (kbd "r") #'monk-dev-edit-rename)
    (define-key map (kbd "d") #'monk-dev-edit-delete)
    (define-key map (kbd "M-<up>") #'monk-dev-edit-move-up)
    (define-key map (kbd "M-<down>") #'monk-dev-edit-move-down)
    (define-key map (kbd "s") #'monk-dev-edit-save)
    (define-key map (kbd "g") #'monk-dev-edit-revert)
    (define-key map (kbd ".") #'monk-dev-edit-find-file)
    (define-key map (kbd "?") #'monk-dev-edit-help)
    (define-key map (kbd "q") #'monk-ui-quit)
    map)
  "Keymap for `monk-dev-edit-mode'.")

(define-derived-mode monk-dev-edit-mode special-mode "Monk-Projects"
  "Edit the projects of a policy: projects fold, checkouts are lines.
\\{monk-dev-edit-mode-map}"
  (setq buffer-read-only t truncate-lines t)
  (setq-local line-move-ignore-invisible t)
  (buffer-disable-undo)
  (setq-local header-line-format '(:eval (monk-dev-edit--header-line))))

(defun monk-dev-edit--header-line ()
  "Return the editor's header: file, counts, dirty mark."
  (let ((checkouts (apply #'+ (mapcar (lambda (p) (length (nth 3 (monk-dev-project-parts p))))
                                      monk-dev-edit--projects))))
    (concat
     (propertize " PROJECTS " 'face 'monk-ui-header)
     (propertize (format " %s " (abbreviate-file-name monk-dev-edit--file)) 'face 'monk-ui-key)
     (propertize (format " %d project%s, %d checkout%s"
                         (length monk-dev-edit--projects) (if (= 1 (length monk-dev-edit--projects)) "" "s")
                         checkouts (if (= 1 checkouts) "" "s"))
                 'face 'monk-ui-header)
     (if monk-dev-edit--dirty
         (propertize "  unsaved: s writes the file" 'face 'monk-ui-partial)
       "")
     (propertize (substitute-command-keys "  \\[monk-dev-edit-help] keys") 'face 'monk-ui-header))))

(defun monk-dev-edit-help ()
  "Show the editor's keys."
  (interactive)
  (message "%s" (substitute-command-keys
                 "\\[monk-dev-edit-add-project] add project  \\[monk-dev-edit-add-checkout] add checkout  \\[monk-dev-edit-field] edit field  \\[monk-dev-edit-rename] rename  \\[monk-dev-edit-delete] delete  \\[monk-dev-edit-move-up]/\\[monk-dev-edit-move-down] move  \\[monk-dev-edit-save] save  \\[monk-dev-edit-revert] revert  \\[monk-dev-edit-find-file] file  \\[monk-ui-toggle-fold] fold  \\[monk-dev-edit-next]/\\[monk-dev-edit-previous] checkouts  \\[monk-ui-quit] quit")))

;;;###autoload
(defun monk-dev-edit (variable file)
  "Edit the projects of VARIABLE, kept in FILE, in `monk-dev-edit-buffer-name'.
The list shown is VARIABLE's value, or FILE's when the variable is
empty; `s' writes FILE and sets VARIABLE."
  (let ((buffer (get-buffer-create monk-dev-edit-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'monk-dev-edit-mode)
        (monk-dev-edit-mode))
      (setq monk-dev-edit--variable variable
            monk-dev-edit--file (expand-file-name file)
            monk-dev-edit--projects (copy-tree (or (and (boundp variable) (symbol-value variable))
                                                   (monk-dev-read-projects file variable)))
            monk-dev-edit--dirty nil)
      (monk-dev-edit-refresh))
    (pop-to-buffer buffer)
    buffer))

;;;; Drawing

(defun monk-dev-edit--pill (text)
  "Return TEXT as a pill."
  (concat " " (propertize (format " %s " text) 'face 'monk-dev-edit-pill)))

(defun monk-dev-edit--checkout-pills (plist)
  "Return the pills for the keys of PLIST, a checkout line's tail."
  (concat
   (when (plist-member plist :load-path)
     (monk-dev-edit--pill (format "load-path %s" (mapconcat (lambda (d) (format "%S" d))
                                                            (ensure-list (plist-get plist :load-path)) " "))))
   (when (plist-get plist :after)
     (monk-dev-edit--pill (format "after %s" (mapconcat (lambda (c) (format "%S" c)) (plist-get plist :after) " "))))
   (when (plist-get plist :worktree-of)
     (monk-dev-edit--pill (format "worktree of %s" (plist-get plist :worktree-of))))
   (when (and (plist-member plist :pull) (not (plist-get plist :pull)))
     (monk-dev-edit--pill "pull off"))
   (when (and (plist-member plist :push) (not (plist-get plist :push)))
     (monk-dev-edit--pill "push off"))))

(defun monk-dev-edit--insert-checkout (index checkout)
  "Insert the line for CHECKOUT, the INDEXth of its project."
  (pcase-let ((`(,classes ,path ,branch . ,plist) checkout)
              (start (point)))
    (insert "    "
            (propertize (format "%-12s" (if (listp classes) (mapconcat #'symbol-name classes ",") (format "%s" classes)))
                        'face 'monk-dev-edit-classes)
            " " path " " (propertize branch 'face 'bold)
            (monk-dev-edit--checkout-pills plist)
            "\n")
    (add-text-properties start (point) (list 'monk-dev-edit-checkout index))))

(defun monk-dev-edit--insert-project (project folds)
  "Insert PROJECT as a fold, its state from FOLDS."
  (pcase-let* ((`(,name ,remote ,note ,checkouts) (monk-dev-project-parts project))
               (id (intern (format "project-%s" name)))
               (start (point)))
    (monk-ui-insert-fold
     id
     (concat (propertize name 'face 'monk-dev-edit-project)
             "  " (propertize remote 'face 'monk-ui-skipped))
     (lambda ()
       (when note
         (let ((note-start (point)))
           (insert "    " (propertize note 'face 'monk-dev-edit-note) "\n")
           (put-text-property note-start (point) 'monk-dev-edit-project name)))
       (cl-loop for checkout in checkouts
                for index from 0
                do (monk-dev-edit--insert-checkout index checkout)))
     (if (assq id folds) (cdr (assq id folds)) t)
     t)
    (put-text-property start (point) 'monk-dev-edit-project name)))

(defun monk-dev-edit-refresh ()
  "Redraw from the list in memory, keeping folds and point."
  (interactive)
  (let ((folds (monk-ui--fold-states))
        (at (monk-dev-edit--at-point))
        (line (count-lines (point-min) (line-beginning-position)))
        (inhibit-read-only t))
    (erase-buffer)
    (if monk-dev-edit--projects
        (dolist (project monk-dev-edit--projects)
          (monk-dev-edit--insert-project project folds))
      (insert (propertize "No projects yet: a adds one.\n" 'face 'monk-ui-skipped)))
    (goto-char (point-min))
    (let ((pos (and at (monk-dev-edit--position-of at))))
      (if pos (goto-char pos) (forward-line line)))))

;;;; Point

(defun monk-dev-edit--at-point ()
  "Return (PROJECT-NAME . CHECKOUT-INDEX) for the line at point, or nil.
CHECKOUT-INDEX is nil on a project's heading or note line."
  (let* ((bol (line-beginning-position))
         (name (or (get-text-property bol 'monk-dev-edit-project)
                   (get-text-property (point) 'monk-dev-edit-project))))
    (and name (cons name (get-text-property bol 'monk-dev-edit-checkout)))))

(defun monk-dev-edit--position-of (at)
  "Return the start of the first line that shows AT, or nil.
AT is as `monk-dev-edit--at-point' returns it.  Line by line: the
buffer is small, and two headings in a row share the same properties."
  (save-excursion
    (goto-char (point-min))
    (let ((found nil))
      (while (and (not found) (not (eobp)))
        (when (and (equal (get-text-property (point) 'monk-dev-edit-project) (car at))
                   (equal (get-text-property (point) 'monk-dev-edit-checkout) (cdr at)))
          (setq found (point)))
        (forward-line 1))
      found)))

(defun monk-dev-edit--project (name)
  "Return the project called NAME in the list, or signal."
  (or (seq-find (lambda (p) (equal (car p) name)) monk-dev-edit--projects)
      (user-error "No project called %s" name)))

(defun monk-dev-edit--project-at-point ()
  "Return the project of the line at point, or signal."
  (let ((at (monk-dev-edit--at-point)))
    (unless at (user-error "No project on this line"))
    (monk-dev-edit--project (car at))))

(defun monk-dev-edit--checkout-at-point ()
  "Return (PROJECT . CHECKOUT) for the checkout line at point, or signal."
  (let ((at (monk-dev-edit--at-point)))
    (unless (and at (cdr at)) (user-error "No checkout on this line"))
    (let ((project (monk-dev-edit--project (car at))))
      (cons project (nth (cdr at) (nth 3 (monk-dev-project-parts project)))))))

(defun monk-dev-edit-next (&optional count)
  "Move to the next checkout line, COUNT times."
  (interactive "p")
  (dotimes (_ (or count 1))
    (let ((pos (next-single-property-change (line-end-position) 'monk-dev-edit-checkout)))
      (while (and pos (null (get-text-property pos 'monk-dev-edit-checkout)))
        (setq pos (next-single-property-change pos 'monk-dev-edit-checkout)))
      (if pos (goto-char pos) (user-error "No next checkout")))))

(defun monk-dev-edit-previous (&optional count)
  "Move to the previous checkout line, COUNT times."
  (interactive "p")
  (dotimes (_ (or count 1))
    (let ((pos (previous-single-property-change (line-beginning-position) 'monk-dev-edit-checkout)))
      (while (and pos (> pos (point-min)) (null (get-text-property (1- pos) 'monk-dev-edit-checkout)))
        (setq pos (previous-single-property-change pos 'monk-dev-edit-checkout)))
      (if (and pos (> pos (point-min)))
          (progn (goto-char (1- pos)) (beginning-of-line))
        (user-error "No previous checkout")))))

;;;; Edits

(defun monk-dev-edit--apply (projects)
  "Make PROJECTS the list in memory, after validating, mark unsaved, redraw."
  (monk-dev-validate-projects projects)
  (setq monk-dev-edit--projects projects
        monk-dev-edit--dirty t)
  (monk-dev-edit-refresh))

(defun monk-dev-edit--replace-project (old new)
  "Return the list with project OLD replaced by NEW."
  (mapcar (lambda (p) (if (eq p old) new p)) monk-dev-edit--projects))

(defun monk-dev-edit--build-project (name remote note checkouts)
  "Return a project entry from NAME, REMOTE, NOTE and CHECKOUTS."
  (append (list name remote) (and note (list :note note)) checkouts))

(defun monk-dev-edit--read-lisp (prompt current)
  "Read a Lisp value with PROMPT, CURRENT printed as the initial input."
  (read (read-string prompt (prin1-to-string current))))

(defun monk-dev-edit--read-classes (prompt current)
  "Read the classes of a checkout line with PROMPT, CURRENT shown.
A bare word is a class, words with spaces or commas a list, t all."
  (let* ((text (string-trim (read-string prompt (if (listp current)
                                                    (mapconcat #'symbol-name current " ")
                                                  (format "%s" current)))))
         (words (split-string text "[ ,]+" t)))
    (cond
     ((equal text "t") t)
     ((null words) (user-error "A checkout needs classes, or t for every machine"))
     ((= 1 (length words)) (intern (car words)))
     (t (mapcar #'intern words)))))

(defun monk-dev-edit-add-project (name remote)
  "Add a project NAME at REMOTE, after the project at point or at the end."
  (interactive (list (read-string "Project name: ")
                     (read-string "Remote URL: ")))
  (when (seq-find (lambda (p) (equal (car p) name)) monk-dev-edit--projects)
    (user-error "There is a project called %s" name))
  (let* ((new (list name remote))
         (at (ignore-errors (monk-dev-edit--project-at-point)))
         (projects (if at
                       (cl-loop for p in monk-dev-edit--projects
                                append (if (eq p at) (list p new) (list p)))
                     (append monk-dev-edit--projects (list new)))))
    (monk-dev-edit--apply projects)
    (goto-char (or (monk-dev-edit--position-of (cons name nil)) (point)))))

(defun monk-dev-edit-add-checkout (classes path branch)
  "Add a checkout line of CLASSES, PATH and BRANCH to the project at point."
  (interactive (list (monk-dev-edit--read-classes "Classes: " 'testbed)
                     (read-string "Path on the machine: " "~/source/")
                     (read-string "Branch: " "main")))
  (pcase-let* ((project (monk-dev-edit--project-at-point))
               (`(,name ,remote ,note ,checkouts) (monk-dev-project-parts project))
               (new (list classes path branch)))
    (monk-dev-edit--apply
     (monk-dev-edit--replace-project
      project (monk-dev-edit--build-project name remote note (append checkouts (list new)))))
    (goto-char (or (monk-dev-edit--position-of (cons name (length checkouts))) (point)))))

(defun monk-dev-edit--set-checkout-field (checkout field value)
  "Return CHECKOUT with FIELD set to VALUE; a default value drops the key."
  (pcase-let ((`(,classes ,path ,branch . ,plist) checkout))
    (pcase field
      ('classes (append (list value path branch) plist))
      ('path (append (list classes value branch) plist))
      ('branch (append (list classes path value) plist))
      (_ (let* ((key (intern (format ":%s" field)))
                (rest (cl-loop for (k v) on plist by #'cddr unless (eq k key) append (list k v)))
                (default (pcase field ((or 'pull 'push) t) (_ nil))))
           (append (list classes path branch)
                   rest
                   (and (not (equal value default)) (list key value))))))))

(defun monk-dev-edit-field (field)
  "Edit FIELD of the line at point.
On a heading: the project's name, remote or note; on a checkout line:
its classes, path, branch, `:load-path', `:after', `:worktree-of',
`:pull' or `:push'."
  (interactive
   (let ((at (monk-dev-edit--at-point)))
     (unless at (user-error "No project on this line"))
     (list (intern (completing-read "Field: " (mapcar (lambda (f) (symbol-name (car f)))
                                                      (if (cdr at) monk-dev-edit-checkout-fields
                                                        monk-dev-edit-project-fields))
                                    nil t)))))
  (let ((at (monk-dev-edit--at-point)))
    (if (cdr at)
        (pcase-let* ((`(,project . ,checkout) (monk-dev-edit--checkout-at-point))
                     (`(,name ,remote ,note ,checkouts) (monk-dev-project-parts project))
                     (`(,classes ,path ,branch . ,plist) checkout)
                     (prompt (concat (alist-get field monk-dev-edit-checkout-fields) ": "))
                     (value (pcase field
                              ('classes (monk-dev-edit--read-classes prompt classes))
                              ('path (read-string prompt path))
                              ('branch (read-string prompt branch))
                              ('worktree-of (let ((text (read-string prompt (or (plist-get plist :worktree-of) ""))))
                                              (and (not (string-empty-p text)) text)))
                              ((or 'pull 'push)
                               (y-or-n-p (format "%s? " (alist-get field monk-dev-edit-checkout-fields))))
                              (_ (monk-dev-edit--read-lisp prompt (plist-get plist (intern (format ":%s" field)))))))
                     (new (monk-dev-edit--set-checkout-field checkout field value)))
          (monk-dev-edit--apply
           (monk-dev-edit--replace-project
            project (monk-dev-edit--build-project
                     name remote note (mapcar (lambda (c) (if (eq c checkout) new c)) checkouts)))))
      (pcase-let* ((project (monk-dev-edit--project-at-point))
                   (`(,name ,remote ,note ,checkouts) (monk-dev-project-parts project))
                   (prompt (concat (alist-get field monk-dev-edit-project-fields) ": ")))
        (pcase field
          ('name (monk-dev-edit-rename (read-string prompt name)))
          ('remote (monk-dev-edit--apply
                    (monk-dev-edit--replace-project
                     project (monk-dev-edit--build-project name (read-string prompt remote) note checkouts))))
          ('note (let ((text (read-string prompt (or note ""))))
                   (monk-dev-edit--apply
                    (monk-dev-edit--replace-project
                     project (monk-dev-edit--build-project
                              name remote (and (not (string-empty-p text)) text) checkouts))))))))))

(defun monk-dev-edit-rename (new)
  "Rename the project at point to NEW."
  (interactive (list (read-string "New name: " (car (monk-dev-edit--project-at-point)))))
  (pcase-let* ((project (monk-dev-edit--project-at-point))
               (`(,_name ,remote ,note ,checkouts) (monk-dev-project-parts project)))
    (when (seq-find (lambda (p) (and (not (eq p project)) (equal (car p) new))) monk-dev-edit--projects)
      (user-error "There is a project called %s" new))
    (monk-dev-edit--apply
     (monk-dev-edit--replace-project project (monk-dev-edit--build-project new remote note checkouts)))))

(defun monk-dev-edit-delete ()
  "Delete the checkout at point, or the project when point is on its heading."
  (interactive)
  (let ((at (monk-dev-edit--at-point)))
    (unless at (user-error "No project on this line"))
    (if (cdr at)
        (pcase-let* ((`(,project . ,checkout) (monk-dev-edit--checkout-at-point))
                     (`(,name ,remote ,note ,checkouts) (monk-dev-project-parts project)))
          (when (y-or-n-p (format "Delete the %s checkout %s of %s? " (car checkout) (cadr checkout) name))
            (monk-dev-edit--apply
             (monk-dev-edit--replace-project
              project (monk-dev-edit--build-project name remote note (remq checkout checkouts))))))
      (let ((project (monk-dev-edit--project-at-point)))
        (when (y-or-n-p (format "Delete project %s and its %d checkout(s)? "
                                (car project) (length (nth 3 (monk-dev-project-parts project)))))
          (monk-dev-edit--apply (remq project monk-dev-edit--projects)))))))

(defun monk-dev-edit--move (delta)
  "Move the project or checkout at point by DELTA places in its list."
  (let ((at (monk-dev-edit--at-point)))
    (unless at (user-error "No project on this line"))
    (cl-flet ((moved (item list)
                (let* ((from (cl-position item list))
                       (to (max 0 (min (1- (length list)) (+ from delta)))))
                  (if (= from to)
                      list
                    (let ((rest (remq item list)))
                      (append (seq-take rest to) (list item) (seq-drop rest to)))))))
      (if (cdr at)
          (pcase-let* ((`(,project . ,checkout) (monk-dev-edit--checkout-at-point))
                       (`(,name ,remote ,note ,checkouts) (monk-dev-project-parts project))
                       (new (moved checkout checkouts)))
            (monk-dev-edit--apply
             (monk-dev-edit--replace-project
              project (monk-dev-edit--build-project name remote note new)))
            (goto-char (or (monk-dev-edit--position-of (cons name (cl-position checkout new))) (point))))
        (let ((project (monk-dev-edit--project-at-point)))
          (monk-dev-edit--apply (moved project monk-dev-edit--projects))
          (goto-char (or (monk-dev-edit--position-of (cons (car project) nil)) (point))))))))

(defun monk-dev-edit-move-up ()
  "Move the project or checkout at point up one place."
  (interactive)
  (monk-dev-edit--move -1))

(defun monk-dev-edit-move-down ()
  "Move the project or checkout at point down one place."
  (interactive)
  (monk-dev-edit--move 1))

;;;; The file

(defun monk-dev-edit-save ()
  "Write the list to the file and make it the variable's value."
  (interactive)
  (monk-dev-write-projects monk-dev-edit--projects monk-dev-edit--file monk-dev-edit--variable)
  (set monk-dev-edit--variable (copy-tree monk-dev-edit--projects))
  (setq monk-dev-edit--dirty nil)
  (force-mode-line-update)
  (message "monk-dev: wrote %s; %s set" (abbreviate-file-name monk-dev-edit--file) monk-dev-edit--variable))

(defun monk-dev-edit-revert ()
  "Drop the edits: read the file again, or the variable when there is no file."
  (interactive)
  (when (or (not monk-dev-edit--dirty) (y-or-n-p "Drop the unsaved edits? "))
    (setq monk-dev-edit--projects
          (copy-tree (or (monk-dev-read-projects monk-dev-edit--file monk-dev-edit--variable)
                         (and (boundp monk-dev-edit--variable) (symbol-value monk-dev-edit--variable))))
          monk-dev-edit--dirty nil)
    (monk-dev-edit-refresh)))

(defun monk-dev-edit-find-file ()
  "Open the projects file, at the project at point when there is one."
  (interactive)
  (let ((at (monk-dev-edit--at-point)))
    (find-file-other-window monk-dev-edit--file)
    (when at
      (goto-char (point-min))
      (search-forward (format "(%S " (car at)) nil t)
      (beginning-of-line))))

(monk-note-load 'monk-dev-edit)
(provide 'monk-dev-edit)
;;; monk-dev-edit.el ends here
