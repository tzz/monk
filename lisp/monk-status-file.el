;;; monk-status-file.el --- A JSON summary of the last run, for things that are not Emacs  -*- lexical-binding: t; -*-

;;; Commentary:

;; After every full apply, write one small JSON file that says what
;; is pending: package updates (from `monk-updates') and development
;; checkouts that need a hand (from `monk-dev').  A menu bar plugin, a
;; prompt, or a cron job reads the file with jq and never runs Emacs.
;;
;;   ~/.local/share/monk/status.json
;;
;; {"time":"2026-12-09T15:04:05Z","host":"laptop",
;;  "failed":0,"updates_count":4,
;;  "updates":[{"machine":"laptop","label":"brew","names":["git","jq"]},...],
;;  "checkouts":[{"machine":"laptop","path":"~/source/emacs/monk",
;;                "status":"deferred","behind":"a1b2c3d","ahead":2,
;;                "dirty":["lisp/monk.el"]},...]}
;;
;; `checkouts' lists only the ones with something to say: behind the
;; remote (fast-forwarded this run, or deferred because the tree is
;; dirty or has local commits), or failed.  A checkout that was
;; current is not listed.  `status' is the result status Monk gave the
;; resource: repaired, deferred, failed.
;;
;; The file is written atomically (temp file, rename), mode 0600, after
;; `monk-updates-collect' ran, so the groups are this run's.  The same
;; rule as there: only a full apply, not a plan or a partial run, so
;; the file reflects a real converge and the agent's hourly cadence.

;;; Code:

(require 'monk)
(require 'monk-updates)
(require 'monk-event)

(defcustom monk-status-file (expand-file-name "status.json" (monk-home-directory))
  "Where `monk-status-file-write' puts the summary of the last full run.
Nil turns the file off."
  :type '(choice (const :tag "No status file" nil) file)
  :group 'monk)

(defconst monk-status-file-checkout-type "checkout"
  "The result type of `monk-checkout' resources.")

(defconst monk-status-file-checkout-statuses '(repaired deferred failed)
  "Result statuses that put a checkout into the file.
Kept checkouts say nothing.  Skipped ones are the policy's choice.")

(defun monk-status-file--updates (run)
  "Return the pending update groups of RUN as a vector of alists."
  (apply #'vector
         (mapcar (lambda (group)
                   `((machine . ,(oref (monk-update-group-machine group) name))
                     (label . ,(monk-update-group-label group))
                     (names . ,(apply #'vector (monk-update-group-names group)))
                     (managed . ,(apply #'vector (monk-update-group-managed group)))))
                 (monk-run-pending-updates run))))

(defun monk-status-file--checkout (node)
  "Return the alist for NODE, a checkout with something to report, or nil."
  (let* ((result (monk-node-result node))
         (changes (and result (monk-result-changes result))))
    (when (and result
               (equal (monk-result-type result) monk-status-file-checkout-type)
               (memq (monk-result-status result) monk-status-file-checkout-statuses))
      (delq nil
            `((machine . ,(oref (monk-node-machine node) name))
              (path . ,(monk-result-name result))
              (status . ,(symbol-name (monk-result-status result)))
              ,@(and (plist-get changes :behind)
                     (list (cons 'behind (plist-get changes :behind))))
              ,@(and (plist-get changes :ahead)
                     (list (cons 'ahead (plist-get changes :ahead))))
              ,@(and (plist-get changes :dirty)
                     (list (cons 'dirty (apply #'vector (plist-get changes :dirty)))))
              ,@(and (plist-get changes :clone)
                     (list (cons 'clone (car (plist-get changes :clone)))))
              ,@(and (monk-result-comment result)
                     (list (cons 'comment (monk-result-comment result)))))))))

(defun monk-status-file--checkouts (nodes)
  "Return the checkouts of NODES with something to report, as a vector."
  (apply #'vector (delq nil (mapcar #'monk-status-file--checkout nodes))))

(defun monk-status-file-object (run nodes)
  "Return the alist that `monk-status-file-write' serializes for RUN and NODES."
  (let ((failed 0))
    (dolist (node nodes)
      (let ((result (monk-node-result node)))
        (when (and result (monk-result-failed-p result))
          (setq failed (1+ failed)))))
    `((time . ,(monk-event--time))
      (host . ,(system-name))
      (failed . ,failed)
      (updates_count . ,(monk-run-pending-updates-count run))
      (updates_checked . ,(if (monk-run-pending-updates-checked-p run) t :false))
      (updates . ,(monk-status-file--updates run))
      (checkouts . ,(monk-status-file--checkouts nodes)))))

(defun monk-status-file-write (run nodes)
  "Write `monk-status-file' for RUN and NODES, a full apply.
Runs from `monk-run-finish-functions', after `monk-updates-collect'.
A plan or a partial run leaves the file alone."
  (when (and monk-status-file
             (not (monk-run-dry-run run))
             (zerop (monk-run-unselected-count run)))
    (let* ((file (expand-file-name monk-status-file))
           (temp (concat file ".tmp"))
           (text (monk-event--json (monk-status-file-object run nodes))))
      (make-directory (file-name-directory file) t)
      (with-temp-file temp
        (set-buffer-multibyte nil)
        (insert (encode-coding-string text 'utf-8) "\n"))
      (set-file-modes temp #o600)
      (rename-file temp file t)
      file)))

(defun monk-status-file-read (&optional file)
  "Return the parsed contents of FILE, default `monk-status-file', or nil."
  (let ((file (expand-file-name (or file monk-status-file))))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (json-parse-buffer :object-type 'alist :array-type 'list
                           :null-object nil :false-object :false)))))

;; After `monk-updates-collect': the hook runs in order and that one
;; fills the groups this reads.
(add-hook 'monk-run-finish-functions #'monk-status-file-write t)

(monk-note-load 'monk-status-file)
(provide 'monk-status-file)
;;; monk-status-file.el ends here
