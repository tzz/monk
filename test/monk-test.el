;;; monk-test.el --- Tests for Monk  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov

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

;; Run with: make test
;;
;; Tests use a real local machine object pointed at a temporary
;; directory.  Resources that need root or a package manager are
;; tested through their pure helpers and through a fake exec layer.

;;; Code:

(require 'ert)
(require 'monk)
(require 'monk-file)
(require 'monk-system)
(require 'monk-package)
(require 'monk-inventory)
(require 'monk-repo)
(require 'monk-cli)
(require 'monk-updates)

;; The Emacs package check would run a child Emacs against this user's
;; own package directory at the end of every full converge below.
;; Tests never read personal files; the one test of that source binds
;; it on with a fake program.
(setq monk-updates-emacs nil)
;; Every full converge below looks for pending updates afresh: the
;; per-process reuse within `monk-updates-interval' would hand one
;; test's answer to the next.  The one test of the reuse binds it on.
(setq monk-updates-interval 0)

(defconst monk-test-fake-facts
  '((kernel . "Linux") (arch . "x86_64") (nodename . "testbox.local")
    (hostname . "testbox") (os-family . "Debian") (distribution . "Ubuntu")
    (distribution-release . "noble") (distribution-version . "24.04")
    (home . "/home/tester") (user . "tester"))
  "Facts used by tests that do not probe the host.")

(defun monk-test-machine (&optional facts)
  "Return a local machine with FACTS pre-filled so probes do not run."
  (let ((m (monk-local-machine :name "testbox")))
    (oset m facts (or facts monk-test-fake-facts))
    (oset m classes (monk-hard-classes m))
    m))

(defmacro monk-test-with-tmpdir (var &rest body)
  "Bind VAR to a fresh temporary directory, run BODY, delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "monk-test" t))))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,var t))))

(defun monk-test-converge (policy &rest options)
  "Converge POLICY on a test machine with `monk-show-diffs' on."
  (let ((monk-log-level nil))
    (apply #'monk-converge (monk-test-machine) policy options)))

(defun monk-test-result (run name)
  "Return the first result in RUN named NAME."
  (seq-find (lambda (r) (equal (monk-result-name r) name)) (monk-run-results run)))

(defun monk-test-status (run name)
  "Return the status of result NAME in RUN."
  (monk-result-status (monk-test-result run name)))

;;;; Core

(ert-deftest monk-test-result-changed-p ()
  (should (monk-result-changed-p (monk-result-create :status 'repaired)))
  (should (monk-result-changed-p (monk-result-create :status 'would-repair)))
  (should-not (monk-result-changed-p (monk-result-create :status 'kept)))
  (should-not (monk-result-changed-p (monk-result-create :status 'failed))))

(ert-deftest monk-test-remote-prefix ()
  (let ((local (monk-local-machine))
        (remote (monk-machine :name "r" :address "host.example" :user "u" :port 2222))
        (plain (monk-machine :name "p" :address "host.example")))
    (should (equal "" (monk-machine-remote-prefix local)))
    (should (equal "/sudo:root@localhost:" (monk-machine-remote-prefix local t)))
    (should (equal "/ssh:u@host.example#2222:" (monk-machine-remote-prefix remote)))
    (should (equal "/ssh:u@host.example#2222|sudo::" (monk-machine-remote-prefix remote t)))
    (should (equal "/ssh:host.example:" (monk-machine-remote-prefix plain)))
    (should (equal "/ssh:host.example:/etc/hosts" (monk-machine-path plain "/etc/hosts")))
    (should (equal (expand-file-name "~/x") (monk-machine-path local "~/x")))))

(ert-deftest monk-test-remote-prefix-honors-machine-and-resource-method ()
  "A machine's method shapes its prefix; a resource's :method overrides it for
that resource's check and repair only, and keeps it off the parallel batches."
  (let ((rpc (monk-machine :name "r" :address "h.example" :user "u" :method "rpc")))
    (should (equal "/rpc:u@h.example:" (monk-machine-remote-prefix rpc)))
    (should (eq 'rpc (monk-machine-connection rpc)))
    ;; the override is dynamic: only inside a node's run
    (let ((monk--method-override "ssh"))
      (should (equal "/ssh:u@h.example:" (monk-machine-remote-prefix rpc)))
      (should (equal "/ssh:u@h.example:/x" (monk-machine-path rpc "/x"))))
    (should (equal "/rpc:u@h.example:" (monk-machine-remote-prefix rpc)))
    (let ((plain (monk-command-resource :name "a" :program "true"))
          (own (monk-command-resource :name "b" :program "true" :method "ssh")))
      (should (equal "ssh" (oref own method)))
      (should (monk-resource-parallel-p plain))
      (should-not (monk-resource-parallel-p own))))
  ;; the constructor accepts :method like any common key, and the run
  ;; binds it around the node: the fake exec sees ssh for that command
  ;; and rpc for the other
  (let* ((m (monk-machine :name "r" :address "h.example" :method "rpc"))
         (seen nil)
         (monk-log-level nil))
    (oset m facts monk-test-fake-facts)
    (oset m classes (monk-hard-classes m))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (mm program &rest _)
                 (push (cons program (monk-machine-method mm)) seen)
                 ;; `true' is the settle probe: answer it, so the
                 ;; machine keeps rpc; the guards fail, so both repair
                 (monk-exec-create :exit-code (if (equal program "true") 0 1) :output ""))))
      (let ((run (monk-converge m (lambda (_m)
                                    (monk-command "over-rpc" "a" :unless '("test-a"))
                                    (monk-command "over-ssh" "b" :unless '("test-b") :method "ssh"))
                               :dry-run t)))
        (should (= 2 (monk-run-count run monk-status-would-repair)))
        (should (equal "rpc" (cdr (assoc "test-a" seen))))
        (should (equal "ssh" (cdr (assoc "test-b" seen))))
        ;; the probe ran once, over the machine's own method
        (should (equal '(("true" . "rpc")) (seq-filter (lambda (c) (equal (car c) "true")) seen)))))))

(ert-deftest monk-test-settle-method-falls-back-when-own-method-is-down ()
  "A machine on rpc whose server does not answer runs over ssh for this run,
with the reason kept on the machine; one that answers is left alone; a
machine neither reaches stays as it was, and a local machine is never probed."
  (let ((monk-log-level nil)
        (monk-tramp-fallback-method "ssh")
        (monk-tramp-probe-timeout 1))
    (cl-flet ((machine () (monk-machine :name "r" :address "h.example" :method "rpc")))
      ;; rpc dead, ssh alive
      (let ((m (machine)) (probes nil))
        (cl-letf (((symbol-function 'monk-exec)
                   (lambda (mm program &rest _)
                     (push (cons program (oref mm method)) probes)
                     (if (equal (oref mm method) "rpc")
                         (monk-exec-create :exit-code 255 :output "rpc: connect: Connection refused")
                       (monk-exec-create :exit-code 0 :output "")))))
          (should (string-match-p "Connection refused" (monk-machine-settle-method m)))
          (should (equal "ssh" (oref m method)))
          (should (equal "rpc" (car (oref m method-fallback))))
          (should (equal '(("true" . "ssh") ("true" . "rpc")) probes))
          ;; settled once: the second call probes nothing more
          (monk-machine-settle-method m)
          (should (= 2 (length probes)))))
      ;; rpc alive: untouched, one probe
      (let ((m (machine)) (count 0))
        (cl-letf (((symbol-function 'monk-exec)
                   (lambda (&rest _) (cl-incf count) (monk-exec-create :exit-code 0 :output ""))))
          (should-not (monk-machine-settle-method m))
          (should (equal "rpc" (oref m method)))
          (should-not (oref m method-fallback))
          (should (= 1 count))))
      ;; both dead: method stays, no fallback recorded
      (let ((m (machine)))
        (cl-letf (((symbol-function 'monk-exec)
                   (lambda (&rest _) (monk-exec-create :exit-code 255 :output "ssh: No route to host"))))
          (should (monk-machine-settle-method m))
          (should (equal "rpc" (oref m method)))
          (should-not (oref m method-fallback))))
      ;; a TRAMP signal from the probe is a reason, not an error
      (let ((m (machine)))
        (cl-letf (((symbol-function 'monk-exec)
                   (lambda (mm &rest _)
                     (if (equal (oref mm method) "rpc")
                         (signal 'file-error (list "Opening remote file" "Tramp failed to connect"))
                       (monk-exec-create :exit-code 0 :output "")))))
          (should (string-match-p "Tramp failed" (monk-machine-settle-method m)))
          (should (equal "ssh" (oref m method)))))
      ;; fallback off: nothing probed
      (let ((m (machine)) (monk-tramp-fallback-method nil) (count 0))
        (cl-letf (((symbol-function 'monk-exec)
                   (lambda (&rest _) (cl-incf count) (monk-exec-create :exit-code 255 :output ""))))
          (should-not (monk-machine-settle-method m))
          (should (= 0 count))))
      ;; local: never probed
      (let ((count 0))
        (cl-letf (((symbol-function 'monk-exec)
                   (lambda (&rest _) (cl-incf count) (monk-exec-create :exit-code 0 :output ""))))
          (should-not (monk-machine-settle-method (monk-test-machine)))
          (should (= 0 count)))))))

(ert-deftest monk-test-run-report-names-the-method-fallback ()
  (let* ((m (monk-machine :name "r" :address "h.example" :method "ssh"))
         (monk-log-level nil))
    (oset m facts monk-test-fake-facts)
    (oset m classes (monk-hard-classes m))
    (oset m method-fallback (cons "rpc" "rpc: connect: Connection refused"))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 0 :output ""))))
      (let ((run (monk-converge m (lambda (_m) (monk-command "x" "true" :unless '("true"))) :dry-run t)))
        (should (string-match-p "over ssh, not rpc: rpc: connect: Connection refused"
                                (monk-run-report-string run)))))))

(ert-deftest monk-test-hard-classes ()
  (let ((m (monk-machine :name "Box-1" :vars '((mine . t) (observer . nil) (count . 3))
                         :groups '(macs home world))))
    (oset m facts monk-test-fake-facts)
    (let ((classes (monk-hard-classes m)))
      (dolist (c '(linux debian ubuntu noble x86_64 box_1 macs home world mine local))
        (should (memq c classes)))
      (should-not (memq 'observer classes))
      (should-not (memq 'count classes)))))

(ert-deftest monk-test-parse-os-release ()
  (let ((parsed (monk--parse-os-release
                 "NAME=\"Ubuntu\"\nID=ubuntu\nID_LIKE=debian\nVERSION_CODENAME=noble\n")))
    (should (equal "ubuntu" (alist-get 'id parsed)))
    (should (equal "debian" (alist-get 'id_like parsed)))
    (should (equal "noble" (alist-get 'version_codename parsed)))))

(ert-deftest monk-test-facts-on-local-host ()
  "Probes run on the real local host and fill the required keys."
  (let ((m (monk-local-machine))
        (monk-log-level nil))
    (monk-gather-facts m)
    (dolist (key '(kernel arch hostname os-family home user))
      (should (stringp (monk-machine-fact m key))))
    (should (monk-class-p m 'local))))

(ert-deftest monk-test-exec ()
  (let* ((m (monk-local-machine))
         (ok (monk-exec m "sh" "-c" "echo hi; exit 0"))
         (bad (monk-exec m "sh" "-c" "echo no >&2; exit 3"))
         (with-input (monk-exec m "cat" :input "piped")))
    (should (monk-exec-ok-p ok))
    (should (equal "hi\n" (monk-exec-output ok)))
    (should (eql 3 (monk-exec-exit-code bad)))
    (should (equal "piped" (monk-exec-output with-input)))
    (should (equal "hi" (monk-exec-string m "sh" "-c" "echo hi")))
    (should-error (monk-exec-string m "sh" "-c" "exit 1") :type 'monk-exec-error)
    (should-error (monk-exec m "true" :sudo) :type 'monk-exec-error)
    (should-error (monk-exec m "true" :bogus t) :type 'monk-exec-error)
    (should (equal "/" (monk-exec-string m "pwd" :directory "/")))))

(ert-deftest monk-test-exec-yields-and-times-out ()
  "A command runs as a process Monk waits on in steps: the yield hook
and timers run meanwhile, stderr is captured, and a command past its
timeout is killed with exit 124 and a note."
  (let* ((m (monk-local-machine))
         (yields 0)
         (timer-fired nil)
         (monk-exec-yield-functions (list (lambda () (cl-incf yields)))))
    ;; a timer fires during the command: the agent's socket would too
    (run-at-time 0.2 nil (lambda () (setq timer-fired t)))
    (let ((exec (monk-exec m "sh" "-c" "echo out; echo err >&2; sleep 0.6; exit 2")))
      (should (eql 2 (monk-exec-exit-code exec)))
      (should (string-match-p "out" (monk-exec-output exec)))
      (should (string-match-p "err" (monk-exec-output exec)))
      (should (> yields 2))
      (should timer-fired))
    ;; the limit
    (let* ((start (float-time))
           (exec (monk-exec m "sleep" "30" :timeout 1)))
      (should (eql monk-exec-timeout-exit (monk-exec-exit-code exec)))
      (should (string-match-p "stopped after 1s" (monk-exec-output exec)))
      (should (< (- (float-time) start) 5)))
    ;; the default limit is on, so a resource cannot hang a converge
    (should (natnump monk-exec-timeout))
    ;; a nap: one wait returns far later than asked; the deadline moves
    ;; out by the nap and the output says the machine slept
    (let ((monk-exec-sleep-gap-seconds 0.5) (naps 0))
      (cl-letf* ((real-accept (symbol-function 'accept-process-output))
                 ((symbol-function 'accept-process-output)
                  (lambda (&rest args)
                    (when (and (= naps 0) (processp (car args)))
                      (cl-incf naps)
                      ;; pretend the machine was away for 0.8 s
                      (sleep-for 0.8))
                    (apply real-accept args))))
        (let ((exec (monk-exec m "sh" "-c" "sleep 1.2; exit 0" :timeout 1)))
          ;; without the nap credit this would have hit the 1 s limit
          (should (monk-exec-ok-p exec))
          (should (monk-exec-slept-p exec))
          (should-not (monk-exec-timed-out-p exec))))
      ;; a command that fails across a nap runs once more; the second
      ;; attempt's output and exit stand, with a note
      (setq naps 0)
      (monk-test-with-tmpdir dir
        (let ((flag (concat dir "second")))
          (cl-letf* ((real-accept (symbol-function 'accept-process-output))
                     ((symbol-function 'accept-process-output)
                      (lambda (&rest args)
                        (when (and (= naps 0) (processp (car args)))
                          (cl-incf naps)
                          (sleep-for 0.8))
                        (apply real-accept args))))
            ;; first run: no flag yet -> exit 1 (across the nap); second run: flag -> ok
            (let ((exec (monk-exec m "sh" "-c" (format "if [ -e %s ]; then echo second; exit 0; else touch %s; sleep 0.3; exit 1; fi" flag flag))))
              (should (monk-exec-ok-p exec))
              (should (string-match-p "second" (monk-exec-output exec)))
              (should (string-match-p (regexp-quote monk-exec-retried-note) (monk-exec-output exec)))))
          ;; with the retry off, the first attempt is what you get
          (delete-file flag)
          (setq naps 0)
          (cl-letf* ((real-accept (symbol-function 'accept-process-output))
                     ((symbol-function 'accept-process-output)
                      (lambda (&rest args)
                        (when (and (= naps 0) (processp (car args)))
                          (cl-incf naps)
                          (sleep-for 0.8))
                        (apply real-accept args)))
                     (monk-exec-retry-after-sleep nil))
            (let ((exec (monk-exec m "sh" "-c" (format "if [ -e %s ]; then exit 0; else touch %s; sleep 0.3; exit 1; fi" flag flag))))
              (should (eql 1 (monk-exec-exit-code exec)))
              (should (monk-exec-slept-p exec)))))))
    (should (monk-exec-timed-out-p (monk-exec m "sleep" "5" :timeout 1)))
    ;; input still works through the pipe
    (should (equal "piped" (monk-exec-output (monk-exec m "cat" :input "piped"))))
    ;; a child that exits at once, before stdin is closed on it, is not
    ;; a failure: `defaults read' did this on a Mac
    (dotimes (_ 20)
      (let ((exec (monk-exec m "true")))
        (should (monk-exec-ok-p exec))))
    (dotimes (_ 20)
      (should (eql 3 (monk-exec-exit-code (monk-exec m "sh" "-c" "exit 3" :input "ignored")))))))

(ert-deftest monk-test-compile-collects-in-order ()
  (let ((resources (monk-compile (monk-test-machine)
                                 (lambda (_m)
                                   (monk-directory "/tmp/a")
                                   (monk-directory "/tmp/b")))))
    (should (equal '("/tmp/a" "/tmp/b")
                   (mapcar (lambda (r) (oref r name)) resources)))))

(ert-deftest monk-test-compile-rejects-duplicates ()
  (should-error (monk-compile (monk-test-machine)
                              (lambda (_m)
                                (monk-directory "/tmp/a")
                                (monk-symlink "/tmp/a" "/tmp/b")))
                :type 'monk-policy-error))

(ert-deftest monk-test-constructor-outside-policy ()
  (should-error (monk-directory "/tmp/a") :type 'monk-policy-error))

(ert-deftest monk-test-guards-and-classes ()
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-directory (concat dir "yes") :classes '(debian))
                  (monk-directory (concat dir "no-class") :classes '(darwin))
                  (monk-directory (concat dir "no-guard") :only-if (lambda (_m) nil))
                  (monk-directory (concat dir "not-if") :not-if (lambda (_m) t))
                  (monk-directory (concat dir "both") :only-if (lambda (m) (monk-class-p m 'local)))))))
      (should (eq 'repaired (monk-test-status run (concat dir "yes"))))
      (should (eq 'skipped (monk-test-status run (concat dir "no-class"))))
      (should (eq 'skipped (monk-test-status run (concat dir "no-guard"))))
      (should (eq 'skipped (monk-test-status run (concat dir "not-if"))))
      (should (eq 'repaired (monk-test-status run (concat dir "both"))))
      (should (file-directory-p (concat dir "yes")))
      (should-not (file-exists-p (concat dir "no-class"))))))

(ert-deftest monk-test-dry-run-changes-nothing ()
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-directory (concat dir "d"))
                  (monk-file (concat dir "f") :content "x\n"))
                :dry-run t)))
      (should (eq 'would-repair (monk-test-status run (concat dir "d"))))
      (should (eq 'would-repair (monk-test-status run (concat dir "f"))))
      (should-not (file-exists-p (concat dir "d")))
      (should-not (file-exists-p (concat dir "f")))
      (should (monk-run-dry-run run))
      (should (= 1 (monk-run-passes run)))
      (should (string-match-p "\\+x" (monk-result-diff-text (monk-test-result run (concat dir "f"))))))))

(ert-deftest monk-test-convergence-second-run-is-kept ()
  (monk-test-with-tmpdir dir
    (let ((policy (lambda (_m)
                    (monk-directory (concat dir "d") :mode #o700)
                    (monk-symlink (concat dir "l") (concat dir "d"))
                    (monk-file (concat dir "f") :content "hello\n" :mode #o600)
                    (monk-line-in-file (concat dir "g") "world" :create t))))
      (let ((first (monk-test-converge policy)))
        (should (= 4 (monk-run-count first 'repaired)))
        (should (monk-run-ok-p first))
        ;; Pass two re-checks and repairs nothing, so passes = 2.
        (should (= 2 (monk-run-passes first)))
        (should-not (monk-run-oscillating-p first)))
      (let ((second (monk-test-converge policy)))
        (should (= 4 (monk-run-count second 'kept)))
        (should (= 0 (monk-run-count second 'repaired)))
        (should (= 1 (monk-run-passes second)))))))

(ert-deftest monk-test-conflicting-resources-flap ()
  "Two resources that fight over one file flap.
Both repair in pass one and again in pass two.  The run stops there,
names both, and is not converged."
  (monk-test-with-tmpdir dir
    (let* ((f (concat dir "f"))
           (run (monk-test-converge
                 (lambda (_m)
                   (monk-file f :content "hello\n")
                   (monk-line-in-file f "world" :create t))
                 :passes 5)))
      (should (= 2 (monk-run-passes run)))
      (should (monk-run-flapping-p run))
      (should-not (monk-run-converged-p run))
      (should (equal (list (cons "testbox" f) (cons "testbox" (concat f "#world")))
                     (monk-run-flapping run)))
      (should (string-match-p "flapping: testbox:" (monk-run-report-string run)))
      (should-not (string-match-p "did not converge" (monk-run-report-string run))))))

(ert-deftest monk-test-flapping-needs-consecutive-repairs ()
  "A resource that repairs once and holds is not flapping.
A chain where a different resource repairs in each pass is slow, not
flapping, and reaches the cap as oscillating instead."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))))
      (should-not (monk-run-flapping-p run))
      (should (monk-run-converged-p run)))
    ;; Policy order is c, b, a, with each guarded on the next one's
    ;; directory.  Pass 1: only a repairs.  Pass 2: b.  Pass 3: c.  No
    ;; key repeats, so this is slow convergence, not flapping.
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-command "c" "mkdir" :args (list (concat dir "c"))
                                :creates (concat dir "c")
                                :only-if (lambda (_m) (file-directory-p (concat dir "b"))))
                  (monk-command "b" "mkdir" :args (list (concat dir "b"))
                                :creates (concat dir "b")
                                :only-if (lambda (_m) (file-directory-p (concat dir "a"))))
                  (monk-directory (concat dir "a")))
                :passes 3)))
      (should (= 3 (monk-run-passes run)))
      (should-not (monk-run-flapping-p run))
      (should (monk-run-oscillating-p run))
      (should (string-match-p "did not converge" (monk-run-report-string run))))
    ;; With room for a fourth pass the chain settles: pass 4 repairs nothing.
    (dolist (d '("a" "b" "c")) (delete-directory (concat dir d)))
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-command "c" "mkdir" :args (list (concat dir "c"))
                                :creates (concat dir "c")
                                :only-if (lambda (_m) (file-directory-p (concat dir "b"))))
                  (monk-command "b" "mkdir" :args (list (concat dir "b"))
                                :creates (concat dir "b")
                                :only-if (lambda (_m) (file-directory-p (concat dir "a"))))
                  (monk-directory (concat dir "a"))))))
      (should (= 4 (monk-run-passes run)))
      (should (monk-run-converged-p run)))))

(ert-deftest monk-test-flapping-detection-pure ()
  "`monk-run-flapping' reads repaired keys per pass, newest pass first.
A repeat at any distance counts, not only in adjacent passes."
  (let ((run (monk-run-create :repaired-by-pass '((("m" . "x")) (("m" . "x") ("m" . "y")) (("m" . "y"))))))
    ;; Passes in order: y; x y; x.  y repeats in 1-2, x repeats in 2-3.
    (should (equal '(("m" . "y") ("m" . "x")) (monk-run-flapping run))))
  ;; Passes in order: a; b; c; a.  Only a repeats, three passes apart.
  (let ((run (monk-run-create :repaired-by-pass '((("m" . "a")) (("m" . "c")) (("m" . "b")) (("m" . "a"))))))
    (should (equal '(("m" . "a")) (monk-run-flapping run))))
  (should-not (monk-run-flapping (monk-run-create :repaired-by-pass '((("m" . "x")) (("m" . "y"))))))
  (should-not (monk-run-flapping (monk-run-create :repaired-by-pass '((("m" . "x")))))))

(ert-deftest monk-test-flapping-three-cycle ()
  "A -> B -> C -> not A: each undoes the next, so A repairs again in pass 4.
The run stops there and names A, not at the cap."
  (monk-test-with-tmpdir dir
    (let* ((a (concat dir "a")) (b (concat dir "b")) (c (concat dir "c"))
           (run (monk-test-converge
                 (lambda (_m)
                   ;; A: file a exists.  Repair creates it and removes b.
                   (monk-command "A" "sh" :args (list "-c" (format "touch %s; rm -f %s" a b))
                                 :creates a)
                   ;; B: file b exists.  Repair creates it and removes c.
                   (monk-command "B" "sh" :args (list "-c" (format "touch %s; rm -f %s" b c))
                                 :creates b)
                   ;; C: file c exists.  Repair creates it and removes a.
                   (monk-command "C" "sh" :args (list "-c" (format "touch %s; rm -f %s" c a))
                                 :creates c))
                 :passes 10)))
      ;; Pass 1: A B C all repair (a removed by C).  Pass 2: A repairs
      ;; again, which is already a repeat.  Detection fires at pass 2.
      (should (monk-run-flapping-p run))
      (should (member (cons "testbox" "A") (monk-run-flapping run)))
      (should (< (monk-run-passes run) 10)))))

(ert-deftest monk-test-flapping-long-cycle ()
  "One repair per pass: A in pass 1, B in 2, C in 3, A again in 4.
Detection fires at pass 4, three passes after the first repair, and
names only A.  A cap below 4 misses it and reports did-not-converge."
  (let* ((pass 0)
         (needs (lambda (name)
                  ;; Resource NAME needs repair in the pass whose index
                  ;; modulo 3 matches it: A in 1 and 4, B in 2, C in 3.
                  (= (mod (1- pass) 3) (cl-position name '("A" "B" "C") :test #'equal))))
         (policy (lambda (_m)
                   (dolist (name '("A" "B" "C"))
                     (let ((name name))
                       (monk-command name "true" :creates "/nonexistent"
                                     :only-if (lambda (_m) (funcall needs name)))))))
         (monk-progress-functions
          (list (lambda (event data)
                  (when (eq event 'run-start) (setq pass 1))
                  (when (eq event 'pass-end) (setq pass (1+ (plist-get data :pass)))))))
         (run (monk-test-converge policy :passes 10)))
    (should (= 4 (monk-run-passes run)))
    (should (equal (list (cons "testbox" "A")) (monk-run-flapping run)))
    (should-not (monk-run-converged-p run))
    (setq pass 0)
    (let ((short (monk-test-converge policy :passes 3)))
      (should-not (monk-run-flapping-p short))
      (should (monk-run-oscillating-p short))
      (should (string-match-p "did not converge" (monk-run-report-string short))))))

(ert-deftest monk-test-failure-does-not-stop-the-pass ()
  "A failed resource is a result; unrelated resources still run.
This is the Salt execution model.  Only dependents skip."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-line-in-file (concat dir "missing") "x")
                  (monk-directory (concat dir "after"))
                  (monk-directory (concat dir "dependent")
                                  :require (list (concat dir "missing#x")))))))
      (should (eq 'failed (monk-test-status run (concat dir "missing#x"))))
      (should (eq 'repaired (monk-test-status run (concat dir "after"))))
      (should (eq 'skipped (monk-test-status run (concat dir "dependent"))))
      (should (string-match-p "require" (monk-result-comment
                                         (monk-test-result run (concat dir "dependent")))))
      (should-not (monk-run-ok-p run))
      (should-not (file-directory-p (concat dir "dependent"))))))

(ert-deftest monk-test-watch-runs-action-once ()
  "A handler watched by two changed resources runs its action once."
  (monk-test-with-tmpdir dir
    (let* ((marker (concat dir "ran"))
           (policy (lambda (_m)
                     (monk-file (concat dir "a") :content "a")
                     (monk-file (concat dir "b") :content "b")
                     (monk-command "toucher" "sh"
                                   :args (list "-c" (format "echo 1 >> %s" marker))
                                   :watch (list (concat dir "a") (concat dir "b")))))
           (run (monk-test-converge policy :passes 1)))
      (should (= 1 (with-temp-buffer (insert-file-contents marker) (count-lines 1 (point-max)))))
      (should (eq 'repaired (monk-test-status run "toucher")))
      (should (string-match-p "watch .* changed: ran" (monk-result-comment (monk-test-result run "toucher"))))
      ;; Second run: nothing changed, the handler is kept and does not run.
      (let ((run (monk-test-converge policy :passes 1)))
        (should (eq 'kept (monk-test-status run "toucher")))
        (should (= 1 (with-temp-buffer (insert-file-contents marker) (count-lines 1 (point-max)))))))))

(ert-deftest monk-test-watch-orders-handler-after-watched ()
  "The handler is scheduled after the resources it watches, whatever the policy order."
  (monk-test-with-tmpdir dir
    (let* ((order nil)
           (run (monk-test-converge
                 (lambda (_m)
                   (monk-command "handler" "true" :watch (list (concat dir "a")))
                   (monk-file (concat dir "a") :content "a"))
                 :passes 1)))
      (setq order (mapcar #'monk-result-name (monk-run-results run)))
      (should (equal (list (concat dir "a") "handler") order)))))

(ert-deftest monk-test-require-skips-when-unsatisfied ()
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-line-in-file (concat dir "missing") "x")
                  (monk-directory (concat dir "after") :require (list (concat dir "missing#x")))
                  (monk-directory (concat dir "free")))
                :passes 1)))
      (should (eq 'failed (monk-test-status run (concat dir "missing#x"))))
      (should (eq 'skipped (monk-test-status run (concat dir "after"))))
      (should (string-match-p "require" (monk-result-comment (monk-test-result run (concat dir "after")))))
      (should (eq 'repaired (monk-test-status run (concat dir "free")))))))

(ert-deftest monk-test-onchanges-and-onfail ()
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m)
                     (monk-file (concat dir "a") :content "a")
                     (monk-line-in-file (concat dir "missing") "x")
                     (monk-directory (concat dir "on-change") :onchanges (list (concat dir "a")))
                     (monk-directory (concat dir "on-fail") :onfail (list (concat dir "missing#x")))
                     (monk-directory (concat dir "on-no-fail") :onfail (list (concat dir "a")))))
           (run (monk-test-converge policy :passes 1)))
      (should (eq 'repaired (monk-test-status run (concat dir "on-change"))))
      (should (eq 'repaired (monk-test-status run (concat dir "on-fail"))))
      (should (eq 'skipped (monk-test-status run (concat dir "on-no-fail"))))
      (delete-directory (concat dir "on-change"))
      ;; Second run: a is kept, so on-change is skipped.
      (let ((run (monk-test-converge policy :passes 1)))
        (should (eq 'skipped (monk-test-status run (concat dir "on-change"))))))))

(ert-deftest monk-test-requisite-unknown-ref-signals ()
  "A ref that matches nothing is a policy error, raised before any node runs."
  (should-error
   (monk-test-converge (lambda (_m) (monk-directory "/tmp/a" :require '("nope"))))
   :type 'monk-requisite-error)
  (should-error
   (monk-test-converge (lambda (_m)
                         (monk-directory "/tmp/a")
                         (monk-directory "/tmp/b" :require '((:ref "/tmp/a" :min 2)))))
   :type 'monk-requisite-error)
  ;; A self-reference matches nothing.
  (should-error
   (monk-test-converge (lambda (_m) (monk-directory "/tmp/a" :require '("/tmp/a"))))
   :type 'monk-requisite-error))

(ert-deftest monk-test-requisite-cycle-signals ()
  (should-error
   (monk-test-converge
    (lambda (_m)
      (monk-directory "/tmp/x" :require '("/tmp/y"))
      (monk-directory "/tmp/y" :require '("/tmp/x"))))
   :type 'monk-requisite-error))

(ert-deftest monk-test-parse-ref ()
  (let ((plain (monk-parse-ref "a"))
        (scoped (monk-parse-ref '(kamen . "a")))
        (thresholds (monk-parse-ref '(:ref (unix . "a") :min 2 :degree 0.5))))
    (should (null (monk-ref-scope plain)))
    (should (equal "a" (monk-ref-name plain)))
    (should (eq 'kamen (monk-ref-scope scoped)))
    (should (eq 'unix (monk-ref-scope thresholds)))
    (should (= 2 (monk-ref-min thresholds)))
    (should (= 0.5 (monk-ref-degree thresholds)))
    (should-error (monk-parse-ref 42) :type 'monk-requisite-error)))

(ert-deftest monk-test-report-string ()
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d")))))
           (text (monk-run-report-string run)))
      (should (string-match-p "== testbox: 0 kept, 1 repaired" text))
      (should (string-match-p (concat "repaired +directory +" (regexp-quote dir) "d") text)))))

;;;; File resources

(ert-deftest monk-test-directory-mode-and-conflict ()
  (monk-test-with-tmpdir dir
    (let ((d (concat dir "d")))
      (make-directory d)
      (set-file-modes d #o755)
      (let ((run (monk-test-converge (lambda (_m) (monk-directory d :mode #o700)))))
        (should (eq 'repaired (monk-test-status run d)))
        (should (equal "mode 0700" (monk-result-comment (monk-test-result run d))))
        (should (= #o700 (logand (file-modes d) #o7777))))
      (with-temp-file (concat dir "f") (insert "x"))
      (let ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "f"))))))
        (should (eq 'failed (monk-test-status run (concat dir "f"))))))))

(ert-deftest monk-test-symlink-create-retarget-replace ()
  (monk-test-with-tmpdir dir
    (let ((link (concat dir "deep/er/link")))
      (let ((run (monk-test-converge (lambda (_m) (monk-symlink link "/t1")))))
        (should (eq 'repaired (monk-test-status run link)))
        (should (equal '(:create "/t1") (monk-result-changes (monk-test-result run link))))
        (should (equal "/t1" (file-symlink-p link)))
        (should (= #o700 (logand (file-modes (concat dir "deep")) #o7777))))
      (let ((run (monk-test-converge (lambda (_m) (monk-symlink link "/t2")))))
        (should (equal '(:retarget ("/t1" "/t2")) (monk-result-changes (monk-test-result run link))))
        (should (equal "/t2" (file-symlink-p link))))
      (delete-file link)
      (with-temp-file link (insert "plain"))
      (let ((run (monk-test-converge (lambda (_m) (monk-symlink link "/t3" :force nil)))))
        (should (eq 'failed (monk-test-status run link))))
      (let ((run (monk-test-converge (lambda (_m) (monk-symlink link "/t3")))))
        (should (equal '(:replace (file "/t3")) (monk-result-changes (monk-test-result run link))))
        (should (equal "/t3" (file-symlink-p link)))))))

(ert-deftest monk-test-file-content-source-and-diff ()
  (monk-test-with-tmpdir dir
    (let ((src (concat dir "src"))
          (dst (concat dir "dst")))
      (with-temp-file src (insert "one\ntwo\n"))
      (with-temp-file dst (insert "one\n"))
      (let* ((run (monk-test-converge (lambda (_m) (monk-file dst :source src))))
             (result (monk-test-result run dst)))
        (should (eq 'repaired (monk-result-status result)))
        (should (string-match-p "^\\+two$" (monk-result-diff-text result)))
        (should (equal "one\ntwo\n" (with-temp-buffer (insert-file-contents dst) (buffer-string))))))))

(ert-deftest monk-test-file-replaces-symlink-never-writes-through ()
  "A `monk-file' on a path that is a symlink replaces the link with a
regular file; the link's target keeps its content.  Even when the
target already has the content: a write through the link would change
a file the resource does not own (a checkout, 2026-12-11)."
  (monk-test-with-tmpdir dir
    (let ((target (concat dir "target"))
          (link (concat dir "link")))
      (with-temp-file target (insert "same\n"))
      (make-symbolic-link target link)
      (let* ((run (monk-test-converge (lambda (_m) (monk-file link :content "same\n" :mode #o755))))
             (result (monk-test-result run link)))
        (should (eq 'repaired (monk-result-status result)))
        (should (equal target (plist-get (monk-result-changes result) :symlink)))
        (should (string-match-p "replaced symlink" (monk-result-comment result)))
        (should-not (file-symlink-p link))
        (should (equal "same\n" (with-temp-buffer (insert-file-contents link) (buffer-string))))
        (should (= #o755 (logand (file-modes link) #o7777)))
        (should (equal "same\n" (with-temp-buffer (insert-file-contents target) (buffer-string)))))
      ;; a second run keeps it
      (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-file link :content "same\n" :mode #o755))) link)))
      ;; different content behind the link: still the link goes, the target stays
      (delete-file link)
      (make-symbolic-link target link)
      (let ((run (monk-test-converge (lambda (_m) (monk-file link :content "new\n")))))
        (should (eq 'repaired (monk-test-status run link)))
        (should (equal "new\n" (with-temp-buffer (insert-file-contents link) (buffer-string))))
        (should (equal "same\n" (with-temp-buffer (insert-file-contents target) (buffer-string))))))))

(ert-deftest monk-test-file-content-error-signals-when-neither ()
  "A file with neither content nor source is refused when the policy compiles."
  (monk-test-with-tmpdir dir
    (let ((err (should-error (monk-test-converge (lambda (_m) (monk-file (concat dir "x"))))
                             :type 'monk-argument-error)))
      (should (string-match-p "one of :content, :source is required" (cadr err))))))

(ert-deftest monk-test-declared-parameters ()
  "Constructors validate their keywords: unknown, type, choices, required, exclusive."
  (let ((m (monk-test-machine)))
    ;; unknown keyword, Ansible's words
    (let ((err (should-error (monk-compile m (lambda (_m) (monk-directory "~/d" :mdoe #o700)))
                             :type 'monk-argument-error)))
      (should (string-match-p "Unsupported parameter for monk-directory: :mdoe\\.  Supported parameters include: :group, :mode, :owner" (cadr err))))
    ;; type
    (should-error (monk-compile m (lambda (_m) (monk-directory "~/d" :mode "0700"))) :type 'monk-argument-error)
    (should-error (monk-compile m (lambda (_m) (monk-directory 7))) :type 'monk-argument-error)
    ;; choices
    (should-error (monk-compile m (lambda (_m) (monk-line-in-file "~/f" "x" :state 'gone))) :type 'monk-argument-error)
    ;; exclusive
    (should-error (monk-compile m (lambda (_m) (monk-file "~/f" :content "a" :source "/b"))) :type 'monk-argument-error)
    ;; an explicit nil for an optional typed parameter is "not given"
    (should (equal "master" (or (oref (car (monk-compile m (lambda (_m) (monk-git "~/r" "u" :branch nil)))) branch)
                                monk-git-default-branch)))
    ;; defaults fill in; common keys pass; docstring is generated
    (let ((r (car (monk-compile m (lambda (_m) (monk-symlink "~/l" "~/t" :classes '(x)))))))
      (should (eq t (oref r force)))
      (should (equal '(x) (oref r classes))))
    (should (string-match-p ":force BOOLEAN (default t)" (documentation 'monk-symlink)))
    (should (assq 'monk-file monk-resource-specs))))

(ert-deftest monk-test-edit-line ()
  (should (equal "a\nb\n" (monk-edit-line "a\n" "b")))
  (should (equal "a\n" (monk-edit-line "a\n" "a")))
  (should (equal "a\nX\n" (monk-edit-line "a\nb\n" "X" :regexp "^b")))
  (should (equal "a\nc\n" (monk-edit-line "a\nb\nc\n" "b" :state 'absent)))
  (should (equal "a\nb\nc\n" (monk-edit-line "a\nc\n" "b" :insert-after "^a")))
  (should (equal "a\nb\nc\n" (monk-edit-line "a\nc\n" "b" :insert-before "^c")))
  (should (equal "a\nc\nb\n" (monk-edit-line "a\nc\n" "b" :insert-before "^zzz")))
  ;; After a repair the regexp may no longer match the new line.  The
  ;; literal line counts as present, so the file does not grow.
  (should (equal "x\nPermitRootLogin no\n"
                 (monk-edit-line "x\nPermitRootLogin no\n" "PermitRootLogin no"
                                 :regexp "^PermitRootLogin yes")))
  (should (equal "b\n" (monk-edit-line nil "b")))
  (should (equal "a\nb\n" (monk-edit-line "a" "b")))
  (should-error (monk-edit-line "" "b" :state 'bogus) :type 'monk-resource-error))

(ert-deftest monk-test-line-in-file-sudoers-shape ()
  "The two sudoers edits from the Ansible playbook, applied to a fixture."
  (monk-test-with-tmpdir dir
    (let ((sudoers (concat dir "sudoers")))
      (with-temp-file sudoers
        (insert "Defaults env_reset\nroot ALL=(ALL) ALL\n%admin ALL=(ALL) ALL\n"))
      (let ((run (monk-test-converge
                  (lambda (_m)
                    (monk-line-in-file sudoers "tzz ALL=(ALL) NOPASSWD: ALL"
                                       :regexp "^tzz" :insert-after "^%admin")
                    (monk-line-in-file sudoers "Defaults env_keep += \"SSH_AUTH_SOCK\""
                                       :regexp "^Defaults env_keep.*SSH_AUTH_SOCK"
                                       :insert-before "^Defaults")))))
        (should (= 2 (monk-run-count run 'repaired)))
        (should (equal (concat "Defaults env_keep += \"SSH_AUTH_SOCK\"\n"
                               "Defaults env_reset\nroot ALL=(ALL) ALL\n"
                               "%admin ALL=(ALL) ALL\ntzz ALL=(ALL) NOPASSWD: ALL\n")
                       (with-temp-buffer (insert-file-contents sudoers) (buffer-string))))))))

(ert-deftest monk-test-absent ()
  (monk-test-with-tmpdir dir
    (let ((f (concat dir "f")) (d (concat dir "d")) (l (concat dir "l")))
      (with-temp-file f (insert "x"))
      (make-directory d)
      (make-symbolic-link "/nowhere" l)
      (let ((run (monk-test-converge (lambda (_m) (monk-absent f) (monk-absent d) (monk-absent l)))))
        (should (= 3 (monk-run-count run 'repaired)))
        (should (equal '(:remove symlink) (monk-result-changes (monk-test-result run l))))
        (should-not (file-exists-p f))
        (should-not (file-exists-p d))
        (should-not (file-symlink-p l))))))

;;;; System resources (pure parts)

(ert-deftest monk-test-cron-compute ()
  (let ((r (monk-cron-create-for-test "backup" "1 2 * * *" "do-it")))
    (should (equal "#Monk: backup\n1 2 * * * do-it\n" (monk--cron-compute r "")))
    (should (equal "other\n#Monk: backup\n1 2 * * * do-it\n"
                   (monk--cron-compute r "other\n")))
    ;; Replacing an existing managed entry keeps one copy.
    (should (equal "other\n#Monk: backup\n1 2 * * * do-it\n"
                   (monk--cron-compute r "other\n#Monk: backup\n9 9 * * * old\n")))
    ;; A prefix-matching marker of another resource is left alone.
    (should (equal "#Monk: backup2\n9 9 * * * other\n#Monk: backup\n1 2 * * * do-it\n"
                   (monk--cron-compute r "#Monk: backup2\n9 9 * * * other\n")))
    ;; A marker whose job line was removed by hand does not eat the next entry.
    (should (equal "#Monk: other\n3 3 * * * o\n#Monk: backup\n1 2 * * * do-it\n"
                   (monk--cron-compute r "#Monk: backup\n#Monk: other\n3 3 * * * o\n")))
    (oset r state 'absent)
    (should (equal "other\n" (monk--cron-compute r "other\n#Monk: backup\n1 2 * * * do-it\n")))))

(defun monk-cron-create-for-test (name schedule job)
  "Return a `monk-cron' object without registering it."
  (monk-cron-resource :name name :schedule schedule :job job))

(ert-deftest monk-test-command-creates-and-unless ()
  (monk-test-with-tmpdir dir
    (let ((marker (concat dir "m")))
      (let ((run (monk-test-converge
                  (lambda (_m)
                    (monk-command "touch" "touch" :args (list marker) :creates marker)))))
        (should (eq 'repaired (monk-test-status run "touch")))
        (should (file-exists-p marker)))
      (let ((run (monk-test-converge
                  (lambda (_m)
                    (monk-command "touch" "touch" :args (list marker) :creates marker)))))
        (should (eq 'kept (monk-test-status run "touch"))))
      (let ((run (monk-test-converge
                  (lambda (_m)
                    (monk-command "u" "false" :unless '("true"))
                    (monk-command "bare" "true")))))
        (should (eq 'kept (monk-test-status run "u")))
        (should (eq 'kept (monk-test-status run "bare")))))))

(ert-deftest monk-test-exec-batch-overlaps-and-keeps-order ()
  "`monk-exec-batch' runs its commands together: four 0.6 s sleeps finish in
about one, results come back in command order with each one's own exit
and output, a timeout stops only its command, a missing program is exit
127, and the yield hook runs while they wait."
  (let* ((m (monk-local-machine))
         (yields 0)
         (monk-exec-yield-functions (list (lambda () (cl-incf yields))))
         (monk-parallel-jobs 4)
         (start (float-time))
         (results (monk-exec-batch m (list '("sh" "-c" "sleep 0.6; echo one")
                                           '("sh" "-c" "sleep 0.6; echo two; exit 2")
                                           '("sleep" "30" :timeout 1)
                                           '("no-such-program-xyz")
                                           '("sh" "-c" "sleep 0.6; echo five"))))
         (elapsed (- (float-time) start)))
    (should (= 5 (length results)))
    (should (equal '(0 2 124 127 0) (mapcar #'monk-exec-exit-code results)))
    (should (string-match-p "one" (monk-exec-output (nth 0 results))))
    (should (string-match-p "two" (monk-exec-output (nth 1 results))))
    (should (string-match-p "stopped after 1s" (monk-exec-output (nth 2 results))))
    (should (string-match-p "five" (monk-exec-output (nth 4 results))))
    ;; three sleeps of 0.6 and one of 1: serial would be 2.8 s or more
    (should (< elapsed 2.0))
    (should (> yields 2))
    ;; jobs=1 is serial: the same three sleeps take their sum
    (let* ((monk-parallel-jobs 1)
           (t0 (float-time)))
      (monk-exec-batch m (list '("sleep" "0.3") '("sleep" "0.3") '("sleep" "0.3")))
      (should (>= (- (float-time) t0) 0.85)))))

(ert-deftest monk-test-parallel-batches-fold-independent-git-nodes ()
  "Consecutive git nodes on one machine with no requisite among them become one
(parallel ...) entry; a requisite between two splits them; a non-parallel
resource in between ends the run."
  (let* ((m (monk-test-machine))
         (nodes (monk--nodes-for
                 (list m)
                 (lambda (_m)
                   (monk-git "~/a" "x") (monk-git "~/b" "x") (monk-git "~/c" "x" :require '("~/b"))
                   (monk-directory "~/d")
                   (monk-git "~/e" "x") (monk-git "~/f" "x")
                   (monk-git "~/g" "x" :require '("~/d")))))
         (items (monk--parallel-batches (monk--aggregate-groups (monk-schedule nodes))))
         (shape (mapcar (lambda (item)
                          (cond ((and (consp item) (eq (car item) 'parallel))
                                 (cons 'parallel (mapcar (lambda (n) (oref (monk-node-resource n) name)) (cdr item))))
                                ((listp item) (cons 'group (mapcar (lambda (n) (oref (monk-node-resource n) name)) item)))
                                (t (oref (monk-node-resource item) name))))
                        items)))
    ;; ~/c requires ~/b, so it cannot sit in the same batch as ~/b; it
    ;; and ~/a could, but policy order is kept: a+b, then c alone
    (should (equal '((parallel "~/a" "~/b") "~/c" "~/d" (parallel "~/e" "~/f" "~/g")) shape))))

(ert-deftest monk-test-parallel-git-checkouts-converge-together ()
  "Three independent checkouts behind their origins fast-forward in one batch:
results in policy order, each with its own commit; a fourth whose remote
is gone fails alone; a resource that requires one of them waits for the
real result; node events fire once per node; a dry run plans all four."
  (skip-unless (executable-find "git"))
  (require 'monk-system)
  (monk-test-with-tmpdir dir
    (let* ((process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                           "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                         process-environment))
           (names '("one" "two" "three" "gone"))
           (origins (mapcar (lambda (n) (concat dir "origin-" n)) names))
           (clones (mapcar (lambda (n) (concat dir "clone-" n)) names))
           (events nil)
           (monk-progress-functions (list (lambda (event data)
                                            (when (memq event '(node-start node-end))
                                              (push (cons event (oref (monk-node-resource (plist-get data :node)) name)) events)))))
           (monk-log-level nil)
           (policy (lambda (_m)
                     (cl-loop for c in clones for o in origins
                              do (monk-git c o :branch "main"))
                     (monk-directory (concat dir "after") :require (list (nth 0 clones))))))
      ;; seed: each origin has one commit and a clone of it
      (cl-loop for o in origins for c in clones
               do (make-directory o)
               (let ((default-directory o))
                 (call-process "git" nil nil nil "init" "-q" "-b" "main")
                 (with-temp-file "f" (insert "1"))
                 (call-process "git" nil nil nil "add" "f")
                 (call-process "git" nil nil nil "commit" "-q" "-m" "one"))
               (call-process "git" nil nil nil "clone" "-q" o c))
      ;; all kept, in one batch
      (let ((run (monk-test-converge policy)))
        (should (cl-every (lambda (c) (eq 'kept (monk-test-status run c))) clones)))
      ;; move three origins; break the fourth's remote
      (dolist (o (seq-take origins 3))
        (let ((default-directory o))
          (with-temp-file "f" (insert (file-name-nondirectory o)))
          (call-process "git" nil nil nil "commit" "-q" "-am" "two")))
      (delete-directory (nth 3 origins) t)
      (setq events nil)
      (let* ((plan (let ((monk-log-level nil)) (monk-plan (monk-test-machine) policy)))
             (_ (setq events nil))
             (run (monk-test-converge policy))
             (order (mapcar #'monk-result-name (monk-run-results run))))
        ;; dry run: three would fast-forward, the broken one fails on its own
        (should (cl-every (lambda (c) (eq 'would-repair (monk-test-status plan c))) (seq-take clones 3)))
        (should (eq 'failed (monk-test-status plan (nth 3 clones))))
        ;; real run: policy order kept across the batch
        (should (equal (append clones (list (concat dir "after"))) order))
        (dolist (c (seq-take clones 3))
          (should (eq 'repaired (monk-test-status run c)))
          ;; the short id and the commit's title
          (should (string-match-p "fast-forwarded to [0-9a-f]\\{8\\} (two)" (monk-result-comment (monk-test-result run c))))
          (should (equal (file-name-nondirectory (nth (cl-position c clones :test #'equal) origins))
                         (with-temp-buffer (insert-file-contents (concat c "/f")) (buffer-string)))))
        (should (eq 'failed (monk-test-status run (nth 3 clones))))
        ;; the dependent (made by the first converge, so kept now) ran
        ;; after every batch node had ended: its :require saw real results
        (should (eq 'kept (monk-test-status run (concat dir "after"))))
        (let* ((ordered (reverse events))
               (after-start (cl-position (cons 'node-start (concat dir "after")) ordered :test #'equal)))
          (dolist (c clones)
            (should (< (cl-position (cons 'node-end c) ordered :test #'equal) after-start))))
        ;; a converge is two passes (repair, confirm): two starts and two
        ;; ends per node, never a third from the batch's second phase
        (should (= 2 (monk-run-passes run)))
        (dolist (c clones)
          (should (= 2 (cl-count (cons 'node-start c) events :test #'equal)))
          (should (= 2 (cl-count (cons 'node-end c) events :test #'equal))))
        ;; evidence of the batch: durations exist and the run converged
        (should (monk-run-converged-p run))
        (should-not (monk-run-flapping run))))))

(ert-deftest monk-test-waves-follow-requisites-paths-and-guards ()
  "A pass is split into waves: items whose dependencies ran earlier.
Requisites order waves; so does an implicit dependency: two resources
on one path (a file and a line in it), a guarded resource (its guard
reads the machine), a :fatal resource.  Unrelated resources on one
machine share a wave; different machines always can."
  (monk-test-with-tmpdir dir
    (let* ((ms (monk-test-machines "a" "b"))
           (nodes (monk-schedule
                   (monk--nodes-for
                    ms
                    (lambda (_m)
                      (monk-directory (concat dir "one"))
                      (monk-directory (concat dir "two"))
                      (monk-file (concat dir "f") :content "x\n")
                      (monk-line-in-file (concat dir "f") "y" :create t)
                      (monk-directory (concat dir "three") :require (list (concat dir "one")))
                      (monk-directory (concat dir "four") :only-if (lambda (_m) t))
                      (monk-directory (concat dir "five"))))))
           (items (monk--pass-items nodes))
           (waves (monk--waves items nodes)))
      (cl-flet ((names (wave) (mapcar (lambda (item)
                                        (let ((n (car (monk--item-nodes item))))
                                          (format "%s:%s" (oref (monk-node-machine n) name)
                                                  (file-name-nondirectory (oref (monk-node-resource n) name)))))
                                      wave)))
        (let ((shape (mapcar #'names waves)))
          ;; wave 1: one, two, f on both machines (no dependency among them)
          (should (equal '("a:one" "a:two" "a:f" "b:one" "b:two" "b:f") (nth 0 shape)))
          ;; wave 2: the line in f (same path as f) and three (requires one)
          (should (equal '("a:f#y" "a:three" "b:f#y" "b:three") (nth 1 shape)))
          ;; wave 3: four is guarded, so it waits for everything before it
          (should (equal '("a:four" "b:four") (nth 2 shape)))
          ;; wave 4: five comes after the guarded four
          (should (equal '("a:five" "b:five") (nth 3 shape)))
          (should (= 4 (length shape))))))))

(ert-deftest monk-test-parallel-limits-and-lanes ()
  "`monk-parallel-limit' is the lowest of the global, class, and machine
limits, 1 for a class that does not run in parallel or a sudo resource;
`monk--wave-lanes' puts resources past their class limit in later lanes."
  (let* ((m (monk-local-machine :name "box"))
         (capped (monk-local-machine :name "pi")))
    (oset capped vars '((parallel . 1)))
    (let ((monk-parallel-jobs 4)
          (monk-parallel-class-limits '(("brew" . 1) ("directory" . 2))))
      (should (= 2 (monk-parallel-limit (monk-directory-resource :name "~/d") m)))
      (should (= 4 (monk-parallel-limit (monk-symlink-resource :name "~/l" :target "x") m)))
      (should (= 1 (monk-parallel-limit (monk-directory-resource :name "~/d") capped)))
      (should (= 1 (monk-parallel-limit (monk-directory-resource :name "~/d" :sudo t) m)))
      (should (= 1 (monk-parallel-limit (monk-brew-resource :name "b" :packages '("x")) m)))
      (let ((monk-parallel-jobs 1))
        (should (= 1 (monk-parallel-limit (monk-symlink-resource :name "~/l" :target "x") m)))))
    ;; lanes: three directories at class limit 2 -> lanes of 2 and 1; a
    ;; symlink (limit 4) rides in the first lane; a sudo one is alone, last
    (let* ((monk-parallel-jobs 4)
           (monk-parallel-class-limits '(("directory" . 2)))
           (nodes (mapcar (lambda (r) (monk-node-create :machine m :resource r :index 0))
                          (list (monk-directory-resource :name "~/a") (monk-directory-resource :name "~/b")
                                (monk-directory-resource :name "~/c") (monk-symlink-resource :name "~/l" :target "x")
                                (monk-directory-resource :name "/etc/x" :sudo t))))
           (lanes (monk--wave-lanes nodes)))
      (should (equal '(("~/a" "~/b" "~/l") ("~/c") ("/etc/x"))
                     (mapcar (lambda (lane) (mapcar (lambda (n) (oref (monk-node-resource n) name)) lane)) lanes))))
    ;; a machine with (parallel . 1): one item per lane whatever the class
    (let* ((monk-parallel-jobs 4)
           (monk-parallel-class-limits nil)
           (nodes (mapcar (lambda (r) (monk-node-create :machine capped :resource r :index 0))
                          (list (monk-directory-resource :name "~/a") (monk-symlink-resource :name "~/l" :target "x")
                                (monk-directory-resource :name "~/b"))))
           (lanes (monk--wave-lanes nodes)))
      (should (equal '(("~/a") ("~/l") ("~/b"))
                     (mapcar (lambda (lane) (mapcar (lambda (n) (oref (monk-node-resource n) name)) lane)) lanes))))))

(ert-deftest monk-test-pool-runs-jobs-in-threads ()
  "With threads, `monk-pool-run' overlaps jobs that wait on processes, keeps
their order, hands errors back as values, and honors the limit."
  (skip-unless (and (featurep 'threads) (fboundp 'make-thread)))
  (let* ((monk-parallel-threads t)
         (m (monk-local-machine))
         (job (lambda (tag) (lambda () (monk-exec m "sh" "-c" (format "sleep 0.5; echo %s" tag)) tag)))
         (t0 (float-time))
         (values (monk-pool-run (mapcar job '("a" "b" "c" "d")) 4))
         (elapsed (- (float-time) t0)))
    (should (equal '("a" "b" "c" "d") values))
    (should (< elapsed 1.5))
    ;; limit 2: two rounds of 0.5
    (let ((t0 (float-time)))
      (monk-pool-run (mapcar job '("a" "b" "c" "d")) 2)
      (should (>= (- (float-time) t0) 0.9)))
    ;; an error is the job's value, the others still finish
    (let ((values (monk-pool-run (list (funcall job "x") (lambda () (error "boom")) (funcall job "z")) 3)))
      (should (equal "x" (nth 0 values)))
      (should (eq 'monk-job-error (car (nth 1 values))))
      (should (equal "z" (nth 2 values))))
    ;; a let-bound monk- variable is visible in the job
    (let ((monk-exec-timeout 4242))
      (should (equal '(4242 4242) (monk-pool-run (list (lambda () monk-exec-timeout) (lambda () monk-exec-timeout)) 2))))))

(ert-deftest monk-test-parallel-converge-matches-serial ()
  "A policy of independent slow commands converges to the same results with
threads and without, and the threaded run is faster.  Events arrive once
per node, in policy order, on the main thread."
  (skip-unless (and (featurep 'threads) (fboundp 'make-thread)))
  (monk-test-with-tmpdir dir
    (let* ((names '("p" "q" "r" "s"))
           (policy (lambda (_m)
                     (dolist (n names)
                       (monk-command n "sh" :args (list "-c" (format "sleep 0.4; touch %s%s" dir n))
                                     :creates (concat dir n)))
                     (monk-directory (concat dir "after") :require names)))
           (events nil)
           (monk-progress-functions
            (list (lambda (event data)
                    (when (memq event '(node-start node-end))
                      (push (cons event (monk-result-name-or-node data)) events)))))
           (monk-parallel-class-limits nil)
           (monk-log-level nil))
      (cl-flet ((run-with (threads)
                  (dolist (n (cons "after" names)) (ignore-errors (delete-file (concat dir n))) (ignore-errors (delete-directory (concat dir n))))
                  (setq events nil)
                  (let* ((monk-parallel-threads threads)
                         (t0 (float-time))
                         (run (monk-converge (monk-test-machine) policy))
                         (secs (- (float-time) t0)))
                    (list (mapcar (lambda (r) (cons (monk-result-name r) (monk-result-status r))) (monk-run-results run))
                          secs
                          (reverse events)
                          (monk-run-passes run)))))
        (let ((serial (run-with nil))
              (parallel (run-with t)))
          (should (equal (nth 0 serial) (nth 0 parallel)))
          (should (equal '(("p" . repaired) ("q" . repaired) ("r" . repaired) ("s" . repaired)) (seq-take (nth 0 parallel) 4)))
          (should (= (nth 3 serial) (nth 3 parallel)))
          ;; four 0.4 s commands: serial >= 1.6 s per pass, parallel well under
          (should (> (nth 1 serial) 1.5))
          (should (< (nth 1 parallel) (* 0.6 (nth 1 serial))))
          ;; events: same multiset, policy order within each pass
          (should (equal (nth 2 serial) (nth 2 parallel))))))))

(defun monk-result-name-or-node (data)
  "Return the resource name from a node event's DATA plist."
  (oref (monk-node-resource (plist-get data :node)) name))

(ert-deftest monk-test-git-remote-head-ignores-banners ()
  "Only a `SHA<TAB>refs/heads/BRANCH' line is a remote head.  An ssh warning
in the same stream (OpenSSH's post-quantum notice, 2026-11-25) made the
first word the commit: `Args out of range: \"**\"' on one checkout and
`fast-forwarded to @@@@@@@@' on another."
  (let ((sha (make-string 40 ?a)))
    (should (equal sha (monk--git-remote-head (format "%s\trefs/heads/main\n" sha) "main")))
    (should (equal sha (monk--git-remote-head
                        (format "** WARNING: connection is not using a post-quantum key exchange algorithm.\n** This session may be vulnerable.\n%s\trefs/heads/main\n" sha)
                        "main")))
    ;; another branch, a short id, a banner alone, nothing: nil
    (should-not (monk--git-remote-head (format "%s\trefs/heads/master\n" sha) "main"))
    (should-not (monk--git-remote-head "abc1234\trefs/heads/main\n" "main"))
    (should-not (monk--git-remote-head "** WARNING: something\n" "main"))
    (should-not (monk--git-remote-head "" "main"))
    ;; a branch name with regexp characters
    (should (equal sha (monk--git-remote-head (format "%s\trefs/heads/release/1.2\n" sha) "release/1.2")))))

(ert-deftest monk-test-git-fetch-prunes-stale-tracking-refs ()
  "A fetch refused because a remote branch became a namespace (`cannot lock
ref') prunes origin and fetches again; other fetch failures propagate."
  (require 'monk-system)
  (let* ((m (monk-test-machine))
         (r (monk-git-resource :name "~/co" :repo "x"))
         (calls nil) (fail-first t))
    (cl-letf (((symbol-function 'monk--git)
               (lambda (_r _m &rest args)
                 (push args calls)
                 (when (and fail-first (equal (car args) "fetch"))
                   (setq fail-first nil)
                   (signal 'monk-exec-error
                           (list "co" '("git" "fetch") 1
                                 "error: cannot lock ref 'refs/remotes/origin/scratch/igc/x': 'refs/remotes/origin/scratch/igc' exists\nerror: some local refs could not be updated; try running\n 'git remote prune origin'")))
                 "")))
      (monk--git-fetch r m)
      (should (equal '(("fetch" "--quiet" "origin") ("remote" "prune" "origin") ("fetch" "--quiet" "origin"))
                     (reverse calls)))
      ;; a different failure is not pruned away
      (setq calls nil)
      (cl-letf (((symbol-function 'monk--git)
                 (lambda (_r _m &rest args)
                   (push args calls)
                   (signal 'monk-exec-error (list "co" '("git" "fetch") 128 "fatal: could not read from remote repository")))))
        (should-error (monk--git-fetch r m) :type 'monk-exec-error)
        (should (equal '(("fetch" "--quiet" "origin")) calls))))))

(ert-deftest monk-test-git-clone-and-update ()
  (skip-unless (executable-find "git"))
  (monk-test-with-tmpdir dir
    (let ((origin (concat dir "origin"))
          (clone (concat dir "clone"))
          (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                         "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                       process-environment)))
      (make-directory origin)
      (let ((default-directory origin))
        (call-process "git" nil nil nil "init" "-q" "-b" "main")
        (with-temp-file "f" (insert "1"))
        (call-process "git" nil nil nil "add" "f")
        (call-process "git" nil nil nil "commit" "-q" "-m" "one"))
      (let ((run (monk-test-converge (lambda (_m) (monk-git clone origin :branch "main")))))
        (should (eq 'repaired (monk-test-status run clone)))
        (should (equal "cloned" (monk-result-comment (monk-test-result run clone)))))
      (let ((run (monk-test-converge (lambda (_m) (monk-git clone origin :branch "main")))))
        (should (eq 'kept (monk-test-status run clone))))
      (let ((default-directory origin))
        (with-temp-file "f" (insert "2"))
        (call-process "git" nil nil nil "commit" "-q" "-am" "two"))
      (let ((run (monk-test-converge (lambda (_m) (monk-git clone origin :branch "main")))))
        (should (eq 'repaired (monk-test-status run clone)))
        (should (string-match-p "\\`[0-9a-f]\\{40\\}\\'"
                                (plist-get (monk-result-changes (monk-test-result run clone)) :behind))))
      (let ((run (monk-test-converge (lambda (_m) (monk-git clone origin :branch "main" :update nil)))))
        (should (eq 'kept (monk-test-status run clone))))
      ;; the policy moves to a branch the remote gained after the clone
      ;; (a master to main rename): the fetch comes before the switch,
      ;; so the branch exists locally when checkout asks for it
      (let ((default-directory origin))
        (call-process "git" nil nil nil "branch" "-m" "main" "main2")
        (with-temp-file "f" (insert "3"))
        (call-process "git" nil nil nil "commit" "-q" "-am" "three"))
      (let* ((run (monk-test-converge (lambda (_m) (monk-git clone origin :branch "main2"))))
             (result (monk-test-result run clone)))
        (should (eq 'repaired (monk-result-status result)))
        (should (equal '("main" "main2") (plist-get (monk-result-changes result) :checkout)))
        (should (string-match-p "\\`checked out main2, fast-forwarded to " (monk-result-comment result)))
        (should (equal "main2" (monk-test-git clone "rev-parse" "--abbrev-ref" "HEAD")))
        (should (equal "3" (with-temp-buffer (insert-file-contents (concat clone "/f")) (buffer-string)))))
      (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-git clone origin :branch "main2"))) clone))))))

(ert-deftest monk-test-git-follows-remote-default-branch ()
  "Without :branch a checkout follows the remote's default branch: the
clone takes it, a rename on the remote moves the checkout and its
recorded origin/HEAD, a check without network agrees with the record,
and a later commit fast-forwards with no switch.  The master to main
rename of a repository every machine clones is the case."
  (skip-unless (executable-find "git"))
  (let ((sha (make-string 40 ?a)))
    (should (equal (cons "main" sha)
                   (monk--git-remote-default (format "Welcome banner\nref: refs/heads/main\tHEAD\n%s\tHEAD\n" sha))))
    (should-not (monk--git-remote-default (format "%s\tHEAD\n" sha)))
    (should (equal "checkout trunk → main" (monk-describe-changes '(:checkout ("trunk" "main") :branch "main")))))
  (monk-test-with-tmpdir dir
    (let ((origin (concat dir "origin"))
          (clone (concat dir "clone")))
      (make-directory origin)
      (monk-test-git origin "init" "-q" "-b" "trunk")
      (with-temp-file (concat origin "/f") (insert "1"))
      (monk-test-git origin "add" "f")
      (monk-test-git origin "commit" "-q" "-m" "one")
      ;; the policy names no branch: the clone lands on the remote's
      (let* ((run (monk-test-converge (lambda (_m) (monk-git clone origin))))
             (result (monk-test-result run clone)))
        (should (eq 'repaired (monk-result-status result)))
        (should (equal (list origin monk-git-default-branch-label) (plist-get (monk-result-changes result) :clone)))
        (should (equal "trunk" (monk-test-git clone "rev-parse" "--abbrev-ref" "HEAD"))))
      (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-git clone origin))) clone)))
      ;; the remote renames its default branch: the checkout follows,
      ;; and the recorded origin/HEAD with it
      (monk-test-git origin "branch" "-m" "trunk" "main")
      (let* ((run (monk-test-converge (lambda (_m) (monk-git clone origin))))
             (result (monk-test-result run clone))
             (changes (monk-result-changes result)))
        (should (eq 'repaired (monk-result-status result)))
        (should (equal '("trunk" "main") (plist-get changes :checkout)))
        (should (equal "main" (plist-get changes :branch)))
        (should-not (plist-get changes :behind))
        (should (equal "checked out main" (monk-result-comment result)))
        (should (equal "main" (monk-test-git clone "rev-parse" "--abbrev-ref" "HEAD")))
        (should (equal "refs/remotes/origin/main" (monk-test-git clone "symbolic-ref" "refs/remotes/origin/HEAD"))))
      ;; no network (:update nil): the recorded origin/HEAD is the answer
      (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-git clone origin :update nil))) clone)))
      ;; a commit on the renamed branch: a fast-forward, no switch
      (with-temp-file (concat origin "/f") (insert "2"))
      (monk-test-git origin "commit" "-q" "-am" "two")
      (let* ((run (monk-test-converge (lambda (_m) (monk-git clone origin))))
             (result (monk-test-result run clone)))
        (should (eq 'repaired (monk-result-status result)))
        (should-not (plist-get (monk-result-changes result) :checkout))
        (should (string-prefix-p "fast-forwarded to " (monk-result-comment result)))
        (should (equal "2" (with-temp-buffer (insert-file-contents (concat clone "/f")) (buffer-string)))))
      (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-git clone origin))) clone))))))

(ert-deftest monk-test-git-submodules-follow-the-pointer ()
  "With :submodules t a clone brings its submodules, a fast-forward that
moves a pointer moves the submodule with it, and a submodule that was
deinitialized by hand comes back; without the keyword nothing of that
happens.  A site data directory as a submodule of the dotfiles
repository is the case."
  (skip-unless (executable-find "git"))
  (monk-test-with-tmpdir dir
    (let ((sub (concat dir "sub"))
          (parent (concat dir "parent"))
          (clone (concat dir "clone"))
          (plain (concat dir "plain"))
          ;; recent git refuses file:// submodules unless told
          (process-environment (append '("GIT_CONFIG_COUNT=1" "GIT_CONFIG_KEY_0=protocol.file.allow"
                                         "GIT_CONFIG_VALUE_0=always")
                                       monk-test-git-identity process-environment)))
      (cl-flet ((commit-in (repo file text message)
                  (with-temp-file (expand-file-name file repo) (insert text))
                  (monk-test-git repo "add" file)
                  (monk-test-git repo "commit" "-q" "-m" message))
                (sub-head (checkout)
                  (string-trim (monk-test-git (expand-file-name "data" checkout) "rev-parse" "HEAD"))))
        (make-directory sub) (make-directory parent)
        (monk-test-git sub "init" "-q" "-b" "main")
        (commit-in sub "s" "1" "sub one")
        (monk-test-git parent "init" "-q" "-b" "main")
        (commit-in parent "p" "1" "parent one")
        (monk-test-git parent "submodule" "add" "-q" sub "data")
        (monk-test-git parent "commit" "-q" "-m" "add data")
        (let ((first (string-trim (monk-test-git sub "rev-parse" "HEAD"))))
          ;; a clone with the keyword has the submodule at the pointer
          (let* ((run (monk-test-converge (lambda (_m) (monk-git clone parent :branch "main" :submodules t))))
                 (comment (monk-result-comment (monk-test-result run clone))))
            (should (eq 'repaired (monk-test-status run clone)))
            (should (string-match-p "\\`cloned, submodules data at [0-9a-f]\\{8\\}\\'" comment))
            (should (equal first (sub-head clone))))
          (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-git clone parent :branch "main" :submodules t))) clone)))
          ;; a clone without it has an empty submodule directory and stays kept
          (monk-test-converge (lambda (_m) (monk-git plain parent :branch "main")))
          (should-not (file-exists-p (expand-file-name "data/s" plain)))
          (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-git plain parent :branch "main"))) plain)))
          ;; the pointer moves: the fast-forward carries the submodule along
          (commit-in sub "s" "2" "sub two")
          (let ((second (string-trim (monk-test-git sub "rev-parse" "HEAD"))))
            (monk-test-git (expand-file-name "data" parent) "pull" "-q" "--ff-only")
            (monk-test-git parent "commit" "-q" "-am" "move data")
            (let* ((run (monk-test-converge (lambda (_m) (monk-git clone parent :branch "main" :submodules t))))
                   (result (monk-test-result run clone)))
              (should (eq 'repaired (monk-result-status result)))
              (should (plist-get (monk-result-changes result) :behind))
              (should (string-match-p "fast-forwarded to .*, submodules data at [0-9a-f]\\{8\\}" (monk-result-comment result)))
              (should (equal second (sub-head clone))))
            ;; deinitialized by hand: the check names it, the repair brings it back
            (monk-test-git clone "submodule" "deinit" "-q" "-f" "data")
            (let* ((run (monk-test-converge (lambda (_m) (monk-git clone parent :branch "main" :submodules t))))
                   (result (monk-test-result run clone)))
              (should (eq 'repaired (monk-result-status result)))
              (should (equal '("data") (plist-get (monk-result-changes result) :submodules)))
              (should-not (plist-get (monk-result-changes result) :behind))
              (should (equal "submodules data at " (substring (monk-result-comment result) 0 19)))
              (should (equal second (sub-head clone))))
            (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-git clone parent :branch "main" :submodules t))) clone)))))))))

(ert-deftest monk-test-git-push-keeps-a-host-checkout ()
  "A checkout on a host that cannot pull is kept at the local tip by
pushing: first contact makes the repository with updateInstead, a
local commit is pushed and the host's tree follows, a dirty tree or a
history the host made alone is a skip with the reason, a branch switch
on the host pushes the branch first.  The host is this machine behind
a fake ssh that runs the command here."
  (skip-unless (executable-find "git"))
  (require 'monk-sync)
  (monk-test-with-tmpdir dir
    (let* ((fakessh (concat dir "fakessh"))
           (local (concat dir "local"))
           (remote (concat dir "remote/co"))
           (name "co to box")
           ;; "box" is not a host anywhere: no offline probe for it
           (monk-network-probe nil)
           (process-environment (append monk-test-git-identity process-environment)))
      ;; the fake ssh drops the options and the host and runs the command here
      (with-temp-file fakessh
        (insert "#!/bin/sh\n"
                "while [ $# -gt 0 ]; do case $1 in -o|-p|-l|-i) shift 2;; -*) shift;; *) break;; esac; done\n"
                "shift\nexec sh -c \"$*\"\n"))
      (set-file-modes fakessh #o755)
      (make-directory local)
      (monk-test-git local "init" "-q" "-b" "main")
      (cl-flet ((commit (repo text message)
                  (with-temp-file (concat repo "/f") (insert text))
                  (monk-test-git repo "add" "f")
                  (monk-test-git repo "commit" "-q" "-m" message))
                (remote-f () (with-temp-buffer (insert-file-contents (concat remote "/f")) (buffer-string)))
                (converge (&rest keys)
                  (let ((run (monk-test-converge
                              (lambda (_m) (apply #'monk-git-push name local (concat "box:" remote)
                                                  :transport (list fakessh) keys)))))
                    (monk-test-result run name))))
        (commit local "1" "one")
        ;; first contact
        (let ((result (converge)))
          (should (eq 'repaired (monk-result-status result)))
          (should (equal (list "box" remote) (plist-get (monk-result-changes result) :create)))
          (should (string-match-p "\\`created box:.*, pushed [0-9a-f]\\{8\\} (one)\\'" (monk-result-comment result)))
          (should (equal "1" (remote-f)))
          (should (equal "main" (monk-test-git remote "rev-parse" "--abbrev-ref" "HEAD")))
          (should (equal "updateInstead" (monk-test-git remote "config" "receive.denyCurrentBranch"))))
        (should (eq 'kept (monk-result-status (converge))))
        ;; a local commit moves the host's tree
        (commit local "2" "two")
        (let ((result (converge)))
          (should (eq 'repaired (monk-result-status result)))
          (should (equal 2 (length (plist-get (monk-result-changes result) :push))))
          (should (string-match-p "\\`pushed [0-9a-f]\\{8\\} (two)\\'" (monk-result-comment result)))
          (should (equal "2" (remote-f))))
        ;; the host edited a file: nothing is pushed over it
        (with-temp-file (concat remote "/f") (insert "edited on the box"))
        (commit local "3" "three")
        (let ((result (converge)))
          (should (eq 'skipped (monk-result-status result)))
          (should (equal '("M f") (plist-get (monk-result-changes result) :dirty)))
          (should (string-match-p "\\`1 uncommitted on box (M f); not pushed\\'" (monk-result-comment result)))
          (should (equal "edited on the box" (remote-f))))
        ;; the host committed on its own: a history not from here, skipped
        (monk-test-git remote "commit" "-q" "-am" "box edit")
        (let ((result (converge)))
          (should (eq 'skipped (monk-result-status result)))
          (should (plist-get (monk-result-changes result) :diverged))
          (should (string-match-p "not in this history; not pushed\\'" (monk-result-comment result))))
        ;; the host back on the pushed history: the pending commit lands
        (monk-test-git remote "reset" "-q" "--hard" "HEAD~1")
        (let ((result (converge)))
          (should (eq 'repaired (monk-result-status result)))
          (should (equal "3" (remote-f))))
        ;; a repository the host cloned itself, with no updateInstead: the
        ;; first push sets it and lands
        (let ((own (concat dir "remote/own")))
          (monk-test-git (concat dir "remote") "clone" "-q" local "own")
          (commit local "4" "four")
          (let* ((run (monk-test-converge
                       (lambda (_m) (monk-git-push "own" local (concat "box:" own) :transport (list fakessh)))))
                 (result (monk-test-result run "own")))
            (should (eq 'repaired (monk-result-status result)))
            (should (equal "updateInstead" (monk-test-git own "config" "receive.denyCurrentBranch")))
            (should (equal "4" (with-temp-buffer (insert-file-contents (concat own "/f")) (buffer-string))))))
        ;; the host must sit on another branch name: pushed there, checked out
        (let ((result (converge :remote-branch "deploy")))
          (should (eq 'repaired (monk-result-status result)))
          (should (equal '("main" "deploy") (plist-get (monk-result-changes result) :checkout)))
          (should (string-match-p "pushed .*, box checked out deploy\\'" (monk-result-comment result)))
          (should (equal "deploy" (monk-test-git remote "rev-parse" "--abbrev-ref" "HEAD"))))
        (should (eq 'kept (monk-result-status (converge :remote-branch "deploy"))))
        ;; the plan line
        (should (equal "push abcdef01 → 01234567"
                       (monk-describe-changes '(:push ("abcdef0123456789" "0123456789abcdef")))))))))

;;;; Development and testbed checkouts: monk-dev

(defconst monk-test-git-identity
  '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t" "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
  "Environment that lets git commit in a fixture.")

(defun monk-test-git (directory &rest args)
  "Run git with ARGS in DIRECTORY; return trimmed output, signal on failure."
  (let ((default-directory (file-name-as-directory directory))
        (process-environment (append monk-test-git-identity process-environment)))
    (with-temp-buffer
      (let ((code (apply #'call-process "git" nil t nil args)))
        (unless (eql 0 code)
          (error "git %s in %s: %s" (string-join args " ") directory (buffer-string)))
        (string-trim (buffer-string))))))

(defun monk-test-dev-origin (dir)
  "Make a bare origin under DIR with a `main' branch and one file.
Return (ORIGIN . SEED): the bare repository and a working clone that
pushes to it, to move the remote along."
  (let ((origin (concat dir "origin.git"))
        (seed (concat dir "seed")))
    (make-directory seed t)
    (monk-test-git seed "init" "-q" "-b" "main")
    (with-temp-file (concat seed "/f") (insert "1\n"))
    (with-temp-file (concat seed "/g") (insert "g\n"))
    (monk-test-git seed "add" "-A")
    (monk-test-git seed "commit" "-q" "-m" "one")
    (monk-test-git dir "init" "-q" "--bare" "-b" "main" origin)
    (monk-test-git seed "remote" "add" "origin" origin)
    (monk-test-git seed "push" "-q" "origin" "main")
    (cons origin seed)))

(defun monk-test-dev-advance (seed file text subject)
  "Commit TEXT into FILE of SEED and push it: the remote moves."
  (with-temp-file (concat seed "/" file) (insert text))
  (monk-test-git seed "add" "-A")
  (monk-test-git seed "commit" "-q" "-m" subject)
  (monk-test-git seed "push" "-q" "origin" "HEAD"))

(ert-deftest monk-test-dev-checkouts-by-class ()
  "A project's checkouts are picked by the machine's classes; bad entries fail the compile."
  (require 'monk-dev)
  (let* ((m (monk-test-machine))
         (projects '(("efrit" "git@example.invalid:o/efrit.git"
                      (development "~/src/efrit" "tzz/pr" :load-path "lisp")
                      (testbed "~/source/efrit" "tzz/pr" :load-path ("lisp" "dev") :after ("make compile"))
                      ((debian ubuntu) "~/other/efrit" "main" :pull nil :push nil))
                     ("all" "https://example.invalid/all.git"
                      (t "~/all" "main" :worktree-of "~/all-main")))))
    (oset m classes '(testbed ubuntu))
    (let ((checkouts (monk-dev-checkouts projects m)))
      (should (equal '("~/source/efrit" "~/other/efrit" "~/all") (mapcar (lambda (c) (plist-get c :path)) checkouts)))
      (should (equal '("lisp" "dev") (plist-get (car checkouts) :load-path)))
      (should (equal '("make compile") (plist-get (car checkouts) :after)))
      (should (plist-get (car checkouts) :pull))
      (should (plist-get (car checkouts) :push))
      (should-not (plist-get (nth 1 checkouts) :pull))
      (should-not (plist-get (nth 1 checkouts) :push))
      (should (equal "~/all-main" (plist-get (nth 2 checkouts) :worktree-of)))
      (should (equal "efrit" (plist-get (car checkouts) :project))))
    (oset m classes '(development))
    (should (equal '("~/src/efrit" "~/all")
                   (mapcar (lambda (c) (plist-get c :path)) (monk-dev-checkouts projects m))))
    (should (equal '("lisp") (plist-get (car (monk-dev-checkouts projects m)) :load-path)))
    ;; malformed: no branch, odd plist, unknown key, bad project
    (should-error (monk-dev-checkouts '(("x" "u" (t "~/x"))) m) :type 'monk-policy-error)
    (should-error (monk-dev-checkouts '(("x" "u" (t "~/x" "main" :after))) m) :type 'monk-policy-error)
    (should-error (monk-dev-checkouts '(("x" "u" (t "~/x" "main" :nope 1))) m) :type 'monk-policy-error)
    (should-error (monk-dev-checkouts '(("x")) m) :type 'monk-policy-error)))

(ert-deftest monk-test-checkout-clone-pull-rebase-skip ()
  "A checkout clones and runs :after, fast-forwards, rebases local commits,
and is skipped with the reason when the tree is dirty, when a rebase
conflicts, and when another branch is checked out."
  (skip-unless (executable-find "git"))
  (require 'monk-dev)
  (monk-test-with-tmpdir dir
    (pcase-let* ((`(,origin . ,seed) (monk-test-dev-origin dir))
                 (clone (concat dir "clone"))
                 ;; outside the checkout: a marker inside would be an untracked file
                 (marker (concat dir "built"))
                 (process-environment (append monk-test-git-identity process-environment))
                 (policy (lambda (_m)
                           (monk-checkout clone origin :branch "main" :project "p"
                                          :after (list (format "echo built >> %s" (shell-quote-argument marker)))))))
      ;; clone, then :after
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run clone)))
        (should (string-match-p "\\`cloned, ran `echo built" (monk-result-comment (monk-test-result run clone))))
        (should (file-exists-p marker)))
      (should (eq 'kept (monk-test-status (monk-test-converge policy) clone)))
      ;; the remote moves: fast-forward, :after again
      (monk-test-dev-advance seed "g" "g2\n" "two")
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run clone)))
        (should (string-match-p "\\`fast-forwarded to [0-9a-f]\\{8\\} (two), ran `echo" (monk-result-comment (monk-test-result run clone))))
        (should (equal "g2\n" (with-temp-buffer (insert-file-contents (concat clone "/g")) (buffer-string)))))
      (should (= 2 (length (split-string (with-temp-buffer (insert-file-contents marker) (buffer-string)) "\n" t))))
      ;; a local commit and a remote move: rebase, both commits kept, tree clean
      (with-temp-file (concat clone "/local") (insert "mine\n"))
      (monk-test-git clone "add" "local")
      (monk-test-git clone "commit" "-q" "-m" "local work")
      (monk-test-dev-advance seed "g" "g3\n" "three")
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run clone)))
        (should (string-match-p "\\`rebased 1 local commit onto [0-9a-f]\\{8\\} (three)" (monk-result-comment (monk-test-result run clone))))
        (should (equal '("local work" "three" "two" "one")
                       (split-string (monk-test-git clone "log" "--format=%s") "\n")))
        (should (string-empty-p (monk-test-git clone "status" "--porcelain")))
        (should (equal "1" (monk-test-git clone "rev-list" "--count" "origin/main..HEAD"))))
      ;; dirty tree and a remote move: skipped, nothing touched
      (with-temp-file (concat clone "/g") (insert "edited\n"))
      (monk-test-dev-advance seed "f" "4\n" "four")
      (let* ((head (monk-test-git clone "rev-parse" "HEAD"))
             (run (monk-test-converge policy))
             (result (monk-test-result run clone)))
        (should (eq 'skipped (monk-result-status result)))
        (should (equal "1 uncommitted: g; not updated" (monk-result-comment result)))
        (should (equal head (monk-test-git clone "rev-parse" "HEAD")))
        (should (equal "edited\n" (with-temp-buffer (insert-file-contents (concat clone "/g")) (buffer-string))))
        ;; the plan said what would happen and why not
        (should (plist-get (monk-result-changes result) :behind))
        (should (equal '("g") (plist-get (monk-result-changes result) :dirty))))
      (monk-test-git clone "checkout" "-q" "--" "g")
      ;; a local commit that conflicts with the remote: rebase aborted, tree as it was
      (with-temp-file (concat clone "/f") (insert "conflict\n"))
      (monk-test-git clone "commit" "-q" "-am" "local f")
      (let* ((head (monk-test-git clone "rev-parse" "HEAD"))
             (run (monk-test-converge policy))
             (result (monk-test-result run clone)))
        (should (eq 'skipped (monk-result-status result)))
        (should (equal "rebase onto origin/main conflicts in f; left as it was" (monk-result-comment result)))
        (should (equal head (monk-test-git clone "rev-parse" "HEAD")))
        (should (string-empty-p (monk-test-git clone "status" "--porcelain")))
        (should-not (file-exists-p (concat clone "/.git/rebase-merge"))))
      ;; the run is still a success: a skip is not a failure
      (should (zerop (monk-run-count (monk-test-converge policy) monk-status-failed)))
      ;; another branch checked out: left there
      (monk-test-git clone "checkout" "-q" "-b" "feature")
      (let ((result (monk-test-result (monk-test-converge policy) clone)))
        (should (eq 'skipped (monk-result-status result)))
        (should (equal "on feature, not main; left alone" (monk-result-comment result))))
      (monk-test-git clone "checkout" "-q" "main")
      ;; :pull nil: behind, and kept
      (monk-test-git clone "reset" "-q" "--hard" "origin/main")
      (monk-test-dev-advance seed "g" "g5\n" "five")
      (let ((run (monk-test-converge (lambda (_m) (monk-checkout clone origin :branch "main" :pull nil)))))
        (should (eq 'kept (monk-test-status run clone)))))))

(ert-deftest monk-test-checkout-worktree ()
  "A checkout with :worktree-of is made by `git worktree add' from the main one,
after it, on a branch the remote has; a conflict-free branch of its own."
  (skip-unless (executable-find "git"))
  (require 'monk-dev)
  (monk-test-with-tmpdir dir
    (pcase-let* ((`(,origin . ,seed) (monk-test-dev-origin dir))
                 (main (concat dir "main"))
                 (topic (concat dir "topic"))
                 (process-environment (append monk-test-git-identity process-environment)))
      (monk-test-git seed "checkout" "-q" "-b" "topic")
      (monk-test-dev-advance seed "t" "topic\n" "topic work")
      ;; the worktree is listed first: the requisite orders it after the main checkout
      (let* ((run (monk-test-converge
                   (lambda (m)
                     (monk-dev-resources
                      `(("p" ,origin
                         (t ,topic "topic" :worktree-of ,main :after ("touch built"))
                         (t ,main "main")))
                      m))))
             (result (monk-test-result run topic)))
        (should (eq 'repaired (monk-test-status run main)))
        (should (eq 'repaired (monk-result-status result)))
        (should (equal (format "worktree of %s on topic, ran `touch built'" main) (monk-result-comment result)))
        (should (file-exists-p (concat topic "/t")))
        (should (file-exists-p (concat topic "/built")))
        (should (equal "topic" (monk-test-git topic "rev-parse" "--abbrev-ref" "HEAD")))
        (should (string-match-p (regexp-quote topic) (monk-test-git main "worktree" "list"))))
      ;; next run: both kept; the remote moves on topic: the worktree fast-forwards
      (monk-test-dev-advance seed "t" "topic2\n" "topic more")
      (let ((run (monk-test-converge
                  (lambda (m)
                    (monk-dev-resources `(("p" ,origin (t ,topic "topic" :worktree-of ,main) (t ,main "main"))) m)))))
        (should (eq 'kept (monk-test-status run main)))
        (should (eq 'repaired (monk-test-status run topic)))
        (should (string-prefix-p "fast-forwarded to" (monk-result-comment (monk-test-result run topic))))))))

(ert-deftest monk-test-dev-status-summary-diff-push ()
  "The status reads every checkout at once; the summary marks UNCOMMITTED and
lists the commits a push sends and where; the push sends what is ahead and
clean to push, refuses what is behind, and names what it left."
  (skip-unless (executable-find "git"))
  (require 'monk-dev)
  (monk-test-with-tmpdir dir
    (pcase-let* ((`(,origin . ,seed) (monk-test-dev-origin dir))
                 (dev (concat dir "dev"))
                 (stale (concat dir "stale"))
                 (frozen (concat dir "frozen"))
                 (missing (concat dir "missing"))
                 (clean (concat dir "clean"))
                 (quiet (concat dir "quiet"))
                 (process-environment (append monk-test-git-identity process-environment))
                 (m (monk-test-machine))
                 (resources (monk-compile m (lambda (_m)
                                              (monk-checkout dev origin :branch "main" :project "dev")
                                              (monk-checkout stale origin :branch "main" :project "stale")
                                              (monk-checkout frozen origin :branch "main" :project "frozen" :push nil)
                                              (monk-checkout missing origin :branch "main" :project "missing")
                                              (monk-checkout clean origin :branch "main" :project "clean")
                                              (monk-checkout quiet origin :branch "main" :project "quiet")))))
      (dolist (clone (list dev stale frozen))
        (monk-test-git dir "clone" "-q" origin clone))
      ;; dev: two local commits, one modified file, one untracked
      (with-temp-file (concat dev "/a") (insert "a\n"))
      (monk-test-git dev "add" "a")
      (monk-test-git dev "commit" "-q" "-m" "add a")
      (with-temp-file (concat dev "/b") (insert "b\n"))
      (monk-test-git dev "add" "b")
      (monk-test-git dev "commit" "-q" "-m" "add b")
      (with-temp-file (concat dev "/f") (insert "changed\n"))
      (with-temp-file (concat dev "/new") (insert "new\n"))
      ;; stale: one local commit, and the remote moved: behind
      (with-temp-file (concat stale "/s") (insert "s\n"))
      (monk-test-git stale "add" "s")
      (monk-test-git stale "commit" "-q" "-m" "stale work")
      (monk-test-dev-advance seed "g" "g2\n" "two")
      ;; frozen: a commit, but :push nil
      (with-temp-file (concat frozen "/z") (insert "z\n"))
      (monk-test-git frozen "add" "z")
      (monk-test-git frozen "commit" "-q" "-m" "frozen work")
      ;; clean and quiet: cloned after the remote moved, nothing to say;
      ;; quiet then moves to a branch of its own that still tracks main
      (dolist (clone (list clean quiet))
        (monk-test-git dir "clone" "-q" origin clone))
      (monk-test-git quiet "checkout" "-q" "-b" "topic")
      (monk-test-git quiet "branch" "--set-upstream-to=origin/main" "topic")
      (let* ((states (monk-dev-status m resources t))
             (by (lambda (name) (seq-find (lambda (s) (equal name (oref (monk-dev-state-resource s) project))) states))))
        (should (= 6 (length states)))
        (should (monk-dev-state-quiet-p (funcall by "clean")))
        (should-not (monk-dev-state-quiet-p (funcall by "dev")))
        ;; quiet is level but on another branch: elsewhere, not quiet
        (should (monk-dev-state-level-p (funcall by "quiet")))
        (should-not (monk-dev-state-quiet-p (funcall by "quiet")))
        (should (equal "branch topic" (monk-dev-state-elsewhere (funcall by "quiet"))))
        (should-not (monk-dev-state-elsewhere (funcall by "dev")))
        (let ((s (funcall by "dev")))
          (should (monk-dev-state-present s))
          (should (equal "main" (monk-dev-state-current s)))
          (should (equal "origin/main" (monk-dev-state-upstream s)))
          (should (equal origin (monk-dev-state-url s)))
          (should (= 2 (monk-dev-state-ahead s)))
          (should (= 1 (monk-dev-state-behind s)))
          (should (equal '("f") (monk-dev-state-dirty s)))
          (should (equal '("new") (monk-dev-state-untracked s)))
          (should (equal '("add b" "add a") (mapcar (lambda (c) (substring c (1+ (string-search " " c)))) (monk-dev-state-commits s))))
          (should (string-match-p "behind" (monk-dev-state-pushable-p s))))
        (should (equal "push off (:push nil)" (monk-dev-state-pushable-p (funcall by "frozen"))))
        (should (equal "no checkout" (monk-dev-state-pushable-p (funcall by "missing"))))
        (should-not (monk-dev-state-present (funcall by "missing")))
        ;; the summary
        (let ((text (monk-dev-summary-text states)))
          (should (string-match-p (format "^dev +  %s  main → %s  ahead 2, behind 1$" (regexp-quote dev) (regexp-quote origin)) text))
          (should (string-match-p "^    [0-9a-f]+ add b$" text))
          (should (string-match-p "^    UNCOMMITTED 2: f, new (untracked)$" text))
          (should (string-match-p "^frozen +.*  ahead 1, behind 1$" text))
          (should (string-match-p "^missing +.*  no checkout yet$" text))
          ;; the ones with nothing to say share the last line; the one on
          ;; its own branch has the line before it and no block
          (should (string-match-p "\\(?:^\\|\\n\\)on another branch or repo: quiet (branch topic)\nup to date: clean\\'" text))
          (should-not (string-match-p "^clean " text))
          (should-not (string-match-p "^quiet " text))
          ;; the first line of a block carries its state; the shared line none
          (let ((lines (monk-dev-summary-lines states)))
            (should (eq (funcall by "dev") (alist-get 'state (car lines))))
            (should-not (alist-get 'state (car (last lines))))))
        ;; the diff carries the patches of the commits and the uncommitted change
        (let ((diff (monk-dev-diff-text m states)))
          (should (string-match-p "^==== dev " diff))
          (should (string-match-p "^---- 2 commit(s) not on origin/main$" diff))
          (should (string-match-p "^commit [0-9a-f]+ add a$" diff))
          (should (string-match-p "^---- UNCOMMITTED 1: f$" diff))
          (should (string-match-p "^\\+changed$" diff))
          (should (string-match-p "^---- untracked 1: new$" diff))
          (should (string-match-p "^==== missing .*\nno checkout$" diff)))
        ;; the push: dev is behind, so nothing goes; after a rebase it does
        (let ((results (monk-dev-push m states)))
          (should (equal '(skipped skipped skipped skipped skipped skipped) (mapcar #'cadr results))))
        (monk-test-git dev "stash" "-q" "-u")
        (monk-test-git dev "rebase" "-q" "origin/main")
        (monk-test-git dev "stash" "pop" "-q")
        (let* ((states (monk-dev-status m resources))
               (results (monk-dev-push m states))
               (dev-result (seq-find (lambda (r) (equal "dev" (oref (monk-dev-state-resource (car r)) project))) results)))
          (should (eq 'pushed (nth 1 dev-result)))
          (should (string-match-p (format "\\`pushed 2 to %s main; UNCOMMITTED 2 left behind: f, new\\'" (regexp-quote origin))
                                  (nth 2 dev-result)))
          (should (equal (monk-test-git dev "rev-parse" "HEAD") (monk-test-git origin "rev-parse" "main")))
          (should (equal '(pushed skipped skipped skipped skipped skipped) (mapcar #'cadr results)))
          (should (string-match-p "behind origin/main by 1; pull first"
                                  (nth 2 (seq-find (lambda (r) (eq 'skipped (nth 1 r))) results))))
          ;; the lines: the push on its own, the skipped grouped by reason
          (let ((lines (mapcar #'monk-dev-line-text (monk-dev-push-lines results))))
            (should (string-match-p "\\`dev  pushed 2 to .* main; UNCOMMITTED 2 left behind: f, new\\'" (car lines)))
            (should (member "nothing to push: clean quiet" lines))
            (should (member "push off (:push nil): frozen" lines))
            (should (member "no checkout: missing" lines))
            (should (member "behind origin/main by 1; pull first: stale" lines))
            (should (= 5 (length lines))))
          ;; the files left behind are the red part of the pushed line
          (let ((first (car (monk-dev-push-lines results))))
            (should (eq 'dirty (car (car (last first)))))
            (should (string-prefix-p "; UNCOMMITTED 2" (cdr (car (last first)))))))))))

(ert-deftest monk-test-dev-keys-on-the-terminal-and-in-monk ()
  "The agent's d prints the summary, U pushes; d in *monk* opens *monk-dev* for
the machine at point, where D fills the diff buffer and U pushes after a yes."
  (skip-unless (executable-find "git"))
  (require 'monk-dev) (require 'monk-agent) (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (pcase-let* ((`(,origin . ,_seed) (monk-test-dev-origin dir))
                 (dev (concat dir "dev"))
                 (process-environment (append monk-test-git-identity process-environment))
                 (m (monk-test-machine))
                 (policy (lambda (_m) (monk-checkout dev origin :branch "main" :project "dev")))
                 (printed nil)
                 (monk-agent--policy policy)
                 (monk-agent--machine m)
                 (monk-agent--converging nil)
                 (monk-cli--utf8 nil) (monk-cli--tty nil)
                 (monk-cli--keys-bindings (monk-dev-agent-key-bindings)))
      (monk-test-git dir "clone" "-q" origin dev)
      (with-temp-file (concat dev "/a") (insert "a\n"))
      (monk-test-git dev "add" "a")
      (monk-test-git dev "commit" "-q" "-m" "add a")
      (with-temp-file (concat dev "/g") (insert "edited\n"))
      (cl-letf (((symbol-function 'monk-cli-print-line) (lambda (text) (push text printed))))
        ;; d: the summary, uncommitted marked
        (monk-cli--keys-filter nil "d")
        (should (seq-find (lambda (l) (string-match-p "\\`dev  .*  main → [^ ]+  ahead 1\\'" l)) printed))
        (should (seq-find (lambda (l) (string-match-p "\\`    UNCOMMITTED 1: g\\'" l)) printed))
        ;; during a run the keys queue, once each, and the run's end serves them
        (setq printed nil)
        (let ((monk-agent--queued-key-actions nil))
          (let ((monk-agent--converging t))
            (monk-cli--keys-filter nil "UU")
            (should (equal '(?U) (mapcar #'car monk-agent--queued-key-actions)))
            (should (equal 2 (seq-count (lambda (l) (string-match-p "`U': push queued after this run" l)) printed)))
            (monk-agent--serve-queued-key-actions)
            (should (= 2 (length printed))))
          (monk-agent--serve-queued-key-actions)
          (should-not monk-agent--queued-key-actions))
        ;; P: pushed, the uncommitted file named
        (should (seq-find (lambda (l) (string-match-p "\\`dev  pushed 1 to .* main; UNCOMMITTED 1 left behind: g\\'" l)) printed))
        (should (equal (monk-test-git dev "rev-parse" "HEAD") (monk-test-git origin "rev-parse" "main")))
        ;; a policy without checkouts says so
        (setq printed nil)
        (let ((monk-agent--policy #'ignore))
          (monk-cli--keys-filter nil "d")
          (should (equal '("monk-dev: the policy has no checkouts for this machine") printed)))
        ;; C-p: the first checkout with uncommitted work goes to the
        ;; session's Magit through emacsclient; g is still modified
        (setq printed nil)
        (let ((calls nil))
          (cl-letf (((symbol-function 'monk-exec)
                     (lambda (_m program &rest args)
                       (if (equal program monk-updates-emacsclient-program)
                           (progn (push args calls) (monk-exec-create :exit-code 0 :output "\"magit: dev\""))
                         (monk-exec-create :exit-code 0 :output "")))))
            (monk-cli--keys-filter nil "\C-p")
            (should (= 1 (length calls)))
            (should (equal "--eval" (car (car calls))))
            (should (string-match-p (format "(magit-status %S)" (expand-file-name dev)) (cadr (car calls))))
            (should (equal '("monk-dev: dev open in the session's Magit") printed))))
        ;; every checkout quiet: nothing to open
        (setq printed nil)
        (monk-test-git dev "stash" "-q")
        (unwind-protect
            (progn
              (monk-cli--keys-filter nil "\C-p")
              (should (equal '("monk-dev: every checkout is clean; nothing to open") printed)))
          (monk-test-git dev "stash" "pop" "-q")))
      ;; *monk*: d on the machine row opens the checkouts of this run's policy
      (with-temp-file (concat dev "/b") (insert "b\n"))
      (monk-test-git dev "add" "b")
      (monk-test-git dev "commit" "-q" "-m" "add b")
      (let ((run (monk-plan m policy))
            (monk-ui-style 'text)
            (monk-log-level nil))
        (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (set-buffer buffer)))
                  ((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
          (with-temp-buffer
            (monk-ui-mode)
            (setq monk-ui--run run)
            (monk-ui-refresh)
            (goto-char (point-min))
            (monk-ui-next-machine)
            (should (equal "testbox" (monk-ui-machine-at-point)))
            (monk-ui-dev)
            (should (equal monk-dev-buffer-name (buffer-name)))
            (should (derived-mode-p 'monk-dev-mode))
            (let ((text (buffer-substring-no-properties (point-min) (point-max))))
              (should (string-match-p "^Checkouts on testbox" text))
              (should (string-match-p "^dev  .*  ahead 1$" text))
              (should (string-match-p "^    UNCOMMITTED 1: g$" text)))
            ;; the uncommitted line wears the dirty face; the project its own
            (goto-char (point-min))
            (search-forward "UNCOMMITTED")
            (should (eq 'monk-dev-dirty (get-text-property (match-beginning 0) 'face)))
            (should (monk-dev-state-at-point))
            (goto-char (point-min))
            (re-search-forward "^dev ")
            (should (eq 'monk-dev-project (get-text-property (match-beginning 0) 'face)))
            ;; D: the diff buffer
            (monk-dev-show-diff)
            (should (equal monk-dev-diff-buffer-name (buffer-name)))
            (should (derived-mode-p 'diff-mode))
            (should (string-match-p "^\\+edited$" (buffer-string)))
            (should (string-match-p "^commit [0-9a-f]+ add b$" (buffer-string)))
            ;; P: pushed after the yes; the result lines are under the table
            (set-buffer monk-dev-buffer-name)
            (monk-dev-push-command)
            (should (equal (monk-test-git dev "rev-parse" "HEAD") (monk-test-git origin "rev-parse" "main")))
            (let ((text (buffer-substring-no-properties (point-min) (point-max))))
              (should (string-match-p "^dev  .*  up to date$" text))
              (should (string-match-p "^dev  pushed 1 to " text)))
            (kill-buffer monk-dev-diff-buffer-name)
            (kill-buffer monk-dev-buffer-name)))))))

(ert-deftest monk-test-checkout-fork-pulls-upstream-pushes-origin ()
  "A branch configured to pull from `upstream' and push to `origin' (a fork)
is rebased onto upstream by the converge, counted behind against upstream
and ahead against origin, and pushed to origin."
  (skip-unless (executable-find "git"))
  (require 'monk-dev)
  (monk-test-with-tmpdir dir
    (pcase-let* ((`(,upstream . ,seed) (monk-test-dev-origin dir))
                 (fork (concat dir "fork.git"))
                 (dev (concat dir "dev"))
                 (process-environment (append monk-test-git-identity process-environment))
                 (m (monk-test-machine))
                 ;; the project names upstream; this checkout pushes to the fork
                 (policy (lambda (_m) (monk-checkout dev upstream :branch "main" :project "fork"))))
      ;; the fork is a copy of upstream; the dev clone comes from the fork,
      ;; adds upstream, and pulls master from there, pushing to the fork
      (monk-test-git dir "clone" "-q" "--bare" upstream fork)
      (monk-test-git dir "clone" "-q" fork dev)
      (monk-test-git dev "remote" "add" "upstream" upstream)
      (monk-test-git dev "fetch" "-q" "upstream")
      (monk-test-git dev "branch" "--set-upstream-to=upstream/main" "main")
      (monk-test-git dev "config" "remote.pushDefault" "origin")
      ;; upstream moves, the dev has a local commit: rebased onto upstream
      (monk-test-dev-advance seed "g" "g2\n" "upstream two")
      (with-temp-file (concat dev "/mine") (insert "mine\n"))
      (monk-test-git dev "add" "mine")
      (monk-test-git dev "commit" "-q" "-m" "my fix")
      (let* ((run (monk-test-converge policy))
             (result (monk-test-result run dev)))
        (should (eq 'repaired (monk-result-status result)))
        (should (string-match-p "\\`rebased 1 local commit onto [0-9a-f]\\{8\\} (upstream two)\\'" (monk-result-comment result)))
        (should (equal '("my fix" "upstream two" "one") (split-string (monk-test-git dev "log" "--format=%s") "\n"))))
      ;; status: not behind upstream, two ahead of the fork (upstream's commit and mine)
      (let* ((resources (monk-compile m policy))
             (state (car (monk-dev-status m resources))))
        (should (equal "upstream/main" (monk-dev-state-upstream state)))
        (should (equal "origin/main" (monk-dev-state-push-ref state)))
        (should (equal fork (monk-dev-state-url state)))
        (should (= 0 (monk-dev-state-behind state)))
        (should (= 2 (monk-dev-state-ahead state)))
        (should (string-match-p (format "  main → %s  ahead 2\n" (regexp-quote fork))
                                (monk-dev-summary-text (list state))))
        ;; a local path has no owner to name the fork by: the remote's name
        (should (equal "origin fork" (monk-dev-state-elsewhere state)))
        (should (string-match-p "\non another branch or repo: fork (origin fork)\\'"
                                (monk-dev-summary-text (list state))))
        ;; the push goes to the fork, not to upstream
        (let ((result (car (monk-dev-push m (list state)))))
          (should (eq 'pushed (nth 1 result)))
          (should (string-match-p (format "\\`pushed 2 to %s main\\'" (regexp-quote fork)) (nth 2 result))))
        (should (equal (monk-test-git dev "rev-parse" "HEAD") (monk-test-git fork "rev-parse" "main")))
        (should-not (equal (monk-test-git dev "rev-parse" "HEAD") (monk-test-git upstream "rev-parse" "main")))))))

(defvar monk-test-projects nil
  "A projects variable for the editor tests; the file sets it.")

(ert-deftest monk-test-dev-projects-file-round-trip ()
  "A projects file is one setq of the variable; it reads back as written, with
the notes; a bad shape is refused on both sides."
  (require 'monk-dev)
  (monk-test-with-tmpdir dir
    (let* ((file (concat dir "monk.projects.el"))
           (projects '(("efrit" "git@example.invalid:o/efrit.git"
                        :note "my branch while the PR is open"
                        (development "~/src/efrit" "tzz/pr" :load-path "lisp")
                        (testbed "~/source/efrit" "tzz/pr" :load-path ("lisp" "dev") :after ("make compile") :push nil))
                       ("plain" "https://example.invalid/plain.git"
                        ((development testbed) "~/source/plain" "main" :pull nil :worktree-of "~/main")))))
      (should-not (monk-dev-read-projects file 'monk-test-projects))
      (monk-dev-write-projects projects file 'monk-test-projects)
      (should (equal projects (monk-dev-read-projects file 'monk-test-projects)))
      ;; the note is where the parts say, the checkouts without it
      (should (equal '("efrit" "git@example.invalid:o/efrit.git" "my branch while the PR is open")
                     (seq-take (monk-dev-project-parts (car projects)) 3)))
      (should (= 2 (length (nth 3 (monk-dev-project-parts (car projects))))))
      ;; loading the file sets the variable, as the policy does
      (let ((monk-test-projects nil))
        (load file nil t)
        (should (equal projects monk-test-projects)))
      ;; the text: one block per project, a line per checkout
      (let ((text (monk-dev-projects-text projects 'monk-test-projects)))
        (should (string-match-p "^(setq monk-test-projects\n      '((\"efrit\" \"git@example.invalid:o/efrit.git\"\n         :note \"my branch while the PR is open\"\n         (development \"~/src/efrit\" \"tzz/pr\" :load-path \"lisp\")\n" text))
        (should (string-match-p "\n        (\"plain\" " text)))
      ;; a bare list reads too; another form does not; a bad entry does not write
      (with-temp-file file (insert "((\"x\" \"u\" (t \"~/x\" \"main\")))\n"))
      (should (equal '(("x" "u" (t "~/x" "main"))) (monk-dev-read-projects file 'monk-test-projects)))
      (with-temp-file file (insert "(defconst other '((\"x\" \"u\")))\n"))
      (should-error (monk-dev-read-projects file 'monk-test-projects) :type 'monk-policy-error)
      (should-error (monk-dev-write-projects '(("x" "u" (t "~/x"))) file 'monk-test-projects) :type 'monk-policy-error)
      (should-error (monk-dev-project-parts '("x" "u" :nope 1)) :type 'monk-policy-error)
      (should-error (monk-dev-project-parts '("x" "u" :note 1)) :type 'monk-policy-error))))

(ert-deftest monk-test-dev-edit-buffer ()
  "The editor draws projects as folds with checkout lines, edits the list in
memory with the header saying unsaved, and s writes the file and sets the
variable."
  (require 'monk-dev-edit)
  (monk-test-with-tmpdir dir
    (let* ((file (concat dir "monk.projects.el"))
           (monk-test-projects '(("efrit" "git@example.invalid:o/efrit.git"
                                  :note "while the PR is open"
                                  (development "~/src/efrit" "tzz/pr" :load-path "lisp")
                                  (testbed "~/source/efrit" "tzz/pr" :load-path "lisp" :push nil))
                                 ("pills" "git@example.invalid:o/pills.git"
                                  (testbed "~/source/pills" "main" :load-path "")))))
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (set-buffer buffer)))
                ((symbol-function 'y-or-n-p) (lambda (_prompt) t)))
        (unwind-protect
            (progn
              (monk-dev-edit 'monk-test-projects file)
              (should (equal monk-dev-edit-buffer-name (buffer-name)))
              (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                (should (string-match-p "^. efrit  git@example.invalid:o/efrit.git\n    while the PR is open\n    development  ~/src/efrit tzz/pr  load-path \"lisp\" \n    testbed      ~/source/efrit tzz/pr  load-path \"lisp\"   push off \n" text))
                (should (string-match-p "^. pills  " text)))
              (should-not monk-dev-edit--dirty)
              ;; point on the testbed line: e sets its branch; the list changes, not the variable
              (goto-char (point-min))
              (monk-dev-edit-next 2)
              (should (equal '("efrit" . 1) (monk-dev-edit--at-point)))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "main")))
                (monk-dev-edit-field 'branch))
              (should monk-dev-edit--dirty)
              (should (equal '(testbed "~/source/efrit" "main" :load-path "lisp" :push nil)
                             (nth 1 (nth 3 (monk-dev-project-parts (car monk-dev-edit--projects))))))
              (should (equal "tzz/pr" (nth 2 (nth 4 (car monk-test-projects)))))
              ;; push on again drops the key; pull off adds one
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_prompt) t)))
                (monk-dev-edit-field 'push))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_prompt) nil)))
                (monk-dev-edit-field 'pull))
              (should (equal '(testbed "~/source/efrit" "main" :load-path "lisp" :pull nil)
                             (nth 1 (nth 3 (monk-dev-project-parts (car monk-dev-edit--projects))))))
              (should (string-match-p "pull off" (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
              ;; move it above the development line, then add a checkout and a project
              (monk-dev-edit-move-up)
              (should (equal '("efrit" . 0) (monk-dev-edit--at-point)))
              (should (eq 'testbed (car (nth 0 (nth 3 (monk-dev-project-parts (car monk-dev-edit--projects)))))))
              (monk-dev-edit-add-checkout 'development "~/other/efrit" "wip")
              (should (equal '("efrit" . 2) (monk-dev-edit--at-point)))
              (should (= 3 (length (nth 3 (monk-dev-project-parts (car monk-dev-edit--projects))))))
              (monk-dev-edit-add-project "monk" "git@example.invalid:o/monk.git")
              (should (equal '("monk" . nil) (monk-dev-edit--at-point)))
              (should (equal '("efrit" "monk" "pills") (mapcar #'car monk-dev-edit--projects)))
              (should-error (monk-dev-edit-add-project "pills" "u") :type 'user-error)
              ;; rename and note through the field editor on the heading
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "monk-dev")))
                (monk-dev-edit-field 'name))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "configuration management")))
                (monk-dev-edit-field 'note))
              (should (equal '("monk-dev" "git@example.invalid:o/monk.git" :note "configuration management")
                             (nth 1 monk-dev-edit--projects)))
              ;; delete the pills project
              (goto-char (monk-dev-edit--position-of '("pills" . nil)))
              (monk-dev-edit-delete)
              (should (equal '("efrit" "monk-dev") (mapcar #'car monk-dev-edit--projects)))
              ;; save: the file has it all, the variable follows, the header is clean
              (monk-dev-edit-save)
              (should-not monk-dev-edit--dirty)
              (should (equal monk-dev-edit--projects monk-test-projects))
              (should (equal monk-dev-edit--projects (monk-dev-read-projects file 'monk-test-projects)))
              (should (equal '(testbed "~/source/efrit" "main" :load-path "lisp" :pull nil)
                             (nth 4 (car monk-test-projects))))
              ;; an invalid edit is refused before it reaches the list
              (should-error (monk-dev-edit--apply '(("x" "u" (t "~/x")))) :type 'monk-policy-error)
              (should (equal '("efrit" "monk-dev") (mapcar #'car monk-dev-edit--projects))))
          (when (get-buffer monk-dev-edit-buffer-name)
            (kill-buffer monk-dev-edit-buffer-name)))))))

(ert-deftest monk-test-dev-received-and-pushed-checkouts ()
  "A machine that receives its checkouts (`monk-dev-resources' RECEIVED)
neither clones nor pulls: absent is a skip that says so, present is
kept as it is.  The machine that works on the code pushes every
project both have (`monk-dev-push-resources'), to the receiver's path
and branch; a project only the receiver has gives a log line and no
resource.  A work box with no route to the forge is the case."
  (skip-unless (executable-find "git"))
  (require 'monk-dev)
  (monk-test-with-tmpdir dir
    (let* ((fakessh (concat dir "fakessh"))
           (projects `(("lib" "git@example.com:x/lib.git"
                        (development ,(concat dir "dev/lib") "main" :load-path "")
                        (box ,(concat dir "box/lib") "main" :load-path ""))
                       ("tool" "git@example.com:x/tool.git"
                        (development ,(concat dir "dev/tool") "work")
                        (box ,(concat dir "box/tool") "main"))
                       ("only-there" "git@example.com:x/o.git"
                        (box ,(concat dir "box/o") "main"))))
           (dev (monk-test-machine))
           (box (monk-test-machine))
           (monk-network-probe nil)
           (monk-log-level nil)
           (process-environment (append monk-test-git-identity process-environment)))
      (with-temp-file fakessh
        (insert "#!/bin/sh\n"
                "while [ $# -gt 0 ]; do case $1 in -o|-p|-l|-i) shift 2;; -*) shift;; *) break;; esac; done\n"
                "shift\nexec sh -c \"$*\"\n"))
      (set-file-modes fakessh #o755)
      (monk-add-class dev 'development)
      (monk-add-class box 'box)
      (cl-flet ((push-policy (m) (monk-dev-push-resources projects m box "boxhost" :transport (list fakessh)))
                (receive-policy (m) (monk-dev-resources projects m t))
                (repo (path text)
                  (make-directory path t)
                  (monk-test-git path "init" "-q" "-b" (if (string-suffix-p "tool" path) "work" "main"))
                  (with-temp-file (concat path "/f") (insert text))
                  (monk-test-git path "add" "f")
                  (monk-test-git path "commit" "-q" "-m" text)))
        ;; the pushes, as compiled: the two projects both machines have
        (let ((pushes (monk-compile dev #'push-policy)))
          (should (equal '("lib to boxhost" "tool to boxhost") (mapcar (lambda (r) (oref r name)) pushes)))
          (should (equal (concat "boxhost:" dir "box/tool") (oref (cadr pushes) destination)))
          (should (equal "work" (oref (cadr pushes) branch)))
          (should (equal "main" (oref (cadr pushes) remote-branch))))
        ;; the receiver before anything arrived: skipped, nothing cloned
        (let ((run (monk-converge box #'receive-policy)))
          (should (eq 'skipped (monk-test-status run (concat dir "box/lib"))))
          (should (string-match-p "waits for a push" (monk-result-comment (monk-test-result run (concat dir "box/lib")))))
          (should-not (file-exists-p (concat dir "box/lib"))))
        ;; the development checkouts exist and are pushed
        (repo (concat dir "dev/lib") "lib one")
        (repo (concat dir "dev/tool") "tool one")
        (let ((run (monk-converge dev #'push-policy)))
          (should (eq 'repaired (monk-test-status run "lib to boxhost")))
          (should (eq 'repaired (monk-test-status run "tool to boxhost")))
          (should (equal "main" (monk-test-git (concat dir "box/tool") "rev-parse" "--abbrev-ref" "HEAD")))
          (should (equal "tool one" (with-temp-buffer (insert-file-contents (concat dir "box/tool/f")) (buffer-string)))))
        ;; the receiver now: kept, nothing pulled, no remote asked
        (let ((run (monk-converge box #'receive-policy)))
          (should (eq 'kept (monk-test-status run (concat dir "box/lib"))))
          (should (eq 'kept (monk-test-status run (concat dir "box/tool"))))
          (should (eq 'skipped (monk-test-status run (concat dir "box/o")))))
        ;; a new commit travels by the next push; the receiver stays kept
        (with-temp-file (concat dir "dev/lib/f") (insert "lib two"))
        (monk-test-git (concat dir "dev/lib") "commit" "-q" "-am" "lib two")
        (should (eq 'repaired (monk-test-status (monk-converge dev #'push-policy) "lib to boxhost")))
        (should (equal "lib two" (with-temp-buffer (insert-file-contents (concat dir "box/lib/f")) (buffer-string))))
        (should (eq 'kept (monk-test-status (monk-converge box #'receive-policy) (concat dir "box/lib"))))))))

(ert-deftest monk-test-dev-load-path-file ()
  "The load-path file lists (PROJECT . DIRECTORY) for every :load-path, home
expanded, in order, and does not change between runs."
  (require 'monk-dev)
  (monk-test-with-tmpdir dir
    (let* ((file (concat dir "monk/load-path.el"))
           (m (monk-test-machine))
           (policy (lambda (machine)
                     (monk-dev-load-path-file
                      machine
                      (monk-dev-resources
                       '(("efrit" "u" (t "~/source/efrit" "tzz/pr" :load-path "lisp"))
                         ("nngmail" "u2" (t "~/source/nngmail" "main" :load-path ("" "dev")))
                         ("plain" "u3" (t "~/source/plain" "main")))
                       machine)
                      file))))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run file)))
        (should (eq 'repaired (monk-test-status run (concat dir "monk")))))
      (should (eq 'kept (monk-test-status (monk-test-converge policy) file)))
      (with-temp-buffer
        (insert-file-contents file)
        (should (string-match-p "lexical-binding: t" (buffer-string)))
        (goto-char (point-min))
        (search-forward "(defconst monk-dev-load-path")
        (goto-char (match-beginning 0))
        (let ((form (read (current-buffer))))
          (should (equal '(("efrit" . "/home/tester/source/efrit/lisp")
                           ("nngmail" . "/home/tester/source/nngmail")
                           ("nngmail" . "/home/tester/source/nngmail/dev"))
                         (cadr (nth 2 form)))))
        ;; no feature: a monk- feature with no .el would trip monk-reload
        (should-not (string-match-p "(provide " (buffer-string)))
        ;; loading it puts the directories on load-path, first entry first
        (let ((load-path (copy-sequence load-path)))
          (eval-buffer)
          (should (equal "/home/tester/source/efrit/lisp" (car load-path)))
          (should (member "/home/tester/source/nngmail/dev" load-path))))
      ;; the plist shows in a plan line
      (should (string-match-p "2 uncommitted (a, b): skip"
                              (monk-describe-changes '(:behind "0123456789abcdef" :dirty ("a" "b") :ahead 1))))
      (should (string-match-p "rebase 1 local commit onto it"
                              (monk-describe-changes '(:behind "0123456789abcdef" :ahead 1)))))))

;;;; Repository deploys: monk-repo-file and monk-repo-tree

(defun monk-test-repo-seed (dir)
  "Make a git repository under DIR with a few files and two commits.
Return (ORIGIN . FIRST-COMMIT): the repository path and the id of
the first commit, whose `conf' says 1 and which lacks `bin/tool'."
  (let ((origin (concat dir "origin"))
        (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                       "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                     process-environment)))
    (make-directory (concat origin "/etc") t)
    (let ((default-directory origin))
      (call-process "git" nil nil nil "init" "-q" "-b" "main")
      (with-temp-file "etc/conf" (insert "level=1\n"))
      (with-temp-file "etc/other" (insert "other\n"))
      (call-process "git" nil nil nil "add" "-A")
      (call-process "git" nil nil nil "commit" "-q" "-m" "one")
      (let ((first (string-trim (shell-command-to-string "git rev-parse HEAD"))))
        (make-directory "bin")
        (with-temp-file "bin/tool" (insert "#!/bin/sh\necho tool\n"))
        (set-file-modes "bin/tool" #o755)
        (with-temp-file "etc/conf" (insert "level=2\n"))
        (make-symbolic-link "conf" "etc/link")
        (call-process "git" nil nil nil "add" "-A")
        (call-process "git" nil nil nil "commit" "-q" "-m" "two")
        (call-process "git" nil nil nil "tag" "v2")
        (cons origin first)))))

(ert-deftest monk-test-repo-parse-url ()
  "Hosted URLs in the three common spellings give host, owner, name."
  (require 'monk-repo)
  (dolist (url '("https://github.com/o/n" "https://github.com/o/n.git" "https://github.com/o/n/"
                 "git@github.com:o/n.git" "ssh://git@github.com/o/n.git" "https://x@github.com:443/o/n"))
    (should (equal '("github.com" "o" "n") (monk-repo--parse-url url))))
  (should (equal '("gitlab.example" "group/sub" "proj") (monk-repo--parse-url "https://gitlab.example/group/sub/proj.git")))
  (should-not (monk-repo--parse-url "/srv/git/repo.git"))
  (should-not (monk-repo--parse-url "file:///srv/git/repo.git"))
  ;; the same repository in two spellings; a different owner is not
  (should (monk-git-same-repository-p "git@github.com:o/n.git" "https://github.com/O/n"))
  (should-not (monk-git-same-repository-p "git@github.com:o/n.git" "git@github.com:p/n.git"))
  (should (monk-git-same-repository-p "/srv/git/repo.git" "/srv/git/repo.git"))
  (should-not (monk-git-same-repository-p "/srv/git/repo.git" "/srv/git/other.git"))
  (let ((monk-repo-prefer-api t))
    (should (eq 'github (monk-repo--api-flavor "git@github.com:o/n.git")))
    (should-not (monk-repo--api-flavor "https://git.example/o/n.git")))
  (let ((monk-repo-prefer-api nil))
    (should-not (monk-repo--api-flavor "git@github.com:o/n.git"))))

(ert-deftest monk-test-repo-file-from-checkout ()
  "A working tree is read as it is: uncommitted edits deploy, the git mode sets the file mode."
  (skip-unless (executable-find "git"))
  (require 'monk-repo)
  (monk-test-with-tmpdir dir
    (let* ((origin (car (monk-test-repo-seed dir)))
           (dest (concat dir "out/conf"))
           (tool (concat dir "out/tool"))
           (policy (lambda (_m)
                     (monk-repo-file dest :checkout origin :path "etc/conf")
                     (monk-repo-file tool :checkout origin :path "bin/tool"))))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run dest)))
        (should (equal "level=2\n" (with-temp-buffer (insert-file-contents dest) (buffer-string))))
        (should (eq 'repaired (monk-test-status run tool)))
        (should (= #o755 (logand (file-modes tool) #o7777)))
        (should (string-match-p "checkout" (plist-get (plist-get (monk-result-changes (monk-test-result run dest)) :evidence) :source))))
      (should (eq 'kept (monk-test-status (monk-test-converge policy) dest)))
      ;; an edit on disk, not committed, is what deploys
      (with-temp-file (concat origin "/etc/conf") (insert "level=3\n"))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run dest)))
        (should (equal "level=3\n" (with-temp-buffer (insert-file-contents dest) (buffer-string)))))
      ;; a path that is a symlink or missing is an error naming it
      (let ((run (monk-test-converge (lambda (_m) (monk-repo-file (concat dir "out/l") :checkout origin :path "etc/link")))))
        (should (eq 'failed (monk-test-status run (concat dir "out/l"))))
        (should (string-match-p "etc/link is not a file" (monk-result-comment (monk-test-result run (concat dir "out/l")))))))))

(ert-deftest monk-test-repo-file-from-mirror ()
  "No checkout: a bare mirror under MONK_HOME is cloned once, fetched per run,
read with cat-file; a revision pins; the mirror follows new commits."
  (skip-unless (executable-find "git"))
  (require 'monk-repo)
  (monk-test-with-tmpdir dir
    (let* ((seed (monk-test-repo-seed dir))
           (origin (car seed)) (first (cdr seed))
           (home (concat dir "home/"))
           (process-environment (cons (concat monk-home-environment-variable "=" home) process-environment))
           (monk-repo-prefer-api t)
           (dest (concat dir "out/conf"))
           (pinned (concat dir "out/conf-v1"))
           (tool (concat dir "out/tool"))
           (policy (lambda (_m)
                     (monk-repo-file dest :repo origin :path "etc/conf")
                     (monk-repo-file pinned :repo origin :path "etc/conf" :rev first)
                     (monk-repo-file tool :repo origin :path "bin/tool" :rev "v2"))))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run dest)))
        (should (equal "level=2\n" (with-temp-buffer (insert-file-contents dest) (buffer-string))))
        (should (equal "level=1\n" (with-temp-buffer (insert-file-contents pinned) (buffer-string))))
        (should (= #o755 (logand (file-modes tool) #o7777)))
        ;; the mirror lives under MONK_HOME/repos, bare
        (let ((mirror (monk-repo-mirror-path origin)))
          (should (string-prefix-p (expand-file-name "repos" home) mirror))
          (should (file-directory-p mirror))
          (should (file-exists-p (expand-file-name "HEAD" mirror)))
          (should-not (file-directory-p (expand-file-name ".git" mirror)))))
      (should (eq 'kept (monk-test-status (monk-test-converge policy) dest)))
      ;; a new commit upstream reaches HEAD through the per-run fetch; the pin stays
      (let ((default-directory origin)
            (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                           "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                         process-environment)))
        (with-temp-file "etc/conf" (insert "level=4\n"))
        (call-process "git" nil nil nil "commit" "-q" "-am" "three"))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run dest)))
        (should (equal "level=4\n" (with-temp-buffer (insert-file-contents dest) (buffer-string))))
        (should (eq 'kept (monk-test-status run pinned))))
      ;; an unknown revision and a missing path fail with the reason
      (let* ((bad (concat dir "out/bad"))
             (run (monk-test-converge (lambda (_m)
                                        (monk-repo-file bad :repo origin :path "etc/conf" :rev "nope")
                                        (monk-repo-file (concat bad "2") :repo origin :path "etc/nothing")))))
        (should (eq 'failed (monk-test-status run bad)))
        (should (string-match-p "revision nope is not in" (monk-result-comment (monk-test-result run bad))))
        (should (string-match-p "etc/nothing is not a file" (monk-result-comment (monk-test-result run (concat bad "2")))))))))

(ert-deftest monk-test-repo-tree-mirrors-a-directory ()
  "A tree deploys every regular file under the path with git's modes, reports a
degree, and with :delete removes strangers; symlinks in the repo are skipped."
  (skip-unless (executable-find "git"))
  (require 'monk-repo)
  (monk-test-with-tmpdir dir
    (let* ((origin (car (monk-test-repo-seed dir)))
           (home (concat dir "home/"))
           (process-environment (cons (concat monk-home-environment-variable "=" home) process-environment))
           (dest (concat dir "deploy"))
           (policy (lambda (_m) (monk-repo-tree dest :repo origin :delete t))))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run dest)))
        (should (equal "wrote 3" (monk-result-comment (monk-test-result run dest))))
        (should (equal '("bin/tool" "etc/conf" "etc/other") (monk-repo--local-files dest)))
        (should (= #o755 (logand (file-modes (concat dest "/bin/tool")) #o7777)))
        (should (= #o644 (logand (file-modes (concat dest "/etc/conf")) #o7777)))
        (should-not (file-exists-p (concat dest "/etc/link"))))
      (should (eq 'kept (monk-test-status (monk-test-converge policy) dest)))
      ;; drift: one file edited, one stranger added, one mode wrong -> degree 3/4 wrong...
      (with-temp-file (concat dest "/etc/conf") (insert "edited\n"))
      (with-temp-file (concat dest "/etc/stranger") (insert "x\n"))
      (set-file-modes (concat dest "/bin/tool") #o644)
      (let* ((plan (let ((monk-log-level nil)) (monk-plan (monk-test-machine) policy)))
             (result (monk-test-result plan dest))
             (changes (monk-result-changes result)))
        (should (eq 'would-repair (monk-result-status result)))
        (should (equal '("etc/conf") (plist-get changes :write)))
        (should (equal '("bin/tool") (plist-get changes :mode)))
        (should (equal '("etc/stranger") (plist-get changes :delete)))
        ;; 4 files in scope (3 + stranger), 3 wrong
        (should (= 0.25 (plist-get changes :degree)))
        (should (= 2 (length (monk-diff-entries (monk-result-diff result))))))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run dest)))
        (should (equal "wrote 1, mode on 1, deleted 1" (monk-result-comment (monk-test-result run dest))))
        (should-not (file-exists-p (concat dest "/etc/stranger"))))
      ;; without :delete the stranger stays and a subtree path works
      (with-temp-file (concat dest "/etc/stranger") (insert "x\n"))
      (let ((run (monk-test-converge (lambda (_m) (monk-repo-tree (concat dir "etc-only") :repo origin :path "etc")))))
        (should (equal '("conf" "other") (monk-repo--local-files (concat dir "etc-only")))))
      (should (eq 'kept (monk-test-status (monk-test-converge (lambda (_m) (monk-repo-tree dest :repo origin))) dest)))
      (should (file-exists-p (concat dest "/etc/stranger"))))))

(defun monk-test-repo-fake-api (routes)
  "Return a stand-in for `url-retrieve-synchronously' answering ROUTES.
ROUTES is an alist of URL to (STATUS . BODY); an unknown URL is 404.
Records every URL asked in `monk-test-repo-api-calls'."
  (lambda (url &rest _)
    (push url monk-test-repo-api-calls)
    (let* ((hit (cdr (assoc url routes)))
           (status (if hit (car hit) 404))
           (body (if hit (cdr hit) "{\"message\":\"Not Found\"}"))
           (buffer (generate-new-buffer " *fake-http*")))
      (with-current-buffer buffer
        (set-buffer-multibyte nil)
        (insert (format "HTTP/1.1 %d X\r\nContent-Type: x\r\n\r\n" status))
        (insert (if (multibyte-string-p body) (encode-coding-string body 'utf-8) body))
        (setq-local url-http-response-status status))
      buffer)))

(defvar monk-test-repo-api-calls nil)

(ert-deftest monk-test-repo-file-from-github-api ()
  "A github.com URL reads through the contents API: one metadata call, one raw
call, a token header from auth-source when present, 404 as a clear error,
and no mirror is made."
  (require 'monk-repo)
  (monk-test-with-tmpdir dir
    (let* ((home (concat dir "home/"))
           (process-environment (cons (concat monk-home-environment-variable "=" home) process-environment))
           ;; the API is faked below the DNS probe: the test is about the
           ;; calls, so the host counts as on the network
           (monk-offline-policy 'fail)
           (monk-repo-prefer-api t)
           (monk-test-repo-api-calls nil)
           (headers-seen nil)
           (dest (concat dir "out/conf"))
           (tool (concat dir "out/tool"))
           (meta "https://api.github.com/repos/o/n/contents/etc/conf?ref=main")
           (routes `((,meta 200 . "{\"path\":\"etc/conf\",\"type\":\"file\",\"sha\":\"abc\"}")
                     ("https://api.github.com/repos/o/n/contents/etc/sub/deep?ref=main" 200 .
                      "{\"path\":\"etc/sub/deep\",\"type\":\"file\"}")
                     ("https://api.github.com/repos/o/n/contents/etc?ref=main" 200 .
                      "[{\"path\":\"etc/conf\",\"type\":\"file\"},{\"path\":\"etc/sub\",\"type\":\"dir\"},{\"path\":\"etc/lnk\",\"type\":\"symlink\"}]")
                     ("https://api.github.com/repos/o/n/contents/etc/sub?ref=main" 200 .
                      "[{\"path\":\"etc/sub/deep\",\"type\":\"file\"}]")
                     ("https://api.github.com/repos/o/n/contents/bin/tool?ref=v2" 200 .
                      "{\"path\":\"bin/tool\",\"type\":\"file\"}"))))
      ;; the same route answers metadata (JSON) and raw (bytes) by Accept header
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (url &rest rest)
                   (push url-request-extra-headers headers-seen)
                   (let ((raw (assoc "Accept" url-request-extra-headers)))
                     (funcall (monk-test-repo-fake-api
                               (if (and raw (string-match-p "raw" (cdr raw)))
                                   (append `((,meta 200 . "level=\303\251\n")
                                             ("https://api.github.com/repos/o/n/contents/etc/sub/deep?ref=main" 200 . "deep\n")
                                             ("https://api.github.com/repos/o/n/contents/bin/tool?ref=v2" 200 . "#!/bin/sh\n"))
                                           routes)
                                 routes))
                              url rest))))
                ((symbol-function 'monk-repo-api-token) (lambda (host) (and (equal host "github.com") "tok123"))))
        (let ((run (monk-test-converge
                    (lambda (_m)
                      (monk-repo-file dest :repo "git@github.com:o/n.git" :path "etc/conf" :rev "main")
                      (monk-repo-file tool :repo "https://github.com/o/n" :path "bin/tool" :rev "v2" :mode #o700)
                      (monk-repo-tree (concat dir "tree") :repo "https://github.com/o/n" :path "etc" :rev "main")))))
          (should (eq 'repaired (monk-test-status run dest)))
          ;; UTF-8 bytes decoded once, written once
          (should (equal "level=é\n" (with-temp-buffer (insert-file-contents dest) (buffer-string))))
          (should (= #o700 (logand (file-modes tool) #o7777)))
          (should (equal '("conf" "sub/deep") (monk-repo--local-files (concat dir "tree"))))
          (should (string-match-p "github API" (plist-get (plist-get (monk-result-changes (monk-test-result run dest)) :evidence) :source)))
          (should (seq-every-p (lambda (h) (equal "Bearer tok123" (cdr (assoc "Authorization" h)))) headers-seen))
          (should-not (file-directory-p (expand-file-name "repos" home))))
        ;; 404 names the path and the source
        (let ((run (monk-test-converge (lambda (_m) (monk-repo-file dest :repo "https://github.com/o/n" :path "etc/gone" :rev "main")))))
          (should (eq 'failed (monk-test-status run dest)))
          (should (string-match-p "etc/gone is not a file in https://github.com/o/n at main" (monk-result-comment (monk-test-result run dest)))))
        ;; a non-404 failure says so, with a hint when no token was found
        (cl-letf (((symbol-function 'monk-repo-api-token) #'ignore))
          ;; no token, same content: kept, and no Authorization header went out
          (setq headers-seen nil)
          (let ((run (monk-test-converge (lambda (_m) (monk-repo-file dest :repo "https://github.com/o/n" :path "etc/conf" :rev "main")))))
            (should (eq 'kept (monk-test-status run dest)))
            (should-not (seq-some (lambda (h) (assoc "Authorization" h)) headers-seen)))
          (let ((run (cl-letf (((symbol-function 'url-retrieve-synchronously)
                                (lambda (url &rest rest) (funcall (monk-test-repo-fake-api `((,meta 403 . "{}"))) url rest))))
                       (monk-test-converge (lambda (_m) (monk-repo-file dest :repo "https://github.com/o/n" :path "etc/conf" :rev "main"))))))
            (should (eq 'failed (monk-test-status run dest)))
            (should (string-match-p "HTTP 403 (no token" (monk-result-comment (monk-test-result run dest))))))))))

(ert-deftest monk-test-repo-api-routes-per-flavor ()
  "GitLab, Gitea, and Bitbucket routes: project encoding, file endpoints, and
the executable bit where the API reports it."
  (require 'monk-repo)
  (let ((monk-repo-api-hosts '(("gitlab.com" . gitlab) ("codeberg.org" . gitea) ("bitbucket.org" . bitbucket)))
        (monk-test-repo-api-calls nil))
    (cl-letf (((symbol-function 'monk-repo-api-token) #'ignore)
              ((symbol-function 'url-retrieve-synchronously)
               (monk-test-repo-fake-api
                '(("https://gitlab.com/api/v4/projects/g%2Fsub%2Fp/repository/tree?path=bin&ref=main&per_page=100" 200 .
                   "[{\"path\":\"bin/x\",\"type\":\"blob\",\"mode\":\"100755\"},{\"path\":\"bin/d\",\"type\":\"tree\",\"mode\":\"040000\"}]")
                  ("https://gitlab.com/api/v4/projects/g%2Fsub%2Fp/repository/tree?path=bin/d&ref=main&per_page=100" 200 . "[]")
                  ("https://gitlab.com/api/v4/projects/g%2Fsub%2Fp/repository/tree?path=bin/x&ref=main&per_page=100" 200 . "[]")
                  ("https://gitlab.com/api/v4/projects/g%2Fsub%2Fp/repository/files/bin%2Fx?ref=main" 200 .
                   "{\"file_name\":\"x\",\"execute_filemode\":true}")
                  ("https://gitlab.com/api/v4/projects/g%2Fsub%2Fp/repository/files/bin%2Fx/raw?ref=main" 200 . "gl\n")
                  ("https://codeberg.org/api/v1/repos/o/n/contents/f?ref=HEAD" 200 . "{\"path\":\"f\",\"type\":\"file\"}")
                  ("https://codeberg.org/api/v1/repos/o/n/raw/f?ref=HEAD" 200 . "gt\n")
                  ("https://api.bitbucket.org/2.0/repositories/o/n/src/HEAD/f?format=meta&pagelen=100" 200 .
                   "{\"path\":\"f\",\"type\":\"commit_file\",\"attributes\":[\"executable\"]}")
                  ("https://api.bitbucket.org/2.0/repositories/o/n/src/HEAD/f" 200 . "bb\n")))))
      (let ((gl (monk-repo-source nil "https://gitlab.com/g/sub/p.git"))
            (gt (monk-repo-source nil "git@codeberg.org:o/n.git"))
            (bb (monk-repo-source nil "https://bitbucket.org/o/n")))
        (should (equal '(("x" . t)) (monk-repo-source-files gl "bin" "main")))
        (should (equal (cons "gl\n" t) (monk-repo-source-blob gl "bin/x" "main")))
        (should (equal (cons "gt\n" nil) (monk-repo-source-blob gt "f" "HEAD")))
        (should (equal (cons "bb\n" t) (monk-repo-source-blob bb "f" "HEAD")))
        (should-not (monk-repo-source-blob gt "missing" "HEAD"))))))

;;;; Package helpers

(ert-deftest monk-test-osx-default-normalize ()
  (should (equal "1" (monk--osx-default-normalize 'bool t)))
  (should (equal "0" (monk--osx-default-normalize 'bool nil)))
  (should (equal "512" (monk--osx-default-normalize 'int 512)))
  (should (equal '("-bool" "false") (monk--osx-default-args 'bool nil)))
  (should (equal '("-array" "a" "b") (monk--osx-default-args 'array '("a" "b"))))
  (should (equal "(\n    a,\n    b\n)"
                 (monk--osx-default-clean (monk--osx-default-normalize 'array '("a" "b")))))
  (should-error (monk--osx-default-args 'bogus 1) :type 'monk-resource-error))

(ert-deftest monk-test-platform-resources-skip-off-platform ()
  "brew, apt, and defaults carry platform classes and skip elsewhere."
  (let ((run (monk-test-converge
              (lambda (_m)
                (monk-brew "b" '("jq"))
                (monk-brew-tap "x/y")
                (monk-osx-default "d" "k" 1 :type 'int)))))
    (should (= 3 (monk-run-count run 'skipped))))
  (let* ((darwin (monk-test-machine '((kernel . "Darwin") (os-family . "Darwin") (home . "/tmp"))))
         (monk-log-level nil)
         (run (monk-converge darwin (lambda (_m) (monk-apt "a" '("jq"))))))
    (should (= 1 (monk-run-count run 'skipped)))))

(ert-deftest monk-test-apt-check-parses-dpkg-output ()
  "Fake dpkg-query output through `monk-exec' and check the missing list."
  (let ((m (monk-test-machine))
        (r (monk-apt-resource :name "a" :packages '("jq" "curl" "nope"))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create :exit-code 1
                                   :output "jq installed\ncurl not-installed\n"))))
      (should (equal '("curl" "nope") (plist-get (monk-check r m) :install)))
      (should (< (abs (- (/ 1.0 3) (plist-get (monk-check r m) :degree))) 0.001)))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create :exit-code 0
                                   :output "jq installed\ncurl installed\nnope installed\n"))))
      (should-not (monk-check r m)))))

(defun monk-test-brew-info-json (formulae &optional casks)
  "Return brew info --json=v2 text.
FORMULAE are (NAME FULL ALIASES), CASKS are (TOKEN FULL OLD-TOKENS)."
  (json-serialize
   (list :formulae
         (vconcat (mapcar (lambda (f)
                            (list :name (nth 0 f) :full_name (nth 1 f)
                                  :aliases (vconcat (nth 2 f)) :oldnames []))
                          formulae))
         :casks
         (vconcat (mapcar (lambda (c)
                            (list :token (nth 0 c) :full_token (nth 1 c)
                                  :old_tokens (vconcat (nth 2 c))))
                          casks)))))

(defun monk-test-brew-fake-info (formulae &optional casks)
  "Return a fake `monk-exec' that answers brew info --installed from FORMULAE and CASKS."
  (lambda (_m _p &rest args)
    (should (equal '("info" "--json=v2" "--installed") args))
    (monk-exec-create :command args :exit-code 0
                      :output (monk-test-brew-info-json formulae casks))))

(ert-deftest monk-test-brew-check-handles-tapped-names ()
  (let ((m (monk-test-machine))
        (r (monk-brew-resource :name "b" :packages '("jq" "DimitarPetrov/stegify/stegify"))))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-brew-fake-info '(("jq" "jq" ()) ("stegify" "dimitarpetrov/stegify/stegify" ())))))
      (should-not (monk-check r m)))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-brew-fake-info '(("jq" "jq" ())))))
      (should (equal '(:install ("DimitarPetrov/stegify/stegify") :degree 0.5)
                     (monk-check r m))))))

(ert-deftest monk-test-brew-check-resolves-aliases-and-casks ()
  "rg is ripgrep, gpg1 is gnupg@1.4, swiftbar is a cask: none is missing.
Found live: all three installed on every pass and the run flapped."
  (let ((m (monk-test-machine))
        (r (monk-brew-resource :name "b" :packages '("rg" "gpg1" "swiftbar" "jq" "gone"))))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-brew-fake-info '(("ripgrep" "ripgrep" ("rg"))
                                           ("gnupg@1.4" "gnupg@1.4" ("gpg1"))
                                           ("jq" "jq" ()))
                                         '(("swiftbar" "swiftbar" ())))))
      (let ((changes (monk-check r m)))
        (should (equal '("gone") (plist-get changes :install)))
        (should (< (abs (- (plist-get changes :degree) 0.8)) 1e-9))))
    ;; the cask resource reads the same list
    (let ((c (monk-brew-resource :name "c" :packages '("swiftbar" "nocask") :cask t)))
      (cl-letf (((symbol-function 'monk-exec)
                 (monk-test-brew-fake-info nil '(("swiftbar" "swiftbar" ())))))
        (should (equal '("nocask") (plist-get (monk-check c m) :install)))))))

(ert-deftest monk-test-brew-check-falls-back-to-list ()
  "When brew info fails, brew list decides, without aliases."
  (let ((m (monk-test-machine))
        (r (monk-brew-resource :name "b" :packages '("rg" "jq")))
        (monk-log-level nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m _p &rest args)
                 (monk-exec-create :command args :exit-code 1 :output "Error: boom")))
              ((symbol-function 'monk-exec-lines)
               (lambda (_m _p &rest args)
                 (if (member "--formula" args) '("ripgrep" "jq") nil))))
      (should (equal '("rg") (plist-get (monk-check r m) :install))))))

(ert-deftest monk-test-brew-check-skips-orphaned-kegs ()
  "An installed keg brew has no formula for (mobile-shell after its rename to
mosh) makes `brew info --installed' fail as a whole.  Monk reads the rest
by name, keeps the aliases, names the orphan and the uninstall command."
  (let ((m (monk-test-machine))
        (r (monk-brew-resource :name "b" :packages '("rg" "mosh" "jq")))
        (monk-log-level 'warn)
        (calls nil) (warned nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m _p &rest args)
                 (push args calls)
                 (cond
                  ((equal args '("info" "--json=v2" "--installed"))
                   (monk-exec-create :command args :exit-code 1
                                     :output "Error: No available formula with the name \"mobile-shell\"."))
                  ((and (equal (car args) "info") (member "--formula" args) (not (member "mobile-shell" args)))
                   (monk-exec-create :command args :exit-code 0
                                     :output "{\"formulae\":[{\"name\":\"ripgrep\",\"full_name\":\"ripgrep\",\"aliases\":[\"rg\"],\"oldnames\":[]},{\"name\":\"mosh\",\"full_name\":\"mosh\",\"aliases\":[],\"oldnames\":[\"mobile-shell\"]}],\"casks\":[]}"))
                  (t (monk-exec-create :command args :exit-code 1 :output "unexpected")))))
              ((symbol-function 'monk-exec-lines)
               (lambda (_m _p &rest args)
                 (if (member "--formula" args) '("ripgrep" "mosh" "mobile-shell") nil)))
              ((symbol-function 'monk-log)
               (lambda (_level fmt &rest args) (push (apply #'format fmt args) warned))))
      ;; rg resolved through its alias, mosh present, jq missing
      (should (equal '("jq") (plist-get (monk-check r m) :install)))
      (should (seq-find (lambda (w) (string-match-p "no formula for installed keg mobile-shell" w)) warned))
      (should (seq-find (lambda (w) (string-match-p "brew uninstall --force --ignore-dependencies mobile-shell" w)) warned))
      ;; the retry asked by name, without the orphan
      (should (seq-find (lambda (c) (and (equal (car c) "info") (member "ripgrep" c) (not (member "mobile-shell" c))))
                        calls)))))

(ert-deftest monk-test-fact-probe-order ()
  "A new probe runs after the existing ones; re-registering keeps the slot."
  (let ((monk-fact-probes (copy-alist monk-fact-probes)))
    (monk-register-fact-probe 'zzz (lambda (_m) '((z . 1))))
    (should (eq 'zzz (car (car (last monk-fact-probes)))))
    (should (eq 'uname (car (car monk-fact-probes))))
    (monk-register-fact-probe 'uname #'ignore)
    (should (eq 'uname (car (car monk-fact-probes))))
    (should (eq #'ignore (alist-get 'uname monk-fact-probes)))))

(ert-deftest monk-test-ui-rerun-repeats-a-plan ()
  "g in a plan buffer plans again and shows the new result."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m) (monk-directory (concat dir "d"))))
           (m (monk-test-machine))
           (monk-log-level nil)
           (plan (monk-plan m policy))
           (shown nil))
      (should (= 1 (monk-run-count plan monk-status-would-repair)))
      (with-temp-buffer
        (monk-ui-mode)
        (setq monk-ui--run plan)
        (cl-letf (((symbol-function 'monk-run-report) (lambda (run &rest _) (setq shown run))))
          (make-directory (concat dir "d"))
          (monk-ui-rerun))
        (should shown)
        (should (monk-run-dry-run shown))
        (should (= 0 (monk-run-count shown monk-status-would-repair)))
        (should (= 1 (monk-run-count shown monk-status-kept)))))))

(defconst monk-test-brew-untrusted-output
  "Error: Refusing to load formula dimitarpetrov/stegify/stegify from untrusted tap dimitarpetrov/stegify.
Run `brew trust --formula dimitarpetrov/stegify/stegify` or `brew trust dimitarpetrov/stegify` to trust it."
  "What brew install prints for a tap that was never trusted.")

(defun monk-test-fake-brew (script)
  "Return a fake `monk-exec' that answers from SCRIPT and logs calls.
SCRIPT maps the first brew argument to a list of (EXIT-CODE OUTPUT)
answers, consumed in order.  The log is stored in the symbol property
`calls' of `monk-test-fake-brew'."
  (put 'monk-test-fake-brew 'calls nil)
  (put 'monk-test-fake-brew 'timeouts nil)
  (lambda (_m program &rest args)
    ;; the log keeps the words; :timeout goes to its own property
    (when (plist-member args :timeout)
      (push (cons (car args) (plist-get args :timeout)) (get 'monk-test-fake-brew 'timeouts)))
    (setq args (seq-take-while (lambda (a) (not (keywordp a))) args))
    (push (cons program args) (get 'monk-test-fake-brew 'calls))
    (let* ((answers (assoc (car args) script))
           (answer (or (cadr answers) '(0 ""))))
      (when (cddr answers) (setcdr answers (cddr answers)))
      (monk-exec-create :command (cons program args)
                        :exit-code (car answer) :output (cadr answer)))))

(ert-deftest monk-test-brew-install-trusts-tap-and-retries ()
  "An untrusted-tap refusal runs brew trust once, then installs."
  (let* ((m (monk-test-machine))
         (r (monk-brew-resource :name "b" :packages '("DimitarPetrov/stegify/stegify")))
         (script (list (list "install" (list 1 monk-test-brew-untrusted-output) '(0 "ok"))
                       (list "trust" '(0 "")))))
    (cl-letf (((symbol-function 'monk-exec) (monk-test-fake-brew script)))
      (should (equal "installed DimitarPetrov/stegify/stegify (after brew trust dimitarpetrov/stegify)"
                     (monk-repair r m '(:install ("DimitarPetrov/stegify/stegify")))))
      (should (equal '(("brew" "install" "DimitarPetrov/stegify/stegify")
                       ("brew" "trust" "dimitarpetrov/stegify")
                       ("brew" "install" "DimitarPetrov/stegify/stegify"))
                     (reverse (get 'monk-test-fake-brew 'calls))))
      ;; an install may build from source: no timeout by default
      (should (equal '(("install" . nil) ("install" . nil))
                     (reverse (get 'monk-test-fake-brew 'timeouts))))
      (let ((monk-brew-build-timeout 7200))
        (monk-repair r m '(:install ("DimitarPetrov/stegify/stegify")))
        (should (equal 7200 (cdar (get 'monk-test-fake-brew 'timeouts))))))))

(ert-deftest monk-test-brew-install-other-failure-propagates ()
  "A failure that is not an untrusted tap signals without a retry."
  (let* ((m (monk-test-machine))
         (r (monk-brew-resource :name "b" :packages '("nope")))
         (script (list (list "install" '(1 "Error: No available formula with the name \"nope\".")))))
    (cl-letf (((symbol-function 'monk-exec) (monk-test-fake-brew script)))
      (should-error (monk-repair r m '(:install ("nope"))) :type 'monk-exec-error)
      (should (= 1 (length (get 'monk-test-fake-brew 'calls)))))))

(ert-deftest monk-test-brew-install-trust-unsupported-propagates ()
  "When brew trust itself fails (old Homebrew), the original error signals."
  (let* ((m (monk-test-machine))
         (r (monk-brew-resource :name "b" :packages '("x/y/z")))
         (script (list (list "install" (list 1 monk-test-brew-untrusted-output))
                       (list "trust" '(1 "Error: Unknown command: trust")))))
    (cl-letf (((symbol-function 'monk-exec) (monk-test-fake-brew script)))
      (let ((err (should-error (monk-repair r m '(:install ("x/y/z"))) :type 'monk-exec-error)))
        (should (string-match-p "untrusted tap" (format "%s" (car (last err))))))
      (should (= 2 (length (get 'monk-test-fake-brew 'calls)))))))

(ert-deftest monk-test-brew-tap-trusts-after-tapping ()
  "Tapping also trusts; the comment says which happened."
  (let ((m (monk-test-machine))
        (r (monk-brew-tap-resource :name "a/b")))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-fake-brew (list (list "tap" '(0 "")) (list "trust" '(0 ""))))))
      (should (equal "tapped and trusted" (monk-repair r m '(:tap "a/b"))))
      (should (equal '(("brew" "tap" "a/b") ("brew" "trust" "a/b"))
                     (reverse (get 'monk-test-fake-brew 'calls)))))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-fake-brew (list (list "tap" '(0 ""))
                                          (list "trust" '(1 "Error: Unknown command: trust"))))))
      (should (equal "tapped" (monk-repair r m '(:tap "a/b")))))))

;;;; Package managers: one protocol, eight subclasses

(defun monk-test-fake-package-manager (answers)
  "Return a fake `monk-exec' that answers from ANSWERS and logs every call.
ANSWERS is an alist of (WORDS . OUTPUT): a call whose leading words
\(program and arguments, keywords dropped) start with WORDS gets
OUTPUT with exit 0; the longest match wins; an unknown call gets exit
0 and no output.  The log is the symbol property `calls' of
`monk-test-fake-package-manager', newest first, each entry the words
followed by the :sudo value when it was given."
  (put 'monk-test-fake-package-manager 'calls nil)
  (lambda (_m program &rest args)
    (let* ((sudo (plist-get (seq-drop-while (lambda (a) (not (keywordp a))) args) :sudo))
           (words (cons program (seq-take-while (lambda (a) (not (keywordp a))) args)))
           (hit (car (seq-sort-by (lambda (a) (length (car a))) #'>
                                  (seq-filter (lambda (a) (equal (car a) (seq-take words (length (car a)))))
                                              answers)))))
      (push (if sudo (append words (list :sudo t)) words)
            (get 'monk-test-fake-package-manager 'calls))
      (monk-exec-create :command words :exit-code 0 :output (or (cdr hit) "")))))

(defun monk-test-package-calls ()
  "Return the fake package manager's calls, oldest first."
  (reverse (get 'monk-test-fake-package-manager 'calls)))

(defconst monk-test-package-managers
  ;; CLASS, ANSWERS: installed a and c (c outdated), b missing, a held;
  ;; then the expected words of install, upgrade, remove, hold, unhold
  `((monk-apt-resource
     ((("dpkg-query") . "a installed\nc installed\nz not-installed\n")
      (("apt-get" "-s" "upgrade") . "Reading...\nInst c [1.0] (2.0 Debian:stable)\nConf c\n")
      (("apt-mark" "showhold") . "a\n"))
     ("apt-get" "install" "-y" "-q" "b") ("apt-get" "install" "--only-upgrade" "-y" "-q" "c")
     ("apt-get" "remove" "-y" "-q" "a") ("apt-mark" "hold" "c") ("apt-mark" "unhold" "a"))
    (monk-dnf-resource
     ((("dnf" "repoquery") . "a\nc\n")
      (("dnf" "check-update") . "\nc.x86_64   2.0-1.fc40   updates\nObsoleting Packages\n")
      (("dnf" "versionlock" "list") . "a-0:1.0-1.fc40.*\n"))
     ("dnf" "install" "-y" "-q" "b") ("dnf" "upgrade" "-y" "-q" "c")
     ("dnf" "remove" "-y" "-q" "a") ("dnf" "versionlock" "add" "c") ("dnf" "versionlock" "delete" "a"))
    (monk-yum-resource
     ((("yum" "list" "installed") . "Installed Packages\na.x86_64  1.0  @base\nc.noarch  1.0  @base\n")
      (("yum" "check-update") . "\nc.noarch  2.0  updates\n"))
     ("yum" "install" "-y" "-q" "b") ("yum" "update" "-y" "-q" "c") ("yum" "remove" "-y" "-q" "a") nil nil)
    (monk-pacman-resource
     ((("pacman" "-Qq") . "a\nc\n") (("pacman" "-Qu") . "c 1.0 -> 2.0\n"))
     ("pacman" "-S" "--noconfirm" "--needed" "b") ("pacman" "-S" "--noconfirm" "c")
     ("pacman" "-R" "--noconfirm" "a") nil nil)
    (monk-zypper-resource
     ((("zypper" "--quiet" "search") . "S | Name | Summary | Type\n--+------+---------+--------\ni | a    | A       | package\ni | c    | C       | package\n")
      (("zypper" "--quiet" "list-updates") . "S | Repository | Name | Current | Available | Arch\n--+------------+------+---------+-----------+-------\nv | main       | c    | 1.0     | 2.0       | x86_64\n")
      (("zypper" "--quiet" "locks") . "# | Name | Type    | Repository\n--+------+---------+-----------\n1 | a    | package | (any)\n"))
     ("zypper" "--non-interactive" "install" "b") ("zypper" "--non-interactive" "update" "c")
     ("zypper" "--non-interactive" "remove" "a") ("zypper" "--non-interactive" "addlock" "c")
     ("zypper" "--non-interactive" "removelock" "a"))
    (monk-apk-resource
     ((("apk" "info") . "a\nc\n") (("apk" "version" "-l" "<") . "Installed:   Available:\nc-1.0-r0  < 2.0-r0\n"))
     ("apk" "add" "-q" "b") ("apk" "upgrade" "-q" "c") ("apk" "del" "-q" "a") nil nil)
    (monk-pkg-resource
     ((("pkg" "query") . "a\nc\n") (("pkg" "version" "-l" "<") . "c-1.0_2  <\n")
      (("pkg" "query" "-e") . "a\n"))
     ("pkg" "install" "-y" "-q" "b") ("pkg" "upgrade" "-y" "-q" "c") ("pkg" "delete" "-y" "-q" "a")
     ("pkg" "lock" "-y" "c") ("pkg" "unlock" "-y" "a")))
  "Per manager: the class, fake answers, and the five expected command lines.")

(ert-deftest monk-test-package-managers-check-and-repair ()
  "Every manager answers the protocol: installed, outdated, and held names
from its own output; present, latest, absent, and hold through its own
verbs; the commands run with sudo and the installed cache clears."
  (let ((m (monk-test-machine)))
    (pcase-dolist (`(,class ,answers ,install ,upgrade ,remove ,hold ,unhold) monk-test-package-managers)
      (ert-info ((format "%s" class))
        (cl-letf (((symbol-function 'monk-exec) (monk-test-fake-package-manager answers)))
          ;; present: b is missing, the rest is there
          (let ((r (funcall class :name "set" :packages '("a" "b" "c"))))
            (should (equal '(:install ("b")) (seq-take (monk-check r m) 2)))
            (should (< (abs (- (/ 2.0 3) (plist-get (monk-check r m) :degree))) 1e-9))
            (should (equal "installed b" (monk-repair r m (monk-check r m))))
            (should (equal (append install '(:sudo t)) (car (last (monk-test-package-calls))))))
          ;; latest: c has an update
          (let* ((r (funcall class :name "set" :packages '("a" "c") :state 'latest))
                 (changes (monk-check r m)))
            (should (equal '("c") (plist-get changes :upgrade)))
            (should-not (plist-get changes :install))
            (should (equal "upgraded c" (monk-repair r m changes)))
            (should (equal (append upgrade '(:sudo t)) (car (last (monk-test-package-calls))))))
          ;; absent: a is there, b is not
          (let* ((r (funcall class :name "set" :packages '("a" "b") :state 'absent))
                 (changes (monk-check r m)))
            (should (equal '("a") (plist-get changes :remove)))
            (should (equal "removed a" (monk-repair r m changes)))
            (should (equal (append remove '(:sudo t)) (car (last (monk-test-package-calls))))))
          ;; hold: a is held, c is not
          (let ((r (funcall class :name "set" :packages '("a" "c") :hold t))
                (monk-log-level nil))
            (if (null hold)
                ;; no holds in this manager: nothing to do and no error
                (should-not (monk-check r m))
              (should (equal '("c") (plist-get (monk-check r m) :hold)))
              (should (equal "held c" (monk-repair r m (monk-check r m))))
              (should (equal (append hold '(:sudo t)) (car (last (monk-test-package-calls)))))))
          (when unhold
            (let ((r (funcall class :name "set" :packages '("a" "c") :hold 'release)))
              (should (equal '("a") (plist-get (monk-check r m) :unhold)))
              (should (equal "released a" (monk-repair r m (monk-check r m))))
              (should (equal (append unhold '(:sudo t)) (car (last (monk-test-package-calls)))))))
          ;; nothing wrong: no changes
          (should-not (monk-check (funcall class :name "set" :packages '("a" "c")) m)))))))

(ert-deftest monk-test-package-installed-names-cached-per-run-and-cleared-by-repair ()
  "The installed list is read once per run per manager class; a repair
forgets it so the next pass asks again."
  (let ((m (monk-test-machine))
        (monk-log-level nil)
        (monk-apt-update nil)
        ;; the pending-updates check after the run asks the manager
        ;; two more things; this test counts the resource's own calls
        (monk-updates-sources nil))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-fake-package-manager '((("dpkg-query") . "a installed\n")))))
      (let ((run (monk-converge m (lambda (_m)
                                    (monk-apt "one" '("a") :classes nil)
                                    (monk-apt "two" '("a") :classes nil :require '("one"))
                                    (monk-dnf "three" '("a") :classes nil :require '("two")))
                               :passes 1)))
        (should (eq 'kept (monk-test-status run "one")))
        (should (eq 'kept (monk-test-status run "two")))
        ;; one dpkg-query for both apt sets; dnf reads its own list once
        ;; and installs, since the fake answers nothing for repoquery
        (should (= 1 (seq-count (lambda (c) (equal "dpkg-query" (car c))) (monk-test-package-calls))))
        (should (equal '(("dnf" "repoquery" "--installed" "--qf" "%{name}")
                         ("dnf" "install" "-y" "-q" "a" :sudo t))
                       (seq-filter (lambda (c) (equal "dnf" (car c))) (monk-test-package-calls))))
        (should (eq 'repaired (monk-test-status run "three")))))
    ;; a repair clears the cache: the second pass reads again
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-fake-package-manager '((("dpkg-query") . "a installed\n")))))
      (monk-converge m (lambda (_m) (monk-apt "one" '("a" "b") :classes nil)) :passes 2)
      (should (= 2 (seq-count (lambda (c) (equal "dpkg-query" (car c))) (monk-test-package-calls)))))))

(ert-deftest monk-test-package-unsupported-state-and-unknown-operation ()
  "A manager that cannot do an operation fails the resource with a reason
instead of running something else; an unknown state is an error."
  (let ((m (monk-test-machine)))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-fake-package-manager '((("pacman" "-Qq") . "a\n")))))
      (let ((err (should-error (monk-repair (monk-pacman-resource :name "p" :packages '("a") :hold t)
                                            m '(:hold ("a")))
                               :type 'monk-resource-error)))
        (should (string-match-p "cannot hold" (cadr err))))
      (should-error (monk-check (monk-pacman-resource :name "p" :packages '("a") :state 'newest) m)
                    :type 'monk-resource-error))))

(ert-deftest monk-test-brew-state-latest-absent-and-pin ()
  "Brew answers the shared protocol: outdated through `brew outdated',
holds through pin and unpin, casks through --cask, and removal through
uninstall; a cask set cannot be pinned."
  (let ((m (monk-test-machine))
        (answers `((("brew" "info" "--json=v2" "--installed")
                    . ,(monk-test-brew-info-json '(("jq" "jq" ()) ("ripgrep" "ripgrep" ("rg"))) '(("swiftbar" "swiftbar" ()))))
                   (("brew" "outdated" "--quiet" "--formula") . "jq\n")
                   (("brew" "outdated" "--quiet" "--cask") . "swiftbar\n")
                   (("brew" "list" "--pinned") . "ripgrep\n"))))
    (cl-letf (((symbol-function 'monk-exec) (monk-test-fake-package-manager answers)))
      (let ((r (monk-brew-resource :name "b" :packages '("jq" "rg" "fd") :state 'latest :hold t)))
        (let ((changes (monk-check r m)))
          (should (equal '("fd") (plist-get changes :install)))
          (should (equal '("jq") (plist-get changes :upgrade)))
          ;; rg is installed as ripgrep and pinned under that name: brew
          ;; pin lists the formula name, so the alias reads as not held
          (should (equal '("jq" "rg") (plist-get changes :hold)))
          (should (equal "installed fd; upgraded jq; held jq rg" (monk-repair r m changes)))
          (should (equal '(("brew" "install" "fd") ("brew" "upgrade" "jq") ("brew" "pin" "jq" "rg"))
                         (last (monk-test-package-calls) 3)))))
      (let ((c (monk-brew-resource :name "c" :packages '("swiftbar") :cask t :state 'latest)))
        (should (equal '("swiftbar") (plist-get (monk-check c m) :upgrade)))
        (monk-repair c m (monk-check c m))
        (should (equal '("brew" "upgrade" "--cask" "swiftbar") (car (last (monk-test-package-calls))))))
      (let ((a (monk-brew-resource :name "a" :packages '("jq" "nothere") :state 'absent)))
        (should (equal '("jq") (plist-get (monk-check a m) :remove)))
        (should (equal "removed jq" (monk-repair a m (monk-check a m))))
        (should (equal '("brew" "uninstall" "jq") (car (last (monk-test-package-calls))))))
      (should-error (monk-repair (monk-brew-resource :name "c" :packages '("swiftbar") :cask t :hold t)
                                 m '(:hold ("swiftbar")))
                    :type 'monk-resource-error))))

(ert-deftest monk-test-package-aggregates-by-class-state-and-hold ()
  "Package sets merge when class, state, and hold agree, and the merged
repair splits back per member; different states stay apart."
  (let ((m (monk-test-machine))
        (monk-log-level nil)
        (monk-apt-update nil))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-fake-package-manager '((("dpkg-query") . "a installed\nx installed\n")
                                                 (("apt-mark" "showhold") . "")))))
      (let ((run (monk-converge m (lambda (_m)
                                    (monk-apt "one" '("a" "b") :classes nil)
                                    (monk-apt "two" '("c") :classes nil)
                                    (monk-apt "gone" '("x") :classes nil :state 'absent)
                                    (monk-apt "held" '("a") :classes nil :hold t))
                               :passes 1))
            (installs (seq-filter (lambda (c) (member "install" c)) (monk-test-package-calls))))
        ;; one install for one+two; gone and held are their own commands
        (should (= 1 (length installs)))
        (should (equal '("b" "c") (sort (seq-filter (lambda (w) (member w '("a" "b" "c"))) (car installs)) #'string<)))
        (should (equal '(:install ("b") :degree 0.5) (monk-result-changes (monk-test-result run "one"))))
        (should (equal '(:install ("c") :degree 0.0) (monk-result-changes (monk-test-result run "two"))))
        (should (string-match-p "aggregated with 1 other" (monk-result-comment (monk-test-result run "two"))))
        (should (eq 'repaired (monk-test-status run "gone")))
        (should (equal '("apt-get" "remove" "-y" "-q" "x" :sudo t)
                       (seq-find (lambda (c) (member "remove" c)) (monk-test-package-calls))))
        (should (eq 'repaired (monk-test-status run "held")))
        (should (equal '("apt-mark" "hold" "a" :sudo t)
                       (seq-find (lambda (c) (member "hold" c)) (monk-test-package-calls))))))))

(ert-deftest monk-test-package-names-for-and-dispatch ()
  "`monk-package' picks the subclass from pkg-mgr and spells each name as
that manager does; `:MANAGER nil' drops the package there, and a set with
no names left or no manager is an unsupported placeholder."
  (let* ((specs '("jq" ("ripgrep" :brew "rg" :apt "ripgrep") ("fd" :apt "fd-find" :pacman nil) ("mas" :apt nil :dnf nil)))
         (policy (lambda (_m) (monk-package "tools" specs :cask nil)))
         (compile-with (lambda (manager)
                         (monk-compile (monk-test-machine (append (list (cons 'pkg-mgr manager)) monk-test-fake-facts))
                                       policy))))
    (should (equal '("jq" "rg" "fd" "mas") (monk-package-names-for specs "homebrew")))
    (should (equal '("jq" "ripgrep" "fd-find") (monk-package-names-for specs "apt")))
    (should (equal '("jq" "ripgrep" "mas") (monk-package-names-for specs "pacman")))
    (should (equal '("jq" "ripgrep" "fd" "mas") (monk-package-names-for specs "zypper")))
    (should-error (monk-package-names-for '((42)) "apt") :type 'monk-argument-error)
    (pcase-dolist (`(,manager ,class ,names)
                   '(("homebrew" monk-brew-resource ("jq" "rg" "fd" "mas"))
                     ("apt" monk-apt-resource ("jq" "ripgrep" "fd-find"))
                     ("dnf" monk-dnf-resource ("jq" "ripgrep" "fd"))
                     ("yum" monk-yum-resource ("jq" "ripgrep" "fd" "mas"))
                     ("pacman" monk-pacman-resource ("jq" "ripgrep" "mas"))
                     ("zypper" monk-zypper-resource ("jq" "ripgrep" "fd" "mas"))
                     ("apk" monk-apk-resource ("jq" "ripgrep" "fd" "mas"))
                     ("pkg" monk-pkg-resource ("jq" "ripgrep" "fd" "mas"))))
      (let ((r (car (funcall compile-with manager))))
        (should (eq class (eieio-object-class-name r)))
        (should (equal names (oref r packages)))
        (should (eq 'present (oref r state)))))
    ;; no manager, or nothing named for it
    (let ((r (car (funcall compile-with nil))))
      (should (eq 'monk-unsupported-resource (eieio-object-class-name r)))
      (should (string-match-p "no supported package manager" (oref r reason))))
    (let ((r (car (monk-compile (monk-test-machine (append '((pkg-mgr . "apt")) monk-test-fake-facts))
                                (lambda (_m) (monk-package "mac-only" '(("mas" :apt nil))))))))
      (should (eq 'monk-unsupported-resource (eieio-object-class-name r)))
      (should (string-match-p "none of the packages are named for apt" (oref r reason))))
    ;; state, hold, and cask reach the subclass; cask only brew
    (let ((mac (car (monk-compile (monk-test-machine (append '((pkg-mgr . "homebrew")) monk-test-fake-facts))
                                  (lambda (_m) (monk-package "p" '("x") :state 'latest :hold t :cask t)))))
          (deb (car (monk-compile (monk-test-machine (append '((pkg-mgr . "apt")) monk-test-fake-facts))
                                  (lambda (_m) (monk-package "p" '("x") :state 'latest :hold t :cask t))))))
      (should (eq t (oref mac cask)))
      (should (eq 'latest (oref mac state)))
      (should (eq t (oref deb hold)))
      (should (eq 'latest (oref deb state))))))

(ert-deftest monk-test-package-resources-run-one-at-a-time ()
  "Every package manager class is held to one resource at a time on a
machine, whatever `monk-parallel-class-limits' lists by type name."
  (let ((m (monk-test-machine))
        (monk-parallel-class-limits nil)
        (monk-parallel-jobs 8))
    (dolist (class '(monk-brew-resource monk-apt-resource monk-dnf-resource monk-yum-resource
                     monk-pacman-resource monk-zypper-resource monk-apk-resource monk-pkg-resource))
      (should (= 1 (monk-parallel-limit (funcall class :name "p" :packages '("a")) m))))
    (should (= 8 (monk-parallel-limit (monk-directory-resource :name "/tmp/x") m)))))

;;;; Inventory

(defconst monk-test-inventory
  '(world
    :vars ((observer . nil) (tier . "base"))
    :children
    ((home
      :vars ((mine . t))
      :children
      ((macs
        :vars ((tier . "mac"))
        :hosts
        ((foxy :vars ((home_leader . t)))
         (moi :address "moi.local" :user "tzz")))
       (unix
        :hosts
        ((kamen :address "kamen.local" :port 22)))))
     (work
      :vars ((mine . nil))
      :hosts
      ((laptop))))))

(ert-deftest monk-test-inventory-define-and-merge ()
  (let ((machines (monk-inventory-define monk-test-inventory)))
    (should (= 4 (length machines)))
    (let ((foxy (monk-inventory-find 'foxy))
          (kamen (monk-inventory-find "kamen"))
          (laptop (monk-inventory-find 'laptop)))
      (should (monk-machine-local-p foxy))
      (should (equal "mac" (monk-machine-var foxy 'tier)))
      (should (eq t (monk-machine-var foxy 'mine)))
      (should (eq t (monk-machine-var foxy 'home_leader)))
      (should (equal '(macs home world) (oref foxy groups)))
      (should (equal "kamen.local" (oref kamen address)))
      (should (equal "base" (monk-machine-var kamen 'tier)))
      (should (eq nil (monk-machine-var laptop 'mine)))
      (should (equal 'missing (monk-machine-var laptop 'nothing 'missing))))))

(ert-deftest monk-test-inventory-select ()
  (monk-inventory-define monk-test-inventory)
  (should (equal '("foxy") (mapcar (lambda (m) (oref m name)) (monk-inventory-select 'foxy))))
  (should (equal '("foxy" "moi") (mapcar (lambda (m) (oref m name)) (monk-inventory-select 'macs))))
  (should (= 3 (length (monk-inventory-select 'home))))
  (should (= 4 (length (monk-inventory-select 'world))))
  (should (= 3 (length (monk-inventory-select '(macs kamen foxy)))))
  (should-error (monk-inventory-select 'nobody) :type 'monk-inventory-error)
  (cl-letf (((symbol-function 'system-name) (lambda () "kamen.local")))
    (should (equal "kamen" (oref (car (monk-inventory-select 'self)) name))))
  ;; macOS reports the host name in upper case.
  (cl-letf (((symbol-function 'system-name) (lambda () "KAMEN.local")))
    (should (equal "kamen" (oref (car (monk-inventory-select 'self)) name))))
  (should (equal "foxy" (oref (monk-inventory-find "FOXY") name)))
  (cl-letf (((symbol-function 'system-name) (lambda () "stranger")))
    (should-error (monk-inventory-select 'self) :type 'monk-inventory-error)))

(ert-deftest monk-test-inventory-classes-from-vars ()
  (monk-inventory-define monk-test-inventory)
  (let ((foxy (monk-inventory-find 'foxy)))
    (oset foxy facts monk-test-fake-facts)
    (oset foxy classes (monk-hard-classes foxy))
    (should (monk-class-p foxy 'mine))
    (should (monk-class-p foxy 'home_leader))
    (should (monk-class-p foxy 'macs))
    (should-not (monk-class-p foxy 'observer))))

(ert-deftest monk-test-inventory-rejects-duplicates ()
  (should-error (monk-inventory-define '(root :hosts ((a) (a)))) :type 'monk-inventory-error)
  (should-error (monk-inventory-define '("root" :hosts ((a)))) :type 'monk-inventory-error))

(defconst monk-test-inventory-tree
  '(world :vars ((observer . nil))
          :children ((home :vars ((mine . t))
                           :children ((macs :hosts ((foxy :vars ((home_leader . t)))
                                                    (moi :address "moi.local")))
                                      (unix :hosts ((kamen :address "kamen.local" :user "pi")))))))
  "A small tree for the file and editor tests.")

(ert-deftest monk-test-inventory-file-round-trip ()
  "The tree saves to the inventory file, prints readably, and loads back the same."
  (monk-test-with-tmpdir dir
    (let ((process-environment (cons (concat monk-home-environment-variable "=" dir) process-environment))
          (monk-inventory-path nil) (monk-inventory nil) (monk-inventory-tree nil)
          (monk-inventory-tree-file nil) (monk-log-level nil))
      ;; no file yet: load says so and returns nil
      (should-not (monk-inventory-load))
      (monk-inventory-define monk-test-inventory-tree "code.el")
      (should (equal "code.el" monk-inventory-tree-file))
      (let ((file (monk-inventory-save)))
        (should (equal (expand-file-name "inventory.el" dir) file))
        (should (equal file monk-inventory-tree-file))
        (should (equal (cons file "foxy") (oref (monk-inventory-find 'foxy) origin)))
        ;; one host per line, groups indented under their parent
        (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
          (should (string-match-p "^   ((macs\n     :hosts\n     ((foxy :vars ((home_leader \\. t)))\n      (moi :address \"moi.local\")))" text))
          (should (string-match-p "mode: lisp-data" text))))
      (setq monk-inventory nil monk-inventory-tree nil)
      (should (= 3 (length (monk-inventory-load))))
      (should (equal monk-test-inventory-tree monk-inventory-tree))
      (should (equal '(unix home world) (oref (monk-inventory-find 'kamen) groups)))
      ;; migrate refuses once the file exists
      (should-error (monk-inventory-migrate) :type 'user-error))))

(ert-deftest monk-test-inventory-json-directory ()
  "A directory of JSON fragments is the inventory: Ansible's shape, read with
core json; written back by Monk for its own files, a new host as HOST.json."
  (monk-test-with-tmpdir dir
    (let ((inv (concat dir "inventory.d/"))
          (monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil)
          (monk-inventory-origins nil) (monk-inventory-derived nil) (monk-log-level nil))
      (make-directory inv)
      (with-temp-file (concat inv "world.json")
        (insert "{\"world\": {\"vars\": {\"observer\": false},\n  \"children\": {\"home\": {\"vars\": {\"mine\": true}, \"children\": {\"macs\": {}, \"unix\": {}}}}}}\n"))
      (with-temp-file (concat inv "home.json")
        (insert "{\"macs\": {\"hosts\": {\"foxy\": {\"home_leader\": true}, \"boxy\": {}, \"moi\": {\"ansible_host\": \"moi.local\", \"monk_method\": \"rpc\"}}},\n"
                " \"unix\": {\"hosts\": {\"kamen\": {\"ansible_host\": \"kamen.local\", \"ansible_user\": \"pi\", \"ansible_port\": 2222}}}}\n"))
      (let ((monk-inventory-path inv))
        (should (= 4 (length (monk-inventory-load))))
        (let ((kamen (monk-inventory-find 'kamen)) (moi (monk-inventory-find 'moi)) (foxy (monk-inventory-find 'foxy)))
          (should (equal "kamen.local" (oref kamen address)))
          (should (equal "pi" (oref kamen user)))
          (should (equal 2222 (oref kamen port)))
          (should (equal "rpc" (oref moi method)))
          (should (equal '(unix home world) (oref kamen groups)))
          (should (eq t (cdr (assq 'home_leader (oref foxy vars)))))
          (should (eq nil (cdr (assq 'observer (oref foxy vars)))))
          (should (string-suffix-p "home.json" (car (oref kamen origin)))))
        ;; a new host: its own .json with the _monk marker; hand-written files untouched
        (let ((home-before (with-temp-buffer (insert-file-contents (concat inv "home.json")) (buffer-string))))
          (monk-inventory-update (monk-inventory-tree-put-host monk-inventory-tree 'macs 'newmac
                                                              :address "newmac.local" :vars '((probation . t)))
                                 t)
          (should (file-exists-p (concat inv "newmac.json")))
          (should-not (file-exists-p (concat inv "groups.json")))
          (should (equal home-before (with-temp-buffer (insert-file-contents (concat inv "home.json")) (buffer-string))))
          (let ((text (with-temp-buffer (insert-file-contents (concat inv "newmac.json")) (buffer-string))))
            (should (string-match-p "\"_monk\"" text))
            (should (string-match-p "\"probation\": *true" text))
            ;; valid JSON that core parses
            (should (json-parse-string text :object-type 'alist))))
        ;; lift the probation: the Monk file is rewritten
        (monk-inventory-update (monk-inventory-tree-set-host-var monk-inventory-tree 'newmac 'probation :unset) t)
        (should-not (string-match-p "probation" (with-temp-buffer (insert-file-contents (concat inv "newmac.json")) (buffer-string))))
        ;; a hand-written host is read-only from here
        (should-error (monk-inventory-update (monk-inventory-tree-set-host-var monk-inventory-tree 'foxy 'x t) t)
                      :type 'monk-inventory-error)
        (should-not (assq 'x (oref (monk-inventory-find 'foxy) vars)))
        ;; a reload gives the same tree
        (let ((tree monk-inventory-tree))
          (setq monk-inventory nil monk-inventory-tree nil)
          (monk-inventory-load)
          (should (equal tree monk-inventory-tree)))
        ;; a broken JSON file is an error naming it
        (with-temp-file (concat inv "bad.json") (insert "{\"x\": [1, 2,]}\n"))
        (condition-case e (progn (monk-inventory-load) (ert-fail "bad json accepted"))
          (monk-inventory-error (should (string-match-p "bad.json" (cadr e)))))
        (delete-file (concat inv "bad.json"))))))

(ert-deftest monk-test-inventory-directory-fragments ()
  "A directory of .el and .json fragments merges by group name; saves write
per-host files; hand-written and YAML hosts are read-only from Monk."
  (monk-test-with-tmpdir dir
    (let ((inv (concat dir "inventory/"))
          (monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil)
          (monk-inventory-origins nil) (monk-inventory-derived nil) (monk-log-level nil))
      (make-directory inv)
      (let ((monk-inventory-path inv))
        ;; empty directory: nothing yet
        (should-not (monk-inventory-load))
        (with-temp-file (concat inv "groups.el")
          (insert "(world :vars ((observer . nil)) :children ((home :vars ((mine . t)) :children ((macs) (unix)))))\n"))
        (with-temp-file (concat inv "macs.el")
          (insert ";; hand-written\n(macs :hosts ((foxy :vars ((home_leader . t))) (moi :address \"moi.local\")))\n"))
        (with-temp-file (concat inv "kamen.el")
          (insert "(unix :hosts ((kamen :address \"kamen.local\" :user \"pi\")))\n"))
        ;; a list of group forms in one file is fine too
        (with-temp-file (concat inv "links.el")
          (insert "(world :children ((office)))\n(office :vars ((mine . nil)))\n"))
        (should (= 3 (length (monk-inventory-load))))
        (should (equal '(unix home world) (oref (monk-inventory-find 'kamen) groups)))
        (should (equal (concat inv "kamen.el") (car (oref (monk-inventory-find 'kamen) origin))))
        (should (equal (concat inv "macs.el") (cdr (assq 'foxy monk-inventory-origins))))
        (should (memq 'office (monk-inventory-group-names)))
        ;; JSON beside the Lisp fragments
        (progn
          (with-temp-file (concat inv "work.json")
            (insert "{\"office\": {\"children\": {\"officemacs\": {\"hosts\": {\"lappy\": {\"ansible_host\": \"lappy.example\", \"ansible_user\": \"tzz\", \"office_laptop\": true}, \"deskie\": {}}}}}}\n"))
          (should (= 5 (length (monk-inventory-load))))
          (let ((lappy (monk-inventory-find 'lappy)))
            (should (equal "lappy.example" (oref lappy address)))
            (should (equal "tzz" (oref lappy user)))
            (should (equal '(officemacs office world) (oref lappy groups)))
            (should (eq t (cdr (assq 'office_laptop (oref lappy vars)))))
            (should (eq nil (cdr (assq 'mine (oref lappy vars)))))
            ;; a t var becomes a class once facts are in
            (oset lappy facts monk-test-fake-facts)
            (should (memq 'office_laptop (monk-hard-classes lappy)))
            (should (string-suffix-p "work.json" (car (oref lappy origin)))))
          ;; a JSON host written by hand cannot be changed from the editor side
          (should-error (monk-inventory-update (monk-inventory-tree-set-host-var monk-inventory-tree 'lappy 'x t) t)
                        :type 'monk-inventory-error)
          ;; and the refusal left memory as it was
          (should-not (assq 'x (oref (monk-inventory-find 'lappy) vars))))
        ;; a new host saves as its own file; macs.el (hand-written) untouched
        (let ((macs-before (with-temp-buffer (insert-file-contents (concat inv "macs.el")) (buffer-string))))
          (monk-inventory-update (monk-inventory-tree-put-host monk-inventory-tree 'macs 'newbox :address "newbox.local") t)
          (should (file-exists-p (concat inv "newbox.el")))
          (should (equal macs-before (with-temp-buffer (insert-file-contents (concat inv "macs.el")) (buffer-string))))
          (should (string-match-p "\\`;;; Monk inventory fragment" (with-temp-buffer (insert-file-contents (concat inv "newbox.el")) (buffer-string)))))
        ;; changing a hand-written host is refused, naming the file
        (should-error (monk-inventory-update (monk-inventory-tree-set-host-var monk-inventory-tree 'foxy 'speedy t) t)
                      :type 'monk-inventory-error)
        (condition-case e
            (monk-inventory-update (monk-inventory-tree-set-host-var monk-inventory-tree 'foxy 'speedy t) t)
          (monk-inventory-error (should (string-match-p "foxy changed.*macs.el.*edit it by hand" (cadr e)))))
        ;; moving the Monk-owned host rewrites its file; a reload agrees
        (monk-inventory-update (monk-inventory-tree-put-host monk-inventory-tree 'unix 'newbox :address "newbox.local") t)
        (let ((tree monk-inventory-tree))
          (setq monk-inventory nil monk-inventory-tree nil)
          (monk-inventory-load)
          (should (equal tree monk-inventory-tree))
          (should (equal '(unix home world) (oref (monk-inventory-find 'newbox) groups))))
        ;; the skeleton groups.el was hand-written: left alone
        (should-not (string-match-p "Monk" (with-temp-buffer (insert-file-contents (concat inv "groups.el")) (buffer-string))))
        ;; a host in two files is an error that names both
        (with-temp-file (concat inv "dup.el") (insert "(unix :hosts ((kamen)))\n"))
        (condition-case e (progn (monk-inventory-load) (ert-fail "duplicate accepted"))
          (monk-inventory-error (should (string-match-p "kamen is in both .*dup.el and .*kamen.el\\|kamen is in both .*kamen.el and .*dup.el" (cadr e)))))
        (delete-file (concat inv "dup.el"))
        ;; two roots is an error
        (with-temp-file (concat inv "stray.el") (insert "(elsewhere :hosts ((x)))\n"))
        (should-error (monk-inventory-load) :type 'monk-inventory-error)
        (delete-file (concat inv "stray.el"))
        (should (monk-inventory-load))))))

(ert-deftest monk-test-inventory-tree-edits ()
  "The pure tree edits: put, move, remove, vars, properties, groups, rename."
  (let* ((tree monk-test-inventory-tree)
         (t1 (monk-inventory-tree-put-host tree 'unix 'newbox :address "newbox.local")))
    (should (equal '(newbox :address "newbox.local") (monk-inventory-host-entry 'newbox t1)))
    (should (eq 'unix (monk-inventory-group-of 'newbox t1)))
    ;; put again under another group moves it, plist replaced
    (let ((t2 (monk-inventory-tree-put-host t1 'macs 'newbox :address "nb.local" :user "x")))
      (should (eq 'macs (monk-inventory-group-of 'newbox t2)))
      (should-not (assq 'newbox (plist-get (cdr (assq 'unix (plist-get (cdr (assq 'home (plist-get (cdr t2) :children))) :children))) :hosts)))
      (should (equal "x" (plist-get (cdr (monk-inventory-host-entry 'newbox t2)) :user))))
    ;; vars on a host and a group; :unset removes
    (let* ((t3 (monk-inventory-tree-set-host-var t1 'newbox 'mine nil))
           (t4 (monk-inventory-tree-set-host-var t3 'newbox 'mine :unset))
           (t5 (monk-inventory-tree-set-group-var t1 'unix 'arm t)))
      (should (equal '((mine)) (plist-get (cdr (monk-inventory-host-entry 'newbox t3)) :vars)))
      (should-not (plist-member (cdr (monk-inventory-host-entry 'newbox t4)) :vars))
      (should (equal '((arm . t)) (plist-get (cdr (assq 'unix (plist-get (cdr (assq 'home (plist-get (cdr t5) :children))) :children))) :vars))))
    ;; properties, in place
    (let ((t6 (monk-inventory-tree-set-host-property t1 'moi :method "rpc")))
      (should (equal "rpc" (plist-get (cdr (monk-inventory-host-entry 'moi t6)) :method)))
      (should (equal '(foxy moi) (mapcar #'car (plist-get (cdr (assq 'macs (plist-get (cdr (assq 'home (plist-get (cdr t6) :children))) :children))) :hosts))))
      (should-not (plist-member (cdr (monk-inventory-host-entry 'moi (monk-inventory-tree-set-host-property t6 'moi :method nil))) :method)))
    ;; groups
    (let ((t7 (monk-inventory-tree-add-group t1 'home 'pis '((pi . t)))))
      (should (memq 'pis (monk-inventory-group-names t7)))
      (should-error (monk-inventory-tree-add-group t7 'home 'pis) :type 'monk-inventory-error)
      (should-error (monk-inventory-tree-put-host t7 'nope 'x) :type 'monk-inventory-error))
    ;; rename and remove
    (should (monk-inventory-host-entry 'fox (monk-inventory-tree-rename-host t1 'foxy 'fox)))
    (should-not (monk-inventory-host-entry 'kamen (monk-inventory-tree-remove-host t1 'kamen)))
    ;; the source tree is untouched throughout
    (should (equal tree monk-test-inventory-tree))))

(ert-deftest monk-test-inventory-update-keeps-facts ()
  "`monk-inventory-update' rebuilds machines but keeps facts already gathered."
  (let ((monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil)
        (monk-inventory-derived nil) (monk-log-level nil))
    (monk-inventory-define monk-test-inventory-tree "code.el")
    (let ((foxy (monk-inventory-find 'foxy)))
      (oset foxy facts monk-test-fake-facts)
      (oset foxy facts-source 'cache)
      (oset foxy classes (monk-hard-classes foxy)))
    (monk-inventory-update (monk-inventory-tree-put-host monk-inventory-tree 'unix 'newbox))
    (should (= 4 (length monk-inventory)))
    ;; the gathered facts survive as they were: a .local nodename derives no domain
    (should (equal monk-test-fake-facts (oref (monk-inventory-find 'foxy) facts)))
    (should-not (monk-machine-fact (monk-inventory-find 'foxy) 'domain))
    (should (memq 'linux (oref (monk-inventory-find 'foxy) classes)))
    (should-not (oref (monk-inventory-find 'newbox) facts))))

(ert-deftest monk-test-inventory-editor-and-enroll ()
  "The editor shows the tree and its keys change it; monk-enroll adds this host."
  (require 'monk-enroll)
  (monk-test-with-tmpdir dir
    (let ((process-environment (cons (concat monk-home-environment-variable "=" dir) process-environment))
          (monk-inventory-path nil) (monk-inventory nil) (monk-inventory-tree nil)
          (monk-inventory-tree-file nil) (monk-inventory-derived nil) (monk-log-level nil)
          (monk-ui-style 'text))
      (monk-inventory-define monk-test-inventory-tree "code.el")
      (save-window-excursion
        (monk-inventory-edit)
        (with-current-buffer monk-inventory-buffer-name
          (should (derived-mode-p 'monk-inventory-mode))
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (should (string-match-p "^. world (3 hosts, 1 group)" text))
            (should (string-match-p "^    . macs (2 hosts)" text))
            (should (string-match-p "^      foxy  local   home_leader " text))
            (should (string-match-p "pi@kamen.local" text)))
          ;; keys, with the prompts answered
          (goto-char (point-min)) (monk-inventory-next-host)
          (should (eq 'foxy (monk-inventory--host-at-point)))
          (monk-inventory-set-var 'speedy t)
          (should (equal '((home_leader . t) (speedy . t))
                         (plist-get (cdr (monk-inventory-host-entry 'foxy)) :vars)))
          (should (eq 'foxy (monk-inventory--host-at-point)))
          (monk-inventory-unset-var 'speedy)
          (should (equal '((home_leader . t)) (plist-get (cdr (monk-inventory-host-entry 'foxy)) :vars)))
          (monk-inventory-set-property :method "rpc")
          (should (equal "rpc" (oref (monk-inventory-find 'foxy) method)))
          (monk-inventory-move-host 'unix)
          (should (eq 'unix (monk-inventory-group-of 'foxy)))
          (should (eq 'foxy (monk-inventory--host-at-point)))
          (monk-inventory-add-host "newbox" 'macs "newbox.local")
          (should (eq 'newbox (monk-inventory--host-at-point)))
          (should (= 4 (length monk-inventory)))
          (should-error (monk-inventory-add-host "newbox" 'macs "") :type 'user-error)
          (monk-inventory-add-group "pis" 'home)
          (should (memq 'pis (monk-inventory-group-names)))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (goto-char (monk-inventory--position-of '(host . moi)))
            (monk-inventory-delete))
          (should-not (monk-inventory-find 'moi))
          (should monk-inventory--dirty)
          (should (string-match-p "unsaved" (substring-no-properties (monk-inventory--header-line))))
          (monk-inventory-save-command)
          (should-not monk-inventory--dirty)
          (should (file-exists-p (expand-file-name "inventory.el" dir)))))
      ;; enroll this machine: facts from the fixture, group from the rules,
      ;; prompts answered, no agent install
      (let ((answers (list "macs" "nothing more")))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop answers)))
                  ((symbol-function 'monk-gather-facts)
                   (lambda (m) (oset m facts (cons '(kernel . "Darwin") monk-test-fake-facts))
                     (oset m classes (monk-hard-classes m)) m))
                  ((symbol-function 'monk-local-machine) (lambda (&rest _) (monk-machine :name "enrollee.local"))))
          (monk-enroll))
        (should (monk-inventory-find 'enrollee))
        (should (eq 'macs (monk-inventory-group-of 'enrollee)))
        (should (oref (monk-inventory-find 'enrollee) facts))
        ;; the file has it
        (setq monk-inventory nil monk-inventory-tree nil)
        (monk-inventory-load)
        (should (monk-inventory-find 'enrollee))
        (should-not (plist-get (cdr (monk-inventory-host-entry 'enrollee)) :address))))))

(ert-deftest monk-test-agent-unknown-host-probation ()
  "An agent on a host the inventory lacks enrolls it on probation: dry
runs, assisted watch, a PROBATION status; `accept' over the socket lifts
it and the next run is real.  `abort' exits 3; `run' is the old
behaviour."
  (require 'monk-agent) (require 'monk-enroll) (require 'monk-connect)
  (skip-unless (featurep 'make-network-process))
  (monk-test-with-tmpdir dir
    (let* ((home (concat dir "home"))
           (process-environment (cons (concat monk-home-environment-variable "=" home) process-environment))
           (monk-log-level nil)
           (monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil)
           (monk-inventory-derived nil) (monk-inventory-path nil)
           (monk-agent--server nil) (monk-agent--subscribers nil)
           (monk-agent--machine nil) (monk-agent--probation nil) (monk-agent--policy nil)
           (monk-connect--process nil) (monk-connect--status nil)
           (made (concat dir "made"))
           (monk-batch-policy (lambda (_m) (monk-directory made)))
           (reports nil))
      ;; an inventory that does not name this host
      (monk-inventory-define '(world :children ((macs :hosts ((someone-else))))) "code.el")
      (monk-inventory-save)
      (cl-letf (((symbol-function 'monk-gather-facts)
                 (lambda (m) (oset m facts (cons '(kernel . "Darwin") monk-test-fake-facts))
                   (oset m classes (monk-hard-classes m)) m))
                ((symbol-function 'monk-agent--sudo-state) (lambda () "cached"))
                ((symbol-function 'monk-run-report) (lambda (run &rest _) (push run reports) run)))
        ;; abort: exit 3
        (let ((monk-agent-unknown-host 'abort) (exited nil))
          ;; `should-error' catches `error' conditions only, so the stub
          ;; must not signal `quit': ERT would record the test as QUIT
          (cl-letf (((symbol-function 'kill-emacs) (lambda (&optional code) (setq exited code) (error "kill-emacs %s" code))))
            (should-error (monk-agent--settle-unknown-host (monk-local-machine)))
            (should (= 3 exited))))
        ;; run: the bare machine, nothing enrolled
        (let ((monk-agent-unknown-host 'run))
          (should (monk-machine-local-p (monk-agent--settle-unknown-host (monk-local-machine))))
          (should-not (monk-inventory-find (car (split-string (system-name) "\\.")))))
        ;; probation: enrolled under macs with the var, in the file
        (let* ((monk-agent-unknown-host 'probation)
               (m (monk-agent--settle-unknown-host (monk-local-machine)))
               (name (intern (downcase (car (split-string (system-name) "\\."))))))
          (should (monk-inventory-find name))
          (should (eq 'macs (monk-inventory-group-of name)))
          (should (monk-agent-probation-p m))
          (should (string-match-p "probation" (with-temp-buffer (insert-file-contents (monk-inventory-file)) (buffer-string))))
          (setq monk-agent--machine m monk-agent--probation t monk-agent--policy monk-batch-policy)
          ;; a converge on probation is a dry run: the directory is not made
          (monk-agent--full-converge monk-batch-policy)
          (should (monk-run-dry-run (car reports)))
          (should-not (file-directory-p made))
          (should (eq t (alist-get 'probation (monk-agent-status-alist))))
          ;; accept over the socket: the var goes, the file is rewritten,
          ;; the agent converges for real
          (unwind-protect
              (progn
                (should (monk-agent-serve-local))
                (let ((reply (monk-enroll--ask-agent '((op . "accept")))))
                  (should (eq t (alist-get 'ok reply))))
                (accept-process-output nil 0.3)
                (should-not monk-agent--probation)
                (should-not (monk-agent-probation-p))
                (should-not (string-match-p "probation" (with-temp-buffer (insert-file-contents (monk-inventory-file)) (buffer-string))))
                (should (file-directory-p made))
                (should-not (monk-run-dry-run (car reports)))
                (should (eq :false (alist-get 'probation (monk-agent-status-alist))))
                ;; accepting again is a no-op with a note
                (should (equal "not on probation" (alist-get 'note (monk-enroll--ask-agent '((op . "accept")))))))
            (monk-agent-stop-local)))))))

(ert-deftest monk-test-agent-probation-in-empty-inventory-directory ()
  "A policy that points at an empty inventory directory (what bootstrap.sh
writes) is an inventory without this host: the agent enrolls on probation
under a new `world' root and the fragment lands in the directory."
  (require 'monk-agent) (require 'monk-enroll)
  (monk-test-with-tmpdir dir
    (let* ((inventory (concat dir "inventory.d/"))
           (monk-log-level nil)
           (monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil)
           (monk-inventory-derived nil) (monk-inventory-origins nil)
           (monk-inventory-path inventory)
           (monk-agent-unknown-host 'probation)
           (name (intern (downcase (car (split-string (system-name) "\\."))))))
      (make-directory inventory)
      (should-not (monk-inventory-load))
      (should (monk-agent--empty-inventory-directory-p))
      (cl-letf (((symbol-function 'monk-gather-facts)
                 (lambda (m) (oset m facts (cons '(kernel . "Linux") monk-test-fake-facts))
                   (oset m classes (monk-hard-classes m)) m)))
        (let ((m (monk-agent--settle-unknown-host (monk-local-machine))))
          (should (monk-agent-probation-p m))
          (should (eq 'world (monk-inventory-group-of name)))
          (should (equal (list (format "%s.el" name))
                         (mapcar #'file-name-nondirectory (monk-inventory--fragment-files inventory))))
          ;; the written fragment reads back as the same host on probation
          (setq monk-inventory nil monk-inventory-tree nil)
          (should (= 1 (length (monk-inventory-load))))
          (should (monk-agent-probation-p (monk-inventory-find name)))))
      ;; no directory, no tree: nothing to enroll into
      (let ((monk-inventory-path (concat dir "absent.d/")) (monk-inventory-tree nil))
        (should-not (monk-agent--empty-inventory-directory-p))))))

(ert-deftest monk-test-enroll-accept-from-editor ()
  "`monk-enroll-accept' on a host line lifts the probation and saves; no agent needed."
  (require 'monk-enroll)
  (monk-test-with-tmpdir dir
    (let ((process-environment (cons (concat monk-home-environment-variable "=" dir) process-environment))
          (monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil)
          (monk-inventory-derived nil) (monk-inventory-path nil) (monk-log-level nil))
      (monk-inventory-define '(world :children ((macs :hosts ((newmac :vars ((probation . t))) (oldmac))))) "code.el")
      (monk-inventory-save)
      (cl-letf (((symbol-function 'monk-agent-read-pid-file) (lambda () nil)))
        (save-window-excursion
          (monk-inventory-edit)
          (with-current-buffer monk-inventory-buffer-name
            (should (string-match-p "ON PROBATION" (buffer-substring-no-properties (point-min) (point-max))))
            (goto-char (monk-inventory--position-of '(host . oldmac)))
            (should-error (monk-enroll-accept) :type 'user-error)
            (goto-char (monk-inventory--position-of '(host . newmac)))
            (monk-enroll-accept)
            (should-not (string-match-p "ON PROBATION" (buffer-substring-no-properties (point-min) (point-max))))
            (should-not monk-inventory--dirty))))
      (should-not (plist-member (cdr (monk-inventory-host-entry 'newmac)) :vars))
      (should-not (string-match-p "probation" (with-temp-buffer (insert-file-contents (monk-inventory-file)) (buffer-string)))))))

(ert-deftest monk-test-enroll-group-proposal ()
  "A Mac is proposed for the macs group, a Pi for pis, else the deepest group with hosts."
  (require 'monk-enroll)
  (let ((monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil) (monk-inventory-derived nil))
    (monk-inventory-define monk-test-inventory-tree "code.el")
    (let ((mac (monk-machine :name "m")) (pi (monk-machine :name "p")) (other (monk-machine :name "o")))
      (oset mac classes '(darwin)) (oset pi classes '(raspbian linux)) (oset other classes '(bsd))
      (should (eq 'macs (monk-enroll-propose-group mac)))
      ;; no pis group in this tree: raspbian rule skipped, linux -> unix
      (should (eq 'unix (monk-enroll-propose-group pi)))
      ;; no rule: deepest group holding hosts
      (should (memq (monk-enroll-propose-group other) '(macs unix))))))

(ert-deftest monk-test-symlink-tilde-target-expands ()
  "A ~ target is stored expanded, and a second run is kept."
  (monk-test-with-tmpdir dir
    (let* ((link (concat dir "link"))
           (policy (lambda (_m) (monk-symlink link "~/target"))))
      ;; The test machine's home fact is /home/tester, not $HOME.
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run link)))
        (should (equal "/home/tester/target" (file-symlink-p link))))
      (let ((run (monk-test-converge policy)))
        (should (eq 'kept (monk-test-status run link)))))))

(ert-deftest monk-test-failed-then-kept-reads-kept ()
  "A resource that fails in pass one and is kept in pass two reports kept."
  (monk-test-with-tmpdir dir
    (let* ((f (concat dir "f"))
           (run (monk-test-converge
                 (lambda (_m)
                   ;; Needs the file, which the next resource creates.
                   (monk-line-in-file f "x")
                   (monk-file f :content "x\n")))))
      (should (eq 'kept (monk-test-status run (concat f "#x"))))
      (should (eq 'repaired (monk-test-status run f)))
      (should (monk-run-ok-p run))
      (should (= 2 (monk-run-passes run))))))

(ert-deftest monk-test-failure-still-confirms-repairs ()
  "A failure does not cut the run short: repairs still get a second pass.
The failed resource is checked again in that pass and stays failed."
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge
                 (lambda (_m)
                   (monk-directory (concat dir "made"))
                   (monk-line-in-file (concat dir "missing") "x")))))
      (should (= 2 (monk-run-passes run)))
      (should-not (monk-run-oscillating-p run))
      (should (eq 'repaired (monk-test-status run (concat dir "made"))))
      (should (eq 'failed (monk-test-status run (concat dir "missing#x")))))))

(ert-deftest monk-test-systemd-enabled-states ()
  (dolist (state '("enabled" "static" "indirect" "alias"))
    (should (member state monk-systemd-enabled-states)))
  (should-not (member "disabled" monk-systemd-enabled-states))
  (should-not (member "masked" monk-systemd-enabled-states)))

(ert-deftest monk-test-systemd-unit-reloads-a-stale-manager ()
  "A unit file the manager has not loaded is a change even when its content matches.
Two machines with one home write the same file; the second one's
systemd still runs the old definition until it reloads."
  (monk-test-with-tmpdir dir
    (let* ((monk-systemd-user-unit-directory dir)
           (m (monk-test-machine))
           (content "[Service]\nExecStart=/bin/true\n")
           (stale "yes")
           (calls nil)
           (r (monk-systemd-unit-resource :name "x.service" :content content :user-unit t)))
      (with-temp-file (concat dir "x.service") (insert content))
      (cl-letf (((symbol-function 'monk-exec)
                 (lambda (_m program &rest args)
                   (let* ((words (seq-take-while #'stringp (cons program args)))
                          (systemctl (member "systemctl" words))
                          (verb (and systemctl (seq-find (lambda (w) (not (string-prefix-p "--" w)))
                                                         (cdr systemctl)))))
                     (when verb (push (cdr systemctl) calls))
                     (monk-exec-create
                      :exit-code 0
                      :output (pcase verb
                                ("is-enabled" "enabled\n")
                                ("is-active" "active\n")
                                ("show" (concat stale "\n"))
                                (_ (if (equal program "id") "1000\n" ""))))))))
        (should (equal '(:reload t) (monk-check r m)))
        (should (equal "unit file newer than the loaded one" (monk-describe-changes '(:reload t))))
        (setq calls nil)
        (should (equal "daemon-reload, restarted" (monk-repair r m '(:reload t))))
        (should (equal '(("--user" "daemon-reload") ("--user" "restart" "x.service"))
                       (nreverse calls)))
        (setq stale "no")
        (should-not (monk-check r m))))))

;;;; Orchestration across machines

(defun monk-test-machines (&rest names)
  "Return local test machines named NAMES, all in group `pool'."
  (mapcar (lambda (name)
            (let ((m (monk-local-machine :name name)))
              (oset m groups '(pool))
              (oset m facts monk-test-fake-facts)
              (oset m classes (monk-hard-classes m))
              m))
          names))

(ert-deftest monk-test-orchestrate-cross-machine-require ()
  "A resource on b waits for a resource on a, whatever the machine order."
  (monk-test-with-tmpdir dir
    (let* ((machines (monk-test-machines "a" "b"))
           (monk-log-level nil)
           (run (monk-orchestrate
                 machines
                 (lambda (m)
                   (pcase (oref m name)
                     ("a" (monk-file (concat dir "leader") :content "x"))
                     ("b" (monk-directory (concat dir "follower")
                                          :require (list (cons 'a (concat dir "leader")))))))
                 :passes 1)))
      (should (equal '(("a" . "leader") ("b" . "follower"))
                     (mapcar (lambda (r) (cons (monk-result-machine r)
                                               (file-name-nondirectory (monk-result-name r))))
                             (monk-run-results run))))
      (should (eq 'repaired (monk-result-status (cadr (monk-run-results run)))))
      (should (equal '("a" "b") (mapcar (lambda (m) (oref m name)) (monk-run-machines run)))))))

(ert-deftest monk-test-orchestrate-group-threshold ()
  "A group ref with :min succeeds when enough machines succeed.
Machine a skips its member by guard, b repairs it, so one of two
holds: :min 1 passes and the strict ref does not."
  (monk-test-with-tmpdir dir
    (let* ((machines (monk-test-machines "a" "b" "c"))
           (monk-log-level nil)
           (run (monk-orchestrate
                 machines
                 (lambda (m)
                   (pcase (oref m name)
                     ("c"
                      (monk-directory (concat dir "gate")
                                      :require (list (list :ref (cons 'pool "member") :min 1)))
                      (monk-directory (concat dir "strict")
                                      :require (list (cons 'pool "member"))))
                     ("a" (monk-command "member" "true" :creates (concat dir "nothing")
                                        :only-if (lambda (_) nil)))
                     ("b" (monk-command "member" "true" :creates (concat dir "nothing")))))
                 :passes 1)))
      (should (eq 'repaired (monk-test-status run (concat dir "gate"))))
      (should (eq 'skipped (monk-test-status run (concat dir "strict")))))))

(ert-deftest monk-test-orchestrate-unknown-machine-scope ()
  "A ref to a machine outside the run matches nothing and signals."
  (let ((machines (monk-test-machines "a"))
        (monk-log-level nil))
    (should-error
     (monk-orchestrate machines
                       (lambda (_m)
                         (monk-directory "/tmp/x" :require '((nobody . "/tmp/y")))))
     :type 'monk-requisite-error)))

(ert-deftest monk-test-orchestrate-group-ref-excludes-self ()
  "A group ref from a member of that group does not wait on itself."
  (monk-test-with-tmpdir dir
    (let* ((machines (monk-test-machines "a" "b"))
           (monk-log-level nil)
           (run (monk-orchestrate
                 machines
                 (lambda (m)
                   (monk-directory (concat dir (oref m name))
                                   :require (list (list :ref (cons 'pool (concat dir "shared")) :min 1)))
                   (monk-command (concat dir "shared") "true" :creates (concat dir "none")))
                 :passes 1)))
      (should (eq 'repaired (monk-test-status run (concat dir "a"))))
      (should (eq 'repaired (monk-test-status run (concat dir "b")))))))

(ert-deftest monk-test-onchanges-keeps-status-across-passes ()
  "A node that ran in pass one and is skipped in pass two reports its pass-one status."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-file (concat dir "a") :content "a")
                  (monk-command "after" "true" :onchanges (list (concat dir "a")))))))
      (should (= 2 (monk-run-passes run)))
      (should (eq 'kept (monk-test-status run "after"))))))

(ert-deftest monk-test-run-end-sent-on-escaping-error ()
  "run-end reaches progress functions when an error escapes the pass loop.
A quit behaves the same way; ERT cannot catch a quit, so the test
uses an error from a progress hook, which the node handler does not
cover."
  (let* ((events nil)
         (monk-progress-functions
          (list (lambda (event _data)
                  (push event events)
                  (when (eq event 'node-start) (error "hook failure")))))
         (monk-log-level nil))
    (should-error
     (monk-test-converge
      (lambda (_m) (monk-command "boom" "true" :creates "/nonexistent")))
     :type 'error)
    (should (memq 'run-end events))))

;;;; Degree and partial

(ert-deftest monk-test-set-degree ()
  (should (= 1.0 (monk-set-degree 0 0)))
  (should (= 1.0 (monk-set-degree 4 0)))
  (should (= 0.5 (monk-set-degree 4 2)))
  (should (= 0.0 (monk-set-degree 4 4))))

(ert-deftest monk-test-partial-status-and-degree-threshold ()
  "A set resource that fails to repair reports partial with its degree.
A :degree threshold on a require lets a follower run anyway."
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (run (cl-letf (((symbol-function 'monk-exec)
                         (lambda (_m program &rest args)
                           (cond
                            ((equal program "dpkg-query")
                             (monk-exec-create :exit-code 0
                                               :output "a installed\nb installed\nc missing\nd missing\n"))
                            ;; the availability probe and apt-get update succeed
                            ((or (equal program "sh") (member "update" args))
                             (monk-exec-create :exit-code 0 :output ""))
                            (t (monk-exec-create :exit-code 1 :output "apt broke"))))))
                (monk-converge
                 m
                 (lambda (_m)
                   (monk-apt "pkgs" '("a" "b" "c" "d"))
                   (monk-command "needs-all" "true" :require '("pkgs"))
                   (monk-command "needs-half" "true" :require '((:ref "pkgs" :degree 0.5))))
                 :passes 1))))
    (should (eq 'partial (monk-test-status run "pkgs")))
    (should (= 0.5 (monk-result-degree (monk-test-result run "pkgs"))))
    (should (eq 'skipped (monk-test-status run "needs-all")))
    (should (eq 'kept (monk-test-status run "needs-half")))
    (should-not (monk-run-ok-p run))
    (should (string-match-p "partial .*pkgs \\[50%\\]" (monk-run-report-string run)))))

(ert-deftest monk-test-monk-expand ()
  (let ((m (monk-test-machine))
        (seen nil))
    (should (equal "/home/tester/x" (monk-machine-expand m "~/x")))
    (should (equal "/abs" (monk-machine-expand m "/abs")))
    (should (equal "rel" (monk-machine-expand m "rel")))
    (monk-compile m (lambda (_m) (setq seen (monk-expand "~/y"))))
    (should (equal "/home/tester/y" seen))
    (should-error (monk-expand "~/z") :type 'monk-policy-error)))

;;;; UI text paths

(ert-deftest monk-test-ui-badge-and-glyphs ()
  (require 'monk-ui)
  (let ((monk-ui-unicode nil))
    (should (equal "! failed" (substring-no-properties (monk-ui-badge 'failed))))
    (should (equal "= 3" (substring-no-properties (monk-ui-badge 'kept "3")))))
  (should (eq 'monk-ui-failed (monk-ui-face 'failed)))
  (should (eq 'default (monk-ui-face 'bogus))))

(ert-deftest monk-test-ui-text-bar ()
  (require 'monk-ui)
  (let* ((monk-ui-style 'text)
         ;; Width 15 holds a 10-cell bar plus " 8/10".
         (bar (monk-ui-bar (list (cons 'kept 6) (cons 'failed 2)) 10 nil 15)))
    ;; 2 failed cells, then 6 kept, then 2 track; label after.
    (should (equal "████████░░ 8/10" (substring-no-properties bar)))
    (should (eq 'monk-ui-failed (get-text-property 0 'face bar)))
    (should (eq 'monk-ui-kept (get-text-property 2 'face bar)))
    (should (eq 'monk-ui-track (get-text-property 9 'face bar))))
  (let ((monk-ui-style nil))
    (should (equal "x" (monk-ui-bar nil 0 "x")))))

(ert-deftest monk-test-ui-fit-label ()
  (require 'monk-ui)
  (should (equal "450/500 90%" (monk-ui--fit-label "450/500 90%  ~12s left" 12)))
  (should (equal "450/500…" (monk-ui--fit-label "450/500 90%" 8))))

(ert-deftest monk-test-ui-blend ()
  (require 'monk-ui)
  (should (equal "#808080" (monk-ui--blend "#ffffff" "#000000" 0.5)))
  (should (equal "#ff0000" (monk-ui--blend "#ff0000" "#000000" 1.0))))

(ert-deftest monk-test-ui-select-window-rule ()
  "Command runs take focus, watch runs do not, and t/nil override."
  (require 'monk-ui)
  (let ((command (monk-run-create))
        (watch (monk-run-create :reasons '((("m" . "x") . "changed")))))
    (let ((monk-ui-select-window 'command))
      (should (monk-ui-select-window-p command))
      (should-not (monk-ui-select-window-p watch)))
    (let ((monk-ui-select-window t))
      (should (monk-ui-select-window-p watch)))
    (let ((monk-ui-select-window nil))
      (should-not (monk-ui-select-window-p command)))))

(ert-deftest monk-test-ui-report-buffer-in-batch ()
  "The report function prints text in batch and the entries build."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d")))))
           (monk-ui-style 'text))
      (with-temp-buffer
        (monk-ui-mode)
        (setq monk-ui--run run)
        (monk-ui-refresh)
        (let ((entries (monk-ui--entries)))
          (should (= 1 (length entries)))
          (should (equal "testbox" (caar entries)))
          (should (equal "1" (aref (cadr (car entries)) 4))))
        (should (string-match-p "1/1" (substring-no-properties (monk-ui--header-line))))
        ;; The summary owns the header line; the column names are in the body.
        (should (equal '(:eval (monk-ui--header-line)) header-line-format))
        (should (string-match-p "\\` *Machine +State" (buffer-substring-no-properties
                                                         (point-min) (line-end-position))))
        ;; the tree: connection -> machine -> status -> resource
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (should (string-match-p "^. local (1)\n  . testbox " text))
          (should (string-match-p "repaired (1)" text))
          (should (string-match-p (regexp-quote (concat dir "d")) text)))
        ;; a machine row carries its name for the keys; a kept group starts folded
        (goto-char (point-min))
        (monk-ui-next-machine)
        (should (equal "testbox" (monk-ui-machine-at-point)))
        ;; a fold survives a refresh
        (monk-ui-toggle-fold)
        (should (monk-ui--fold-closed-p (point)))
        (monk-ui-refresh)
        (should (equal "testbox" (monk-ui-machine-at-point)))
        (should (monk-ui--fold-closed-p (point)))))))

(ert-deftest monk-test-ui-tree-groups-by-connection-and-scope ()
  "Machines group under their connection; results under a machine group by scope."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let* ((local (monk-test-machine))
           (far (monk-local-machine :name "far"))
           (monk-ui-style 'text)
           (monk-log-level nil))
      (oset far address "far.invalid") (oset far method "rpc")
      (oset far facts monk-test-fake-facts) (oset far classes (monk-hard-classes far))
      (should (eq 'local (monk-machine-connection local)))
      (should (eq 'rpc (monk-machine-connection far)))
      (should (equal "/rpc:far.invalid:" (monk-machine-remote-prefix far)))
      ;; a run with one user and one sudo result on the local machine, and
      ;; a stand-in result on far: built by hand, no connection is made
      (let ((run (monk-run-create :machines (list local far) :dry-run t :passes 1)))
        (setf (monk-run-results run)
              (list (monk-result-create :machine "testbox" :name (concat dir "a") :type "directory"
                                        :status monk-status-kept :scope monk-scope-user)
                    (monk-result-create :machine "testbox" :name (concat dir "b") :type "directory"
                                        :status monk-status-would-repair :scope monk-scope-sudo)
                    (monk-result-create :machine "far" :name "/x" :type "directory"
                                        :status monk-status-kept :scope monk-scope-user)))
        (with-temp-buffer
          (monk-ui-mode)
          (setq monk-ui--run run)
          (monk-ui-refresh)
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (should (string-match "^. local (1)" text))
            (should (string-match "^. rpc (1)" text))
            (should (< (string-match "local (1)" text) (string-match "rpc (1)" text)))
            ;; two scopes on testbox: scope headings appear
            (should (string-match-p "^      . user (1)" text))
            (should (string-match-p "^      . sudo (1)" text))
            ;; one scope on far: no scope heading, straight to the status group
            (let ((far-part (substring text (string-match "rpc (1)" text))))
              (should-not (string-match-p "user (1)" far-part))
              (should (string-match-p "kept (1)" far-part))))
          ;; n/p walk the machine rows
          (goto-char (point-min))
          (monk-ui-next-machine)
          (should (equal "testbox" (monk-ui-machine-at-point)))
          (monk-ui-next-machine)
          (should (equal "far" (monk-ui-machine-at-point)))
          (monk-ui-previous-machine)
          (should (equal "testbox" (monk-ui-machine-at-point)))
          ;; S-TAB folds every machine to its row
          (monk-ui-fold-all)
          (should (monk-ui--fold-closed-p (point)))
          (monk-ui-fold-all t)
          ;; point on a result line stays on that result across a redraw
          (goto-char (point-min))
          (search-forward (concat dir "b"))
          (beginning-of-line)
          (let ((key (monk-result-key (get-text-property (point) 'monk-ui-result))))
            (monk-ui-refresh)
            (should (equal key (monk-result-key (get-text-property (line-beginning-position) 'monk-ui-result)))))
          ;; nested folds keep their own state: open kept, fold the
          ;; machine, unfold it: would-repair is still open, kept still open,
          ;; and a group folded by hand stays folded
          (goto-char (point-min))
          (re-search-forward "would-repair (1)") (beginning-of-line)
          (monk-ui-toggle-fold)
          (should (monk-ui--fold-closed-p (point)))
          (goto-char (point-min))
          (monk-ui-next-machine)
          (monk-ui-toggle-fold)
          (should (monk-ui--fold-closed-p (point)))
          (monk-ui-toggle-fold)
          (should-not (monk-ui--fold-closed-p (point)))
          (goto-char (point-min))
          (re-search-forward "would-repair (1)") (beginning-of-line)
          (should (monk-ui--fold-closed-p (point)))
          (should (invisible-p (1+ (line-end-position))))
          (monk-ui-toggle-fold)
          (should-not (invisible-p (1+ (line-end-position))))
          ;; point inside a folded kept body while the cursor is drawn on
          ;; the skipped heading below: TAB acts on skipped, not kept
          (goto-char (point-min))
          (re-search-forward "kept (1)") (beginning-of-line)
          (monk-ui-toggle-fold)
          (let ((kept-h (point)))
            (forward-line 1)
            (should (invisible-p (point)))
            (monk-ui-toggle-fold)
            (should (monk-ui--fold-closed-p kept-h))
            ;; point moved to the next visible heading (sudo here) and
            ;; TAB toggled that one, not kept
            (let ((next-h (monk-ui--fold-heading-at (line-beginning-position))))
              (should next-h)
              (should-not (eq next-h kept-h))
              (should (monk-ui--fold-closed-p next-h))
              (monk-ui-toggle-fold)
              (should-not (monk-ui--fold-closed-p next-h)))
            (goto-char kept-h)
            (monk-ui-toggle-fold)
            (should-not (monk-ui--fold-closed-p kept-h)))
          ;; the enclosing heading of a line inside a folded kept body
          ;; is kept, not the machine (the walk used to stop one level up)
          (goto-char (point-min))
          (re-search-forward "kept (1)") (beginning-of-line)
          (let ((kept-h (point)))
            (monk-ui-toggle-fold)
            (forward-line 1)
            (should (eq (monk-ui--enclosing-heading (point)) kept-h))
            (goto-char kept-h)
            (monk-ui-toggle-fold)
            (should-not (monk-ui--fold-closed-p kept-h)))
          ;; TAB on the last status heading at column 0, and on the blank
          ;; line after the tree (acts on the heading above)
          (goto-char (point-min))
          (re-search-forward "skipped\\|kept (1)" nil t)
          (goto-char (point-max))
          (should (bolp))
          (let ((heading (monk-ui--enclosing-heading (point))))
            (should heading)
            (monk-ui-toggle-fold)
            (should (monk-ui--fold-closed-p heading))
            (monk-ui-toggle-fold)
            (should-not (monk-ui--fold-closed-p heading)))
          ;; point on a status heading stays on it; TAB at column 0 folds it
          (goto-char (point-min))
          (re-search-forward "kept (1)")
          (beginning-of-line)
          (let ((id (monk-ui--fold-id-at (point))))
            (should id)
            (monk-ui-toggle-fold)
            (should (monk-ui--fold-closed-p (monk-ui--fold-heading-at (point))))
            (monk-ui-refresh)
            (should (eq id (monk-ui--fold-id-at (line-beginning-position))))
            (should (monk-ui--fold-closed-p (monk-ui--fold-heading-at (line-beginning-position))))))))))

(ert-deftest monk-test-ui-display-modes-and-quit-restores-layout ()
  "`monk-ui-display' picks the window; q after full-frame restores the layout."
  (require 'monk-ui)
  (skip-unless (not noninteractive))
  (let ((run (monk-run-create :machines (list (monk-test-machine)) :dry-run t :passes 1))
        (monk-ui-style 'text))
    (delete-other-windows)
    (split-window-right)
    (let ((windows-before (length (window-list))))
      (let ((monk-ui-display 'full-frame))
        (monk-ui-report run)
        (should (= 1 (length (window-list))))
        (should (eq (current-buffer) (get-buffer monk-ui-buffer-name)))
        (monk-ui-quit)
        (should (= windows-before (length (window-list)))))
      (let ((monk-ui-display 'pop))
        (monk-ui-report run)
        (should (get-buffer-window monk-ui-buffer-name))
        (quit-window)))))

(ert-deftest monk-test-ui-fold-walk-terminates ()
  "TAB twice on every line of a large tree ends, keeps the buffer size,
and never grows undo: one TAB left 24 MB of undo and a hung Emacs
(2026-10-12), from a heading walk that did not move backward."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m)
                     (dotimes (i 30) (monk-directory (format "%sd%d" dir i)))
                     (monk-directory (concat dir "x") :when '(= 1 2))))
           (m (monk-test-machine))
           (monk-ui-style 'text)
           (monk-log-level nil))
      (monk-converge m policy)
      (with-current-buffer (monk-ui-show (monk-converge m policy))
        (should (eq buffer-undo-list t))
        (let ((size (buffer-size)) (lines (count-lines (point-min) (point-max))) (steps 0))
          (goto-char (point-min))
          (while (and (not (eobp)) (< steps 500))
            (cl-incf steps)
            (with-timeout (2 (ert-fail (format "TAB hung on %S" (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))
              (ignore-errors (monk-ui-toggle-fold))
              (ignore-errors (monk-ui-toggle-fold)))
            ;; move like C-n does: past hidden text
            (let ((line-move-visual nil)) (ignore-errors (next-line 1)))
            (when (invisible-p (point)) (goto-char (next-single-char-property-change (point) 'invisible))))
          (should (< steps 500))
          (should (= size (buffer-size)))
          (should (= lines (count-lines (point-min) (point-max)))))))))

(ert-deftest monk-test-ui-unasked-runs-do-not-pop-the-window ()
  "A run nobody asked for updates *monk* but never brings it up.
In batch there are no windows, so this checks the decision itself."
  (require 'monk-ui)
  (let* ((buffer (monk-ui-show (monk-run-create :machines (list (monk-test-machine)) :dry-run t :passes 1)))
         (shown nil))
    (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) nil))
              ((symbol-function 'display-buffer) (lambda (&rest _) (setq shown 'pop) 'window))
              ((symbol-function 'pop-to-buffer) (lambda (&rest _) (setq shown 'full) nil))
              ((symbol-function 'selected-window) (lambda () 'window)))
      (dolist (mode '(full-frame pop))
        (let ((monk-ui-display mode))
          ;; unasked under when-visible: nothing is shown
          (setq shown nil)
          (let ((monk-ui-show-unasked-runs 'when-visible))
            (should-not (monk-ui-display-buffer buffer t))
            (should-not shown))
          ;; unasked under nil: nothing either
          (let ((monk-ui-show-unasked-runs nil))
            (should-not (monk-ui-display-buffer buffer t))
            (should-not shown))
          ;; unasked under t: shown as any run
          (let ((monk-ui-show-unasked-runs t))
            (should (monk-ui-display-buffer buffer t))
            (should shown))
          ;; asked: shown
          (setq shown nil)
          (should (monk-ui-display-buffer buffer nil))
          (should shown))))))

(ert-deftest monk-test-ui-display-buffer-in-batch ()
  "In batch, `monk-ui-display-buffer' returns a window for every mode and keeps an existing one."
  (require 'monk-ui)
  (let ((buffer (monk-ui-show (monk-run-create :machines (list (monk-test-machine)) :dry-run t :passes 1))))
    (dolist (mode '(full-frame pop same-window auto))
      (let ((monk-ui-display mode))
        (should (window-live-p (monk-ui-display-buffer buffer)))
        (should (eq (monk-ui-display-buffer buffer) (get-buffer-window buffer)))))))

;;;; Bridge parsing

(ert-deftest monk-test-bridge-format-args ()
  (require 'monk-bridge)
  (should (equal '("path=/x" "state=link" "force=yes" "groups=a,b")
                 (monk-bridge--format-args '((path . "/x") (state . "link") (force . t)
                                             (groups . ("a" "b")))))))

(ert-deftest monk-test-ansible-parse ()
  (require 'monk-bridge)
  (let* ((m (monk-test-machine))
         (r (monk-ansible-resource :name "x" :module "file" :args '((path . "/x"))))
         (monk-log-level nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create
                  :exit-code 0
                  :output "--- before | old\n+++ after | new\nlocalhost | CHANGED => {\"changed\": true, \"diff\": {\"before\": \"a\", \"after\": \"b\"}, \"msg\": \"linked\"}\n"))))
      (let ((changes (monk-check r m)))
        (should (equal "linked" (plist-get changes :ansible)))
        (should (string-match-p "^-a$" (monk-diff r m changes))))
      (should (equal "file linked" (monk-repair r m nil))))
    ;; lineinfile returns diff as a list of before/after alists.
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create
                  :exit-code 0
                  :output "localhost | CHANGED => {\"changed\": true, \"diff\": [{\"before\": \"a\", \"after\": \"b\"}, {\"before\": \"c\", \"after\": \"d\"}]}\n"))))
      (let ((changes (monk-check r m)))
        (should (string-match-p "^-c$" (monk-diff r m changes)))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create :exit-code 0
                                   :output "localhost | SUCCESS => {\"changed\": false}\n"))))
      (should-not (monk-check r m)))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create :exit-code 0
                                   :output "localhost | SKIPPED => {\"skipped\": true}\n"))))
      (should (eq 'no-check-mode (plist-get (monk-check r m) :ansible))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create :exit-code 2
                                   :output "localhost | FAILED! => {\"msg\": \"boom\"}\n"))))
      (should-error (monk-check r m) :type 'monk-resource-error))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 127 :output "not found"))))
      (should-error (monk-check r m) :type 'monk-exec-error))))

(ert-deftest monk-test-salt-parse ()
  (require 'monk-bridge)
  (let* ((m (monk-test-machine))
         (r (monk-salt-resource :name "/x" :function "file.symlink" :args '((target . "/y"))))
         (monk-log-level nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create
                  :exit-code 0
                  :output "{\"local\": {\"file_|-/x_|-/x_|-symlink\": {\"result\": null, \"changes\": {}, \"comment\": \"Symlink /x to /y is set for creation\"}}}"))))
      (should (stringp (plist-get (monk-check r m) :salt))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create
                  :exit-code 0
                  :output "{\"local\": {\"id\": {\"result\": true, \"changes\": {}, \"comment\": \"in place\"}}}"))))
      (should-not (monk-check r m))
      (should (equal "file.symlink: in place" (monk-repair r m nil))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create
                  :exit-code 1
                  :output "{\"local\": {\"id\": {\"result\": false, \"changes\": {}, \"comment\": \"nope\"}}}"))))
      (should-error (monk-check r m) :type 'monk-resource-error))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create :exit-code 1
                                   :output "{\"local\": [\"Rendering SLS failed\"]}"))))
      (should-error (monk-check r m) :type 'monk-resource-error))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (monk-exec-create :exit-code 0 :output "{\"local\": {}}"))))
      (should-error (monk-check r m) :type 'monk-resource-error))))

;;;; Watch: symlinked directories

(ert-deftest monk-test-watch-index-resolves-symlinked-directories ()
  "An event on the real path of a file under a symlinked directory finds its node.
Found live: ~/autodist was a link, fswatch reported the target tree,
and the edit was silently unmanaged."
  (monk-test-with-tmpdir dir
    (make-directory (concat dir "real/files") t)
    (make-symbolic-link (concat dir "real") (concat dir "link"))
    (with-temp-file (concat dir "real/files/zshrc") (insert "x"))
    (let* ((m (monk-test-machine))
           (nodes (monk--nodes-for (list m)
                                   (lambda (_m)
                                     (monk-file (concat dir "link/files/zshrc") :content "x"))))
           (w (monk-watch-create :machines (list m) :policy #'ignore
                                 :path-index (monk-watch--build-index nodes))))
      ;; indexed under the real directory
      (should (assoc (file-name-as-directory (file-truename (concat dir "real/files")))
                     (monk-watch-path-index w)))
      ;; both spellings of the event map to the node
      (should (= 1 (length (monk-watch--nodes-for-file w (concat dir "real/files/zshrc")))))
      (should (= 1 (length (monk-watch--nodes-for-file w (concat dir "link/files/zshrc")))))
      ;; a managed symlink keeps its own name as the indexed path
      (let* ((nodes2 (monk--nodes-for (list m) (lambda (_m) (monk-symlink (concat dir "sl") (concat dir "real")))))
             (w2 (monk-watch-create :machines (list m) :policy #'ignore
                                    :path-index (monk-watch--build-index nodes2))))
        (should (seq-some (lambda (e) (assoc (concat (directory-file-name (file-truename dir)) "/sl") (cdr e)))
                          (monk-watch-path-index w2)))))))

;;;; Watch: what fswatch is pointed at

(ert-deftest monk-test-watch-fswatch-paths-flat-and-trees ()
  "Owned files give their parent, flat; owned subtrees give themselves, walked.
A directory resource is a file in this sense: its parent is watched
flat, its contents are not.  An rsync source tree is walked.  A parent
inside a walked tree is dropped, and ~ itself is never walked."
  (require 'monk-sync)
  (monk-test-with-tmpdir dir
    (make-directory (concat dir "home/.config/app") t)
    (make-directory (concat dir "home/src/plugins") t)
    (with-temp-file (concat dir "home/.zshrc") (insert "x"))
    (with-temp-file (concat dir "home/.config/app/conf") (insert "x"))
    (let* ((m (monk-test-machine (append (list (cons 'home (concat dir "home"))) monk-test-fake-facts)))
           (nodes (monk--nodes-for (list m)
                                   (lambda (_m)
                                     (monk-file "~/.zshrc" :content "x")
                                     (monk-file "~/.config/app/conf" :content "x")
                                     (monk-directory "~/src/plugins")
                                     (monk-rsync "push" '("~/.zshrc" "~/src/plugins/") "/tmp/o/" :archive t))))
           (w (monk-watch-create :machines (list m) :policy #'ignore
                                 :path-index (monk-watch--build-index nodes))))
      (pcase-let ((`(,flat . ,trees) (monk-watch--fswatch-paths w)))
        ;; ~ (for .zshrc), ~/.config/app (for conf), ~/src (parent of the
        ;; plugins directory resource: a flat watch there sees the
        ;; directory replaced or re-moded); the rsync walks plugins itself
        (should (equal (list (directory-file-name (concat dir "home"))
                             (concat dir "home/.config/app")
                             (concat dir "home/src"))
                       flat))
        (should (equal (list (concat dir "home/src/plugins")) trees))))))

;;;; Watch selection by shared paths

(ert-deftest monk-test-select-nodes-follows-shared-paths ()
  "A resource that owns a changed resource's path is selected with it."
  (require 'monk-sync)
  (let* ((m (monk-test-machine))
         (nodes (monk--nodes-for (list m)
                                 (lambda (_m)
                                   (monk-file "~/autodist/zshrc" :content "x\n")
                                   (monk-symlink "~/.zshrc" "~/autodist/zshrc")
                                   (monk-rsync "push" '("~/.zshrc") "/tmp/x/" :follow-links t)
                                   (monk-directory "~/unrelated"))))
         (selected (monk-select-nodes nodes (list (cons "testbox" "~/autodist/zshrc")))))
    (should (equal '("~/autodist/zshrc" "~/.zshrc" "push")
                   (mapcar (lambda (n) (oref (monk-node-resource n) name)) selected)))))

;;;; CLI progress

(ert-deftest monk-test-cli-tty-detection-and-format ()
  "Off a terminal nothing is rewritten; the helpers pad and elide by display width."
  (require 'monk-cli)
  ;; the test runner's stderr is a pipe or a file, never a tty
  (should-not (monk-cli-stderr-tty-p))
  (should (equal "abc   " (monk-cli-pad "abc" 6)))
  (should (equal "abcdef" (monk-cli-pad "abcdef" 3)))
  (let ((monk-cli--utf8 t))
    (should (equal "abcdefgh" (monk-cli-elide "abcdefgh" 8)))
    (should (equal "abc…ijk" (monk-cli-elide "abcdefghijk" 7)))
    (should (= 7 (string-width (monk-cli-elide "~/.config/very/long/path/name" 7)))))
  (let ((monk-cli--utf8 nil))
    (should (equal "ab...jk" (monk-cli-elide "abcdefghijk" 7))))
  ;; fit: SGR is free; double spaces go first, then the tail under a mark;
  ;; a cut inside a colored span closes it, a cut after a reset adds none
  (let ((monk-cli--utf8 t))
    (should (equal "ab  cd" (monk-cli-fit "ab  cd" 6)))
    (should (equal "ab cd" (monk-cli-fit "ab  cd" 5)))
    (should (equal "\e[36mab\e[0m  cd" (monk-cli-fit "\e[36mab\e[0m  cd" 6)))
    (should (equal "\e[36mab\e[0m c…" (monk-cli-fit "\e[36mab\e[0m  cde" 5)))
    (should (equal "\e[90mabc\e[0m…" (monk-cli-fit "\e[90mabcdef\e[0m" 4)))
    (should (= 4 (monk-cli-visible-width (monk-cli-fit "\e[90mabcdef\e[0m" 4))))
    (should (equal "日…" (monk-cli-fit "日本語" 4)))
    (should (= 7 (monk-cli-visible-width "\e[1m\e[36mabcdefg\e[0m"))))
  (let ((monk-cli--utf8 nil))
    (should (equal "abcd..." (monk-cli-fit "abcdefghij" 7))))
  ;; no tty: glyphs still, but no SGR
  (let ((monk-cli--tty nil) (monk-cli--utf8 t) (monk-cli-color 'auto))
    (should (equal "✓" (monk-cli-glyph monk-status-kept)))
    (should-not (string-match-p "\e" (monk-cli-glyph monk-status-failed))))
  (let ((monk-cli--tty t) (monk-cli--utf8 nil) (monk-cli-color t))
    (should (equal "\e[31m!!\e[0m" (monk-cli-glyph monk-status-failed))))
  (let ((monk-cli--tty t) (monk-cli-color 'auto))
    (cl-letf (((symbol-function 'getenv) (lambda (v) (cond ((equal v "NO_COLOR") "1") ((equal v "TERM") "xterm")))))
      (should-not (monk-cli-color-p)))
    (cl-letf (((symbol-function 'getenv) (lambda (v) (cond ((equal v "TERM") "dumb")))))
      (should-not (monk-cli-color-p)))
    (cl-letf (((symbol-function 'getenv) (lambda (v) (cond ((equal v "TERM") "xterm")))))
      (should (monk-cli-color-p)))))

(ert-deftest monk-test-cli-in-place-lines-stop-short-of-the-edge ()
  "The watching line and the run status line never reach the terminal's last
column, and the width is asked again after the refresh interval.
Live 2026-12-08: the watching line grew to exactly the width of the
terminal and every redraw after a resize left a copy of it behind."
  (require 'monk-cli)
  (let* ((out nil) (sizes (list 40 30)) (asked 0)
         (m (monk-test-machine))
         (monk-cli--tty t) (monk-cli--utf8 t) (monk-cli-color t)
         (monk-cli--columns nil) (monk-cli--columns-time 0)
         (monk-cli-columns-refresh-interval 60)
         (monk-cli--current nil) (monk-cli--frame 0)
         (monk-cli--idle-text-function
          (lambda () "watching 28 dir(s) 36 link(s)  0 run(s)  up 1d 09h 25m 11s  full in 00h 34m 49s  source: fswatch  updates: 11")))
    (cl-letf (((symbol-function 'monk-cli--write) (lambda (text) (push text out)))
              ((symbol-function 'monk-cli--terminal-size-columns)
               (lambda () (cl-incf asked) (or (pop sizes) 30))))
      (monk-cli--draw-idle)
      (should (= 1 asked))
      (should (string-prefix-p "\r\e[2K" (car out)))
      (should (= 39 (monk-cli-visible-width (substring (car out) 5))))
      (should (string-suffix-p "…" (car out)))
      ;; within the interval the terminal is not asked again
      (monk-cli--draw-idle)
      (should (= 1 asked))
      ;; after it, the new width applies to the next redraw
      (setq monk-cli--columns-time (- (float-time) 61))
      (monk-cli--draw-idle)
      (should (= 2 asked))
      (should (= 29 (monk-cli-visible-width (substring (car out) 5))))
      ;; the run status line too, with a resource name wider than the terminal
      (let ((monk-cli--current (monk-node-create
                                :machine m :index 0
                                :resource (monk-directory-resource :name (concat "~/" (make-string 80 ?x)))))
            (monk-cli--machine-width 6) (monk-cli--type-width 9)
            (monk-cli--total 78) (monk-cli--done 42) (monk-cli--pass 1) (monk-cli--dry-run nil))
        (monk-cli--draw-status)
        (should (string-match-p "pass 1 42/78" (car out)))
        (should (= 29 (monk-cli-visible-width (substring (car out) 5))))
        (should-not (string-search "\n" (car out)))))))

(ert-deftest monk-test-cli-progress-prints-changes-and-sizes-columns ()
  "Without a tty the hook prints changed and failed results as aligned lines."
  (require 'monk-cli)
  (monk-test-with-tmpdir dir
    (let* ((lines nil)
           (monk-log-level nil)
           (machines (monk-test-machines "a" "much-longer-name")))
      (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) lines))))
        (unwind-protect
            (progn
              (monk-cli-enable)
              (should-not monk-cli--tty)
              (monk-orchestrate machines
                                (lambda (m)
                                  (monk-directory (concat dir (oref m name)))
                                  (monk-directory dir)
                                  (monk-line-in-file (concat dir "absent-" (oref m name)) "x"))
                                :passes 1))
          (monk-cli-disable)))
      (setq lines (nreverse lines))
      ;; machine column sized to the longest name: both rows align
      (let ((rows (seq-filter (lambda (l) (string-match-p "directory" l)) lines)))
        (should (= 2 (length rows)))
        (should (= (string-search "directory" (car rows)) (string-search "directory" (cadr rows)))))
      (should (= 16 monk-cli--machine-width))
      (should (= 2 (seq-count (lambda (l) (string-match-p "line-in-file.*absent" l)) lines)))
      ;; kept results do not print: the shared dir itself was kept on both machines
      (should-not (seq-some (lambda (l) (string-match-p (concat (regexp-quote (directory-file-name dir)) "  ") l)) lines))
      (should (= 2 (seq-count (lambda (l) (string-match-p "directory" l)) lines)))
      ;; nothing rewrote the line
      (should-not (seq-some (lambda (l) (or (string-search "\r" l) (string-search "\e[2K" l))) lines))
      (should (string-match-p "2 failed  1 pass" (monk-cli-summary-line (monk-orchestrate machines (lambda (m) (monk-line-in-file (concat dir "gone-" (oref m name)) "x")) :passes 1)))))))

;;;; rsync and launchd

(ert-deftest monk-test-rsync-parse-itemize ()
  (require 'monk-sync)
  (pcase-let ((`(,changed . ,total)
               (monk-rsync-parse-itemize
                (concat ">f+++++++++ a\n.d..t...... d/\n>f.st...... d/b\n*deleting   gone\n"
                        "sending incremental file list\n\nNumber of files: 1,204 (reg: 3, dir: 2)\n"))))
    (should (= 1204 total))
    (should (equal '(">f+++++++++ a" ">f.st...... d/b" "*deleting   gone") changed)))
  (should (null (cdr (monk-rsync-parse-itemize ">f+++++++++ a\n"))))
  ;; protocol 31 prints 12 flag columns; found live on macOS, where
  ;; every line was dropped and a mode change went unseen
  ;; and `T' alone (identical content, time would be stamped) is not
  ;; drift: without -t it repeats on every run and flapped live
  (should (equal '("<f..Tp...... config" ".d...p...... config.d/")
                 (car (monk-rsync-parse-itemize
                       "<f..Tp...... config\n.d...p...... config.d/\n<f..T....... config.d/w\n.d..T....... old/\n"))))
  ;; a mode-only or owner-only difference on a directory is drift; time-only is not
  (should (equal '(".d...p..... config.d/" ".d.....o... other/")
                 (car (monk-rsync-parse-itemize ".d...p..... config.d/\n.d..t...... d/\n.d.....o... other/\n"))))
  ;; a mode-only difference on a symlink is not drift: Linux cannot set
  ;; it and a Mac source reports it on every run (found live, tpm)
  (should (equal '(".L..tp...... a -> b" "cL++++++++++ new -> x")
                 (car (monk-rsync-parse-itemize
                       (concat ".L...p...... tmux-resurrect/run_tests -> lib/tmux-test/run_tests\n"
                               ".L..tp...... a -> b\n"
                               "cL++++++++++ new -> x\n"))))))

(ert-deftest monk-test-rsync-archive-omits-ownership ()
  ":archive is -rlptD, never -o -g: a user cannot chown and the run would flap."
  (require 'monk-sync)
  (let* ((m (monk-test-machine))
         (r (monk-rsync-resource :name "x" :sources '("/s/") :destination "/d/" :archive t :delete t :timeout nil)))
    (should (equal '("-rlptD" "--delete" "/s/" "/d/") (monk--rsync-arguments r m)))
    (should (equal '("-r" "-L" "-p" "-t" "/s/" "/d/")
                   (monk--rsync-arguments
                    (monk-rsync-resource :name "y" :sources '("/s/") :destination "/d/"
                                         :recursive t :follow-links t :perms t :timeout nil)
                    m)))))

(ert-deftest monk-test-rsync-perms-converges-with-old-mtimes ()
  "A source older than its identical copy does not repair forever."
  (skip-unless (executable-find "rsync"))
  (require 'monk-sync)
  (monk-test-with-tmpdir dir
    (let* ((src (concat dir "src/")) (dst (concat dir "dst/"))
           (policy (lambda (_m) (monk-rsync "t" (list src) dst :recursive t :follow-links t :perms t))))
      (make-directory src) (make-directory dst)
      (with-temp-file (concat src "f") (insert "x\n"))
      (copy-file (concat src "f") (concat dst "f"))
      (set-file-times (concat src "f") (encode-time '(0 0 0 1 1 2020 nil nil t)))
      (let ((run (monk-test-converge policy)))
        (should (eq 'repaired (monk-test-status run "t")))
        (should (monk-run-converged-p run))
        (should (= 2 (monk-run-passes run))))
      (should (eq 'kept (monk-test-status (monk-test-converge policy :passes 1) "t"))))))

(ert-deftest monk-test-rsync-perms-carries-directory-mode ()
  "With :perms, a 0755 destination directory becomes 0700 like the source."
  (skip-unless (executable-find "rsync"))
  (require 'monk-sync)
  (monk-test-with-tmpdir dir
    (let* ((src (concat dir "src/config.d"))
           (dst (concat dir "dst/"))
           (policy (lambda (_m) (monk-rsync "cfg" (list src) dst :recursive t :follow-links t :perms t))))
      (make-directory src t)
      (make-directory (concat dst "config.d") t)
      (with-temp-file (concat src "/work") (insert "x\n"))
      (with-temp-file (concat dst "config.d/work") (insert "x\n"))
      (set-file-modes src #o700)
      (set-file-modes (concat dst "config.d") #o755)
      (let ((run (monk-test-converge policy :passes 1)))
        (should (eq 'repaired (monk-test-status run "cfg")))
        (should (= #o700 (logand #o777 (file-modes (concat dst "config.d"))))))
      (should (eq 'kept (monk-test-status (monk-test-converge policy :passes 1) "cfg")))
      ;; without :perms the same difference is invisible, which is the Makefile's behavior
      (set-file-modes (concat dst "config.d") #o755)
      (should (eq 'kept (monk-test-status
                         (monk-test-converge (lambda (_m) (monk-rsync "cfg" (list src) dst :recursive t)) :passes 1)
                         "cfg"))))))

(ert-deftest monk-test-rsync-local-roundtrip ()
  "rsync to a local destination: would-repair, repaired with a degree, then kept."
  (skip-unless (executable-find "rsync"))
  (require 'monk-sync)
  (monk-test-with-tmpdir dir
    (let* ((src (concat dir "src/"))
           (dst (concat dir "dst/"))
           (policy (lambda (_m)
                     (monk-rsync "mirror" (list src) dst :archive t :delete t)))
           (m (monk-test-machine))
           (monk-log-level nil))
      (make-directory (concat src "d") t)
      (with-temp-file (concat src "a") (insert "a\n"))
      (with-temp-file (concat src "d/b") (insert "b\n"))
      (make-directory dst)
      (with-temp-file (concat dst "stale") (insert "x\n"))
      (let ((plan (monk-plan m policy)))
        (should (eq 'would-repair (monk-test-status plan "mirror")))
        ;; a, d/ (created), d/b, and the deletion of stale
        (should (= 4 (length (plist-get (monk-result-changes (monk-test-result plan "mirror")) :sync))))
        (should (file-exists-p (concat dst "stale"))))
      (let ((run (monk-converge m policy)))
        (should (eq 'repaired (monk-test-status run "mirror")))
        ;; rsync names the deletion first, then the three copies; three shown
        (should (string-match-p "stale, a, d/ -> .*dst/ (\\+1 more)" (monk-result-comment (monk-test-result run "mirror"))))
        (should (equal "b\n" (with-temp-buffer (insert-file-contents (concat dst "d/b")) (buffer-string))))
        (should-not (file-exists-p (concat dst "stale")))
        (should (= 2 (monk-run-passes run))))
      (should (eq 'kept (monk-test-status (monk-test-converge policy) "mirror"))))))

(ert-deftest monk-test-sync-checks-run-as-one-batch ()
  "Several rsyncs in one policy prepare their dry runs and the batch runs
them together through `monk-exec-batch'; each node reads its own
result back and the verdicts are the plain check's.  A sync whose
host is unreachable prepares nothing and is skipped on its own path.
The git-push check prepares its one ssh the same way."
  (skip-unless (executable-find "rsync"))
  (require 'monk-sync)
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (batches nil)
           (policy (lambda (_m)
                     (dotimes (i 3)
                       (let ((src (format "%ss%d/" dir i)) (dst (format "%sd%d/" dir i)))
                         (monk-rsync (format "sync%d" i) (list src) dst :archive t)))
                     (monk-rsync "far" (list (concat dir "s0/")) "nowhere.invalid:tmp/"
                                 :reachable "nowhere.invalid"))))
      (dotimes (i 3)
        (make-directory (format "%ss%d" dir i) t)
        (with-temp-file (format "%ss%d/f" dir i) (insert "x\n")))
      ;; d1 already has the file: sync1 is kept, the others would repair
      (make-directory (concat dir "d1") t)
      (copy-file (concat dir "s1/f") (concat dir "d1/f") nil t)
      (cl-letf* ((real-batch (symbol-function 'monk-exec-batch))
                 ((symbol-function 'monk-exec-batch)
                  (lambda (machine commands)
                    (push (mapcar #'car commands) batches)
                    (funcall real-batch machine commands)))
                 ((symbol-function 'monk-host-reachable-p) (lambda (&rest _) nil)))
        (let ((plan (monk-plan m policy)))
          (should (eq 'would-repair (monk-test-status plan "sync0")))
          (should (eq 'kept (monk-test-status plan "sync1")))
          (should (eq 'would-repair (monk-test-status plan "sync2")))
          (should (eq 'skipped (monk-test-status plan "far")))
          (should (string-match-p "not reachable" (monk-result-comment (monk-test-result plan "far"))))
          ;; one batch of the three dry runs; the unreachable one is not in it
          (should (equal '(("rsync" "rsync" "rsync")) batches))
          ;; the dry run's own time counts for its node, batched or not
          (should (> (monk-result-duration (monk-test-result plan "sync0")) 0.001))))
      ;; the prepared command is the dry run itself
      (let* ((r (car (monk-compile m (lambda (_m) (monk-rsync "one" (list (concat dir "s0/")) (concat dir "d9/") :archive t)))))
             (command (monk-check-prepare r m)))
        (should (equal "rsync" (car command)))
        (should (member "--dry-run" command))
        (let ((exec (apply #'monk-exec m (car command) (cdr command))))
          (should (numberp (monk-exec-seconds exec)))
          (should (equal (monk-check-finish r m exec) (monk-check r m)))))
      ;; git-push: the inspection is one ssh, prepared when the host answers
      (let* ((r (car (monk-compile m (lambda (_m)
                                        (monk-git-push "push" dir "box:src/x" :reachable "box")))))
             (command (cl-letf (((symbol-function 'monk-host-reachable-p) (lambda (&rest _) t)))
                        (monk-check-prepare r m))))
        (should (equal "ssh" (car command)))
        (should (member "box" command))
        (should (string-match-p "git rev-parse HEAD" (car (last command))))
        (cl-letf (((symbol-function 'monk-host-reachable-p) (lambda (&rest _) nil)))
          (should-not (monk-check-prepare r m)))))))

(ert-deftest monk-test-rsync-follow-links-file-list ()
  "Several file sources with -L land as files in the destination directory."
  (skip-unless (executable-find "rsync"))
  (require 'monk-sync)
  (monk-test-with-tmpdir dir
    (let ((real (concat dir "real"))
          (link (concat dir "link"))
          (dst (concat dir "out/")))
      (with-temp-file real (insert "r\n"))
      (make-symbolic-link real link)
      (make-directory dst)
      (let ((run (monk-test-converge (lambda (_m) (monk-rsync "files" (list link) dst :follow-links t)))))
        (should (eq 'repaired (monk-test-status run "files")))
        (should-not (file-symlink-p (concat dst "link")))
        (should (equal "r\n" (with-temp-buffer (insert-file-contents (concat dst "link")) (buffer-string))))))))

(ert-deftest monk-test-rsync-unreachable-is-skipped-with-probe ()
  ":reachable turns a dead host into a skip; without it, rsync's 255 is a failure."
  (require 'monk-sync)
  ;; `dead' resolves nowhere; this test is about the TCP probe and rsync's
  ;; own 255, both below the DNS check, so the offline skip is off
  (let ((m (monk-test-machine)) (monk-log-level nil) (monk-offline-policy 'fail))
    (cl-letf (((symbol-function 'monk-host-reachable-p) (lambda (&rest _) nil)))
      (let ((run (monk-converge m (lambda (_m) (monk-rsync "s" '("/x") "dead:x" :reachable "dead")) :passes 1)))
        (should (eq 'skipped (monk-test-status run "s")))
        (should (equal "dead is not reachable" (monk-result-comment (monk-test-result run "s"))))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (if (equal program "rsync")
                     (monk-exec-create :exit-code 255 :output "ssh: connect to host dead port 22: No route")
                   (ignore args)
                   (monk-exec-create :exit-code 0 :output "")))))
      (let ((run (monk-converge m (lambda (_m) (monk-rsync "s" '("/x") "dead:x")) :passes 1)))
        (should (eq 'failed (monk-test-status run "s")))
        (should (string-match-p "could not reach dead:x (ssh exit 255)" (monk-result-comment (monk-test-result run "s"))))))
    ;; a ProxyCommand helper missing on this host: exit 124 from
    ;; timeout(1) inside the ssh config, with the helper's own message;
    ;; the comment names the cause, not the 14-path argv
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (if (equal program "rsync")
                     (monk-exec-create :exit-code 124
                                       :output (concat "timeout: failed to run command \u2018hostlookup\u2019: No such file or directory\n"
                                                       "rsync: connection unexpectedly closed (0 bytes received so far) [sender]\n"
                                                       "rsync error: unexplained error (code 255) at io.c(232) [sender=3.4.1]\n"))
                   (ignore args)
                   (monk-exec-create :exit-code 0 :output "")))))
      (let* ((run (monk-converge m (lambda (_m) (monk-rsync "s" '("/x") "work:x")) :passes 1))
             (comment (monk-result-comment (monk-test-result run "s"))))
        (should (eq 'failed (monk-test-status run "s")))
        (should (string-match-p "could not reach work:x (ssh exit 124, a ProxyCommand or Match exec timed out)" comment))
        (should (string-match-p "hostlookup" comment))
        (should-not (string-match-p "rsync error" comment))
        (should-not (string-match-p "--itemize" comment))))
    ;; Monk's own 600 s kill is not an ssh helper timeout: the comment
    ;; says the transfer hung and quotes the last ssh lines
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (if (equal program "rsync")
                     (monk-exec-create :exit-code monk-exec-timeout-exit
                                       :output "debug1: Authenticating to work:22 as 't'\nmonk: rsync stopped after 600s (monk-exec-timeout)\n")
                   (ignore args)
                   (monk-exec-create :exit-code 0 :output "")))))
      (let* ((run (monk-converge m (lambda (_m) (monk-rsync "s" '("/x") "work:x")) :passes 1))
             (comment (monk-result-comment (monk-test-result run "s"))))
        (should (eq 'failed (monk-test-status run "s")))
        (should (string-match-p "hung for 600s before any transfer" comment))
        (should (string-match-p "Authenticating to work" comment))
        (should-not (string-match-p "ProxyCommand" comment))))
    ;; and when the machine slept meanwhile, the comment says that instead
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (if (equal program "rsync")
                     (monk-exec-create :exit-code monk-exec-timeout-exit
                                       :output (concat "monk: rsync stopped after 600s (monk-exec-timeout)\n"
                                                       monk-exec-slept-note "\n"))
                   (ignore args)
                   (monk-exec-create :exit-code 0 :output "")))))
      (let* ((run (monk-converge m (lambda (_m) (monk-rsync "s" '("/x") "work:x")) :passes 1))
             (comment (monk-result-comment (monk-test-result run "s"))))
        ;; interrupted: skipped with the reason, and the run is ok
        (should (eq 'skipped (monk-test-status run "s")))
        (should (monk-run-ok-p run))
        (should-not (monk-run-unreachable run))
        (should (string-match-p "the machine slept during the transfer to work:x (stopped after 600s); next run" comment))))))

(ert-deftest monk-test-host-reachable-p ()
  "A listening local port is reachable; a closed one is not; answers are cached per run."
  (require 'monk-sync)
  (let* ((server (make-network-process :name "monk-test-listen" :server t :host "127.0.0.1"
                                       :service t :noquery t))
         (port (process-contact server :service))
         (monk--current-run (monk-run-create)))
    (unwind-protect
        (progn
          (should (monk-host-reachable-p "127.0.0.1" port 1.0))
          (delete-process server)
          ;; cached: still yes inside this run
          (should (monk-host-reachable-p "127.0.0.1" port 1.0))
          (let ((monk--current-run (monk-run-create)))
            (should-not (monk-host-reachable-p "127.0.0.1" port 0.5))))
      (ignore-errors (delete-process server)))))

(ert-deftest monk-test-launchd-plist-and-check ()
  "The plist renders; check compares content and load state through faked launchctl."
  (let* ((m (monk-test-machine))
         (job '((ProgramArguments . ("/usr/bin/emacs" "--batch" "-f" "monk-agent-main"))
                (RunAtLoad . t) (KeepAlive . t) (ThrottleInterval . 30)
                (EnvironmentVariables . ((PATH . "/usr/bin:/bin")))))
         (xml (monk-launchd-plist "org.example.job" job)))
    (should (string-match-p "<key>Label</key><string>org.example.job</string>" xml))
    (should (string-match-p "<key>ProgramArguments</key><array><string>/usr/bin/emacs</string>" xml))
    (should (string-match-p "<key>KeepAlive</key><true/>" xml))
    (should (string-match-p "<key>ThrottleInterval</key><integer>30</integer>" xml))
    (should (string-match-p "<key>EnvironmentVariables</key><dict><key>PATH</key>" xml))
    (should (string-match-p "&lt;x&gt;" (monk-launchd-plist "l" '((Comment . "<x>")))))
    (monk-test-with-tmpdir dir
      (let ((monk-launchd-agent-directory (concat dir "agents/"))
            (r (monk-launchd-resource :name "org.example.job" :plist job))
            (loaded nil) (calls nil) (own-pid 4242))
        (make-directory (concat dir "agents"))
        (cl-letf (((symbol-function 'monk-exec)
                   (lambda (_m program &rest args)
                     (push (cons program (seq-take-while #'stringp args)) calls)
                     (pcase program
                       ("launchctl"
                        (pcase (car args)
                          ("print" (monk-exec-create :exit-code (if loaded 0 113)
                                                     :output (if loaded (format "\tpid = %d\n" own-pid) "")))
                          ("bootstrap" (setq loaded t) (monk-exec-create :exit-code 0 :output ""))
                          ("bootout" (setq loaded nil) (monk-exec-create :exit-code 0 :output ""))))
                       ("id" (monk-exec-create :exit-code 0 :output "501\n"))
                       (_ (monk-exec-create :exit-code 0 :output ""))))))
          (let ((monk--current-run (monk-run-create)))
            (should (equal '(:content t :loaded (nil t)) (monk-check r m)))
            (should (equal "wrote plist, loaded" (monk-repair r m (monk-check r m))))
            (should (equal xml (with-temp-buffer
                                 (insert-file-contents (concat dir "agents/org.example.job.plist"))
                                 (buffer-string))))
            (should (member '("launchctl" "bootstrap" "gui/501") 
                            (mapcar (lambda (c) (seq-take c 3)) calls)))
            (should-not (monk-check r m))
            ;; content change while loaded: bootout then bootstrap
            (setq calls nil)
            (oset r plist (cons '(Nice . 5) job))
            (should (equal "wrote plist, loaded" (monk-repair r m (monk-check r m))))
            (should (equal '("bootout" "bootstrap")
                           (delq nil (mapcar (lambda (c) (and (equal (car c) "launchctl")
                                                              (member (cadr c) '("bootout" "bootstrap"))
                                                              (cadr c)))
                                             (reverse calls)))))
            ;; the job is this very Emacs: never bootout, the note says why
            (setq calls nil own-pid (emacs-pid))
            (oset r plist (cons '(Nice . 10) job))
            (let ((note (monk-repair r m (monk-check r m))))
              (should (string-match-p "own job" note))
              (should-not (string-match-p "loaded" note)))
            (should-not (member "bootout" (mapcar #'cadr calls)))
            (should-not (member "bootstrap" (mapcar #'cadr calls)))))))))

(ert-deftest monk-test-launchd-bootout-waits-for-launchd ()
  "A bootstrap after bootout waits until launchctl print stops listing the job.
launchd removes a job after `bootout' returns; a bootstrap in that
window fails with EIO (seen on a Mac, 2026-12-05).  Here print keeps saying
loaded for two polls after the bootout.  When the job never leaves,
the repair fails with a clear reason instead of a bootstrap error."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (job '((ProgramArguments . ("/bin/sh" "-c" "sleep 1")) (KeepAlive . t)))
           (monk-launchd-agent-directory (concat dir "agents/"))
           (r (monk-launchd-resource :name "org.example.slow" :plist job))
           (loaded t) (lingering 0) (calls nil))
      (make-directory (concat dir "agents"))
      (with-temp-file (concat dir "agents/org.example.slow.plist") (insert "old"))
      (cl-letf (((symbol-function 'monk-exec)
                 (lambda (_m program &rest args)
                   (push (cons program (seq-take-while #'stringp args)) calls)
                   (pcase (cons program (car args))
                     (`("launchctl" . "print")
                      (if (> lingering 0)
                          (progn (cl-decf lingering) (monk-exec-create :exit-code 0 :output "\tpid = 7\n"))
                        (monk-exec-create :exit-code (if loaded 0 113) :output (if loaded "\tpid = 7\n" ""))))
                     (`("launchctl" . "bootstrap") (setq loaded t) (monk-exec-create :exit-code 0 :output ""))
                     (`("launchctl" . "bootout") (setq loaded nil lingering 2) (monk-exec-create :exit-code 0 :output ""))
                     (`("id" . "-u") (monk-exec-create :exit-code 0 :output "501\n"))
                     (_ (monk-exec-create :exit-code 0 :output "")))))
                ((symbol-function 'sit-for) (lambda (_seconds) (push '("sit-for") calls) t)))
        (let ((monk--current-run (monk-run-create)))
          (should (equal "wrote plist, loaded" (monk-repair r m (monk-check r m))))
          (let ((launchctl (delq nil (mapcar (lambda (c)
                                               (cond ((equal (car c) "sit-for") 'wait)
                                                     ((equal (car c) "launchctl") (intern (cadr c)))))
                                             (reverse calls)))))
            ;; after the bootout: two prints still list the job, each followed
            ;; by a wait, then a print that does not, then the bootstrap
            (should (equal '(print wait print wait print bootstrap)
                           (seq-drop launchctl (1+ (seq-position launchctl 'bootout)))))
            (should (= 1 (seq-count (lambda (c) (eq c 'bootstrap)) launchctl)))
            (should (= 1 (seq-count (lambda (c) (eq c 'bootout)) launchctl))))
          ;; the job never leaves: the repair says so, and no bootstrap runs
          (setq calls nil)
          (oset r plist (cons '(Nice . 5) job))
          (let ((monk-launchd-bootout-timeout 0.0))
            (setq lingering 1000)
            (let ((err (should-error (monk-repair r m (monk-check r m)) :type 'monk-resource-error)))
              (should (string-match-p "still lists gui/501/org.example.slow" (cadr err)))))
          (should-not (member "bootstrap" (mapcar #'cadr (seq-filter (lambda (c) (equal (car c) "launchctl")) calls)))))))))

(ert-deftest monk-test-process-running-p-builds-pgrep ()
  "The helper picks -f for a pattern, -x for an exact name, -u for a user,
and the answer is pgrep's exit code."
  (let ((m (monk-test-machine)) (calls nil) (found t))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (push (cons program (seq-take-while #'stringp args)) calls)
                 (monk-exec-create :exit-code (if found 0 1) :output ""))))
      (should (monk-process-running-p m "/Applications/X.app/"))
      (should (equal '("pgrep" "-f" "--" "/Applications/X.app/") (car calls)))
      (should (monk-process-running-p m "sshd" :exact t :user "root"))
      (should (equal '("pgrep" "-x" "-u" "root" "--" "sshd") (car calls)))
      (setq found nil)
      (should-not (monk-process-running-p m "nothing")))))

(ert-deftest monk-test-app-check-and-repair ()
  "An app is running when a process runs from inside its bundle; repair
opens it in the background or quits it through osascript; a missing
bundle is a skip, not a failure."
  (monk-test-with-tmpdir dir
    (let* ((darwin (monk-test-machine `((kernel . "Darwin") (os-family . "Darwin") (home . ,dir))))
           (monk-app-directory (concat dir "Applications/"))
           (bundle (concat monk-app-directory "Thing.app"))
           (running nil) (calls nil)
           (r (monk-app-resource :name "Thing"))
           (stop (monk-app-resource :name "Thing" :state 'stopped)))
      (cl-letf (((symbol-function 'monk-exec)
                 (lambda (_m program &rest args)
                   (push (cons program (seq-take-while #'stringp args)) calls)
                   (pcase program
                     ("pgrep" (monk-exec-create :exit-code (if running 0 1) :output ""))
                     ("open" (setq running t) (monk-exec-create :exit-code 0 :output ""))
                     ("osascript" (setq running nil) (monk-exec-create :exit-code 0 :output ""))
                     (_ (monk-exec-create :exit-code 0 :output ""))))))
        ;; not installed: skipped with the reason, no pgrep run
        (should (string-match-p "not installed" (monk-resource-skip-reason r darwin)))
        (should-not (member "pgrep" (mapcar #'car calls)))
        (make-directory bundle t)
        (should-not (monk-resource-skip-reason r darwin))
        ;; the pattern anchors on the bundle path, so a same-named
        ;; binary elsewhere does not count
        (should (equal (list :open bundle) (monk-check r darwin)))
        (should (equal (list "pgrep" "-f" "--" (concat "^" (regexp-quote bundle) "/"))
                       (car calls)))
        (should (equal (format "opened %s" bundle) (monk-repair r darwin (monk-check r darwin))))
        (should (equal (list "open" "-g" bundle) (car calls)))
        (should-not (monk-check r darwin))
        ;; stopped: quit through osascript, by app name
        (should (equal '(:quit "Thing") (monk-check stop darwin)))
        (should (equal "quit Thing" (monk-repair stop darwin (monk-check stop darwin))))
        (should (equal '("osascript" "-e" "quit app \"Thing\"") (car calls)))
        (should-not (monk-check stop darwin))
        ;; foreground open drops -g
        (let ((fg (monk-app-resource :name "Thing" :background nil)))
          (monk-repair fg darwin (list :open bundle))
          (should (equal (list "open" bundle) (car calls))))
        ;; a bad state is a resource error, not a silent kept
        (should-error (monk-check (monk-app-resource :name "Thing" :state 'paused) darwin)
                      :type 'monk-resource-error)))))

(ert-deftest monk-test-app-is-darwin-only ()
  "On Linux the app resource is skipped by class; pgrep never runs."
  (let* ((linux (monk-test-machine))
         (monk-log-level nil)
         (calls nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest _) (push program calls)
                 (monk-exec-create :exit-code 0 :output ""))))
      (let ((run (monk-converge linux (lambda (_m) (monk-app "X")))))
        (should (= 1 (monk-run-count run 'skipped)))
        (should-not (member "pgrep" calls))))))

(ert-deftest monk-test-agent-launchd-job ()
  (require 'monk-agent)
  (let* ((monk-agent-emacs "/opt/homebrew/bin/emacs")
         (monk-agent-load-path "/Users/x/source/monk/lisp")
         (job (monk-agent-launchd-job "/Users/x/policy.el")))
    (should (equal '("/opt/homebrew/bin/emacs" "--batch" "-L" "/Users/x/source/monk/lisp"
                     "-l" "/Users/x/policy.el" "-f" "monk-agent-main")
                   (alist-get 'ProgramArguments job)))
    (should (eq t (alist-get 'KeepAlive job)))
    (should (string-suffix-p "agent.log" (alist-get 'StandardOutPath job)))
    ;; a policy file's own batch entry
    (should (equal "my-local-agent"
                   (car (last (alist-get 'ProgramArguments
                                         (monk-agent-launchd-job "/Users/x/policy.el" 'my-local-agent))))))))

;;;; Salt bridge: high aggregation, import, completion, matchers

(defconst monk-test-salt-low-sls-json
  "{\"local\": [
  {\"state\": \"file\", \"name\": \"/tmp/w/a.txt\", \"__sls__\": \"demo\", \"__env__\": \"base\",
   \"__id__\": \"/tmp/w/a.txt\", \"contents\": \"hello\\n\", \"order\": 10000, \"fun\": \"managed\"},
  {\"state\": \"cmd\", \"name\": \"touch /tmp/w/b\", \"__sls__\": \"demo\", \"__env__\": \"base\",
   \"__id__\": \"touch-b\", \"creates\": \"/tmp/w/b\", \"order\": 10001, \"fun\": \"run\",
   \"require\": [{\"file\": \"/tmp/w/a.txt\"}]},
  {\"state\": \"cmd\", \"name\": \"echo last\", \"__sls__\": \"demo\", \"__env__\": \"base\",
   \"__id__\": \"last-one\", \"order\": 1010100, \"fun\": \"run\"}]}"
  "What state.show_low_sls demo printed on the sandbox (from the Salt review).")

(ert-deftest monk-test-salt-split-key-and-id ()
  (require 'monk-bridge)
  (should (equal '("file" . "managed") (monk-salt-split-key "file_|-/x_|-/x_|-managed")))
  (should (equal '("cmd" . "run") (monk-salt-split-key "cmd_|-touch-b_|-touch /tmp/w/b_|-run")))
  (should (equal "weird" (monk-salt-result-id "cmd_|-a_|-b_|-run" '((__id__ . "weird")))))
  (should (equal "a" (monk-salt-result-id "cmd_|-a_|-b_|-run" nil)))
  (should (null (monk-salt-result-id "bare" nil))))

(ert-deftest monk-test-salt-import-sls ()
  "Low chunks become monk-salt forms with requisites, in Salt's order."
  (require 'monk-bridge)
  (let ((m (monk-test-machine)))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m _p &rest args)
                 (should (member "state.show_low_sls" args))
                 (should (member "--file-root=/tmp/states" args))
                 (monk-exec-create :exit-code 0 :output monk-test-salt-low-sls-json))))
      (let ((forms (monk-salt-import-sls m "demo" "/tmp/states")))
        (should (= 3 (length forms)))
        (should (equal '(monk-salt "/tmp/w/a.txt" "file.managed" '((contents . "hello\n")))
                       (nth 0 forms)))
        (should (equal '(monk-salt "touch /tmp/w/b" "cmd.run" '((creates . "/tmp/w/b"))
                                   :id "touch-b" :require '("/tmp/w/a.txt"))
                       (nth 1 forms)))
        (should (equal "echo last" (nth 1 (nth 2 forms))))))))

(ert-deftest monk-test-salt-high-data-and-aggregate ()
  "Independent salt resources merge into one state.high with Salt requisites."
  (require 'monk-bridge)
  (let* ((a (monk-salt-resource :name "/x" :function "file.symlink" :args '((target . "/y"))))
         (b (monk-salt-resource :name "svc" :function "service.running" :args nil :watch '("/x")))
         (high (monk-salt-high-data (list a b))))
    (should (equal '(/x . ((file . (((name . "/x")) ((target . "/y")) ((order . 10000)) "symlink"))))
                   (car high)))
    (should (equal '(svc . ((service . (((name . "svc")) ((order . 10001))
                                        ((watch . (((file . "/x"))))) "running"))))
                   (cadr high)))
    (should (string-match-p "\"/x\":{\"file\":\\[{\"name\":\"/x\"}"
                            (monk-bridge--json-string high)))
    (let ((agg (monk-resource-aggregate a (list b) (monk-test-machine))))
      (should agg)
      (should (equal (list a b) (oref agg members)))
      (should (null (monk-resource-aggregate a (list (monk-salt-resource :name "s" :function "f.g" :sudo t))
                                             (monk-test-machine)))))))

(ert-deftest monk-test-salt-high-check-and-disaggregate ()
  "One state.high test call answers for every member; failures stay per member."
  (require 'monk-bridge)
  (let* ((m (monk-test-machine))
         (a (monk-salt-resource :name "/x" :function "file.symlink" :args '((target . "/y"))))
         (b (monk-salt-resource :name "/z" :function "file.directory" :args nil))
         (c (monk-salt-resource :name "bad" :function "test.fail_without_changes" :args nil))
         (agg (monk-resource-aggregate a (list b c) m))
         (calls nil)
         (monk-log-level nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m _p &rest args)
                 (push args calls)
                 (monk-exec-create
                  :exit-code 0
                  :output (concat "[WARNING ] noise on stderr\n"
                                  "{\"local\": {"
                                  "\"file_|-/x_|-/x_|-symlink\": {\"result\": null, \"changes\": {}, \"comment\": \"Symlink /x to /y is set for creation\", \"__id__\": \"/x\", \"__run_num__\": 0},"
                                  "\"file_|-/z_|-/z_|-directory\": {\"result\": true, \"changes\": {}, \"comment\": \"in place\", \"__id__\": \"/z\", \"__run_num__\": 1},"
                                  "\"test_|-bad_|-bad_|-fail_without_changes\": {\"result\": false, \"changes\": {}, \"comment\": \"Failure!\", \"__id__\": \"bad\", \"__run_num__\": 2}}}")))))
      (let ((changes (monk-check agg m)))
        (should (= 1 (length calls)))
        (should (member "state.high" (car calls)))
        (should (member "test=True" (car calls)))
        (should (equal '("/x" "bad") (mapcar #'car (plist-get changes :salt-high))))
        (should (equal "Symlink /x to /y is set for creation"
                       (plist-get (monk-resource-disaggregate agg a changes) :salt)))
        (should (null (monk-resource-disaggregate agg b changes)))
        (should (string-match-p "Failure" (plist-get (monk-resource-disaggregate agg c changes) :salt)))))))

(ert-deftest monk-test-salt-state-functions-cached ()
  (require 'monk-bridge)
  (let ((m (monk-test-machine)) (calls 0))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _)
                 (cl-incf calls)
                 (monk-exec-create :exit-code 0 :output "{\"local\": [\"file.managed\", \"file.symlink\"]}"))))
      (let ((monk--current-run (monk-run-create)))
        (should (equal '("file.managed" "file.symlink") (monk-salt-state-functions m)))
        (should (equal '("file.managed" "file.symlink") (monk-salt-state-functions m)))
        (should (= 1 calls))))))

(ert-deftest monk-test-salt-matcher-to-cell ()
  (require 'monk-bridge)
  (dolist (case '(("G@os_family:Debian" . (= (fact os-family) "Debian"))
                  ("G@os_family:MacOS" . (= (fact os-family) "Darwin"))
                  ("G@kernel:Darwin" . (class darwin))
                  ("G@os:Deb*" . (match (fact distribution) "\\`Deb.*\\'"))
                  ("P@os:(Ubuntu|Debian)" . (match (fact distribution) "\\`(Ubuntu|Debian)"))
                  ("I@role:web" . (= (var role) "web"))
                  ("J@role:w.b" . (match (var role) "\\`w.b"))
                  ("L@a,b" . (in (name) (list "a" "b")))
                  ("E@web.*" . (match (name) "\\`web.*"))
                  ("N@webs" . (group webs))
                  ("web*" . (match (name) "\\`web.*\\'"))
                  ("kamen" . (= (name) "kamen"))
                  ("G@os_family:Debian and not L@a,b"
                   . (and (= (fact os-family) "Debian") (not (in (name) (list "a" "b")))))
                  ("( G@os:Ubuntu or G@os:Debian ) and I@role:web"
                   . (and (or (= (fact distribution) "Ubuntu") (= (fact distribution) "Debian"))
                          (= (var role) "web")))
                  ("G@os_family:Debian not N@skip"
                   . (and (= (fact os-family) "Debian") (not (group skip))))))
    (should (equal (cdr case) (monk-salt-matcher-to-cell (car case)))))
  (should-error (monk-salt-matcher-to-cell "S@10.0.0.0/8") :type 'monk-guard-error)
  (should-error (monk-salt-matcher-to-cell "G@nokey") :type 'monk-guard-error)
  (should-error (monk-salt-matcher-to-cell "( G@a:b") :type 'monk-guard-error)
  ;; the translation evaluates
  (let ((machines (monk-test-cell-machines)))
    (should (equal "kamen" (monk-test-cell-names (monk-salt-matcher-to-cell "G@os_family:Debian") machines)))
    (should (equal "foxy,moi" (monk-test-cell-names (monk-salt-matcher-to-cell "G@kernel:Darwin and not L@kamen") machines)))))

(ert-deftest monk-test-bridge-parse-json-skips-noise ()
  (require 'monk-bridge)
  (should (equal '((local . 1)) (monk-bridge--parse-json "[ERROR   ] tls import failed\n{\"local\": 1}")))
  (should (null (monk-bridge--parse-json "garbage"))))

;;;; Plan and apply

(ert-deftest monk-test-plan-then-apply-as-planned ()
  "A plan predicts two changes; apply makes them; every verdict is as-planned."
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m)
                     (monk-directory (concat dir "d"))
                     (monk-file (concat dir "f") :content "x\n")
                     (monk-directory dir)))
           (m (monk-test-machine))
           (monk-log-level nil)
           (plan (monk-plan m policy))
           (untouched (not (file-exists-p (concat dir "d"))))
           (apply (monk-apply plan)))
      (should (monk-run-dry-run plan))
      (should (= 2 (monk-run-count plan 'would-repair)))
      (should (= 1 (monk-run-count plan 'kept)))
      (should untouched)
      (should-not (monk-run-dry-run apply))
      (should (eq plan (monk-run-plan apply)))
      (should (eq policy (monk-run-policy apply)))
      (should (= 2 (monk-run-count apply 'repaired)))
      (should (file-directory-p (concat dir "d")))
      (should (monk-run-as-planned-p apply))
      (should (equal '((as-planned . 3))
                     (monk-run-compare-counts (monk-run-compare plan apply))))
      (should (string-match-p "against plan: 3 as-planned" (monk-run-report-string apply))))))

(ert-deftest monk-test-plan-apply-detects-drift ()
  "The machine changes between plan and apply.
One planned change is already done (unfulfilled), one unplanned
change appears, and one resource fails."
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m)
                     (monk-directory (concat dir "planned"))
                     (monk-file (concat dir "stable") :content "same\n")
                     (monk-line-in-file (concat dir "fragile") "x")))
           (m (monk-test-machine))
           (monk-log-level nil))
      (with-temp-file (concat dir "stable") (insert "same\n"))
      (with-temp-file (concat dir "fragile") (insert "old\n"))
      (let ((plan (monk-plan m policy)))
        ;; Drift: someone creates planned, edits stable, deletes fragile.
        (make-directory (concat dir "planned"))
        (with-temp-file (concat dir "stable") (insert "edited\n"))
        (delete-file (concat dir "fragile"))
        (let* ((apply (monk-apply plan))
               (comparison (monk-run-compare plan apply)))
          (should-not (monk-run-as-planned-p apply))
          (should (eq 'unfulfilled (alist-get (cons "testbox" (concat dir "planned")) comparison nil nil #'equal)))
          (should (eq 'unplanned (alist-get (cons "testbox" (concat dir "stable")) comparison nil nil #'equal)))
          (should (eq 'failed-planned (alist-get (cons "testbox" (concat dir "fragile#x")) comparison nil nil #'equal)))
          (let ((report (monk-run-report-string apply)))
            (should (string-match-p "unfulfilled +testbox:" report))
            (should (string-match-p "unplanned +testbox:" report))))))))

(ert-deftest monk-test-plan-compare-new-and-missing ()
  "Policies that differ between plan and apply produce new and missing."
  (let* ((plan (monk-run-create :dry-run t :results
                                (list (monk-result-create :machine "m" :name "a" :status 'kept)
                                      (monk-result-create :machine "m" :name "gone" :status 'would-repair))))
         (apply (monk-run-create :plan plan :results
                                 (list (monk-result-create :machine "m" :name "a" :status 'kept)
                                       (monk-result-create :machine "m" :name "extra" :status 'repaired)))))
    (should (equal '((("m" . "a") . as-planned) (("m" . "extra") . new) (("m" . "gone") . missing))
                   (monk-run-compare plan apply)))
    (should-not (monk-run-as-planned-p apply))))

(ert-deftest monk-test-plan-verdict-table ()
  (let ((kept (monk-result-create :status 'kept))
        (would (monk-result-create :status 'would-repair))
        (did (monk-result-create :status 'repaired))
        (bad (monk-result-create :status 'failed))
        (part (monk-result-create :status 'partial)))
    (should (eq 'as-planned (monk--plan-verdict kept kept)))
    (should (eq 'as-planned (monk--plan-verdict would did)))
    (should (eq 'unfulfilled (monk--plan-verdict would kept)))
    (should (eq 'unplanned (monk--plan-verdict kept did)))
    (should (eq 'failed-planned (monk--plan-verdict would bad)))
    (should (eq 'failed-planned (monk--plan-verdict kept part)))
    (should (eq 'as-planned (monk--plan-verdict bad bad)))
    (should (eq 'as-planned (monk--plan-verdict part bad)))
    (should (eq 'new (monk--plan-verdict nil did)))
    (should (eq 'missing (monk--plan-verdict would nil)))))

(ert-deftest monk-test-apply-requires-a-plan ()
  (let ((real (monk-run-create :dry-run nil)))
    (should-error (monk-apply real) :type 'monk-policy-error)))

(ert-deftest monk-test-apply-overrides-options-but-records-them ()
  "Options recorded on the plan repeat on apply; :plan is a link, not an option."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (plan (monk-plan m (lambda (_m) (monk-directory (concat dir "d"))) :passes 2))
           (apply (monk-apply plan :passes 4)))
      (should (equal 2 (plist-get (monk-run-options plan) :passes)))
      (should (eq t (plist-get (monk-run-options plan) :dry-run)))
      (should (equal 4 (plist-get (monk-run-options apply) :passes)))
      (should-not (plist-member (monk-run-options apply) :plan))
      (should (eq plan (monk-run-plan apply))))))

(ert-deftest monk-test-ui-plan-and-apply-views ()
  "The report buffer shows a Would column for a plan and a Plan column for an apply."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m) (monk-directory (concat dir "d"))))
           (m (monk-test-machine))
           (monk-log-level nil)
           (monk-ui-style 'text)
           (monk-ui-unicode nil)
           (plan (monk-plan m policy)))
      (with-temp-buffer
        (monk-ui-mode)
        (setq monk-ui--run plan)
        (monk-ui-refresh)
        (should (equal "Would" (car (aref monk-ui--columns 4))))
        (should (= 8 (length monk-ui--columns)))
        (let ((header (substring-no-properties (monk-ui--header-line))))
          (should (string-match-p "PLAN" header))
          (should (string-match-p "to apply" header)))
        (let ((apply (monk-apply plan)))
          (setq monk-ui--run apply)
          (monk-ui-refresh)
          (should (= 9 (length monk-ui--columns)))
          (should (equal "Plan" (car (aref monk-ui--columns 7))))
          (let ((row (cadr (car (monk-ui--entries)))))
            (should (equal "= as planned" (substring-no-properties (aref row 7)))))
          (let ((header (substring-no-properties (monk-ui--header-line))))
            (should (string-match-p "APPLY +from plan" header))
            (should (string-match-p "= 1" header))))))))

(ert-deftest monk-test-ui-plan-cell-names-drift ()
  (require 'monk-ui)
  (let ((monk-ui-unicode nil))
    (should (equal "+ 2 o 1"
                   (substring-no-properties
                    (monk-ui--machine-plan-cell
                     "m" '((("m" . "a") . unplanned) (("m" . "b") . unplanned)
                           (("m" . "c") . unfulfilled) (("m" . "d") . as-planned)
                           (("other" . "e") . unplanned))))))))

;;;; Resource paths and partial runs

(ert-deftest monk-test-resource-paths ()
  (let* ((m (monk-test-machine))
         (resources (monk-compile
                     m (lambda (_m)
                         (monk-directory "~/d")
                         (monk-symlink "~/l" "~/t")
                         (monk-file "~/f" :content "x")
                         (monk-line-in-file "~/g" "x")
                         (monk-absent "~/a")
                         (monk-cron "c" "* * * * *" "true")
                         (monk-git "~/repo" "u")
                         (monk-command "k" "true" :creates "~/made")
                         (monk-command "bare" "true")))))
    (should (equal '(("~/d") ("~/l" "~/t") ("~/f") ("~/g") ("~/a") nil ("~/repo/.git") ("~/made") nil)
                   (mapcar #'monk-resource-paths resources)))))

(ert-deftest monk-test-select-nodes-closes-over-dependents ()
  "Selecting a resource also selects what watches or requires it, transitively."
  (let* ((m (monk-test-machine))
         (nodes (monk--nodes-for
                 (list m)
                 (lambda (_m)
                   (monk-file "/tmp/conf" :content "x")
                   (monk-command "svc" "true" :watch '("/tmp/conf"))
                   (monk-command "after-svc" "true" :require '("svc"))
                   (monk-command "unrelated" "true"))))
         (selected (monk-select-nodes nodes '(("testbox" . "/tmp/conf")))))
    (should (equal '("/tmp/conf" "svc" "after-svc")
                   (mapcar (lambda (n) (oref (monk-node-resource n) name)) selected)))
    (should-not (monk-node-selected (car (last nodes))))))

(ert-deftest monk-test-orchestrate-only ()
  "With :only, unselected nodes are skipped and count as satisfied for requires."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (policy (lambda (_m)
                     (monk-directory (concat dir "base"))
                     (monk-file (concat dir "conf") :content "x" :require (list (concat dir "base")))
                     (monk-directory (concat dir "other"))))
           (run (monk-orchestrate (list m) policy
                                  :only (list (cons "testbox" (concat dir "conf"))))))
      (should (eq 'skipped (monk-test-status run (concat dir "base"))))
      (should (equal monk-skip-not-selected
                     (monk-result-comment (monk-test-result run (concat dir "base")))))
      ;; conf requires base; base was not selected, so it counts as fine.
      (should (eq 'repaired (monk-test-status run (concat dir "conf"))))
      (should (eq 'skipped (monk-test-status run (concat dir "other"))))
      (should-not (file-exists-p (concat dir "other")))
      (should (equal (list (cons "testbox" (concat dir "conf")))
                     (plist-get (monk-run-options run) :only)))
      ;; the summaries name what a partial run left out instead of
      ;; counting it as skipped
      (should (= 2 (monk-run-unselected-count run)))
      (should (string-match-p "0 skipped, 2 not selected" (monk-run-summary run)))
      (require 'monk-cli)
      (let ((line (substring-no-properties (monk-cli-summary-line run))))
        (should (string-match-p "1 repaired" line))
        (should-not (string-match-p "skipped" line))
        (should-not (string-match-p "dry run" line))
        (should (string-match-p "partial: 1 of 3" line)))
      ;; a plan is marked as one, first
      (let* ((plan (monk-orchestrate (list m) policy :dry-run t))
             (line (substring-no-properties (monk-cli-summary-line plan))))
        (should (string-match-p "\\`\\(◌\\|PLAN\\) dry run" line))))))

;;;; Watch

(require 'monk-watch)

(defmacro monk-test-with-watch (dir-var policy &rest body)
  "Start a watch over POLICY on a test machine in a temp dir bound to DIR-VAR."
  (declare (indent 2))
  `(monk-test-with-tmpdir ,dir-var
     (let ((monk-log-level nil)
           (monk-watch-debounce 0.05)
           (monk-watch-settle 0.0)
           (monk-watch-mode 'assisted)
           (monk-report-function #'ignore)
           (m (monk-test-machine)))
       (unwind-protect
           (cl-letf (((symbol-function 'file-notify-add-watch)
                      (lambda (&rest _) (cl-gensym "desc")))
                     ((symbol-function 'file-notify-rm-watch) #'ignore)
                     ((symbol-function 'file-notify-valid-p) (lambda (_) t))
                     ((symbol-value 'file-notify--library) 'test)
                     ((symbol-value 'monk-watch--delivery) 'yes)
                    ((symbol-value 'noninteractive) nil))
             (monk-watch-start m ,policy)
             ,@body)
         (monk-watch-stop)))))

(defun monk-test-fire (file &optional action)
  "Inject a filenotify event for FILE and let the debounce timer run."
  (monk-watch--on-event (list 'desc (or action 'changed) file))
  (let ((deadline (+ (float-time) 2)))
    (while (and (monk-watch-pending monk-watch--current) (< (float-time) deadline))
      (sit-for 0.02))))

(ert-deftest monk-test-watch-index-and-lookup ()
  (monk-test-with-watch dir
      (lambda (_m)
        (monk-directory (concat dir "d"))
        (monk-file (concat dir "d/inner") :content "x")
        (monk-file (concat dir "f") :content "y"))
    (let ((w monk-watch--current))
      ;; Two parent directories: dir and dir/d.
      (should (= 2 (length (monk-watch-path-index w))))
      (should (equal (list (concat dir "f"))
                     (mapcar (lambda (n) (oref (monk-node-resource n) name))
                             (monk-watch--nodes-for-file w (concat dir "f")))))
      ;; A file inside a managed directory maps to its own resource only:
      ;; the directory manages its mode and owner, which a file written
      ;; inside it cannot change, so scratch files under it are not drift.
      (should (equal (list (concat dir "d/inner"))
                     (mapcar (lambda (n) (oref (monk-node-resource n) name))
                             (monk-watch--nodes-for-file w (concat dir "d/inner")))))
      (should-not (monk-watch--nodes-for-file w (concat dir "d/scratch")))
      ;; the directory itself still is
      (should (equal (list (concat dir "d"))
                     (mapcar (lambda (n) (oref (monk-node-resource n) name))
                             (monk-watch--nodes-for-file w (concat dir "d")))))
      (should-not (monk-watch--nodes-for-file w (concat dir "stranger"))))))

(ert-deftest monk-test-watch-assisted-plans-only-affected ()
  "Drift on one file yields a dry run restricted to that resource and dependents."
  (monk-test-with-watch dir
      (lambda (_m)
        (monk-file (concat dir "conf") :content "x")
        (monk-command "handler" "true" :watch (list (concat dir "conf")))
        (monk-file (concat dir "other") :content "y"))
    (let (runs)
      (add-hook 'monk-watch-functions (lambda (e d) (when (eq e 'run) (push (plist-get d :run) runs))))
      (with-temp-file (concat dir "conf") (insert "drifted"))
      (monk-test-fire (concat dir "conf"))
      (should (= 1 (length runs)))
      (let ((run (car runs)))
        (should (monk-run-dry-run run))
        (should (eq 'would-repair (monk-test-status run (concat dir "conf"))))
        (should (eq 'skipped (monk-test-status run (concat dir "other"))))
        (should (equal (list (cons "testbox" (concat dir "conf")))
                       (mapcar #'car (monk-run-reasons run))))
        (should (string-match-p "changed .*conf" (cdar (monk-run-reasons run))))
        (should (string-match-p "triggered by drift" (monk-run-report-string run))))
      ;; Nothing was repaired.
      (should (equal "drifted" (with-temp-buffer (insert-file-contents (concat dir "conf")) (buffer-string)))))))

(ert-deftest monk-test-watch-autopilot-repairs ()
  (monk-test-with-watch dir
      (lambda (_m) (monk-file (concat dir "conf") :content "x"))
    (setq monk-watch-mode 'autopilot)
    (with-temp-file (concat dir "conf") (insert "drifted"))
    (monk-test-fire (concat dir "conf"))
    (should (equal "x" (with-temp-buffer (insert-file-contents (concat dir "conf")) (buffer-string))))
    (should (= 1 (monk-watch-runs monk-watch--current)))))

(ert-deftest monk-test-watch-debounce-coalesces ()
  "A burst of events on several files makes one run with all keys."
  (monk-test-with-watch dir
      (lambda (_m)
        (monk-file (concat dir "a") :content "x")
        (monk-file (concat dir "b") :content "y"))
    (let (runs)
      (add-hook 'monk-watch-functions (lambda (e d) (when (eq e 'run) (push d runs))))
      (monk-watch--on-event (list 'desc 'changed (concat dir "a")))
      (monk-watch--on-event (list 'desc 'changed (concat dir "b")))
      (monk-watch--on-event (list 'desc 'changed (concat dir "a")))
      (monk-test-fire (concat dir "b"))
      (should (= 1 (length runs)))
      (should (= 2 (length (plist-get (car runs) :keys)))))))

(ert-deftest monk-test-watch-suppresses-own-writes ()
  "Events during a run and within the settle window are dropped."
  (monk-test-with-watch dir
      (lambda (_m) (monk-file (concat dir "conf") :content "x"))
    (let ((monk-watch--running t))
      (monk-watch--on-event (list 'desc 'changed (concat dir "conf")))
      (should-not (monk-watch-pending monk-watch--current)))
    (let ((monk-watch-settle 60))
      (setf (monk-watch-last-run-end monk-watch--current) (float-time))
      (monk-watch--on-event (list 'desc 'changed (concat dir "conf")))
      (should-not (monk-watch-pending monk-watch--current)))))

(ert-deftest monk-test-watch-poll-remote ()
  "Polling a remote machine turns would-repair into drift keys."
  (monk-test-with-tmpdir dir
    (let* ((monk-log-level nil)
           (monk-watch-settle 0.0)
           (monk-report-function #'ignore)
           (remote (monk-machine :name "far" :address "far.example"))
           (policy (lambda (_m) (monk-file (concat dir "conf") :content "x")))
           (probe (monk-run-create :dry-run t :results
                                   (list (monk-result-create :machine "far" :name (concat dir "conf")
                                                             :status 'would-repair)))))
      (oset remote facts monk-test-fake-facts)
      (oset remote classes (monk-hard-classes remote))
      (cl-letf (((symbol-function 'monk-plan) (lambda (&rest _) probe))
                ((symbol-function 'run-at-time) (lambda (&rest _) 'timer))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-value 'monk-watch--delivery) 'no))
        (unwind-protect
            (progn
              (monk-watch-start remote policy)
              (should (null (monk-watch-path-index monk-watch--current)))
              (monk-watch--poll)
              (should (equal (list (cons "far" (concat dir "conf")))
                             (monk-watch-pending monk-watch--current)))
              (should (string-match-p "poll" (cdar (monk-watch-pending-reasons monk-watch--current)))))
          (monk-watch-stop))))))

(ert-deftest monk-test-watch-stop-clears ()
  (monk-test-with-watch dir (lambda (_m) (monk-file (concat dir "f") :content "x"))
    (should (monk-watch-active-p))
    (should (stringp (monk-watch-status)))
    (monk-watch-stop)
    (should-not (monk-watch-active-p))
    (should-not (monk-watch-status))))

(ert-deftest monk-test-watch-probe ()
  "The delivery probe returns a boolean, caches it, and cleans up after itself."
  (let ((before (directory-files temporary-file-directory nil "monk-probe"))
        (monk-watch--delivery nil)
        (noninteractive nil)
        (monk-watch-probe-timeout 0.2))
    (should (memq (monk-watch-notifications-work-p) '(t nil)))
    (should (memq monk-watch--delivery '(yes no)))
    (should (equal before (directory-files temporary-file-directory nil "monk-probe"))))
  (let ((monk-watch--delivery 'no) (noninteractive nil))
    (should-not (monk-watch-notifications-work-p)))
  (let ((monk-watch--delivery 'yes) (noninteractive nil))
    (should (monk-watch-notifications-work-p))))

(ert-deftest monk-test-watch-live-inotify ()
  "With delivered notifications, a write to a managed file fires a run.
Skipped where the kernel delivers no events: the sandbox that runs
this suite reports inotify and delivers nothing."
  (skip-unless (let ((monk-watch--delivery nil)
                     (monk-watch-probe-timeout 0.3))
                 (monk-watch-notifications-work-p)))
  (monk-test-with-tmpdir dir
    (let ((monk-log-level nil)
          (monk-watch-debounce 0.05)
          (monk-watch-settle 0.0)
          (monk-watch-mode 'autopilot)
          (monk-report-function #'ignore)
          (m (monk-test-machine))
          (conf (concat dir "conf")))
      (with-temp-file conf (insert "x"))
      (unwind-protect
          (progn
            (monk-watch-start m (lambda (_m) (monk-file conf :content "x")))
            (should (= 1 (length (monk-watch-descriptors monk-watch--current))))
            (with-temp-file conf (insert "drifted"))
            (let ((deadline (+ (float-time) 3)))
              (while (and (< (monk-watch-runs monk-watch--current) 1) (< (float-time) deadline))
                (accept-process-output nil 0.05)
                (sit-for 0.02)))
            (should (= 1 (monk-watch-runs monk-watch--current)))
            (should (equal "x" (with-temp-buffer (insert-file-contents conf) (buffer-string)))))
        (monk-watch-stop)))))

;;;; Events and the agent

(require 'monk-event)
(require 'monk-agent)

(ert-deftest monk-test-event-result-round-trip ()
  "A result serializes to one JSON line and parses back to the same values."
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge
                 (lambda (_m)
                   (monk-file (concat dir "f") :content "x\n")
                   (monk-directory dir))))
           (events (monk-run-events run))
           (lines (mapcar #'monk-event-line events)))
      (should (= 4 (length events)))
      (should (equal '("run-start" "result" "result" "run-end")
                     (mapcar (lambda (e) (alist-get 'event e)) events)))
      (dolist (line lines)
        (should (string-suffix-p "\n" line))
        (should-not (string-match-p "\n." line))
        (should (monk-event-parse line)))
      (let* ((parsed (mapcar (lambda (l) (monk-event-parse (string-trim l))) lines))
             (back (monk-events-to-run parsed))
             (orig (monk-test-result run (concat dir "f")))
             (copy (monk-test-result back (concat dir "f"))))
        (should (equal '("testbox") (mapcar (lambda (m) (oref m name)) (monk-run-machines back))))
        (should (= 2 (length (monk-run-results back))))
        (should (eq 'repaired (monk-result-status copy)))
        (should (equal (monk-result-diff-text orig) (monk-result-diff-text copy)))
        (should (equal (monk-result-comment orig) (monk-result-comment copy)))
        (should (= 1.0 (monk-result-degree copy)))
        ;; changes come back as the plist every consumer expects
        (should (equal '(:create t) (monk-result-changes copy)))
        (should (equal (monk-run-passes run) (monk-run-passes back)))
        (should-not (monk-run-dry-run back))
        (should (string-match-p "\"status\":\"repaired\"" (nth 1 lines)))
        (should (string-match-p "\"changed\":true" (nth 1 lines)))
        (should (string-match-p (format "\"rgi\":%d" monk-event-version) (car lines)))))))

(ert-deftest monk-test-event-jsonable ()
  (should (equal "sym" (monk-event--jsonable 'sym)))
  (should (equal [1 "a" "(k . v)"] (monk-event--jsonable '(1 a (k . v)))))
  (should (equal "(k . v)" (monk-event--jsonable '(k . v))))
  (should (equal '((k . "v") (n . 2)) (monk-event--jsonable '((k . v) (n . 2)))))
  (should (equal '((create . t) (mode . [420 448]))
                 (monk-event--plist-to-alist '(:create t :mode (420 448)))))
  ;; Every event of a real run must serialize without error.
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge (lambda (_m) (monk-symlink (concat dir "l") "/t")))))
      (dolist (e (monk-run-events run))
        (should (stringp (monk-event--json e)))))))

(ert-deftest monk-test-event-run-end-fields ()
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge
                 (lambda (_m)
                   (monk-file (concat dir "f") :content "hello\n")
                   (monk-line-in-file (concat dir "f") "world" :create t))
                 :passes 5))
           (end (monk-event-run 'run-end run)))
      (should (eq t (alist-get 'ok end)))
      (should (eq :false (alist-get 'converged end)))
      (should (= 2 (length (alist-get 'flapping end))))
      ;; A parsed run-end serializes again: vectors, not lists, for arrays.
      (should (stringp (monk-event--json (monk-event-parse (monk-event--json end)))))
      (should (stringp (alist-get 'summary end))))))

(ert-deftest monk-test-agent-record-appends-ledger ()
  "The agent report function appends one line per event to the ledger."
  (monk-test-with-tmpdir dir
    (let* ((monk-agent-ledger-file (concat dir "state/events.ndjson"))
           (monk-log-level nil)
           (run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
        (monk-agent--report run)
        (monk-agent--report run))
      (let ((lines (with-temp-buffer
                     (insert-file-contents monk-agent-ledger-file)
                     (split-string (buffer-string) "\n" t))))
        (should (= 6 (length lines)))
        (should (cl-every #'monk-event-parse lines))))))

(ert-deftest monk-test-agent-observe-filter-splits-lines ()
  "Partial chunks are buffered until a newline completes the line."
  (let* ((seen nil)
         (monk-agent-observe-functions (list (lambda (e) (push (alist-get 'name e) seen))))
         (proc (start-process "monk-test-cat" nil "cat")))
    (unwind-protect
        (progn
          (monk-agent--observe-filter proc "{\"event\":\"result\",\"na")
          (should-not seen)
          (monk-agent--observe-filter proc "me\":\"a\"}\n{\"event\":\"result\",\"name\":\"b\"}\n{\"ev")
          (should (equal '("b" "a") seen))
          (monk-agent--observe-filter proc "ent\":\"result\",\"name\":\"c\"}\n")
          (should (equal '("c" "b" "a") seen)))
      (delete-process proc))))

(ert-deftest monk-test-agent-main-runs-and-stops ()
  "The agent converges on start, then leaves its loop when told to."
  (monk-test-with-tmpdir dir
    (let* ((monk-agent-ledger-file (concat dir "events.ndjson"))
           (monk-log-level nil)
           (monk-batch-policy (lambda (_m) (monk-directory (concat dir "d"))))
           (monk-agent-full-interval 3600)
           (monk-watch--delivery 'no))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil))
                ((symbol-function 'file-notify-add-watch) (lambda (&rest _) 'd))
                ((symbol-function 'file-notify-rm-watch) #'ignore)
                ((symbol-function 'file-notify-valid-p) (lambda (_) t))
                ((symbol-value 'file-notify--library) 'test)
                ;; Stop after the first wait.
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _) (monk-agent-stop) nil)))
        (monk-agent-main))
      (should (file-directory-p (concat dir "d")))
      (should (file-exists-p monk-agent-ledger-file))
      (should-not (monk-watch-active-p))
      (should-not monk-agent--full-timer))))

(ert-deftest monk-test-agent-units-text ()
  "Unit files carry the right sections, and the socket unit is inetd style."
  (let ((monk-agent-emacs "/usr/bin/emacs")
        (monk-agent-load-path "/opt/monk/lisp")
        (monk-agent-policy-file "/etc/monk/policy.el"))
    (let ((svc (monk-agent-service-unit)))
      (should (string-match-p "^ExecStart=/usr/bin/emacs --batch --no-site-file -L /opt/monk/lisp -l /etc/monk/policy.el -f monk-agent-main$" svc))
      (should (string-match-p "^Restart=on-failure$" svc))
      (should (string-match-p "^SuccessExitStatus=15$" svc))
      (should (string-match-p "^StateDirectory=monk$" svc))
      (should (string-match-p "^WantedBy=multi-user.target$" svc)))
    (let ((usvc (monk-agent-service-unit t)))
      (should-not (string-match-p "StateDirectory" usvc))
      (should (string-match-p "^WantedBy=default.target$" usvc)))
    (let ((sock (monk-agent-socket-unit)))
      (should (string-match-p "^ListenStream=/run/monk/agent.sock$" sock))
      (should (string-match-p "^Accept=yes$" sock)))
    (let ((tmpl (monk-agent-template-unit)))
      (should (string-match-p "^StandardInput=socket$" tmpl))
      (should (string-match-p "-f monk-agent-serve$" tmpl)))))

(ert-deftest monk-test-agent-units-policy-fragment ()
  "The policy fragment compiles to three resources with the socket watching its template."
  (let* ((m (monk-test-machine))
         (monk-agent-load-path "/opt/monk/lisp")
         (monk-agent-policy-file "/etc/monk/policy.el")
         (resources (monk-compile m (lambda (_m) (monk-agent-units)))))
    (should (equal '("monk-agent.service" "/etc/systemd/system/monk-agent@.service" "monk-agent.socket")
                   (mapcar (lambda (r) (oref r name)) resources)))
    (should (equal '("/etc/systemd/system/monk-agent@.service")
                   (oref (nth 2 resources) watch)))
    (should (eq 'daemon-reload (oref (nth 2 resources) watch-action)))
    (should (= 1 (length (monk-compile m (lambda (_m) (monk-agent-units :socket nil))))))))

(ert-deftest monk-test-agent-handle-status-and-tail ()
  (monk-test-with-tmpdir dir
    (let* ((monk-agent-ledger-file (concat dir "events.ndjson"))
           (monk-log-level nil)
           (run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
        (monk-agent-record run))
      (let* ((out (with-output-to-string (monk-agent-handle '((op . "status")))))
             (resp (monk-event-parse (string-trim out))))
        (should (eq t (alist-get 'ok resp)))
        (should (equal "status" (alist-get 'op resp)))
        (should (equal "run-end" (alist-get 'event (alist-get 'last_run resp))))
        (should (eq :false (alist-get 'agent_active resp))))
      (let* ((out (with-output-to-string (monk-agent-handle '((op . "tail") (n . 2)))))
             (lines (split-string out "\n" t)))
        ;; two ledger lines plus the ok line
        (should (= 3 (length lines)))
        (should (equal "tail" (alist-get 'op (monk-event-parse (car (last lines)))))))
      (let* ((out (with-output-to-string (monk-agent-handle '((op . "bogus")))))
             (resp (monk-event-parse (string-trim out))))
        (should (eq :false (alist-get 'ok resp)))
        (should (string-match-p "unknown op" (alist-get 'error resp)))))))

(ert-deftest monk-test-agent-handle-plan-streams-events ()
  "A plan request streams one result line per node and ends with run-end."
  (monk-test-with-tmpdir dir
    (let* ((monk-agent-ledger-file (concat dir "events.ndjson"))
           (monk-log-level nil)
           (monk-batch-policy (lambda (_m)
                                (monk-directory (concat dir "a"))
                                (monk-directory (concat dir "b"))))
           (fake (monk-test-machine))
           (out (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil))
                          ((symbol-function 'monk-local-machine) (lambda (&rest _) fake)))
                  (with-output-to-string (monk-agent-handle '((op . "plan"))))))
           (events (mapcar #'monk-event-parse (split-string out "\n" t))))
      (should (equal '("result" "result" "run-end") (mapcar (lambda (e) (alist-get 'event e)) events)))
      (should (equal "would-repair" (alist-get 'status (car events))))
      (should-not (file-exists-p (concat dir "a")))
      ;; The controller side rebuilds a run from exactly these lines.
      (let ((run (monk-events-to-run events)))
        (should (monk-run-dry-run run))
        (should (= 2 (monk-run-count run 'would-repair)))))))

(ert-deftest monk-test-agent-respond-drops-lines-for-a-client-that-hung-up ()
  "No connection means stdout; a dead connection means nothing at all.
2026-12-09: a SwiftBar client sent a run request through Apple's nc,
which half-closes at EOF on stdin.  Emacs took that as a hang-up and
every result line went to the agent's terminal instead."
  (skip-unless (featurep 'make-network-process))
  (monk-test-with-tmpdir dir
    (let* ((path (concat dir "s.sock"))
           (server (make-network-process :name "monk-test-respond" :server t :family 'local
                                         :service path :noquery t))
           (client (make-network-process :name "monk-test-respond-client" :family 'local
                                         :service path :noquery t)))
      (unwind-protect
          (progn
            (should (equal "{\"op\":\"x\"}\n"
                           (let ((monk-agent--respond-to nil))
                             (with-output-to-string (monk-agent--respond '((op . "x")))))))
            (delete-process client)
            (should-not (process-live-p client))
            (should (equal ""
                           (let ((monk-agent--respond-to client))
                             (with-output-to-string (monk-agent--respond '((op . "x"))))))))
        (ignore-errors (delete-process client))
        (ignore-errors (delete-process server))))))

(ert-deftest monk-test-agent-query-parses-socat-output ()
  (let ((m (monk-test-machine)))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (should (equal "socat" program))
                 (should (member "UNIX-CONNECT:/run/monk/agent.sock" args))
                 (should (string-match-p "\"op\":\"status\"" (cadr (memq :input args))))
                 (monk-exec-create :exit-code 0
                                   :output "{\"op\":\"status\",\"ok\":true,\"host\":\"far\"}\n"))))
      (should (equal "far" (alist-get 'host (monk-agent-status m)))))))

;;;; etcd, against a fake gateway

(require 'monk-etcd)

(defvar monk-test-etcd--store nil "Alist of (KEY . VALUE) in the fake gateway.")
(defvar monk-test-etcd--leases 0)
(defvar monk-test-etcd--watchers nil "List of (PROC . PREFIX) streaming watchers.")

(defun monk-test-etcd--b64 (s) (base64-encode-string (encode-coding-string s 'utf-8) t))
(defun monk-test-etcd--unb64 (s) (decode-coding-string (base64-decode-string s) 'utf-8))

(defun monk-test-etcd--notify (kind key value)
  "Push a watch frame to every watcher whose prefix covers KEY."
  (dolist (w monk-test-etcd--watchers)
    (when (and (process-live-p (car w)) (string-prefix-p (cdr w) key))
      (process-send-string
       (car w)
       (concat (json-serialize
                `((result . ((events . [((type . ,(if (eq kind 'delete) "DELETE" "PUT"))
                                          (kv . ((key . ,(monk-test-etcd--b64 key))
                                                 ,@(and value `((value . ,(monk-test-etcd--b64 value)))))))])))))
               "\n")))))

(defun monk-test-etcd--handle (path body)
  "Return the JSON reply alist for PATH with BODY alist."
  (let* ((key (and (alist-get 'key body) (monk-test-etcd--unb64 (alist-get 'key body))))
         (end (and (alist-get 'range_end body) (monk-test-etcd--unb64 (alist-get 'range_end body)))))
    (pcase path
      ("/v3/kv/put"
       (let ((value (monk-test-etcd--unb64 (alist-get 'value body))))
         (setf (alist-get key monk-test-etcd--store nil nil #'equal) value)
         (monk-test-etcd--notify 'put key value)
         '((header . ((revision . "1"))))))
      ("/v3/kv/range"
       (let ((hits (seq-filter (lambda (c) (if end
                                               (and (string< (car c) end) (not (string< (car c) key)))
                                             (equal (car c) key)))
                               monk-test-etcd--store)))
         `((kvs . ,(vconcat (mapcar (lambda (c) `((key . ,(monk-test-etcd--b64 (car c)))
                                                  (value . ,(monk-test-etcd--b64 (cdr c)))))
                                    (sort (copy-sequence hits) (lambda (a b) (string< (car a) (car b))))))))))
      ("/v3/kv/deleterange"
       (let ((before (length monk-test-etcd--store)))
         (setq monk-test-etcd--store
               (seq-remove (lambda (c)
                             (let ((hit (if end (and (string< (car c) end) (not (string< (car c) key)))
                                          (equal (car c) key))))
                               (when hit (monk-test-etcd--notify 'delete (car c) nil))
                               hit))
                           monk-test-etcd--store))
         `((deleted . ,(- before (length monk-test-etcd--store))))))
      ("/v3/lease/grant" `((ID . ,(number-to-string (cl-incf monk-test-etcd--leases))) (TTL . ,(alist-get 'TTL body))))
      ("/v3/lease/keepalive" `((result . ((ID . ,(alist-get 'ID body)) (TTL . 30)))))
      (_ nil))))

(defun monk-test-etcd--filter (proc chunk)
  (let ((buf (concat (or (process-get proc 'partial) "") chunk)))
    (process-put proc 'partial buf)
    (when (string-match "\r\n\r\n" buf)
      (let* ((head (substring buf 0 (match-beginning 0)))
             (rest (substring buf (match-end 0)))
             (len (and (string-match "Content-Length: \\([0-9]+\\)" head)
                       (string-to-number (match-string 1 head))))
             (path (and (string-match "^POST \\([^ ]+\\)" head) (match-string 1 head))))
        (when (and len (>= (string-bytes rest) len))
          (process-put proc 'partial "")
          (let ((body (json-parse-string rest :object-type 'alist :array-type 'list
                                         :null-object nil :false-object :false)))
            (if (equal path "/v3/watch")
                (progn
                  (push (cons proc (monk-test-etcd--unb64
                                    (alist-get 'key (alist-get 'create_request body))))
                        monk-test-etcd--watchers)
                  (process-send-string proc "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n")
                  (process-send-string proc "{\"result\":{\"created\":true}}\n"))
              (let* ((reply (monk-test-etcd--handle path body))
                     (text (if reply (json-serialize reply :null-object nil :false-object :false)
                             "{\"message\":\"no such route\"}")))
                (process-send-string
                 proc (format "HTTP/1.1 %s\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                              (if reply "200 OK" "404 Not Found") (string-bytes text) text))
                (delete-process proc)))))))))

(defmacro monk-test-with-fake-etcd (&rest body)
  "Run BODY with `monk-etcd-url' pointing at a fake gateway on a free port."
  (declare (indent 0))
  `(let* ((monk-test-etcd--store nil)
          (monk-test-etcd--watchers nil)
          (monk-log-level nil)
          (server (make-network-process :name "monk-test-etcd" :server t :host "127.0.0.1"
                                        :service t :family 'ipv4 :noquery t
                                        :filter #'monk-test-etcd--filter))
          (monk-etcd-url (format "http://127.0.0.1:%d" (process-contact server :service))))
     (unwind-protect
         (progn ,@body)
       (dolist (w monk-test-etcd--watchers) (when (process-live-p (car w)) (delete-process (car w))))
       (delete-process server))))

(ert-deftest monk-test-etcd-prefix-end ()
  (should (equal "/_monk/events0" (monk-etcd--prefix-end "/_monk/events/")))
  (should (equal "b" (monk-etcd--prefix-end "a"))))

(ert-deftest monk-test-etcd-strings-mgmt-layout ()
  (monk-test-with-fake-etcd
    (monk-etcd-str-set "greeting" "hi")
    (should (equal "hi" (monk-etcd-str-get "greeting")))
    (should (equal "hi" (cdr (assoc "/_mgmt/strings/greeting" monk-test-etcd--store))))
    (monk-etcd-strmap-set "load" "a" "0.5")
    (monk-etcd-strmap-set "load" "b" "0.9")
    (should (equal '(("a" . "0.5") ("b" . "0.9")) (monk-etcd-strmap-get "load")))
    (should (equal "0.9" (cdr (assoc "/_mgmt/strings/load/b" monk-test-etcd--store))))
    (should-not (monk-etcd-get "/nothing"))
    (should (= 1 (monk-etcd-delete "/_mgmt/strings/greeting")))
    (should-not (monk-etcd-str-get "greeting"))))

(ert-deftest monk-test-etcd-export-collect ()
  (monk-test-with-fake-etcd
    (let* ((m (monk-test-machine))
           (resources (monk-compile m (lambda (_m)
                                        (monk-file "/etc/hosts.d/a" :content "1.2.3.4 a\n" :mode #o644)
                                        (monk-symlink "/x" "/y" :sudo t)))))
      (monk-etcd-export "a" monk-etcd-any-host (car resources))
      (monk-etcd-export "a" "b" (cadr resources))
      (let ((for-b (monk-etcd-collect "b"))
            (for-c (monk-etcd-collect "c")))
        (should (= 2 (length for-b)))
        (should (= 1 (length for-c)))
        (let ((file (seq-find (lambda (r) (equal (alist-get 'type r) "file")) for-b)))
          (should (equal "a" (alist-get 'from file)))
          (should (equal "/etc/hosts.d/a" (alist-get 'name file)))
          (should (equal "1.2.3.4 a\n" (alist-get 'content (alist-get 'params file))))
          (should (= 420 (alist-get 'mode (alist-get 'params file))))
          (should (eq :false (alist-get 'sudo (alist-get 'meta file)))))
        (should (equal '("symlink") (mapcar (lambda (r) (alist-get 'type r))
                                            (monk-etcd-collect "b" "symlink"))))))))

(ert-deftest monk-test-etcd-events-and-presence ()
  (monk-test-with-fake-etcd
    (monk-test-with-tmpdir dir
      (let ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))))
        (should (= 3 (monk-etcd-publish-run run)))
        (should (equal (list (monk-run-id run)) (monk-etcd-runs "testbox")))
        (let ((back (monk-etcd-run "testbox" (monk-run-id run))))
          (should (= 1 (monk-run-count back 'repaired))))
        (let ((lease (monk-etcd-announce "testbox" '((mode . "standalone")))))
          (should (numberp lease))
          (should (= 30 (monk-etcd-keepalive lease)))
          (should (equal "standalone"
                         (alist-get 'mode (cdr (assoc "testbox" (monk-etcd-agents)))))))))))

(ert-deftest monk-test-etcd-watch-stream ()
  "A watch delivers puts and deletes under its prefix and nothing outside it."
  (monk-test-with-fake-etcd
    (let* ((seen nil)
           (proc (monk-etcd-watch "/_monk/events/" (lambda (kind key value) (push (list kind key value) seen)))))
      (unwind-protect
          (progn
            (let ((deadline (+ (float-time) 2)))
              (while (and (null monk-test-etcd--watchers) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should monk-test-etcd--watchers)
            (monk-etcd-put "/_monk/events/h/r/000001" "{\"event\":\"result\"}")
            (monk-etcd-put "/_mgmt/strings/other" "x")
            (monk-etcd-delete "/_monk/events/h/r/000001")
            (let ((deadline (+ (float-time) 2)))
              (while (and (< (length seen) 2) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should (equal '((put "/_monk/events/h/r/000001" "{\"event\":\"result\"}")
                             (delete "/_monk/events/h/r/000001" nil))
                           (reverse seen))))
        (delete-process proc)))))

(ert-deftest monk-test-etcd-http-error-signals ()
  (monk-test-with-fake-etcd
    (should-error (monk-etcd--request 'bogus '((x . 1))) :type 'monk-error)))

;;;; Test drive and tutorial

(require 'monk-testdrive)
(require 'monk-tutorial)

(ert-deftest monk-test-testdrive-step-records-outcomes ()
  "The step macro records PASS, FAIL with note, SKIP, and turns errors into FAIL."
  (let ((monk-testdrive--results nil)
        (monk-testdrive--layout nil))
    (with-current-buffer (monk-testdrive--buf)
      (let ((inhibit-read-only t)) (erase-buffer)))
    (monk-testdrive--step "s" "passes" 'PASS)
    (monk-testdrive--step "s" "fails" (cons 'FAIL "because"))
    (monk-testdrive--step "s" "skips" 'SKIP)
    (monk-testdrive--step "s" "errors" (error "boom"))
    (should (equal '(PASS FAIL SKIP FAIL)
                   (mapcar #'caddr (reverse monk-testdrive--results))))
    (should (equal "because" (nth 3 (nth 2 monk-testdrive--results))))
    (should (string-match-p "error: boom" (nth 3 (car monk-testdrive--results))))
    (with-current-buffer (monk-testdrive--buf)
      (should (string-match-p "^FAIL fails" (buffer-string)))
      (goto-char (point-min))
      (re-search-forward "^FAIL")
      (should (eq 'monk-testdrive-fail (get-text-property (match-beginning 0) 'face))))))

(ert-deftest monk-test-testdrive-checks-helper ()
  (should (eq 'PASS (monk-testdrive--checks '(t . "a") '(t . "b"))))
  (should (equal '(FAIL . "b") (monk-testdrive--checks '(t . "a") '(nil . "b") '(nil . "c")))))

(ert-deftest monk-test-testdrive-full-run-in-batch ()
  "The whole drive runs headless, cleans up its home, and reports no FAIL.
The live-notification step may SKIP where the kernel delivers nothing."
  (let ((home nil)
        (monk-report-function #'ignore))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (monk-testdrive))
    (setq home monk-testdrive--home)
    (should (null home))
    (let ((fails (seq-filter (lambda (r) (eq (caddr r) 'FAIL)) monk-testdrive--results)))
      (should (null fails)))
    (should (>= (cl-count 'PASS monk-testdrive--results :key #'caddr) 18))
    (with-current-buffer (monk-testdrive--buf)
      (should (string-match-p "\\`Monk test drive\n" (buffer-string)))
      (should (string-match-p "^[0-9]+ PASS, 0 FAIL" (buffer-string))))))

(ert-deftest monk-test-tutorial-forms-parse-and-run ()
  "Every lesson form reads and evaluates against a fresh sandbox."
  (let ((forms (monk-tutorial-forms)))
    (should (> (length forms) 20))
    (should (null (monk-tutorial-check)))
    (should (null monk-tutorial--home))))

(ert-deftest monk-test-tutorial-lessons-match-doc ()
  "docs/tutorial.md has the same ten lesson headings as the buffer."
  (let* ((doc (expand-file-name "../docs/tutorial.md"
                                (file-name-directory (locate-library "monk-tutorial"))))
         (headings (lambda (text prefix)
                     (let (out (start 0))
                       (while (string-match (concat "^" prefix "\\([0-9]+\\)\\. \\(.*\\)$") text start)
                         (push (cons (string-to-number (match-string 1 text))
                                     (string-trim (match-string 2 text)))
                               out)
                         (setq start (match-end 0)))
                       (nreverse out)))))
    (skip-unless (file-exists-p doc))
    (should (equal (funcall headings monk-tutorial--text ";;; \\* ")
                   (funcall headings (with-temp-buffer (insert-file-contents doc) (buffer-string))
                            "## ")))))

;;;; Reload

(require 'monk-reload)

(ert-deftest monk-test-reload-features-order-and-filter ()
  "Monk features come back oldest first; the reloader itself is left out."
  (let ((feats (monk-reload-features)))
    (should (memq 'monk feats))
    (should (memq 'monk-ui feats))
    (should-not (memq 'monk-reload feats))
    (should-not (memq 'monk-test feats))
    (should (< (cl-position 'monk feats) (cl-position 'monk-ui feats)))
    (should (cl-every (lambda (f) (string-prefix-p "monk" (symbol-name f))) feats))))

(ert-deftest monk-test-reload-runs-and-rekeys ()
  "A reload loads every feature, rebuilds keymaps, and re-installs them in live buffers."
  (let* ((old-map monk-ui-mode-map)
         (buf (generate-new-buffer "*monk-reload-test*"))
         (monk-log-level nil)
         (monk-watch--delivery 'no))
    (unwind-protect
        (progn
          (with-current-buffer buf (monk-ui-mode))
          (let ((n (let ((inhibit-message t)) (monk-reload))))
            (should (null monk-reload-last-failures))
            (should (= n (length (monk-reload-features)))))
          (should-not (eq old-map monk-ui-mode-map))
          (with-current-buffer buf
            (should (eq (current-local-map) monk-ui-mode-map)))
          (should (null monk-watch--delivery)))
      (kill-buffer buf))))

(ert-deftest monk-test-reload-restarts-watch ()
  "An active watch survives a reload with the same policy and mode."
  (monk-test-with-watch dir (lambda (_m) (monk-file (concat dir "f") :content "x"))
    (setq monk-watch-mode 'autopilot)
    (let ((policy (monk-watch-policy monk-watch--current))
          (inhibit-message t))
      (monk-reload)
      (should (monk-watch-active-p))
      (should (eq policy (monk-watch-policy monk-watch--current)))
      (should (eq 'autopilot monk-watch-mode)))))

;;;; kqueue-style watching

(ert-deftest monk-test-watch-kqueue-adds-file-watches ()
  "Where a directory watch misses writes, existing owned files are watched too,
and a file that appears later is adopted on its directory event."
  (monk-test-with-tmpdir dir
    (with-temp-file (concat dir "present") (insert "x"))
    (let ((monk-log-level nil)
          (monk-watch-debounce 0.05)
          (monk-watch-settle 0.0)
          (monk-report-function #'ignore)
          (added nil)
          (m (monk-test-machine)))
      (unwind-protect
          (cl-letf (((symbol-function 'file-notify-add-watch)
                     (lambda (path &rest _) (push path added) (cl-gensym "desc")))
                    ((symbol-function 'file-notify-rm-watch) #'ignore)
                    ((symbol-function 'file-notify-valid-p) (lambda (_) t))
                    ((symbol-value 'file-notify--library) 'kqueue)
                    ((symbol-value 'monk-watch--delivery) 'yes)
                    ((symbol-value 'noninteractive) nil))
            (monk-watch-start m (lambda (_m)
                                  (monk-file (concat dir "present") :content "x")
                                  (monk-file (concat dir "later") :content "y")))
            ;; The directory and the existing file; not the absent one.
            (should (member (directory-file-name dir) (mapcar #'directory-file-name added)))
            (should (member (concat dir "present") added))
            (should-not (member (concat dir "later") added))
            ;; The absent file appears: its create event on the directory adopts it.
            (with-temp-file (concat dir "later") (insert "y"))
            (monk-watch--on-event (list 'desc 'created (concat dir "later")))
            (should (member (concat dir "later") added))
            (should (assoc (concat dir "later") (monk-watch-watched monk-watch--current))))
        (monk-watch-stop)))))

(ert-deftest monk-test-watch-inotify-does-not-add-file-watches ()
  (monk-test-with-tmpdir dir
    (with-temp-file (concat dir "present") (insert "x"))
    (let ((monk-log-level nil) (added nil) (m (monk-test-machine)))
      (unwind-protect
          (cl-letf (((symbol-function 'file-notify-add-watch)
                     (lambda (path &rest _) (push path added) (cl-gensym "desc")))
                    ((symbol-function 'file-notify-rm-watch) #'ignore)
                    ((symbol-function 'file-notify-valid-p) (lambda (_) t))
                    ((symbol-value 'file-notify--library) 'inotify)
                    ((symbol-value 'monk-watch--delivery) 'yes)
                    ((symbol-value 'noninteractive) nil))
            (monk-watch-start m (lambda (_m) (monk-file (concat dir "present") :content "x")))
            (should (= 1 (length added)))
            (should-not (member (concat dir "present") added)))
        (monk-watch-stop)))))

;;;; fswatch backend

(ert-deftest monk-test-watch-choose-backend ()
  "`auto' is fswatch on a Mac that has it, filenotify in an interactive
Emacs that has a library, nothing in a batch Emacs without fswatch: a
batch Emacs never reads the notification descriptor, and two box
agents spun on it at a full core each, leaking a pipe per exited
child until `Too many open files'.  Forcing filenotify in batch is an
error that says so."
  (cl-letf (((symbol-value 'file-notify--library) 'inotify))
    (let ((noninteractive t) (monk-watch-backend 'auto) (system-type 'gnu/linux))
      (should-not (monk-watch--choose-backend)))
    (let ((noninteractive t) (monk-watch-backend 'filenotify))
      (let ((err (should-error (monk-watch--choose-backend) :type 'monk-error)))
        (should (string-match-p "batch" (cadr err)))))
    (let ((noninteractive t) (monk-watch--delivery nil))
      (cl-letf (((symbol-function 'monk-watch--probe) (lambda (&rest _) (error "probed in batch"))))
        (should-not (monk-watch-notifications-work-p))
        (should (eq 'no monk-watch--delivery)))))
  (cl-letf (((symbol-value 'file-notify--library) 'inotify)
            ((symbol-value 'noninteractive) nil))
    (let ((monk-watch-backend 'auto) (system-type 'gnu/linux))
      (should (eq 'filenotify (monk-watch--choose-backend))))
    (let ((monk-watch-backend 'auto) (system-type 'darwin))
      (cl-letf (((symbol-function 'executable-find) (lambda (p &rest _) (equal p "fswatch"))))
        (should (eq 'fswatch (monk-watch--choose-backend))))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
        (should (eq 'filenotify (monk-watch--choose-backend)))))
    (let ((monk-watch-backend nil))
      (should-not (monk-watch--choose-backend)))
    (let ((monk-watch-backend 'fswatch))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
        (should-error (monk-watch--choose-backend) :type 'monk-error))))
  (cl-letf (((symbol-value 'file-notify--library) nil))
    (let ((monk-watch-backend 'auto) (system-type 'gnu/linux))
      (should-not (monk-watch--choose-backend)))
    (let ((monk-watch-backend 'filenotify))
      (should-error (monk-watch--choose-backend) :type 'monk-error))))

(ert-deftest monk-test-watch-fswatch-filter-splits-on-nul ()
  "Paths arrive NUL-separated, possibly split across chunks."
  (let* ((seen nil)
         (proc (start-process "monk-test-cat" nil "cat")))
    (unwind-protect
        (cl-letf (((symbol-function 'monk-watch--on-event)
                   (lambda (e) (push (nth 2 e) seen))))
          (monk-watch--fswatch-filter proc "/a/one\0/a/tw")
          (should (equal '("/a/one") seen))
          (monk-watch--fswatch-filter proc "o\0\0/a/three\0")
          (should (equal '("/a/three" "/a/two" "/a/one") seen)))
      (delete-process proc))))

(ert-deftest monk-test-watch-fswatch-end-to-end ()
  "A fake fswatch that prints one path fires an autopilot run through the real process filter."
  (monk-test-with-tmpdir dir
    (let* ((bin (concat dir "bin/"))
           (conf (concat dir "conf"))
           (fake (concat bin "fswatch"))
           (monk-log-level nil)
           (monk-watch-debounce 0.05)
           (monk-watch-settle 0.0)
           (monk-watch-mode 'autopilot)
           (monk-watch-backend 'fswatch)
           (monk-report-function #'ignore)
           (m (monk-test-machine)))
      (make-directory bin)
      (with-temp-file conf (insert "x"))
      ;; The fake ignores its arguments, waits a moment, prints the
      ;; conf path NUL-terminated, then stays alive like fswatch does.
      (with-temp-file fake
        (insert "#!/bin/sh\nsleep 0.2\nprintf '%s\\0' " (shell-quote-argument conf) "\nsleep 30\n"))
      (set-file-modes fake #o755)
      (let ((exec-path (cons (directory-file-name bin) exec-path)))
        (unwind-protect
            (progn
              (monk-watch-start m (lambda (_m) (monk-file conf :content "x")))
              (should (eq 'fswatch (monk-watch-backend monk-watch--current)))
              (should (process-live-p (monk-watch-process monk-watch--current)))
              (with-temp-file conf (insert "drifted"))
              (let ((deadline (+ (float-time) 5)))
                (while (and (< (monk-watch-runs monk-watch--current) 1) (< (float-time) deadline))
                  (accept-process-output nil 0.05) (sit-for 0.02)))
              (should (= 1 (monk-watch-runs monk-watch--current)))
              (should (equal "x" (with-temp-buffer (insert-file-contents conf) (buffer-string)))))
          (let ((proc (and monk-watch--current (monk-watch-process monk-watch--current))))
            (monk-watch-stop)
            (should-not (and proc (process-live-p proc)))))))))

(ert-deftest monk-test-watch-fswatch-restarts-after-crash ()
  "An fswatch that dies comes back after the first restart delay; the
status says DOWN meanwhile; a stop does not restart it."
  (monk-test-with-tmpdir dir
    (let* ((bin (concat dir "bin/"))
           (conf (concat dir "conf"))
           (fake (concat bin "fswatch"))
           (count (concat dir "starts"))
           (monk-log-level nil)
           (monk-watch-backend 'fswatch)
           (monk-watch-fswatch-restart-delays '(0.3 0.3))
           (monk-report-function #'ignore)
           (m (monk-test-machine)))
      (make-directory bin)
      (with-temp-file conf (insert "x"))
      ;; the fake counts its starts; the first one dies at once like a
      ;; crash, later ones stay alive
      (with-temp-file fake
        (insert "#!/bin/sh\nn=$(cat " (shell-quote-argument count) " 2>/dev/null || echo 0)\n"
                "echo $((n+1)) > " (shell-quote-argument count) "\n"
                "if [ \"$n\" = 0 ]; then kill -SEGV $$; fi\nsleep 30\n"))
      (set-file-modes fake #o755)
      (let ((exec-path (cons (directory-file-name bin) exec-path)))
        (unwind-protect
            (progn
              (monk-watch-start m (lambda (_m) (monk-file conf :content "x")))
              (let ((w monk-watch--current))
                (should (eq 'fswatch (monk-watch-backend w)))
                ;; the first fswatch crashes: down, with a restart pending
                (let ((deadline (+ (float-time) 3)))
                  (while (and (monk-watch-backend-alive-p w) (< (float-time) deadline))
                    (accept-process-output nil 0.05)))
                (should-not (monk-watch-backend-alive-p w))
                (should (string-match-p "DOWN" (monk-watch-status)))
                (should (monk-watch-restart-timer w))
                ;; after the delay it is back
                (let ((deadline (+ (float-time) 5)))
                  (while (and (not (monk-watch-backend-alive-p w)) (< (float-time) deadline))
                    (accept-process-output nil 0.05) (sit-for 0.02)))
                (should (monk-watch-backend-alive-p w))
                (should (= 1 (monk-watch-restarts w)))
                (should-not (string-match-p "DOWN" (monk-watch-status)))
                (should (eq w monk-watch--current))
                (with-current-buffer monk-watch-log-buffer-name
                  (should (string-match-p "fswatch exited: .*restarting in 0s" (buffer-string)))
                  (should (string-match-p "fswatch restarted (attempt 1)" (buffer-string))))
                ;; a deliberate stop restarts nothing
                (monk-watch-stop)
                (accept-process-output nil 0.5)
                (should-not monk-watch--current)
                (should (equal "2" (string-trim (with-temp-buffer (insert-file-contents count) (buffer-string)))))))
          (ignore-errors (monk-watch-stop)))))))

(ert-deftest monk-test-testdrive-focus-from-side-window ()
  "The tour can take the frame even when a side window is selected.
That is where the report leaves point, and `delete-other-windows'
refuses to run from a side window."
  ;; Split the main area first: `window-main-window' is then a parent,
  ;; which is what broke the tour on a real frame.
  (split-window-right)
  (let ((side (display-buffer (get-buffer-create "*monk-side-test*")
                              '(display-buffer-in-side-window (side . right)))))
    (unwind-protect
        (progn
          (select-window side)
          (should-not (window-live-p (window-main-window)))
          (should (window-parameter (selected-window) 'window-side))
          (monk-testdrive--focus-monk)
          (should (= 1 (length (window-list))))
          (should (equal monk-ui-buffer-name (buffer-name (window-buffer (selected-window))))))
      (kill-buffer "*monk-side-test*"))))

(ert-deftest monk-test-describe-changes ()
  (should (equal "unset → 512" (monk-describe-changes '(:before unset :after "512"))))
  (should (equal "0 → 1" (monk-describe-changes '(:before "0" :after "1"))))
  (should (equal "create → /t" (monk-describe-changes '(:create "/t"))))
  (should (equal "create" (monk-describe-changes '(:create t))))
  (should (equal "/old → /new" (monk-describe-changes '(:retarget ("/old" "/new")))))
  (should (equal "mode 0755 → 0700" (monk-describe-changes '(:mode (33261 448)))))
  (should (equal "install 2: a b" (monk-describe-changes '(:install ("a" "b") :degree 0.5))))
  (should (equal "content differs, mode 0644 → 0600"
                 (monk-describe-changes '(:content t :mode (420 384)))))
  (should (equal "clone u (main)" (monk-describe-changes '(:clone ("u" "main")))))
  (should (equal "crontab yes" (monk-describe-changes '(:crontab t)))))

(ert-deftest monk-test-osx-default-reports-before-after ()
  (let ((m (monk-test-machine))
        (r (monk-osx-default-resource :name "d:k" :domain "d" :key "k" :value 512 :value-type 'int)))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 1 :output "does not exist"))))
      (should (equal '(:before unset :after "512") (monk-check r m))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 0 :output "256\n"))))
      (should (equal '(:before "256" :after "512") (monk-check r m))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 0 :output "512\n"))))
      (should-not (monk-check r m)))))

;;;; CELL and CEL

(defun monk-test-cell-machines ()
  "Return three machines with distinct facts, vars, and groups for guard tests."
  (let ((mac (monk-local-machine :name "foxy"))
        (moi (monk-machine :name "moi" :address "moi.local"))
        (pi (monk-machine :name "kamen" :address "kamen.local")))
    (oset mac groups '(macs home))
    (oset mac vars '((home_leader . t) (disk . 50)))
    (oset mac facts '((kernel . "Darwin") (arch . "arm64") (os-family . "Darwin")))
    (oset moi groups '(macs home))
    (oset moi facts '((kernel . "Darwin") (arch . "x86_64") (os-family . "Darwin")))
    (oset pi groups '(unix home))
    (oset pi vars '((disk . 200)))
    (oset pi facts '((kernel . "Linux") (arch . "aarch64") (os-family . "Debian")
                     (distribution . "Raspbian")))
    (dolist (m (list mac moi pi))
      (oset m classes (monk-hard-classes m)))
    (list mac moi pi)))

(defun monk-test-cell-names (guard machines)
  "Return the names of MACHINES that GUARD matches, as one string."
  (mapconcat (lambda (m) (oref m name)) (monk-cell-select guard machines) ","))

(ert-deftest monk-test-cell-eval-operators ()
  "Every CELL operator evaluates against a machine."
  (pcase-let ((`(,mac ,_moi ,pi) (monk-test-cell-machines)))
    (should (monk-cell-eval mac '(class darwin)))
    (should-not (monk-cell-eval mac '(class linux)))
    (should (monk-cell-eval mac '(group macs)))
    (should (equal "arm64" (monk-cell-eval mac '(fact arch))))
    (should (equal 50 (monk-cell-eval mac '(var disk))))
    (should (equal "foxy" (monk-cell-eval mac '(name))))
    (should (monk-cell-eval mac '(local)))
    (should-not (monk-cell-eval pi '(local)))
    (should (monk-cell-eval mac '(has (var disk))))
    (should-not (monk-cell-eval mac '(has (fact distribution))))
    (should (monk-cell-eval pi '(has (fact distribution))))
    (should (monk-cell-eval pi '(and (class linux) (> (var disk) 100))))
    (should (monk-cell-eval mac '(or (class linux) (= (fact arch) "arm64"))))
    (should (monk-cell-eval mac '(not (class linux))))
    (should (equal "big" (monk-cell-eval pi '(if (>= (var disk) 200) "big" "small"))))
    (should (monk-cell-eval mac '(/= (fact arch) "x86_64")))
    (should (monk-cell-eval mac '(in "arm64" (list "arm64" "aarch64"))))
    (should (monk-cell-eval mac '(in "macs" (groups))))
    (should (monk-cell-eval pi '(starts-with (name) "ka")))
    (should (monk-cell-eval pi '(ends-with (fact distribution) "bian")))
    (should (monk-cell-eval pi '(contains (fact distribution) "asp")))
    (should (monk-cell-eval pi '(match (fact kernel) "^Lin")))
    (let ((case-fold-search t))
      (should-not (monk-cell-eval pi '(match (fact kernel) "^lin"))))
    (should (equal 4 (monk-cell-eval mac '(size "abcd"))))
    (should (equal 2 (monk-cell-eval mac '(size (groups)))))
    (should (equal 7 (monk-cell-eval mac '(+ 3 4))))
    (should (equal "ab" (monk-cell-eval mac '(+ "a" "b"))))
    (should (equal 1 (monk-cell-eval mac '(% 7 3))))
    (should (equal "x" (monk-cell-eval mac "x")))
    (should (null (monk-cell-eval mac '(fact missing))))))

(ert-deftest monk-test-cell-eval-short-circuit ()
  "and/or stop at the first deciding part, so a bad later part never runs."
  (let ((m (car (monk-test-cell-machines))))
    (should-not (monk-cell-eval m '(and (class linux) (frob))))
    (should (monk-cell-eval m '(or (class darwin) (frob))))
    (should-error (monk-cell-eval m '(and (class darwin) (frob))) :type 'monk-guard-error)))

(ert-deftest monk-test-cell-errors ()
  "Bad forms signal `monk-guard-error' with a message that names the problem."
  (let ((m (car (monk-test-cell-machines))))
    (dolist (case '(((frob 1) . "Unknown CELL operator")
                    ((fact) . "takes 1 argument")
                    ((= 1) . "takes 2 arguments")
                    ((has (name)) . "has needs")
                    ((< "a" 1) . "cannot compare")
                    ((size 3) . "needs a string or list")
                    ((/ 1 0) . "division by zero")
                    (frob . "Not a CELL form")))
      (let ((err (should-error (monk-cell-eval m (car case)) :type 'monk-guard-error)))
        (should (string-match-p (cdr case) (cadr err)))))
    (should-error (monk-cell-check '(and (class a) (nope))) :type 'monk-guard-error)
    (should (equal '(and (class a)) (monk-cell-check '(and (class a)))))))

(ert-deftest monk-test-cell-select-and-matches ()
  "Selection filters machines; matches keeps errors per machine."
  (let ((machines (monk-test-cell-machines)))
    (should (equal "foxy,moi" (monk-test-cell-names '(class darwin) machines)))
    (should (equal "kamen" (monk-test-cell-names '(> (var disk) 100) machines)))
    (should (equal "foxy" (monk-test-cell-names '(local) machines)))
    (should (equal "foxy,moi,kamen" (monk-test-cell-names '(group home) machines)))
    ;; moi has no disk var: (> nil 100) signals, so moi does not match
    ;; in select and carries the error in matches.
    (should (equal "kamen" (monk-test-cell-names '(> (var disk) 100) machines)))
    (let ((matches (monk-cell-matches '(> (var disk) 100) machines)))
      (should (= 3 (length matches)))
      (should-not (cdr (assoc (car machines) matches)))
      (should (monk-cell-error-p (cdr (assoc (nth 1 machines) matches))))
      (should (eq t (cdr (assoc (nth 2 machines) matches)))))))

(ert-deftest monk-test-cell-explain ()
  "Explanations name the deciding clause."
  (pcase-let ((`(,mac ,_moi ,pi) (monk-test-cell-machines)))
    (should (equal "class linux is absent"
                   (monk-cell-explain mac '(and (class darwin) (class linux)))))
    (should (string-match-p "every part is false"
                            (monk-cell-explain mac '(or (class linux) (= (fact arch) "x86_64")))))
    (should (equal "(class darwin) is true, so (not (class darwin)) is false"
                   (monk-cell-explain mac '(not (class darwin)))))
    (should (equal "'darwin' in classes is true, so !'darwin' in classes is false"
                   (monk-cell-explain mac '(not (class darwin)) 'cel)))
    (should (string-match-p "(var disk) = 200"
                            (monk-cell-explain pi '(> (var disk) 100))))
    (should (string-match-p "is true" (monk-cell-explain pi '(and (class linux) (group unix)))))))

(ert-deftest monk-test-cel-parse ()
  "CEL text parses to the expected CELL forms."
  (dolist (case '(("'darwin' in classes" . (class darwin))
                  ("'macs' in groups" . (group macs))
                  ("'arch' in facts" . (has (fact arch)))
                  ("facts.arch == 'arm64'" . (= (fact arch) "arm64"))
                  ("facts['arch'] != \"x86_64\"" . (/= (fact arch) "x86_64"))
                  ("vars.disk > 100 && !local" . (and (> (var disk) 100) (not (local))))
                  ("a in classes || b in classes" . error)
                  ("'a' in classes || 'b' in classes || 'c' in classes"
                   . (or (class a) (class b) (class c)))
                  ("has(vars.disk)" . (has (var disk)))
                  ("size(classes) >= 3" . (>= (size (classes)) 3))
                  ("name.startsWith('ka')" . (starts-with (name) "ka"))
                  ("facts.kernel.matches('^Lin')" . (match (fact kernel) "^Lin"))
                  ("local ? 'here' : 'there'" . (if (local) "here" "there"))
                  ("facts.arch in ['arm64', 'aarch64']" . (in (fact arch) (list "arm64" "aarch64")))
                  ("1 + 2 * 3" . (+ 1 (* 2 3)))
                  ("(1 + 2) * 3" . (* (+ 1 2) 3))
                  ("-vars.disk" . (- 0 (var disk)))
                  ("-5" . -5)
                  ("true && !false" . (and t (not nil)))
                  ("'it\\'s'" . "it's")
                  ("" . error)
                  ("facts.arch ==" . error)
                  ("foo == 1" . error)
                  ("facts.a.b" . (get (fact a) b))
                  ("facts.local.monk.role == 'ws'" . (= (get (fact local) monk role) "ws"))
                  ("classes.arch" . error)
                  ("frob(1)" . error)
                  ("name.frob(1)" . error)
                  ("1 2" . error)
                  ("facts.arch == 'x' @" . error)))
    (if (eq (cdr case) 'error)
        (should-error (monk-cel-parse (car case)) :type 'monk-cel-error)
      (should (equal (cdr case) (monk-cel-parse (car case)))))))

(ert-deftest monk-test-cel-roundtrip ()
  "CELL prints as CEL with minimal parentheses and parses back equal."
  (dolist (case '(((and (class darwin) (= (fact arch) "arm64"))
                   . "'darwin' in classes && facts.arch == 'arm64'")
                  ((or (and (class a) (class b)) (class c))
                   . "'a' in classes && 'b' in classes || 'c' in classes")
                  ((and (or (class a) (class b)) (class c))
                   . "('a' in classes || 'b' in classes) && 'c' in classes")
                  ((not (and (class a) (class b))) . "!('a' in classes && 'b' in classes)")
                  ((- 1 (- 2 3)) . "1 - (2 - 3)")
                  ((- (- 1 2) 3) . "1 - 2 - 3")
                  ((* (+ 1 2) 3) . "(1 + 2) * 3")
                  ((if (class a) (if (class b) 1 2) 3) . "'a' in classes ? ('b' in classes ? 1 : 2) : 3")
                  ((in "x" (list "x" "y")) . "'x' in ['x', 'y']")
                  ((starts-with (name) "it's") . "name.startsWith('it\\'s')")
                  ((has (var disk)) . "has(vars.disk)")
                  ((not (not (local))) . "!!local")
                  ((= (get (fact local) monk role) "ws") . "facts.local.monk.role == 'ws'")))
    (should (equal (cdr case) (monk-cell-to-cel (car case))))
    (should (equal (car case) (monk-cel-parse (cdr case))))))

(ert-deftest monk-test-cell-read ()
  "`monk-cell-read' takes CELL in parentheses and CEL otherwise."
  (should (equal '(class a) (monk-cell-read "  (class a) ")))
  (should (equal '(class a) (monk-cell-read "'a' in classes")))
  (should-error (monk-cell-read "(nope a)") :type 'monk-guard-error)
  (should-error (monk-cell-read "nope") :type 'monk-cel-error))

(ert-deftest monk-test-when-guard-skips-with-reason ()
  "A :when guard skips a resource and the comment names the false clause."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-directory (concat dir "linux") :when '(class linux))
                  (monk-directory (concat dir "cel") :when "'darwin' in classes && vars.x == 1")
                  (monk-directory (concat dir "both") :classes '(linux) :when '(= (fact arch) "x86_64"))
                  (monk-directory (concat dir "yes") :when "'linux' in classes && facts.arch == 'x86_64'")
                  (monk-directory (concat dir "fn") :only-if (lambda (_m) nil))))))
      (should (eq monk-status-repaired (monk-test-status run (concat dir "linux"))))
      (should (eq monk-status-skipped (monk-test-status run (concat dir "cel"))))
      (should (equal "class darwin is absent"
                     (monk-result-comment (monk-test-result run (concat dir "cel")))))
      (should (eq monk-status-repaired (monk-test-status run (concat dir "both"))))
      (should (eq monk-status-repaired (monk-test-status run (concat dir "yes"))))
      (should (equal monk-skip-only-if
                     (monk-result-comment (monk-test-result run (concat dir "fn")))))
      (should-not (file-directory-p (concat dir "cel"))))))

(ert-deftest monk-test-when-guard-checked-at-compile ()
  "A bad :when guard fails the compile with the resource name."
  (let ((err (should-error (monk-compile (monk-test-machine)
                                         (lambda (_m) (monk-directory "~/x" :when "nope == 1")))
                           :type 'monk-policy-error)))
    (should (string-match-p "~/x.*bad :when guard.*Unknown name nope" (cadr err))))
  (should-error (monk-compile (monk-test-machine)
                              (lambda (_m) (monk-directory "~/x" :when '(frob))))
                :type 'monk-policy-error))

(ert-deftest monk-test-resource-guard-combines-classes-and-when ()
  ":classes and :when form one CELL guard; the compile stores the parsed form."
  (let* ((resources (monk-compile (monk-test-machine)
                                  (lambda (_m)
                                    (monk-directory "~/a" :classes '(x y))
                                    (monk-directory "~/b" :when "'x' in classes")
                                    (monk-directory "~/c" :classes '(x) :when '(local))
                                    (monk-directory "~/d"))))
         (guard (lambda (i) (monk-resource-guard (nth i resources)))))
    (should (equal '(and (class x) (class y)) (funcall guard 0)))
    (should (equal '(class x) (funcall guard 1)))
    (should (equal '(and (class x) (local)) (funcall guard 2)))
    (should (null (funcall guard 3)))
    (should (equal '(class x) (oref (nth 1 resources) when)))))

(ert-deftest monk-test-machine-describe ()
  "The description lists what guards can see, sorted by key."
  (let* ((m (car (monk-test-cell-machines)))
         (d (monk-machine-describe m))
         (text (monk-machine-describe-string m "  ")))
    (should (memq 'darwin (alist-get 'classes d)))
    (should (equal '(macs home) (alist-get 'groups d)))
    (should (equal '(arch kernel os-family) (mapcar #'car (alist-get 'facts d))))
    (should (equal '(disk home_leader) (mapcar #'car (alist-get 'vars d))))
    (should (string-match-p "^  classes: .*darwin" text))
    (should (string-match-p "^    arch +\"arm64\"" text))))

(ert-deftest monk-test-report-verbose-describes-machine ()
  "The verbose text report includes the machine facts under its header."
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d")))))
           (verbose (monk-run-report-string run t))
           (terse (monk-run-report-string run)))
      (should (string-match-p "   classes: " verbose))
      (should (string-match-p "kernel +\"Linux\"" verbose))
      (should-not (string-match-p "classes: " terse)))))

(ert-deftest monk-test-ui-apply-from-detail-buffer ()
  "a in a plan's detail buffer applies the plan and redraws the detail."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m) (monk-directory (concat dir "d"))))
           (m (monk-test-machine))
           (monk-log-level nil)
           (plan (monk-plan m policy))
           (detail (format monk-ui-detail-buffer-format "testbox")))
      (with-current-buffer (monk-ui--buffer)
        (monk-ui-mode)
        (setq monk-ui--run plan)
        (monk-ui-refresh)
        (monk-ui-detail-buffer "testbox"))
      (with-current-buffer detail
        (should (eq (key-binding "a") 'monk-ui-apply))
        (should (eq monk-ui--run plan))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (save-window-excursion (monk-ui-apply))))
      (should (file-directory-p (concat dir "d")))
      ;; *monk* now shows the apply, and the detail buffer followed it
      (with-current-buffer (monk-ui--buffer)
        (should-not (monk-run-dry-run monk-ui--run))
        (should (eq plan (monk-run-plan monk-ui--run))))
      (with-current-buffer detail
        (should-not (monk-run-dry-run monk-ui--run))
        (goto-char (point-min))
        (should (search-forward " APPLY " nil t))
        (should (search-forward "repaired" nil t)))
      (kill-buffer detail)
      (kill-buffer (monk-ui--buffer)))))

;;;; Generic package and service; derived groups; cross-host CELL

(ert-deftest monk-test-package-and-service-dispatch ()
  "monk-package and monk-service pick the resource type from the manager facts."
  (let* ((mac (monk-test-machine (append '((pkg-mgr . "homebrew") (service-mgr . "launchd")) monk-test-fake-facts)))
         (deb (monk-test-machine (append '((pkg-mgr . "apt") (service-mgr . "systemd")) monk-test-fake-facts)))
         (odd (monk-test-machine (append '((pkg-mgr . nil) (service-mgr . nil)) monk-test-fake-facts)))
         (policy (lambda (_m)
                   (monk-package "tools" '("jq"))
                   (monk-service "sshd" :started t))))
    (should (equal '(monk-brew-resource monk-launchd-resource)
                   (mapcar #'eieio-object-class-name (monk-compile mac policy))))
    (should (equal '(monk-apt-resource monk-systemd-unit-resource)
                   (mapcar #'eieio-object-class-name (monk-compile deb policy))))
    (should (equal "sshd.service" (oref (cadr (monk-compile deb policy)) name)))
    (should (eq t (oref (cadr (monk-compile mac policy)) loaded)))
    (let ((rs (monk-compile odd policy)))
      (should (equal '(monk-unsupported-resource monk-unsupported-resource)
                     (mapcar #'eieio-object-class-name rs)))
      (should (string-match-p "no supported package manager" (monk-resource-available-p (car rs) odd))))
    ;; the manager facts become classes
    (should (memq 'homebrew (oref mac classes)))
    (should (memq 'systemd (oref deb classes)))))

(ert-deftest monk-test-probe-managers ()
  "The managers probe reads one sh -c and prefers brew and launchd on Darwin."
  (let ((m (monk-test-machine)))
    (cl-letf (((symbol-function 'monk-exec-string)
               (lambda (_m &rest _) "apt-get\nsystemctl\n")))
      (should (equal '((pkg-mgr . "apt") (service-mgr . "systemd")) (monk--probe-managers m))))
    (let ((mac (monk-test-machine '((kernel . "Darwin")))))
      (cl-letf (((symbol-function 'monk-exec-string)
                 (lambda (_m &rest _) "brew\napt-get\n")))
        (should (equal '((pkg-mgr . "homebrew") (service-mgr . "launchd")) (monk--probe-managers mac)))))
    (cl-letf (((symbol-function 'monk-exec-string) (lambda (_m &rest _) "")))
      (should (equal '((pkg-mgr . nil) (service-mgr . nil)) (monk--probe-managers m))))))

(ert-deftest monk-test-inventory-domain ()
  "The `domain' inventory variable: auto (the default) derives it from a dotted
address, else from the nodename fact, and a bare short name gives none; a
string names it outright and a group's setting reaches every host in it;
nil stands alone.  The result is the `domain' fact and a `domain_X' class,
and the offline probe marks hosts down by it, so two work boxes share one
mark while a host with domain nil is never marked."
  (let ((monk-inventory nil) (monk-inventory-derived nil))
    (monk-inventory-define
     '(w :children ((work :vars ((domain . "work-net"))
                          :hosts ((box1 :address "box1.corp.example") (box2 :address "box2")))
                    (home :hosts ((pi :address "pi.lan.example.org")
                                  (alone :address "alone.example.net" :vars ((domain . nil)))
                                  (short :address "nas")
                                  (bare))))))
    (dolist (name '("box1" "box2" "pi" "alone" "short" "bare"))
      (let ((m (monk-inventory-find name)))
        (oset m facts (if (equal name "short") '((kernel . "Linux") (nodename . "nas.storage.example")) '((kernel . "Linux"))))
        (oset m classes (monk-hard-classes m))))
    (should (equal "work-net" (monk-machine-domain (monk-inventory-find "box1"))))
    (should (equal "work-net" (monk-machine-domain (monk-inventory-find "box2"))))
    (should (memq 'domain_work_net (oref (monk-inventory-find "box2") classes)))
    (should (equal "work-net" (monk-machine-fact (monk-inventory-find "box2") 'domain)))
    ;; a machine without facts gets none from its classes: the compile
    ;; gathers facts only where there are none, and a `domain' alone
    ;; passed for gathered facts (a laptop compiled without `darwin')
    (let ((m (monk-inventory-find "box1")))
      (oset m facts nil)
      (should (memq 'domain_work_net (monk-hard-classes m)))
      (should-not (oref m facts)))
    (should (equal "example.org" (monk-machine-domain (monk-inventory-find "pi"))))
    (should (memq 'domain_example_org (oref (monk-inventory-find "pi") classes)))
    (should-not (monk-machine-domain (monk-inventory-find "alone")))
    (should-not (monk-machine-fact (monk-inventory-find "alone") 'domain))
    (should (equal "storage.example" (monk-machine-domain (monk-inventory-find "short"))))
    (should-not (monk-machine-domain (monk-inventory-find "bare")))
    ;; mDNS and site-local names are nobody's domain: each such host stands alone
    (let ((mac (monk-inventory-find "bare")))
      (oset mac facts '((kernel . "Darwin") (nodename . "foxy.local")))
      (should-not (monk-machine-domain mac)))
    (should-not (monk-network-domain "foxy.local"))
    (should-not (monk-network-domain "nas.home.arpa"))
    (should-not (monk-network-domain "printer.lan"))
    (should-not (monk-network-domain "db.internal"))
    (should (equal "example.org" (monk-network-domain "LAN.Example.ORG")))
    ;; the probe asks the inventory first, then the name
    (should (equal "work-net" (monk-network-host-domain "box2")))
    (should (equal "work-net" (monk-network-host-domain "box1.corp.example")))
    (should-not (monk-network-host-domain "alone.example.net"))
    (should (equal "github.com" (monk-network-host-domain "api.github.com")))
    ;; one failed connect into work-net marks both boxes; alone is asked on its own
    (let ((connects nil)
          (monk--current-run (monk-run-create :machines nil)))
      (cl-letf (((symbol-function 'monk-network-ssh-hostname) #'identity)
                ((symbol-function 'monk-network-up-p) (lambda () t))
                ((symbol-function 'monk-network-resolve-p) (lambda (_h) t))
                ((symbol-function 'monk-network-connect-p) (lambda (host port &optional _) (push (cons host port) connects) nil)))
        (should (equal "box1.corp.example:22 does not answer" (monk-network-probe-endpoint "box1.corp.example:22")))
        (should (equal "work-net found down this run, not probed" (monk-network-probe-endpoint "box2:22")))
        (should (= 1 (length connects)))
        (should (equal "alone.example.net:443 does not answer" (monk-network-probe-endpoint "alone.example.net:443")))
        ;; a second host with no domain is not covered by the first
        (should (equal "alone.example.net:22 does not answer" (monk-network-probe-endpoint "alone.example.net:22")))
        (should (= 3 (length connects)))))))

(ert-deftest monk-test-derived-groups ()
  "monk-group and monk-keyed-groups put machines into groups from their facts."
  (let ((monk-inventory nil) (monk-inventory-derived nil))
    (monk-inventory-define '(w :hosts ((foxy) (moi :address "m") (kamen :address "k"))))
    (dolist (spec '(("foxy" "Darwin" "MacOS" 50) ("moi" "Darwin" "MacOS" 300) ("kamen" "Linux" "Raspbian" 8)))
      (let ((m (monk-inventory-find (car spec))))
        (oset m facts `((kernel . ,(nth 1 spec)) (distribution . ,(nth 2 spec)) (disk . ,(nth 3 spec))))
        (oset m classes (monk-hard-classes m))))
    (monk-group 'big-disk '(> (fact disk) 100))
    (monk-group 'macs-derived "facts.kernel == 'Darwin'")
    (monk-keyed-groups '(fact distribution) "distro")
    (should (equal '(w macs-derived distro_macos) (oref (monk-inventory-find 'foxy) groups)))
    (should (equal '(w big-disk macs-derived distro_macos) (oref (monk-inventory-find 'moi) groups)))
    (should (equal '(w distro_raspbian) (oref (monk-inventory-find 'kamen) groups)))
    ;; groups are classes and selectors
    (should (memq 'distro_raspbian (oref (monk-inventory-find 'kamen) classes)))
    (should (equal '("moi") (mapcar (lambda (m) (oref m name)) (monk-inventory-select 'big-disk))))
    ;; facts arriving later apply the rules through the hook
    (let ((late (monk-inventory-find 'foxy)))
      (oset late facts '((kernel . "Darwin") (distribution . "MacOS") (disk . 500)))
      (run-hook-with-args 'monk-facts-ready-functions late)
      (should (memq 'big-disk (oref late groups))))
    (monk-inventory-clear-derived)
    (should (equal '(w) (oref (monk-inventory-find 'moi) groups)))))

(ert-deftest monk-test-cell-cross-host-reads ()
  "machine-fact, machine-var, and machine-class read another inventory machine."
  (let ((monk-inventory nil))
    (monk-inventory-define '(w :hosts ((db :address "d" :vars ((role . "primary"))) (web))))
    (let ((db (monk-inventory-find 'db)) (web (monk-inventory-find 'web)))
      (oset db facts '((kernel . "Linux") (address . "10.0.0.5")))
      (oset db classes (monk-hard-classes db))
      (oset web facts '((kernel . "Linux")))
      (oset web classes (monk-hard-classes web))
      (should (equal "10.0.0.5" (monk-cell-eval web '(machine-fact "db" address))))
      (should (equal "primary" (monk-cell-eval web '(machine-var "db" role))))
      (should (monk-cell-eval web '(machine-class "db" linux)))
      (should (monk-cell-eval web '(= (machine-fact "db" address) "10.0.0.5")))
      (should-error (monk-cell-eval web '(machine-fact "nope" x)) :type 'monk-guard-error)
      (should (equal '(machine-fact "db" address) (monk-cell-check '(machine-fact "db" address)))))))

;;;; facts.d and nested access

(ert-deftest monk-test-facts-d-local-fact ()
  "JSON, INI, and executable .fact files become (fact local); CELL reaches inside."
  (monk-test-with-tmpdir dir
    (let ((d (concat dir "facts.d/")))
      (make-directory d)
      (with-temp-file (concat d "monk.fact") (insert "{\"role\": \"workstation\", \"tier\": 2}"))
      (with-temp-file (concat d "site.fact") (insert "[general]\nregion = eu\n[rack]\nrow=3\n"))
      (with-temp-file (concat d "dyn.fact") (insert "#!/bin/sh\necho '{\"load\": 0.5}'\n"))
      (set-file-modes (concat d "dyn.fact") #o755)
      (with-temp-file (concat d "bad.fact") (insert "not json = and not ini\n"))
      (let* ((monk-facts-d-directories (list d))
             (m (monk-local-machine :name "fd")))
        (cl-letf (((symbol-function 'monk--probe-uname) (lambda (_m) '((kernel . "Linux") (arch . "x") (hostname . "h") (nodename . "h"))))
                  ((symbol-function 'monk--probe-os) (lambda (_m) nil))
                  ((symbol-function 'monk--probe-env) (lambda (_m) nil)))
          (let ((monk-fact-cache-functions nil)) (monk-gather-facts m)))
        (let ((local (monk-machine-fact m 'local)))
          (should (equal "workstation" (cdr (assq 'role (cdr (assq 'monk local))))))
          (should (equal 2 (cdr (assq 'tier (cdr (assq 'monk local))))))
          (should (equal "eu" (cdr (assq 'region (cdr (assq 'general (cdr (assq 'site local))))))))
          (should (equal "3" (cdr (assq 'row (cdr (assq 'rack (cdr (assq 'site local))))))))
          (should (equal 0.5 (cdr (assq 'load (cdr (assq 'dyn local))))))
          ;; unparseable is kept as its own (empty) alist, not an error
          (should (assq 'bad local)))
        (should (monk-cell-eval m '(= (get (fact local) monk role) "workstation")))
        (should (monk-cell-eval m (monk-cell-guard "facts.local.monk.role == 'workstation'")))
        (should-not (monk-cell-eval m (monk-cell-guard "facts.local.monk.role == 'other'")))
        (should (monk-cell-eval m '(= (get (fact local) site rack row) "3")))
        (should (null (monk-cell-eval m '(get (fact local) nope deeper))))
        (should (equal "facts.local.monk.role" (monk-cell-to-cel '(get (fact local) monk role))))))))

;;;; Fact cache

(ert-deftest monk-test-fact-cache-round-trip-and-ttl ()
  "Live facts are stored; a fresh cache spares gathering; a stale one does not."
  (monk-test-with-history
    (let* ((m (monk-local-machine :name "cached"))
           (gathers 0)
           (monk-log-level nil))
      (cl-letf (((symbol-function 'monk--probe-uname)
                 (lambda (_m) (cl-incf gathers) '((kernel . "Linux") (arch . "x") (nodename . "n") (hostname . "n"))))
                ((symbol-function 'monk--probe-os) (lambda (_m) '((os-family . "Debian"))))
                ((symbol-function 'monk--probe-env) (lambda (_m) '((home . "/h") (user . "u")))))
        ;; first compile gathers and stores
        (monk--nodes-for (list m) (lambda (_m) (monk-directory "~/d")))
        (should (= 1 gathers))
        (should (eq 'live (oref m facts-source)))
        (should (monk-machine-facts-fresh-p m))
        (should (string-empty-p (monk-ui-facts-badge m)))
        (should (equal "Linux" (alist-get 'kernel (car (monk-history-load-facts m)))))
        ;; a new machine object for the same host loads from the cache, no gather
        (let ((m2 (monk-local-machine :name "cached")))
          (monk--nodes-for (list m2) (lambda (_m) (monk-directory "~/d")))
          (should (= 1 gathers))
          (should (eq 'cache (oref m2 facts-source)))
          (should (monk-machine-facts-fresh-p m2))
          (should (memq 'debian (oref m2 classes)))
          (should (string-prefix-p "·" (monk-ui-facts-badge m2))))
        ;; past the TTL the cache is ignored and facts are gathered again
        (let ((m3 (monk-local-machine :name "cached"))
              (monk-fact-ttl 0))
          (monk--nodes-for (list m3) (lambda (_m) (monk-directory "~/d")))
          (should (= 2 gathers))
          (should (eq 'live (oref m3 facts-source))))
        ;; a stale entry shows as stale when loaded by force
        (let ((m4 (monk-local-machine :name "cached")))
          (let ((monk-fact-ttl most-positive-fixnum)) (monk-facts-load m4))
          (let ((monk-fact-ttl 0))
            (should-not (monk-machine-facts-fresh-p m4))
            (should (string-prefix-p "!" (monk-ui-facts-badge m4)))))
        ;; flush forgets both
        (monk-facts-flush (list m))
        (should (null (oref m facts)))
        (should (null (monk-history-load-facts m)))
        (should (equal "?" (substring-no-properties (monk-ui-facts-badge m))))))))

(ert-deftest monk-test-fact-cache-serves-unreachable-machine ()
  "A machine that is off compiles with its last known facts, marked stale."
  (monk-test-with-history
    (let* ((monk-log-level nil)
           (dead (monk-test-dead-machine "dead")))
      ;; seed the cache as if it had answered yesterday
      (oset dead gathered (time-subtract (current-time) (* 2 86400)))
      (monk-history-store-facts dead)
      (let ((again (monk-machine :name "dead" :address "dead.invalid")))
        (let ((run (monk-test-with-dead-exec '("dead")
                     (monk-orchestrate (list again)
                                       (lambda (_m) (monk-apt "pkgs" '("jq") :classes nil))
                                       :passes 1))))
          ;; classes came from the cache: debian from the fake facts
          (should (memq 'debian (oref again classes)))
          (should (eq 'cache (oref again facts-source)))
          (should-not (monk-machine-facts-fresh-p again))
          (should (string-prefix-p "!" (monk-ui-facts-badge again)))
          (should (equal '("dead") (mapcar #'car (monk-run-unreachable run)))))))))

;;;; Structured diffs

(ert-deftest monk-test-structured-diff-content-and-attributes ()
  "A file whose content and mode both differ carries two entries; each renders."
  (monk-test-with-tmpdir dir
    (let* ((f (concat dir "f")))
      (with-temp-file f (insert "old\n"))
      (set-file-modes f #o644)
      (let* ((run (monk-plan (monk-test-machine) (lambda (_m) (monk-file f :content "new\n" :mode #o600))))
             (r (monk-test-result run f))
             (entries (monk-diff-entries (monk-result-diff r)))
             (text (monk-result-diff-text r)))
        (should (= 2 (length entries)))
        (should (eq 'content (monk-diff-entry-kind (car entries))))
        (should (eq 'attributes (monk-diff-entry-kind (cadr entries))))
        (should (equal '((mode . 420)) (monk-diff-entry-before (cadr entries))))
        (should (string-match-p "^-old$" text))
        (should (string-match-p "^\\+new$" text))
        (should (string-match-p "mode: 0644 → 0600" text))
        ;; the event carries Ansible's shape and comes back equal
        (let* ((event (monk-event-result r run 1 0))
               (data (alist-get 'diff event))
               (back (monk-event-diff-to-entries data)))
          (should (= 2 (length data)))
          (should (equal "old\n" (alist-get 'before (aref data 0))))
          (should (equal "content" (alist-get 'kind (aref data 0))))
          (should (equal "attributes" (alist-get 'kind (aref data 1))))
          (should (equal text (monk-diff-render back))))
        ;; a mode-only change on a directory has only the attributes entry
        (let* ((d (concat dir "d")))
          (make-directory d) (set-file-modes d #o755)
          (let ((dr (monk-test-result (monk-plan (monk-test-machine) (lambda (_m) (monk-directory d :mode #o700))) d)))
            (should (= 1 (length (monk-diff-entries (monk-result-diff dr)))))
            (should (string-match-p "mode: 0755 → 0700" (monk-result-diff-text dr)))))))))

(ert-deftest monk-test-diff-accepts-plain-string ()
  "An older or foreign diff string still renders and round-trips."
  (let ((r (monk-result-create :machine "m" :name "x" :type "t" :status 'repaired
                               :diff "--- a/x\n+++ b/x\n@@ -1 +1 @@\n-a\n+b\n")))
    (should (equal (monk-result-diff r) (monk-result-diff-text r)))
    (should (equal (monk-result-diff-text r)
                   (monk-diff-render (monk-event-diff-to-entries (monk-event-diff (monk-result-diff r))))))))

;;;; changed-when, failed-when, until, no-log

(ert-deftest monk-test-command-changed-when ()
  "A query command runs every pass; the predicate decides kept or repaired."
  (monk-test-with-tmpdir dir
    (let* ((marker (concat dir "flag"))
           (policy (lambda (_m)
                     ;; prints "changed" the first time, "same" after, and records the calls
                     (monk-command "q" "sh"
                                   :args (list "-c" (format "echo run >> %s.log; if [ -e %s ]; then echo same; else touch %s; echo changed; fi"
                                                            marker marker marker))
                                   :changed-when '(= (stdout) "changed"))))
           (first (monk-test-converge policy)))
      (should (eq 'repaired (monk-test-status first "q")))
      (should (equal "changed" (monk-result-comment (monk-test-result first "q"))))
      ;; pass two ran it again and saw "same" -> kept; converged in 2 passes
      (should (= 2 (monk-run-passes first)))
      (should (= 2 (with-temp-buffer (insert-file-contents (concat marker ".log")) (count-lines 1 (point-max)))))
      (let ((second (monk-test-converge policy :passes 1)))
        (should (eq 'kept (monk-test-status second "q")))
        (should (equal "same" (monk-result-comment (monk-test-result second "q")))))
      ;; a function predicate works too, and sees the exec
      (should (eq 'kept (monk-test-status
                         (monk-test-converge (lambda (_m) (monk-command "f" "true"
                                                                        :changed-when (lambda (exec) (not (monk-exec-ok-p exec)))))
                                             :passes 1)
                         "f"))))))

(ert-deftest monk-test-guard-that-signals-fails-the-resource-alone ()
  "A :only-if that signals fails its resource, with the error as the
comment, and the run goes on to the next resource.  A :only-if that
is not a function is refused at compile, before anything runs."
  (monk-test-with-tmpdir dir
    (let* ((monk-log-level nil)
           (m (monk-test-machine))
           (run (monk-converge m (lambda (_m)
                                   (monk-directory (concat dir "a") :only-if (lambda (_m) (error "boom")))
                                   (monk-directory (concat dir "b"))))))
      (should (eq 'failed (monk-test-status run (concat dir "a"))))
      (should (string-match-p "guard: boom" (monk-result-comment (monk-test-result run (concat dir "a")))))
      (should-not (file-directory-p (concat dir "a")))
      (should (eq 'repaired (monk-test-status run (concat dir "b"))))
      (should (file-directory-p (concat dir "b"))))
    (let ((err (should-error (monk-compile (monk-test-machine)
                                           (lambda (_m) (monk-directory (concat dir "c") :only-if '("sh" "-c" "true"))))
                             :type 'monk-policy-error)))
      (should (string-match-p ":only-if must be a function of the machine" (cadr err))))))

(ert-deftest monk-test-deferred-repair-is-skipped-not-flapping ()
  "A repair that signals `monk-deferred-error' reports skipped with its
reason; the run converges in one pass (no change counted), nothing flaps,
and :verify is not run against an unchanged machine.  An `emacs rebuild
due' notice that changed nothing read as `1 repaired, flapping' every
hour (2026-11-10)."
  (let* ((verified nil)
         (repairs 0)
         (policy (lambda (_m)
                   (monk-command "due" "true" :creates "~/never-made"
                                 :verify (lambda (_m) (setq verified t) nil))))
         (run (cl-letf (((symbol-function 'monk-repair)
                         (lambda (_r _m _changes)
                           (cl-incf repairs)
                           (signal 'monk-deferred-error (list "not done here: needs a person")))))
                (monk-test-converge policy))))
    (should (eq 'skipped (monk-test-status run "due")))
    (should (equal "not done here: needs a person" (monk-result-comment (monk-test-result run "due"))))
    (should (= 1 repairs))
    (should (= 1 (monk-run-passes run)))
    (should-not (monk-run-flapping run))
    (should (monk-run-converged-p run))
    (should-not verified)
    (should (monk-run-ok-p run))))

(ert-deftest monk-test-command-failed-when ()
  "failed-when replaces the exit-code rule in both directions."
  (let ((run (monk-test-converge
              (lambda (_m)
                ;; exits 1 but that is fine
                (monk-command "ok-nonzero" "sh" :args '("-c" "echo fine; exit 1") :creates "~/never"
                              :failed-when '(contains (stdout) "ERROR"))
                ;; exits 0 but says ERROR
                (monk-command "bad-zero" "sh" :args '("-c" "echo ERROR: disk") :creates "~/never"
                              :failed-when '(contains (stdout) "ERROR"))
                ;; rc form
                (monk-command "rc" "sh" :args '("-c" "exit 3") :creates "~/never"
                              :failed-when '(> (rc) 5)))
              :passes 1)))
    (should (eq 'repaired (monk-test-status run "ok-nonzero")))
    (should (eq 'failed (monk-test-status run "bad-zero")))
    (should (string-match-p "failed-when held: ERROR: disk" (monk-result-comment (monk-test-result run "bad-zero"))))
    (should (eq 'repaired (monk-test-status run "rc")))))

(ert-deftest monk-test-command-predicate-errors-and-exclusive ()
  (should-error (monk-compile (monk-test-machine)
                              (lambda (_m) (monk-command "x" "true" :creates "~/a" :changed-when '(= (rc) 0))))
                :type 'monk-argument-error)
  ;; a broken predicate fails the resource, with the reason
  (let ((run (monk-test-converge (lambda (_m) (monk-command "p" "true" :changed-when '(frob))) :passes 1)))
    (should (eq 'failed (monk-test-status run "p")))
    (should (string-match-p "Unknown CELL operator frob" (monk-result-comment (monk-test-result run "p"))))))

(ert-deftest monk-test-retry-until-predicate ()
  "An :until function stops the retries when it says so."
  (monk-test-with-tmpdir dir
    (let* ((tries 0)
           (waits nil))
      (cl-letf (((symbol-function 'sit-for) (lambda (secs &rest _) (push secs waits) t)))
        (let ((run (monk-test-converge
                    (lambda (_m)
                      (monk-command "poll" "sh"
                                    :args (list "-c" (format "echo $(( $(cat %s/n 2>/dev/null || echo 0) + 1 )) > %s/n; cat %s/n" dir dir dir))
                                    :changed-when '(= (stdout) "3")
                                    :retry (list :attempts 5 :interval 0
                                                 :until (lambda (result) (eq (monk-result-status result) 'repaired)))))
                    :passes 1)))
          (ignore tries)
          (should (eq 'repaired (monk-test-status run "poll")))
          (should (string-match-p "attempt 3 of 5" (monk-result-comment (monk-test-result run "poll")))))))))

(ert-deftest monk-test-no-log-censors-everything ()
  "A :no-log resource's changes, diff, and comment never reach an event or report."
  (monk-test-with-tmpdir dir
    (let* ((secret "hunter2-very-secret")
           (monk-log-level nil)
           (run (monk-test-converge
                 (lambda (_m)
                   (monk-file (concat dir "creds") :content (concat secret "\n") :no-log t)
                   (monk-line-in-file (concat dir "absent") secret :no-log t))
                 :passes 1))
           (r (monk-test-result run (concat dir "creds")))
           (f (seq-find (lambda (r) (string-prefix-p (concat dir "absent#no-log-") (monk-result-name r)))
                        (monk-run-results run))))
      (should (eq 'repaired (monk-result-status r)))
      (should (monk-result-censored r))
      (should (equal monk-censored (monk-result-comment r)))
      (should (null (monk-result-diff r)))
      (should (equal '(:censored t) (monk-result-changes r)))
      (should (eq 'failed (monk-result-status f)))
      (should (string-match-p "censored" (monk-result-comment f)))
      ;; nothing leaks through the event, the text report, or the describe line
      (let ((text (mapconcat #'monk-event-line (monk-run-events run) "")))
        (should-not (string-search secret text))
        (should (string-search "\"censored\":true" text)))
      (should-not (string-search secret (monk-run-report-string run t)))
      (should (equal monk-censored (monk-describe-changes (monk-result-changes r))))
      ;; the file itself was written
      (should (equal (concat secret "\n")
                     (with-temp-buffer (insert-file-contents (concat dir "creds")) (buffer-string))))
      ;; and the round trip keeps the flag
      (should (monk-result-censored
               (monk-event-to-result (monk-event-parse (monk-event-line (monk-event-result r run 1 0)))))))))

;;;; Unreachable machines

(defun monk-test-dead-machine (name &optional ignore)
  "Return a remote machine NAME whose every command fails like a dead ssh host."
  (let ((m (monk-machine :name name :address (concat name ".invalid")
                         :ignore-unreachable ignore)))
    (oset m facts monk-test-fake-facts)
    (oset m classes (monk-hard-classes m))
    m))

(defmacro monk-test-with-dead-exec (dead-names &rest body)
  "Run BODY with `monk-exec' failing with ssh exit 255 for machines in DEAD-NAMES."
  (declare (indent 1))
  `(cl-letf* ((real (symbol-function 'monk-exec))
              ((symbol-function 'monk-exec)
               (lambda (m program &rest args)
                 (if (member (oref m name) ,dead-names)
                     (monk-exec-create :command (cons program args) :exit-code 255
                                       :output "ssh: connect to host dead.invalid port 22: No route to host")
                   (apply real m program args))))
              ((symbol-function 'file-attributes)
               (let ((real-fa (symbol-function 'file-attributes)))
                 (lambda (file &optional id)
                   (if (and (stringp file) (string-match-p "dead\\.invalid" file))
                       (signal 'file-error (list "Opening remote file" "No route to host" file))
                     (funcall real-fa file id))))))
     ,@body))

(ert-deftest monk-test-unreachable-error-p ()
  (should (monk-unreachable-error-p '(monk-exec-error "h" ("ssh") 255 "x")))
  (should (monk-unreachable-error-p '(file-error "Opening" "No route to host" "/ssh:h:/x")))
  (should (monk-unreachable-error-p '(file-error "ssh: connect to host h port 22: Connection refused")))
  (should-not (monk-unreachable-error-p '(monk-exec-error "h" ("brew") 1 "Error: nope")))
  (should-not (monk-unreachable-error-p '(file-error "Opening" "Permission denied" "/x")))
  (should-not (monk-unreachable-error-p '(monk-resource-error "bad")))
  ;; a command that ran on the machine and talked to some other host:
  ;; the machine answered, whatever the far side said (git ls-remote
  ;; refused by a key, exit 128, took 60 resources down with it)
  (should-not (monk-unreachable-error-p
               '(monk-exec-error "h" ("git" "ls-remote" "origin" "refs/heads/master") 128
                                 "git@example.org: Permission denied (publickey).")))
  (should-not (monk-unreachable-error-p
               '(monk-exec-error "h" ("curl" "x") 7 "curl: (7) Failed to connect: Connection refused")))
  ;; exit 255 is ssh's own and stays unreachable: a remote command's
  ;; hop failed (rsync turns its own transport 255 into a resource
  ;; error before it gets here)
  (should (monk-unreachable-error-p
           '(monk-exec-error "h" ("uname" "-s") 255 "ssh: connect to host h port 22: Connection timed out")))
  ;; on the local machine no ssh is in the path: 255 is the program's
  ;; own exit (a batch Emacs that died on an error took the machine
  ;; "unreachable" with it, 2026-11-25); on a remote one it is ssh's
  (let ((local (monk-test-machine))
        (remote (monk-machine :name "far" :address "far.example")))
    (should-not (monk-unreachable-error-p
                 '(monk-exec-error "testbox" ("emacs" "--batch" "-l" "x") 255 "Cannot open load file: x") local))
    (should (monk-unreachable-error-p
             '(monk-exec-error "far" ("emacs" "--batch" "-l" "x") 255 "ssh: connect to host far port 22: Connection timed out") remote))))

(ert-deftest monk-test-local-command-exit-255-is-a-failure-not-unreachable ()
  "A local command that exits 255 fails its own resource and nothing else runs dark."
  (monk-test-with-tmpdir dir
    (let* ((after (concat dir "after-it"))
           (policy (lambda (_m)
                     (monk-command "dies" "sh" :args '("-c" "echo boom >&2; exit 255") :creates "~/never-made-1")
                     (monk-directory after)))
           (run (monk-test-converge policy)))
      (should (eq 'failed (monk-test-status run "dies")))
      (should (string-match-p "boom" (monk-result-comment (monk-test-result run "dies"))))
      (should (eq 'repaired (monk-test-status run after)))
      (should-not (monk-run-unreachable run))
      (should (= 0 (monk-run-count run monk-status-unreachable))))))

(ert-deftest monk-test-unreachable-machine-marks-all-its-nodes ()
  "A machine that does not answer gets unreachable results, once per resource,
the other machine converges, cross-machine dependents skip with the host named,
the run is not ok, and the exit code says 4."
  (monk-test-with-tmpdir dir
    (let* ((live (car (monk-test-machines "live")))
           (dead (monk-test-dead-machine "dead"))
           (monk-log-level nil)
           (run (monk-test-with-dead-exec '("dead")
                  (monk-orchestrate
                   (list dead live)
                   (lambda (m)
                     (monk-command (format "probe-%s" (oref m name)) "true" :creates "~/never")
                     (monk-command (format "second-%s" (oref m name)) "true" :creates "~/never")
                     (when (equal (oref m name) "live")
                       (monk-directory (concat dir "after-dead") :require '((dead . "probe-dead")))
                       (monk-directory (concat dir "free"))))
                   :passes 2))))
      (should (eq monk-status-unreachable (monk-result-status (monk-run-result run '("dead" . "probe-dead")))))
      (should (eq monk-status-unreachable (monk-result-status (monk-run-result run '("dead" . "second-dead")))))
      ;; real TRAMP answered for the :creates check; either text is right, one line
      (let ((c (monk-result-comment (monk-run-result run '("dead" . "second-dead")))))
        (should (string-match-p "No route to host\\|Tramp failed to connect" c))
        (should-not (string-search "\n" c)))
      (should (eq monk-status-repaired (monk-result-status (monk-run-result run (cons "live" (concat dir "free"))))))
      (should (eq monk-status-skipped (monk-result-status (monk-run-result run (cons "live" (concat dir "after-dead"))))))
      (should (string-match-p "dead is unreachable" (monk-result-comment (monk-run-result run (cons "live" (concat dir "after-dead"))))))
      (should (equal '("dead") (mapcar #'car (monk-run-unreachable run))))
      (should-not (monk-run-ok-p run))
      (should (= 4 (monk-run-exit-code run)))
      (should (= 2 (monk-run-count run monk-status-unreachable)))
      (should (string-match-p "2 unreachable" (monk-run-summary run))))))

(ert-deftest monk-test-unreachable-ignored-machine-keeps-run-ok ()
  (let* ((dead (monk-test-dead-machine "laptop" t))
         (monk-log-level nil)
         (run (monk-test-with-dead-exec '("laptop")
                (monk-orchestrate (list dead)
                                  (lambda (_m) (monk-command "p" "true" :creates "~/never"))
                                  :passes 1))))
    (should (eq monk-status-unreachable (monk-result-status (monk-run-result run '("laptop" . "p")))))
    (should (monk-run-ok-p run))
    (should (= 0 (monk-run-exit-code run)))))

(ert-deftest monk-test-unreachable-at-fact-time ()
  "A machine that dies before facts are gathered still gets nodes, all unreachable."
  (let* ((dead (monk-machine :name "dead" :address "dead.invalid"))
         (monk-log-level nil)
         (run (monk-test-with-dead-exec '("dead")
                (monk-orchestrate (list dead) (lambda (_m) (monk-command "p" "true" :creates "~/never")) :passes 1))))
    (should (equal '("dead") (mapcar #'car (monk-run-unreachable run))))
    (should (eq monk-status-unreachable (monk-result-status (monk-run-result run '("dead" . "p")))))
    (should (= 4 (monk-run-exit-code run)))))

(ert-deftest monk-test-unreachable-exit-code-combines ()
  (monk-test-with-tmpdir dir
    (let* ((live (car (monk-test-machines "live")))
           (dead (monk-test-dead-machine "dead"))
           (monk-log-level nil)
           (run (monk-test-with-dead-exec '("dead")
                  (monk-orchestrate (list dead live)
                                    (lambda (m)
                                      (monk-command "p" "true" :creates "~/never")
                                      (when (equal (oref m name) "live")
                                        (monk-line-in-file (concat dir "absent") "x")))
                                    :passes 1))))
      (should (= 6 (monk-run-exit-code run)))
      (should (equal 6 (alist-get 'exit_code (monk-event-run 'run-end run))))
      (should (equal ["dead"] (alist-get 'unreachable (monk-event-run 'run-end run)))))))

(ert-deftest monk-test-inventory-ignore-unreachable-var ()
  (let ((monk-inventory nil))
    (monk-inventory-define '(w :hosts ((a :vars ((ignore_unreachable . t))) (b))))
    (should (monk-machine-ignores-unreachable-p (monk-inventory-find 'a)))
    (should-not (monk-machine-ignores-unreachable-p (monk-inventory-find 'b)))))

;;;; Salt items: tags, result hook, watch suppression, folds

(ert-deftest monk-test-event-tags ()
  "Every event carries a /-joined tag; names never go into tags."
  (should (equal "monk/run/r1/prog/host/3" (monk-event-tag "run" "r1" "prog" "host" 3)))
  (should (equal "monk/drift/h" (monk-event-tag "drift" "h" nil)))
  (should (equal "monk/x/a_b" (monk-event-tag "x" "a/b")))
  (should (monk-event-tag-matches-p "monk/run" "monk/run/r1/end"))
  (should-not (monk-event-tag-matches-p "monk/run" "monk/runs/r1"))
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d")))))
           (events (monk-run-events run))
           (id (monk-run-id run)))
      (should (equal (list (format "monk/run/%s/new" id)
                           (format "monk/run/%s/prog/testbox/0" id)
                           (format "monk/run/%s/end" id))
                     (mapcar (lambda (e) (alist-get 'tag e)) events)))
      (should (eql 0 (alist-get 'seq (nth 1 events))))
      (should (equal (format "monk/drift/testbox")
                     (alist-get 'tag (monk-event-drift '("testbox" . "~/x") "/x" 'changed))))
      (should (equal "changed" (alist-get 'change (monk-event-drift '("testbox" . "~/x") "/x" 'changed))))
      (should (equal (format "monk/run/%s/pass/2" id) (alist-get 'tag (monk-event-pass run 2 1)))))))

(ert-deftest monk-test-result-functions-hook ()
  "Each finished result reaches `monk-result-functions' with the run."
  (monk-test-with-tmpdir dir
    (let* ((seen nil)
           (monk-result-functions
            (list (lambda (result run) (push (cons (monk-result-name result) (and run t)) seen))
                  (lambda (&rest _) (error "boom"))))
           (monk-log-level nil))
      (monk-test-converge (lambda (_m)
                            (monk-directory (concat dir "a"))
                            (monk-directory (concat dir "b")))
                          :passes 1)
      (should (equal (list (cons (concat dir "a") t) (cons (concat dir "b") t))
                     (reverse seen))))))

(ert-deftest monk-test-watch-suppressed-during-any-run ()
  "Events during a run that the watch did not start are ignored."
  (require 'monk-watch)
  (let ((w (monk-watch-create :machines nil :policy #'ignore)))
    (setf (monk-watch-last-run-end w) 0.0)
    (let ((monk-watch-settle 0.0))
      (should-not (monk-watch--suppressed-p w))
      (let ((monk--current-run (monk-run-create)))
        (should (monk-watch--suppressed-p w))))))

(ert-deftest monk-test-ui-detail-folds-kept ()
  "kept and skipped groups start folded; repaired starts open."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-directory (concat dir "d"))
                  (monk-directory (concat dir "e") :classes '(mars))))))
      ;; second run: d kept
      (setq run (monk-test-converge
                 (lambda (_m)
                   (monk-directory (concat dir "d"))
                   (monk-directory (concat dir "new"))
                   (monk-directory (concat dir "e") :classes '(mars)))))
      (with-temp-buffer
        (monk-ui-mode)
        (setq monk-ui--run run)
        (monk-ui-detail-buffer "testbox")
        (with-current-buffer (format monk-ui-detail-buffer-format "testbox")
          (goto-char (point-min))
          (search-forward "repaired (1)")
          (forward-line 1)
          (should-not (get-text-property (point) 'invisible))
          (goto-char (point-min))
          (search-forward "kept (1)")
          (should (looking-at ".*TAB to expand"))
          (forward-line 1)
          (should (get-text-property (point) 'invisible))
          (goto-char (point-min))
          (search-forward "skipped (1)")
          (forward-line 1)
          (should (get-text-property (point) 'invisible)))
        (kill-buffer (format monk-ui-detail-buffer-format "testbox"))))))

(ert-deftest monk-test-history-events-and-seq ()
  "Results carry seq and pass; the run-end event is recorded and queryable by prefix."
  (monk-test-with-history
    (monk-test-with-tmpdir dir
      (let* ((run (monk-test-converge (lambda (_m)
                                        (monk-directory (concat dir "a"))
                                        (monk-directory (concat dir "b")))))
             (rows (monk-history-results :run (monk-run-id run))))
        (should (equal '(0 1) (mapcar (lambda (r) (alist-get 'seq r)) rows)))
        (should (equal (list (monk-run-passes run) (monk-run-passes run))
                       (mapcar (lambda (r) (alist-get 'pass r)) rows)))
        (let ((events (monk-history-events "monk/run")))
          (should (= 1 (length events)))
          (should (equal (format "monk/run/%s/end" (monk-run-id run)) (alist-get 'tag (car events))))
          (should (equal "run-end" (alist-get 'event (alist-get 'data (car events))))))
        (should (null (monk-history-events "monk/drift")))
        (monk-history-record-event (monk-event-drift '("testbox" . "~/x") "/x" 'changed))
        (should (= 1 (length (monk-history-events "monk/drift/testbox"))))))))

;;;; Salt items: prereq, listen, retry, verify, order, available, mock, fatal, handled, aggregate

(ert-deftest monk-test-prereq-runs-only-when-target-would-change ()
  "A :prereq resource runs before its target and only when the target would change."
  (monk-test-with-tmpdir dir
    (let* ((log (concat dir "log"))
           (policy (lambda (_m)
                     (monk-command "before" "sh"
                                   :args (list "-c" (format "echo before >> %s" log))
                                   :creates (concat dir "never")
                                   :prereq (list (concat dir "conf")))
                     (monk-file (concat dir "conf") :content "v1\n")))
           (first (monk-test-converge policy :passes 1))
           (second (monk-test-converge policy :passes 1)))
      ;; order: before ran ahead of conf
      (should (equal (list "before" (concat dir "conf"))
                     (list (monk-result-name (car (monk-run-results first)))
                           (monk-result-name (cadr (monk-run-results first))))))
      (should (eq 'repaired (monk-test-status first "before")))
      (should (eq 'repaired (monk-test-status first (concat dir "conf"))))
      (should (equal "before\n" (with-temp-buffer (insert-file-contents log) (buffer-string))))
      ;; second run: conf is kept, so before is skipped with the prereq reason
      (should (eq 'skipped (monk-test-status second "before")))
      (should (equal monk-skip-prereq (monk-result-comment (monk-test-result second "before"))))
      (should (equal "before\n" (with-temp-buffer (insert-file-contents log) (buffer-string)))))))

(ert-deftest monk-test-prereq-ignores-a-target-that-is-itself-skipped ()
  "Salt #68438: a target skipped by its own guard does not fire the prereq."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-directory (concat dir "before") :prereq (list (concat dir "conf")))
                  (monk-file (concat dir "conf") :content "x\n" :classes '(mars)))
                :passes 1)))
      (should (eq 'skipped (monk-test-status run (concat dir "before"))))
      (should (eq 'skipped (monk-test-status run (concat dir "conf")))))))

(ert-deftest monk-test-prereq-dry-run ()
  "In a plan, a prereq resource is would-repair only when its target would change."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (policy (lambda (_m)
                     (monk-directory (concat dir "before") :prereq (list (concat dir "conf")))
                     (monk-file (concat dir "conf") :content "x\n")))
           (plan (monk-plan m policy)))
      (should (eq 'would-repair (monk-test-status plan (concat dir "before"))))
      (should-not (file-directory-p (concat dir "before"))))))

(ert-deftest monk-test-listen-fires-once-after-convergence ()
  "Two watched files change across two passes; the listener acts once."
  (monk-test-with-tmpdir dir
    (let* ((count (concat dir "restarts"))
           (policy (lambda (_m)
                     (monk-file (concat dir "a.conf") :content "a\n")
                     ;; b depends on a so it repairs in the same pass but later;
                     ;; either way, the listener must fire exactly once.
                     (monk-file (concat dir "b.conf") :content "b\n" :require (list (concat dir "a.conf")))
                     (monk-command "svc" "sh"
                                   :args (list "-c" (format "echo r >> %s" count))
                                   :listen (list (concat dir "a.conf") (concat dir "b.conf")))))
           (run (monk-test-converge policy)))
      (should (eq 'repaired (monk-test-status run "svc")))
      (should (string-match-p "listen: .*a.conf.*b.conf" (monk-result-comment (monk-test-result run "svc"))))
      (should (= 1 (with-temp-buffer (insert-file-contents count) (count-lines 1 (point-max)))))
      ;; nothing changed: the listener stays kept
      (let ((again (monk-test-converge policy)))
        (should (eq 'kept (monk-test-status again "svc")))
        (should (= 1 (with-temp-buffer (insert-file-contents count) (count-lines 1 (point-max)))))))))

(ert-deftest monk-test-listen-gates-like-require ()
  "A listener whose ref failed is skipped, and does not fire."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-line-in-file (concat dir "missing") "x")
                  (monk-command "svc" "true" :listen (list (concat dir "missing#x")))))))
      (should (eq 'skipped (monk-test-status run "svc"))))))

(ert-deftest monk-test-retry-until-success-with-backoff ()
  "A resource that fails twice then succeeds is repaired on the third try."
  (monk-test-with-tmpdir dir
    (let* ((tries 0) (waits nil)
           (monk-log-level nil))
      (cl-letf (((symbol-function 'sit-for) (lambda (secs &rest _) (push secs waits) t)))
        (let ((run (monk-test-converge
                    (lambda (_m)
                      (monk-command "flaky" "sh"
                                    :args (list "-c" (format "test -e %s/ok" dir))
                                    :creates (concat dir "never")
                                    :retry '(:attempts 3 :interval 1 :backoff 2))))))
          (ignore tries)
          (should (eq 'failed (monk-test-status run "flaky")))
          (should (string-match-p "attempt 3 of 3" (monk-result-comment (monk-test-result run "flaky"))))
          (should (equal '(1.0 2.0) (reverse waits)))))
      (with-temp-file (concat dir "ok") (insert ""))
      (let ((run (monk-test-converge
                  (lambda (_m)
                    (monk-command "flaky" "sh"
                                  :args (list "-c" (format "test -e %s/ok" dir))
                                  :creates (concat dir "never")
                                  :retry '(:attempts 3 :interval 0))))))
        (should (eq 'repaired (monk-test-status run "flaky")))
        (should-not (string-match-p "attempt" (or (monk-result-comment (monk-test-result run "flaky")) "")))))))

(ert-deftest monk-test-retry-defaults-and-cap ()
  (let ((r (monk-command-resource :name "x" :program "true" :retry t)))
    (should (equal 2 (plist-get (monk--retry-plan r) :attempts)))
    (should (equal 30 (plist-get (monk--retry-plan r) :interval)))
    (should (eq 'success (plist-get (monk--retry-plan r) :until))))
  (let ((r (monk-command-resource :name "x" :program "true" :retry '(:attempts 5 :interval 1000))))
    (should (equal 5 (plist-get (monk--retry-plan r) :attempts)))
    (cl-letf (((symbol-function 'sit-for) (lambda (secs &rest _) secs)))
      (should (= monk-retry-max-interval (monk--retry-wait (monk--retry-plan r) 2)))))
  (should (null (monk--retry-plan (monk-command-resource :name "x" :program "true")))))

(ert-deftest monk-test-retry-dry-run-only-reports ()
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil) (waits nil))
      (cl-letf (((symbol-function 'sit-for) (lambda (secs &rest _) (push secs waits) t)))
        (let ((plan (monk-plan m (lambda (_m) (monk-directory (concat dir "d") :retry '(:attempts 4))))))
          (should (eq 'would-repair (monk-test-status plan (concat dir "d"))))
          (should (string-match-p "retry up to 4" (monk-result-comment (monk-test-result plan (concat dir "d")))))
          (should (null waits)))))))

(ert-deftest monk-test-verify-fails-a-command-after-it-ran ()
  "A :verify that exits non-zero turns a successful command into a failure."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-command "bad" "true" :creates (concat dir "never")
                                :verify '("sh" "-c" "echo nope; exit 3"))
                  (monk-command "good" "true" :creates (concat dir "never")
                                :verify (lambda (_m) nil))
                  (monk-command "fn" "true" :creates (concat dir "never")
                                :verify (lambda (_m) "state is wrong")))
                :passes 1)))
      (should (eq 'failed (monk-test-status run "bad")))
      (should (string-match-p "verify failed: sh exited 3: nope" (monk-result-comment (monk-test-result run "bad"))))
      (should (eq 'repaired (monk-test-status run "good")))
      (should (eq 'failed (monk-test-status run "fn")))
      (should (string-match-p "state is wrong" (monk-result-comment (monk-test-result run "fn")))))))

(ert-deftest monk-test-order-first-and-last ()
  "`:order' breaks ties; requisites still win."
  (monk-test-with-tmpdir dir
    (let* ((run (monk-test-converge
                 (lambda (_m)
                   (monk-directory (concat dir "b"))
                   (monk-directory (concat dir "z") :order 'last)
                   (monk-directory (concat dir "a") :order 'first)
                   (monk-directory (concat dir "after-z") :require (list (concat dir "z"))))
                 :passes 1))
           (names (mapcar (lambda (r) (file-name-nondirectory (monk-result-name r)))
                          (monk-run-results run))))
      (should (equal '("a" "b" "z" "after-z") names))))
  (should-error (monk-test-converge (lambda (_m) (monk-directory "~/x" :order 'middle)))
                :type 'monk-policy-error))

(ert-deftest monk-test-available-p-skips-with-reason ()
  "A resource type that is not available here is skipped, not failed."
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (run (cl-letf (((symbol-function 'monk-exec)
                         (lambda (_m program &rest args)
                           (if (and (equal program "sh") (seq-some (lambda (a) (string-match-p "command -v" a)) args))
                               (monk-exec-create :exit-code 1 :output "")
                             (monk-exec-create :exit-code 0 :output "")))))
                (monk-converge m (lambda (_m)
                                   (monk-brew "b" '("jq") :classes nil)
                                   (monk-apt "a" '("jq") :classes nil))
                               :passes 1))))
    (should (eq 'skipped (monk-test-status run "b")))
    (should (equal "brew is not on this machine" (monk-result-comment (monk-test-result run "b"))))
    (should (eq 'skipped (monk-test-status run "a")))
    (should (monk-run-ok-p run))))

;;;; Offline: resources that need the network

(ert-deftest monk-test-url-host ()
  "`monk-url-host' reads the host out of URLs, scp-style remotes, and bare names,
and sees no host in a local path."
  (should (equal "github.com" (monk-url-host "https://github.com/o/n.git")))
  (should (equal "github.com" (monk-url-host "https://user:pw@github.com:443/o/n")))
  (should (equal "git.sv.gnu.org" (monk-url-host "tzz@git.sv.gnu.org:/srv/git/emacs.git")))
  (should (equal "host" (monk-url-host "host:path/x")))
  (should (equal "host.example" (monk-url-host "rsync://host.example/module/")))
  (should (equal "::1" (monk-url-host "http://[::1]:8080/")))
  (should (equal "example.org" (monk-url-host "example.org")))
  (should-not (monk-url-host "/tmp/origin.git"))
  (should-not (monk-url-host "~/src/x"))
  (should-not (monk-url-host "./rel"))
  (should-not (monk-url-host ""))
  ;; ports: explicit, by scheme, default 22 for bare and scp forms
  (should (= 443 (monk-url-port "https://github.com/o/n.git")))
  (should (= 8443 (monk-url-port "https://github.com:8443/o/n")))
  (should (= 80 (monk-url-port "http://example.org/")))
  (should (= 9418 (monk-url-port "git://git.example/repo")))
  (should (= 873 (monk-url-port "rsync://host.example/module/")))
  (should (= 22 (monk-url-port "ssh://host.example/repo")))
  (should (= 22 (monk-url-port "tzz@git.sv.gnu.org:/srv/git/emacs.git")))
  (should (= 22 (monk-url-port "example.org")))
  (should (= 2222 (monk-url-port "example.org:2222")))
  (should-not (monk-url-port "/tmp/x"))
  (should (equal "github.com:443" (monk-url-endpoint "https://github.com/o/n.git")))
  (should (equal "github.com:22" (monk-url-endpoint "https://github.com/o/n.git" 22)))
  (should (equal "::1:8080" (monk-url-endpoint "http://[::1]:8080/")))
  (should (equal "github.com" (monk-endpoint-host "github.com:443")))
  (should (= 443 (monk-endpoint-port "github.com:443")))
  (should (= 22 (monk-endpoint-port "github.com"))))

(ert-deftest monk-test-network-ssh-alias-resolves-through-its-hostname ()
  "A name that is an ssh alias is resolved by its HostName, so a short work
alias is online when its real host is; a name ssh does not know is itself;
an invalid name and a missing ssh fall back to the name unchanged.  The
ssh config is a throwaway file passed with -F, never the user's own."
  (skip-unless (executable-find "ssh"))
  (monk-test-with-tmpdir dir
    (let ((config (concat dir "ssh_config")) (resolved nil))
      (with-temp-file config (insert "Host work-box\n  HostName box.example.org\n"))
      (cl-letf* ((real (symbol-function 'call-process))
                 ((symbol-function 'call-process)
                  (lambda (program &rest args)
                    (if (and (equal program monk-network-ssh-program) (equal (nth 3 args) "-G"))
                        (apply real program (nth 0 args) (nth 1 args) (nth 2 args) "-F" config (nthcdr 3 args))
                      (apply real program args))))
                 ((symbol-function 'monk-network-up-p) (lambda () t))
                 ((symbol-function 'monk-network-resolve-p) (lambda (host) (equal host "box.example.org")))
                 ((symbol-function 'monk-network-connect-p)
                  (lambda (host _port &optional _timeout) (push host resolved) (equal host "box.example.org"))))
        (should (equal "box.example.org" (monk-network-ssh-hostname "work-box")))
        (should (equal "plain.example" (monk-network-ssh-hostname "plain.example")))
        (should (equal "bad name" (monk-network-ssh-hostname "bad name")))
        ;; the alias is online through its real host, and that is what was connected to
        (should (monk-network-host-reachable-p "work-box:22"))
        (should (equal '("box.example.org") resolved))
        ;; an alias whose HostName is loopback is never offline, no connect
        (with-temp-file config (insert "Host here\n  HostName 127.0.0.1\n"))
        (setq resolved nil)
        (should (monk-network-host-reachable-p "here:22"))
        (should-not resolved))
      ;; no ssh at all: the name stands
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
        (should (equal "work-box" (monk-network-ssh-hostname "work-box")))))))

(ert-deftest monk-test-network-probe-stages ()
  "The probe has three stages and stops at the first that says no: an ssh
alias becomes its HostName, the name must resolve, the port must answer a
connect.  A cached resolver with the radio off (macOS) passes stage two
and fails stage three; a network with no resolver fails stage two and
never connects; loopback and IP literals skip the lookup."
  (let ((connects nil) (lookups nil)
        ;; the cache and the domain marks live in the run context
        (monk--current-run (monk-run-create :machines nil)))
    (cl-letf (((symbol-function 'monk-network-ssh-hostname) (lambda (name) (if (equal name "work") "work.example.org" name)))
              ((symbol-function 'monk-network-up-p) (lambda () t))
              ((symbol-function 'monk-network-resolve-p)
               (lambda (host) (push host lookups) (member host '("work.example.org" "cached.example" "other.cached.example" "far.example"))))
              ((symbol-function 'monk-network-connect-p)
               (lambda (host port &optional _timeout) (push (cons host port) connects) (equal host "work.example.org"))))
      ;; alias -> real host -> resolves -> connects on 22
      (should (monk-network-host-reachable-p "work:22"))
      (should (equal '(("work.example.org" . 22)) connects))
      ;; radio off: resolves from the cache, the connect fails: offline
      (should-not (monk-network-host-reachable-p "cached.example:443"))
      (should (equal '("cached.example" . 443) (car connects)))
      ;; the same endpoint again: answered from the run cache, no second connect
      (setq connects nil)
      (should (equal "cached.example:443 does not answer" (monk-network-probe-endpoint "cached.example:443")))
      (should-not connects)
      ;; a neighbour in the same domain: not probed, the domain is down this run
      (should (equal "cached.example found down this run, not probed" (monk-network-probe-endpoint "other.cached.example:22")))
      (should-not connects)
      ;; a different domain is still asked
      (should-not (monk-network-host-reachable-p "far.example:443"))
      (should (equal '("far.example" . 443) (car connects)))
      ;; no resolver: stage two says no, no connect is tried
      (setq connects nil)
      (should-not (monk-network-host-reachable-p "dark.example:443"))
      (should-not connects)
      (should (member "dark.example" lookups))
      ;; loopback never asks anything
      (setq connects nil lookups nil)
      (should (monk-network-host-reachable-p "localhost:9999"))
      (should (monk-network-host-reachable-p "127.0.0.1:22"))
      (should-not connects) (should-not lookups)))
  ;; an IP literal skips the lookup in the real resolve-p
  (cl-letf (((symbol-function 'monk-network--resolver) (lambda () (error "must not be asked"))))
    (should (monk-network-resolve-p "203.0.113.7"))
    (should (monk-network-resolve-p "2001:db8::1")))
  ;; the real connect: loopback refuses on a closed port, which counts as an answer
  (should (monk-network-connect-p "127.0.0.1" 1 1.0)))

(ert-deftest monk-test-network-probe-gates ()
  "Nothing is probed when the OS has no default route; nothing is probed under
`monk-network-probe' nil (every host assumed up) or on a machine whose
inventory says `probe' nil; `resolve' stops before the connect."
  (let ((connects 0) (lookups 0))
    (cl-letf (((symbol-function 'monk-network-ssh-hostname) #'identity)
              ((symbol-function 'monk-network-resolve-p) (lambda (_h) (cl-incf lookups) t))
              ((symbol-function 'monk-network-connect-p) (lambda (&rest _) (cl-incf connects) nil)))
      ;; no route: offline at once, no lookup, no connect
      (cl-letf (((symbol-function 'monk-network-up-p) (lambda () nil)))
        (let ((monk--current-run (monk-run-create :machines nil)))
          (should (equal "no default route" (monk-network-probe-endpoint "github.com:443")))
          (should (= 0 lookups)) (should (= 0 connects))))
      (cl-letf (((symbol-function 'monk-network-up-p) (lambda () t)))
        ;; never probe: no stage runs and nothing is offline
        (let ((monk-network-probe nil)
              (r (monk-git-resource :name "~/x" :repo "https://github.com/a/b.git")))
          (should-not (monk-resource-offline-host r (monk-test-machine)))
          (should (= 0 lookups)) (should (= 0 connects)))
        ;; resolve only: the lookup runs, the connect never does, the host counts as up
        (let ((monk-network-probe 'resolve)
              (monk--current-run (monk-run-create :machines nil)))
          (should-not (monk-network-probe-endpoint "github.com:443"))
          (should (= 1 lookups)) (should (= 0 connects)))
        ;; a machine with probe nil in the inventory: assumed up, nothing asked
        (let* ((m (monk-test-machine))
               (r (monk-git-resource :name "~/x" :repo "https://github.com/a/b.git")))
          (oset m vars '((probe . nil)))
          (setq lookups 0 connects 0)
          (should-not (monk-resource-offline-host r m))
          (should (= 0 lookups)) (should (= 0 connects))
          ;; the same resource on a machine that probes: offline, with the reason
          (let ((monk--current-run (monk-run-create :machines nil)))
            (should (equal '("github.com:443" . "github.com:443 does not answer")
                           (monk-resource-offline-host r (monk-test-machine))))))))))

(ert-deftest monk-test-network-hosts-per-class ()
  "Each class that reaches out names its hosts: git its remote, brew and the
tap GitHub, rsync its remote sides, repo-file its URL but not a checkout;
the :network key adds to every one and a local remote adds nothing."
  (require 'monk-sync) (require 'monk-repo)
  (should (equal '("github.com:443") (monk-resource-network-hosts (monk-git-resource :name "~/x" :repo "https://github.com/a/b.git"))))
  (should (equal '("git.sv.gnu.org:22") (monk-resource-network-hosts (monk-git-resource :name "~/x" :repo "tzz@git.sv.gnu.org:/srv/git/emacs.git"))))
  (should-not (monk-resource-network-hosts (monk-git-resource :name "~/x" :repo "/tmp/origin.git")))
  (should (equal '("mirror.example:22" "github.com:443")
                 (monk-resource-network-hosts (monk-git-resource :name "~/x" :repo "https://github.com/a/b.git" :network "mirror.example"))))
  (should (equal '("github.com:443") (monk-resource-network-hosts (monk-brew-resource :name "b" :packages '("jq")))))
  (should (equal '("github.com:443") (monk-resource-network-hosts (monk-brew-tap-resource :name "a/b"))))
  (should (equal '("work.example:22") (monk-resource-network-hosts (monk-rsync-resource :name "s" :sources '("/x") :destination "work.example:dst"))))
  (should (equal '("rs.example:873") (monk-resource-network-hosts (monk-rsync-resource :name "s" :sources '("rsync://rs.example/m/") :destination "/local"))))
  (should-not (monk-resource-network-hosts (monk-rsync-resource :name "s" :sources '("/x") :destination "/y")))
  (should (equal '("github.com:443") (monk-resource-network-hosts (monk-repo-file-resource :name "/tmp/f" :repo "https://github.com/o/n" :path "etc/conf"))))
  (should-not (monk-resource-network-hosts (monk-repo-file-resource :name "/tmp/f" :repo "https://github.com/o/n" :checkout "/tmp/co" :path "etc/conf")))
  (should (equal '("example.org:443") (monk-resource-network-hosts (monk-command-resource :name "c" :program "curl" :network "https://example.org/x"))))
  (should (equal '("example.org:8443") (monk-resource-network-hosts (monk-command-resource :name "c" :program "curl" :network "https://example.org:8443/x"))))
  (should (equal '("work.example:22") (monk-resource-network-hosts (monk-command-resource :name "c" :program "ssh" :network "work.example"))))
  (should-not (monk-resource-network-hosts (monk-directory-resource :name "/tmp/d"))))

(ert-deftest monk-test-offline-policy-skip-kept-fail ()
  "A resource whose host does not resolve is skipped with the host named
\(default), reported kept under `kept', or left to fail under `fail';
the summary counts offline resources apart; one lookup per host per run;
local hosts never count as offline."
  (require 'monk-cli)
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (lookups nil)
           (policy (lambda (_m)
                     (monk-git (concat dir "clone") "https://github.com/a/b.git")
                     (monk-command "fetch" "true" :network "example.org")
                     (monk-command "local" "true" :network "localhost" :creates (concat dir "local-ran"))
                     (monk-directory (concat dir "ok")))))
      (cl-letf (((symbol-function 'monk-network-up-p) (lambda () t))
                ((symbol-function 'monk-network-resolve-p) (lambda (_host) t))
                ((symbol-function 'monk-network-connect-p)
                 (lambda (host _port &optional _timeout) (push host lookups) (not (member host '("github.com" "example.org"))))))
        ;; skip (the default)
        (let ((run (monk-converge m policy :passes 1)))
          (should (eq 'skipped (monk-test-status run (concat dir "clone"))))
          (should (equal "offline: github.com:443 is not reachable (github.com:443 does not answer)" (monk-result-comment (monk-test-result run (concat dir "clone")))))
          (should (eq 'skipped (monk-test-status run "fetch")))
          ;; localhost is never offline: the command ran (`true' leaves no file, so it stays due)
          (should-not (eq 'skipped (monk-test-status run "local")))
          (should (eq 'repaired (monk-test-status run (concat dir "ok"))))
          (should (= 2 (monk-run-offline-count run)))
          (should (monk-run-ok-p run))
          (should (string-match-p "offline: 2" (monk-cli-summary-line run)))
          ;; github.com, example.org: once each, localhost never asked
          (should (equal '("example.org" "github.com") (sort (copy-sequence lookups) #'string<))))
        ;; kept
        (setq lookups nil)
        (let* ((monk-offline-policy 'kept)
               (run (monk-converge m policy :passes 1)))
          (should (eq 'kept (monk-test-status run (concat dir "clone"))))
          (should (equal "offline: github.com:443 is not reachable (github.com:443 does not answer)" (monk-result-comment (monk-test-result run (concat dir "clone")))))
          (should (= 2 (monk-run-offline-count run)))
          (should (string-match-p "offline: 2" (monk-cli-summary-line run))))
        ;; fail: no lookup at all, the command runs and fails on its own
        (setq lookups nil)
        (let* ((monk-offline-policy 'fail)
               (run (cl-letf (((symbol-function 'monk-exec)
                               (lambda (_m program &rest args)
                                 (if (equal program vc-git-program)
                                     (monk-exec-create :exit-code 128 :output "fatal: unable to access: Could not resolve host: github.com")
                                   (ignore args)
                                   (monk-exec-create :exit-code 0 :output "")))))
                      (monk-converge m policy :passes 1))))
          (should-not lookups)
          (should (= 0 (monk-run-offline-count run)))
          (should-not (eq 'skipped (monk-test-status run (concat dir "clone")))))))))

(ert-deftest monk-test-offline-stops-the-chain-after-the-dependency ()
  "A chain converges up to its network dependency and not past it: what
comes before runs, the offline resource is left alone, and everything that
requires it skips with the host named.  Under `kept' the offline resource
reads green but still does not satisfy its dependents."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (policy (lambda (_m)
                     (monk-directory (concat dir "before"))
                     (monk-git (concat dir "clone") "https://github.com/a/b.git" :require (list (concat dir "before")))
                     (monk-command "build" "true" :creates (concat dir "built") :require (list (concat dir "clone")))
                     (monk-symlink (concat dir "link") (concat dir "built") :require '("build"))
                     (monk-directory (concat dir "beside")))))
      (cl-letf (((symbol-function 'monk-network-connect-p) (lambda (&rest _) nil))
                ((symbol-function 'monk-network-up-p) (lambda () t))
                ((symbol-function 'monk-network-resolve-p) (lambda (_host) t)))
        (let ((run (monk-converge m policy :passes 1)))
          (should (eq 'repaired (monk-test-status run (concat dir "before"))))
          (should (eq 'repaired (monk-test-status run (concat dir "beside"))))
          (should (eq 'skipped (monk-test-status run (concat dir "clone"))))
          (should (eq 'skipped (monk-test-status run "build")))
          (should (equal (format "offline: github.com:443 is not reachable (github.com:443 does not answer) (require %s)" (concat dir "clone"))
                         (monk-result-comment (monk-test-result run "build"))))
          (should (eq 'skipped (monk-test-status run (concat dir "link"))))
          ;; two links down, the path back is in the comment
          (should (equal (format "offline: github.com:443 is not reachable (github.com:443 does not answer) (require %s) (require build)" (concat dir "clone"))
                         (monk-result-comment (monk-test-result run (concat dir "link")))))
          ;; the whole chain behind the network counts as offline
          (should (= 3 (monk-run-offline-count run)))
          (should (monk-run-ok-p run)))
        (let* ((monk-offline-policy 'kept)
               (run (monk-converge m policy :passes 1)))
          (should (eq 'kept (monk-test-status run (concat dir "clone"))))
          (should (eq 'skipped (monk-test-status run "build")))
          (should (string-match-p "offline: github.com:443" (monk-result-comment (monk-test-result run "build"))))
          (should (eq 'skipped (monk-test-status run (concat dir "link")))))))))

(ert-deftest monk-test-refused-host-is-not-knocked-again ()
  "The first resource a host turns away (ssh denies the key, sshd throttles)
marks the endpoint refused for the run: later resources naming it skip with
the refusal instead of connecting, the run line counts them as refused, a
dependent of a refused resource skips too, and a different host is
untouched.  Eleven rsyncs to one box tripped MaxStartups on 2026-12-04."
  (require 'monk-sync) (require 'monk-cli)
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (ssh-calls 0)
           (denied (concat "debug1: Connecting to box.example.org [10.0.0.9] port 22.\n"
                           "debug1: Connection established.\n"
                           "debug1: Offering public key: /home/u/.ssh/id_rsa\n"
                           "u@box.example.org: Permission denied (publickey,password)."))
           (policy (lambda (_m)
                     (monk-command "first" "ssh" :args '("box.example.org" "true") :network "box.example.org"
                                   :creates (concat dir "never"))
                     (monk-command "second" "ssh" :args '("box.example.org" "true") :network "box.example.org"
                                   :creates (concat dir "never2"))
                     (monk-rsync "third" (list (concat dir "src")) "box.example.org:dst")
                     (monk-directory (concat dir "after") :require '("second"))
                     (monk-command "elsewhere" "ssh" :args '("other.example.net" "true") :network "other.example.net"
                                   :creates (concat dir "never3")))))
      (make-directory (concat dir "src"))
      (cl-letf (((symbol-function 'monk-network-up-p) (lambda () t))
                ((symbol-function 'monk-network-ssh-hostname) #'identity)
                ((symbol-function 'monk-network-resolve-p) (lambda (_h) t))
                ((symbol-function 'monk-network-connect-p) (lambda (&rest _) t))
                ((symbol-function 'monk-exec)
                 (lambda (_m program &rest args)
                   (cond
                    ((member program '("ssh" "rsync"))
                     (cl-incf ssh-calls)
                     (monk-exec-create :command (cons program args) :exit-code 255 :output denied))
                    (t (ignore args) (monk-exec-create :exit-code 0 :output ""))))))
        (let ((run (monk-converge m policy :passes 1)))
          ;; the first one knocked and was refused; its comment is the gist, not sixty lines
          (should (eq 'failed (monk-test-status run "first")))
          (should (string-prefix-p "ssh refused our key: " (monk-result-comment (monk-test-result run "first"))))
          (should-not (string-match-p "debug1" (monk-result-comment (monk-test-result run "first"))))
          ;; the second and the rsync to the same host did not knock
          (should (eq 'skipped (monk-test-status run "second")))
          (should (equal "refused: box.example.org:22 ssh refused our key" (monk-result-comment (monk-test-result run "second"))))
          (should (eq 'skipped (monk-test-status run "third")))
          ;; a dependent of a refused resource is not satisfied by it
          (should (eq 'skipped (monk-test-status run (concat dir "after"))))
          (should (string-match-p "refused: box.example.org:22" (monk-result-comment (monk-test-result run (concat dir "after")))))
          ;; the other host was asked on its own, and refused on its own
          (should (eq 'failed (monk-test-status run "elsewhere")))
          ;; two connections in all: one per host
          (should (= 2 ssh-calls))
          (should (= 3 (monk-run-refused-count run)))
          (should (= 0 (monk-run-offline-count run)))
          (should (string-match-p "refused: 3" (monk-cli-summary-line run))))))))

(ert-deftest monk-test-offline-found-by-the-command ()
  "When the probe said an endpoint was there but the command's own words say
the network is gone (`Could not resolve host'), the resource is offline per
`monk-offline-policy', not failed; the endpoint is marked down for the run,
so the next resource to it skips without knocking; `fail' keeps the failure.
A laptop coming back online, 2026-12-10."
  (skip-unless (executable-find "git"))
  (require 'monk-cli)
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (process-environment (append monk-test-git-identity process-environment))
           (origin (concat dir "origin.git"))
           (first (concat dir "first")) (second (concat dir "second"))
           (url "https://forge.invalid/arjen/upiv.git")
           (git-calls nil)
           (policy (lambda (_m)
                     (monk-git first url :branch "main")
                     (monk-git second url :branch "main")
                     (monk-directory (concat dir "after") :require (list first)))))
      ;; two real clones whose remote is a host that will not resolve
      (monk-test-git dir "init" "-q" "--bare" "-b" "main" origin)
      (let ((seed (concat dir "seed")))
        (make-directory seed)
        (monk-test-git seed "init" "-q" "-b" "main")
        (with-temp-file (concat seed "/f") (insert "1\n"))
        (monk-test-git seed "add" "f")
        (monk-test-git seed "commit" "-q" "-m" "one")
        (monk-test-git seed "remote" "add" "origin" origin)
        (monk-test-git seed "push" "-q" "origin" "main"))
      (dolist (clone (list first second))
        (monk-test-git dir "clone" "-q" origin clone)
        (monk-test-git clone "remote" "set-url" "origin" url))
      ;; the probe says yes (a resolver cache would); git says no
      (cl-letf* (((symbol-function 'monk-network-up-p) (lambda () t))
                 ((symbol-function 'monk-network-ssh-hostname) #'identity)
                 ((symbol-function 'monk-network-resolve-p) (lambda (_h) t))
                 ((symbol-function 'monk-network-connect-p) (lambda (&rest _) t))
                 (real-batch (symbol-function 'monk-exec-batch))
                 ((symbol-function 'monk-exec-batch)
                  (lambda (machine commands)
                    (mapcar (lambda (c)
                              (if (member "ls-remote" c)
                                  (progn (push c git-calls)
                                         (monk-exec-create :command c :exit-code 128
                                                           :output "fatal: unable to access 'https://forge.invalid/arjen/upiv.git/': Could not resolve host: forge.invalid\n"))
                                (car (funcall real-batch machine (list c)))))
                            commands))))
        (let ((run (monk-converge m policy :passes 1)))
          (should (eq 'skipped (monk-test-status run first)))
          (should (equal "offline: forge.invalid:443 is not reachable (forge.invalid does not resolve, the command found)"
                         (monk-result-comment (monk-test-result run first))))
          ;; both ls-remotes ran in the one batch; the second's own error
          ;; says the same, and a later resource to the host would not knock
          (should (eq 'skipped (monk-test-status run second)))
          (should (equal (monk-result-comment (monk-test-result run first))
                         (monk-result-comment (monk-test-result run second))))
          ;; the dependent counts as offline too: the chain behind the host
          (should (eq 'skipped (monk-test-status run (concat dir "after"))))
          (should (= 3 (monk-run-offline-count run)))
          (should (= 0 (monk-run-count run monk-status-failed)))
          (should (string-match-p "offline: 3" (monk-cli-summary-line run))))
        ;; kept: green with the comment; fail: the old failure
        (let* ((monk-offline-policy 'kept)
               (run (monk-converge m policy :passes 1)))
          (should (eq 'kept (monk-test-status run first)))
          (should (string-prefix-p "offline: forge.invalid:443" (monk-result-comment (monk-test-result run first)))))
        (let* ((monk-offline-policy 'fail)
               (run (monk-converge m policy :passes 1)))
          (should (eq 'failed (monk-test-status run first)))
          (should (string-match-p "Could not resolve host" (monk-result-comment (monk-test-result run first)))))
        ;; the words alone, outside a run
        (should (equal "does not resolve" (monk-network-offline-reason "fatal: Could not resolve host: x")))
        (should (equal "does not answer" (monk-network-offline-reason "curl: (7) Failed to connect to x port 443")))
        (should-not (monk-network-offline-reason "error: pathspec 'x' did not match"))))))

(ert-deftest monk-test-ssh-agent-discovery ()
  "A live SSH_AUTH_SOCK is kept; a dead one is replaced by what launchctl
publishes on macOS and the environment is updated for children; with
neither the description says none and names the dead path.  The sockets
are throwaway listeners under a temp dir, never the user's agent."
  (monk-test-with-tmpdir dir
    (let* ((live (concat dir "live.sock"))
           (other (concat dir "other.sock"))
           (listener (make-network-process :name "monk-test-agent" :family 'local :service live :server t :noquery t))
           (listener2 (make-network-process :name "monk-test-agent2" :family 'local :service other :server t :noquery t))
           (saved (getenv "SSH_AUTH_SOCK")))
      (unwind-protect
          (progn
            (should (monk-ssh-agent-socket-live-p live))
            (should-not (monk-ssh-agent-socket-live-p (concat dir "none.sock")))
            (should-not (monk-ssh-agent-socket-live-p dir))
            ;; live in the environment: kept, source environment, no launchctl asked
            (setenv "SSH_AUTH_SOCK" live)
            (cl-letf (((symbol-function 'call-process) (lambda (&rest _) (error "launchctl must not be asked"))))
              (should (equal (cons live 'environment) (monk-ssh-agent-socket)))
              (should (equal (cons live 'environment) (monk-ssh-agent-adopt)))
              (should (equal (format "ssh agent: %s" (abbreviate-file-name live)) (monk-ssh-agent-description))))
            ;; dead in the environment, live in launchd: adopted, environment rewritten
            (setenv "SSH_AUTH_SOCK" (concat dir "gone.sock"))
            (cl-letf (((symbol-function 'executable-find) (lambda (p &rest _) (equal p "launchctl")))
                      ((symbol-function 'call-process)
                       (lambda (program &optional _in dest _display &rest args)
                         (should (equal program "launchctl"))
                         (should (equal args '("getenv" "SSH_AUTH_SOCK")))
                         (let ((buf (if (consp dest) (car dest) dest)))
                           (when (eq buf t) (insert other "\n")))
                         0)))
              (let ((system-type 'darwin))
                (should (equal (cons other 'launchctl) (monk-ssh-agent-socket)))
                (should (string-match-p "from launchctl; SSH_AUTH_SOCK was stale" (monk-ssh-agent-description)))
                (should (equal (cons other 'launchctl) (monk-ssh-agent-adopt)))
                (should (equal other (getenv "SSH_AUTH_SOCK")))
                ;; now live in the environment: environment again
                (should (equal (cons other 'environment) (monk-ssh-agent-socket))))
              ;; not darwin: launchctl is never consulted
              (setenv "SSH_AUTH_SOCK" (concat dir "gone.sock"))
              (let ((system-type 'gnu/linux))
                (should-not (monk-ssh-agent-socket))
                (should (string-match-p "none (SSH_AUTH_SOCK=.*gone.sock is dead)" (monk-ssh-agent-description)))))
            ;; nothing anywhere
            (setenv "SSH_AUTH_SOCK" nil)
            (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 1)))
              (let ((system-type 'darwin))
                (should-not (monk-ssh-agent-adopt))
                (should (equal "ssh agent: none" (monk-ssh-agent-description))))))
        (delete-process listener) (delete-process listener2)
        (setenv "SSH_AUTH_SOCK" saved)))))

(ert-deftest monk-test-refusal-signatures ()
  "The texts sshd and ssh print when a host turns us away map to short reasons;
an ordinary failure maps to nothing and leaves no mark."
  (should (equal "ssh refused our key" (monk-network-refusal-reason "x: Permission denied (publickey,password).")))
  (should (equal "sshd is throttling connections (MaxStartups)"
                 (monk-network-refusal-reason "kex_exchange_identification: banner line 0: Not allowed at this time")))
  (should (equal "the host reset the connection" (monk-network-refusal-reason "read: Connection reset by peer")))
  (should-not (monk-network-refusal-reason "fatal: not a git repository"))
  (should-not (monk-network-refusal-reason nil))
  (let ((monk--current-run (monk-run-create :machines nil))
        (r (monk-command-resource :name "c" :program "ssh" :network "box.example.org")))
    (should-not (monk-network-note-refusal r "exit 1: something else"))
    (should-not (monk-network-refused-reason "box.example.org:22"))
    (should (equal "ssh refused our key" (monk-network-note-refusal r "Permission denied (publickey)")))
    (should (equal "ssh refused our key" (monk-network-refused-reason "box.example.org:22")))
    (should (equal "refused this run: ssh refused our key" (monk-network-probe-endpoint "box.example.org:22")))))

(ert-deftest monk-test-brew-update-skipped-offline ()
  "Off the network the brew class-init runs no `brew update' and logs one line;
on it the update runs as before."
  (let ((m (monk-test-machine)) (monk-log-level nil) (calls nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args) (push (cons program (seq-take-while #'stringp args)) calls)
                 (monk-exec-create :exit-code 0 :output "")))
              ((symbol-function 'monk-network-connect-p) (lambda (&rest _) nil))
              ((symbol-function 'monk-network-up-p) (lambda () t))
              ((symbol-function 'monk-network-resolve-p) (lambda (_host) t)))
      (should-not (monk-resource-class-init (monk-brew-resource :name "b" :packages '("jq")) m))
      (should-not calls))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args) (push (cons program (seq-take-while #'stringp args)) calls)
                 (monk-exec-create :exit-code 0 :output "")))
              ((symbol-function 'monk-network-connect-p) (lambda (&rest _) t))
              ((symbol-function 'monk-network-up-p) (lambda () t))
              ((symbol-function 'monk-network-resolve-p) (lambda (_host) t)))
      ;; no repository known (brew printed nothing): the update runs
      (should (equal "brew update" (monk-resource-class-init (monk-brew-resource :name "b" :packages '("jq")) m)))
      (should (equal '(("brew" "update" "--quiet") ("brew" "--repository")) calls)))))

(ert-deftest monk-test-brew-update-throttled-by-fetch-head ()
  "A `brew update' younger than `monk-brew-update-interval' is not repeated:
the age comes from FETCH_HEAD of the Homebrew repository.  An old one
runs again, and an interval of zero never asks."
  (monk-test-with-tmpdir dir
    (let ((m (monk-test-machine)) (monk-log-level nil) (calls nil)
          (fetch-head (concat dir ".git/FETCH_HEAD")))
      (make-directory (concat dir ".git") t)
      (with-temp-file fetch-head (insert "x"))
      (cl-letf (((symbol-function 'monk-exec)
                 (lambda (_m program &rest args)
                   (let ((words (seq-take-while #'stringp args)))
                     (push (cons program words) calls)
                     (monk-exec-create :exit-code 0
                                       :output (if (equal words '("--repository")) (directory-file-name dir) "")))))
                ((symbol-function 'monk-network-connect-p) (lambda (&rest _) t))
                ((symbol-function 'monk-network-up-p) (lambda () t))
                ((symbol-function 'monk-network-resolve-p) (lambda (_host) t)))
        (let ((monk-brew-update-interval 86400))
          (should (string-match-p "\\`brew update skipped, last one 00h 00m 0[0-9]s ago\\'"
                                  (monk-resource-class-init (monk-brew-resource :name "b" :packages '("jq")) m)))
          (should (equal '(("brew" "--repository")) calls))
          ;; two days old: due
          (set-file-times fetch-head (time-subtract nil (* 2 86400)))
          (setq calls nil)
          (should (equal "brew update" (monk-resource-class-init (monk-brew-resource :name "b" :packages '("jq")) m)))
          (should (equal '(("brew" "update" "--quiet") ("brew" "--repository")) calls)))
        ;; zero: every run, and the age is not even asked
        (let ((monk-brew-update-interval 0))
          (setq calls nil)
          (should (equal "brew update" (monk-resource-class-init (monk-brew-resource :name "b" :packages '("jq")) m)))
          (should (equal '(("brew" "update" "--quiet")) calls)))))))

(ert-deftest monk-test-offline-batch-and-aggregate-paths ()
  "Offline applies to a git checkout in a parallel batch and to an aggregated
brew set alike: neither runs a command, each member gets the reason."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil) (calls nil)
           (clones (mapcar (lambda (n) (concat dir (format "c%d" n))) '(1 2 3))))
      (cl-letf (((symbol-function 'monk-network-connect-p) (lambda (&rest _) nil))
                ((symbol-function 'monk-network-up-p) (lambda () t))
                ((symbol-function 'monk-network-resolve-p) (lambda (_host) t))
                ((symbol-function 'monk-exec)
                 (lambda (_m program &rest args) (push (cons program (seq-take-while #'stringp args)) calls)
                   (monk-exec-create :exit-code 0 :output ""))))
        (let ((run (monk-converge m (lambda (_m)
                                      (dolist (c clones) (monk-git c "https://github.com/a/b.git"))
                                      (monk-brew "one" '("jq") :classes nil)
                                      (monk-brew "two" '("rg") :classes nil))
                                 :passes 1)))
          (dolist (c clones)
            (should (eq 'skipped (monk-test-status run c)))
            (should (equal "offline: github.com:443 is not reachable (github.com:443 does not answer)" (monk-result-comment (monk-test-result run c)))))
          (should (eq 'skipped (monk-test-status run "one")))
          (should (eq 'skipped (monk-test-status run "two")))
          (should (= 5 (monk-run-offline-count run)))
          ;; brew's availability probe (command -v) is the only thing that ran
          (should-not (seq-find (lambda (c) (member (car c) (list vc-git-program "brew"))) calls)))))))

(ert-deftest monk-test-mock-run-calls-nothing ()
  "A mock run orders the graph and evaluates requisites without touching the host."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (checked nil)
           (run (cl-letf (((symbol-function 'monk-check)
                           (lambda (&rest _) (setq checked t) nil)))
                  (monk-orchestrate (list m)
                                    (lambda (_m)
                                      (monk-directory (concat dir "a"))
                                      (monk-directory (concat dir "b") :require (list (concat dir "a")))
                                      (monk-directory (concat dir "c") :onchanges (list (concat dir "a"))))
                                    :mock t))))
      (should-not checked)
      (should (monk-run-mock run))
      (should (= 1 (monk-run-passes run)))
      (should (equal (list monk-comment-mocked monk-comment-mocked "onchanges: nothing changed")
                     (mapcar #'monk-result-comment (monk-run-results run))))
      (should-not (file-directory-p (concat dir "a"))))))

(ert-deftest monk-test-fatal-stops-only-its-machine ()
  "A :fatal failure skips the rest of that machine; other machines finish."
  (monk-test-with-tmpdir dir
    (let* ((machines (monk-test-machines "a" "b"))
           (monk-log-level nil)
           (run (monk-orchestrate
                 machines
                 (lambda (m)
                   (when (equal (oref m name) "a")
                     (monk-line-in-file (concat dir "missing") "x" :fatal t))
                   (monk-directory (concat dir (oref m name) "-after")))
                 :passes 1)))
      (should (eq monk-status-failed (monk-result-status (monk-run-result run (cons "a" (concat dir "missing#x"))))))
      (should (eq monk-status-skipped (monk-result-status (monk-run-result run (cons "a" (concat dir "a-after"))))))
      (should (equal monk-skip-fatal (monk-result-comment (monk-run-result run (cons "a" (concat dir "a-after"))))))
      (should (eq monk-status-repaired (monk-result-status (monk-run-result run (cons "b" (concat dir "b-after"))))))
      (should-not (file-directory-p (concat dir "a-after"))))))

(ert-deftest monk-test-handled-onfail-rescues ()
  "A successful :onfail handler with :handled t makes the run ok."
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-line-in-file (concat dir "missing") "x")
                  (monk-directory (concat dir "rescue") :onfail (list (concat dir "missing#x")) :handled t))
                :passes 1)))
      (should (eq 'failed (monk-test-status run (concat dir "missing#x"))))
      (should (eq 'repaired (monk-test-status run (concat dir "rescue"))))
      (should (equal (list (cons "testbox" (concat dir "missing#x"))) (monk-run-rescued run)))
      (should (monk-run-ok-p run)))
    ;; without :handled the failure still counts
    (let ((run (monk-test-converge
                (lambda (_m)
                  (monk-line-in-file (concat dir "missing2") "x")
                  (monk-directory (concat dir "rescue2") :onfail (list (concat dir "missing2#x"))))
                :passes 1)))
      (should-not (monk-run-ok-p run)))))

(ert-deftest monk-test-run-context-cache ()
  "The run context caches per run and is gone after it."
  (should (null (monk-run-context-get 'x)))
  (let ((calls 0))
    (monk-test-with-tmpdir dir
      (monk-test-converge
       (lambda (_m)
         (monk-command "c1" "true" :creates (concat dir "n")
                       :verify (lambda (_m) (monk-with-run-cache '(k) (cl-incf calls) nil)))
         (monk-command "c2" "true" :creates (concat dir "n")
                       :verify (lambda (_m) (monk-with-run-cache '(k) (cl-incf calls) nil))))
       :passes 1))
    ;; nil results are not cached (the macro uses `or'), so both compute;
    ;; with a non-nil value the second call hits the cache
    (should (= 2 calls)))
  (let ((calls 0))
    (monk-test-with-tmpdir dir
      (monk-test-converge
       (lambda (_m)
         (monk-command "c1" "true" :creates (concat dir "n")
                       :verify (lambda (_m) (monk-with-run-cache '(k) (cl-incf calls) 'seen) nil))
         (monk-command "c2" "true" :creates (concat dir "n")
                       :verify (lambda (_m) (monk-with-run-cache '(k) (cl-incf calls) 'seen) nil)))
       :passes 1))
    (should (= 1 calls)))
  (should (null monk--current-run)))

(ert-deftest monk-test-class-init-runs-once-per-machine ()
  "apt-get update runs once per run per machine, before the first apt resource."
  (let* ((machines (monk-test-machines "a" "b"))
         (monk-log-level nil)
         (updates nil)
         (run (cl-letf (((symbol-function 'monk-exec)
                         (lambda (m program &rest args)
                           (cond
                            ((member "update" args)
                             (push (oref m name) updates)
                             (monk-exec-create :exit-code 0 :output ""))
                            ((equal program "dpkg-query")
                             (monk-exec-create :exit-code 0 :output "jq installed\ncurl installed\n"))
                            (t (monk-exec-create :exit-code 0 :output ""))))))
                (monk-orchestrate machines
                                  (lambda (_m)
                                    (monk-apt "one" '("jq") :classes nil)
                                    (monk-apt "two" '("curl") :classes nil))
                                  :passes 1))))
    (ignore run)
    (should (equal '("a" "b") (sort updates #'string<)))
    (should (= 2 (length updates)))))

(ert-deftest monk-test-aggregate-merges-independent-apt-resources ()
  "Two apt resources with no requisite between them install in one call."
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (installs nil)
         (monk-apt-update nil)
         (run (cl-letf (((symbol-function 'monk-exec)
                         (lambda (_m program &rest args)
                           (cond
                            ((equal program "dpkg-query")
                             (monk-exec-create :exit-code 0 :output "a installed\n"))
                            ((member "install" args)
                             (push (seq-take-while #'stringp (cdr (member "-q" args))) installs)
                             (monk-exec-create :exit-code 0 :output ""))
                            (t (monk-exec-create :exit-code 0 :output ""))))))
                (monk-converge m (lambda (_m)
                                   (monk-apt "set1" '("a" "b") :classes nil)
                                   (monk-apt "set2" '("c") :classes nil)
                                   (monk-directory "/tmp" :require '("set1"))
                                   (monk-apt "set3" '("d") :classes nil :require '("/tmp")))
                               :passes 1))))
    ;; set1 and set2 merged; set3 depends transitively on set1 so it ran alone
    (should (= 2 (length installs)))
    (should (equal '("b" "c") (sort (copy-sequence (car (last installs))) #'string<)))
    (should (equal '("d") (car installs)))
    (should (eq 'repaired (monk-test-status run "set1")))
    (should (equal '(:install ("b") :degree 0.5) (monk-result-changes (monk-test-result run "set1"))))
    (should (eq 'repaired (monk-test-status run "set2")))
    (should (string-match-p "aggregated with 1 other" (monk-result-comment (monk-test-result run "set2"))))
    (should (eq 'repaired (monk-test-status run "set3")))))

;;;; History

(defmacro monk-test-with-history (&rest body)
  "Run BODY with a fresh history database in a temporary MONK_HOME."
  (declare (indent 0))
  `(monk-test-with-tmpdir home
     (require 'monk-history)
     (let ((old-home (getenv "MONK_HOME")))
       (unwind-protect
           (progn
             (setenv "MONK_HOME" home)
             (monk-history-close)
             (let ((monk-history-file nil))
               ,@body))
         (monk-history-close)
         (setenv "MONK_HOME" old-home)))))

(ert-deftest monk-test-history-location ()
  "MONK_HOME wins; root goes to /etc/monk; others to XDG."
  (let ((old (getenv "MONK_HOME")))
    (unwind-protect
        (progn
          (setenv "MONK_HOME" "/tmp/mh")
          (should (equal "/tmp/mh/" (monk-home-directory)))
          (setenv "MONK_HOME" nil)
          (cl-letf (((symbol-function 'user-uid) (lambda () 0)))
            (should (equal "/etc/monk/" (monk-home-directory))))
          (cl-letf (((symbol-function 'user-uid) (lambda () 1000)))
            (should (string-suffix-p "/monk/" (monk-home-directory)))
            (should (string-match-p "\\.local/share/monk/$\\|XDG" (monk-home-directory)))))
      (setenv "MONK_HOME" old))))

(ert-deftest monk-test-history-records-runs ()
  "Every finished run lands in the database with its results."
  (monk-test-with-history
    (monk-test-with-tmpdir dir
      (let* ((policy (lambda (_m)
                       (monk-directory (concat dir "d"))
                       (monk-line-in-file (concat dir "missing") "x")))
             (m (monk-test-machine))
             (monk-log-level nil)
             (plan (monk-plan m policy))
             (apply (monk-apply plan))
             (runs (monk-history-runs)))
        (should (= 2 (length runs)))
        ;; newest first
        (should (equal (monk-run-id apply) (alist-get 'id (car runs))))
        (should (equal (monk-run-id plan) (alist-get 'plan_id (car runs))))
        (should (eq 0 (alist-get 'dry_run (car runs))))
        (should (eq 1 (alist-get 'dry_run (cadr runs))))
        (should (eq 1 (alist-get 'repaired (car runs))))
        (should (eq 1 (alist-get 'failed (car runs))))
        (should (equal "testbox" (alist-get 'hosts (car runs))))
        (should (= 2 (monk-history-run-count)))
        (should (= 1 (monk-history-run-count :dry-run t)))
        (let ((results (monk-history-results :run (monk-run-id apply))))
          (should (= 2 (length results)))
          (should (member "repaired" (mapcar (lambda (r) (alist-get 'status r)) results)))
          (should (member "failed" (mapcar (lambda (r) (alist-get 'status r)) results))))
        ;; filters
        ;; the plan fails the same check, so two failed rows exist
        (should (= 2 (length (monk-history-results :status 'failed))))
        (should (= 1 (length (monk-history-results :status 'failed :dry-run nil))))
        (should (= 2 (length (monk-history-results :name (concat dir "d")))))
        (should (= 1 (length (monk-history-results :name (concat dir "d") :changed t :dry-run nil))))
        (should (= 1 (length (monk-history-repairs "testbox" (concat dir "d")))))
        (should (null (monk-history-runs :host "nobody")))
        (should (= 2 (length (monk-history-runs :host "testbox"))))
        (should (= 2 (length (monk-history-runs :since "1h"))))
        (should (null (monk-history-runs :until "1h")))
        (should (= 1 (length (monk-history-runs :limit 1))))
        (should-error (monk-history-runs :bogus 1) :type 'monk-error)
        ;; recording twice does not duplicate
        (monk-history-record apply)
        (should (= 2 (monk-history-run-count)))
        (should (= 2 (length (monk-history-results :run (monk-run-id apply)))))))))

(ert-deftest monk-test-history-run-roundtrip ()
  "A run read back from history has the same results and summary."
  (monk-test-with-history
    (monk-test-with-tmpdir dir
      (let* ((m (monk-test-machine))
             (monk-log-level nil)
             (run (monk-converge m (lambda (_m) (monk-file (concat dir "f") :content "hi\n"))))
             (back (monk-history-run (monk-run-id run))))
        (should back)
        (should (equal (monk-run-summary run) (monk-run-summary back)))
        (let ((r (car (monk-run-results back))))
          (should (eq monk-status-repaired (monk-result-status r)))
          (should (equal "file" (monk-result-type r)))
          ;; changes come back as a plist that the describer accepts
          (should (keywordp (car (monk-result-changes r))))
          (should (stringp (monk-describe-changes (monk-result-changes r))))
          (should (monk-result-diff r))
          (should (equal (monk-run-id run) (monk-run-id back))))
        (should (null (monk-history-run "nope")))))))

(ert-deftest monk-test-history-mode-off-records-nothing ()
  (monk-test-with-history
    (monk-test-with-tmpdir dir
      (monk-history-mode -1)
      (unwind-protect
          (progn
            (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))
            (should (= 0 (monk-history-run-count))))
        (monk-history-mode 1)))))

(ert-deftest monk-test-history-delete-before ()
  (monk-test-with-history
    (monk-test-with-tmpdir dir
      (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))
      (should (= 1 (monk-history-run-count)))
      (should (= 0 (monk-history-delete-before "1h")))
      (should (= 1 (monk-history-delete-before (current-time))))
      (should (= 0 (monk-history-run-count)))
      (should (null (monk-history-results))))))

(ert-deftest monk-test-history-agent-ops ()
  "history-runs and history-results answer over the agent handler with filters."
  (require 'monk-agent)
  (monk-test-with-history
    (monk-test-with-tmpdir dir
      (let ((monk-log-level nil))
        (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))
        (monk-plan (monk-test-machine) (lambda (_m) (monk-directory (concat dir "e")))))
      (let* ((out (with-output-to-string
                    (monk-agent-handle '((op . "history-runs") (dry_run . :false)))))
             (response (monk-event-parse (string-trim out))))
        (should (eq t (alist-get 'ok response)))
        (should (= 1 (alist-get 'count response)))
        (should (equal "testbox" (alist-get 'hosts (aref (alist-get 'rows response) 0)))))
      (let* ((out (with-output-to-string
                    (monk-agent-handle `((op . "history-results") (changed . t) (limit . 10)))))
             (response (monk-event-parse (string-trim out))))
        (should (= 2 (alist-get 'count response)))
        (should (member (alist-get 'status (aref (alist-get 'rows response) 0))
                        '("repaired" "would-repair"))))
      ;; filters plist from JSON keeps underscores mapped
      (should (equal '(:host "h" :dry-run nil :limit 5)
                     (monk-history-filters-from-json '((host . "h") (dry_run . :false) (limit . 5))))))))

(ert-deftest monk-test-ui-history-buffer ()
  "h lists runs; RET opens one; c lists its changes; r shows a timeline."
  (require 'monk-ui)
  (monk-test-with-history
    (monk-test-with-tmpdir dir
      (let* ((m (monk-test-machine))
             (monk-log-level nil)
             (run (monk-converge m (lambda (_m) (monk-directory (concat dir "d"))))))
        (save-window-excursion (monk-ui-history))
        (with-current-buffer monk-ui-history-buffer-name
          (should (derived-mode-p 'monk-ui-history-mode))
          (should (eq (key-binding "q") 'monk-ui-quit))
          (should (= 1 (length tabulated-list-entries)))
          (should (equal (monk-run-id run) (tabulated-list-get-id (point-min))))
          (goto-char (point-min))
          (save-window-excursion
            (monk-ui-history-open-run)
            (should (derived-mode-p 'monk-ui-mode))
            (should (equal (monk-run-summary run) (monk-run-summary monk-ui--run))))
          (save-window-excursion
            (monk-ui-history-changes)
            (goto-char (point-min))
            (should (search-forward "1 change" nil t))
            (should (search-forward (concat dir "d") nil t)))
          (save-window-excursion
            (monk-ui-history-resource "testbox" (concat dir "d"))
            (goto-char (point-min))
            (should (search-forward "repaired" nil t))))
        (dolist (b (buffer-list))
          (when (string-prefix-p "*monk" (buffer-name b)) (kill-buffer b)))))))

;;;; Origins and jump to source

(ert-deftest monk-test-resource-origin-from-file ()
  "A policy loaded from a file stamps each resource with that file."
  (monk-test-with-tmpdir dir
    (let ((policy-file (concat dir "policy.el")))
      (with-temp-file policy-file
        (insert ";; -*- lexical-binding: t; -*-\n"
                "(defun monk-test-origin-policy (_m)\n"
                "  (monk-directory \"~/from-file\"))\n"))
      (load policy-file nil t)
      (let* ((m (monk-test-machine))
             (resources (monk-compile m #'monk-test-origin-policy))
             (origin (oref (car resources) origin)))
        (should (equal (cdr origin) "~/from-file"))
        (should (equal (file-name-sans-extension (car origin))
                       (file-name-sans-extension policy-file)))
        (should (equal (monk-origin-file origin) policy-file))
        ;; the result carries it through a run
        (let* ((monk-log-level nil)
               (run (monk-plan m #'monk-test-origin-policy))
               (result (car (monk-run-results run))))
          (should (equal origin (monk-result-origin result)))
          (save-window-excursion
            (monk-result-find-definition result)
            (should (equal (buffer-file-name) policy-file))
            (should (looking-at ".*monk-directory \"~/from-file\"")))
          (kill-buffer (get-file-buffer policy-file))))
      (fmakunbound 'monk-test-origin-policy))))

(ert-deftest monk-test-lambda-policy-origin-is-visited-file ()
  "A lambda policy compiled while visiting a file is credited to that file."
  (monk-test-with-tmpdir dir
    (let ((file (concat dir "scratch.el")))
      (with-temp-file file (insert "(monk-directory \"~/x\")\n"))
      (with-current-buffer (find-file-noselect file)
        (let ((resources (monk-compile (monk-test-machine)
                                       (lambda (_m) (monk-directory "~/x")))))
          (should (equal (cons file "~/x") (oref (car resources) origin)))))
      (kill-buffer (get-file-buffer file)))))

(ert-deftest monk-test-origin-without-file ()
  "Without a file, the origin has no path and jumping is a user error."
  (let* ((load-file-name nil)
         (resources (with-temp-buffer
                      (monk-compile (monk-test-machine) (lambda (_m) (monk-directory "~/x"))))))
    (should (null (car (oref (car resources) origin))))
    (should-error (monk-find-origin (oref (car resources) origin)) :type 'user-error)))

(ert-deftest monk-test-inventory-origin ()
  "Machines remember the file that defined the inventory."
  (monk-test-with-tmpdir dir
    (let ((file (concat dir "inventory.el")))
      (with-temp-file file
        (insert ";; inventory\n"
                "(monk-inventory-define\n"
                " '(world :hosts ((alpha)\n"
                "                 (beta :address \"b\")\n"
                "                 (betamax))))\n"))
      (let ((monk-inventory nil))
        (load file nil t)
        (should (equal (cons file "alpha") (oref (monk-inventory-find 'alpha) origin)))
        (save-window-excursion
          (monk-machine-find-definition (monk-inventory-find 'beta))
          (should (equal (buffer-file-name) file))
          ;; on the line of (beta ...), not the first line and not betamax
          (should (= 4 (line-number-at-pos)))
          (should (looking-at " *(beta :address")))
        (kill-buffer (get-file-buffer file))))))

(ert-deftest monk-test-event-carries-source ()
  "The event record carries the policy file under native.source and restores it."
  (require 'monk-event)
  (let* ((result (monk-result-create :machine "m" :name "~/x" :type "directory"
                                     :status monk-status-kept
                                     :origin '("/tmp/policy" . "~/x")))
         (run (monk-run-create :machines nil :results (list result) :passes 1))
         (event (monk-event-result result run 1))
         (back (monk-event-to-result (monk-event-parse (monk-event-line event)))))
    (should (equal "/tmp/policy" (alist-get 'source (alist-get 'native event))))
    (should (equal '("/tmp/policy" . "~/x") (monk-result-origin back)))))

(ert-deftest monk-test-ui-find-definition-from-buffers ()
  "`.' in the detail, inspector, and query buffers finds the thing at point."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let ((policy-file (concat dir "policy.el"))
          (inventory-file (concat dir "inventory.el")))
      (with-temp-file policy-file
        (insert ";; -*- lexical-binding: t; -*-\n"
                "(defun monk-test-jump-policy (_m) (monk-directory \"~/jump\"))\n"))
      (with-temp-file inventory-file
        (insert "(monk-inventory-define '(world :hosts ((testbox))))\n"))
      (load policy-file nil t)
      (let ((monk-inventory nil) (monk-log-level nil))
        (load inventory-file nil t)
        (let* ((m (monk-inventory-find 'testbox))
               (run (progn (oset m facts monk-test-fake-facts)
                           (oset m classes (monk-hard-classes m))
                           (monk-plan m #'monk-test-jump-policy))))
          (with-temp-buffer
            (monk-ui-mode)
            (setq monk-ui--run run)
            (monk-ui-refresh)
            ;; machine row in *monk*
            (goto-char (point-min))
            (monk-ui-next-machine)
            (save-window-excursion
              (monk-ui-find-definition)
              (should (equal (buffer-file-name) inventory-file)))
            ;; result line in the detail buffer
            (monk-ui-detail-buffer "testbox")
            (with-current-buffer (format monk-ui-detail-buffer-format "testbox")
              (goto-char (point-min))
              (should (search-forward "~/jump" nil t))
              (save-window-excursion
                (monk-ui-find-definition)
                (should (equal (buffer-file-name) policy-file))
                (should (looking-at ".*~/jump")))
              ;; machine heading in the same buffer
              (goto-char (point-min))
              (should (search-forward "testbox: " nil t))
              (save-window-excursion
                (monk-ui-find-definition)
                (should (equal (buffer-file-name) inventory-file))))
            (kill-buffer (format monk-ui-detail-buffer-format "testbox")))
          ;; query buffer
          (save-window-excursion (monk-ui-query "'linux' in classes" (list m)))
          (with-current-buffer monk-ui-query-buffer-name
            (goto-char (point-min))
            (should (search-forward "✓ testbox" nil t))
            (save-window-excursion
              (monk-ui-find-definition)
              (should (equal (buffer-file-name) inventory-file))))
          (kill-buffer monk-ui-query-buffer-name)))
      (dolist (f (list policy-file inventory-file))
        (when (get-file-buffer f) (kill-buffer (get-file-buffer f))))
      (fmakunbound 'monk-test-jump-policy))))

;;;; UI: folds, inspector, query

(ert-deftest monk-test-ui-fold ()
  "A fold starts closed, TAB opens it, and the indicator follows."
  (require 'monk-ui)
  (with-temp-buffer
    (monk-ui-detail-mode)
    (let ((inhibit-read-only t) heading)
      (insert "top\n")
      (setq heading (monk-ui-insert-fold 'x "Section" (lambda () (insert "body line\n"))))
      (insert "after\n")
      (goto-char heading)
      (should (get-text-property (1+ (line-end-position)) 'invisible))
      (should (equal (get-text-property heading 'display) monk-ui-fold-indicator-closed))
      (goto-char heading)
      (monk-ui-toggle-fold)
      (should-not (get-text-property (1+ (line-end-position)) 'invisible))
      (should (equal (get-text-property heading 'display) monk-ui-fold-indicator-open))
      (monk-ui-toggle-fold)
      (should (get-text-property (1+ (line-end-position)) 'invisible))
      ;; the text after the fold stays visible either way
      (goto-char (point-max))
      (should-not (get-text-property (line-beginning-position 0) 'invisible)))))

(ert-deftest monk-test-ui-detail-has-machine-fold ()
  "The per-machine detail buffer carries a folded machine section."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d"))))))
      (with-temp-buffer
        (monk-ui-mode)
        (setq monk-ui--run run)
        (save-window-excursion
          (monk-ui-show-machine "testbox"))
        (with-current-buffer (format monk-ui-detail-buffer-format "testbox")
          (should (derived-mode-p 'monk-ui-detail-mode))
          (should (eq (key-binding "q") 'monk-ui-quit))
          (goto-char (point-min))
          (should (search-forward "testbox: " nil t))
          (should (search-forward "\"Linux\"" nil t))
          (should (get-text-property (point) 'invisible)))
        (kill-buffer (format monk-ui-detail-buffer-format "testbox"))))))

(ert-deftest monk-test-ui-inspect-machine ()
  "The inspector shows the machine of the run, unfolded."
  (require 'monk-ui)
  (monk-test-with-tmpdir dir
    (let ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "d")))))
          (name (format monk-ui-detail-buffer-format "testbox facts")))
      (with-temp-buffer
        (monk-ui-mode)
        (setq monk-ui--run run)
        (save-window-excursion (monk-ui-inspect-machine "testbox"))
        (with-current-buffer name
          (goto-char (point-min))
          (should (search-forward "\"Linux\"" nil t))
          (should-not (get-text-property (point) 'invisible)))
        (kill-buffer name)))))

(ert-deftest monk-test-ui-query ()
  "The query buffer lists matches, explanations, and parse errors."
  (require 'monk-ui)
  (let ((machines (monk-test-cell-machines)))
    (save-window-excursion
      (monk-ui-query "'darwin' in classes && facts.arch == 'arm64'" machines))
    (with-current-buffer monk-ui-query-buffer-name
      (should (derived-mode-p 'monk-ui-query-mode))
      (should (eq (key-binding "q") 'monk-ui-quit))
      (goto-char (point-min))
      (should (search-forward "1 of 3 machines match" nil t))
      (should (search-forward "✓ foxy" nil t))
      (should (search-forward "– moi" nil t))
      (should (search-forward "facts.arch == 'arm64' is false" nil t))
      (should (search-forward "– kamen" nil t))
      (should (search-forward "class darwin is absent" nil t))
      ;; the CELL translation is shown
      (goto-char (point-min))
      (should (search-forward "(and (class darwin) (= (fact arch) \"arm64\"))" nil t)))
    (save-window-excursion (monk-ui-query "vars.disk > 100" machines))
    (with-current-buffer monk-ui-query-buffer-name
      (goto-char (point-min))
      (should (search-forward "1 of 3" nil t))
      (should (search-forward "? moi" nil t))
      (should (search-forward "cannot compare" nil t)))
    (save-window-excursion (monk-ui-query "frob == 1" machines))
    (with-current-buffer monk-ui-query-buffer-name
      (goto-char (point-min))
      (should (search-forward "Unknown name frob" nil t)))
    (kill-buffer monk-ui-query-buffer-name)))

;;;; Ansible C: tags, serial, max-fail-percentage, check-policy, agent, direct modules

(ert-deftest monk-test-tags-select ()
  "Ansible's evaluate_tags table."
  ;; no selection: everything runs
  (should (monk-tags-select-p nil nil nil))
  (should (monk-tags-select-p '(ssh) nil nil))
  ;; only
  (should (monk-tags-select-p '(ssh) '(ssh) nil))
  (should-not (monk-tags-select-p '(ssh) '(dns) nil))
  (should-not (monk-tags-select-p nil '(dns) nil))
  (should (monk-tags-select-p '(always) '(dns) nil))
  (should-not (monk-tags-select-p '(never) '(all) nil))
  (should (monk-tags-select-p '(never slow) '(slow) nil))
  (should (monk-tags-select-p '(ssh) '(all) nil))
  (should (monk-tags-select-p nil '(all) nil))
  (should (monk-tags-select-p '(ssh) '(tagged) nil))
  (should-not (monk-tags-select-p nil '(tagged) nil))
  (should (monk-tags-select-p nil '(untagged) nil))
  ;; skip
  (should-not (monk-tags-select-p '(ssh) nil '(ssh)))
  (should (monk-tags-select-p '(always) nil '(all)))
  (should-not (monk-tags-select-p '(always) nil '(all always)))
  (should-not (monk-tags-select-p '(ssh) nil '(tagged)))
  (should (monk-tags-select-p nil nil '(tagged)))
  ;; only then skip
  (should-not (monk-tags-select-p '(ssh slow) '(ssh) '(slow))))

(ert-deftest monk-test-tags-feed-only ()
  "Tag selection narrows the run; requisites still pull dependencies in."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (policy (lambda (_m)
                     (monk-directory (concat dir "base") :tags '(base))
                     (monk-file (concat dir "conf") :content "x" :require (list (concat dir "base")) :tags '(ssh))
                     (monk-directory (concat dir "other") :tags '(dns))
                     (monk-directory (concat dir "plain"))
                     (monk-directory (concat dir "must") :tags '(always))))
           (run (monk-orchestrate (list m) policy :tags '(ssh))))
      (should (eq 'repaired (monk-test-status run (concat dir "conf"))))
      (should (eq 'skipped (monk-test-status run (concat dir "base"))))
      (should (eq 'skipped (monk-test-status run (concat dir "other"))))
      (should (eq 'skipped (monk-test-status run (concat dir "plain"))))
      (should (eq 'repaired (monk-test-status run (concat dir "must"))))
      (should (equal '(ssh) (plist-get (monk-run-options run) :tags))))
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (run (monk-orchestrate (list m)
                                  (lambda (_m)
                                    (monk-directory (concat dir "s1") :tags '(slow))
                                    (monk-directory (concat dir "s2")))
                                  :skip-tags '(slow))))
      (should (eq 'skipped (monk-test-status run (concat dir "s1"))))
      (should (eq 'repaired (monk-test-status run (concat dir "s2")))))
    ;; a selection that matches nothing runs nothing, not everything
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (run (monk-orchestrate (list m)
                                  (lambda (_m) (monk-directory (concat dir "n1")))
                                  :tags '(nothing-has-this))))
      (should (eq 'skipped (monk-test-status run (concat dir "n1")))))))

(ert-deftest monk-test-serial-batches ()
  (should (= 1 (monk-serial-count "25%" 4)))
  (should (= 1 (monk-serial-count "10%" 4)))
  (should (= 3 (monk-serial-count 3 4)))
  (should-error (monk-serial-count "x" 4) :type 'monk-policy-error)
  (let ((ms '(a b c d e f g)))
    (should (equal '((a b c d e f g)) (monk-serial-batches ms nil)))
    (should (equal '((a b) (c d) (e f) (g)) (monk-serial-batches ms 2)))
    (should (equal '((a) (b c) (d e f g)) (monk-serial-batches ms '(1 2 0))))
    (should (equal '((a) (b c) (d e f g)) (monk-serial-batches ms '(1 "30%" "100%"))))
    (should (equal '((a) (b c) (d e) (f g)) (monk-serial-batches ms '(1 2))))))

(ert-deftest monk-test-serial-run-stops-over-threshold ()
  "Batches run in order; one that fails past the threshold stops the rest."
  (monk-test-with-tmpdir dir
    (let* ((machines (monk-test-machines "a" "b" "c" "d"))
           (monk-log-level nil)
           (order nil)
           (policy (lambda (m)
                     (when (equal (oref m name) "a")
                       (monk-line-in-file (concat dir "missing") "x"))
                     (monk-command (concat "touch-" (oref m name)) "sh"
                                   :args (list "-c" (format "echo %s >> %s" (oref m name) (concat dir "order")))
                                   :changed-when (lambda (_e) t))
                     (monk-directory (concat dir (oref m name)))))
           (run (monk-orchestrate machines policy :serial 1 :max-fail-percentage 50 :passes 1)))
      (ignore order)
      (should (equal '(("a") ("b") ("c") ("d")) (monk-run-batches run)))
      (should (= 1 (monk-run-stopped-at-batch run)))
      (should-not (monk-run-ok-p run))
      (should (eq monk-status-failed (monk-result-status (monk-run-result run (cons "a" (concat dir "missing#x"))))))
      (should (file-directory-p (concat dir "a")))
      (should-not (file-directory-p (concat dir "b")))
      (should (equal monk-skip-batch (monk-result-comment (monk-run-result run (cons "b" (concat dir "b"))))))
      (should (equal monk-skip-batch (monk-result-comment (monk-run-result run (cons "d" (concat dir "d"))))))
      (should (equal "a\n" (with-temp-buffer (insert-file-contents (concat dir "order")) (buffer-string)))))
    ;; under the threshold every batch runs, and a plan never stops
    (let* ((machines (monk-test-machines "a" "b" "c" "d"))
           (monk-log-level nil)
           (policy (lambda (m)
                     (when (equal (oref m name) "a")
                       (monk-line-in-file (concat dir "missing") "x"))
                     (monk-directory (concat dir "2-" (oref m name)))))
           (run (monk-orchestrate machines policy :serial 2 :max-fail-percentage 50 :passes 1)))
      (should (equal '(("a" "b") ("c" "d")) (monk-run-batches run)))
      (should-not (monk-run-stopped-at-batch run))
      (should (file-directory-p (concat dir "2-d"))))
    (let* ((machines (monk-test-machines "a" "b"))
           (monk-log-level nil)
           (run (monk-orchestrate machines
                                  (lambda (m)
                                    (when (equal (oref m name) "a")
                                      (monk-line-in-file (concat dir "missing") "x"))
                                    (monk-directory (concat dir "3-" (oref m name))))
                                  :serial 1 :max-fail-percentage 0 :dry-run t)))
      (should-not (monk-run-stopped-at-batch run))
      (should (eq monk-status-would-repair (monk-result-status (monk-run-result run (cons "b" (concat dir "3-b")))))))))

(ert-deftest monk-test-serial-cross-batch-require ()
  "A resource in batch two can require one from batch one."
  (monk-test-with-tmpdir dir
    (let* ((machines (monk-test-machines "a" "b"))
           (monk-log-level nil)
           (run (monk-orchestrate machines
                                  (lambda (m)
                                    (if (equal (oref m name) "a")
                                        (monk-directory (concat dir "first"))
                                      (monk-directory (concat dir "second")
                                                      :require (list (cons 'a (concat dir "first"))))))
                                  :serial 1)))
      (should (eq monk-status-repaired (monk-result-status (monk-run-result run (cons "a" (concat dir "first"))))))
      (should (eq monk-status-repaired (monk-result-status (monk-run-result run (cons "b" (concat dir "second"))))))
      (should (monk-run-ok-p run)))))

(ert-deftest monk-test-check-policy ()
  "Compile only: lists resources and tags, reports errors and bad refs, no connection."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (gathers 0)
           (report (cl-letf (((symbol-function 'monk-gather-facts) (lambda (_m) (cl-incf gathers))))
                     (monk-check-policy m (lambda (_m)
                                            (monk-directory (concat dir "a") :tags '(base))
                                            (monk-file (concat dir "b") :content "x" :tags '(ssh base)))
                                        :tags '(ssh)))))
      (should (= 0 gathers))
      (should (monk-check-policy-ok-p report))
      (should (= 2 (length (plist-get report :nodes))))
      (should (equal '(base ssh) (plist-get report :tags)))
      (should (equal (list (cons "testbox" (concat dir "b"))) (plist-get report :selected)))
      (let ((text (monk-check-policy-string report)))
        (should (string-match-p "== testbox: 2 resource" text))
        (should (string-match-p "\\[ssh base\\]" text))
        (should (string-match-p "^tags: base ssh" text))))
    (let ((report (monk-check-policy (monk-test-machine)
                                     (lambda (_m) (monk-directory (concat dir "a") :require '("nope"))))))
      (should-not (monk-check-policy-ok-p report))
      (should (string-match-p "nope" (car (plist-get report :unresolved)))))
    (let ((report (monk-check-policy (monk-test-machine)
                                     (lambda (_m) (monk-directory (concat dir "a") :when '(frob))))))
      (should-not (monk-check-policy-ok-p report))
      (should (equal "testbox" (caar (plist-get report :errors))))
      (should (string-match-p "error: testbox:" (monk-check-policy-string report))))))

(ert-deftest monk-test-agent-splay-and-policy-repo ()
  (require 'monk-agent)
  (let ((monk-agent-splay 0))
    (should (= 0 (monk-agent-splay-seconds))))
  (let ((monk-agent-splay 5))
    (dotimes (_ 20) (should (<= 0 (monk-agent-splay-seconds) 5))))
  (should-not (let ((monk-agent-policy-repo nil)) (monk-agent-update-policy-repo)))
  (monk-test-with-tmpdir dir
    (let ((monk-log-level nil))
      ;; a directory that is not a repo: the update fails softly
      (let ((monk-agent-policy-repo dir))
        (should-not (monk-agent-update-policy-repo)))
      ;; a real repo with an upstream: same, then changed
      (let* ((upstream (concat dir "up/"))
             (clone (concat dir "clone")))
        (make-directory upstream)
        (monk--git-in upstream "init" "-q" "-b" "main")
        (monk--git-in upstream "-c" "user.email=t@example.invalid" "-c" "user.name=t"
                      "commit" "-q" "--allow-empty" "-m" "one")
        (monk--git-in dir "clone" "-q" upstream clone)
        (let ((monk-agent-policy-repo clone))
          (should (eq 'same (monk-agent-update-policy-repo)))
          (monk--git-in upstream "-c" "user.email=t@example.invalid" "-c" "user.name=t"
                        "commit" "-q" "--allow-empty" "-m" "two")
          (should (eq 'changed (monk-agent-update-policy-repo)))
          (should (equal (monk--git-in upstream "rev-parse" "HEAD") monk-agent--policy-revision)))))))

(ert-deftest monk-test-agent-policy-repo-submodule ()
  "A policy kept as a submodule: the agent pulls the superproject, then
updates the submodule to the commit it pins; the revision it reports
is the submodule's, and `changed' follows the policy, not the repo."
  (require 'monk-agent)
  (monk-test-with-tmpdir dir
    (let* ((monk-log-level nil)
           (policy (concat dir "policy/"))
           (super (concat dir "super/"))
           (clone (concat dir "clone"))
           (git (lambda (where &rest args)
                  (apply #'monk-test-git where "-c" "protocol.file.allow=always" args))))
      (make-directory policy)
      (funcall git policy "init" "-q" "-b" "main")
      (funcall git policy "commit" "-q" "--allow-empty" "-m" "policy one")
      (make-directory super)
      (funcall git super "init" "-q" "-b" "main")
      (funcall git super "submodule" "add" "-q" policy "emacs/monastery")
      (funcall git super "commit" "-q" "-m" "super one")
      (funcall git dir "clone" "-q" "--recurse-submodules" super clone)
      ;; a newer git refuses file:// for a submodule fetch unless told
      (funcall git clone "config" "protocol.file.allow" "always")
      (funcall git (concat clone "/emacs/monastery") "config" "protocol.file.allow" "always")
      (let ((monk-agent-policy-repo clone)
            (monk-agent-policy-submodule "emacs/monastery")
            (monk-agent--machine nil))
        (should (equal (concat clone "/emacs/monastery") (monk-agent-policy-checkout)))
        (should (eq 'same (monk-agent-update-policy-repo)))
        (should (equal (monk-test-git policy "rev-parse" "HEAD") monk-agent--policy-revision))
        ;; the superproject moves, the policy does not: same
        (with-temp-file (concat super "other") (insert "x"))
        (funcall git super "add" "other")
        (funcall git super "commit" "-q" "-m" "super two")
        (should (eq 'same (monk-agent-update-policy-repo)))
        ;; the policy moves and the superproject pins it: changed, and the
        ;; checkout on disk is at that commit
        (funcall git policy "commit" "-q" "--allow-empty" "-m" "policy two")
        (funcall git (concat super "emacs/monastery") "pull" "-q" "--ff-only" "origin" "main")
        (funcall git super "add" "emacs/monastery")
        (funcall git super "commit" "-q" "-m" "super three")
        (should (eq 'changed (monk-agent-update-policy-repo)))
        (should (equal (monk-test-git policy "rev-parse" "HEAD") monk-agent--policy-revision))
        (should (equal (monk-test-git policy "rev-parse" "HEAD")
                       (monk-test-git (concat clone "/emacs/monastery") "rev-parse" "HEAD")))))))

(ert-deftest monk-test-agent-only-if-changed-skips ()
  "A timed converge runs only after the policy repo moved when asked."
  (require 'monk-agent)
  (let ((converges 0)
        (monk-agent-only-if-changed t)
        (monk-agent-policy-repo "/nonexistent-repo")
        (monk-agent-splay 0)
        (monk-log-level nil))
    (cl-letf (((symbol-function 'monk-converge) (lambda (&rest _) (cl-incf converges) (monk-run-create)))
              ((symbol-function 'monk-run-report) #'identity)
              ((symbol-function 'monk-agent-update-policy-repo) (lambda () 'same)))
      (monk-agent--full-converge #'ignore)      ; start: always
      (should (= 1 converges))
      (monk-agent--full-converge #'ignore t)    ; timed, unchanged: skipped
      (should (= 1 converges))
      (cl-letf (((symbol-function 'monk-agent-update-policy-repo) (lambda () 'changed))
                ((symbol-function 'monk-cli-print-line) #'ignore))
        (setq monk-agent--policy-revision "0123456789abcdef")
        (monk-agent--full-converge #'ignore t)
        (should (= 2 converges)))
      (let ((monk-agent-only-if-changed nil))
        (monk-agent--full-converge #'ignore t)
        (should (= 3 converges))))))

(ert-deftest monk-test-ansible-direct-normalize-and-diff ()
  (require 'monk-bridge)
  ;; rc != 0 without failed is failed; missing changed is false
  (let ((out (monk-ansible-normalize '((msg . "x")) 1)))
    (should (eq t (alist-get 'failed out)))
    (should (eq :false (alist-get 'changed out))))
  (should (eq :false (alist-get 'failed (monk-ansible-normalize '((changed . t)) 0))))
  ;; secrets are masked and internal keys dropped
  (let ((out (monk-ansible-normalize '((msg . "token is hunter2") (_ansible_new_secrets . ("hunter2"))
                                       (_ansible_no_log . t) (changed . :false))
                                     0)))
    (should (equal "token is ********" (alist-get 'msg out)))
    (should-not (assq '_ansible_new_secrets out))
    (should-not (assq '_ansible_no_log out)))
  ;; diff shapes
  (let ((content (monk-ansible-result-diff
                  '((diff (before . "a\n") (after . "b\n") (before_header . "/x (content)"))) "/x")))
    (should (= 1 (length content)))
    (should (eq 'content (monk-diff-entry-kind (car content))))
    (should (string-match-p "^-a$" (monk-diff-render content))))
  (let ((attrs (monk-ansible-result-diff
                '((diff (before (path . "/x") (mode . "0644")) (after (path . "/x") (mode . "0600")))) "/x")))
    (should (eq 'attributes (monk-diff-entry-kind (car attrs))))
    ;; the unchanged path is dropped from after so only mode renders
    (should (equal '((mode . "0600")) (monk-diff-entry-after (car attrs))))
    (should (string-match-p "mode: 0644 → 0600" (monk-diff-render attrs))))
  (should (= 2 (length (monk-ansible-result-diff
                        '((diff ((before . "a") (after . "b")) ((before . "c") (after . "d")))) "/x"))))
  (should (eq 'rendered (monk-diff-entry-kind (car (monk-ansible-result-diff '((diff . "--- x\n+++ y\n")) "/x")))))
  (should-not (monk-ansible-result-diff '((changed . t)) "/x"))
  ;; the module args JSON
  (should (equal "{\"ANSIBLE_MODULE_ARGS\":{\"path\":\"/x\",\"create\":true,\"_ansible_check_mode\":true,\"_ansible_diff\":true}}"
                 (monk-ansible-module-args '((path . "/x") (create . t)) t)))
  (should (equal "{\"ANSIBLE_MODULE_ARGS\":{\"path\":\"/x\"}}"
                 (monk-ansible-module-args '((path . "/x")) nil))))

(ert-deftest monk-test-ansible-direct-run ()
  "Direct module runs through a faked exec: check, diff, repair, failure, garbage."
  (require 'monk-bridge)
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (monk-ansible-library "/fake/lib")
         (monk-ansible--payload (cons "/fake/zip" "abc"))
         (sent nil) (env nil)
         (r (car (monk-compile m (lambda (_m)
                                   (monk-ansible "x" "lineinfile" '((path . "/x") (line . "b=2"))))))))
    (should (equal '((path . "/x") (line . "b=2")) (oref r args)))
    (cl-letf (((symbol-function 'monk-ansible-payload-on) (lambda (_m) "/home/u/.cache/monk/z.zip"))
              ((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (setq sent (plist-get (cdr (member "ansible.modules.lineinfile" args)) :input)
                       env (getenv "PYTHONPATH"))
                 (should (equal "python3" program))
                 (monk-exec-create
                  :exit-code 0
                  :output "\n{\"changed\": true, \"msg\": \"line added\", \"diff\": {\"before\": \"\", \"after\": \"b=2\\n\", \"before_header\": \"/x (content)\", \"after_header\": \"/x (content)\"}}\n"))))
      (let ((changes (monk-check r m)))
        (should (equal "line added" (plist-get changes :ansible)))
        (should (string-match-p "_ansible_check_mode\":true" sent))
        (should (equal "/home/u/.cache/monk/z.zip" env))
        (should (string-match-p "^\\+b=2$" (monk-diff-render (monk-diff r m changes)))))
      (should (equal "lineinfile line added" (monk-repair r m nil)))
      (should-not (string-match-p "_ansible_check_mode" sent)))
    (cl-letf (((symbol-function 'monk-ansible-payload-on) (lambda (_m) "/z.zip"))
              ((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 0 :output "\n{\"changed\": false}\n"))))
      (should-not (monk-check r m)))
    (cl-letf (((symbol-function 'monk-ansible-payload-on) (lambda (_m) "/z.zip"))
              ((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 0 :output "\n{\"changed\": false, \"skipped\": true, \"msg\": \"would run\"}\n"))))
      (should (eq 'no-check-mode (plist-get (monk-check r m) :ansible))))
    (cl-letf (((symbol-function 'monk-ansible-payload-on) (lambda (_m) "/z.zip"))
              ((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 1 :output "\n{\"failed\": true, \"msg\": \"missing required arguments: path\"}\n"))))
      (should-error (monk-check r m) :type 'monk-resource-error)
      (should-error (monk-repair r m nil) :type 'monk-resource-error))
    (cl-letf (((symbol-function 'monk-ansible-payload-on) (lambda (_m) "/z.zip"))
              ((symbol-function 'monk-exec)
               (lambda (&rest _) (monk-exec-create :exit-code 1 :output "Traceback: boom"))))
      (should-error (monk-check r m) :type 'monk-exec-error))))

(ert-deftest monk-test-ansible-payload-build ()
  "The payload zip is built from the library once, named by content."
  (require 'monk-bridge)
  (skip-unless (executable-find "zip"))
  (monk-test-with-tmpdir dir
    (let ((lib (concat dir "lib/")))
      (dolist (member monk-ansible-payload-members)
        (let ((full (concat lib member)))
          (if (string-suffix-p ".py" member)
              (progn (make-directory (file-name-directory full) t)
                     (with-temp-file full (insert "# stub\n")))
            (make-directory full t)
            (with-temp-file (concat full "/x.py") (insert "x = 1\n"))
            (make-directory (concat full "/__pycache__") t)
            (with-temp-file (concat full "/__pycache__/x.pyc") (insert "junk")))))
      (let ((monk-ansible-library lib)
            (monk-ansible--payload nil)
            (process-environment (cons (concat monk-home-environment-variable "=" dir "home") process-environment)))
        (pcase-let ((`(,path . ,sha) (monk-ansible-payload)))
          (should (file-exists-p path))
          (should (string-prefix-p (concat dir "home/ansible-modlib-") path))
          (should (= 64 (length sha)))
          (let ((mtime (file-attribute-modification-time (file-attributes path))))
            (should (equal (cons path sha) (monk-ansible-payload)))
            (should (equal mtime (file-attribute-modification-time (file-attributes path)))))
          (with-temp-buffer
            (call-process "unzip" nil t nil "-l" path)
            (should (search-backward "ansible/modules/x.py" nil t))
            (goto-char (point-min))
            (should-not (search-forward "__pycache__" nil t))))
        ;; a machine gets the zip under its cache once
        (let* ((m (monk-test-machine))
               (monk--current-run (monk-run-create)))
          (let ((monk-ansible-payload-cache (concat dir "target/.cache/monk")))
            (let ((remote (monk-ansible-payload-on m)))
              (should (file-exists-p remote))
              (should (string-prefix-p (concat dir "target/.cache/monk/ansible-modlib-") remote))
              (should (equal remote (monk-ansible-payload-on m))))))))
    (let ((monk-ansible-library nil))
      (should-error (monk-ansible-payload) :type 'monk-policy-error))))

;;;; Translate: import and export through a fake model

(require 'monk-translate)

(defun monk-test-fake-ask (answers)
  "Return an ask function that replies with ANSWERS in turn; records prompts in a list."
  (let ((queue (copy-sequence answers)) (log nil))
    (cons (lambda (prompt callback &rest keys)
            (push (list prompt (plist-get keys :system)) log)
            (let ((next (pop queue)))
              (if (eq next :fail)
                  (funcall callback nil "no model")
                (funcall callback next nil))))
          (lambda () (reverse log)))))

(ert-deftest monk-test-translate-catalog ()
  "The catalog comes from the specs: every declared constructor, its parameters, the common keys."
  (let ((text (monk-translate-catalog)))
    (should (string-match-p "^(monk-directory PATH &key \\.\\.\\.)" text))
    (should (string-match-p "^  :mode <mode>" text))
    (should (string-match-p "^(monk-line-in-file PATH LINE &key" text))
    (should (string-match-p ":state <symbol> default present one of present absent" text))
    (should (string-match-p "COMMON KEYS" text))
    (should (string-match-p ":when GUARD" text))
    (should (string-match-p "monk-ansible NAME MODULE ARGS-ALIST" text))))

(ert-deftest monk-test-translate-strip-and-read ()
  (should (equal "(defun x ())" (monk-translate-strip-fence "```elisp\n(defun x ())\n```")))
  (should (equal "(defun x ())" (monk-translate-strip-fence "(defun x ())")))
  (should (equal '(defun monk-translate--imported-policy (m) (monk-directory "~/a"))
                 (monk-translate-read-policy ";; -*- lexical-binding: t; -*-\n(defun monk-translate--imported-policy (m) (monk-directory \"~/a\"))\n")))
  (should-error (monk-translate-read-policy "(defun other (m))") :type 'monk-policy-error)
  (should-error (monk-translate-read-policy "(defun (") :type 'monk-policy-error))

(ert-deftest monk-test-translate-check-import ()
  (let ((m (monk-test-machine)) (monk-log-level nil))
    (pcase-let ((`(,report . ,errors)
                 (monk-translate-check-import
                  "(defun monk-translate--imported-policy (m) (monk-directory \"~/a\" :tags '(x)) (monk-file \"~/a/f\" :content \"hi\" :require '(\"~/a\")))" m)))
      (should-not errors)
      (should (= 2 (length (plist-get report :nodes))))
      (should (equal '(x) (plist-get report :tags))))
    (pcase-let ((`(,_ . ,errors)
                 (monk-translate-check-import
                  "(defun monk-translate--imported-policy (m) (monk-directory \"~/a\" :mdoe 1))" m)))
      (should (string-match-p "Unsupported parameter" errors)))
    (pcase-let ((`(,_ . ,errors)
                 (monk-translate-check-import
                  "(defun monk-translate--imported-policy (m) (monk-directory \"~/a\" :require '(\"nope\")))" m)))
      (should (string-match-p "nope" errors)))))

(ert-deftest monk-test-translate-import-repairs-then-stops ()
  "A bad answer goes back with the errors, up to the round limit; then the buffer says so."
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (bad "(defun monk-translate--imported-policy (m) (monk-directory \"~/a\" :mdoe 1))")
         (good ";; -*- lexical-binding: t; -*-\n(defun monk-translate--imported-policy (m)\n  (monk-directory \"~/a\" :mode #o700))\n")
         (fake (monk-test-fake-ask (list bad bad good)))
         (monk-translate-ask-function (car fake))
         (monk-translate-repair-rounds 3))
    (cl-letf (((symbol-function 'monk-ui-check-policy) (lambda (&rest _) nil))
              ((symbol-function 'pop-to-buffer) #'set-buffer))
      (with-current-buffer (monk-translate-import 'ansible "- name: a\n  file: path=~/a state=directory mode=0700\n" m)
        (should (equal good (buffer-string)))
        (should (= 2 monk-translate--round))
        (let ((log (funcall (cdr fake))))
          (should (= 3 (length log)))
          ;; the first prompt carries the catalog and the source
          (should (string-match-p "MONK RESOURCE CATALOG" (car (nth 0 log))))
          (should (string-match-p "state=directory" (car (nth 0 log))))
          (should (string-match-p "imported-policy" (cadr (nth 0 log))))
          ;; repairs carry the error and the previous answer
          (should (string-match-p "Unsupported parameter" (car (nth 1 log))))
          (should (string-match-p ":mdoe 1" (car (nth 1 log))))))
      ;; out of rounds: the buffer keeps the last answer and a note
      (let* ((fake (monk-test-fake-ask (list bad bad bad bad bad)))
             (monk-translate-ask-function (car fake))
             (monk-translate-repair-rounds 2))
        (with-current-buffer (monk-translate-import 'salt "x:\n  file.directory\n" m)
          (should (= 2 monk-translate--round))
          (should (string-match-p "does not compile after 2 repair round" (buffer-string)))
          (should (= 3 (length (funcall (cdr fake)))))))
      ;; the model fails: the buffer says so, nothing signals
      (let* ((fake (monk-test-fake-ask (list :fail)))
             (monk-translate-ask-function (car fake)))
        (with-current-buffer (monk-translate-import 'salt "x:\n  file.directory\n" m)
          (should (string-match-p "did not answer: no model" (buffer-string)))))
      (let ((monk-translate-ask-function nil))
        (cl-letf (((symbol-function 'require) (lambda (f &rest _) (not (eq f 'efrit-ask)))))
          (should-error (monk-translate-import 'salt "x" m) :type 'user-error))))))

(ert-deftest monk-test-translate-resource-data ()
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (data (monk-translate-policy-data
                m (lambda (_m)
                    (monk-directory "~/a" :mode #o700 :tags '(base))
                    (monk-line-in-file "~/a/f" "x=1" :create t :require '("~/a")
                                       :when "facts.arch == 'x86_64'" :sudo t)
                    (monk-command "reload" "true" :watch '("~/a/f#x=1") :watch-action 'run)))))
    (should (= 3 (length data)))
    (should (equal "directory" (alist-get 'type (nth 0 data))))
    (should (equal "~/a" (alist-get 'name (nth 0 data))))
    (should (equal #o700 (alist-get 'mode (alist-get 'args (nth 0 data)))))
    (should (equal '(base) (alist-get 'tags (nth 0 data))))
    (should-not (assq 'when (nth 0 data)))
    (should (equal "facts.arch == 'x86_64'" (alist-get 'when (nth 1 data))))
    (should (equal '("~/a") (alist-get 'require (nth 1 data))))
    (should (eq t (alist-get 'sudo (nth 1 data))))
    (should (eq t (alist-get 'create (alist-get 'args (nth 1 data)))))
    (should (equal '("~/a/f#x=1") (alist-get 'watch (nth 2 data))))
    (should (eq 'run (alist-get 'watch-action (nth 2 data))))
    ;; the classes sugar shows up in the CEL too
    (let ((d (monk-translate-policy-data m (lambda (_m) (monk-directory "~/b" :classes '(linux))))))
      (should (equal "'linux' in classes" (alist-get 'when (car d)))))
    (should-error (monk-translate-policy-data m (lambda (_m) (monk-directory "~/a" :require '("nope"))))
                  :type 'monk-policy-error)))

(ert-deftest monk-test-translate-export-and-round-trip ()
  "Export sends data and lands YAML; a fake import of that YAML compiles to the same names."
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (policy (lambda (_m)
                   (monk-directory "~/a" :mode #o700 :tags '(base))
                   (monk-file "~/a/f" :content "hi\n" :require '("~/a"))))
         (yaml "---\n- hosts: all\n  tasks:\n    - name: \"~/a\"\n      file: {path: \"~/a\", state: directory, mode: \"0700\"}\n      tags: [base]\n    - name: \"~/a/f\"\n      copy: {dest: \"~/a/f\", content: \"hi\\n\"}\n")
         (fake (monk-test-fake-ask (list (concat "```yaml\n" yaml "```"))))
         (monk-translate-ask-function (car fake))
         (checked nil))
    (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer)
              ((symbol-function 'monk-translate-check-export) (lambda (d f) (setq checked (list d (file-exists-p f))) 'unchecked)))
      (with-current-buffer (monk-translate-export 'ansible m policy)
        (should (equal yaml (buffer-string)))
        (should (equal '(ansible t) checked))
        (should (eq monk-translate--dialect 'ansible))
        (let ((prompt (car (car (funcall (cdr fake))))))
          (should (string-match-p "(type . \"directory\")" prompt))
          (should (string-match-p "(tags base)" prompt))
          (should (string-match-p "testbox" prompt)))))
    ;; round trip: the fake "model" hands back a policy with the same names
    (let* ((back ";; -*- lexical-binding: t; -*-\n(defun monk-translate--imported-policy (m)\n  (monk-directory \"~/a\" :mode #o700 :tags '(base))\n  (monk-file \"~/a/f\" :content \"hi\\n\" :require '(\"~/a\")))\n")
           (fake (monk-test-fake-ask (list back)))
           (monk-translate-ask-function (car fake))
           (before (monk-translate-policy-data m policy)))
      (cl-letf (((symbol-function 'monk-ui-check-policy) (lambda (&rest _) nil))
                ((symbol-function 'pop-to-buffer) #'set-buffer))
        (with-current-buffer (monk-translate-import 'ansible yaml m)
          (should (= 0 monk-translate--round))
          (should (equal before (monk-translate-policy-data m 'monk-translate--imported-policy))))))))

(ert-deftest monk-test-translate-check-export-tools ()
  "Without the tools the check is `unchecked'; with a fake tool, its verdict is read."
  (monk-test-with-tmpdir dir
    (let ((file (concat dir "x.yml")))
      (with-temp-file file (insert "- hosts: all\n"))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
        (should (eq 'unchecked (monk-translate-check-export 'ansible file)))
        (should (eq 'unchecked (monk-translate-check-export 'salt file))))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t))
                ((symbol-function 'call-process) (lambda (&rest _) (insert "ERROR! bad yaml") 4)))
        (should (equal "ERROR! bad yaml" (monk-translate-check-export 'ansible file))))
      (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t))
                ((symbol-function 'call-process) (lambda (&rest _) 0)))
        (should-not (monk-translate-check-export 'salt file))))))

;;;; Version and stale libraries

(ert-deftest monk-test-version-and-stale ()
  (should (string-match-p "\\`[0-9]+\\.[0-9]+\\.[0-9]+\\'" monk-version))
  (should (string-match-p "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]\\.[0-9]+\\'" monk-build))
  (should (string-match-p (format "Monk %s build %s from " monk-version monk-build) (monk-version-string)))
  (dolist (feature '(monk monk-file monk-ui monk-cell))
    (should (alist-get feature monk--load-times)))
  ;; nothing is stale right after loading
  (should-not (monk-stale-libraries))
  (should-not (string-match-p "STALE" (monk-version-string)))
  ;; a source newer than its load time is reported
  (let ((monk--load-times (copy-alist monk--load-times)))
    (setf (alist-get 'monk-file monk--load-times) (time-subtract (current-time) (* 400 86400)))
    (let ((stale (monk-stale-libraries)))
      (should (= 1 (length stale)))
      (should (eq 'monk-file (caar stale)))
      (should (> (cdar stale) 0)))
    (should (string-match-p "STALE: monk-file \\+[0-9]+s" (monk-version-string)))))

;;;; Resource index and Embark

(require 'monk-embark)

(ert-deftest monk-test-resource-index ()
  "Compiling fills the index; names resolve to origins, machines, and dependents."
  (monk-test-with-tmpdir dir
    (let* ((monk-resource-index (make-hash-table :test #'equal))
           (m (monk-test-machine))
           (monk-log-level nil)
           (policy-file (concat dir "p.el")))
      (with-temp-file policy-file
        (insert ";; -*- lexical-binding: t; -*-\n"
                "(defun monk-test--indexed-policy (_m)\n"
                "  (monk-directory \"~/ix\" :tags '(base))\n"
                "  (monk-file \"~/ix/f\" :content \"x\" :require '(\"~/ix\"))\n"
                "  (monk-command \"ix-reload\" \"true\" :watch '(\"~/ix/f\") :creates \"~/never\"))\n"))
      (load policy-file nil t)
      (unwind-protect
          (progn
            (should (= 0 (hash-table-count monk-resource-index)))
            (should-not (monk-resource-origin-by-name "~/ix"))
            ;; the batch policy fills it on demand
            (let ((monk-batch-policy 'monk-test--indexed-policy))
              (should (equal policy-file (monk-origin-file (monk-resource-origin-by-name "~/ix")))))
            (should (equal '("ix-reload" "~/ix" "~/ix/f") (monk-resource-names)))
            ;; the on-demand compile used the local host; index it for testbox too
            (should (= 1 (length (plist-get (gethash "~/ix" monk-resource-index) :machines))))
            (monk-check-policy m 'monk-test--indexed-policy)
            (should (member "testbox" (plist-get (gethash "~/ix" monk-resource-index) :machines)))
            (should (equal '(base) (plist-get (gethash "~/ix" monk-resource-index) :tags)))
            (should (equal '(("~/ix/f" . require)) (monk-resource-dependents-by-name "~/ix")))
            (should (equal '(("ix-reload" . watch)) (monk-resource-dependents-by-name "~/ix/f")))
            (should-not (monk-resource-dependents-by-name "ix-reload"))
            ;; a second machine adds to :machines, not a new entry
            (monk-check-policy (car (monk-test-machines "other")) 'monk-test--indexed-policy)
            (should (= 3 (length (plist-get (gethash "~/ix" monk-resource-index) :machines))))
            (should (member "other" (plist-get (gethash "~/ix" monk-resource-index) :machines))))
        (fmakunbound 'monk-test--indexed-policy)))))

(ert-deftest monk-test-embark-targets ()
  "The finders see a resource string in Lisp, a result line in a report, a machine row."
  (let ((monk-resource-index (make-hash-table :test #'equal))
        (monk-log-level nil))
    (puthash "ix-reload" (list :type "command") monk-resource-index)
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(monk-file \"~/ix/f\" :require '(\"ix-reload\" \"plain-word\"))")
      ;; a path-like string
      (goto-char 15)
      (pcase (monk-embark-resource-target)
        (`(monk-resource ,name . (,start . ,end))
         (should (equal "~/ix/f" name))
         (should (equal "~/ix/f" (buffer-substring start end))))
        (other (ert-fail (format "no target on the path: %S" other))))
      ;; an indexed name
      (goto-char (point-min))
      (goto-char (- (search-forward "ix-reload") 3))
      (should (equal "ix-reload" (cadr (monk-embark-resource-target))))
      ;; an unknown plain string is not a resource
      (goto-char (point-min))
      (goto-char (- (search-forward "plain-word") 3))
      (should-not (monk-embark-resource-target))
      ;; outside any string: nothing
      (goto-char 2)
      (should-not (monk-embark-resource-target))
      ;; a path in a comment, and a line-in-file name with a # part
      (goto-char (point-max))
      (insert "\n;; see ~/.zshrc and ~/etc/motd#welcome here\n")
      (goto-char (- (search-backward "~/.zshrc") -3))
      (should (equal "~/.zshrc" (cadr (monk-embark-resource-target))))
      (goto-char (- (search-forward "#welcome") 2))
      (should (equal "~/etc/motd#welcome" (cadr (monk-embark-resource-target))))
      ;; a plain word in a comment is not one
      (goto-char (- (search-forward "here") 2))
      (should-not (monk-embark-resource-target))
      ;; the active region wins when it names a resource
      (goto-char (point-min))
      (search-forward "plain-word")
      (set-mark (match-beginning 0))
      (activate-mark)
      (let ((transient-mark-mode t))
        (should-not (monk-embark-resource-target))
        (puthash "plain-word" (list :type "x") monk-resource-index)
        (should (equal "plain-word" (cadr (monk-embark-resource-target)))))
      (deactivate-mark))
    ;; a result line in a report buffer
    (monk-test-with-tmpdir dir
      (let ((run (monk-test-converge (lambda (_m) (monk-directory (concat dir "t"))))))
        (with-current-buffer (monk-ui-detail-buffer* run "testbox")
          (goto-char (point-min))
          (search-forward (concat dir "t"))
          (pcase (monk-embark-resource-target)
            (`(monk-resource ,name . ,_)
             (should (equal (concat dir "t") name))
             (should (monk-result-p (get-text-property 0 'monk-result name))))
            (other (ert-fail (format "no result target: %S" other)))))
        (with-current-buffer (monk-ui-show run)
          (goto-char (point-min))
          (monk-ui-next-machine)
          (pcase (monk-embark-machine-target)
            (`(monk-machine ,name . ,_) (should (equal "testbox" name)))
            (other (ert-fail (format "no machine target: %S" other)))))))))

(defun monk-ui-detail-buffer* (run name)
  "Return the detail buffer of machine NAME for RUN, built from a report buffer."
  (with-current-buffer (monk-ui-show run)
    (monk-ui-detail-buffer name)))

(ert-deftest monk-test-embark-actions ()
  "Find, plan-only, dependents, and setup with a fake Embark."
  (monk-test-with-tmpdir dir
    (let* ((monk-resource-index (make-hash-table :test #'equal))
           (monk-log-level nil)
           (policy-file (concat dir "p.el"))
           (monk-batch-policy 'monk-test--embark-policy))
      (with-temp-file policy-file
        (insert ";; -*- lexical-binding: t; -*-\n"
                (format "(defun monk-test--embark-policy (_m)\n  (monk-directory %S)\n  (monk-directory %S :require '(%S))\n  (monk-directory %S))\n"
                        (concat dir "a") (concat dir "b") (concat dir "a") (concat dir "c"))))
      (load policy-file nil t)
      (unwind-protect
          (progn
            ;; find: opens the policy file at the literal
            (save-window-excursion
              (monk-embark-find-resource (concat dir "b"))
              (should (equal policy-file buffer-file-name))
              (should (looking-at-p (format ".*%S" (concat dir "b"))))
              (kill-buffer))
            ;; plan only b and its dependents: a is not selected (b requires a, not the reverse)
            (let ((reported nil) (tb (monk-test-machine)))
              (cl-letf (((symbol-function 'monk-run-report) (lambda (run &rest _) (setq reported run) run))
                        ((symbol-function 'monk-embark--machines-for) (lambda (_name) (list tb))))
                (monk-embark-plan-resource (concat dir "b"))
                (should (monk-run-dry-run reported))
                (should (eq monk-status-would-repair (monk-result-status (monk-run-result reported (cons "testbox" (concat dir "b"))))))
                (should (eq monk-status-skipped (monk-result-status (monk-run-result reported (cons "testbox" (concat dir "c"))))))
                (should-not (file-directory-p (concat dir "b")))
                (monk-embark-apply-resource (concat dir "b"))
                (should-not (monk-run-dry-run reported))
                (should (file-directory-p (concat dir "b")))
                (should-not (file-directory-p (concat dir "c")))))
            ;; dependents buffer
            (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
              (monk-embark-resource-dependents (concat dir "a"))
              (with-current-buffer "*monk-dependents*"
                (should (string-match-p (regexp-quote (concat dir "b")) (buffer-string)))
                (should (string-match-p "require" (buffer-string)))
                (kill-buffer)))
            ;; setup registers with Embark when it is there
            (progn
              (defvar embark-target-finders nil) (defvar embark-keymap-alist nil)
              (defvar embark-general-map (make-sparse-keymap))
              (setq embark-target-finders nil embark-keymap-alist nil)
              (provide 'embark)
              (unwind-protect
                  (progn
                    (setq embark-target-finders '(some-other-finder))
                    (should (monk-embark-setup))
                    (should (eq 'monk-embark-resource-target (car embark-target-finders)))
                    (should (equal '(monk-embark-resource-target monk-embark-machine-target some-other-finder)
                                   embark-target-finders))
                    (should (eq 'monk-embark-resource-map (alist-get 'monk-resource embark-keymap-alist)))
                    (should (eq #'monk-embark-find-resource (lookup-key monk-embark-resource-map (kbd "."))))
                    (monk-embark-setup)
                    (should (= 3 (length embark-target-finders))))
                (setq features (delq 'embark features)))))
        (fmakunbound 'monk-test--embark-policy)))))

(ert-deftest monk-test-format-duration ()
  "Fixed width, zero padded, so a redrawn line does not shift."
  (should (equal "00h 00m 00s" (monk-format-duration 0)))
  (should (equal "00h 00m 07s" (monk-format-duration 7.4)))
  (should (equal "00h 31m 12s" (monk-format-duration (+ (* 31 60) 12))))
  (should (equal "26h 00m 01s" (monk-format-duration (+ 86400 7200 1))))
  (should (equal "0d 00h 00m 00s" (monk-format-duration 0 t)))
  (should (equal "1d 02h 00m 01s" (monk-format-duration (+ 86400 7200 1) t)))
  (should (equal "00h 00m 00s" (monk-format-duration -5)))
  (should (= (length (monk-format-duration 59)) (length (monk-format-duration 3599)))))

;;;; brew versions, app-link, detach

(require 'monk-detach)

(defun monk-test-brew-table (table)
  "Return a `monk-exec' replacement answering brew from TABLE: ((ARGS-PREFIX . (CODE . OUTPUT)) ...)."
  (lambda (_m program &rest args)
    (let* ((args (seq-take-while (lambda (a) (not (keywordp a))) args))
           (hit (and (equal program "brew")
                     (seq-find (lambda (cell) (equal (seq-take args (length (car cell))) (car cell))) table))))
      (if hit
          (monk-exec-create :command (cons program args) :exit-code (cadr hit) :output (cddr hit))
        (monk-exec-create :command (cons program args) :exit-code 127 :output (format "fake: no %s %S" program args))))))

(ert-deftest monk-test-brew-versioned-formulae ()
  (let ((m (monk-test-machine)) (monk-log-level nil) (monk--current-run (monk-run-create)))
    (cl-letf (((symbol-function 'monk-exec)
               (monk-test-brew-table
                '((("search" "--formula" "d12frosted/emacs-plus/emacs-plus@")
                   . (0 . "==> Formulae\nd12frosted/emacs-plus/emacs-plus@29\nd12frosted/emacs-plus/emacs-plus@30\nd12frosted/emacs-plus/emacs-plus@33\nd12frosted/emacs-plus/emacs-plus@32\n"))
                  (("search" "--formula" "python@") . (0 . "python@3.12\npython@3.9\npython@3.13\n"))
                  (("search" "--formula" "nope@") . (1 . "Error: No formulae found."))
                  (("--prefix" "emacs-plus@33") . (0 . "/opt/homebrew/opt/emacs-plus@33\n"))
                  (("--prefix" "ghost") . (1 . "Error: No available formula"))
                  (("outdated" "--quiet" "emacs-plus@33") . (0 . "emacs-plus@33\n"))
                  (("outdated" "--quiet" "jq") . (0 . ""))))))
      (should (equal '(33 32 30 29) (monk-brew-versioned-formulae m "emacs-plus" "d12frosted/emacs-plus")))
      (should (equal "emacs-plus@33" (monk-brew-latest-formula m "emacs-plus" "d12frosted/emacs-plus")))
      (should (equal "emacs-plus@33" (monk-brew-latest-formula m "emacs-plus" "d12frosted/emacs-plus" 32)))
      (should-not (monk-brew-latest-formula m "emacs-plus" "d12frosted/emacs-plus" 34))
      (should (equal '("3.13" "3.12" "3.9") (monk-brew-versioned-formulae m "python")))
      (should-not (monk-brew-versioned-formulae m "nope"))
      (should (equal "/opt/homebrew/opt/emacs-plus@33/" (monk-brew-opt-prefix m "emacs-plus@33")))
      (should-not (monk-brew-opt-prefix m "ghost"))
      (should (monk-brew-outdated-p m "emacs-plus@33"))
      (should-not (monk-brew-outdated-p m "jq")))))

(ert-deftest monk-test-brew-failure-summary ()
  (should (equal "exit 1: Error: Fetching d12frosted/emacs-plus failed! | fatal: unable to access 'https://x/': Could not resolve host"
                 (monk--brew-failure-summary
                  (monk-exec-create :exit-code 1 :output "Updating Homebrew...\nError: Fetching d12frosted/emacs-plus failed!\nfatal: unable to access 'https://x/': Could not resolve host\n"))))
  (should (equal "exit 2: last line only" (monk--brew-failure-summary (monk-exec-create :exit-code 2 :output "noise\nlast line only\n")))))

(ert-deftest monk-test-app-link ()
  "The link follows brew's opt path; a copy in the way is replaced; a missing bundle errors."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (opt (concat dir "opt/emacs-plus@32/"))
           (apps (concat dir "Applications/")))
      (make-directory (concat opt "Emacs.app/Contents") t)
      (make-directory apps t)
      (cl-letf (((symbol-function 'monk-exec)
                 (monk-test-brew-table `((("--prefix" "emacs-plus@32") . (0 . ,opt))
                                        (("--prefix" "ghost") . (1 . "Error: no formula"))))))
        (let ((r (car (monk-compile m (lambda (_m)
                                        (monk-app-link (concat apps "Emacs.app") "emacs-plus@32:Emacs.app" :classes nil))))))
          (should (equal (list :create (concat opt "Emacs.app")) (monk-check r m)))
          (should (string-match-p "Emacs.app -> " (monk-repair r m (monk-check r m))))
          (should (equal (concat opt "Emacs.app") (file-symlink-p (concat apps "Emacs.app"))))
          (should-not (monk-check r m))
          ;; a stale link to an old keg
          (delete-file (concat apps "Emacs.app"))
          (make-symbolic-link (concat dir "old/Emacs.app") (concat apps "Emacs.app"))
          (should (plist-get (monk-check r m) :retarget))
          (monk-repair r m (monk-check r m))
          (should-not (monk-check r m))
          ;; a real copy in the way is replaced
          (delete-file (concat apps "Emacs.app"))
          (make-directory (concat apps "Emacs.app/Contents") t)
          (should (equal '(directory) (seq-take (plist-get (monk-check r m) :replace) 1)))
          (monk-repair r m (monk-check r m))
          (should (file-symlink-p (concat apps "Emacs.app"))))
        ;; the bundle is not there: the check says so instead of linking into nothing
        (let ((r (car (monk-compile m (lambda (_m)
                                        (monk-app-link (concat apps "Nope.app") "emacs-plus@32:Nope.app" :classes nil))))))
          (should-error (monk-check r m) :type 'monk-resource-error))
        (let ((r (car (monk-compile m (lambda (_m)
                                        (monk-app-link (concat apps "G.app") "ghost:G.app" :classes nil))))))
          (should-error (monk-check r m) :type 'monk-resource-error))))))

(ert-deftest monk-test-detach-script ()
  "The script waits for the pid, runs the batch Emacs with the load path, logs, notifies."
  (monk-test-with-tmpdir dir
    (let ((process-environment (cons (concat monk-home-environment-variable "=" dir "home") process-environment))
          (monk-detach-emacs "/usr/bin/true")
          (monk-detach-wait-seconds 4))
      (let ((script (monk-detach-write "job" (concat dir "policy.el") 'my-fn 4242)))
        (should (file-executable-p script))
        (should (string-prefix-p (concat dir "home/") script))
        (let ((text (with-temp-buffer (insert-file-contents script) (buffer-string))))
          (should (string-match-p "WAIT_PID=4242" text))
          (should (string-match-p "kill -0" text))
          (should (string-match-p "/usr/bin/true --batch --no-init-file -L " text))
          (should (string-match-p "-f my-fn" text))
          (should (string-match-p (regexp-quote (concat "-l " (shell-quote-argument (concat dir "policy.el")))) text))
          (should (string-match-p "detach-job.log" text))
          (should (string-match-p "osascript\\|notify-send" text))
          (should-not (string-match-p "^export " text))))
      ;; the environment a policy registered rides along, set names only
      (let* ((process-environment (append '("MONK_TEST_SITE=/some where" "MONK_TEST_UNSET") process-environment))
             (monk-detach-environment-variables '("MONK_TEST_SITE" "MONK_TEST_UNSET" "MONK_TEST_ABSENT"))
             (script (monk-detach-write "job3" (concat dir "policy.el") 'my-fn))
             (text (with-temp-buffer (insert-file-contents script) (buffer-string))))
        (should (string-match-p "^export MONK_TEST_SITE=/some\\\\ where$" text))
        (should-not (string-match-p "MONK_TEST_UNSET\\|MONK_TEST_ABSENT" text))
        ;; before the Emacs line, after set -u
        (should (< (string-search "set -u" text) (string-search "export MONK_TEST_SITE" text)
                   (string-search "--batch" text))))
      ;; the wait loop releases when the pid dies: a sleep as the "Emacs"
      (skip-unless (executable-find "sh"))
      (let* ((sleeper (start-process "sleeper" nil "sleep" "30"))
             (pid (process-id sleeper))
             (script (monk-detach-write "job2" (concat dir "policy.el") 'ignore pid))
             (t0 (float-time))
             (runner (start-process "runner" nil script)))
        (unwind-protect
            (progn
              (sleep-for 0.5)
              (should (process-live-p runner))
              (delete-process sleeper)
              (let ((deadline (+ (float-time) 8)))
                (while (and (process-live-p runner) (< (float-time) deadline))
                  (accept-process-output nil 0.1)))
              (should-not (process-live-p runner))
              (should (< (- (float-time) t0) 8))
              (let ((log (with-temp-buffer (insert-file-contents (monk-detach-log-path "job2")) (buffer-string))))
                (should (string-match-p "start (waiting for pid" log))
                (should (string-match-p "end rc=0" log))))
          (ignore-errors (delete-process sleeper))
          (ignore-errors (delete-process runner)))))))

(ert-deftest monk-test-detach-running-emacsen ()
  "Other Emacs processes are found by command; this one is not listed."
  (let ((me (emacs-pid)))
    (cl-letf (((symbol-function 'list-system-processes) (lambda () (list me 100 200 300)))
              ((symbol-function 'process-attributes)
               (lambda (pid)
                 (pcase pid
                   (100 '((comm . "Emacs") (args . "/Applications/Emacs.app/Contents/MacOS/Emacs --batch -f monk-agent-main")))
                   (200 '((comm . "bash") (args . "bash -c emacsclient -n foo")))
                   (300 '((comm . "emacs-31.1") (args . "emacs-31.1 -nw")))
                   (_ '((comm . "Emacs") (args . "me")))))))
      (let ((found (monk-detach-running-emacsen)))
        (should (equal '(100 300) (mapcar #'car found)))
        (let ((text (monk-detach-describe-emacsen found)))
          (should (string-match-p "pid 100 +Emacs --batch -f monk-agent-main" text))
          (should (string-match-p "pid 300 +emacs-31.1 -nw" text))
          (should-not (string-match-p "/Applications/" text)))))))

(ert-deftest monk-test-brew-rebuild ()
  "An installed formula with a rebuild reason is rebuilt; reinstall falls back to install --overwrite."
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (monk--current-run (monk-run-create))
         (calls nil)
         (reinstall-ok t))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (let ((args (seq-take-while (lambda (a) (not (keywordp a))) args)))
                   (push (cons program args) calls)
                   (pcase (car args)
                     ("info" (monk-exec-create :exit-code 0 :output "{\"formulae\": [{\"name\": \"emacs-plus@32\", \"full_name\": \"d12frosted/emacs-plus/emacs-plus@32\", \"aliases\": [], \"oldnames\": []}], \"casks\": []}"))
                     ("reinstall" (monk-exec-create :exit-code (if reinstall-ok 0 1) :output (if reinstall-ok "ok" "Error: emacs-plus@32 not installed")))
                     (_ (monk-exec-create :exit-code 0 :output "ok")))))))
      ;; no rule: installed is kept
      (let ((r (monk-brew-resource :name "e" :packages '("emacs-plus@32"))))
        (should-not (monk-check r m)))
      ;; a rule that says nothing: kept
      (let ((r (monk-brew-resource :name "e" :packages '("emacs-plus@32") :rebuild (lambda (_m _n) nil))))
        (should-not (monk-check r m)))
      ;; a reason: :rebuild with the reason, degree 0, repair runs reinstall
      (let* ((r (monk-brew-resource :name "e" :packages '("emacs-plus@32")
                                    :rebuild (lambda (_m n) (format "%s moved" n))))
             (changes (monk-check r m)))
        (should (equal '(("emacs-plus@32" . "emacs-plus@32 moved")) (plist-get changes :rebuild)))
        (should-not (plist-get changes :install))
        (should (= 0.0 (plist-get changes :degree)))
        (should (string-match-p "rebuild emacs-plus@32: emacs-plus@32 moved" (monk-describe-changes changes)))
        (setq calls nil)
        (should (equal "rebuilt emacs-plus@32 (emacs-plus@32 moved)" (monk-repair r m changes)))
        (should (equal '(("brew" "reinstall" "emacs-plus@32")) (reverse calls)))
        ;; reinstall refuses: install --overwrite, as the old Makefile did
        (setq calls nil reinstall-ok nil)
        (monk-repair r m changes)
        (should (equal '(("brew" "reinstall" "emacs-plus@32") ("brew" "install" "--overwrite" "emacs-plus@32"))
                       (reverse calls)))
        (setq reinstall-ok t))
      ;; the formula was rebuilt in this run: a reason that holds after
      ;; any build ("does not know its source commit") must not make the
      ;; next pass build it again (emacs-plus was built twice in one run, 2026-11-25)
      (let ((r (monk-brew-resource :name "e" :packages '("emacs-plus@32") :rebuild t)))
        (should-not (monk-check r m)))
      ;; a fresh run: t means always
      (let ((monk--current-run (monk-run-create))
            (r (monk-brew-resource :name "e" :packages '("emacs-plus@32") :rebuild t)))
        (should (equal "rebuild requested" (cdar (plist-get (monk-check r m) :rebuild)))))
      (setq monk--current-run (monk-run-create))
      ;; missing and rebuild in one resource: install first, then rebuild the other
      (let* ((r (monk-brew-resource :name "two" :packages '("jq" "emacs-plus@32") :rebuild t))
             (changes (monk-check r m)))
        (should (equal '("jq") (plist-get changes :install)))
        (should (equal '("emacs-plus@32") (mapcar #'car (plist-get changes :rebuild))))
        (should (= 0.0 (plist-get changes :degree)))
        (setq calls nil)
        (should (string-match-p "installed jq; rebuilt emacs-plus@32" (monk-repair r m changes)))
        (should (equal '(("brew" "install" "jq") ("brew" "reinstall" "emacs-plus@32")) (reverse calls))))
      ;; a rebuild resource does not aggregate with plain ones
      (let ((plain (monk-brew-resource :name "a" :packages '("x")))
            (reb (monk-brew-resource :name "b" :packages '("y") :rebuild t)))
        (should-not (monk-resource-aggregate plain (list reb) m))
        (should-not (monk-resource-aggregate reb (list plain) m))
        (should (monk-resource-aggregate plain (list (monk-brew-resource :name "c" :packages '("z"))) m))))))

(ert-deftest monk-test-brew-rebuild-timeout-does-not-restart-the-build ()
  "A reinstall that Monk stopped at its timeout is not retried with
install --overwrite: that ran a second full build of emacs-plus on
2026-11-25.  The timeout propagates as the failure, and the build call
itself carries `monk-brew-build-timeout' (none by default)."
  (let* ((m (monk-test-machine))
         (monk-log-level nil)
         (monk--current-run (monk-run-create))
         (calls nil))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (push (cons program args) calls)
                 (pcase (car args)
                   ("reinstall" (monk-exec-create :command (cons program args)
                                                  :exit-code monk-exec-timeout-exit
                                                  :output "==> Installing emacs-plus@32\nmonk: brew stopped after 600s (monk-exec-timeout)\n"))
                   (_ (monk-exec-create :exit-code 0 :output "ok"))))))
      (let ((err (should-error (monk--brew-rebuild-call m "emacs-plus@32") :type 'monk-exec-error)))
        (should (string-match-p "monk-exec-timeout" (format "%s" (car (last err))))))
      (should (equal '(("brew" "reinstall" "emacs-plus@32" :timeout nil)) calls))
      ;; and a refusal still falls back, with the long timeout on both
      (setq calls nil)
      (cl-letf (((symbol-function 'monk-exec)
                 (lambda (_m program &rest args)
                   (push (cons program args) calls)
                   (pcase (car args)
                     ("reinstall" (monk-exec-create :exit-code 1 :output "Error: emacs-plus@32 is not installed"))
                     (_ (monk-exec-create :exit-code 0 :output "ok")))))
                (monk-brew-build-timeout 3600))
        (monk--brew-rebuild-call m "emacs-plus@32")
        (should (equal '(("brew" "reinstall" "emacs-plus@32" :timeout 3600)
                         ("brew" "install" "--overwrite" "emacs-plus@32" :timeout 3600))
                       (reverse calls)))))))

(ert-deftest monk-test-inventory-unknown-local-host-message ()
  "The error for a host missing from the inventory names the file or
directory it was read from, the enroll command, and the groups."
  (monk-test-with-tmpdir dir
    (let ((monk-inventory nil) (monk-inventory-tree nil) (monk-inventory-tree-file nil)
          (monk-inventory-derived nil) (monk-inventory-origins nil)
          (monk-inventory-path (concat dir "inv.d/"))
          (monk-log-level nil))
      (make-directory monk-inventory-path)
      (with-temp-file (concat monk-inventory-path "groups.el")
        (insert "(world :children ((macs :hosts ((someone-else))) (unix)))"))
      (monk-inventory-load)
      (let ((err (should-error (monk-inventory-select 'self) :type 'monk-inventory-error)))
        (let ((text (cadr err))
              (host (car (split-string (system-name) "\\."))))
          (should (string-match-p (format "Local host %s is not in the inventory at .*inv.d/" host) text))
          (should (string-match-p "M-x monk-enroll" text))
          (should (string-match-p (format "inv.d/%s.el holding (GROUP :hosts ((%s)))" host host) text))
          (should (string-match-p "Groups: macs unix" text))))
      ;; a single file: the entry goes in that file
      (let ((monk-inventory-path (concat dir "inv.el")))
        (with-temp-file monk-inventory-path (insert "(world :hosts ((other)))"))
        (monk-inventory-load)
        (let ((text (cadr (should-error (monk-inventory-select 'self) :type 'monk-inventory-error))))
          (should (string-match-p "inv.el\\." text))
          (should (string-match-p "under a group in that file" text)))))))

(ert-deftest monk-test-check-evidence-kept ()
  "A check's notes ride along with a kept result, into the history and events."
  (monk-test-with-tmpdir dir
    (let ((monk-log-level nil))
      (cl-letf (((symbol-function 'monk-rsync-parse-itemize) (lambda (_o) (cons nil 12)))
                ((symbol-function 'monk--rsync-run)
                 (lambda (_r _m _d) (monk-exec-create :command '("rsync" "--dry-run" "a" "b") :exit-code 0 :output "x\ny\n"))))
        (let* ((run (monk-test-converge (lambda (_m) (monk-rsync "s" (list (concat dir "a")) (concat dir "b/")))
                                        :passes 1))
               (r (monk-test-result run "s"))
               (evidence (plist-get (monk-result-changes r) :evidence)))
          (should (eq 'kept (monk-result-status r)))
          (should evidence)
          (should (= 0 (plist-get evidence :exit)))
          (should (= 12 (plist-get evidence :files)))
          (should (= 0 (plist-get evidence :itemized)))
          (should (= 2 (plist-get evidence :lines)))
          (should (string-match-p "--dry-run" (plist-get evidence :rsync)))
          ;; evidence alone is not a change
          (should-not (monk-result-changed-p r))
          (should (equal "" (monk-describe-changes (monk-result-changes r))))
          ;; and it reaches the event record
          (should (alist-get 'evidence (alist-get 'changes (monk-event-result r run)))))))))

(ert-deftest monk-test-agent-reload-drops-the-monk-reload-message ()
  "The agent prints its own reload line; `monk-reload's \"monk: ...\" message
must not reach stderr, where it lands behind the terminal's idle line.
The message is sent as (message \"%s\" summary), so the filter must look
at the formatted text, not the format string (2026-10-11)."
  (require 'monk-agent)
  (let ((seen nil)
        (monk-agent-policy-file nil)
        (monk-agent-source-watch nil)
        (monk-agent--server t)
        (monk-log-level nil))
    (cl-letf* ((real (symbol-function 'message))
               ((symbol-function 'message)
                (lambda (fmt &rest args)
                  (when fmt (push (apply #'format-message fmt args) seen))
                  nil))
               ((symbol-function 'monk-stale-libraries) (lambda () '((monk-sync . 3))))
               ((symbol-function 'monk-reload)
                (lambda (&rest _) (message "%s" "monk: 1.0 build x, reloaded 2 libraries") nil))
               ((symbol-function 'monk-agent--load-new-libraries) (lambda () nil)))
      (ignore real)
      (should (string-match-p "reloaded monk-sync" (monk-agent--reload-if-stale)))
      (should-not (seq-find (lambda (m) (string-prefix-p "monk: " m)) seen)))))

(ert-deftest monk-test-agent-reloads-stale-source-in-place ()
  "A timed converge reloads edited libraries and edited policy-side files;
nothing restarts.  The policy side is every file under the policy
directory that `load-history' knows, so a site file the policy requires
counts too (an edit to one went unnoticed for three days, 2026-12-02)."
  (require 'monk-agent)
  (monk-test-with-tmpdir dir
    (let* ((policy-file (concat (file-truename dir) "policy.el"))
           (site-file (concat (file-truename dir) "site.el"))
           (monk-agent-policy-file policy-file)
           (monk-agent--policy-file-mtimes nil)
           (reloaded nil) (loaded nil)
           (monk-log-level nil)
           (load-history load-history))
      (with-temp-file site-file (insert ";; -*- lexical-binding: t; -*-\n(defvar monk-test--site-list nil)\n(provide 'monk-test-site)\n"))
      (with-temp-file policy-file (insert ";; -*- lexical-binding: t; -*-\n(require 'monk-test-site)\n(defun monk-test--agent-pol (_m) nil)\n"))
      ;; as the real agent sees it: site loaded first (the policy required it)
      (push (list site-file '(provide . monk-test-site)) load-history)
      (push (list policy-file '(defun . monk-test--agent-pol)) load-history)
      (should (equal (list site-file policy-file) (monk-agent-policy-files)))
      (monk-agent--note-policy-files)
      (should (= 2 (length monk-agent--policy-file-mtimes)))
      (cl-letf (((symbol-function 'monk-stale-libraries) (lambda () '((monk-sync . 120))))
                ((symbol-function 'monk-reload) (lambda (&rest _) (setq reloaded t)))
                ((symbol-function 'load) (lambda (file &rest _) (push file loaded) t)))
        ;; library stale, policy files as loaded: only the library reloads
        ;; (the first stale check in a session also starts the socket)
        (let ((note (monk-agent--reload-if-stale)))
          (should reloaded)
          (should-not loaded)
          (should (string-prefix-p "reloaded monk-sync" note))
          (should-not (string-match-p "policy" note)))
        (setq reloaded nil loaded nil)
        (cl-letf (((symbol-function 'monk-stale-libraries) (lambda () nil)))
          (should-not (monk-agent--reload-if-stale))
          ;; the site file alone is edited: it reloads, the policy file does not
          (set-file-times site-file (time-add (current-time) 2))
          (let ((note (monk-agent--reload-if-stale)))
            (should (equal (list site-file) loaded))
            (should-not reloaded)
            (should (equal "reloaded policy site.el" note)))
          ;; nothing since
          (setq loaded nil)
          (should-not (monk-agent--reload-if-stale))
          ;; both edited: site first (it loaded first), then the policy file
          (set-file-times site-file (time-add (current-time) 4))
          (set-file-times policy-file (time-add (current-time) 4))
          (let ((note (monk-agent--reload-if-stale)))
            (should (equal (list site-file policy-file) (reverse loaded)))
            (should (equal "reloaded policy site.el, reloaded policy policy.el" note)))
          ;; a file required by a later reload joins the set without a reload of its own
          (setq loaded nil)
          (let ((extra (concat (file-truename dir) "extra.el")))
            (with-temp-file extra (insert ";; -*- lexical-binding: t; -*-\n(provide 'monk-test-extra)\n"))
            (push (list extra '(provide . monk-test-extra)) load-history)
            (should-not (monk-agent--reload-if-stale))
            (should (assoc extra monk-agent--policy-file-mtimes))
            (should-not loaded))
          ;; a policy-side file that fails to load is a note, not an error
          (set-file-times site-file (time-add (current-time) 6))
          (cl-letf (((symbol-function 'load) (lambda (&rest _) (error "unbalanced"))))
            (should (equal "policy reload of site.el FAILED" (monk-agent--reload-if-stale))))
          (monk-agent-stop-local))
        ;; a failing reload is a note, not an error, and the line keeps saying so
        (cl-letf (((symbol-function 'monk-stale-libraries) (lambda () '((monk-ui . 5))))
                  ((symbol-function 'monk-reload) (lambda (&rest _) (error "boom"))))
          (should (string-match-p "reload FAILED" (monk-agent--reload-if-stale)))
          (should (string-match-p "STALE CODE: monk-ui" (substring-no-properties (monk-agent--stale-note)))))
        ;; stale with no failed attempt is an edit pending, not a failure
        (setq monk-agent--reload-failed nil)
        (cl-letf (((symbol-function 'monk-stale-libraries) (lambda () '((monk . 3)))))
          (let ((note (substring-no-properties (monk-agent--stale-note))))
            (should (string-match-p "source edited: monk" note))
            (should-not (string-match-p "failed" note))))))))

(ert-deftest monk-test-libraries-load-alone-in-batch ()
  "Each library loads in a bare Emacs with only its own requires.
The agent found `parse-iso8601-time-string' undefined (2026-10-09):
the test Emacs had parse-time from somewhere else.  So each library
is loaded in a fresh subprocess and asked for one function."
  (skip-unless (executable-find (expand-file-name invocation-name invocation-directory)))
  (dolist (case '(("monk-history" . "(monk-history-load-facts (monk-local-machine :name \"x\"))")
                  ("monk-event" . "(monk-run-id-time \"r20261009T142254.000\")")
                  ("monk-agent" . "monk-agent-main")
                  ("monk-sync" . "monk-rsync")
                  ("monk-detach" . "monk-detach")
                  ("monk-embark" . "monk-embark-setup")
                  ("monk-translate" . "monk-translate-catalog")
                  ("monk-cli" . "monk-cli-enable")))
    (with-temp-buffer
      (let ((code (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                "-Q" "--batch" "-L" (file-name-directory (locate-library "monk"))
                                "-l" (car case)
                                "--eval" (format "(let ((monk-log-level nil) (process-environment (cons \"MONK_HOME=%s\" process-environment))) (condition-case e (progn %s (princ \"ok\")) (void-function (princ (format \"VOID %%S\" e))) (error (princ \"ok-other\"))))"
                                                 (make-temp-file "monk-alone" t)
                                                 (if (string-prefix-p "(" (cdr case)) (cdr case) (format "(fboundp '%s)" (cdr case)))))))
        (should (= 0 code))
        (should-not (string-match-p "VOID" (buffer-string)))))))

(ert-deftest monk-test-reload-keeps-agent-wiring ()
  "A reload keeps a batch caller's report function, its terminal progress, and the watch counters."
  (require 'monk-reload) (require 'monk-cli)
  (monk-test-with-watch dir
      (lambda (_m) (monk-file (concat dir "f") :content "y"))
    (let ((w monk-watch--current))
      (setf (monk-watch-runs w) 7 (monk-watch-events w) 11)
      (setf (monk-watch-started w) (time-subtract (current-time) 3600))
      (let ((monk-report-function #'ignore)
            (monk-log-level nil))
        (add-hook 'monk-progress-functions #'monk-cli--progress)
        (unwind-protect
            (progn
              (monk-reload)
              (should (eq monk-report-function #'ignore))
              (should (memq #'monk-cli--progress monk-progress-functions))
              (should (not (eq w monk-watch--current)))
              (should (= 7 (monk-watch-runs monk-watch--current)))
              (should (= 11 (monk-watch-events monk-watch--current)))
              (should (> (float-time (time-since (monk-watch-started monk-watch--current))) 3000)))
          (remove-hook 'monk-progress-functions #'monk-cli--progress))))))

(ert-deftest monk-test-ui-load-does-not-steal-report-function ()
  "Loading monk-ui again leaves a non-default report function alone."
  (let ((monk-report-function #'ignore))
    (load (locate-library "monk-ui") nil t)
    (should (eq monk-report-function #'ignore)))
  (let ((monk-report-function #'monk-run-report-text))
    (load (locate-library "monk-ui") nil t)
    (should (eq monk-report-function #'monk-ui-report))))

;;;; Scopes and owners

(ert-deftest monk-test-scopes-and-owner ()
  "Scope is derived per resource; owner is on the run; both reach events and history."
  (monk-test-with-tmpdir dir
    (let ((monk-log-level nil))
      (should (equal (user-login-name) (car (monk-owner))))
      (should (equal (user-login-name) (monk-owner-string (cons (user-login-name) nil))))
      (should (equal "root" (monk-owner-string '("root" . t))))
      (should (equal "root (tzz)" (monk-owner-string '("tzz" . t))))
      (let* ((run (monk-test-converge (lambda (_m)
                                        (monk-directory (concat dir "u"))
                                        (monk-command "s" "true" :creates (concat dir "u") :sudo t))
                                      :passes 1))
             (u (monk-test-result run (concat dir "u")))
             (s (monk-test-result run "s")))
        (skip-unless (not (monk-root-p)))
        (should (eq 'user (monk-result-scope u)))
        (should (eq 'sudo (monk-result-scope s)))
        (should (equal (user-login-name) (car (monk-run-owner run))))
        (let ((event (monk-event-result s run)))
          (should (equal "sudo" (alist-get 'scope event)))
          (should (equal (user-login-name) (alist-get 'owner event))))
        (should (equal (user-login-name) (alist-get 'owner (monk-event-run 'run-end run))))
        (monk-test-with-history
          (monk-history-record run)
          (let ((rows (monk-history-results :run (monk-run-id run) :scope 'sudo)))
            (should (= 1 (length rows)))
            (should (equal "s" (alist-get 'name (car rows)))))
          (should (= 1 (length (monk-history-runs :owner (user-login-name)))))
          (should-not (monk-history-runs :owner "nobody-else"))
          (should (eq 'sudo (monk-result-scope
                             (monk-history-result-to-result
                              (car (monk-history-results :run (monk-run-id run) :scope 'sudo)))))))))))

(ert-deftest monk-test-policy-scope-checks ()
  "A root policy refuses a user process; a user resource refuses a root process."
  (let ((monk-policy-scopes nil) (monk-log-level nil) (m (monk-test-machine)))
    (defun monk-test--root-policy (_m) (monk-directory "/tmp/x"))
    (defun monk-test--user-policy (_m) (monk-directory "~/x"))
    (unwind-protect
        (progn
          (should-error (monk-policy-scope 'monk-test--root-policy 'galactic) :type 'monk-policy-error)
          (monk-policy-scope 'monk-test--root-policy 'root)
          (should (eq 'root (monk-policy-scope 'monk-test--root-policy)))
          (should-not (monk-policy-scope 'monk-test--user-policy))
          (if (monk-root-p)
              (progn
                (should-error (monk-compile m 'monk-test--user-policy) :type 'monk-policy-error)
                (should (monk-compile m 'monk-test--root-policy)))
            (should-error (monk-compile m 'monk-test--root-policy) :type 'monk-policy-error)
            (should (monk-compile m 'monk-test--user-policy))
            ;; pretend to be root: a plain resource is refused, a sudo one and a root policy pass
            (cl-letf (((symbol-function 'monk-root-p) (lambda () t)))
              (should-error (monk-compile m 'monk-test--user-policy) :type 'monk-policy-error)
              (should (monk-compile m 'monk-test--root-policy))
              (should (monk-compile m (lambda (_m) (monk-directory "/etc/x" :sudo t))))
              (should (eq 'root (monk-resource-scope (car (monk-compile m 'monk-test--root-policy))))))))
      (fmakunbound 'monk-test--root-policy)
      (fmakunbound 'monk-test--user-policy))))

;;;; Agent socket and connect

(ert-deftest monk-test-agent-local-socket-and-connect ()
  "An agent serves its socket; a client subscribes, steers a plan, gets the events."
  (require 'monk-connect)
  (skip-unless (featurep 'make-network-process))
  (monk-test-with-tmpdir dir
    (let* ((home (concat dir "home"))
           (process-environment (cons (concat monk-home-environment-variable "=" home) process-environment))
           (monk-log-level nil)
           (monk-batch-policy (lambda (_m) (monk-directory (concat dir "agent-made"))))
           (monk-agent--server nil) (monk-agent--subscribers nil)
           (monk-connect--process nil) (monk-connect--status nil)
           (monk-connect--waiting nil) (monk-connect--run-events nil)
           (monk-connect--live-run nil) (monk-connect--live-results nil))
      (cl-letf (((symbol-function 'monk-agent-machine) (lambda () (monk-test-machine)))
                ((symbol-function 'monk-agent-record) #'ignore)
                ((symbol-function 'monk-agent--announce) #'ignore)
                ((symbol-function 'monk-agent--sudo-state) (lambda () "cached")))
        (unwind-protect
            (progn
              (should (monk-agent-serve-local))
              (should (file-exists-p (monk-agent-local-socket-path)))
              (should (= #o600 (file-modes (monk-agent-local-socket-path))))
              (let ((info (monk-agent-read-pid-file)))
                (should (= (emacs-pid) (alist-get 'pid info)))
                (should (equal (monk-agent-local-socket-path) (alist-get 'socket info))))
              (should (equal (monk-agent-local-socket-path) (monk-connect-socket)))
              ;; connect, within this process: the server and client share the loop
              (monk-connect)
              (let ((deadline (+ (float-time) 3)))
                (while (and (null monk-connect--status) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (should monk-connect--status)
              (should (equal "cached" (alist-get 'sudo monk-connect--status)))
              (should (equal monk-build (alist-get 'build monk-connect--status)))
              (should (= 1 (length monk-agent--subscribers)))
              (should (monk-connect-active-p))
              (should (string-match-p "AGENT" (substring-no-properties (monk-connect-status-line))))
              ;; a local watch is refused while connected
              (should-error (monk-watch-start (monk-test-machine) #'ignore) :type 'user-error)
              ;; steer a plan; the reply is the run rebuilt from events
              (let ((got nil))
                (monk-connect-request "plan" nil (lambda (run) (setq got run)))
                (let ((deadline (+ (float-time) 5)))
                  (while (and (null got) (< (float-time) deadline))
                    (accept-process-output nil 0.05)))
                (should got)
                (should (monk-run-dry-run got))
                ;; one result per resource: no doubling through request + broadcast
                (should (= 1 (length (monk-run-results got))))
                (should (= 1 (seq-count (lambda (e) (equal (alist-get 'event e) "run-end")) monk-connect--run-events)))
                (should (eq 'would-repair (monk-result-status (car (monk-run-results got)))))
                (should (equal (concat dir "agent-made") (monk-result-name (car (monk-run-results got)))))
                (should-not (file-directory-p (concat dir "agent-made")))
                (should-not monk-connect--waiting))
              ;; a plan then a run: the second request is not blocked by the first
              (let ((got nil))
                (monk-connect-request "plan" nil (lambda (r) (push (cons 'plan r) got)))
                (let ((deadline (+ (float-time) 5)))
                  (while (and (< (length got) 1) (< (float-time) deadline)) (accept-process-output nil 0.05)))
                (should-not monk-connect--waiting)
                (monk-connect-request "run" nil (lambda (r) (push (cons 'run r) got)))
                (let ((deadline (+ (float-time) 5)))
                  (while (and (< (length got) 2) (< (float-time) deadline)) (accept-process-output nil 0.05)))
                (should (= 2 (length got)))
                (should (eq 'run (caar got)))
                (should-not (monk-run-dry-run (cdar got)))
                (should (file-directory-p (concat dir "agent-made")))
                (should-not monk-connect--waiting))
              ;; an op the agent rejects settles the wait and says so
              (let ((said nil))
                (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
                  (monk-connect-request "no-such-op" nil #'ignore)
                  (let ((deadline (+ (float-time) 3)))
                    (while (and monk-connect--waiting (< (float-time) deadline)) (accept-process-output nil 0.05))))
                (should-not monk-connect--waiting)
                (should (string-match-p "could not send no-such-op: unknown op" said)))
              ;; during a run the agent still answers read-only requests,
              ;; and queues a plan until the run ends
              (let* ((machine-at nil) (run-end-at nil) (plan-done nil)
                     (monk-batch-policy
                      (lambda (_m)
                        ;; :unless false -> the check itself sleeps, in plan and apply
                        (monk-command "slow" "true" :unless '("sh" "-c" "sleep 1.5; exit 1"))
                        (monk-directory (concat dir "agent-made-2")))))
                (monk-connect-request "run" nil (lambda (_r) (setq run-end-at (float-time))))
                ;; 0.4 s in: the run is inside its sleep
                (run-at-time 0.4 nil
                             (lambda ()
                               (monk-connect--send `((op . "machine") (client . "t")))
                               (monk-connect--send `((op . "plan") (client . "t")))))
                (cl-letf* ((real-handle (symbol-function 'monk-connect--handle))
                           ((symbol-function 'monk-connect--handle)
                            (lambda (event)
                              (when (equal (alist-get 'op event) "machine")
                                (setq machine-at (float-time)))
                              (when (and (equal (alist-get 'event event) "run-end")
                                         run-end-at (eq t (alist-get 'dry_run event)))
                                (setq plan-done t))
                              (funcall real-handle event))))
                  (let ((deadline (+ (float-time) 15)))
                    (while (and (not plan-done) (< (float-time) deadline))
                      (accept-process-output nil 0.05))))
                (should machine-at)
                (should run-end-at)
                ;; the facts answer came back before the run ended
                (should (< machine-at run-end-at))
                ;; and the queued plan ran after it
                (should plan-done)
                (should-not monk-connect--waiting))
              ;; a dropped wait frees the next request
              (setq monk-connect--waiting (cons "plan" #'ignore))
              (should-error (monk-connect-request "plan") :type 'user-error)
              (should (string-match-p "asked for a plan" (substring-no-properties (monk-connect--ui-badge))))
              ;; k in *monk* drops it
              (with-current-buffer (monk-ui--buffer)
                (should (eq (key-binding "k") 'monk-ui-drop-request))
                (monk-ui-drop-request))
              (should-not monk-connect--waiting)
              (should-not (string-match-p "asked for" (substring-no-properties (monk-connect--ui-badge))))
              ;; status op answers
              (let ((status nil))
                (monk-connect-status (lambda (s) (setq status s)))
                (should (equal (system-name) (alist-get 'host status))))
              ;; a run the agent starts on its own carries its origin and does
              ;; not bring *monk* up; one this session asked for does
              (let ((popped nil))
                (cl-letf (((symbol-function 'monk-ui-display-buffer)
                           (lambda (_b &optional unasked) (push (if unasked 'unasked 'asked) popped) nil))
                          ((symbol-function 'monk-ui--spinner-start) #'ignore))
                  (let ((noninteractive nil))
                    (monk-connect--run-start '((event . "run-start") (run . "r20261012T170000.001") (hosts . ["testbox"])
                                               (dry_run . t) (origin . "timed")))
                    (should (equal '(unasked) popped))
                    (setq monk-connect--asked t)
                    (monk-connect--run-start '((event . "run-start") (run . "r20261012T170000.002") (hosts . ["testbox"])
                                               (dry_run . t) (origin . "timed")))
                    (should (equal '(asked unasked) popped))
                    (should-not monk-connect--asked)
                    ;; the agent names this session in the origin: asked too
                    (monk-connect--run-start `((event . "run-start") (run . "r20261012T170000.003") (hosts . ["testbox"])
                                               (dry_run . t)
                                               (origin . ,(format "plan for %s" (monk-connect--client-name)))))
                    (should (equal '(asked asked unasked) popped))))
                (setq monk-connect--live-run nil monk-connect--run-events nil))
              ;; the subscribe reply carried the agent's machine: i needs no request
              (should monk-connect--machine)
              (let ((m monk-connect--machine))
                (should (equal "testbox" (oref m name)))
                (should (equal (alist-get 'os monk-test-fake-facts) (alist-get 'os (oref m facts))))
                (should (memq 'linux (oref m classes)))
                ;; the machine op still answers, for scripts
                (let ((got nil))
                  (monk-connect-request "machine" nil (lambda (r) (setq got r)))
                  (let ((deadline (+ (float-time) 3)))
                    (while (and (null got) (< (float-time) deadline)) (accept-process-output nil 0.05)))
                  (should (equal "testbox" (alist-get 'name got))))
                ;; a fact gather on the agent pushes the new machine; a
                ;; live-gathered one has a symbol source and a time, both
                ;; must serialize (they did not, 2026-10-12)
                (let ((before monk-connect--machine))
                  (setq monk-agent--machine (monk-test-machine))
                  (oset monk-agent--machine facts (cons '(pushed . "yes") monk-test-fake-facts))
                  (oset monk-agent--machine facts-source 'live)
                  (oset monk-agent--machine gathered (current-time))
                  (run-hook-with-args 'monk-facts-ready-functions monk-agent--machine)
                  (let ((deadline (+ (float-time) 3)))
                    (while (and (eq before monk-connect--machine) (< (float-time) deadline))
                      (accept-process-output nil 0.05)))
                  (should-not (eq before monk-connect--machine))
                  (should (equal "yes" (alist-get 'pushed (oref monk-connect--machine facts))))
                  (should (eq 'live (oref monk-connect--machine facts-source)))
                  (should (oref monk-connect--machine gathered)))
                ;; i while connected shows the pushed copy at once, no wait
                (save-window-excursion
                  (with-current-buffer (monk-ui-show (monk-run-create :machines (list m) :dry-run t :passes 1))
                    (goto-char (point-min))
                    (monk-ui-next-machine)
                    (monk-ui-inspect-machine)))
                (should-not monk-connect--waiting)
                (should (get-buffer "*monk: testbox facts*"))
                (with-current-buffer "*monk: testbox facts*"
                  (should (string-match-p "linux" (buffer-string)))
                  (should (string-match-p "pushed" (buffer-string))))
                (kill-buffer "*monk: testbox facts*"))
              ;; a second monk-connect while connected shows the window, no error
              (let ((proc monk-connect--process))
                (cl-letf (((symbol-function 'monk-connect--show-last-run) #'ignore))
                  (should (eq proc (monk-connect))))
                (should (eq proc monk-connect--process)))
              ;; the header names the host and the agent's version and build
              (should (string-match-p (concat "AGENT " (regexp-quote (system-name)) " "
                                              (regexp-quote monk-version) " "
                                              (regexp-quote (monk-connect--short-build monk-build)))
                                      (substring-no-properties (monk-connect--ui-badge))))
              (should (equal ".9" (monk-connect--short-build (concat (format-time-string "%F") ".9"))))
              (should (equal "2020-01-01.3" (monk-connect--short-build "2020-01-01.3")))
              ;; the agent goes away: the session is LOST, not silently local
              (monk-agent-stop-local)
              (let ((deadline (+ (float-time) 3)))
                (while (and (monk-connect-active-p) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (accept-process-output nil 0.1)
              (should-not (monk-connect-active-p))
              (should (monk-connect-lost-p))
              (should (string-match-p "AGENT LOST" (substring-no-properties (monk-connect--ui-badge))))
              ;; g in *monk* asks to reconnect; a "no" is a user-error, no local run
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
                (should-error (monk-ui--agent-key-p "plan") :type 'user-error))
              ;; a "yes" reconnects when the agent is back
              (should (monk-agent-serve-local))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                        ((symbol-function 'monk-connect--show-last-run) #'ignore))
                (should (monk-ui--agent-key-p "plan")))
              (should (monk-connect-active-p))
              (should-not monk-connect--lost)
              ;; disconnect drops the subscriber on the agent side
              (monk-disconnect)
              (accept-process-output nil 0.2)
              (should-not (monk-connect-active-p))
              (should-not (monk-connect-lost-p))
              (should-not monk-agent--subscribers))
          (ignore-errors (monk-disconnect))
          (monk-agent-stop-local)
          (should-not (file-exists-p (monk-agent-local-socket-path)))
          (should-not (file-exists-p (monk-agent-pid-file))))))))

(ert-deftest monk-test-ui-apply-with-nothing-to-change-asks-nothing ()
  "A plan with 0 changes and 0 failures applies without the yes-or-no question.
Asked \"Apply 0 changes?\" (2026-10-11): the question has one answer."
  (monk-test-with-tmpdir dir
    (let* ((policy (lambda (_m) (monk-directory dir)))
           (m (monk-test-machine))
           (monk-log-level nil)
           (plan (monk-plan m policy))
           (asked nil))
      (should (= 0 (monk-run-count plan monk-status-would-repair)))
      (with-current-buffer (monk-ui--buffer)
        (monk-ui-mode)
        (setq monk-ui--run plan)
        (monk-ui-refresh)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (setq asked t) t)))
          (save-window-excursion (monk-ui-apply)))
        (should-not asked)
        (should-not (monk-run-dry-run monk-ui--run))
        (should (eq plan (monk-run-plan monk-ui--run)))))))

(ert-deftest monk-test-connect-refuses-other-build-and-reconnects ()
  "A session connects only to an agent on its own build; monk-reconnect
pokes the agent and connects once the builds agree; reconnect-all walks
every agent this session used."
  (require 'monk-connect)
  (skip-unless (featurep 'make-network-process))
  (monk-test-with-tmpdir dir
    (let* ((home (concat dir "home"))
           (process-environment (cons (concat monk-home-environment-variable "=" home) process-environment))
           (monk-log-level nil)
           (monk-agent--server nil) (monk-agent--subscribers nil)
           (monk-connect--process nil) (monk-connect--status nil) (monk-connect--prefix nil)
           (monk-connect--known-prefixes nil) (monk-connect--waiting nil)
           (monk-connect--run-events nil) (monk-connect--live-run nil) (monk-connect--lost nil)
           (agent-build "0.0.0-old")
           (poked 0))
      (cl-letf (((symbol-function 'monk-agent-machine) (lambda () (monk-test-machine)))
                ((symbol-function 'monk-agent--sudo-state) (lambda () "cached"))
                ((symbol-function 'monk-connect--show-last-run) #'ignore)
                ;; the agent reports its own build; the poke, a converge
                ;; request through the served socket, "reloads" it
                ((symbol-function 'monk-agent-status-alist)
                 (lambda () `((host . "h") (owner . "o") (version . "v") (build . ,agent-build) (sudo . "cached"))))
                ((symbol-function 'monk-agent--converge-now)
                 (lambda (_asker) (cl-incf poked) (setq agent-build monk-build))))
        (unwind-protect
            (progn
              (should (monk-agent-serve-local))
              ;; mismatch: refused, nothing left open
              (should-error (monk-connect) :type 'user-error)
              (should-not (monk-connect-active-p))
              (should-not monk-connect--process)
              ;; the agent is still serving and has no stale subscriber
              (accept-process-output nil 0.2)
              (should-not monk-agent--subscribers)
              ;; reconnect: poke, probe with status (no subscribe), connect once
              (let ((monk-connect-reload-wait 5) (joins 0))
                (cl-letf* ((real-handle (symbol-function 'monk-agent-handle))
                           ((symbol-function 'monk-agent-handle)
                            (lambda (request)
                              (when (equal (alist-get 'op request) "subscribe") (cl-incf joins))
                              (funcall real-handle request))))
                  (monk-reconnect))
                (should (= 1 joins)))
              (should (= 1 poked))
              (should (monk-connect-active-p))
              (should (equal monk-build (alist-get 'build monk-connect--status)))
              (should (equal '(nil) monk-connect--known-prefixes))
              ;; the agent falls behind again; reconnect-all brings it back
              (setq agent-build "0.0.0-older")
              (let ((monk-connect-reload-wait 5) (said nil))
                (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
                  (monk-reconnect-all))
                (should (string-match-p "Reconnected: local" said)))
              (should (= 2 poked))
              (should (monk-connect-active-p))
              ;; with the check off, a mismatched agent connects and the badge says so
              (setq agent-build "0.0.0-off")
              (monk-disconnect)
              (let ((monk-connect-require-same-build nil))
                (monk-connect)
                (should (monk-connect-active-p))
                (should (string-match-p "0.0.0-off ≠" (substring-no-properties (monk-connect--ui-badge))))))
          (ignore-errors (monk-disconnect))
          (monk-agent-stop-local))))))

(ert-deftest monk-test-watch-follows-rsync-source-links-to-their-targets ()
  "Every resource owns the target behind a symlinked path, by default:
an edit to the target is drift for it, the target's directory is
watched, and a retarget moves the watch.  `monk-watch-follow-links' nil
owns the link only."
  (require 'monk-sync) (require 'monk-watch)
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (repo (concat dir "repo/files/"))
           (home (concat dir "home/")))
      (make-directory repo t) (make-directory home t)
      (with-temp-file (concat repo "tmux.conf") (insert "set -g x\n"))
      (make-symbolic-link (concat repo "tmux.conf") (concat home ".tmux.conf"))
      (let* ((nodes (monk--nodes-for (list m)
                                     (lambda (_m)
                                       (monk-rsync "home files" (list (concat home ".tmux.conf")) "work.invalid:"
                                                   :follow-links t)
                                       (monk-rsync "plain" (list (concat home ".tmux.conf")) "work.invalid:other/"))))
             (w (monk-watch-create :machines (list m) :policy #'ignore
                                   :path-index (monk-watch--build-index nodes)))
             (target (file-truename (concat repo "tmux.conf"))))
        ;; the target is owned by both resources that name the link
        (should (= 2 (length (monk-watch--nodes-for-file w target))))
        ;; the link itself is owned by both
        (should (= 2 (length (monk-watch--nodes-for-file w (concat home ".tmux.conf")))))
        ;; the target's directory is among the watched flat dirs
        (pcase-let ((`(,flat . ,_trees) (monk-watch--fswatch-paths w)))
          (should (member (directory-file-name (file-truename repo)) flat)))
        ;; the link targets are countable, for the start line and the idle line
        (should (equal (list (cons (concat home ".tmux.conf") target)) (monk-watch-link-targets nodes)))
        ;; a retarget changes the signature, so the repath check restarts the watch
        (let ((before (monk-watch--path-signature nodes)))
          (make-directory (concat dir "repo2/files/") t)
          (with-temp-file (concat dir "repo2/files/tmux.conf") (insert "set -g y\n"))
          (delete-file (concat home ".tmux.conf"))
          (make-symbolic-link (concat dir "repo2/files/tmux.conf") (concat home ".tmux.conf"))
          (let ((after (monk-watch--path-signature nodes)))
            (should-not (equal before after))
            (should (member (file-truename (concat dir "repo2/files/tmux.conf")) after))
            (should-not (member target after))))
        ;; with following off, only the link
        (let ((monk-watch-follow-links nil))
          (let ((w2 (monk-watch-create :machines (list m) :policy #'ignore
                                       :path-index (monk-watch--build-index nodes))))
            (should-not (monk-watch--nodes-for-file w2 (file-truename (concat dir "repo2/files/tmux.conf"))))
            (should (= 2 (length (monk-watch--nodes-for-file w2 (concat home ".tmux.conf")))))))))))

(ert-deftest monk-test-watch-names-noisy-directories ()
  "Unmanaged events are counted per directory; the stop line and status name the busiest."
  (require 'monk-watch)
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (noisy (concat dir "noisy/"))
           (quiet (concat dir "quiet/"))
           (monk-log-level 'info)
           (monk-watch--unmanaged-seen nil) (monk-watch--unmanaged-count 0)
           (monk-watch--unmanaged-by-directory nil)
           (w (monk-watch-create :machines (list m) :policy #'ignore :path-index nil)))
      (make-directory noisy) (make-directory quiet)
      (let ((monk-watch--current w))
        (dotimes (i 5) (monk-watch--on-event (list nil 'changed (format "%sf%d" noisy i))))
        (monk-watch--on-event (list nil 'changed (concat quiet "g")))
        (should (= 6 monk-watch--unmanaged-count))
        (should (equal (list (cons noisy 5) (cons quiet 1)) (monk-watch-noisy-directories)))
        (should (string-match-p "unmanaged mostly from .*noisy/ (5), .*quiet/ (1)" (monk-watch-status)))
        ;; the counts survive a carry-over (a reload)
        (let ((w2 (monk-watch-create :machines (list m) :policy #'ignore :path-index nil)))
          (setq monk-watch--unmanaged-count 0 monk-watch--unmanaged-by-directory nil)
          (monk-watch--carry-over w2 6 0 (current-time) 6 (list (cons noisy 5) (cons quiet 1)))
          (should (= 6 monk-watch--unmanaged-count))
          (should (equal (cons noisy 5) (car (monk-watch-noisy-directories)))))))))

(ert-deftest monk-test-rsync-arguments-carry-timeouts ()
  "rsync gets --timeout always and an ssh with connect and keepalive limits when a side is remote."
  (require 'monk-sync)
  (let* ((m (monk-test-machine))
         (local (car (monk-compile m (lambda (_m) (monk-rsync "l" '("/a/") "/b/")))))
         (remote (car (monk-compile m (lambda (_m) (monk-rsync "r" '("host:src/") "/b/")))))
         (monk-rsync-default-transport '("ssh" "-o" "ConnectTimeout=15")))
    (let ((args (monk--rsync-arguments local m)))
      (should (member "--timeout=60" args))
      (should-not (member "-e" args)))
    (let ((args (monk--rsync-arguments remote m)))
      (should (member "--timeout=60" args))
      (should (equal "ssh -o ConnectTimeout=15" (cadr (member "-e" args)))))
    ;; per resource: another value, or none
    (let ((slow (car (monk-compile m (lambda (_m) (monk-rsync "s" '("host:src/") "/b/" :timeout 300))))))
      (should (member "--timeout=300" (monk--rsync-arguments slow m))))
    (let ((none (car (monk-compile m (lambda (_m) (monk-rsync "n" '("host:src/") "/b/" :timeout 0 :transport 'none))))))
      (should-not (seq-some (lambda (a) (string-prefix-p "--timeout" a)) (monk--rsync-arguments none m)))
      (should-not (member "-e" (monk--rsync-arguments none m))))
    ;; the transport per resource: a string, or a list of words
    (let ((str (car (monk-compile m (lambda (_m) (monk-rsync "t" '("host:src/") "/b/" :transport "ssh -p 2222"))))))
      (should (equal "ssh -p 2222" (cadr (member "-e" (monk--rsync-arguments str m))))))
    (let ((lst (car (monk-compile m (lambda (_m) (monk-rsync "u" '("host:src/") "/b/" :transport '("ssh" "-J" "jump")))))))
      (should (equal "ssh -J jump" (cadr (member "-e" (monk--rsync-arguments lst m))))))
    ;; a word with a space cannot be passed through -e
    (should-error (monk-rsync-transport-string '("ssh" "-o" "ProxyCommand=nc x")) :type 'monk-resource-error)
    (should (= 60 monk-rsync-default-timeout))))

(ert-deftest monk-test-object-rebuild-after-class-grew ()
  "An object built before a class gained a slot is rebuilt by slot name.
Reproduces 2026-10-11: `monk-machine' gained `method' in a reload and
the agent's machine read `started' time as its `groups'."
  (eval '(defclass monk-test-grow () ((a :initarg :a :initform nil) (c :initarg :c :initform nil))) t)
  (monk-object-note-layout 'monk-test-grow)
  (let ((old (monk-test-grow :a 1 :c 3)))
    ;; the class grows in the middle, as monk-machine did
    (eval '(defclass monk-test-grow () ((a :initarg :a :initform nil)
                                        (b :initarg :b :initform 'default-b)
                                        (c :initarg :c :initform nil)))
          t)
    (monk-object-note-layout 'monk-test-grow)
    (should (monk-object-stale-p old))
    ;; reading the old object through the new class is wrong: c is now b
    (should (eq 3 (slot-value old 'b)))
    (let ((new (monk-object-rebuild old)))
      (should-not (monk-object-stale-p new))
      (should (eq 1 (slot-value new 'a)))
      (should (eq 'default-b (slot-value new 'b)))
      (should (eq 3 (slot-value new 'c)))
      ;; a current object comes back as itself
      (should (eq new (monk-object-rebuild new))))
    ;; monk-machine itself has a layout on record, so the agent path works
    (should (assoc (cons 'monk-machine (length (eieio-class-slots 'monk-machine))) monk-object--layouts))
    (let ((m (monk-test-machine)))
      (should (eq m (monk-machine-rebuild m))))))

(ert-deftest monk-test-reload-rebuilds-machines-it-keeps ()
  "`monk-reload' rebuilds the agent machine, the inventory, and the watch machines."
  (require 'monk-reload)
  (let* ((m (monk-test-machine))
         (monk-inventory (list m))
         (monk-agent--machine m)
         (rebuilt nil)
         (monk-log-level nil))
    (cl-letf (((symbol-function 'monk-machine-rebuild)
               (lambda (x) (push x rebuilt) x))
              ((symbol-function 'load) (lambda (&rest _) t))
              ((symbol-function 'monk-reload--refresh-buffers) (lambda () 0))
              ((symbol-function 'monk-reload--clear-caches) (lambda () 0))
              ((symbol-function 'message) #'ignore))
      (monk-reload)
      (should (memq m rebuilt)))))

(ert-deftest monk-test-connect-targets-and-remote-plumbing ()
  "`monk-connect' offers this host and every addressed inventory machine.
A typed METHOD:HOST or TRAMP prefix works too; the remote socket is
read from the pid file over TRAMP and reached through nc or socat."
  (require 'monk-connect)
  (let* ((far (monk-local-machine :name "far"))
         (box (monk-local-machine :name "box"))
         (monk-inventory nil))
    (oset far address "far.invalid") (oset far method "rpc")
    (oset box address "box.invalid")
    (setq monk-inventory (list (monk-test-machine) far box))
    (let ((targets (monk-connect-targets)))
      (should (equal '("local" . nil) (car targets)))
      (should (equal "/rpc:far.invalid:" (cdr (assoc "far (rpc far.invalid)" targets))))
      (should (equal "/ssh:box.invalid:" (cdr (assoc "box (ssh box.invalid)" targets))))
      (should (= 3 (length targets))))
    ;; the answers a person can type
    (dolist (case '(("local" . nil)
                    ("far (rpc far.invalid)" . "/rpc:far.invalid:")
                    ("rpc:elsewhere" . "/rpc:elsewhere:")
                    ("pi@kamen.local" . "/ssh:pi@kamen.local:")
                    ("/sshx:host:" . "/sshx:host:")))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (car case))))
        (should (equal (cdr case) (monk-connect-read-target)))))
    ;; the pipe command: nc first, socat second, the socket appended right
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name &rest _) (and (equal name "socat") "/usr/bin/socat"))))
      (should (equal '("socat" "-" "UNIX-CONNECT:/tmp/agent.sock")
                     (monk-connect-pipe-command nil "/tmp/agent.sock"))))
    (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) (and (equal name "nc") "/usr/bin/nc"))))
      (should (equal '("nc" "-U" "/tmp/agent.sock") (monk-connect-pipe-command nil "/tmp/agent.sock"))))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
      (should-error (monk-connect-pipe-command nil "/tmp/agent.sock") :type 'user-error))
    ;; the remote pid file: read through the prefix, pid checked there
    (monk-test-with-tmpdir dir
      (let ((pidfile (concat dir "agent.pid")))
        (with-temp-file pidfile
          (insert (monk-event-line '((pid . 4242) (socket . "/home/u/.local/share/monk/agent.sock")))))
        (cl-letf (((symbol-function 'expand-file-name)
                   (lambda (name &optional default)
                     (if (and default (equal default "/ssh:box.invalid:")) pidfile name)))
                  ((symbol-function 'process-file)
                   (lambda (program &rest args)
                     (should (equal program "kill"))
                     (should (member "4242" args))
                     0)))
          (should (equal "/home/u/.local/share/monk/agent.sock"
                         (monk-connect-remote-socket "/ssh:box.invalid:"))))
        ;; a dead pid there is no agent
        (cl-letf (((symbol-function 'expand-file-name)
                   (lambda (name &optional default)
                     (if (and default (equal default "/ssh:box.invalid:")) pidfile name)))
                  ((symbol-function 'process-file) (lambda (&rest _) 1)))
          (should-error (monk-connect-remote-socket "/ssh:box.invalid:") :type 'user-error))))))

(ert-deftest monk-test-history-migrates-under-open-connection ()
  "A schema version raised by a reload is applied to the connection already open."
  (monk-test-with-history
    (let ((db (monk-history-db)))
      ;; pretend the connection was migrated by older code: drop a column's worth of knowledge
      (setq monk-history--db-schema (1- monk-history-schema-version))
      (sqlite-execute db "CREATE TABLE IF NOT EXISTS probe (x INTEGER)")
      (let ((monk-history-schema (append monk-history-schema
                                         '("CREATE TABLE IF NOT EXISTS probe2 (y INTEGER)"))))
        ;; same version as before: nothing re-applied
        (setq monk-history--db-schema monk-history-schema-version)
        (monk-history-db)
        (should-not (sqlite-select db "SELECT name FROM sqlite_master WHERE name = 'probe2'"))
        ;; version moved on: the schema runs again on the open connection
        (let ((monk-history-schema-version (1+ monk-history-schema-version)))
          (monk-history-db)
          (should (sqlite-select db "SELECT name FROM sqlite_master WHERE name = 'probe2'"))
          (should (eql monk-history--db-schema monk-history-schema-version)))))
    ;; the real migration adds owner and scope to an old database
    (let ((db (monk-history-db)))
      (sqlite-execute db "ALTER TABLE runs RENAME TO runs_old")
      (sqlite-execute db "CREATE TABLE runs (id TEXT PRIMARY KEY, started TEXT NOT NULL, ended TEXT, dry_run INTEGER NOT NULL, hosts TEXT NOT NULL, policy TEXT, passes INTEGER, plan_id TEXT, ok INTEGER, kept INTEGER, repaired INTEGER, would_repair INTEGER, partial INTEGER, failed INTEGER, skipped INTEGER, unreachable INTEGER, flapping TEXT, reasons TEXT)")
      (setq monk-history--db-schema nil)
      (monk-history-db)
      (should (member "owner" (mapcar #'cadr (sqlite-select db "PRAGMA table_info(runs)"))))
      (should (member "scope" (mapcar #'cadr (sqlite-select db "PRAGMA table_info(results)")))))))

(ert-deftest monk-test-agent-reload-loads-new-libraries-and-starts-socket ()
  "A timed converge loads a library that did not exist at start, and serves the socket."
  (require 'monk-agent)
  (skip-unless (featurep 'make-network-process))
  (monk-test-with-tmpdir dir
    (let* ((process-environment (cons (concat monk-home-environment-variable "=" dir "home") process-environment))
           (monk-agent-policy-file nil)
           (monk-agent--server nil) (monk-agent--subscribers nil)
           (monk-log-level nil)
           (required nil)
           (hidden t))
      (unwind-protect
          (cl-letf (((symbol-function 'monk-stale-libraries) (lambda () nil))
                    ;; monk-connect looks absent until it is "loaded" once
                    ((symbol-function 'featurep)
                     (let ((real (symbol-function 'featurep)))
                       (lambda (f &rest r) (and (not (and hidden (eq f 'monk-connect))) (apply real f r)))))
                    ((symbol-function 'require)
                     (let ((real (symbol-function 'require)))
                       (lambda (f &rest r) (push f required) (when (eq f 'monk-connect) (setq hidden nil))
                         (apply real f r)))))
            (let ((note (monk-agent--reload-if-stale)))
              (should (memq 'monk-connect required))
              (should (string-match-p "loaded new monk-connect" note))
              (should (string-match-p "socket started" note))
              (should monk-agent--server)
              (should (file-exists-p (monk-agent-local-socket-path)))
              ;; a second pass changes nothing
              (should-not (monk-agent--reload-if-stale))))
        (monk-agent-stop-local)))))

(ert-deftest monk-test-agent-source-watch-and-poke ()
  "An edit under a source directory reloads and converges after the debounce; so does a poke."
  (require 'monk-agent)
  (monk-test-with-tmpdir dir
    (let* ((converges nil)
           (monk-agent-source-debounce 0.05)
           (monk-agent-policy-file (concat dir "policy.el"))
           (monk-agent--policy #'ignore)
           (monk-agent--source-descriptors nil)
           (monk-agent--source-timer nil)
           (monk-agent--converging nil) (monk-agent--converge-again nil)
           (monk-log-level nil))
      (with-temp-file monk-agent-policy-file (insert ";; -*- lexical-binding: t; -*-\n"))
      (cl-letf (((symbol-function 'monk-agent--full-converge-1)
                 (lambda (_policy timed) (push timed converges)))
                ((symbol-function 'monk-cli-print-line) #'ignore)
                ((symbol-function 'locate-library) (lambda (&rest _) (concat dir "lisp/monk.el"))))
        (make-directory (concat dir "lisp") t)
        (should (equal (list (file-truename (concat dir "lisp/")) (file-truename dir))
                       (monk-agent-source-directories)))
        ;; a symlinked tree resolves to the real one: that is where events come from
        (make-symbolic-link (concat dir "lisp") (concat dir "link"))
        (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) (concat dir "link/monk.el"))))
          (should (equal (file-truename (concat dir "lisp/")) (car (monk-agent-source-directories)))))
        ;; events are injected: delivery itself is the kernel's business
        (monk-agent--source-event (list 'd 'changed (concat dir "lisp/monk-sync.el")))
        (monk-agent--source-event (list 'd 'changed (concat dir "lisp/monk-ui.el")))
        (should monk-agent--source-timer)
        (should-not converges)
        (let ((deadline (+ (float-time) 2)))
          (while (and (null converges) (< (float-time) deadline)) (sit-for 0.02)))
        ;; two edits, one converge, timed
        (should (equal '(t) converges))
        ;; a non-.el file does nothing
        (monk-agent--source-event (list 'd 'changed (concat dir "lisp/notes.txt")))
        (should-not monk-agent--source-timer)
        ;; the fswatch filter feeds NUL-separated paths through the same handler
        (let ((proc (start-process "fake" nil "sleep" "5")))
          (unwind-protect
              (progn
                (monk-agent--source-fswatch-filter proc (concat dir "lisp/a.el\0" dir "lisp/b.txt\0" dir "lisp/c."))
                (should monk-agent--source-timer)
                (should (equal (concat dir "lisp/c.") (process-get proc 'monk-partial)))
                (cancel-timer monk-agent--source-timer) (setq monk-agent--source-timer nil))
            (delete-process proc)))
        ;; a poke
        (monk-agent--converge-now "test")
        (should (equal '(t t) converges))
        ;; a request during a converge runs once after it, not nested
        (setq converges nil)
        (cl-letf (((symbol-function 'monk-agent--full-converge-1)
                   (lambda (_policy timed)
                     (push timed converges)
                     (when (= 1 (length converges))
                       (monk-agent--full-converge #'ignore t)
                       (should (= 1 (length converges)))))))
          (monk-agent--full-converge #'ignore t)
          (should (= 2 (length converges))))
        ;; a poke during a drift run of the watch waits for that run's
        ;; end, which the watch hook serves; before it was lost until
        ;; the next timed converge
        (setq converges nil)
        (let ((monk--current-run 'drift-run)
              (monk-agent--run-origin "poke from test"))
          (monk-agent--full-converge #'ignore t)
          (should-not converges)
          (should (equal "poke from test" monk-agent--converge-again))
          ;; a second asker meanwhile joins the first, once
          (let ((monk-agent--run-origin "source edit"))
            (monk-agent--full-converge #'ignore t)
            (monk-agent--full-converge #'ignore t))
          (should (equal "poke from test + source edit" monk-agent--converge-again)))
        (monk-agent--watch-run-done 'drift nil)
        (should-not converges)
        ;; served with the asker's origin, not the ending run's
        (let ((monk-agent--run-origin "key g") (origins nil))
          (cl-letf (((symbol-function 'monk-agent--full-converge-1)
                     (lambda (_policy timed) (push (cons timed monk-agent--run-origin) origins))))
            (monk-agent--watch-run-done 'run nil))
          (should (equal '((t . "poke from test + source edit")) origins)))
        (should-not monk-agent--converge-again)))))

(ert-deftest monk-test-agent-refuses-a-second-agent ()
  "A second agent on one state directory refuses to start and names the
first: it would have taken the socket and the pid file from it.  A
pid file whose pid is not an Emacs (a number reused after a reboot)
is stale and removed; the agent's own pid is not another agent."
  (require 'monk-agent)
  (monk-test-with-tmpdir dir
    (let ((process-environment (cons (concat monk-home-environment-variable "=" dir) process-environment))
          (monk-log-level nil)
          (write (lambda (pid)
                   (with-temp-file (concat dir "agent.pid")
                     (insert (monk-event-line `((pid . ,pid) (socket . ,(concat dir "agent.sock"))
                                                (build . "x.1") (started . "t0"))))))))
      ;; no file: nothing to refuse
      (should-not (monk-agent--refuse-second-agent))
      ;; a live Emacs of another pid: refused, the message names it
      (funcall write 4242)
      (cl-letf (((symbol-function 'process-attributes)
                 (lambda (pid) (and (= pid 4242) '((comm . "Emacs") (args . "Emacs --batch -f monk-agent-main"))))))
        (let ((err (should-error (monk-agent--refuse-second-agent) :type 'monk-agent-error)))
          (should (string-match-p "pid 4242, build x.1, started t0" (cadr err)))
          (should (string-match-p "monk-connect" (cadr err)))))
      ;; the same pid, another program: stale, removed, not refused
      (cl-letf (((symbol-function 'process-attributes)
                 (lambda (pid) (and (= pid 4242) '((comm . "WindowServer") (args . "WindowServer"))))))
        (should-not (monk-agent--refuse-second-agent))
        (should-not (file-exists-p (concat dir "agent.pid"))))
      ;; our own pid: not another agent
      (funcall write (emacs-pid))
      (should-not (monk-agent--refuse-second-agent)))))

(ert-deftest monk-test-agent-poke-over-the-socket ()
  "`monk-agent-poke' sends `converge' to the pid file's socket; the agent
answers, closes the one-shot connection, and runs the timed path.
A batch agent waits in `accept-process-output', where a signal is
never seen, so the socket is the only way in.  No pid file: an error."
  (require 'monk-agent)
  (skip-unless (featurep 'make-network-process))
  (monk-test-with-tmpdir dir
    (let* ((socket (concat dir "agent.sock"))
           (converges nil)
           (monk-agent--policy #'ignore)
           (monk-agent--subscribers nil)
           (monk-agent--converging nil) (monk-agent--converge-again nil)
           (monk-log-level nil)
           (server (make-network-process :name "monk-test-agent" :server t :family 'local :service socket
                                         :noquery t :coding 'utf-8-unix
                                         :filter #'monk-agent--connection-filter)))
      (unwind-protect
          (cl-letf (((symbol-function 'monk-agent--full-converge-1)
                     (lambda (_policy timed) (push (cons timed monk-agent--run-origin) converges)))
                    ((symbol-function 'monk-cli-print-line) #'ignore)
                    ((symbol-function 'monk-agent-read-pid-file)
                     (lambda () `((pid . ,(emacs-pid)) (socket . ,socket) (host . "here")))))
            (let ((reply (monk-agent-poke)))
              (should (eq t (alist-get 'ok reply)))
              (should (equal "converge" (alist-get 'op reply))))
            (should (equal (list (cons t (format "poke from %s@%s" (user-login-name) (system-name)))) converges))
            ;; a bare request from a script: answered, then the agent hangs up
            (let ((client (make-network-process :name "monk-test-nc" :family 'local :service socket
                                                :noquery t :coding 'utf-8-unix
                                                :filter (lambda (_p _c) nil))))
              (process-send-string client (monk-event-line '((op . "converge") (client . "shell"))))
              (let ((deadline (+ (float-time) 3)))
                (while (and (process-live-p client) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (should-not (process-live-p client))
              (should (equal "poke from shell" (cdr (car converges))))
              (should (= 2 (length converges)))))
        (delete-process server))
      (cl-letf (((symbol-function 'monk-agent-read-pid-file) (lambda () nil)))
        (should-error (monk-agent-poke) :type 'user-error)))))

(ert-deftest monk-test-cli-keys-dispatch-and-terminal-guard ()
  "Keys from the terminal reader dispatch through the bindings: a bound key
runs its function, ? and h print the list, an unbound key is ignored, and
an error in a handler is printed and does not escape.  Off a terminal no
reader starts and nothing is left behind."
  (require 'monk-cli)
  ;; let*: the lambdas must close over HITS, which a parallel let has not bound yet
  (let* ((hits nil) (printed nil)
         (monk-cli--keys-bindings (list (list ?g (lambda () (push 'g hits)) "converge now")
                                        (list ?q (lambda () (push 'q hits)) "stop")
                                        (list ?e (lambda () (error "boom")) "explode"))))
    (cl-letf (((symbol-function 'monk-cli-print-line) (lambda (text) (push text printed))))
      (monk-cli--keys-filter nil "gxq")
      (should (equal '(g q) (reverse hits)))
      (should-not printed)
      ;; ? says "help" on every terminal, glyphs or not
      (let ((monk-cli--utf8 nil))
        (monk-cli--keys-filter nil "?")
        (should (equal "keys: `g' converge now; `q' stop; `e' explode; `?' help" (car printed))))
      (let ((monk-cli--utf8 t))
        (monk-cli--keys-filter nil "h")
        (should (equal "keys: `g' converge now; `q' stop; `e' explode; `?' help" (car printed))))
      (should (= 2 (length printed)))
      ;; a caller's label replaces the default "keys"
      (let ((monk-cli--keys-label "demo keys"))
        (monk-cli--keys-filter nil "?")
        (should (string-prefix-p "demo keys: `g' " (car printed))))
      (should (= 3 (length printed)))
      (monk-cli--keys-filter nil "e")
      (should (string-match-p "\\`key `e': boom" (car printed)))
      ;; two keys in one chunk, as a fast typist or a paste delivers them
      (setq hits nil)
      (monk-cli--keys-filter nil "gg")
      (should (equal '(g g) hits))))
  ;; batch tests have no terminal on stderr: no reader, no stty, no hook
  (let ((monk-cli--keys-process nil) (monk-cli--keys-device nil) (monk-cli--keys-bindings nil)
        (stty-calls nil))
    (cl-letf (((symbol-function 'monk-cli-stderr-tty-p) (lambda () nil))
              ((symbol-function 'monk-cli--keys-stty) (lambda (&rest args) (push args stty-calls) t)))
      (should-not (monk-cli-keys-start (list (list ?g #'ignore "x"))))
      (should-not monk-cli--keys-process)
      (should-not stty-calls)
      (should-not (memq #'monk-cli-keys-stop kill-emacs-hook)))))

(ert-deftest monk-test-cli-stderr-device-prefers-the-kernel-name ()
  "The terminal device comes from the process's ttname attribute, so a
macOS /dev/fd/2 that is not a symlink (a child opening it would get its
own stderr) is never handed to the reader; Linux's pts0 spelling maps to
/dev/pts/0; with no name and no symlink the answer is nil and the
agent's banner says why."
  (require 'monk-cli)
  (monk-test-with-tmpdir dir
    (let ((pts (concat dir "pts/")) (ttys (concat dir "ttys003")))
      (make-directory pts) (with-temp-file (concat pts "0") nil) (with-temp-file ttys nil)
      (cl-letf (((symbol-function 'monk-cli-stderr-tty-p) (lambda () t))
                ((symbol-function 'file-truename) (lambda (f) (if (equal f "/dev/fd/2") "/dev/fd/2" f))))
        ;; macOS: devname gives a bare name under /dev; here the fake lives under DIR
        (cl-letf (((symbol-function 'process-attributes) (lambda (_pid) (list (cons 'ttname ttys)))))
          (should (equal ttys (monk-cli-stderr-device))))
        ;; Linux: procfs spells /dev/pts/0 as /dev/pts0; the slash form is what exists
        (cl-letf (((symbol-function 'process-attributes) (lambda (_pid) '((ttname . "/dev/pts0"))))
                  ((symbol-function 'file-exists-p)
                   (lambda (f) (or (equal f "/dev/fd/2") (equal f "/dev/pts/0")))))
          (should (equal "/dev/pts/0" (monk-cli-stderr-device))))
        ;; nothing usable: nil, and the reader says so instead of failing quietly
        (cl-letf (((symbol-function 'process-attributes) (lambda (_pid) '((ttname . "")))))
          (should-not (monk-cli-stderr-device))
          (should-not (monk-cli-keys-start (list (list ?g #'ignore "x"))))
          (should (equal "no terminal device found for standard error" monk-cli--keys-failure)))))))

(ert-deftest monk-test-cli-keys-reader-restores-the-terminal ()
  "With a readable device the reader runs `cat' on it in raw mode, feeds its
bytes to the filter, and `monk-cli-keys-stop' puts the device back to sane
and drops the exit hook.  A FIFO stands in for the terminal."
  (require 'monk-cli)
  (skip-unless (executable-find "mkfifo"))
  (monk-test-with-tmpdir dir
    (let* ((fifo (concat dir "tty"))
           (hits nil) (stty-calls nil)
           (monk-cli--keys-process nil) (monk-cli--keys-device nil) (monk-cli--keys-bindings nil))
      (should (= 0 (call-process "mkfifo" nil nil nil fifo)))
      ;; a writer must hold the FIFO open or cat sees EOF at once
      (let ((writer (start-process "writer" nil "sh" "-c" (format "sleep 0.3; printf g > %s; sleep 5" fifo))))
        (unwind-protect
            (cl-letf (((symbol-function 'monk-cli-stderr-device) (lambda () fifo))
                      ((symbol-function 'monk-cli--keys-stty)
                       (lambda (device mode) (push (cons device mode) stty-calls) t)))
              (should (monk-cli-keys-start (list (list ?g (lambda () (push 'g hits)) "converge now"))))
              (should (equal (list (cons fifo "-icanon -echo min 1")) stty-calls))
              (should (memq #'monk-cli-keys-stop kill-emacs-hook))
              (let ((deadline (+ (float-time) 3)))
                (while (and (null hits) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (should (equal '(g) hits))
              (monk-cli-keys-stop)
              (should (equal (cons fifo "sane") (car stty-calls)))
              (should-not monk-cli--keys-process)
              (should-not monk-cli--keys-device)
              (should-not (memq #'monk-cli-keys-stop kill-emacs-hook)))
          (delete-process writer))))))

(ert-deftest monk-test-agent-terminal-keys ()
  "The agent's g converges with origin \"key g\" (queued during a run), q stops
the loop, and no reader is started off a terminal or when the option is off."
  (require 'monk-agent)
  (let* ((converges nil) (printed nil) (origins nil)
         (monk-agent--policy #'ignore)
         (monk-agent--running t)
         (monk-agent--converging nil) (monk-agent--converge-again nil)
         (monk-agent-terminal-keys t)
         (monk-cli--tty nil)
         ;; the agent's own keys first; a loaded monk-dev would add its own
         (monk-agent-key-binding-functions nil)
         (monk-log-level nil))
    (cl-letf (((symbol-function 'monk-agent--full-converge-1)
               (lambda (_policy timed) (push monk-agent--run-origin origins) (push timed converges)))
              ((symbol-function 'monk-cli-print-line) (lambda (text) (push text printed))))
      (should (equal '(?g ?p ?P ?q) (mapcar #'car (monk-agent-key-bindings))))
      ;; g: a timed converge (reload first), tagged with the key
      (funcall (nth 1 (assq ?g (monk-agent-key-bindings))))
      (should (equal '(t) converges))
      (should (equal '("key g") origins))
      (should (string-match-p "`g': converging now" (car printed)))
      ;; g during a run: queued, served after
      (setq converges nil printed nil)
      (let ((monk-agent--converging t))
        (funcall (nth 1 (assq ?g (monk-agent-key-bindings))))
        (should-not converges)
        (should monk-agent--converge-again)
        (should (string-match-p "queued" (car printed))))
      ;; q: the loop flag drops; during a run the line says the stop waits
      (setq printed nil)
      (let ((monk-agent--converging t) (monk-agent--running t))
        (funcall (nth 1 (assq ?q (monk-agent-key-bindings))))
        (should-not monk-agent--running)
        (should (string-match-p "`q': stopping after this run; `C-c' interrupts it now" (car printed))))
      (setq printed nil monk-agent--running t)
      (funcall (nth 1 (assq ?q (monk-agent-key-bindings))))
      (should-not monk-agent--running)
      (should (string-match-p "`q': stopping\\'" (car printed)))
      ;; the help line starts with the agent's label and ends with the
      ;; C-c note it passes along; words off UTF-8, glyphs on it
      (let* ((monk-cli--utf8 nil)
             (monk-cli--keys-bindings (monk-agent-key-bindings))
             (monk-cli--keys-note (monk-agent-keys-note))
             (monk-cli--keys-label monk-agent-keys-label))
        ;; the words do not fit 80 columns: the line breaks before an
        ;; item, the rest indented under the first key
        (should (equal (concat "autopilot keys: `g' converge now; `p' pending updates; `P' upgrade\n"
                               "                `q' stop after this run; `?' help; `C-c' interrupts now")
                       (monk-cli-keys-help)))
        (should (seq-every-p (lambda (l) (<= (string-width l) monk-cli-keys-help-width))
                             (monk-cli-keys-help-lines))))
      (let* ((monk-cli--utf8 t)
             (monk-cli--keys-bindings (monk-agent-key-bindings))
             (monk-cli--keys-note (monk-agent-keys-note))
             (monk-cli--keys-label monk-agent-keys-label))
        ;; glyphs are two columns wide: 85 in all, so the note moves down
        (should (equal (concat "autopilot keys: `g' 🔄; `p' pending 📦; `P' upgrade; `q' 🛑 after; `?' help\n"
                               "                `C-c' 🛑 now")
                       (monk-cli-keys-help))))
      ;; a library's keys come after the agent's own and before q
      (let ((monk-agent-key-binding-functions
             (list (lambda () (list (list ?d #'ignore "push summary") (list ?U #'ignore "push"))))))
        (should (equal '(?g ?p ?P ?d ?U ?q) (mapcar #'car (monk-agent-key-bindings))))
        (let* ((monk-cli--utf8 nil)
               (monk-cli--keys-bindings (monk-agent-key-bindings))
               (monk-cli--keys-note (monk-agent-keys-note))
               (monk-cli--keys-label monk-agent-keys-label))
          (should (string-match-p "`P' upgrade\n +`d' push summary; `U' push; `q' stop after this run; "
                                  (monk-cli-keys-help)))))
      ;; monk-dev brings d, D, P and C-p when it is loaded; a control key
      ;; is named as Emacs names it
      (progn (require 'monk-dev)
             (let ((monk-agent-key-binding-functions (list #'monk-dev-agent-key-bindings)))
               (should (equal '(?g ?p ?P ?d ?D ?U ?\C-p ?q) (mapcar #'car (monk-agent-key-bindings))))
               (let* ((monk-cli--utf8 t)
                      (monk-cli--keys-bindings (monk-agent-key-bindings))
                      (monk-cli--keys-note (monk-agent-keys-note))
                      (monk-cli--keys-label monk-agent-keys-label))
                 (should (string-match-p "`C-p' magit" (monk-cli-keys-help)))
                 (should-not (string-match-p "\x10" (monk-cli-keys-help)))
                 (should (= 2 (length (monk-cli-keys-help-lines)))))))
      ;; the start hands the label to the reader with the bindings and the note
      (let ((started nil) (monk-cli--tty t))
        (cl-letf (((symbol-function 'monk-cli-keys-start)
                   (lambda (&rest args) (setq started args) 'reader)))
          (should (eq 'reader (monk-agent--keys-start)))
          (should (equal (list (monk-agent-keys-note) monk-agent-keys-label) (cdr started)))))
      ;; no terminal, or keys off: nothing starts
      (cl-letf (((symbol-function 'monk-cli-keys-start) (lambda (&rest _) (error "must not start"))))
        (should-not (monk-agent--keys-start))
        (let ((monk-cli--tty t) (monk-agent-terminal-keys nil))
          (should-not (monk-agent--keys-start)))))))

(ert-deftest monk-test-watch-repath-follows-retargeted-symlink ()
  "When a watched path's symlink is retargeted, the repath tick restarts the watch on the new place."
  (monk-test-with-tmpdir dir
    (make-directory (concat dir "a") t)
    (make-directory (concat dir "b") t)
    (make-symbolic-link (concat dir "a") (concat dir "cur"))
    (let ((monk-log-level nil)
          (monk-watch-repath-interval 3600)   ; the tick is called by hand
          (monk-report-function #'ignore)
          (m (monk-test-machine)))
      (unwind-protect
          (cl-letf (((symbol-function 'file-notify-add-watch) (lambda (&rest _) (cl-gensym "desc")))
                    ((symbol-function 'file-notify-rm-watch) #'ignore)
                    ((symbol-function 'file-notify-valid-p) (lambda (_) t))
                    ((symbol-value 'file-notify--library) 'test)
                    ((symbol-value 'monk-watch--delivery) 'yes)
                    ((symbol-value 'noninteractive) nil))
            (monk-watch-start m (lambda (_m) (monk-file (concat dir "cur/f") :content "x")))
            (let ((first monk-watch--current)
                  (sig (monk-watch-path-signature monk-watch--current)))
              (should (equal (list (concat dir "a/f")) sig))
              (should (monk-watch-repath-timer first))
              (setf (monk-watch-runs first) 3)
              ;; nothing moved: the same watch stays
              (monk-watch--repath)
              (should (eq first monk-watch--current))
              ;; retarget: a tick notices and restarts, counters carried
              (delete-file (concat dir "cur"))
              (make-symbolic-link (concat dir "b") (concat dir "cur"))
              (monk-watch--repath)
              (should-not (eq first monk-watch--current))
              (should (equal (list (concat dir "b/f")) (monk-watch-path-signature monk-watch--current)))
              (should (= 3 (monk-watch-runs monk-watch--current)))
              (should (monk-watch--nodes-for-file monk-watch--current (concat dir "b/f")))
              (should-not (monk-watch--nodes-for-file monk-watch--current (concat dir "a/f")))
              (with-current-buffer monk-watch-log-buffer-name
                (should (string-match-p "paths moved" (buffer-string))))))
        (monk-watch-stop)))))

(ert-deftest monk-test-watch-link-event-repaths-at-once ()
  "An event on an owned symlink arms a short repath; the watch follows a
retarget within `monk-watch-repath-soon-delay', not at the next tick.
When a run is on, the repath is retried shortly after instead."
  (monk-test-with-tmpdir dir
    (make-directory (concat dir "a") t)
    (make-directory (concat dir "b") t)
    (with-temp-file (concat dir "a/f") (insert "x"))
    (with-temp-file (concat dir "b/f") (insert "y"))
    (make-symbolic-link (concat dir "a/f") (concat dir "link"))
    (let ((monk-log-level nil)
          (monk-watch-repath-interval 3600)
          (monk-report-function #'ignore)
          (m (monk-test-machine)))
      (unwind-protect
          (cl-letf (((symbol-function 'file-notify-add-watch) (lambda (&rest _) (cl-gensym "desc")))
                    ((symbol-function 'file-notify-rm-watch) #'ignore)
                    ((symbol-function 'file-notify-valid-p) (lambda (_) t))
                    ((symbol-value 'file-notify--library) 'test)
                    ((symbol-value 'monk-watch--delivery) 'yes)
                    ((symbol-value 'noninteractive) nil))
            (monk-watch-start m (lambda (_m) (monk-symlink (concat dir "link") (concat dir "a/f"))))
            (let ((first monk-watch--current))
              (should (member (concat dir "a/f") (monk-watch-path-signature first)))
              ;; retarget the link, then the kernel reports the link path
              (delete-file (concat dir "link"))
              (make-symbolic-link (concat dir "b/f") (concat dir "link"))
              (monk-watch--on-event (list nil 'changed (concat dir "link")))
              (should (monk-watch-repath-soon-timer first))
              ;; before the short delay nothing moved yet
              (should (eq first monk-watch--current))
              (let ((deadline (+ (float-time) 3)))
                (while (and (eq first monk-watch--current) (< (float-time) deadline))
                  (accept-process-output nil 0.1)))
              (should-not (eq first monk-watch--current))
              ;; the new target is owned now; a/f stays because the
              ;; symlink resource declares it as the wanted target
              (should (member (concat dir "b/f") (monk-watch-path-signature monk-watch--current)))
              (should-not (member (concat dir "b/f") (monk-watch-path-signature first))))
            ;; during a run the repath defers itself, then runs after
            (let ((w monk-watch--current)
                  (monk-watch--running t))
              (monk-watch--repath)
              (should (monk-watch-repath-soon-timer w))
              (should (eq w monk-watch--current)))
            ;; an event on a plain file arms nothing
            (let ((w monk-watch--current))
              (cancel-timer (monk-watch-repath-soon-timer w))
              (setf (monk-watch-repath-soon-timer w) nil)
              (monk-watch--on-event (list nil 'changed (concat dir "b/f")))
              (should-not (monk-watch-repath-soon-timer w))))
        (monk-watch-stop)))))

(ert-deftest monk-test-agent-source-repath ()
  "The source watch re-resolves its directories and restarts when the symlink moved."
  (require 'monk-agent)
  (monk-test-with-tmpdir dir
    (make-directory (concat dir "v1") t)
    (make-directory (concat dir "v2") t)
    (make-symbolic-link (concat dir "v1") (concat dir "monk"))
    (let ((monk-agent-policy-file nil)
          (monk-agent--source-dirs nil)
          (monk-agent--source-repath-timer nil)
          (monk-watch-repath-interval 3600)
          (starts 0)
          (monk-log-level nil))
      (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) (concat dir "monk/monk.el")))
                ((symbol-function 'monk-cli-print-line) #'ignore)
                ((symbol-function 'monk-agent-source-watch-start)
                 (lambda () (cl-incf starts) (setq monk-agent--source-dirs (monk-agent-source-directories)) 'fake)))
        (monk-agent-source-watch-start)
        (should (equal (list (file-truename (concat dir "v1/"))) monk-agent--source-dirs))
        (monk-agent--source-repath)
        (should (= 1 starts))
        (delete-file (concat dir "monk"))
        (make-symbolic-link (concat dir "v2") (concat dir "monk"))
        (monk-agent--source-repath)
        (should (= 2 starts))
        (should (equal (list (file-truename (concat dir "v2/"))) monk-agent--source-dirs))))))

;;;; Pending updates

(ert-deftest monk-test-package-updates-parsers ()
  "brew outdated --verbose and the apt simulation give names with both versions."
  (should (equal '(("ffmpeg" . "7.1 -> 7.1.1") ("node" . "23.1.0, 23.1.1 -> 23.2.0")
                   ("ghostty" . "1.1.0 -> 1.1.2") ("odd" . nil))
                 (monk-brew-parse-outdated
                  "ffmpeg (7.1) < 7.1.1\nnode (23.1.0, 23.1.1) < 23.2.0\nghostty (1.1.0) != 1.1.2\nodd line here\n\n")))
  (should (equal '(("libfoo" . "1.2-1 -> 1.2-2") ("newdep" . "-> 0.9"))
                 (monk-apt-parse-upgrade-simulation
                  (concat "Reading package lists...\n"
                          "Inst libfoo [1.2-1] (1.2-2 Debian:12.5/stable [arm64])\n"
                          "Inst newdep (0.9 Debian:stable [all])\n"
                          "Conf libfoo (1.2-2 Debian:12.5/stable [arm64])\n"))))
  (should (equal "-> 2" (monk-package-version-detail nil "2")))
  (should (equal "1 -> 2" (monk-package-version-detail "1" "2")))
  (should (equal '("libfoo" "newdep")
                 (cl-letf (((symbol-function 'monk-exec)
                            (lambda (&rest _) (monk-exec-create :exit-code 0 :output "Inst libfoo [1] (2 x)\nInst newdep (3 y)\n"))))
                   (monk-package-outdated-names (monk-apt-resource :name "a" :packages nil) (monk-test-machine))))))

(ert-deftest monk-test-updates-collected-after-a-full-converge ()
  "A full apply asks each manager a resource drove what it could upgrade.
Held and excluded names are left out, the run carries the groups and
the count, the summary line shows it, the upgrade command is the
resource's own as a terminal line.  A dry run and a partial run do
not look."
  (let* ((m (monk-test-machine)) (monk-log-level nil) (calls nil)
         (monk-updates-exclude '("\\`emacs-plus@"))
         (monk-updates-emacs nil)
         (installed (concat "{\"formulae\":[{\"name\":\"jq\",\"full_name\":\"jq\",\"aliases\":[],\"oldnames\":[]},"
                            "{\"name\":\"ffmpeg\",\"full_name\":\"ffmpeg\",\"aliases\":[],\"oldnames\":[]},"
                            "{\"name\":\"node\",\"full_name\":\"node\",\"aliases\":[],\"oldnames\":[]}],\"casks\":[]}")))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (let ((plain (seq-take-while #'stringp args)))
                   (push (cons program plain) calls)
                   (pcase (cons program plain)
                     (`("brew" "info" "--json=v2" "--installed") (monk-exec-create :exit-code 0 :output installed))
                     (`("brew" "outdated" "--verbose" "--formula")
                      (monk-exec-create :exit-code 0 :output "ffmpeg (7.1) < 7.1.1\nnode (23.1.0) < 23.2.0\nemacs-plus@32 (32.0.50) < 32.0.51\npinned-one (1) < 2\n"))
                     (`("brew" "list" "--pinned") (monk-exec-create :exit-code 0 :output "pinned-one\n"))
                     (_ (monk-exec-create :exit-code 0 :output ""))))))
              ((symbol-function 'monk-network-connect-p) (lambda (&rest _) t))
              ((symbol-function 'monk-network-up-p) (lambda () t))
              ((symbol-function 'monk-network-resolve-p) (lambda (_host) t)))
      (let* ((run (monk-converge m (lambda (_m) (monk-brew "set" '("jq" "ffmpeg" "node") :classes nil)) :passes 1))
             (groups (monk-run-pending-updates run)))
        (should (eq 'kept (monk-test-status run "set")))
        (should (monk-run-pending-updates-checked-p run))
        (should (= 1 (length groups)))
        (should (equal "brew" (monk-update-group-label (car groups))))
        (should (equal '(("ffmpeg" . "7.1 -> 7.1.1") ("node" . "23.1.0 -> 23.2.0"))
                       (monk-update-group-entries (car groups))))
        (should (equal '("ffmpeg" "node") (monk-update-group-managed (car groups))))
        (should (= 2 (monk-run-pending-updates-count run)))
        (should (string-match-p "updates: 2" (monk-cli-summary-line run)))
        (should (equal "env HOMEBREW_NO_AUTO_UPDATE\\=1 brew upgrade ffmpeg node"
                       (monk-updates-upgrade-command (car groups))))
        ;; one question per manager, whatever the number of resources
        (should (= 1 (seq-count (lambda (c) (equal c '("brew" "outdated" "--verbose" "--formula"))) calls)))
        (let ((lines (monk-updates-lines groups)))
          (should (equal "2 pending updates, 2 in the policy (*)" (car lines)))
          (should (equal "  testbox  brew    2  ffmpeg* 7.1 -> 7.1.1, node* 23.1.0 -> 23.2.0" (cadr lines))))
        (should (equal '("no pending updates") (monk-updates-lines nil))))
      ;; the list is the manager's, over everything installed; the
      ;; policy's packages are marked, first on the line and through
      ;; the emphasis; a set that wants its packages absent marks none
      (setq calls nil)
      (let* ((run (monk-converge m (lambda (_m)
                                     (monk-brew "set" '("jq" "node") :classes nil)
                                     (monk-brew "gone" '("ffmpeg") :state 'absent :classes nil))
                                :passes 1))
             (groups (monk-run-pending-updates run)))
        (should (equal '(("ffmpeg" . "7.1 -> 7.1.1") ("node" . "23.1.0 -> 23.2.0"))
                       (monk-update-group-entries (car groups))))
        (should (equal '("node") (monk-update-group-managed (car groups))))
        (should (= 2 (monk-run-pending-updates-count run)))
        (let ((lines (monk-updates-lines groups nil (lambda (text) (concat "<" text ">")))))
          (should (equal "2 pending updates, 1 in the policy (*)" (car lines)))
          (should (equal "  testbox  brew    2  <node* 23.1.0 -> 23.2.0>, ffmpeg 7.1 -> 7.1.1" (cadr lines))))
        (should (equal "env HOMEBREW_NO_AUTO_UPDATE\\=1 brew upgrade ffmpeg node"
                       (monk-updates-upgrade-command (car groups)))))
      ;; no set at all: the manager's list, nothing marked
      (setq calls nil)
      (let* ((run (monk-converge m (lambda (_m) (monk-brew "gone" '("jq") :state 'absent :classes nil)) :passes 1))
             (groups (monk-run-pending-updates run)))
        (should (= 2 (monk-run-pending-updates-count run)))
        (should-not (monk-update-group-managed (car groups)))
        (should (equal "2 pending updates, none in the policy (*)" (car (monk-updates-lines groups)))))
      ;; a dry run does not look
      (setq calls nil)
      (let ((run (monk-converge m (lambda (_m) (monk-brew "set" '("jq") :classes nil)) :passes 1 :dry-run t)))
        (should-not (monk-run-pending-updates-checked-p run))
        (should (= 0 (monk-run-pending-updates-count run)))
        (should-not (string-match-p "updates:" (monk-cli-summary-line run)))
        (should-not (seq-find (lambda (c) (equal (cadr c) "outdated")) calls)))
      ;; nor a partial run
      (setq calls nil)
      (let ((run (monk-orchestrate (list m) (lambda (_m)
                                              (monk-brew "set" '("jq") :classes nil)
                                              (monk-brew "other" '("rg") :classes nil))
                                   :passes 1 :only (list (cons "testbox" "set")))))
        (should-not (monk-run-pending-updates-checked-p run))
        (should-not (seq-find (lambda (c) (equal (cadr c) "outdated")) calls))))))

(ert-deftest monk-test-updates-reload-drops-the-look-and-the-snapshot ()
  "A load of monk-updates.el drops the last look, and the agent's reload
drops its snapshot when monk-updates was among the stale files: both
hold group structs of the old definition, and a slot added since is
out of range on them.  The run after the reload looks anew."
  (require 'monk-agent)
  (let ((old-shape (record 'monk-update-group (monk-test-machine) "brew" '(("jq" . "1 -> 2")) #'ignore)))
    ;; the shape before `key' and `managed': marking it is the live error
    (should-error (monk-updates-mark-managed (list old-shape) nil) :type 'args-out-of-range)
    (let ((monk-updates--last (cons (current-time) (list old-shape))))
      (load (locate-library "monk-updates.el") nil t)
      (should-not monk-updates--last))
    (let ((monk-agent--updates (cons (current-time) (list old-shape)))
          (monk-agent-policy-file nil)
          (monk-agent-source-watch nil)
          (monk-agent--server t)
          (monk-log-level nil))
      (cl-letf (((symbol-function 'monk-stale-libraries) (lambda () '((monk-updates . 3))))
                ((symbol-function 'monk-reload) (lambda (&rest _) nil))
                ((symbol-function 'monk-agent--load-new-libraries) (lambda () nil)))
        (should (string-match-p "reloaded monk-updates" (monk-agent--reload-if-stale)))
        (should-not monk-agent--updates)
        ;; another file: the snapshot stays
        (setq monk-agent--updates (cons (current-time) nil))
        (cl-letf (((symbol-function 'monk-stale-libraries) (lambda () '((monk-sync . 3)))))
          (monk-agent--reload-if-stale)
          (should monk-agent--updates))))))

(ert-deftest monk-test-updates-look-reused-within-the-interval ()
  "Within `monk-updates-interval' a full run reuses the last look: the
managers are not asked, the run still carries the groups.  A run that
repaired a package resource looks again, and so does the run after
`monk-updates-forget'.  The look itself is bounded on the child Emacs."
  (let* ((m (monk-test-machine)) (monk-log-level nil) (calls nil)
         (monk-updates-emacs nil)
         (monk-updates-interval 86400)
         (monk-updates--last nil)
         (installed (concat "{\"formulae\":[{\"name\":\"jq\",\"full_name\":\"jq\",\"aliases\":[],\"oldnames\":[]},"
                            "{\"name\":\"node\",\"full_name\":\"node\",\"aliases\":[],\"oldnames\":[]}],\"casks\":[]}"))
         (outdated (lambda () (seq-count (lambda (c) (equal c '("brew" "outdated" "--verbose" "--formula"))) calls))))
    (cl-letf (((symbol-function 'monk-exec)
               (lambda (_m program &rest args)
                 (let ((plain (seq-take-while #'stringp args)))
                   (push (cons program plain) calls)
                   (pcase (cons program plain)
                     (`("brew" "info" "--json=v2" "--installed") (monk-exec-create :exit-code 0 :output installed))
                     (`("brew" "outdated" "--verbose" "--formula")
                      (monk-exec-create :exit-code 0 :output "node (23.1.0) < 23.2.0\n"))
                     (_ (monk-exec-create :exit-code 0 :output ""))))))
              ((symbol-function 'monk-network-connect-p) (lambda (&rest _) t))
              ((symbol-function 'monk-network-up-p) (lambda () t))
              ((symbol-function 'monk-network-resolve-p) (lambda (_host) t)))
      (let ((policy (lambda (_m) (monk-brew "set" '("jq" "node") :classes nil))))
        ;; the first full run looks
        (let ((run (monk-converge m policy :passes 1)))
          (should (= 1 (monk-run-pending-updates-count run)))
          (should (= 1 (funcall outdated))))
        ;; the second reuses: no question, the same answer
        (let ((run (monk-converge m policy :passes 1)))
          (should (monk-run-pending-updates-checked-p run))
          (should (= 1 (monk-run-pending-updates-count run)))
          (should (equal '("node") (monk-update-group-managed (car (monk-run-pending-updates run)))))
          (should (= 1 (funcall outdated))))
        ;; an edited set: the reused answer, the marks of the policy as it is now
        (let ((run (monk-converge m (lambda (_m) (monk-brew "set" '("jq") :classes nil)) :passes 1)))
          (should (= 1 (monk-run-pending-updates-count run)))
          (should-not (monk-update-group-managed (car (monk-run-pending-updates run))))
          (should (= 1 (funcall outdated))))
        ;; node removed by hand since the look: the reused answer loses
        ;; it from the installed names the set's check read, no question
        (let ((kept installed))
          (setq installed "{\"formulae\":[{\"name\":\"jq\",\"full_name\":\"jq\",\"aliases\":[],\"oldnames\":[]}],\"casks\":[]}")
          (let ((run (monk-converge m (lambda (_m) (monk-brew "set" '("jq") :classes nil)) :passes 1)))
            (should (monk-run-pending-updates-checked-p run))
            (should (= 0 (monk-run-pending-updates-count run)))
            (should-not (monk-run-pending-updates run))
            (should-not (cdr monk-updates--last))
            (should (= 1 (funcall outdated))))
          (setq installed kept))
        ;; a package resource that repaired: a fresh look
        (let ((run (monk-converge m (lambda (_m) (monk-brew "more" '("jq" "node" "rg") :classes nil)) :passes 1)))
          (should (eq 'repaired (monk-test-status run "more")))
          (should (= 2 (funcall outdated))))
        ;; forgotten: a fresh look
        (monk-updates-forget)
        (monk-converge m policy :passes 1)
        (should (= 3 (funcall outdated)))
        ;; and not again right after
        (monk-converge m policy :passes 1)
        (should (= 3 (funcall outdated)))))))

(ert-deftest monk-test-status-file-written-after-a-full-converge ()
  "A full apply writes `monk-status-file': the pending update groups,
the checkouts that need a hand, the fail count.  Atomic, 0600.  A dry
run leaves the file alone.  A checkout that was kept is not listed; a
deferred one carries behind, ahead and the dirty files."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine)) (monk-log-level nil)
           (monk-status-file (concat dir "status.json"))
           (monk-updates-exclude nil)
           (monk-updates-emacs nil)
           (installed (concat "{\"formulae\":[{\"name\":\"jq\",\"full_name\":\"jq\",\"aliases\":[],\"oldnames\":[]},"
                            "{\"name\":\"ffmpeg\",\"full_name\":\"ffmpeg\",\"aliases\":[],\"oldnames\":[]},"
                            "{\"name\":\"node\",\"full_name\":\"node\",\"aliases\":[],\"oldnames\":[]}],\"casks\":[]}")))
      (cl-letf (((symbol-function 'monk-exec)
                 (lambda (_m program &rest args)
                   (pcase (cons program (seq-take-while #'stringp args))
                     (`("brew" "info" "--json=v2" "--installed") (monk-exec-create :exit-code 0 :output installed))
                     (`("brew" "outdated" "--verbose" "--formula")
                      (monk-exec-create :exit-code 0 :output "ffmpeg (7.1) < 7.1.1\nnode (23.1.0) < 23.2.0\n"))
                     (`("brew" "list" "--pinned") (monk-exec-create :exit-code 0 :output ""))
                     (_ (monk-exec-create :exit-code 0 :output "")))))
                ((symbol-function 'monk-network-connect-p) (lambda (&rest _) t))
                ((symbol-function 'monk-network-up-p) (lambda () t))
                ((symbol-function 'monk-network-resolve-p) (lambda (_host) t)))
        ;; the hook path: a real converge writes the file
        (monk-converge m (lambda (_m) (monk-brew "set" '("jq" "ffmpeg" "node") :classes nil)) :passes 1)
        (should (file-exists-p monk-status-file))
        (should (= #o600 (file-modes monk-status-file)))
        (should-not (file-exists-p (concat monk-status-file ".tmp")))
        (let ((status (monk-status-file-read)))
          ;; host is the box that wrote the file, not a run machine's label
          (should (equal (system-name) (alist-get 'host status)))
          (should (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}T" (alist-get 'time status)))
          (should (= 0 (alist-get 'failed status)))
          (should (= 2 (alist-get 'updates_count status)))
          (should (eq t (alist-get 'updates_checked status)))
          (should (equal '((machine . "testbox") (label . "brew") (names "ffmpeg" "node") (managed "ffmpeg" "node"))
                         (car (alist-get 'updates status))))
          (should (null (alist-get 'checkouts status))))
        ;; a dry run does not touch it
        (let ((before (file-attribute-modification-time (file-attributes monk-status-file))))
          (sleep-for 0.05)
          (monk-converge m (lambda (_m) (monk-brew "set" '("jq") :classes nil)) :passes 1 :dry-run t)
          (should (time-equal-p before (file-attribute-modification-time (file-attributes monk-status-file))))))
      ;; the checkout part, from results as `monk-checkout' leaves them
      (let* ((kept (monk-node-create
                    :machine m :resource nil
                    :result (monk-result-create :machine "testbox" :name "~/src/fine" :type "checkout" :status 'kept)))
             (deferred (monk-node-create
                        :machine m :resource nil
                        :result (monk-result-create :machine "testbox" :name "~/src/monk" :type "checkout" :status 'deferred
                                                    :changes '(:behind "a1b2c3d" :dirty ("lisp/monk.el") :ahead 2)
                                                    :comment "dirty: lisp/monk.el")))
             (pulled (monk-node-create
                      :machine m :resource nil
                      :result (monk-result-create :machine "testbox" :name "~/src/efrit" :type "checkout" :status 'repaired
                                                  :changes '(:behind "f00ba7"))))
             (other (monk-node-create
                     :machine m :resource nil
                     :result (monk-result-create :machine "testbox" :name "~/.zshrc" :type "symlink" :status 'repaired)))
             (checkouts (append (monk-status-file--checkouts (list kept deferred pulled other)) nil)))
        (should (= 2 (length checkouts)))
        (should (equal '((machine . "testbox") (path . "~/src/monk") (status . "deferred")
                         (behind . "a1b2c3d") (ahead . 2) (dirty . ["lisp/monk.el"])
                         (comment . "dirty: lisp/monk.el"))
                       (car checkouts)))
        (should (equal '((machine . "testbox") (path . "~/src/efrit") (status . "repaired") (behind . "f00ba7"))
                       (cadr checkouts)))))))

(ert-deftest monk-test-updates-terminal-command-reaches-a-remote-machine ()
  "A remote group's command is wrapped in ssh -t with the machine's user and port;
sudo and the environment come before the manager's own line."
  (let ((remote (monk-machine :name "pi" :address "pi.example" :user "admin" :port 2222))
        (local (monk-test-machine)))
    (should (equal "sudo apt-get install --only-upgrade -y -q a b" (monk-updates-terminal-command local "sudo apt-get install --only-upgrade -y -q a b")))
    (should (equal "ssh -t -p 2222 admin\\@pi.example -- sudo\\ apt-get\\ install\\ a"
                   (monk-updates-terminal-command remote "sudo apt-get install a")))
    (should (equal "sudo env DEBIAN_FRONTEND\\=noninteractive apt-get install --only-upgrade -y -q a b"
                   (monk-updates-package-command (monk-apt-resource :name "x" :packages nil) local '("a" "b"))))
    (let ((monk-updates-exclude '("^lib")))
      (should (equal '(("a" . nil)) (monk-updates-filter '(("a") ("libx") ("held")) '("held")))))))

(ert-deftest monk-test-updates-emacs-source-through-a-fake-child ()
  "The Emacs source runs the child, finds the marker in merged output, splits
archive and VC packages into two groups, and each group's upgrade
command names its packages in the child form."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (program (concat dir "fake-emacs"))
           (client (concat dir "fake-emacsclient"))
           (monk-updates-emacs t)
           (monk-updates-emacs-program program)
           (monk-updates-emacsclient-program client)
           (monk-updates-emacs-setup-file (concat dir "setup.el"))
           (monk-updates-exclude '("\\`skipme\\'")))
      (with-temp-file monk-updates-emacs-setup-file (insert ";; the archives would go here\n"))
      (with-temp-file program
        (insert "#!/bin/sh\necho 'Loading package...' >&2\n"
                "printf '\\nMONK-UPDATES ((\"emacs\" \"magit\" \"4.1 -> 4.2\") (\"emacs\" \"skipme\" \"1 -> 2\") (\"emacs vc\" \"upiv\" \"3 commits behind\"))\\n'\n"))
      (set-file-modes program #o755)
      ;; no session answers: the upgrade goes to a child in batch
      (with-temp-file client (insert "#!/bin/sh\nexit 1\n"))
      (set-file-modes client #o755)
      (let ((groups (monk-updates-from-emacs m nil nil)))
        (should (equal '("emacs" "emacs vc") (mapcar #'monk-update-group-label groups)))
        (should (equal '(("magit" . "4.1 -> 4.2")) (monk-update-group-entries (car groups))))
        (should (equal '(("upiv" . "3 commits behind")) (monk-update-group-entries (cadr groups))))
        (let ((archive (monk-updates-upgrade-command (car groups)))
              (vc (monk-updates-upgrade-command (cadr groups))))
          (should (string-prefix-p (concat (shell-quote-argument program) " --batch --eval ") archive))
          (should (equal archive (monk-updates-emacs-command 'upgrade '(magit) nil)))
          (should (equal vc (monk-updates-emacs-command 'upgrade nil '(upiv))))
          (should-not (monk-updates-command-note archive)))
        ;; a session answers: the upgrade goes through emacsclient, with
        ;; the session form, and the user is told where the prompts are
        (with-temp-file client (insert "#!/bin/sh\nexit 0\n"))
        (let ((archive (monk-updates-upgrade-command (car groups)))
              (vc (monk-updates-upgrade-command (cadr groups))))
          (should (string-prefix-p (concat (shell-quote-argument client) " --eval ") archive))
          (should (equal archive (monk-updates-shell-command
                                  client (list "--eval" (monk-updates-emacs-form 'session-upgrade '(magit) nil)))))
          (should (equal vc (monk-updates-shell-command
                             client (list "--eval" (monk-updates-emacs-form 'session-upgrade nil '(upiv))))))
          (should (string-match-p "Emacs session" (monk-updates-command-note archive))))
        (let ((monk-updates-emacsclient-arguments '("--socket-name" "work")))
          (should (string-prefix-p (concat (shell-quote-argument client) " --socket-name work --eval ")
                                   (monk-updates-upgrade-command (car groups)))))
        (let ((archive-form (monk-updates-emacs-form 'upgrade '(magit) nil))
              (vc-form (monk-updates-emacs-form 'upgrade nil '(upiv)))
              (session-form (monk-updates-emacs-form 'session-upgrade '(magit) '(upiv))))
          ;; the batch child leaves a package the review policy covers alone
          (should (string-match-p "(dolist (name '(magit)) (if (funcall reviewed (cadr (assq name package-archive-contents))) (push name held) (package-upgrade name)))" archive-form))
          (should (string-match-p (regexp-quote (format "(load %S nil t)" monk-updates-emacs-setup-file))
                                  archive-form))
          (should (string-match-p "(dolist (name '(upiv)) (let ((desc (cadr (assq name package-alist)))) (cond ((null desc)) ((funcall reviewed desc) (push name held)) (t (package-vc-upgrade desc)))))" vc-form))
          (should (string-match-p "package-review-policy" archive-form))
          ;; the session reviews through its own package-upgrade and use-package-vc
          (should (string-match-p "(package-upgrade name)" session-form))
          (should (string-match-p "((fboundp 'use-package-vc-upgrade) (when (eq (use-package-vc-upgrade name) 'failed)" session-form))
          (should-not (string-match-p "setup.el" session-form))
          (should-not (string-match-p "package-initialize" session-form))
          (should (string-match-p "package--upgradeable-packages" (monk-updates-emacs-form 'pending)))))
      ;; a child that fails is logged, not an error, and gives no group
      (with-temp-file program (insert "#!/bin/sh\necho 'Cannot open load file' >&2\nexit 255\n"))
      (should-not (monk-updates-from-emacs m nil nil))
      ;; a setup file that is not on the machine: skipped with a warning,
      ;; the child is not run; back on the machine, it is
      (with-temp-file program
        (insert "#!/bin/sh\nprintf '\\nMONK-UPDATES ((\"emacs\" \"magit\" \"4.1 -> 4.2\"))\\n'\n"))
      (let ((monk-updates-emacs-setup-file (concat dir "missing.el")))
        (should-not (monk-updates-from-emacs m nil nil)))
      (should (= 1 (length (monk-updates-from-emacs m nil nil))))
      ;; off, or without the program, nothing runs
      (let ((monk-updates-emacs nil)) (should-not (monk-updates-from-emacs m nil nil)))
      (let ((monk-updates-emacs-program (concat dir "no-such-emacs")))
        (should-not (monk-updates-from-emacs m nil nil))))))

(ert-deftest monk-test-updates-emacs-child-reads-real-package-state ()
  "The child form works in a real Emacs: a throwaway package directory with
one archive package behind its archive and one VC checkout behind its
upstream gives two groups; the upgrade command then upgrades both."
  (skip-unless (executable-find "git"))
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (monk-log-level nil)
           (elpa (concat dir "elpa/"))
           (archive (concat dir "archive/"))
           (upstream (concat dir "upstream/"))
           (setup (concat dir "setup.el"))
           (emacs (expand-file-name invocation-name invocation-directory))
           (monk-updates-emacs t)
           (monk-updates-emacs-program emacs)
           ;; no session: the child in batch does the upgrades
           (monk-updates-emacsclient-program (concat dir "no-emacsclient"))
           (monk-updates-emacs-setup-file setup)
           (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                          "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                        process-environment)))
      ;; foo 1.0 installed, 1.1 in the archive
      (make-directory (concat elpa "foo-1.0") t)
      (with-temp-file (concat elpa "foo-1.0/foo-pkg.el")
        (insert "(define-package \"foo\" \"1.0\" \"Foo\" 'nil)\n"))
      (with-temp-file (concat elpa "foo-1.0/foo.el")
        (insert ";;; foo.el --- Foo  -*- lexical-binding: t; -*-\n;; Version: 1.0\n(provide 'foo)\n;;; foo.el ends here\n"))
      (make-directory archive t)
      (with-temp-file (concat archive "archive-contents")
        (insert "(1 (foo . [(1 1) nil \"Foo\" single]))\n"))
      (with-temp-file (concat archive "foo-1.1.el")
        (insert ";;; foo.el --- Foo  -*- lexical-binding: t; -*-\n;; Version: 1.1\n(provide 'foo)\n;;; foo.el ends here\n"))
      ;; bar: a VC checkout one commit behind its upstream
      (make-directory upstream t)
      (let ((default-directory upstream))
        (call-process "git" nil nil nil "init" "-q" "-b" "main")
        (with-temp-file "bar.el"
          (insert ";;; bar.el --- Bar  -*- lexical-binding: t; -*-\n;; Version: 0.1\n(provide 'bar)\n;;; bar.el ends here\n"))
        (call-process "git" nil nil nil "add" "bar.el")
        (call-process "git" nil nil nil "commit" "-q" "-m" "one"))
      (call-process "git" nil nil nil "clone" "-q" upstream (concat elpa "bar"))
      (with-temp-file (concat elpa "bar/bar-pkg.el")
        (insert "(define-package \"bar\" \"0.1\" \"Bar\" 'nil :kind vc)\n"))
      (let ((default-directory upstream))
        (with-temp-file "bar.el" (insert ";;; bar.el --- Bar  -*- lexical-binding: t; -*-\n;; Version: 0.2\n(provide 'bar)\n;;; bar.el ends here\n"))
        (call-process "git" nil nil nil "commit" "-q" "-a" "-m" "two"))
      (with-temp-file setup
        (insert (format "(setq package-user-dir %S package-archives '((\"local\" . %S)) package-check-signature nil)\n"
                        elpa archive)))
      (let ((groups (monk-updates-from-emacs m nil nil)))
        (should (equal '("emacs" "emacs vc") (mapcar #'monk-update-group-label groups)))
        (should (equal '(("foo" . "1.0 -> 1.1")) (monk-update-group-entries (car groups))))
        (should (equal '(("bar" . "1 commit behind")) (monk-update-group-entries (cadr groups))))
        ;; with a review policy on and no session to review in, the child
        ;; in batch leaves both alone and says so (Emacs 31 and later)
        (require 'package)
        (when (fboundp 'package-matches-selector-p)
          (with-temp-file setup
            (insert (format "(setq package-user-dir %S package-archives '((\"local\" . %S)) package-check-signature nil package-review-policy t)\n"
                            elpa archive)))
          (dolist (group groups)
            (with-temp-buffer
              (should (= 0 (call-process "sh" nil t nil "-c" (monk-updates-upgrade-command group))))
              (should (string-match-p "1 package(s) need review and no Emacs session answers: \\(foo\\|bar\\)" (buffer-string)))))
          (should (file-directory-p (concat elpa "foo-1.0")))
          (should-not (file-directory-p (concat elpa "foo-1.1")))
          (should (equal "one" (let ((default-directory (concat elpa "bar")))
                                 (string-trim (shell-command-to-string "git log -1 --format=%s")))))
          (with-temp-file setup
            (insert (format "(setq package-user-dir %S package-archives '((\"local\" . %S)) package-check-signature nil)\n"
                            elpa archive))))
        ;; without a policy, the upgrade commands, run without a terminal, do the upgrades
        (dolist (group groups)
          (should (= 0 (call-process "sh" nil nil nil "-c" (monk-updates-upgrade-command group)))))
        (should (file-directory-p (concat elpa "foo-1.1")))
        (should-not (file-directory-p (concat elpa "foo-1.0")))
        (should (equal "two" (let ((default-directory (concat elpa "bar")))
                               (string-trim (shell-command-to-string "git log -1 --format=%s")))))
        ;; and nothing is pending after
        (should-not (monk-updates-from-emacs m nil nil))))))

(ert-deftest monk-test-cli-run-on-terminal-gives-the-command-the-terminal ()
  "Under a pty, the command's output reaches the terminal, its read takes
what is typed, and the key reader is back after it with its note and
label.  Linux `script' feeds the pty from stdin; the macOS one does not
take a command this way."
  (skip-unless (and (eq system-type 'gnu/linux) (executable-find "script")))
  (monk-test-with-tmpdir dir
    (let* ((check (concat dir "check.el"))
           (emacs (expand-file-name invocation-name invocation-directory))
           (lisp (file-name-directory (locate-library "monk-cli")))
           (output nil))
      (with-temp-file check
        (insert ";; -*- lexical-binding: t; -*-\n"
                "(require 'monk-cli)\n(monk-cli-enable)\n"
                "(let ((reader (monk-cli-keys-start (list (list ?x #'ignore \"x\")) \"note-x\" \"demo keys\")))\n"
                "  (monk-cli-print-line (format \"reader before: %s\" (and reader t)))\n"
                "  (let ((exit (monk-cli-run-on-terminal \"echo hello-from-tty; read -r line; echo got:$line\")))\n"
                "    (monk-cli-print-line (format \"exit %s; reader after: %s\" exit\n"
                "                                 (and (process-live-p monk-cli--keys-process) t)))\n"
                "    (monk-cli-print-line (monk-cli-keys-help)))\n"
                "  (monk-cli-keys-stop))\n"))
      (with-temp-buffer
        (let ((default-directory dir))
          (call-process "sh" nil t nil "-c"
                        (format "(sleep 1; printf 'typed-line\\n'; sleep 1) | script -qfec %s /dev/null"
                                (shell-quote-argument
                                 (format "%s --batch --no-init-file -L %s -l %s"
                                         (shell-quote-argument emacs) (shell-quote-argument lisp)
                                         (shell-quote-argument check))))))
        (setq output (replace-regexp-in-string "\r" "" (buffer-string))))
      (should (string-match-p "^reader before: t$" output))
      (should (string-match-p "^hello-from-tty$" output))
      (should (string-match-p "^got:typed-line$" output))
      (should (string-match-p "^exit 0; reader after: t$" output))
      (should (string-match-p "^demo keys: `x' x; `\\?' help; note-x$" output)))))

(ert-deftest monk-test-agent-keys-p-and-U ()
  "p prints the last snapshot; P queues during a run, else upgrades each group
on the terminal, records an event per group, and converges after."
  (monk-test-with-tmpdir dir
    (let* ((m (monk-test-machine))
           (printed nil) (ran nil) (converges 0)
           (monk-agent-ledger-file (concat dir "events.ndjson"))
           (monk-agent--policy #'ignore) (monk-agent--running t)
           (monk-agent--converging nil) (monk-agent--converge-again nil)
           (monk-agent--queued-key-actions nil)
           (monk-agent--subscribers nil)
           (group (monk-update-group-create
                   :machine m :label "brew" :entries '(("ffmpeg" . "7.1 -> 7.1.1") ("node"))
                   :upgrader (lambda (_machine names) (concat "brew upgrade " (string-join names " ")))))
           (monk-agent--updates nil))
      (cl-letf (((symbol-function 'monk-cli-print-line) (lambda (text) (push (substring-no-properties text) printed)))
                ((symbol-function 'monk-cli-run-on-terminal) (lambda (command) (push command ran) 0))
                ((symbol-function 'monk-agent--full-converge-1) (lambda (&rest _) (cl-incf converges))))
        ;; before any converge looked: p waits for the first that does,
        ;; and stays queued past a run that did not look
        (monk-agent--key-updates)
        (should (string-match-p "`p': pending updates queued for the first converge that looks" (car printed)))
        (should (equal '(?p) (mapcar #'car monk-agent--queued-key-actions)))
        (monk-agent--serve-queued-key-actions)
        (should (equal '(?p) (mapcar #'car monk-agent--queued-key-actions)))
        (should-not ran)
        ;; a snapshot: the queued p prints it, then p prints it at once
        (setq monk-agent--updates (cons (current-time) (list group)))
        (setq printed nil)
        (monk-agent--serve-queued-key-actions)
        (should-not monk-agent--queued-key-actions)
        (should (= 2 (length printed)))
        (should (string-match-p "2 pending updates, none in the policy (\\*), as of" (cadr printed)))
        (should (string-match-p "testbox  brew    2  ffmpeg 7.1 -> 7.1.1, node" (car printed)))
        (setq printed nil)
        (monk-agent--key-updates)
        (should (= 2 (length printed)))
        ;; U before a converge looked waits too; a snapshot with nothing
        ;; pending says so at once
        (let ((monk-agent--updates nil) (monk-agent--queued-key-actions nil))
          (monk-agent--key-upgrade)
          (should (string-match-p "`P': upgrade queued for the first converge that looks" (car printed)))
          (should (equal '(?P) (mapcar #'car monk-agent--queued-key-actions))))
        (let ((monk-agent--updates (list (current-time))))
          (monk-agent--key-upgrade)
          (should (string-match-p "`P': nothing pending\\'" (car printed))))
        (should-not ran)
        ;; U during a run: queued once, served once the run is over
        (let ((monk-agent--converging t))
          (monk-agent--key-upgrade)
          (monk-agent--key-upgrade)
          (should (equal '(?P) (mapcar #'car monk-agent--queued-key-actions)))
          (should (string-match-p "`P': upgrade queued after this run" (car printed)))
          (should-not ran)
          (monk-agent--serve-queued-key-actions)
          (should-not ran))
        (monk-agent--serve-queued-key-actions)
        (should (equal '("brew upgrade ffmpeg node") ran))
        (should-not monk-agent--queued-key-actions)
        (should-not monk-agent--updates)
        (should (= 1 converges))
        (should (seq-find (lambda (l) (string-match-p "testbox brew: done" l)) printed))
        ;; the ledger has the upgrade event
        (let ((events (with-temp-buffer
                        (insert-file-contents (concat dir "events.ndjson"))
                        (mapcar #'monk-event-parse (split-string (buffer-string) "\n" t)))))
          (should (= 1 (length events)))
          (should (equal "upgrade" (alist-get 'event (car events))))
          (should (equal "brew" (alist-get 'manager (car events))))
          (should (equal ["ffmpeg" "node"] (alist-get 'packages (car events))))
          (should (eq t (alist-get 'ok (car events)))))
        ;; the idle note and the key list
        (setq monk-agent--updates (cons (current-time) (list group)))
        (should (string-match-p "updates: 2" (substring-no-properties (monk-agent--updates-note))))
        (let ((monk-agent-key-binding-functions nil))
          (should (equal '(?g ?p ?P ?q) (mapcar #'car (monk-agent-key-bindings)))))))))

;;;; Rulebook: the shipped policy and its monastery

(ert-deftest monk-test-agent-policy-directories ()
  "A directory in `monk-agent-policy-directories' is policy-side too:
a data file loaded from there counts for the stale check, a file
elsewhere does not, and a directory that does not exist is ignored."
  (require 'monk-agent)
  (monk-test-with-tmpdir dir
    (let* ((real (file-truename dir))
           (policy-dir (concat real "policy/"))
           (site-dir (concat real "site/"))
           (policy-file (concat policy-dir "policy.el"))
           (site-file (concat site-dir "data.el"))
           (stray (concat real "stray.el"))
           (monk-agent-policy-file policy-file)
           (monk-agent-policy-directories (list site-dir (concat real "missing/")))
           (load-history load-history))
      (make-directory policy-dir) (make-directory site-dir)
      (dolist (f (list policy-file site-file stray))
        (with-temp-file f (insert ";; -*- lexical-binding: t; -*-\n")))
      (push (list stray '(provide . monk-test-stray)) load-history)
      (push (list site-file '(provide . monk-test-data)) load-history)
      (push (list policy-file '(defun . monk-test--pol)) load-history)
      (should (equal (list policy-dir site-dir) (monk-agent--policy-directories)))
      (should (equal (list site-file policy-file) (monk-agent-policy-files))))))

(ert-deftest monk-test-agent-units-environment-and-function ()
  "The units take a batch entry and an environment: systemd gets
`Environment=' lines after HOME, launchd gets them beside PATH, and
the policy fragments pass both through."
  (require 'monk-agent)
  (let ((monk-agent-emacs "/usr/bin/emacs")
        (monk-agent-load-path "/opt/monk/lisp/")
        (monk-agent-policy-file "/opt/rulebook/rulebook.el"))
    (let ((unit (monk-agent-service-unit t "rulebook-local-agent" '(("MONASTERY" . "/home/u/monastery")))))
      (should (string-match-p "ExecStart=.*-f rulebook-local-agent" unit))
      (should (string-match-p "Environment=HOME=%h\nEnvironment=MONASTERY=/home/u/monastery\n" unit)))
    ;; no environment, no extra lines
    (should-not (string-match-p "MONASTERY" (monk-agent-service-unit t)))
    (let* ((job (monk-agent-launchd-job nil "rulebook-local-agent" '(("MONASTERY" . "/Users/u/monastery"))))
           (environment (alist-get 'EnvironmentVariables job)))
      (should (member "rulebook-local-agent" (alist-get 'ProgramArguments job)))
      (should (equal '(PATH MONASTERY) (mapcar #'car environment)))
      (should (equal "/Users/u/monastery" (alist-get 'MONASTERY environment))))
    ;; through the fragments, as a policy compiles them
    (let* ((m (monk-test-machine))
           (launchd (car (monk-compile m (lambda (_m)
                                           (monk-agent-launchd-units :function "rulebook-local-agent"
                                                                     :environment '(("MONASTERY" . "/m")))))))
           (plist (oref launchd plist)))
      (should (equal "/m" (alist-get 'MONASTERY (alist-get 'EnvironmentVariables plist))))
      (should (member "rulebook-local-agent" (alist-get 'ProgramArguments plist))))
    (let* ((m (monk-test-machine))
           (service (seq-find (lambda (r) (equal (oref r name) monk-agent-service-name))
                              (monk-compile m (lambda (_m)
                                                (monk-agent-units :user t :function "rulebook-local-agent"
                                                                  :environment '(("MONASTERY" . "/m"))))))))
      (should (string-match-p "Environment=MONASTERY=/m" (oref service content)))
      (should (string-match-p "-f rulebook-local-agent" (oref service content))))))

(defun monk-test--rulebook-directory ()
  "Return the rulebook directory beside the Monk sources, or nil in a package install."
  (let ((dir (expand-file-name "../rulebook/" (file-name-directory (locate-library "monk")))))
    (and (file-exists-p (concat dir "rulebook.el")) dir)))

(defun monk-test--rulebook-child (monastery form)
  "Load the rulebook in a child Emacs with MONASTERY and evaluate FORM there.
Return (EXIT-CODE . OUTPUT).  The child, not this session: loading the
rulebook sets the inventory path, the update settings and the agent's
policy directories for the whole process."
  (let ((rulebook (monk-test--rulebook-directory))
        (process-environment (cons (concat "MONASTERY=" monastery) process-environment)))
    (with-temp-buffer
      (let ((code (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                "-Q" "--batch"
                                "-L" (file-name-directory (locate-library "monk"))
                                "-L" rulebook
                                "--eval" "(setq monk-log-level nil)"
                                "-l" "rulebook"
                                "--eval" form)))
        (cons code (buffer-string))))))

(defconst monk-test--rulebook-dump-form
  "(progn
  (defun monk-test--m (name facts)
    (let ((m (car (monk-inventory-select name))))
      (oset m facts (append (list (cons 'nodename name) (cons 'hostname name)) facts))
      (oset m classes (monk-hard-classes m))
      m))
  (defconst monk-test--mac '((kernel . \"Darwin\") (arch . \"arm64\") (os-family . \"Darwin\")
                             (distribution . \"MacOSX\") (home . \"/Users/u\") (user . \"u\")))
  (defconst monk-test--deb '((kernel . \"Linux\") (arch . \"x86_64\") (os-family . \"Debian\")
                             (distribution . \"Debian\") (home . \"/home/u\") (user . \"u\")))
  (dolist (case (list (list \"laptop\" monk-test--mac) (list \"box\" monk-test--deb)))
    (dolist (scope '(user sudo))
      (dolist (r (monk-compile (monk-test--m (car case) (cadr case))
                               (if (eq scope 'user) #'rulebook-policy/user #'rulebook-policy/sudo)))
        (princ (format \"%s %s %s %s\\n\" (car case) scope (monk-resource-type r) (oref r name))))))
  (rulebook-agent-prepare)
  (princ (format \"policy-dirs %s\\n\" (string-join monk-agent-policy-directories \",\")))
  (princ (format \"source-dirs %s\\n\" (string-join (monk-agent-source-directories) \",\"))))"
  "Child form: every resource of both policies on both example machines, one line each;
then the agent's policy-side and watched directories after `rulebook-agent-prepare'.")

(ert-deftest monk-test-rulebook-example-compiles ()
  "The shipped rulebook, loaded with the example monastery, compiles both
policies for both example machines: the leader Mac gets brew, the
defaults, every clone and the Emacs rebuild watch; the Linux testbed
gets apt and sysctl under sudo, no leader-only clone, and the
checkout of the project it tests."
  (skip-unless (monk-test--rulebook-directory))
  (let* ((example (expand-file-name "../monastery.example/" (monk-test--rulebook-directory)))
         (result (monk-test--rulebook-child example monk-test--rulebook-dump-form))
         (lines (split-string (cdr result) "\n" t)))
    (should (= 0 (car result)))
    (dolist (expected '("laptop user directory ~/.ssh"
                        "laptop user symlink ~/.gitconfig"
                        "laptop user cron home backup"
                        "laptop user brew brew packages"
                        "laptop user osx-default com.apple.finder:QLInlinePreviewMinimumSupportedSize"
                        "laptop user git ~/dotfiles"
                        "laptop user git ~/source/notes"
                        "laptop user checkout ~/src/notes"
                        "laptop user file ~/.local/share/monk/load-path.el"
                        "laptop user rulebook-emacs-due emacs rebuild due"
                        "laptop sudo line-in-file /etc/sudoers#^Defaults env_keep.*SSH_AUTH_SOCK"
                        "box user git ~/dotfiles"
                        "box user checkout ~/source/notes"
                        "box sudo apt debian packages"
                        "box sudo sysctl net.core.default_qdisc"))
      (should (member expected lines)))
    ;; the leader-only clone, brew and the defaults are not for the box
    (should-not (seq-find (lambda (l) (string-match-p "\\`box .* \\(git ~/source/notes\\|brew \\|osx-default\\)" l)) lines))
    ;; the user policy never escalates, the sudo policy holds nothing else
    (should-not (seq-find (lambda (l) (string-match-p "\\` user \\(apt\\|sysctl\\|line-in-file\\) " l)) lines))
    (should (= 2 (seq-count (lambda (l) (string-prefix-p "laptop sudo line-in-file /etc/sudoers" l)) lines)))
    ;; the agent watches the monastery and reloads its files when they change
    (let ((policy (seq-find (lambda (l) (string-prefix-p "policy-dirs " l)) lines))
          (source (seq-find (lambda (l) (string-prefix-p "source-dirs " l)) lines)))
      (should (member example (split-string (substring policy 12) ",")))
      (should (member (file-truename example) (split-string (substring source 12) ","))))))

(ert-deftest monk-test-rulebook-agent-pulls-the-monastery-checkout ()
  "`rulebook-agent-prepare' names the checkout that holds the monastery as
the agent's policy repo: the superproject and the submodule path when
the monastery is a submodule, the work tree alone when it is a plain
clone, nothing when it is not under git.  A repo the user set stays."
  (skip-unless (monk-test--rulebook-directory))
  (monk-test-with-tmpdir dir
    (let* ((example (expand-file-name "../monastery.example/" (monk-test--rulebook-directory)))
           (policy (concat dir "policy/"))
           (super (concat dir "super/"))
           (clone (concat dir "clone"))
           (plain (concat dir "plain"))
           (copy (concat dir "copy/"))
           (git (lambda (where &rest args)
                  (apply #'monk-test-git where "-c" "protocol.file.allow=always" args)))
           (form "(progn (rulebook-agent-prepare) (princ (format \"repo %s\\nsubmodule %s\\n\" monk-agent-policy-repo monk-agent-policy-submodule)))")
           (line (lambda (result prefix)
                   (let ((l (seq-find (lambda (l) (string-prefix-p prefix l)) (split-string (cdr result) "\n" t))))
                     (and l (substring l (length prefix)))))))
      (copy-directory example policy nil t t)
      (funcall git policy "init" "-q" "-b" "main")
      (funcall git policy "add" "-A")
      (funcall git policy "commit" "-q" "-m" "policy")
      (make-directory super)
      (funcall git super "init" "-q" "-b" "main")
      (funcall git super "submodule" "add" "-q" policy "emacs/monastery")
      (funcall git super "commit" "-q" "-m" "super")
      (funcall git dir "clone" "-q" "--recurse-submodules" super clone)
      ;; a submodule: the superproject is pulled, the path is the submodule's
      (let ((result (monk-test--rulebook-child (concat clone "/emacs/monastery") form)))
        (should (= 0 (car result)))
        (should (equal (file-truename clone) (file-truename (funcall line result "repo "))))
        (should (equal "emacs/monastery" (funcall line result "submodule "))))
      ;; a plain clone: its own work tree, no submodule
      (funcall git dir "clone" "-q" policy plain)
      (let ((result (monk-test--rulebook-child plain form)))
        (should (= 0 (car result)))
        (should (equal (file-truename plain) (file-truename (funcall line result "repo "))))
        (should (equal "nil" (funcall line result "submodule "))))
      ;; a copy outside git, as rsync leaves one: no repo
      (copy-directory example copy nil t t)
      (let ((result (monk-test--rulebook-child copy form)))
        (should (= 0 (car result)))
        (should (equal "nil" (funcall line result "repo "))))
      ;; the user's own setting wins
      (let ((result (monk-test--rulebook-child
                     plain (concat "(progn (setq monk-agent-policy-repo \"/elsewhere\") " (substring form 7)))))
        (should (= 0 (car result)))
        (should (equal "/elsewhere" (funcall line result "repo ")))))))

(ert-deftest monk-test-rulebook-agent-syncs-only-from-the-pusher ()
  "`monastery-sync-pusher-guard' decides where `rulebook-agent' syncs from:
the guard's machine gets the user policy and the sync, another the
user policy alone with a line that says so; no guard syncs from
everywhere.  The classes come from the inventory when no facts were
gathered yet."
  (skip-unless (monk-test--rulebook-directory))
  (let* ((example (expand-file-name "../monastery.example/" (monk-test--rulebook-directory)))
         (form (concat
                "(progn"
                " (rulebook-load-rule 'sync)"
                " (require 'monk-agent)"
                " (defvar monk-test--policy nil)"
                ;; monk-agent before the stub: `rulebook-agent-prepare' requires
                ;; it, and a load after the stub would put the real loop back
                " (cl-letf (((symbol-function 'monk-agent-main) (lambda (policy) (setq monk-test--policy policy)))"
                "           ((symbol-function 'rulebook-self) (lambda () (car (monk-inventory-select \"%s\"))))"
                "           ((symbol-function 'rulebook-sync--agent-destinations) (lambda () '((\"work\" . \"box\")))))"
                "   (setq monastery-sync-pusher-guard '%s)"
                "   (rulebook-agent)"
                "   (princ (format \"policy %%s\\n\" (if (eq monk-test--policy #'rulebook-policy/user) 'user 'agent)))"
                "   (princ (format \"facts %%S\\n\" (oref (rulebook-self) facts)))))"))
         (run (lambda (host guard)
                (let ((result (monk-test--rulebook-child example (format form host guard))))
                  (should (= 0 (car result)))
                  (cdr result)))))
    ;; the laptop is development: the sync runs from it
    (let ((out (funcall run "laptop" "(class development)")))
      (should (string-match-p "policy agent" out))
      (should (string-match-p "local policy, then sync to work (box)" out))
      ;; the guard read the inventory's classes and left no facts behind
      (should (string-match-p "^facts nil$" out)))
    ;; the box is not: the user policy alone, and the line says why
    (let ((out (funcall run "box" "(class development)")))
      (should (string-match-p "policy user" out))
      (should (string-match-p "local policy only, this machine does not sync (monastery-sync-pusher-guard)" out)))
    ;; no guard: everywhere
    (should (string-match-p "policy agent" (funcall run "box" "nil")))))

(ert-deftest monk-test-rulebook-monastery-rules-and-files-win ()
  "A monastery's rules/NAME.el replaces the shipped rule of that name, a
rule of its own is found, and its files/ is searched before the
rulebook's.  A missing monastery is an error that names the variable."
  (skip-unless (monk-test--rulebook-directory))
  (monk-test-with-tmpdir dir
    (let* ((example (expand-file-name "../monastery.example/" (monk-test--rulebook-directory)))
           (monastery (concat dir "monastery/")))
      (copy-directory example monastery nil t t)
      (make-directory (concat monastery "rules/") t)
      (make-directory (concat monastery "files/") t)
      ;; the shipped dotfiles rule is shadowed; a private rule adds one file
      (with-temp-file (concat monastery "rules/dotfiles.el")
        (insert ";; -*- lexical-binding: t; -*-\n(require 'rulebook)\n"
                "(defun rule-dotfiles (_m) (monk-file \"~/private-marker\" :content \"x\"))\n"
                "(provide 'rule-dotfiles)\n"))
      (with-temp-file (concat monastery "rules/mine.el")
        (insert ";; -*- lexical-binding: t; -*-\n(require 'rulebook)\n"
                "(defun rule-mine-sudo (_m) (monk-file \"/etc/mine\" :content \"y\" :sudo t))\n"
                "(provide 'rule-mine)\n"))
      (with-temp-file (concat monastery "files/monk-status.1h.sh") (insert "#!/bin/sh\n"))
      ;; the private rule runs on the testbed alone: a guarded entry
      (with-temp-file (concat monastery "monastery.el")
        (insert ";; -*- lexical-binding: t; -*-\n(setq monastery-rules '(dotfiles (mine :when (class testbed))))\n"))
      (let* ((result (monk-test--rulebook-child
                      monastery
                      (concat "(progn " monk-test--rulebook-dump-form
                              " (princ (format \"status-file %s\\n\" (rulebook-file \"monk-status.1h.sh\")))"
                              " (princ (format \"agent-file %s\\n\" (rulebook-file \"ssh-agent-launchd.sh\")))"
                              ;; a rule added after the load, as an edit under a running
                              ;; agent adds one: the next compile loads it, and the file
                              ;; is policy-side from then on
                              " (with-temp-file (concat (rulebook-monastery-directory) \"rules/late.el\")"
                              "   (insert \";; -*- lexical-binding: t; -*-\\n(require 'rulebook)\\n\""
                              "           \"(defun rule-late (_m) (monk-file \\\"~/late-marker\\\" :content \\\"z\\\"))\\n(provide 'rule-late)\\n\"))"
                              " (setq monastery-rules (append monastery-rules '(late)))"
                              " (dolist (r (monk-compile (monk-test--m \"laptop\" monk-test--mac) #'rulebook-policy/user))"
                              "   (princ (format \"late %s %s\\n\" (monk-resource-type r) (oref r name))))"
                              " (princ (format \"late-loaded %s\\n\" (and (member (file-truename (concat (rulebook-monastery-directory) \"rules/late.el\")) (monk-agent-policy-files)) t))))")))
             (lines (split-string (cdr result) "\n" t)))
        (should (= 0 (car result)))
        (should (member "laptop user file ~/private-marker" lines))
        (should (member "box sudo file /etc/mine" lines))
        (should-not (member "laptop sudo file /etc/mine" lines))
        (should-not (seq-find (lambda (l) (string-match-p "symlink ~/.gitconfig" l)) lines))
        (should (member (concat "status-file " monastery "files/monk-status.1h.sh") lines))
        (should (member (concat "agent-file " (monk-test--rulebook-directory) "files/ssh-agent-launchd.sh") lines))
        (should (member "late file ~/late-marker" lines))
        (should (member "late file ~/private-marker" lines))
        (should (member "late-loaded t" lines)))
      ;; a rule that is nowhere
      (with-temp-file (concat monastery "monastery.el")
        (insert ";; -*- lexical-binding: t; -*-\n(setq monastery-rules '(nowhere))\n"))
      (let ((result (monk-test--rulebook-child monastery "(princ \"loaded\")")))
        (should-not (= 0 (car result)))
        (should (string-match-p "no rule called nowhere" (cdr result))))
      ;; no monastery at all
      (let ((result (monk-test--rulebook-child (concat dir "none/") "(princ \"loaded\")")))
        (should-not (= 0 (car result)))
        (should (string-match-p "no monastery at .*MONASTERY" (cdr result)))))))

(ert-deftest monk-test-rulebook-emacs-source-current-script ()
  "The shell that decides whether the built Emacs is current: the stamp
names HEAD, or HEAD moved but the stamp is younger than the cadence;
no binary or no stamp is never current; a cadence of 0 rebuilds on
every move.  In a child Emacs, where the rulebook loads the example
monastery and the rule with it."
  (skip-unless (and (executable-find "git") (executable-find "sh") (monk-test--rulebook-directory)))
  (monk-test-with-tmpdir dir
    (let* ((example (expand-file-name "../monastery.example/" (monk-test--rulebook-directory)))
           (checkout (concat dir "emacs"))
           (prefix (concat dir "prefix"))
           (stamp (concat prefix "/" "emacs.commit"))
           (process-environment (append monk-test-git-identity process-environment)))
      (make-directory checkout) (make-directory (concat prefix "/bin") t)
      (monk-test-git checkout "init" "-q" "-b" "master")
      (with-temp-file (concat checkout "/f") (insert "1"))
      (monk-test-git checkout "add" "f")
      (monk-test-git checkout "commit" "-q" "-m" "one")
      (let* ((form (format "(progn
  (rulebook-load-rule 'emacs-source)
  (defun current-p (hours)
    (let ((monastery-emacs-source-rebuild-hours hours))
      (eql 0 (call-process \"sh\" nil nil nil \"-c\" (rule-emacs-source-current-script %S %S)))))
  (defun step (name) (princ (format \"%%s %%s %%s\\n\" name (if (current-p 24) \"yes\" \"no\") (if (current-p 0) \"yes\" \"no\"))))
  (step \"nothing\")
  (with-temp-file %S (insert \"#!/bin/sh\\n\"))
  (set-file-modes %S #o755)
  (step \"binary\")
  (with-temp-file %S (insert (car (process-lines \"git\" \"-C\" %S \"rev-parse\" \"HEAD\")) \"\\n\"))
  (step \"stamped\")
  (with-temp-file %S (insert \"2\"))
  (call-process \"git\" nil nil nil \"-C\" %S \"commit\" \"-q\" \"-am\" \"two\")
  (step \"moved\")
  (set-file-times %S (time-subtract (current-time) (* 2 24 3600)))
  (step \"old\"))"
                           checkout prefix
                           (concat prefix "/bin/emacs") (concat prefix "/bin/emacs")
                           stamp checkout
                           (concat checkout "/f") checkout
                           stamp))
             (result (monk-test--rulebook-child example form))
             (lines (split-string (cdr result) "\n" t)))
        (should (= 0 (car result)))
        ;; NAME, current with a day's cadence, current with none
        (should (member "nothing no no" lines))
        (should (member "binary no no" lines))
        (should (member "stamped yes yes" lines))
        (should (member "moved yes no" lines))
        (should (member "old no no" lines))))))

(ert-deftest monk-test-rulebook-enrolls-a-pushed-destination ()
  "A sync destination that is an inventory machine matching
`monastery-sync-enroll-guard' is kept enrolled from this machine: the
monastery and every project checkout it has are pushes from the local
checkouts of the same projects, named per destination, and an
enrollment command runs the bootstrap over ssh unless the agent
service answers there.  On the destination itself the dev rule makes
the checkouts received, never pulled.  A destination without the
guard gets the rsyncs alone, and two destinations in one policy keep
their names apart."
  (skip-unless (monk-test--rulebook-directory))
  (monk-test-with-tmpdir dir
    (let* ((example (expand-file-name "../monastery.example/" (monk-test--rulebook-directory)))
           (monastery (concat dir "monastery/")))
      (copy-directory example monastery nil t t)
      (with-temp-file (concat monastery "inventory.d/servers.json")
        (insert "{\"servers\": {\"hosts\": {\"box\": {\"ansible_host\": \"box.example.net\", \"testbed\": true, \"pushed\": true},"
                " \"plain\": {\"ansible_host\": \"plain.example.net\"}}}}\n"))
      (with-temp-file (concat monastery "monastery.el")
        (insert ";; -*- lexical-binding: t; -*-\n"
                "(setq monastery-rules '((dotfiles :when (not (class pushed))) dev (emacs-source :when (class pushed)) sync))\n"
                "(setq monastery-leader-class 'leader monastery-ssh-class 'mine)\n"
                "(setq monastery-emacs-checkout \"~/source/emacs/emacs\" monastery-emacs-source-debs '(\"libsqlite3-dev\" \"libtree-sitter-dev\"))\n"
                "(setq monastery-state-directory '(((class pushed) . \"/scratch/monk\")))\n"))
      (with-temp-file (concat monastery "projects.el")
        (insert ";; -*- lexical-binding: t; -*-\n"
                "(setq monastery-projects\n"
                "  '((\"notes\" \"git@github.com:example/notes.git\"\n"
                "     (development \"~/src/notes\" \"main\" :load-path \"\")\n"
                "     (testbed \"~/source/notes\" \"main\" :load-path \"\" :push nil))\n"
                "    (\"monk\" \"git@github.com:tzz/monk.git\"\n"
                "     (development \"~/src/monk\" \"main\" :load-path \"lisp\")\n"
                "     (testbed \"~/source/emacs/monk\" \"main\" :load-path \"lisp\"))\n"
                "    (\"emacs\" \"https://github.com/emacs-mirror/emacs\"\n"
                "     ((development testbed) \"~/source/emacs/emacs\" \"master\" :push nil))))\n"
                "(setq monastery-dev-pull-guard '(not (class pushed)))\n"))
      (with-temp-file (concat monastery "sync.el")
        (insert ";; -*- lexical-binding: t; -*-\n"
                "(setq monastery-sync-destinations '((\"work\" . \"box\") (\"other\" . \"plain\"))\n"
                "      monastery-sync-default '(\"work\" \"other\")\n"
                "      monastery-sync-transfers '((\"home files\" (\"~/.zshrc\") \"\" :follow-links t))\n"
                "      monastery-sync-enroll-guard '(class pushed))\n"))
      (let* ((result (monk-test--rulebook-child
                      monastery
                      (concat "(progn " monk-test--rulebook-dump-form
                              " (dolist (r (monk-compile (monk-test--m \"laptop\" monk-test--mac) (rulebook-policy/sync-to (rulebook-sync-destinations))))"
                              "   (princ (format \"sync %s %s\\n\" (monk-resource-type r) (oref r name)))"
                              "   (when (equal (monk-resource-type r) \"git-push\")"
                              "     (princ (format \"push %s | %s | %s | %s -> %s\\n\" (oref r name) (oref r checkout) (oref r destination) (oref r branch) (oref r remote-branch))))"
                              "   (when (equal (monk-resource-type r) \"command\")"
                              "     (princ (format \"command %s unless %S require %S args %s\\n\" (oref r name) (oref r unless-command)"
                              "                    (mapcar (function monk-ref-name) (monk-resource-refs r 'require))"
                              "                    (string-replace \"\\n\" \" ; \" (car (last (oref r args))))))))"
                              " (dolist (r (monk-compile (monk-test--m \"box\" monk-test--deb) #'rulebook-policy/user))"
                              "   (when (equal (monk-resource-type r) \"checkout\")"
                              "     (princ (format \"boxcheckout %s received %S pull %S\\n\" (oref r name) (oref r received) (oref r update))))"
                              "   (when (equal (oref r name) \"emacs source build\")"
                              "     (princ (format \"build timeout %S require %S unless %s\\n\" (oref r timeout)"
                              "                    (mapcar (function monk-ref-name) (monk-resource-refs r 'require))"
                              "                    (string-replace \"\\n\" \" ; \" (car (last (oref r unless-command)))))))"
                              "   (when (equal (oref r name) monk-agent-service-name)"
                              "     (princ (format \"own unit order %S exec %s\\n\" (oref r order)"
                              "                    (seq-find (lambda (l) (string-prefix-p \"ExecStart=\" l)) (split-string (oref r content) \"\\n\"))))))"
                              " (let ((units (monk-compile (monk-test--m \"box\" monk-test--deb) #'rulebook-local-agent-resources)))"
                              "   (dolist (r units)"
                              "     (when (equal (oref r name) monk-agent-service-name)"
                              "       (princ (format \"unit env %s\\n\" (string-join (seq-filter (lambda (l) (string-prefix-p \"Environment=\" l)) (split-string (oref r content) \"\\n\")) \" \")))"
                              "       (princ (format \"unit exec %s\\n\" (seq-find (lambda (l) (string-prefix-p \"ExecStart=\" l)) (split-string (oref r content) \"\\n\")))))))"
                              " (let ((units (monk-compile (monk-test--m \"laptop\" monk-test--mac) #'rulebook-policy/local-agent)))"
                              "   (dolist (r units)"
                              "     (princ (format \"laptop unit env %S\\n\" (alist-get 'EnvironmentVariables (oref r plist)))))))")))
             (lines (split-string (cdr result) "\n" t)))
        (should (= 0 (car result)))
        ;; the rsync, per destination
        (should (member "sync rsync home files → work" lines))
        (should (member "sync rsync home files → other" lines))
        ;; the pushes to the enrolled destination, from the development checkouts
        (should (member "push monastery → work | /tmp/x | box:.config/monk/monastery | nil -> nil"
                        (mapcar (lambda (l) (replace-regexp-in-string "| [^|]*monastery |" "| /tmp/x |" l t t)) lines)))
        (should (member "push notes to box | ~/src/notes | box:source/notes | main -> main" lines))
        (should (member "push monk to box | ~/src/monk | box:source/emacs/monk | main -> main" lines))
        (should (member "push emacs to box | ~/source/emacs/emacs | box:source/emacs/emacs | master -> master" lines))
        ;; nothing pushed to the plain destination
        (should-not (seq-find (lambda (l) (string-match-p "\\`push .*plain" l)) lines))
        ;; the enrollment command: after the pushes, unless the service is active, with the bootstrap
        (let ((command (seq-find (lambda (l) (string-prefix-p "command agent → work" l)) lines)))
          (should command)
          (should (string-match-p "systemctl --user is-active --quiet monk-agent" command))
          (should (string-match-p "require (\"monastery → work\" \"monk to box\")" command))
          (should (string-match-p "MONASTERY=\"\\$HOME/.config/monk/monastery\"" command))
          (should (string-match-p "MONK=\"\\$HOME/source/emacs/monk\"" command))
          (should (string-match-p "export MONK_HOME=/scratch/monk ;" command))
          (should (string-match-p "-f rulebook-enroll-batch" command)))
        ;; the box's units carry the state directory; the laptop's job does not
        (should (seq-find (lambda (l) (string-match-p "\\`unit env Environment=HOME=%h Environment=MONASTERY=.* Environment=MONK_HOME=/scratch/monk\\'" l)) lines))
        ;; the box keeps its own units inside its user policy, first in
        ;; the run, with the ExecStart the bootstrap under the same Emacs
        ;; writes; the laptop, not enrolled, does not
        (should (member "box user systemd-unit monk-agent.service" lines))
        (should (member "box user systemd-unit monk-agent.socket" lines))
        (let ((own (seq-find (lambda (l) (string-prefix-p "own unit order" l)) lines))
              (bootstrap (seq-find (lambda (l) (string-prefix-p "unit exec" l)) lines)))
          (should own)
          (should (string-prefix-p "own unit order first exec ExecStart=" own))
          (should (equal (string-remove-prefix "own unit order first exec " own)
                         (string-remove-prefix "unit exec " bootstrap)))
          (should (string-match-p "-l .*rulebook/rulebook.el -f rulebook-local-agent\\'" own)))
        (should-not (seq-find (lambda (l) (string-match-p "\\`laptop user \\(systemd-unit\\|launchd\\)" l)) lines))
        (let ((laptop (seq-find (lambda (l) (string-prefix-p "laptop unit env" l)) lines)))
          (should laptop)
          (should-not (string-match-p "MONK_HOME" laptop)))
        (should-not (seq-find (lambda (l) (string-prefix-p "command agent → other" l)) lines))
        ;; the box's own policy: received checkouts, no dotfile links
        (should (member "boxcheckout ~/source/notes received t pull nil" lines))
        (should (member "boxcheckout ~/source/emacs/monk received t pull nil" lines))
        ;; the Emacs build on the pushed box alone, after the deps and the checkout
        (should (member "box user command emacs build deps" lines))
        (should (member "box user command emacs source build" lines))
        (should (member "box user directory /home/u/.local/emacs" lines))
        (should-not (member "laptop user command emacs source build" lines))
        (let ((build (seq-find (lambda (l) (string-prefix-p "build timeout" l)) lines)))
          (should build)
          (should (string-match-p "\\`build timeout 7200 require (\"/home/u/.local/emacs\" \"~/source/emacs/emacs\" \"emacs build deps\")" build))
          (should (string-match-p "git -C /home/u/source/emacs/emacs rev-parse HEAD" build))
          (should (string-match-p "-mmin -1440" build)))
        (should-not (seq-find (lambda (l) (string-match-p "\\`box user symlink" l)) lines))
        (should (member "laptop user symlink ~/.gitconfig" lines))))))

(provide 'monk-test)
;;; monk-test.el ends here
