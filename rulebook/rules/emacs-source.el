;;; emacs-source.el --- Rule: Emacs built from a checkout into a prefix, no root needed  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Teodor Zlatanov
;; Licensed under the Apache License, Version 2.0; see rulebook.el.

;;; Commentary:

;; The Linux counterpart of the emacs-build rule: a Mac gets Emacs from
;; brew, a Linux box without root builds it from the master checkout
;; the dev rule keeps (`monastery-emacs-checkout') into a prefix of its
;; own.  `configure', `make', `make install', and a stamp with the
;; commit built, so a converge after a moved HEAD rebuilds and one
;; after an unchanged HEAD does nothing.  Master moves many times a
;; day; `monastery-emacs-source-rebuild-hours' says how fresh a build
;; may be before a moved HEAD rebuilds it again.
;;
;; Headers the box lacks (libgccjit for native compilation, sqlite3,
;; tree-sitter) come from Debian packages when `monastery-emacs-source-debs'
;; names them: `apt-get download' needs no privilege, `dpkg -x' unpacks
;; into PREFIX/deps, and the build gets -I, -L, an rpath and a
;; PKG_CONFIG_PATH pointing there.  The installed Emacs then finds those
;; libraries through its rpath, with nothing installed system-wide.
;;
;; List the rule with a guard for the machines that build:
;;   (emacs-source :when (class pushed))
;; The machine's agent keeps running on whatever Emacs started it; the
;; built one is for sessions and tests.

;;; Code:

(require 'rulebook)

(defvar monastery-emacs-checkout)

(defvar monastery-emacs-source-prefix "~/.local/emacs"
  "Where the built Emacs is installed: bin/emacs, and emacs.commit, the stamp.")

(defvar monastery-emacs-source-configure-flags
  '("--with-native-compilation" "--with-tree-sitter" "--with-sqlite3"
    "--with-gnutls" "--with-xml2" "--without-x" "--without-pop")
  "Arguments to `configure' after the prefix.
The default is a headless Emacs with everything Monk and a test
session use; `--with-x' and a toolkit are for a box with a display.")

(defvar monastery-emacs-source-debs nil
  "Debian packages unpacked under the prefix for the build.
For what the box lacks and you cannot install.  Package names as
`apt-get download' takes them, the -dev ones: libgccjit-14-dev,
libsqlite3-dev, libtree-sitter-dev.  Each comes with the runtime
library it depends on, whatever version that package name carries
\(libtree-sitter0.22 for libtree-sitter-dev).  Nil builds against the
system alone.")

(defvar monastery-emacs-source-rebuild-hours 24
  "A build younger than this is kept though HEAD moved on.
0 rebuilds on every move.")

(defvar monastery-emacs-source-jobs nil
  "Parallel make jobs; nil means the machine's processor count.")

(defvar monastery-emacs-source-build-seconds 7200
  "How long one build may take before Monk stops it.")

(defconst rule-emacs-source-stamp "emacs.commit"
  "File under the prefix: the commit the installed Emacs was built from.")

(defconst rule-emacs-source-deps-subdirectory "deps"
  "Directory under the prefix where the Debian packages are unpacked.")

(defconst rule-emacs-source-build-name "emacs source build"
  "The name of the build resource.")

(defconst rule-emacs-source-deps-name "emacs build deps"
  "The name of the resource that unpacks the Debian packages.")

(defun rule-emacs-source-prefix (machine)
  "Return the prefix on MACHINE, expanded, without a trailing slash."
  (directory-file-name (monk-machine-expand machine monastery-emacs-source-prefix)))

(defun rule-emacs-source-deps-stamp ()
  "Return the file name under the deps directory that records the packages there.
It carries a hash of the list, so a changed list unpacks again."
  (format ".packages-%s" (substring (sha1 (string-join (sort (copy-sequence monastery-emacs-source-debs) #'string<) "\n")) 0 12)))

(defun rule-emacs-source-deps-script (prefix)
  "Return the shell that fetches and unpacks the Debian packages under PREFIX.
A -dev package's runtime library comes along: the dependency of the
package whose name starts like it, version digits aside, so the
symlink the -dev package installs has a target."
  (let ((deps (concat prefix "/" rule-emacs-source-deps-subdirectory)))
    (format "set -e
deps=%s
tmp=$(mktemp -d)
cd \"$tmp\"
for p in %s; do
    apt-get download \"$p\"
    stem=$(printf '%%s' \"$p\" | sed -E 's/-dev$//; s/-?[0-9.]+$//')
    for d in $(apt-cache depends \"$p\" | awk -v s=\"$stem\" '$1 == \"Depends:\" && index($2, s) == 1 {print $2}'); do
        apt-get download \"$d\"
    done
done
mkdir -p \"$deps\"
for f in *.deb; do dpkg -x \"$f\" \"$deps\"; done
cd /
rm -rf \"$tmp\"
printf '%%s\\n' %s > \"$deps/%s\"
"
            (shell-quote-argument deps)
            (mapconcat #'shell-quote-argument monastery-emacs-source-debs " ")
            (mapconcat #'shell-quote-argument monastery-emacs-source-debs " ")
            (rule-emacs-source-deps-stamp))))

(defun rule-emacs-source-build-script (checkout prefix)
  "Return the shell that builds Emacs from CHECKOUT into PREFIX, stamp included.
With a deps directory under PREFIX, the compiler and the linker look
there too, and the binary carries an rpath to it."
  (format "set -e
cd %s
prefix=%s
deps=$prefix/%s
if [ -d \"$deps\" ]; then
    arch=$(gcc -print-multiarch)
    gccdir=$(ls -d \"$deps\"/usr/lib/gcc/\"$arch\"/* 2>/dev/null | tail -1)
    export CPPFLAGS=\"-I$deps/usr/include${gccdir:+ -I$gccdir/include} ${CPPFLAGS:-}\"
    export LDFLAGS=\"-L$deps/usr/lib/$arch${gccdir:+ -L$gccdir} -Wl,-rpath,$deps/usr/lib/$arch${gccdir:+ -Wl,-rpath,$gccdir} ${LDFLAGS:-}\"
    export PKG_CONFIG_PATH=\"$deps/usr/lib/$arch/pkgconfig:$deps/usr/share/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}\"
    export LD_LIBRARY_PATH=\"$deps/usr/lib/$arch${gccdir:+:$gccdir}${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"
fi
[ -x configure ] || ./autogen.sh
./configure --prefix=\"$prefix\" %s
make -j%s
make install
git rev-parse HEAD > \"$prefix/%s\"
"
          (shell-quote-argument checkout)
          (shell-quote-argument prefix)
          rule-emacs-source-deps-subdirectory
          (mapconcat #'shell-quote-argument monastery-emacs-source-configure-flags " ")
          (if monastery-emacs-source-jobs (format "%d" monastery-emacs-source-jobs) "$(nproc)")
          rule-emacs-source-stamp))

(defun rule-emacs-source-current-script (checkout prefix)
  "Return the shell that exits 0 when the Emacs under PREFIX needs no build.
Current: the binary and the stamp exist and the stamp names CHECKOUT's
HEAD; or HEAD moved but the stamp is younger than
`monastery-emacs-source-rebuild-hours'."
  (format "stamp=%s/%s
[ -x %s/bin/emacs ] || exit 1
[ -f \"$stamp\" ] || exit 1
[ \"$(cat \"$stamp\")\" = \"$(git -C %s rev-parse HEAD)\" ] && exit 0
[ %d -gt 0 ] && [ -n \"$(find \"$stamp\" -mmin -%d 2>/dev/null)\" ]
"
          (shell-quote-argument prefix) rule-emacs-source-stamp
          (shell-quote-argument prefix)
          (shell-quote-argument checkout)
          monastery-emacs-source-rebuild-hours
          (* 60 monastery-emacs-source-rebuild-hours)))

(defun rule-emacs-source (m)
  "Emacs built from `monastery-emacs-checkout' into the prefix on M.
Nothing without the checkout variable.  The build requires the
checkout resource where the dev rule makes it, so a fresh push or
pull is what gets built."
  (when monastery-emacs-checkout
    (let* ((checkout (monk-machine-expand m monastery-emacs-checkout))
           (prefix (rule-emacs-source-prefix m))
           (cloned (rulebook-project-checkout m monastery-emacs-checkout))
           (deps (and monastery-emacs-source-debs t)))
      (monk-directory prefix :tags '(emacs emacs-source))
      (when deps
        (monk-command rule-emacs-source-deps-name "sh"
                      :args (list "-c" (rule-emacs-source-deps-script prefix))
                      :creates (format "%s/%s/%s" prefix rule-emacs-source-deps-subdirectory (rule-emacs-source-deps-stamp))
                      :timeout 1800
                      :require (list prefix)
                      :tags '(emacs emacs-source)))
      (monk-command rule-emacs-source-build-name "sh"
                    :args (list "-c" (rule-emacs-source-build-script checkout prefix))
                    :unless (list "sh" "-c" (rule-emacs-source-current-script checkout prefix))
                    :timeout monastery-emacs-source-build-seconds
                    :only-if (lambda (machine)
                               (file-exists-p (monk-machine-path machine (concat monastery-emacs-checkout "/configure.ac"))))
                    :require (append (list prefix)
                                     (and cloned (list monastery-emacs-checkout))
                                     (and deps (list rule-emacs-source-deps-name)))
                    :order 'last
                    :tags '(emacs emacs-source)))))

(provide 'rule-emacs-source)
;;; emacs-source.el ends here
