;;; recompile.el --- Recompile packages built by another Emacs major -*- lexical-binding: t -*-

;; Package bytecode is not portable across Emacs majors. Macros such as
;; `compat-call' and `static-if' pick a branch when the file is compiled:
;; marginalia built on Emacs 30 calls `compat--seconds-to-string', which
;; compat does not define on 31, and the file annotator died with
;; void-function. package.el only compiles a package when it installs it, so
;; an Emacs upgrade leaves every .elc under elpa/ as the old Emacs built it.

(load (expand-file-name "early-init.el" user-emacs-directory) nil t)
(require 'package)
;; Loaded before `byte-compile-warnings' is let-bound below; binding it first
;; makes the binding lexical and the defcustom then signals.
(require 'bytecomp)

(defun recompile--major (elc)
  "Return the major version of the Emacs that wrote ELC, or nil."
  (with-temp-buffer
    (insert-file-contents-literally elc nil 0 512)
    (and (re-search-forward "in Emacs version \\([0-9]+\\)" nil t)
         (string-to-number (match-string 1)))))

;; A run that died after deleting the bytecode leaves nothing to read a
;; version from, so a package with no .elc at all counts as stale too.
(defun recompile--uncompiled-p (desc)
  (let ((dir (package-desc-dir desc)))
    (and (stringp dir)
         (string-prefix-p (expand-file-name "elpa/" user-emacs-directory) dir)
         (null (directory-files-recursively dir "\\.elc\\'")))))

(package-initialize)

(let* ((elpa (expand-file-name "elpa" user-emacs-directory))
       (elcs (and (file-directory-p elpa)
                  (directory-files-recursively elpa "\\.elc\\'")))
       (stale (seq-remove (lambda (elc)
                            (eql (recompile--major elc) emacs-major-version))
                          elcs))
       (uncompiled (seq-filter #'recompile--uncompiled-p
                               (mapcar #'cadr package-alist))))
  (if (not (or stale uncompiled))
      (message "Package bytecode matches Emacs %d" emacs-major-version)
    (message "Recompiling packages for Emacs %d: %d stale files, %d uncompiled packages..."
             emacs-major-version (length stale) (length uncompiled))
    ;; All of them go first. A stale .elc left on `load-path' would be
    ;; loaded by a `require' from a file being compiled, and its macros
    ;; would expand the old Emacs's way into the new bytecode.
    (mapc #'delete-file elcs)
    ;; The .eln files for this Emacs were compiled with that same stale
    ;; bytecode loaded, and their names hash only the source, so nothing
    ;; else would replace them. lisp/native.el rebuilds the lot.
    (when (native-comp-available-p)
      (delete-directory (expand-file-name comp-native-version-dir
                                          (car native-comp-eln-load-path))
                        t))
    (let ((inhibit-message (member (getenv "VERBOSE") '(nil "" "0")))
          (byte-compile-warnings nil))
      (package-recompile-all)
      ;; Whatever under elpa/ is not a package package.el knows about.
      (dolist (elc elcs)
        (let ((el (substring elc 0 -1)))
          (when (and (not (file-exists-p elc)) (file-exists-p el))
            (byte-compile-file el))))
      (package-quickstart-refresh))
    (let ((missing (seq-remove #'file-exists-p elcs)))
      (when missing
        (message "Failed to recompile:\n  %s"
                 (mapconcat (lambda (elc)
                              (file-relative-name elc user-emacs-directory))
                            missing "\n  "))
        (kill-emacs 1)))
    (message "Recompiled %d package files"
             (length (directory-files-recursively elpa "\\.elc\\'")))))

;;; recompile.el ends here
