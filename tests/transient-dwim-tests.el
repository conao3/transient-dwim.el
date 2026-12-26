;;; transient-dwim-tests.el --- Tests for transient-dwim  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/transient-dwim.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise the real menus and their keymaps in batch Emacs.


;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'transient-dwim)
(require 'dired)
(require 'image-dired)
(require 'org)

(define-derived-mode transient-dwim-tests-org-mode org-mode "Test Org")
(defvar ein:notebook-mode)

(defmacro transient-dwim-tests--with-buffer (&rest body)
  "Run BODY in a selected buffer with real Transient key handling."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (let ((transient-detect-key-conflicts t))
         (unwind-protect
             (progn ,@body)
           (dotimes (_ 2)
             (when (eq (key-binding (kbd "C-g")) 'transient-quit-one)
               (execute-kbd-macro (kbd "C-g")))))))))

(defun transient-dwim-tests--keys (prefix)
  "Assert that PREFIX has unique, interactive keys and return them."
  ;; Before Transient 0.13, inactive suffix objects are omitted entirely.
  (let ((inactive-slot 'inactive) keys)
    (dolist (suffix (transient-suffixes prefix))
      (unless (and (slot-exists-p suffix inactive-slot)
                   (eieio-oref suffix inactive-slot))
        (let* ((key (oref suffix key))
               (event (if (stringp key) (kbd key) key))
               (command (oref suffix command)))
          (ert-info ((format "In %S, key %s invokes %S" prefix key command))
            (should (commandp command))
            (should-not (member event keys)))
          (push event keys))))
    keys))

(ert-deftest transient-dwim-test-dired-dispatch ()
  (transient-dwim-tests--with-buffer
    (setq major-mode 'dired-mode)
    (let (marked)
      (cl-letf (((symbol-function 'dired-mark)
                 (lambda () (interactive) (setq marked t)))
                ((symbol-function 'dired-filter-mode) nil)
                ((symbol-function 'dired-narrow) nil)
                ((symbol-function 'transient-dwim--feature-available-p) #'ignore))
        (call-interactively #'transient-dwim-dispatch)
        (should (eq (key-binding (kbd "M-$")) 'dired-hide-all))
        (let ((keys (transient-dwim-tests--keys 'transient-dwim-dispatch)))
          (dolist (key '("/" "n" "V"))
            (should-not (member (kbd key) keys))))
        (execute-kbd-macro (kbd "m m"))
        (should marked)))))

(ert-deftest transient-dwim-test-dired-extension-keys ()
  (transient-dwim-tests--with-buffer
    (setq major-mode 'dired-mode)
    (cl-letf (((symbol-function 'dired-filter-mode) (lambda () (interactive)))
              ((symbol-function 'dired-narrow) (lambda () (interactive)))
              ((symbol-function 'transient-dwim--feature-available-p)
               (lambda (feature) (eq feature 'dired-git))))
      (call-interactively #'transient-dwim-dispatch)
      (should (eq (key-binding (kbd "/")) 'dired-filter-mode))
      (should (eq (key-binding (kbd "n")) 'dired-narrow))
      (should (eq (key-binding (kbd "V")) 'transient-dwim-dired-mode--git))
      (transient-dwim-tests--keys 'transient-dwim-dispatch))))

(ert-deftest transient-dwim-test-derived-org-dispatch ()
  (transient-dwim-tests--with-buffer
    (transient-dwim-tests-org-mode)
    (insert "* TODO Verify dispatch\n")
    (goto-char (point-min))
    (let ((org-use-fast-todo-selection nil))
      (call-interactively #'transient-dwim-dispatch)
      (should (eq (key-binding (kbd "t")) 'org-todo))
      (transient-dwim-tests--keys 'transient-dwim-dispatch)
      (execute-kbd-macro (kbd "t"))
      (should (equal (org-get-todo-state) "DONE")))))

(ert-deftest transient-dwim-test-lisp-dispatch ()
  (transient-dwim-tests--with-buffer
    (emacs-lisp-mode)
    (call-interactively #'transient-dwim-dispatch)
    (should (eq (key-binding (kbd "c")) 'check-parens))
    (transient-dwim-tests--keys 'transient-dwim-dispatch)
    (insert "(")
    (should-error (call-interactively (key-binding (kbd "c")))
                  :type 'user-error)))

(ert-deftest transient-dwim-test-help-from-plain-text ()
  (transient-dwim-tests--with-buffer
    (text-mode)
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key (kbd "M-=") #'transient-dwim-dispatch)
    (execute-kbd-macro (kbd "M-="))
    (should (eq (key-binding (kbd "M-o")) 'transient-dwim-org))
    (let ((keys (transient-dwim-tests--keys 'transient-dwim-dispatch)))
      (dolist (key '("mm" "t" "b"))
        (should-not (member (kbd key) keys))))
    (execute-kbd-macro (kbd "M-h"))
    (should (eq (key-binding (kbd "m")) 'describe-mode))
    (transient-dwim-tests--keys 'transient-dwim-help)
    (execute-kbd-macro (kbd "m"))
    (with-current-buffer (help-buffer)
      (should (string-match-p "Text mode" (buffer-string))))))

(ert-deftest transient-dwim-test-image-thumbnail-dispatch ()
  (transient-dwim-tests--with-buffer
    (setq major-mode 'image-dired-thumbnail-mode)
    (call-interactively #'transient-dwim-dispatch)
    (should (eq (key-binding (kbd "RET")) 'transient-dwim--image-display-this))
    (transient-dwim-tests--keys 'transient-dwim-dispatch)))

(ert-deftest transient-dwim-test-image-version-fallback ()
  (cl-letf (((symbol-function 'image-dired-display-this)
             (lambda () (interactive) 'current))
            ((symbol-function 'image-dired-display-thumbnail-original-image)
             (lambda () (interactive) 'legacy)))
    (should (eq (call-interactively #'transient-dwim--image-display-this)
                'current))
    (cl-letf (((symbol-function 'image-dired-display-this) (lambda () nil)))
      (should (eq (call-interactively #'transient-dwim--image-display-this)
                  'legacy)))
    (cl-letf (((symbol-function 'image-dired-display-this) nil)
              ((symbol-function 'image-dired-display-thumbnail-original-image)
               nil))
      (should-error (call-interactively #'transient-dwim--image-display-this)
                    :type 'user-error))))

(ert-deftest transient-dwim-test-ein-dispatch-overlap ()
  (cl-letf (((symbol-function 'ein:notebooklist-reload)
             (lambda () (interactive)))
            ((symbol-function 'ein:worksheet-execute-cell)
             (lambda () (interactive)))
            ((symbol-function 'ein:notebook-save-notebook-command)
             (lambda () (interactive))))
    (transient-dwim-tests--with-buffer
      (setq major-mode 'ein:notebooklist-mode)
      (setq-local ein:notebook-mode t)
      (call-interactively #'transient-dwim-dispatch)
      (should (eq (key-binding (kbd "g")) 'ein:notebooklist-reload))
      (should-not (eq (key-binding (kbd "RET")) 'ein:worksheet-execute-cell))
      (transient-dwim-tests--keys 'transient-dwim-dispatch))
    (transient-dwim-tests--with-buffer
      (setq major-mode 'ein:notebook-mode)
      (call-interactively #'transient-dwim-dispatch)
      (should (eq (key-binding (kbd "RET")) 'ein:worksheet-execute-cell))
      (transient-dwim-tests--keys 'transient-dwim-dispatch))
    (transient-dwim-tests--with-buffer
      (text-mode)
      (setq-local ein:notebook-mode t)
      (call-interactively #'transient-dwim-dispatch)
      (should (eq (key-binding (kbd "RET")) 'ein:worksheet-execute-cell))
      (transient-dwim-tests--keys 'transient-dwim-dispatch))
    (transient-dwim-tests--with-buffer
      (setq major-mode 'dired-mode)
      (setq-local ein:notebook-mode t)
      (call-interactively #'transient-dwim-dispatch)
      (should (eq (key-binding (kbd "s")) 'dired-sort-toggle-or-edit))
      (transient-dwim-tests--keys 'transient-dwim-dispatch))))

(ert-deftest transient-dwim-test-built-in-submenus ()
  (dolist (entry '((transient-dwim-org "M-o" org-capture)
                   (transient-dwim-dired-mode--image "d" image-dired-display-thumbs)
                   (transient-dwim-dired-mode--epa "e" epa-dired-do-encrypt)))
    (transient-dwim-tests--with-buffer
      (pcase-let ((`(,prefix ,key ,command) entry))
        (call-interactively prefix)
        (should (eq (key-binding (kbd key)) command))
        (transient-dwim-tests--keys prefix)))))

(ert-deftest transient-dwim-test-optional-submenu-rechecks-commands ()
  (let ((original-require (symbol-function 'require))
        (loaded nil))
    (cl-letf (((symbol-function 'dired-git-commit) nil)
              ((symbol-function 'dired-git-stage) nil)
              ((symbol-function 'require)
               (lambda (feature &optional file noerror)
                 (if (eq feature 'dired-git)
                     (progn
                       (should-not file)
                       (should noerror)
                       (setq loaded t)
                       (fset 'dired-git-commit (lambda () (interactive)))
                       'dired-git)
                   (funcall original-require feature file noerror)))))
      (transient-dwim-tests--with-buffer
        (call-interactively #'transient-dwim-dired-mode--git)
        (should loaded)
        (should (eq (key-binding (kbd "c")) 'dired-git-commit))
        (should-not (eq (key-binding (kbd "S")) 'dired-git-stage))
        (transient-dwim-tests--keys 'transient-dwim-dired-mode--git))
      (fset 'dired-git-stage (lambda () (interactive)))
      (transient-dwim-tests--with-buffer
        (call-interactively #'transient-dwim-dired-mode--git)
        (should (eq (key-binding (kbd "S")) 'dired-git-stage))
        (transient-dwim-tests--keys 'transient-dwim-dired-mode--git)))))

;; Adding a dynamic group relies on the documented `:setup-children' keyword.
(ert-deftest transient-dwim-test-optional-submenu-keeps-dynamic-group ()
  (let* ((prefix 'transient-dwim-dired-mode--git)
         (original-require (symbol-function 'require))
         (layout (copy-tree (get prefix 'transient--layout) t)))
    (unwind-protect
        (cl-letf (((symbol-function 'dired-git-commit)
                   (lambda () (interactive)))
                  ((symbol-function 'transient-dwim-tests--dynamic-children)
                   (lambda (_)
                     (transient-parse-suffixes
                      prefix '(("C-a" "Dynamic" apropos-command)))))
                  ((symbol-function 'require)
                   (lambda (feature &optional file noerror)
                     (or (eq feature 'dired-git)
                         (funcall original-require feature file noerror)))))
          (transient-append-suffix prefix '(0 -1)
            ["Dynamic" :setup-children transient-dwim-tests--dynamic-children])
          (transient-dwim-tests--with-buffer
            (call-interactively prefix)
            (should (eq (key-binding (kbd "C-a")) 'apropos-command))
            (should (eq (key-binding (kbd "c")) 'dired-git-commit))
            (transient-dwim-tests--keys prefix)))
      (put prefix 'transient--layout layout))))

(ert-deftest transient-dwim-test-absent-submenu-dependency ()
  (let ((original-require (symbol-function 'require)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional file noerror)
                 (unless (eq feature 'dired-git)
                   (funcall original-require feature file noerror)))))
      (let ((err (should-error
                  (call-interactively #'transient-dwim-dired-mode--git)
                  :type 'user-error)))
        (should (equal (error-message-string err)
                       "Install dired-git to use this menu"))))))

(ert-deftest transient-dwim-test-magit-commit-argument-menu ()
  (should (transient-get-suffix 'transient-dwim-magit 'magit-commit))
  (should-error (transient-get-suffix 'transient-dwim-magit "-e")))

(ert-deftest transient-dwim-test-magit-feature-checkout ()
  (let (action)
    (cl-letf (((symbol-function 'magit-checkout)
               (lambda (&rest args) (setq action (cons 'checkout args))))
              ((symbol-function 'magit-branch-and-checkout)
               (lambda (&rest args) (setq action (cons 'create args))))
              ((symbol-function 'magit-local-branch-p) (lambda (_) t)))
      (transient-dwim-magit-feature-checkout)
      (should (equal action '(checkout "feature")))
      (cl-letf (((symbol-function 'magit-local-branch-p) #'ignore))
        (transient-dwim-magit-feature-checkout)
        (should (equal action '(create "feature" "origin/master")))))))

(ert-deftest transient-dwim-test-magit-feature-pull-request ()
  (let (username push-remote remotes command)
    (cl-letf (((symbol-function 'magit-get-current-branch)
               (lambda () "feature"))
              ((symbol-function 'magit-get) (lambda (&rest _) username))
              ((symbol-function 'magit-get-push-remote)
               (lambda (&rest _) push-remote))
              ((symbol-function 'magit-remote-p)
               (lambda (name)
                 (cl-assert (stringp name))
                 (and (member name remotes) t)))
              ((symbol-function 'shell-command)
               (lambda (cmd &rest _) (setq command cmd))))
      (pcase-dolist
          (`(,name ,push ,existing ,expected)
           '(("login" nil ("origin" "login")
              ": && git push login && hub pull-request &")
             ("login" "origin" ("origin" "login")
              ": && git push login && hub pull-request &")
             ("login" nil ("origin")
              "hub fork --remote-name login && git push login && hub pull-request &")
             ("Test User" "fork" ("origin" "fork")
              ": && git push fork && hub pull-request &")
             (nil "fork" ("origin" "fork")
              ": && git push fork && hub pull-request &")
             ("Test User" nil ("origin") nil)
             ("Test User" "missing" ("origin") nil)
             (nil nil ("origin") nil)))
        (setq username name push-remote push remotes existing command nil)
        (ert-info ((format "user.name %S, push remote %S, remotes %S"
                           name push existing))
          (if expected
              (transient-dwim-magit-feature-pull-request)
            (should-error (transient-dwim-magit-feature-pull-request)
                          :type 'user-error))
          (should (equal command expected)))))))

(defun transient-dwim-tests--git (&rest args)
  "Run Git with ARGS in `default-directory' and return its trimmed output."
  (with-temp-buffer
    (let ((status (apply #'call-process "git" nil t nil args)))
      (ert-info ((format "git %S: %s" args (buffer-string)))
        (should (eql status 0))))
    (string-trim (buffer-string))))

(ert-deftest transient-dwim-test-magit-merge-remote-master ()
  (skip-unless (and (executable-find "git") (require 'magit nil t)))
  (let* ((root (file-name-as-directory
                (make-temp-file "transient-dwim-tests-" t)))
         (work (expand-file-name "work/" root))
         (process-environment
          (append (list (concat "HOME=" root)
                        "GIT_CONFIG_NOSYSTEM=1"
                        "GIT_AUTHOR_NAME=Test" "GIT_AUTHOR_EMAIL=test@example.com"
                        "GIT_COMMITTER_NAME=Test"
                        "GIT_COMMITTER_EMAIL=test@example.com")
                  process-environment))
         (default-directory root)
         (buffers (buffer-list)))
    (unwind-protect
        (progn
          (transient-dwim-tests--git "init" "-q" "--bare" "remote.git")
          (transient-dwim-tests--git "init" "-q" "work")
          (let ((default-directory work))
            (transient-dwim-tests--git "checkout" "-q" "-b" "master")
            (write-region "base" nil "file" nil 'silent)
            (transient-dwim-tests--git "add" "file")
            (transient-dwim-tests--git "commit" "-q" "-m" "base")
            (transient-dwim-tests--git "remote" "add" "origin" "../remote.git")
            (transient-dwim-tests--git "push" "-q" "-u" "origin" "master")
            ;; Leave a commit on the remote master that is missing locally.
            (transient-dwim-tests--git
             "commit" "-q" "--allow-empty" "-m" "remote")
            (transient-dwim-tests--git "push" "-q")
            (transient-dwim-tests--git "reset" "-q" "--hard" "HEAD~")
            (transient-dwim-tests--git "checkout" "-q" "-b" "topic")
            (write-region "topic" nil "file" nil 'silent)
            (transient-dwim-tests--git "commit" "-q" "-a" "-m" "topic")
            (transient-dwim-tests--git "push" "-q" "-u" "origin" "topic")

            ;; A failed checkout must not pull into the topic branch.
            (write-region "dirty" nil "file" nil 'silent)
            (should-error (transient-dwim-magit-merge-remote-master)
                          :type 'user-error)
            (should (equal (magit-get-current-branch) "topic"))
            (should-not (process-live-p magit-this-process))
            (transient-dwim-tests--git "checkout" "-q" "--" "file")

            ;; Slow the checkout down, so that a pull that does not wait for it
            ;; always sees the topic branch.
            (write-region "file filter=slow" nil ".git/info/attributes" nil 'silent)
            (transient-dwim-tests--git
             "config" "filter.slow.smudge" "sleep 0.5; cat")
            (transient-dwim-magit-merge-remote-master)
            (with-timeout (30 (ert-fail "The pull did not finish"))
              (while (process-live-p magit-this-process)
                (accept-process-output magit-this-process 0.1)))
            (should (equal (magit-get-current-branch) "master"))
            (should (equal (transient-dwim-tests--git "log" "--format=%s")
                           "remote\nbase"))))
      (dolist (buffer (buffer-list))
        (unless (memq buffer buffers)
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buffer))))
      (delete-directory root t))))

;;; transient-dwim-tests.el ends here
