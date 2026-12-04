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

;; Test definitions for `transient-dwim'.


;;; Code:

(require 'buttercup)
(require 'dired)
(require 'org)
(require 'transient-dwim)

(defun transient-dwim-tests--bindings ()
  "Initialize the dispatcher and return its active bindings."
  (let* ((prefix 'transient-dwim-dispatch)
         (transient--prefix (transient--init-prefix prefix nil))
         (transient--suffixes
          (transient--flatten-suffixes (transient--init-suffixes prefix)))
         (transient-detect-key-conflicts t)
         (keymap (transient--make-transient-map)))
    (mapcar (lambda (suffix)
              (let ((key (oref suffix key)))
                (cons key (lookup-key keymap (kbd key)))))
            (seq-remove (lambda (suffix) (oref suffix inactive))
                        transient--suffixes))))

(describe "DWIM dispatch"
  (it "offers real Dired commands without advertising absent extensions"
    (spy-on 'locate-library :and-return-value nil)
    (cl-letf (((symbol-function 'dired-filter-mode) nil)
              ((symbol-function 'dired-narrow) nil))
      (with-temp-buffer
        (setq major-mode 'dired-mode)
        (let ((bindings (transient-dwim-tests--bindings)))
          (expect (alist-get "mm" bindings nil nil #'equal) :to-be 'dired-mark)
          (expect (alist-get "M-$" bindings nil nil #'equal) :to-be 'dired-hide-all)
          (dolist (key '("/" "n" "V"))
            (expect (assoc key bindings) :not :to-be-truthy))))))

  (it "offers Dired extensions when available"
    (spy-on 'locate-library :and-return-value "/test/dired-git.el")
    (cl-letf (((symbol-function 'dired-filter-mode) (lambda () (interactive)))
              ((symbol-function 'dired-narrow) (lambda () (interactive))))
      (with-temp-buffer
        (setq major-mode 'dired-mode)
        (let ((bindings (transient-dwim-tests--bindings)))
          (expect (alist-get "/" bindings nil nil #'equal) :to-be 'dired-filter-mode)
          (expect (alist-get "n" bindings nil nil #'equal) :to-be 'dired-narrow)
          (expect (alist-get "V" bindings nil nil #'equal)
                  :to-be 'transient-dwim-dired-mode--git)))))

  (it "dispatches Org editing commands in buffers derived from Org mode"
    (define-derived-mode transient-dwim-tests-org-mode org-mode "Test Org")
    (with-temp-buffer
      (transient-dwim-tests-org-mode)
      (insert "* TODO Verify dispatch\n")
      (goto-char (point-min))
      (let ((command (alist-get "t" (transient-dwim-tests--bindings) nil nil #'equal))
            (org-use-fast-todo-selection nil))
        (call-interactively command)
        (expect (org-get-todo-state) :to-equal "DONE"))))

  (it "dispatches Emacs Lisp commands in Emacs Lisp buffers"
    (with-temp-buffer
      (emacs-lisp-mode)
      (let ((command (alist-get "c" (transient-dwim-tests--bindings) nil nil #'equal)))
        (expect command :to-be 'check-parens)
        (insert "(")
        (expect (call-interactively command) :to-throw 'user-error))))

  (it "keeps global commands available in a plain text buffer"
    (with-temp-buffer
      (text-mode)
      (let ((bindings (transient-dwim-tests--bindings)))
        (expect (alist-get "M-o" bindings nil nil #'equal) :to-be 'transient-dwim-org)
        (expect (assoc "mm" bindings) :not :to-be-truthy)
        (expect (assoc "t" bindings) :not :to-be-truthy)
        (expect (assoc "b" bindings) :not :to-be-truthy))))

  (it "uses the thumbnail preset in Image-Dired buffers"
    (require 'image-dired)
    (with-temp-buffer
      (setq major-mode 'image-dired-thumbnail-mode)
      (expect (alist-get "RET" (transient-dwim-tests--bindings) nil nil #'equal)
              :to-be 'transient-dwim--image-display-this)))

  (it "prefers the current Image-Dired display command"
    (cl-letf (((symbol-function 'image-dired-display-this)
               (lambda () (interactive) 'current)))
      (expect (call-interactively #'transient-dwim--image-display-this)
              :to-be 'current)))

  (it "falls back to the Image-Dired display command in Emacs 28"
    (cl-letf (((symbol-function 'image-dired-display-this) nil)
              ((symbol-function 'image-dired-display-thumbnail-original-image)
               (lambda () (interactive) 'legacy)))
      (expect (call-interactively #'transient-dwim--image-display-this)
              :to-be 'legacy)))

  (it "loads the submenu's feature before setting up its commands"
    (spy-on 'require :and-return-value 'dired-git)
    (spy-on 'transient-setup :and-call-fake
            (lambda (prefix)
              (expect 'require :to-have-been-called-with 'dired-git nil t)
              (expect prefix :to-be 'transient-dwim-dired-mode--git)))
    (call-interactively #'transient-dwim-dired-mode--git)
    (expect 'transient-setup :to-have-been-called))

  (it "explains the missing dependency when a submenu is called directly"
    (spy-on 'require :and-return-value nil)
    (expect (call-interactively #'transient-dwim-dired-mode--git)
            :to-throw 'user-error '("Install dired-git to use this menu")))

  (it "honors explicit docstrings and shows dependency metadata"
    (expect (documentation 'transient-dwim-dispatch)
            :to-equal "Show commands for the current mode and installed packages.")
    (expect (documentation 'transient-dwim-org) :to-match "org (builtin)")))

(describe "Magit shortcuts"
  (it "uses Magit's commit prefix for selecting commit arguments"
    (expect (transient-get-suffix 'transient-dwim-magit 'magit-commit)
            :to-be-truthy)
    (expect (transient-get-suffix 'transient-dwim-magit "-e") :to-throw 'error))

  (it "checks out an existing feature branch"
    (spy-on 'magit-local-branch-p :and-return-value t)
    (spy-on 'magit-checkout)
    (spy-on 'magit-branch-and-checkout)
    (transient-dwim-magit-feature-checkout)
    (expect 'magit-checkout :to-have-been-called-with "feature")
    (expect 'magit-branch-and-checkout :not :to-have-been-called))

  (it "creates the feature branch from origin/master when needed"
    (spy-on 'magit-local-branch-p :and-return-value nil)
    (spy-on 'magit-branch-and-checkout)
    (transient-dwim-magit-feature-checkout)
    (expect 'magit-branch-and-checkout :to-have-been-called-with
            "feature" "origin/master")))

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; transient-dwim-tests.el ends here
