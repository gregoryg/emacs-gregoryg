;;; ewm-session-tests.el --- Test the login session without a compositor -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'gjg-config-test)

(ert-deftest gjg-ewm-login-session ()
  "Tangle the session in a temporary home and exercise its launch contract."
  (skip-unless (and (eq system-type 'gnu/linux) (not (zerop (user-uid)))))
  (let* ((process-environment (copy-sequence process-environment))
         (home (make-temp-file "ewm home " t))
         (default-directory (file-name-as-directory home))
         (session (expand-file-name ".local/share/ewm-session/" home))
         (launcher (expand-file-name "ewm-session" session))
         (entry (expand-file-name "ewm.desktop" session))
         (installer (expand-file-name "install.sh" session))
         (checkout (expand-file-name "projects/emacs/ewm" home))
         (module (concat checkout "/compositor/target/debug/libewm_core.so"))
         (lisp (concat checkout "/lisp")))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert-file-contents (expand-file-name "Desktop.org" gjg-config-test-repo))
            (setq buffer-file-name (expand-file-name "Desktop.org" home))
            (org-mode)
            (gjg-config-test--narrow-to-custom-id "ewm-session" "Desktop.org")
            (setenv "HOME" home)
            (should (equal (sort (org-babel-tangle) #'string<)
                           (sort (list launcher entry installer) #'string<))))
          (with-temp-buffer
            (insert-file-contents entry)
            (dolist (line '("Type=Application" "DesktopNames=ewm"
                            "Exec=/usr/local/bin/ewm-session"
                            "TryExec=/usr/local/bin/ewm-session"))
              (goto-char (point-min))
              (should (search-forward (concat line "\n") nil t))))
          (dolist (file (list launcher installer))
            (should (file-executable-p file))
            (should (zerop (call-process "/bin/bash" nil nil nil "-n" file))))
          ;; Replace the absolute binary before exercising either branch.
          (with-temp-buffer
            (insert-file-contents launcher)
            (should (search-forward "emacs=/usr/local/bin/emacs" nil t))
            (replace-match "emacs=\"$HOME/fake-emacs\"" t t)
            (write-region (point-min) (point-max) launcher nil 'silent))
          (let ((fake (expand-file-name "fake-emacs" home)))
            (with-temp-file fake
              (insert "#!/bin/bash\nprintf '%s\\n' \"$PWD\" \"$EWM_MODULE_PATH\" \"$SSH_AUTH_SOCK\" \"$@\"\nexit 37\n"))
            (set-file-modes fake #o700))
          (setenv "SSH_AUTH_SOCK" "/test/agent")
          (make-directory lisp t)
          (with-temp-file (concat lisp "/ewm.el"))
          (should (= 1 (call-process launcher nil nil nil)))
          (make-directory (file-name-directory module) t)
          (with-temp-file module)
          (should (= 2 (call-process launcher nil nil nil "--invalid")))
          (with-temp-buffer
            (should (= 37 (call-process launcher nil t nil "--check")))
            (should (search-backward "--batch" nil t))
            (should-not (string-match-p "--fg-daemon" (buffer-string))))
          (with-temp-buffer
            (should (= 37 (call-process launcher nil t nil)))
            (should (equal (split-string (buffer-string) "\n" t)
                           (list (concat checkout "/compositor") module "/test/agent"
                                 "--fg-daemon" "-L" lisp "-l" "ewm" "-f" "ewm-start-module")))))
      (delete-directory home t))))

(provide 'ewm-session-tests)
;;; ewm-session-tests.el ends here
