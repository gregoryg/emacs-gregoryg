;;; gjg-window-tests.el --- Frame-local navigation tests  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'gjg-config-test)

(gjg-config-test-load "README.org" "window-navigation")

(declare-function gjg/other-window "ext:README.org" ())
(declare-function gjg/frame-windows "ext:README.org" ())
(declare-function gjg/window-number-label "ext:README.org" ())

(ert-deftest gjg-window-toggle ()
  (save-window-excursion
    (delete-other-windows)
    (cl-letf (((symbol-function 'gjg/switch-to-other-buffer) (lambda () 'toggled)))
      (should (eq (gjg/other-window) 'toggled)))
    (let ((second (split-window-right)))
      (gjg/other-window)
      (should (eq (selected-window) second))
      (should-not (gjg/window-number-label)))))

(ert-deftest gjg-window-stable-numbers ()
  (save-window-excursion
    (delete-other-windows)
    (let ((first (selected-window))
          (right (split-window-right))
          (bottom (split-window-below)))
      (select-window right)
      (should (equal (gjg/frame-windows) (list first bottom right)))
      (should (equal (gjg/window-number-label) " 3 "))
      (let ((read-char-choice-use-read-key t)
            (unread-command-events '(?2)))
        (gjg/other-window))
      (should (eq (selected-window) bottom))
      (should (equal (gjg/window-number-label) " 2 ")))))

(ert-deftest gjg-window-double-digits ()
  (save-window-excursion
    (delete-other-windows)
    (let ((window-min-width 2))
      (dotimes (_ 9) (split-window-right 6) (other-window 1)))
    (select-window (frame-first-window))
    (cl-letf (((symbol-function 'read-number) (lambda (_) 11)))
      (should-error (gjg/other-window) :type 'user-error))
    (cl-letf (((symbol-function 'read-number) (lambda (_) 10)))
      (gjg/other-window)
      (should (equal (gjg/window-number-label) " 10 ")))))

(provide 'gjg-window-tests)
;;; gjg-window-tests.el ends here
