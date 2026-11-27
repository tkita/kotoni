;;; ccc-tests.el --- ERT tests for ccc.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'ccc)

;;; Test helpers

(defmacro ccc-tests--with-temp-frame (&rest body)
  (declare (indent 0) (debug t))
  `(let ((frame (make-frame '((visibility . nil)))))
     (unwind-protect
         (save-window-excursion
           (with-selected-frame frame
             ,@body))
       (delete-frame frame))))

(defun ccc-tests--color-ok-p (color)
  (and (stringp color)
       (color-defined-p color)))

;;; Frame parameter functions

(ert-deftest ccc-tests-frame-cursor-color ()
  (ccc-tests--with-temp-frame
    (ccc-set-frame-cursor-color frame "red")
    (should (equal (ccc-frame-cursor-color frame) "red"))))

(ert-deftest ccc-tests-frame-foreground-color ()
  (ccc-tests--with-temp-frame
    (ccc-set-frame-foreground-color frame "blue")
    (let ((expected (if (window-system frame)
                        "blue"
                      "unspecified-fg")))
      (should (equal (ccc-frame-foreground-color frame) expected)))))

(ert-deftest ccc-tests-frame-background-color ()
  (ccc-tests--with-temp-frame
    (ccc-set-frame-background-color frame "white")
    (let ((expected (if (window-system frame)
                        "white"
                      "unspecified-bg")))
      (should (equal (ccc-frame-background-color frame) expected)))))

;;; Setup

(ert-deftest ccc-tests-fallback-colors ()
  (ccc-tests--with-temp-frame
    (let ((frame-background-mode 'dark))
      (should (equal (ccc-fallback-cursor-color) "white"))
      (should (equal (ccc-fallback-foreground-color) "white"))
      (should (equal (ccc-fallback-background-color) "black")))
    (let ((frame-background-mode 'light))
      (should (equal (ccc-fallback-cursor-color) "black"))
      (should (equal (ccc-fallback-foreground-color) "black"))
      (should (equal (ccc-fallback-background-color) "white")))))

(ert-deftest ccc-tests-setup-new-frame ()
  (let ((frame (make-frame '((visibility . nil)))))
    (unwind-protect
        (progn
          (let ((ccc-default-cursor-color "red")
                (ccc-default-foreground-color "blue")
                (ccc-default-background-color "white"))
            (ccc-setup-new-frame frame))
          (should (equal (ccc-frame-cursor-color frame) "red"))
          (should (equal (ccc-frame-foreground-color frame) "blue"))
          (should (equal (ccc-frame-background-color frame) "white")))
      (delete-frame frame))))

;;; Buffer-local cursor color

(ert-deftest ccc-tests-set-buffer-local-cursor-color ()
  (ccc-tests--with-temp-frame
    (ccc-set-frame-cursor-color frame "red")
    (let ((buffer (get-buffer-create "*ccc-cursor-test*")))
      (unwind-protect
          (with-current-buffer buffer
            (ccc-set-buffer-local-cursor-color "blue")
            (should (equal ccc-buffer-local-cursor-color "blue")))
        (kill-buffer buffer)))))

(ert-deftest ccc-tests-clear-buffer-local-cursor-color ()
  (ccc-tests--with-temp-frame
    (ccc-set-frame-cursor-color frame "red")
    (let ((buffer (get-buffer-create "*ccc-cursor-clear-test*")))
      (unwind-protect
          (with-current-buffer buffer
            (ccc-set-buffer-local-cursor-color "blue")
            (ccc-set-cursor-color-buffer-local nil)
            (should-not ccc-buffer-local-cursor-color)
            (should (ccc-color-equal
                     (ccc-current-cursor-color)
                     "red")))
        (kill-buffer buffer)))))

(ert-deftest ccc-tests-cursor-update-restores-frame-default ()
  (ccc-tests--with-temp-frame
    (ccc-set-frame-cursor-color frame "red")
    (with-current-buffer (get-buffer-create "*ccc-cursor-fallback-test*")
      (unwind-protect
          (progn
            (setq ccc-buffer-local-cursor-color nil)
            (ccc-update-buffer-local-cursor-color)
            (should (ccc-color-equal
                     (ccc-current-cursor-color)
                     "red")))
        (kill-buffer (current-buffer))))))

;;; Foreground / background

(ert-deftest ccc-tests-set-and-clear-buffer-local-foreground ()
  (ccc-tests--with-temp-frame
    (let ((buffer (get-buffer-create "*ccc-foreground-test*")))
      (unwind-protect
          (with-current-buffer buffer
            (if (window-system frame)
                (progn
                  (ccc-set-buffer-local-foreground-color "blue")
                  (should (equal ccc-buffer-local-foreground-color "blue"))
                  (ccc-set-foreground-color-buffer-local nil)
                  (should-not ccc-buffer-local-foreground-color))
              (ccc-set-buffer-local-foreground-color "blue")
              (should (equal ccc-buffer-local-foreground-color "unspecified-fg")))
        (kill-buffer buffer))))))

(ert-deftest ccc-tests-set-and-clear-buffer-local-background ()
  (ccc-tests--with-temp-frame
    (let ((buffer (get-buffer-create "*ccc-background-test*")))
      (unwind-protect
          (with-current-buffer buffer
            (if (window-system frame)
                (progn
                  (ccc-set-buffer-local-background-color "white")
                  (should (equal ccc-buffer-local-background-color "white"))
                  (ccc-set-background-color-buffer-local nil)
                  (should-not ccc-buffer-local-background-color))
              (ccc-set-buffer-local-background-color "white")
              (should (equal ccc-buffer-local-background-color "unspecified-bg")))
        (kill-buffer buffer))))))

;;; Color equality

(ert-deftest ccc-tests-color-equal ()
  (when (ccc-tests--color-ok-p "red")
    (should (ccc-color-equal "red" "red"))
    (should (ccc-color-equal "red" "#ff0000"))))

;;; Advice synchronization

(ert-deftest ccc-tests-modify-frame-parameters-sync ()
  (ccc-tests--with-temp-frame
    (let ((ccc-buffer-local-cursor-color nil)
          (ccc-buffer-local-foreground-color nil)
          (ccc-buffer-local-background-color nil))
      (modify-frame-parameters
       frame
       '((cursor-color . "red")
         (foreground-color . "blue")
         (background-color . "white")))
      (should (equal (ccc-frame-cursor-color frame) "red"))
      (should (equal (ccc-frame-foreground-color frame) "blue"))
      (should (equal (ccc-frame-background-color frame) "white")))))

;;; Setup and cleanup

(ert-deftest ccc-tests-setup-current-colors ()
  (ccc-tests--with-temp-frame
    (ccc-setup-current-colors)
    (should (equal ccc-default-cursor-color
                   (ccc-current-cursor-color)))
    (should (equal ccc-default-foreground-color
                   (ccc-current-foreground-color)))
    (should (equal ccc-default-background-color
                   (ccc-current-background-color)))
    (should (equal (ccc-frame-cursor-color frame)
                   (ccc-current-cursor-color)))
    (should (equal (ccc-frame-foreground-color frame)
                   (ccc-current-foreground-color)))
    (should (equal (ccc-frame-background-color frame)
                   (ccc-current-background-color)))))

(ert-deftest ccc-tests-clear-buffer-local-foreground-color ()
  (when (window-system)
    (ccc-tests--with-temp-frame
      (ccc-set-frame-foreground-color frame "blue")
      (let ((buffer (get-buffer-create "*ccc-foreground-clear-test*")))
        (unwind-protect
            (with-current-buffer buffer
              (ccc-set-buffer-local-foreground-color "red")
              (ccc-set-foreground-color-buffer-local nil)
              (should-not ccc-buffer-local-foreground-color)
              (should (ccc-color-equal
                       (ccc-current-foreground-color)
                       "blue")))
          (kill-buffer buffer))))))

(ert-deftest ccc-tests-clear-buffer-local-background-color ()
  (when (window-system)
    (ccc-tests--with-temp-frame
      (ccc-set-frame-background-color frame "white")
      (let ((buffer (get-buffer-create "*ccc-background-clear-test*")))
        (unwind-protect
            (with-current-buffer buffer
              (ccc-set-buffer-local-background-color "black")
              (ccc-set-background-color-buffer-local nil)
              (should-not ccc-buffer-local-background-color)
              (should (ccc-color-equal
                       (ccc-current-background-color)
                       "white")))
          (kill-buffer buffer))))))

(provide 'ccc-tests)
;;; ccc-tests.el ends here
