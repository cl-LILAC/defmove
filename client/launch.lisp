(require :asdf)
(flet ((system (variable file)
         (asdf:load-asd (truename (merge-pathnames file (uiop:ensure-directory-pathname (uiop:getenv variable)))))))
  (system "GLISP_DIR" "glisp.asd")
  (system "GENERIX_DIR" "generix.asd")
  (asdf:load-asd (truename "defmove.asd"))
  (asdf:load-system "defmove/generix"))
(in-package :generix.session)
(let* ((smoke (equal "yes" (uiop:getenv "DEFMOVE_SMOKE")))
       (generix.front-panel:*front-panel-async-probes-p* nil)
       (s (make-workspace-session :width 1280 :height 862 :headless-p smoke :nested-p (not smoke)
                                  :launch-listener-p nil :launch-inspector-p nil)))
  (unwind-protect
       (let ((window (invoke-command 'defmove.generix:open-defmove nil)))
         (generix.theme:switch-theme :litho-charcoal)
         (if smoke
             (progn
               (load (merge-pathnames "tests/test-helpers.lisp"
                                      (uiop:ensure-directory-pathname (uiop:getenv "GENERIX_DIR"))))
               (load "tests/window.lisp")
               (uiop:symbol-call :defmove.generix :smoke s window))
             ;; Closing the outer window removes the only output, so stop then too.
             (loop while (and (session-running-p s) (native-window-live-p window)
                              (engine-output-ready-p (session-engine s)))
                   do (session-step s :timeout-ms (if (defmove.generix:moving-p s) 8 120)))))
    (destroy-desktop-session s)))
