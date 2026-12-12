;;; transient-posframe.el --- Helpers for displaying Transient menus -*- lexical-binding: t; -*-

(defun +my/transient-posframe-display-buffer (buffer alist)
  "Display transient BUFFER in a child frame."
  (when (and (fboundp 'posframe-show)
             (fboundp 'posframe-workable-p)
             (posframe-workable-p))
    (let ((pf (posframe-show
               buffer
               :poshandler #'posframe-poshandler-frame-bottom-center
               :accept-focus nil
               :font "ComicShannsMono Nerd Font 8"
               :min-width 40
               :border-width 2
               :border-color "gray50")))
      (save-selected-window (redisplay t))
      (and (frame-live-p pf) (frame-root-window pf)))))

;; `transient--fit-window-to-buffer' calls `fit-frame-to-buffer' when the
;; window has no parent (i.e. posframe root window).  The posframe child frame
;; shares the parent frame's minibuffer window; `fit-frame-to-buffer' includes
;; that shared window in its layout calculation and resizes it, causing the
;; parent frame's minibuffer to grow unexpectedly.  Skip `fit-frame-to-buffer'
;; for child frames and fit the window directly instead.
(defun +my/transient--fit-window-skip-child-frame-a (orig-fn window)
  (if (frame-parameter (window-frame window) 'parent-frame)
      (let ((fit-window-to-buffer-horizontally t)
            (window-resize-pixelwise t)
            (window-size-fixed nil))
        (set-window-parameter window 'window-preserved-size nil)
        (fit-window-to-buffer window nil 1)
        (set-window-parameter window 'window-preserved-size
                              (list (window-buffer window)
                                    (window-body-width window t)
                                    (window-body-height window t))))
    (funcall orig-fn window)))

(defun +my/transient-posframe--delete-a (orig-fn)
  "Delete a posframe transient, else fall back to ORIG-FN."
  (if (and (window-live-p transient--window)
           (frame-parameter (window-frame transient--window) 'parent-frame))
      (progn
        (posframe-delete-frame transient--buffer-name)
        (posframe--kill-buffer transient--buffer-name))
    (funcall orig-fn)))

;;; transient-posframe.el ends here
