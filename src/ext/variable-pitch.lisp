(defpackage :lem-ext/variable-pitch
  (:use :cl :lem)
  (:export :variable-pitch-mode :mixed-pitch-mode :configure-mixed-pitch))
(in-package :lem-ext/variable-pitch)

(define-minor-mode variable-pitch-mode
    (:name "Variable-Pitch"
     :description "Draw the buffer's text in a proportional font, on frontends
that support it (see lem:variable-pitch)."
     :enable-hook 'enable-variable-pitch
     :disable-hook 'disable-variable-pitch))

(defun set-variable-pitch (value)
  "Set variable-pitch for the current buffer and redraw everything: lines
already drawn would otherwise keep their old font until they change."
  (setf (variable-value 'variable-pitch :buffer (current-buffer)) value)
  (redraw-display :force t))

(defgeneric configure-mixed-pitch (major-mode buffer enabled)
  (:documentation "Install or remove the major mode's pitch attributes in BUFFER.
Specialize on the major mode symbol. Leave syntax colors and unrelated overlays intact.")
  (:method (major-mode buffer enabled) nil))

(define-minor-mode mixed-pitch-mode
    (:name "Mixed-Pitch"
     :description "Use proportional prose and let the major mode mark fixed-pitch spans."
     :enable-hook 'enable-mixed-pitch
     :disable-hook 'disable-mixed-pitch))

(defun enable-mixed-pitch ()
  (when (mode-active-p (current-buffer) 'variable-pitch-mode)
    (variable-pitch-mode nil))
  (configure-mixed-pitch (buffer-major-mode (current-buffer)) (current-buffer) t)
  (set-variable-pitch t))

(defun disable-mixed-pitch ()
  (configure-mixed-pitch (buffer-major-mode (current-buffer)) (current-buffer) nil)
  (set-variable-pitch nil))

(defun enable-variable-pitch ()
  "Lay the current buffer's text out proportionally."
  (when (mode-active-p (current-buffer) 'mixed-pitch-mode)
    (mixed-pitch-mode nil))
  (set-variable-pitch t))

(defun disable-variable-pitch ()
  "Lay the current buffer's text out in monospace cells again."
  (set-variable-pitch nil))
