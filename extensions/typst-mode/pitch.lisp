(defpackage :lem-typst-mode/pitch
  (:use :cl :lem)
  (:local-nicknames (:ts :tree-sitter) (:parser :lem-tree-sitter)))
(in-package :lem-typst-mode/pitch)

(define-attribute typst-code (t :pitch :fixed))
(defvar *query* nil)

(defun pitch-query ()
  ;; The two Typst grammars use different names for the same constructs.
  (let ((language (ts:get-language "typst")))
    (or *query*
        (setf *query*
              (ts:query-compile
               language
               (if (loop for i below (tree-sitter/language:language-symbol-count language)
                         thereis (equal "embedded_code"
                                        (tree-sitter/language:language-symbol-name language i)))
                   "[(embedded_code) (equation) (raw) (line_comment) (block_comment)] @mono
                    (content_block) @prose"
                   "[(code) (math) (comment) (raw_span) (raw_blck)] @mono
                    (content) @prose"))))))

(defun code-mask (tree)
  ;; Tree-sitter visits outer nodes first. Keep content brackets fixed,
  ;; allow prose inside, then restore fixed pitch for nested math and code.
  (let* ((query (pitch-query))
         (root (ts:tree-root-node tree))
         (mask (make-array (ts:node-end-byte root) :element-type 'bit :initial-element 0)))
    (dolist (capture (ts:query-captures query root) mask)
      (let* ((node (ts:capture-node capture))
             (prose (equal "prose" (ts:capture-name capture)))
             (start (+ (ts:node-start-byte node) (if prose 1 0)))
             (end (- (ts:node-end-byte node) (if prose 1 0))))
        (when (< start end) (fill mask (if prose 0 1) :start start :end end))))))

(defun clear-pitch (buffer)
  (mapc #'delete-overlay (buffer-value buffer 'code-overlays))
  (setf (buffer-value buffer 'code-overlays) nil
        (buffer-value buffer 'last-tree) nil))

(defun refresh-pitch (start end)
  (declare (ignore end))
  (let* ((buffer (point-buffer start))
         (parser (parser:get-buffer-treesitter-parser buffer))
         (tree (and parser (parser:treesitter-parser-tree parser))))
    (unless (eq tree (buffer-value buffer 'last-tree))
      (clear-pitch buffer)
      (when tree
        (let ((mask (code-mask tree))
              (bytes (babel:string-to-octets (buffer-text buffer) :encoding :utf-8)))
          ;; Advance Lem points in characters, skipping UTF-8 continuation bytes.
          (with-point ((p (buffer-start-point buffer)) (q (buffer-start-point buffer)))
            (loop with pos = 0 with last = 0 with fixed = nil
                  for i from 0 to (length bytes)
                  when (or (= i (length bytes)) (/= #x80 (logand #xc0 (aref bytes i))))
                    do (let ((code (and (< i (length mask)) (= 1 (bit mask i)))))
                         (unless (eq code fixed)
                           (character-offset q (- pos last))
                           (when fixed
                             (push (make-overlay p q 'typst-code)
                                   (buffer-value buffer 'code-overlays)))
                           (move-point p q)
                           (setf fixed code last pos)))
                       (incf pos))))
        (setf (buffer-value buffer 'last-tree) tree)))))

(defmethod lem-ext/variable-pitch:configure-mixed-pitch
    ((mode (eql 'lem-typst-mode:typst-mode)) buffer enabled)
  (if enabled
      (progn
        (add-hook (variable-value 'after-syntax-scan-hook :buffer buffer) 'refresh-pitch)
        (syntax-scan-region (buffer-start-point buffer) (buffer-end-point buffer)))
      (progn
        (remove-hook (variable-value 'after-syntax-scan-hook :buffer buffer) 'refresh-pitch)
        (clear-pitch buffer))))

(defmethod (setf buffer-major-mode) :before (mode (buffer buffer))
  (when (and (eq (buffer-major-mode buffer) 'lem-typst-mode:typst-mode)
             (buffer-value buffer 'last-tree))
    (clear-pitch buffer)))
