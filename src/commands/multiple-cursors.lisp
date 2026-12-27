(defpackage :lem-core/commands/multiple-cursors
  (:use :cl :lem-core)
  (:export :add-cursors-to-next-line
           :select-matches :split-selections :select-lines
           :keep-matching-selections :reject-matching-selections
           :next-primary-selection :previous-primary-selection :keep-primary-selection
           :insert-before-selections :append-after-selections :change-selections)
  #+sbcl
  (:lock t))
(in-package :lem-core/commands/multiple-cursors)

(define-key *global-keymap* "M-C" 'add-cursors-to-next-line)

(define-command add-cursors-to-next-line () ()
  "Duplicates the cursor under the currently existing cursors."
  (let ((cursors (buffer-cursors (current-buffer))))
    (loop :for (cursor next-cursor) :on cursors
          :do (with-point ((p cursor))
                (when (and (line-offset p 1 (point-charpos p))
                           (or (null next-cursor)
                               (not (same-line-p p next-cursor))))
                  (make-fake-cursor p))))))

;;; Selection commands operate on the complete set once. The existing
;;; editable/movable advice then runs ordinary commands for each cursor.

(define-key *global-keymap* "C-x m s" 'select-matches)
(define-key *global-keymap* "C-x m S" 'split-selections)
(define-key *global-keymap* "C-x m l" 'select-lines)
(define-key *global-keymap* "C-x m k" 'keep-matching-selections)
(define-key *global-keymap* "C-x m K" 'reject-matching-selections)
(define-key *global-keymap* "C-x m n" 'next-primary-selection)
(define-key *global-keymap* "C-x m p" 'previous-primary-selection)
(define-key *global-keymap* "C-x m ," 'keep-primary-selection)
(define-key *global-keymap* "C-x m i" 'insert-before-selections)
(define-key *global-keymap* "C-x m a" 'append-after-selections)
(define-key *global-keymap* "C-x m c" 'change-selections)

(defun selected-ranges (&optional whole-buffer)
  "Return ordered, disjoint (START . END) ranges. Never widen multiple
empty cursors to the whole buffer."
  (let* ((buffer (current-buffer))
         (cursors (buffer-cursors buffer))
         (ranges (loop for c in cursors
                       when (mark-active-p (cursor-mark c))
                         collect (cons (cursor-region-beginning c) (cursor-region-end c)))))
    (cond ((and whole-buffer (null ranges) (null (rest cursors)))
           (list (cons (buffer-start-point buffer) (buffer-end-point buffer))))
          ((/= (length ranges) (length cursors))
           (editor-error "Select text at each cursor first"))
          (t
           (setf ranges (sort ranges #'point< :key #'car))
           (loop for (left right) on ranges
                 when (and right (point< (car right) (cdr left)))
                   do (editor-error "Selections overlap"))
           ranges))))

(defun selection-scanner (pattern)
  (handler-case (ppcre:create-scanner pattern :multi-line-mode t)
    (ppcre:ppcre-error (e) (editor-error "Invalid regular expression: ~A" e))))

(defun select-in-range (range scanner split)
  ;; Scan each selection independently so anchors respect its boundaries.
  (let ((text (points-to-string (car range) (cdr range)))
        (last 0) (offset 0) (results '()))
    (with-point ((p (car range)))
      (flet ((emit (from to)
               (when (< from to)
                 (character-offset p (- from offset))
                 (let ((start (copy-point p :temporary)))
                   (character-offset p (- to from))
                   (push (cons start (copy-point p :temporary)) results))
                 (setf offset to))))
        (ppcre:do-matches (start end scanner text)
          (if split (emit last start) (emit start end))
          (setf last end))
        (when split (emit last (length text)))))
    (nreverse results)))

(defun select-by-pattern (pattern split)
  ;; Finish scanning before disturbing the user's selections on failure.
  (let* ((scanner (selection-scanner pattern))
         (ranges (loop for range in (selected-ranges t)
                       nconc (select-in-range range scanner split))))
    (unless ranges (editor-error "No nonempty selections"))
    (clear-cursors (current-buffer))
    (loop for (start . end) in ranges
          for first = t then nil
          for cursor = (if first (move-point (current-point) end) (make-fake-cursor end))
          do (set-cursor-mark cursor start))))

(define-command select-matches (pattern) ((:string "Select matches: "))
  "Select every nonempty regex match in the selections, or in the buffer."
  (select-by-pattern pattern nil))

(define-command split-selections (pattern) ((:string "Split on: "))
  "Split each selection at regex matches, excluding separators and empty pieces."
  (select-by-pattern pattern t))

(define-command select-lines () ()
  "Select each nonempty line in the selections, or in the buffer."
  (select-by-pattern (string #\Newline) t))

(defun swap-selection (a b)
  (with-point ((old a))
    (let ((anchor (when (mark-active-p (cursor-mark a))
                    (copy-point (mark-point (cursor-mark a)) :temporary))))
      (move-point a b)
      (move-point b old)
      (if (mark-active-p (cursor-mark b))
          (mark-set-point (cursor-mark a) (mark-point (cursor-mark b)))
          (mark-cancel (cursor-mark a)))
      (if anchor
          (mark-set-point (cursor-mark b) anchor)
          (mark-cancel (cursor-mark b))))))

(defun rotate-primary (n)
  (let* ((cursors (buffer-cursors (current-buffer)))
         (index (position (current-point) cursors))
         (target (nth (mod (+ index n) (length cursors)) cursors)))
    (unless (eq target (current-point))
      (swap-selection (current-point) target))))

(define-command next-primary-selection (&optional (n 1)) (:universal)
  "Make the next selection primary, wrapping at the end."
  (rotate-primary n))

(define-command previous-primary-selection (&optional (n 1)) (:universal)
  "Make the previous selection primary, wrapping at the beginning."
  (rotate-primary (- n)))

(define-command keep-primary-selection () ()
  "Remove secondary cursors without cancelling the primary selection."
  (clear-cursors (current-buffer)))

(defun filter-selections (pattern keep)
  (let* ((scanner (selection-scanner pattern))
         (cursors (buffer-cursors (current-buffer)))
         (wanted (loop for c in cursors
                       unless (mark-active-p (cursor-mark c))
                         do (editor-error "Select text at each cursor first")
                       when (eq keep (not (null (ppcre:scan scanner
                                            (points-to-string (cursor-region-beginning c)
                                                              (cursor-region-end c))))))
                         collect c)))
    (unless wanted (editor-error "No selections would remain"))
    (unless (member (current-point) wanted)
      (swap-selection (current-point) (pop wanted)))
    (dolist (c cursors)
      (unless (or (eq c (current-point)) (member c wanted))
        (delete-fake-cursor c)))))

(define-command keep-matching-selections (pattern) ((:string "Keep matching: "))
  "Keep selections whose text matches the regular expression."
  (filter-selections pattern t))

(define-command reject-matching-selections (pattern) ((:string "Reject matching: "))
  "Remove selections whose text matches the regular expression."
  (filter-selections pattern nil))

(defun collapse-selections (endpoint)
  (dolist (cursor (buffer-cursors (current-buffer)))
    (when (mark-active-p (cursor-mark cursor))
      (move-point cursor (funcall endpoint cursor))
      (mark-cancel (cursor-mark cursor)))))

(define-command insert-before-selections () ()
  "Leave an insertion cursor at the beginning of each selection."
  (collapse-selections #'cursor-region-beginning))

(define-command append-after-selections () ()
  "Leave an insertion cursor at the end of each selection."
  (collapse-selections #'cursor-region-end))

(define-command change-selections () ()
  "Delete the selections and leave cursors ready for replacement text."
  (dolist (range (reverse (selected-ranges)))
    (delete-between-points (car range) (cdr range)))
  (append-after-selections))

(defun clear-duplicate-cursors (buffer)
  ;; Several independent selections can end on one line. Keep the real
  ;; cursor when edits cause two or more endpoints to coincide.
  (let ((previous nil))
    (dolist (cursor (buffer-cursors buffer))
      (cond ((or (null previous) (not (point= previous cursor)))
             (setf previous cursor))
            ((eq cursor (buffer-point buffer))
             (delete-fake-cursor previous)
             (setf previous cursor))
            (t (delete-fake-cursor cursor))))))

(defun garbage-collection-cursors ()
  (clear-duplicate-cursors (current-buffer)))

(add-hook *post-command-hook* 'garbage-collection-cursors)

(defun clear-cursors-when-aborted ()
  (let ((string (merge-cursor-killrings (current-buffer))))
    (clear-cursors (current-buffer))
    (copy-to-clipboard-with-killring string)))

(add-hook *editor-abort-hook* 'clear-cursors-when-aborted)
