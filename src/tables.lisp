(in-package #:luna)

;;; Luna uses the default PrettyTable 3.8 text style, with no maximum
;;; column width. Commands supply any line breaks inside their cells.

(defun table-grapheme-width (cluster)
  (let ((first (char cluster 0)))
    (cond ((member (sb-unicode:general-category first) '(:mn :me :cf)) 0)
          ((or (member (sb-unicode:east-asian-width first) '(:w :f))
               (find (code-char #xfe0f) cluster)
               (<= #x1f1e6 (char-code first) #x1f1ff)) 2)
          (t 1))))

(defun table-width (line)
  (if (every (lambda (ch) (<= 32 (char-code ch) 126)) line)
      (length line)
      (loop for cluster in (sb-unicode:graphemes line)
            sum (table-grapheme-width cluster))))

(defun table-widths (count rows title)
  (let ((widths (make-list count :initial-element 0)))
    (dolist (row rows)
      (when (and row (/= (length row) count))
        (fail "Table row has ~d cells for ~d columns" (length row) count))
      (loop for cell in row for tail on widths do
        (dolist (line cell)
          (setf (car tail) (max (car tail) (table-width line))))))
    ;; A title spans all the inner dividers and padding. PrettyTable uses
    ;; character count here, then display width when centering the title.
    (let ((target (- (+ (length title) 3) (* 3 count)))
          (total (max 1 (reduce #'+ widths))))
      (when (and widths (> target total))
        (loop for tail on widths do
          (setf (car tail) (floor (* target (car tail)) total)))
        (incf (car (last widths)) (- target (reduce #'+ widths)))))
    widths))

(defun table-rule (widths)
  (with-output-to-string (out)
    (write-char #\+ out)
    (dolist (width widths)
      (write-string (make-string (+ 2 width) :initial-element #\-) out)
      (write-char #\+ out))
    (unless widths (write-char #\+ out))))

(defun table-write-cell (line width left-p stream)
  ;; Python center puts an odd spare space on the left for even text.
  (let* ((size (table-width line))
         (extra (max 0 (- width size)))
         (before (cond (left-p 0) ((evenp size) (ceiling extra 2))
                       (t (floor extra 2)))))
    (format stream " ~v@T~a~v@T |" before line (- extra before))))

(defun table-write-row (row widths left-p stream)
  ;; Consume a private cursor for each cell, leaving the result reusable.
  (loop with cursors = (copy-list row) do
    (write-char #\| stream)
    (loop for cursor on cursors for width in widths do
      (table-write-cell (or (pop (car cursor)) "") width left-p stream))
    (unless widths (write-char #\| stream))
    (terpri stream)
    while (some #'identity cursors)))

(defun table-lines (row)
  (loop for value in row collect (split #\Newline (text (safe-response-copy value)))))

(defun table-render (result stream)
  (let* ((title (or (result-title result) ""))
         (fields (result-fields result))
         (vertical (eq (result-view result) :vertical))
         (header (unless vertical (table-lines fields)))
         (rows (if vertical
                   (loop for field in fields for value in (result-rows result)
                         collect (table-lines (if (consp field)
                                                  (append field (list value))
                                                  (list field value))))
                   (mapcar #'table-lines (result-rows result))))
         (count (if vertical (or (and rows (length (first rows))) 2)
                    (length fields)))
         (widths (table-widths count (cons header rows) title))
         (rule (table-rule widths))
         ;; Presenter tests for a newline in str(rows). Python escapes
         ;; newlines in a list repr, so regular multiline rows still center.
         (left-p (or vertical (search "<< Monitor" title))))
    (when (plusp (length title))
      (format stream "+~a+~%|" (make-string (- (length rule) 2) :initial-element #\-))
      (table-write-cell title (- (length rule) 4) nil stream)
      (terpri stream))
    (write-line rule stream)
    (unless vertical
      (table-write-row header widths left-p stream)
      (write-line rule stream))
    (loop for (row . more) on rows do
      (table-write-row row widths left-p stream)
      (when (and more vertical (member (caar row) (result-dividers result) :test #'equal))
        (write-line rule stream)))
    (write-line rule stream)))

(defun render-result (result &optional (stream *standard-output*))
  "Write RESULT to STREAM in its selected presentation and return RESULT."
  (ecase (result-view result)
    (:silent)
    (:message (write-line (result-message result) stream))
    (:json (write-line (encode-json (safe-response-copy (result-data result)) :pretty t) stream))
    (:csv (write-line (join "," (mapcar #'text (safe-response-copy (result-rows result)))) stream))
    (:sections (dolist (section (result-rows result)) (render-result section stream)))
    ((:table :vertical) (table-render result stream)))
  result)
