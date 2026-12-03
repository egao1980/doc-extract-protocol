(in-package #:doc-extract-protocol)

;;; SpreadsheetML number formats (ECMA-376 Part 1, 18.8.30 numFmt): the text
;;; Excel shows for a numeric cell, and the typed value of a date or time.
;;; A format code has up to four sections (positive; negative; zero; text),
;;; each a run of digit placeholders (0 # ?), date and time tokens
;;; (y m d h s AM/PM [h] [m] [s]), and literals ("..." \x _x and plain
;;; characters). Dates are serial day numbers from the workbook's epoch: in
;;; the 1900 date system serial 60 is the 29 February 1900 that never was
;;; (kept for Lotus 1-2-3), in the 1904 system serial 0 is 1904-01-01.

(defparameter +sml-builtin-number-formats+
  '((0 . "General") (1 . "0") (2 . "0.00") (3 . "#,##0") (4 . "#,##0.00")
    (5 . "\"$\"#,##0_);(\"$\"#,##0)") (6 . "\"$\"#,##0_);[Red](\"$\"#,##0)")
    (7 . "\"$\"#,##0.00_);(\"$\"#,##0.00)") (8 . "\"$\"#,##0.00_);[Red](\"$\"#,##0.00)")
    (9 . "0%") (10 . "0.00%") (11 . "0.00E+00") (12 . "# ?/?") (13 . "# ??/??")
    (14 . "m/d/yyyy") (15 . "d-mmm-yy") (16 . "d-mmm") (17 . "mmm-yy")
    (18 . "h:mm AM/PM") (19 . "h:mm:ss AM/PM") (20 . "h:mm") (21 . "h:mm:ss")
    (22 . "m/d/yyyy h:mm")
    (37 . "#,##0 ;(#,##0)") (38 . "#,##0 ;[Red](#,##0)")
    (39 . "#,##0.00;(#,##0.00)") (40 . "#,##0.00;[Red](#,##0.00)")
    (41 . "_(* #,##0_);_(* \\(#,##0\\);_(* \"-\"_);_(@_)")
    (42 . "_(\"$\"* #,##0_);_(\"$\"* \\(#,##0\\);_(\"$\"* \"-\"_);_(@_)")
    (43 . "_(* #,##0.00_);_(* \\(#,##0.00\\);_(* \"-\"??_);_(@_)")
    (44 . "_(\"$\"* #,##0.00_);_(\"$\"* \\(#,##0.00\\);_(\"$\"* \"-\"??_);_(@_)")
    (45 . "mm:ss") (46 . "[h]:mm:ss") (47 . "mmss.0") (48 . "##0.0E+0") (49 . "@"))
  "Built-in number formats by numFmtId, as Excel (en-US) shows them. Ids 14
   and 22 follow the locale's short date; ECMA-376 lists them as mm-dd-yy
   and m/d/yy h:mm. Ids 27-36 and 50-81 are East Asian locale formats and
   read as General.")

(defun sml-builtin-number-format (id)
  "Format code of the built-in numFmtId ID, or NIL."
  (cdr (assoc id +sml-builtin-number-formats+)))

;;; Tokens: (:lit string) (:digit char) (:point) (:comma) (:percent)
;;; (:exp sign-string) (:slash) (:text) (:general) (:date char count)
;;; (:elapsed char count) (:ampm full-p upper-p) (:cond op number).

(defun %numfmt-bracket-token (content)
  "Token of a [...] group: elapsed time, currency/locale, condition; NIL
   for a colour or anything else that shows no text."
  (let ((n (length content)))
    (cond
      ((and (plusp n) (every (lambda (c) (char-equal c (char content 0))) content)
            (find (char-downcase (char content 0)) "hms"))
       (list :elapsed (char-downcase (char content 0)) n))
      ((and (plusp n) (char= (char content 0) #\$))
       (let ((dash (position #\- content)))
         (list :lit (subseq content 1 (or dash n)))))
      ((and (plusp n) (find (char content 0) "<>="))
       (let* ((op-end (or (position-if-not (lambda (c) (find c "<>=")) content) n))
              (op (subseq content 0 op-end))
              (number (%numfmt-read-number (subseq content op-end))))
         (and number (member op '("<" ">" "=" "<=" ">=" "<>") :test #'string=)
              (list :cond op number)))))))

(defun %numfmt-tokenize (code)
  "Sections of the format CODE, each a list of tokens."
  (let ((sections '())
        (tokens '())
        (i 0)
        (n (length code)))
    (flet ((emit (token) (push token tokens))
           (peek (k) (and (< (+ i k) n) (char code (+ i k)))))
      (loop while (< i n)
            do (let ((c (char code i)))
                 (cond
                   ((char= c #\;)
                    (push (nreverse tokens) sections)
                    (setf tokens '())
                    (incf i))
                   ((char= c #\")
                    (let ((end (or (position #\" code :start (1+ i)) n)))
                      (emit (list :lit (subseq code (1+ i) end)))
                      (setf i (1+ end))))
                   ((char= c #\\)
                    (when (peek 1) (emit (list :lit (string (peek 1)))))
                    (incf i 2))
                   ((char= c #\_)
                    (emit (list :lit " "))
                    (incf i 2))
                   ((char= c #\*)
                    (incf i 2))
                   ((char= c #\[)
                    (let* ((end (or (position #\] code :start i) n))
                           (token (%numfmt-bracket-token (subseq code (1+ i) end))))
                      (when token (emit token))
                      (setf i (1+ end))))
                   ((and (<= (+ i 7) n) (string-equal "General" code :start2 i :end2 (+ i 7)))
                    (emit (list :general))
                    (incf i 7))
                   ((and (<= (+ i 5) n) (string-equal "AM/PM" code :start2 i :end2 (+ i 5)))
                    (emit (list :ampm t t))
                    (incf i 5))
                   ((and (<= (+ i 3) n) (string-equal "A/P" code :start2 i :end2 (+ i 3)))
                    (emit (list :ampm nil (upper-case-p c)))
                    (incf i 3))
                   ((find c "0#?") (emit (list :digit c)) (incf i))
                   ((char= c #\.) (emit (list :point)) (incf i))
                   ((char= c #\,) (emit (list :comma)) (incf i))
                   ((char= c #\%) (emit (list :percent)) (incf i))
                   ((char= c #\/) (emit (list :slash)) (incf i))
                   ((char= c #\@) (emit (list :text)) (incf i))
                   ((and (char-equal c #\E) (member (peek 1) '(#\+ #\-)))
                    (emit (list :exp (string (peek 1))))
                    (incf i 2))
                   ((find (char-downcase c) "ymdhs")
                    (let ((end (or (position-if-not (lambda (x) (char-equal x c)) code :start i) n)))
                      (emit (list :date (char-downcase c) (- end i)))
                      (setf i end)))
                   (t (emit (list :lit (string c))) (incf i)))))
      (push (nreverse tokens) sections)
      (nreverse sections))))

(defun %numfmt-date-section-p (tokens)
  (some (lambda (tk) (member (first tk) '(:date :elapsed :ampm))) tokens))

(defun %numfmt-elapsed-p (tokens)
  (some (lambda (tk) (eq (first tk) :elapsed)) tokens))

;;; Numbers

(defun %numfmt-trim (string)
  (string-trim '(#\Space #\Tab #\Newline #\Return) string))

(defun %numfmt-read-number (string)
  "The number written in STRING (a cell's <v>: 42, -1.5, 1E-3), or NIL."
  (let ((s (%numfmt-trim string)))
    (when (and (plusp (length s))
               (every (lambda (c) (or (digit-char-p c) (find c "+-.eE"))) s)
               (some #'digit-char-p s))
      (let ((value (handler-case
                       (with-standard-io-syntax
                         (let ((*read-default-float-format* 'double-float)
                               (*read-eval* nil))
                           (read-from-string s)))
                     (error () nil))))
        (and (realp value) value)))))

(defun %round-half-away (x)
  "X (a rational) rounded to an integer, halves away from zero, as Excel."
  (if (minusp x)
      (- (floor (+ (- x) 1/2)))
      (floor (+ x 1/2))))

(defun %decimal-exponent (x)
  "E with 10^E <= X < 10^(E+1), for a positive rational X."
  (let ((e (floor (log (coerce x 'double-float) 10d0))))
    (loop while (> (expt 10 e) x) do (decf e))
    (loop while (<= (expt 10 (1+ e)) x) do (incf e))
    e))

(defun %excel-precision (x)
  "X as a rational rounded to 15 significant digits, the precision Excel
   shows (so 0.1 + 0.2 is 0.3)."
  (let ((x (rational x)))
    (if (zerop x)
        0
        (let ((scale (expt 10 (- 14 (%decimal-exponent (abs x))))))
          (/ (%round-half-away (* x scale)) scale)))))

(defun %group-thousands (digits)
  (let ((n (length digits)))
    (with-output-to-string (s)
      (loop for i from 0 below n
            do (when (and (plusp i) (zerop (mod (- n i) 3)))
                 (write-char #\, s))
               (write-char (char digits i) s)))))

(defun %fill-integer-slots (tokens digits grouping stream)
  "Write the integer part: DIGITS (a string, \"\" for zero) placed right to
   left into the digit placeholders of TOKENS (0 pads with 0, ? with a
   space, # with nothing); extra leading digits go before the first one."
  (let* ((slots (count :digit tokens :key #'first))
         (zeros (count-if (lambda (tk) (equal tk '(:digit #\0))) tokens)))
    (if grouping
        ;; Literals between grouped placeholders are commas: drop them.
        (let ((padded (format nil "~v,,,'0@a" (max zeros (length digits)) digits))
              (first-slot (position :digit tokens :key #'first))
              (last-slot (position :digit tokens :key #'first :from-end t)))
          (loop for tk in tokens for k from 0
                do (cond ((and first-slot (= k first-slot))
                          (write-string (if (string= padded "") "" (%group-thousands padded)) stream))
                         ((and first-slot (< first-slot k last-slot)))
                         ((eq (first tk) :lit) (write-string (second tk) stream)))))
        (let ((out '())
              (d (length digits))
              (slot slots))
          (dolist (tk (reverse tokens))
            (case (first tk)
              (:digit
               (decf slot)
               (cond ((plusp d)
                      (decf d)
                      (push (string (char digits d)) out)
                      (when (zerop slot)
                        (push (subseq digits 0 d) out)
                        (setf d 0)))
                     (t (push (case (second tk) (#\0 "0") (#\? " ") (t "")) out))))
              (:lit (push (second tk) out))))
          (dolist (piece out) (write-string piece stream))))))

(defun %fill-fraction-slots (tokens digits stream)
  "Write the digits after the point into the placeholders of TOKENS: a
   trailing zero is left out for #, a space for ?."
  (let ((i 0)
        (n (length digits)))
    (dolist (tk tokens)
      (case (first tk)
        (:digit
         (let ((rest-zero (every (lambda (c) (char= c #\0)) (subseq digits (min i n)))))
           (cond ((and rest-zero (char= (second tk) #\#)))
                 ((and rest-zero (char= (second tk) #\?)) (write-char #\Space stream))
                 ((< i n) (write-char (char digits i) stream))))
         (incf i))
        (:lit (write-string (second tk) stream))
        (:point (write-char #\. stream))))))

(defun %numfmt-fixed (x int-tokens frac-tokens point-p grouping stream)
  "Write the non-negative rational X with the integer and fraction
   placeholders given."
  (let* ((places (count :digit frac-tokens :key #'first))
         (scaled (%round-half-away (* x (expt 10 places)))))
    (multiple-value-bind (int frac) (floor scaled (expt 10 places))
      (%fill-integer-slots int-tokens (if (zerop int) "" (princ-to-string int)) grouping stream)
      (when point-p (write-char #\. stream))
      (%fill-fraction-slots frac-tokens
                            (if (zerop places) "" (format nil "~v,'0d" places frac))
                            stream))))

(defun %numfmt-split (tokens kind)
  "TOKENS before and after the first token of KIND → (values before after found-p)."
  (let ((k (position kind tokens :key #'first)))
    (if k
        (values (subseq tokens 0 k) (subseq tokens (1+ k)) t)
        (values tokens '() nil))))

(defun %numfmt-scientific (x tokens stream)
  "0.00E+00 and engineering ##0.0E+0."
  (multiple-value-bind (mantissa exponent) (%numfmt-split tokens :exp)
    (let* ((sign (second (find :exp tokens :key #'first))))
      (multiple-value-bind (int-tokens frac-tokens point-p) (%numfmt-split mantissa :point)
        (let* ((int-slots (count :digit int-tokens :key #'first))
               (places (count :digit frac-tokens :key #'first))
               (engineering (and (> int-slots 1)
                                 (find '(:digit #\#) int-tokens :test #'equal)))
               (e (if (zerop x) 0 (%decimal-exponent x)))
               (e (cond ((zerop x) 0)
                        (engineering (* int-slots (floor e int-slots)))
                        (t (- e (max 0 (1- int-slots)))))))
          (let ((m (/ (%round-half-away (* (/ x (expt 10 e)) (expt 10 places)))
                      (expt 10 places))))
            ;; Rounding up to the next power of ten moves the exponent.
            (when (and (not engineering) (plusp x)
                       (>= m (expt 10 (max 1 int-slots))))
              (incf e)
              (setf m (/ (%round-half-away (* (/ x (expt 10 e)) (expt 10 places)))
                         (expt 10 places))))
            (%numfmt-fixed m int-tokens frac-tokens point-p nil stream)
            (write-char #\E stream)
            (cond ((minusp e) (write-char #\- stream))
                  ((string= sign "+") (write-char #\+ stream)))
            (let ((zeros (count :digit exponent :key #'first)))
              (format stream "~v,'0d" (max 1 zeros) (abs e)))
            (dolist (tk (member-if (lambda (tk) (eq (first tk) :lit)) exponent))
              (when (eq (first tk) :lit) (write-string (second tk) stream)))))))))

(defun %numfmt-fraction (x tokens stream)
  "# ?/? and # ??/??: a whole part, then the closest fraction whose
   denominator fits the placeholders (or the fixed denominator written)."
  (let* ((slash (position :slash tokens :key #'first))
         (before (subseq tokens 0 slash))
         (after (subseq tokens (1+ slash)))
         (num-start (let ((k slash))
                      (loop while (and (plusp k) (eq :digit (first (nth (1- k) tokens))))
                            do (decf k))
                      k))
         (int-tokens (subseq before 0 num-start))
         (has-int (find :digit int-tokens :key #'first))
         (num-slots (- slash num-start))
         (den-end (or (position-if-not (lambda (tk)
                                         (or (eq (first tk) :digit)
                                             (and (eq (first tk) :lit)
                                                  (digit-char-p (char (second tk) 0)))))
                                       after)
                      (length after)))
         (den-tokens (subseq after 0 den-end))
         (fixed (and den-tokens (eq :lit (first (first den-tokens)))
                     (parse-integer (format nil "~{~a~}"
                                            (mapcar (lambda (tk)
                                                      (if (eq (first tk) :lit) (second tk) "0"))
                                                    den-tokens))
                                    :junk-allowed t)))
         (max-den (or fixed (1- (expt 10 (max 1 (length den-tokens))))))
         (whole (if has-int (floor x) 0))
         (frac (- x whole))
         (best-p 0) (best-q 1))
    (if fixed
        (setf best-p (%round-half-away (* frac fixed)) best-q fixed)
        (loop with best-err = frac
              for q from 1 to max-den
              for p = (%round-half-away (* frac q))
              for err = (abs (- frac (/ p q)))
              when (< err best-err)
                do (setf best-err err best-p p best-q q)))
    (when (and has-int (not fixed) (= best-p best-q))
      (incf whole)
      (setf best-p 0))
    (let ((int-text (if (zerop whole) "" (princ-to-string whole))))
      (cond
        ((and (zerop best-p) (not fixed))
         (%fill-integer-slots int-tokens (if (string= int-text "") "0" int-text) nil stream))
        (t
         (%fill-integer-slots int-tokens int-text nil stream)
         (format stream "~v@a/~va" num-slots best-p (length den-tokens) best-q)
         (dolist (tk (subseq after den-end))
           (when (eq (first tk) :lit) (write-string (second tk) stream))))))))

(defun %numfmt-number (x tokens raw)
  "Text of the non-negative rational X in the number section TOKENS. RAW is
   the cell's <v>, shown for a General token."
  (let* ((percent (count :percent tokens :key #'first))
         (x (* x (expt 100 percent)))
         ;; Commas right after the last digit placeholder divide by 1000.
         (last-digit (position-if (lambda (tk) (member (first tk) '(:digit :point)))
                                  tokens :from-end t))
         (scale-commas (if last-digit
                           (loop for tk in (nthcdr (1+ last-digit) tokens)
                                 while (eq (first tk) :comma) count t)
                           0))
         (x (/ x (expt 1000 scale-commas)))
         (tokens (if (plusp scale-commas)
                     (append (subseq tokens 0 (1+ last-digit))
                             (nthcdr (+ 1 last-digit scale-commas) tokens))
                     tokens))
         (first-digit (position :digit tokens :key #'first))
         (int-end (or (position-if (lambda (tk) (member (first tk) '(:point :exp))) tokens)
                      (length tokens)))
         (grouping (and first-digit
                        (some (lambda (k) (eq :comma (first (nth k tokens))))
                              (loop for k from (1+ first-digit) below int-end collect k)))))
    (with-output-to-string (s)
      (cond
        ((find :general tokens :key #'first)
         (dolist (tk tokens)
           (case (first tk)
             (:general (write-string (string-left-trim "-" raw) s))
             (:lit (write-string (second tk) s)))))
        ((null first-digit)
         ;; No placeholders: literals only, the number itself for an @.
         (dolist (tk tokens)
           (case (first tk)
             (:text (write-string (string-left-trim "-" raw) s))
             (:lit (write-string (second tk) s))
             (:comma (write-char #\, s))
             (:percent (write-char #\% s)))))
        ((let ((slash (position :slash tokens :key #'first)))
           (and slash (plusp slash) (eq :digit (first (nth (1- slash) tokens)))))
         (%numfmt-fraction x (%numfmt-literal-tokens tokens) s))
        ((find :exp tokens :key #'first)
         (%numfmt-scientific x (%numfmt-literal-tokens tokens) s))
        (t
         (multiple-value-bind (int-tokens frac-tokens point-p) (%numfmt-split tokens :point)
           (%numfmt-fixed x
                          (%numfmt-literal-tokens int-tokens)
                          (%numfmt-literal-tokens frac-tokens)
                          point-p grouping s)))))))

(defun %numfmt-literal-tokens (tokens)
  "TOKENS with everything but digit placeholders, points, slashes and
   exponents turned into literals (% , and so on show as themselves)."
  (loop for tk in tokens
        collect (case (first tk)
                  ((:digit :point :slash :exp :lit) tk)
                  (:comma '(:lit ","))
                  (:percent '(:lit "%"))
                  (:date (list :lit (make-string (third tk) :initial-element (second tk))))
                  (t '(:lit "")))))

;;; Dates and times

(defparameter +month-names+
  #("January" "February" "March" "April" "May" "June" "July" "August"
    "September" "October" "November" "December"))

(defparameter +day-names+
  #("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(defun %epoch-date (year month day offset)
  "(values year month day weekday) OFFSET days after YEAR-MONTH-DAY,
   weekday 0 = Sunday."
  (let ((d (stack-datetime:date-from-rd
            (+ (stack-datetime:date-rd (stack-datetime:make-date year month day)) offset))))
    (values (stack-datetime:date-year d) (stack-datetime:date-month d)
            (stack-datetime:date-day d) (mod (stack-datetime:date-day-of-week d) 7))))

(defun %excel-civil-date (day date1904)
  "The date Excel shows for serial DAY → (values year month day weekday),
   NIL outside 0..2958465 (Excel shows ####). In the 1900 system serials
   1..59 count from 1899-12-31, 60 is 1900-02-29 and 0 is 1900-01-00, and
   the weekday comes from Excel's own count (serial 1 is a Sunday)."
  (cond
    ((not (<= 0 day 2958465)) nil)
    (date1904 (%epoch-date 1904 1 1 day))
    ((= day 0) (values 1900 1 0 6))
    ((= day 60) (values 1900 2 29 3))
    (t (multiple-value-bind (y m d) (%epoch-date 1899 12 (if (< day 60) 31 30) day)
         (values y m d (mod (1- day) 7))))))

(defun %numfmt-minute-p (tokens k)
  "The m token at K is minutes: right after an hour or before a second."
  (flet ((date-kind (tk) (and (member (first tk) '(:date :elapsed)) (second tk))))
    (let ((before (find-if #'date-kind (subseq tokens 0 k) :from-end t))
          (after (find-if #'date-kind (nthcdr (1+ k) tokens))))
      (or (and before (eql #\h (date-kind before)))
          (and after (eql #\s (date-kind after)))))))

(defun %numfmt-date (x tokens date1904)
  "Text of the serial X (a non-negative rational) in the date section
   TOKENS, or NIL when Excel would show ####."
  (let* ((frac-digits (or (loop for (tk . rest) on tokens
                                when (eq (first tk) :point)
                                  maximize (loop for tk2 in rest
                                                 while (equal tk2 '(:digit #\0)) count t))
                          0))
         (unit (* 86400 (expt 10 frac-digits)))
         (total (%round-half-away (* x unit)))
         (twelve (find :ampm tokens :key #'first)))
    (multiple-value-bind (day rem) (floor total unit)
      (multiple-value-bind (year month dom weekday) (%excel-civil-date day date1904)
        (when (or year (not (some (lambda (tk) (member (second tk) '(#\y #\m #\d)))
                                  (remove-if-not (lambda (tk) (eq (first tk) :date)) tokens))))
          (let* ((sub (expt 10 frac-digits))
                 (secs (floor rem sub))
                 (fraction (mod rem sub))
                 (hour (floor secs 3600))
                 (minute (mod (floor secs 60) 60))
                 (second (mod secs 60)))
            (with-output-to-string (s)
              (loop for (tk . rest) on tokens
                    for k from 0
                    with skip = 0
                    do (cond
                         ((plusp skip) (decf skip))
                         (t
                          (destructuring-bind (kind &optional a b) tk
                            (case kind
                              (:lit (write-string a s))
                              (:date
                               (case a
                                 (#\y (if (<= b 2)
                                          (format s "~2,'0d" (mod year 100))
                                          (format s "~4,'0d" year)))
                                 (#\m (if (and (<= b 2) (%numfmt-minute-p tokens k))
                                          (format s "~v,'0d" b minute)
                                          (case b
                                            (1 (format s "~d" month))
                                            (2 (format s "~2,'0d" month))
                                            (3 (write-string (subseq (aref +month-names+ (1- month)) 0 3) s))
                                            (5 (write-string (subseq (aref +month-names+ (1- month)) 0 1) s))
                                            (t (write-string (aref +month-names+ (1- month)) s)))))
                                 (#\d (case b
                                        (1 (format s "~d" dom))
                                        (2 (format s "~2,'0d" dom))
                                        (3 (write-string (subseq (aref +day-names+ weekday) 0 3) s))
                                        (t (write-string (aref +day-names+ weekday) s))))
                                 (#\h (let ((h (if twelve
                                                   (let ((h12 (mod hour 12))) (if (zerop h12) 12 h12))
                                                   hour)))
                                        (format s "~v,'0d" (min b 2) h)))
                                 (#\s (format s "~v,'0d" (min b 2) second))))
                              (:elapsed
                               (format s "~v,'0d" b
                                       (case a
                                         (#\h (floor total (* 3600 sub)))
                                         (#\m (floor total (* 60 sub)))
                                         (t (floor total sub)))))
                              (:ampm
                               (let ((pm (>= hour 12)))
                                 (write-string
                                  (cond (a (if pm "PM" "AM"))
                                        (b (if pm "P" "A"))
                                        (t (if pm "p" "a")))
                                  s)))
                              (:point
                               (let ((zeros (loop for tk2 in rest
                                                  while (equal tk2 '(:digit #\0)) count t)))
                                 (write-char #\. s)
                                 (when (plusp zeros)
                                   (write-string (subseq (format nil "~v,'0d" frac-digits fraction)
                                                         0 zeros)
                                                 s)
                                   (setf skip zeros))))
                              (:comma (write-char #\, s))
                              (:slash (write-char #\/ s))
                              (:percent (write-char #\% s))
                              (:digit (write-char a s))))))))))))))

;;; Typed values, as openpyxl reads them

(defun %iso-time (ms)
  "\"HH:MM:SS\" (\".ffffff\" when there are milliseconds) of MS since midnight."
  (multiple-value-bind (secs millis) (floor ms 1000)
    (format nil "~2,'0d:~2,'0d:~2,'0d~:[~;.~6,'0d~]"
            (floor secs 3600) (mod (floor secs 60) 60) (mod secs 60)
            (plusp millis) (* 1000 millis))))

(defun excel-serial-typed-value (serial date1904 &key elapsed)
  "Typed value of the date serial SERIAL (a real), read as openpyxl
   (from_excel) reads it → (values value type). TYPE :DURATION (ELAPSED
   formats such as [h]:mm:ss): seconds. :TIME (0 <= SERIAL < 1): ISO 8601
   time \"14:05:09\". :DATETIME: \"2025-11-30T14:05:09\", the 1900 leap-year
   bug corrected (serials below 60 count from 1899-12-31). Times are rounded
   to milliseconds."
  (let ((v (coerce serial 'double-float)))
    (if elapsed
        (let ((ms (round (* v 86400 1000))))
          (values (if (zerop (mod ms 1000)) (/ ms 1000) (/ ms 1000d0)) :duration))
        (multiple-value-bind (day fraction) (floor v 1)
          (let ((ms (round (* (* fraction 86400) 1000))))
            (if (and (<= 0 v) (< v 1) (< ms 86400000))
                (values (%iso-time ms) :time)
                (multiple-value-bind (extra ms) (floor ms 86400000)
                  (let ((day (+ day extra
                                (if (and (not date1904) (< 0 v 60)) 1 0))))
                    (multiple-value-bind (y m d)
                        (if date1904 (%epoch-date 1904 1 1 day) (%epoch-date 1899 12 30 day))
                      (values (format nil "~4,'0d-~2,'0d-~2,'0dT~a" y m d (%iso-time ms))
                              :datetime))))))))))

;;; Entry point

(defun %numfmt-pick-section (sections x)
  "Section of SECTIONS (number sections only) for X → (values tokens
   absolute-p): with conditions the first that holds; else positive;
   negative (shown without its sign); zero."
  (let* ((numeric (subseq sections 0 (min 3 (length sections))))
         (conds (mapcar (lambda (sec) (find :cond sec :key #'first)) numeric)))
    (flet ((holds (c)
             (destructuring-bind (op n) (rest c)
               (cond ((string= op "<") (< x n)) ((string= op ">") (> x n))
                     ((string= op "=") (= x n)) ((string= op "<=") (<= x n))
                     ((string= op ">=") (>= x n)) (t (/= x n))))))
      (if (some #'identity conds)
          (let ((k (or (position-if (lambda (c) (and c (holds c))) conds)
                       (position nil conds)
                       (1- (length numeric)))))
            (values (nth k numeric) (and (plusp k) (minusp x))))
          (case (length numeric)
            (1 (values (first numeric) nil))
            (2 (if (minusp x) (values (second numeric) t) (values (first numeric) nil)))
            (t (cond ((plusp x) (values (first numeric) nil))
                     ((minusp x) (values (second numeric) t))
                     (t (values (third numeric) nil)))))))))

(defun format-excel-number (raw code &key date1904)
  "The cell value RAW (the <v> text of a numeric cell) in the format CODE →
   (values text typed-value type). TYPE is :DATETIME, :TIME or :DURATION
   for a date or time format (see EXCEL-SERIAL-TYPED-VALUE), :NUMBER for
   another format, NIL for General (TEXT is then RAW). A value Excel would
   show as #### (a negative or too large date) keeps RAW as its text."
  (let ((number (%numfmt-read-number raw)))
    (if (or (null number) (null code) (string-equal code "General"))
        (values raw nil nil)
        (let* ((sections (%numfmt-tokenize code))
               (x (%excel-precision number)))
          (multiple-value-bind (tokens absolute) (%numfmt-pick-section sections x)
            (cond
              ((%numfmt-date-section-p (first sections))
               (multiple-value-bind (value type)
                   (excel-serial-typed-value number date1904
                                             :elapsed (%numfmt-elapsed-p (first sections)))
                 (values (or (and (not (minusp x))
                                  (%numfmt-trim (%numfmt-date x (first sections) date1904)))
                             raw)
                         value type)))
              (t
               (let ((text (if (%numfmt-date-section-p tokens)
                               (%numfmt-date (abs x) tokens date1904)
                               (%numfmt-number (abs x) tokens raw))))
                 (values (%numfmt-trim (if (and (minusp x) (not absolute)
                                            (plusp (length (%numfmt-trim text))))
                                       (concatenate 'string "-" text)
                                       text))
                         (if (integerp number) number (coerce number 'double-float))
                         :number)))))))))
