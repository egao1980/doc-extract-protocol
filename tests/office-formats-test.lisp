(in-package #:doc-extract-protocol/tests)

;;; Issue #7: XLSX number formats and dates; DOCX lists, headers, footers,
;;; notes and core properties. Fixtures and tests/fixtures/office-expected.sexp
;;; (openpyxl's and python-docx's own readings) come from
;;; tests/fixtures/make-office-fixtures.py.

(defun %office-expected (key)
  (getf (with-open-file (in (%office-fixture "office-expected.sexp"))
          (with-standard-io-syntax
            (let ((*package* (find-package :keyword))
                  (*read-default-float-format* 'double-float)
                  (*read-eval* nil))
              (read in))))
        key))

(defun %sheet-table (name &optional (sheet 0))
  (let ((doc (doc-extract-protocol:extract-document (%b) (%office-fixture name) :format :xlsx)))
    (first (%table-blocks (make-instance 'doc-extract-protocol:extracted-document
                                         :blocks (list (nth sheet (doc-extract-protocol:extracted-document-blocks doc))))))))

(defun %cell-block (table row col)
  (let ((cell (%find-cell table row col)))
    (and cell (first (doc-extract-protocol:table-cell-content cell)))))

(defparameter *excel-shows*
  '("2025-11-30" "2025-11-30 14:05:09" "11/30/2025" "30-Nov-25" "Sunday, November 30, 2025"
    "2:05 PM" "12:00:00" "11/30/2025 18:30" "26:03:00" "01:02:03.250"
    "1900-01-00" "1900-01-01" "1900-02-28" "1900-02-29" "1900-03-01"
    "25.00%" "1,234.50" "(1,234.50)" "$1,234.50" "1.23E+04" "1 1/2" "zero" "000-42"
    "1,235" "0.300" "Text" "135")
  "Column B of office-formats.xlsx as Excel (en-US) shows it.")

(deftest xlsx-number-formats-show-as-excel
  "Built-in ids (14, 15, 18, 21, 22, 46, 4, 10, 11, 12) and custom codes;
   1900 date system with serials 0, 59, 60 (the leap-year bug) and 61."
  (let ((table (%sheet-table "office-formats.xlsx")))
    (loop for expected in *excel-shows*
          for row from 0
          do (ok (equal expected (%cell-text table row 1))
                 (format nil "B~d ~a: ~s" (1+ row) (%cell-text table row 0) (%cell-text table row 1))))))

(deftest xlsx-1904-date-system
  "workbookPr/@date1904: serial 0 is 1904-01-01; dates before it are
   negative serials, shown as written (Excel shows ####)."
  (let ((table (%sheet-table "office-1904.xlsx")))
    (loop for expected in (subseq *excel-shows* 0 10)
          for row from 0
          do (ok (equal expected (%cell-text table row 1))
                 (format nil "B~d: ~s" (1+ row) (%cell-text table row 1))))
    (ok (equal "1904-01-01" (%cell-text table 10 1)))
    (ok (equal "-1460" (%cell-text table 11 1)) (%cell-text table 11 1))
    (ok (equal "1904-03-01" (%cell-text table 13 1)))
    (ok (equal "1904-03-02" (%cell-text table 14 1)))))

(deftest xlsx-typed-dates-match-openpyxl
  "Each date cell's typed value (attrs :value-type / :value) is what
   openpyxl reads: datetime and time isoformat, timedelta seconds."
  (let ((tables (make-hash-table :test #'equal)))
    (dolist (entry (%office-expected :xlsx-dates))
      (destructuring-bind (file ref code type value) entry
        (let* ((table (or (gethash file tables)
                          (setf (gethash file tables) (%sheet-table file))))
               (row (1- (parse-integer ref :start 1)))
               (attrs (doc-extract-protocol:block-attrs (%cell-block table row 1))))
          (ok (and (eq type (getf attrs :value-type))
                   (if (eq type :duration)
                       (= value (getf attrs :value))
                       (equal value (getf attrs :value))))
              (format nil "~a ~a ~a: openpyxl ~s ~s, got ~s" file ref code type value attrs)))))))

(deftest xlsx-number-attrs-and-general
  (let ((table (%sheet-table "office-formats.xlsx")))
    (let ((attrs (doc-extract-protocol:block-attrs (%cell-block table 16 1))))
      (ok (eq :number (getf attrs :value-type)))
      (ok (= 1234.5d0 (getf attrs :value)))
      (ok (equal "#,##0.00" (getf attrs :number-format))))
    (ok (equal '(:value-type :number :value 135)
               (doc-extract-protocol:block-attrs (%cell-block table 26 1)))
        "a General number keeps its type and value (issue #14)")
    (ok (null (doc-extract-protocol:block-attrs (%cell-block table 25 1)))
        "a string keeps no attrs")))

(deftest xlsx-general-types-match-openpyxl
  "Issue #14: a General number has attrs (:value-type :number :value N), a
   boolean (:value-type :boolean :value T / NIL), a string none: openpyxl's
   data_type and value for each cell of office-types.xlsx."
  (let ((table (%sheet-table "office-types.xlsx"))
        (agree 0)
        (expected (%office-expected :xlsx-types)))
    ;; Read in the keyword package: T / NIL come back as :T / :NIL.
    (dolist (entry expected)
      (destructuring-bind (ref type value)
          (mapcar (lambda (x) (case x (:t t) (:nil nil) (t x))) entry)
        (let* ((row (1- (parse-integer ref :start 1)))
               (attrs (doc-extract-protocol:block-attrs (%cell-block table row 1)))
               (same (if type
                         (and (eq type (getf attrs :value-type))
                              (equal value (getf attrs :value))
                              (= 4 (length attrs)))
                         (null attrs))))
          (when same (incf agree))
          (ok same (format nil "~a: openpyxl ~s ~s, got ~s" ref type value attrs)))))
    (ok (= 11 (length expected)))
    (ok (= agree (length expected))
        (format nil "~d of ~d agree with openpyxl" agree (length expected)))))

(deftest xlsx-general-types-excel-layout
  "Shared strings and a formula's cached number (excel-report.xlsx)."
  (let ((table (%sheet-table "excel-report.xlsx")))
    (ok (null (doc-extract-protocol:block-attrs (%cell-block table 0 0))) "t=s: no attrs")
    (ok (equal '(:value-type :number :value 135)
               (doc-extract-protocol:block-attrs (%cell-block table 1 1))))
    (ok (equal '(:value-type :number :value 270)
               (doc-extract-protocol:block-attrs (%cell-block table 1 2)))
        "a formula's cached number")))

(deftest xlsx-hidden-sheet-is-marked
  (let ((secs (doc-extract-protocol:extracted-document-blocks
               (doc-extract-protocol:extract-document
                (%b) (%office-fixture "office-formats.xlsx") :format :xlsx))))
    (ok (equal '("Formats" "Hidden") (mapcar #'doc-extract-protocol:section-title secs)))
    (ok (null (doc-extract-protocol:block-attrs (first secs))))
    (ok (equal '(:state :hidden) (doc-extract-protocol:block-attrs (second secs))))))

(deftest excel-number-format-codes
  "FORMAT-EXCEL-NUMBER on codes the fixtures do not cover."
  (flet ((shows (raw code &optional date1904)
           (values (doc-extract-protocol::format-excel-number raw code :date1904 date1904))))
    (ok (equal "0" (shows "0" "#,##0")))
    (ok (equal "" (shows "5" ";;;")))
    (ok (equal "-1.50" (shows "-1.5" "0.00")) "one section: the sign is shown")
    (ok (equal "12.3%" (shows "0.1234" "0.0%")))
    (ok (equal "1.2" (shows "1234567" "0.0,,")) "two scaling commas: millions")
    (ok (equal "3/4" (shows "0.75" "?/?")))
    (ok (equal "1/3" (shows "0.333" "# ??/??")))
    (ok (equal "€ 1,234.50" (shows "1234.5" "[$€-407] #,##0.00")))
    (ok (equal "big" (shows "150" "[>=100]\"big\";\"small\"")))
    (ok (equal "small" (shows "50" "[>=100]\"big\";\"small\"")))
    (ok (equal "-1.23E-05" (shows "-0.0000123" "0.00E+00")))
    (ok (equal "12.3E+3" (shows "12345" "##0.0E+0")) "engineering notation")
    (ok (equal "42" (shows "42" "@")))
    (ok (equal "kg 7" (shows "7" "\"kg \"General")))
    (ok (equal "Nov 30, 2025 2:05:09 PM" (shows "45991.58690972222" "mmm d, yyyy h:mm:ss AM/PM")))
    (ok (equal "N" (shows "45991" "mmmmm")))
    (ok (equal "1/1/1904" (shows "0" "m/d/yyyy" t)))
    (ok (equal "Wednesday" (shows "60" "dddd")) "Excel's 1900-02-29 is a Wednesday")
    (ok (equal "Saturday" (shows "0" "dddd")) "Excel's 1900-01-00 is a Saturday")
    (ok (equal "90:00" (shows "0.0625" "[m]:ss")) "elapsed minutes")
    (ok (equal "#VALUE" (shows "#VALUE" "0.00")) "not a number: as written")))

(deftest excel-serial-typed-values
  (flet ((typed (serial &optional date1904)
           (multiple-value-list (doc-extract-protocol::excel-serial-typed-value serial date1904))))
    (ok (equal '("1900-01-01T00:00:00" :datetime) (typed 1)))
    (ok (equal '("1900-02-28T00:00:00" :datetime) (typed 59)))
    (ok (equal '("1900-03-01T00:00:00" :datetime) (typed 61)))
    (ok (equal '("1904-01-02T12:00:00" :datetime) (typed 1.5d0 t)))
    (ok (equal '("06:00:00" :time) (typed 0.25d0)))))

;;; DOCX

(defun %docx-lists-doc ()
  (doc-extract-protocol:extract-document (%b) (%office-fixture "office-lists.docx") :format :docx))

(defun %list-shape (block)
  "A list block as (:ordered|:bullet (marker text) … nested-shape …)."
  (cons (if (doc-extract-protocol:list-block-ordered-p block) :ordered :bullet)
        (mapcar (lambda (item)
                  (if (typep item 'doc-extract-protocol:list-block)
                      (%list-shape item)
                      (list (getf (doc-extract-protocol:block-attrs item) :marker)
                            (doc-extract-protocol:block-plain-text item))))
                (doc-extract-protocol:list-block-items block))))

(deftest docx-lists-from-numbering
  "python-docx List Bullet / List Number styles carry their numPr in
   styles.xml; List Bullet 2 / List Number 2 are lists of their own, one
   indent deeper, so they nest. Numbering continues after a nested list."
  (let* ((doc (%docx-lists-doc))
         (section (find-if (lambda (b) (typep b 'doc-extract-protocol:section))
                           (doc-extract-protocol:extracted-document-blocks doc)))
         (children (doc-extract-protocol:section-children section)))
    (ok (equal "Shopping" (doc-extract-protocol:section-title section)))
    (ok (equal '(:list :text :list) (mapcar #'doc-extract-protocol:block-node-type children)))
    (ok (equal '(:bullet ("•" "Fruit") (:bullet ("•" "Apples") ("•" "Pears")) ("•" "Bread"))
               (%list-shape (first children)))
        (format nil "~s" (%list-shape (first children))))
    (ok (equal '(:ordered ("1." "First step") ("2." "Second step") (:ordered ("1." "Sub step"))
                 ("3." "Third step"))
               (%list-shape (third children)))
        (format nil "~s" (%list-shape (third children))))
    (let ((apples (first (doc-extract-protocol:list-block-items
                          (second (doc-extract-protocol:list-block-items (first children)))))))
      (ok (equal '(:level 1 :marker "•" :num-format "bullet")
                 (doc-extract-protocol:block-attrs apples))))
    (ok (equal (format nil "Shopping~%Fruit~%Apples~%Pears~%Bread~%Between the lists.~%First step~%Second step~%Sub step~%Third step")
               (doc-extract-protocol:extract-text (%b) (%office-fixture "office-lists.docx") :format :docx))
        "list items are lines of text; header and footer are not body text")))

(deftest docx-header-and-footer-are-furniture
  (let* ((doc (%docx-lists-doc))
         (blocks (doc-extract-protocol:extracted-document-blocks doc))
         (head (first blocks))
         (foot (car (last blocks))))
    (ok (equal "Running head" (doc-extract-protocol:block-plain-text head)))
    (ok (eq :furniture (doc-extract-protocol:block-layer head)))
    (ok (equal '(:role :page-header) (doc-extract-protocol:block-attrs head)))
    (ok (equal "Page footer" (doc-extract-protocol:block-plain-text foot)))
    (ok (equal '(:role :page-footer) (doc-extract-protocol:block-attrs foot)))
    (ok (equal (format nil "Running head~%Page footer")
               (doc-extract-protocol:document-text doc :layer :furniture)))
    (ng (search "Running head" (doc-extract-protocol:document-text doc)))
    (ok (equal "Shopping" (doc-extract-protocol:section-title
                           (first (doc-extract-protocol:extract-sections
                                   (%b) (%office-fixture "office-lists.docx") :format :docx))))
        "no untitled section for the header")))

(deftest office-core-properties
  "docProps/core.xml in extract-metadata and the document metadata, as
   python-docx / openpyxl read it."
  (let ((want (%office-expected :docx-core))
        (md (doc-extract-protocol:extract-metadata
             (%b) (%office-fixture "office-lists.docx") :format :docx)))
    (ok (eq :docx (getf md :format)))
    (ok (equal (getf want :title) (getf md :title)))
    (ok (equal (list (getf want :creator)) (getf md :authors)))
    (dolist (k '(:subject :keywords :language :last-modified-by :revision))
      (ok (equal (getf want k) (getf md k)) (format nil "~s: ~s" k (getf md k))))
    (ok (equal (list :created (getf want :created) :modified (getf want :modified))
               (getf md :dates))
        (format nil "~s" (getf md :dates)))
    (let ((dm (doc-extract-protocol:extracted-document-metadata (%docx-lists-doc))))
      (ok (equal (getf want :title) (doc-extract-protocol:document-metadata-title dm)))
      (ok (equal (list (getf want :creator)) (doc-extract-protocol:document-metadata-authors dm)))
      (ok (equal "en-GB" (doc-extract-protocol:document-metadata-language dm)))
      (ok (equal (getf want :created)
                 (getf (doc-extract-protocol:document-metadata-dates dm) :created)))))
  (let ((want (%office-expected :xlsx-core))
        (md (doc-extract-protocol:extract-metadata
             (%b) (%office-fixture "office-formats.xlsx") :format :xlsx)))
    (ok (equal (getf want :title) (getf md :title)))
    (ok (equal (list (getf want :creator)) (getf md :authors)))
    (ok (equal (list :created (getf want :created) :modified (getf want :modified))
               (getf md :dates))))
  (ok (equal '(:format :docx-xml
               :mimetype "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
             (doc-extract-protocol:extract-metadata (%b) (%wdoc (%wp "x")) :format :docx-xml))
      "an unzipped part has no core properties"))

(defun %wnum (text num-id ilvl)
  (format nil "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"~d\"/><w:numId w:val=\"~d\"/></w:numPr></w:pPr><w:r><w:t>~a</w:t></w:r></w:p>"
          ilvl num-id text))

(defparameter *numbering-xml*
  (format nil "<w:numbering xmlns:w=\"~a\"><w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"upperRoman\"/><w:lvlText w:val=\"%1.\"/></w:lvl><w:lvl w:ilvl=\"1\"><w:start w:val=\"1\"/><w:numFmt w:val=\"lowerLetter\"/><w:lvlText w:val=\"%1.%2)\"/></w:lvl></w:abstractNum><w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num><w:num w:numId=\"2\"><w:abstractNumId w:val=\"0\"/><w:lvlOverride w:ilvl=\"0\"><w:startOverride w:val=\"5\"/></w:lvlOverride></w:num></w:numbering>"
          *w-ns*))

(defun %docx-package (body &rest parts)
  (apply #'%zip
         "_rels/.rels" (%rels "rId1" "officeDocument" "word/document.xml")
         "word/document.xml"
         (format nil "<w:document xmlns:w=\"~a\" xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\"><w:body>~a</w:body></w:document>"
                 *w-ns* body)
         parts))

(deftest docx-multilevel-numbering-and-start-override
  "%1.%2) level text, upperRoman / lowerLetter formats, a lvlOverride
   startOverride, and a second list (another numId) at the same depth."
  (let* ((pkg (%docx-package
               (concatenate 'string (%wnum "a" 1 0) (%wnum "b" 1 1) (%wnum "c" 1 1)
                            (%wnum "d" 1 0) (%wnum "e" 2 0) (%wnum "no list" 0 0))
               "word/_rels/document.xml.rels" (%rels "rId1" "numbering" "numbering.xml")
               "word/numbering.xml" *numbering-xml*))
         (blocks (doc-extract-protocol:extracted-document-blocks
                  (doc-extract-protocol:extract-document (%b) pkg :format :docx))))
    (ok (equal '((:ordered ("I." "a") (:ordered ("I.a)" "b") ("I.b)" "c")) ("II." "d"))
                 (:ordered ("V." "e")))
               (mapcar #'%list-shape (subseq blocks 0 2)))
        (format nil "~s" (mapcar #'%list-shape (remove-if-not (lambda (b) (typep b 'doc-extract-protocol:list-block)) blocks))))
    (ok (typep (third blocks) 'doc-extract-protocol:text-block) "numId 0 is no list")))

(deftest docx-notes-and-first-page-header
  "Footnotes (separators left out) and a first-page header are furniture."
  (let* ((pkg (%docx-package
               (concatenate 'string (%wp "Body")
                            "<w:sectPr><w:headerReference w:type=\"first\" r:id=\"rH\"/></w:sectPr>")
               "word/_rels/document.xml.rels"
               (%rels "rF" "footnotes" "footnotes.xml" "rH" "header" "header2.xml")
               "word/footnotes.xml"
               (format nil "<w:footnotes xmlns:w=\"~a\"><w:footnote w:type=\"separator\" w:id=\"-1\"><w:p><w:r><w:separator/></w:r></w:p></w:footnote><w:footnote w:id=\"1\">~a</w:footnote></w:footnotes>"
                       *w-ns* (%wp "A note."))
               "word/header2.xml"
               (format nil "<w:hdr xmlns:w=\"~a\">~a</w:hdr>" *w-ns* (%wp "Title page head"))))
         (doc (doc-extract-protocol:extract-document (%b) pkg :format :docx))
         (blocks (doc-extract-protocol:extracted-document-blocks doc)))
    (ok (equal '("Title page head" "Body" "A note.")
               (mapcar #'doc-extract-protocol:block-plain-text blocks)))
    (ok (equal '(:role :page-header :variant "first") (doc-extract-protocol:block-attrs (first blocks))))
    (ok (equal '(:role :footnote :note-id "1") (doc-extract-protocol:block-attrs (third blocks))))
    (ok (equal "Body" (doc-extract-protocol:extract-text (%b) pkg :format :docx)))))

(deftest office-new-blocks-dump-round-trip
  "Lists, furniture and typed cell attrs survive the JSON data model."
  (dolist (doc (list (%docx-lists-doc)
                     (doc-extract-protocol:extract-document
                      (%b) (%office-fixture "office-formats.xlsx") :format :xlsx)))
    (let ((round (doc-extract-protocol:parse-extracted-document
                  (doc-extract-protocol:dump-document doc))))
      (ok (doc-extract-protocol:document-equivalent-p doc round :level :strict)))))
