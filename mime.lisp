;;;; mime.lisp --- Internet mail read: headers, MIME parts and their encodings, HTML as text.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A saved mail (.eml), and each message taken out of a mailbox, is
;;;; internet mail: headers, then a body that may be made of parts within
;;;; parts (MIME), each in an encoding of its own (base64, quoted-printable)
;;;; and a charset. It is read here from its octets, by positions in them,
;;;; never copied whole; a text part is decoded when it is shown, an attachment
;;;; as the message is read. Parts within parts are read to a depth, and to a
;;;; number of them, and a boundary that never comes leaves the rest of the
;;;; message one part.
;;;; HTML is read as text: its markup left out, links and pictures named,
;;;; nothing it points to fetched. Mail is written too, for the messages of a
;;;; mailbox read (items.lisp): parts in base64 or quoted-printable, headers
;;;; of other characters than ASCII as encoded words, lines folded.

(in-package #:outlook)

(defparameter *mime-part-limit* 5000
  "The most parts of a message read, all its multiparts together; those after
are left out, and the message says so.")

(defparameter *mime-header-limit* 10000
  "The most headers of one message or part read, in at most 100 octets for
each (a megabyte for 10,000): those after are read as its body, and the
message says its headers were cut.")

(defvar *mime-parts-left* 0
  "How many more parts the message being read may have (*MIME-PART-LIMIT*).")

(defvar *mime-parts-cut* nil
  "True once a part of the message being read was left out, past
*MIME-PART-LIMIT*.")

(define-record (mime-part (:copier nil))
  "A part of internet mail, or the whole message: HEADERS, each (NAME . VALUE)
in order, NAME in lower case, VALUE unfolded; TYPE, its content type in lower
case (text/plain); PARAMETERS of the type, and DISPOSITION and its
DISPOSITION-PARAMETERS, each (NAME . VALUE); OCTETS the whole message's, the
part's headers from START below HEADER-END in them, its body from BODY-START
below BODY-END; PARTS, the parts it is made of; MESSAGE, a MIME-PART, when it is
a message itself; CUT, for a whole message, true when parts of it were left out
\(*MIME-PART-LIMIT*); HEADERS-CUT true when its headers were cut short
\(*MIME-HEADER-LIMIT*)."
  (headers nil
           :documentation "The headers of MIME-PART, each (NAME . VALUE) in order, NAME in lower case, VALUE unfolded.")
  (type nil :documentation "The content type of MIME-PART in lower case (text/plain).")
  (parameters nil :documentation "The parameters of the content type of MIME-PART, each (NAME . VALUE).")
  (disposition nil :documentation "The disposition of MIME-PART.")
  (disposition-parameters nil :documentation "The parameters of the disposition of MIME-PART, each (NAME . VALUE).")
  (octets nil :documentation "The octets of the whole message MIME-PART is in.")
  (start nil :documentation "Where the headers of MIME-PART start in its octets.")
  (header-end nil :documentation "Where the headers of MIME-PART end in its octets.")
  (body-start nil :documentation "Where the body of MIME-PART starts in its octets.")
  (body-end nil :documentation "Where the body of MIME-PART ends in its octets.")
  (parts '() :documentation "The parts MIME-PART is made of.")
  (message nil :documentation "A MIME-PART, when MIME-PART is a message itself.")
  (cut nil :documentation "For a whole message, true when parts of it were left out (*MIME-PART-LIMIT*).")
  (headers-cut nil :documentation "True when the headers of MIME-PART were cut short (*MIME-HEADER-LIMIT*)."))

(defun mime-header (part name)
  "The value of the header NAME (lower case) of PART, the first there is, or NIL."
  (cdr (assoc name (mime-part-headers part) :test #'string=)))

;;; Lines and headers

(defun mime-line-end (octets start end)
  "Where the line of OCTETS from START ends, below END: the position of its
line feed, or END."
  (or (position 10 octets :start start :end end) end))

(defparameter *mime-blanks* '(#\Space #\Tab)
  "The characters trimmed from either end of a header's name and value.")

(defun mime-headers (octets start end)
  "The headers of the message or part in OCTETS from START below END, as three
values: a list of (NAME . VALUE), NAME in lower case and VALUE unfolded (its
lines joined) as text; where its body starts (after the empty line, or END);
and true when the headers were cut short, past *MIME-HEADER-LIMIT* of them or
100 octets for each that limit allows, the rest then read as the body."
  (let ((headers '()) (count 0) (i start) (last (min end (+ start (* 100 *mime-header-limit*)))))
    ;; each header's value is gathered as a list of its lines, last first,
    ;; and joined once at the end
    (flet ((finished ()
             (nreverse (mapcar (lambda (header)
                                 (cons (car header) (format nil "~{~a~^ ~}" (reverse (cdr header)))))
                               headers))))
      (loop while (< i end)
            do (let* ((line-end (mime-line-end octets i end))
                      (text-end (if (and (> line-end i) (= 13 (aref octets (1- line-end)))) (1- line-end) line-end)))
                 (cond ((= text-end i) (return-from mime-headers (values (finished) (min end (1+ line-end)))))
                       ((or (> line-end last)
                            (and (>= count *mime-header-limit*) (not (member (aref octets i) '(32 9)))))
                        (return-from mime-headers (values (finished) i t)))
                       ((and headers (member (aref octets i) '(32 9)))       ; a line folded on
                        (push (string-trim *mime-blanks* (octets-string octets :start i :end text-end))
                              (cdr (first headers))))
                       (t (let ((colon (position 58 octets :start i :end text-end)))
                            (if colon
                                (progn
                                  (push (list (string-downcase
                                               (string-trim *mime-blanks* (octets-string octets :start i :end colon)))
                                              (string-trim *mime-blanks*
                                                           (octets-string octets :start (1+ colon) :end text-end)))
                                        headers)
                                  (incf count))
                                ;; no header: the body began without its empty line
                                (return-from mime-headers (values (finished) i))))))
                 (setf i (1+ line-end))))
      (values (finished) end))))

(defun mime-parameters (text)
  "TEXT, a header's value such as text/plain; charset=\"utf-8\", as two
values: what comes before its first ; in lower case, and its parameters,
each (NAME . VALUE), NAME in lower case, a value given in parts or in a
charset of its own (name*0*=utf-8''%C3%A9...) put together and decoded.
These come first, so that one is found before a plain parameter of the same
name, the stand-in a mail program adds for readers that know only plain ones
\(RFC 2231, RFC 6266 4.3). A part numbered with more than four digits is no
part, and is not read as one."
  (let* ((parts (mime-split-parameters text))
         (head (string-downcase (string-trim *mime-blanks* (or (first parts) ""))))
         (plain '()) (pieces '()) (joined '()))
    (dolist (part (rest parts))
      (let ((equals (position #\= part)))
        (when equals
          (let ((name (string-downcase (string-trim *mime-blanks* (subseq part 0 equals))))
                (value (string-trim *mime-blanks* (subseq part (1+ equals)))))
            (when (and (>= (length value) 2) (char= #\" (char value 0)) (char= #\" (char value (1- (length value)))))
              (setf value (cl-ppcre:regex-replace-all "\\\\(.)" (subseq value 1 (1- (length value))) "\\1")))
            (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "^([^*]+)\\*(?:(\\d{1,4}))?(\\*)?$" name)
              (if match
                  (push (list (aref groups 0)
                              (if (aref groups 1) (parse-integer (aref groups 1)) 0)
                              (and (or (aref groups 2) (null (aref groups 1))) t)
                              value)
                        pieces)
                  (push (cons name value) plain)))))))
    ;; a value in parts or with its charset: name*=utf-8''..., name*0*=...; name*1=...
    (dolist (named (let ((by-name (make-hash-table :test #'equal)) (order '()))
                     (dolist (piece (reverse pieces))
                       (unless (gethash (first piece) by-name) (push (first piece) order))
                       (push piece (gethash (first piece) by-name)))
                     (mapcar (lambda (name) (cons name (gethash name by-name))) order)))
      (let* ((name (car named))
             (mine (sort (cdr named) #'< :key #'second))
             (charset nil)
             (octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
        (loop for (nil index encoded value) in mine
              do (let ((value value))
                   (when (and encoded (= index 0))
                     (let ((first (position #\' value)))
                       (when first
                         (let ((second (position #\' value :start (1+ first))))
                           (when second
                             (setf charset (subseq value 0 first) value (subseq value (1+ second))))))))
                   (loop for b across (if encoded (percent-decoded-octets value) (string-octets value))
                         do (vector-push-extend b octets))))
        (push (cons name (charset-text (coerce octets '(simple-array (unsigned-byte 8) (*))) charset)) joined)))
    (values head (nreconc joined (nreverse plain)))))

(defun mail-address-in (text)
  "The first address in TEXT, a header's value, written name@place: the run of
characters around its first @ that has some on either side, up to white
space, <, > or \" each way; NIL when there is none."
  (flet ((allowed (c) (not (member c '(#\< #\> #\" #\Space #\Tab #\Newline #\Return #\Page)))))
    (loop for at = (position #\@ text) then (position #\@ text :start (1+ at))
          while at
          do (let ((start (or (position-if-not #'allowed text :end at :from-end t) -1))
                   (end (or (position-if-not #'allowed text :start (1+ at)) (length text))))
               (when (and (< (1+ start) at) (> end (1+ at)))
                 (return (subseq text (1+ start) end)))))))

(defun mime-split-parameters (text)
  "TEXT split at each ; not within double quotes."
  (let ((parts '()) (start 0) (quoted nil) (i 0))
    (loop while (< i (length text))
          do (let ((c (char text i)))
               (cond ((and quoted (char= c #\\)) (incf i))
                     ((char= c #\") (setf quoted (not quoted)))
                     ((and (not quoted) (char= c #\;)) (push (subseq text start i) parts) (setf start (1+ i))))
               (incf i)))
    (nreverse (cons (subseq text (min start (length text))) parts))))

;;; Encoded words in headers

(defun mime-decode-words (text)
  "TEXT, a header's value, its encoded words (=?charset?B?...?= and
=?charset?Q?...?=) decoded in their charset, the space between two of them
left out."
  (if (not (search "=?" text))
      text
      (let ((out (make-string-output-stream)) (at 0) (last-end nil))
        (cl-ppcre:do-scans (start end group-starts group-ends "=\\?([^?\\s]+)\\?([bBqQ])\\?([^?]*)\\?=" text)
          (let ((between (subseq text at start)))
            ;; only spaces between two encoded words: they go
            (unless (and last-end (= at last-end) (every (lambda (c) (member c '(#\Space #\Tab))) between))
              (write-string between out)))
          (let* ((charset (subseq text (aref group-starts 0) (aref group-ends 0)))
                 (charset (subseq charset 0 (or (position #\* charset) (length charset))))
                 (encoding (char-upcase (char text (aref group-starts 1))))
                 (data (subseq text (aref group-starts 2) (aref group-ends 2)))
                 (octets (if (char= encoding #\B)
                             (base64-octets (string-octets data))
                             (mime-quoted-printable-octets (string-octets (substitute #\Space #\_ data))))))
            (write-string (charset-text octets charset) out))
          (setf at end last-end end))
        (write-string text out :start at)
        (get-output-stream-string out))))

;;; Transfer encodings

(defun mime-quoted-printable-each (octets start end function)
  "Call FUNCTION on each octet quoted-printable in OCTETS from START below END
stands for, in order: =XX the octet XX, = at a line's end joining it to the
next, the rest as it is."
  (let ((i start))
    (flet ((hex (o) (cond ((<= 48 o 57) (- o 48)) ((<= 65 o 70) (- o 55)) ((<= 97 o 102) (- o 87)))))
      (loop while (< i end)
            do (let ((o (aref octets i)))
                 (if (/= o 61)
                     (progn (funcall function o) (incf i))
                     (let ((a (and (< (+ i 1) end) (hex (aref octets (+ i 1)))))
                           (b (and (< (+ i 2) end) (hex (aref octets (+ i 2))))))
                       (cond ((and a b) (funcall function (+ (* 16 a) b)) (incf i 3))
                             ;; a soft line break: = then spaces then the line's end
                             ((let ((j (1+ i)))
                                (loop while (and (< j end) (member (aref octets j) '(32 9))) do (incf j))
                                (cond ((and (< j end) (= (aref octets j) 10)) (setf i (1+ j)) t)
                                      ((and (< (1+ j) end) (= (aref octets j) 13) (= (aref octets (1+ j)) 10))
                                       (setf i (+ j 2))
                                       t)
                                      ((= j end) (setf i end) t))))
                             (t (funcall function o) (incf i))))))))))

(defun mime-quoted-printable-octets (octets &key (start 0) (end (length octets)))
  "The octets quoted-printable in OCTETS from START below END stands for
\(MIME-QUOTED-PRINTABLE-EACH)."
  (let ((out (make-array (- end start) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (mime-quoted-printable-each octets start end (lambda (o) (vector-push o out)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

;;; Written

(defun mime-base64 (octets)
  "OCTETS in base64 (BASE64-STRING) in lines of 76 characters, each ended by a
line feed, as a part of mail is written: the octets of those ASCII
characters, made a thousand lines at a time, so that a large attachment
takes no text as large as itself. Time in proportion to OCTETS."
  (let* ((octets (coerce octets '(simple-array (unsigned-byte 8) (*))))
         (count (length octets))
         (piece (* 57 1024))
         (out (make-array (+ (* 4 (ceiling count 3)) (ceiling count 57)) :element-type '(unsigned-byte 8)))
         (at 0))
    (loop for start from 0 below count by piece
          do (let ((text (base64-string octets :start start :end (min count (+ start piece)))))
               (loop for c across text for i from 1
                     do (setf (aref out at) (char-code c))
                        (incf at)
                        (when (or (zerop (mod i 76)) (= i (length text)))
                          (setf (aref out at) 10)
                          (incf at)))))
    out))

(defun mime-quoted-printable (text)
  "TEXT, a string (in UTF-8) or octets, in quoted-printable (RFC 2045 6.7), as
octets. Its lines end in line feeds, a carriage return before one left out.
An octet that is not printable ASCII, = itself, and a space or tab at a line's
end are written =XX; a line longer than 76 characters is broken by a = at the
end of each piece."
  (let* ((octets (coerce (if (stringp text) (string-octets text) text) '(simple-array (unsigned-byte 8) (*))))
         (count (length octets))
         (out (make-array (+ 16 (* 3 count) (* 2 (ceiling (* 3 count) 75))) :element-type '(unsigned-byte 8)))
         (at 0) (column 0)
         (digits "0123456789ABCDEF"))
    (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum count at column)
             (type (simple-array (unsigned-byte 8) (*)) out) (optimize speed))
    (loop for i of-type fixnum from 0 below count
          for o of-type (unsigned-byte 8) = (aref octets i)
          do (cond ((= o 10)
                    (setf (aref out at) 10 column 0)
                    (incf at))
                   ((and (= o 13) (< (1+ i) count) (= 10 (aref octets (1+ i)))))
                   (t (let* ((last (or (= (1+ i) count) (= 10 (aref octets (1+ i)))
                                       (and (= 13 (aref octets (1+ i))) (< (+ i 2) count)
                                            (= 10 (aref octets (+ i 2))))))
                             (plain (or (<= 33 o 60) (<= 62 o 126) (and (or (= o 32) (= o 9)) (not last))))
                             (width (if plain 1 3)))
                        (when (> (+ column width) 75)
                          (setf (aref out at) 61 (aref out (1+ at)) 10 column 0)
                          (incf at 2))
                        (if plain
                            (setf (aref out at) o)
                            (setf (aref out at) 61
                                  (aref out (+ at 1)) (char-code (schar digits (ash o -4)))
                                  (aref out (+ at 2)) (char-code (schar digits (logand o 15)))))
                        (incf at width)
                        (incf column width)))))
    (subseq out 0 at)))

(defun mime-ascii-p (text)
  "True when TEXT is printable ASCII alone, with spaces and tabs."
  (every (lambda (c) (or (char<= #\Space c #\~) (char= c #\Tab))) text))

(defun mime-encode-words (text)
  "TEXT as a header's value may hold it: as it is when it is printable ASCII,
else in encoded words of UTF-8 in base64 (RFC 2047), each short enough for a
line and holding whole characters."
  (if (mime-ascii-p text)
      text
      (let ((words '()) (piece (make-string-output-stream)) (size 0))
        (flet ((flush ()
                 (let ((chunk (get-output-stream-string piece)))
                   (when (plusp (length chunk))
                     (push (format nil "=?utf-8?B?~a?=" (base64-string (string-octets chunk))) words))
                   (setf size 0))))
          (loop for c across (one-line text)
                for octets = (char-octet-length c)
                do (when (> (+ size octets) 45) (flush))
                   (write-char c piece)
                   (incf size octets))
          (flush)
          (format nil "~{~a~^ ~}" (nreverse words))))))

(defun mime-quoted-string (text)
  "TEXT as a quoted string of a header (RFC 5322 3.2.4): between double
quotes, each double quote and backslash in it after a backslash, so that a
reader takes it back as it is."
  (format nil "\"~a\"" (cl-ppcre:regex-replace-all "([\"\\\\])" text "\\\\\\1")))

(defun mime-parameter (name value)
  "The parameter NAME of a header, given VALUE, as written after a ; of its
line: NAME=\"VALUE\" when VALUE is printable ASCII (MIME-QUOTED-STRING), else
with VALUE in UTF-8 percent-encoded (RFC 2231), NAME*=utf-8''..."
  (if (mime-ascii-p value)
      (format nil "~a=~a" name (mime-quoted-string value))
      (format nil "~a*=utf-8''~a" name (percent-encoded value :safe "-._~"))))

(defun mime-header-line (name value)
  "The header NAME with VALUE as a line of mail, folded before a space where
it would pass 78 characters, ended by a line feed; a line break in VALUE
made a space. Encoded words (MIME-ENCODE-WORDS) are apart by spaces and so
folded between; a word with no space in it longer than a line, such as a
long address or link, is kept whole on its own line, as folding within it
would change it."
  (let ((words (uiop:split-string (substitute-if #\Space (lambda (c) (member c '(#\Return #\Newline))) value)
                                  :separator " "))
        (column (+ 2 (length name))))
    (with-output-to-string (out)
      (format out "~a:" name)
      (loop for word in words for first = t then nil
            do (when (and (not first) (> (+ column 1 (length word)) 78))
                 (write-char #\Newline out)
                 (setf column 0))
               (write-char #\Space out)
               (write-string word out)
               (incf column (1+ (length word))))
      (write-char #\Newline out))))

;;; Parts

(defun mime-read (octets &key (start 0) (end (length octets)) (depth 0))
  "The internet mail in OCTETS from START below END, as a MIME-PART: its
headers, its type, its parts read in turn to a depth of twice
*OUTLOOK-NESTING-LIMIT*, at most *MIME-PART-LIMIT* of them in all (MIME-PART-CUT
says when some were left out), and a part that is a message read as one, its
transfer encoding undone first."
  (if (zerop depth)
      (let ((*mime-parts-left* *mime-part-limit*) (*mime-parts-cut* nil))
        (let ((part (mime-read-part octets start end depth)))
          (setf (mime-part-cut part) *mime-parts-cut*)
          part))
      (mime-read-part octets start end depth)))

(defun mime-read-part (octets start end depth)
  "The message or part in OCTETS from START below END, at DEPTH, as a
MIME-PART, for MIME-READ."
  (multiple-value-bind (headers body-start cut) (mime-headers octets start end)
    (let ((part (make-mime-part :headers headers :octets octets :start start :header-end body-start
                                :body-start body-start :body-end end :headers-cut cut)))
      (multiple-value-bind (type parameters)
          (mime-parameters (or (cdr (assoc "content-type" headers :test #'string=)) "text/plain"))
        (setf (mime-part-type part) (if (find #\/ type) type "text/plain")
              (mime-part-parameters part) parameters))
      (let ((disposition (cdr (assoc "content-disposition" headers :test #'string=))))
        (when disposition
          (multiple-value-bind (kind parameters) (mime-parameters disposition)
            (setf (mime-part-disposition part) kind (mime-part-disposition-parameters part) parameters))))
      (let ((type (mime-part-type part)))
        (cond ((>= depth (* 2 *outlook-nesting-limit*)))
              ((uiop:string-prefix-p "multipart/" type)
               (let ((boundary (cdr (assoc "boundary" (mime-part-parameters part) :test #'string=))))
                 (when (and boundary (plusp (length boundary)))
                   (setf (mime-part-parts part) (mime-split octets body-start end boundary depth)))))
              ((string= type "message/rfc822")
               (setf (mime-part-message part)
                     (if (mime-plain-encoding-p part)
                         (mime-read octets :start body-start :end end :depth (1+ depth))
                         (mime-read (mime-part-content part) :depth (1+ depth)))))))
      part)))

(defun mime-plain-encoding-p (part)
  "True when PART's body is written as it is (7bit, 8bit, binary, or none said)."
  (member (string-downcase (string-trim " " (or (mime-header part "content-transfer-encoding") "7bit")))
          '("7bit" "8bit" "binary") :test #'string=))

(defun mime-delimiter-kind (octets start end)
  "What the rest of a line that begins with a boundary's delimiter, in OCTETS
from START below END, makes it: :PART when only blanks follow, :CLOSE when
-- and only blanks follow, NIL when anything else does, the line then being
text (a boundary that begins as another's, abc and abc.1, is a different
one)."
  (let ((last (or (position-if-not (lambda (o) (member o '(9 13 32))) octets :start start :end end :from-end t)
                  (1- start))))
    (cond ((< last start) :part)
          ((and (= last (1+ start)) (= 45 (aref octets start) (aref octets (1+ start)))) :close))))

(defun mime-split (octets start end boundary depth)
  "The parts of a multipart body in OCTETS from START below END, between the
lines --BOUNDARY, each read with MIME-READ at DEPTH + 1, as long as the
message may have more (*MIME-PARTS-LEFT*); the last running to END when its
closing line --BOUNDARY-- never comes. NIL when the boundary is never found."
  (let* ((delimiter (string-octets (concatenate 'string "--" boundary)))
         (marks '()) (closed nil) (i start))
    ;; the delimiter lines: their starts, and where the parts after them start
    (loop while (and (< i end) (not closed))
          do (let ((line-end (mime-line-end octets i end)))
               (when (and (<= (+ i (length delimiter)) line-end)
                          (not (mismatch delimiter octets :start2 i :end2 (+ i (length delimiter)))))
                 (case (mime-delimiter-kind octets (+ i (length delimiter)) line-end)
                   (:close (push (cons i nil) marks) (setf closed t))
                   (:part (push (cons i (min end (1+ line-end))) marks))))
               (setf i (1+ line-end))))
    (setf marks (nreverse marks))
    (let ((parts '()))
      (loop for (mark . rest) on marks
            for part-start = (cdr mark)
            while part-start
            do (when (<= *mime-parts-left* 0)
                 (setf *mime-parts-cut* t)
                 (return))
               (decf *mime-parts-left*)
               (let* ((next (first rest))
                      ;; the line end before the next delimiter belongs to it
                      (part-end (if next
                                    (let ((e (car next)))
                                      (when (and (> e part-start) (= 10 (aref octets (1- e)))) (decf e))
                                      (when (and (> e part-start) (= 13 (aref octets (1- e)))) (decf e))
                                      e)
                                    end)))
                 (push (mime-read octets :start part-start :end (max part-start part-end) :depth (1+ depth)) parts)))
      (nreverse parts))))

(defun mime-part-content (part &key (most *outlook-largest-file*))
  "The octets of PART's body, its transfer encoding undone (base64,
quoted-printable); at most MOST of them read, *OUTLOOK-LARGEST-FILE* unless
given."
  (let* ((octets (mime-part-octets part))
         (start (mime-part-body-start part))
         (end (min (mime-part-body-end part) (+ start most)))
         (encoding (string-downcase (string-trim " " (or (mime-header part "content-transfer-encoding") "")))))
    (cond ((string= encoding "base64") (base64-octets octets :start start :end end))
          ((string= encoding "quoted-printable") (mime-quoted-printable-octets octets :start start :end end))
          (t (subseq octets start end)))))

(defun mime-part-content-size (part &key (most *outlook-largest-file*))
  "How many octets MIME-PART-CONTENT gives of PART, worked out without
decoding it: three for every four letters of base64, the octets
quoted-printable stands for counted as they are found."
  (let* ((octets (mime-part-octets part))
         (start (mime-part-body-start part))
         (end (min (mime-part-body-end part) (+ start most)))
         (encoding (string-downcase (string-trim " " (or (mime-header part "content-transfer-encoding") "")))))
    (cond ((string= encoding "base64")
           (floor (* 3 (count-if (lambda (o) (or (<= 65 o 90) (<= 97 o 122) (<= 48 o 57) (= o 43) (= o 47)))
                                 octets :start start :end end))
                  4))
          ((string= encoding "quoted-printable")
           (let ((count 0))
             (mime-quoted-printable-each octets start end (lambda (o) (declare (ignore o)) (incf count)))
             count))
          (t (- end start)))))

(defun mail-attachment-contents (attachment)
  "The octets ATTACHMENT holds: decoded from its part of the message the
first time they are asked for, or read from where the mailbox's reader wrote
them each time (MAIL-DATA-PIECE), no more than *OUTLOOK-LARGEST-FILE*; NIL
for a message or an attachment not read."
  (or (mail-attachment-octets attachment)
      (let ((part (mail-attachment-part attachment)) (place (mail-attachment-place attachment)))
        (cond (part (setf (mail-attachment-octets attachment) (mime-part-content part)))
              (place (mail-data-piece place :limit *outlook-largest-file*))))))

(defun mail-attachment-has-contents-p (attachment)
  "True when ATTACHMENT holds octets: decoded, still in its message, or where
the mailbox's reader wrote them."
  (or (mail-attachment-octets attachment) (mail-attachment-part attachment) (mail-attachment-place attachment)))

(defun mail-attachment-size (attachment)
  "How many octets ATTACHMENT holds (MAIL-ATTACHMENT-CONTENTS), told without
decoding or reading them where it can be."
  (let ((octets (mail-attachment-octets attachment)) (part (mail-attachment-part attachment))
        (place (mail-attachment-place attachment)))
    (cond (octets (length octets))
          (part (mime-part-content-size part))
          (place (third place))
          (t 0))))

(defun mail-attachment-head (attachment count)
  "The first COUNT octets of ATTACHMENT's contents, or all when it holds
fewer, decoding or reading no more of them than that takes."
  (let ((octets (mail-attachment-octets attachment)) (part (mail-attachment-part attachment))
        (place (mail-attachment-place attachment)))
    (cond (octets (subseq octets 0 (min count (length octets))))
          (place (mail-data-piece place :most count))
          ;; base64 takes four letters for three octets, quoted-printable up to three for one, and the lines of
          ;; either end in a few more
          (part (let ((head (mime-part-content part :most (* 4 count))))
                  (subseq head 0 (min count (length head)))))
          (t (make-array 0 :element-type '(unsigned-byte 8))))))

(defun mime-part-text (part &key (most *outlook-largest-file*))
  "PART's body as text, in its charset, from at most MOST octets of it as written."
  (charset-text (mime-part-content part :most most)
                (cdr (assoc "charset" (mime-part-parameters part) :test #'string=))))

(defun mime-leaves (part)
  "The parts of PART that are made of no others, in order; a part that is a
message is one, its own parts not among them."
  (if (mime-part-parts part)
      (mapcan #'mime-leaves (mime-part-parts part))
      (list part)))

(defun mime-part-name (part)
  "The name PART gives its contents, as an attachment's file: its
disposition's filename or its type's name, encoded words decoded; NIL for none."
  (let ((name (or (cdr (assoc "filename" (mime-part-disposition-parameters part) :test #'string=))
                  (cdr (assoc "name" (mime-part-parameters part) :test #'string=)))))
    (and name (plusp (length name)) (mime-decode-words name))))

(defun mime-text-part (leaves type)
  "The first part among LEAVES, a message's parts made of no others, of the
TYPE given (text/plain, text/html), neither named nor an attachment; NIL for
none."
  (find-if (lambda (leaf) (and (string= (mime-part-type leaf) type) (not (mime-part-name leaf))
                               (not (equal (mime-part-disposition leaf) "attachment"))))
           leaves))

(defun mime-body-part (leaves)
  "The part among LEAVES, a message's parts made of no others, that is its
text to show: its first plain text, else its first HTML (MIME-TEXT-PART);
NIL for none."
  (or (mime-text-part leaves "text/plain") (mime-text-part leaves "text/html")))

(defun mime-attachment-p (part body)
  "True when PART, a part made of no others, is an attachment of the message
whose BODY is shown (a part, or NIL): one marked as one, one with a name, a
message, one that is neither plain text nor HTML, or a second text of BODY's
own type. A text of the other type says the same as BODY another way, and is
none."
  (let ((type (mime-part-type part)))
    (or (equal (mime-part-disposition part) "attachment")
        (and (mime-part-name part) t)
        (mime-part-message part)
        (not (member type '("text/plain" "text/html") :test #'string=))
        (and body (not (eq part body)) (equal type (mime-part-type body))))))

;;; Dates

(defparameter *mail-zones*
  '(("UT" . 0) ("UTC" . 0) ("GMT" . 0) ("Z" . 0) ("EST" . -500) ("EDT" . -400) ("CST" . -600) ("CDT" . -500)
    ("MST" . -700) ("MDT" . -600) ("PST" . -800) ("PDT" . -700))
  "Time zones mail may name by letters, each with its offset as +HHMM is written.")

(defun mail-date-time (text)
  "The universal time a mail's date TEXT (Tue, 7 Oct 2026 09:15:00 +1300)
says, or NIL when it cannot be read as one or is outside 1900 to 9999 in
universal time (MAIL-TIME-P)."
  (multiple-value-bind (match groups)
      (cl-ppcre:scan-to-strings (load-time-value
                                 (cl-ppcre:create-scanner
                                  (concatenate 'string
                                               "(?i)(\\d{1,2})\\s+(jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)"
                                               "[a-z]*\\.?\\s+(\\d{2,4})\\s+(\\d{1,2}):(\\d{2})(?::(\\d{2}))?"
                                               "(?:\\s*([+-]\\d{4}|[a-z]{1,5}))?")))
                                (or text ""))
    (when match
      (ignore-errors
       (let* ((day (parse-integer (aref groups 0)))
              (month (1+ (position (aref groups 1) *short-month-names* :test #'string-equal)))
              (year (let ((y (parse-integer (aref groups 2))))
                      (cond ((< y 50) (+ y 2000)) ((< y 100) (+ y 1900)) (t y))))
              (zone (let ((z (aref groups 6)))
                      (cond ((null z) 0)
                            ((member (char z 0) '(#\+ #\-)) (parse-integer z))
                            (t (or (cdr (assoc z *mail-zones* :test #'string-equal)) 0)))))
              (offset (* (signum zone) (+ (* 3600 (floor (abs zone) 100)) (* 60 (mod (abs zone) 100))))))
         (and (valid-date-p year month day) (<= 1900 year 9999)
              (let ((time (- (encode-universal-time (if (aref groups 5) (parse-integer (aref groups 5)) 0)
                                                    (parse-integer (aref groups 4))
                                                    (parse-integer (aref groups 3)) day month year 0)
                             offset)))
                (and (mail-time-p time) time))))))))

;;; A message read

(defparameter *mail-shown-headers*
  '("reply-to"
    "sender"
    "return-path"
    "in-reply-to"
    "x-mailer"
    "user-agent"
    "x-originating-ip"
    "importance"
    "x-priority")
  "The headers of internet mail shown among what a message says of itself,
besides those every message shows; and those the reading of a mailbox adds,
what it found wrong in the message (X-Tuatara-Reading-Note), as readpst
added its own (X-libpst-...).")

(defun mime-mail (part &key (depth 0) own brief)
  "The MAIL the internet mail PART (MIME-READ) is: its headers, its body (its
plain text, else its HTML read as text, from no more of it than
MAIL-BODY-MOST allows, BRIEF for a preview), its HTML, its attachments, a
message among them read as one to a depth of *OUTLOOK-NESTING-LIMIT*, and its
headers whole. OWN when the mail is one the mailbox reader wrote: only then is an
X-Tuatara-Reading-Note shown as a reading note, else by its own name, as any
header a sender may write."
  (flet ((header (name) (let ((value (mime-header part name))) (and value (mime-decode-words value)))))
    (let* ((leaves (mime-leaves part))
           (body (mime-body-part leaves))
           (received (let ((first (mime-header part "received")))
                       (and first
                            (find #\; first)
                            (mail-date-time (subseq first (1+ (position #\; first :from-end t)))))))
           (date (header "date"))
           (mail (make-mail :from (header "from") :to (header "to") :cc (header "cc") :bcc (header "bcc")
                            :subject (header "subject") :sent (mail-date-time date) :received received
                            :message-id (header "message-id")
                            :headers (string-right-trim '(#\Return #\Newline)
                                                        (octets-string (mime-part-octets part)
                                                                       :start (mime-part-start part)
                                                                       :end (mime-part-header-end part))))))
      (unless (mail-sent mail) (setf (mail-date-text mail) date))
      (dolist (name *mail-shown-headers*)
        (mail-detail mail (string-capitalize name) (header name)))
      (loop for (name . value) in (mime-part-headers part)
            when (and own (zerop depth) (string= name "x-tuatara-reading-note"))
              do (mail-detail mail "Reading note" (mime-decode-words value))
            when (or (uiop:string-prefix-p "x-libpst-" name)
                     (and (not (and own (zerop depth))) (string= name "x-tuatara-reading-note")))
              do (mail-detail mail name (mime-decode-words value)))
      (when body
        (if (string= (mime-part-type body) "text/html")
            (setf (mail-body mail) (html-text (mime-part-text body :most (mail-body-most brief)))
                  (mail-body-kind mail) :html)
            (setf (mail-body mail) (mime-part-text body :most (mail-body-most brief)) (mail-body-kind mail) :plain)))
      (let ((html (mime-text-part leaves "text/html")))
        (when html (setf (mail-html mail) (lambda () (mime-part-text html)))))
      (when (and (null (mime-part-parts part)) (uiop:string-prefix-p "multipart/" (mime-part-type part)))
        (mail-note mail "Its parts could not be told apart: the boundary they are said to be between was never found"))
      (when (mime-part-cut part)
        (mail-note mail "Only its first ~:d parts were read" *mime-part-limit*))
      (when (mime-part-headers-cut part)
        (mail-note mail "Its headers were cut: only the first ~:d were read, the rest as its text"
                   (length (mime-part-headers part))))
      (let ((count 0))
        (dolist (leaf leaves)
          (when (mime-attachment-p leaf body)
            (incf count)
            (let ((nested (mime-part-message leaf)))
              (push (make-mail-attachment
                     :name (or (mime-part-name leaf)
                               (and nested
                                    (let ((subject (mime-header nested "subject")))
                                      (and subject (mime-decode-words subject))))
                               (mail-unnamed-attachment count (mime-part-type leaf)))
                     :mime (mime-part-type leaf) :content-id (mime-header leaf "content-id")
                     :message (and nested (< depth *outlook-nesting-limit*)
                                   (mime-mail nested :depth (1+ depth) :brief brief))
                     :part (and (not nested) leaf)
                     :why (and nested
                               (>= depth *outlook-nesting-limit*)
                               "a message nested too deep to read (*outlook-nesting-limit*)"))
                    (mail-attachments mail))))))
      (setf (mail-attachments mail) (nreverse (mail-attachments mail)))
      mail)))

(defun eml-read (octets &key brief)
  "The MAIL a saved internet mail's OCTETS hold (MIME-MAIL), BRIEF for a
preview."
  (mime-mail (mime-read octets) :brief brief))

;;; HTML read as text

(defparameter *html-entities*
  '(("nbsp" . #.(string (code-char #xA0))) ("copy" . "©") ("reg" . "®") ("trade" . "™") ("hellip" . "…")
    ("mdash" . "—") ("ndash" . "–") ("lsquo" . "‘") ("rsquo" . "’") ("ldquo" . "“") ("rdquo" . "”")
    ("bull" . "•") ("middot" . "·") ("euro" . "€") ("pound" . "£") ("laquo" . "«") ("raquo" . "»")
    ("times" . "×") ("deg" . "°") ("shy" . ""))
  "Named characters of HTML that Extensible Markup Language (XML) has not, each (NAME . TEXT).")

(defun html-entity-text (name)
  "The text the HTML entity NAME (without & and ;) stands for, or NIL."
  (or (xml-entity name) (cdr (assoc name *html-entities* :test #'string=))))

(defun html-attribute-scanner (name)
  "A scanner finding the attribute NAME in an HTML tag, its value in one of
three groups."
  (cl-ppcre:create-scanner (format nil "(?is)\\s~a\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)'|([^\\s>]+))" name)))

(defparameter *html-attribute-scanners*
  (mapcar (lambda (name) (cons name (html-attribute-scanner name))) '("href" "alt" "src"))
  "The scanners of the attributes HTML-TEXT reads, made once, each (NAME .
SCANNER).")

(defun html-attribute (tag name)
  "The value of the attribute NAME in TAG, the text of an HTML tag, entities
decoded; NIL when it has none."
  (multiple-value-bind (match groups)
      (cl-ppcre:scan-to-strings (or (cdr (assoc name *html-attribute-scanners* :test #'string=))
                                    (html-attribute-scanner name))
                                tag)
    (and match (xml-text-value (or (aref groups 0) (aref groups 1) (aref groups 2)) #'html-entity-text))))

(defparameter *html-block-tags*
  '("p" "div" "br" "tr" "li" "h1" "h2" "h3" "h4" "h5" "h6" "table" "ul" "ol" "blockquote" "hr" "pre" "dt" "dd" "title")
  "HTML elements that begin a line of their own.")

(defun html-tag-name (html start end)
  "The name of the HTML tag whose name begins at START in HTML, up to a
blank, a / or END, in small letters."
  (nstring-downcase (subseq html start (or (position-if (lambda (c) (find c '(#\Space #\Tab #\Return #\Newline #\/)))
                                                        html :start start :end end)
                                           end))))

(defun html-at-p (html start text)
  "True when TEXT stands in HTML at START."
  (let ((end (+ start (length text))))
    (and (<= end (length html)) (string= text html :start2 start :end2 end))))

(defun html-comment-end (html start)
  "Where the HTML comment beginning at START in HTML (its <!--) ends, past its
-->, or --!> as browsers take it too; <!--> and <!---> are whole comments. NIL
when it has no end."
  (cond ((html-at-p html start "<!-->") (+ start 5))
        ((html-at-p html start "<!--->") (+ start 6))
        (t (loop for at = (search "--" html :start2 (+ start 4)) then (search "--" html :start2 (1+ at))
                 while at
                 when (html-at-p html at "-->") return (+ at 3)
                 when (html-at-p html at "--!>") return (+ at 4)))))

(defun html-tag-start-p (html at)
  "True when the < at AT in HTML begins a tag or other markup: a letter, ! or
? comes after it, or / and a letter. Any other is text, as browsers show it
\(price < 100)."
  (flet ((letter-p (at)
           (and (< at (length html)) (char< (char html at) (code-char 128)) (alpha-char-p (char html at)))))
    (or (letter-p (1+ at))
        (and (< (1+ at) (length html))
             (case (char html (1+ at))
               ((#\! #\?) t)
               (#\/ (letter-p (+ at 2))))))))

(defun html-tag-end (html start last-double last-single)
  "Where the HTML tag beginning at START in HTML ends, the position of its >,
one within a quoted value passed over; NIL when no > comes. A quotation mark
quotes only where a value begins, after =, and only when another comes after
it: LAST-DOUBLE and LAST-SINGLE are where the last \" and the last ' in HTML
are, or NIL. Time grows with the tag alone."
  (let ((state :name) (i (1+ start)) (n (length html)))
    (loop while (< i n)
          do (let* ((c (char html i)) (blank (member c '(#\Space #\Tab #\Return #\Newline))))
               (cond ((char= c #\>) (return i))
                     ((eq state :name) (when (char= c #\=) (setf state :before-value)))
                     (blank (when (eq state :value) (setf state :name)))
                     ((eq state :before-value)
                      (let ((last (case c (#\" last-double) (#\' last-single))))
                        (if (and last (< i last))
                            (setf i (position c html :start (1+ i)) state :name)
                            (setf state :value)))))
               (incf i)))))

(defun html-text (html)
  "The text of HTML, as a message shows it, with its markup left out, scripts,
styles and comments with it. Elements that make blocks are on lines of their
own. A link is followed by its address in <>, when that is not its text. A
picture is [picture: what it shows], its address said and not fetched.
Entities are decoded and spaces run together as HTML runs them.
Left out too is the title in the page's head. Markup that is broken loses no
text: a < that begins no tag is text, and so is a tag that never ends; after a
comment, a script, a style or a title without an end, and for a tag whose
quoted value runs over markup, how many characters are not shown is said in
their place."
  (let ((out (make-array 1024 :element-type 'character :adjustable t :fill-pointer 0))
        (i 0) (n (length html)) (pre 0) (link nil) (link-start 0) (in-head nil)
        (last-double (position #\" html :from-end t)) (last-single (position #\' html :from-end t)))
    (labels ((make-room (count)
               (let ((size (array-dimension out 0)) (need (+ (fill-pointer out) count)))
                 (when (> need size)
                   (setf out (adjust-array out (max need (* 2 size)))))))
             (put (text)
               (make-room (length text))
               (let ((at (fill-pointer out)))
                 (setf (fill-pointer out) (+ at (length text)))
                 (replace out text :start1 at)))
             (text-run (start end)
               (when (< start end)
                 (multiple-value-bind (text start end)
                     (if (find #\& html :start start :end end)
                         (let ((text (xml-text-value (subseq html start end) #'html-entity-text)))
                           (values text 0 (length text)))
                         (values html start end))
                   (if (plusp pre)
                       (put (subseq text start end))
                       ;; spaces, tabs and line ends run together into one space
                       (let ((blank nil))
                         (make-room (- end start))
                         (loop for k from start below end
                               for c = (char text k)
                               do (if (member c '(#\Space #\Tab #\Return #\Newline))
                                      (unless blank (vector-push #\Space out) (setf blank t))
                                      (progn (vector-push c out) (setf blank nil)))))))))
             (rest-not-shown (from what)
               (put (format nil "~%[~:d character~:p after ~a not shown: its end is missing]~%" (- n from) what))
               (setf i n))
             (link-ended ()
               (when (and link (plusp (length link)))
                 (let ((shown (string-trim " " (subseq out (min link-start (fill-pointer out))))))
                   (when (and (string-not-equal shown link) (string-not-equal (format nil "mailto:~a" shown) link))
                     (put (format nil " <~a>" link)))))
               (setf link nil link-start (fill-pointer out)))
             (tag (open close)
               (let* ((ending (char= #\/ (char html (1+ open))))
                      (name (html-tag-name html (if ending (+ open 2) (1+ open)) close))
                      (tag (and (member name '("a" "img") :test #'string=) (subseq html open (1+ close)))))
                 (setf i (1+ close))
                 ;; a quoted value that runs over markup takes text with it, as in a mail program: said
                 (when (and (find #\> html :start (1+ open) :end close) (find #\< html :start (1+ open) :end close))
                   (put (format nil "~%[~:d characters of a tag not shown: a quoted value in it runs over markup]~%"
                                (- close open 1))))
                 (cond
                   ((and (not ending)
                         (or (member name '("script" "style") :test #'string=) (and in-head (string= name "title"))))
                    ;; what they hold is no text: on to their end tag
                    (let ((end (search (format nil "</~a" name) html :start2 i :test #'char-equal)))
                      (if end (setf i end) (rest-not-shown i (format nil "<~a>" name)))))
                   ((string= name "head") (setf in-head (not ending)))
                   ((string= name "body") (setf in-head nil))
                   ((string= name "pre")
                    (if ending (setf pre (max 0 (1- pre))) (incf pre))
                    (put (string #\Newline)))
                   ((member name *html-block-tags* :test #'string=)
                    (put (string #\Newline))
                    (when (and (string= name "li") (not ending)) (put "• ")))
                   ((member name '("td" "th") :test #'string=) (unless ending (put (string #\Tab))))
                   ((string= name "a")
                    (link-ended)
                    (unless ending (setf link (html-attribute tag "href"))))
                   ((string= name "img")
                    (let ((alt (html-attribute tag "alt")) (source (html-attribute tag "src")))
                      (put (format nil "[picture~@[: ~a~]~@[; ~a~]]"
                                   (and alt (plusp (length alt)) alt)
                                   (and source (if (cl-ppcre:scan "(?i)^(https?|ftp):" source)
                                                   (format nil "from ~a, not fetched" source)
                                                   source)))))))))
             (markup (open)
               (let* ((declaration (find (char html (1+ open)) "!?"))
                      (close (if declaration
                                 (position #\> html :start open)
                                 (html-tag-end html open last-double last-single))))
                 (cond ((null close) (text-run open n) (setf i n))
                       (declaration (setf i (1+ close)))
                       (t (tag open close))))))
      (loop while (< i n)
            do (let ((open (or (position #\< html :start i) n)))
                 (text-run i open)
                 (cond ((= open n) (setf i n))
                       ((not (html-tag-start-p html open)) (put "<") (setf i (1+ open)))
                       ((html-at-p html open "<!--")
                        (let ((end (html-comment-end html open)))
                          (if end (setf i end) (rest-not-shown (+ open 4) "<!--"))))
                       (t (markup open)))))
      (link-ended)
      (html-text-tidied out))))

(defun html-text-tidied (text)
  "TEXT, what HTML-TEXT made of a page, with the blanks at each line's end
left out, never more than one empty line together, and no line ends or
spaces at its start or its end."
  (with-output-to-string (out)
    (let ((blanks (make-string-output-stream)) (line-ends 0) (started nil))
      (loop for c across text
            do (case c
                 ((#\Space #\Tab) (write-char c blanks))
                 (#\Newline (get-output-stream-string blanks) (incf line-ends))
                 (t (let ((before (get-output-stream-string blanks)))
                      (if started
                          (progn (loop repeat (min line-ends 2) do (write-char #\Newline out))
                                 (write-string before out))
                          (write-string (string-left-trim " " before) out))
                      (write-char c out)
                      (setf line-ends 0 started t))))))))
