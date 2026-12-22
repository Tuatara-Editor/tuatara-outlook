;;;; mail-data.lisp --- What the mailbox's reader writes beside each message for the editor, and how it is read.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The reader of a mailbox runs shut in (mailbox.lisp) and parses each
;;;; message as it writes it. Beside the message NUMBER.eml it writes one
;;;; file, .NUMBER.data, holding all the editor shows of it, so that no
;;;; message of a mailbox is parsed in the editor: what its line in the list
;;;; shows, the text a search of the list looks through and its fields
;;;; (MAILBOX-WRITE-MESSAGE-DATA); and the message read (MAIL-DATA-WRITE):
;;;; its headers, its text, what it says of itself, what could not be read of
;;;; it and its attachments with what each is, a message attached read as a
;;;; message to *OUTLOOK-NESTING-LIMIT*, as JSON; its HTML and the contents
;;;; of each attachment as they are. The file is made of those pieces one
;;;; after the other, then the index, an object in JSON saying what the line
;;;; shows and where each piece lies, then 16 digits saying where the index
;;;; begins and a line feed. One file a message keeps what is written of a
;;;; mailbox to few files, as many as the sandbox looks through
;;;; (SANDBOX-CALL). The editor reads the index and each piece with Tuatara's
;;;; JSON reader, within limits of size, depth and count (MAIL-DATA-INDEX,
;;;; MAIL-DATA-READ), and an attachment's octets only when it is opened. The
;;;; name, a full stop and a digit first, is one no folder of the mailbox
;;;; takes (PST-WRITTEN-NAME-P) and its list passes over.

(in-package #:outlook)

(defparameter *mail-data-most-entries* 20000
  "The most attachments, details and notes, all counted together, of a
message written by the mailbox's reader that the editor reads; one with more
is not read.")

(defparameter *mail-data-index-most* (* 4 1024 1024)
  "The most octets of the index of what the mailbox's reader wrote of a
message (MAIL-DATA-INDEX) that the editor reads.")

(defparameter *mail-data-most-values* 1000000
  "The most values, objects, arrays, and items in them, of the message in
JSON the mailbox's reader wrote that the editor reads; one holding more is
not read.")

(defparameter *mail-data-index-most-values* 50000
  "The most values, objects, arrays, and items in them, of the index of what
the mailbox's reader wrote of a message (MAIL-DATA-INDEX) that the editor
reads; one holding more is not read.")

(defparameter *mail-data-message-most* (* 16 1024 1024)
  "The most octets of the message in JSON the mailbox's reader writes, and
the editor reads, beside a message: what it says of itself and its
attachments, its text and headers kept apart (MAIL-DATA-WRITE). The reader
leaves out a message whose JSON would be larger, saying so when it is
opened.")

(defparameter *mail-data-brief-most* (* 64 1024)
  "The most octets of the text and headers of a message, and of those of the
messages attached to it, all together, read for a preview or for the
attachments of an earlier message of a conversation (MAIL-DATA-READ with
BRIEF); its JSON is read then when it is no larger than
*MAIL-DATA-BRIEF-JSON-MOST*.")

(defun mail-body-most (brief)
  "The most octets of a message's text read as its body: with BRIEF, for a
preview, *MAIL-DATA-BRIEF-MOST*, else *OUTLOOK-LARGEST-FILE*. Text already
decoded is cut to as many characters, which may take up to four times the
octets in memory."
  (if brief *mail-data-brief-most* *outlook-largest-file*))

(defparameter *mail-data-brief-json-most* (expt 2 20)
  "The most octets of what the mailbox's reader wrote of a message read for a
preview or for the attachments of an earlier message (MAIL-DATA-READ with
BRIEF): 1 mebibyte (MiB).")

(defparameter *mail-data-field-most* 4096
  "The most characters the mailbox's reader writes of a field of a message
meant to be one line (sender, subject, a detail, an attachment's name), and
the editor reads; longer fields are cut when written.")

(defconstant +mail-data-trailer+ 17
  "The octets at the end of what the mailbox's reader writes of a message:
16 digits saying where its index begins, and a line feed.")

(defun mail-data-path (path)
  "The file the mailbox's reader wrote beside the message at PATH (NUMBER.eml):
.NUMBER.data, in the same directory."
  (path-join (parent-path path) (format nil ".~a.data" (native-file-stem path))))

;;; Written, shut in

(defun mail-data-flag (value)
  "VALUE as JSON-WRITE writes a truth: T or :FALSE, so that NIL is not written as null."
  (if value t :false))

(defun write-mail-data (path function)
  "Write the new file PATH as the mailbox's reader writes what the editor
shows of a message: FUNCTION is called with a function that writes a piece
of it, octets, and returns where it lies, a vector of its start and its
length, and with a function that gives the octets written so far, or, given
a number it gave before, takes back what was written after it (the pieces
written since lie nowhere); what FUNCTION returns, the index, a JSON-OBJECT,
is written after the pieces, then where it begins in 16 digits and a line
feed. Refused when PATH is there already; what was written of it is deleted
when it cannot all be. Returns how many octets were written."
  (call-with-free-file
   (parent-path path) (native-file-name path)
   (lambda (fd written)
     (let ((at 0) (done nil))
       (unwind-protect
            (flet ((piece (octets)
                     (write-octets fd octets :path written)
                     (prog1 (vector at (length octets)) (incf at (length octets))))
                   (place (&optional back-to)
                     (when back-to
                       (truncate-fd fd back-to :path written)
                       (setf at back-to))
                     at))
              (unless (string= (native-file-name written) (native-file-name path))
                (error "~a is written already" (native-file-name path)))
              (let ((index (string-octets (json-write (funcall function #'piece #'place)))))
                (write-octets fd index :path written)
                (write-octets fd (string-octets (format nil "~16,'0d~%" at)) :path written)
                (setf done t)
                (+ at (length index) +mail-data-trailer+)))
         (unless done (ignore-errors (remove-file written))))))))

(defun mail-data-attachment-message (attachment)
  "The message ATTACHMENT's contents are, read as one, when its name and its
first octets say it is an Outlook item (.msg, a compound file) or a saved
mail (.eml, not binary), as OUTLOOK-MESSAGE-KIND judges a file; NIL for any
other, and for one that cannot be read."
  (let ((type (native-file-type (or (mail-attachment-name attachment) "")))
        (head (mail-attachment-head attachment +binary-sample+)))
    (handler-case
        (cond ((and (string-equal type "msg") (octets-at-p head *compound-file-signature*))
               (msg-read (mail-attachment-contents attachment)))
              ((and (string-equal type "eml") (not (binary-head-p head)))
               (eml-read (mail-attachment-contents attachment))))
      (error () nil))))

(defun mail-data-cut (text most)
  "TEXT, cut to its first MOST characters when it is longer; and true as a
second value when it was cut."
  (if (and text (> (length text) most)) (values (subseq text 0 most) t) (values text nil)))

(defun mail-with-item (mail item)
  "MAIL, read from internet mail, with what ITEM, the octets of the same
message as an Outlook item, says of itself (MSG-MAIL's details: its kind,
flags, when it was made and changed, its entry identifier) added to its
details where MAIL lacks them; and the contents of its attachments taken
from the item's, as they are, where the two have as many attachments alike
in name and size, so that none is decoded from its part of the mail. MAIL as
it is when the item cannot be read."
  (let ((read (handler-case (msg-read item) (error () nil))))
    (when read
      (let ((had (make-hash-table :test 'equal)))
        (loop for (label) in (mail-details mail) do (setf (gethash label had) t))
        (loop for (label . text) in (mail-details read)
              unless (gethash label had) do (setf (gethash label had) t) (mail-detail mail label text)))
      (let ((ours (mail-attachments mail)) (theirs (mail-attachments read)))
        (when (and (= (length ours) (length theirs))
                   (every (lambda (our their)
                            (or (null (mail-attachment-part our))
                                (let ((octets (mail-attachment-octets their)))
                                  (and octets (equal (mail-attachment-name our) (mail-attachment-name their))
                                       (= (length octets) (mime-part-content-size (mail-attachment-part our)))))))
                          ours theirs))
          (loop for our in ours for their in theirs
                when (mail-attachment-part our)
                  do (setf (mail-attachment-octets our) (mail-attachment-octets their))))))
    mail))

(defun mail-data-write (mail piece &optional (depth 0))
  "Write MAIL, a message DEPTH deep read by the mailbox's reader, as the
editor reads it back (MAIL-FROM-DATA): returns what is written of it as JSON
\(JSON-OBJECT), its HTML and the contents of each attachment written as
pieces by PIECE (WRITE-MAIL-DATA). An attachment that is a message, or whose
contents are an Outlook item or a saved mail (MAIL-DATA-ATTACHMENT-MESSAGE),
is written as a message the same way while it is no deeper than
*OUTLOOK-NESTING-LIMIT*; one deeper is said to be. Its text and its internet
headers are each cut to an eighth of *OUTLOOK-LARGEST-FILE* characters,
saying so, and written as pieces too, so that the JSON is small; each field
meant to be one line is cut to *MAIL-DATA-FIELD-MOST* characters. The
contents of each attachment are let go once written."
  (let ((most (floor *outlook-largest-file* 8)) (notes (mail-notes mail)))
    (multiple-value-bind (body cut) (mail-data-cut (mail-body mail) most)
      (when cut (setf notes (append notes (list (format nil "Its text is cut to its first ~:d characters" most)))))
      (multiple-value-bind (headers cut) (mail-data-cut (mail-headers mail) most)
        (when cut
          (setf notes (append notes (list (format nil "Its internet headers are cut to their first ~:d characters"
                                                  most)))))
        (let ((html (and (mail-html mail) (ignore-errors (funcall (mail-html mail))))))
          (flet ((field (text) (values (mail-data-cut text *mail-data-field-most*))))
            (json-object "from" (field (mail-from mail)) "to" (field (mail-to mail)) "cc" (field (mail-cc mail))
                         "bcc" (field (mail-bcc mail)) "subject" (field (mail-subject mail))
                         "sent" (mail-sent mail) "received" (mail-received mail)
                         "date-text" (field (mail-date-text mail)) "message-id" (field (mail-message-id mail))
                         "details" (map 'vector (lambda (detail) (vector (field (car detail)) (field (cdr detail))))
                                        (mail-details mail))
                         "body" (and body (funcall piece (string-octets body)))
                         "body-kind" (and (mail-body-kind mail) (string-downcase (mail-body-kind mail)))
                         "html" (and html (funcall piece (string-octets html)))
                         "headers" (and headers (funcall piece (string-octets headers)))
                         "notes" (map 'vector #'field notes)
                         "attachments" (map 'vector (lambda (attachment) (mail-data-attachment attachment piece depth))
                                            (mail-attachments mail)))))))))

(defun mail-data-attachment (attachment piece depth)
  "Write ATTACHMENT of a message DEPTH deep as MAIL-DATA-WRITE does: its
contents as a piece, by PIECE, and a message it is as one; returns what is
written of it as JSON."
  (let* ((contents (and (mail-attachment-has-contents-p attachment)
                        (handler-case (mail-attachment-contents attachment) (error () nil))))
         (message (or (mail-attachment-message attachment)
                      (and contents (< depth *outlook-nesting-limit*) (mail-data-attachment-message attachment)))))
    (when (and message (>= depth *outlook-nesting-limit*))
      (setf message nil
            (mail-attachment-why attachment) "a message nested too deep to read (*outlook-nesting-limit*)"))
    (setf (mail-attachment-message attachment) message)
    (multiple-value-bind (words disagrees) (mail-attachment-words attachment)
      (prog1 (json-object "name" (values (mail-data-cut (mail-attachment-name attachment) *mail-data-field-most*))
                          "mime" (values (mail-data-cut (mail-attachment-mime attachment) *mail-data-field-most*))
                          "hidden" (mail-data-flag (mail-attachment-hidden attachment))
                          "content-id" (values (mail-data-cut (mail-attachment-content-id attachment)
                                                                      *mail-data-field-most*))
                          "why" (values (mail-data-cut (mail-attachment-why attachment) *mail-data-field-most*))
                          "contents" (and contents (funcall piece contents))
                          "words" (values (mail-data-cut words *mail-data-field-most*))
                          "disagrees" (mail-data-flag disagrees)
                          "message" (and message (mail-data-write message piece (1+ depth))))
        (setf (mail-attachment-octets attachment) nil)))))

;;; Read, in the editor

(defun mail-data-refuse (why)
  "Refuse what the mailbox's reader wrote of a message, WHY saying how it is
not as the reader writes it."
  (error "What was written of the message when its mailbox was read is not as its reader writes it: ~a" why))

(defun mail-data-field (data key kind)
  "The value of KEY in DATA, an object read from JSON, of KIND: :TEXT a
string, :LINE a string of no more than *MAIL-DATA-FIELD-MOST* characters
made one line (ONE-LINE), :INTEGER an integer, :TIME a universal time from
1900 to the end of 9999, :FLAG true or false (T or NIL), :LIST an array (a
vector), :OBJECT an object; NIL when it is null or missing. Refused
\(MAIL-DATA-REFUSE) when it is anything else."
  (let ((value (gethash key data)))
    (if (or (null value) (eq value :null))
        nil
        (ecase kind
          (:text (if (stringp value) value (mail-data-refuse (format nil "~a is not text" key))))
          (:line (if (and (stringp value) (<= (length value) *mail-data-field-most*))
                     (one-line value)
                     (mail-data-refuse (format nil "~a is not a line of text" key))))
          (:time (if (mail-time-p value)
                     value
                     (mail-data-refuse (format nil "~a is not a time" key))))
          (:integer (if (integerp value) value (mail-data-refuse (format nil "~a is not a number" key))))
          (:flag (case value ((t) t) (:false nil) (t (mail-data-refuse (format nil "~a is not true or false" key)))))
          (:list (if (and (vectorp value) (not (stringp value))) value
                     (mail-data-refuse (format nil "~a is not a list" key))))
          (:object (if (hash-table-p value) value (mail-data-refuse (format nil "~a is not an object" key))))))))

(defun mail-data-json-deepest ()
  "The deepest objects and arrays within each other in what the mailbox's
reader writes of a message, with messages attached as deep as
*OUTLOOK-NESTING-LIMIT*: three for each message attached, and a few more."
  (+ 6 (* 3 (1+ *outlook-nesting-limit*))))

(defun mail-data-json-check (octets what most)
  "Refuse (MAIL-DATA-REFUSE) OCTETS, JSON written by the mailbox's reader,
before they are read, when they hold more than MOST values or objects and
arrays deeper than MAIL-DATA-JSON-DEEPEST, WHAT saying what they are: one
pass over them, strings passed over, nothing made. O(n)."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((values 0) (depth 0) (deepest (mail-data-json-deepest)) (in-string nil) (escaped nil))
    (declare (type fixnum values depth deepest))
    (loop for octet across octets
          do (cond (escaped (setf escaped nil))
                   (in-string (case octet (92 (setf escaped t)) (34 (setf in-string nil))))
                   (t (case octet
                        (34 (setf in-string t))
                        ((91 123) (incf values)
                         (when (> (incf depth) deepest)
                           (mail-data-refuse (format nil "~a is nested deeper than ~:d" what deepest))))
                        ((93 125) (decf depth))
                        (44 (incf values))))))
    (when (> values most)
      (mail-data-refuse (format nil "~a holds more than ~:d values" what most)))))

(defun mail-data-json-read (octets what &optional (most *mail-data-most-values*))
  "The object in JSON OCTETS, UTF-8, hold, read by Tuatara's JSON reader
once they are found within bounds, MOST values at most (MAIL-DATA-JSON-CHECK);
refused (MAIL-DATA-REFUSE) when they are not, hold no JSON or no object,
WHAT saying what they are."
  (mail-data-json-check octets what most)
  (let ((value (handler-case (json-read (octets-string octets))
                 (error (condition) (mail-data-refuse (format nil "~a: ~a" what condition))))))
    (if (hash-table-p value) value (mail-data-refuse (format nil "~a is no object" what)))))

(defun mail-data-at (fd file start count)
  "COUNT octets of the file FILE open as the file descriptor (FD), from
START; refused (MAIL-DATA-REFUSE) when the file holds fewer."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (unless (= count (read-fd-at fd octets start :path file))
      (mail-data-refuse (format nil "~a ends before what it says it holds" (native-file-name file))))
    octets))

(defun mail-data-index (path)
  "What the mailbox's reader wrote of the message at PATH for the editor
\(WRITE-MAIL-DATA), its index read by Tuatara's JSON reader, no more than
*MAIL-DATA-INDEX-MOST* octets of it: two values, the index, an object, and
where it begins, below which each piece lies. Refused (MAIL-DATA-REFUSE)
when nothing was written of it, or not as the reader writes it."
  (handler-case
      (call-with-file (mail-data-path path)
                      (lambda (fd file size)
                        (when (< size +mail-data-trailer+) (mail-data-refuse "it is too short"))
                        (let* ((trailer (octets-string (mail-data-at fd file (- size +mail-data-trailer+)
                                                                     +mail-data-trailer+)))
                               (start (and (= (length trailer) +mail-data-trailer+)
                                           (every (lambda (c) (char<= #\0 c #\9)) (subseq trailer 0 16))
                                           (char= #\Newline (char trailer 16))
                                           (parse-integer trailer :end 16)))
                               (end (- size +mail-data-trailer+)))
                          (unless (and start (<= start end)) (mail-data-refuse "its index is not where it says"))
                          (when (> (- end start) *mail-data-index-most*)
                            (mail-data-refuse (format nil "its index holds more than ~a"
                                                      (octets-words *mail-data-index-most*))))
                          (values (mail-data-json-read (mail-data-at fd file start (- end start)) "its index"
                                                       *mail-data-index-most-values*)
                                  start)))
                      :follow nil)
    (file-system-error (condition) (mail-data-refuse (princ-to-string condition)))))

(defun mail-data-place (path data key end)
  "Where the piece KEY of DATA, an object read from what the mailbox's reader
wrote beside the message at PATH, lies, as MAIL-DATA-PIECE reads it: (FILE
START LENGTH); NIL when it has none. Refused (MAIL-DATA-REFUSE) when it is
not a start and a length, or lies past END, where the index begins."
  (let ((place (mail-data-field data key :list)))
    (and place
         (if (and (= 2 (length place)) (every (lambda (n) (and (integerp n) (<= 0 n))) place)
                  (<= (+ (aref place 0) (aref place 1)) end))
             (list (mail-data-path path) (aref place 0) (aref place 1))
             (mail-data-refuse (format nil "~a is not where a piece may lie" key))))))

(defun mail-data-piece (place &key limit most)
  "The octets of the piece at PLACE (MAIL-DATA-PLACE): refused
\(MAIL-DATA-REFUSE) when it is longer than LIMIT, when given; with MOST,
its first MOST octets alone when it is longer."
  (destructuring-bind (file start length) place
    (when (and limit (> length limit))
      (mail-data-refuse (format nil "a piece of it holds more than ~a" (octets-words limit))))
    (handler-case
        (call-with-file file (lambda (fd file size)
                               (declare (ignore size))
                               (mail-data-at fd file start (if most (min most length) length)))
                        :follow nil)
      (file-system-error (condition) (mail-data-refuse (princ-to-string condition))))))

(defun mail-data-text (place budget)
  "The text at PLACE (MAIL-DATA-PLACE), a message's text or headers, no more
of it than BUDGET, a list holding how many octets more may be read, allows,
counted down: two values, the text and true when it was cut. NIL for no
PLACE."
  (when place
    (let* ((length (third place))
           (taken (min length (max 0 (car budget)))))
      (decf (car budget) taken)
      (values (octets-string (mail-data-piece place :most taken)) (< taken length)))))

(defun mail-data-read (path &key brief)
  "The MAIL the mailbox's reader wrote beside the message at PATH
\(MAIL-DATA-WRITE), read by Tuatara's JSON reader: its JSON no larger than
*MAIL-DATA-MESSAGE-MOST* octets, no message nested deeper than
*OUTLOOK-NESTING-LIMIT*, no more than *MAIL-DATA-MOST-ENTRIES* attachments,
details and notes, and no more octets of its text and headers and those of
the messages attached to it, all together, than an eighth of
*OUTLOOK-LARGEST-FILE*, the rest left out and said to be. With BRIEF, for a
preview or the attachments of an earlier message, its JSON no larger than
*MAIL-DATA-BRIEF-JSON-MOST* and only *MAIL-DATA-BRIEF-MOST* octets of text. Each
attachment's contents are left where they were written, read when asked
\(MAIL-ATTACHMENT-CONTENTS). An error saying why when it was not written as a
message, or what was written is not as the reader writes it."
  (multiple-value-bind (index end) (mail-data-index path)
    (let ((place (mail-data-place path index "mail" end)))
      (unless place
        (error "The message was not written to be read here when its mailbox was read: it holds more than ~a, ~
                or what it says of itself and its attachments takes more than ~a"
               (octets-words *outlook-largest-file*) (octets-words *mail-data-message-most*)))
      (mail-from-data (mail-data-json-read (mail-data-piece place :limit (if brief *mail-data-brief-json-most*
                                                                               *mail-data-message-most*))
                                           "the message")
                      path end 0 (list *mail-data-most-entries*)
                      (list (if brief *mail-data-brief-most* (floor *outlook-largest-file* 8)))))))

(defun mail-from-data (data path end depth left budget)
  "The MAIL DATA, an object MAIL-DATA-WRITE wrote of a message DEPTH deep
beside the message at PATH, is, its pieces lying below END; LEFT a list
holding how many more attachments, details and notes may be read, BUDGET one
holding how many more octets of text and headers, each counted down. Each
field meant to be one line is made one (ONE-LINE). Refused
\(MAIL-DATA-REFUSE) when it is deeper than *OUTLOOK-NESTING-LIMIT*, holds
more than LEFT allows, or any field is not as written."
  (when (> depth *outlook-nesting-limit*)
    (mail-data-refuse "a message is nested deeper than *outlook-nesting-limit*"))
  (flet ((field (key kind) (mail-data-field data key kind))
         (take (items)
           (when (minusp (decf (car left) (length items)))
             (mail-data-refuse (format nil "more than ~:d attachments, details and notes" *mail-data-most-entries*)))
           items))
    (let* ((html (mail-data-place path data "html" end))
           (mail (make-mail :from (field "from" :line) :to (field "to" :line) :cc (field "cc" :line)
                            :bcc (field "bcc" :line) :subject (field "subject" :line) :sent (field "sent" :time)
                            :received (field "received" :time) :date-text (field "date-text" :line)
                            :message-id (field "message-id" :line)
                            :body-kind (let ((kind (field "body-kind" :text)))
                                         (cond ((null kind) nil)
                                               ((find kind '("plain" "html" "rtf") :test #'string=)
                                                (intern (string-upcase kind) :keyword))
                                               (t (mail-data-refuse "body-kind is none of those written"))))
                            :html (and html
                                       (lambda ()
                                         (octets-string (mail-data-piece html :limit *outlook-largest-file*)))))))
      (setf (mail-details-noted mail)
            (map 'list (lambda (detail)
                         (unless (and (vectorp detail) (= 2 (length detail))
                                      (every (lambda (text)
                                               (and (stringp text) (<= (length text) *mail-data-field-most*)))
                                             detail))
                           (mail-data-refuse "a detail is not a label and its text"))
                         (cons (one-line (aref detail 0)) (aref detail 1)))
                 (reverse (take (or (field "details" :list) #()))))
            (mail-notes-noted mail)
            (map 'list (lambda (note)
                         (if (and (stringp note) (<= (length note) *mail-data-field-most*))
                             (one-line note)
                             (mail-data-refuse "a note is not a line of text")))
                 (reverse (take (or (field "notes" :list) #())))))
      (dolist (key '("body" "headers"))
        (multiple-value-bind (text cut) (mail-data-text (mail-data-place path data key end) budget)
          (if (string= key "body") (setf (mail-body mail) text) (setf (mail-headers mail) text))
          (when cut
            (mail-note mail "Its ~:[internet headers are~;text is~] shown cut short here, as much read as a ~
                             message's text may take" (string= key "body")))))
      (setf (mail-attachments mail)
            (map 'list (lambda (attachment)
                         (if (hash-table-p attachment)
                             (attachment-from-data attachment path end depth left budget)
                             (mail-data-refuse "an attachment is not an object")))
                 (take (or (field "attachments" :list) #()))))
      mail)))

(defun attachment-from-data (data path end depth left budget)
  "The MAIL-ATTACHMENT DATA, an object MAIL-DATA-ATTACHMENT wrote of an
attachment of a message DEPTH deep beside the message at PATH, is: its
contents left where they lie, below END; a message it is read from DATA too
\(MAIL-FROM-DATA, LEFT and BUDGET counted down)."
  (flet ((field (key kind) (mail-data-field data key kind)))
    (let ((message (field "message" :object)))
      (make-mail-attachment :name (field "name" :line) :mime (field "mime" :line) :hidden (field "hidden" :flag)
                            :content-id (field "content-id" :line) :why (field "why" :line)
                            :place (mail-data-place path data "contents" end)
                            :message (and message (mail-from-data message path end (1+ depth) left budget))
                            :description (cons (or (field "words" :line) "nothing read") (field "disagrees" :flag))))))
