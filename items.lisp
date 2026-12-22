;;;; items.lisp --- The items of a mailbox read written as files: mail (.eml), contacts (.vcf), appointments (.ics).
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each item read from a mailbox (pst-read.lisp), a PST-MESSAGE, is written
;;;; as the files the list of the mailbox shows and opens (mailbox.lisp). A
;;;; message, and any item but a contact, an appointment, a task or a journal
;;;; entry, is written as internet mail: its internet headers as it came when
;;;; it holds them, else headers made of its properties; its plain text and
;;;; its HTML (or the HTML or text its compressed RTF keeps); and its
;;;; attachments, a message attached written as mail within it. Beside it the
;;;; same item as an Outlook item (.msg), every property kept. A contact is
;;;; written as a vCard, an appointment, a task or a journal entry as
;;;; iCalendar, each with its Outlook item beside it too. What was noted as it was read (a check that did not match, a
;;;; part that could not be read) is written into its mail as headers of
;;;; their own, X-Tuatara-Reading-Note, and into a vCard or an iCalendar
;;;; component as X-TUATARA-READING-NOTE properties, so that it shows where
;;;; the item is read.

(in-package #:outlook)

;;; Properties as values

(defvar *item-earlier-quoting* nil
  "True while a message's headers are made as the mailbox's reader made them up
to its version 3 (*MAILBOX-WRITTEN-VERSION*), for ITEM-EARLIER-EML. Then a name
was quoted with its double quotes taken out (ITEM-ADDRESS), and a date could be
of any year (ITEM-TIME).")

(defun item-charset (properties)
  "The charset the eight-bit strings among PROPERTIES are in: that of the
item's code page, else of its internet code page, else windows-1252."
  (or (some (lambda (tag) (let ((value (pst-value properties tag)))
                            (and value (mail-codepage-charset (octets-integer value 0 4)))))
            '(#x3FFD0003 #x3FDE0003))
      "windows-1252"))

(defun item-text (properties id &optional (charset (item-charset properties)))
  "The string property numbered ID among PROPERTIES as text (PST-STRING-TEXT),
of Unicode or of eight-bit characters in CHARSET; NIL for none or an empty
one."
  (let* ((tag (find-if (lambda (tag) (assoc tag properties))
                       (list (logior (ash id 16) #x001F) (logior (ash id 16) #x001E))))
         (text (and tag (pst-string-text tag (pst-value properties tag) charset))))
    (and text (plusp (length text)) text)))

(defun item-integer (properties tag)
  "The whole number the property TAG among PROPERTIES holds, or NIL."
  (let ((value (pst-value properties tag)))
    (and value (octets-integer value 0 (length value)))))

(defun item-time (properties tag)
  "The universal time the time property TAG among PROPERTIES holds, or NIL.
While headers are made as they were up to version 3 of the mailbox's reader
\(*ITEM-EARLIER-QUOTING*), a time of any year after 1601."
  (filetime-universal-time (item-integer properties tag) :any-year *item-earlier-quoting*))

(defun item-named (message guid name)
  "The value of MESSAGE's named property NAME (a number or a string) of the
property set GUID (PST-GUID), (TAG . VALUE), or NIL."
  (let ((guid (pst-guid guid)))
    (loop for (id set . own) in (pst-message-names message)
          when (and (equalp set guid) (equal own name))
            return (find id (pst-message-properties message)
                         :key (lambda (property) (ldb (byte 16 16) (car property)))))))

(defun item-named-text (message guid name)
  "The text of MESSAGE's named string property NAME of the set GUID, or NIL."
  (let ((property (item-named message guid name)))
    (and property (member (pst-property-type (car property)) '(#x001F #x001E))
         (let ((text (pst-string-text (car property) (cdr property) (item-charset (pst-message-properties message)))))
           (and (plusp (length text)) text)))))

(defun item-named-time (message guid name)
  "The universal time MESSAGE's named time property NAME of the set GUID
holds, or NIL."
  (let ((property (item-named message guid name)))
    (and property (= #x0040 (pst-property-type (car property)))
         (filetime-universal-time (octets-integer (cdr property) 0 8)))))

(defun item-class (properties)
  "The message class of an item's PROPERTIES (IPM.Note, IPM.Contact), or
IPM.Note when it gives none."
  (or (item-text properties #x001A) "IPM.Note"))

(defun item-kind (message)
  "How MESSAGE is written: :contact as a vCard, :event, :task or :journal as
iCalendar, else :mail."
  (let ((class (string-downcase (item-class (pst-message-properties message)))))
    (flet ((is (prefix) (or (string= class prefix) (uiop:string-prefix-p (concatenate 'string prefix ".") class))))
      (cond ((is "ipm.contact") :contact)
            ((is "ipm.appointment") :event)
            ((is "ipm.task") :task)
            ((is "ipm.activity") :journal)
            (t :mail)))))

;;; Internet mail

(defun item-date-words (time)
  "The universal time TIME as mail writes a date (RFC 5322), in universal
time: Tue, 06 Oct 2026 09:00:00 +0000."
  (format-time "%a, %d %b %Y %T +0000" time :utc t))

(defun item-address (name address)
  "A person as a header names them: NAME in encoded words when it is not
ASCII, else as a quoted string (MIME-QUOTED-STRING), then ADDRESS in angle
brackets; either alone when the other is missing or the same; NIL for
neither."
  (multiple-value-bind (name address) (mail-person-parts name address #'one-line)
    (cond ((and name address)
           (format nil "~a <~a>" (cond ((not (mime-ascii-p name)) (mime-encode-words name))
                                       (*item-earlier-quoting* (format nil "\"~a\"" (remove #\" name)))
                                       (t (mime-quoted-string name)))
                   address))
          (address (format nil "<~a>" address))
          (name (mime-encode-words name)))))

(defun item-sender (properties)
  "Who sent the item of PROPERTIES, as a header names them: whom it was sent
for, else who sent it, by their SMTP addresses where it holds them."
  (or (item-address (item-text properties #x0042) (or (item-text properties #x5D02) (item-text properties #x0065)))
      (item-address (item-text properties #x0C1A) (or (item-text properties #x5D01) (item-text properties #x0C1F)))))

(defun item-recipient-lines (message)
  "The headers To, Cc and Bcc of MESSAGE, each (NAME . VALUE), made of its
recipients of each kind, else of the item's own lists of names."
  (let ((properties (pst-message-properties message)))
    (loop for (kind header own) in '((1 "To" #x0E04) (2 "Cc" #x0E03) (3 "Bcc" #x0E02))
          for people = (loop for recipient in (pst-message-recipients message)
                             when (eql kind (or (item-integer recipient #x0C150003) 1))
                               collect (item-address (item-text recipient #x3001 (item-charset properties))
                                                     (or (item-text recipient #x39FE) (item-text recipient #x3003))))
          for value = (if (remove nil people)
                          (format nil "~{~a~^, ~}" (remove nil people))
                          (let ((names (item-text properties own))) (and names (mime-encode-words names))))
          when value collect (cons header value))))

(defun item-transport-lines (text)
  "The internet headers TEXT, as an item keeps them, as lines of mail: lines
ended by line feeds, the empty ones and those neither a header nor its
continuation left out, as are the headers of its MIME structure (MIME-Version
and every Content- header), which speak of a part the mail written makes of
its own; an X-Tuatara-Reading-Note of its own is written as
X-Original-Tuatara-Reading-Note, as only the reader writes the first."
  (let ((keep t))
    (with-output-to-string (out)
      (dolist (line (uiop:split-string (remove #\Return text) :separator '(#\Newline)))
        (cond ((zerop (length line)))
              ((member (char line 0) '(#\Space #\Tab))
               (when keep (write-line line out)))
              ((let ((colon (position #\: line)))
                 (and colon (plusp colon) (mailbox-header-name-p (subseq line 0 colon))))
               (let ((name (string-downcase (subseq line 0 (position #\: line)))))
                 (setf keep (not (or (uiop:string-prefix-p "content-" name) (string= name "mime-version"))))
                 (when keep
                   (write-line (if (string= name "x-tuatara-reading-note")
                                   (concatenate 'string "X-Original-" (subseq line (length "X-")))
                                   line)
                               out))))
              (t (setf keep nil)))))))

(defun item-own-transport-lines (properties)
  "The internet headers PROPERTIES hold (ITEM-TRANSPORT-LINES), or NIL when
they hold none."
  (let* ((transport (item-text properties #x007D))
         (lines (and transport (item-transport-lines transport))))
    (and lines (plusp (length lines)) lines)))

(defun item-sent-time (properties)
  "The universal time a message of PROPERTIES was sent, else submitted or
created, or NIL."
  (or (item-time properties #x00390040) (item-time properties #x0E060040) (item-time properties #x30070040)))

(defun item-header-text (message notes)
  "The headers of MESSAGE as mail, but those of its MIME structure: its
internet headers when it holds them (ITEM-TRANSPORT-LINES), else headers
made of its properties (date, sender, recipients, subject, Message-ID and
those it replies to); then NOTES, each an X-Tuatara-Reading-Note."
  (let* ((properties (pst-message-properties message))
         (lines (item-own-transport-lines properties)))
    (with-output-to-string (out)
      (if lines
          (write-string lines out)
          (let ((time (item-sent-time properties)))
            (flet ((put (name value) (when value (write-string (mime-header-line name value) out))))
              (put "Date" (and time (item-date-words time)))
              (put "From" (item-sender properties))
              (loop for (name . value) in (item-recipient-lines message) do (put name value))
              (put "Subject" (let ((subject (item-text properties #x0037))) (and subject (mime-encode-words subject))))
              (put "Message-ID" (item-text properties #x1035))
              (put "In-Reply-To" (item-text properties #x1042))
              (put "References" (item-text properties #x1039)))))
      (dolist (note notes)
        (write-string (mime-header-line "X-Tuatara-Reading-Note" (mime-encode-words note)) out)))))

(defun item-mail-part (headers body)
  "A part of mail as pieces, a list of octet vectors that are its octets one
after another (PST-JOIN), so that a large body is never copied to make it:
first HEADERS, a list of header lines (MIME-HEADER-LINE), and the empty line
after them, then BODY, a string (written in UTF-8), octets, or pieces."
  (cons (string-octets (format nil "~{~a~}~%" headers))
        (cond ((stringp body) (list (string-octets body)))
              ((listp body) body)
              (t (list body)))))

(defun item-free-boundary (parts)
  "A boundary that none of PARTS, each the pieces of a part of mail made here
\(ITEM-MAIL-PART), holds: =_tuatara_ and the smallest number free. Each part's
headers are looked through, where a part of parts names its own boundary, and
the whole of it when it is a message; the base64 and quoted-printable of any
other cannot hold = followed by _. Each piece made here ends in a line feed or
is followed by one, so no boundary is split between two. Time in proportion to
the octets looked through, whatever boundaries they hold."
  (let ((marker (load-time-value (string-octets "=_tuatara_")))
        (message (load-time-value (string-octets "message/rfc822")))
        (taken (make-hash-table)))
    (flet ((look-through (piece)
             ;; each number found takes those it begins with too: =_tuatara_12 holds =_tuatara_1
             (loop for at = (octets-search marker piece) then (octets-search marker piece :start from)
                   while at
                   for from = (+ at (length marker))
                   do (loop for i from from below (min (length piece) (+ from 9))
                            for digit = (- (aref piece i) 48)
                            for number = digit then (+ (* 10 number) digit)
                            while (<= 0 digit 9)
                            do (setf (gethash number taken) t)
                            until (zerop number)))))
      (dolist (part parts)
        (look-through (first part))
        (when (octets-search message (first part)) (mapc #'look-through (rest part))))
      (format nil "=_tuatara_~d" (loop for n from 0 unless (gethash n taken) return n)))))

(defun item-multipart (subtype parts)
  "PARTS, each the pieces of a part of mail (ITEM-MAIL-PART), as one
multipart part of SUBTYPE (mixed, alternative), its pieces (ITEM-MAIL-PART),
none of PARTS copied, its boundary one that none of them holds
\(ITEM-FREE-BOUNDARY)."
  (let ((boundary (item-free-boundary parts)))
    (item-mail-part (list (mime-header-line "Content-Type"
                                            (format nil "multipart/~a; boundary=\"~a\"" subtype boundary)))
                    (append (loop for part in parts
                                  collect (string-octets (format nil "--~a~%" boundary))
                                  append part
                                  collect (string-octets (string #\Newline)))
                            (list (string-octets (format nil "--~a--~%" boundary)))))))

(defun item-text-part (text &rest headers)
  "TEXT as a part of plain text in UTF-8, quoted-printable, HEADERS, lines of
mail (MIME-HEADER-LINE), among its headers."
  (item-mail-part (append (list (mime-header-line "Content-Type" "text/plain; charset=\"utf-8\""))
                          headers
                          (list (mime-header-line "Content-Transfer-Encoding" "quoted-printable")))
                  (mime-quoted-printable text)))

(defun item-html-part (html charset)
  "HTML, a string or octets in CHARSET (NIL when they name their own), as a
part of HTML, quoted-printable."
  (item-mail-part (list (mime-header-line "Content-Type"
                                          (format nil "text/html~@[; charset=\"~a\"~]"
                                                  (if (stringp html) "utf-8" charset)))
                        (mime-header-line "Content-Transfer-Encoding" "quoted-printable"))
                  (mime-quoted-printable html)))

(defun item-body-sources (properties notes)
  "The text of the item of PROPERTIES as it holds it, three values: its plain
text and its HTML, a string or octets, NIL for either it lacks, and the charset
of octets, when the item names one. When it holds no HTML, what its compressed
RTF keeps is taken. What cannot be read is pushed on the car of NOTES."
  (let* ((charset (item-charset properties))
         (plain (item-text properties #x1000 charset))
         (html (let ((binary (pst-value properties #x10130102)))
                 (or (and binary (plusp (length binary)) binary) (item-text properties #x1013 charset))))
         (rtf (pst-value properties #x10090102)))
    (when (and rtf (not html))
      (handler-case (multiple-value-bind (text kept) (rtf-text (lzfu-decompress rtf))
                      (setf html kept)
                      (unless plain (setf plain text)))
        (error (condition) (push (format nil "its compressed RTF could not be read: ~a" condition) (car notes)))))
    (values plain html (and html (not (stringp html))
                            (mail-codepage-charset (item-integer properties #x3FDE0003))))))

(defun item-bodies (properties notes)
  "The parts of mail of the text of the item of PROPERTIES (ITEM-BODY-SOURCES,
NOTES as it takes them), its plain text first; NIL for an item without text."
  (multiple-value-bind (plain html charset) (item-body-sources properties notes)
    (remove nil (list (and plain (item-text-part plain)) (and html (item-html-part html charset))))))

(defun item-description (properties notes)
  "The text of the item of PROPERTIES as plain text: the text it holds, else its
HTML read as text (HTML-TEXT), said so on the car of NOTES with what cannot be
read (ITEM-BODY-SOURCES); NIL for none."
  (multiple-value-bind (plain html charset) (item-body-sources properties notes)
    (cond ((and plain (plusp (length plain))) plain)
          (html (push "its text is in HTML, read here as text" (car notes))
                (html-text (if (stringp html) html (html-octets-text html charset)))))))

(defun item-attachment-name (attachment index charset)
  "The name of ATTACHMENT, the INDEXth (from 1) of its message: its long
file name, else its file name, else its display name, else attachment and
its number."
  (or (item-text attachment #x3707 charset) (item-text attachment #x3704 charset)
      (item-text attachment #x3001 charset) (mail-unnamed-attachment index)))

(defun item-attachment-part (attachment index charset depth)
  "ATTACHMENT, the properties of the INDEXth attachment of a message DEPTH
deep, as the pieces of a part of mail (ITEM-MAIL-PART): a message attached
as mail within (ITEM-EML-PIECES); a file in base64 with its name, its type
and the identifier its message's HTML shows it by; one whose contents the
mailbox does not hold as a short text saying so, named for it."
  (let* ((name (item-attachment-name attachment index charset))
         (inner (pst-value attachment #x3701000D))
         (data (pst-value attachment #x37010102))
         (type (let ((type (item-text attachment #x370E charset)))
                 (if (and type (cl-ppcre:scan "^[A-Za-z0-9!#$&^_.+-]+/[A-Za-z0-9!#$&^_.+-]+\\z" type))
                     (string-downcase type)
                     "application/octet-stream")))
         (content-id (item-text attachment #x3712 charset)))
    (cond ((pst-message-p inner)
           (item-mail-part (list (mime-header-line "Content-Type" "message/rfc822")
                                 (mime-header-line "Content-Disposition"
                                                   (format nil "attachment; ~a" (mime-parameter "filename" name))))
                           (item-eml-pieces inner (1+ depth) '())))
          (data
           (item-mail-part (remove nil (list (mime-header-line "Content-Type"
                                                               (format nil "~a; ~a" type (mime-parameter "name" name)))
                                             (mime-header-line "Content-Disposition"
                                                               (format nil "~:[attachment~;inline~]; ~a"
                                                                       content-id (mime-parameter "filename" name)))
                                             (and content-id
                                                  (mime-header-line "Content-ID"
                                                                    (format nil "<~a>" (string-trim "<> " content-id))))
                                             (mime-header-line "Content-Transfer-Encoding" "base64")))
                           (mime-base64 data)))
          (t (item-text-part (format nil "The mailbox does not hold the contents of the attachment ~a~a.~%"
                                     name (case (item-integer attachment #x37050003)
                                            ((2 3 4) ", which is a link to a file kept elsewhere")
                                            (t ", or they could not be read")))
                             (mime-header-line "Content-Disposition"
                                               (format nil "attachment; ~a"
                                                       (mime-parameter "filename"
                                                                       (format nil "~a (not in the mailbox).txt"
                                                                               name)))))))))

(defun item-eml-pieces (message depth notes)
  "MESSAGE, a PST-MESSAGE DEPTH deep, as internet mail in pieces, a list of
octet vectors that are its octets one after another (ITEM-EML)."
  (let* ((properties (pst-message-properties message))
         (charset (item-charset properties))
         (said (list '()))
         (bodies (item-bodies properties said))
         (attachments (loop for attachment in (pst-message-attachments message) for index from 1
                            collect (item-attachment-part attachment index charset depth)))
         (headers (item-header-text message (append notes (reverse (car said)))))
         (text (if (rest bodies) (item-multipart "alternative" bodies) (first bodies))))
    (list* (string-octets headers)
           (string-octets (mime-header-line "MIME-Version" "1.0"))
           (cond (attachments (item-multipart "mixed" (if text (cons text attachments) attachments)))
                 (text)
                 (t (item-text-part ""))))))

(defun item-eml (message &key (depth 0) notes)
  "MESSAGE, a PST-MESSAGE DEPTH deep, as internet mail, octets: its headers
\(ITEM-HEADER-TEXT, NOTES among them), then its text and its attachments, as
one part when it has but one, else in parts (multipart/mixed, the plain
text and HTML of its text as multipart/alternative). Each attachment is put
in base64 once and copied once, into the octets returned: at most the
message, its attachments in base64 and the octets returned are held at
once. Time and memory in proportion to the octets returned."
  (pst-join (item-eml-pieces message depth notes)))

(defun item-earlier-eml (message eml notes)
  "MESSAGE written as mail as the mailbox's reader wrote it up to its version
3, enough of it to tell it by (MAILBOX-HEADER-IDENTITY). That is EML, the
message written as mail now with NOTES among its headers (ITEM-EML), unless
its headers were made otherwise then (*ITEM-EARLIER-QUOTING*). Then it is the
headers as they were and what follows them in EML to the empty line ending
them. Time grows with the message's text, not with its attachments."
  (let ((properties (pst-message-properties message)))
    (flet ((made () (list (item-sender properties) (item-recipient-lines message) (item-sent-time properties))))
      (if (or (item-own-transport-lines properties) (equal (made) (let ((*item-earlier-quoting* t)) (made))))
          eml
          (let* ((said (list '()))
                 (all (progn (item-bodies properties said) (append notes (reverse (car said)))))
                 (now (string-octets (item-header-text message all)))
                 (then (string-octets (let ((*item-earlier-quoting* t)) (item-header-text message all))))
                 (stop (and (<= (length now) (length eml)) (not (mismatch now eml :end2 (length now)))
                            (octets-search (load-time-value (string-octets (format nil "~%~%"))) eml
                                           :start (length now)))))
            (if stop
                (pst-join (list then (subseq eml (length now) (+ stop 2))))
                eml))))))

;;; Contacts and appointments

(defun item-folded (lines)
  "LINES, each a content line of a vCard or of iCalendar, folded as RFC 5545
says (FOLD-CONTENT-LINE) and joined."
  (with-output-to-string (out)
    (dolist (line lines) (fold-content-line line out))))

(defun item-reading-note-lines (notes)
  "NOTES, what was noted as an item was read, as lines of a vCard or an
iCalendar component, each an X-TUATARA-READING-NOTE property."
  (mapcar (lambda (note) (format nil "X-TUATARA-READING-NOTE:~a" (content-text-escaped note))) notes))

(defun item-unwritten-notes (message)
  "What a vCard or an iCalendar file leaves out of MESSAGE, in words: its
attachments, and those of an appointment, a task or a journal entry it was
sent to or by whose mail address is not known, each named with the address
it has in its place (an Exchange one). NIL when nothing is."
  (let* ((properties (pst-message-properties message))
         (charset (item-charset properties))
         (files (loop for attachment in (pst-message-attachments message) for index from 1
                      collect (item-attachment-name attachment index charset)))
         (people (and (not (eq :contact (item-kind message)))
                      (loop for (name address)
                              in (cons (item-organiser-parts properties charset)
                                       (mapcar (lambda (recipient) (item-recipient-parts recipient charset))
                                               (pst-message-recipients message)))
                            when (and (or name address) (not (and address (mail-address-in address))))
                              collect (if (and name address) (format nil "~a (~a)" name address) (or name address))))))
    (append (and people (list (format nil "without a mail address, so not written as organiser or attendee: ~{~a~^, ~}"
                                      people)))
            (and files (list (format nil "attachments not in this file: ~{~a~^, ~}. Copied out as an Outlook item ~
                                          (.msg), the item has them"
                                     files))))))

(defun item-organiser-parts (properties charset)
  "The name and the mail address of whoever an item was sent by, from its
PROPERTIES, whose eight-bit strings are in CHARSET: a list of two, either NIL.
The address is the internet one (SMTP) when the item holds it, else the
address it was sent from of whatever kind."
  (list (item-text properties #x0042 charset)
        (or (item-text properties #x5D02 charset) (item-text properties #x0065 charset))))

(defun item-recipient-parts (recipient charset)
  "The name and the mail address of RECIPIENT, properties whose eight-bit
strings are in CHARSET, a list of two, either NIL."
  (list (item-text recipient #x3001 charset)
        (or (item-text recipient #x39FE charset) (item-text recipient #x3003 charset))))

(defun item-vcard (message &key notes)
  "MESSAGE, a contact, as a vCard (RFC 2426, version 3.0): its names, its
email addresses, telephone numbers, company, title and text, then NOTES, what
was noted as it was read (ITEM-READING-NOTE-LINES)."
  (let* ((properties (pst-message-properties message))
         (charset (item-charset properties))
         (said (list '()))
         (description (item-description properties said))
         (address-set "00062004-0000-0000-C000-000000000046"))
    (flet ((text (id) (item-text properties id charset)))
      (item-folded
       (remove nil
               (append
                (list "BEGIN:VCARD" "VERSION:3.0"
                      (format nil "FN:~a" (content-text-escaped (or (text #x3001) (text #x0037) ""))))
                (list (format nil "N:~{~a~^;~}"
                              (mapcar (lambda (id) (content-text-escaped (or (text id) "")))
                                      '(#x3A11 #x3A06 #x3A44 #x3A45 #x3A05))))
                (loop for lid in '(#x8083 #x8093 #x80A3)
                      for address = (item-named-text message address-set lid)
                      when address collect (format nil "EMAIL;TYPE=INTERNET:~a" (content-text-escaped address)))
                (loop for (id kind) in '((#x3A08 "WORK") (#x3A09 "HOME") (#x3A1C "CELL") (#x3A24 "WORK,FAX")
                                         (#x3A25 "HOME,FAX"))
                      when (text id) collect (format nil "TEL;TYPE=~a:~a" kind (content-text-escaped (text id))))
                (list (and (text #x3A16) (format nil "ORG:~a" (content-text-escaped (text #x3A16))))
                      (and (text #x3A17) (format nil "TITLE:~a" (content-text-escaped (text #x3A17))))
                      (and description (format nil "NOTE:~a" (content-text-escaped description))))
                (item-reading-note-lines (append notes (reverse (car said))))
                (list "END:VCARD")))))))

(defun item-calendar-address (property name address)
  "The line of the iCalendar PROPERTY (ORGANIZER, ATTENDEE) for a person called
NAME at ADDRESS, either NIL: the address found in ADDRESS (MAIL-ADDRESS-IN) as
a mailto: URI, NAME as its CN parameter; NIL, the property left out, when
ADDRESS holds no address."
  (let ((found (and address (mail-address-in address))))
    (and found
         (format nil "~a~@[;CN=~a~]:mailto:~a" property (and name (content-parameter-text name))
                 (percent-encoded found :safe "-._~!$&'*+=@")))))

(defun item-ical-time (time)
  "The universal time TIME as iCalendar writes one in universal time:
20261006T090000Z."
  (format-time "%Y%m%dT%H%M%SZ" time :utc t))

(defun item-icalendar (message nid &key record-key notes)
  "MESSAGE, an appointment, a task or a journal entry, the node NID of its
mailbox, as iCalendar (RFC 5545): an event, a to-do or a journal entry with
its subject, times, place, organiser and attendees, and text, then NOTES,
what was noted as it was read (ITEM-READING-NOTE-LINES). Its UID is
made of NID and the mailbox's RECORD-KEY, when given, so that items of two
mailboxes never share one; its DTSTAMP is the item's own time, or the time of
the export when it has none."
  (let* ((properties (pst-message-properties message))
         (charset (item-charset properties))
         (said (list '()))
         (description (item-description properties said))
         (kind (item-kind message))
         (component (case kind (:event "VEVENT") (:task "VTODO") (t "VJOURNAL")))
         (appointment "00062002-0000-0000-C000-000000000046")
         (task "00062003-0000-0000-C000-000000000046"))
    (flet ((text (id) (item-text properties id charset))
           (when-time (name time) (and time (format nil "~a:~a" name (item-ical-time time)))))
      (item-folded
       (remove nil
               (append
                (list "BEGIN:VCALENDAR" "VERSION:2.0" "PRODID:-//Tuatara//outlook package//EN"
                      (format nil "BEGIN:~a" component)
                      (format nil "UID:~(~x~@[-~{~2,'0x~}~]~)@mailbox" nid (and record-key (coerce record-key 'list)))
                      (when-time "DTSTAMP" (or (item-time properties #x30080040) (item-time properties #x30070040)
                                               (get-universal-time)))
                      (when-time "CREATED" (item-time properties #x30070040))
                      (when-time "LAST-MODIFIED" (item-time properties #x30080040))
                      (and (text #x0037) (format nil "SUMMARY:~a" (content-text-escaped (text #x0037)))))
                (case kind
                  (:event (list (when-time "DTSTART" (or (item-named-time message appointment #x820D)
                                                         (item-time properties #x00600040)))
                                (when-time "DTEND" (or (item-named-time message appointment #x820E)
                                                       (item-time properties #x00610040)))
                                (let ((place (item-named-text message appointment #x8208)))
                                  (and place (format nil "LOCATION:~a" (content-text-escaped place))))))
                  (:task (list (when-time "DTSTART" (item-named-time message task #x8104))
                               (when-time "DUE" (item-named-time message task #x8105))))
                  (t (list (when-time "DTSTART" (item-time properties #x00600040)))))
                (list (apply #'item-calendar-address "ORGANIZER" (item-organiser-parts properties charset)))
                (loop for recipient in (pst-message-recipients message)
                      for (name address) = (item-recipient-parts recipient charset)
                      collect (item-calendar-address "ATTENDEE" name address))
                (list (and description (format nil "DESCRIPTION:~a" (content-text-escaped description))))
                (item-reading-note-lines (append notes (reverse (car said))))
                (list (format nil "END:~a" component) "END:VCALENDAR")))))))

;;; The files of an item

(defun item-files (message nid number notes &key record-key)
  "The files MESSAGE, the node NID of its mailbox, is written as, numbered
NUMBER in its folder, each (NAME . OCTETS). The first is NUMBER.vcf for a
contact (ITEM-VCARD), NUMBER.ics for an appointment, a task or a journal entry
\(ITEM-ICALENDAR) and NUMBER.eml for anything else (ITEM-EML), NOTES written in
it, with what a .vcf or an .ics has no place for (ITEM-UNWRITTEN-NOTES). The
second is NUMBER.msg, the item with every property (MSG-WRITE). Its entry
identifier, and the UID of an .ics, are made of the mailbox's RECORD-KEY, when
given, and NID."
  (flet ((file (type octets) (cons (format nil "~d.~a" number type) octets))
         (all-notes () (append notes (item-unwritten-notes message))))
    (list (case (item-kind message)
            (:contact (file "vcf" (string-octets (item-vcard message :notes (all-notes)))))
            ((:event :task :journal)
             (file "ics" (string-octets (item-icalendar message nid :record-key record-key :notes (all-notes)))))
            (t (file "eml" (item-eml message :notes notes))))
          (file "msg" (msg-write message :entry-id (and record-key (= 16 (length record-key))
                                                        (pst-entry-id record-key nid)))))))
