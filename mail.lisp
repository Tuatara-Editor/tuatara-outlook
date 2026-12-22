;;;; mail.lisp --- A mail item as the outlook package reads it: its parts, settings, encodings and dates.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A message read from an Outlook item (.msg), a saved mail (.eml) or a
;;;; mailbox (.pst, .ost) becomes one MAIL, shown one way whichever it came
;;;; from (view.lisp). Its texts come in many encodings, named by a charset
;;;; (MIME) or a code page (Outlook); both are read leniently, an octet that is
;;;; not of the encoding shown as such, never an error.

(in-package #:outlook)

(define-package-setting *outlook-page-program* "weasyprint"
  "The program that draws a message written in HTML as it looks, as pages, shut
in the sandbox.
It is WeasyPrint. It runs no scripts, and shut in it fetches nothing from the
internet. Set it in the init file after the outlook package is loaded.
- a name: looked for in the system's own directories of programs.
- a path: that program."
  :values string)

(define-package-setting *outlook-include-deleted* t
  "Whether the list of a mailbox (.pst, .ost) shows its deleted items.
They are those of its folder of deleted items (Deleted Items) and of the
folders in it.
- t: list them.
- nil: leave them out."
  :values boolean)

(define-package-setting *outlook-largest-file* (* 256 1024 1024)
  "The most octets an Outlook item (.msg) or a saved mail (.eml) may have to be
read as a message.
An attachment or a part of one may hold as many. A larger one is opened as any
file. A message of a mailbox is read with no more of the mailbox than this.
- a size, 1 octet or more: a whole number of octets, or words such as
  \"512M\"; 256 mebibytes (MiB) by default."
  :values (octets 1 *))

(define-package-setting *outlook-nesting-limit* 8
  "How deep messages attached to messages are read.
An attachment that is a message is shown as one up to this many levels down,
deeper ones listed as not read. A message of parts within parts is read as
deep as twice this.
- a whole number, 0 or more: the levels, 8 by default."
  :values (integer 0 *))

(define-package-setting *outlook-mailbox-seconds* 3600
  "The most seconds reading a mailbox (.pst, .ost) may take.
After them it is stopped and what was read by then is listed.
- a time, 1 second or more: seconds, or words such as \"90m\" or \"2h\"; 3600
  (an hour) by default."
  :values (seconds 1 * :whole))

(define-package-setting *outlook-mailbox-most-files* 1000000
  "The most files written of a mailbox (.pst, .ost) its list takes in.
Past them the rest are left out, and the list says so. Raise it to list a
larger mailbox whole.
- a whole number, 1 or more: the files, a million by default."
  :values (integer 1 *))

(define-package-setting *outlook-search-text-limit* (* 16 1024 1024)
  "The most characters of a message of a mailbox (.pst, .ost) its list's search
looks through.
They are counted over its headers, the text of its text parts and its
attachments' names. A larger message is searched as far as that, and the list
says how many were.
- a whole number, 1 or more: the characters, 16 million by default."
  :values (integer 1 *))

(define-package-setting *outlook-mailbox-space* (* 32 1024 1024 1024)
  "The most octets reading a mailbox (.pst, .ost) may write.
Its messages go in your cache directory. Reading is stopped at the limit, as
it is when the drive has less than 1 gibibyte (GiB) free, and what was read by
then is listed.
- a size, 1 octet or more: a whole number of octets, or words such as \"64G\";
  32 GiB by default."
  :values (octets 1 *))

(define-package-setting *outlook-preview* t
  "Whether the list of a mailbox (.pst, .ost) shows the message on the current
line in a window beside it.
The message is read as any message is, nothing in it run and nothing it points
to fetched, and follows the cursor from line to line.
\\<outlook-mailbox-mode>\\[list-toggle-preview] turns it on or off in one list.
- t: the preview is on.
- nil: the preview is off until turned on."
  :values boolean)

;;; A message

(define-record (mail (:copier nil))
  "A mail item read. FROM, TO, carbon copy (CC) and blind carbon copy (BCC) are
as written to be read (names with their addresses). SENT and RECEIVED are
universal times or NIL, with DATE-TEXT the date as the item writes it when it
could not be read as one. BODY is its text to show, read from BODY-KIND, and
HTML a function giving the HTML it is written in, when it has one.
ATTACHMENTS is each a MAIL-ATTACHMENT; EARLIER the attachments of the earlier
messages of its conversation, EARLIER-LEFT how many of those messages were
left out, EARLIER-UNREAD how many could not be read."
  (from nil :documentation "Who MAIL is from, as written to be read (a name with its address).")
  (to nil :documentation "Who MAIL is to, as written to be read (names with their addresses).")
  (cc nil :documentation "Who MAIL is copied to (carbon copy, CC), as written to be read.")
  (bcc nil :documentation "Who MAIL is blind copied to (blind carbon copy, BCC), as written to be read.")
  (subject nil :documentation "The subject of MAIL.")
  (sent nil :documentation "When MAIL was sent, a universal time, or NIL.")
  (received nil :documentation "When MAIL was received, a universal time, or NIL.")
  (date-text nil :documentation "The date of MAIL as the item writes it, when it could not be read as a time.")
  (message-id nil :documentation "The message identifier of MAIL.")
  (details-noted '() :documentation "MAIL-DETAILS, the latest first.")
  (body nil :documentation "The text of MAIL to show, read from its BODY-KIND.")
  (body-kind nil :documentation "What MAIL-BODY is read from, :plain, :html, :rtf, or NIL for none.")
  (html nil
        :documentation "A function giving the HTML the body of MAIL is written in, when it has one, called only when
asked.")
  (headers nil :documentation "The internet headers of MAIL as they came, or NIL.")
  (attachments '() :documentation "The attachments of MAIL, each a MAIL-ATTACHMENT.")
  (earlier '()
           :documentation "The attachments of the earlier messages of the conversation of MAIL, each (WORDS .
ATTACHMENTS), WORDS saying which message they came with.")
  (earlier-left 0
                :documentation "How many earlier messages of the conversation of MAIL carrying attachments are left
out of its EARLIER, past the most shown (*MAIL-EARLIER-MOST*).")
  (earlier-unread 0
                  :documentation "How many earlier messages of the conversation of MAIL could not be read for their
attachments (MAIL-READ-EARLIER).")
  (notes-noted '() :documentation "MAIL-NOTES, the latest first."))

(defun mail-details (mail)
  "More of what MAIL says of itself, each (LABEL . TEXT), in the order they
were added (MAIL-DETAIL): a new list."
  (reverse (mail-details-noted mail)))

(defun mail-notes (mail)
  "What could not be read of MAIL, in words, in the order it was noted
\(MAIL-NOTE): a new list."
  (reverse (mail-notes-noted mail)))

(define-record (mail-attachment (:copier nil))
  "An attachment of a MAIL. NAME is as the item gives it. OCTETS is its
contents, or PART, the part of internet mail they are decoded from when
asked (MAIL-ATTACHMENT-CONTENTS), or PLACE, where they were written as a
mailbox was read, or MESSAGE, a MAIL, when it is a message itself. MIME is
the Multipurpose Internet Mail Extensions (MIME) type the item says it is.
HIDDEN is true when the item hides it from its reader. CONTENT-ID is set
when the body shows it in place. WHY is what it is in words when it holds
neither octets nor a message read (one too deep, an embedded object).
COPY-PATH is the path of the private copy of its octets once one is made.
DESCRIPTION is what it is in words and whether its contents are not what its
name says, (WORDS . DISAGREES), once worked out (MAIL-ATTACHMENT-WORDS).
SOURCE, for an attachment of an earlier message held without its contents,
is where they are read from when it is opened."
  (name nil :documentation "The name of MAIL-ATTACHMENT as the item gives it.")
  (octets nil :documentation "The contents of MAIL-ATTACHMENT, or NIL when it is held as a part or a message.")
  (part nil
        :documentation "The part of internet mail the contents of MAIL-ATTACHMENT are decoded from when asked
\(MAIL-ATTACHMENT-CONTENTS).")
  (place nil
         :documentation "Where the contents of MAIL-ATTACHMENT were written as its mailbox was read, read when asked
\(MAIL-ATTACHMENT-CONTENTS), as MAIL-DATA-PLACE gives it; or NIL.")
  (message nil :documentation "A MAIL, when MAIL-ATTACHMENT is a message itself.")
  (mime nil :documentation "The Multipurpose Internet Mail Extensions (MIME) type the item says MAIL-ATTACHMENT is.")
  (hidden nil :documentation "True when the item hides MAIL-ATTACHMENT from its reader.")
  (content-id nil :documentation "The content identifier of MAIL-ATTACHMENT, set when the body shows it in place.")
  (why nil
       :documentation "What MAIL-ATTACHMENT is in words when it holds neither octets nor a message read (one too deep,
an embedded object).")
  (copy-path nil :documentation "The path of the private copy of the octets of MAIL-ATTACHMENT, once one is made.")
  (description nil
               :documentation "What MAIL-ATTACHMENT is in words and whether its contents are not what its name says,
\(WORDS . DISAGREES), once worked out (MAIL-ATTACHMENT-WORDS).")
  (source nil
          :documentation "For an attachment of an earlier message of the conversation held without its contents,
\(PATH . INDEX): the file of that message and the place of MAIL-ATTACHMENT among its attachments, from 0."))

(defun subject-shown (subject &optional (none "(no subject)"))
  "SUBJECT, a message's, as it is shown: on one line, NONE for NIL or an empty
one."
  (let ((subject (one-line subject)))
    (if (and subject (plusp (length (string-trim " " subject)))) subject none)))

(defun mail-note (mail format &rest arguments)
  "Add to MAIL's notes what could not be read, FORMAT with ARGUMENTS."
  (push (apply #'format nil format arguments) (mail-notes-noted mail)))

(defun mail-detail (mail label text)
  "Add LABEL with TEXT to what MAIL says of itself, when TEXT is not NIL or empty."
  (when (and text (plusp (length (princ-to-string text))))
    (push (cons label (princ-to-string text)) (mail-details-noted mail))))

(defun mail-unnamed-attachment (index &optional type)
  "The name of the INDEXth attachment of a message (from 1) that gives it
none: attachment and its number, with its TYPE after it when given."
  (format nil "attachment ~d~@[ (~a)~]" index type))

(defun mail-person-parts (name address &optional (clean #'identity))
  "NAME and ADDRESS of a person without the spaces around them, each made as
CLEAN, a function of the text, makes it, as two values: either NIL when there
is nothing of it, and NAME when it is ADDRESS again."
  (flet ((part (text)
           (let ((text (and text (string-trim " " text)))) (and text (plusp (length text)) (funcall clean text)))))
    (let ((name (part name)) (address (part address)))
      (values (and name (not (and address (string-equal name address))) name) address))))

(defun mail-person (name address &optional type)
  "A sender or a recipient as written to be read, as NAME <ADDRESS>, the address
with its TYPE when that is not Simple Mail Transfer Protocol (SMTP) (Exchange
\(EX): /O=...); either alone when the other is missing or the same; NIL for
neither."
  (multiple-value-bind (name address) (mail-person-parts name address)
    (let ((address (if (and address type (plusp (length type)) (string-not-equal type "SMTP"))
                       (format nil "~a: ~a" type address)
                       address)))
      (if (and name address) (format nil "~a <~a>" name address) (or address name)))))

;;; Encodings

(defun mail-codepage-charset (codepage)
  "The charset Outlook's code page number CODEPAGE stands for, as
CHARSET-TEXT takes it (1252 windows-1252, 65001 utf-8); NIL for none."
  (and (integerp codepage)
       (case codepage
         (65001 "utf-8") ((20127 28591) "iso-8859-1") (1200 "utf-16le") (1201 "utf-16be") (20866 "koi8-r")
         (21866 "koi8-u") (932 "shift_jis") (936 "gbk") (51932 "euc-jp") (50220 nil)
         (t (cond ((<= 28592 codepage 28606) (format nil "iso-8859-~d" (- codepage 28590)))
                  ((<= 1250 codepage 1258) (format nil "windows-~d" codepage))
                  ((< 0 codepage 10000) (format nil "cp~d" codepage)))))))

;;; Times

(defun mail-time-p (time)
  "True when TIME is a universal time a message may carry, from the start of
1900 to the end of 9999 in universal time; dates outside are taken for none."
  (and (integerp time) (<= 0 time (load-time-value (encode-universal-time 59 59 23 31 12 9999 0)))))

(defconstant +filetime-second+ 10000000
  "The steps of 100 nanoseconds in a second, as a FILETIME counts them.")

(defconstant +filetime-epoch+ 9435484800
  "The seconds from the start of 1601, where a FILETIME counts from, to the
start of 1900, where a universal time does.")

(defun filetime-universal-time (filetime &key any-year)
  "The universal time of the file time (FILETIME), a count of 100-nanosecond
steps since 1601 as Windows keeps times, to the second; NIL for none (0) or one
outside 1900 to 9999 (MAIL-TIME-P), or with ANY-YEAR outside 1601 to 9999."
  (and (integerp filetime) (plusp filetime)
       (let ((time (- (floor filetime +filetime-second+) +filetime-epoch+)))
         (and (mail-time-p (if any-year (max 0 time) time)) time))))

(defun universal-time-filetime (time)
  "The universal time TIME as Windows keeps times (a FILETIME), the inverse of
FILETIME-UNIVERSAL-TIME."
  (* (+ time +filetime-epoch+) +filetime-second+))
