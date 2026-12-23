;;;; mailbox.lisp --- Outlook mailboxes (.pst, .ost) read and listed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A mailbox is read by the package's own reader (pst-read.lisp), never in
;;;; the editor: in a Tuatara of its own shut in by the sandbox (SANDBOX-CALL),
;;;; which reads the mailbox where it is, read only, its access time left as
;;;; it was, and writes in one directory alone; the editor reads only what it
;;;; wrote. The mailbox is checked to be as it was summed just before and
;;;; after (for a mailbox on another machine, the copy Tuatara read from
;;;; there). Each item is written as files (items.lisp) into a new directory
;;;; for you alone in the cache directory, a directory for each folder of the
;;;; mailbox: a message as internet mail (.eml) and as an Outlook item (.msg),
;;;; every property kept, so that those marked can be copied out as either,
;;;; collected into one mbox file, or written into a new mailbox (pst.lisp); a
;;;; message that cannot be read as a file saying why, so that none is left
;;;; out. It runs in the background, however large the mailbox, held to a
;;;; time, to a space on the drive and to the drive's free space, and to the
;;;; memory the sandbox gives it; the folders and messages written
;;;; are then listed, a line each, and opened as messages (view.lisp). The
;;;; reader parses each message as it writes it, and writes beside it all the
;;;; editor shows of it (mail-data.lisp), so that the editor parses no
;;;; message of a mailbox: what its line shows, the text a search of the list
;;;; looks through (its headers, its text parts decoded and its attachments'
;;;; names, nothing else of an attachment decoded), its fields, and the
;;;; message read, with its attachments' contents as files. Tuatara's search
;;;; filters narrow the list by that text, matched in the background. The
;;;; mailbox itself is never changed. What was written is an
;;;; entry of the cache, found again by the mailbox's SHA-256 sum and the
;;;; options it was read with: the same mailbox opened again, here or from
;;;; another machine, is listed from it without reading it again, and it is
;;;; cleared as the cache clears what is unused (*CACHE-KEEP*, M-x cache-manager).

(in-package #:outlook)

(define-major-mode outlook-mailbox-mode sectioned-list-mode
  "An Outlook mailbox (personal storage table, .pst, or offline storage table,
.ost) read, with its folders, and under each its messages, a line each: when
it was sent, whom from, how many attachments it has and its subject.
\\<outlook-mailbox-mode>\\[list-visit] or \\`l' opens the message on the line, read
only, the matches of the list's filters lit in it. \\`P' there shows it as it
looks and \\`q' comes back. \\[list-visit-other] opens it in another window,
the list staying. \\[list-next-entry] and \\[list-previous-entry] go to the
next item and the one before. On a folder's line it folds or unfolds the
folder, as \\[list-toggle-fold] does, and \\[list-toggle-all-folds] folds or
unfolds them all.
\\[list-mark-entry] marks the message on the line (>), \\[list-unmark-entry]
takes its mark off, \\[list-unmark-all] takes every mark off, and
\\[list-toggle-marks] marks those not marked and unmarks those marked.
\\[outlook-export] copies those marked, or the one on the line, out into a
directory, as saved mail (.eml) or as Outlook items (.msg), from a menu.
\\[outlook-label] puts labels of your own on them, shown on their lines and
kept for the mailbox between sessions, and \\[outlook-unlabel] takes them off;
\\[outlook-filter-labels] narrows the list to the messages carrying a label.
The message on the line is shown beside the list as the cursor moves, read as
any message is (*OUTLOOK-PREVIEW*); \\[list-toggle-preview] turns that off and
on.
\\[quit-window] closes the list, \\[outlook-back-to-directory] too, after asking,
going back to its directory in rimu; the messages written of it stay in the
cache, to list the mailbox again without reading it, until unused for
*CACHE-KEEP* (\\[cache-manager]).
\\[regex-search-forward] and \\[regex-search-backward] narrow the list as a regular
expression is typed to the messages whose headers, any of them, or contents
match: the text of each text part, decoded, and the names of the
attachments; \\<search>\\[search-exit] keeps the pattern as a filter, the next search
narrowing what it left, and \\[search-abort] lets the one typed go.
\\<outlook-mailbox-mode>\\[search-filter-show-records] narrows the list by one field of
its messages, asked for first: a header (to, received, x-mailer, any the
mailbox has), an attachment's name, a label, or what the Outlook item says of
itself (outlook importance); \\[search-filter-hide-records] hides those
matched. \\[search-filter-list] lists the filters, to take one away, and
\\[search-filter-remove-all] takes them all away. The messages are searched in the
background, the mode line saying how far it has got; of a message larger
than *OUTLOOK-SEARCH-TEXT-LIMIT* characters only that much is searched, and
the list says how many there are."
  :lighter "Mailbox" :interactive nil)

(defvar *mailboxes* '()
  "The buffers listing a mailbox.")

(define-record (mailbox-item (:copier nil))
  "An item of a mailbox as written when it was read. PATH is its file. MSG is
the same item written as an Outlook item, or NIL. MESSAGE is true for a
message (else a contact, an appointment, written as is). SENT, FROM, SUBJECT
and ATTACHMENTS are as written to be read. TEXT-PLACE is where what a search
of the list looks through in it lies, WHOLE NIL when that is only a part of
it. IDENTITY (EARLIER before), FIELDS-PLACE and THREAD say what it is known
by, where its fields lie and how it links to its conversation; ENVELOPE is
the address an mbox file names it by."
  (path nil :documentation "The file of MAILBOX-ITEM.")
  (msg nil :documentation "The same item as an Outlook item, written as a file, or NIL.")
  (message nil
           :documentation "True when MAILBOX-ITEM is a message, else a contact or an appointment, written as it is.")
  (sent nil :documentation "When MAILBOX-ITEM was sent, a universal time, or NIL.")
  (from nil :documentation "Who MAILBOX-ITEM is from, as written to be read.")
  (subject nil :documentation "The subject of MAILBOX-ITEM, as written to be read.")
  (attachments 0 :documentation "How many attachments MAILBOX-ITEM has.")
  (text-place nil
              :documentation "Where what a search of the list looks through in MAILBOX-ITEM lies (MAIL-DATA-PLACE), or
NIL.")
  (whole t :documentation "NIL when the text file holds only a part of MAILBOX-ITEM, the message being too large.")
  (identity nil
            :documentation "What MAILBOX-ITEM is known by from one reading of the mailbox to the next
\(MAILBOX-MESSAGE-IDENTITY), or NIL.")
  (earlier nil
           :documentation "What MAILBOX-ITEM was known by up to version 3 of the mailbox's reader
\(MAILBOX-HEADER-IDENTITY), when that is not its identity, or NIL; its labels then are carried over to its
identity (MAILBOX-CARRY-LABELS).")
  (fields-place nil
                :documentation "Where the fields of MAILBOX-ITEM (MAILBOX-MESSAGE-FIELDS) lie (MAIL-DATA-PLACE), or
NIL.")
  (thread nil
          :documentation "How MAILBOX-ITEM links to the earlier messages of its conversation (MAILBOX-THREAD-OF), or
NIL.")
  (envelope nil
            :documentation "The address the line before MAILBOX-ITEM in an mbox file names, the one it came back to
or came from (MBOX-FROM-LINE), or NIL for none."))

(defun mailbox-preview-words (name size)
  "What the preview says of the mailbox NAME, of SIZE octets."
  (format nil "~a is an Outlook mailbox, ~a.~%~%~
               Opened (RET in a list), it is read and its folders and messages listed~
               ~:[~;, deleted items among them~].~%"
          name (octets-words size) *outlook-include-deleted*))

;;; What was written of a mailbox

(defun mailbox-files (root function &key limit)
  "Call FUNCTION on what was written of a mailbox under ROOT, 64 directories deep: with
the directory's path from ROOT (\"\" for ROOT) and NIL as each directory is
entered, and with that path, the name and the size of each regular file in
it. Links, whatever they lead to, and other entries are passed over. It stops
once LIMIT entries were seen, files and directories counted, and when its job
is asked to stop (JOB-CHECK-STOP); true when it stopped short of the end."
  (let ((seen 0))
    (not (walk-directory root
                         (lambda (directory relative entry)
                           (declare (ignore directory))
                           (incf seen)
                           (when (or (null entry) (zerop (mod seen 256)))
                             (job-check-stop))
                           (when (and limit (> seen limit))
                             (return-from mailbox-files t))
                           (if (null entry)
                               (funcall function relative nil nil)
                               (destructuring-bind (name kind size own &rest rest) entry
                                 (declare (ignore rest))
                                 (when (eq own kind)
                                   (case kind
                                     (:directory t)
                                     (:regular (funcall function relative name size) nil))))))
                         :max-depth 64))))

(defun mailbox-folders (root &key (limit 1000000) (in-order t))
  "The folders under ROOT, a directory a mailbox was written in, and ROOT itself,
each (RELATIVE . FILES): RELATIVE its path from ROOT (\"\" for ROOT), FILES
each (NAME . SIZE), its regular files, in the order of their numbers unless
IN-ORDER is NIL. Links and other entries are passed over, and so are the
files whose names begin with a full stop, written beside the items for the
editor (MAILBOX-WRITE-MESSAGE-DATA, *MAILBOX-PATH-FILE*); at most LIMIT
files, 64 folders deep, no more than twice LIMIT entries and 1,024 more
looked at, and true as a second value when there were more."
  (let ((found '()) (folders (make-hash-table :test 'equal)) (count 0) (more nil))
    (when (mailbox-files root
                         (lambda (relative name size)
                           (cond ((null name) (push (setf (gethash relative folders) (list relative)) found))
                                 ((char= #\. (char name 0)))
                                 ((< count limit)
                                  (incf count)
                                  (push (cons name size) (cdr (gethash relative folders))))
                                 (t (setf more t))))
                         :limit (+ (* 2 limit) 1024))
      (setf more t))
    (values
     (loop for folder in (nreverse found)
           when (cdr folder)
             collect (cons (car folder)
                           (if in-order
                               (sort (cdr folder)
                                     (lambda (a b)
                                       (let ((x (parse-integer a :junk-allowed t))
                                             (y (parse-integer b :junk-allowed t)))
                                         (if (and x y (/= x y)) (< x y) (string< a b))))
                                     :key #'car)
                               (cdr folder))))
     more)))

(defun mailbox-search-text (part)
  "What a search of a mailbox's list looks through in the message PART
\(MIME-READ), as two values: the text, and NIL when it was cut short at
*OUTLOOK-SEARCH-TEXT-LIMIT* characters, else true. The text is its headers,
every one on a line of its own, encoded words decoded; the name of each
attachment; the text of each text part, decoded from its transfer encoding and
charset, HTML as its text; and so on for each message attached, as far as they
were read. Nothing else of an attachment is decoded."
  (let ((out (make-string-output-stream)) (left *outlook-search-text-limit*) (whole t))
    (labels ((put (text)
               (let ((taken (min (length text) left)))
                 (write-string text out :end taken)
                 (write-char #\Newline out)
                 (decf left taken)
                 (when (< taken (length text)) (setf whole nil))))
             (walk (part)
               (loop for (name . value) in (mime-part-headers part)
                     while (plusp left)
                     do (put (format nil "~a: ~a" name (one-line (mime-decode-words value)))))
               (dolist (leaf (mime-leaves part))
                 (when (plusp left)
                   (let ((name (mime-part-name leaf)) (type (mime-part-type leaf)))
                     (when name (put name))
                     (cond ((mime-part-message leaf) (walk (mime-part-message leaf)))
                           ((uiop:string-prefix-p "text/" type)
                            ;; written larger than what is left to look through: read as far as that goes
                            (let ((most (* 4 left)))
                              (when (> (- (mime-part-body-end leaf) (mime-part-body-start leaf)) most) (setf whole nil))
                              (put (if (string= type "text/html")
                                       (html-text (mime-part-text leaf :most most))
                                       (mime-part-text leaf :most most)))))))))))
      (walk part))
    (values (get-output-stream-string out) (and whole (plusp left)))))

(defun mailbox-item-name (item)
  "What ITEM of a mailbox is called in questions and messages: its subject."
  (subject-shown (mailbox-item-subject item)))

(defun mailbox-items-question (items)
  "ITEMS, messages of a mailbox, as a question names them, two values. The
first is the words on the question itself, \"the message\" or \"3 messages\".
The second is the details shown beside it: how many a filter or a folded
section hides (LIST-QUESTION), then their subjects."
  (let ((subjects (names-shown items :name-of #'mailbox-item-name)))
    (values (if (rest items) (format nil "~:d messages" (length items)) "the message")
            (nth-value 1 (list-question nil "message" items :details subjects)))))

(defun mailbox-written-text (place)
  "The text at PLACE (MAIL-DATA-PLACE), written by the mailbox's reader
beside a message for a search of its list: no more than four octets for each
of *OUTLOOK-SEARCH-TEXT-LIMIT* characters and 1 mebibyte (MiB) more, the rest
of a longer one left out; NIL when it cannot be read."
  (ignore-errors
   (octets-string (mail-data-piece place :most (+ (* 4 *outlook-search-text-limit*) (expt 2 20))))))

(defparameter *mailbox-id-most* 998
  "The most characters of a Message-ID the mailbox's reader keeps of a
message as it is, as long as a line of mail may be: one longer is left out
of its links, and stands as its sum in its identity.")

(defparameter *mailbox-links-most* 100
  "The most earlier messages a message of a mailbox names that its reader
keeps for its links (MAILBOX-THREAD-OF), and no more than 16,384 characters
of them: its In-Reply-To first, then its References.")

(defparameter *mailbox-field-names-most* 1000
  "The most names of fields of one message of a mailbox its reader keeps,
each no longer than 256 characters.")

(defparameter *mailbox-listed-field-names-most* 10000
  "The most names of fields of the messages of one mailbox its list offers to
its filters, in no more than 1 mebibyte (MiB) of names all together; those
found past them are not offered, and the list says so.")

(defun mailbox-message-id-p (text)
  "True when TEXT is a Message-ID as a mailbox's reader keeps one for a
message's links: <, no more than *MAILBOX-ID-MOST* characters with no <, >,
space or control character, then >."
  (and (stringp text) (<= 3 (length text) *mailbox-id-most*)
       (char= #\< (char text 0)) (char= #\> (char text (1- (length text))))
       (notany (lambda (c) (or (find c "<> ") (control-code-p (char-code c)))) (subseq text 1 (1- (length text))))))

(defun mailbox-field-name-p (name)
  "True when NAME may be the name of a field of a message of a mailbox as its
reader writes it (MAILBOX-MESSAGE-FIELDS): no longer than 256 characters, a
header's (MAILBOX-HEADER-NAME-P), attachment name, or outlook and a space
before a name with no control character."
  (and (stringp name) (<= (length name) 256)
       (or (mailbox-header-name-p name)
           (string= name "attachment name")
           (and (uiop:string-prefix-p "outlook " name)
                (notany (lambda (c) (control-code-p (char-code c))) name)))))

(defun mailbox-thread-from-data (data)
  "How a message links to the earlier messages of its conversation, as
MAILBOX-THREAD-OF gives it, from DATA, an object read from what the mailbox's
reader wrote of it (MAILBOX-THREAD-DATA); refused (MAIL-DATA-REFUSE) when it
is not as written."
  (flet ((field (key kind) (mail-data-field data key kind)))
    (let ((earlier (or (field "earlier" :list) #()))
          (source (field "source" :text))
          (id (field "id" :text))
          (index (field "index" :text)))
      (when (> (length earlier) *mailbox-links-most*)
        (mail-data-refuse (format nil "more than ~:d earlier messages named" *mailbox-links-most*)))
      (unless (or (null id) (mailbox-message-id-p id)) (mail-data-refuse "its Message-ID is not one"))
      (unless (or (null index) (and (<= (length index) (+ 44 (* 10 *mailbox-thread-most*)))
                                    (every (lambda (c) (or (char<= #\0 c #\9) (char<= #\a c #\f))) index)))
        (mail-data-refuse "its conversation index is not one"))
      (list id
            (map 'list (lambda (link)
                         (unless (and (vectorp link) (= 2 (length link)) (mailbox-message-id-p (aref link 0))
                                      (member (aref link 1) '("In-Reply-To" "References") :test #'equal))
                           (mail-data-refuse "an earlier message is not named as written"))
                         (cons (aref link 0) (aref link 1)))
                 earlier)
            index
            (cond ((null source) nil)
                  ((string= source "header") :header)
                  ((string= source "item") :item)
                  (t (mail-data-refuse "the source of the conversation index is none of those written")))))))

(defun mailbox-note-field-names (names table room)
  "Put NAMES, those of the fields of a message, in TABLE while ROOM allows
\(MAILBOX-ITEM-OF), its car made -1 once a name was left out."
  (loop for name across names
        unless (gethash name table)
          do (if (or (null room) (and (plusp (car room)) (>= (cdr room) (length name))))
                 (progn (setf (gethash name table) t)
                        (when room (decf (car room)) (decf (cdr room) (length name))))
                 (setf (car room) -1))))

(defun mailbox-item-of (path name &key field-names room)
  "The MAILBOX-ITEM of the file NAME at PATH, written as its mailbox was read.
A message (a name with no ending, or .eml) is read from what the mailbox's
reader wrote beside it for its line (MAILBOX-WRITE-MESSAGE-DATA), with
Tuatara's JSON reader (MAIL-DATA-INDEX); the message itself is never parsed
here, and one whose fields are not as the reader writes them is listed as not
read. Its fields' names are put in the table FIELD-NAMES while ROOM, a cons of
how many more names and characters of them the table may take, allows; ROOM's
car is -1 once a name was left out. One that could not be read (.unreadable) is
called by why, when that is short, and any other as it is named."
  (let ((type (native-file-type name)))
    (cond
      ((string-equal type "unreadable")
       (let ((why (or (ignore-errors (file-text path :limit 4096 :too-large (constantly ""))) "")))
         (make-mailbox-item :path path :subject (format nil "(could not be read) ~a"
                                                        (one-line (string-trim '(#\Newline) why))))))
      ((not (or (null type) (string-equal type "eml")))
       (make-mailbox-item :path path :subject name))
      (t
       (handler-case
           (multiple-value-bind (data end) (mail-data-index path)
             (flet ((field (key kind) (mail-data-field data key kind)))
               (let ((names (or (field "fields" :list) #())))
                 (unless (and (<= (length names) *mailbox-field-names-most*) (every #'mailbox-field-name-p names))
                   (mail-data-refuse "a field's name is not one"))
                 (prog1 (make-mailbox-item :path path :message t :sent (field "sent" :time) :from (field "from" :line)
                                           :subject (field "subject" :line)
                                           :attachments (let ((count (or (field "attachments" :integer) 0)))
                                                          (if (<= 0 count *mail-data-most-entries*)
                                                              count
                                                              (mail-data-refuse "its attachments are not counted")))
                                           :whole (field "whole" :flag)
                                           :identity (let ((identity (field "identity" :text)))
                                                       (if (or (null identity) (mailbox-identity-p identity))
                                                           identity
                                                           (mail-data-refuse "its identity is not one")))
                                           :earlier (let ((earlier (field "earlier" :text)))
                                                      (if (or (null earlier) (mailbox-identity-p earlier))
                                                          earlier
                                                          (mail-data-refuse "its earlier identity is not one")))
                                           :envelope (let ((envelope (field "envelope" :text)))
                                                       (if (or (null envelope)
                                                               (and (<= (length envelope) *mailbox-id-most*)
                                                                    (notany (lambda (c) (control-code-p (char-code c)))
                                                                            envelope)
                                                                    (equal envelope (mail-address-in envelope))))
                                                           envelope
                                                           (mail-data-refuse "its address is not one")))
                                           :thread (let ((thread (field "thread" :object)))
                                                     (and thread (mailbox-thread-from-data thread)))
                                           :text-place (mail-data-place path data "text" end)
                                           :fields-place (mail-data-place path data "fields-text" end))
                   ;; once all of it is as written
                   (when field-names (mailbox-note-field-names names field-names room))))))
         (error () (make-mailbox-item :path path :message t :subject (format nil "~a (could not be read)" name))))))))

(defun mailbox-item-search-text (item)
  "What a search of a mailbox's list looks through in ITEM, an entry of the
list: a message's headers and contents as written for it (MAILBOX-ITEM-OF);
NIL for anything else, or when that cannot be read."
  (let ((place (and (mailbox-item-p item) (mailbox-item-text-place item))))
    (and place (mailbox-written-text place))))

;;; Reading it

(define-record (mailbox-job (:include job)
                        (:constructor make-mailbox-job (buffer path directory))
                        (:copier nil))
  "The mailbox at PATH, of SIZE octets, being read for BUFFER, a job: first
summed; then ITEMS-READ of its READING messages read and written into
DIRECTORY; then LISTED of TOTAL files read for the list. FOLDERS is what it
lists once done, each (NAME . ITEMS), and NOTES what to say of how it went.
SUM is the mailbox's SHA-256 sum, and LABELS the labels on its messages, kept
in the journal LABELS-NAME."
  (path nil :documentation "The mailbox MAILBOX-JOB reads.")
  (directory nil :documentation "The directory the messages of the mailbox are written into.")
  (stamp nil :documentation "The stamp of the mailbox as it was summed.")
  (seen nil
        :documentation "The stamp of the mailbox as its visit judged it when it came from outside (FILE-VIEW-STAMP), or
NIL.")
  (size 0 :documentation "The octets in the mailbox.")
  (reading nil :documentation "How many messages the mailbox holds, once known.")
  (items-read 0 :documentation "How many messages have been read and written so far.")
  (files 0 :documentation "How many files have been written so far.")
  (written nil
           :documentation "How many files the reader of the mailbox said it wrote, or NIL when it was not read this
time.")
  (octets 0 :documentation "How many octets have been written so far.")
  (listed 0 :documentation "How many files have been read for the list so far.")
  (total nil :documentation "How many files there are to read for the list, or NIL before it is known.")
  (folders nil :documentation "What MAILBOX-JOB lists once done, each (NAME . ITEMS).")
  (notes '() :documentation "What to say of how MAILBOX-JOB went, in words.")
  (summed nil
          :documentation "A list holding how many octets of the mailbox are summed so far, while they are, else NIL.")
  (sum nil :documentation "The SHA-256 sum of the mailbox, or NIL when it could not be made.")
  (labels nil
          :documentation "The labels on the messages of the mailbox, a table from each identity to its labels
\(MAILBOX-READ-LABELS), or NIL without a sum.")
  (labels-source nil :documentation "Where the labels of the mailbox came from: :STATE, :BESIDE (the file of labels
beside the mailbox, read only) or NIL for none kept yet.")
  (labels-name nil
               :documentation "The name of the labels journal of the mailbox (MAILBOX-LABELS-NAME), taken as it is
listed.")
  (labels-directory nil
                    :documentation "Where labels are kept, abbreviated (ABBREVIATED-PATH), looked up as the mailbox is
listed so that drawing its list asks the file system nothing; NIL before it is.")
  (field-names (make-hash-table :test 'equal)
               :documentation "A table of the names of the fields of the messages (MAILBOX-MESSAGE-FIELDS), found as
they are listed.")
  (threads nil
           :documentation "The tables finding the messages by their links to earlier ones (MAILBOX-THREAD-TABLES), made
once they are."))

(define-job-words mailbox-job
  :doing (cond ((mailbox-job-total job) "Listing the mailbox")
               ((mailbox-job-summed job) "Summing the mailbox")
               (t "Reading the mailbox"))
  :description (format nil "Reading the mailbox ~a" (native-file-name (mailbox-job-path job)))
  :verb "read the mailbox"
  :left-words "nothing listed")

(defmethod job-percent ((job mailbox-job))
  "How far summing, reading or listing the mailbox has got."
  (let ((total (mailbox-job-total job)))
    (cond (total (running-percent (mailbox-job-listed job) total))
          ((mailbox-job-reading job) (running-percent (mailbox-job-items-read job) (max 1 (mailbox-job-reading job))))
          ((mailbox-job-summed job)
           (running-percent (car (mailbox-job-summed job)) (max 1 (mailbox-job-size job)))))))

(defmethod job-state-words ((job mailbox-job))
  "How far reading the mailbox has got: the per cent summed, the items
written, then the per cent listed."
  (if (or (mailbox-job-total job) (mailbox-job-summed job))
      (call-next-method)
      (format nil "Reading the mailbox: ~:d of ~:d items, ~a written"
              (mailbox-job-items-read job) (or (mailbox-job-reading job) 0) (octets-words (mailbox-job-octets job)))))

(define-cache-kind "mailbox" "mailboxes/" "Mailboxes read"
  :open (lambda (directory key facts)
          (declare (ignore directory key))
          (let ((origin (mailbox-listed-origin facts)))
            (if origin (visit-path origin) (message "Where the mailbox was is not known")))))

(defparameter *mailbox-written-version* 5
  "The version of what the mailbox's reader writes: raised whenever that
changes, so that a mailbox read before is read again rather than listed from
what an older reader wrote. 2 is the first to write beside each message all
the editor shows of it (MAILBOX-WRITE-MESSAGE-DATA), 3 the first to write
its text and headers as pieces of their own, 4 the first to know a message
by its properties as the mailbox holds them (MAILBOX-MESSAGE-IDENTITY) and
to quote a name in its headers as RFC 5322 says (ITEM-ADDRESS), 5 the first
to keep all the text of HTML whose markup is broken (HTML-TEXT), and to write
contacts and appointments as Outlook items too (ITEM-FILES).")

(defun mailbox-cache-key (sum)
  "What finds the messages written of the mailbox whose SHA-256 sum is SUM in
the cache (FIND-CACHE-ENTRY): the sum, the options it is read with
\(*OUTLOOK-INCLUDE-DELETED*), the word reader, which tells it from an entry
of another reader, and the version of what the reader writes
\(*MAILBOX-WRITTEN-VERSION*)."
  (format nil "~a~:[~; deleted~] reader ~d" sum *outlook-include-deleted* *mailbox-written-version*))

(defun mailbox-listed-origin (facts)
  "Where the mailbox was read from, a path or /ssh:HOST:/path, when FACTS,
noted of an entry of the cache, say all of it was written; else NIL."
  (and (uiop:string-prefix-p "listed " facts) (subseq facts 7)))

(defun mailbox-thread-data (thread)
  "THREAD, how a message links to the earlier messages of its conversation
\(MAILBOX-THREAD-OF), as JSON-WRITE writes it and MAILBOX-THREAD-FROM-DATA
reads it back: Message-IDs longer than *MAILBOX-ID-MOST* left out, and no
more than *MAILBOX-LINKS-MOST* earlier messages named, in 16,384 characters."
  (destructuring-bind (id earlier index source) thread
    (let ((room 16384))
      (json-object "id" (and (mailbox-message-id-p id) id)
                   "earlier" (coerce (loop for (named . header) in earlier
                                           for count = (length kept)
                                           while (< count *mailbox-links-most*)
                                           when (and (mailbox-message-id-p named) (<= (length named) room))
                                             collect (vector named header) into kept
                                             and do (decf room (length named))
                                           finally (return kept))
                                     'vector)
                   "index" index "source" (and source (string-downcase source))))))

(defun mailbox-write-message-data (path eml msg folder &key message (earlier eml))
  "Write the new file beside the message at PATH, EML, the octets of internet
mail written of a mailbox in FOLDER (its path from where the mailbox is
written), holding all the editor shows of it (WRITE-MAIL-DATA): in its index,
what its line in the list shows (its date, sender, subject and attachments
counted), its identity (MAILBOX-MESSAGE-IDENTITY of MESSAGE, the PST-MESSAGE
it was written of, else MAILBOX-HEADER-IDENTITY), with MESSAGE also the
identity EARLIER gives it, the message as the reader wrote it up to version 3
\(ITEM-EARLIER-EML, MAILBOX-HEADER-IDENTITY), the address an mbox file names it
by, how it links to its conversation (MAILBOX-THREAD-OF) and its
fields' names; as pieces, the text a search of the list looks through in it
\(MAILBOX-SEARCH-TEXT), its fields (MAILBOX-MESSAGE-FIELDS, with MSG, the
octets of the same message as an Outlook item, or NIL) and the message read
\(MIME-MAIL, with what MSG says of itself) as MAIL-DATA-WRITE writes it. A
message larger than *OUTLOOK-LARGEST-FILE* is read for its headers alone, and
not as a message, as is one whose JSON would pass *MAIL-DATA-MESSAGE-MOST*.
The mailbox's reader does this, shut in, as it writes each message. Returns
how many octets were written."
  (let* ((large (> (length eml) *outlook-largest-file*))
         (part (mime-read eml :end (if large (min (length eml) 65536) (length eml))))
         (earlier (and message (if (eq earlier eml)
                                   part
                                   (mime-read earlier :end (if large (min (length earlier) 65536) (length earlier))))))
         (leaves (mime-leaves part))
         (body (mime-body-part leaves))
         (fields (mailbox-message-fields part msg)))
    (flet ((header (name)
             (let ((value (mime-header part name)))
               (and value (values (mail-data-cut (one-line (mime-decode-words value)) *mail-data-field-most*))))))
      (write-mail-data
       (mail-data-path path)
       (lambda (piece place)
         (multiple-value-bind (text whole) (mailbox-search-text part)
           (json-object "sent" (mail-date-time (mime-header part "date")) "from" (header "from")
                        "subject" (header "subject")
                        "attachments" (count-if (lambda (leaf) (mime-attachment-p leaf body)) leaves)
                        "whole" (mail-data-flag (and whole (not large)))
                        "identity" (if message
                                       (mailbox-message-identity message folder)
                                       (mailbox-header-identity part folder))
                        "earlier" (if earlier (mailbox-header-identity earlier folder :earlier t) :omit)
                        "envelope" (let ((address (mail-address-in (or (mime-header part "return-path")
                                                                       (mime-header part "from") ""))))
                                     (and address (<= (length address) *mailbox-id-most*) address))
                        "thread" (mailbox-thread-data (mailbox-thread-of part fields))
                        "fields" (let ((seen (make-hash-table :test 'equal)))
                                   (coerce (loop for (name) in fields
                                                 while (< (hash-table-count seen) *mailbox-field-names-most*)
                                                 when (and (not (gethash name seen)) (mailbox-field-name-p name))
                                                   do (setf (gethash name seen) t)
                                                   and collect name)
                                           'vector))
                        "text" (funcall piece (string-octets text))
                        "fields-text" (funcall piece (string-octets (mailbox-fields-text fields)))
                        "mail" (and (not large)
                                    (let ((mail (mime-mail part :own t))
                                          (before (funcall place)))
                                      (when msg (mail-with-item mail msg))
                                      (let ((octets (string-octets (json-write (mail-data-write mail piece)))))
                                        (if (<= (length octets) *mail-data-message-most*)
                                            (funcall piece octets)
                                            (progn (funcall place before) nil))))))))))))

(defun mailbox-write-item (file directory relative number nid record-key)
  "Read the message NID of the mailbox FILE (a PST-FILE) and write it into
DIRECTORY at RELATIVE, its folder's path from there, as the files ITEM-FILES
makes of it, numbered NUMBER, its entry identifier made of the mailbox's
RECORD-KEY, and beside a message all the editor shows of it
\(MAILBOX-WRITE-MESSAGE-DATA). A message that cannot be read or written, for
whatever reason, memory or the drive running out among them, is written as
NUMBER.unreadable, saying why, beside what was written of it. Returns how
many files were written, the one beside a message for the editor not
counted, and how many octets."
  (let ((made 0) (written 0))
    (flet ((put (name octets)
             (write-new-file (path-join directory (concatenate 'string relative name)) octets)
             (incf made)
             (incf written (length octets))))
      (handler-case
          (let* ((notes (list '()))
                 (message (let ((*pst-notes* notes)) (pst-read-message file nid)))
                 (said (pst-notes-said notes))
                 (files (item-files message nid number said :record-key record-key))
                 (eml (cdr (assoc (format nil "~d.eml" number) files :test #'string=))))
            (loop for (name . octets) in files do (put name octets))
            (when eml
              (incf written (mailbox-write-message-data
                             (path-join directory (format nil "~a~d.eml" relative number)) eml
                             (cdr (assoc (format nil "~d.msg" number) files :test #'string=))
                             (string-right-trim "/" relative)
                             :message message :earlier (item-earlier-eml message eml said)))))
        (serious-condition (condition)
          (handler-case
              (put (format nil "~d.unreadable" number)
                   (string-octets (format nil "Message ~x of the mailbox could not be ~:[written~;read~]: ~a~%"
                                          nid (typep condition 'pst-unreadable)
                                          (handler-case (princ-to-string condition)
                                            (serious-condition () "an error that cannot be told")))))
            (serious-condition () nil)))))
    (values made written)))

(defun mailbox-write-folder (directory relative names)
  "Make the directory of a folder written of a mailbox, RELATIVE from
DIRECTORY, with *MAILBOX-PATH-FILE* holding NAMES, its path whole, when they
are given."
  (ensure-directories (path-join directory relative))
  (when names
    (write-new-file (path-join directory (concatenate 'string relative *mailbox-path-file*))
                    (string-octets (format nil "~{~a~^/~}" names)))))

(defun mailbox-reader-memory ()
  "The octets of memory the mailbox's reader shut in may take: 1 gibibyte
\(GiB) and three times *OUTLOOK-LARGEST-FILE*."
  (+ (expt 2 30) (* 3 *outlook-largest-file*)))

(defun mailbox-message-budget (memory)
  "The most octets a message is read with by the reader shut in
with MEMORY octets (*PST-MESSAGE-BUDGET*): an eighth of the heap it has
\(SANDBOX-CALL-HEAP), and never more than *OUTLOOK-LARGEST-FILE*; so that a
message stops at its budget, keeping what was read of it, before writing it
out runs memory out."
  (min *outlook-largest-file* (floor (sandbox-call-heap memory) 8)))

(defun drive-full-watch (directory)
  "A function of how many files have been written into DIRECTORY, true when the
drive holding it has less than 1 gibibyte (GiB) free: it looks at the drive the
first time and again each time 64 files or more have been written since."
  (let ((checked nil))
    (lambda (files)
      (when (or (null checked) (>= files (+ checked 64)))
        (setf checked files)
        (let ((free (ignore-errors (free-octets directory))))
          (and free (< free (expt 2 30))))))))

(defun mailbox-read-shut-in (inputs directory &key deleted seconds space largest-file nesting budget)
  "Read the mailbox, the first of INPUTS, and write each item of each folder
holding any (PST-LISTED-FOLDERS, deleted items as DELETED says) into
DIRECTORY, a directory for each folder (MAILBOX-WRITE-FOLDER,
MAILBOX-WRITE-ITEM), what was read reported as it goes, a list of the items
read, those to read, and the files and octets written. Run shut in by
MAILBOX-READ-PST, never in the editor, with the settings it is given:
LARGEST-FILE for *OUTLOOK-LARGEST-FILE*, NESTING for *OUTLOOK-NESTING-LIMIT*,
BUDGET for *PST-MESSAGE-BUDGET*.
It stops after SECONDS, once it has written more than SPACE octets, or when
the drive has less than 1 gibibyte (GiB) free. A folder whose directory cannot
be made is passed over, its messages with it, and said among the problems.
Returns a list of how it went, \"done\", \"timeout\" or \"full\"; what was
found wrong in the mailbox, a list of words; and how many files of items it
wrote, those whose names begin with a full stop not counted. Or
\"unreadable\" and why, when the mailbox cannot be read at all, or \"failed\"
and why, when reading it failed part way; with the files written by then."
  (let ((*outlook-largest-file* largest-file)
        (*outlook-nesting-limit* nesting)
        (*pst-message-budget* budget)
        (deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second)))
        (read 0) (files 0) (octets 0) (problems '())
        (drive-full (drive-full-watch directory)))
    (flet ((words (condition)
             (handler-case (princ-to-string condition)
               (serious-condition () "an error that cannot be told"))))
      (handler-case
          (with-pst-file (file (first inputs))
            (multiple-value-bind (folders cut) (pst-listed-folders file :deleted deleted)
              (let ((record-key (nth-value 1 (pst-store file)))
                    (total (reduce #'+ folders :key (lambda (folder) (length (cdr folder))))))
                (flet ((ended (how)
                         (return-from mailbox-read-shut-in
                           (list how (append (reverse (pst-file-problems file)) (reverse problems)) files))))
                  (loop for (names . nids) in folders
                        for relative = (format nil "~{~a/~}" names)
                        for made = (handler-case
                                       (progn (mailbox-write-folder directory relative
                                                                    (cdr (assoc names cut :test #'equal)))
                                              t)
                                     (serious-condition (condition)
                                       (push (format nil "folder ~a could not be written, nor its ~:d messages: ~a"
                                                     relative (length nids) (words condition))
                                             problems)
                                       (incf read (length nids))
                                       nil))
                        when made
                          do (loop for nid in nids for number from 1
                                   do (when (> (get-internal-real-time) deadline) (ended "timeout"))
                                      (when (or (> octets space) (funcall drive-full files))
                                        (ended "full"))
                                      (multiple-value-bind (made written)
                                          (mailbox-write-item file directory relative number nid record-key)
                                        (incf read)
                                        (incf files made)
                                        (incf octets written))
                                      (sandbox-call-report (list read total files octets))))
                  (ended "done")))))
        (pst-unreadable (condition) (list "unreadable" (words condition) files))
        (serious-condition (condition) (list "failed" (words condition) files))))))

(defun mailbox-read-pst (job fd)
  "Have the mailbox open as FD, JOB's, read and each of its items
written into JOB's directory by the package's reader shut in
\(MAILBOX-READ-SHUT-IN, through SANDBOX-CALL): it reads that very file, read
only, whatever is put at its path meanwhile, and writes in JOB's directory alone;
the editor never reads the mailbox itself, only the files written. It stops
when JOB is asked to, after *OUTLOOK-MAILBOX-SECONDS*, once it has written
more than *OUTLOOK-MAILBOX-SPACE*, or when the drive has less than 1 gibibyte
\(GiB) free, what it wrote by then listed. Returns four values: how it went,
:DONE, :TIMEOUT, :FULL, or :STOPPED when the reader failed, ran out of memory
or wrote more than may be looked through; what was found wrong in the
mailbox, a list of words; how many files the reader said it wrote, or NIL;
and for :STOPPED, why, in words. A mailbox that cannot be read at all, one
that changed while it was read, or no sandbox to read it in, is an error
saying why."
  (multiple-value-bind (result failure outcome)
      (sandbox-call 'mailbox-read-shut-in (list fd) (mailbox-job-directory job)
                    :arguments (list :deleted *outlook-include-deleted* :seconds *outlook-mailbox-seconds*
                                     :space *outlook-mailbox-space* :largest-file *outlook-largest-file*
                                     :nesting *outlook-nesting-limit*
                                     :budget (mailbox-message-budget (mailbox-reader-memory)))
                    :seconds (+ *outlook-mailbox-seconds* 60)
                    :memory (mailbox-reader-memory)
                    :file-limit (* 2 *outlook-largest-file*)
                    :label "Reading the mailbox"
                    :progress (lambda (counts)
                                (when (and (vectorp counts) (= 4 (length counts)) (every #'integerp counts))
                                  (setf (mailbox-job-items-read job) (aref counts 0)
                                        (mailbox-job-reading job) (aref counts 1)
                                        (mailbox-job-files job) (aref counts 2)
                                        (mailbox-job-octets job) (aref counts 3)))))
    (job-check-stop)
    (let* ((shaped (and (vectorp result) (= 3 (length result)) (stringp (aref result 0))
                        (integerp (aref result 2))))
           (how (and shaped (aref result 0)))
           ;; no problems at all is an empty list, which JSON gives back as null
           (said (and shaped (if (eq (aref result 1) :null) #() (aref result 1))))
           (files (and shaped (aref result 2))))
      (cond ((member outcome '(:timeout :full)) (values outcome '() nil nil))
            ((member outcome '(:failed :memory :too-much)) (values :stopped '() nil failure))
            ((not (eq outcome :done)) (error "~a" failure))
            ((equal how "unreadable") (error "The mailbox could not be read: ~a" said))
            ((and (equal how "failed") (stringp said))
             (values :stopped '() files (format nil "Reading the mailbox failed: ~a" said)))
            ((and (member how '("done" "timeout" "full") :test #'equal) (vectorp said) (every #'stringp said))
             (values (intern (string-upcase how) :keyword) (coerce said 'list) files nil))
            (t (error "The mailbox's reader said what it did in words it does not use"))))))

(defun mailbox-sum (job fd path)
  "Sum the mailbox open as FD, PATH's, JOB's, with SHA-256, as its labels are
kept by (MAILBOX-READ-LABELS) and what was written of it is found again in
the cache (MAILBOX-CACHE-KEY), its access time left as it was; NIL when it
cannot be read, and stopped when JOB is asked to stop. A mailbox summed
earlier this session and unchanged since is not read again (KNOWN-FILE-SHA256)."
  (let ((stamp (fd-stamp fd path)))
    (or (known-file-sha256 stamp)
        (progn
          (setf (mailbox-job-summed job) (list 0))
          (unwind-protect (fd-sha256 fd path :cancel (job-cancel job) :done (mailbox-job-summed job))
            (setf (mailbox-job-summed job) nil)
            (job-check-stop))))))

(defun mailbox-take-entry (job entry)
  "Have JOB list from ENTRY, an entry of the cache: the mailbox's items, and
what the editor shows of each, in its mail/. They are written once, by the
mailbox's reader for the listing that made the entry, before it is noted as
whole; a later listing, in this session or another, only reads them
\(MAILBOX-ITEM-OF), so that no listing changes what another is reading."
  (let ((messages (path-join entry "mail/")))
    (ensure-directories messages)
    (setf (mailbox-job-directory job) messages)))

(defun mailbox-hold-copy (job origin)
  "Have the list of JOB's mailbox, a copy Tuatara read from ORIGIN on another
machine, use the copy's entry of the cache while it is open, so that it is not
cleared while it is read or the list shows it; refused when the copy is
gone or is no longer as read (REMOTE-COPY-ORIGIN)."
  (unless (and (find-cache-entry "remote" origin :user (job-buffer job))
               (equal origin (remote-copy-origin (mailbox-job-path job))))
    (mailbox-copy-gone origin)))

(defun mailbox-copy-gone (origin)
  "Refuse to go on with a mailbox whose copy from ORIGIN, on another machine,
is gone or no longer as read."
  (error "The copy of the mailbox read from ~a is gone or changed" origin))

(defun mailbox-read-afresh (job origin fd)
  "Have JOB's mailbox, open as FD, read and its items written into JOB's
directory (MAILBOX-READ-PST), what was found wrong in it noted, and say how
it went: :DONE when all was read. The file read is the one summed, checked
just before and after to be as it was then: by its stamp, and a mailbox from
another machine (ORIGIN, its name there, the mailbox the copy Tuatara read)
by its copy too (REMOTE-COPY-ORIGIN). Where the reader stopped short, what
it wrote by then is listed and the notes say why."
  (let ((path (mailbox-job-path job)))
    (flet ((check (words)
             (when (and origin (not (equal origin (remote-copy-origin path))))
               (if words (error "The copy of the mailbox changed while it was read") (mailbox-copy-gone origin)))
             (unless (equalp (mailbox-job-stamp job) (fd-stamp fd path))
               (error "The mailbox changed ~:[since it was summed~;while it was read~]" words))))
      (multiple-value-bind (outcome problems files why)
          (progn (check nil)
                 (multiple-value-prog1 (mailbox-read-pst job fd)
                   (check t)))
        (setf (mailbox-job-written job) files)
        (case outcome
          (:timeout (push (format nil "Reading was stopped after ~:d seconds (*outlook-mailbox-seconds*): ~
                                       what was read by then is listed"
                                  *outlook-mailbox-seconds*)
                          (mailbox-job-notes job)))
          (:full (push (format nil "Reading was stopped once ~a were written (*outlook-mailbox-space*), or the drive ~
                                    of the cache directory had less than 1 GiB free: what was read by then is listed"
                               (octets-words (mailbox-job-octets job)))
                       (mailbox-job-notes job)))
          (:stopped (push (format nil "Reading stopped after ~:d of ~:d items: ~a. What was written by then is listed"
                                  (mailbox-job-items-read job) (or (mailbox-job-reading job) 0) why)
                          (mailbox-job-notes job))))
        (when problems
          (push (format nil "Found wrong in the mailbox, which was read as far as it could be: ~{~a~^; ~}" problems)
                (mailbox-job-notes job)))
        outcome))))

(defun mailbox-work (job)
  "What a job reading a mailbox does: the mailbox opened once, a link at its
path refused, and found to be the file its visit judged (MAILBOX-JOB-SEEN);
summed through that descriptor (MAILBOX-SUM); what was written of it before,
kept in the cache, listed when it is there (FIND-CACHE-ENTRY); else that
very file read and its items written afresh into a new entry of the cache
\(MAILBOX-READ-AFRESH), noted as whole once all are. Each is then read for
the list (MAILBOX-LIST). The entry notes where its mailbox was last read
from, the path it is listed from now when it was kept from another."
  (let* ((path (mailbox-job-path job))
         (buffer (job-buffer job))
         (origin (remote-copy-origin path)))
    (when origin
      (mailbox-hold-copy job origin))
    ;; refused when another file was put in its place since its visit judged it
    (call-with-file
     path
     (lambda (fd name size)
       (declare (ignore name size))
       (setf (mailbox-job-stamp job) (fd-stamp fd path)
             (mailbox-job-size job) (stamp-size (mailbox-job-stamp job))
             (mailbox-job-sum job) (or (mailbox-sum job fd path) (error "The mailbox could not be read")))
       (let* ((key (mailbox-cache-key (mailbox-job-sum job)))
              ;; where it was read from last, when what was written of it is whole
              (read-from (mailbox-listed-origin (nth-value 1 (find-cache-entry "mailbox" key))))
              (kept (and read-from (find-cache-entry "mailbox" key :user buffer))))
         (if kept
             (progn (mailbox-take-entry job kept)
                    ;; the same mailbox, by its sum, now read from here: the place the label manager opens it from
                    (unless (equal read-from (or origin path))
                      (note-cache-entry kept :facts (format nil "listed ~a" (or origin path))))
                    (push "Listed from what was written when the mailbox was last read, kept in the cache"
                          (mailbox-job-notes job))
                    (mailbox-list job))
             (let ((entry (make-cache-entry "mailbox" key (native-file-name (or origin path)) :user buffer)))
               (mailbox-take-entry job entry)
               (let ((outcome (mailbox-read-afresh job origin fd)))
                 (mailbox-list job)
                 (when (eq outcome :done)
                   (note-cache-entry entry :facts (format nil "listed ~a" (or origin path)))))))))
     :follow nil :same-as (mailbox-job-seen job))))

(defun mailbox-listed-files (files)
  "Those of FILES, a folder's as MAILBOX-FOLDERS gives them, that are items of
the mailbox, each (NAME . MSG): MSG the name of the same item written as an
Outlook item beside it, or NIL. An Outlook item beside a file of the same
number that is the item's own (.eml, .vcf or .ics) is not an item of its own."
  (let ((names (make-hash-table :test 'equal)) (own '("eml" "vcf" "ics")))
    (dolist (file files) (setf (gethash (car file) names) t))
    (flet ((beside (name types)
             (loop for type in types for other = (format nil "~a.~a" (native-file-stem name) type)
                   when (gethash other names) return other)))
      (loop for (name) in files
            for type = (native-file-type name)
            unless (and (string-equal type "msg") (beside name own))
              collect (cons name (and (member type own :test #'equalp) (beside name '("msg"))))))))

(defun mailbox-folder-path (directory relative)
  "The path of the folder written at RELATIVE in DIRECTORY, as its list shows
it: what its *MAILBOX-PATH-FILE* holds, the path whole, when it has one, else
RELATIVE without its last /."
  (let* ((file (path-join directory (concatenate 'string relative *mailbox-path-file*)))
         (whole (and (eq (path-kind file :follow nil) :regular)
                     (ignore-errors (file-text file :limit 65536)))))
    (if (and whole (plusp (length whole))) whole (string-right-trim "/" relative))))

(defun mailbox-list (job)
  "Read each item written in JOB's directory for the list (MAILBOX-ITEM-OF,
MAILBOX-LISTED-FILES), the folders in order, counting them as they are read;
JOB's FOLDERS then hold them, its THREADS the tables of their links
\(MAILBOX-THREAD-TABLES), and its LABELS the labels kept for the mailbox when
its sum was made (MAILBOX-READ-LABELS), those kept by the identities its
messages had before carried over to their identities now and the journal
told so (MAILBOX-CARRY-LABELS)."
  (setf (mailbox-job-labels-directory job) (abbreviated-path (mailbox-label-directory)))
  (let* ((directory (mailbox-job-directory job))
         (folders (multiple-value-bind (written more) (mailbox-folders directory :limit *outlook-mailbox-most-files*)
                    (when more
                      (push (format nil
                                    "Only the first ~:d files written are listed (*outlook-mailbox-most-files*)"
                                    *outlook-mailbox-most-files*)
                            (mailbox-job-notes job)))
                    (let ((found (reduce #'+ written :key (lambda (folder) (length (cdr folder)))))
                          (said (mailbox-job-written job)))
                      (when (and said (not more) (/= said found))
                        (push (format nil "The reader wrote ~:d files, but ~:d are there to be listed" said found)
                              (mailbox-job-notes job))))
                    (loop for (relative . files) in written
                          for listed = (mailbox-listed-files files)
                          when listed collect (cons relative listed)))))
    (setf (mailbox-job-total job) (reduce #'+ folders :key (lambda (f) (length (cdr f)))))
    (let ((room (cons *mailbox-listed-field-names-most* (expt 2 20))))
      (flet ((item-of (relative name msg)
               (job-check-stop)
               (incf (mailbox-job-listed job))
               (let* ((msg (and msg (path-join directory (concatenate 'string relative msg))))
                      (item (mailbox-item-of (path-join directory (concatenate 'string relative name)) name
                                             :field-names (mailbox-job-field-names job) :room room)))
                 (setf (mailbox-item-msg item) msg)
                 item)))
        (setf (mailbox-job-folders job)
              (loop for (relative . files) in folders
                    collect (cons (mailbox-folder-path directory relative)
                                  (loop for (name . msg) in files collect (item-of relative name msg))))
              (mailbox-job-threads job) (mailbox-thread-tables (mailbox-job-folders job))
              (mailbox-job-labels-name job) (and (mailbox-job-sum job) (mailbox-labels-name (mailbox-job-sum job)))))
      (when (minusp (car room))
        (push (format nil "Only the first ~:d names of fields found, in 1 MiB, are offered to the filters ~
                           (*mailbox-listed-field-names-most*)"
                      (hash-table-count (mailbox-job-field-names job)))
              (mailbox-job-notes job))))
    (mailbox-number-identities (mailbox-job-folders job))
    (when (mailbox-job-labels-name job)
      (multiple-value-bind (table meta kept source bad note)
          (mailbox-read-labels (mailbox-job-labels-name job) (mailbox-job-path job) (mailbox-job-sum job))
        (setf (mailbox-job-labels job) table (mailbox-job-labels-source job) source)
        (let ((carried (mailbox-carry-labels (mailbox-job-folders job) table)))
          (when (and carried kept)
            (mailbox-journal-add job carried (lambda (lines) (mailbox-labels-carried-still-p carried lines)))))
        (when (eq source :beside)
          (push (format nil "Labels read from ~a beside the mailbox, read only~[~:;; ~:*~:d line~:p passed over~]"
                        (native-file-name (mailbox-beside-path (mailbox-job-path job))) bad)
                (mailbox-job-notes job)))
        (when note (push note (mailbox-job-notes job)))
        (when kept (mailbox-note-mailbox job meta))))))

(defparameter *mailbox-columns*
  '((" " :width 1) ("Sent" :width 16) ("From" :width 30) ("Att" :width 3 :right t) ("Subject"))
  "The columns of a mailbox's list, as TABLE-HEADING-PIECES takes them: the
mark (>), when it was sent, whom from, its attachments and its subject.")

(defparameter *mailbox-labels-column* '("Labels" :width 20)
  "The column of a mailbox's list showing each message's labels, before its
subject, while any message of the mailbox carries one.")

(defun mailbox-folder-title (folder)
  "What a mailbox's list calls FOLDER, the path it was written at."
  (if (plusp (length folder)) (one-line folder) "(the mailbox itself)"))

(defun mailbox-cells (item mark labels)
  "The cells of the line of ITEM, marked MARK, in a mailbox's list: its mark,
when it was sent, whom from, its attachments, its LABELS, a list, unless that
is :NONE, and its subject."
  (append (list (list-mark-sign mark)
                (cons (or (short-time-words (mailbox-item-sent item)) "") :list-date)
                (or (mailbox-item-from item) "")
                (if (plusp (mailbox-item-attachments item)) (princ-to-string (mailbox-item-attachments item)) ""))
          (and (listp labels) (list (cons (format nil "~{~a~^, ~}" labels) :list-label)))
          (list (cons (mailbox-item-name item) (list-mark-face mark)))))

(defun mailbox-filled-words (text &key keys)
  "TEXT with its words filled into lines no longer than *HELP-COLUMN*
\(WRITE-FILLED), so that a mailbox's words above its list read whole in a
window of any width. Key marks in TEXT are written as their codes, as TEXT
comes from the mailbox, unless KEYS is true, for the package's own words
with the keys of its commands (SUBSTITUTE-COMMAND-KEYS)."
  (with-output-to-string (out)
    (write-filled out "" text :keys keys)))

(defun mailbox-render (buffer job &optional (point :first))
  "Fill BUFFER, a mailbox's list, with what JOB read: a line on the mailbox,
then each folder, a section that folds, and its items, their marks kept
\(SECTIONED-PIECES); point on the first item, or with POINT :keep where it
was. Its searches narrow it, matching each message's headers and contents
\(MAILBOX-ITEM-SEARCH-TEXT), the folders' lines kept over the items shown."
  (let* ((folders (mailbox-job-folders job))
         (labelled (and (mailbox-job-labels job) (plusp (hash-table-count (mailbox-job-labels job)))))
         (count (reduce #'+ folders :key (lambda (f) (length (cdr f)))))
         (intro (list (cons (format nil
                                    "Outlook mailbox ~a, ~a: ~:d item~:p in ~:d folder~:p~
                                     ~:[~;, deleted items included~]~%"
                                    (native-file-name (mailbox-job-path job))
                                    (octets-words (mailbox-job-size job))
                                    count (length folders) *outlook-include-deleted*)
                            :heading)
                      (format nil
                              "~a~%"
                              (mailbox-filled-words
                               (substitute-command-keys
                                (format nil
                                        "\\<outlook-mailbox-mode>\\`RET' or \\`l' opens the item on the line, ~
                                         a folder's line folds; ~
                                         \\<outlook-view-mode>\\[outlook-view-pages] in a message shows it as ~
                                         it looks, \\[quit-window] comes back; ~
                                         \\<outlook-mailbox-mode>\\[regex-search-forward] narrows the list to ~
                                         the items whose headers or contents match; \\[list-mark-entry] marks, ~
                                         \\[outlook-export] copies out."))
                               :keys t))
                      (format nil "~a~%"
                              (mailbox-filled-words
                               (format nil "~a." (mailbox-labels-place-words (mailbox-job-labels-directory job)))
                               :keys t))))
         (partial (loop for (nil . items) in folders sum (count-if-not #'mailbox-item-whole items)))
         (notes (loop for note in (append (reverse (mailbox-job-notes job))
                                          (and (plusp partial)
                                               (list (format nil
                                                             "~:d message~:p too large to be searched whole: ~
                                                              only the first ~:d characters, or the headers of one ~
                                                              larger than ~a, are searched ~
                                                              (*outlook-search-text-limit*, *outlook-largest-file*)"
                                                             partial
                                                             *outlook-search-text-limit*
                                                             (octets-words *outlook-largest-file*)))))
                      collect (cons (format nil "~a~%" (mailbox-filled-words note)) :warning))))
    (set-search-filtering buffer :text (lambda (entry where) (mailbox-item-part-text job (entry-member entry) where))
                                 :nouns "items" :searches t
                                 :parts (mailbox-field-names (mailbox-job-field-names job))
                                 :light-part #'mailbox-light-field)
    (setf (buffer-local buffer 'mailbox-job) job)
    (let* ((before (append intro notes (list (string #\Newline))))
           (first-line (+ 2 (count #\Newline (pieces-text before)))))
      (render-table-list
       buffer (if labelled (append (butlast *mailbox-columns*) (list *mailbox-labels-column*) (last *mailbox-columns*))
                  *mailbox-columns*)
       folders
       (lambda (item mark folder)
         (declare (ignore folder))
         (mailbox-cells item mark (if labelled (mailbox-item-labels job item) :none)))
       :sections t :section-title #'mailbox-folder-title :keep-marks nil
       :before before
       ;; point on the first item, under its folder's line
       :point (if (eq point :first) (+ first-line (if (some #'cdr folders) 1 0)) point)
       :refill (lambda (buffer) (mailbox-render buffer job :keep))))))

(defun mailbox-item-part-text (job item part)
  "What a filter of the list of the mailbox JOB read looks through in ITEM, a
message, for PART: with PART NIL its headers and contents
\(MAILBOX-ITEM-SEARCH-TEXT); with your label, its labels, each on a line; with the
name of another field, that field's values, each on a line
\(MAILBOX-ITEM-FIELD-TEXT). NIL for a message without that part."
  (cond ((null part) (mailbox-item-search-text item))
        ((string= part "your label")
         (let ((labels (and (mailbox-item-p item) (mailbox-item-labels job item))))
           (and labels (format nil "~{~a~^~%~}" labels))))
        (t (mailbox-item-field-text item part))))

(defmethod job-take-in ((job mailbox-job))
  "List what the mailbox held, or say why it could not be read. Labels forgotten
while it was read are not shown."
  (mailbox-drop-forgotten-labels job)
  (show-reading-result job (mailbox-job-path job) (lambda (buffer) (mailbox-render buffer job))))

(defun mailbox-buffer (native)
  "The buffer listing the mailbox at NATIVE: the one there is, else a new one.
The mailbox is read for it in the background (MAILBOX-WORK). The messages
written of it, and the text searched in each, are kept for you alone in an
entry of the cache in mailboxes/ of the cache directory, used by the list while
it is open and kept after to list the mailbox again (*CACHE-KEEP*). Its
searches narrow it once it is listed (MAILBOX-RENDER)."
  (let ((name (native-file-name native)))
    (reading-buffer '*mailboxes* (lambda (b) (buffer-local b 'mailbox-path)) native
                    (format nil "~a (mailbox)" name)
                    (format nil "Reading ~a...~%" name)
                    'outlook-mailbox-mode
                    (lambda (buffer)
                      (setf (buffer-local buffer 'mailbox-path) native
                            (list-preview-p buffer) *outlook-preview*)
                      (let ((job (make-mailbox-job buffer native nil)))
                        (setf (mailbox-job-seen job) (file-view-stamp))
                        (start-job-thread job #'mailbox-work :name "tuatara mailbox"))))))

(defun mailbox-visit (path show)
  "Show an Outlook mailbox visited at PATH (a .pst or .ost, by its contents)
as the list of what it holds (MAILBOX-BUFFER), with SHOW, a function of the
buffer. Returns the buffer, or NIL for a file of another kind."
  (let ((native (file-view-path path)))
    (when (and native (eq :pst (nth-value 1 (file-kind native))))
      (file-view-show native (remove-if-not #'live-buffer-p *mailboxes*) (lambda (b) (buffer-local b 'mailbox-path))
                      (lambda () (mailbox-buffer native)) show))))

(define-command outlook-back-to-directory (:cursors :once)
  "Close the list of the mailbox, after asking, and list its directory with rimu,
point on the mailbox: the messages written of it stay in the cache, as
when it is closed any other way, until unused for *CACHE-KEEP*."
  (let* ((buffer (current-buffer))
         (path (buffer-local buffer 'mailbox-path)))
    (when (and path (y-or-n-p* (format nil "Close ~a and go back to its directory in rimu?" (buffer-name buffer))))
      (rimu-show-file path)
      (kill-buffer buffer))))

(defmethod list-entry-noun ((mode outlook-mailbox-mode))
  "A message of a mailbox, as the list's words for what is marked and acted
on call it: 3 messages marked."
  "message")

(defun mailbox-message-view (list item &key preview)
  "The buffer showing ITEM, a message of the mailbox listed in LIST, read only
and in the background from what the mailbox's reader wrote of it, never
parsed here, nothing in it run and nothing it points to fetched, the
matches of the filters narrowing the list lit in it. With PREVIEW, the one of
its own for the preview beside the list; else at its end the attachments of
the earlier messages of its conversation the mailbox holds
\(MAILBOX-EARLIER-ITEMS), found by the reading job."
  (let* ((job (buffer-local list 'mailbox-job))
         (tables (and (not preview) job (mailbox-job-threads job)))
         (view (mail-view-buffer (mailbox-item-path item)
                                 :safe t :name (mailbox-item-subject item) :preview preview :own t
                                 :earlier (and tables
                                               (lambda ()
                                                 (loop for (earlier . how) in (mailbox-earlier-items tables item)
                                                       collect (cons (mailbox-item-path earlier)
                                                                     (mailbox-earlier-words earlier how))))))))
    (light-search-filters list view)
    view))

(defmethod visit-entry ((mode outlook-mailbox-mode) list item other)
  "Open ITEM of the mailbox listed in LIST: a message as one (MAILBOX-MESSAGE-VIEW);
a contact or an appointment as its text, safely; with OTHER in another
window, the list staying where it is."
  (let ((show (if other (lambda (buffer) (pop-to-buffer buffer :other t)) (lambda (buffer) (show-buffer buffer)))))
    (if (mailbox-item-message item)
        (funcall show (mailbox-message-view list item))
        (visit-path (mailbox-item-path item) :safe t :show show))))

(defmethod preview-entry ((mode outlook-mailbox-mode) list item)
  "ITEM of the mailbox listed in LIST, beside the list: a message in a buffer
of its own for the preview (MAILBOX-MESSAGE-VIEW); a contact or an
appointment said to be one."
  (if (mailbox-item-message item)
      (values (mailbox-message-view list item :preview t) t)
      (values (side-preview-note (native-file-name (mailbox-item-path item))
                                 (substitute-command-keys
                                  (concatenate 'string "A contact or an appointment: "
                                               "\\<outlook-mailbox-mode>\\[list-visit] opens it as its text.")))
              t)))

(defmethod entry-preview-width ((mode outlook-mailbox-mode) list)
  "The columns of a mailbox's list, a subject's first words among them."
  (declare (ignore list))
  80)

;;; Copied out

(defun mailbox-export-name (item type)
  "The name a copy of ITEM, a message, takes copied out as TYPE (\"eml\" or
\"msg\"): when it was sent and its subject, a / or \\ in it made -, as a
file's name may hold them (ATTACHMENT-FILE-NAME), else the number it was
written under, cut to the 255 octets a name may take (FIT-NAME). Any other item
keeps its own name, its ending .msg when it is copied out as an Outlook item."
  (if (mailbox-item-message item)
      (let ((subject (mailbox-item-subject item)) (sent (mailbox-item-sent item)))
        (fit-name (format nil "~a.~a"
                          (attachment-file-name (substitute-if #\- (lambda (c) (find c "/\\"))
                                                               (format nil "~@[~a ~]~@[~a~]"
                                                                       (and sent (format-time "%F %H%M" sent))
                                                                       subject))
                                                (native-file-stem (mailbox-item-path item)))
                          type)))
      (native-file-name (or (and (string= type "msg") (mailbox-item-msg item)) (mailbox-item-path item)))))

(define-record (mailbox-export-job (:include job)
                               (:constructor make-mailbox-export-job
                                   (buffer items directory type &optional name folders root))
                               (:copier nil))
  "ITEMS of the mailbox listed in BUFFER being copied out into DIRECTORY as
TYPE (\"eml\" or \"msg\", a file each, or \"mbox\" or \"pst\", all in
one file called NAME), a job: COPIED of them so far, and NOT-COPIED, those
that could not be, each (ITEM . WHY). WRITTEN is the mbox or pst file once
made. FOLDERS, for a pst file, is the folders the items go in, each (NAMES
. ITEMS) as WRITE-PST takes them, and ROOT the directory the mailbox was read
into, which holds the items' files."
  (items nil :documentation "The items of the mailbox listed in the buffer that MAILBOX-EXPORT-JOB copies out.")
  (directory nil :documentation "The directory the items are copied into.")
  (type nil
        :documentation "What the items are copied as: \"eml\" or \"msg\", a file each, or \"mbox\" or \"pst\", all in
one file.")
  (name nil :documentation "The name of the one file for \"mbox\" or \"pst\".")
  (folders nil
           :documentation "For a pst file, the folders the items go in, each (NAMES . ITEMS) as WRITE-PST takes them.")
  (root nil :documentation "For a pst file, the directory the mailbox was read into, which holds the items' files.")
  (copied 0 :documentation "How many items have been copied so far.")
  (not-copied '() :documentation "The items that could not be copied, each (ITEM . WHY).")
  (written nil :documentation "The mbox or pst file once made.")
  (names-left-out 0
                  :documentation "For a pst file, how many named properties were left out, the mailbox's numbers for
them all given (WRITE-PST)."))

(define-job-words mailbox-export-job
  :doing "Copying messages out"
  :description (format nil "Copying ~:d message~:p out of a mailbox into ~a~:[ as .~a~;~*~]"
                       (length (mailbox-export-job-items job))
                       (or (and (mailbox-export-job-name job)
                                (path-join (mailbox-export-job-directory job) (mailbox-export-job-name job)))
                           (mailbox-export-job-directory job))
                       (mailbox-export-job-name job) (mailbox-export-job-type job))
  :verb "copy the messages out"
  :left-words (format nil "~:d copied" (mailbox-export-job-copied job)))

(defmethod job-percent ((job mailbox-export-job))
  "How many of the messages have been copied out, in per cent."
  (running-percent (+ (mailbox-export-job-copied job) (length (mailbox-export-job-not-copied job)))
                   (max 1 (length (mailbox-export-job-items job)))))

(defun mbox-from-line (address sent)
  "The line an mbox file writes before a message sent at SENT, a universal
time or NIL: From, ADDRESS, the one it came back to or came from as its
Return-Path or From header gives it (MAIL-ADDRESS-IN), MAILER-DAEMON for NIL,
and the date in universal time as asctime writes it, then a line feed."
  (format nil "From ~a ~a~%" (or address "MAILER-DAEMON") (format-time "%a %b %e %T %Y" (or sent 0) :utc t)))

(defun mbox-write-message (fd path octets)
  "Write OCTETS, a message, to the mbox file open as FD at PATH as mboxrd
does: each line that begins with From and a space after any number of >
written with one > more, a line feed added at the end when it has none, and
an empty line after it."
  (let ((run 0) (length (length octets)))
    (loop with start = 0
          while (< start length)
          do (let ((text (or (position 62 octets :start start :test-not #'eql) length))
                   (end (let ((lf (position 10 octets :start start))) (if lf (1+ lf) length))))
               (when (and (< text end) (octets-at-p octets "From " text))
                 (write-octets fd octets :start run :end start :path path)
                 (write-octets fd (string-octets ">") :path path)
                 (setf run start))
               (setf start end)))
    (write-octets fd octets :start run :end length :path path)
    (write-octets fd (string-octets (if (and (plusp length) (= 10 (aref octets (1- length))))
                                        (string #\Newline)
                                        (format nil "~%~%")))
                  :path path)))

(defun mailbox-export-mbox-work (job)
  "Collect JOB's items into one new mbox file in its directory, named NAME,
or NAME with (2) and so on where that is taken (CALL-WITH-FREE-FILE): each
message as written of the mailbox after its From line (MBOX-FROM-LINE, the
address the mailbox's reader found for it, MBOX-WRITE-MESSAGE), noting those
that are no message or cannot be read; no message is parsed here. The file is
deleted when the job is stopped or fails."
  (call-with-free-file
   (mailbox-export-job-directory job) (mailbox-export-job-name job)
   (lambda (fd path)
     (setf (mailbox-export-job-written job) path)
     (let ((done nil))
       (unwind-protect
            (progn
              (dolist (item (mailbox-export-job-items job))
                (job-check-stop)
                (if (not (mailbox-item-message item))
                    (push (cons item "not a message") (mailbox-export-job-not-copied job))
                    (let ((octets (handler-case
                                      (call-with-file (mailbox-item-path item)
                                                      (lambda (fd file size)
                                                        (read-fd-octets fd :path file :size-hint (1+ size))))
                                    (file-system-error (e)
                                      (push (cons item (princ-to-string e)) (mailbox-export-job-not-copied job))
                                      nil))))
                      (when octets
                        (write-octets fd (string-octets (mbox-from-line (mailbox-item-envelope item)
                                                                        (mailbox-item-sent item)))
                                      :path path)
                        (mbox-write-message fd path octets)
                        (incf (mailbox-export-job-copied job))))))
              (setf done t))
         (unless done
           (ignore-errors (remove-file path))
           (setf (mailbox-export-job-written job) nil)))))))

(defun mailbox-export-pst-shut-in (inputs directory &key name top folders largest-file)
  "Write a new Outlook mailbox called NAME into DIRECTORY (WRITE-PST), its
top folder called TOP, holding FOLDERS, each (NAMES . PATHS): NAMES the path
of a folder below the top, PATHS those of the Outlook items written of a
mailbox (.msg) from the first of INPUTS, the directory they were written in.
Each is read with every property kept, its named ones with what they stand for
\(MSG-PST-MESSAGE), no larger than LARGEST-FILE octets. Run shut in by
MAILBOX-EXPORT-PST-WORK, never in the editor, how many are written so far
reported as it goes. Returns a list: how many were written, how many named
properties were left out, and the messages that could not be written, each
\(INDEX WHY), INDEX its place among all PATHS in order, from 0."
  (let ((*outlook-largest-file* largest-file)
        (root (first inputs)) (places (make-hash-table :test 'equal)) (copied 0) (missed '()))
    (loop with index = -1
          for (nil . paths) in folders
          do (dolist (path paths) (setf (gethash path places) (incf index))))
    (call-with-free-file
     directory name
     (lambda (fd path)
       (let ((left (nth-value 1 (write-pst fd path top folders
                                           :each (lambda (msg)
                                                   (handler-case
                                                       (progn
                                                         (unless (and (stringp msg) (plusp (length msg))
                                                                      (char/= #\/ (char msg 0))
                                                                      (not (search "/../" (format nil "/~a/" msg))))
                                                           (error "not an item of the mailbox read"))
                                                         (let ((cfb (cfb-read (file-octets (path-join root msg)
                                                                                           :limit largest-file
                                                                                           :follow nil))))
                                                           (prog1 (msg-pst-message cfb (aref (cfb-entries cfb) 0))
                                                             (incf copied)
                                                             (sandbox-call-report copied))))
                                                     (error (condition)
                                                       (push (list (gethash msg places) (princ-to-string condition))
                                                             missed)
                                                       nil)))
                                           :failed (lambda (msg condition)
                                                     (decf copied)
                                                     (push (list (gethash msg places) (princ-to-string condition))
                                                           missed))))))
         (list copied left (reverse missed)))))))

(defun mailbox-export-pst-result (result items)
  "RESULT, what MAILBOX-EXPORT-PST-SHUT-IN gave back as JSON reads it, as
three values: how many messages were written, how many named properties were
left out, and those of ITEMS, a vector of the messages sent in order, that
could not be written, each (ITEM . WHY). An error when it is not as that
gives it."
  (flet ((refuse () (error "Writing the mailbox shut in gave back what it does not give")))
    (unless (and (vectorp result) (= 3 (length result)) (integerp (aref result 0)) (integerp (aref result 1)))
      (refuse))
    (values (aref result 0) (aref result 1)
            (let ((missed (aref result 2)))
              (cond ((eq missed :null) '())
                    ((not (vectorp missed)) (refuse))
                    (t (map 'list (lambda (entry)
                                    (unless (and (vectorp entry) (= 2 (length entry)) (integerp (aref entry 0))
                                                 (< -1 (aref entry 0) (length items)) (stringp (aref entry 1)))
                                      (refuse))
                                    (cons (aref items (aref entry 0)) (aref entry 1)))
                            missed)))))))

(defun mailbox-export-pst-work (job)
  "Write JOB's items into one new Outlook mailbox in its directory, named
NAME, or NAME with (2) and so on where that is taken, in JOB's folders. It is
written shut in from the Outlook item written of each message
\(MAILBOX-EXPORT-PST-SHUT-IN, through SANDBOX-CALL), which the editor never
parses, into a new directory for you alone in the cache directory, then copied
there (COPY-TO-FREE-NAME, which takes away a copy stopped part way). A contact,
an appointment, a task or a journal entry goes in as a message does, from its
Outlook item. Those that have no Outlook item, or cannot be written, are noted.
It is held to *OUTLOOK-MAILBOX-SECONDS* and *OUTLOOK-MAILBOX-SPACE*."
  (let* ((root (or (mailbox-export-job-root job) (error "The mailbox was not read")))
         (name (mailbox-export-job-name job))
         (sent (make-array 0 :adjustable t :fill-pointer 0))
         (folders (loop for (names . items) in (mailbox-export-job-folders job)
                        for paths = (loop for item in items
                                          for why = (and (not (and (mailbox-item-msg item)
                                                                   (uiop:string-prefix-p root (mailbox-item-msg item))))
                                                         "no Outlook item was written of it")
                                          if why
                                            do (push (cons item why) (mailbox-export-job-not-copied job))
                                          else
                                            do (vector-push-extend item sent)
                                            and collect (subseq (mailbox-item-msg item) (length root)))
                        when paths collect (cons names paths)))
         (private (new-private-directory (private-cache-directory "mailbox-export/"))))
    (unwind-protect
         (multiple-value-bind (result failure outcome)
             (sandbox-call 'mailbox-export-pst-shut-in (list root) private
                           :arguments (list :name name :top (native-file-stem name) :folders folders
                                            :largest-file *outlook-largest-file*)
                           :seconds *outlook-mailbox-seconds* :memory (mailbox-reader-memory)
                           :file-limit *outlook-mailbox-space* :label "Writing the mailbox"
                           :progress (lambda (count)
                                       (when (integerp count) (setf (mailbox-export-job-copied job) count))))
           (job-check-stop)
           (unless (eq outcome :done) (error "~a" failure))
           (multiple-value-bind (copied left missed) (mailbox-export-pst-result result sent)
             (let ((written (path-join private name)))
               (unless (eq :regular (path-kind written :follow nil))
                 (error "Writing the mailbox shut in wrote no mailbox"))
               (let ((copy (copy-to-free-name written (mailbox-export-job-directory job) name
                                              :cancel (job-cancel job))))
                 (unless copy (job-check-stop))
                 (setf (mailbox-export-job-written job) copy))
               (setf (mailbox-export-job-copied job) copied
                     (mailbox-export-job-names-left-out job) left)
               (setf (mailbox-export-job-not-copied job) (append (reverse missed)
                                                                 (mailbox-export-job-not-copied job))))))
      (handler-case (delete-tree private) (file-system-error () nil)))))

(defun mailbox-export-files-work (job)
  "Copy each of JOB's items out into its directory, a new file each
\(MAILBOX-EXPORT-NAME, COPY-TO-FREE-NAME), as JOB's type: an Outlook item
from the one written beside the item's file; noting those that cannot be."
  (let ((directory (mailbox-export-job-directory job)) (type (mailbox-export-job-type job)))
    (dolist (item (mailbox-export-job-items job))
      (job-check-stop)
      (let ((from (if (string= type "msg") (mailbox-item-msg item) (mailbox-item-path item))))
        (handler-case
            (cond ((null from) (error "no Outlook item was written of it"))
                  ((copy-to-free-name from directory (mailbox-export-name item type) :cancel (job-cancel job))
                   (incf (mailbox-export-job-copied job)))
                  (t (job-check-stop)))
          (error (e) (push (cons item (princ-to-string e)) (mailbox-export-job-not-copied job))))))))

(defun mailbox-export-work (job)
  "Copy JOB's items out as its type says: into one mbox file
\(MAILBOX-EXPORT-MBOX-WORK), into a new Outlook mailbox
\(MAILBOX-EXPORT-PST-WORK), or into a file each (MAILBOX-EXPORT-FILES-WORK)."
  (let ((type (mailbox-export-job-type job)))
    (cond ((string= type "mbox") (mailbox-export-mbox-work job))
          ((string= type "pst") (mailbox-export-pst-work job))
          (t (mailbox-export-files-work job)))))

(defmethod job-take-in ((job mailbox-export-job))
  "Say how many messages were copied out and where, and how many could not be,
the first few with why; or how the job ended when it was stopped or failed."
  (if (not (eq (job-status job) :done))
      (message "~a" (job-ending-words job))
      (let ((missed (reverse (mailbox-export-job-not-copied job)))
            (left (mailbox-export-job-names-left-out job)))
        (message "Copied ~:d message~:p into ~a~@[; ~:d named propert~:@p left out, the mailbox's ~
                  32,768 names all given~]~@[; ~:d not copied: ~a~]"
                 (mailbox-export-job-copied job)
                 (or (mailbox-export-job-written job) (mailbox-export-job-directory job))
                 (and left (plusp left) left)
                 (and missed (length missed))
                 (names-shown missed :most 3 :separator :words
                                     :name-of (lambda (entry)
                                                (format nil "~a (~a)" (mailbox-item-name (car entry)) (cdr entry))))))))

(defun mailbox-export-items (list)
  "The items of LIST, a mailbox's list, a command copying out acts on: with
the menu's switch All shown on, every item its filters leave
\(ENTRIES-LEFT-BY-FILTERS), those of folded folders too, as folding hides
nothing from them; else those marked, or with none marked the one on the
line. NIL, said, while the filters are still worked out or when there is no
message on the line."
  (let ((job (buffer-local list 'mailbox-job)))
    (if (and job (member "--shown" (menu-arguments) :test #'string=))
        (let ((left (entries-left-by-filters list)))
          (case left
            ((t) (loop for (nil . items) in (mailbox-job-folders job) append items))
            (:working (message "The list's filters are still being worked out: try again once they are") nil)
            (t (remove-if-not #'mailbox-item-p (mapcar #'entry-member left)))))
        (or (remove-if-not #'mailbox-item-p (list-acted-on list))
            (progn (message "No message on this line") nil)))))

(defun mailbox-export-directory (prompt &optional details)
  "Ask with PROMPT for a directory to write in, made when it is not there, DETAILS
shown beside the question: its path, or NIL, said, when none is given, nothing
may be written there (WRITING-REFUSAL) or it cannot be made."
  (let* ((directory (or (read-native-path prompt :writing t :details details)
                        (progn (message "No directory given: nothing copied") nil)))
         (refusal (and directory (writing-refusal (if (path-kind directory) directory (parent-path directory))))))
    (when refusal
      (message "~a: nothing copied" refusal)
      (setf directory nil))
    (when (and directory (null (path-kind directory :follow nil)))
      (handler-case (make-directory directory)
        (error (e) (message "~a: nothing copied" e) (setf directory nil))))
    (cond ((null directory) nil)
          ((not (eq :directory (path-kind directory)))
           (message "~a is not a directory: nothing copied" directory)
           nil)
          (t directory))))

(defun mailbox-export-new-file (default &optional type)
  "A function asking with a prompt, and details shown beside it, for the one
new file to copy messages out into, as MAILBOX-EXPORT-AS takes it: DEFAULT is
its name when only a directory is given, and TYPE the ending added to a name
without it (NEW-FILE-TARGET)."
  (lambda (prompt details)
    (multiple-value-bind (directory name)
        (apply #'new-file-target (read-native-path prompt :writing t :details details) default
               (and type (list :type type)))
      (if directory (values directory name) (progn (message "~a" name) nil)))))

(defun mailbox-export-as (type ask prompt doing &key folders)
  "Copy the messages marked in the mailbox's list, or with none marked the
one on the current line, or with the menu's switch All shown on every one
its filters leave (MAILBOX-EXPORT-ITEMS), out as TYPE in the background
\(MAILBOX-EXPORT-WORK). ASK is a function of a prompt and details giving the
directory, and the name when they all go in one file, or NIL, said. PROMPT and
DOING are the prompt and what is said once it is begun, each given the messages
in words (FORMAT). FOLDERS, a function of the list and the messages, gives the
folders they go in, for a type that has them."
  (let* ((list (current-buffer))
         (items (mailbox-export-items list))
         (reading (buffer-local list 'mailbox-job)))
    (when items
      (multiple-value-bind (words details) (mailbox-items-question items)
        (multiple-value-bind (directory name) (funcall ask (format nil prompt words) details)
          (when directory
            (start-job-thread (make-mailbox-export-job list items directory type name
                                                       (and folders (funcall folders list items))
                                                       (and reading (mailbox-job-directory reading)))
                              #'mailbox-export-work :name "tuatara mailbox export")
            (message "~a into ~a..." (format nil doing words) (if name (path-join directory name) directory))))))))

(define-command outlook-export-eml (:cursors :once)
  "Copy the messages marked in the mailbox's list
\(\\<outlook-mailbox-mode>\\[list-mark-entry]), or with none marked the one on the
current line, out into a directory asked for, as saved mail (.eml). A directory
not there yet is made. Each is a new file named by when it was sent and its
subject, (2) and so on added where that name is taken; nothing there is
overwritten. They are copied in the background, as they were written; the
mailbox itself is not touched. A contact is copied as a vCard (.vcf), an
appointment as iCalendar (.ics)."
  (mailbox-export-as "eml" #'mailbox-export-directory "Copy ~a as .eml into: " "Copying ~a out as .eml"))

(define-command outlook-export-msg (:cursors :once)
  "Copy the messages marked in the mailbox's list
\(\\<outlook-mailbox-mode>\\[list-mark-entry]), or with none marked the one on the
current line, out into a directory asked for, as Outlook items (.msg), as
\\[outlook-export-eml] copies them as saved mail. A contact or an appointment
is copied so too, with every property and its attachments."
  (mailbox-export-as "msg" #'mailbox-export-directory "Copy ~a as .msg into: " "Copying ~a out as .msg"))

(define-command outlook-export-mbox (:cursors :once)
  "Collect the messages marked in the mailbox's list
\(\\<outlook-mailbox-mode>\\[list-mark-entry]), or with none marked the one on the
current line, into one mbox file asked for, the format most mail programs
read: each message as it was written, after a From line, a line of it
beginning with From (after any number of >) written with one > more, as
mboxrd does. A name taken gets (2) and so on; nothing is overwritten. It is
written in the background; the mailbox itself is not touched. Contacts and
appointments are left out."
  (mailbox-export-as "mbox" (mailbox-export-new-file "collected") "Collect ~a into the mbox file: " "Collecting ~a"))

(defun mailbox-export-folders (list items)
  "ITEMS of the mailbox listed in LIST in the folders they are listed in, in
the order of the list, as WRITE-PST takes them: each (NAMES . ITEMS), NAMES
the path of the folder below the top folder it was written in."
  (let ((chosen (make-hash-table :test 'eq)) (job (buffer-local list 'mailbox-job)))
    (dolist (item items) (setf (gethash item chosen) t))
    (loop for (folder . listed) in (and job (mailbox-job-folders job))
          for those = (remove-if-not (lambda (item) (gethash item chosen)) listed)
          when those collect (cons (rest (uiop:split-string folder :separator "/")) those))))

(define-command outlook-export-pst (:cursors :once)
  "Write the messages marked in the mailbox's list
\(\\<outlook-mailbox-mode>\\[list-mark-entry]), or with none marked the one on the
current line, into a new Outlook mailbox (.pst) asked for, in the folders
they are listed in: each with every property, recipient and attachment the
Outlook item written of it holds, its named properties among them. .pst is
added to a name without it; a name taken gets (2) and so on, and nothing is
overwritten, nor written in an evidence directory. It is written in the
background, shut in by the sandbox as a mailbox is read, then copied there;
the mailbox itself is not touched. Contacts, appointments, tasks and journal
entries go in too, each with all it holds."
  (mailbox-export-as "pst" (mailbox-export-new-file "written" "pst") "Write ~a into the new Outlook mailbox: "
                     "Writing ~a" :folders #'mailbox-export-folders))

(define-menu outlook-export (:title "Copy out")
  "Open the menu of copying the messages marked in the mailbox's list, or with
none marked the one on the current line, out: \\`e' as saved mail (.eml) and
\\`m' as Outlook items (.msg) into a directory, \\`b' into one mbox file,
\\`p' into a new Outlook mailbox (.pst), the directory or the file asked for
then. \\`a' switches to every message the list's filters leave, marked or
not. \\`C-h' there lists every action."
  ("Which"
   ("a" "All shown, not only those marked" :switch "--shown"))
  ("Copy out as"
   ("e" "Saved mail (.eml)" outlook-export-eml)
   ("m" "Outlook items (.msg)" outlook-export-msg)
   ("b" "One mailbox file (.mbox)" outlook-export-mbox)
   ("p" "Outlook mailbox (.pst)" outlook-export-pst)))
