;;;; labels.lisp --- Labels put on the messages of a mailbox, kept between sessions in Tuatara's state directory.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A message of a mailbox may carry labels of your own: words put on the
;;;; messages marked, or the one on the line, and taken off again, shown on
;;;; each message's line of the list. They are kept for you alone in the state
;;;; directory, never in the mailbox nor beside it, in a file named by the
;;;; mailbox's SHA-256 sum: a copy of the mailbox, wherever it is, has the
;;;; same labels, and a mailbox changed in any way has none. Each message is
;;;; known by its folder, its Message-ID and the SHA-256 sum of the properties
;;;; the mailbox holds that tell it apart, which stay the same each time it is
;;;; read; the numbers its files are named by do not, as they follow the order
;;;; of the folder and whether deleted items are read. Labels kept by the sum
;;;; of its headers as written, as they were up to version 3 of the reader,
;;;; are carried over when the mailbox is next read. Each change is a line
;;;; added to the file in the background. A line beginning @ tells what the
;;;; file is for, so that the label manager can show it: the mailbox's file
;;;; name, where it was last opened, its size, its sum and when its labels last
;;;; changed; the latest such line holds, and a file with none still reads.
;;;; With no labels kept, a file of labels copied out and put beside the
;;;; mailbox (NAME.labels) is read, as data, and only ever read.

(in-package #:outlook)

(defun mailbox-label-directory ()
  "The directory of the labels of mailboxes, for you alone, in the state directory."
  (private-state-directory "outlook/labels/"))

(defun mailbox-clean-label (text)
  "TEXT, a label as typed, as it is kept: on one line (ONE-LINE, which makes a
tab a space), a comma made a space, the spaces around it taken off; NIL when
nothing is left."
  (let ((label (string-trim " " (substitute #\Space #\, (one-line text)))))
    (and (plusp (length label)) label)))

(defun mailbox-identity (folder id sum)
  "The identity of a message (MAILBOX-MESSAGE-IDENTITY): FOLDER, its
Message-ID ID (NIL or empty when it has none) and SUM, a SHA-256 sum in
hexadecimal, apart by tabs, the first two each on one line (ONE-LINE, which
leaves no tab). A Message-ID longer than *MAILBOX-ID-MOST* characters, which no
mail program writes, is given as sha256: and its sum."
  (let ((id (if id (one-line id) "")))
    (format nil "~a~c~a~c~a" (one-line folder) #\Tab
            (if (> (length id) *mailbox-id-most*) (format nil "sha256:~a" (octets-sha256 (string-octets id))) id)
            #\Tab sum)))

(defparameter *mailbox-identity-properties*
  '(#x007D001F #x007D001E #x300B0102 #x1035001F #x1035001E #x00390040 #x0E060040 #x30070040 #x0037001F #x0037001E
    #x0042001F #x0042001E #x0065001F #x0065001E #x0C1A001F #x0C1A001E #x0C1F001F #x0C1F001E #x0E04001F #x0E04001E
    #x0E03001F #x0E03001E #x0E02001F #x0E02001E #x001A001F #x001A001E)
  "The properties of a message whose values, as its mailbox holds them, the
sum in its identity is made of (MAILBOX-MESSAGE-IDENTITY): its internet
headers, its search key, Message-ID, times sent, delivered and made, subject,
sender, recipients' names and class.")

(defun mailbox-message-identity (message folder)
  "What a message of a mailbox, MESSAGE (a PST-MESSAGE) in FOLDER, is known by
from one reading of the mailbox to the next (MAILBOX-IDENTITY): its folder,
its Message-ID and the SHA-256 sum of the values of its properties named in
*MAILBOX-IDENTITY-PROPERTIES* as the mailbox holds them, each after its tag
and its length, four octets each. Two messages of one folder alike in all
three are told apart by their order (MAILBOX-NUMBER-IDENTITIES)."
  (let ((properties (pst-message-properties message)))
    (mailbox-identity folder (item-text properties #x1035)
                      (octets-sha256 (pst-join (loop for tag in *mailbox-identity-properties*
                                                     for value = (pst-value properties tag)
                                                     when (vectorp value)
                                                       collect (pst-number tag 4)
                                                       and collect (pst-number (length value) 4)
                                                       and collect value))))))

(defun mailbox-header-identity (part folder &key earlier)
  "What the message PART (MIME-READ) in FOLDER is known by when the mailbox
gives no properties of it: its folder, the Message-ID of its headers and the
SHA-256 sum of its headers as written, the empty line ending them among them
\(MAILBOX-IDENTITY). With EARLIER, what a message written of a mailbox was
known by up to version 3 of the mailbox's reader (*MAILBOX-WRITTEN-VERSION*),
which wrote no empty line after the headers of a message in parts: the sum
of a message in parts then leaves its empty line out. PART is taken to be as
that reader wrote it, its lines ending in line feeds alone."
  (let* ((octets (mime-part-octets part))
         (end (mime-part-header-end part))
         (end (if (and earlier (uiop:string-prefix-p "multipart/" (mime-part-type part))
                       (> end (1+ (mime-part-start part))) (= 10 (aref octets (1- end))) (= 10 (aref octets (- end 2))))
                  (1- end)
                  end)))
    (mailbox-identity folder (mime-header part "message-id")
                      (octets-sha256 octets :start (mime-part-start part) :end end))))

(defun mailbox-identity-p (text &key numbered)
  "True when TEXT may be the identity of a message of a mailbox as its
reader writes it (MAILBOX-MESSAGE-IDENTITY): a folder of no more than 16,384
characters, a Message-ID of no more than *MAILBOX-ID-MOST* and a SHA-256 sum
\(SHA256-HEX-P), apart by tabs, each on one line as ONE-LINE leaves it (no
control character, line separator or direction control), so that it is
written in the labels journal as it is. With NUMBERED a number from 2 may
follow, as the labels journal knows a message by that is alike in all three
\(MAILBOX-NUMBER-IDENTITIES)."
  (let* ((fields (uiop:split-string text :separator (string #\Tab))) (number (fourth fields)))
    (and (or (= 3 (length fields))
             (and numbered (= 4 (length fields)) (<= 1 (length number) 9) (every (lambda (c) (char<= #\0 c #\9)) number)
                  (char/= #\0 (char number 0)) (string/= "1" number)))
         (<= (length (first fields)) 16384) (<= (length (second fields)) *mailbox-id-most*)
         (sha256-hex-p (third fields))
         (every (lambda (field)
                  (and (notany (lambda (c) (control-code-p (char-code c))) field) (string= field (one-line field))))
                fields))))

(defun mailbox-number-identities (folders)
  "Give each message of FOLDERS, each (NAME . ITEMS), whose identity an earlier
message of the mailbox has already (a Message-ID forged or copied, headers
alike) a number after it, 2 for the second, 3 for the third, in the order
they were written, so that no two share labels; the same for the identities
they had before (MAILBOX-ITEM-EARLIER)."
  (let ((seen (make-hash-table :test 'equal)) (earlier (make-hash-table :test 'equal)))
    (flet ((numbered (identity table)
             (and identity
                  (let ((count (incf (gethash identity table 0))))
                    (if (> count 1) (format nil "~a~c~d" identity #\Tab count) identity)))))
      (loop for (nil . items) in folders
            do (dolist (item items)
                 (setf (mailbox-item-identity item) (numbered (mailbox-item-identity item) seen)
                       (mailbox-item-earlier item) (numbered (mailbox-item-earlier item) earlier)))))))

(defun mailbox-carry-labels (folders table)
  "Move the labels in TABLE (MAILBOX-READ-LABELS) on the identity each message
of FOLDERS, each (NAME . ITEMS), had up to version 3 of the mailbox's reader
\(MAILBOX-ITEM-EARLIER) to its identity now, after those it has there already.
Returns the journal's lines saying so, each label taken off the one and, when
the message had not got it, put on the other, so that labels kept then are
kept still. Each message's earlier identity is then forgotten. Time grows with
the messages."
  (let ((lines '()))
    (loop for (nil . items) in folders
          do (dolist (item items)
               (let* ((identity (mailbox-item-identity item))
                      (earlier (shiftf (mailbox-item-earlier item) nil))
                      (labels (and earlier identity (not (equal earlier identity)) (gethash earlier table))))
                 (when labels
                   (let* ((had (gethash identity table))
                          (new (remove-if (lambda (label) (member label had :test #'string=)) labels)))
                     (setf (gethash identity table) (append had new))
                     (remhash earlier table)
                     (dolist (label labels) (push (mailbox-label-line "-" label earlier) lines))
                     (dolist (label new) (push (mailbox-label-line "+" label identity) lines)))))))
    (nreverse lines)))

(defun mailbox-label-line-fields (line)
  "The sign (#\\+ or #\\-), the label, cleaned as one typed, and the
identity that LINE of a labels journal, or of a file of labels copied out,
gives (MAILBOX-LABEL-LINE), three values; NIL when it is no such line."
  (let* ((first (position #\Tab line))
         (second (and first (position #\Tab line :start (1+ first))))
         (label (and second (= 1 first) (find (char line 0) "+-")
                     (mailbox-clean-label (subseq line 2 second)))))
    (and label (< (1+ second) (length line))
         (values (char line 0) label (subseq line (1+ second))))))

(defun mailbox-replay-labels (lines)
  "The labels LINES of a mailbox's journal leave, a table from each message's
identity to its labels in the order put on. LINES is a list, or a function of
one argument calling it with each line in turn, as STATE-JOURNAL-CHANGE
:PIECES gives them; each line puts a label on or takes it off
\(MAILBOX-LABEL-LINE-FIELDS). A line that makes no sense is passed over, and
how many were is a second value. Time grows with the lines, and with the log of
the labels one message ends with."
  (let ((put (make-hash-table :test 'equal)) (table (make-hash-table :test 'equal :synchronized t)) (bad 0))
    ;; each label on each message against the number of the line that last put it on
    (let ((number -1))
      (flet ((replay-line (line)
               (incf number)
               (multiple-value-bind (sign label identity) (mailbox-label-line-fields line)
                 (case sign
                   (#\+ (setf (gethash (cons identity label) put) number))
                   (#\- (remhash (cons identity label) put))
                   (t (unless (and (plusp (length line)) (char= (char line 0) #\@)) (incf bad)))))))
        (if (functionp lines)
            (funcall lines #'replay-line)
            (mapc #'replay-line lines))))
    (maphash (lambda (key number) (push (cons number (cdr key)) (gethash (car key) table))) put)
    (maphash (lambda (identity labels) (setf (gethash identity table) (mapcar #'cdr (sort labels #'< :key #'car))))
             table)
    (values table bad)))

(defun mailbox-meta-text (meta)
  "The journal's line for META, a list of a mailbox's file name, path, size,
SHA-256 sum and when its labels last changed (a universal time), without its
line end: the @ line of kind mailbox (STATE-JOURNAL-META-LINE), the five apart
by tabs, each on one line."
  (state-journal-meta-line "mailbox" meta))

(defun mailbox-meta-line (job &optional changed)
  "The journal's line telling which mailbox the labels of JOB, a mailbox read,
are of (MAILBOX-META-TEXT): its file's name, its path as it was opened, its
size, its sum and when its labels last changed, CHANGED, now when not given."
  (let ((path (mailbox-job-path job)))
    (mailbox-meta-text (list (native-file-name path) (native path)
                             (or (ignore-errors (stamp-size (path-stamp path))) 0)
                             (mailbox-job-sum job) (or changed (get-universal-time))))))

(defun mailbox-journal-meta (lines)
  "What the latest @ line of the journal LINES tells (MAILBOX-META-LINE): a
list of the file's name, its path, its size, its sum and when its labels
changed, the size and the time as numbers; NIL for a journal with none, or
whose name there is empty, as none is known."
  (let ((fields (state-journal-meta lines "mailbox" 5)))
    (when fields
      (destructuring-bind (name path size sum changed) fields
        (let ((size (parse-integer size :junk-allowed t)) (changed (parse-integer changed :junk-allowed t)))
          (and size changed (plusp (length name)) (list name path size sum changed)))))))

(defun mailbox-label-line (sign label identity)
  "The journal's line putting LABEL on the message IDENTITY, SIGN +, or
taking it off, SIGN -, without its line end: the label and each field of the
identity between its tabs on one line (ONE-LINE), so that nothing written from
a message breaks the line."
  (format nil "~a~c~a~c~{~a~^~c~}" sign #\Tab (one-line label) #\Tab
          (loop for (field . more) on (uiop:split-string identity :separator (string #\Tab))
                collect (one-line field) when more collect #\Tab)))

(defun mailbox-table-label-lines (table &optional give)
  "The journal's lines putting on every label of TABLE, from each message's
identity to its labels (MAILBOX-REPLAY-LABELS), each message's in the order
they were put on (MAILBOX-LABEL-LINE): GIVE called with each in turn, or,
without GIVE, a list of them."
  (if give
      (maphash (lambda (identity labels) (dolist (label labels) (funcall give (mailbox-label-line "+" label identity))))
               table)
      (let ((lines '()))
        (mailbox-table-label-lines table (lambda (line) (push line lines)))
        (nreverse lines))))

(defun mailbox-sum-start (sum)
  "The first eight characters of SUM, a SHA-256 sum, as a list names a
mailbox by when it shows no more of it."
  (subseq sum 0 (min 8 (length sum))))

(defparameter *mailbox-journal-slack* 256
  "How many lines a labels journal may hold beyond twice the labels it leaves
before it is written again with those alone.")

(defun mailbox-live-label-lines (lines)
  "The lines putting on the labels the journal gives, a function calling its
argument with each line in turn (LINES, MAILBOX-REPLAY-LABELS), leave: one for
each label on each message, each message's labels in the order they were put
on, as a function of GIVE; and how many they are. What the journal is written
again with (STATE-JOURNAL-COMPACT :PIECES T)."
  (let* ((table (mailbox-replay-labels lines)) (count 0))
    (maphash (lambda (identity labels) (declare (ignore identity)) (incf count (length labels))) table)
    (values (lambda (give) (mailbox-table-label-lines table give)) count)))

(defparameter *mailbox-with-deleted-ending* ".with-deleted"
  "What a labels journal's name ends in when it is the one kept while deleted
items are read (MAILBOX-LABELS-NAME).")

(defun mailbox-labels-name (sum &optional (deleted *outlook-include-deleted*))
  "The name of the labels journal of the mailbox whose SHA-256 sum is SUM, as
it is read with DELETED items or without: SUM, or SUM.with-deleted when
deleted items are listed too, as *OUTLOOK-INCLUDE-DELETED* says unless given."
  (if deleted (concatenate 'string sum *mailbox-with-deleted-ending*) sum))

(defun mailbox-journal-sum (name)
  "The SHA-256 sum of the mailbox whose labels the journal named NAME keeps."
  (subseq name 0 (or (search *mailbox-with-deleted-ending* name) (length name))))

(defun mailbox-journal-name-p (name)
  "True when NAME, a file of the labels directory, is a mailbox's journal: a
sum (SHA256-HEX-P), with the ending of deleted items read or without. Lock
files, files being written again and the names file earlier versions kept are
not."
  (let ((sum (mailbox-journal-sum name)))
    (and (sha256-hex-p sum)
         (or (string= name sum) (string= name (mailbox-labels-name sum t))))))

(defparameter *mailbox-labels-file-heading* "# tuatara-outlook-labels 1"
  "The first line of a file of a mailbox's labels copied out.")

(defun mailbox-beside-path (mailbox)
  "The path of the file of labels that may lie beside the mailbox at MAILBOX:
its name with .labels after it, the name a file of labels is copied out under
at first. It is only ever read."
  (concatenate 'string (native mailbox) ".labels"))

(defun mailbox-read-labels (name &optional mailbox sum)
  "The labels kept in the labels journal NAME (MAILBOX-LABELS-NAME), a table
from each message's identity (MAILBOX-MESSAGE-IDENTITY) to its labels; empty
when none are kept. They are a journal, every change a line added at its end, read from
the first (MAILBOX-REPLAY-LABELS), and written again shorter when it has
grown long (STATE-JOURNAL-COMPACT). With MAILBOX, the mailbox's path, and SUM,
its SHA-256 sum, and no journal yet, those of the file of labels beside the
mailbox (MAILBOX-BESIDE-PATH) are read instead, as data
\(STATE-JOURNAL-OR-BESIDE), when it is for this very mailbox and was copied
out with deleted items read or not as NAME is. Six values: the table, what the
journal tells of its mailbox (MAILBOX-JOURNAL-META), true when the journal has
lines, where the labels came from (:STATE, :BESIDE or NIL), how many lines
made no sense, and words about a file beside it passed over."
  (let ((path (path-join (mailbox-label-directory) name)))
    (multiple-value-bind (lines source note fields)
        (if (and mailbox sum)
            (state-journal-or-beside path (mailbox-beside-path mailbox) *mailbox-labels-file-heading* sum
                                     :most-octets (* 32 1024 1024) :most-lines 10000000)
            (let ((lines (state-journal-lines path))) (values lines (and lines :state) nil nil)))
      (when (and (eq source :beside)
                 (not (equal (cdr (assoc "deleted-items" fields :test #'string=))
                             (if (uiop:string-suffix-p name *mailbox-with-deleted-ending*) "yes" "no"))))
        (setf note (format nil "~a was copied out with deleted items ~:[left out~;read~], ~
                                 this mailbox is read the other way: not used"
                           (native-file-name (mailbox-beside-path mailbox))
                           (equal "yes" (cdr (assoc "deleted-items" fields :test #'string=))))
              lines nil source nil))
      (when (and (eq source :state) (> (length lines) *mailbox-journal-slack*)
                 (state-journal-compact path #'mailbox-live-label-lines :slack *mailbox-journal-slack* :pieces t))
        (setf lines (state-journal-lines path)))
      (multiple-value-bind (table bad) (mailbox-replay-labels lines)
        (values table (and (eq source :state) (mailbox-journal-meta lines)) (eq source :state) source bad note)))))

(defun mailbox-labels-path (job)
  "The path of the labels journal of JOB, a mailbox read."
  (path-join (mailbox-label-directory) (mailbox-job-labels-name job)))

(defvar *mailbox-labels-forgetting* '()
  "The journals being forgotten by the label manager (OUTLOOK-LABELS-FORGET)
that a job in the background has not finished with: no label is put on their
mailboxes meanwhile, as it would make a journal again.")

(defun mailbox-journal-add (job lines &optional (still-p (constantly t)))
  "Add LINES to the labels journal of JOB, a mailbox just read, when it is there
and STILL-P, called with the journal's lines as MAILBOX-REPLAY-LABELS takes them,
is true. Both are asked holding the journal's lock, so that a journal forgotten
since it was read, by any session, is not made again. Waits for the lock a few
seconds, and leaves LINES out when it is not had."
  (let ((path (mailbox-labels-path job)))
    (state-journal-change path
                          (lambda (each-line)
                            (and (path-stamp path :failure nil) (funcall still-p each-line) lines))
                          :pieces t)))

(defun mailbox-labels-carried-still-p (carried lines)
  "True when every label CARRIED, lines of MAILBOX-CARRY-LABELS, takes off an
earlier identity is on it still in LINES, the journal's: else it was changed, or
forgotten and begun again, since it was read."
  (let ((table (mailbox-replay-labels lines)))
    (loop for line in carried
          always (multiple-value-bind (sign label identity) (mailbox-label-line-fields line)
                   (or (eql sign #\+) (member label (gethash identity table) :test #'string=))))))

(defun mailbox-drop-forgotten-labels (job)
  "Take from JOB, a mailbox read, the labels read from a journal that is gone since."
  (when (and (eq (mailbox-job-labels-source job) :state)
             (null (path-stamp (mailbox-labels-path job) :failure nil)))
    (setf (mailbox-job-labels job) (make-hash-table :test 'equal))))

(defun mailbox-note-mailbox (job meta)
  "Add a line to the labels journal of JOB, a mailbox just read, telling what
mailbox it is (MAILBOX-META-LINE) when META, what the journal told before
(MAILBOX-JOURNAL-META), is not what it now is: another name, path, size or
sum, or none. When its labels last changed stays as it was. Nothing is
written for a mailbox that has no journal, or none any more
\(MAILBOX-JOURNAL-ADD); a lock not had in a few seconds leaves it for the next
time."
  (let* ((now (mailbox-journal-meta (list (mailbox-meta-line job 0))))
         (path (mailbox-labels-path job)))
    (unless (equal (subseq now 0 4) (and meta (subseq meta 0 4)))
      (mailbox-journal-add job (list (mailbox-meta-line job (or (fifth meta)
                                                                (ignore-errors (file-write-date path))
                                                                0)))))))

(defun mailbox-keep-labels (job lines)
  "Have LINES, changes to the labels of JOB, a mailbox read, added to its
journal in the background, with a line telling which mailbox it is
\(MAILBOX-META-LINE), after the writing under way when there is one
\(KEEP-STATE-JOURNAL-LINES); said when they could not be kept. When the
labels came from the file beside the mailbox, they all go first in every
write until one is kept, so that the journal, read from then on, holds them
too."
  (let ((before (mailbox-job-labels-source job)))
    (setf (mailbox-job-labels-source job) :state)
    (keep-state-journal-lines (mailbox-labels-path job) lines
                              :buffer (job-buffer job) :meta (lambda () (mailbox-meta-line job))
                              :base (and (eq before :beside)
                                         (lambda () (mailbox-table-label-lines (mailbox-job-labels job))))
                              :on-failure (lambda (words) (message "The labels were not kept: ~a" words)))))

(defun mailbox-item-labels (job item)
  "The labels on ITEM of the mailbox JOB read, a list."
  (let ((identity (mailbox-item-identity item)))
    (and identity (mailbox-job-labels job) (values (gethash identity (mailbox-job-labels job))))))

(defun mailbox-labels-same-p (one other)
  "True when ONE and OTHER, tables from each message's identity to its labels
\(MAILBOX-READ-LABELS), hold the same labels in the same order. Time grows with
the messages labelled."
  (and (= (hash-table-count one) (hash-table-count other))
       (loop for identity being the hash-keys of one using (hash-value labels)
             always (equal labels (gethash identity other)))))

(defun mailbox-labels-used (job)
  "Every label on a message of the mailbox JOB read, each once, in order."
  (let ((seen '()))
    (maphash (lambda (identity labels) (declare (ignore identity)) (dolist (l labels) (pushnew l seen :test #'string=)))
             (mailbox-job-labels job))
    (sort seen #'string<)))

(defun mailbox-labelled-items ()
  "The mailbox read for the list here and the messages a label command acts
on: those marked, or the one on the line; as two values. NIL, said, when
there are none, or when the mailbox's labels cannot be kept."
  (let* ((list (current-buffer))
         (job (buffer-local list 'mailbox-job))
         (items (remove-if-not (lambda (item) (and (mailbox-item-p item) (mailbox-item-identity item)))
                               (list-acted-on list))))
    (cond ((null job) (message "The mailbox is not listed yet") nil)
          ((member (mailbox-job-labels-name job) *mailbox-labels-forgetting* :test #'equal)
           (message "The labels of this mailbox are being forgotten: wait a moment") nil)
          ((null (mailbox-job-labels job))
           (message "No labels can be kept for this mailbox: its SHA-256 sum could not be made") nil)
          ((null items) (message "No message on this line") nil)
          (t (values job items)))))

(defun mailbox-refilter-labels (list)
  "Work the search filters of LIST, a mailbox's list, out again when one of
them looks at the labels, so that it leaves what it now matches; the others
match as they did."
  (when (some (lambda (filter) (equal (search-filter-where filter) "your label")) (search-filters list))
    (refilter-search-filters list)))

(defun mailbox-relabel (job items change)
  "Give each of ITEMS of the mailbox JOB read the labels CHANGE, a function of
its labels, makes of them; keep the changes, show their lines again and work
the list's filters on labels out again (MAILBOX-REFILTER-LABELS). The whole
list is drawn again only when its column of labels comes or goes."
  (let* ((table (mailbox-job-labels job)) (lines '()) (labelled (plusp (hash-table-count table))))
    (dolist (item items)
      (let* ((identity (mailbox-item-identity item))
             (had (gethash identity table))
             (labels (funcall change had)))
        (dolist (label labels)
          (unless (member label had :test #'string=)
            (push (mailbox-label-line "+" label identity) lines)))
        (dolist (label had)
          (unless (member label labels :test #'string=)
            (push (mailbox-label-line "-" label identity) lines)))
        (if labels (setf (gethash identity table) labels) (remhash identity table))))
    (mailbox-keep-labels job (nreverse lines))
    (let ((list (job-buffer job)))
      (if (eq labelled (plusp (hash-table-count table)))
          (redraw-table-rows list items)
          (mailbox-render list job :keep))
      (mailbox-refilter-labels list))))

(define-command outlook-label (:cursors :once)
  "Put labels on the messages marked in the mailbox's list
\(\\<outlook-mailbox-mode>\\[list-mark-entry]), or with none marked on the one on the
current line: several, apart by commas, the labels used before offered and
new ones typed. Each message's labels show on its line. They are kept for you
alone in Tuatara's state directory, by the mailbox's SHA-256 sum, never in
the mailbox nor beside it, and come back whenever that mailbox is opened again.
\\[outlook-unlabel] takes them off and \\[outlook-filter-labels] shows only
the messages carrying them."
  (multiple-value-bind (job items) (mailbox-labelled-items)
    (when job
      (multiple-value-bind (words details) (mailbox-items-question items)
        (let ((labels (remove nil (mapcar #'mailbox-clean-label
                                          (read-several (format nil "Label ~a with: " words)
                                                        (lambda () (mailbox-labels-used job))
                                                        :none "no label" :more "no more labels" :details details)))))
          (if (null labels)
              (message "No label given: nothing labelled")
              (progn (mailbox-relabel job items (lambda (had) (remove-duplicates (append had labels) :test #'string=
                                                                                                      :from-end t)))
                     (message "~{~a~^, ~} put on ~a" labels words))))))))

(define-command outlook-unlabel (:cursors :once)
  "Take labels off the messages marked in the mailbox's list, or with none
marked off the one on the current line: several, apart by commas, chosen from
those they carry (\\<outlook-mailbox-mode>\\[outlook-label])."
  (multiple-value-bind (job items) (mailbox-labelled-items)
    (when job
      (let ((carried (sort (remove-duplicates (loop for item in items append (mailbox-item-labels job item))
                                              :test #'string=)
                           #'string<)))
        (if (null carried)
            (message "~a no label" (if (rest items) "They carry" "It carries"))
            (let ((labels (multiple-value-bind (words details) (mailbox-items-question items)
                            (read-several (format nil "Take off ~a: " words) (lambda () carried)
                                          :none "no label" :more "no more labels" :details details))))
              (if (null labels)
                  (message "No label given: nothing taken off")
                  (progn (mailbox-relabel job items (lambda (had)
                                                      (remove-if (lambda (l) (member l labels :test #'string=)) had)))
                         (message "~{~a~^, ~} taken off" labels)))))))))

(defun mailbox-labels-pattern (labels)
  "A regular expression matching a line that is one of LABELS whole, as a
filter on the labels of a message tries it, each label's special characters
escaped (PATTERN-REGEX)."
  (format nil "^(?:~{~a~^|~})$" (mapcar (lambda (label) (pattern-regex label nil)) labels)))

(define-command outlook-filter-labels (:cursors :once)
  "Narrow the mailbox's list to the messages carrying a label, or any of
several, chosen apart by commas from those its messages carry
\(\\<outlook-mailbox-mode>\\[outlook-label]); with \\[universal-argument], to those
carrying none of them. It is one of the list's filters, kept with the others
and narrowing what they leave: \\[search-filter-list] lists them and
\\[search-filter-remove-all] takes them all away. \\[search-filter-show-records]
with the field \"your label\" does the same with a pattern of your own.
Labels are told apart by case: kea is not Kea. A message labelled or
unlabelled after is shown or hidden as the filters now say."
  (let* ((list (current-buffer))
         (job (buffer-local list 'mailbox-job))
         (used (and job (mailbox-job-labels job) (mailbox-labels-used job)))
         (hide (and (prefix-argument) t)))
    (if (null used)
        (message "No message of this mailbox carries a label: \\<outlook-mailbox-mode>\\[outlook-label] puts them on")
        (let ((labels (read-several (format nil "Show the messages carrying ~:[~;none of ~]the labels: " hide)
                                    (lambda () used) :none "no label" :more "no more labels")))
          (if (null labels)
              (message "No label given: the list is as it was")
              (add-search-filter list (mailbox-labels-pattern labels) :part "your label" :hide hide
                                                                       :ignore-case nil))))))
