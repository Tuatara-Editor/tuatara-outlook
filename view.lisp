;;;; view.lisp --- A message shown: its headers, attachments, text, details and internet headers.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An Outlook item (.msg), a saved mail (.eml) and each message of a
;;;; mailbox are shown alike, read only: who it is from and to, its dates and
;;;; subject, its attachments, its text, then what else it says of itself and
;;;; its internet headers whole, as they matter to whoever examines it.
;;;; Nothing in it is run and nothing it points to is fetched. An attachment
;;;; is opened only when asked: here, safely, from a copy of it only you can
;;;; read (a message among them as a message), or in the desktop's program
;;;; after asking, as any file is.

(in-package #:outlook)

(defparameter *mail-earlier-most* 50
  "The most earlier messages of a conversation whose attachments a message
shows, the latest of them, so that opening a message of a long conversation
reads no more than these.")

(define-major-mode outlook-view-mode special-mode
  "A message read, read only: an Outlook item (.msg), a saved mail (.eml) or a
message of a mailbox. It shows who it is from and to, its dates and subject,
its attachments, its text (its plain text, else its HTML or Rich Text Format
(RTF) read as text), what else it says of itself, and its internet headers
whole. Nothing in it is run, and nothing it points to fetched.
\\<outlook-view-mode>\\[push-button] on an attachment opens it here, from a copy
only you can read: a message as a message, a PDF, an Office document or a
picture as rimu shows it, drawn shut in the sandbox, anything else safely.
\\[outlook-open-attachment-outside] opens that copy in the desktop's program,
after asking. \\[forward-button] and \\[backward-button] go from one
attachment to the next. \\[outlook-view-pages] shows it as it looks, its HTML
drawn as pages, nothing fetched. \\[outlook-view-file-text] shows the file of the
message itself, as text. \\[quit-window] closes it, back to the list it was
opened from."
  :lighter "Mail" :interactive nil)

(defvar *mail-views* '()
  "The buffers showing a message read from a file.")

(defun outlook-message-kind (native)
  "What the file at NATIVE is as a message, by its name and its first
octets: :msg for an Outlook item (a .msg that is a compound file), :eml for a
saved mail (a .eml that is not binary); NIL for any other."
  (let ((type (native-file-type native)))
    (cond ((string-equal type "msg")
           (let ((head (file-head native)))
             (and head (octets-at-p head *compound-file-signature*) :msg)))
          ((string-equal type "eml")
           (let ((head (file-head native)))
             (and head (not (binary-head-p head)) :eml))))))

(defun outlook-read-file (native &key own brief)
  "The MAIL the file at NATIVE holds, an Outlook item or a saved mail (by its
first octets); an error saying why when it cannot be read as one or holds
more than *OUTLOOK-LARGEST-FILE*. Reads it whole, and works out what each
attachment is (MAIL-ATTACHMENT-WORDS): call it from a thread working in the
background. With OWN, NATIVE is a message the mailbox's reader wrote, which
is not parsed here: the MAIL is what the reader, shut in, wrote beside it
\(MAIL-DATA-READ), with BRIEF only as much of its text as a preview shows."
  (if own
      (mail-data-read native :brief brief)
      (let* ((octets (file-octets native :limit *outlook-largest-file*))
             (mail (if (octets-at-p octets *compound-file-signature*) (msg-read octets) (eml-read octets))))
        (mapc #'mail-attachment-words (mail-attachments mail))
        mail)))

;;; The text shown

(defun mail-attachment-words (attachment)
  "What ATTACHMENT is, in words: a message and its subject; its size and
kind by its contents, said when its name says another; hidden from its
reader, or shown in the text, when it is. True as a second value when its
contents are not what its name says. Worked out once, from the start of its
contents, and kept: reading a message works them out for its attachments
\(OUTLOOK-READ-FILE), so that showing it reads none of them again."
  (let ((known (mail-attachment-description attachment)))
    (unless known
      (let ((name (or (mail-attachment-name attachment) ""))
            (message (mail-attachment-message attachment))
            (disagrees nil))
        (setf known
              (cons (format nil "~a~:[~;, hidden from its reader~]~:[~;, shown in the text~]"
                            (cond (message (let ((subject (one-line (mail-subject message))))
                                             (format nil
                                                     "a message~@[: ~a~]"
                                                     (and (not (equal subject (one-line name))) subject))))
                                  ((mail-attachment-has-contents-p attachment)
                                   (let ((sample (mail-attachment-head attachment +binary-sample+)))
                                     (multiple-value-bind (words kind) (octets-kind sample)
                                       (setf disagrees (and kind (kind-name-disagrees-p kind name) t))
                                       (format nil "~a, ~a~@[, said to be ~a~]~:[~;, NOT what its name says~]"
                                               (octets-words (mail-attachment-size attachment))
                                               (or words (if (binary-head-p sample) "binary" "text"))
                                               (and (null words) (mail-attachment-mime attachment))
                                               disagrees))))
                                  (t (or (mail-attachment-why attachment) "nothing read")))
                            (mail-attachment-hidden attachment)
                            (mail-attachment-content-id attachment))
                    disagrees)
              (mail-attachment-description attachment) known)))
    (values (car known) (cdr known))))

(defparameter *mail-brief-lines* 40
  "The lines of a message's text a preview shows.")

(defun mail-header-lines (mail)
  "The headers of MAIL shown above it, each (LABEL VALUE FACE), on one line:
those it has, who it is from and to, its subject, dates and Message-ID."
  (remove-if-not (lambda (line) (plusp (length (second line))))
                 (list (list "From" (one-line (mail-from mail)))
                       (list "To" (one-line (mail-to mail)))
                       (list "Cc" (one-line (mail-cc mail)))
                       (list "Bcc" (one-line (mail-bcc mail)))
                       (list "Subject" (subject-shown (mail-subject mail) "(none)") :strong)
                       (list "Sent" (or (time-words (mail-sent mail)) (one-line (mail-date-text mail))))
                       (list "Received" (time-words (mail-received mail)))
                       (list "Message-ID" (one-line (mail-message-id mail))))))

(defun mail-pieces (mail &key brief (open (constantly nil)))
  "The pieces (as RENDER-PIECES takes them) showing MAIL: its headers, its
attachments, each a button doing OPEN, a function of the attachment, and
those of the earlier messages of its conversation, each under the words
saying which message it came with; its text; what it says of itself, what
could not be read of it and its internet headers. With BRIEF, its headers,
its attachments' names and the start of its text alone, no buttons."
  (collecting-pieces (put)
    (flet ((heading (text) (put (format nil "~%~a~%" text) :heading)))
      (loop for (label value face) in (mail-header-lines mail)
            do (put (format nil "~11a " label) :list-label)
               (put value face)
               (put (string #\Newline)))
      (flet ((attachment-lines (attachments indent)
               (dolist (attachment attachments)
                 (put indent)
                 (let ((name (or (one-line (mail-attachment-name attachment)) "(no name)")))
                   (if brief
                       (put name :strong)
                       (put name :link (let ((a attachment)) (lambda () (funcall open a))))))
                 (multiple-value-bind (words disagrees) (mail-attachment-words attachment)
                   (put (format nil "  ~a~%" words) (and disagrees :warning))))))
        (let ((attachments (mail-attachments mail)))
          (when attachments
            (heading (format nil "Attachments: ~d" (length attachments)))
            (attachment-lines attachments "  ")))
        (let ((earlier (and (not brief) (mail-earlier mail))))
          (when (and (not brief) (plusp (mail-earlier-unread mail)))
            (heading "Attachments earlier in this conversation")
            (put (format nil "  ~:d earlier message~:p could not be read for ~:*~[~;its~:;their~] attachments ~
                              (too large, or not as written)~%"
                         (mail-earlier-unread mail))
                 :warning))
          (when earlier
            (unless (plusp (mail-earlier-unread mail))
              (heading (format nil "Attachments earlier in this conversation: ~d"
                               (reduce #'+ earlier :key (lambda (e) (length (cdr e)))))))
            (when (plusp (mail-earlier-left mail))
              (put (format nil "  Those of the latest ~:d messages; ~:d earlier left out~%"
                           *mail-earlier-most* (mail-earlier-left mail))
                   :warning))
            (loop for (words . attachments) in earlier
                  do (put (format nil "  ~a~%" (one-line words)) :list-label)
                     (attachment-lines attachments "    ")))))
      (heading (format nil
                       "Text~@[ (~a)~]"
                       (case (mail-body-kind mail) (:html "HTML read as text") (:rtf "RTF read as text"))))
      (let ((body (or (mail-body mail) "(none)")))
        (put (if brief
                 (let ((end (loop with at = 0 repeat *mail-brief-lines*
                                  do (setf at
                                           (let ((n (position #\Newline body :start at))) (if n (1+ n) (length body))))
                                  finally (return at))))
                   (format nil
                           "~a~:[~;~%...~]"
                           (string-right-trim '(#\Newline) (subseq body 0 end))
                           (< end (length body))))
                 (string-right-trim '(#\Newline) body)))
        (put (string #\Newline)))
      (unless brief
        (when (mail-notes mail)
          (heading "Not read")
          (dolist (note (mail-notes mail)) (put (format nil "  ~a~%" note) :warning)))
        (when (mail-details mail)
          (heading "What the message says of itself")
          (loop for (label . text) in (mail-details mail)
                do (put (format nil "  ~a: " label) :list-label)
                   (put (format nil "~a~%" (one-line text)))))
        (when (mail-headers mail)
          (heading "Internet headers")
          (put (format nil "~a~%" (remove #\Return (mail-headers mail))) :list-dim))))))

(defun mail-brief-text (mail)
  "MAIL in short, as a preview shows it: its headers, its attachments' names
and the start of its text (MAIL-PIECES)."
  (values (pieces-text (mail-pieces mail :brief t))))

(defun mail-render (buffer mail)
  "Show MAIL in BUFFER, a message's buffer: its text made of MAIL-PIECES, its
attachments buttons, those of the earlier messages of its conversation too,
point at its start."
  (let ((attachments (append (mail-attachments mail) (loop for (nil . more) in (mail-earlier mail) append more))))
    (multiple-value-bind (text spans buttons)
        (pieces-text (mail-pieces mail :open #'mail-open-attachment))
      (set-made-text buffer text :spans spans :buttons buttons)
      (setf (buffer-local buffer 'mail) mail
            ;; each attachment's button, (START END ATTACHMENT), for the keys acting on the one at point
            (buffer-local buffer 'mail-attachment-places)
            (loop for (start end) in buttons for attachment in attachments collect (list start end attachment))
            (buffer-point buffer) 0))))

(defun mail-show-message (mail name)
  "Show MAIL, a message read already (one attached to another), in a buffer
of its own called NAME (made unique)."
  (let ((buffer (make-buffer (unique-buffer-name (subject-shown name)))))
    (set-major-mode buffer 'outlook-view-mode)
    (setf (buffer-read-only-p buffer) t)
    (mail-render buffer mail)
    (show-buffer buffer)
    buffer))

;;; Read in the background

(define-record (mail-read-job (:include job)
                         (:constructor make-mail-read-job (buffer path &optional earlier own brief))
                         (:copier nil))
  "The message in the file at PATH being read for BUFFER, a job; MAIL, what was
read. EARLIER is the earlier messages of its conversation whose attachments
it shows, a function of no arguments giving them, each (PATH . WORDS), called
on the job's thread, or NIL. OWN is true when the mailbox reader wrote the
file, BRIEF when only as much is read as a preview shows (OUTLOOK-READ-FILE)."
  (path nil :documentation "The file of the message MAIL-READ-JOB reads.")
  (mail nil :documentation "What was read, a MAIL.")
  (earlier nil
           :documentation "A function giving the earlier messages of the conversation whose attachments it shows,
each (PATH . WORDS), on the job's thread; or NIL.")
  (own nil :documentation "True when the mailbox reader wrote the file MAIL-READ-JOB reads.")
  (brief nil :documentation "True when MAIL-READ-JOB reads only as much as a preview shows."))

(define-job-words mail-read-job
  :doing "Reading the message"
  :description (format nil "Reading ~a as a message" (native-file-name (mail-read-job-path job)))
  :verb "read the message"
  :left-words "nothing read"
  :at-exit :quiet)

(defmethod job-take-in ((job mail-read-job))
  "Show the message read, or say why it could not be."
  (show-reading-result job (mail-read-job-path job) (lambda (buffer) (mail-render buffer (mail-read-job-mail job)))
                       "~a could not be read as a message: ~a~%"))

(defvar *mail-previews* '()
  "The buffers showing a message in the preview beside a mailbox's list.")

(defun mail-attachment-held-apart (attachment path index)
  "A copy of ATTACHMENT, the one at INDEX among the attachments of the message
in the file at PATH, holding what is said of it and where its contents lie,
but not a message it is: that is read from PATH again when it is opened
\(MAIL-WITH-ATTACHMENT-CONTENTS)."
  (make-mail-attachment :name (mail-attachment-name attachment) :mime (mail-attachment-mime attachment)
                        :hidden (mail-attachment-hidden attachment) :content-id (mail-attachment-content-id attachment)
                        :why (mail-attachment-why attachment) :description (mail-attachment-description attachment)
                        :place (mail-attachment-place attachment)
                        :source (and (mail-attachment-message attachment) (cons path index))))

(defun mail-read-earlier (mail earlier)
  "Give MAIL the attachments of EARLIER, messages each (PATH . WORDS) in the
order they were sent, messages the mailbox's reader wrote: the latest
*MAIL-EARLIER-MOST* of them each read as such a message is, briefly
\(OUTLOOK-READ-FILE with OWN and BRIEF), those carrying attachments, each (WORDS .
ATTACHMENTS), the attachments held without their contents
\(MAIL-ATTACHMENT-HELD-APART); one that cannot be read left out. How many
were left out past the most is kept as its EARLIER-LEFT, and how many could
not be read (too large to be read briefly, or not as written) as its
EARLIER-UNREAD."
  (let ((left (max 0 (- (length earlier) *mail-earlier-most*))))
    (setf (mail-earlier-left mail) left
          (mail-earlier-unread mail) 0
          (mail-earlier mail)
          (loop for (path . words) in (nthcdr left earlier)
                for read = (handler-case (outlook-read-file path :own t :brief t)
                             (error () (incf (mail-earlier-unread mail)) nil))
                when (and read (mail-attachments read))
                  collect (cons words (loop for attachment in (mail-attachments read)
                                            for index from 0
                                            collect (mail-attachment-held-apart attachment path index)))))))

(defun mail-view-buffer (native &key safe name preview earlier own)
  "The buffer showing the message in the file at NATIVE (an Outlook item or a
saved mail), read in the background when there is none yet; called NAME, or
by the file's name; SAFE when the file is to be shown as text safely
\(\\[outlook-view-file-text]). With PREVIEW, one of its own for the preview beside
a mailbox's list (*MAIL-PREVIEWS*), its name saying so, a message of a
mailbox read only as far as a preview shows. EARLIER, a function
of no arguments giving the earlier messages of its conversation, each (PATH .
WORDS), is called in the background, and those messages are read with it for
their attachments (MAIL-READ-EARLIER). OWN when the mailbox reader wrote the
file, which is then not parsed here: what the reader wrote beside it is shown
\(OUTLOOK-READ-FILE)."
  (let ((name (format nil "~a~:[~; (preview)~]" (or (one-line name) (native-file-name native)) preview)))
    (reading-buffer (if preview '*mail-previews* '*mail-views*) (lambda (b) (car (buffer-local b 'mail-source))) native
                    name (format nil "Reading ~a...~%" name) 'outlook-view-mode
                    (lambda (buffer)
                      (setf (buffer-local buffer 'mail-source) (cons native safe))
                      (start-job-thread (make-mail-read-job buffer native earlier own preview)
                                        (lambda (job)
                                          (let ((mail (outlook-read-file (mail-read-job-path job)
                                                                         :own (mail-read-job-own job)
                                                                         :brief (mail-read-job-brief job))))
                                            (when (mail-p mail)
                                              (mail-read-earlier mail (let ((earlier (mail-read-job-earlier job)))
                                                                        (and earlier (funcall earlier)))))
                                            (setf (mail-read-job-mail job) mail)))
                                        :name "tuatara mail reading")))))

;;; Attachments

(defun mail-attachment-copy (attachment)
  "The path of the private copy of ATTACHMENT's octets (WRITE-PRIVATE-COPY),
for you alone and read only: made the first time, and again when it has gone."
  (let ((copy (mail-attachment-copy-path attachment)))
    (if (and copy (path-stamp copy))
        copy
        (setf (mail-attachment-copy-path attachment)
              (write-private-copy (attachment-file-name (mail-attachment-name attachment))
                                  (mail-attachment-contents attachment))))))

(defparameter *mail-attachment-views* '(pdf-view-visit office-view-visit image-view-visit)
  "The views an attachment is shown by, as a file of its kind is in rimu: a
PDF as its pages, an Office document as its pages drawn by LibreOffice (or
read as text), a picture as itself, each drawn shut in the sandbox. Each is
a function of a path and a function showing the buffer, returning the buffer
or NIL for a file it does not show.")

(define-record (mail-attachment-read-job (:include mail-read-job)
                                         (:constructor make-mail-attachment-read-job (buffer path attachment then))
                                         (:copier nil))
  "ATTACHMENT made ready to be opened in the background, a job: for a
message attached to an earlier message held without it
\(MAIL-ATTACHMENT-SOURCE), that earlier message, in the file at PATH, read
again; for one holding contents, the private copy of them made
\(MAIL-ATTACHMENT-COPY). THEN is called with ATTACHMENT once it is ready.
FRESH is the attachment as read again."
  (attachment nil :documentation "The attachment MAIL-ATTACHMENT-READ-JOB makes ready.")
  (then nil :documentation "What is done with the attachment once it is ready, a function of it.")
  (fresh nil :documentation "The attachment as read again, or NIL when it is not there."))

(define-job-words mail-attachment-read-job
  :doing "Reading the attachment"
  :description (format nil "Reading the attachment ~a"
                       (or (one-line (mail-attachment-name (mail-attachment-read-job-attachment job))) "(no name)"))
  :verb "read the attachment"
  :left-words "nothing read"
  :at-exit :quiet)

(defun mail-attachment-read-work (job)
  "Make the attachment of JOB, a MAIL-ATTACHMENT-READ-JOB, ready: the message
it came with read again (OUTLOOK-READ-FILE with OWN) when it is held apart,
then the private copy of its contents made, when it has contents and is no
message."
  (let* ((attachment (mail-attachment-read-job-attachment job))
         (source (mail-attachment-source attachment))
         (ready (if source
                    (let ((fresh (nth (cdr source)
                                      (mail-attachments (outlook-read-file (mail-read-job-path job) :own t)))))
                      (when (and fresh (equal (mail-attachment-name fresh) (mail-attachment-name attachment)))
                        (setf (mail-attachment-read-job-fresh job) fresh)))
                    attachment)))
    (when (and ready (null (mail-attachment-message ready)) (mail-attachment-has-contents-p ready))
      (mail-attachment-copy ready))))

(defmethod job-take-in ((job mail-attachment-read-job))
  "Give the attachment what was read of it and do what was asked with it, or
say why it could not be read."
  (let ((attachment (mail-attachment-read-job-attachment job))
        (fresh (mail-attachment-read-job-fresh job)))
    (cond ((not (eq (job-status job) :done))
           (message "~a could not be read: ~a" (one-line (mail-attachment-name attachment)) (job-ending-words job)))
          ((and (mail-attachment-source attachment) (null fresh))
           (message "~a is no longer in the message it came with" (one-line (mail-attachment-name attachment))))
          (t (when fresh
               (setf (mail-attachment-place attachment) (mail-attachment-place fresh)
                     (mail-attachment-message attachment) (mail-attachment-message fresh)
                     (mail-attachment-why attachment) (mail-attachment-why fresh)
                     (mail-attachment-copy-path attachment) (mail-attachment-copy-path fresh)
                     (mail-attachment-source attachment) nil))
             (funcall (mail-attachment-read-job-then job) attachment)))))

(defun mail-with-attachment-contents (attachment then)
  "Call THEN with ATTACHMENT once it is ready to be opened: at once for a
message read already or an attachment holding nothing; else after it is made
ready in the background (MAIL-ATTACHMENT-READ-WORK), a message attached to an
earlier message read again and the private copy of contents made, so that
nothing large is read or written while you wait."
  (let ((source (mail-attachment-source attachment)))
    (if (or source
            (and (null (mail-attachment-message attachment)) (mail-attachment-has-contents-p attachment)))
        (start-job-thread (make-mail-attachment-read-job (current-buffer) (and source (car source))
                                                         attachment then)
                          #'mail-attachment-read-work :name "tuatara mail reading")
        (funcall then attachment))))

(defun mail-open-attachment (attachment)
  "Open ATTACHMENT of a message shown, here: a message as one; any
other from its private copy (MAIL-ATTACHMENT-COPY), an Outlook item or a
saved mail as a message, a PDF, an Office document or a picture as rimu
shows it (*MAIL-ATTACHMENT-VIEWS*), the rest visited safely (read only,
nothing in it acted on, a binary one in the hex view). An Outlook item or a
saved mail among the attachments of a message of a mailbox that its reader
did not read as a message (one nested too deep) is visited safely too, never
parsed here. Nothing is saved where you keep your files."
  (mail-with-attachment-contents
   attachment
   (lambda (attachment)
     (let ((name (or (one-line (mail-attachment-name attachment)) "The attachment")))
       (cond ((mail-attachment-message attachment)
              (mail-show-message (mail-attachment-message attachment) name))
             ((mail-attachment-has-contents-p attachment)
              (let ((copy (mail-attachment-copy attachment)))
                (cond ((and (outlook-message-kind copy) (null (mail-attachment-place attachment)))
                       (show-buffer (mail-view-buffer copy :safe t)))
                      ((outlook-message-kind copy) (visit-path copy :safe t))
                      ((some (lambda (view) (funcall view copy (lambda (buffer) (show-buffer buffer))))
                             *mail-attachment-views*))
                      (t (visit-path copy :safe t)))
                (message "~a opened from a copy only you can read; ~
                          \\<outlook-view-mode>\\[outlook-open-attachment-outside] in the message opens it outside"
                         name)))
             (t (message "~a: ~a" name (or (mail-attachment-why attachment) "nothing to open"))))))))

(defun mail-attachment-at-point ()
  "The attachment whose button point is on in the message shown, or NIL."
  (let ((point (buffer-point (current-buffer))))
    (third (find-if (lambda (place) (and (<= (first place) point) (< point (second place))))
                    (buffer-local (current-buffer) 'mail-attachment-places)))))

(define-command outlook-open-attachment-outside (:cursors :once)
  "Open the attachment at point in the desktop's own program for its kind,
after asking: a copy of it only you can read, never the message, and only an
attachment of a kind that may be opened outside Tuatara (a picture, a PDF, a
sound, a video, an Office document, by its contents, with a name that
agrees; see *open-externally-kinds*). That program is not shut in the sandbox."
  (let ((attachment (mail-attachment-at-point)))
    (if (null attachment)
        (message (concatenate 'string "No attachment at point: "
                              "\\<outlook-view-mode>\\[forward-button] goes to the next"))
        (mail-with-attachment-contents
         attachment
         (lambda (attachment)
           (cond ((mail-attachment-message attachment)
                  (message "~a is a message: \\<outlook-view-mode>\\[push-button] opens it here"
                           (one-line (mail-attachment-name attachment))))
                 ((null (mail-attachment-has-contents-p attachment))
                  (message "~a: ~a"
                           (one-line (mail-attachment-name attachment))
                           (or (mail-attachment-why attachment) "nothing to open")))
                 (t (open-externally-file (mail-attachment-copy attachment)))))))))

(define-command outlook-view-file-text (:cursors :once)
  "Show the file of the message shown as its text, the file itself: opened
safely when the message was (one of a mailbox, an attachment), else as any
file is opened, as text. A message attached to another has no file of its
own."
  (let ((source (buffer-local (current-buffer) 'mail-source)))
    (cond ((null source) (message "This message is part of another: it has no file of its own"))
          ((cdr source) (visit-path (car source) :safe t))
          (t (visit-path-as-text (car source) nil (lambda (buffer) (show-buffer buffer)))))))

;;; As it looks

(defparameter *mail-page-style* "@page { size: 280mm 396mm; margin: 6mm }"
  "The pages a message is drawn on as it looks (CSS): as wide as a mail
program's window, about 1,000 pixels across, so that a message written wide
is not cut off; as long for their width as A4.")

(defparameter *mail-fetching-pattern*
  (concatenate 'string
               "(?i)(?:\\b(?:src|srcset|background|poster|data|ping)\\s*=\\s*"
               "(?:\"(?:[^\">]*,)?\\s*|'(?:[^'>]*,)?\\s*|[^\\s\"'<>=]*,)?"
               "|url\\(\\s*(?:[\"']\\s*)?|@import\\s+[\"']\\s*"
               "|<(?:link|image|use)\\b[^<>]*\\b(?:xlink:)?href\\s*=\\s*(?:[\"']\\s*)?)(?:https?:)?//")
  "What in a message's HTML, its entities read as the characters they stand
for, would fetch a picture, a style or the like from the internet when it is
shown: an address in src, srcset, background, poster, data or ping, in url( ),
after @import, or in the href of link, and of image and use in SVG. Never
fetched here, only counted. Written so that looking through HTML takes time in
proportion to it: no part of it looks past the quotation mark or the < that
ends what it is in, or past the space or = that ends a value not quoted.")

(defun mail-content-id (text)
  "TEXT, a Content-ID or what follows cid: in HTML, as the two are compared,
without its angle brackets and spaces, %XX read as the octets they stand for."
  (let ((id (string-trim '(#\< #\> #\Space #\Tab) text)))
    (percent-decoded id)))

(defun mail-page-html (html attachments directory)
  "HTML, a message's, made ready to be drawn from DIRECTORY: each picture it
shows from among ATTACHMENTS (cid:, by its Content-ID) written into DIRECTORY
and pointed to there, by a name of its own. Returns it, and as a second value
how many pictures, styles and the like it would fetch from the internet
\(*MAIL-FETCHING-PATTERN*), which drawing it never does."
  (let ((written (make-hash-table :test #'equal)) (count 0))
    (values (cl-ppcre:regex-replace-all
             "(?i)\\bcid:([^\"'\\s)>]+)" html
             (lambda (match id)
               (let* ((id (mail-content-id id))
                      (attachment (find-if (lambda (a) (and (mail-attachment-content-id a)
                                                            (mail-attachment-has-contents-p a)
                                                            (string= id
                                                                     (mail-content-id (mail-attachment-content-id a)))))
                                           attachments)))
                 (cond ((null attachment) match)
                       ((gethash attachment written))
                       (t (let* ((type (native-file-type (or (mail-attachment-name attachment) "")))
                                 (name (format nil "part-~d~@[.~a~]" (incf count)
                                               (and type (cl-ppcre:scan "^[A-Za-z0-9]{1,5}\\z" type) type))))
                            (write-new-file (path-join directory name) (mail-attachment-contents attachment))
                            (setf (gethash attachment written) name))))))
             :simple-calls t)
            (/ (length (cl-ppcre:all-matches *mail-fetching-pattern* (xml-text-value html #'html-entity-text))) 2))))

(defun mail-page-head (mail)
  "MAIL's headers (MAIL-HEADER-LINES) and its attachments' names as HTML, a
table drawn above the message as a mail program prints it, in the message's
own colours."
  (let ((names (loop for attachment in (mail-attachments mail)
                     unless (mail-attachment-hidden attachment)
                       collect (or (one-line (mail-attachment-name attachment)) "(no name)"))))
    (with-output-to-string (out)
      (format out "<table style=\"border-collapse:collapse;margin:0 0 4mm;width:100%;font:10pt sans-serif;~
                   border-bottom:1px solid currentColor\">")
      (loop for (label value face) in (append (mail-header-lines mail)
                                              (and names (list (list "Attachments" (format nil "~{~a~^; ~}" names)))))
            do (format out
                       "<tr><th style=\"text-align:left;vertical-align:top;padding:0 3mm 1mm 0;~
                                         white-space:nowrap\">~a</th>~
                            <td style=\"padding:0 0 1mm;overflow-wrap:anywhere;~
                                        font-weight:~:[normal~;bold~]\">~a</td></tr>"
                       (xml-escape label) (eq face :strong) (xml-escape value)))
      (format out "</table>"))))

(defun mail-page-foot (mail)
  "MAIL's internet headers whole, as they came, as HTML: a page of their own
after the message, or NIL when it has none."
  (when (mail-headers mail)
    (format nil
            "<div style=\"break-before:page;font:10pt sans-serif\">~
                 <p style=\"margin:0 0 3mm;font-weight:bold\">Internet headers</p>~
                 <pre style=\"margin:0;font:8pt monospace;white-space:pre-wrap;~
                             overflow-wrap:anywhere\">~a</pre></div>"
            (xml-escape (string-right-trim '(#\Newline) (remove #\Return (mail-headers mail)))))))

(defun mail-page-with-headers (html mail)
  "HTML, a message's, with MAIL's headers (MAIL-PAGE-HEAD) at the start of
its body, after its <body> tag, else after its <head>, else at its start,
after its doctype and <html> tag; and its internet headers (MAIL-PAGE-FOOT)
at the end of its body, before its last </body> tag, else its last </html>
tag, else at its end."
  (let ((start (or (nth-value 1 (cl-ppcre:scan "(?i)<body\\b[^>]*>" html))
                   (nth-value 1 (cl-ppcre:scan "(?i)</head\\s*>" html))
                   (nth-value 1 (cl-ppcre:scan "(?i)^\\s*(?:<!doctype[^>]*>\\s*)?(?:<html\\b[^>]*>)?" html))))
        (end (flet ((last-at (regex) (let ((all (cl-ppcre:all-matches regex html))) (and all (first (last all 2))))))
               (or (last-at "(?i)</body\\s*>") (last-at "(?i)</html\\s*>") (length html)))))
    (when (< end start) (setf end start))
    (concatenate 'string (subseq html 0 start) (mail-page-head mail) (subseq html start end)
                 (or (mail-page-foot mail) "") (subseq html end))))

(defun mail-pages-pdf (fd directory)
  "The PDF *OUTLOOK-PAGE-PROGRAM* (WeasyPrint) draws, shut in, of the message's
HTML open at the file descriptor (FD) (MAIL-PAGE-HTML), as a sealed file in
memory (SANDBOX-PDF): laid out as on a screen, as its markup says, the pictures
in DIRECTORY shown, your fonts used; nothing fetched, no script run. An error
saying why when it draws none."
  (sandbox-pdf *outlook-page-program*
               '("-q" "-p" "-m" "screen" "-e" "utf-8" "-u" "/tmp/parts/" "-s" "/tmp/page.css" "-" "-")
               fd
               :files (list (cons "/tmp/page.css" *mail-page-style*))
               :directories (list (cons (string-right-trim "/" directory) "/tmp/parts"))))

(define-record (mail-pages-job (:include job) (:constructor make-mail-pages-job (buffer mail)) (:copier nil))
  "The message MAIL, shown in BUFFER, being made ready to be drawn as it
looks, a job: PATH, its HTML written once ready (NIL for a message with
none); FETCHING, how many things it would fetch from the internet."
  (mail nil :documentation "The MAIL MAIL-PAGES-JOB makes ready to be drawn.")
  (path nil :documentation "The HTML written once ready, NIL for a message with none.")
  (fetching 0 :documentation "How many things the message would fetch from the internet."))

(define-job-words mail-pages-job
  :doing "Drawing the message"
  :description (format nil
                       "Drawing ~a as it looks"
                       (subject-shown (mail-subject (mail-pages-job-mail job)) "a message"))
  :verb "draw the message"
  :left-words "nothing drawn"
  :at-exit :quiet)

(defun mail-pages-ready (job)
  "Write the HTML of JOB's message, made ready (MAIL-PAGE-HTML), into a new
directory for you alone in the cache directory, with the pictures it shows."
  (let* ((mail (mail-pages-job-mail job))
         (html (funcall (mail-html mail))))
    (when html
      (let ((directory (new-private-directory (private-cache-directory "mail-pages/"))))
        (multiple-value-bind (ready fetching) (mail-page-html html (mail-attachments mail) directory)
          (setf (mail-pages-job-fetching job) fetching
                (mail-pages-job-path job)
                (write-new-file (path-join directory "message.html") (mail-page-with-headers ready mail))))))))

(defmethod job-take-in ((job mail-pages-job))
  "Show the message as it looks, as pages, or say why it is not."
  (let ((shown (job-buffer job)) (path (mail-pages-job-path job)) (fetching (mail-pages-job-fetching job)))
    (cond ((not (live-buffer-p shown)))
          ((not (eq (job-status job) :done)) (message "~a" (job-ending-words job)))
          ((null path) (message "Its HTML holds nothing to draw: it looks as its text"))
          (t (let ((pages (pdf-view-make path :make (lambda (fd) (mail-pages-pdf fd (parent-path path)))
                                               :reading (lambda (pages)
                                                          (declare (ignore pages))
                                                          (if (live-buffer-p shown)
                                                              (show-buffer shown)
                                                              (message "The message is closed")))
                                               :words (format nil
                                                              "A message as it looks, drawn by ~a~
                                                               ~[~:;, ~:*~:d thing~:p from the internet not fetched~]"
                                                              *outlook-page-program* fetching)
                                               :zoom :width)))
               (setf (buffer-name pages) (unique-buffer-name (format nil "~a (as it looks)" (buffer-name shown)))
                     (buffer-local shown 'mail-pages) pages)
               (show-buffer pages))))))

(define-command outlook-view-pages (:cursors :once)
  "Show the message shown as it looks, as pages: its HTML laid out as a
screen shows it, drawn by *outlook-page-program* (WeasyPrint) shut in the
sandbox, the pictures it holds in their places. Nothing is fetched from the
internet (the line over the pages says how many pictures and the like it
would fetch) and no script is run. \\`T' there comes back to the message.
A message of plain text alone looks as it is shown."
  (let* ((buffer (current-buffer))
         (mail (buffer-local buffer 'mail))
         (pages (buffer-local buffer 'mail-pages)))
    (cond ((null mail) (message "The message is still being read"))
          ((null (mail-html mail)) (message "Its text is plain: it looks as it is shown here"))
          ((live-buffer-p pages) (show-buffer pages))
          ((not (sandbox-find-program *outlook-page-program*))
           (message "Messages are drawn as they look by ~a, which is not installed (its package: weasyprint)"
                    *outlook-page-program*))
          (t (start-job-thread (make-mail-pages-job buffer mail) #'mail-pages-ready :name "tuatara mail pages")))))

;;; Opening, previews, self-check

(defun mail-visit (path show)
  "Show an Outlook item (.msg) or a saved mail (.eml) visited at PATH as a
message (MAIL-VIEW-BUFFER), with SHOW, a function of the buffer; one larger
than *OUTLOOK-LARGEST-FILE* is left to be opened as any file, saying why.
Returns the buffer, or NIL for a file of another kind."
  (let* ((native (file-view-path path))
         (kind (and native (outlook-message-kind native))))
    (when kind
      (let ((size (stamp-size (path-stamp native))))
        (if (> size *outlook-largest-file*)
            (progn
              (file-view-refuses "~a opens as text: it has more than *outlook-largest-file* octets"
                                 (native-file-name native))
              nil)
            (file-view-show native
                            (remove-if-not #'live-buffer-p *mail-views*)
                            (lambda (b) (car (buffer-local b 'mail-source)))
                            (lambda () (mail-view-buffer native)) show))))))

(defun outlook-preview-text (fd path size kind octets &optional list)
  "The preview of an Outlook item, a saved mail or a mailbox (a function of
*PREVIEW-TEXT-FUNCTIONS*, the file descriptor (FD), PATH, SIZE, KIND and OCTETS
as it gives them, LIST the list it is shown from when given): a message's
headers, attachments and the start of its text; a mailbox's size and how to
read it; NIL for any other file, and for a file Tuatara may not read itself
\(READ-HERE-P), such as one in a list opened safely."
  (let* ((name (native-file-name path))
         (type (native-file-type name)))
    (cond ((not (read-here-p path list)) nil)
          ((eq kind :pst) (mailbox-preview-words name size))
          ((and (<= size *outlook-largest-file*)
                (or (and (string-equal type "msg") (eq kind :ole))
                    (and (string-equal type "eml") (not (binary-head-p octets)))))
           (handler-case
               (let ((all (if (>= (length octets) size)
                              octets
                              (read-fd-octets fd :path path :size-hint size :most *outlook-largest-file*
                                                 :cancel (current-job-cancel) :offset 0))))
                 (mail-brief-text (if (eq kind :ole) (msg-read all :brief t) (eml-read all :brief t))))
             (error (e) (format nil "~a could not be read as a message: ~a" name e)))))))

(defun outlook-self-check-words ()
  "What reads Outlook's files here, as \\[self-check] says it."
  (format nil "Outlook items (.msg), saved mail (.eml) and mailboxes (.pst, .ost) by Tuatara; ~a"
          (program-self-check-words "messages as they look" (sandbox-find-program *outlook-page-program*)
                                    "install weasyprint")))
