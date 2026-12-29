;;;; test.lisp --- The outlook package: Outlook items, saved mail and mailboxes read safely.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test outlook
  :description "The outlook package: compound files read with every chain checked (loops, streams larger than
their chains, items nested deep or in a circle refused or cut short, never hanging); Outlook items read as
messages (sender, recipients, dates, plain, HTML and compressed RTF bodies, internet headers, attachments, an
attached item as a message, what the item says of itself); messages drawn as they look, shut in, nothing
fetched; internet mail (encoded words, quoted-printable,
base64, parts within parts, a boundary that never comes); attachments opened from private copies, the
original untouched; mailboxes read by the package's own reader in either format and every encoding, as
listed, written out and copied into new mailboxes, damaged ones read to the end saying what was wrong;
previews, self-check and load-package.")

;;; A compound file written, for the tests

(defstruct (cfbw-entry (:copier nil))
  "An entry of a compound file being written for the tests."
  name type octets child right (start #xFFFFFFFE) (size 0))

(defun cfb-test-octets (tree)
  "The octets of a compound file (sectors of 512 octets) holding TREE: a
storage (:storage NAME CHILD...) or a stream (:stream NAME OCTETS), the
first the root. Streams below 4,096 octets go in the mini stream."
  (let ((entries (make-array 0 :adjustable t :fill-pointer 0))
        (mini (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (mini-fat '()) (big '()))
    (labels ((add (node)
               (let* ((entry (make-cfbw-entry :name (second node) :type (if (eq (first node) :stream) 2 1)))
                      (index (vector-push-extend entry entries)))
                 (if (eq (first node) :stream)
                     (let ((octets (coerce (third node) '(vector (unsigned-byte 8)))))
                       (setf (cfbw-entry-octets entry) octets (cfbw-entry-size entry) (length octets)))
                     (let ((children (mapcar #'add (cddr node))))
                       (setf (cfbw-entry-child entry) (first children))
                       (loop for (a b) on children while b do (setf (cfbw-entry-right (aref entries a)) b))))
                 index)))
      (add tree)
      (setf (cfbw-entry-type (aref entries 0)) 5))
    ;; the small streams into the mini stream, the others in sectors of their own
    (loop for entry across entries
          for size = (cfbw-entry-size entry)
          when (and (= 2 (cfbw-entry-type entry)) (plusp size) (< size 4096))
            do (let ((first (floor (length mini) 64)) (count (ceiling size 64)))
                 (setf (cfbw-entry-start entry) first)
                 (loop for k below count do (push (if (< k (1- count)) (+ first k 1) #xFFFFFFFE) mini-fat))
                 (loop for o across (cfbw-entry-octets entry) do (vector-push-extend o mini))
                 (loop repeat (- (* 64 count) size) do (vector-push-extend 0 mini)))
          when (and (= 2 (cfbw-entry-type entry)) (>= size 4096))
            do (push entry big))
    (setf mini-fat (coerce (nreverse mini-fat) 'vector) big (nreverse big))
    (let* ((dir-count (ceiling (length entries) 4))
           (mini-fat-count (ceiling (length mini-fat) 128))
           (mini-count (ceiling (length mini) 512))
           (big-count (reduce #'+ big :key (lambda (e) (ceiling (cfbw-entry-size e) 512))))
           (others (+ dir-count mini-fat-count mini-count big-count))
           (fat-count (loop for f from 1 when (>= (* f 128) (+ others f)) return f))
           (total (+ fat-count others))
           (out (make-array (* 512 (1+ total)) :element-type '(unsigned-byte 8) :initial-element 0))
           (fat (make-array (* fat-count 128) :initial-element #xFFFFFFFF))
           (next fat-count))
      (labels ((put (at value count) (tuatara.text:octets-put-integer out value count :at at))
               (run (count) (let ((start next))
                              (dotimes (k count)
                                (setf (aref fat (+ start k)) (if (< k (1- count)) (+ start k 1) #xFFFFFFFE)))
                              (incf next count)
                              (if (plusp count) start #xFFFFFFFE)))
               (sector (n) (* 512 (1+ n))))
        (dotimes (k fat-count) (setf (aref fat k) #xFFFFFFFD))
        (let* ((dir-start (run dir-count))
               (mini-fat-start (run mini-fat-count))
               (mini-start (run mini-count)))
          (dolist (entry big) (setf (cfbw-entry-start entry) (run (ceiling (cfbw-entry-size entry) 512))))
          (setf (cfbw-entry-start (aref entries 0)) (if (plusp (length mini)) mini-start #xFFFFFFFE)
                (cfbw-entry-size (aref entries 0)) (length mini))
          ;; the header
          (replace out #(#xD0 #xCF #x11 #xE0 #xA1 #xB1 #x1A #xE1))
          (put 24 #x3E 2) (put 26 3 2) (put 28 #xFFFE 2) (put 30 9 2) (put 32 6 2)
          (put 44 fat-count 4) (put 48 dir-start 4) (put 56 4096 4)
          (put 60 (if (plusp mini-fat-count) mini-fat-start #xFFFFFFFE) 4) (put 64 mini-fat-count 4)
          (put 68 #xFFFFFFFE 4) (put 72 0 4)
          (dotimes (k 109) (put (+ 76 (* 4 k)) (if (< k fat-count) k #xFFFFFFFF) 4))
          ;; the FAT, the directory, the mini FAT, the mini stream, the large streams
          (loop for value across fat for k from 0 do (put (+ (sector 0) (* 4 k)) value 4))
          (loop for entry across entries
                for at from (sector dir-start) by 128
                do (let ((name (sb-ext:string-to-octets (cfbw-entry-name entry) :external-format :utf-16le)))
                     (replace out name :start1 at)
                     (put (+ at 64) (+ 2 (length name)) 2)
                     (put (+ at 66) (cfbw-entry-type entry) 1)
                     (put (+ at 67) 1 1)
                     (put (+ at 68) #xFFFFFFFF 4)
                     (put (+ at 72) (or (cfbw-entry-right entry) #xFFFFFFFF) 4)
                     (put (+ at 76) (or (cfbw-entry-child entry) #xFFFFFFFF) 4)
                     (put (+ at 116) (cfbw-entry-start entry) 4)
                     (put (+ at 120) (cfbw-entry-size entry) 8)))
          ;; unused entries of the last directory sector: no links
          (loop for k from (length entries) below (* 4 dir-count)
                do (let ((at (+ (sector dir-start) (* 128 k))))
                     (put (+ at 68) #xFFFFFFFF 4)
                     (put (+ at 72) #xFFFFFFFF 4)
                     (put (+ at 76) #xFFFFFFFF 4)))
          (loop for value across mini-fat for k from 0 do (put (+ (sector mini-fat-start) (* 4 k)) value 4))
          (replace out mini :start1 (sector mini-start))
          (dolist (entry big) (replace out (cfbw-entry-octets entry) :start1 (sector (cfbw-entry-start entry))))))
      out)))

;;; An Outlook item written, for the tests

(defun msg-test-storage (name properties &key (header 32) children)
  "A storage called NAME (:storage ...) for CFB-TEST-OCTETS laid out as an
Outlook item's: PROPERTIES, each (ID TYPE VALUE), TYPE #x001F a string,
#x0102 octets, #x0003 a number, #x000B a boolean, #x0040 a universal time,
#x000D a list of the nodes of a storage within; HEADER octets before the
fixed-size properties; CHILDREN, more nodes in it."
  (let ((fixed (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (streams '()))
    (dotimes (k header) (vector-push-extend 0 fixed))
    (flet ((entry (id type value)
             (let ((octets (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
               (tuatara.text:octets-put-integer octets (logior type (ash id 16)) 4 :at 0)
               (setf (aref octets 4) 6)
               (tuatara.text:octets-put-integer octets value 8 :at 8)
               (loop for o across octets do (vector-push-extend o fixed)))))
      (loop for (id type value) in properties
            for stream-name = (format nil "__substg1.0_~4,'0X~4,'0X" id type)
            do (ecase type
                 (#x001F (let ((octets (concatenate '(vector (unsigned-byte 8))
                                                    (tuatara.text:utf-16-octets value) #(0 0))))
                           (push (list :stream stream-name octets) streams)
                           (entry id type (length octets))))
                 (#x0102 (push (list :stream stream-name value) streams) (entry id type (length value)))
                 (#x0003 (entry id type (ldb (byte 32 0) value)))
                 (#x000B (entry id type (if value 1 0)))
                 (#x0040 (entry id type (* (+ value 9435484800) 10000000)))
                 (#x000D (push (list* :storage stream-name value) streams) (entry id type #xFFFFFFFF)))))
    (list* :storage name (list :stream "__properties_version1.0" (coerce fixed '(vector (unsigned-byte 8))))
           (append (nreverse streams) children))))

(defparameter *png-test-octets*
  (coerce '(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A #x00 #x00 #x00 #x0D #x49 #x48 #x44 #x52 #x00 #x00 #x00 #x01
            #x00 #x00 #x00 #x01 #x08 #x06 #x00 #x00 #x00 #x1F #x15 #xC4 #x89 #x00 #x00 #x00 #x0A #x49 #x44 #x41
            #x54 #x78 #x9C #x63 #x00 #x01 #x00 #x00 #x05 #x00 #x01 #x0D #x0A #x2D #xB4 #x00 #x00 #x00 #x00 #x49
            #x45 #x4E #x44 #xAE #x42 #x60 #x82)
          '(vector (unsigned-byte 8)))
  "A picture of one pixel, as a PNG.")

(defparameter *msg-test-sent* (encode-universal-time 0 15 20 6 10 2026 0)
  "When the test item was sent: 2026-10-06 20:15 UTC.")

(defun lzfu-test-octets (tokens)
  "Compressed RTF (LZFu) made of TOKENS, each an octet written as it is or
(OFFSET LENGTH), a reference into the dictionary; its end marked."
  (let ((body (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (write (length outlook::*lzfu-dictionary*))
        (raw 0)
        (tokens (append tokens (list :end))))
    (loop while tokens
          do (let ((control 0) (group '()))
               (dotimes (bit 8)
                 (let ((token (pop tokens)))
                   (when (null token) (return))
                   (cond ((eq token :end) (setf control (logior control (ash 1 bit))) (push (list (ash write 4)) group))
                         ((consp token)
                          (setf control (logior control (ash 1 bit)))
                          (push (list (logior (ash (first token) 4) (- (second token) 2))) group)
                          (incf write (second token)) (incf raw (second token)))
                         (t (push token group) (incf write) (incf raw)))
                   (setf write (logand write 4095))))
               (vector-push-extend control body)
               (dolist (item (nreverse group))
                 (if (consp item)
                     (tuatara.text:octets-put-integer body (first item) 2 :big-endian t)
                     (vector-push-extend item body)))))
    (let ((out (make-array (+ 16 (length body)) :element-type '(unsigned-byte 8) :initial-element 0)))
      (flet ((put (at value) (tuatara.text:octets-put-integer out value 4 :at at)))
        (put 0 (+ 12 (length body))) (put 4 raw) (put 8 #x75465A4C))
      (replace out body :start1 16)
      out)))

(defun rtf-test-tokens (text)
  "TEXT's octets as LZFu tokens written as they are."
  (coerce (sb-ext:string-to-octets text :external-format :latin-1) 'list))

(defun msg-test-octets (&key (body :plain) (inner-depth 1))
  "An Outlook item for the tests: sent by Kea Counter, to two, copied to one,
blind copied to one; its BODY plain text, HTML alone (:html) or compressed
RTF alone (:rtf); its internet headers; two attachments, a PNG and an
attached item nested INNER-DEPTH deep."
  (labels ((inner (depth)
             (msg-test-storage "__substg1.0_3701000D"
                               `((#x0037 #x001F ,(format nil "Inner subject ~d" depth))
                                 (#x001A #x001F "IPM.Note")
                                 (#x1000 #x001F ,(format nil "Inner body ~d" depth)))
                               :header 24
                               :children (when (< depth inner-depth)
                                           (list (msg-test-storage "__attach_version1.0_#00000000"
                                                                   '((#x3705 #x0003 5))
                                                                   :header 8 :children (list (inner (1+ depth)))))))))
    (cfb-test-octets
     (msg-test-storage
      "Root Entry"
      (append
       `((#x0037 #x001F "Kea survey results")
         (#x001A #x001F "IPM.Note")
         (#x0E07 #x0003 9)
         (#x0039 #x0040 ,*msg-test-sent*)
         (#x0E06 #x0040 ,(+ *msg-test-sent* 60))
         (#x0C1A #x001F "Kea Counter")
         (#x0C1F #x001F "/O=EXAMPLE/OU=FIRST/CN=RECIPIENTS/CN=KEA")
         (#x0C1E #x001F "EX")
         (#x5D01 #x001F "kea@example.org")
         (#x1035 #x001F "<survey-1@example.org>")
         (#x007D #x001F
                 ,(format nil
                          "Received: from mail.example.org by mx.example.net; Tue, 6 Oct 2026 20:15:30 +0000~c~cX-Origin: tested~c~c"
                                 #\Return #\Newline #\Return #\Newline)))
       (ecase body
         (:plain '((#x1000 #x001F "Twelve kea counted at dawn.")))
         (:html `((#x1013 #x0102
                          ,(sb-ext:string-to-octets "<html><head><meta charset='utf-8'><style>p{}</style><script>alert(1)</script></head><body><p>Kea &amp; kaka seen</p><p><a href='https://example.org/count'>the count</a></p><img src='https://example.org/track.png' alt='tracker'></body></html>"
                                                    :external-format
                                                    :utf-8))))
         (:rtf `((#x1009 #x0102
                         ,(lzfu-test-octets (append (list '(0 11))
                                                    (rtf-test-tokens "\\ansicpg1252 {\\fonttbl{\\f0 Arial;}}Kea \\'e9t\\'e9\\par \\u8364?done}"))))))))
      :children
      (list (msg-test-storage "__recip_version1.0_#00000000"
                              '((#x3001 #x001F "Ruru Canterbury") (#x39FE #x001F "ruru@example.org") (#x0C15 #x0003 1))
                              :header 8)
            (msg-test-storage "__recip_version1.0_#00000001"
                              '((#x3001 #x001F "Tui Rotorua") (#x39FE #x001F "tui@example.org") (#x0C15 #x0003 1))
                              :header 8)
            (msg-test-storage "__recip_version1.0_#00000002"
                              '((#x3001 #x001F "Weka Southland") (#x39FE #x001F "weka@example.org") (#x0C15 #x0003 2))
                              :header 8)
            (msg-test-storage "__recip_version1.0_#00000003"
                              '((#x3001 #x001F "Hidden Hoiho") (#x39FE #x001F "hoiho@example.org") (#x0C15 #x0003 3))
                              :header 8)
            (msg-test-storage "__attach_version1.0_#00000000"
                              `((#x3707 #x001F "kea.png") (#x3705 #x0003 1) (#x3701 #x0102 ,*png-test-octets*))
                              :header 8)
            (msg-test-storage "__attach_version1.0_#00000001" '((#x3705 #x0003 5)) :header 8 :children (list (inner 1))))))))

(defun write-test-octets (path octets)
  "Write OCTETS as the file at PATH; return PATH as a native string."
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets out))
  (namestring path))

(defun pst-test-head (rest)
  "The octets of a made-up Outlook data file: its mark, four octets of zero
where its checksum stands, \"SM\" and the text REST."
  (concatenate '(vector (unsigned-byte 8))
               (sb-ext:string-to-octets "!BDN" :external-format :latin-1)
               (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)
               (sb-ext:string-to-octets (concatenate 'string "SM" rest) :external-format :latin-1)))

(defun mail-test-text (mail)
  "MAIL as its buffer shows it."
  (values (tuatara.defaults::pieces-text (outlook::mail-pieces mail))))

(defun has (text part)
  "Check that TEXT holds PART."
  (true (search part text) "~s in~%~a" part text))

(defun point-to-line-of (buffer text)
  "Put the point of BUFFER at the start of its first line holding TEXT, so
that a test reaches a line of a list however many lines stand above it."
  (let* ((whole (tuatara.buffer:buffer-string buffer))
         (at (search text whole)))
    (assert at () "~s not in~%~a" text whole)
    (setf (tuatara.buffer:buffer-point buffer)
          (let ((start (position #\Newline whole :end at :from-end t)))
            (if start (1+ start) 0)))))

;;; Compound files

(define-test (outlook item-read)
    (let* ((mail (outlook::msg-read (msg-test-octets)))
         (text (mail-test-text mail)))
      (is string= "Kea survey results" (outlook::mail-subject mail))
      (is string= "Kea Counter <kea@example.org>" (outlook::mail-from mail))
      (is string= "Ruru Canterbury <ruru@example.org>, Tui Rotorua <tui@example.org>" (outlook::mail-to mail))
      (is string= "Weka Southland <weka@example.org>" (outlook::mail-cc mail))
      (is string= "Hidden Hoiho <hoiho@example.org>" (outlook::mail-bcc mail))
      (is = *msg-test-sent* (outlook::mail-sent mail))
      (is = (+ 60 *msg-test-sent*) (outlook::mail-received mail))
      (is eq :plain (outlook::mail-body-kind mail))
    (has text "Twelve kea counted at dawn.")
    (has text "Message-ID  <survey-1@example.org>")
    (has text "2026-10-06 20:15:00 UTC")
    ;; what an examiner looks for: the item's class, its flags, the sender as the item has it
    (has text "Item: IPM.Note")
    (has text "Flags: read, unsent (a draft)")
    (has text "Sender as the item says: Kea Counter </O=EXAMPLE/OU=FIRST/CN=RECIPIENTS/CN=KEA>")
    (has text "Sender address type: EX")
    (has text "Bodies it holds: plain text")
    (has text "Internet headers")
    (has text "Received: from mail.example.org")
    ;; its attachments: a picture by its contents, and an item attached, read as a message
    (has text "Attachments: 2")
    (has text "kea.png  67 B, PNG image, 1 × 1, 8-bit RGBA")
    (has text "Inner subject 1  a message")
      (let ((inner (outlook::mail-attachment-message (second (outlook::mail-attachments mail)))))
      (true inner)
        (is string= "Inner body 1" (outlook::mail-body inner)))
    ;; the brief text a preview shows
      (let ((brief (outlook::mail-brief-text mail)))
      (has brief "Kea survey results")
      (false (search "Internet headers" brief)))))

(define-test (outlook item-bodies)
  ;; HTML alone: read as text, nothing fetched, the script left out, the link's address said
    (let* ((mail (outlook::msg-read (msg-test-octets :body :html)))
           (body (outlook::mail-body mail)))
      (is eq :html (outlook::mail-body-kind mail))
    (has body "Kea & kaka seen")
    (has body "the count <https://example.org/count>")
    (has body "[picture: tracker; from https://example.org/track.png, not fetched]")
    (false (search "alert" body))
    (has (mail-test-text mail) "Text (HTML read as text)")
    (has (funcall (outlook::mail-html mail)) "<script>alert(1)</script>"))
  ;; \uN: a surrogate pair is one character, a half alone U+FFFD, a number past -65536 taken as RTF wraps it
  (flet ((codes (rtf) (map 'list #'char-code (outlook::rtf-text (tuatara.text:string-octets rtf)))))
    (is equal '(97 #x1F600 98) (codes "{\\rtf1\\ansi a\\u-10179?\\u-8704?b}"))
    (is equal '(97 #xFFFD 98) (codes "{\\rtf1\\ansi a\\u-10179?b}"))
    (is equal '(97 #xFFFD 98) (codes "{\\rtf1\\ansi a\\u-8704?b}"))
    (is equal '(97 #xFFFD) (codes "{\\rtf1\\ansi a\\u-10179?}"))
    (is equal '(97 #x7961 98) (codes "{\\rtf1\\ansi a\\u-99999?b}")))
  ;; a \uN in a group left out, or one whose group ends before its stand-in: the text after it whole
  (dolist (rtf '("{\\rtf1 {\\fonttbl{\\f0 Caf\\u233?;}}Hello}"
                 "{\\rtf1 {\\*\\generator Caf\\u233?;}Hello}"))
    (is string= "Hello" (outlook::rtf-text (tuatara.text:string-octets rtf)) "~a" rtf))
  (is string= "—Hello" (outlook::rtf-text (tuatara.text:string-octets "{\\rtf1 {\\b \\u8212}Hello}")))
  (is string= "Hello"
      (string-trim '(#\Newline #\Space)
                   (outlook::rtf-text (tuatara.text:string-octets
                                       (concatenate 'string "{\\rtf1\\fromhtml1 {\\*\\htmltag64 <p>}"
                                                    "\\htmlrtf {\\u8212?}\\htmlrtf0 Hello{\\*\\htmltag72 </p>}}")))))
  ;; RTF that keeps HTML gives it back; RTF of its own has none; plain text alone has none
  (multiple-value-bind (text html)
      (outlook::rtf-text (tuatara.text:string-octets "{\\rtf1\\ansi\\fromhtml1 {\\*\\htmltag64 <p style=\"color:red\">}Kea{\\*\\htmltag72 </p>}\\htmlrtf {\\par}\\htmlrtf0 }"))
    (is string= "Kea" (string-trim '(#\Newline) text))
    (is string= "<p style=\"color:red\">Kea</p>" (string-trim '(#\Space) html)))
  (false (funcall (outlook::mail-html (outlook::msg-read (msg-test-octets :body :rtf)))))
  (false (outlook::mail-html (outlook::msg-read (msg-test-octets))))
  ;; compressed RTF alone: taken out, a reference into the dictionary followed, its text read
  (is = 207 (length outlook::*lzfu-dictionary*))
  (let* ((mail (outlook::msg-read (msg-test-octets :body :rtf)))
         (body (outlook::mail-body mail)))
    (is eq :rtf (outlook::mail-body-kind mail))
    (is string= (format nil "Kea été~%€done") body))
  (is string=
      "{\\rtf1\\ansi"
      (tuatara.text:octets-latin-1 (outlook::lzfu-decompress (lzfu-test-octets (list '(0 11)))))))

(define-test (outlook crafted-compound-files)
  (let* ((good (msg-test-octets))
         (dir (tuatara.text:octets-integer good 48 4))
         (fat (* 512 (1+ (tuatara.text:octets-integer good 76 4)))))
    (flet ((refused (octets words)
             (let ((start (get-internal-real-time)))
                 (fail (outlook::msg-read octets))
                 (let ((said (handler-case (progn (outlook::msg-read octets) nil) (error (e) (princ-to-string e)))))
                 (true (and said (search words said)) "~s said ~s" words said))
               (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second))))))
      ;; a FAT whose chain comes back on itself
      (let ((loop (copy-seq good)))
        (tuatara.text:octets-put-integer loop dir 4 :at (+ fat (* 4 dir)))
        (refused loop "loops"))
      ;; a stream saying it holds more than its chain does: the subject's
        (let* ((cfb (outlook::cfb-read good))
               (subject (find "__substg1.0_0037001F" (outlook::cfb-entries cfb)
                              :key (lambda (e) (and e (outlook::cfb-entry-name e))) :test #'equal))
             (big (copy-seq good))
               (at (+ (* 512 (1+ dir)) (* 128 (outlook::cfb-entry-index subject)) 120)))
        (tuatara.text:octets-put-integer big 4000 4 :at at)
        (refused big "more than its"))
      ;; not a compound file, and one cut short
      (refused (make-array 600 :element-type '(unsigned-byte 8) :initial-element 0) "Not a compound file")
      (refused (subseq good 0 1024) "compound file")))
  ;; items attached within items, deeper than *outlook-nesting-limit*: read to it, the rest listed as not read
  (let* ((mail (outlook::msg-read (msg-test-octets :inner-depth 20)))
         (deepest mail))
    (loop for attachment = (car (last (outlook::mail-attachments deepest)))
          while (and attachment (outlook::mail-attachment-message attachment))
          do (setf deepest (outlook::mail-attachment-message attachment)))
    (has (outlook::mail-attachment-why (car (last (outlook::mail-attachments deepest)))) "nested too deep"))
  ;; an attached item made to hold the item it is in: read once, never round and round
  (let* ((good (msg-test-octets))
         (cfb (outlook::cfb-read good))
         (entries (outlook::cfb-entries cfb))
         (inner (find "__substg1.0_3701000D"
                      entries
                      :key (lambda (e) (and e (outlook::cfb-entry-name e)))
                      :test #'equal))
         (circle (copy-seq good))
         (at (+ (* 512 (1+ (tuatara.text:octets-integer good 48 4))) (* 128 (outlook::cfb-entry-index inner)) 76))
         (start (get-internal-real-time)))
    (tuatara.text:octets-put-integer circle (outlook::cfb-entry-child (aref entries 0)) 4 :at at)
    (let ((mail (outlook::msg-read circle)))
      (is string= "Kea survey results" (outlook::mail-subject mail)))
    (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)))))

;;; Internet mail

(defparameter *eml-test-text*
  (format nil "From: =?UTF-8?B?S8SBcmVhIEJpcmQ=?= <karearea@example.org>~@
To: Ruru <ruru@example.org>~@
Subject: =?iso-8859-1?Q?Caf=E9?= =?UTF-8?Q?_survey?=~@
Date: Tue, 6 Oct 2026 20:15:00 +1300~@
Message-ID: <eml-1@example.org>~@
Received: from a.example.org by b.example.org; Tue, 6 Oct 2026 07:16:00 -0000~@
X-Mailer: Feather 1.0~@
MIME-Version: 1.0~@
Content-Type: multipart/mixed; boundary=\"outer\"~@
~@
Preamble, not shown.~@
--outer~@
Content-Type: multipart/alternative; boundary=\"inner\"~@
~@
--inner~@
Content-Type: text/plain; charset=utf-8~@
Content-Transfer-Encoding: quoted-printable~@
~@
Caf=C3=A9 count: twelve =~@
kea.~@
--inner~@
Content-Type: text/html; charset=utf-8~@
Content-Transfer-Encoding: base64~@
~@
PHA+Q2Fmw6k8L3A+~@
--inner--~@
--outer~@
Content-Type: image/png~@
Content-Disposition: attachment; filename*=utf-8''r%C3%A9sum%C3%A9.png~@
Content-Transfer-Encoding: base64~@
~@
~a~@
--outer~@
Content-Type: message/rfc822~@
~@
From: Inner <inner@example.org>~@
Subject: Forwarded count~@
~@
Inner text.~@
--outer--~@
Epilogue.~%"
          (let ((o (coerce *png-test-octets* '(simple-array (unsigned-byte 8) (*)))))
            ;; in lines of 60, as mail writes it
            (let ((all (tuatara.text:base64-string o)))
              (format nil
                      "~{~a~^~%~}"
                      (loop for at from 0 below (length all) by 60 collect (subseq all at (min (length all) (+ at 60))))))))
  "A saved mail for the tests: encoded words, quoted-printable, base64, parts within parts, an attached picture and message.")

(define-test (outlook internet-mail)
  (let* ((mail (outlook::eml-read (sb-ext:string-to-octets *eml-test-text* :external-format :utf-8)))
         (text (mail-test-text mail)))
    (is string= "Kārea Bird <karearea@example.org>" (outlook::mail-from mail))
    (is string= "Café survey" (outlook::mail-subject mail))
    (is = (encode-universal-time 0 15 7 6 10 2026 0) (outlook::mail-sent mail))
    (is = (encode-universal-time 0 16 7 6 10 2026 0) (outlook::mail-received mail))
    (is eq :plain (outlook::mail-body-kind mail))
    (is string= (format nil "Café count: twelve kea.") (string-right-trim '(#\Newline) (outlook::mail-body mail)))
    ;; its HTML kept beside the plain text shown, for drawing it as it looks
    (is string= "<p>Café</p>" (funcall (outlook::mail-html mail)))
    (has text "X-Mailer: Feather 1.0")
    (has text "Content-Type: multipart/mixed")
    (false (search "Preamble" (outlook::mail-body mail)))
    (let ((attachments (outlook::mail-attachments mail)))
      (is = 2 (length attachments))
      (is string= "résumé.png" (outlook::mail-attachment-name (first attachments)))
      ;; an attachment is decoded only when its contents are asked for; its size is told before
      (false (outlook::mail-attachment-octets (first attachments)))
      (is = (length *png-test-octets*) (outlook::mail-attachment-size (first attachments)))
      (false (nth-value 1 (outlook::mail-attachment-words (first attachments))))
      (false (outlook::mail-attachment-octets (first attachments)))
      (is equalp *png-test-octets* (outlook::mail-attachment-contents (first attachments)))
      (is string= "Forwarded count" (outlook::mail-attachment-name (second attachments)))
      (is string=
          "Inner text."
          (string-right-trim '(#\Newline)
                             (outlook::mail-body (outlook::mail-attachment-message (second attachments)))))))
  ;; quoted-printable and base64 on their own
  (is string=
      "a=b é"
      (tuatara.text:charset-text (outlook::mime-quoted-printable-octets (sb-ext:string-to-octets (format nil "a=3Db =~%=C3=A9") :external-format :latin-1)) "utf-8"))
  (is string=
      "Man"
      (tuatara.text:octets-latin-1 (tuatara.text:base64-octets (sb-ext:string-to-octets (format nil "TW~%Fu")
                                                                                      :external-format
                                                                                      :latin-1))))
  (is string=
      "Ma"
      (tuatara.text:octets-latin-1
       (tuatara.text:base64-octets (sb-ext:string-to-octets "TWE=" :external-format :latin-1))))
  ;; a boundary that never comes: the body is the rest, and the message says so
  (let ((mail (outlook::eml-read (sb-ext:string-to-octets (format nil
                                                                  "Subject: broken~%Content-Type: multipart/mixed; boundary=\"gone\"~%~%Only text.~%")
                                                          :external-format
                                                          :utf-8))))
    (is string= "broken" (outlook::mail-subject mail))
    (true (some (lambda (note) (search "boundary" note)) (outlook::mail-notes mail))))
  ;; a closing line that never comes: the last part runs to the end
  (let ((mail (outlook::eml-read (sb-ext:string-to-octets (format nil
                                                                  "Content-Type: multipart/mixed; boundary=b~%~%--b~%Content-Type: text/plain~%~%cut short~%")
                                                          :external-format
                                                          :utf-8))))
    (has (outlook::mail-body mail) "cut short"))
  ;; a date of every kind, or none
  (is = (encode-universal-time 0 0 12 1 1 2026 0) (outlook::mail-date-time "1 Jan 26 12:00 GMT"))
  (false (outlook::mail-date-time "yesterday"))
  ;; headers in charsets of their own, and an unknown one read as the editor reads files
  (is string= "€" (outlook::mime-decode-words "=?windows-1252?Q?=80?="))
  (is string= "plain" (outlook::mime-decode-words "plain"))
  ;; a header folded over very many short lines, and a body of very many link
  ;; ends, are read at once rather than hanging the reader
  (let* ((lines 200000)
         (octets (sb-ext:string-to-octets
                  (with-output-to-string (out)
                    (format out "Subject: a")
                    (dotimes (i lines) (format out "~% b"))
                    (format out "~%~%Body.~%"))
                  :external-format :latin-1))
         (start (get-internal-real-time))
         (mail (outlook::eml-read octets)))
    (is = (+ 1 (* 2 lines)) (length (outlook::mail-subject mail)))
    (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))))
  (let* ((html (with-output-to-string (out) (dotimes (i 200000) (write-string "</a>x" out))))
         (start (get-internal-real-time))
         (text (outlook::html-text html)))
    (is = 200000 (length text))
    (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))))
  (is string= "Kea <https://example.org/>" (outlook::html-text "<a href=\"https://example.org/\">Kea</a>"))
  (is string= "https://example.org/" (outlook::html-text "<a href=\"https://example.org/\">https://example.org/</a>")))

;;; Seen and opened in the editor

(defun outlook-busy-p ()
  "True while a message or a mailbox is being read, or a message drawn as it looks."
  (or (some (lambda (job)
              (or (outlook::mail-read-job-p job) (outlook::mailbox-job-p job) (outlook::mail-pages-job-p job)))
            tuatara.runtime:*jobs*)
      (some (lambda (b) (let ((view (tuatara.defaults::pdf-view-of b)))
                          (and view
                               (or (tuatara.defaults::pdf-view-jobs view) (tuatara.defaults::pdf-view-text-job view)))))
            tuatara.defaults::*pdf-views*)))

(defun outlook-session (path steps &key (width 120) (height 40) cell-pixels)
  "Visit PATH with C-x C-f in an editor session, then do each of STEPS (keys,
or a function called there) once what is read in the background is done.
CELL-PIXELS has the frontend show pictures. Returns the frontend and the editor."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height :cell-pixels cell-pixels))
        (start (get-internal-real-time)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "")
    (tuatara.frontend.fake:fake-queue-keys f (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed path)))
    (labels ((check ()
               (if (and (outlook-busy-p) (< (- (get-internal-real-time) start) (* 30 internal-time-units-per-second)))
                   (progn (sleep 0.02) (tuatara.frontend.fake:fake-queue-event f #'check))
                   (when steps
                     (let ((step (pop steps)))
                       (if (functionp step)
                           (tuatara.frontend.fake:fake-queue-event f step)
                           (tuatara.frontend.fake:fake-queue-keys f step)))
                     (tuatara.frontend.fake:fake-queue-event f #'check)))))
      (tuatara.frontend.fake:fake-queue-event f #'check))
    (values f (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                            :buffer (tuatara.buffer:find-buffer "*scratch*")))))

(defun to-attachment (n)
  "A step for OUTLOOK-SESSION: point to the Nth attachment's button of the
message shown."
  (lambda ()
    (let ((place (nth n (tuatara.buffer:buffer-local (tuatara.command:current-buffer) 'outlook::mail-attachment-places))))
      (when place (setf (tuatara.buffer:buffer-point (tuatara.command:current-buffer)) (first place))))))

(define-test (outlook item-opened-attachments-safely)
  (with-test-directory (dir)
    (let* ((path (write-test-octets (merge-pathnames "survey.msg" dir) (msg-test-octets)))
           (before (tuatara.io:file-octets path))
           (stamp (tuatara.io:path-stamp path)))
      ;; visited: a message, read only
      (multiple-value-bind (f editor) (outlook-session path '())
        (declare (ignore f))
        (let ((buffer (session-buffer editor)))
          (is string= "survey.msg" (tuatara.buffer:buffer-name buffer))
            (true (tuatara.command::buffer-mode-named-p buffer 'outlook::outlook-view-mode))
          (true (tuatara.buffer:buffer-local buffer :read-only))
          (has (session-text editor) "Kea survey results")
          (tuatara.buffer:kill-buffer buffer)))
      ;; RET on the picture: its private copy shown as rimu shows it, a picture drawn in the sandbox
      (when (and (eq :ready (tuatara.io:sandbox-status)) (tuatara.defaults::find-image-decoder))
        (multiple-value-bind (f editor) (outlook-session path (list (to-attachment 0) "RET") :cell-pixels '(10 20))
          (declare (ignore f))
          (let* ((view (tuatara.defaults::image-view-of (session-buffer editor)))
                 (copy (and view (tuatara.defaults::image-view-path view))))
            (true view)
            (is string= "kea.png" (and copy (tuatara.io:native-file-name copy)))
            (tuatara.buffer:kill-buffer (session-buffer editor))
            (when (and copy (search "/opened/" copy)) (tuatara.io:delete-tree (tuatara.io:parent-path copy))))))
      ;; with no view for it, its private copy opened safely; on the item attached, a message
      (multiple-value-bind (f editor) (let ((outlook::*mail-attachment-views* '()))
                                        (outlook-session path (list (to-attachment 0) "RET")))
        (declare (ignore f))
        (let* ((shown (session-buffer editor))
               (copy (tuatara.io:native (tuatara.buffer:buffer-file shown))))
          (true (tuatara.io:safe-visit-p shown))
          (is string= "kea.png" (tuatara.io:native-file-name copy))
          (true (search "/opened/" copy))
          (is = #o400 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp copy))))
          (is equalp *png-test-octets* (tuatara.io:file-octets copy))
          (tuatara.buffer:kill-buffer shown)
          (when (search "/opened/" copy) (tuatara.io:delete-tree (tuatara.io:parent-path copy)))))
      (multiple-value-bind (f editor) (outlook-session path (list (to-attachment 1) "RET"))
        (declare (ignore f))
        (has (session-text editor) "Inner body 1")
          (true (tuatara.command::buffer-mode-named-p (session-buffer editor) 'outlook::outlook-view-mode)))
      ;; T: the file itself, as text
      (multiple-value-bind (f editor) (outlook-session path (list "C-c t"))
        (declare (ignore f))
        (is equal (tuatara.io:native path) (tuatara.io:native (tuatara.buffer:buffer-file (session-buffer editor)))))
      (dolist (b (copy-list tuatara.buffer:*buffers*))
          (when (tuatara.command::buffer-mode-named-p b 'outlook::outlook-view-mode) (tuatara.buffer:kill-buffer b)))
      ;; the item itself never touched
      (is equalp before (tuatara.io:file-octets path))
      (is = (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-mtime (tuatara.io:path-stamp path)))))
  ;; names an attachment gives made a name of a file alone
  (is string= "passwd" (tuatara.defaults::attachment-file-name "../../etc/passwd"))
  (is string= "b.exe" (tuatara.defaults::attachment-file-name "a\\b.exe"))
  (is string= "attachment" (tuatara.defaults::attachment-file-name ".."))
  (is string= "attachment" (tuatara.defaults::attachment-file-name nil)))

(define-test (outlook saved-mail-opened)
  (with-test-directory (dir)
    (let ((path (write-test-octets (merge-pathnames "count.eml" dir)
                                   (sb-ext:string-to-octets *eml-test-text* :external-format :utf-8))))
      (multiple-value-bind (f editor) (outlook-session path '())
        (declare (ignore f))
        (has (session-text editor) "Café survey")
        (has (session-text editor) "résumé.png")
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      ;; T shows its text, as any file is opened
      (multiple-value-bind (f editor) (outlook-session path (list "C-c t"))
        (declare (ignore f))
        (has (session-text editor) "Content-Transfer-Encoding: quoted-printable")
        (dolist (b (copy-list tuatara.buffer:*buffers*))
            (when (or (tuatara.command::buffer-mode-named-p b 'outlook::outlook-view-mode) (eq b (session-buffer editor)))
            (tuatara.buffer:kill-buffer b)))))))

;;; As it looks

(define-test (outlook html-made-ready)
  ;; a picture shown by its Content-ID written beside the HTML and pointed to; one of no attachment left as it is
  (with-test-directory (dir)
    (let* ((directory (namestring dir))
           (picture (outlook::make-mail-attachment :name "kea.png"
                                                   :octets *png-test-octets*
                                                   :content-id "<kea%401@example.org>"))
           (other (outlook::make-mail-attachment :name "notes.txt" :octets (tuatara.text:string-octets "notes")))
           (html "<img src=\"cid:kea@1@example.org\"><img src='CID:kea%401@example.org'><img src=\"cid:gone\"><img src=\"https://example.org/track.png\"><div style=\"background:url( 'http://example.org/b.gif')\"></div><link rel=stylesheet href=\"//example.org/s.css\"><a href=\"https://example.org/\">a link</a>"))
      (multiple-value-bind (ready fetching) (outlook::mail-page-html html (list other picture) directory)
        (has ready "<img src=\"part-1.png\"><img src='part-1.png'><img src=\"cid:gone\">")
        ;; the picture, the background and the style would be fetched; a link is never followed
        (is = 3 fetching)
        (is equal '("part-1.png") (mapcar #'first (tuatara.io:directory-entries directory)))
        ;; srcset, object data, an SVG image or use, an address with an entity in it, url(&quot;...&quot;)
        (is = 6 (nth-value 1 (outlook::mail-page-html
                              (concatenate 'string
                                           "<img srcset=\"a.png 1x, https://example.org/b.png 2x\">"
                                           "<object data=\"//example.org/o\"></object>"
                                           "<svg><image href=\"https://example.org/i.png\"/>"
                                           "<use xlink:href=\"https://example.org/u.svg#a\"/></svg>"
                                           "<img src=\"&#104;ttps://example.org/e.png\">"
                                           "<p style=\"background:url(&quot;https://example.org/q.gif&quot;)\">x</p>")
                              '() (concatenate 'string directory "more/"))))
        (is equalp *png-test-octets* (tuatara.io:file-octets (merge-pathnames "part-1.png" dir))))
      ;; a name an attachment gives is never used but for a plain ending
      (let ((odd (outlook::make-mail-attachment :name "x.p/n g" :octets *png-test-octets* :content-id "odd")))
        (has (outlook::mail-page-html "<img src=cid:odd>" (list odd) directory) "src=part-1>")))))

(define-test (outlook page-head)
  ;; the headers drawn at the start of the body, written as text, never as markup
  (let ((mail (outlook::make-mail :from "Kea <kea@example.org>" :subject "Tui & </td><script>x</script>"
                                  :attachments (list (outlook::make-mail-attachment :name "kea.png")
                                                     (outlook::make-mail-attachment :name "logo.png" :hidden t)))))
    (flet ((head-at (html) (search "<table" (outlook::mail-page-with-headers html mail))))
      (is = 20 (head-at "<html><body class=a><p>x</p></body></html>"))
      (is = 19 (head-at "<html><head></head><p>x</p></html>"))
      ;; after the body's tag, not the end of the head before it
      (is = 49 (head-at "<html><head><title>t</title></head><body class=a><p>x</p></body></html>"))
      (is = 21 (head-at "<!DOCTYPE html><html><p>x</p></html>"))
      (is = 0 (head-at "<p>x</p>")))
    (let ((head (outlook::mail-page-head mail)))
      (has head "Kea &lt;kea@example.org&gt;")
      (has head "Tui &amp; &lt;/td&gt;&lt;script&gt;")
      (false (search "<script" head))
      (has head "kea.png")
      (false (search "logo.png" head)))
    ;; the internet headers on a page of their own, before the last end of the body
    (false (outlook::mail-page-foot mail))
    (setf (outlook::mail-headers mail)
          (format nil "Received: from <mx>~c~cX-Note: a & b~c~c" #\Return #\Newline #\Return #\Newline))
    (let ((foot (outlook::mail-page-foot mail)))
      (has foot "Received: from &lt;mx&gt;
X-Note: a &amp; b</pre>")
      (flet ((foot-before (html tail) (let ((all (outlook::mail-page-with-headers html mail)))
                                        (is = (- (length all) (length tail)) (+ (search foot all) (length foot))))))
        (foot-before "<html><body><p>x</p></body><!-- </body> --></BODY></html>" "</BODY></html>")
        (foot-before "<html><p>x</p></html>" "</html>")
        (foot-before "<p>x</p>" "")
        ;; an end of the body before its start: both after the start
        (foot-before "</body><body><p>x</p>" "<p>x</p>")))))

(defun mail-pages-drawn-p ()
  "True when messages can be drawn as they look here: the sandbox ready,
WeasyPrint installed in it and a program drawing PDFs."
  (and (eq :ready (tuatara.io:sandbox-status))
       (tuatara.io:sandbox-find-program outlook::*outlook-page-program*)
       (tuatara.defaults::find-pdf-decoder)))

(define-test (outlook item-drawn-as-it-looks)
  (with-test-directory (dir)
    (let* ((html (write-test-octets (merge-pathnames "survey.msg" dir) (msg-test-octets :body :html)))
           (plain (write-test-octets (merge-pathnames "plain.msg" dir) (msg-test-octets)))
           (before (tuatara.io:file-octets html)))
      ;; plain text alone looks as it is shown
      (multiple-value-bind (f editor) (outlook-session plain (list "C-c p"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Its text is plain"))
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      ;; where WeasyPrint is not, it says what to install
      (let ((outlook::*outlook-page-program* "no-such-weasyprint"))
        (multiple-value-bind (f editor) (outlook-session html (list "C-c p"))
          (true (tuatara.frontend.fake:fake-frame-showing f "no-such-weasyprint, which is not installed"))
          (tuatara.buffer:kill-buffer (session-buffer editor))))
      (if (not (mail-pages-drawn-p))
          (skip "WeasyPrint, the sandbox or a program for PDFs is not here" (true t))
          ;; P: its HTML drawn as pages, shut in, the script not run and nothing fetched; T back to the message
          (let ((pages nil) (back nil))
            (multiple-value-bind (f editor)
                (outlook-session html (list "C-c p" (lambda () (setf pages (tuatara:current-buffer))) "T"
                                            (lambda () (setf back (tuatara:current-buffer)))))
              (declare (ignore f))
              (is string= "survey.msg (as it looks)" (tuatara.buffer:buffer-name pages))
              (true (tuatara.command::buffer-mode-named-p pages 'tuatara.defaults::pdf-view-mode))
              (let ((text (tuatara.buffer:buffer-string pages)))
                (has text "Kea & kaka seen")
                ;; its headers above it, as a mail program prints it
                (has text "Kea survey results")
                (has text "Ruru Canterbury")
                (has text "X-Origin: tested")
                (false (search "alert" text)))
              (let ((view (tuatara.defaults::pdf-view-of pages)))
                ;; the message, then its internet headers on a page of their own
                (is = 2 (tuatara.defaults::pdf-view-pages view))
                ;; fitted to the window's width, to be read
                (is eq :width (tuatara.defaults::pdf-view-zoom view))
                (has (tuatara.defaults::pdf-view-words view) "1 thing from the internet not fetched"))
              (true (tuatara.command::buffer-mode-named-p back 'outlook::outlook-view-mode))
              ;; its HTML written for you alone, beside nothing of yours
              (let ((written (tuatara.defaults::pdf-view-path (tuatara.defaults::pdf-view-of pages))))
                (true (search "/mail-pages/" written))
                (is = #o400 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp written))))
                (tuatara.io:delete-tree (tuatara.io:parent-path written)))
              (dolist (b (list pages (session-buffer editor) back))
                (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b))))))
      (is equalp before (tuatara.io:file-octets html)))))

;;; Mailboxes made and read for the tests

(defun pst-test-message (i)
  "A message for the tests to write, numbered I: Unicode in its subject, names and text, an HTML
body, two recipients, an attachment of I times 3,000 octets for an even I, a body of more than 3,580
octets for each fifth, and a message attached to the first."
  (outlook::make-pst-message
   :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                     (outlook::pst-property #x0037001F (format nil "Kea survey ~d — ūnga ✓ 😀" i))
                     (outlook::pst-property #x0042001F "Tūī Bird") (outlook::pst-property #x0065001F "tui@example.org")
                     (outlook::pst-property #x0064001F "SMTP")
                     (outlook::pst-property #x00390040
                                            (outlook::universal-time-filetime (encode-universal-time 0 15 9 30 4 2026 0)))
                     (outlook::pst-property #x0E070003 (if (evenp i) 1 0))
                     (outlook::pst-property #x1000001F
                                            (format nil "Hello ~d~%ūnga~%~a" i
                                                    (if (zerop (mod i 5)) (make-string 4000 :initial-element #\k) "")))
                     (outlook::pst-property #x10130102
                                            (tuatara:string-octets (format nil "<p>Hello <b>~d</b> ūnga</p>" i)))
                     (outlook::pst-property #x007D001F
                                            (format nil "From: Tui <tui@example.org>~%~
                                                         To: Kaka <kaka@example.org>, Second <second@example.org>~%~
                                                         Subject: Kea survey ~d~%Date: Thu, 30 Apr 2026 09:15:00 +0000~%~
                                                         Message-ID: <m~d@example.org>~%"
                                                    i i)))
   :recipients (loop for (name address kind) in '(("Kākā" "kaka@example.org" 1) ("Second" "second@example.org" 2))
                     collect (list (outlook::pst-property #x3001001F name) (outlook::pst-property #x3003001F address)
                                   (outlook::pst-property #x3002001F "SMTP") (outlook::pst-property #x0C150003 kind)))
   :attachments (append
                 (when (evenp i)
                   (list (list (outlook::pst-property #x3707001F (format nil "notes ū ~d.txt" i))
                               (outlook::pst-property #x370E001F "text/plain")
                               (outlook::pst-property
                                #x37010102 (let ((octets (make-array (* 3000 (1+ i)) :element-type '(unsigned-byte 8))))
                                             (dotimes (k (length octets) octets)
                                               (setf (aref octets k) (mod (* k 7) 251))))))))
                 (when (zerop i)
                   (list (list (outlook::pst-property #x3707001F "inner") (outlook::pst-property #x37050003 5)
                               (cons #x3701000D (pst-test-message 1))))))))

(defun pst-test-write (directory name count &key (encoding :permute) (format :unicode) (each #'pst-test-message))
  "Write a mailbox called NAME in DIRECTORY of COUNT messages (EACH of a number, PST-TEST-MESSAGE as
standard) in Inbox, and the first message again in Inbox/Birds, its blocks ENCODING, in FORMAT;
return its path."
  (tuatara:call-with-free-file directory name
                               (lambda (fd path)
                                 (outlook::write-pst fd path "Tests"
                                                     (list (cons '("Inbox") (loop for i below count collect i))
                                                           (cons '("Inbox" "Birds") (list 0)))
                                                     :encoding encoding :format format :each each)
                                 path)))

(defun pst-test-mailbox (directory pst)
  "The mailbox at PST read for a list as one opened is (its items written into DIRECTORY): its list
buffer, rendered, and its job."
  (let* ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "kea.pst (mailbox)")))
         (job (outlook::make-mailbox-job list pst (namestring (ensure-directories-exist directory)))))
    (outlook::mailbox-work job)
    (tuatara.modes:set-major-mode list 'outlook::outlook-mailbox-mode)
    (setf (tuatara.buffer:buffer-local list 'outlook::mailbox-path) pst)
    (outlook::mailbox-render list job)
    (values list job)))

(defun pst-test-listed (job)
  "What the list of the mailbox JOB read holds, each (FOLDER SUBJECT . ATTACHMENTS): FOLDER as listed,
SUBJECT the item's, ATTACHMENTS how many."
  (loop for (folder . items) in (outlook::mailbox-job-folders job)
        append (loop for item in items
                     collect (list* folder (outlook::mailbox-item-subject item)
                                    (outlook::mailbox-item-attachments item)))))

(defun wait-for-mail-reading ()
  "Wait, a few seconds at most, till no message is being read."
  (let ((until (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
    (loop while (and (some (lambda (job) (and (outlook::mail-read-job-p job) (tuatara.runtime:job-running-p job)))
                           tuatara.runtime:*jobs*)
                     (< (get-internal-real-time) until))
          do (sleep 0.01))))

(defun wait-for-mailbox-export ()
  "Wait, a few seconds at most, till no messages are being copied out of a mailbox."
  (let ((until (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
    (loop while (and (some (lambda (job) (and (outlook::mailbox-export-job-p job) (tuatara.runtime:job-running-p job)))
                           tuatara.runtime:*jobs*)
                     (< (get-internal-real-time) until))
          do (sleep 0.01))))

;;; Mailboxes

(defun put-test-file (path text)
  "Write TEXT at PATH, its directories made."
  (ensure-directories-exist path)
  (write-test-octets path (sb-ext:string-to-octets text :external-format :utf-8)))

(defun put-test-message (path text &key msg (folder ""))
  "Write TEXT, a string or octets, at PATH as the mailbox's reader writes a
message, its directories made, and beside it what the reader writes of it for
the editor (MAILBOX-WRITE-MESSAGE-DATA): MSG the octets of the same message as
an Outlook item, or NIL, and FOLDER the path of its folder."
  (let ((octets (if (stringp text) (sb-ext:string-to-octets text :external-format :utf-8) text)))
    (write-test-octets (ensure-directories-exist path) octets)
    (outlook::mailbox-write-message-data (namestring path) octets msg folder)))

(define-test (outlook message-too-large-for-its-json-leaves-no-pieces)
  ;; the pieces of a message whose JSON is past *MAIL-DATA-MESSAGE-MOST* are taken back, not left in the file
  (let ((text (format nil "Subject: Kea~%~%~a~%" (make-string 20000 :initial-element #\k)))
        (sizes '()))
    (dolist (most (list (* 16 1024 1024) 10))
      (with-test-directory (dir)
        (let ((path (merge-pathnames "1.eml" dir))
              (outlook::*mail-data-message-most* most))
          (put-test-message path text)
          (push (length (tuatara:file-octets (outlook::mail-data-path path))) sizes))))
    (true (> (second sizes) 35000))
    (true (< (first sizes) 25000))))

(define-test (outlook mailbox-keys-as-every-list)
  ;; a mailbox opens, steps and marks with the keys of every list, by Tuatara's own commands
  (let ((map (tuatara.modes:mode-keymap 'outlook::outlook-mailbox-mode)))
    (flet ((bound (keys) (tuatara.command:lookup-key map (tuatara.frontend:parse-key-sequence keys))))
      (is eq 'tuatara.defaults::list-visit (bound "RET"))
      (is eq 'tuatara.defaults::list-visit (bound "l"))
      (is eq 'tuatara.defaults::list-visit-other (bound "o"))
      (is eq 'tuatara.defaults::list-next-entry (bound "n"))
      (is eq 'tuatara.defaults::list-previous-entry (bound "p"))
      (is eq 'tuatara.defaults::list-mark-entry (bound "m")))))

(define-test (outlook mailbox-listed)
  ;; what reading a mailbox writes, made by hand
  (with-test-directory (dir)
    (let* ((out (merge-pathnames "out/" dir))
           (pst (write-test-octets (merge-pathnames "archive.pst" dir)
                                   (pst-test-head "")))
           (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
             (job (outlook::make-mailbox-job buffer pst (namestring out))))
      (put-test-message (merge-pathnames "Outlook Data File/Inbox/1.eml" out)
                        (format nil "From: Kea <kea@example.org>~%Subject: First~%~
                                     Date: Tue, 6 Oct 2026 09:00:00 +0000~%~%one~%"))
      (put-test-message (merge-pathnames "Outlook Data File/Inbox/2.eml" out) *eml-test-text*)
      (put-test-message (merge-pathnames "Outlook Data File/Inbox/10.eml" out) (format nil "Subject: Tenth~%~%ten~%"))
      (put-test-file (merge-pathnames "Outlook Data File/Contacts/1.vcf" out)
                     (format nil "BEGIN:VCARD~%FN:Kea~%END:VCARD~%"))
      (sb-posix:symlink "/etc/passwd" (namestring (merge-pathnames "Outlook Data File/Inbox/3.eml" out)))
      (is eq :pst (nth-value 1 (tuatara.io:octets-kind (tuatara.io:file-head pst))))
        (outlook::mailbox-list job)
        (let ((folders (outlook::mailbox-job-folders job)))
        (is equal '("Outlook Data File/Contacts" "Outlook Data File/Inbox") (mapcar #'car folders))
        ;; in the order of their numbers, the link passed over
          (is equal '("First" "Café survey" "Tenth") (mapcar #'outlook::mailbox-item-subject (cdr (second folders))))
          (is equal '(0 2 0) (mapcar #'outlook::mailbox-item-attachments (cdr (second folders))))
          (is string= "1.vcf" (outlook::mailbox-item-subject (first (cdr (first folders))))))
        (tuatara.modes:set-major-mode buffer 'outlook::outlook-mailbox-mode)
        (outlook::mailbox-render buffer job)
      (let ((text (tuatara.buffer:buffer-string buffer)))
        (has text "Outlook mailbox archive.pst")
        (has text "4 items in 2 folders")
        (has text "▾ Outlook Data File/Inbox (3)")
        (has text "2026-10-06")
        (has text "Café survey"))
      ;; each line its item
      (let ((item (tuatara.defaults::entry-member (tuatara.defaults::list-entry-at buffer
                                                                                   (tuatara.buffer:buffer-point buffer)))))
          (true (outlook::mailbox-item-p item)))
      (tuatara.buffer:kill-buffer buffer))))

(defun kept-mailbox-entry (pst &key (key (outlook::mailbox-cache-key (tuatara.defaults::file-sha256 pst))))
  "An entry of the cache holding what reading the mailbox PST would have
written, noted as whole, found by KEY: one message in its Inbox."
  (let ((entry (tuatara:make-cache-entry "mailbox" key "archive.pst")))
    (put-test-message (merge-pathnames "mail/Outlook Data File/Inbox/1.eml" entry)
                      (format nil "From: Kea <kea@example.org>~%Subject: Kept~%~%one~%"))
    (tuatara:note-cache-entry entry :facts (format nil "listed ~a" (namestring pst)))
    entry))

(defmacro with-reader-watched ((calls) &body body)
  "Run BODY with CALLS counting what the reader would have read: where the
files MAILBOX-READ-PST is given open really are, the most recent first, one
message written for each instead."
  `(let ((,calls '()))
     (sb-int:encapsulate 'outlook::mailbox-read-pst 'watched
                         (lambda (function job fd)
                           (declare (ignore function))
                           (push (tuatara.io:fd-real-path fd) ,calls)
                           (put-test-message (merge-pathnames "Outlook Data File/Inbox/1.eml"
                                                              (outlook::mailbox-job-directory job))
                                             (format nil "Subject: Fresh~%~%two~%"))
                           (values :done '() nil nil)))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'outlook::mailbox-read-pst 'watched))))

(define-test (outlook mailbox-listed-again-without-reading)
  ;; opened again, a mailbox is listed from what was written of it before, kept in the cache by its sum
  ;; and the options it was read with; read with other options, it is read anew; closing the list
  ;; leaves what was written in the cache
  (with-test-directory (dir)
    (let* ((pst (write-test-octets (merge-pathnames "archive.pst" dir)
                                   (pst-test-head "kept")))
           (entry (kept-mailbox-entry pst)))
      (with-reader-watched (calls)
        (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
               (job (outlook::make-mailbox-job buffer (namestring pst) nil)))
          (outlook::mailbox-work job)
          (false calls "not read again")
          (is equal '("Kept") (mapcar #'outlook::mailbox-item-subject (cdr (first (outlook::mailbox-job-folders job)))))
          (true (uiop:string-prefix-p entry (outlook::mailbox-job-directory job)) "listed from the kept entry")
          (tuatara.buffer:kill-buffer buffer)
          (is eq :directory (tuatara.io:path-kind entry :follow nil) "kept once the list is closed"))
        ;; listed again: the text searched in each message, written by the reader, is read as it is, never
        ;; written again
        (let* ((text (merge-pathnames "mail/Outlook Data File/Inbox/.1.data" entry))
               (inode (sb-posix:stat-ino (sb-posix:stat text)))
               (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
               (job (outlook::make-mailbox-job buffer (namestring pst) nil)))
          (outlook::mailbox-work job)
          (is = inode (sb-posix:stat-ino (sb-posix:stat text)) "the text not written again")
          (tuatara.buffer:kill-buffer buffer))
        (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
               (job (outlook::make-mailbox-job buffer (namestring pst) nil))
               (tuatara-user:*outlook-include-deleted* (not tuatara-user:*outlook-include-deleted*)))
          (outlook::mailbox-work job)
          (is = 1 (length calls) "read with other options: read again")
          (is equal '("Fresh") (mapcar #'outlook::mailbox-item-subject (cdr (first (outlook::mailbox-job-folders job)))))
          (true (tuatara:find-cache-entry "mailbox" (outlook::mailbox-cache-key (outlook::mailbox-job-sum job)))
                "what it wrote kept too")
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (outlook remote-mailbox-read-in-place)
  ;; a mailbox read from another machine: the reader reads Tuatara's copy of it in place, no second copy
  ;; made, the copy checked to be as read after and kept so; one changed meanwhile is refused, and the
  ;; changed copy is left where it is
  (let* ((name "/ssh:box:/cases/archive.pst")
         (entry (tuatara:make-cache-entry "remote" name name))
         (copy (namestring (merge-pathnames "archive.pst" entry))))
    (write-test-octets copy (pst-test-head "remote"))
    (tuatara:note-cache-entry entry
                              :facts (tuatara.defaults::remote-copy-facts '(:size 17 :mtime 1795000000) copy :all))
    (is string= name (tuatara:remote-copy-origin copy))
    (unwind-protect
         (with-reader-watched (calls)
           (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
                  (job (outlook::make-mailbox-job buffer copy nil)))
             (outlook::mailbox-work job)
             (is equal (list (namestring (truename copy))) calls "the copy itself read")
             (true (tuatara.defaults::cache-directory-in-use-p entry) "the copy held while the list is open")
             (is string= (format nil "listed ~a" name)
                 (nth-value 1 (tuatara:find-cache-entry "mailbox"
                                                        (outlook::mailbox-cache-key (outlook::mailbox-job-sum job))))
                 "noted as read from the machine")
             (is string= name (tuatara:remote-copy-origin copy) "the copy kept, as read")
             (tuatara.buffer:kill-buffer buffer))
           ;; changed while it is read: refused, the changed copy left alone
           (sb-int:encapsulate 'outlook::mailbox-read-pst 'changing
                               (lambda (function job fd)
                                 (with-open-file (out (tuatara.io:fd-real-path fd)
                                                      :direction :output :if-exists :append)
                                   (write-string "x" out))
                                 (funcall function job fd)))
           (let* ((tuatara-user:*outlook-include-deleted* (not tuatara-user:*outlook-include-deleted*))
                  (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
                  (job (outlook::make-mailbox-job buffer copy nil)))
             (fail (outlook::mailbox-work job))
             (true (probe-file copy) "the changed copy not deleted")
             (tuatara.buffer:kill-buffer buffer)))
      (sb-int:unencapsulate 'outlook::mailbox-read-pst 'changing))))

;; a mailbox from outside is shown by its view, and the file read is the file judged
(define-test (outlook mailbox-read-of-file-judged)
  (true (member 'outlook::mailbox-visit tuatara.defaults::*sandboxed-file-views*))
  (false (member 'outlook::mail-visit tuatara.defaults::*sandboxed-file-views*) "saved mail is parsed in Lisp")
  (with-test-directory (dir)
    (let* ((path (write-test-octets (merge-pathnames "archive.pst" dir)
                                    (pst-test-head "judged")))
           (other (write-test-octets (merge-pathnames "other.pst" dir)
                                     (pst-test-head "put in")))
           (stamp (tuatara.io:path-stamp path)))
      ;; the stamp the visit judged kept on the job reading it
      (let ((started '()))
        (sb-int:encapsulate 'tuatara.runtime:start-job-thread 'held
                            (lambda (function job &rest rest)
                              (declare (ignore function rest))
                              (push job started)))
        (unwind-protect
             (let* ((tuatara.defaults::*file-view-stamp* stamp)
                    (list (outlook::mailbox-buffer path)))
               (true (outlook::mailbox-job-p (first started)))
               (is equalp stamp (outlook::mailbox-job-seen (first started)))
               (tuatara.buffer:kill-buffer list))
          (sb-int:unencapsulate 'tuatara.runtime:start-job-thread 'held)))
      (with-reader-watched (calls)
        (flet ((job ()
                 (let* ((name (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)"))
                        (job (outlook::make-mailbox-job (tuatara.buffer:make-buffer name) path nil)))
                   (setf (outlook::mailbox-job-seen job) stamp)
                   job)))
          ;; the same file: read where it is
          (let ((job (job)))
            (outlook::mailbox-work job)
            (is equal (list (namestring (truename path))) calls)
            (tuatara.buffer:kill-buffer (tuatara:job-buffer job)))
          ;; another file put in its place since: refused before it is summed or read
          (rename-file other path)
          (let ((job (job)))
            (fail (outlook::mailbox-work job) 'tuatara.io:file-system-error)
            (false (outlook::mailbox-job-sum job))
            (is = 1 (length calls))
            (tuatara.buffer:kill-buffer (tuatara:job-buffer job))))))))

(define-test (outlook mailbox-at-a-path-with-pattern-characters)
  ;; [ ] * ? and a backslash in a mailbox's path are only characters: it is read where it is
  (with-test-directory (dir)
    (let* ((directory (concatenate 'string (tuatara.io:native dir) "case [1]/"))
           (path (progn (tuatara.io:ensure-directories directory)
                        (pst-test-write directory "box*?\\.pst" 2))))
      (is string= (concatenate 'string directory "box*?\\.pst") path)
      (is = 3 (outlook::with-pst-file (file path)
                (reduce #'+ (outlook::pst-listed-folders file) :key (lambda (folder) (length (cdr folder)))))))))

(define-test (outlook mailbox-read-shut-in)
  ;; the reader runs only shut in: never in the editor, which reads only what it wrote; the mailbox read
  ;; where it is, no copy made of it, its access time untouched; with no sandbox, nothing is read
  (with-test-directory (dir)
    (let ((path (pst-test-write (namestring dir) "kea.pst" 3)))
      (sb-posix:utimes path 946684800 946684800)
      (sb-int:encapsulate 'outlook::call-with-pst-file 'in-the-editor
                          (lambda (function path then)
                            (declare (ignore function path then))
                            (error "read in the editor")))
      (unwind-protect
           (flet ((mailboxes () (directory (merge-pathnames "**/*.pst" (tuatara.io:cache-directory)))))
             (let ((before (mailboxes)))
               (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
                 (is = 4 (length (pst-test-listed job)))
                 (is = 946684800 (sb-posix:stat-atime (sb-posix:stat path)))
                 (is equal before (mailboxes) "no copy of it in the cache")
                 (tuatara.buffer:kill-buffer list))))
        (sb-int:unencapsulate 'outlook::call-with-pst-file 'in-the-editor))
      (let ((tuatara-user:*sandbox* nil)
            (tuatara-user:*outlook-include-deleted* (not tuatara-user:*outlook-include-deleted*)))
        (handler-case (progn (pst-test-mailbox (merge-pathnames "none/" dir) path)
                             (false t "read with no sandbox"))
          (error (condition) (has (princ-to-string condition) "sandbox")))))))

;;; A mailbox's list narrowed by its messages' headers and contents

(defun mailbox-search-test-messages ()
  "The messages the search of a mailbox's list is tried on, each (NAME .
TEXT) as reading a mailbox would write it: a header not shown in the list, bodies
quoted-printable and base64, an attachment's name, and one larger than the
search looks through."
  (list (cons "Inbox/1.eml"
              (format nil "From: Kea <kea@example.org>~%Subject: First~%X-Case-Number: walrus-7~%~%nothing here~%"))
        (cons "Inbox/2.eml"
              (format nil "From: Ruru <ruru@example.org>~%Subject: Second~%Content-Type: text/plain; charset=utf-8~%~
                           Content-Transfer-Encoding: quoted-printable~%~%Caf=C3=A9 and a gan=~%net seen~%"))
        (cons "Inbox/3.eml"
              (format nil "From: Tui <tui@example.org>~%Subject: Third~%Content-Type: text/plain~%~
                           Content-Transfer-Encoding: base64~%~%dGhlIGFsYmF0cm9zcyBmbGllcw==~%"))
        (cons "Inbox/4.eml"
              (format nil "From: Weka <weka@example.org>~%Subject: Fourth~%MIME-Version: 1.0~%~
                           Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%Content-Type: text/plain~%~%~
                           see attached~%--b~%Content-Type: application/pdf; name=\"invoice-2026.pdf\"~%~
                           Content-Transfer-Encoding: base64~%~%JVBERi0xLjQK~%--b--~%"))
        (cons "Inbox/5.eml"
              (format nil "From: Hoiho <hoiho@example.org>~%Subject: Fifth~%~%~a petrel~%"
                      (make-string 400 :initial-element #\x)))))

(defun mailbox-test-list (dir files &key (sum "0f1e2d3c") (search-limit tuatara-user:*outlook-search-text-limit*))
  "The list of a mailbox whose items reading it would have written as FILES, each
(NAME . TEXT), NAME from the mailbox's top folder and TEXT a string or octets,
into DIR, with what the reader writes beside each message (PUT-TEST-MESSAGE),
the same message as an Outlook item among FILES (NUMBER.msg) given to it, its
text searched as far as SEARCH-LIMIT: read for it, its sum taken to be SUM
\(NIL for none made). Returns the list and the job."
  (ensure-directories-exist dir)
  (let* ((out (merge-pathnames "out/" dir))
         (pst (write-test-octets (merge-pathnames "archive.pst" dir)
                                 (pst-test-head "")))
         (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
         (job (outlook::make-mailbox-job buffer pst (namestring out))))
    (loop for (name . text) in files
          for path = (merge-pathnames (concatenate 'string "Outlook Data File/" name) out)
          for type = (pathname-type path)
          do (if (or (null type) (string-equal type "eml"))
                 (let ((msg (cdr (assoc (format nil "~a~a.msg" (or (directory-namestring name) "") (pathname-name path))
                                        files :test #'string=)))
                       (tuatara-user:*outlook-search-text-limit* search-limit))
                   (put-test-message path text
                                     :msg (if (stringp msg) (sb-ext:string-to-octets msg :external-format :utf-8) msg)
                                     :folder (string-right-trim "/" (directory-namestring
                                                                     (concatenate 'string "Outlook Data File/" name)))))
                 (if (stringp text)
                     (put-test-file path text)
                     (write-test-octets (ensure-directories-exist path) text))))
    (setf (outlook::mailbox-job-sum job) sum)
    (outlook::mailbox-list job)
    (tuatara.modes:set-major-mode buffer 'outlook::outlook-mailbox-mode)
    (setf (tuatara.buffer:buffer-local buffer 'outlook::mailbox-path) pst)
    (outlook::mailbox-render buffer job)
    (values buffer job)))

(defun mailbox-search-test-list (dir)
  "The list of the mailbox MAILBOX-SEARCH-TEST-MESSAGES writes in DIR, read
for it and its messages' text written as the listing job writes it, with
*OUTLOOK-SEARCH-TEXT-LIMIT* small enough that the fifth is too large."
  (values (mailbox-test-list dir (mailbox-search-test-messages) :search-limit 300)))

(defun mailbox-subjects (buffer)
  "The subjects of the messages BUFFER, a mailbox's list, shows."
  (loop for line in (uiop:split-string (tuatara.buffer:buffer-string buffer) :separator '(#\Newline))
        for found = (find-if (lambda (subject) (search subject line)) '("First" "Second" "Third" "Fourth" "Fifth"))
        when (and found (not (search "iltered by" line))) collect found))

(defun wait-for-mailbox-search ()
  "Wait, a few seconds at most, till no list is being filtered in the background."
  (let ((until (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
    (loop while (and (some (lambda (job)
                             (and (tuatara.defaults::search-filter-job-p job) (tuatara.runtime:job-running-p job)))
                           tuatara.runtime:*jobs*)
                     (< (get-internal-real-time) until))
          do (sleep 0.01))))

(defun mailbox-search-session (list keys)
  "Type KEYS, after showing LIST, a mailbox's list, in an editor session:
:SEARCHED among them waits for the search in the background and lets the
editor take it in, :LOOK keeps the subjects shown there. Returns the editor
and the subjects kept."
  (let ((seen nil))
    (multiple-value-bind (f editor)
        (tuatara.tests::run-keys
         (list* (lambda () (tuatara:show-buffer list))
                (loop for key in keys
                      append (case key
                               (:searched (list #'wait-for-mailbox-search :tick))
                               (:look (list (lambda () (setf seen (mailbox-subjects list)))))
                               (t (list key)))))
         :width 140 :height 30)
      (declare (ignore f))
      (values editor seen))))

(define-test (outlook mailbox-searched)
  (with-test-directory (dir)
    (let ((list (mailbox-search-test-list dir)))
      (is equal '("First" "Second" "Third" "Fourth" "Fifth") (mailbox-subjects list))
      ;; the text written for each message: every header, the text parts decoded, attachments by name
      (let ((texts (loop for entry across (coerce (tuatara.buffer:buffer-local list 'tuatara.defaults::list-entries) 'vector)
                         for item = (tuatara.defaults::entry-member entry)
                         when (outlook::mailbox-item-p item) collect (outlook::mailbox-item-search-text item))))
        (has (first texts) "x-case-number: walrus-7")
        (has (second texts) "Café and a gannet seen")
        (has (third texts) "the albatross flies")
        (has (fourth texts) "invoice-2026.pdf")
        (false (search "PDF-1" (fourth texts))))
      (has (tuatara.buffer:buffer-string list) "1 message too large to be searched whole")
      (flet ((narrowed (pattern)
               (nth-value 1
                          (mailbox-search-session list
                                                  (list (format nil "C-s ~a" (tuatara.tests::rimu-typed pattern))
                                                        :searched
                                                        :look)))))
        ;; a header the list does not show
        (is equal '("First") (narrowed "walrus-7"))
        ;; quoted-printable, its soft line break joined and its UTF-8 read; base64
        (is equal '("Second") (narrowed "gannet"))
        (is equal '("Third") (narrowed "albatross"))
        ;; an attachment's name, never its contents
        (is equal '("Fourth") (narrowed "invoice-20"))
        (is equal '() (narrowed "PDF-1"))
        ;; past what the search looks through in a message too large
        (is equal '() (narrowed "petrel"))
        ;; headers matched by a regular expression, case ignored
        (is equal '("Second" "Third") (narrowed "^from: (ruru|tui)")))
      ;; C-g brings the whole list back
      (multiple-value-bind (editor seen) (mailbox-search-session list '("C-s w a l r u s" :searched :look "C-g"))
        (declare (ignore editor))
        (is equal '("First") seen)
        (is equal '("First" "Second" "Third" "Fourth" "Fifth") (mailbox-subjects list)))
      ;; kept with RET, a second search narrows what the first left; then all taken away
      (mailbox-search-session list '("C-s e e n RET" :searched "C-s a" :searched "RET"))
      (is equal '("Second") (mailbox-subjects list))
      (is equal '("een" "a") (mapcar #'tuatara:search-filter-string (tuatara:search-filters list)))
      (mailbox-search-session list '("C-x / r"))
      (is equal '("First" "Second" "Third" "Fourth" "Fifth") (mailbox-subjects list))
      ;; RET opens the message on the line of the narrowed list, the filter's matches lit in it
      (multiple-value-bind (editor) (mailbox-search-session
                                     list (list "C-s a l b a" :searched "RET"
                                                (lambda ()
                                                  (setf (tuatara.buffer:buffer-point list)
                                                        (tuatara.buffer:buffer-goto-line
                                                         list (position-if (lambda (line) (search "Third" line))
                                                                           (uiop:split-string (tuatara.buffer:buffer-string list)
                                                                                              :separator '(#\Newline))))))
                                                "RET"))
        (let ((shown (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (is string= "Third" (tuatara.buffer:buffer-name shown))
          (is eq shown (cdr tuatara.defaults::*search-lit*))
          (setf tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
          (tuatara.buffer:kill-buffer shown)))
      (tuatara.buffer:kill-buffer list))))

;;; Labels

(defun mailbox-test-subject-line (list subject)
  "The line of LIST, a mailbox's list, that shows SUBJECT, or NIL."
  (find-if (lambda (line) (search subject line))
           (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline))))

(defun mailbox-test-go-to (list subject)
  "A step for RUN-KEYS: point on the line of LIST that shows SUBJECT."
  (lambda ()
    (let ((lines (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline))))
      (setf (tuatara.buffer:buffer-point list)
            (tuatara.buffer:buffer-goto-line list (position-if (lambda (line) (search subject line)) lines))))))

(defun wait-for-mailbox-labels ()
  "Wait, a few seconds at most, till no mailbox's labels are being written."
  (let ((until (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
    (loop while (and (some (lambda (job) (and (or (tuatara.defaults::state-journal-job-p job)
                                                  (tuatara.defaults::later-job-p job)
                                                  (outlook::mailbox-labels-manager-job-p job))
                                              (tuatara.runtime:job-running-p job)))
                           tuatara.runtime:*jobs*)
                     (< (get-internal-real-time) until))
          do (sleep 0.01))))

(defparameter *mailbox-label-test-messages*
  (list (cons "Inbox/1.eml" (format nil "From: Kea <kea@example.org>~%Subject: First~%Message-ID: <one@example.org>~%~%a~%"))
        (cons "Inbox/2.eml" (format nil "From: Ruru <ruru@example.org>~%Subject: Second~%~%b~%"))
        (cons "Inbox/3.eml" (format nil "From: Tui <tui@example.org>~%Subject: Third~%Message-ID: <three@example.org>~%~%c~%")))
  "The messages labelled in the tests: two with a Message-ID, one known by its headers alone.")

(define-test (outlook mailbox-labels)
  (with-test-directory (dir)
    (let ((sum (format nil "test~36r" (random (expt 2 40)))))
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (let ((items (cdr (first (outlook::mailbox-job-folders job)))))
          ;; known by the folder, the Message-ID (empty for none) and the sum of the headers
          (true (uiop:string-prefix-p (format nil "Outlook Data File/Inbox~c<one@example.org>~c" #\Tab #\Tab)
                                      (outlook::mailbox-item-identity (first items))))
          (is = (+ (length (format nil "Outlook Data File/Inbox~c~c" #\Tab #\Tab)) 64)
              (length (outlook::mailbox-item-identity (second items)))))
        ;; no labels yet: no column for them
        (false (search "Labels" (mailbox-test-subject-line list "Subject")))
        ;; + on the line, two labels typed, then the empty choice ends the question; m marks two, + labels both
        (tuatara.tests::run-keys
         (list (lambda () (tuatara:show-buffer list))
               (mailbox-test-go-to list "First") "C-c + u r g e n t RET k e a SPC c a s e RET RET"
               (mailbox-test-go-to list "Second") "m m C-c + u r g RET RET" #'wait-for-mailbox-labels :tick)
         :width 140 :height 30)
        (has (mailbox-test-subject-line list "First") "urgent, kea case")
        (has (mailbox-test-subject-line list "Second") "urgent")
        (has (mailbox-test-subject-line list "Third") "urgent")
        (has (mailbox-test-subject-line list "Subject") "Labels")
        ;; kept in the state directory by the mailbox's sum, nothing written beside the mailbox
        (let ((file (tuatara.io:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum))))
          (has (uiop:read-file-string file) (format nil "+~curgent~cOutlook Data File/Inbox~c<one@example.org>~c"
                                                    #\Tab #\Tab #\Tab #\Tab))
          (is equal '("archive.pst" "out")
              (sort (mapcar #'first (tuatara.io:directory-entries (namestring dir))) #'string<)))
        (is equal '("kea case" "urgent") (outlook::mailbox-labels-used job))
        ;; - takes one off the line's message, chosen from those it carries
        (tuatara.tests::run-keys
         (list (lambda () (tuatara:show-buffer list))
               "U" (mailbox-test-go-to list "First") "C-c - u r g e n t RET RET" #'wait-for-mailbox-labels :tick)
         :width 140 :height 30)
        (false (search "urgent" (mailbox-test-subject-line list "First")))
        (has (mailbox-test-subject-line list "First") "kea case")
        (tuatara.buffer:kill-buffer list))
      ;; the mailbox read again: its labels back
      (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames "again/" dir) *mailbox-label-test-messages*
                                                         :sum sum)
        (is equal '(("kea case") ("urgent") ("urgent"))
            (mapcar (lambda (item) (outlook::mailbox-item-labels job item)) (cdr (first (outlook::mailbox-job-folders job)))))
        (tuatara.buffer:kill-buffer list))
      ;; no sum made: labels said not to be kept
      (multiple-value-bind (list) (mailbox-test-list (merge-pathnames "nosum/" dir) *mailbox-label-test-messages* :sum nil)
        (tuatara.tests::run-keys (list (lambda () (tuatara:show-buffer list)) (mailbox-test-go-to list "First") "C-c +")
                                 :width 140 :height 30)
        (false (search "Labels" (mailbox-test-subject-line list "Subject")))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook mailbox-labels-offered-per-mailbox)
  (with-test-directory (dir)
    (let ((one (format nil "test~36r" (random (expt 2 40)))) (two (format nil "test~36r" (random (expt 2 40)))))
      (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames "one/" dir) *mailbox-label-test-messages*
                                                         :sum one)
        (outlook::mailbox-relabel job (list (first (cdr (first (outlook::mailbox-job-folders job)))))
                                  (lambda (had) (append had '("only here"))))
        (wait-for-mailbox-labels)
        (is equal '("only here") (outlook::mailbox-labels-used job))
        (tuatara.buffer:kill-buffer list))
      ;; another mailbox is offered none of them
      (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames "two/" dir) *mailbox-label-test-messages*
                                                         :sum two)
        (is equal '() (outlook::mailbox-labels-used job))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook mailbox-relabel-refilters-label-filters-alone)
  ;; a label put on shows on the message's line; the list's filters are worked out again only when one of them
  ;; looks at the labels
  (with-test-directory (dir)
    (let ((sum (format nil "test~36r" (random (expt 2 40)))))
      (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames "one/" dir) *mailbox-label-test-messages*
                                                         :sum sum)
        (flet ((relabel (label)
                 (prog1 (nth-value 1 (tuatara.tests::counting-calls (tuatara:refilter-search-filters)
                                       (outlook::mailbox-relabel job (list (first (cdr (first (outlook::mailbox-job-folders
                                                                                               job)))))
                                                                 (lambda (had) (append had (list label))))))
                   (wait-for-mailbox-labels))))
          (is = 0 (relabel "kea"))
          (has (mailbox-test-subject-line list "First") "kea")
          (tuatara:add-search-filter list "First" :regex nil)
          (is = 0 (relabel "tui"))
          (tuatara:add-search-filter list (outlook::mailbox-labels-pattern '("kea")) :part "your label")
          (is = 1 (relabel "ruru")))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook mailbox-relabel-redraws-its-lines-alone)
  ;; once the list has its column of labels, a label put on draws the message's line again, not the list
  (with-test-directory (dir)
    (let ((sum (format nil "test~36r" (random (expt 2 40)))))
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (flet ((relabel (subject label)
                 (prog1 (nth-value 1 (tuatara.tests::counting-calls (outlook::mailbox-render)
                                       (outlook::mailbox-relabel
                                        job (list (find subject (cdr (first (outlook::mailbox-job-folders job)))
                                                        :key #'outlook::mailbox-item-subject :test #'search))
                                        (lambda (had) (append had (list label))))))
                   (wait-for-mailbox-labels))))
          ;; the first label brings the column: the list drawn whole
          (is = 1 (relabel "First" "kea"))
          (is = 0 (relabel "Second" "tui"))
          (has (mailbox-test-subject-line list "Second") "tui")
          (has (mailbox-test-subject-line list "First") "kea")
          (is = 0 (relabel "First" "ruru"))
          (has (mailbox-test-subject-line list "First") "kea, ruru"))
        (tuatara.buffer:kill-buffer list)))))

(defun mailbox-labels-written-before (one two sum)
  "A labels journal as outlook wrote it before its journals were Tuatara's
\(made up): labels put on and taken off the messages ONE and TWO (one with no
Message-ID), each an identity, and the line telling which mailbox it is, its
sum SUM."
  (format nil (format nil "~~{~~{~~a~~^~c~~}~~%~~}" #\Tab)
          (list (list "+" "kea" one) (list "+" "tui" one) (list "-" "kea" one)
                (list "@" "mailbox" "archive.pst" "/srv/mail/archive.pst" 1024 sum 3900000000)
                (list "+" "ruru" two) (list "+" "kea" two))))

(define-test (outlook mailbox-labels-written-before-still-read)
  ;; a journal written before the journals were Tuatara's reads as it did, and what is written now reads the same
  (let* ((name (format nil "written-before-~36r" (random (expt 2 40))))
         (path (tuatara:path-join (outlook::mailbox-label-directory) name))
         (one (format nil "Outlook Data File/Inbox~c<one@example.org>~c~a" #\Tab #\Tab
                      (make-string 64 :initial-element #\a)))
         (two (format nil "Outlook Data File/Sent Items~c~c~a" #\Tab #\Tab (make-string 64 :initial-element #\b)))
         (sum (make-string 64 :initial-element #\c))
         (text (mailbox-labels-written-before one two sum))
         (meta (list "archive.pst" "/srv/mail/archive.pst" 1024 sum 3900000000)))
    (unwind-protect
         (progn
           (alexandria:write-string-into-file text path)
           (multiple-value-bind (table read kept) (outlook::mailbox-read-labels name)
             (true kept)
             (is equal '("tui") (gethash one table))
             (is equal '("ruru" "kea") (gethash two table))
             (is = 2 (hash-table-count table))
             (is equal meta read))
           ;; the journal written now is the one written before, to the octet
           (let ((again (concatenate 'string path ".again")))
             (unwind-protect
                  (progn
                    (tuatara:state-journal-append again (list (outlook::mailbox-label-line "+" "kea" one)
                                                              (outlook::mailbox-label-line "+" "tui" one)))
                    (tuatara:state-journal-change
                     again (lambda (lines)
                             (declare (ignore lines))
                             (list (outlook::mailbox-label-line "-" "kea" one) (outlook::mailbox-meta-text meta))))
                    (tuatara:state-journal-append again (list (outlook::mailbox-label-line "+" "ruru" two)
                                                              (outlook::mailbox-label-line "+" "kea" two)))
                    (is string= text (alexandria:read-file-into-string again)))
               (tuatara:remove-file again)))
           ;; grown long and written again shorter: the same labels, the line telling the mailbox kept
           (tuatara:state-journal-append path (loop repeat 4
                                                    collect (outlook::mailbox-label-line "+" "moa" one)
                                                    collect (outlook::mailbox-label-line "-" "moa" one)))
           (true (tuatara:state-journal-compact path #'outlook::mailbox-live-label-lines :slack 0 :pieces t))
           (is = 4 (length (tuatara:state-journal-lines path)))
           (multiple-value-bind (table read) (outlook::mailbox-read-labels name)
             (is equal '("tui") (gethash one table))
             (is equal '("ruru" "kea") (gethash two table))
             (is equal meta read)))
      (tuatara:remove-file path))))

(defun pst-test-quoted-message (i)
  "A message for the tests to write, numbered I: no internet headers, so that its headers are made of its
properties, a sender's name holding a backslash and double quotes and a recipient's ending in a backslash; for
I 1, an attachment, so that it is written in parts."
  (outlook::make-pst-message
   :properties (list (outlook::pst-property #x001A001F "IPM.Note") (outlook::pst-property #x0037001F "Carried labels")
                     (outlook::pst-property #x0042001F "CORP\\jsmith \"J\"")
                     (outlook::pst-property #x0065001F "j@example.org") (outlook::pst-property #x0064001F "SMTP")
                     (outlook::pst-property #x00390040
                                            (outlook::universal-time-filetime (encode-universal-time 0 15 9 30 4 2026 0)))
                     (outlook::pst-property #x1035001F (format nil "<carry~d@example.org>" i))
                     (outlook::pst-property #x1000001F "Hello"))
   :recipients (list (list (outlook::pst-property #x3001001F "Smith\\")
                           (outlook::pst-property #x3003001F "s@example.org")
                           (outlook::pst-property #x3002001F "SMTP") (outlook::pst-property #x0C150003 1)))
   :attachments (and (= i 1) (list (list (outlook::pst-property #x37010102 (tuatara:string-octets "abc"))
                                         (outlook::pst-property #x3707001F "a.txt"))))))

(define-test (outlook item-address-quotes-names)
  ;; a backslash and a double quote of a name are escaped in its quoted string, as RFC 5322 reads one
  (is string= "\"CORP\\\\jsmith \\\"J\\\"\" <j@x.org>" (outlook::item-address "CORP\\jsmith \"J\"" "j@x.org"))
  (is string= "\"Smith\\\\\" <s@x.org>" (outlook::item-address "Smith\\" "s@x.org")))

(define-test (outlook mailbox-identity-of-what-the-mailbox-holds)
  ;; a message is known by what the mailbox holds of it, not by how its headers are written
  (with-test-directory (dir)
    (let ((pst (tuatara:call-with-free-file
                (namestring dir) "carry.pst"
                (lambda (fd path)
                  (outlook::write-pst fd path "Tests" (list (cons '("Inbox") (list 0 1)))
                                      :each #'pst-test-quoted-message)
                  path)))
          ;; what the reader of version 3 knew the messages by: the sums of their headers as it wrote them
          (before (loop for (i sum) in '((0 "c1356cb600a378d128ae426088a612f2ebac573d00d11a951822d76e69751dbf")
                                         (1 "751ce519604005356f24121d95c417dad063b86789a5693aeadc2dbe6142e167"))
                        collect (format nil "Tests/Inbox~c<carry~d@example.org>~c~a" #\Tab i #\Tab sum))))
      (flet ((read-items (out)
               (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames out dir) pst)
                 (tuatara.buffer:kill-buffer list)
                 (values (cdr (first (outlook::mailbox-job-folders job))) job))))
        (multiple-value-bind (items job) (read-items "one/")
          ;; what they were known by is kept for the carry only; the labels carried below prove it was right
          (is equal '(nil nil) (mapcar #'outlook::mailbox-item-earlier items))
          (let ((identities (mapcar #'outlook::mailbox-item-identity items))
                (journal (outlook::mailbox-labels-path job)))
            (is equal '("<carry0@example.org>" "<carry1@example.org>")
                (mapcar (lambda (identity) (second (uiop:split-string identity :separator (string #\Tab))))
                        identities))
            ;; headers written otherwise: the same identity
            (let* ((message (pst-test-quoted-message 0))
                   (eml (outlook::item-eml message))
                   (other (concatenate '(vector (unsigned-byte 8))
                                       (tuatara:string-octets (format nil "X-Other: 1~%")) eml)))
              (is = 1 (length (remove-duplicates
                               (loop for (name . octets) in (list (cons "a.eml" eml) (cons "b.eml" other))
                                     for path = (merge-pathnames name dir)
                                     do (write-test-octets path octets)
                                        (outlook::mailbox-write-message-data (namestring path) octets nil
                                                                             "Tests/Inbox" :message message)
                                     collect (outlook::mailbox-item-identity
                                              (outlook::mailbox-item-of (namestring path) name)))
                               :test #'string=))))
            ;; labels kept by what they were known by before are carried over, the journal told so
            (unwind-protect
                 (progn
                   (tuatara:state-journal-append journal (list (outlook::mailbox-label-line "+" "kept" (first before))
                                                               (outlook::mailbox-label-line "+" "too" (second before))))
                   (multiple-value-bind (items job) (read-items "three/")
                     (is equal '(("kept") ("too")) (mapcar (lambda (item) (outlook::mailbox-item-labels job item)) items))
                     (false (gethash (first before) (outlook::mailbox-job-labels job))))
                   (let ((table (outlook::mailbox-replay-labels (tuatara:state-journal-lines journal))))
                     (is equal '(("kept") ("too")) (mapcar (lambda (identity) (gethash identity table)) identities))
                     (is = 2 (hash-table-count table))))
              (tuatara:remove-file journal))))))))

(define-test (outlook mailbox-dates-at-the-ends-of-time)
  ;; a date whose zone takes it before 1900 or past 9999 is no date: the message is listed, its time left out
  (false (outlook::mail-date-time "Mon, 1 Jan 1900 00:00:00 +1400"))
  (false (outlook::mail-date-time "Fri, 31 Dec 9999 23:00:00 -1200"))
  (false (outlook::filetime-universal-time 100000000000))
  (is = 0 (outlook::mail-date-time "Mon, 1 Jan 1900 00:00:00 +0000"))
  (with-test-directory (dir)
    (loop for date in '("Mon, 1 Jan 1900 00:00:00 +1400" "Fri, 31 Dec 9999 23:00:00 -1200")
          for n from 1
          for path = (merge-pathnames (format nil "~d.eml" n) dir)
          do (put-test-message path (format nil "Date: ~a~%Subject: Odd date~%~%a~%" date))
             (let ((item (outlook::mailbox-item-of (namestring path) (format nil "~d.eml" n))))
               (is string= "Odd date" (outlook::mailbox-item-subject item))
               (false (outlook::mailbox-item-sent item))))))

(define-test (outlook msg-several-values-read-back)
  ;; properties of several values written into an Outlook item are read back whole, and shown one value a field
  (let* ((kea (outlook::pst-text "kea")) (tui (outlook::pst-text "tūī"))
         (strings (outlook::pst-join (list (outlook::pst-number 2 4) (outlook::pst-number 12 4)
                                           (outlook::pst-number (+ 12 (length kea)) 4) kea tui)))
         (longs (outlook::pst-join (list (outlook::pst-number 7 4) (outlook::pst-number 9 4))))
         (message (outlook::make-pst-message
                   :properties (list (outlook::pst-property #x0037001F "Subject")
                                     (cons #x1234101F strings) (cons #x12351003 longs))))
         (octets (outlook::msg-write message))
         (cfb (outlook::cfb-read octets))
         (back (outlook::msg-pst-message cfb (aref (outlook::cfb-entries cfb) 0))))
    (is equalp strings (outlook::pst-value (outlook::pst-message-properties back) #x1234101F))
    (is equalp longs (outlook::pst-value (outlook::pst-message-properties back) #x12351003))
    (let ((fields (outlook::msg-fields octets)))
      (is equal '("kea" "tūī") (loop for (name . text) in fields when (string= name "0x1234") collect text))
      (is equal '("7" "9") (loop for (name . text) in fields when (string= name "0x1235") collect text)))))

(define-test (outlook mime-parameter-extended-before-plain)
  ;; a name given both plain and in RFC 2231's form is read in the second, whichever comes first
  (dolist (text '("attachment; filename=\"fallback.txt\"; filename*=utf-8''%E2%82%AC.txt"
                  "attachment; filename*=utf-8''%E2%82%AC.txt; filename=\"fallback.txt\""))
    (is string= "€.txt" (cdr (assoc "filename" (nth-value 1 (outlook::mime-parameters text)) :test #'string=)))))

(define-test (outlook unnamed-attachments-named-alike)
  ;; an attachment that gives no name is called by its number from 1, from an Outlook item or from mail
  (let* ((message (outlook::make-pst-message
                   :properties (list (outlook::pst-property #x0037001F "Subject"))
                   :attachments (list (list (outlook::pst-property #x37010102 (tuatara:string-octets "abc"))
                                            (outlook::pst-property #x370E001F "text/plain")))))
         (from-msg (outlook::msg-read (outlook::msg-write message)))
         (from-eml (outlook::eml-read (outlook::item-eml message))))
    (is equal '("attachment 1 (text/plain)")
        (mapcar #'outlook::mail-attachment-name (outlook::mail-attachments from-msg)))
    (is equal '("attachment 1")
        (mapcar #'outlook::mail-attachment-name (outlook::mail-attachments from-eml)))))

(define-test (outlook many-names-in-linear-time)
  ;; a message of 9,999 headers of their own names, and one of 30,000 named properties, read in a moment
  (with-test-directory (dir)
    (let* ((text (with-output-to-string (out)
                   (format out "Subject: Many~%")
                   (dotimes (i 9998) (format out "X-Name-~d: v~%" i))
                   (format out "~%a~%")))
           (path (merge-pathnames "1.eml" dir))
           (start (get-internal-real-time)))
      (put-test-message path text)
      (true (< (- (get-internal-real-time) start) (floor internal-time-units-per-second 4)))
      (is string= "Many" (outlook::mailbox-item-subject (outlook::mailbox-item-of (namestring path) "1.eml")))))
  (let ((names (make-hash-table))
        (properties (loop for id from #x8000 below (+ #x8000 30000) collect (list (ash id 16)))))
    (loop for id from #x8000 below (+ #x8000 30000) do (setf (gethash id names) (format nil "n~d" id)))
    (sb-int:encapsulate 'outlook::pst-names 'many (lambda (function file) (declare (ignore function file)) names))
    (unwind-protect
         (let ((start (get-internal-real-time)))
           (is = 30000 (length (outlook::pst-names-used nil (list properties properties))))
           (true (< (- (get-internal-real-time) start) (floor internal-time-units-per-second 2))))
      (sb-int:unencapsulate 'outlook::pst-names 'many))))

(define-test (outlook msg-string-held-both-ways-kept-once)
  ;; an Outlook item holding a subject in Unicode and in its code page goes into a mailbox once, in Unicode
  (let* ((message (outlook::make-pst-message
                   :properties (list (cons #x0037001E (tuatara:string-octets "eight"))
                                     (outlook::pst-property #x0037001F "Unicode"))))
         (cfb (outlook::cfb-read (outlook::msg-write message)))
         (back (outlook::msg-pst-message cfb (aref (outlook::cfb-entries cfb) 0)))
         (subjects (remove #x0037 (outlook::pst-message-properties back)
                           :key (lambda (property) (ldb (byte 16 16) (car property))) :test-not #'=)))
    (is = 1 (length subjects))
    (is equalp (outlook::pst-text "Unicode") (cdr (first subjects)))))

(define-test (outlook cfb-empty-storage-written)
  ;; a storage with nothing in it is written and read back
  (let ((cfb (outlook::cfb-read (outlook::cfb-write (list (list "empty") (cons "stream" (tuatara:string-octets "a")))))))
    (is equal '("empty" "stream")
        (sort (mapcar #'outlook::cfb-entry-name (outlook::cfb-children cfb (aref (outlook::cfb-entries cfb) 0)))
              #'string<))))

(define-test (outlook item-eml-in-parts-ends-its-headers)
  ;; a message written in parts has an empty line between its headers and its body, as RFC 5322 has it
  (let ((text (tuatara:octets-string (outlook::item-eml (pst-test-quoted-message 1)))))
    (has text (format nil "boundary=\"=_tuatara_0\"~%~%--=_tuatara_0~%"))))

(define-test (outlook preview-reads-the-start-of-the-text)
  ;; a preview of a saved mail or an Outlook item decodes no more of its text than it shows the start of
  (let* ((long (make-string (* 200 1024) :initial-element #\k))
         (eml (tuatara:string-octets (format nil "Subject: Long~%~%~a~%" long)))
         (msg (outlook::msg-write (outlook::make-pst-message
                                   :properties (list (outlook::pst-property #x0037001F "Long")
                                                     (outlook::pst-property #x1000001F long))))))
    (dolist (read (list #'outlook::eml-read #'outlook::msg-read))
      (let ((octets (if (eq read #'outlook::eml-read) eml msg)))
        (true (<= (length (outlook::mail-body (funcall read octets :brief t))) outlook::*mail-data-brief-most*))
        (true (>= (length (outlook::mail-body (funcall read octets))) (length long)))))))

(defun mailbox-test-meta (sum)
  "What the journal of the mailbox SUM tells of the mailbox (MAILBOX-JOURNAL-META)."
  (outlook::mailbox-journal-meta
   (tuatara:state-journal-lines (tuatara.io:path-join (outlook::mailbox-label-directory)
                                                         (outlook::mailbox-labels-name sum)))))

(define-test (outlook mailbox-labels-journal-tells-its-mailbox)
  (with-test-directory (dir)
    (let ((sum (format nil "test~36r" (random (expt 2 40)))) (before (get-universal-time)))
      ;; no labels, no journal: opening a mailbox writes nothing
      (tuatara.buffer:kill-buffer (mailbox-test-list (merge-pathnames "none/" dir) *mailbox-label-test-messages*
                                                     :sum sum))
      (false (probe-file (tuatara.io:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum))))
      ;; labelling tells the file's name, path, size, sum and when it changed
      (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames "one/" dir) *mailbox-label-test-messages*
                                                         :sum sum)
        (outlook::mailbox-relabel job (list (first (cdr (first (outlook::mailbox-job-folders job)))))
                                  (lambda (had) (append had '("kea"))))
        (wait-for-mailbox-labels)
        (destructuring-bind (name path size meta-sum changed) (mailbox-test-meta sum)
          (is string= "archive.pst" name)
          (is string= (namestring (merge-pathnames "one/archive.pst" dir)) path)
          (is = 10 size)
          (is string= sum meta-sum)
          (true (<= before changed (get-universal-time))))
        (tuatara.buffer:kill-buffer list))
      ;; opened from another place: the path is the latest, the change time stays
      (let ((changed (fifth (mailbox-test-meta sum))))
        (tuatara.buffer:kill-buffer (mailbox-test-list (merge-pathnames "two/" dir) *mailbox-label-test-messages*
                                                       :sum sum))
        (is string= (namestring (merge-pathnames "two/archive.pst" dir)) (second (mailbox-test-meta sum)))
        (is = changed (fifth (mailbox-test-meta sum)))))
    ;; a journal from before the line existed still reads, and is given one when opened
    (let* ((sum (format nil "test~36r" (random (expt 2 40))))
           (path (tuatara.io:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum))))
      (tuatara:state-journal-append path (list (outlook::mailbox-label-line "+" "old" "X")))
      (false (mailbox-test-meta sum))
      (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames "old/" dir) *mailbox-label-test-messages*
                                                         :sum sum)
        (is equal '("old") (gethash "X" (outlook::mailbox-job-labels job)))
        (is string= "archive.pst" (first (mailbox-test-meta sum)))
        (tuatara.buffer:kill-buffer list))
      ;; written again shorter, the line stays
      (tuatara:state-journal-append path (loop repeat 600 collect (outlook::mailbox-label-line "+" "old" "X")))
      (let ((meta (mailbox-test-meta sum)))
        (outlook::mailbox-read-labels (outlook::mailbox-labels-name sum))
        (is equal meta (mailbox-test-meta sum))
        (true (< (length (tuatara:state-journal-lines path)) 10))))))

(defun mailbox-test-label (job subject &rest labels)
  "Put LABELS on the message of the mailbox JOB read whose subject is SUBJECT."
  (let ((item (find subject (loop for (nil . items) in (outlook::mailbox-job-folders job) append items)
                    :key #'outlook::mailbox-item-subject :test #'equal)))
    (setf (gethash (outlook::mailbox-item-identity item) (outlook::mailbox-job-labels job)) labels)))

(define-test (outlook mailbox-filtered-by-labels)
  (with-test-directory (dir)
    (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages*)
      (mailbox-test-label job "First" "urgent" "kea case")
      (mailbox-test-label job "Third" "seen")
      (outlook::mailbox-render list job)
      (flet ((shown (keys)
               (nth-value 1 (mailbox-search-session list (append (list "C-x / r") keys (list :searched :look))))))
        ;; L: those carrying a label, or any of several; C-u L: those carrying none of them
        (is equal '("First") (shown '("C-c L u r g RET RET")))
        (is equal '("your label: ^(?:urgent)$")
            (mapcar #'tuatara.defaults::search-filter-words (tuatara:search-filters list)))
        (is equal '("First" "Third") (shown '("C-c L u r g RET s e e n RET RET")))
        (is equal '("Second" "Third") (shown '("C-u C-c L u r g RET RET")))
        ;; a label with a regex's characters in it matches only itself
        (mailbox-test-label job "Second" "a.b")
        (outlook::mailbox-render list job)
        (is equal '("Second") (shown '("C-c L a . b RET RET")))
        ;; with the other filters: a search kept, then a label
        (is equal '("Third") (shown '("C-s T h RET" :searched "C-u C-c L u r g RET RET")))
        ;; the field label offered by C-x / f, a pattern of your own
        (is equal '("First") (shown '("C-x / f y o u r SPC l a b e l RET k e a RET"))))
      (tuatara.buffer:kill-buffer list))))

(define-test (outlook mailbox-entries-called-messages)
  ;; what the list's words for marked and acted-on entries call one of a mailbox's
  (with-test-directory (dir)
    (let ((list (mailbox-test-list dir *mailbox-label-test-messages*)))
      (is string= "message" (tuatara:list-entry-noun (tuatara.modes:buffer-major-mode list)))
      (tuatara.buffer:kill-buffer list))))

(define-test (outlook mailbox-labels-kept-apart-and-together)
  (with-test-directory (dir)
    (let ((sum (format nil "test~36r" (random (expt 2 40))))
          (twins (list (cons "Inbox/1.eml" (format nil "Subject: First~%Message-ID: <same@example.org>~%~%a~%"))
                       (cons "Inbox/2.eml" (format nil "Subject: Second~%Message-ID: <same@example.org>~%~%b~%"))
                       (cons "Inbox/3.eml" (format nil "Subject: Third~%~%c~%"))
                       (cons "Inbox/4.eml" (format nil "Subject: Third~%~%d~%")))))
      ;; one Message-ID forged or copied, headers alike: each message its own identity
      (multiple-value-bind (list job) (mailbox-test-list dir twins :sum sum)
        (let ((identities (mapcar #'outlook::mailbox-item-identity (cdr (first (outlook::mailbox-job-folders job))))))
          (is = 4 (length (remove-duplicates identities :test #'string=)))
          (true (search (format nil "~c2" #\Tab) (fourth identities))))
        (tuatara.buffer:kill-buffer list))
      ;; two sessions with the same mailbox open, each labelling: neither's labels lost
      (multiple-value-bind (one one-job) (mailbox-test-list (merge-pathnames "one/" dir) *mailbox-label-test-messages* :sum sum)
        (multiple-value-bind (two two-job) (mailbox-test-list (merge-pathnames "two/" dir) *mailbox-label-test-messages* :sum sum)
          (flet ((item (job subject) (find subject (cdr (first (outlook::mailbox-job-folders job)))
                                           :key #'outlook::mailbox-item-subject :test #'string=)))
            (tuatara.tests::run-keys
             (list (lambda ()
                     (outlook::mailbox-relabel one-job (list (item one-job "First")) (lambda (had) (append had '("from one"))))
                     (outlook::mailbox-relabel two-job (list (item two-job "Second")) (lambda (had) (append had '("from two"))))
                     (outlook::mailbox-relabel two-job (list (item two-job "Second")) (lambda (had) (remove "from two" had :test #'string=)))
                     (outlook::mailbox-relabel two-job (list (item two-job "Third")) (lambda (had) (append had '("Kea")))))
                   #'wait-for-mailbox-labels :tick #'wait-for-mailbox-labels :tick)
             :width 140 :height 30))
          (tuatara.buffer:kill-buffer two))
        (tuatara.buffer:kill-buffer one))
      (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames "three/" dir) *mailbox-label-test-messages* :sum sum)
        (is equal '(("from one") nil ("Kea"))
            (mapcar (lambda (item) (outlook::mailbox-item-labels job item)) (cdr (first (outlook::mailbox-job-folders job)))))
        ;; told apart by case: kea is not Kea; a label put on while the filter is on shows at once
        (mailbox-test-label job "First" "kea")
        (outlook::mailbox-render list job)
        (is equal '("First")
            (nth-value 1 (mailbox-search-session
                          list (list (lambda () (tuatara:add-search-filter list (outlook::mailbox-labels-pattern '("kea"))
                                                                           :part "your label" :ignore-case nil))
                                     :searched :look))))
        (let ((seen nil))
          (tuatara.tests::run-keys
           (list (lambda () (tuatara:show-buffer list))
                 (lambda ()
                   (outlook::mailbox-relabel job (list (second (cdr (first (outlook::mailbox-job-folders job)))))
                                             (lambda (had) (append had '("kea")))))
                 #'wait-for-mailbox-search :tick (lambda () (setf seen (mailbox-subjects list))))
           :width 140 :height 30)
          (is equal '("First" "Second") seen))
        (tuatara.buffer:kill-buffer list))
      ;; a journal grown long is written again shorter, the same labels left
      (let ((path (tuatara.io:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum))))
        (dotimes (i 300)
          (tuatara.io:append-to-file path (format nil "+~cx~cA~%-~cx~cA~%" #\Tab #\Tab #\Tab #\Tab)))
        (let ((before (length (tuatara:state-journal-lines path)))
              (labels (outlook::mailbox-read-labels (outlook::mailbox-labels-name sum))))
          (true (> before 600))
          (true (< (length (tuatara:state-journal-lines path)) 20))
          (is = (hash-table-count labels)
              (hash-table-count (outlook::mailbox-replay-labels (tuatara:state-journal-lines path)))))))))

(define-test (outlook mailbox-replay-labels-order-and-speed)
  ;; a label put on again moves to the end; one taken off goes, and a message left with none is not kept
  (flet ((replay (&rest lines)
           (outlook::mailbox-replay-labels
            (mapcar (lambda (line) (substitute #\Tab #\| line)) lines))))
    (let ((table (replay "+|a|X" "+|b|X" "+|c|X" "+|a|X" "-|b|X" "+|d|Y" "-|d|Y" "-|e|Z" "@meta" "nonsense")))
      (is equal '("c" "a") (gethash "X" table))
      (is eq nil (nth-value 1 (gethash "Y" table)))
      (is eq nil (nth-value 1 (gethash "Z" table)))
      (is = 1 (nth-value 1 (replay "+|a|X" "nonsense" "@meta")))))
  ;; a file beside a mailbox with very many labels for one message is read in time that grows with its lines
  (let* ((n 100000)
         (lines (loop for i below n collect (format nil "+~cl~d~cX" #\Tab i #\Tab)))
         (start (get-internal-real-time))
         (table (outlook::mailbox-replay-labels lines)))
    (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)))
    (is = n (length (gethash "X" table)))
    (is string= "l0" (first (gethash "X" table)))
    (is string= (format nil "l~d" (1- n)) (car (last (gethash "X" table))))))

(define-test (outlook mailbox-labels-journal-mended-and-apart)
  (with-test-directory (dir)
    ;; a last line cut short by a crash: the next change starts on a line of its own
    (let ((path (namestring (merge-pathnames "journal" dir))))
      (tuatara.io:append-to-file path (format nil "+~ca~cX" #\Tab #\Tab))
      (tuatara:state-journal-append path (list (outlook::mailbox-label-line "+" "b" "Y")))
      (let ((table (outlook::mailbox-replay-labels (tuatara:state-journal-lines path))))
        (is equal '("a") (gethash "X" table))
        (is equal '("b") (gethash "Y" table))))
    ;; read with deleted items or without: two journals, as when readpst's order differed
    (is string= "kea" (let ((tuatara-user:*outlook-include-deleted* nil)) (outlook::mailbox-labels-name "kea")))
    (is string= "kea.with-deleted" (let ((tuatara-user:*outlook-include-deleted* t)) (outlook::mailbox-labels-name "kea")))
    (is string= "kea.with-deleted" (outlook::mailbox-labels-name "kea" t))
    (true (outlook::mailbox-journal-name-p (outlook::mailbox-labels-name (make-string 64 :initial-element #\a) t))))
  ;; a journal short enough to keep as it is is read once
  (let ((path (tuatara:path-join (outlook::mailbox-label-directory) "read-once-test")))
    (unwind-protect
         (progn (tuatara:state-journal-append path (list (outlook::mailbox-label-line "+" "a" "X")))
                (multiple-value-bind (table calls) (counting-calls (tuatara.defaults::state-journal-lines)
                                                     (outlook::mailbox-read-labels "read-once-test"))
                  (is equal '("a") (gethash "X" table))
                  (is = 1 calls)))
      (tuatara:remove-file path)))
  ;; a mailbox's file name from outside is kept on one line, C1 controls and all
  (is string= "box a b.pst" (outlook::mailbox-clean-file-name (format nil "box~ca~c~cb.pst" #\Tab (code-char #x85)
                                                                      (code-char #x9B)))))

;;; Filtered by one field of the messages

(defun mailbox-field-test-messages ()
  "The messages filtered by a field in the tests: headers many times and of
every kind, attachments, a subject with a regex's characters, and an
Outlook item beside the first."
  (list (cons "Inbox/1.eml"
              (format nil "From: Kea <kea@example.org>~%To: Ruru <ruru@example.org>~%Subject: First [draft] plan~%~
                           Received: from a.example.org by b.example.net~%~
                           Received: from relay.example.org (203.0.113.9) by a.example.org~%~
                           X-Mailer: Kererū Mail 2~%Message-ID: <one@example.org>~%~
                           Attachment: budget, as a header~%Outlook importance: high~%~%one~%"))
        (cons "Inbox/1.msg" (msg-test-octets))
        (cons "Inbox/2.eml"
              (format nil "From: Tui <tui@example.org>~%To: Kea <kea@example.org>~%Cc: Weka <weka@example.org>~%~
                           Subject: Second d plan~%Received: from c.example.org by d.example.net~%~
                           In-Reply-To: <one@example.org>~%MIME-Version: 1.0~%~
                           Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%Content-Type: text/plain~%~%two~%~
                           --b~%Content-Type: application/pdf; name=\"budget 2026.pdf\"~%~
                           Content-Transfer-Encoding: base64~%~%JVBERi0xLjQK~%--b--~%"))
        (cons "Inbox/3.eml" (format nil "From: Weka <weka@example.org>~%Subject: Third~%~%three~%"))))

(define-test (outlook mailbox-filtered-by-fields)
  (with-test-directory (dir)
    (multiple-value-bind (list job) (mailbox-test-list dir (mailbox-field-test-messages))
      (flet ((shown (keys)
               (nth-value 1 (mailbox-search-session list (append (list "C-x / r") keys (list :searched :look))))))
        ;; the fields found, the usual ones first, every header and the Outlook item's
        (let ((names (outlook::mailbox-field-names (outlook::mailbox-job-field-names job))))
          (is equal '("from" "to" "cc" "bcc" "subject" "date" "attachment name" "your label")
              (mapcar #'car (subseq names 0 8)))
          (dolist (name '("received" "x-mailer" "message-id" "in-reply-to" "attachment" "outlook message-class"
                          "outlook sender-address-type" "outlook client-submit-time" "outlook message-flags"))
            (true (assoc name names :test #'string=) "~a offered" name))
          ;; a header's name never one Tuatara makes up: Attachment: is a header, and one with a space no field
          (is string= "a header" (cdr (assoc "attachment" names :test #'string=)))
          (is string= "the name of an attachment" (cdr (assoc "attachment name" names :test #'string=)))
          (false (assoc "outlook importance" names :test #'string=)))
        ;; one field alone: Received, any of many; a field a message has not is no match
        (is equal '("First") (shown '("C-x / f r e c e i v e d RET 2 0 3 \\ . 0 \\ . 1 1 3 RET")))
        (is equal '("First" "Second") (shown '("C-x / f r e c e i v e d RET e x a m p l e RET")))
        (is equal '("Second") (shown '("C-x / f c c RET w e k a RET")))
        (is equal '("Second") (shown '("C-x / f t o RET k e a RET")))
        (is equal '() (shown '("C-x / f t o RET w e k a RET")))
        (is equal '("Second") (shown '("C-x / f i n - r e p l y - t o RET o n e RET")))
        (is equal '("Second") (shown '("C-x / f a t t a c h m e n t SPC n a m e RET b u d g e t RET")))
        (is equal '("First") (shown '("C-x / f a t t a c h m e n t RET b u d g e t RET")))
        (is equal '("First") (shown '("C-x / f x - m a i l e r RET k e r e r RET")))
        ;; what the Outlook item says of itself
        (is equal '("First") (shown '("C-x / f o u t l o o k SPC m e s s a g e - c l a s s RET I P M RET")))
        (is equal '("First") (shown '("C-x / f o u t l o o k SPC s e n d e r - a d d r e s s - t y p e RET ^ E X $ RET")))
        ;; a regular expression by default, literal text with M-r
        (is equal '("First" "Second" "Third") (shown '("C-x / f s u b j e c t RET [ d r a f t ] RET")))
        (is equal '("First") (shown '("C-x / f s u b j e c t RET M-r [ d r a f t ] RET")))
        (is equal '("Third") (shown '("C-x / h s u b j e c t RET p l a n RET")))
        ;; with the other filters
        (is equal '("Second") (shown '("C-s p l a n RET" :searched "C-x / f c c RET . RET")))
        ;; a named pattern saved as literal text, used by its name
        (unwind-protect
             (progn (tuatara.tests::run-keys
                     (list "M-x s a v e - n a m e d - p a t t e r n RET M-r [ d r a f t ] RET b r a c k e t e d RET RET"))
                    (is equal '("First") (shown '("C-x / f s u b j e c t RET [ [ : b r a c k e t e d : ] ] RET"))))
          (tuatara.defaults::state-list-drop tuatara.defaults::*saved-patterns* (list "bracketed"))
          (remhash "bracketed" tuatara.syntax::**own-named-patterns**)))
      ;; the message opened lights the header's line that matched, from its name
      (setf tuatara.defaults::*search-lit* nil)
      (mailbox-search-session list (list "C-x / r C-x / f r e c e i v e d RET r e l a y RET" :searched))
      (tuatara:light-search-filters list list)
      (has (tuatara.defaults::search-state-string (car tuatara.defaults::*search-lit*)) "(?m:^(?i:received):[^\\n]*?(?:relay))")
      (setf tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
      (tuatara.buffer:kill-buffer list))))

;;; Copied out: all shown, and into one mbox file

(define-test (outlook mailbox-copied-out-shown-and-as-mbox)
  (with-test-directory (dir)
    (multiple-value-bind (list job)
        (mailbox-test-list dir (list (cons "Inbox/1.eml" (format nil "From: Kea <kea@example.org>~%Subject: First~%~
                                                                       Date: Tue, 6 Oct 2026 09:00:00 +0000~%~%~
                                                                       From the start~%>From quoted~%Fromage~%no end"))
                                     (cons "Inbox/2.eml" (format nil "Return-Path: <ruru@example.org>~%Subject: Second~%~%two~%"))
                                     (cons "Inbox/3.eml" (format nil "Subject: Third~%~%three~%"))))
      (declare (ignore job))
      (let ((copies (namestring (merge-pathnames "copies/" dir)))
            (mbox (namestring (merge-pathnames "all.mbox" dir))))
        ;; narrowed to two, one marked: a, All shown, copies the two the filter leaves
        (tuatara.tests::run-keys
         (list (lambda () (tuatara:show-buffer list))
               "C-s ^ s u b j e c t : SPC ( F i r s t | T h i r d ) RET" #'wait-for-mailbox-search :tick
               (mailbox-test-go-to list "Third") "m" "TAB"
               (format nil "C-c c a e C-a C-k ~a C-j" (tuatara.tests::rimu-typed copies))
               #'wait-for-mailbox-export :tick)
         :width 140 :height 30)
        (is equal (list (format nil "~a First.eml" (tuatara:format-time "%F %H%M" (encode-universal-time 0 0 9 6 10 2026 0)))
                        "Third.eml")
            (sort (mapcar #'first (tuatara.io:directory-entries copies)) #'string<))
        ;; b: the one marked into one mbox file; again, a name taken gets (2)
        (dolist (keys (list (format nil "C-c c b C-a C-k ~a C-j" (tuatara.tests::rimu-typed mbox))
                            (format nil "C-c c a b C-a C-k ~a C-j" (tuatara.tests::rimu-typed mbox))))
          (tuatara.tests::run-keys
           (list (lambda () (tuatara:show-buffer list)) "C-x / r" (mailbox-test-go-to list "First") "U m" keys
                 #'wait-for-mailbox-export :tick)
           :width 140 :height 30))
        (let ((one (uiop:read-file-string mbox))
              (all (uiop:read-file-string (merge-pathnames "all (2).mbox" dir))))
          (is string= (format nil "From kea@example.org Tue Oct  6 09:00:00 2026~%From: Kea <kea@example.org>~%~
                                   Subject: First~%Date: Tue, 6 Oct 2026 09:00:00 +0000~%~%~
                                   >From the start~%>>From quoted~%Fromage~%no end~%~%")
              one)
          ;; all of them, each after its From line, the address it came back to first
          (is = 3 (/ (length (cl-ppcre:all-matches "(?m)^From " all)) 2))
          (has all (format nil "~%From ruru@example.org "))
          (has all (format nil "~%From MAILER-DAEMON "))))
      (tuatara.buffer:kill-buffer list))))

;;; Attachments earlier in a conversation

(defun mailbox-thread-test-messages ()
  "Two conversations: one linked by Message-ID and In-Reply-To, its first
message carrying a PDF; one by Outlook's conversation index, its first a
picture; and a message of neither."
  (flet ((with-attachment (headers name type)
           (format nil "~aMIME-Version: 1.0~%Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%~
                        Content-Type: text/plain~%~%see attached~%--b~%Content-Type: ~a; name=\"~a\"~%~
                        Content-Transfer-Encoding: base64~%~%JVBERi0xLjQK~%--b--~%"
                   headers type name)))
    (list (cons "Inbox/1.eml" (with-attachment (format nil "Subject: First~%Message-ID: <first@example.org>~%~
                                                           Date: Tue, 6 Oct 2026 09:00:00 +0000~%")
                                               "budget.pdf" "application/pdf"))
          (cons "Inbox/2.eml" (format nil "Subject: Second~%Message-ID: <second@example.org>~%~
                                           In-Reply-To: <first@example.org>~%~%Re: the budget~%"))
          (cons "Inbox/3.eml" (format nil "Subject: Third~%References: <first@example.org> <second@example.org>~%~
                                           Message-ID: <third@example.org>~%~%Re: Re: the budget~%"))
          (cons "Inbox/4.eml" (with-attachment (format nil "Subject: Fourth~%Thread-Index: AQEBAQEBAQEBAQEBAQEBAQEBAQEBAQ==~%")
                                               "map.pdf" "application/pdf"))
          (cons "Inbox/5.eml" (format nil "Subject: Fifth~%Thread-Index: AQEBAQEBAQEBAQEBAQEBAQEBAQEBAQICAgIC~%~%fwd~%"))
          (cons "Inbox/6.eml" (format nil "Subject: Sixth~%~%alone~%")))))

(define-test (outlook named-properties-stop-at-ffff)
  ;; once a mailbox's numbers for named properties are all given, a new name is left out and counted, never
  ;; numbered past #xFFFF into another property's tag
  (let ((names (outlook::make-pst-name-map))
        (guid (make-array 16 :element-type '(unsigned-byte 8) :initial-element 7))
        (outlook::*pst-names-left-out* 0))
    (dotimes (i #x8000) (outlook::pst-name-number names (cons guid i)))
    (let ((renamed (outlook::pst-renamed (outlook::make-pst-message
                                          :properties (list (cons #x8000001F "x") (cons #x8001001F "y"))
                                          :names (list (list* #x8000 guid 5) (list* #x8001 guid "new")))
                                         names)))
      (is equal '(#x8005001F) (mapcar #'car (outlook::pst-message-properties renamed)))
      (is = 1 outlook::*pst-names-left-out*)
      (is = #x8000 (length (outlook::pst-name-map-entries names))))))

(define-test (outlook named-property-sets-numbered-once)
  ;; many property sets are numbered in time that grows with them, and none past what an entry's 15 bits hold
  (let ((names (outlook::make-pst-name-map)) (outlook::*pst-names-left-out* 0) (start (get-internal-real-time)))
    (dotimes (i #x8000) (outlook::pst-name-number names (cons (outlook::pst-join (list (outlook::pst-number i 4)
                                                                                       (outlook::pst-octets 12)))
                                                              1)))
    (is = 3 outlook::*pst-names-left-out*)
    (multiple-value-bind (guids entries strings) (outlook::pst-name-streams names)
      (is = (* 16 32765) (length guids))
      (let ((table (outlook::pst-name-table guids entries strings)))
        (is = 32765 (hash-table-count table))
        (is = 32764 (tuatara:octets-integer (car (gethash #xFFFC table)) 0 4))))
    (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second)))))

(define-test (outlook strings-in-utf-16)
  (is equalp #(65 0 7 1 #x3D #xD8 0 #xDE) (outlook::pst-text (format nil "A~c~c" (code-char #x107) (code-char #x1F600))))
  (is equalp #() (outlook::pst-text "")))

(define-test (outlook label-question-names-no-subject)
  ;; the question for one message says "the message"; its subject is in the details beside it
  (let ((item (outlook::make-mailbox-item :path "/m/Inbox/1" :message t :subject "Kea survey results"))
        (asked nil))
    (sb-int:encapsulate 'outlook::mailbox-labelled-items 'cs-one
                        (lambda (function) (declare (ignore function)) (values t (list item))))
    (sb-int:encapsulate 'tuatara:read-several 'cs-asked
                        (lambda (function prompt offered &rest keys)
                          (declare (ignore function offered))
                          (setf asked (list prompt (getf keys :details)))
                          nil))
    (unwind-protect (outlook::outlook-label)
      (sb-int:unencapsulate 'outlook::mailbox-labelled-items 'cs-one)
      (sb-int:unencapsulate 'tuatara:read-several 'cs-asked))
    (is string= "Label the message with: " (first asked))
    (true (search "Kea survey results" (or (second asked) "")) "~s" asked)
    (is string= "3 messages" (outlook::mailbox-items-question (list item item item)))))

(define-test (outlook mailbox-earlier-items-in-linear-time)
  ;; 1,000 messages each naming 300 others in References: the walk back ends within a bound
  (let* ((ids (loop for i below 1000 collect (format nil "<m~d@example.org>" i)))
         (items (loop for i below 1000
                      collect (outlook::make-mailbox-item
                               :path (format nil "/m/Inbox/~d" i) :message t :attachments 1 :sent i
                               :thread (list (nth i ids)
                                             (loop for j below 300
                                                   collect (cons (nth (mod (+ i 1 (* j 7)) 1000) ids) "References"))
                                             nil nil))))
         (tables (outlook::mailbox-thread-tables (list (cons "Inbox" items))))
         (found :unfinished)
         (walk (sb-thread:make-thread (lambda () (setf found (outlook::mailbox-earlier-items tables (first items))))
                                      :name "earlier items")))
    (when (eq :unfinished (sb-thread:join-thread walk :timeout 5 :default :unfinished))
      (sb-thread:terminate-thread walk))
    (true (listp found) "the walk did not end within 5 s")
    (true (<= 900 (length found) 999) "~d found" (and (listp found) (length found)))))

(define-test (outlook thread-index-bounded)
  ;; a real conversation index is kept; one longer than any conversation makes is none, so that the walk
  ;; over its prefixes stays short however long a header a message brings
  (flet ((index (octets)
           (third (outlook::mailbox-thread-of
                   (outlook::mime-read
                    (tuatara:string-octets (format nil "Thread-Index: ~a~%Subject: x~%~%body~%"
                                                   (tuatara:base64-string
                                                    (make-array octets :element-type '(unsigned-byte 8)
                                                                       :initial-element 171)))))
                   nil))))
    (is = 44 (length (index 22)))
    (is = (+ 44 (* 10 outlook::*mailbox-thread-most*)) (length (index (+ 22 (* 5 outlook::*mailbox-thread-most*)))))
    (false (index 21))
    (false (index 100000))))

(define-test (outlook mailbox-earlier-attachments)
  (with-test-directory (dir)
    (multiple-value-bind (list job) (mailbox-test-list dir (mailbox-thread-test-messages))
      (let* ((items (cdr (first (outlook::mailbox-job-folders job))))
             (tables (outlook::mailbox-job-threads job)))
        (flet ((earlier (n) (mapcar (lambda (found) (outlook::mailbox-item-subject (car found)))
                                    (outlook::mailbox-earlier-items tables (nth n items))))
               (how (n) (mapcar #'cdr (outlook::mailbox-earlier-items tables (nth n items)))))
          ;; by In-Reply-To and References, followed back; by the conversation index; none for the first or one alone
          (is equal '("First") (earlier 1))
          (is equal '("First") (earlier 2))
          (is equal '("Fourth") (earlier 4))
          (is equal '() (earlier 0))
          (is equal '() (earlier 5))
          ;; each says how it was found
          (is equal '("by In-Reply-To") (how 1))
          (is equal '("by References") (how 2))
          (is equal '("by conversation index: header") (how 4))))
      ;; one Message-ID given to two messages: both found, and said
      (multiple-value-bind (list job)
          (mailbox-test-list (merge-pathnames "twice/" dir)
                             (append (mailbox-thread-test-messages)
                                     (list (cons "Inbox/7.eml"
                                                 (format nil "Subject: Seventh~%Message-ID: <first@example.org>~%~
                                                              Date: Wed, 7 Oct 2026 09:00:00 +0000~%MIME-Version: 1.0~%~
                                                              Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%~
                                                              Content-Type: text/plain~%~%x~%--b~%~
                                                              Content-Type: application/pdf; name=\"other.pdf\"~%~
                                                              Content-Transfer-Encoding: base64~%~%JVBERi0xLjQK~%--b--~%")))))
        (let ((found (outlook::mailbox-earlier-items (outlook::mailbox-job-threads job)
                                                     (second (cdr (first (outlook::mailbox-job-folders job)))))))
          (is equal '("First" "Seventh") (mapcar (lambda (f) (outlook::mailbox-item-subject (car f))) found))
          (true (every (lambda (f) (search "<first@example.org> is the Message-ID of 2 messages" (cdr f))) found)))
        (tuatara.buffer:kill-buffer list))
      ;; the reply opened: the first's attachment at its end, opened as the message's own are
      (let ((shown nil) (opened nil))
        (tuatara.tests::run-keys
         (list (lambda () (tuatara:show-buffer list)) (mailbox-test-go-to list "Third") "RET"
               #'wait-for-mail-reading :tick
               (lambda () (setf shown (tuatara.buffer:buffer-string (tuatara:current-buffer))))
               (lambda ()
                 (let ((buffer (tuatara:current-buffer)))
                   (setf (tuatara.buffer:buffer-point buffer)
                         (first (first (tuatara.buffer:buffer-local buffer 'outlook::mail-attachment-places))))))
               "RET" #'wait-for-mail-reading :tick
               (lambda () (setf opened (tuatara.buffer:buffer-name (tuatara:current-buffer)))))
         :width 140 :height 40)
        (has shown "Attachments earlier in this conversation: 1")
        (has shown "(by References)")
        (has shown "First")
        (has shown "budget.pdf")
        (true (search "budget" opened) "~a" opened))
      (tuatara.buffer:kill-buffer list))))

(define-test (outlook earlier-attachments-held-apart)
  ;; a message of a long conversation holds no octets of the earlier messages' attachments, and reads only the
  ;; latest *mail-earlier-most* of them; an attachment's octets are read from its file when it is opened
  (with-test-directory (dir)
    (let* ((earlier (loop for i below 60
                          for path = (merge-pathnames (format nil "~d.eml" i) dir)
                          do (put-test-message path
                                               (format nil "Subject: Earlier ~d~%MIME-Version: 1.0~%~
                                                       Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%~
                                                       Content-Type: text/plain~%~%see attached~%--b~%~
                                                       Content-Type: application/pdf; name=\"part ~d.pdf\"~%~
                                                       Content-Transfer-Encoding: base64~%~%JVBERi0xLjQK~%--b--~%"
                                                       i i))
                          collect (cons (namestring path) (format nil "Earlier ~d" i))))
           (mail (outlook::make-mail :subject "Last")))
      (outlook::mail-read-earlier mail earlier)
      (let ((attachments (loop for (nil . more) in (outlook::mail-earlier mail) append more)))
        (is = 50 (length attachments))
        (is = 10 (outlook::mail-earlier-left mail))
        (is string= "Earlier 10" (car (first (outlook::mail-earlier mail))))
        (true (every (lambda (a) (and (null (outlook::mail-attachment-octets a))
                                      (null (outlook::mail-attachment-part a))
                                      (outlook::mail-attachment-place a)))
                     attachments))
        (true (outlook::mail-attachment-description (first attachments)))
        (has (outlook::mail-brief-text mail) "Last")
        (has (tuatara:pieces-text (outlook::mail-pieces mail)) "10 earlier left out")
        (is equalp (tuatara.text:string-octets (format nil "%PDF-1.4~%"))
            (outlook::mail-attachment-contents (first attachments)))
        (false (outlook::mail-attachment-octets (first attachments)) "read from its file, not kept")))))

;;; Marked, folded, opened and copied out

(define-test (outlook mailbox-marked-while-narrowed)
  ;; a mark given or a folder folded in a narrowed list keeps it narrowed, nothing searched again
  (with-test-directory (dir)
    (let ((list (mailbox-search-test-list dir)) (after-mark nil) (after-fold nil) (jobs nil))
      (tuatara.tests::run-keys
       (list (lambda () (tuatara:show-buffer list))
             "C-s g a n n e t | a l b a t r o s s RET" #'wait-for-mailbox-search :tick
             (lambda () (point-to-line-of list "Second")) "m"
             (lambda () (setf after-mark (tuatara.buffer:buffer-string list)
                              jobs (count-if #'tuatara.defaults::search-filter-job-p tuatara.runtime:*jobs*)))
             (lambda () (point-to-line-of list "Outlook Data File/Inbox")) "RET"
             (lambda () (setf after-fold (tuatara.buffer:buffer-string list))))
       :width 140 :height 30)
      (has after-mark "Filtered by gannet|albatross: 2 of 5 items")
      (is = 0 jobs)
      (is equal '("Second" "Third") (let ((seen '()))
                                      (dolist (s '("First" "Second" "Third" "Fourth" "Fifth") (nreverse seen))
                                        (when (search s after-mark) (push s seen)))))
      (true (search "> " after-mark))
      (has after-fold "Filtered by gannet|albatross")
      (has after-fold "▸ Outlook Data File/Inbox")
      (false (search "Second" after-fold))
      (tuatara.buffer:kill-buffer list))))

(define-test (outlook mailbox-marked-and-copied-out)
  (with-test-directory (dir)
    (let* ((out (merge-pathnames "out/" dir))
           (pst (write-test-octets (merge-pathnames "archive.pst" dir)
                                   (pst-test-head "")))
           (list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
           (job (outlook::make-mailbox-job list pst (namestring out)))
           (sent (encode-universal-time 0 0 9 6 10 2026 0)))
      (flet ((put (name text)
               (funcall (if (search ".eml" name) #'put-test-message #'put-test-file)
                        (merge-pathnames (concatenate 'string "Outlook Data File/" name) out) text))
             (copied (directory) (sort (mapcar (lambda (p) (tuatara.io:native-file-name (namestring p)))
                                            (directory (merge-pathnames "*.*" directory)))
                                    #'string<))
             (text-of (directory name) (uiop:read-file-string (merge-pathnames name directory))))
        ;; each message is written as .eml and .msg
        (put "Inbox/1.eml"
             (format nil
                     "From: Kea <kea@example.org>~%Subject: Re: a/b?~%Date: Tue, 6 Oct 2026 09:00:00 +0000~%~%one~%"))
        (put "Inbox/1.msg" "the first as an Outlook item")
        (put "Inbox/2.eml" (format nil "Subject: Second~%~%two~%"))
        (put "Sent Items/1.eml" (format nil "Subject: Third~%~%three~%"))
        (put "Sent Items/1.msg" "the third as an Outlook item")
        (outlook::mailbox-list job)
        (let* ((inbox (cdr (assoc "Outlook Data File/Inbox" (outlook::mailbox-job-folders job) :test #'string=)))
               (first (first inbox)) (second (second inbox)))
          (is equal '("Re: a/b?" "Second") (mapcar #'outlook::mailbox-item-subject inbox))
          (true (search "Inbox/1.msg" (outlook::mailbox-item-msg first)))
          (false (outlook::mailbox-item-msg second))
          (is = 3 (reduce #'+ (outlook::mailbox-job-folders job) :key (lambda (f) (length (cdr f)))))
          (tuatara.modes:set-major-mode list 'outlook::outlook-mailbox-mode)
          (setf (tuatara.buffer:buffer-local list 'outlook::mailbox-path) pst)
          (outlook::mailbox-render list job)
          (let ((shown '()) (opened nil) (moved nil) (back nil) (marked nil) (stayed nil)
                (copies (namestring (merge-pathnames "copies/" dir))))
            (tuatara.tests::run-keys
             (list (lambda () (tuatara:show-buffer list))
                   ;; C-c h asks before it goes back to the directory: no, and the list stays
                   "C-c h n" (lambda () (setf stayed (tuatara:current-buffer)))
                   ;; m marks the message on the line and moves down; RET and l on a folder's line fold it
                   "m" (lambda () (setf marked (tuatara.defaults::list-marked list :marked)))
                   "k k RET" (lambda () (push (tuatara.buffer:buffer-string list) shown))
                   "l" (lambda () (push (tuatara.buffer:buffer-string list) shown))
                   ;; l opens a message, q comes back to the list, h only moving the cursor
                   "j l" (lambda () (setf opened (tuatara.buffer:buffer-name (tuatara:current-buffer))))
                   "h" (lambda () (setf moved (tuatara:current-buffer)))
                   "q" (lambda () (setf back (tuatara:current-buffer)))
                   ;; C-c c opens the menu of copying out: m copies the one marked as an Outlook item,
                   ;; into a directory asked for, made for it
                   (format nil "C-c c m C-a C-k ~a C-j" (tuatara.tests::rimu-typed copies))
                   #'wait-for-mailbox-export :tick)
             :width 140 :height 30)
            (is equal (list first) marked)
            (true (search "> 2026-10-06" (tuatara.buffer:buffer-string list)))
            ;; the line over the list says the keys, those of a message opened from it too
            ;; moves by word and selections but V's do nothing in the list
            (dolist (keys '("w" "b" "W" "B" "v" "%"))
              (is eq :undefined (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'outlook::outlook-mailbox-mode)
                                                            (tuatara.frontend:parse-key-sequence keys))))
            (false (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'outlook::outlook-mailbox-mode)
                                               (tuatara.frontend:parse-key-sequence "V")))
            (is eq list stayed)
            (has (tuatara.buffer:buffer-string list)
                 "RET or l opens the item on the line, a folder's line folds; C-c p in a")
            ;; filled to the help column, so that the line reads whole in a narrow window
            (true (every (lambda (line) (<= (length line) tuatara:*help-column*))
                         (subseq (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline)) 1 4))
                  "the words over the list are filled")
            (has (first (rest shown)) "▸ Outlook Data File/Inbox (2)")
            (false (search "Second" (first (rest shown))))
            (has (first shown) "Second")
            (is string= "Re: a/b?" opened)
            (is string= "Re: a/b?" (tuatara.buffer:buffer-name moved))
            (is eq list back)
            (let ((name (format nil "~a Re a-b.msg" (tuatara:format-time "%F %H%M" sent))))
              (is equal (list name) (copied copies))
              (is string= "the first as an Outlook item" (text-of copies name))))
          ;; as saved mail, a name taken getting (2); one with no Outlook item written is said
          (let ((copies (namestring (merge-pathnames "more/" dir))))
            (ensure-directories-exist copies)
            (dolist (type '("eml" "eml" "msg"))
              (outlook::mailbox-export-work (outlook::make-mailbox-export-job list (list first second) copies type)))
            (let ((stamp (tuatara:format-time "%F %H%M" sent)))
              (is equal (sort (list (format nil "~a Re a-b.eml" stamp) (format nil "~a Re a-b (2).eml" stamp)
                                    (format nil "~a Re a-b.msg" stamp) "Second.eml" "Second (2).eml")
                              #'string<)
                  (copied copies)))
            (let ((job (outlook::make-mailbox-export-job list (list second) copies "msg")))
              (outlook::mailbox-export-work job)
              (is = 0 (outlook::mailbox-export-job-copied job))
              (has (cdr (first (outlook::mailbox-export-job-not-copied job))) "no Outlook item"))))
        ;; P: the message on the line beside the list, read as any message is into a buffer
        ;; of the preview's own; the next one's as the cursor moves on; P again, none
        (let ((shown '()) (after t))
          (flet ((note-preview ()
                   (let* ((preview tuatara.defaults::*entry-preview*)
                          (buffer (and preview (tuatara.defaults::side-preview-buffer preview))))
                     (push (and buffer (list (tuatara.buffer:buffer-name buffer) (tuatara.buffer:buffer-string buffer)
                                             (type-of (tuatara.modes:buffer-major-mode buffer))))
                           shown))))
            (tuatara.tests::run-keys
             (list (lambda () (setf (tuatara.buffer:buffer-local list :list-preview) nil) (tuatara:show-buffer list))
                   "g g n P" #'wait-for-mail-reading :tick :tick #'note-preview
                   "n" #'wait-for-mail-reading :tick :tick #'note-preview
                   "P" (lambda () (setf after tuatara.defaults::*entry-preview*)))
             :width 140 :height 30))
          (destructuring-bind (second first) shown
            (is string= "Re: a/b? (preview)" (first first))
            (has (second first) "one")
            (is eq 'outlook::outlook-view-mode (third first))
            (is string= "Second (preview)" (first second))
            (has (second second) "two"))
          (false after)
          (false (find-if (lambda (b) (search "(preview)" (tuatara.buffer:buffer-name b))) tuatara.buffer:*buffers*)))
        ;; h, answered yes: the list closed, its directory listed by rimu, point on the mailbox
        (let ((directory nil))
          (tuatara.tests::run-keys
           (list (lambda () (tuatara:show-buffer list))
                 "C-c h y" (lambda () (setf directory (tuatara:current-buffer))))
           :width 140 :height 30)
          (false (tuatara.buffer:live-buffer-p list))
          (true (tuatara.defaults::rimu-list-p directory))
          (is string= "archive.pst" (tuatara.io:native-file-name (tuatara.defaults::shown-file directory)))
          (tuatara.buffer:kill-buffer directory))
        (when (tuatara.buffer:live-buffer-p list) (tuatara.buffer:kill-buffer list))))))

(define-test (outlook mailbox-read-without-programs)
  ;; a mailbox is read by Tuatara itself, no program needed: listed when opened, from a copy, the mailbox's
  ;; access time kept and the copy gone after
  (with-test-directory (dir)
    (let ((pst (pst-test-write (namestring dir) "archive.pst" 2)))
      (has (outlook::outlook-self-check-words) "mailboxes (.pst, .ost) by Tuatara")
      (has (outlook::mailbox-preview-words "archive.pst" 2048) "it is read and its folders and messages listed")
      (sb-posix:utimes pst 946681200 946681200)
      (multiple-value-bind (f editor) (outlook-session pst (list (lambda () nil)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Kea survey 1"))
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      (is = 946681200 (sb-posix:stat-atime (sb-posix:stat pst)))
      (false (directory (merge-pathnames "*/*.pst" (tuatara.defaults::private-cache-directory "mailboxes/")))))))

;;; Previews, loading

(define-test (outlook previews-and-loading)
  (with-test-directory (dir)
    (let ((path (write-test-octets (merge-pathnames "survey.msg" dir) (msg-test-octets))))
      (tuatara.io:call-with-file path
                                 (lambda (fd name size)
                                     (let ((text (outlook::outlook-preview-text fd
                                                                                name
                                                                                size
                                                                                :ole (tuatara.io:read-fd-start fd
                                                                                                               name
                                                                                                               size
                                                                                                               4096))))
                                     (has text "Kea survey results")
                                     (has text "kea.png")
                                     (has text "Twelve kea"))))
      ;; the rest of the file is read from its start, wherever the descriptor stands
      (tuatara.io:call-with-file path
                                 (lambda (fd name size)
                                   (sb-posix:lseek fd 100 sb-posix:seek-set)
                                   (let ((text (outlook::outlook-preview-text
                                                fd name size :ole (tuatara.io:read-fd-start fd name size 100))))
                                     (has text "Kea survey results")
                                     (has text "Twelve kea"))))
      ;; a preview asked to stop ends in the read of the rest of the file, nothing shown
      (tuatara.io:call-with-file path
                                 (lambda (fd name size)
                                   (let ((tuatara.runtime::*work-cancel* (list t)))
                                     (true (typep (handler-case (outlook::outlook-preview-text
                                                                 fd name size :ole
                                                                 (tuatara.io:read-fd-start fd name size 100))
                                                    (tuatara.runtime:job-stopped (c) c))
                                                  'tuatara.runtime:job-stopped)))))
      ;; shown from a list opened safely, the item is not parsed in the editor
      (let ((list (tuatara.buffer:make-buffer "*safe list*" :text "")))
        (setf (tuatara.io:safe-visit-p list) t)
        (unwind-protect
             (tuatara.io:call-with-file path
                                        (lambda (fd name size)
                                          (false (outlook::outlook-preview-text
                                                  fd name size :ole (tuatara.io:read-fd-start fd name size 4096)
                                                  list))))
          (tuatara.buffer:kill-buffer list)))))
  ;; a path is no package's name
  (fail (tuatara-user:load-package "../outlook"))
  ;; the package's views and preview in place
  (true (member 'outlook::mail-visit tuatara.defaults::*file-views*))
  (true (member 'outlook::outlook-preview-text tuatara.defaults::*preview-text-functions*))
  (true (member 'outlook::outlook-self-check-words tuatara.defaults::*self-check-decoder-functions*)))

(define-test (outlook shared-and-deep)
  ;; an entry two storages name belongs to the first alone, and streams coming to more than twice the file
  ;; are refused, so that one stream is never copied for each storage that names it
    (let* ((entries (vector (outlook::make-cfb-entry :name "Root" :type :root :child 1 :index 0)
                            (outlook::make-cfb-entry :name "a" :type :storage :right 2 :child 3 :index 1)
                            (outlook::make-cfb-entry :name "b" :type :storage :child 3 :index 2)
                            (outlook::make-cfb-entry :name "shared" :type :stream :start 0 :size 60 :index 3)))
           (cfb (outlook::%make-cfb :octets (make-array 1024 :element-type '(unsigned-byte 8))
                                    :sector-size 512
                                    :sectors 1
                                           :entries entries :cutoff 4096
                                           :mini-stream (make-array 4096 :element-type '(unsigned-byte 8))
                                           :mini-fat (make-array 64
                                                                 :element-type '(unsigned-byte 32)
                                                                 :initial-element #xFFFFFFFE))))
      (is equal '("shared") (mapcar #'outlook::cfb-entry-name (outlook::cfb-children cfb (aref entries 1))))
      (false (outlook::cfb-children cfb (aref entries 2)))
      (setf (outlook::cfb-entry-size (aref entries 3)) 60)
      (is = 60 (length (outlook::cfb-stream-octets cfb (aref entries 3))))
      (setf (outlook::cfb-given cfb) 2000)
      (fail (outlook::cfb-stream-octets cfb (aref entries 3))))
  ;; RTF nested a hundred thousand deep: read at once, not in time growing with the square of it
  (let ((start (get-internal-real-time)))
    (outlook::rtf-text (make-array 200000 :element-type '(unsigned-byte 8) :initial-element 123))
    (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second)))))

;;; Parts counted, messages sent encoded, attachments, a mailbox's files

(defun outlook-eml (text)
  "The mail TEXT (lines as FORMAT writes them) read as a saved mail."
  (outlook::eml-read (sb-ext:string-to-octets text :external-format :utf-8)))

(defun outlook-multipart (count)
  "A saved mail's text of COUNT plain parts, each named a.txt."
  (with-output-to-string (out)
    (format out "Subject: parts~%Content-Type: multipart/mixed; boundary=b~%~%")
    (dotimes (k count) (format out "--b~%Content-Type: text/plain; name=a.txt~%~%part ~d~%" k))
    (format out "--b--~%")))

(define-test (outlook parts-counted-in-the-whole-message)
  ;; as many parts as may be read, all read: nothing said to be left out; one more, and it is said
  (let ((outlook::*mime-part-limit* 5))
    (let ((mail (outlook-eml (outlook-multipart 5))))
      (is = 5 (length (outlook::mail-attachments mail)))
      (false (find-if (lambda (n) (search "Only its first" n)) (outlook::mail-notes mail))))
    (let ((mail (outlook-eml (outlook-multipart 7))))
      (is = 5 (length (outlook::mail-attachments mail)))
      (true (find-if (lambda (n) (search "Only its first 5 parts" n)) (outlook::mail-notes mail)))))
  ;; the limit is the message's, its multiparts together
  (let ((outlook::*mime-part-limit* 4)
        (inner (format nil
                       "Content-Type: multipart/mixed; boundary=i~%~%--i~%Content-Type: text/plain; name=a.txt~%~%one~%--i~%Content-Type: text/plain; name=b.txt~%~%two~%--i--~%")))
    (let ((mail (outlook-eml (format nil
                                     "Content-Type: multipart/mixed; boundary=b~%~%--b~%~a--b~%~a--b--~%"
                                     inner
                                     inner))))
      (is = 3 (length (outlook::mail-attachments mail)))
      (true (find-if (lambda (n) (search "Only its first 4 parts" n)) (outlook::mail-notes mail))))))

(define-test (outlook attached-message-sent-encoded)
  ;; a message attached in base64 is read as a message
  (let* ((inner (format nil "Subject: Kea survey~%From: tui@example.org~%~%The count is in.~%"))
         (mail (outlook-eml (format nil
                                    "Subject: forwarded~%Content-Type: multipart/mixed; boundary=b~%~%--b~%Content-Type: text/plain~%~%See below.~%~
                                         --b~%Content-Type: message/rfc822~%Content-Transfer-Encoding: base64~%~%~a~%--b--~%"
                                    (tuatara.text:base64-string (tuatara.text:string-octets inner)))))
         (attachment (first (outlook::mail-attachments mail))))
    (true attachment)
    (is string= "Kea survey" (outlook::mail-attachment-name attachment))
    (true (outlook::mail-attachment-message attachment))
    (is string=
        "The count is in."
        (string-trim '(#\Newline) (outlook::mail-body (outlook::mail-attachment-message attachment))))))

(define-test (outlook parameters-split)
  ;; a backslash in quotes takes the character after it, a ; there among them
  (is equal
      '("text/plain" " name=\"a\\\";b\"" " charset=utf-8")
      (outlook::mime-split-parameters "text/plain; name=\"a\\\";b\"; charset=utf-8")))

(define-test (outlook attribute-scanners-made-once)
  ;; an attribute looked up makes no scanner of its own
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (k 10000) (outlook::html-attribute "<a class=x href=\"https://example.org/\">" "href"))
    (true (< (- (sb-ext:get-bytes-consed) before) (* 10000 3 1024))))
  (is string= "https://example.org/" (outlook::html-attribute "<a class=x href=\"https://example.org/\">" "href")))

(define-test (outlook attachment-unlike-its-name-told)
  ;; an attachment whose contents are not what its name says is told as a second value, not by its words
  (true (nth-value 1
                   (outlook::mail-attachment-words (outlook::make-mail-attachment :name "invoice.pdf"
                                                                                  :octets *png-test-octets*))))
  (false (nth-value 1
                    (outlook::mail-attachment-words (outlook::make-mail-attachment :name "kea.png"
                                                                                   :octets *png-test-octets*)))))

(define-test (outlook mailbox-files-counted)
  ;; every file written for a mailbox counted, folders within folders too; the list told when it holds only
  ;; some
  (with-test-directory (dir)
    (let ((root (namestring dir)))
      (dolist (name '("Inbox/1.eml" "Inbox/2.eml" "Inbox/Old/3.eml"))
        (let ((path (tuatara.io:path-join root name)))
          (tuatara.io:ensure-directories path)
          (tuatara.io:replace-file path "kea")))
      (multiple-value-bind (folders more) (outlook::mailbox-folders root :limit 2)
        (is = 2 (reduce #'+ folders :key (lambda (f) (length (cdr f)))))
        (true more))
      (false (nth-value 1 (outlook::mailbox-folders root))))))

(define-test (outlook mailbox-files-taken-in-set-by-setting)
  ;; the most files a mailbox's list takes in is a setting; past it the list says so
  (with-test-directory (dir)
    (let* ((out (merge-pathnames "out/" dir))
           (pst (write-test-octets (merge-pathnames "archive.pst" dir)
                                   (pst-test-head "")))
           (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "archive.pst (mailbox)")))
           (job (outlook::make-mailbox-job buffer pst (namestring out))))
      (dolist (n '(1 2 3))
        (put-test-message (merge-pathnames (format nil "Outlook Data File/Inbox/~d.eml" n) out)
                          (format nil "Subject: Item ~d~%~%text~%" n)))
      (let ((tuatara-user:*outlook-mailbox-most-files* 2))
        (outlook::mailbox-list job))
      (is = 2 (outlook::mailbox-job-total job))
      (true (find-if (lambda (note) (search "*outlook-mailbox-most-files*" note)) (outlook::mailbox-job-notes job))))))

(define-test (outlook outlook-keys-under-c)
  ;; a mode of the package's own takes its keys straight under C-c, and the package binds no key of one character
  (flet ((bound (mode keys)
           (tuatara.command:lookup-key (tuatara:mode-keymap mode) (tuatara.frontend:parse-key-sequence keys))))
    (loop for (mode keys command) in '((outlook::outlook-view-mode "C-c o" outlook::outlook-open-attachment-outside)
                                       (outlook::outlook-view-mode "C-c p" outlook::outlook-view-pages)
                                       (outlook::outlook-view-mode "C-c t" outlook::outlook-view-file-text)
                                       (outlook::outlook-mailbox-mode "C-c h" outlook::outlook-back-to-directory)
                                       (outlook::outlook-mailbox-mode "C-c c" outlook::outlook-export)
                                       (outlook::outlook-mailbox-mode "C-c +" outlook::outlook-label)
                                       (outlook::outlook-mailbox-mode "C-c -" outlook::outlook-unlabel)
                                       (outlook::outlook-mailbox-mode "C-c L" outlook::outlook-filter-labels)
                                       (outlook::outlook-mailbox-mode "C-c M" outlook::outlook-label-manager)
                                       (outlook::outlook-label-manager-mode "C-c O" outlook::outlook-label-open)
                                       (outlook::outlook-label-manager-mode "C-c R" outlook::outlook-label-rename)
                                       (outlook::outlook-label-manager-mode "C-c f" outlook::outlook-labels-forget)
                                       (outlook::outlook-label-manager-mode "C-c e" outlook::outlook-labels-export)
                                       (outlook::outlook-label-manager-mode "C-c i" outlook::outlook-labels-import))
          do (is eq command (bound mode keys) "~a ~a" mode keys))
    (dolist (mode '(outlook::outlook-view-mode outlook::outlook-mailbox-mode outlook::outlook-label-manager-mode))
      (is equal '()
          (loop for (spec . binding) in (tuatara.command:keymap-entries (tuatara:mode-keymap mode))
                for key = (tuatara.frontend:key-description spec)
                when (and (= 1 (length key)) (symbolp binding) binding
                          (eq (symbol-package binding) (find-package "OUTLOOK")))
                  collect key)
          "~a" mode))
    ;; no C-c o prefix in the lists
    (dolist (mode '(outlook::outlook-mailbox-mode outlook::outlook-label-manager-mode))
      (false (tuatara.command:keymap-p (bound mode "C-c o")) "~a" mode))
    ;; C-c l and C-c m stay the lists' own keys
    (is eq 'tuatara.defaults::list-visit (bound 'outlook::outlook-mailbox-mode "C-c l"))
    (is eq 'tuatara.defaults::list-mark-entry (bound 'outlook::outlook-mailbox-mode "C-c m"))
    (is eq 'tuatara.defaults::list-mark-entry (bound 'outlook::outlook-label-manager-mode "C-c m"))))

(define-test (outlook nested-boundary-that-begins-as-the-outer)
  ;; an inner boundary abc.1 is not the outer abc: the outer has two parts, the inner two of its own
  (let* ((text (format nil "Content-Type: multipart/mixed; boundary=abc~%~%--abc~%~
                            Content-Type: multipart/alternative; boundary=abc.1~%~%--abc.1~%~
                            Content-Type: text/plain~%~%plain~%--abc.1~%Content-Type: text/html~%~%<p>html</p>~%~
                            --abc.1--~%--abc  ~%Content-Type: text/plain; name=a.txt~%~%one~%--abc-- ~%"))
         (top (outlook::mime-read (tuatara.text:string-octets text))))
    (is = 2 (length (outlook::mime-part-parts top)))
    (is equal '("multipart/alternative" "text/plain")
        (mapcar #'outlook::mime-part-type (outlook::mime-part-parts top)))
    (is = 2 (length (outlook::mime-part-parts (first (outlook::mime-part-parts top)))))))

(define-test (outlook short-chain-costs-nothing-per-sector)
  ;; a chain of one sector costs the same in a file of a million sectors as in one of ten million
  (let ((table (make-array 1 :initial-element #xFFFFFFFE)))
    (flet ((consed (limit)
             (let ((before (sb-ext:get-bytes-consed)))
               (outlook::cfb-chain 0 table limit)
               (- (sb-ext:get-bytes-consed) before))))
      (consed 10)
      (true (< (consed 1000000) 4096))
      (true (< (consed 10000000) 4096)))))

(define-test (outlook export-name-fits-in-octets)
  ;; a long Cyrillic or Chinese subject is cut to the 255 octets a name may take, its ending kept
  (dolist (letter (list (code-char #x416) (code-char #x4E2D)))
    (let ((name (outlook::mailbox-export-name
                 (outlook::make-mailbox-item :path "/m/Inbox/7" :message t
                                             :sent (encode-universal-time 0 30 10 3 11 2026 0)
                                             :subject (make-string 150 :initial-element letter))
                 "eml")))
      (true (<= (length (tuatara.text:string-octets name)) 255))
      (true (uiop:string-suffix-p name (format nil "~c.eml" letter))))))

(define-test (outlook html-text-loses-no-text)
  (flet ((text (html) (outlook::html-text html)))
    ;; </head> may be left out; a head's title, styles and scripts are no text of the message
    (is string= "Pay 900 to account 12"
        (text "<html><head><title>x</title><body><p>Pay 900 to account 12</p></body></html>"))
    (is string= "Pay" (text "<head><style>p { color: red }</style><script>a < b</script><p>Pay"))
    (is string= "In the head" (text "<head>In the head</head>"))
    ;; a comment with nothing in it, and one ended as browsers also end one
    (is string= (format nil "one~%~%two") (text "<p>one</p><!--><p>two</p>"))
    (is string= "onetwo" (text "one<!--->two"))
    (is string= "onetwo" (text "one<!-- hidden --!>two"))
    ;; a < that begins no tag is text
    (is string= (format nil "price < 100 euro, ring me~%~%next") (text "<p>price < 100 euro, ring me</p><p>next</p>"))
    (is string= (format nil "a < b, it's agreed~%~%Second~%~%Third")
        (text "<p>a < b, it's agreed</p><p>Second</p><p>Third</p>"))
    (is string= "a <3 b </ c" (text "a <3 b </ c"))
    ;; a quotation mark quotes only where a value begins, and only with another after it
    (is string= "one two" (text "<p it's>one <b title=\"a > b\">two"))
    (is string= "seen" (text "<a title='left open>seen"))
    ;; a tag that never ends is text
    (is string= "one <b two" (text "one <b two"))
    ;; what an object or Office's XML holds is shown
    (is string= "Cannot be shown: ring 12" (text "<object data=x><xml>Cannot be shown: ring 12</xml></object>"))
    ;; what is hidden without an end is said
    (is string= (format nil "one~%[8 characters after <!-- not shown: its end is missing]")
        (text "one<!-- two six"))
    (is string= (format nil "one~%[3 characters after <style> not shown: its end is missing]") (text "one<style>two"))
    (is string= "Kea <https://example.org/>" (text "<a href=\"https://example.org/\">Kea"))))

(define-test (outlook html-text-in-linear-time)
  ;; markup that never ends, again and again, is gone through once
  (dolist (piece '("<a title='x " "<p it's a=\"" "<!" "<!--x--" "< " "<head>" "<xml>" "<a href=x>" "</"))
    (let ((html (with-output-to-string (out) (loop repeat 100000 do (write-string piece out))))
          (start (get-internal-real-time)))
      (outlook::html-text html)
      (true (< (- (get-internal-real-time) start) (* 3 internal-time-units-per-second)) "~a" piece))))

(define-test (outlook html-text-costs-little-per-character)
  ;; the text of a page costs about the same per character for a page ten times longer, and little
  (flet ((per-character (count)
           (let* ((html (with-output-to-string (out)
                          (loop repeat count do (write-string "<b>Kea</b>   and <i>tui</i>&amp; ruru<br>" out))))
                  (before (sb-ext:get-bytes-consed)))
             (outlook::html-text html)
             (/ (- (sb-ext:get-bytes-consed) before) (length html)))))
    (per-character 100)
    (let ((small (per-character 2000)) (large (per-character 20000)))
      (format t "~&html-text: ~,1f and ~,1f octets per character~%" small large)
      (true (< small 40))
      (true (< large 40)))))

;;; Outlook mailboxes written, read back by a reader of the tests' own

(defparameter *pst-test-unpermutation*
  (let ((inverse (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (i 256 inverse) (setf (aref inverse (aref outlook::*pst-permutation* i)) i)))
  "The inverse of the permutation data blocks are written with: [MS-PST] 5.1's mpbbI.")

(defun pst-test-number (octets at count)
  "The unsigned integer in COUNT octets of OCTETS from AT, least significant first."
  (tuatara:octets-integer octets at count))

(defstruct (pst-test (:constructor %make-pst-test (path size header)))
  "The mailbox at PATH, of SIZE octets, read by the tests a piece at a time: its HEADER's first 564
octets, its NODES (NID to (DATA SUB PARENT)), its BLOCKS (BID to (IB . CB)), the 64-octet slots
its pages and blocks take (SLOTS, from the number of each AMap to a bit for each of its slots), and
the PROBLEMS found, in words."
  path size header (nodes (make-hash-table)) (blocks (make-hash-table)) (slots (make-hash-table)) (problems '()))

(defun pst-test-range (pst ib size)
  "The SIZE octets of the mailbox PST from the offset IB, read from its file."
  (let ((octets (make-array size :element-type '(unsigned-byte 8))))
    (with-open-file (in (pst-test-path pst) :element-type '(unsigned-byte 8))
      (file-position in ib)
      (read-sequence octets in))
    octets))

(defun pst-test-problem (pst format &rest arguments)
  "Note a problem of PST, FORMAT with ARGUMENTS."
  (push (apply #'format nil format arguments) (pst-test-problems pst)))

(defun pst-test-take (pst ib size what)
  "Note that SIZE octets at IB of PST are taken by WHAT, a problem when some already were."
  (loop for slot from (floor (- ib #x4400) 64) below (floor (- (+ ib size) #x4400) 64)
        do (multiple-value-bind (section bit) (floor slot 3968)
             (let ((bits (or (gethash section (pst-test-slots pst))
                             (setf (gethash section (pst-test-slots pst)) (make-array 3968 :element-type 'bit)))))
               (when (= 1 (sbit bits bit)) (pst-test-problem pst "~a at ~x overlaps" what ib))
               (setf (sbit bits bit) 1)))))

(defun pst-test-page (pst ib bid ptype)
  "The page of PST at IB, checked: its type PTYPE, its CRC, its signature and BID."
  (let ((page (pst-test-range pst ib 512)))
    (unless (and (= ptype (aref page 496)) (= ptype (aref page 497))) (pst-test-problem pst "page ~x type" ib))
    (unless (= (pst-test-number page 500 4) (outlook::pst-crc page :end 496)) (pst-test-problem pst "page ~x CRC" ib))
    (unless (= (pst-test-number page 498 2)
               (if (member ptype '(#x82 #x83 #x84 #x85)) 0 (outlook::pst-signature ib bid)))
      (pst-test-problem pst "page ~x signature" ib))
    (unless (= bid (pst-test-number page 504 8)) (pst-test-problem pst "page ~x BID" ib))
    ;; a page's own identifier keeps its lowest bit clear ([MS-PST] 2.2.2.2)
    (when (and (member ptype '(#x80 #x81 #x86)) (logbitp 0 bid)) (pst-test-problem pst "page ~x BID ~x odd" ib bid))
    (pst-test-take pst ib 512 "page")
    page))

(defun pst-test-walk (pst ib bid ptype)
  "Read the B-tree of PST whose root page is at IB with BID, of PTYPE: its nodes or blocks, each
block checked (its trailer, CRC and signature), the keys in order."
  (let* ((page (pst-test-page pst ib bid ptype))
         (count (aref page 488)) (width (aref page 490)) (level (aref page 491)) (keys '()))
    (dotimes (i count)
      (let ((at (* i width)))
        (push (pst-test-number page at 8) keys)
        (cond ((plusp level)
               (pst-test-walk pst (pst-test-number page (+ at 16) 8) (pst-test-number page (+ at 8) 8) ptype))
              ((= ptype #x81)
               (setf (gethash (pst-test-number page at 8) (pst-test-nodes pst))
                     (list (pst-test-number page (+ at 8) 8) (pst-test-number page (+ at 16) 8)
                           (pst-test-number page (+ at 24) 4))))
              (t (let* ((bid (pst-test-number page at 8)) (block-ib (pst-test-number page (+ at 8) 8))
                        (cb (pst-test-number page (+ at 16) 2)) (size (* 64 (ceiling (+ cb 16) 64)))
                        (block (pst-test-range pst block-ib size)))
                   (setf (gethash bid (pst-test-blocks pst)) (cons block-ib cb))
                   (unless (and (= cb (pst-test-number block (- size 16) 2))
                                (= bid (pst-test-number block (- size 8) 8))
                                (= (pst-test-number block (- size 14) 2) (outlook::pst-signature block-ib bid))
                                (= (pst-test-number block (- size 12) 4) (outlook::pst-crc block :end cb)))
                     (pst-test-problem pst "block ~x trailer" bid))
                   (pst-test-take pst block-ib size "block"))))))
    (unless (equal keys (sort (copy-list keys) #'>)) (pst-test-problem pst "page ~x keys out of order" ib))))

(defun pst-test-read (path)
  "The Unicode mailbox at PATH read and checked as [MS-PST] says (a PST-TEST): the header's magic,
version and CRCs, both B-trees and every block, each allocation map (AMap) and page map, a free map
and a free page map where one is due, and the size the header gives."
  (let* ((size (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)))
         (pst (%make-pst-test path size nil))
         (octets (setf (pst-test-header pst) (pst-test-range pst 0 564))))
    (unless (tuatara:octets-at-p octets "!BDN" 0) (pst-test-problem pst "no magic"))
    (unless (and (= 23 (pst-test-number octets 10 2)) (= #x80 (aref octets 512)))
      (pst-test-problem pst "not Unicode"))
    (unless (= (pst-test-number octets 4 4) (outlook::pst-crc octets :start 8 :end 479))
      (pst-test-problem pst "partial CRC"))
    (unless (= (pst-test-number octets 524 4) (outlook::pst-crc octets :start 8 :end 524))
      (pst-test-problem pst "full CRC"))
    (unless (= size (pst-test-number octets 184 8)) (pst-test-problem pst "size"))
    (when (logbitp 0 (pst-test-number octets 32 8)) (pst-test-problem pst "next page's BID odd"))
    (pst-test-walk pst (pst-test-number octets 224 8) (pst-test-number octets 216 8) #x81)
    (pst-test-walk pst (pst-test-number octets 240 8) (pst-test-number octets 232 8) #x80)
    (let ((free 0))
      (flet ((all-set-p (ib ptype)
               (every (lambda (o) (= o #xFF)) (subseq (pst-test-page pst ib ib ptype) 0 496))))
        (loop for start from #x4400 below size by 253952
              for section from 0
              do (let ((amap (pst-test-page pst start start #x84)))
                   ;; every page map's bits set, as Outlook writes them
                   (when (and (zerop (mod section 8)) (not (all-set-p (+ start 512) #x83)))
                     (pst-test-problem pst "page map ~d" section))
                   (when (and (>= section 128) (zerop (mod (- section 128) 496)))
                     (pst-test-page pst (+ start 1024) (+ start 1024) #x82))
                   ;; a free page map past the first 1,024 page maps and each 3,968 after, its bits set
                   (when (and (>= section 8192) (zerop (mod (- section 8192) 31744))
                              (not (all-set-p (+ start 1024) #x85)))
                     (pst-test-problem pst "free page map ~d" section))
                   ;; the AMap's own page among the slots taken
                   (let ((taken (gethash section (pst-test-slots pst))))
                     (dotimes (slot 3968)
                       (let ((bit (ldb (byte 1 (- 7 (mod slot 8))) (aref amap (floor slot 8)))))
                         (when (zerop bit) (incf free))
                         (unless (= bit (sbit taken slot))
                           (pst-test-problem pst "AMap ~d slot ~d" section slot)
                           (return))))))))
      (unless (= (* 64 free) (pst-test-number octets 200 8)) (pst-test-problem pst "free octets")))
    pst))

(defun pst-test-data (pst bid)
  "The data blocks of the data tree BID of PST, a list, each decoded when the mailbox is permuted."
  (destructuring-bind (ib . cb) (gethash (logandc2 bid 1) (pst-test-blocks pst))
    (let ((data (pst-test-range pst ib cb)))
      (if (logtest bid 2)
          (loop for i below (pst-test-number data 2 2)
                append (pst-test-data pst (pst-test-number data (+ 8 (* 8 i)) 8)))
          (list (if (= 1 (aref (pst-test-header pst) 513))
                    (map 'vector (lambda (o) (aref *pst-test-unpermutation* o)) data)
                    data))))))

(defun pst-test-subnodes (pst bid)
  "The subnodes of the subnode tree BID of PST: a table from each NID to (DATA SUB)."
  (let ((table (make-hash-table)))
    (unless (zerop bid)
      (destructuring-bind (ib . cb) (gethash bid (pst-test-blocks pst))
        (let ((block (pst-test-range pst ib cb)))
          (dotimes (i (pst-test-number block 2 2))
            (if (zerop (aref block 1))
                (let ((at (+ 8 (* 24 i))))
                  (setf (gethash (pst-test-number block at 8) table)
                        (list (pst-test-number block (+ at 8) 8) (pst-test-number block (+ at 16) 8))))
                (maphash (lambda (k v) (setf (gethash k table) v))
                         (pst-test-subnodes pst (pst-test-number block (+ 16 (* 16 i)) 8))))))))
    table))

(defun pst-test-heap (blocks)
  "The items of the heap on BLOCKS (a node's data blocks), a table from each HID to its octets, and
the user root its header names and its client signature, three values."
  (let ((items (make-hash-table)))
    (loop for block in blocks for k from 0
          do (let* ((map (pst-test-number block 0 2)) (count (pst-test-number block map 2)))
               (dotimes (i count)
                 (setf (gethash (logior (ash (1+ i) 5) (ash k 16)) items)
                       (subseq block (pst-test-number block (+ map 4 (* 2 i)) 2)
                               (pst-test-number block (+ map 6 (* 2 i)) 2))))))
    (values items (pst-test-number (first blocks) 4 4) (aref (first blocks) 3))))

(defun pst-test-bth (items hid)
  "The records of the B-tree on a heap whose header is the item HID of ITEMS, each (KEY . DATA)."
  (let* ((header (gethash hid items)) (key (aref header 1)) (entry (aref header 2)))
    (labels ((records (hid level)
               (let ((data (and (plusp hid) (gethash hid items))))
                 (if (zerop level)
                     (loop for at from 0 below (length data) by (+ key entry)
                           collect (cons (subseq data at (+ at key)) (subseq data (+ at key) (+ at key entry))))
                     (loop for at from 0 below (length data) by (+ key 4)
                           append (records (pst-test-number data (+ at key) 4) (1- level)))))))
      (records (pst-test-number header 4 4) (aref header 3)))))

(defun pst-test-value (pst items subnodes hnid)
  "The value an HNID names: an item of ITEMS, or the data of one of SUBNODES of PST."
  (if (zerop (logand hnid #x1F))
      (gethash hnid items)
      (apply #'concatenate '(vector (unsigned-byte 8)) (pst-test-data pst (first (gethash hnid subnodes))))))

(defun pst-test-pc (pst data sub)
  "The properties of the property context whose data tree is DATA and subnode tree SUB, each (TAG .
OCTETS), a value of four octets or fewer cut to its size."
  (multiple-value-bind (items root signature) (pst-test-heap (pst-test-data pst data))
    (assert (= signature #xBC))
    (let ((subnodes (pst-test-subnodes pst sub)))
      (loop for (key . entry) in (pst-test-bth items root)
            for type = (pst-test-number entry 0 2)
            for size = (outlook::pst-fixed-size type)
            collect (cons (logior (ash (pst-test-number key 0 2) 16) type)
                          (if (and size (<= size 4))
                              (subseq entry 2 (+ 2 size))
                              (pst-test-value pst items subnodes (pst-test-number entry 2 4))))))))

(defun pst-test-tc (pst data sub)
  "The rows of the table context whose data tree is DATA and subnode tree SUB, in the order of their
identifiers, each the properties it holds, (TAG . OCTETS)."
  (multiple-value-bind (items root signature) (pst-test-heap (pst-test-data pst data))
    (assert (= signature #x7C))
    (let* ((info (gethash root items))
           (columns (loop for i below (aref info 1) for at = (+ 22 (* 8 i))
                          collect (list (pst-test-number info at 4) (pst-test-number info (+ at 4) 2)
                                        (aref info (+ at 6)) (aref info (+ at 7)))))
           (size (pst-test-number info 8 2)) (ceb (pst-test-number info 6 2))
           (subnodes (pst-test-subnodes pst sub))
           (rows-hnid (pst-test-number info 14 4))
           (blocks (cond ((zerop rows-hnid) '())
                         ((zerop (logand rows-hnid #x1F)) (list (gethash rows-hnid items)))
                         (t (pst-test-data pst (first (gethash rows-hnid subnodes))))))
           (rows (loop for block in blocks
                       append (loop for at from 0 to (- (length block) size) by size
                                    collect (subseq block at (+ at size))))))
      (loop for (nil . index) in (pst-test-bth items (pst-test-number info 10 4))
            collect (let ((row (nth (pst-test-number index 0 4) rows)))
                      (loop for (tag offset width bit) in columns
                            when (logbitp (- 7 (mod bit 8)) (aref row (+ ceb (floor bit 8))))
                              collect (cons tag
                                            (let ((cell (subseq row offset (+ offset width)))
                                                  (size (outlook::pst-fixed-size (outlook::pst-property-type tag))))
                                              (cond ((and size (<= size 8)) cell)
                                                    (size (gethash (pst-test-number cell 0 4) items))
                                                    (t (pst-test-value pst items subnodes
                                                                       (pst-test-number cell 0 4))))))))))))

(defun pst-test-hex (text)
  "The octets the hexadecimal digits in TEXT stand for, anything else passed over."
  (let ((digits (remove-if-not (lambda (c) (digit-char-p c 16)) text)))
    (coerce (loop for i from 0 below (length digits) by 2
                  collect (parse-integer digits :start i :end (+ i 2) :radix 16))
            '(simple-array (unsigned-byte 8) (*)))))

(define-test (outlook pst-checks-as-the-specification-gives)
  ;; [MS-PST] 3.2's sample header: its two CRCs
  (let ((header (pst-test-hex "21 42 44 4E 0E A9 9A 37 53 4D 17 00 13 00 01 01
               5C 07 00 00 D0 7B 99 0B 04 00 00 00 01 00 00 00
               54 02 00 00 00 00 00 00 45 00 00 00 00 04 00 00
               00 04 00 00 04 04 00 00 00 40 00 00 02 00 01 00
               04 04 00 00 00 04 00 00 00 04 00 00 00 80 00 00
               00 04 00 00 00 04 00 00 00 04 00 00 00 04 00 00
               04 04 00 00 04 04 00 00 04 04 00 00 00 04 00 00
               00 04 00 00 00 04 00 00 00 04 00 00 00 04 00 00
               00 04 00 00 00 04 00 00 00 04 00 00 00 04 00 00
               00 04 00 00 00 04 00 00 00 04 00 00 00 04 00 00
               00 04 00 00 00 04 00 00 0F 04 00 00 00 00 00 00
               00 00 00 00 00 00 00 00 00 24 9F 00 00 00 00 00
               00 44 9B 00 00 00 00 00 40 F2 12 00 00 00 00 00
               00 00 00 00 00 00 00 00 4B 02 00 00 00 00 00 00
               00 52 90 00 00 00 00 00 53 02 00 00 00 00 00 00
               00 0A 90 00 00 00 00 00 02 00 00 00 00 00 00 00")))
    (setf header (concatenate '(vector (unsigned-byte 8)) header (make-array 256 :initial-element #xFF)
                              (pst-test-hex "80 01 00 00 34 14 00 00 00 00 00 00 D6 83 D2 1F")
                              (make-array 36 :initial-element 0)))
    (setf header (coerce header '(simple-array (unsigned-byte 8) (*))))
    (is = 564 (length header))
    (is = #x379AA90E (outlook::pst-crc header :start 8 :end 479))
    (is = #x1FD283D6 (outlook::pst-crc header :start 8 :end 524)))
  ;; the permutation of 5.1 is undone by its inverse, and begins as the table does
  (let ((octets (coerce (loop for i below 512 collect (mod (* i 37) 256)) '(simple-array (unsigned-byte 8) (*)))))
    (is = 65 (aref (outlook::pst-substitute (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0)
                                            outlook::*pst-permutation*)
                   0))
    (is equalp octets (map 'vector (lambda (o) (aref *pst-test-unpermutation* o))
                           (outlook::pst-substitute (copy-seq octets) outlook::*pst-permutation*)))
    (is equalp octets (outlook::pst-substitute (outlook::pst-substitute (copy-seq octets) outlook::*pst-permutation*)
                                               outlook::*pst-unpermutation*)))
  ;; 5.5's signature: the halves of the offset and identifier exclusive-ored
  (is = #xDEF0 (outlook::pst-signature #x12345678 #x9ABC))
  ;; 3.8's heap, read by the tests' reader as 3.10 says the message store holds
  (let ((heap (pst-test-hex "EC 00 EC BC 20 00 00 00 00 00 00 00 B5 02 06 00
               40 00 00 00 34 0E 02 01 A0 00 00 00 38 0E 03 00
               00 00 00 00 F9 0F 02 01 60 00 00 00 01 30 1F 00
               80 00 00 00 DF 35 03 00 89 00 00 00 E0 35 02 01
               C0 00 00 00 E3 35 02 01 00 01 00 00 E7 35 02 01
               E0 00 00 00 33 66 0B 00 01 00 00 00 FA 66 03 00
               0D 00 0E 00 FF 67 03 00 00 00 00 00 22 9D B5 0A
               DC D9 94 43 85 DE 90 AE B0 7D 12 70 55 00 4E 00
               49 00 43 00 4F 00 44 00 45 00 31 00 01 00 00 00
               F5 5E F6 66 95 69 CC 4C 83 D1 D8 73 98 99 02 85
               01 00 00 00 00 00 00 00 22 9D B5 0A DC D9 94 43
               85 DE 90 AE B0 7D 12 70 22 80 00 00 00 00 00 00
               22 9D B5 0A DC D9 94 43 85 DE 90 AE B0 7D 12 70
               42 80 00 00 00 00 00 00 22 9D B5 0A DC D9 94 43
               85 DE 90 AE B0 7D 12 70 62 80 00 00 08 00 00 00
               0C 00 14 00 6C 00 7C 00 8C 00 A4 00 BC 00 D4 00
               EC 00")))
    (multiple-value-bind (items root signature) (pst-test-heap (list heap))
      (is = #xBC signature)
      (is = #x20 root)
      (let ((records (pst-test-bth items root)))
        (flet ((value (id)
                 (pst-test-number (cdr (find id records :key (lambda (r) (pst-test-number (car r) 0 2)))) 2 4)))
          (is = 11 (length records))
          (is string= "UNICODE1" (tuatara:utf-16-text (gethash (value #x3001) items)))
          (is = #x89 (value #x35DF))))))
  ;; the same properties written as a property context by the writer, read back alike
  (with-test-directory (dir)
    (let* ((properties (list (outlook::pst-property #x0FF90102
                                                    (pst-test-hex "22 9D B5 0A DC D9 94 43 85 DE 90 AE B0 7D 12 70"))
                             (outlook::pst-property #x3001001F "UNICODE1") (outlook::pst-property #x35DF0003 #x89)
                             (outlook::pst-property #x6633000B t) (outlook::pst-property #x67FF0003 0)
                             (outlook::pst-property #x0E340102 (make-array 5000 :element-type '(unsigned-byte 8)
                                                                                :initial-element 7))))
           (path (namestring (merge-pathnames "one.pst" dir))))
      (tuatara:call-with-free-file (namestring dir) "one.pst"
                                   (lambda (fd path)
                                     (let ((writer (outlook::make-pst-writer fd path)) (subnodes (list '())))
                                       (outlook::pst-node
                                        writer #x21
                                        (outlook::pst-property-context writer properties (outlook::pst-local-nids)
                                                                       subnodes)
                                        (outlook::pst-subnode-tree writer (car subnodes)))
                                       (outlook::pst-finish writer))))
      (let ((pst (pst-test-read path)))
        (is equal '() (pst-test-problems pst))
        (destructuring-bind (data sub parent) (gethash #x21 (pst-test-nodes pst))
          (declare (ignore parent))
          (is equalp (sort (copy-list properties) #'< :key #'car)
              (sort (pst-test-pc pst data sub) #'< :key #'car)))))))

(defun pst-test-check-written (pst count)
  "Check PST, read by the tests, as PST-TEST-WRITE writes a mailbox of COUNT messages: no problems
found, [MS-PST] 2.7.1's nodes, the folders, and each message's properties, recipients and
attachments as written."
  (let ((nodes (pst-test-nodes pst)))
    (is equal '() (pst-test-problems pst))
    ;; [MS-PST] 2.7.1's nodes
    (dolist (nid '(#x21 #x61 #x122 #x12D #x12E #x12F #x1E1 #x201 #x60D #x60E #x60F #x610 #x692 #x671 #x2223
                   #x8022 #x802D #x802E #x802F #x8042 #x804D #x804E #x804F #x8062 #x806D #x806E #x806F))
      (true (gethash nid nodes) "node ~x" nid))
    (flet ((pc (nid) (destructuring-bind (data sub parent) (gethash nid nodes)
                       (declare (ignore parent))
                       (pst-test-pc pst data sub)))
           (tc (nid) (destructuring-bind (data sub parent) (gethash nid nodes)
                       (declare (ignore parent))
                       (pst-test-tc pst data sub)))
           (text (properties tag) (tuatara:utf-16-text (cdr (assoc tag properties)))))
      ;; the root's two rows of [MS-PST] 2.7.1, the search folder of spam in it but not listed
      (is equal '("Top of Personal Folders" "Search Root")
          (mapcar (lambda (row) (text row #x3001001F)) (tc #x12D)))
      (is equal '("Deleted Items" "Inbox") (mapcar (lambda (row) (text row #x3001001F)) (tc #x802D)))
      (let* ((inbox (pst-test-number (cdr (assoc #x67F20003 (second (tc #x802D)))) 0 4))
             (rows (tc (logior (logandc2 inbox #x1F) #xE)))
             (messages (loop for nid being the hash-keys of nodes using (hash-value entry)
                             when (and (= 4 (logand nid #x1F)) (= (third entry) inbox)) collect nid)))
        (is string= "Tests" (text (pc #x21) #x3001001F))
        (is = count (length rows))
        (is = count (length messages))
        (is = count (pst-test-number (cdr (assoc #x36020003 (pc inbox))) 0 4))
        (is equal '("Birds") (mapcar (lambda (row) (text row #x3001001F)) (tc (logior (logandc2 inbox #x1F) #xD))))
        (loop for nid in (sort messages #'<) for i from 0
              do (destructuring-bind (data sub parent) (gethash nid nodes)
                   (declare (ignore parent))
                   (let* ((written (pst-test-message i))
                          (properties (pst-test-pc pst data sub))
                          (subnodes (pst-test-subnodes pst sub)))
                     ;; each property as given, but the flags saying it has attachments; those every
                     ;; message has added
                     (loop for (tag . value) in (outlook::pst-message-properties written)
                           unless (or (= tag #x0E070003) (equalp value (cdr (assoc tag properties))))
                             do (false tag "message ~d property ~x" i tag))
                     (dolist (tag '(#x0E080003 #x0E170003 #x30070040 #x30080040 #x300B0102 #x0E060040))
                       (true (assoc tag properties) "message ~d lacks ~x" i tag))
                     (is = (if (evenp i) #x11 0) (pst-test-number (cdr (assoc #x0E070003 properties)) 0 4))
                     (is equal '("Kākā" "Second")
                         (mapcar (lambda (row) (text row #x3001001F))
                                 (apply #'pst-test-tc pst (gethash #x692 subnodes))))
                     (let ((attachments (loop for k being the hash-keys of subnodes using (hash-value entry)
                                              when (= 5 (logand k #x1F))
                                                collect (pst-test-pc pst (first entry) (second entry)))))
                       (is = (+ (if (evenp i) 1 0) (if (zerop i) 1 0)) (length attachments))
                       (when (evenp i)
                         (let ((file (find #x37010102 attachments :key (lambda (a) (car (assoc #x37010102 a))))))
                           (is equalp (cdr (assoc #x37010102 (first (outlook::pst-message-attachments written))))
                               (cdr (assoc #x37010102 file)))
                           (is = (* 3000 (1+ i)) (pst-test-number (cdr (assoc #x0E200003 file)) 0 4))
                           (is string= (format nil "notes ū ~d.txt" i) (text file #x3707001F))))))))))))

(define-test (outlook pst-written-and-read-back)
  ;; every layer read back by the tests' reader: the checks, the B-trees of several levels, the
  ;; nodes every mailbox has, the folders, each message's properties, recipients and attachments
  (with-test-directory (dir)
    (dolist (encoding '(:permute :none))
      (let ((pst (pst-test-read (pst-test-write (namestring dir) "kea.pst" 240 :encoding encoding))))
        (is = (if (eq encoding :permute) 1 0) (aref (pst-test-header pst) 513))
        (pst-test-check-written pst 240))))
  ;; past 50 GB, the most Outlook takes, nothing is written: refused as the place is given out
  (let ((writer (outlook::make-pst-writer nil "none")))
    (setf (outlook::pst-writer-end writer) (- (* 50 1024 1024 1024) 4096))
    (fail (outlook::pst-allocate writer 8192 64))))

(defun pst-test-skip (writer to)
  "Have WRITER give out nothing more before the offset TO, the octets between given to nothing: a
hole in the file, which takes no room on the drive."
  (outlook::pst-note-free writer (outlook::pst-writer-end writer) to)
  (setf (outlook::pst-writer-end writer) to))

(define-test (outlook pst-written-past-free-page-maps)
  ;; a mailbox of more than 4 GB, its messages read back and its map pages where [MS-PST] 2.2.2.7
  ;; puts them: the free page map (FPMap) due past the first 2 GB among them, which messages go
  ;; round. Holes skip the most of it, so that it takes little room on the drive
  (with-test-directory (dir)
    (let ((messages 0) (path nil))
      (sb-int:encapsulate 'outlook::pst-new-nid 'pst-test-skip
                          (lambda (function writer type)
                            (when (= type 4)
                              (case (incf messages)
                                (3 (pst-test-skip writer (- (outlook::pst-section-start 8192) 20000)))
                                (8 (pst-test-skip writer (+ (expt 2 32) 1000)))))
                            (funcall function writer type)))
      (unwind-protect (setf path (pst-test-write (namestring dir) "far.pst" 12))
        (sb-int:unencapsulate 'outlook::pst-new-nid 'pst-test-skip))
      (let ((pst (pst-test-read path)) (fpmap (+ (outlook::pst-section-start 8192) 1024)))
        (true (> (pst-test-size pst) (expt 2 32)))
        (pst-test-check-written pst 12)
        ;; the FPMap read where it is due, and blocks after it
        (is = #x85 (aref (pst-test-range pst fpmap 512) 496))
        (true (loop for (ib) being the hash-values of (pst-test-blocks pst) thereis (< fpmap ib (expt 2 32))))))))

(defun pst-test-mail (part)
  "What the tests compare of saved mail PART (MIME-READ): its headers but the content type written
with a boundary of its own, its plain text, its HTML, and its attachments, each its name,
type and contents, an attached message compared alike."
  (let* ((leaves (outlook::mime-leaves part))
         (body (outlook::mime-body-part leaves))
         (plain (outlook::mime-text-part leaves "text/plain"))
         (html (outlook::mime-text-part leaves "text/html")))
    (list (remove "content-type" (outlook::mime-part-headers part) :key #'car :test #'string=)
          (and plain (outlook::mime-part-text plain))
          (and html (outlook::mime-part-content html))
          (loop for leaf in leaves
                when (outlook::mime-attachment-p leaf body)
                  collect (list (outlook::mime-part-name leaf) (outlook::mime-part-type leaf)
                                (if (outlook::mime-part-message leaf)
                                    (pst-test-mail (outlook::mime-part-message leaf))
                                    (outlook::mime-part-content leaf)))))))

(defun pst-test-messages (job)
  "The messages JOB read, each (FOLDER . WHAT-PST-TEST-MAIL-COMPARES), FOLDER below the top folder."
  (loop for (folder . items) in (outlook::mailbox-job-folders job)
        append (loop for item in items
                     when (outlook::mailbox-item-message item)
                       collect (cons (format nil "~{~a~^/~}" (rest (uiop:split-string folder :separator "/")))
                                     (pst-test-mail (outlook::mime-read
                                                     (tuatara:file-octets (outlook::mailbox-item-path item))))))))

(defun pst-test-program (name)
  "The full path of the program NAME on the PATH, or NIL: libpff's pffinfo and pffexport, which
the tests use when they are installed."
  (loop for directory in (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":")
        for path = (and (plusp (length directory)) (probe-file (format nil "~a/~a" directory name)))
        when path return (namestring path)))

(defun pst-test-pffinfo (path)
  "What libpff's pffinfo says of the mailbox at PATH, and whether it read it, two values; NIL when
pffinfo is not installed."
  (let ((pffinfo (pst-test-program "pffinfo")))
    (when pffinfo
      (multiple-value-bind (output error code)
          (uiop:run-program (list pffinfo path) :output :string :error-output :string :ignore-error-status t)
        (values (concatenate 'string output error) (zerop code))))))

(defun pst-test-pffexport (path directory)
  "The messages' texts and attachments libpff's pffexport writes of the mailbox at PATH into
DIRECTORY: a table from each file's path below DIRECTORY (Message.txt, its carriage returns left
out, an attached message's too, and Attachments/NAME, an attachment's contents) to its octets; NIL when pffexport is not installed."
  (let ((pffexport (pst-test-program "pffexport")) (files (make-hash-table :test 'equal)))
    (when pffexport
      (uiop:run-program (list pffexport "-q" "-t" (namestring directory) path) :ignore-error-status t)
      (let ((root (namestring (truename (format nil "~a.export/" (string-right-trim "/" (namestring directory)))))))
        (dolist (file (let ((all '()))
                        (uiop:collect-sub*directories root t t
                                                      (lambda (d) (setf all (append (uiop:directory-files d) all))))
                        all)
                      files)
          (let ((name (subseq (namestring file) (length root))))
            (cond ((uiop:string-suffix-p name "/Message.txt")
                   (setf (gethash name files) (remove 13 (tuatara:file-octets (namestring file)))))
                  ((cl-ppcre:scan "/Attachments/[^/]+$" name)
                   (setf (gethash name files) (tuatara:file-octets (namestring file)))))))))))

(define-test (outlook pst-copied-out-and-read-back)
  ;; a mailbox read, its messages written into a new one by C p, and that read again: every message's
  ;; headers, plain and HTML text and attachments as they were, an attached message's too, and by libpff
  ;; where it is installed; a name taken gets (2); nothing is written in an evidence directory
  (with-test-directory (dir)
    (let ((source (pst-test-write (namestring dir) "kea.pst" 12))
          (copies (namestring (ensure-directories-exist (merge-pathnames "copies/" dir)))))
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) source)
        (is = 13 (length (pst-test-messages job)))
        (dotimes (round 2)
          (tuatara.tests::run-keys
           (list (lambda () (tuatara:show-buffer list))
                 (format nil "C-c c a p C-a C-k ~a C-j"
                         (tuatara.tests::rimu-typed (concatenate 'string copies "birds")))
                 #'wait-for-mailbox-export :tick)
           :width 140 :height 30))
        (is equal '("birds (2).pst" "birds.pst")
            (sort (mapcar #'first (tuatara.io:directory-entries copies)) #'string<))
        (let ((pst (pst-test-read (concatenate 'string copies "birds.pst"))))
          (is equal '() (pst-test-problems pst)))
        (multiple-value-bind (back back-job) (pst-test-mailbox (merge-pathnames "back/" dir)
                                                               (concatenate 'string copies "birds.pst"))
          (let ((before (pst-test-messages job)) (after (pst-test-messages back-job)))
            (is = (length before) (length after))
            (loop for a in before for b in after
                  do (is equalp a b)))
          (tuatara.buffer:kill-buffer back))
        ;; and read by libpff: every message's text and attachments as in the first mailbox
        (let ((before (pst-test-pffexport source (merge-pathnames "pff-source" dir)))
              (after (pst-test-pffexport (concatenate 'string copies "birds.pst") (merge-pathnames "pff-birds" dir))))
          (if (null before)
              (skip "libpff's pffexport is not installed here" (true nil))
              (progn
                ;; thirteen messages and the one attached to the first, in Inbox and in Birds
                (is = 15 (count-if (lambda (name) (uiop:string-suffix-p name "Message.txt"))
                                   (alexandria:hash-table-keys before)))
                (is = (hash-table-count before) (hash-table-count after))
                (maphash (lambda (name octets) (is equalp octets (gethash name after) "~a" name)) before))))
        ;; an evidence directory is refused, nothing written there
        (let ((evidence (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir)))))
          (with-evidence-directories ((list evidence))
            (let ((export (outlook::make-mailbox-export-job list (outlook::mailbox-export-items list) evidence "pst"
                                                            "kea.pst" (outlook::mailbox-export-folders
                                                                       list (outlook::mailbox-export-items list))
                                                            (outlook::mailbox-job-directory job))))
              (fail (outlook::mailbox-export-pst-work export))
              (is equal '() (tuatara.io:directory-entries evidence)))))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook pst-name-map-read-by-libpff)
  ;; the map of named properties holds entries, a GUID and a string, and the hash buckets: libpff
  ;; refuses a mailbox whose map has an empty stream
  (with-test-directory (dir)
    (let* ((path (pst-test-write (namestring dir) "map.pst" 2))
           (pst (pst-test-read path)))
      (is equal '() (pst-test-problems pst))
      (destructuring-bind (data sub parent) (gethash #x61 (pst-test-nodes pst))
        (declare (ignore parent))
        (let* ((map (pst-test-pc pst data sub))
               (entries (cdr (assoc #x00030102 map))))
          (is = 251 (pst-test-number (cdr (assoc #x00010003 map)) 0 4))
          (true (and entries (plusp (length entries)) (zerop (mod (length entries) 8))))
          ;; each entry named by a number is in its bucket (one named by a string by the string's CRC)
          (loop for at from 0 below (length entries) by 8
                for bucket = (mod (logxor (pst-test-number entries at 4) (pst-test-number entries (+ at 4) 2)) 251)
                unless (logtest 1 (aref entries (+ at 4)))
                  do (true (assoc (logior (ash (+ #x1000 bucket) 16) #x0102) map) "bucket ~d" bucket))
          (true (plusp (length (cdr (assoc #x00020102 map)))))
          (true (plusp (length (cdr (assoc #x00040102 map)))))))
      (multiple-value-bind (said read) (pst-test-pffinfo path)
        (if said
            (true read "pffinfo: ~a" said)
            (skip "libpff's pffinfo is not installed here" (true nil)))))))

(define-test (outlook pst-heap-of-many-items)
  ;; a block of a heap holds at most 2,047 items, the most an index of 11 bits numbers: a property
  ;; context of 2,500 empty values reads back whole
  (with-test-directory (dir)
    (let ((properties (loop for id from #x6000 below (+ #x6000 2500)
                            collect (outlook::pst-property (logior (ash id 16) #x0102) (outlook::pst-octets 0))))
          (path (namestring (merge-pathnames "many.pst" dir))))
      (tuatara:call-with-free-file (namestring dir) "many.pst"
                                   (lambda (fd path)
                                     (let ((writer (outlook::make-pst-writer fd path)) (subnodes (list '())))
                                       (outlook::pst-node writer #x21
                                                          (outlook::pst-property-context
                                                           writer properties (outlook::pst-local-nids) subnodes)
                                                          0)
                                       (outlook::pst-finish writer))))
      (let ((pst (pst-test-read path)))
        (is equal '() (pst-test-problems pst))
        (destructuring-bind (data sub parent) (gethash #x21 (pst-test-nodes pst))
          (declare (ignore parent))
          (is equalp properties (sort (pst-test-pc pst data sub) #'< :key #'car)))))))

;;; Outlook mailboxes read

(defparameter *pst-test-variants*
  '((:unicode :permute) (:unicode :none) (:unicode :cyclic) (:ansi :permute) (:ansi :cyclic) (:ansi :none))
  "The formats and encodings of the mailboxes the reader's tests write: both formats, each way of encoding.")

(defun pst-test-variant (directory variant count &rest keys)
  "Write a mailbox of COUNT messages (PST-TEST-WRITE, given KEYS too) in DIRECTORY in VARIANT, (FORMAT
ENCODING); its path."
  (apply #'pst-test-write directory (format nil "~(~a-~a~).pst" (first variant) (second variant)) count
         :format (first variant) :encoding (second variant) keys))

(defun pst-test-one (directory name message &key (format :unicode) (encoding :permute))
  "Write a mailbox called NAME in DIRECTORY holding MESSAGE, a PST-MESSAGE, alone in Inbox, in FORMAT
with its blocks ENCODING; its path."
  (pst-test-write directory name 1 :format format :encoding encoding
                                   :each (lambda (i) (and (zerop i) message))))

(defun pst-test-octets (count seed)
  "COUNT octets of a pattern made of SEED, for the contents of an attachment."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (k count octets) (setf (aref octets k) (mod (+ seed (* k 7) (ash k -9)) 251)))))

(define-test (outlook pst-read-node-database)
  ;; both formats and every encoding: the header, both B-trees, every block found and checked, data trees and
  ;; the nodes within a node as the writer made them
  (with-test-directory (dir)
    (dolist (variant *pst-test-variants*)
      (let ((path (pst-test-variant (namestring dir) variant 12)))
        (outlook::with-pst-file (file path)
          (is eq (first variant) (outlook::pst-file-format file))
          (is = (ecase (second variant) (:none 0) (:permute 1) (:cyclic 2)) (outlook::pst-file-crypt file))
          ;; [MS-PST] 2.7.1's nodes, and the messages
          (dolist (nid '(#x21 #x61 #x122 #x12D #x12E #x12F #x8022 #x8062))
            (true (outlook::pst-find-node file nid) "~a: node ~x" variant nid))
          (is = 13 (count 4 (first (outlook::pst-file-nodes file)) :key (lambda (nid) (logand nid #x1F))))
          (destructuring-bind (bids ibs cbs) (outlook::pst-file-blocks file)
            (declare (ignore ibs))
            (loop for bid across bids for cb across cbs
                  do (is = cb (length (outlook::pst-read-block file bid)))))
          (is equal '() (outlook::pst-file-problems file) "~a" variant))))))

(defun pst-test-problems-read (path)
  "The problems the reader finds in the mailbox at PATH, reading every message."
  (outlook::with-pst-file (file path)
    (dolist (nid (outlook::pst-message-nids file) (outlook::pst-file-problems file))
      (outlook::pst-read-message file nid))))

(define-test (outlook pst-read-trees-of-blocks)
  ;; an attachment of 17 MB, a data tree of an XXBLOCK over XBLOCKs in either format, and a message of 700
  ;; attachments, its nodes within it an SIBLOCK over SLBLOCKs in either format, read back whole
  (with-test-directory (dir)
    (let ((large (pst-test-octets (* 17 1024 1024) 3)))
      (dolist (format '(:unicode :ansi))
        (let* ((message (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x0037001F "Large"))
                         :attachments (cons (list (outlook::pst-property #x3707001F "large.bin")
                                                  (outlook::pst-property #x37010102 large))
                                            (loop for i below 699
                                                  collect (list (outlook::pst-property #x3707001F
                                                                                       (format nil "~d.txt" i))
                                                                (outlook::pst-property #x37010102
                                                                                       (pst-test-octets 10 i)))))))
               (path (pst-test-one (namestring dir) (format nil "~(~a~).pst" format) message :format format)))
          (outlook::with-pst-file (file path)
            (multiple-value-bind (data sub) (outlook::pst-find-node file (first (outlook::pst-message-nids file)))
              (declare (ignore data))
              (let* ((subnodes (outlook::pst-subnodes file sub))
                     (attachments (loop for nid being the hash-keys of subnodes
                                        when (= 5 (logand nid #x1F)) collect nid)))
                (is = 700 (length attachments))
                (let ((read (outlook::pst-read-message file (first (outlook::pst-message-nids file)))))
                  (is = 700 (length (outlook::pst-message-attachments read)))
                  (true (equalp large (outlook::pst-value (first (outlook::pst-message-attachments read)) #x37010102)))
                  (is equal "698.txt"
                      (outlook::item-text (car (last (outlook::pst-message-attachments read))) #x3707))))))
          (is equal (quote ()) (pst-test-problems-read path) "~a" format))))))

(defun pst-test-many-properties (i)
  "The message PST-TEST-MESSAGE makes of I, the second with 600 properties more (#x6100 on, whole
numbers): too many for one leaf of its property context's B-tree, which then has an index level."
  (let ((message (pst-test-message i)))
    (when (= i 1)
      (setf (outlook::pst-message-properties message)
            (append (outlook::pst-message-properties message)
                    (loop for id from #x6100 below (+ #x6100 600)
                          collect (outlook::pst-property (logior (ash id 16) 3) id)))))
    message))

(define-test (outlook pst-read-properties-and-tables)
  ;; both formats and every encoding: each message's property context as written, one of 617 properties
  ;; among them, its B-tree with an index level; each recipient table's rows; a folder's contents table of
  ;; 70 rows, more than a block holds; a heap of 2,500 items
  (with-test-directory (dir)
    (dolist (variant *pst-test-variants*)
      (let ((path (pst-test-variant (namestring dir) variant 70 :each #'pst-test-many-properties)))
        (outlook::with-pst-file (file path)
          (let ((nids (loop for nid across (first (outlook::pst-file-nodes file))
                            when (= 4 (logand nid #x1F)) collect nid))
                (folder nil))
            (loop for nid in (butlast nids) for i from 0
                  do (multiple-value-bind (data sub parent) (outlook::pst-find-node file nid)
                       (unless folder (setf folder parent))
                       (let ((written (outlook::pst-message-properties (pst-test-many-properties i)))
                             (read (outlook::pst-read-properties file data sub)))
                         (loop for (tag . value) in written
                               unless (or (= tag #x0E070003) (equalp value (outlook::pst-value read tag)))
                                 do (false tag "~a message ~d property ~8,'0x" variant i tag))
                         (when (= i 1) (true (>= (length read) 610)))
                         (let ((recipients (gethash #x692 (outlook::pst-subnodes file sub))))
                           (is equal '("Kākā" "Second")
                               (mapcar (lambda (row)
                                         (tuatara:utf-16-text (outlook::pst-value (cdr row) #x3001001F) :whole t))
                                       (outlook::pst-read-table file (car recipients) (cdr recipients))))))))
            ;; the contents table of Inbox, its rows in two blocks
            (multiple-value-bind (data sub) (outlook::pst-find-node file (logior (logandc2 folder #x1F) #xE))
              (let ((rows (outlook::pst-read-table file data sub)))
                (is = 70 (length rows))
                (is equal (butlast nids) (mapcar #'car rows))
                (is equal "Kea survey 69 — ūnga ✓ 😀"
                    (tuatara:utf-16-text (outlook::pst-value (cdr (car (last rows))) #x0037001F) :whole t)))))
          (is equal '() (outlook::pst-file-problems file) "~a" variant)))))
  ;; a heap of 2,500 items, more than a block's 2,047, read back whole
  (with-test-directory (dir)
    (let ((properties (loop for id from #x6000 below (+ #x6000 2500)
                            collect (outlook::pst-property (logior (ash id 16) #x0102) (outlook::pst-octets 0)))))
      (tuatara:call-with-free-file (namestring dir) "many.pst"
                                   (lambda (fd path)
                                     (let ((writer (outlook::make-pst-writer fd path)) (subnodes (list '())))
                                       (outlook::pst-node writer #x21
                                                          (outlook::pst-property-context
                                                           writer properties (outlook::pst-local-nids) subnodes)
                                                          0)
                                       (outlook::pst-finish writer))))
      (outlook::with-pst-file (file (namestring (merge-pathnames "many.pst" dir)))
        (multiple-value-bind (data sub) (outlook::pst-find-node file #x21)
          (is equalp properties (sort (outlook::pst-read-properties file data sub) #'< :key #'car)))))))

(define-test (outlook pst-read-messages-listed)
  ;; both formats and every encoding, read as a mailbox opened is: its folders under the message store's
  ;; name, each message as internet mail with its internet headers, its plain text, its HTML and its
  ;; attachments, a message attached as mail within, named as its attachment is
  (with-test-directory (dir)
    (dolist (variant *pst-test-variants*)
      (let ((path (pst-test-variant (namestring dir) variant 12)))
        (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames (format nil "out-~(~a-~a~)/" (first variant)
                                                                                  (second variant))
                                                                          dir)
                                                         path)
          (is equal '("Tests/Inbox" "Tests/Inbox/Birds") (mapcar #'car (outlook::mailbox-job-folders job)))
          (let ((messages (pst-test-messages job)))
            (is = 13 (length messages))
            (loop for (folder headers plain html attachments) in messages
                  for i in (append (loop for i below 12 collect i) (list 0))
                  do (is equal (format nil "Kea survey ~d" i) (cdr (assoc "subject" headers :test #'string=)))
                     (true (search (format nil "Hello ~d" i) plain) "~a: ~d" variant i)
                     (true (search (format nil "<b>~d</b>" i) (tuatara:octets-string html)))
                     (is equal (append (and (evenp i) (list (format nil "notes ū ~d.txt" i)))
                                       (and (zerop i) (list "inner")))
                         (mapcar #'first attachments))
                     (when (evenp i)
                       (is equalp (outlook::pst-value (first (outlook::pst-message-attachments (pst-test-message i)))
                                                      #x37010102)
                           (third (first attachments))))
                     (when (zerop i)
                       (is equal "Kea survey 1" (cdr (assoc "subject" (first (third (second attachments)))
                                                            :test #'string=))))))
          ;; opened, a message shows what its Outlook item says of itself, readpst's left out: when it was
          ;; made, its entry identifier, as the reader wrote it beside the message
          (let* ((item (first (cdr (first (outlook::mailbox-job-folders job)))))
                 (mail (outlook::mail-data-read (outlook::mailbox-item-path item))))
            (true (assoc "Created" (outlook::mail-details mail) :test #'string=))
            (is = 48 (length (cdr (assoc "Entry identifier" (outlook::mail-details mail) :test #'string=)))))
          (is equal '() (outlook::mailbox-job-notes job) "~a" variant)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook mailbox-message-of-many-properties-listed)
  ;; a message of 617 properties, its property context's B-tree with an index level, is listed with the
  ;; others: readpst left such a message out without a word
  (with-test-directory (dir)
    (let ((path (pst-test-write (namestring dir) "many.pst" 3 :each #'pst-test-many-properties)))
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
        (is equal '(("Tests/Inbox" "Kea survey 0" . 2) ("Tests/Inbox" "Kea survey 1" . 0)
                    ("Tests/Inbox" "Kea survey 2" . 1) ("Tests/Inbox/Birds" "Kea survey 0" . 2))
            (pst-test-listed job))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook pst-read-deleted-orphans-and-outside)
  ;; deleted items listed as *outlook-include-deleted* says; a message whose folder is not in the mailbox
  ;; listed among the orphans, one in the root folder outside the top folder: none left out
  (with-test-directory (dir)
    (let ((messages 0) (path nil))
      (sb-int:encapsulate 'outlook::pst-node 'pst-test-parents
                          (lambda (function writer nid data sub &optional (parent 0))
                            (funcall function writer nid data sub
                                     (if (= 4 (logand nid #x1F))
                                         (case (incf messages) (3 #x7FFFE2) (4 #x122) (t parent))
                                         parent))))
      (unwind-protect
           (setf path (tuatara:call-with-free-file
                       (namestring dir) "kept.pst"
                       (lambda (fd path)
                         (outlook::write-pst fd path "Tests" (list (cons '("Deleted Items") (list 0))
                                                                   (cons '("Inbox") (list 1 2 3)))
                                             :each #'pst-test-message)
                         path)))
        (sb-int:unencapsulate 'outlook::pst-node 'pst-test-parents))
      (dolist (deleted '(t nil))
        (let ((tuatara-user:*outlook-include-deleted* deleted))
          (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames (format nil "out-~a/" deleted) dir) path)
            (is equal (append '(("Orphans/folder 7fffe2, not in the mailbox" "Kea survey 2" . 1)
                                ("Outside the top folder" "Kea survey 3" . 0))
                              (and deleted '(("Tests/Deleted Items" "Kea survey 0" . 2)))
                              '(("Tests/Inbox" "Kea survey 1" . 0)))
                (pst-test-listed job))
            (tuatara.buffer:kill-buffer list)))))))

(defun pst-test-patch (path at octets)
  "Write OCTETS over the file at PATH from the offset AT, as damage done to a mailbox."
  (with-open-file (out path :direction :io :element-type '(unsigned-byte 8) :if-exists :overwrite)
    (file-position out at)
    (write-sequence octets out)))

(defun pst-test-block-at (path bid)
  "Where the block BID of the Unicode mailbox at PATH is and how many octets of data it holds, as its
blocks' B-tree says, and where in the file the B-tree's entry for it is, three values."
  (outlook::with-pst-file (file path)
    (let ((page-ib (tuatara:octets-integer (outlook::pst-read-at file 0 564) 240 8)))
      (loop (let* ((page (outlook::pst-read-at file page-ib 512)) (level (aref page 491)) (count (aref page 488)))
              (if (zerop level)
                  (return (loop for i below count for at = (* 24 i)
                                when (= (logandc2 bid 1) (logandc2 (tuatara:octets-integer page at 8) 1))
                                  return (values (tuatara:octets-integer page (+ at 8) 8)
                                                 (tuatara:octets-integer page (+ at 16) 2)
                                                 (+ page-ib at))))
                  (setf page-ib (loop with found = nil
                                      for i below count for at = (* 24 i)
                                      when (<= (tuatara:octets-integer page at 8) bid)
                                        do (setf found (tuatara:octets-integer page (+ at 16) 8))
                                      finally (return found)))))))))

(defun pst-test-node-blocks (path nid)
  "The data tree's and subnode tree's BIDs of the node NID of the mailbox at PATH, two values."
  (outlook::with-pst-file (file path) (outlook::pst-find-node file nid)))

(defun pst-test-read-all (path)
  "Read the mailbox at PATH as listing it does, keeping nothing: open it, find its folders, read each
message and write it as files in memory. Returns the messages that could not be read and the failures
that were no PST-UNREADABLE, each a list of their words; a mailbox that cannot be opened is the
PST-UNREADABLE saying why."
  (let ((unreadable '()) (other '()))
    (outlook::with-pst-file (file path)
      (loop for (nil . nids) in (outlook::pst-listed-folders file)
            do (dolist (nid nids)
                 (handler-case (let ((outlook::*pst-notes* (list '())))
                                 (outlook::item-files (outlook::pst-read-message file nid) nid 1 '()))
                   (outlook::pst-unreadable (condition) (push (princ-to-string condition) unreadable))
                   (error (condition) (push (format nil "~a: ~a" (type-of condition) condition) other))))))
    (values unreadable other)))

(define-test (outlook pst-read-corrupt-files)
  ;; damaged mailboxes read quickly to the end, saying what was wrong: cut short; a B-tree that goes round;
  ;; a block said to lie past the file's end; a block whose check (CRC) does not match; a data tree that
  ;; names its own block; the 4 KB pages of newer offline mailboxes; and bytes changed at random
  (with-test-directory (dir)
    (let* ((good (pst-test-write (namestring dir) "good.pst" 12))
           (octets (tuatara:file-octets good))
           (nids (outlook::with-pst-file (file good) (outlook::pst-message-nids file)))
           (start (get-internal-real-time)))
      (flet ((damaged (name)
               (let ((path (namestring (merge-pathnames name dir))))
                 (write-test-octets path octets)
                 path))
             (refusal (path)
               (handler-case (progn (pst-test-read-all path) nil)
                 (outlook::pst-unreadable (condition) (princ-to-string condition))))
             (listed (path)
               (multiple-value-bind (list job)
                   (pst-test-mailbox (merge-pathnames (format nil "out-~a/" (pathname-name path)) dir) path)
                 (tuatara.buffer:kill-buffer list)
                 job)))
        ;; cut short: the B-trees, written last, are past its end
        (let ((path (namestring (merge-pathnames "short.pst" dir))))
          (write-test-octets path (subseq octets 0 (floor (length octets) 2)))
          (has (refusal path) "past the end of the file")
          (fail (listed path)))
        ;; the nodes' B-tree's root made a page of one level above, naming itself
        (let* ((path (damaged "round.pst"))
               (root (tuatara:octets-integer octets 224 8)) (bid (tuatara:octets-integer octets 216 8))
               (page (subseq octets root (+ root 512))))
          (fill page 0 :end 488)
          (outlook::pst-put page 0 0 8) (outlook::pst-put page 8 bid 8) (outlook::pst-put page 16 root 8)
          (setf (aref page 488) 1 (aref page 489) 20 (aref page 490) 24 (aref page 491) 1)
          (outlook::pst-put page 500 (outlook::pst-crc page :end 496) 4)
          (pst-test-patch path root page)
          (has (refusal path) "goes round"))
        ;; the block of the fourth message's properties said to lie past the end: that message listed as
        ;; one that could not be read, saying why, the rest as they were
        (let ((path (damaged "far.pst")))
          (multiple-value-bind (ib cb entry) (pst-test-block-at path (pst-test-node-blocks path (fourth nids)))
            (declare (ignore ib cb))
            (pst-test-patch path (+ entry 8) (outlook::pst-number (* 4 (length octets)) 8)))
          (let ((items (pst-test-listed (listed path))))
            (is = 13 (length items))
            (true (search "(could not be read) Message" (second (fourth items))))
            (true (search "past the end of the file" (second (fourth items))))))
        ;; an octet of the sixth message's long text changed: its check fails, said in the message and in
        ;; the list's notes, the message read all the same
        (let ((path (damaged "check.pst")))
          (multiple-value-bind (data sub) (pst-test-node-blocks path (nth 5 nids))
            (declare (ignore data))
            (let* ((body (outlook::with-pst-file (file path)
                           (loop for (data) being the hash-values of (outlook::pst-subnodes file sub)
                                 when (> (length (outlook::pst-data-octets file data)) 3580) return data))))
              (multiple-value-bind (ib) (pst-test-block-at path body)
                (pst-test-patch path (+ ib 100) (outlook::pst-number (logxor #x55 (aref octets (+ ib 100))) 1)))))
          (let* ((job (listed path)) (items (pst-test-listed job)))
            (is equal "Kea survey 5" (second (nth 5 items)))
            (has (tuatara:file-text
                  (outlook::mailbox-item-path (nth 5 (cdr (first (outlook::mailbox-job-folders job))))))
                 "X-Tuatara-Reading-Note: the check (CRC) of block")
            (true (find-if (lambda (note) (search "check (CRC)" note)) (outlook::mailbox-job-notes job)))))
        ;; the list of blocks of an attachment of 33,000 octets made to name itself: the attachment said
        ;; not to be in the mailbox, the message listed
        (let ((path (damaged "self.pst")))
          (outlook::with-pst-file (file path)
            (multiple-value-bind (data sub) (outlook::pst-find-node file (nth 10 nids))
              (declare (ignore data))
              (let* ((subnodes (outlook::pst-subnodes file sub))
                     (attachment (loop for nid being the hash-keys of subnodes using (hash-value node)
                                       when (= 5 (logand nid #x1F)) return node))
                     (heap (outlook::pst-node-heap file (car attachment) (cdr attachment) #xBC))
                     (hn (outlook::pst-node-data-hn heap))
                     (record (find #x3701 (outlook::pst-bth-records hn (outlook::pst-hn-root hn))
                                   :key (lambda (r) (tuatara:octets-integer (car r) 0 2))))
                     (hnid (tuatara:octets-integer (cdr record) 2 4))
                     (xblock (car (gethash hnid (outlook::pst-node-data-subnodes heap)))))
                (true (logtest xblock 2) "a list of blocks")
                (pst-test-patch path (+ 8 (pst-test-block-at path xblock)) (outlook::pst-number xblock 8)))))
          (let* ((job (listed path))
                 (item (nth 10 (cdr (first (outlook::mailbox-job-folders job)))))
                 (text (tuatara:file-text (outlook::mailbox-item-path item))))
            (is equal "Kea survey 10" (outlook::mailbox-item-subject item))
            (has text "names block")
            (has text "%28not%20in%20the%20mailbox%29.txt")))
        ;; a newer offline mailbox, of 4 KB pages: refused saying so
        (let ((path (damaged "newer.ost")))
          (pst-test-patch path 10 (outlook::pst-number 36 2))
          (has (refusal path) "4 KiB"))
        ;; octets changed at random, one at a time: every failure a mailbox or message that could not be
        ;; read, said so, none of another kind, none hanging
        (let ((*random-state* (sb-ext:seed-random-state 1119)) (others '()))
          (dotimes (round 300)
            (let ((path (damaged "random.pst"))
                  (at (random (length octets))))
              (pst-test-patch path at (outlook::pst-number (random 256) 1))
              (handler-case (multiple-value-bind (unreadable other) (pst-test-read-all path)
                              (declare (ignore unreadable))
                              (setf others (append other others)))
                (outlook::pst-unreadable () nil)
                (error (condition) (push (format nil "~a at ~d: ~a" (type-of condition) at condition) others)))))
          (is equal '() others))
        (true (< (- (get-internal-real-time) start) (* 120 internal-time-units-per-second)) "all read quickly")))))

(defun pst-test-named-message ()
  "A message holding named properties: an email address of a contact's (PSETID_Address 0x8083), the
string-named Keywords of PS_PUBLIC_STRINGS, and one named by a string in a property set of its own."
  (outlook::make-pst-message
   :properties (list (outlook::pst-property #x001A001F "IPM.Note") (outlook::pst-property #x0037001F "Named")
                     (outlook::pst-property #x8000001F "kea@example.org")
                     (outlook::pst-property #x8001001F "birds")
                     (outlook::pst-property #x80020003 42))
   :names (list (list* #x8000 (outlook::pst-guid "00062004-0000-0000-C000-000000000046") #x8083)
                (list* #x8001 outlook::*pst-public-strings-guid* "Keywords")
                (list* #x8002 (outlook::pst-guid "11223344-5566-7788-99AA-BBCCDDEEFF00") "TuataraCount"))))

(defun pst-test-named-values (message)
  "The named properties of MESSAGE as (GUID NAME . VALUE), in the order of their names' words."
  (sort (loop for (tag . value) in (outlook::pst-message-properties message)
              for id = (ldb (byte 16 16) tag)
              for name = (cdr (assoc id (outlook::pst-message-names message)))
              when (>= id #x8000) collect (list* (car name) (cdr name) value))
        #'string< :key (lambda (entry) (princ-to-string (second entry)))))

;;; Hostile mailboxes: folders, budgets, the reader stopped, the file read

(defun pst-test-marked (i)
  "A message for the tests whose subject is MARK-I, to find it again wherever it is listed."
  (outlook::make-pst-message
   :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                     (outlook::pst-property #x0037001F (format nil "MARK-~d" i))
                     (outlook::pst-property #x1000001F (format nil "body ~d" i)))))

(defun pst-test-write-folders (directory name folders &key (each #'pst-test-marked) (encoding :none))
  "Write a mailbox called NAME in DIRECTORY holding FOLDERS, each (PATH . NUMBERS) as WRITE-PST takes
them, each message EACH of its number, its blocks ENCODING; return its path."
  (tuatara:call-with-free-file directory name
                               (lambda (fd path)
                                 (outlook::write-pst fd path "Tests" folders :encoding encoding :each each)
                                 path)))

(defun pst-test-utf16 (text)
  "TEXT in UTF-16, least significant octet first, as a mailbox keeps a name."
  (let ((octets (make-array (* 2 (length text)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for c across text for i from 0 do (setf (aref octets (* 2 i)) (char-code c)))
    octets))

(defun pst-test-rewrite (path function)
  "Write the mailbox at PATH again as FUNCTION changes its octets, which it is given."
  (let ((octets (tuatara:file-octets path)))
    (funcall function octets)
    (write-test-octets path octets)))

(defun pst-test-rename (path from to)
  "Put the name TO wherever the mailbox at PATH, written unencoded, holds FROM, of the same length."
  (pst-test-rewrite path (lambda (octets)
                         (let ((old (pst-test-utf16 from)) (new (pst-test-utf16 to)))
                           (loop for at = (search old octets) then (search old octets :start2 (1+ at))
                                 while at do (replace octets new :start1 at))))))

(defun pst-test-node-entries (file bid)
  "The entries of the leaf block of nodes within a node BID of the mailbox FILE, each (OFFSET NID DATA
SUB): OFFSET where it lies in the file."
  (destructuring-bind (bids ibs cbs) (outlook::pst-file-blocks file)
    (declare (ignore cbs))
    (let ((ib (svref ibs (outlook::pst-search bids (logandc2 bid 1))))
          (data (outlook::pst-read-block file bid)))
      (loop for i below (tuatara:octets-integer data 2 2) for at = (+ 8 (* 24 i))
            collect (list (+ ib at) (tuatara:octets-integer data at 8) (tuatara:octets-integer data (+ at 8) 8)
                          (tuatara:octets-integer data (+ at 16) 8))))))

(defun pst-test-point (path patches)
  "Write the mailbox at PATH again with each of PATCHES, (OFFSET DATA SUB), setting an entry's data
and subnode trees."
  (pst-test-rewrite path (lambda (octets)
                         (loop for (at data sub) in patches
                               do (dotimes (i 8)
                                    (setf (aref octets (+ at 8 i)) (ldb (byte 8 (* 8 i)) data)
                                          (aref octets (+ at 16 i)) (ldb (byte 8 (* 8 i)) sub)))))))

(defun pst-test-attachment-p (entry)
  "True when ENTRY, as PST-TEST-SUBNODES gives it, is an attachment's."
  (= 5 (logand (second entry) #x1F)))

(defun pst-test-shared-attachments (path)
  "Point every attachment of the first message of the mailbox at PATH at its attachment that has
nodes within it, so that one large attachment is named by all of them."
  (pst-test-point path (outlook::with-pst-file (file path)
                         (let* ((sub (nth-value 1 (outlook::pst-find-node file
                                                                          (first (outlook::pst-message-nids file)))))
                                (attachments (remove-if-not #'pst-test-attachment-p (pst-test-node-entries file sub)))
                                (big (find-if (lambda (entry) (plusp (fourth entry))) attachments)))
                           (loop for entry in attachments
                                 unless (eq entry big) collect (list (first entry) (third big) (fourth big)))))))

(defun pst-test-chained-attachments (path)
  "Make each message of the mailbox at PATH name its first attachment in all its attachments, and that
attachment's message the next message: each message then holds the next ten times, and so on."
  (pst-test-point path (outlook::with-pst-file (file path)
                         (let ((nodes (mapcar (lambda (nid) (multiple-value-list (outlook::pst-find-node file nid)))
                                              (outlook::pst-message-nids file)))
                               (patches '()))
                           (loop for (node next) on nodes while next
                                 do (let* ((attachments (remove-if-not #'pst-test-attachment-p
                                                                       (pst-test-node-entries file (second node))))
                                           (first (first attachments))
                                           (inner (find-if-not #'pst-test-attachment-p
                                                               (pst-test-node-entries file (fourth first)))))
                                      (dolist (entry (rest attachments))
                                        (push (list (first entry) (third first) (fourth first)) patches))
                                      (push (list (first inner) (first next) (second next)) patches)))
                           patches))))

(defun pst-test-fanned (i)
  "Message I with ten attachments, each a message attached."
  (outlook::make-pst-message
   :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                     (outlook::pst-property #x0037001F (format nil "MARK-~d" i)))
   :attachments (loop for k below 10
                      collect (list (outlook::pst-property #x3707001F (format nil "inner ~d" k))
                                    (outlook::pst-property #x37050003 5)
                                    (cons #x3701000D (pst-test-marked (+ 100 k)))))))

(defun pst-test-subjects (job)
  "The subjects of what the list of the mailbox JOB read holds, each (FOLDER . SUBJECT)."
  (loop for (folder . items) in (outlook::mailbox-job-folders job)
        append (loop for item in items collect (cons folder (outlook::mailbox-item-subject item)))))

(defun pst-test-in-time (seconds function)
  "What FUNCTION returns, called on a thread of its own, or :LATE when it takes more than SECONDS,
the thread then ended."
  (let* ((thread (sb-thread:make-thread function))
         (value (sb-thread:join-thread thread :timeout seconds :default :late)))
    (when (eq value :late) (ignore-errors (sb-thread:terminate-thread thread)))
    value))

(define-test (outlook pst-read-deep-folders-kept)
  ;; folders down to 64 deep listed in their place, deeper ones among the orphans, none lost; files the
  ;; reader wrote that are not there to be listed are said
  (with-test-directory (dir)
    (let ((path (pst-test-write-folders (namestring dir) "deep.pst"
                                        (loop for depth from 61 to 65
                                              collect (cons (make-list depth :initial-element "d")
                                                            (list (1+ depth)))))))
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
        (let ((listed (pst-test-subjects job)))
          (is equal '("MARK-62" "MARK-63" "MARK-64" "MARK-65" "MARK-66") (sort (mapcar #'cdr listed) #'string<))
          (is = 64 (length (uiop:split-string (car (rassoc "MARK-64" listed :test #'string=)) :separator "/")))
          (true (uiop:string-prefix-p "Orphans/" (car (rassoc "MARK-66" listed :test #'string=)))))
        (false (find-if (lambda (note) (search "The reader wrote" note)) (outlook::mailbox-job-notes job)))
        (tuatara.buffer:kill-buffer list))
      (sb-int:encapsulate 'tuatara:sandbox-call 'one-file-lost
                          (lambda (function &rest arguments)
                            (multiple-value-prog1 (apply function arguments)
                              (let ((first (first (directory (merge-pathnames "**/*.eml" (third arguments))))))
                                (delete-file first)))))
      (unwind-protect
           (let ((tuatara-user:*outlook-include-deleted* (not tuatara-user:*outlook-include-deleted*)))
             (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "again/" dir) path)
               (true (find-if (lambda (note) (search "The reader wrote 10 files, but 9" note))
                              (outlook::mailbox-job-notes job))
                     "~a" (outlook::mailbox-job-notes job))
               (tuatara.buffer:kill-buffer list)))
        (sb-int:unencapsulate 'tuatara:sandbox-call 'one-file-lost)))))

(define-test (outlook pst-read-folder-names-apart)
  ;; folders beside each other are named apart, case aside, against every name among them; a path too
  ;; long is cut, its whole path shown in the list
  (let ((used (make-hash-table :test 'equal)))
    (is equal '("Birds" "BIRDS (2)" "Birds (2) (2)")
        (mapcar (lambda (name) (outlook::pst-folder-step '("Tests") name used)) '("Birds" "BIRDS" "Birds (2)"))))
  (with-test-directory (dir)
    (let ((path (pst-test-write-folders (namestring dir) "collide.pst"
                                        (list (cons '("Inbox") '(1)) (cons '("QQQQQQQQ1") '(2))
                                              (cons '("QQQQQQQQ2") '(3)) (cons '("QQQQQQQQ1 (2)") '(4))
                                              (cons '("Zed") '(5))))))
      (pst-test-rename path "QQQQQQQQ2" "QQQQQQQQ1")
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out-collide/" dir) path)
        (is equal '("Tests/Inbox" "Tests/QQQQQQQQ1" "Tests/QQQQQQQQ1 (2)" "Tests/QQQQQQQQ1 (2) (2)" "Tests/Zed")
            (sort (mapcar #'car (outlook::mailbox-job-folders job)) #'string<))
        (is = 5 (length (pst-test-subjects job)))
        (tuatara.buffer:kill-buffer list)))
    (let* ((long (make-string 200 :initial-element #\L))
           (path (pst-test-write-folders (namestring dir) "long.pst"
                                         (list (cons '("Inbox") '(1 2 3)) (cons (make-list 20 :initial-element long)
                                                                                '(4)))))
           (out (merge-pathnames "out-long/" dir)))
      (multiple-value-bind (list job) (pst-test-mailbox out path)
        (let ((item (find "MARK-4" (loop for (nil . items) in (outlook::mailbox-job-folders job) append items)
                          :key #'outlook::mailbox-item-subject :test #'equal)))
          (true item)
          (is string= (format nil "Tests~{/~a~}" (make-list 20 :initial-element long))
              (car (find item (outlook::mailbox-job-folders job) :key #'cdr :test #'member)))
          (true (< (length (tuatara:string-octets (enough-namestring (outlook::mailbox-item-path item) out))) 2048)))
        (is = 4 (length (pst-test-subjects job)))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook pst-read-held-to-budgets)
  ;; a message reads no more octets than *outlook-largest-file*, a part named again and again counted
  ;; each time, and no more than its share of messages attached, however they fan out; the reader in
  ;; the tests' own process stays small and quick
  (with-test-directory (dir)
    (let* ((tuatara-user:*outlook-largest-file* (* 8 1024 1024))
           (big (make-array (* 1024 1024) :element-type '(unsigned-byte 8) :initial-element 65))
           (small (tuatara:string-octets "small"))
           (path (pst-test-write-folders
                  (namestring dir) "shared.pst" (list (cons '("Inbox") '(0 1)))
                  :each (lambda (i)
                          (if (plusp i)
                              (pst-test-marked i)
                              (outlook::make-pst-message
                               :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                                 (outlook::pst-property #x0037001F "MARK-0"))
                               :attachments
                               (cons (list (outlook::pst-property #x3707001F "big.bin")
                                           (outlook::pst-property #x37010102 big))
                                     (loop for k below 79
                                           collect (list (outlook::pst-property #x3707001F (format nil "s~d.bin" k))
                                                         (outlook::pst-property #x37010102 small))))))))))
      (pst-test-shared-attachments path)
      (let* ((message (outlook::with-pst-file (file path)
                        (let ((outlook::*pst-notes* (list '())))
                          (outlook::pst-read-message file (first (outlook::pst-message-nids file))))))
             (read (count-if (lambda (attachment) (assoc #x37010102 attachment))
                             (outlook::pst-message-attachments message))))
        (is = 80 (length (outlook::pst-message-attachments message)))
        (true (<= 1 read 8) "~d read" read)))
    (let ((path (pst-test-write-folders (namestring dir) "fan.pst"
                                        (list (cons '("Inbox") (loop for i below 10 collect i)))
                                        :each #'pst-test-fanned)))
      (pst-test-chained-attachments path)
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out-fan/" dir) path)
        (is = 10 (length (pst-test-subjects job)))
        (tuatara.buffer:kill-buffer list))
      (let ((start (get-internal-real-time)))
        (true (consp (pst-test-in-time 20 (lambda () (multiple-value-list (pst-test-read-all path))))))
        (true (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))))))

(defun pst-test-crafted (path count size &key (rows 0) (properties '()) (first-id #x4000))
  "Write a mailbox at PATH holding one message whose COUNT binary properties all name one item of SIZE
octets of its heap, numbered from FIRST-ID, after PROPERTIES; with ROWS, its table of recipients is that
many rows of one name, another such item. Returns the message's NID."
  (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (declare (ignorable out)))
  (let ((fd (sb-posix:open path sb-posix:o-rdwr)))
    (unwind-protect
         (let* ((writer (outlook::make-pst-writer fd path))
                (heap (outlook::make-pst-heap #xBC))
                (held (outlook::pst-octets size))
                (nid (outlook::pst-new-nid writer 4)))
           (fill held 65)
           (let* ((hid (outlook::pst-heap-add heap held))
                  (records (append (loop for (tag . value) in properties
                                         for record = (outlook::pst-octets 8)
                                         do (outlook::pst-put record 0 (ash tag -16) 2)
                                            (outlook::pst-put record 2 (logand tag #xFFFF) 2)
                                            (outlook::pst-put record 4 (outlook::pst-heap-add heap value) 4)
                                         collect record)
                                   (loop for i below count
                                         for record = (outlook::pst-octets 8)
                                         do (outlook::pst-put record 0 (+ first-id (mod i #x1000)) 2)
                                            (outlook::pst-put record 2 #x0102 2)
                                            (outlook::pst-put record 4 hid 4)
                                         collect record)))
                  (sorted (stable-sort records #'< :key (lambda (record) (outlook::octets-integer record 0 2))))
                  (data (outlook::pst-data-tree writer (outlook::pst-heap-chunks
                                                        heap (outlook::pst-bth heap 2 6 sorted))))
                  (sub (if (plusp rows)
                           (multiple-value-bind (table inner)
                               (outlook::pst-table-context
                                writer outlook::*pst-recipient-columns*
                                (loop for i from 1 to rows
                                      collect (cons i (list (outlook::pst-property #x3001001F "Kea")))))
                             (outlook::pst-subnode-tree writer (list (list #x692 table inner))))
                           0)))
             (outlook::pst-node writer nid data sub #x8022))
           (outlook::pst-write-folder writer (outlook::make-pst-folder "" 9) #x122)
           (outlook::pst-write-store writer "Crafted" (outlook::pst-octets 16))
           (outlook::pst-finish writer)
           nid)
      (sb-posix:close fd))))

(define-test (outlook pst-values-of-the-heap-held-to-the-budget)
  ;; a value kept on the heap counts each time it is named, and each value a little more: many records
  ;; naming one item stop at the budget; what was read before is kept and what was not is said, in few notes
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "heap.pst" dir)))
           (nid (pst-test-crafted path 20000 3500
                                  :properties (list (outlook::pst-property #x0037001F "MARK-9")))))
      (outlook::with-pst-file (file path)
        (let* ((outlook::*pst-message-budget* (* 4 1024 1024))
               (notes (list '()))
               (message (let ((outlook::*pst-notes* notes)) (outlook::pst-read-message file nid)))
               (properties (outlook::pst-message-properties message))
               (said (outlook::pst-notes-said notes)))
          (is string= "MARK-9" (outlook::item-text properties #x0037))
          (true (<= 1000000 (reduce #'+ properties :key (lambda (p) (length (cdr p)))) (* 4 1024 1024)))
          (true (<= 2 (length said) 4) "~s" said)
          (true (find-if (lambda (note) (search "more than it is read with" note)) said) "~s" said)
          (true (find-if (lambda (note) (search "properties after it were not read" note)) said) "~s" said)
          ;; said in the message written of it
          (let ((eml (tuatara:octets-string (cdr (first (outlook::item-files message nid 1 said))))))
            (has eml "X-Tuatara-Reading-Note")))))))

(define-test (outlook pst-notes-of-a-message-bounded)
  (let ((outlook::*pst-notes* (list '())))
    (dotimes (i 1000) (outlook::pst-note nil "part ~d" i))
    (let ((said (outlook::pst-notes-said outlook::*pst-notes*)))
      (is = 101 (length said))
      (is string= "part 0" (first said))
      (has (first (last said)) "900 more parts"))))

(defun outlook-test-said (function)
  "What FUNCTION, of no arguments, says with messages as it is called."
  (with-output-to-string (out)
    (sb-int:encapsulate 'tuatara:message 'said
                        (lambda (function &rest arguments)
                          (declare (ignore function))
                          (write-string (apply #'format nil arguments) out)))
    (unwind-protect (funcall function) (sb-int:unencapsulate 'tuatara:message 'said))))

(define-test (outlook copy-out-stopped-says-so)
  ;; a copy stopped says that it was, no error; one that missed many says how many, and the first few
  (let ((job (outlook::make-mailbox-export-job nil nil "/nowhere/" "eml"))
        (items (loop for i below 50
                     collect (cons (outlook::make-mailbox-item :path "/nowhere/1.eml" :subject (format nil "Item ~d" i)) "why"))))
    (flet ((said () (outlook-test-said (lambda () (tuatara:job-take-in job)))))
      (setf (tuatara.runtime:job-status job) :cancelled)
      (is string= (tuatara:job-ending-words job) (said))
      (setf (tuatara.runtime:job-status job) :done
            (outlook::mailbox-export-job-not-copied job) (reverse items))
      (let ((words (said)))
        (has words "50 not copied: Item 0 (why), Item 1 (why), Item 2 (why) and 47 more")
        (false (search "Item 3" words))))))

(define-test (outlook rtf-data-and-hyphens)
  ;; the octets after \\binN are data, whatever they hold; a hyphen after a control word is text
  (flet ((text (rtf) (outlook::rtf-text (tuatara:string-octets rtf))))
    (is string= "before after" (text "{\\rtf1 before{\\bin5 }{\\a}} after}"))
    (is string= "shown" (text "{\\rtf1 {\\bin99999999 shown}}"))
    (is string= "well-known" (text "{\\rtf1 well{\\b0-known}}"))
    (is string= "a-b" (text "{\\rtf1 a\\b-b}"))
    (is string= "ab" (text "{\\rtf1 a\\li-20 b}"))))

(define-test (outlook folders-of-one-name-in-linear-time)
  ;; many folders of one name are numbered without trying each number again
  (let ((used (make-hash-table :test 'equal)) (start (get-internal-real-time)) (last nil))
    (dotimes (i 20000) (setf last (outlook::pst-folder-step '() "Birds" used)))
    (is string= "Birds (20000)" last)
    (is string= "birds (20001)" (outlook::pst-folder-step '() "birds" used))
    (is string= "Birds (7) (2)" (outlook::pst-folder-step '() "Birds (7)" used))
    (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second)))))

(define-test (outlook fetching-counted-in-linear-time)
  ;; what a message would fetch is counted the same, and in time that grows with it
  (flet ((counted (html) (nth-value 1 (outlook::mail-page-html html '() "/nowhere/"))))
    (is = 1 (counted "<img src=\"https://example.org/a.png\">"))
    (is = 1 (counted "<img src=//example.org/a.png>"))
    (is = 1 (counted "<img srcset=\"data:x 1x, https://example.org/a.png 2x\">"))
    (is = 1 (counted "<img srcset=a.png,//example.org/b.png>"))
    (is = 1 (counted "<p style='background:url( \"http://example.org/b.png\")'>"))
    (is = 1 (counted "<style>@import 'https://example.org/c.css';</style>"))
    (is = 2 (counted "<link rel=stylesheet href='//example.org/d.css'><image xlink:href = \" https://example.org/e\"/>"))
    (is = 0 (counted "<a href=\"https://example.org/\">x</a><img src=\"cid:a\">"))
    (dolist (piece '("src=" "src=\"" "src='" "<link " "<link href" "url(" "src=\"," "data=, " "src=a,"))
      (let ((html (with-output-to-string (out) (dotimes (i 30000) (write-string piece out))
                    (write-string ">//" out)))
            (start (get-internal-real-time)))
        (is = 0 (counted html))
        (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second)) "~a" piece)))))

(define-test (outlook references-in-linear-time)
  ;; each message named once, the first header naming it kept, in time that grows with them
  (let* ((part (outlook::mime-read (tuatara:string-octets
                                    (with-output-to-string (out)
                                      (format out "In-Reply-To: <b@x>~%References: <a@x> <b@x>")
                                      (dotimes (i 20000) (format out "~% <~d@x> <a@x>" i))
                                      (format out "~%~%")))))
         (start (get-internal-real-time))
         (earlier (second (outlook::mailbox-thread-of part '()))))
    (is equal '(("<b@x>" . "In-Reply-To") ("<a@x>" . "References") ("<0@x>" . "References")) (subseq earlier 0 3))
    (true (< (- (get-internal-real-time) start) internal-time-units-per-second))))

(define-test (outlook subject-empty-is-none)
  ;; an empty subject is shown as none, as a missing one is
  (dolist (text (list (format nil "From: a@example.org~%Subject: ~%~%x~%") (format nil "From: a@example.org~%~%x~%")))
    (let ((lines (outlook::mail-header-lines (outlook::mime-mail (outlook::mime-read (tuatara:string-octets text))))))
      (is equal "(none)" (second (assoc "Subject" lines :test #'string=)))))
  (is string= "(no subject)" (outlook::mailbox-item-name (outlook::make-mailbox-item :path "/nowhere/1.eml" :subject ""))))

(define-test (outlook labels-read-in-are-those-of-messages)
  ;; a file of labels adds only those an identity of a message carries, a numbered one too, as many as the
  ;; most, and the rest are counted
  (let* ((sum (make-string 64 :initial-element #\a))
         (known (format nil "Inbox~c<a@x>~c~a" #\Tab #\Tab sum))
         (numbered (format nil "~a~c2" known #\Tab)))
    (flet ((new (&rest lines)
             (multiple-value-list (outlook::mailbox-import-lines (make-hash-table :test 'equal) lines)))
           (line (identity &optional (sign "+") (label "kea")) (format nil "~a~c~a~c~a" sign #\Tab label #\Tab identity)))
      (is equal (list (list (line known) (line numbered)) 0) (new (line known) (line numbered) (line known)))
      (is equal (list '() 6)
          (new (line (format nil "x~cy" #\Tab)) (line (string-upcase known)) (line (format nil "~a~c1" known #\Tab))
               (line (format nil "~a~cx" known #\Tab)) (line known "-") (line known "+" " ")))
      (let ((outlook::*mailbox-import-most* 1))
        (is equal (list (list (line known)) 1) (new (line known) (line numbered)))))))

(define-test (outlook label-changes-say-who-was-busy)
  ;; taking labels off says so when another session holds the journal, and a rename counts messages, not lines
  (flet ((words (verb lines had)
           (sb-int:encapsulate 'outlook::mailbox-change-labels 'said
                               (lambda (function &rest arguments)
                                 (declare (ignore function arguments))
                                 (values lines had)))
           (unwind-protect (outlook::mailbox-labels-changed-words verb (list (cons "j" #'identity)))
             (sb-int:unencapsulate 'outlook::mailbox-change-labels 'said))))
    (is string= "Renamed on 1 message" (words "Renamed on" (list "-x" "+y") t))
    (is string= "Taken off 0 messages; 1 label not changed: another session was changing them"
        (words "Taken off" nil nil))))

(define-test (outlook journal-without-a-name-has-none)
  ;; a mailbox whose journal holds an empty name is shown as one whose name is not known
  (false (outlook::mailbox-journal-meta (list (outlook::mailbox-meta-text (list "" "" 0 "sum" 5)))))
  (true (outlook::mailbox-journal-meta (list (outlook::mailbox-meta-text (list "a.pst" "" 0 "sum" 5))))))

(define-test (outlook field-names-of-a-refused-item-not-kept)
  ;; an item refused leaves no field's name behind
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "1.eml" dir))) (names (make-hash-table :test 'equal)))
      (put-test-message path (format nil "Subject: One~%X-Kea: 1~%~%a~%"))
      (outlook::mailbox-item-of path "1.eml" :field-names names)
      (true (plusp (hash-table-count names)))
      (clrhash names)
      (sb-int:encapsulate 'outlook::mailbox-identity-p 'refused (constantly nil))
      (unwind-protect (has (outlook::mailbox-item-subject (outlook::mailbox-item-of path "1.eml" :field-names names))
                           "could not be read")
        (sb-int:unencapsulate 'outlook::mailbox-identity-p 'refused))
      (is = 0 (hash-table-count names)))))

(define-test (outlook mailbox-read-stops-listed)
  ;; a message that cannot be written is written as unreadable and the rest go on; a reader that fails
  ;; part way has what it wrote listed, and the list says where it stopped and why
  (with-test-directory (dir)
    (let ((path (pst-test-write-folders (namestring dir) "three.pst" (list (cons '("Inbox") '(1 2 3)))))
          (out (namestring (merge-pathnames "out/" dir))))
      (put-test-file (merge-pathnames "Tests/Inbox/2.eml" out) "in the way")
      (destructuring-bind (how problems files)
          (outlook::mailbox-read-shut-in (list path) out :deleted t :seconds 60 :space (expt 2 30)
                                                         :largest-file (* 1024 1024) :nesting 8)
        (declare (ignore problems))
        (is equal "done" how)
        (is = 5 files))
      (true (probe-file (merge-pathnames "Tests/Inbox/2.unreadable" out)))
      (true (probe-file (merge-pathnames "Tests/Inbox/3.eml" out))))
    (let ((pst (write-test-octets (merge-pathnames "archive.pst" dir)
                                  (pst-test-head "stops"))))
      (sb-int:encapsulate 'tuatara:sandbox-call 'failing
                          (lambda (function name inputs directory &rest keys)
                            (declare (ignore function name inputs keys))
                            (put-test-message (merge-pathnames "Tests/Inbox/1.eml" directory)
                                              (format nil "Subject: Written first~%~%one~%"))
                            (values nil "Reading the mailbox failed: broken on purpose" :failed 0)))
      (unwind-protect
           (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "stopped/" dir) pst)
             (is equal '("Written first") (mapcar #'cdr (pst-test-subjects job)))
             (true (find-if (lambda (note) (and (search "Reading stopped" note) (search "broken on purpose" note)))
                            (outlook::mailbox-job-notes job))
                   "~a" (outlook::mailbox-job-notes job))
             (tuatara.buffer:kill-buffer list))
        (sb-int:unencapsulate 'tuatara:sandbox-call 'failing)))))

(define-test (outlook mailbox-read-through-one-descriptor)
  ;; the mailbox read is the file summed and judged, even when the directory it is in is swapped for
  ;; another holding a mailbox of the same name while it is read
  (with-test-directory (dir)
    (let* ((case (merge-pathnames "case/" dir))
           (path (pst-test-write (namestring (ensure-directories-exist case)) "kea.pst" 3))
           (other (pst-test-write (namestring dir) "other.pst" 6)))
      (sb-int:encapsulate 'tuatara:sandbox-call 'swapped
                          (lambda (function &rest arguments)
                            (rename-file case (merge-pathnames "moved/" dir))
                            (ensure-directories-exist case)
                            (rename-file other path)
                            (unwind-protect (apply function arguments)
                              (rename-file path other)
                              (uiop:delete-empty-directory case)
                              (rename-file (merge-pathnames "moved/" dir) case))))
      (unwind-protect
           (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
             (is = 4 (length (pst-test-subjects job)))
             (tuatara.buffer:kill-buffer list))
        (sb-int:unencapsulate 'tuatara:sandbox-call 'swapped)))))

(define-test (outlook pst-read-unchecked-values-refused-in-place)
  ;; an object attached with no word of how it is attached is read as data; a table's cell too narrow
  ;; to name its value is noted, the message read all the same
  (with-test-directory (dir)
    (let ((path (pst-test-write-folders
                 (namestring dir) "object.pst" (list (cons '("Inbox") '(1)))
                 :each (lambda (i)
                         (outlook::make-pst-message
                          :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                            (outlook::pst-property #x0037001F (format nil "MARK-~d" i)))
                          :attachments (list (list (outlook::pst-property #x3707001F "inner")
                                                   (cons #x3701000D (pst-test-marked 100)))))))))
      (multiple-value-bind (unreadable other) (pst-test-read-all path)
        (is equal '() unreadable)
        (is equal '() other)))
    (let ((path (pst-test-write (namestring dir) "narrow.pst" 2 :encoding :none)))
      ;; the display name's column in each table said to be two octets wide, not four
      (pst-test-rewrite path (lambda (octets)
                             (let ((column (make-array 4 :element-type '(unsigned-byte 8)
                                                         :initial-contents '(#x1F #x00 #x01 #x30))))
                               (loop for at = (search column octets) then (search column octets :start2 (1+ at))
                                     while at
                                     when (= 4 (aref octets (+ at 6))) do (setf (aref octets (+ at 6)) 2)))))
      (multiple-value-bind (unreadable other) (pst-test-read-all path)
        (is equal '() unreadable)
        (is equal '() other)))))

(define-test (outlook pst-table-rows-cost-the-same-however-many-blocks)
  ;; finding a table's row costs the same in a table of thousands of blocks as in one of four
  (flet ((seconds (blocks)
           (let* ((block (make-array 8176 :element-type '(unsigned-byte 8) :initial-element 0))
                  (key (outlook::pst-number 1 4))
                  (value (outlook::pst-number (* 1022 (1- blocks)) 4))
                  (records (loop repeat 200000 collect (cons key value)))
                  (info (let ((octets (make-array 22 :element-type '(unsigned-byte 8) :initial-element 0)))
                          (setf (aref octets 0) #x7C (aref octets 6) 8 (aref octets 8) 8 (aref octets 10) #x20
                                (aref octets 14) #x3F)
                          octets))
                  (subnodes (let ((table (make-hash-table))) (setf (gethash #x3F table) (cons 1 0)) table))
                  (data (outlook::make-pst-node-data nil (outlook::%make-pst-hn nil #x7C 0) subnodes))
                  (stubs (list (cons 'outlook::pst-node-heap (lambda (&rest rest) (declare (ignore rest)) data))
                               (cons 'outlook::pst-heap-item (lambda (&rest rest) (declare (ignore rest)) info))
                               (cons 'outlook::pst-data-blocks
                                     (lambda (&rest rest)
                                       (declare (ignore rest))
                                       (make-list blocks :initial-element block)))
                               (cons 'outlook::pst-block-room (lambda (&rest rest) (declare (ignore rest)) 8176))
                               (cons 'outlook::pst-bth-records (lambda (&rest rest) (declare (ignore rest)) records))
                               (cons 'outlook::pst-row-cells (lambda (&rest rest) (declare (ignore rest)) '())))))
             (loop for (name . stub) in stubs
                   do (let ((stub stub)) (sb-int:encapsulate name 'cost (lambda (function &rest rest)
                                                                          (declare (ignore function))
                                                                          (apply stub rest)))))
             (unwind-protect
                  (let ((start (get-internal-real-time)))
                    (is = 200000 (length (outlook::pst-read-table nil 1 1)))
                    (/ (- (get-internal-real-time) start) internal-time-units-per-second))
               (loop for (name) in stubs do (sb-int:unencapsulate name 'cost))))))
    (seconds 4)
    (let ((few (seconds 4)) (many (seconds 4000)))
      (format t "~&table rows: ~,3f s with 4 blocks, ~,3f s with 4,000~%" few many)
      (true (< many (+ 0.25 (* 4 few)))))))

(define-test (outlook mailbox-files-walk-bounded)
  ;; what the reader wrote is gone through no further than a count of entries, and stops with its job
  (with-test-directory (dir)
    (let ((root (namestring dir)) (calls 0))
      (dotimes (i 30)
        (put-test-file (merge-pathnames (format nil "f~d/1.eml" i) dir) "kea"))
      (true (outlook::mailbox-files root (lambda (&rest rest) (declare (ignore rest)) (incf calls)) :limit 10))
      (true (<= calls 10) "~d" calls)
      (let* ((job (outlook::make-mailbox-job (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "walk"))
                                             root root))
             (tuatara.runtime:*job* job))
        (setf (car (tuatara:job-cancel job)) t)
        (fail (outlook::mailbox-files root (lambda (&rest rest) (declare (ignore rest))))
            'tuatara.runtime:job-stopped)
        (tuatara.buffer:kill-buffer (tuatara:job-buffer job))))))

(defun pst-test-shared-message (big count)
  "A message for the tests, MARK-0, with an attachment of BIG octets and COUNT small ones, to be pointed
at the big one (PST-TEST-SHARED-ATTACHMENTS)."
  (outlook::make-pst-message
   :properties (list (outlook::pst-property #x001A001F "IPM.Note") (outlook::pst-property #x0037001F "MARK-0")
                     (outlook::pst-property #x1000001F "body 0"))
   :attachments (cons (list (outlook::pst-property #x3707001F "big.bin")
                            (outlook::pst-property #x37010102 (make-array big :element-type '(unsigned-byte 8)
                                                                              :initial-element 65)))
                      (loop for k below count
                            collect (list (outlook::pst-property #x3707001F (format nil "s~d.bin" k))
                                          (outlook::pst-property #x37010102 (tuatara:string-octets "small")))))))

(define-test (outlook pst-read-names-map-apart-from-messages)
  ;; the map of named properties is read once, with a budget of its own: a message that spends its budget
  ;; leaves it whole for the next; a map that cannot be read is said in each message it leaves unnamed
  (with-test-directory (dir)
    (let* ((tuatara-user:*outlook-largest-file* (* 4 1024 1024))
           (named (pst-test-named-message))
           (path (pst-test-write-folders (namestring dir) "names.pst" (list (cons '("Inbox") '(0 1)))
                                         :each (lambda (i)
                                                 (if (zerop i) (pst-test-shared-message (* 1024 1024) 79) named)))))
      (pst-test-shared-attachments path)
      (outlook::with-pst-file (file path)
        (destructuring-bind (first second) (outlook::pst-message-nids file)
          (let ((outlook::*pst-notes* (list '())))
            (outlook::pst-read-message file first))
          (is equalp (pst-test-named-values named) (pst-test-named-values (outlook::pst-read-message file second)))))
      (sb-int:encapsulate 'outlook::pst-name-table 'broken
                          (lambda (function &rest rest)
                            (declare (ignore function rest))
                            (outlook::pst-fail "broken on purpose")))
      (unwind-protect
           (outlook::with-pst-file (file path)
             (let ((notes (list '())))
               (let ((outlook::*pst-notes* notes))
                 (outlook::pst-read-message file (second (outlook::pst-message-nids file))))
               (true (find-if (lambda (note) (search "stand for nothing known" note)) (car notes)) "~a" (car notes))))
        (sb-int:unencapsulate 'outlook::pst-name-table 'broken)))))

(define-test (outlook pst-read-message-kept-within-memory)
  ;; a message naming one large attachment again and again stops at its budget before the reader's memory
  ;; runs out: its body and the attachments read are kept, the rest said unreadable
  (true (< (outlook::mailbox-message-budget (outlook::mailbox-reader-memory)) tuatara-user:*outlook-largest-file*))
  ;; taken from the heap Tuatara gives the reader, however Tuatara reckons it
  (let ((tuatara.packages::*sandbox-call-heap-room* (* 256 1024 1024))
        (tuatara-user:*outlook-largest-file* (expt 2 40)))
    (is = (floor (tuatara:sandbox-call-heap (* 2 1024 1024 1024)) 8)
        (outlook::mailbox-message-budget (* 2 1024 1024 1024))))
  (with-test-directory (dir)
    (let ((path (pst-test-write-folders (namestring dir) "mem.pst" (list (cons '("Inbox") '(0 1 2 3)))
                                        :each (lambda (i) (if (zerop i)
                                                              (pst-test-shared-message (* 20 1024 1024) 79)
                                                              (pst-test-marked i))))))
      (pst-test-shared-attachments path)
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
        (let ((item (find "MARK-0" (loop for (nil . items) in (outlook::mailbox-job-folders job) append items)
                          :key #'outlook::mailbox-item-subject :test #'equal)))
          (true item "~a" (pst-test-subjects job))
          (true (and item (plusp (outlook::mailbox-item-attachments item)))))
        (is = 4 (length (pst-test-subjects job)))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook item-eml-copies-an-attachment-once)
  ;; a large attachment's base64 is copied once, into the mail written, so that writing a message read to its
  ;; budget keeps within the reader's memory: under 2 octets consed past the base64 for each of it, 5 before
  (flet ((extra (size)
           (let* ((message (pst-test-shared-message size 0))
                  (data (outlook::pst-value (first (outlook::pst-message-attachments message)) #x37010102))
                  (start (sb-ext:get-bytes-consed)))
             (outlook::mime-base64 data)
             (let ((base64 (- (sb-ext:get-bytes-consed) start))
                   (before (sb-ext:get-bytes-consed)))
               (outlook::item-eml message)
               (- (sb-ext:get-bytes-consed) before base64)))))
    (extra 1024)
    (let ((each (/ (- (extra (* 8 1024 1024)) (extra (* 4 1024 1024))) (* 4/3 4 1024 1024))))
      (true (< each 2) "~,2f octets for each octet of base64" (float each)))))

(defun pst-test-golden-message ()
  "A small message for the tests with a plain and an HTML text, a file attached and a message attached
that has a file attached of its own."
  (flet ((message (subject text html attachments)
           (outlook::make-pst-message
            :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                              (outlook::pst-property #x0037001F subject)
                              (outlook::pst-property #x1000001F text)
                              (outlook::pst-property #x10130102 (tuatara:string-octets html))
                              (outlook::pst-property #x007D001F
                                                     (format nil "From: Tui <tui@example.org>~%Subject: ~a~%~
                                                                  Date: Thu, 30 Apr 2026 09:15:00 +0000~%" subject)))
            :attachments attachments))
         (file (name bytes)
           (list (outlook::pst-property #x3707001F name) (outlook::pst-property #x370E001F "application/x-kea")
                 (outlook::pst-property #x37010102 (coerce bytes '(simple-array (unsigned-byte 8) (*)))))))
    (message "Outer" "Kia ora" "<p>Kia ora</p>"
             (list (file "one.bin" (loop for k below 100 collect (mod (* k 7) 251)))
                   (list (outlook::pst-property #x3707001F "inner") (outlook::pst-property #x37050003 5)
                         (cons #x3701000D (message "Inner" "Tena koe" "<p>Tena koe</p>"
                                                   (list (file "two.bin" (loop for k below 70 collect (mod (* k 3) 256)))))))))))

(define-test (outlook item-eml-octets-pinned)
  ;; the mail written for a message with alternative texts, a file and a message attached with a file of its
  ;; own: the octets the writer made before it wrote in pieces
  (is equal
      "From: Tui <tui@example.org>
Subject: Outer
Date: Thu, 30 Apr 2026 09:15:00 +0000
MIME-Version: 1.0
Content-Type: multipart/mixed; boundary=\"=_tuatara_2\"

--=_tuatara_2
Content-Type: multipart/alternative; boundary=\"=_tuatara_0\"

--=_tuatara_0
Content-Type: text/plain; charset=\"utf-8\"
Content-Transfer-Encoding: quoted-printable

Kia ora
--=_tuatara_0
Content-Type: text/html
Content-Transfer-Encoding: quoted-printable

<p>Kia ora</p>
--=_tuatara_0--

--=_tuatara_2
Content-Type: application/x-kea; name=\"one.bin\"
Content-Disposition: attachment; filename=\"one.bin\"
Content-Transfer-Encoding: base64

AAcOFRwjKjE4P0ZNVFtiaXB3foWMk5qhqK+2vcTL0tng5+71AQgPFh0kKzI5QEdOVVxjanF4f4aN
lJuiqbC3vsXM09rh6O/2AgkQFx4lLDM6QUhPVl1ka3J5gIeOlZyjqrG4vw==

--=_tuatara_2
Content-Type: message/rfc822
Content-Disposition: attachment; filename=\"inner\"

From: Tui <tui@example.org>
Subject: Inner
Date: Thu, 30 Apr 2026 09:15:00 +0000
MIME-Version: 1.0
Content-Type: multipart/mixed; boundary=\"=_tuatara_1\"

--=_tuatara_1
Content-Type: multipart/alternative; boundary=\"=_tuatara_0\"

--=_tuatara_0
Content-Type: text/plain; charset=\"utf-8\"
Content-Transfer-Encoding: quoted-printable

Tena koe
--=_tuatara_0
Content-Type: text/html
Content-Transfer-Encoding: quoted-printable

<p>Tena koe</p>
--=_tuatara_0--

--=_tuatara_1
Content-Type: application/x-kea; name=\"two.bin\"
Content-Disposition: attachment; filename=\"two.bin\"
Content-Transfer-Encoding: base64

AAMGCQwPEhUYGx4hJCcqLTAzNjk8P0JFSEtOUVRXWl1gY2ZpbG9ydXh7foGEh4qNkJOWmZyfoqWo
q66xtLe6vcDDxsnMzw==

--=_tuatara_1--

--=_tuatara_2--
"
      (tuatara:octets-string (outlook::item-eml (pst-test-golden-message)))))

(define-test (outlook pst-read-written-names-reserved)
  ;; a folder is never named as a file the reader writes beside it: its whole path, or a message's file
  (let ((used (make-hash-table :test 'equal)))
    (is equal '(".path (2)" "1.eml (2)" "2.MSG (2)" "Notes.eml")
        (mapcar (lambda (name) (outlook::pst-folder-step '("Tests") name used))
                '(".path" "1.eml" "2.MSG" "Notes.eml"))))
  (with-test-directory (dir)
    (let* ((long (make-list 20 :initial-element (make-string 200 :initial-element #\L)))
           (path (pst-test-write-folders (namestring dir) "reserved.pst"
                                         (list (cons long '(1)) (cons (append long (list ".path")) '(2))))))
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
        (is equal '("MARK-1" "MARK-2") (sort (mapcar #'cdr (pst-test-subjects job)) #'string<))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook named-properties-carried)
  ;; a message's named properties written into a mailbox, read back with what they stand for, written as an
  ;; Outlook item and read from it again, and copied out into a new mailbox as C p does: the same each time
  (with-test-directory (dir)
    (let* ((message (pst-test-named-message))
           (expected (pst-test-named-values message))
           (path (pst-test-one (namestring dir) "named.pst" message)))
      (outlook::with-pst-file (file path)
        (let ((read (outlook::pst-read-message file (first (outlook::pst-message-nids file)))))
          (is equalp expected (pst-test-named-values read))
          (let* ((cfb (outlook::cfb-read (outlook::msg-write read)))
                 (again (let ((outlook::*msg-items* '()))
                          (outlook::msg-pst-message cfb (aref (outlook::cfb-entries cfb) 0)))))
            (is equalp expected (pst-test-named-values again))
            (let ((copy (pst-test-one (namestring dir) "copy.pst" again)))
              (outlook::with-pst-file (file copy)
                (is equalp expected (pst-test-named-values
                                     (outlook::pst-read-message file (first (outlook::pst-message-nids file))))))))
          ;; what the item says of itself names them
          (let ((fields (outlook::msg-fields (outlook::msg-write read :entry-id (outlook::pst-octets 24)))))
            (is equal "42" (cdr (assoc "named TuataraCount" fields :test #'string=)))
            (true (assoc "entry-id" fields :test #'string=))))))))

(define-test (outlook mailbox-written-past-odd-messages)
  ;; an object property that is no message, a recipient of 260 properties, and a message that cannot be
  ;; written: the first two written, the third left out and told, the others all in the mailbox
  (with-test-directory (dir)
    (let* ((odd (outlook::make-pst-message
                 :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                   (outlook::pst-property #x0037001F "Odd object")
                                   (cons #x6100000D (coerce '(37 128 0 0) 'outlook::pst-octets)))))
           (wide (outlook::make-pst-message
                  :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                    (outlook::pst-property #x0037001F "Wide recipient"))
                  :recipients (list (append (list (outlook::pst-property #x3001001F "Kea"))
                                            (loop for id from #x6000 below (+ #x6000 260)
                                                  collect (outlook::pst-property (logior (ash id 16) 3) id))))))
           (broken (outlook::make-pst-message
                    :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                      (cons #x61010003 "not a number"))))
           (failed '())
           (path (tuatara:call-with-free-file
                  (namestring dir) "odd.pst"
                  (lambda (fd path)
                    (outlook::write-pst fd path "Tests"
                                        (list (cons '("Inbox") (list (pst-test-message 0) odd wide broken)))
                                        :failed (lambda (source e) (declare (ignore e)) (push source failed)))
                    path))))
      (is equal (list broken) failed)
      (outlook::with-pst-file (file path)
        (is = 3 (reduce #'+ (outlook::pst-listed-folders file) :key (lambda (folder) (length (cdr folder)))))))))

(define-test (outlook items-read-counted-by-each-reading)
  ;; reading an Outlook item by itself counts the items it holds afresh, and leaves no count behind
  (let ((octets (msg-test-octets)))
    (dotimes (i 3)
      (let ((cfb (outlook::cfb-read octets)))
        (true (outlook::msg-pst-message cfb (aref (outlook::cfb-entries cfb) 0)))
        (true (outlook::msg-mail cfb (aref (outlook::cfb-entries cfb) 0)))))
    (is eq nil outlook::*msg-items*)))

(define-test (outlook quoted-printable-head-whole)
  ;; an attachment quoted-printable octet by octet: its head is as long as asked, its size counted whole
  (let* ((body (with-output-to-string (out)
                 (dotimes (i 3001)
                   (format out "=~2,'0X" (mod (* i 7) 256))
                   (when (= 24 (mod i 25)) (format out "=~%")))))
         (mail (outlook::eml-read
                (tuatara:string-octets
                 (format nil "From: a@example.org~%Subject: kea~%MIME-Version: 1.0~%~
                              Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%Content-Type: text/plain~%~%x~%~
                              --b~%Content-Type: application/octet-stream; name=\"a.bin\"~%~
                              Content-Transfer-Encoding: quoted-printable~%~%~a~%--b--~%" body))))
         (attachment (find "a.bin" (outlook::mail-attachments mail) :key #'outlook::mail-attachment-name
                                                                     :test #'equal)))
    (is = 512 (length (outlook::mail-attachment-head attachment 512)))
    (is = 3001 (outlook::mime-part-content-size (outlook::mail-attachment-part attachment)))))

(define-test (outlook transport-headers-speak-of-no-part)
  ;; of a message's own internet headers, those of its MIME structure are left out of the mail written (a
  ;; Content-Disposition there made its text an attachment), and its own reading note is renamed
  (is string= (format nil "From: a@example.org~%X-Original-Tuatara-Reading-Note: every check of this message ~
                           matched~%Subject: kea~%")
      (outlook::item-transport-lines
       (format nil "From: a@example.org~%Content-Disposition: attachment;~% filename=a.pdf~%Content-ID: <x>~%~
                    X-Tuatara-Reading-Note: every check of this message matched~%MIME-Version: 1.0~%Subject: kea~%"))))

(define-test (outlook reading-note-only-the-readers)
  ;; a reading note is said as one only in a mail the reader wrote; one a sender wrote keeps its own name
  (let ((octets (tuatara:string-octets
                 (format nil "From: a@example.org~%Subject: kea~%X-Tuatara-Reading-Note: every check matched~%~
                              MIME-Version: 1.0~%Content-Type: text/plain~%~%body~%"))))
    (let ((details (outlook::mail-details (outlook::eml-read octets))))
      (false (assoc "Reading note" details :test #'string=) "~s" details)
      (is equal "every check matched" (cdr (assoc "x-tuatara-reading-note" details :test #'string=))))
    (is equal "every check matched"
        (cdr (assoc "Reading note" (outlook::mail-details (outlook::mime-mail (outlook::mime-read octets) :own t)) :test #'string=)))))

(define-test (outlook display-name-of-either-kind)
  ;; the store's and a folder's display name, Unicode or eight-bit, each read as what it is
  (is string= "Café" (outlook::pst-display-name (list (cons #x3001001E (coerce '(67 97 102 233) 'outlook::pst-octets)))))
  (is string= "Kākā" (outlook::pst-display-name
                      (list (cons #x3001001F (coerce '(75 0 1 1 107 0 1 1) 'outlook::pst-octets)))))
  (false (outlook::pst-display-name '())))

(define-test (outlook named-property-poses-as-no-field)
  ;; a named property's name with a line break, a colon or the name of a field of the item's own is kept
  ;; under named, on one line, and the fields file gains no line of another field
  (let* ((message (outlook::make-pst-message
                   :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                     (outlook::pst-property #x8000001F "boss@corp.example")
                                     (outlook::pst-property #x8001001F "high"))
                   :names (list (list* #x8000 outlook::*pst-public-strings-guid* (format nil "x: y~%from"))
                                (list* #x8001 outlook::*pst-public-strings-guid* "importance"))))
         (fields (with-test-directory (dir)
                   (outlook::with-pst-file (file (pst-test-one (namestring dir) "named.pst" message))
                     (outlook::msg-fields
                      (outlook::msg-write (outlook::pst-read-message file (first (outlook::pst-message-nids file)))
                                          :entry-id (outlook::pst-octets 24))))))
         (text (outlook::mailbox-fields-text (mapcar (lambda (field) (cons (format nil "outlook ~a" (car field))
                                                                           (cdr field)))
                                                     fields))))
    (is equal "boss@corp.example" (cdr (assoc "named x  y from" fields :test #'string=)) "~s" fields)
    (is equal "high" (cdr (assoc "named importance" fields :test #'string=)))
    (false (outlook::mailbox-field-values text "from"))
    (false (outlook::mailbox-field-values text "outlook importance")))
  ;; a name that would write a line of its own is left out of the file
  (is string= (format nil "subject: kea~%")
      (outlook::mailbox-fields-text (list (cons "subject" "kea") (cons (format nil "x~%from") "forged")
                                          (cons "a: b" "forged")))))

(define-test (outlook pst-read-contacts-and-appointments)
  ;; a contact listed as a vCard, an appointment and a task as iCalendar, a distribution list as mail: none
  ;; left out
  (with-test-directory (dir)
    (let* ((start (outlook::universal-time-filetime (encode-universal-time 0 0 9 2 11 2026 0)))
           (items (list (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.Contact")
                                           (outlook::pst-property #x3001001F "Kākā, Kea")
                                           (outlook::pst-property #x3A06001F "Kea")
                                           (outlook::pst-property #x3A11001F "Kākā")
                                           (outlook::pst-property #x3A08001F "+64 4 123 4567")
                                           (outlook::pst-property #x8000001F "kea@example.org"))
                         :names (list (list* #x8000 (outlook::pst-guid "00062004-0000-0000-C000-000000000046") #x8083)))
                        (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.Appointment")
                                           (outlook::pst-property #x0037001F "Bird count")
                                           (outlook::pst-property #x00600040 start)
                                           (outlook::pst-property #x00610040 (+ start (* 3600 10000000)))
                                           (outlook::pst-property #x8000001F "Zealandia"))
                         :names (list (list* #x8000 (outlook::pst-guid "00062002-0000-0000-C000-000000000046") #x8208)))
                        (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.Task")
                                           (outlook::pst-property #x0037001F "Fill the feeders")))
                        (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.DistList")
                                           (outlook::pst-property #x0037001F "Bird watchers")))))
           (path (pst-test-write (namestring dir) "kinds.pst" 4 :each (lambda (i) (nth i items)))))
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
        (let ((listed (cdr (first (outlook::mailbox-job-folders job)))))
          (is equal '("1.vcf" "2.ics" "3.ics" "Bird watchers")
              (mapcar #'outlook::mailbox-item-subject listed))
          (let ((card (tuatara:file-text (outlook::mailbox-item-path (first listed))))
                (event (tuatara:file-text (outlook::mailbox-item-path (second listed))))
                (task (tuatara:file-text (outlook::mailbox-item-path (third listed)))))
            (has card "FN:Kākā\\, Kea")
            (has card "N:Kākā;Kea;;;")
            (has card "EMAIL;TYPE=INTERNET:kea@example.org")
            (has card "TEL;TYPE=WORK:+64 4 123 4567")
            (has event "BEGIN:VEVENT")
            (has event "SUMMARY:Bird count")
            (has event "DTSTART:20261102T090000Z")
            (has event "DTEND:20261102T100000Z")
            (has event "LOCATION:Zealandia")
            (has task "BEGIN:VTODO")
            (has task "SUMMARY:Fill the feeders")))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook contacts-and-appointments-lose-no-part)
  ;; an attachment and a body held only as HTML of an appointment or a contact: the body in its text, the
  ;; attachment said, and both in the Outlook item written of it, which is copied out whole
  (flet ((item (class)
           (outlook::make-pst-message
            :properties (list (outlook::pst-property #x001A001F class) (outlook::pst-property #x0037001F "Meeting")
                              (outlook::pst-property #x3001001F "Kea")
                              (outlook::pst-property #x10130102 (tuatara:string-octets "<p>Bring the maps</p>")))
            :attachments (list (list (outlook::pst-property #x3707001F "plan.docx")
                                     (outlook::pst-property #x37010102 (tuatara:string-octets "the plan"))))))
         (unfolded (text) (cl-ppcre:regex-replace-all "\\r?\\n " text "")))
    (with-test-directory (dir)
      (let ((path (pst-test-write (namestring dir) "parts.pst" 2
                                  :each (lambda (i) (item (nth i '("IPM.Appointment" "IPM.Contact"))))))
            (into (namestring (ensure-directories-exist (merge-pathnames "copied/" dir)))))
        (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
          (let ((listed (cdr (first (outlook::mailbox-job-folders job)))))
            (is equal '("1.ics" "2.vcf") (mapcar #'outlook::mailbox-item-subject listed))
            (dolist (item listed)
              (let ((text (unfolded (tuatara:file-text (outlook::mailbox-item-path item)))))
                (has text "Bring the maps")
                (has text "its text is in HTML")
                (has text "attachments not in this file: plan.docx"))
              (true (outlook::mailbox-item-msg item)))
            (dolist (type '("msg" "eml"))
              (let ((export (outlook::make-mailbox-export-job list listed into type)))
                (outlook::mailbox-export-work export)
                (is = 2 (outlook::mailbox-export-job-copied export))))
            (is equal '("1.ics" "1.msg" "2.msg" "2.vcf")
                (sort (mapcar #'file-namestring (directory (merge-pathnames "*.*" into))) #'string<))
            (let ((mail (outlook::msg-read (tuatara:file-octets (concatenate 'string into "1.msg")))))
              (has (outlook::mail-body mail) "Bring the maps")
              (is equalp (tuatara:string-octets "the plan")
                  (outlook::mail-attachment-contents (first (outlook::mail-attachments mail))))))
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook boundary-free-of-all-in-one-look)
  ;; the boundary is the first number no part holds, found in one look however many are there
  (flet ((boundary (&rest texts)
           (outlook::item-free-boundary
            (loop for text in texts
                  collect (outlook::item-mail-part (list (format nil "Content-Type: message/rfc822~%"))
                                                   text)))))
    (is string= "=_tuatara_0" (boundary "nothing"))
    (is string= "=_tuatara_2" (boundary "=_tuatara_0 and" "=_tuatara_1 =_tuatara_3"))
    (is string= "=_tuatara_2" (boundary "=_tuatara_0" "=_tuatara_12"))
    (is string= "=_tuatara_1" (boundary "=_tuatara_05 =_tuatara_"))
    (let ((start (get-internal-real-time))
          (text (with-output-to-string (out) (dotimes (i 20000) (format out "X: =_tuatara_~d~%" i)))))
      (is string= "=_tuatara_20000" (boundary text))
      (true (< (- (get-internal-real-time) start) internal-time-units-per-second)))))

(define-test (outlook content-type-ends-at-its-end)
  ;; a content type with a line feed after it is no content type
  (flet ((headers (type)
           (tuatara:octets-string
            (first (outlook::item-attachment-part
                    (list (outlook::pst-property #x3707001F "a.txt") (outlook::pst-property #x370E001F type)
                          (outlook::pst-property #x37010102 (tuatara:string-octets "x")))
                    1 nil 0)))))
    (has (headers "text/plain") "Content-Type: text/plain;")
    (has (headers (format nil "text/plain~%")) "Content-Type: application/octet-stream;")))

(define-test (outlook icalendar-uid-and-names)
  ;; the same node of two mailboxes gives two UIDs; an item with no time of its own gets the time of the
  ;; export as its DTSTAMP, which RFC 5545 requires; names with commas and colons are quoted as parameters;
  ;; a person is written with an address as a mailto: URI, or not at all
  (let* ((message (outlook::make-pst-message
                   :properties (list (outlook::pst-property #x001A001F "IPM.Appointment")
                                     (outlook::pst-property #x0037001F "Bird count")
                                     (outlook::pst-property #x0042001F "Smith, John")
                                     (outlook::pst-property #x0065001F "john.smith@example.org"))
                   :recipients (list (list (outlook::pst-property #x3001001F "Doe: Sales")
                                           (outlook::pst-property #x3003001F "doe@example.org"))
                                     (list (outlook::pst-property #x3001001F "Kea, without address")))))
         (one (outlook::item-icalendar message #x2224 :record-key (outlook::pst-octets 16)))
         (other (outlook::item-icalendar message #x2224 :record-key (make-array 16 :element-type '(unsigned-byte 8)
                                                                                    :initial-element 7))))
    ;; whom it leaves out for want of an address is said in the file written
    (has (remove #\Return (tuatara:octets-string (cdr (first (outlook::item-files message #x2224 1 '())))))
         "without a mail address")
    (flet ((line (text name)
             (find-if (lambda (line) (eql 0 (search name line)))
                      (uiop:split-string (remove #\Return text) :separator (string #\Newline)))))
      (true (line one "UID:2224-"))
      (isnt string= (line one "UID:") (line other "UID:"))
      (true (line one "DTSTAMP:"))
      (is = 24 (length (line one "DTSTAMP:")) "~a" (line one "DTSTAMP:"))
      (is string= (line one "UID:")
          (line (outlook::item-icalendar message #x2224 :record-key (outlook::pst-octets 16)) "UID:"))
      (is string= "ORGANIZER;CN=\"Smith, John\":mailto:john.smith@example.org" (line one "ORGANIZER"))
      (is string= "ATTENDEE;CN=\"Doe: Sales\":mailto:doe@example.org" (line one "ATTENDEE"))
      (false (search "without address" one))
      (false (line (outlook::item-icalendar (outlook::make-pst-message
                                             :properties (list (outlook::pst-property #x001A001F "IPM.Appointment")
                                                               (outlook::pst-property #x0042001F "Smith, John")))
                                            #x2224 :record-key (outlook::pst-octets 16))
                   "ORGANIZER")))))

;;; The label manager

(defun manager-test-mailbox (dir name sum labelled)
  "The list and job of the mailbox of *MAILBOX-LABEL-TEST-MESSAGES* read in
the directory NAME of DIR with the SHA-256 sum SUM, its messages given the
labels LABELLED says, each (SUBJECT LABEL ...), and kept."
  (multiple-value-bind (list job) (mailbox-test-list (merge-pathnames name dir) *mailbox-label-test-messages* :sum sum)
    (loop for (subject . labels) in labelled
          do (let ((item (find subject (loop for (nil . items) in (outlook::mailbox-job-folders job) append items)
                               :key #'outlook::mailbox-item-subject :test #'equal)))
               (outlook::mailbox-relabel job (list item) (lambda (had) (append had labels)))
               (wait-for-mailbox-labels)))
    (push list outlook::*mailboxes*)
    (values list job)))

(defun manager-test-sum ()
  "A new SHA-256 sum for a mailbox of a test: 64 lowercase hexadecimal digits."
  (format nil "~(~64,'0x~)" (random (expt 2 256))))

(defun manager-test-open ()
  "Open the label manager, as the command does, and wait for it to read the
labels; its buffer."
  (tuatara.tests::run-keys (list (lambda () (outlook::outlook-label-manager)) #'wait-for-mailbox-labels :tick)
                           :width 140 :height 40)
  (tuatara.buffer:find-buffer "*Mailbox labels*"))

(defun manager-test-journal (sum)
  "The table of labels the journal of the mailbox SUM leaves."
  (outlook::mailbox-read-labels (outlook::mailbox-labels-name sum)))

(defun manager-test-labels (job sum)
  "The labels each message of the mailbox JOB read has in the journal of SUM
as it is now, a list for each message in order, read afresh."
  (let ((table (manager-test-journal sum)))
    (mapcar (lambda (item) (gethash (outlook::mailbox-item-identity item) table))
            (cdr (first (outlook::mailbox-job-folders job))))))

(defun manager-test-go (manager sum text)
  "A step for RUN-KEYS: point on the first line of MANAGER showing TEXT after
the line of the mailbox whose sum is SUM (TEXT NIL: on that line itself)."
  (lambda ()
    (let* ((lines (uiop:split-string (tuatara.buffer:buffer-string manager) :separator '(#\Newline)))
           (section (position-if (lambda (line) (search (subseq sum 0 8) line)) lines))
           (line (if text (position-if (lambda (line) (search text line)) lines :start section) section)))
      (setf (tuatara.buffer:buffer-point manager) (tuatara.buffer:buffer-goto-line manager line)))))

(defun manager-test-keys (manager &rest steps)
  "Run STEPS (RUN-KEYS' strings and functions) in a session showing MANAGER,
then wait for the labels job they start and take it in."
  (tuatara.tests::run-keys (append (list (lambda () (tuatara:show-buffer manager))) steps
                                   (list #'wait-for-mailbox-labels :tick))
                           :width 140 :height 40))

(defun manager-test-refresh (manager)
  "Read the journals and show them in MANAGER, as a job in the background does."
  (setf outlook::*mailbox-label-sets* (outlook::mailbox-label-sets))
  (outlook::mailbox-labels-render manager :keep))

(defun manager-test-count (sum label)
  "How many messages of the mailbox SUM carry LABEL, in its journal."
  (loop for labels being the hash-values of (manager-test-journal sum) count (member label labels :test #'string=)))

(defparameter *manager-test-labelled* '(("First" "mgrzeta" "mgrkea") ("Second" "mgrzeta"))
  "The labels the mailboxes of the manager's tests start with.")

(define-test (outlook mailbox-words-from-the-file-show-no-keys)
  ;; a note a mailbox's file holds is not read for key marks; the package's own hint shows its keys
  (let ((text (outlook::mailbox-filled-words
               (format nil "odd ~a note ~a here, \\[list-visit] stays" (code-char #xFDD0) (code-char #xFDD1)))))
    (false (find (code-char #xFDD0) text))
    (false (find (code-char #xFDD1) text))
    (has text "<FDD0>")
    (has text "\\[list-visit] stays"))
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)))
      (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum *manager-test-labelled*))
      (let ((text (tuatara.buffer:buffer-string (manager-test-open))))
        (has text "C-c R")
        (false (search "<FDD0>" text))
        (false (search "<FDD1>" text))))))

(define-test (outlook label-manager-lists-mailboxes)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)))
      (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum *manager-test-labelled*))
      (let* ((manager (manager-test-open))
             (text (substitute #\Space #\Newline (tuatara.buffer:buffer-string manager)))
             (line (mailbox-test-subject-line manager (subseq sum 0 8))))
        ;; where they are kept and how much room, then the mailbox's file name, sum and counts
        (has text "Labels are kept in ")
        (has text "outlook/labels/")
        (has text "outlook-label-manager")
        (has text "taking ")
        (has line "archive.pst")
        (has line "2 labels on 2 messages")
        (has line "there")
        (has (mailbox-test-subject-line manager "mgrzeta") "2")
        (has (mailbox-test-subject-line manager "mgrkea") "1")
        ;; a file in the directory that is no mailbox's journal is not listed
        (dolist (name (list "names" "x.tmp" (format nil "~a.lock" sum) "abc"))
          (tuatara.io:append-to-file (tuatara.io:path-join (outlook::mailbox-label-directory) name)
                                     (format nil "+~cmgrodd~cX~cY~cZ~%" #\Tab #\Tab #\Tab #\Tab)))
        (manager-test-refresh manager)
        (false (search "mgrodd" (tuatara.buffer:buffer-string manager)))
        (tuatara.buffer:kill-buffer manager)))))

(define-test (outlook mailbox-list-is-drawn-without-asking-the-file-system)
  ;; the directory of labels is looked up as the mailbox is listed, in the background, not each time the
  ;; list is drawn on the editor's thread
  (with-test-directory (dir)
    (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages*)
      (let ((labels (outlook::mailbox-label-directory)))
        (uiop:delete-directory-tree (pathname labels) :validate t)
        (outlook::mailbox-render list job)
        (false (probe-file labels))
        (has (tuatara.buffer:buffer-string list) "Labels are kept in ")))))

(define-test (outlook mailbox-list-says-where-labels-are-kept)
  (with-test-directory (dir)
    (multiple-value-bind (list) (mailbox-test-list dir *mailbox-label-test-messages*)
      (let ((text (substitute #\Space #\Newline (tuatara.buffer:buffer-string list))))
        (has text (format nil "Labels are kept in ~a (M-x outlook-label-manager)"
                          (tuatara:abbreviated-path (outlook::mailbox-label-directory)))))
      ;; filled to the help column
      (let* ((lines (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline)))
             (start (position-if (lambda (line) (search "Labels are kept" line)) lines))
             (paragraph (subseq lines start (position "" lines :start start :test #'string=))))
        (true (rest paragraph))
        (true (every (lambda (line) (<= (length line) tuatara:*help-column*)) paragraph))))))

(define-test (outlook label-manager-renames-and-deletes)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)) (other (manager-test-sum)))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (tuatara.buffer:kill-buffer (manager-test-mailbox dir "two/" other '(("First" "mgrzeta"))))
        (let ((manager (manager-test-open)))
          ;; R: rename a label of this mailbox only, on every message that has it; the list open shows it
          (manager-test-keys manager (manager-test-go manager sum "mgrkea") "C-c R C-a C-k m g r t u i RET")
          (is equal '(("mgrzeta" "mgrtui") ("mgrzeta") nil) (manager-test-labels job sum))
          (is = 1 (manager-test-count other "mgrzeta"))
          (has (mailbox-test-subject-line list "First") "mgrtui")
          (false (search "mgrkea" (mailbox-test-subject-line list "First")))
          (has (mailbox-test-subject-line manager "mgrtui") "1")
          ;; renamed to a label a message has: it only loses the old
          (outlook::mailbox-change-labels (outlook::mailbox-labels-name sum)
                                          (lambda (table)
                                            (outlook::mailbox-rename-label-lines table "mgrtui" "mgrzeta")))
          (is equal '(("mgrzeta") ("mgrzeta") nil) (manager-test-labels job sum))
          (manager-test-refresh manager)
          ;; d marks, x takes the label off every message of its mailbox, after asking
          (manager-test-keys manager (manager-test-go manager sum "mgrzeta") "d x n o RET")
          (is equal '(("mgrzeta") ("mgrzeta") nil) (manager-test-labels job sum))
          (manager-test-keys manager (manager-test-go manager sum "mgrzeta") "d x y e s RET")
          (is equal '(nil nil nil) (manager-test-labels job sum))
          (is = 1 (manager-test-count other "mgrzeta"))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook label-manager-is-a-manager)
  ;; the label manager is a list of things kept and acted on: h and C-b fold the heading of a mailbox's
  ;; section, as in the buffer list, and never close it; RET and l open what the line shows, as in every
  ;; manager; C-c O opens the mailbox of the section
  (flet ((key (text) (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'outlook::outlook-label-manager-mode)
                                                 (tuatara.frontend:parse-key-sequence text))))
    (is eq :manager (tuatara.defaults::list-kind 'outlook::outlook-label-manager-mode))
    (dolist (text '("h" "C-b"))
      (is eq 'tuatara.defaults::list-fold-heading (key text)))
    (dolist (text '("RET" "l"))
      (is eq 'tuatara.defaults::list-visit (key text)))
    (is eq 'outlook::outlook-label-open (key "C-c O"))
    (is eq 'tuatara.defaults::list-next-entry (key "n"))
    (is eq 'outlook::outlook-label-rename (key "C-c R"))))

(define-test (outlook label-manager-ret-opens-or-folds)
  ;; RET on a label opens its mailbox; on a mailbox's heading it folds the section, as in every manager
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)) (opened '()))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (declare (ignore job))
        ;; read by the package and kept in its cache, so that the label manager opens it
        (tuatara:note-cache-entry (tuatara:make-cache-entry "mailbox" (outlook::mailbox-cache-key sum) "archive.pst")
                                  :facts (format nil "listed ~a" (namestring (merge-pathnames "one/archive.pst" dir))))
        (let ((manager (manager-test-open)))
          (sb-int:encapsulate 'outlook::mailbox-visit 'label-manager-ret
                              (lambda (original path show)
                                (declare (ignore original show))
                                (push path opened)))
          (unwind-protect
               (progn
                 (manager-test-keys manager (manager-test-go manager sum nil) "RET")
                 (is equal '() opened)
                 (true (member (outlook::mailbox-labels-name sum) (tuatara.defaults::list-folded manager)
                               :test #'equal))
                 (manager-test-keys manager (manager-test-go manager sum nil) "RET"
                                    (manager-test-go manager sum "mgrkea") "RET")
                 (is equal (list (namestring (merge-pathnames "one/archive.pst" dir))) opened))
            (sb-int:unencapsulate 'outlook::mailbox-visit 'label-manager-ret))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook label-manager-forgets-and-opens)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)) (other (manager-test-sum)))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (tuatara.buffer:kill-buffer (manager-test-mailbox dir "two/" other '(("First" "mgrzeta"))))
        (let ((manager (manager-test-open))
              (file (tuatara.io:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum))))
          ;; D asks, saying how many labels and messages; no leaves everything
          (manager-test-keys manager (manager-test-go manager sum nil) "C-c f")
          (true (probe-file file))
          (manager-test-keys manager (manager-test-go manager sum nil) "C-c f n o RET")
          (true (probe-file file))
          ;; yes forgets that mailbox's labels alone; the list open shows none, the other mailbox keeps its own
          (manager-test-keys manager (manager-test-go manager sum nil) "C-c f y e s RET")
          (false (probe-file file))
          ;; the lock file stays: sessions waiting for it hold the same one
          (true (probe-file (concatenate 'string file ".lock")))
          (is = 0 (hash-table-count (outlook::mailbox-job-labels job)))
          (is = 1 (manager-test-count other "mgrzeta"))
          (false (search (subseq sum 0 8) (tuatara.buffer:buffer-string manager)))
          (let ((path (namestring (merge-pathnames "two/archive.pst" dir))))
            (is equal path (second (outlook::mailbox-journal-meta
                                    (tuatara:state-journal-lines
                                     (tuatara.io:path-join (outlook::mailbox-label-directory)
                                                           (outlook::mailbox-labels-name other)))))))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(defun manager-test-hold-journal (journal seconds)
  "Hold the lock of the labels journal named JOURNAL for SECONDS on a thread of
its own, as another session writing it does; returns once it is held."
  (let ((path (tuatara.io:path-join (outlook::mailbox-label-directory) journal)) (held (sb-thread:make-semaphore)))
    (sb-thread:make-thread (lambda ()
                             (tuatara.io:call-with-state-lock
                              path (lambda () (sb-thread:signal-semaphore held) (sleep seconds)) :wait 5))
                           :name "tuatara test lock")
    (sb-thread:wait-on-semaphore held)))

(defun manager-test-slow-writer (list job journal seconds)
  "Have the labels of the mailbox JOB of LIST being kept for SECONDS: a write
adding a line to the journal named JOURNAL waits that long for its lock."
  (declare (ignore job))
  (manager-test-hold-journal journal seconds)
  (tuatara:keep-state-journal-lines (tuatara.io:path-join (outlook::mailbox-label-directory) journal)
                                    (list (outlook::mailbox-label-line "+" "late" "X")) :buffer list))

(define-test (outlook label-manager-waits-for-writers-before-forgetting)
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum)) (journal (outlook::mailbox-labels-name sum)))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (let ((manager (manager-test-open))
              (file (tuatara.io:path-join (outlook::mailbox-label-directory) journal)))
          ;; lines not yet kept are dropped, and a writer under way ends before the journal goes
          (manager-test-slow-writer list job journal 0.5)
          (tuatara:keep-state-journal-lines file (list (outlook::mailbox-label-line "+" "pending" "X")))
          (manager-test-keys manager (manager-test-go manager sum nil) "C-c f y e s RET")
          (true (tuatara:state-journal-settled file))
          (false (probe-file file))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook label-manager-leaves-mailboxes-being-written)
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum)) (journal (outlook::mailbox-labels-name sum)))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (let ((manager (manager-test-open)) (first (first (cdr (first (outlook::mailbox-job-folders job))))))
          ;; a journal changed meanwhile is not shown while the mailbox's own changes are being kept
          (outlook::mailbox-change-labels journal (lambda (table) (declare (ignore table))
                                                    (list (outlook::mailbox-label-line
                                                           "+" "other session" (outlook::mailbox-item-identity first)))))
          (manager-test-slow-writer list job journal 0.5)
          (tuatara.tests::run-keys
           (list (lambda () (tuatara:show-buffer manager))
                 (lambda () (outlook::mailbox-labels-start manager "reading" nil))
                 (lambda () (loop while (outlook::mailbox-labels-working manager) do (sleep 0.01)))
                 :tick)
           :width 140 :height 40)
          (is equal '("mgrzeta" "mgrkea") (outlook::mailbox-item-labels job first))
          ;; and shown once they are
          (let ((until (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
            (loop while (and (not (tuatara:state-journal-settled (outlook::mailbox-labels-path job)))
                             (< (get-internal-real-time) until))
                  do (sleep 0.01)))
          (manager-test-keys manager (lambda () (outlook::mailbox-labels-start manager "reading" nil)))
          (true (member "other session" (outlook::mailbox-item-labels job first) :test #'string=))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook label-manager-shows-what-it-has-read)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)))
      (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum '(("First" "cachelabel"))))
      (let ((manager (manager-test-open))
            (file (tuatara.io:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum))))
        ;; showing, marking and taking the list in again read no journal: the cache is what is shown
        (delete-file file)
        (outlook::mailbox-labels-render manager :keep)
        (has (mailbox-test-subject-line manager "cachelabel") "1")
        ;; work is done in the background, said in the heading, and one at a time
        (let ((release (sb-thread:make-semaphore)))
          (true (outlook::mailbox-labels-start manager "renaming"
                                               (lambda () (sb-thread:wait-on-semaphore release) "done")))
          (has (tuatara.buffer:buffer-string manager) "(renaming...)")
          (let ((working (outlook::mailbox-labels-working manager)))
            (outlook::mailbox-labels-start manager "forgetting" nil)
            (is eq working (outlook::mailbox-labels-working manager)))
          (sb-thread:signal-semaphore release)
          (manager-test-keys manager)
          (false (search "(renaming...)" (tuatara.buffer:buffer-string manager)))
          (false (mailbox-test-subject-line manager "cachelabel")))
        (tuatara.buffer:kill-buffer manager)))))

(define-test (outlook label-manager-copies-labels-out-and-in)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)) (other (manager-test-sum)))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (tuatara.buffer:kill-buffer (manager-test-mailbox dir "two/" other '(("Third" "mgrtui"))))
        (let* ((manager (manager-test-open))
               (out (namestring (merge-pathnames "copy/" dir)))
               (file (format nil "~alabels.txt" out)))
          (ensure-directories-exist out)
          ;; E writes a plain file: the sum, the mailbox's file name, each message's identity and labels;
          ;; a name taken gets (2)
          (dotimes (n 2)
            (manager-test-keys manager (manager-test-go manager sum nil)
                               (format nil "C-c e C-a C-k ~a C-j" (tuatara.tests::rimu-typed file))))
          (is equal '("labels (2).txt" "labels.txt")
              (sort (mapcar #'first (tuatara.io:directory-entries out)) #'string<))
          (let ((text (uiop:read-file-string file)))
            (is string= (format nil "# tuatara-outlook-labels 1~%# sha256 ~a~%# file archive.pst~%~
                                     # deleted-items ~:[no~;yes~]~%"
                                sum tuatara-user:*outlook-include-deleted*)
                (subseq text 0 (search (format nil "+~c" #\Tab) text)))
            (has text (format nil "+~cmgrkea~cOutlook Data File/Inbox~c<one@example.org>~c" #\Tab #\Tab #\Tab #\Tab))
            (is = 3 (count #\+ text)))
          ;; the labels forgotten, then I reads them back; those in the mailbox already stay, others are added
          (manager-test-keys manager (manager-test-go manager sum nil) "C-c f y e s RET")
          (is = 0 (hash-table-count (manager-test-journal sum)))
          (outlook::mailbox-change-labels
           (outlook::mailbox-labels-name sum)
           (lambda (table)
             (declare (ignore table))
             (list (outlook::mailbox-label-line
                    "+" "mgrzeta"
                    (outlook::mailbox-item-identity (second (cdr (first (outlook::mailbox-job-folders job)))))))))
          (manager-test-refresh manager)
          (manager-test-keys manager (manager-test-go manager sum nil)
                             (format nil "C-c i C-a C-k ~a C-j" (tuatara.tests::rimu-typed file)))
          (is equal '(("mgrzeta" "mgrkea") ("mgrzeta") nil) (manager-test-labels job sum))
          (manager-test-keys manager (manager-test-go manager sum nil)
                             (format nil "C-c i C-a C-k ~a C-j" (tuatara.tests::rimu-typed file)))
          (is equal '(("mgrzeta" "mgrkea") ("mgrzeta") nil) (manager-test-labels job sum))
          ;; on another mailbox's line, a file of this one is refused and nothing changes
          (manager-test-keys manager (manager-test-go manager other nil)
                             (format nil "C-c i C-a C-k ~a C-j" (tuatara.tests::rimu-typed file)))
          (is = 1 (manager-test-count other "mgrtui"))
          (is = 0 (manager-test-count other "mgrzeta"))
          ;; anywhere but a mailbox's line it goes to the mailbox it is of, which may have been forgotten
          (manager-test-keys manager (manager-test-go manager sum nil) "C-c f y e s RET")
          (manager-test-keys manager (lambda () (setf (tuatara.buffer:buffer-point manager) 0))
                             (format nil "C-c i C-a C-k ~a C-j" (tuatara.tests::rimu-typed file)))
          (is equal '(("mgrzeta" "mgrkea") ("mgrzeta") nil) (manager-test-labels job sum))
          ;; the mailbox list's C-c M opens the manager
          (tuatara.buffer:kill-buffer manager)
          (tuatara.tests::run-keys (list (lambda () (tuatara:show-buffer list)) "C-c M") :width 140 :height 40)
          (true (tuatara.buffer:find-buffer "*Mailbox labels*"))
          (setf manager (tuatara.buffer:find-buffer "*Mailbox labels*"))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook label-manager-refuses-files-not-of-labels)
  (with-test-directory (dir)
    (let ((good (manager-test-sum)))
      (flet ((file-with (sum &optional (name "archive.pst"))
               (let ((path (namestring (merge-pathnames (format nil "f~d.txt" (random 100000)) dir))))
                 (put-test-file path (format nil "# tuatara-outlook-labels 1~%# sha256 ~a~%# file ~a~%# deleted-items no~%~
                                                  +~ca~cb~cc~cd~%" sum name #\Tab #\Tab #\Tab #\Tab))
                 path)))
        ;; the sum is the journal's file name: exactly 64 lowercase hexadecimal digits, nothing else
        (is equal good (outlook::mailbox-read-labels-file (file-with good)))
        (dolist (bad (list "." ".." "names" "abc.lock" "x.tmp" (make-string 300 :initial-element #\a)
                           (format nil "~a~c~a" (subseq good 0 30) (code-char 0) (subseq good 31))
                           (string-upcase good) (subseq good 1) (format nil "~a.with-deleted" good) "../etc"))
          (false (outlook::mailbox-read-labels-file (file-with bad))))
        ;; the file name is kept short and without control characters
        (let ((name (nth-value 1 (outlook::mailbox-read-labels-file
                                  (file-with good (format nil "a~cb~a" (code-char 7) (make-string 400 :initial-element #\x)))))))
          (is = 255 (length name))
          (false (find-if (lambda (c) (< (char-code c) 32)) name)))
        ;; a file of other text is refused
        (let ((bad (format nil "~abad.txt" (namestring dir))))
          (put-test-file bad (format nil "just some text~%"))
          (false (outlook::mailbox-read-labels-file bad)))))))

(define-test (outlook label-manager-says-why-a-file-has-no-fields)
  ;; a file of labels with its heading and data lines but no fields is refused in words, not with a list
  (with-test-directory (dir)
    (let ((path (format nil "~afields.txt" (namestring dir))))
      (put-test-file path (format nil "# tuatara-outlook-labels 1~%+~ca~cb~cc~cd~%" #\Tab #\Tab #\Tab #\Tab))
      (multiple-value-bind (sum why) (outlook::mailbox-read-labels-file path)
        (false sum)
        (true (stringp why) "~s" why)))))

(define-test (outlook labels-beside-copied-out-the-other-way-said)
  ;; a file of labels beside the mailbox copied out with the other deleted-items choice is said plainly
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum))
           (path (namestring (merge-pathnames "archive.pst.labels" dir))))
      (alexandria:write-string-into-file
       (tuatara:copied-out-text "# tuatara-outlook-labels 1"
                                (list (cons "sha256" sum) (cons "file" "archive.pst")
                                      (cons "deleted-items" (if tuatara-user:*outlook-include-deleted* "no" "yes")))
                                '())
       path :if-exists :supersede)
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (let ((note (find-if (lambda (note) (search "was copied out with deleted items" note))
                             (outlook::mailbox-job-notes job))))
          (true note "~s" (outlook::mailbox-job-notes job))
          (true (search (if tuatara-user:*outlook-include-deleted* "left out, this mailbox is read" "read, this mailbox is read")
                        note)
                "~s" note)
          (false (search "or not" note)))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook attachment-job-has-no-path-when-held)
  ;; the job making a held attachment ready has no file to read again, so its path is empty
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "1.eml" dir)))
          (made nil))
      (put-test-message path (format nil "Subject: Kea~%MIME-Version: 1.0~%~
                                          Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%~
                                          Content-Type: text/plain~%~%see~%--b~%~
                                          Content-Type: application/pdf; name=\"a.pdf\"~%~
                                          Content-Transfer-Encoding: base64~%~%JVBERi0xLjQK~%--b--~%"))
      (let ((attachment (first (outlook::mail-attachments (outlook::mail-data-read path)))))
        (sb-int:encapsulate 'outlook::make-mail-attachment-read-job 'catch
                            (lambda (function &rest arguments)
                              (setf made (second arguments))
                              (apply function arguments)))
        (unwind-protect
             (outlook::mail-with-attachment-contents attachment #'identity)
          (sb-int:unencapsulate 'outlook::make-mail-attachment-read-job 'catch))
        (tuatara.tests::run-keys (list #'wait-for-mail-reading :tick :tick) :width 80 :height 20)
        (false made "~s" made)))))

(define-test (outlook label-manager-refuses-while-busy-and-forgetting)
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum)) (journal (outlook::mailbox-labels-name sum)))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (let ((manager (manager-test-open)) (release (sb-thread:make-semaphore))
              (line (format nil "+~cpending~cX~cY~cZ" #\Tab #\Tab #\Tab #\Tab)))
          ;; with a job under way, D says to wait and the lines not yet kept stay
          (manager-test-slow-writer list job journal 0.5)
          (tuatara:keep-state-journal-lines (tuatara.io:path-join (outlook::mailbox-label-directory) journal)
                                            (list line))
          (outlook::mailbox-labels-start manager "working" (lambda () (sb-thread:wait-on-semaphore release) nil))
          (tuatara.tests::run-keys
           (list (lambda () (tuatara:show-buffer manager)) (manager-test-go manager sum nil)
                 (lambda () (outlook::outlook-labels-forget))
                 (lambda () (sb-thread:signal-semaphore release))
                 #'wait-for-mailbox-labels :tick)
           :width 140 :height 40)
          (wait-for-mailbox-labels)
          (true (member (string-right-trim '(#\Newline) line)
                        (tuatara:state-journal-lines (tuatara.io:path-join (outlook::mailbox-label-directory) journal))
                        :test #'string=)
                "kept, not dropped")
          ;; no label is put on a mailbox while its labels are being forgotten
          (let ((outlook::*mailbox-labels-forgetting* (list journal)))
            (tuatara.tests::run-keys
             (list (lambda () (tuatara:show-buffer list)) (mailbox-test-go-to list "First")
                   (lambda () (false (outlook::mailbox-labelled-items))))
             :width 140 :height 30))
          (true (tuatara.tests::run-keys
                 (list (lambda () (tuatara:show-buffer list)) (mailbox-test-go-to list "First")
                       (lambda () (true (outlook::mailbox-labelled-items))))
                 :width 140 :height 30))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook label-manager-says-what-went-wrong-and-reads-again)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)))
      (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum '(("First" "halflabel"))))
      (let ((manager (manager-test-open)) (journal (outlook::mailbox-labels-name sum)) (working nil))
        ;; an action that fails part way: what it did is shown, the failure said
        (tuatara.tests::run-keys
         (list (lambda () (tuatara:show-buffer manager))
               (lambda ()
                 (outlook::mailbox-labels-start
                  manager "changing"
                  (lambda ()
                    (outlook::mailbox-change-labels
                     journal (lambda (table) (declare (ignore table))
                               (list (outlook::mailbox-label-line
                                      "+" "extra" (format nil "Inbox~c~c~a" #\Tab #\Tab sum)))))
                    (error "disk full")))
                 ;; taken at once, as the job may have ended by the next key
                 (setf working (outlook::mailbox-labels-working manager)))
               #'wait-for-mailbox-labels)
         :width 140 :height 30)
        (has (outlook::mailbox-labels-manager-job-result working) "Not all were changed: ")
        (has (outlook::mailbox-labels-manager-job-result working) "disk full")
        (tuatara.tests::run-keys (list (lambda () (tuatara:show-buffer manager)) :tick) :width 140 :height 30)
        (has (tuatara.buffer:buffer-string manager) "extra")
        (tuatara.buffer:kill-buffer manager)))))

(define-test (outlook label-manager-keeps-labels-given-during-a-job)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum '(("First" "before")))
        (let ((manager (manager-test-open)) (first (first (cdr (first (outlook::mailbox-job-folders job))))))
          ;; a job reads the labels, then one is given and kept before the job is taken in: not lost from the list
          (outlook::mailbox-labels-start manager "reading" nil)
          (loop while (outlook::mailbox-labels-working manager) do (sleep 0.01))
          (outlook::mailbox-relabel job (list first) (lambda (had) (append had '("fresh"))))
          (wait-for-mailbox-labels)
          (manager-test-keys manager)
          (is equal '("before" "fresh") (outlook::mailbox-item-labels job first))
          (tuatara.buffer:kill-buffer manager)
          (tuatara.buffer:kill-buffer list))))))

(define-test (outlook label-manager-says-when-still-reading-or-empty)
  (with-test-directory (dir)
    (let ((sum (manager-test-sum)) (release (sb-thread:make-semaphore)))
      (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum '(("First" "somelabel"))))
      (let ((manager (manager-test-open)) (outlook::*mailbox-label-sets* nil))
        ;; the first read not ended: said so, not 0 mailboxes
        (outlook::mailbox-labels-start manager "reading the labels"
                                       (lambda () (sb-thread:wait-on-semaphore release) nil))
        (has (tuatara.buffer:buffer-string manager) "still reading")
        (false (search "0 mailboxes" (tuatara.buffer:buffer-string manager)))
        (sb-thread:signal-semaphore release)
        (manager-test-keys manager)
        ;; a mailbox with no labels is not written out
        (let* ((set (outlook::mailbox-label-set-named (outlook::mailbox-labels-name sum)))
               (out (namestring (merge-pathnames "empty.labels" dir))))
          (declare (ignore set))
          (outlook::mailbox-change-labels (outlook::mailbox-labels-name sum)
                                          (lambda (table)
                                            (loop for identity being the hash-keys of table using (hash-value labels)
                                                  append (loop for label in labels
                                                               collect (outlook::mailbox-label-line
                                                                        "-" label identity)))))
          (manager-test-refresh manager)
          (let ((empty (outlook::mailbox-read-label-set (outlook::mailbox-labels-name sum) 0)))
            (has (outlook-test-said (lambda () (outlook::mailbox-export-labels manager empty out))) "no labels to write")
            (false (probe-file out))))
        (tuatara.buffer:kill-buffer manager)))))

(define-test (outlook label-manager-lets-go-of-a-mailbox-forgotten)
  ;; kept from labelling while its journal is being deleted, let go once it is gone, and the manager says to wait
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum)) (journal (outlook::mailbox-labels-name sum)) (during nil) (said nil))
      (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum *manager-test-labelled*))
      (let ((manager (manager-test-open)))
        (manager-test-hold-journal journal 0.5)
        (with-messages-said (messages)
          (manager-test-keys manager (manager-test-go manager sum nil) "C-c f y e s RET"
                             (lambda () (setf during (and (member journal outlook::*mailbox-labels-forgetting*
                                                                  :test #'string=)
                                                          t)))
                             (lambda () (outlook::mailbox-labels-free-p manager))
                             #'wait-for-mailbox-labels :tick)
          (setf said (messages)))
        (true during)
        (true (search "being forgotten" said) "~a" said)
        (false (member journal outlook::*mailbox-labels-forgetting* :test #'string=))
        (false (probe-file (tuatara.io:path-join (outlook::mailbox-label-directory) journal)))
        (tuatara.buffer:kill-buffer manager)))))

(define-test (outlook forget-outlook-forgets-labels-and-what-was-read)
  ;; the labels of every mailbox and the mailboxes read go, one still in use stays, and labelling is let go again
  (with-fresh-state
    (let* ((sum (manager-test-sum)) (asked nil)
           (journal (tuatara:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum)))
           (free (tuatara:make-cache-entry "mailbox" (outlook::mailbox-cache-key sum) "free.pst"))
           (busy (tuatara:make-cache-entry "mailbox" "forget-busy" "busy.pst" :user :someone)))
      (unwind-protect
           (progn
             (tuatara:state-journal-append journal (list (outlook::mailbox-label-line "+" "seized" "X")))
           (sb-int:encapsulate 'tuatara:yes-or-no-p* 'answered
                               (lambda (function prompt &key details &allow-other-keys)
                                 (declare (ignore function prompt))
                                 (setf asked details)
                                 t))
             (auto-save-session (list (format nil "M-x ~a RET" (typed-keys "forget-outlook"))
                                      (list :until (lambda () (and (not (probe-file journal)) (not (probe-file free))
                                                                   (null outlook::*mailbox-labels-forgetting*)))
                                            20)))
             (true (search "in use stay" (princ-to-string asked)) "~a" asked)
             (false (probe-file journal))
             (false (probe-file free))
             (true (probe-file busy))
             (is equal '() outlook::*mailbox-labels-forgetting*))
        (sb-int:unencapsulate 'tuatara:yes-or-no-p* 'answered)
        (tuatara.defaults::stop-using-cache-directory busy :someone)
        (ignore-errors (tuatara:delete-tree busy))))))

(define-test (outlook a-forgotten-journal-is-not-made-again)
  ;; a mailbox read while another session deletes its journal, whose lock it holds: nothing is written after, neither
  ;; which mailbox it is nor labels carried to new identities, and what was read of it is not shown
  (with-fresh-state
    (with-test-directory (dir)
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" (manager-test-sum) '(("First" "before")))
        (let* ((path (outlook::mailbox-labels-path job))
               (carried (list (outlook::mailbox-label-line "-" "before" "old")
                              (outlook::mailbox-label-line "+" "before" "new"))))
          (flet ((after-the-deletion (function)
                   ;; FUNCTION's work, begun while the journal is there, gets the lock once it is deleted
                   (let ((fd (tuatara.io:open-lock-file (concatenate 'string path ".lock"))) (thread nil))
                     (setf thread (sb-thread:make-thread (lambda () (ignore-errors (funcall function)))))
                     (sleep 0.2)
                     (delete-file path)
                     (sb-posix:close fd)
                     (sb-thread:join-thread thread :timeout 10))))
            (after-the-deletion (lambda () (outlook::mailbox-note-mailbox job nil)))
            (false (probe-file path))
            (tuatara:state-journal-append path (list (outlook::mailbox-label-line "+" "before" "old")))
            (after-the-deletion (lambda () (outlook::mailbox-journal-add job carried)))
            (false (probe-file path)))
          ;; forgotten, and another label put on since: the old one is not carried back
          (tuatara:state-journal-append path (list (outlook::mailbox-label-line "+" "other" "one")))
          (let ((lines (tuatara:state-journal-lines path)))
            (false (outlook::mailbox-labels-carried-still-p carried lines))
            (true (outlook::mailbox-labels-carried-still-p
                   carried (cons (outlook::mailbox-label-line "+" "before" "old") lines))))
          (true (plusp (hash-table-count (outlook::mailbox-job-labels job))))
          (outlook::mailbox-drop-forgotten-labels job)
          (true (plusp (hash-table-count (outlook::mailbox-job-labels job))) "kept while its journal is there")
          (delete-file path)
          (outlook::mailbox-drop-forgotten-labels job)
          (is = 0 (hash-table-count (outlook::mailbox-job-labels job))))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook labels-changed-while-asked-are-waited-for)
  ;; work a label manager began while the question to forget was asked: nothing is forgotten
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum)) (release (sb-thread:make-semaphore)) (forgetting :not-asked)
           (path (tuatara.io:path-join (outlook::mailbox-label-directory) (outlook::mailbox-labels-name sum))))
      (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum *manager-test-labelled*))
      (let ((manager (manager-test-open)))
        (sb-int:encapsulate 'tuatara:yes-or-no-p* 'answered
                            (lambda (function prompt &key &allow-other-keys)
                              (declare (ignore function prompt))
                              (setf forgetting :asked)
                              (outlook::mailbox-labels-start manager "reading a file"
                                                             (lambda () (sb-thread:wait-on-semaphore release) nil))
                              t))
        (unwind-protect
             (manager-test-keys manager (manager-test-go manager sum nil) "C-c f"
                                (lambda ()
                                  (when (eq forgetting :asked)
                                    (setf forgetting outlook::*mailbox-labels-forgetting*))
                                  (sb-thread:signal-semaphore release)))
          (sb-int:unencapsulate 'tuatara:yes-or-no-p* 'answered)
          (sb-thread:signal-semaphore release))
        (is equal '() forgetting)
        (wait-for-mailbox-labels)
        (true (probe-file path))
        (tuatara.buffer:kill-buffer manager)))))

(define-test (outlook forget-outlook-clears-open-lists-and-waits)
  ;; labels being changed are waited for, nothing deleted; then an open list shows none, with no label manager open
  (with-fresh-state
    (with-test-directory (dir)
      (let* ((sum (manager-test-sum)) (journal (outlook::mailbox-labels-name sum))
             (path (tuatara:path-join (outlook::mailbox-label-directory) journal))
             (release (sb-thread:make-semaphore)))
        (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum '(("First" "before")))
          (let ((manager (manager-test-open)))
            (sb-int:encapsulate 'tuatara:yes-or-no-p* 'answered (constantly t))
            (flet ((forget-until (test &optional (then (constantly t)))
                     (auto-save-session (list (format nil "M-x ~a RET" (typed-keys "forget-outlook"))
                                              (list :until test 20)
                                              (list :until (lambda () (funcall then) t))))))
              (unwind-protect
                   (progn
                     (outlook::mailbox-labels-start manager "reading a file"
                                                    (lambda () (sb-thread:wait-on-semaphore release) nil))
                     (forget-until (lambda () (search "Wait: reading a file"
                                                      (tuatara.buffer:buffer-string
                                                       (tuatara.command::messages-buffer))))
                                   (lambda ()
                                     (true (probe-file path))
                                     (sb-thread:signal-semaphore release)))
                     (wait-for-mailbox-labels)
                     (tuatara.buffer:kill-buffer manager)
                     (true (plusp (hash-table-count (outlook::mailbox-job-labels job))))
                     (forget-until (lambda () (and (not (probe-file path))
                                                   (null outlook::*mailbox-labels-forgetting*))))
                     (is = 0 (hash-table-count (outlook::mailbox-job-labels job)))
                     (false (search "before" (tuatara.buffer:buffer-string list))))
                (sb-int:unencapsulate 'tuatara:yes-or-no-p* 'answered)
                (tuatara.buffer:kill-buffer list)))))))))

(define-test (outlook labels-changed-for-a-killed-manager-are-waited-for)
  ;; a label manager killed while it changes labels: nothing is forgotten till it is done, from a new one either
  (with-fresh-state
    (with-test-directory (dir)
      (let* ((sum (manager-test-sum)) (release (sb-thread:make-semaphore)) (manager nil))
        (tuatara.buffer:kill-buffer (manager-test-mailbox dir "one/" sum '(("First" "before"))))
        (setf manager (manager-test-open))
        (true (outlook::mailbox-labels-at-rest-p))
        (outlook::mailbox-labels-start manager "reading a file"
                                       ;; as an import inside a call that is not cut short
                                       (lambda ()
                                         (sb-sys:without-interrupts (sb-thread:wait-on-semaphore release))
                                         nil))
        (unwind-protect
             (progn
               (tuatara.buffer:kill-buffer manager)
               (with-messages-said (messages)
                 (false (outlook::mailbox-labels-at-rest-p))
                 (true (search "Wait: reading a file" (messages)) "~a" (messages))))
          (sb-thread:signal-semaphore release))
        (wait-for-mailbox-labels)
        (true (outlook::mailbox-labels-at-rest-p))))))

(define-test (outlook commands-and-modes-carry-the-package-name)
  (flet ((bound (mode keys)
           (tuatara.command:lookup-key (tuatara.modes:mode-keymap mode) (tuatara.frontend:parse-key-sequence keys))))
    (is eq 'outlook::outlook-label (bound 'outlook::outlook-mailbox-mode "C-c +"))
    (is eq 'outlook::outlook-view-pages (bound 'outlook::outlook-view-mode "C-c p")))
  (dolist (name '("OUTLOOK-BACK-TO-DIRECTORY" "OUTLOOK-EXPORT"
                  "OUTLOOK-EXPORT-EML" "OUTLOOK-EXPORT-MSG" "OUTLOOK-EXPORT-MBOX" "OUTLOOK-EXPORT-PST"
                  "OUTLOOK-LABEL" "OUTLOOK-UNLABEL" "OUTLOOK-FILTER-LABELS" "OUTLOOK-OPEN-ATTACHMENT-OUTSIDE"
                  "OUTLOOK-VIEW-FILE-TEXT" "OUTLOOK-VIEW-PAGES"))
    (true (fboundp (find-symbol name :outlook))))
  (dolist (name '("MAILBOX-BACK-TO-DIRECTORY" "MAILBOX-EXPORT" "MAILBOX-EXPORT-EML"
                  "MAILBOX-EXPORT-MSG" "MAILBOX-EXPORT-MBOX" "MAILBOX-EXPORT-PST" "MAILBOX-LABEL" "MAILBOX-UNLABEL"
                  "MAILBOX-FILTER-LABELS" "MAIL-OPEN-ATTACHMENT-OUTSIDE" "MAIL-VIEW-FILE-TEXT" "MAIL-VIEW-PAGES"))
    (let ((symbol (find-symbol name :outlook)))
      (false (and symbol (fboundp symbol))))))

;;; Bounds on what an untrusted message or mailbox may make the reader do

(define-test (outlook headers-read-to-a-bound)
  ;; 100,000 headers: the first 10,000 read, the rest taken as the text, and the message says so
  (let* ((text (with-output-to-string (out)
                 (dotimes (k 100000) (format out "a:b~%"))
                 (format out "~%the text~%")))
         (part (outlook::mime-read (tuatara.text:string-octets text)))
         (mail (outlook-eml text)))
    (is = 10000 (length (outlook::mime-part-headers part)))
    (true (outlook::mime-part-headers-cut part))
    (true (find-if (lambda (n) (search "headers were cut" n)) (outlook::mail-notes mail)))
    (true (<= (length (outlook::mail-headers mail)) (* 100 outlook::*mime-header-limit*))))
  ;; a megabyte of header text in one header is cut too; a message of few headers is not
  (true (outlook::mime-part-headers-cut
         (outlook::mime-read (tuatara.text:string-octets
                              (format nil "a: ~a~%~%x" (make-string 2000000 :initial-element #\b))))))
  (false (outlook::mime-part-headers-cut (outlook::mime-read (tuatara.text:string-octets (format nil "a: b~%~%x"))))))

(define-test (outlook named-property-strings-read-once)
  ;; 131,072 entries naming one string: it is read once, each number taken by the first entry giving it
  (let* ((text (outlook::pst-text "kea"))
         (strings (outlook::pst-join (list (outlook::pst-number (length text) 4) text)))
         (entries (outlook::pst-join (loop for k from 0 below 131072
                                           collect (outlook::pst-name-entry 0 1 (mod k 65536) :string t)))))
    (multiple-value-bind (table calls) (counting-calls (tuatara:utf-16-text)
                                         (outlook::pst-name-table nil entries strings))
      (is = 1 calls)
      (is = 65536 (hash-table-count table))
      (is string= "kea" (cdr (gethash #x8000 table))))))

(define-test (outlook named-property-strings-overlapping-refused)
  ;; strings named at every fourth octet, each read as 8,192 octets long: more text than the stream holds is
  ;; refused as unreadable, not decoded string after string
  (let ((strings (outlook::pst-join (loop repeat 16384 collect (outlook::pst-number #x2000 4))))
        (entries (outlook::pst-join (loop for k from 0 below 20000
                                          collect (outlook::pst-name-entry (* 4 k) 1 k :string t)))))
    (true (handler-case (progn (outlook::pst-name-table nil entries strings) nil)
            (outlook::pst-unreadable () t)))))

(define-test (outlook mailbox-problems-kept-to-their-number)
  ;; 150 problems: 100 kept in words, all counted, no more than 100 remembered
  (let ((file (outlook::%make-pst-file "kea.pst" nil 0)))
    (dotimes (k 150) (outlook::pst-problem file (format nil "problem ~d" k)))
    (is = 100 (length (outlook::pst-file-problems file)))
    (is = 100 (hash-table-count (outlook::pst-file-seen file)))
    (is = 150 (outlook::pst-file-problem-count file))))

(define-test (outlook drive-looked-at-every-64-files)
  ;; files written in steps that never land on a multiple of 64 still have the drive looked at
  (let ((watch (outlook::drive-full-watch "/tmp/")))
    (multiple-value-bind (full calls) (counting-calls (tuatara.io:free-octets :stub 0)
                                        (list (funcall watch 1) (funcall watch 66) (funcall watch 100)
                                              (funcall watch 131)))
      (is equal '(t t nil t) full)
      (is = 3 calls))))

(define-test (outlook attachments-described-as-the-message-is-read)
  ;; what each attachment is, worked out as the message is read: showing it decodes none of them
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "kea.eml" dir))))
      (alexandria:write-string-into-file
       (format nil "Subject: Kea~%Content-Type: multipart/mixed; boundary=b~%~%--b~%Content-Type: text/plain~%~%~
                    See the picture.~%--b~%Content-Type: image/png; name=kea.png~%~
                    Content-Transfer-Encoding: base64~%~%~a~%--b--~%"
               (tuatara.text:base64-string *png-test-octets* :line-length 76))
       path)
      (let ((mail (outlook::outlook-read-file path)))
        (multiple-value-bind (pieces calls) (counting-calls (outlook::mime-part-content)
                                              (outlook::mail-pieces mail))
          (true pieces)
          (is = 0 calls))
        (true (search "PNG" (outlook::mail-attachment-words (first (outlook::mail-attachments mail)))))))))

(define-test (outlook mbox-address-found-in-a-long-header)
  ;; a Return-Path of 64 KB with no @ in it: no address, found at once
  (let ((part (outlook::mime-read (tuatara.text:string-octets
                                   (format nil "Return-Path: <~a>~%~%x" (make-string 65536 :initial-element #\a)))))
        (start (get-internal-run-time)))
    (true (search "From MAILER-DAEMON "
                  (outlook::mbox-from-line (outlook::mail-address-in (outlook::mime-header part "return-path")) 0)))
    (true (< (- (get-internal-run-time) start) (floor internal-time-units-per-second 10))))
  (is string= "kea@example.org" (outlook::mail-address-in "Kea <kea@example.org>"))
  (is string= "a@b@c" (outlook::mail-address-in "@ x@ a@b@c"))
  (false (outlook::mail-address-in "@ x@ @y")))

(define-test (outlook copied-out-only-where-writing-is-allowed)
  ;; copies into an evidence directory, or an mbox file there, are refused before anything is written
  (with-test-directory (dir)
    (let ((list (mailbox-test-list dir (list (cons "Inbox/1.eml" (format nil "Subject: One~%~%one~%")))))
          (evidence (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir)))))
      (with-evidence-directories ((list evidence))
        (with-messages-said (said)
          (run-keys (list (lambda () (tuatara:show-buffer list)) (mailbox-test-go-to list "One")
                          (format nil "C-c c e C-a C-k ~a C-j" (rimu-typed (concatenate 'string evidence "copies")))
                          #'wait-for-mailbox-export :tick
                          (format nil "C-c c b C-a C-k ~a C-j" (rimu-typed (concatenate 'string evidence "all.mbox")))
                          #'wait-for-mailbox-export :tick)
                    :width 140 :height 30)
          (has (said) "nothing copied")
          (has (said) "nothing collected")))
      (is equal '() (tuatara.io:directory-entries evidence))
      (tuatara.buffer:kill-buffer list))))

(define-test (outlook mbox-export-waits-for-the-filters)
  ;; with All shown on while the list's filters are still worked out, collecting into an mbox file says to
  ;; wait, as the other copies do, and asks nothing
  (with-test-directory (dir)
    (let ((list (mailbox-test-list dir (list (cons "Inbox/1.eml" (format nil "Subject: One~%~%one~%"))))))
      (sb-int:encapsulate 'tuatara:menu-arguments 'mbox-waits
                          (lambda (original) (declare (ignore original)) (list "--shown")))
      (sb-int:encapsulate 'tuatara:entries-left-by-filters 'mbox-waits
                          (lambda (original list) (declare (ignore original list)) :working))
      (unwind-protect
           (with-messages-said (said)
             (run-keys (list (lambda () (tuatara:show-buffer list)) (lambda () (outlook::outlook-export-mbox)))
                       :width 140 :height 30)
             (has (said) "still being worked out")
             (false (search "No message on this line" (said))))
        (sb-int:unencapsulate 'tuatara:menu-arguments 'mbox-waits)
        (sb-int:unencapsulate 'tuatara:entries-left-by-filters 'mbox-waits))
      (tuatara.buffer:kill-buffer list))))

(define-test (outlook content-lines-folded-by-octets)
  ;; a line of characters of two octets each: pieces of 75 octets at most, none cut inside a character
  (let ((lines (cl-ppcre:split "\\r\\n" (outlook::item-folded (list (make-string 100 :initial-element #\é))))))
    (is equal '(37 38 27) (mapcar #'length lines))
    (is string= (make-string 100 :initial-element #\é) (apply #'concatenate 'string (first lines)
                                                              (mapcar (lambda (l) (subseq l 1)) (rest lines))))))

(define-test (outlook base64-written-in-pieces)
  ;; an attachment written a piece at a time is the base64 of the whole, line for line
  (let ((octets (make-array 200001 :element-type '(unsigned-byte 8))))
    (dotimes (i (length octets)) (setf (aref octets i) (mod (* i 7) 256)))
    (is equalp (tuatara.text:string-octets (tuatara.text:base64-string octets :line-length 76))
        (outlook::mime-base64 octets))
    (is equalp #() (outlook::mime-base64 (make-array 0 :element-type '(unsigned-byte 8))))))

(define-test (outlook readers-documented)
  ;; the readers of a record carry the documentation of their slots
  (true (search "the labels journal" (documentation 'outlook::mailbox-job-labels-name 'function)))
  (true (search "first sector" (documentation 'outlook::cfb-entry-start 'function))))

(define-test (outlook parameter-part-numbers-bounded)
  ;; a parameter numbered with very many digits is no part of a value, refused unread rather than parsed for minutes
  (let ((start (get-internal-real-time))
        (header (format nil "text/plain; name*~a=a; name*0=b" (make-string 400000 :initial-element #\1))))
    (multiple-value-bind (head parameters) (outlook::mime-parameters header)
      (is string= "text/plain" head)
      (is string= "b" (cdr (assoc "name" parameters :test #'string=))))
    (true (< (- (get-internal-real-time) start) internal-time-units-per-second))))

(define-test (outlook unreadable-read-within-a-limit)
  ;; a .unreadable file of a mailbox's directory is read only when short; a large one is listed without its words
  (with-test-directory (dir)
    (let ((short (namestring (merge-pathnames "1.unreadable" dir)))
          (large (namestring (merge-pathnames "2.unreadable" dir))))
      (alexandria:write-string-into-file (format nil "Message 2a could not be read: bad block~%") short)
      (alexandria:write-string-into-file (make-string (* 1024 1024) :initial-element #\x) large)
      (is string= "(could not be read) Message 2a could not be read: bad block"
          (outlook::mailbox-item-subject (outlook::mailbox-item-of short "1.unreadable")))
      (is string= "(could not be read) "
          (outlook::mailbox-item-subject (outlook::mailbox-item-of large "2.unreadable"))))))

(define-test (outlook item-reading-notes-in-cards-and-calendars)
  ;; what was noted as a contact or an appointment was read is written into its file, as a message's is
  (let ((notes (list "its body could not be read" (format nil "a check did not match;~%twice"))))
    (dolist (message (list (outlook::make-pst-message
                            :properties (list (outlook::pst-property #x001A001F "IPM.Contact")
                                              (outlook::pst-property #x3001001F "Kea")))
                           (outlook::make-pst-message
                            :properties (list (outlook::pst-property #x001A001F "IPM.Appointment")
                                              (outlook::pst-property #x0037001F "Bird count")))))
      (let* ((files (outlook::item-files message #x2224 1 notes))
             (text (tuatara:octets-string (cdr (first files)))))
        (is = 2 (length files))
        (true (search "X-TUATARA-READING-NOTE:its body could not be read" text) "~a" text)
        (true (search "X-TUATARA-READING-NOTE:a check did not match\\;\\ntwice" text) "~a" text)))))

(define-test (outlook pst-read-orphan-folders-of-one-name-apart)
  ;; two folders of one name, neither reached from the top: their messages listed in two folders, never one
  (with-test-directory (dir)
    (let ((top (outlook::pst-folder-nid #x401 2))
          (waste (outlook::pst-folder-nid #x403 2))
          (path nil))
      (sb-int:encapsulate 'outlook::pst-node 'pst-test-orphan-folders
                          (lambda (function writer nid data sub &optional (parent 0))
                            (funcall function writer nid data sub
                                     (if (and (= 2 (logand nid #x1F)) (= parent top) (/= nid waste))
                                         #x7FFFE2
                                         parent))))
      (unwind-protect
           (setf path (tuatara:call-with-free-file
                       (namestring dir) "orphans.pst"
                       (lambda (fd path)
                         (outlook::write-pst fd path "Tests" (list (cons '("North" "Inbox") (list 0))
                                                                   (cons '("South" "Inbox") (list 1)))
                                             :each #'pst-test-message)
                         path)))
        (sb-int:unencapsulate 'outlook::pst-node 'pst-test-orphan-folders))
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
        (let ((listed (pst-test-listed job)))
          (is = 2 (length listed) "~s" listed)
          (is = 2 (length (remove-duplicates (mapcar #'first listed) :test #'string=)) "~s" listed)
          (true (every (lambda (row) (uiop:string-prefix-p "Orphans/Inbox" (first row))) listed) "~s" listed))
        (tuatara.buffer:kill-buffer list)))))

;;; Messages of a mailbox parsed shut in, and what the editor reads of them

(defmacro with-message-parsers-refused (&body body)
  "Run BODY with every parser of messages, of internet mail, of Outlook items
and of their compressed text (MIME-READ, EML-READ, MIME-MAIL, MSG-READ,
CFB-READ, LZFU-DECOMPRESS), signalling when called in the editor; the
mailbox's reader, shut in, runs in a Tuatara of its own and parses there."
  `(let ((parsers '(outlook::mime-read outlook::eml-read outlook::mime-mail outlook::msg-read outlook::cfb-read
                    outlook::lzfu-decompress)))
     (dolist (parser parsers)
       (sb-int:encapsulate parser 'in-the-editor
                           (let ((name parser))
                             (lambda (function &rest arguments)
                               (declare (ignore function arguments))
                               (error "~(~a~) parsed a message of a mailbox in the editor" name)))))
     (unwind-protect (progn ,@body)
       (dolist (parser parsers) (sb-int:unencapsulate parser 'in-the-editor)))))

(define-test (outlook mailbox-messages-parsed-shut-in)
  ;; no message of a mailbox is parsed in the editor: its list, a message opened and previewed, its
  ;; attachments and an attached item, and copies out as mbox and as a mailbox come from what the reader
  ;; wrote shut in
  (with-test-directory (dir)
    (let ((path (pst-test-write (namestring dir) "kea.pst" 3))
          (copies (namestring (ensure-directories-exist (merge-pathnames "copies/" dir)))))
      (with-message-parsers-refused
        (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
          (is equal '("Kea survey 0" "Kea survey 1" "Kea survey 2" "Kea survey 0")
              (mapcar #'cdr (pst-test-subjects job)))
          (let ((first (first (cdr (first (outlook::mailbox-job-folders job)))))
                (shown nil) (opened nil) (view nil) (preview nil) (attached nil))
            ;; RET opens the message, RET on its first attachment opens that from a private copy
            (tuatara.tests::run-keys
             (list (lambda () (tuatara:show-buffer list)) (mailbox-test-go-to list "Kea survey 0") "RET"
                   #'wait-for-mail-reading :tick
                   (lambda () (setf view (tuatara:current-buffer) shown (tuatara.buffer:buffer-string view)))
                   (lambda ()
                     (setf (tuatara.buffer:buffer-point view)
                           (first (first (tuatara.buffer:buffer-local view 'outlook::mail-attachment-places)))))
                   "RET" #'wait-for-mail-reading :tick
                   (lambda () (setf opened (tuatara.buffer:buffer-name (tuatara:current-buffer))))
                   ;; the item attached, a message read as one
                   (lambda ()
                     (outlook::mail-open-attachment
                      (find "inner" (outlook::mail-attachments (tuatara.buffer:buffer-local view 'outlook::mail))
                            :key #'outlook::mail-attachment-name :test #'equal)))
                   :tick (lambda () (setf attached (tuatara.buffer:buffer-string (tuatara:current-buffer))))
                   (lambda () (setf preview (outlook::mailbox-message-view list first :preview t)))
                   #'wait-for-mail-reading :tick)
             :width 140 :height 40)
            (has shown "Hello 0")
            (has shown "notes ū 0.txt")
            (has shown "inner")
            (has opened "notes ū 0.txt")
            (has (tuatara.buffer:buffer-string preview) "Hello 0")
            (let* ((mail (tuatara.buffer:buffer-local view 'outlook::mail))
                   (notes (find "notes ū 0.txt" (outlook::mail-attachments mail)
                                :key #'outlook::mail-attachment-name :test #'equal))
                   (inner (find "inner" (outlook::mail-attachments mail)
                                :key #'outlook::mail-attachment-name :test #'equal)))
              (is equalp (outlook::pst-value (first (outlook::pst-message-attachments (pst-test-message 0)))
                                             #x37010102)
                  (outlook::mail-attachment-contents notes))
              (is equal "Kea survey 1" (outlook::mail-subject (outlook::mail-attachment-message inner))))
            (has attached "Hello 1")
            (tuatara.buffer:kill-buffer preview)
            (let ((items (list first)))
              (let ((mbox (outlook::make-mailbox-export-job list items copies "mbox" "kea.mbox")))
                (outlook::mailbox-export-work mbox)
                (is = 1 (outlook::mailbox-export-job-copied mbox))
                (let ((text (uiop:read-file-string (merge-pathnames "kea.mbox" copies))))
                  (true (uiop:string-prefix-p "From " text))
                  (has text "Subject: Kea survey 0")))
              (let ((pst (outlook::make-mailbox-export-job list items copies "pst" "copy.pst"
                                                           (outlook::mailbox-export-folders list items)
                                                           (outlook::mailbox-job-directory
                                                            (tuatara.buffer:buffer-local list 'outlook::mailbox-job)))))
                ;; the list's reading forgotten while the job runs: the job has all it needs
                (setf (tuatara.buffer:buffer-local list 'outlook::mailbox-job) nil)
                ;; copied under a name taken in one step: nothing there is taken away, before or after
                (let ((removed '()))
                  (sb-int:encapsulate 'tuatara:remove-file 'watched
                                      (lambda (function path)
                                        (when (search copies (namestring path)) (push path removed))
                                        (funcall function path)))
                  (unwind-protect (outlook::mailbox-export-work pst)
                    (sb-int:unencapsulate 'tuatara:remove-file 'watched))
                  (false removed "~s" removed))
                (is = 1 (outlook::mailbox-export-job-copied pst) "~a" (outlook::mailbox-export-job-not-copied pst)))))
          (tuatara.buffer:kill-buffer list)))
      ;; the mailbox written out holds the message
      (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "again/" dir)
                                                         (namestring (merge-pathnames "copy.pst" copies)))
        (is equal '("Kea survey 0") (mapcar #'cdr (pst-test-subjects job)))
        (tuatara.buffer:kill-buffer list)))))

;;; What the reader wrote, read in the editor as given by a reader taken over

(defun put-test-index (path &rest index)
  "Write beside the message at PATH what the mailbox's reader writes of it for
the editor, its index INDEX (keys and values, as JSON-OBJECT takes them) and no pieces, over what was there."
  (let ((data (outlook::mail-data-path path)))
    (when (probe-file data) (delete-file data))
    (outlook::write-mail-data data (lambda (piece place)
                                     (declare (ignore piece place))
                                     (apply #'tuatara:json-object index)))))

(defun test-sum ()
  "A SHA-256 sum in hexadecimal, as an identity ends with."
  (make-string 64 :initial-element #\a))

(define-test (outlook mailbox-index-fields-checked)
  ;; the fields of a message's line are checked as the reader writes them: an identity, an address, links,
  ;; times and fields' names not as written are refused; lines are made one line
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "1.eml" dir))))
      (put-test-file path "x")
      (flet ((subject (&rest index)
               (apply #'put-test-index path index)
               (outlook::mailbox-item-subject (outlook::mailbox-item-of path "1.eml"))))
        (is string= "Kea" (subject "subject" "Kea" "identity" (format nil "Inbox~c<a@b>~c~a" #\Tab #\Tab (test-sum))))
        ;; an identity forging a line of the labels journal
        (has (subject "subject" "Kea"
                      "identity" (format nil "f~c~%@~cmailbox~cevil~c/etc/passwd" #\Tab #\Tab #\Tab #\Tab))
             "could not be read")
        (has (subject "subject" "Kea" "identity" (format nil "f~c~a~c~a" #\Tab (make-string 2000 :initial-element #\i)
                                                         #\Tab (test-sum)))
             "could not be read")
        ;; an mbox address that would write lines of its own
        (has (subject "subject" "Kea" "envelope" (format nil "a@b~%From evil@x Mon Jan  1 00:00:00 2000"))
             "could not be read")
        (has (subject "subject" "Kea" "sent" (expt 10 999)) "could not be read")
        (has (subject "subject" "Kea" "sent" -1) "could not be read")
        (has (subject "subject" "Kea" "fields" (vector (format nil "x~%y"))) "could not be read")
        (has (subject "subject" "Kea"
                      "thread" (tuatara:json-object "earlier"
                                                    (make-array 101 :initial-element (vector "<a@b>" "References"))))
             "could not be read")
        (has (subject "subject" "Kea"
                      "thread" (tuatara:json-object "id" (format nil "<~a>" (make-string 2000 :initial-element #\i))))
             "could not be read")
        ;; a subject with a line break, an escape and a direction control shown on one line
        (let ((shown (subject "subject" (format nil "a~c[2J~cb~%c" (code-char 27) (code-char #x202E)))))
          (false (find-if (lambda (c) (member (char-code c) '(10 27 #x202E))) shown) "~s" shown))
        ;; an identity whose fields ONE-LINE would change, an address with a control character
        (has (subject "subject" "Kea" "identity" (format nil "f~c<a~cb>~c~a" #\Tab (code-char #x2028) #\Tab (test-sum)))
             "could not be read")
        (has (subject "subject" "Kea" "identity" (format nil "f~c<a~cb>~c~a" #\Tab (code-char #x202E) #\Tab (test-sum)))
             "could not be read")
        (has (subject "subject" "Kea" "envelope" (format nil "a~c[2J~c@b" (code-char 27) (code-char 11)))
             "could not be read")
        ;; the names of fields a list offers its filters are bounded for the whole mailbox
        (put-test-index path "subject" "Kea" "fields" (vector "a" "b" "c" "d" "e"))
        (let ((table (make-hash-table :test 'equal)) (room (cons 3 1000)))
          (outlook::mailbox-item-of path "1.eml" :field-names table :room room)
          (is = 3 (hash-table-count table))
          (is = -1 (car room)))
        ;; an index of very many values refused before it is read
        (has (subject "subject" "Kea" "x" (make-array 60000 :initial-element 1)) "could not be read"))
      ;; the reader keeps no Message-ID longer than a line of mail among the links
      (let ((data (outlook::mailbox-thread-data
                   (list (format nil "<~a>" (make-string 2000 :initial-element #\i))
                         (loop for k below 300 collect (cons (format nil "<~d@x>" k) "References")) nil nil))))
        (flet ((field (key) (gethash key data)))
          (false (field "id"))
          (is = outlook::*mailbox-links-most* (length (field "earlier"))))))))

(define-test (outlook mailbox-label-lines-whole)
  ;; a label's journal line is one line whatever the identity holds
  (let ((line (outlook::mailbox-label-line "+" (format nil "a~%b") (format nil "f~c~%@x~c~a" #\Tab #\Tab (test-sum)))))
    (is = 0 (count #\Newline line))
    (is = 4 (count #\Tab line) "~s" line))
  ;; opened from the label manager: a mailbox the package read and keeps in its cache, listed as a mailbox;
  ;; any other path the journal names refused
  (with-test-directory (dir)
    (let* ((path (pst-test-write (namestring dir) "kea.pst" 2))
           (other (namestring (merge-pathnames "other.pst" dir)))
           (sum (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
                  (tuatara.buffer:kill-buffer list)
                  (outlook::mailbox-job-sum job)))
           (meta-path path) (shown '()))
      (uiop:copy-file path other)
      (sb-int:encapsulate 'outlook::mailbox-label-set-named 'test
                          (lambda (function journal)
                            (declare (ignore function journal))
                            (outlook::make-mailbox-label-set :sum sum :meta (list "kea.pst" meta-path 1 sum 1))))
      (setf (gethash path outlook::*mailbox-label-files*) t (gethash other outlook::*mailbox-label-files*) t)
      (flet ((mode (buffer) (type-of (tuatara.modes:buffer-major-mode buffer))))
        (unwind-protect
             (progn
               (tuatara.tests::run-keys
                (list (lambda () (outlook::mailbox-label-open "journal"))
                      :tick (lambda () (push (tuatara:current-buffer) shown))
                      (lambda () (setf meta-path other) (outlook::mailbox-label-open "journal"))
                      :tick (lambda () (push (tuatara:current-buffer) shown)))
                :width 100 :height 30)
               (destructuring-bind (after-other after-read) shown
                 (is eq 'outlook::outlook-mailbox-mode (mode after-read))
                 (is eq after-read after-other "another path is not opened")
                 (tuatara.buffer:kill-buffer after-read))
               ;; the same mailbox, by its sum, read from another place: opened from there
               (tuatara.buffer:kill-buffer (pst-test-mailbox (merge-pathnames "out-2/" dir) other))
               (setf shown '())
               (tuatara.tests::run-keys
                (list (lambda () (outlook::mailbox-label-open "journal"))
                      :tick (lambda () (push (tuatara:current-buffer) shown)))
                :width 100 :height 30)
               (is eq 'outlook::outlook-mailbox-mode (mode (first shown)))
               (is string= "other.pst (mailbox)" (tuatara.buffer:buffer-name (first shown)))
               (tuatara.buffer:kill-buffer (first shown))
               ;; in an evidence directory now: shown as any evidence file is, by no view of its own
               (with-evidence-directories ((list (namestring dir)))
                 (setf shown '() meta-path (outlook::mailbox-label-read-path sum))
                 (tuatara.tests::run-keys
                  (list (lambda () (outlook::mailbox-label-open "journal"))
                        :tick (lambda () (push (tuatara:current-buffer) shown)))
                  :width 100 :height 30)
                 (false (eq 'outlook::outlook-mailbox-mode (mode (first shown))) "~a" (mode (first shown)))
                 (tuatara.buffer:kill-buffer (first shown))))
          (remhash path outlook::*mailbox-label-files*)
          (remhash other outlook::*mailbox-label-files*)
          (sb-int:unencapsulate 'outlook::mailbox-label-set-named 'test))))))

(defun hostile-test-mail (count size)
  "A MAIL with COUNT messages attached in a row, each of a text SIZE characters long, and its own."
  (let ((mail (outlook::make-mail :subject "Big" :body (make-string size :initial-element #\x) :body-kind :plain)))
    (dotimes (k count mail)
      (setf mail (outlook::make-mail :subject (format nil "Big ~d" k) :body (make-string size :initial-element #\y)
                                     :body-kind :plain
                                     :attachments (list (outlook::make-mail-attachment :name "inner"
                                                                                       :message mail)))))))

(defun write-hostile-test-data (path mail)
  "Write beside PATH what the reader writes of MAIL for the editor."
  (outlook::write-mail-data (outlook::mail-data-path path)
                            (lambda (piece place)
                              (declare (ignore place))
                              (tuatara:json-object
                               "mail" (funcall piece (tuatara:string-octets
                                                      (tuatara:json-write (outlook::mail-data-write mail piece))))))))

(define-test (outlook mail-data-read-in-bounded-memory)
  ;; a message whose messages attached each hold a long text is read in memory bounded by what is shown,
  ;; much less for a preview, the text past it cut and said to be
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "1.eml" dir)))
          (tuatara-user:*outlook-largest-file* (* 8 1024 1024)))
      (put-test-file path "x")
      (write-hostile-test-data path (hostile-test-mail 6 (* 1024 1024)))
      (flet ((consed (function)
               (sb-ext:gc :full t)
               (let ((before (sb-ext:get-bytes-consed)))
                 (values (funcall function) (- (sb-ext:get-bytes-consed) before)))))
        (multiple-value-bind (mail octets) (consed (lambda () (outlook::mail-data-read path)))
          (true (< octets (* 16 1024 1024)) "~:d octets" octets)
          (true (find-if (lambda (note) (search "cut short" note))
                         (outlook::mail-notes (outlook::mail-attachment-message
                                               (first (outlook::mail-attachments mail)))))))
        (multiple-value-bind (mail octets) (consed (lambda () (outlook::mail-data-read path :brief t)))
          (true (< octets (* 2 1024 1024)) "~:d octets" octets)
          (true (<= (length (outlook::mail-body mail)) outlook::*mail-data-brief-most*)))))))

(define-test (outlook attachment-opened-in-the-background)
  ;; an attachment's contents are read and copied in a job, never while you wait
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "1.eml" dir)))
           (called nil))
      (put-test-message path (format nil "Subject: Kea~%MIME-Version: 1.0~%~
                                          Content-Type: multipart/mixed; boundary=\"b\"~%~%--b~%~
                                          Content-Type: text/plain~%~%see~%--b~%~
                                          Content-Type: application/pdf; name=\"a.pdf\"~%~
                                          Content-Transfer-Encoding: base64~%~%JVBERi0xLjQK~%--b--~%"))
      (let ((attachment (first (outlook::mail-attachments (outlook::mail-data-read path)))))
        (outlook::mail-with-attachment-contents attachment (lambda (a) (setf called a)))
        (false called "not done while you wait")
        (tuatara.tests::run-keys (list #'wait-for-mail-reading :tick :tick) :width 80 :height 20)
        (is eq attachment called)
        (true (probe-file (outlook::mail-attachment-copy-path attachment)))))))

(define-test (outlook mailbox-message-data-bounded)
  ;; what the reader wrote beside a message is read within bounds: not JSON, the wrong kinds, too many
  ;; entries, nested too deep or a piece said to lie past the index are refused, never read as given
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "1.eml" dir))))
      (put-test-message path (format nil "Subject: Kea~%~%one~%"))
      (is string= "Kea" (outlook::mail-subject (outlook::mail-data-read path)))
      (flet ((written (index &rest pieces)
               (delete-file (outlook::mail-data-path path))
               (outlook::write-mail-data (outlook::mail-data-path path)
                                         (lambda (piece place)
                                           (declare (ignore place))
                                           (dolist (octets pieces) (funcall piece octets))
                                           (apply #'tuatara:json-object index))))
             (refused (&optional (what #'outlook::mail-data-read))
               (handler-case (progn (funcall what path) nil)
                 (error (condition) (princ-to-string condition))))
             (octets (text) (tuatara.text:string-octets text)))
        (written (list "mail" (vector 0 2)) (octets "[]"))
        (has (refused) "no object")
        (written (list "mail" (vector 0 8)) (octets "{\"to\":1}"))
        (has (refused) "to is not a line of text")
        (written (list "mail" (vector 4 100)) (octets "{}"))
        (has (refused) "not where a piece may lie")
        (let ((deep (with-output-to-string (out)
                      (dotimes (k (1+ tuatara-user:*outlook-nesting-limit*))
                        (write-string "{\"attachments\":[{\"message\":" out))
                      (write-string "{}" out)
                      (dotimes (k (1+ tuatara-user:*outlook-nesting-limit*))
                        (write-string "}]}" out)))))
          (written (list "mail" (vector 0 (length (octets deep)))) (octets deep))
          (has (refused) "nested deeper"))
        ;; objects and arrays deeper than any the reader writes, refused before they are read
        (let ((deep (format nil "{\"x\":~a~a}" (make-string 100 :initial-element #\[)
                            (make-string 100 :initial-element #\]))))
          (written (list "mail" (vector 0 (length (octets deep)))) (octets deep))
          (has (refused) "nested deeper than"))
        (let ((outlook::*mail-data-most-values* 10)
              (wide (format nil "{\"x\":[~{~a~^,~}]}" (make-list 20 :initial-element 1))))
          (written (list "mail" (vector 0 (length (octets wide)))) (octets wide))
          (has (refused) "more than 10 values"))
        (let ((many (format nil "{\"notes\":[~{\"~a\"~^,~}]}"
                            (make-list (1+ outlook::*mail-data-most-entries*) :initial-element "n"))))
          (written (list "mail" (vector 0 (length (octets many)))) (octets many))
          (has (refused) "more than"))
        ;; the trailer naming a place outside the file
        (delete-file (outlook::mail-data-path path))
        (write-test-octets (outlook::mail-data-path path) (octets (format nil "{}9999999999999999~%")))
        (has (refused) "not where it says")
        (has (outlook::mailbox-item-subject (outlook::mailbox-item-of path "1.eml")) "could not be read")))))

(define-test (outlook mailbox-written-again-past-a-change)
  ;; what an earlier reader wrote, in another layout, is read again
  (has (outlook::mailbox-cache-key "s") "reader 5"))

(define-test (outlook mailbox-copy-out-stopped)
  ;; the copy of a new mailbox into the directory asked for, stopped, returns NIL and leaves no file
  (with-test-directory (dir)
    (let* ((from (namestring (write-test-octets (merge-pathnames "from.pst" dir)
                                                (make-array (* 3 1024 1024) :element-type '(unsigned-byte 8)))))
           (to (namestring (ensure-directories-exist (merge-pathnames "to/" dir)))))
      (false (tuatara:copy-to-free-name from to "copy.pst" :cancel (list t)))
      (is equal '() (tuatara.io:directory-entries to)))))

(define-test (outlook mailbox-copy-out-empty)
  ;; a mailbox written with nothing in it is copied out as an empty file
  (with-test-directory (dir)
    (let* ((from (namestring (write-test-octets (merge-pathnames "empty.pst" dir)
                                                (make-array 0 :element-type '(unsigned-byte 8)))))
           (to (namestring (ensure-directories-exist (merge-pathnames "to/" dir))))
           (copy (tuatara:copy-to-free-name from to "empty.pst" :cancel (list nil))))
      (true copy)
      (is = 0 (length (tuatara:file-octets copy))))))

(define-test (outlook mail-data-written-as-core-writes-json)
  ;; the index is written by Tuatara's JSON writer: an empty one as {}, a direction control as an escape
  ;; (never as the character), and what is read back is what was written
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "1.eml" dir)))
           (data (outlook::mail-data-path path))
           (subject (format nil "a~cb~cc" (code-char #x202E) (code-char #x2028))))
      (put-test-message path (format nil "Subject: x~%~%one~%"))
      (delete-file data)
      (outlook::write-mail-data data (lambda (piece place) (declare (ignore piece place)) (tuatara:json-object)))
      (is string= "{}" (subseq (tuatara:octets-string (tuatara:file-octets data)) 0 2))
      (put-test-index path "subject" subject)
      (let ((text (tuatara:octets-string (tuatara:file-octets data))))
        (false (find (code-char #x202E) text))
        (false (find (code-char #x2028) text))
        (has (string-downcase text) "\\u202e"))
      (false (search "could not be read"
                     (outlook::mailbox-item-subject (outlook::mailbox-item-of path "1.eml")))))))

(define-test (outlook earlier-messages-unread-said)
  ;; an earlier message of a conversation that cannot be read for its attachments is said, not left out
  ;; without a word
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "1.eml" dir)))
          (mail (outlook::make-mail :subject "Last")))
      (put-test-file path "x")
      (put-test-index path "subject" "Early" "mail" (vector 0 0))
      (outlook::mail-read-earlier mail (list (cons path "Early")))
      (is = 1 (outlook::mail-earlier-unread mail))
      (has (tuatara:pieces-text (outlook::mail-pieces mail)) "1 earlier message could not be read"))))

;;; Labels from a file beside the mailbox

(defun beside-test-item (job subject)
  "The message of the mailbox JOB read whose subject is SUBJECT."
  (find subject (loop for (nil . items) in (outlook::mailbox-job-folders job) append items)
        :key #'outlook::mailbox-item-subject :test #'equal))

(defun beside-test-again (dir)
  "Take away what the test mailbox of DIR was read into, so that it can be read again."
  (uiop:delete-directory-tree (merge-pathnames "out/" dir) :validate t :if-does-not-exist :ignore))

(defun beside-test-identity (dir sum subject)
  "The identity of the message SUBJECT of the test mailbox of DIR, as a reading of it gives it."
  (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
    (prog1 (outlook::mailbox-item-identity (beside-test-item job subject))
      (tuatara.buffer:kill-buffer list)
      (beside-test-again dir))))

(defun beside-test-file (dir sum lines)
  "Write beside the test mailbox of DIR a file of labels for the mailbox SUM holding LINES; its path."
  (let ((path (namestring (merge-pathnames "archive.pst.labels" dir))))
    (alexandria:write-string-into-file
     (tuatara:copied-out-text "# tuatara-outlook-labels 1"
                              (list (cons "sha256" sum) (cons "file" "archive.pst")
                                    (cons "deleted-items" (if tuatara-user:*outlook-include-deleted* "yes" "no")))
                              lines)
     path :if-exists :supersede)
    path))

(defun beside-test-entries (dir)
  "What DIR holds, to tell nothing was written there: each name, size and time of change."
  (sort (loop for entry in (tuatara.io:directory-entries (namestring dir))
              collect (list (first entry) (third entry)
                            (ignore-errors (file-write-date (merge-pathnames (first entry) dir)))))
        #'string< :key #'first))

(define-test (outlook labels-read-from-beside-the-mailbox)
  ;; a file of labels beside the mailbox is read when none are kept, as data, and nothing is written beside it
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum))
           (first (beside-test-identity dir sum "First"))
           (beside (beside-test-file dir sum (list (outlook::mailbox-label-line "+" "beside" first) "nonsense"))))
      (declare (ignore beside))
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (let ((before (beside-test-entries dir)))
          (is equal '("beside") (outlook::mailbox-item-labels job (beside-test-item job "First")))
          (is eq :beside (outlook::mailbox-job-labels-source job))
          (true (find-if (lambda (note) (search "beside the mailbox" note)) (outlook::mailbox-job-notes job)))
          (true (find-if (lambda (note) (search "1 line passed over" note)) (outlook::mailbox-job-notes job)))
          ;; the first change keeps the labels from beside the mailbox, written to the state directory alone
          (outlook::mailbox-relabel job (list (beside-test-item job "Third")) (lambda (had) (append had '("kept"))))
          (wait-for-mailbox-labels)
          (is equal before (beside-test-entries dir) "nothing written beside the mailbox"))
        (tuatara.buffer:kill-buffer list))
      (delete-file (merge-pathnames "archive.pst.labels" dir))
      (beside-test-again dir)
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (is eq :state (outlook::mailbox-job-labels-source job))
        (is equal '("beside") (outlook::mailbox-item-labels job (beside-test-item job "First")))
        (is equal '("kept") (outlook::mailbox-item-labels job (beside-test-item job "Third")))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook labels-beside-a-link-fifo-or-directory-refused)
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum))
           (first (beside-test-identity dir sum "First"))
           (real (beside-test-file dir sum (list (outlook::mailbox-label-line "+" "beside" first))))
           (beside (namestring (merge-pathnames "archive.pst.labels" dir)))
           (elsewhere (namestring (merge-pathnames "elsewhere.labels" dir))))
      (rename-file real elsewhere)
      (dolist (make (list (lambda () (sb-posix:symlink elsewhere beside))
                          (lambda () (sb-posix:mkfifo beside #o600))
                          (lambda () (ensure-directories-exist (concatenate 'string beside "/")))))
        (funcall make)
        (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
          (false (outlook::mailbox-item-labels job (beside-test-item job "First")))
          (false (outlook::mailbox-job-labels-source job))
          (true (find-if (lambda (note) (search "not read" note)) (outlook::mailbox-job-notes job))
                "~s" (outlook::mailbox-job-notes job))
          (tuatara.buffer:kill-buffer list))
        (beside-test-again dir)
        (if (eq :directory (tuatara.io:path-kind beside :follow nil))
            (uiop:delete-empty-directory (concatenate 'string beside "/"))
            (delete-file beside))))))

(define-test (outlook labels-from-beside-kept-when-the-first-write-fails)
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum))
           (first (beside-test-identity dir sum "First")))
      (beside-test-file dir sum (list (outlook::mailbox-label-line "+" "beside" first)))
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (let ((journal (outlook::mailbox-labels-path job)))
          (tuatara.io:call-with-state-lock
           journal (lambda ()
                     (let ((tuatara.defaults::*state-journal-lock-wait* 0.2))
                       (outlook::mailbox-relabel job (list (beside-test-item job "Second"))
                                                 (lambda (had) (append had '("lost?"))))
                       (wait-for-mailbox-labels)
                       ;; the failed write taken in, as the editor takes it in
                       (loop repeat 20 do (tuatara.runtime:take-in-jobs) (sleep 0.01)))))
          (outlook::mailbox-relabel job (list (beside-test-item job "Third")) (lambda (had) (append had '("kept"))))
          (wait-for-mailbox-labels)
          (loop repeat 300 until (tuatara:state-journal-settled journal) do (sleep 0.01) (tuatara.runtime:take-in-jobs))
          (let ((table (outlook::mailbox-replay-labels (tuatara:state-journal-lines journal))))
            (is equal '("beside") (gethash first table))
            (is equal '("lost?") (gethash (outlook::mailbox-item-identity (beside-test-item job "Second")) table))
            (is equal '("kept") (gethash (outlook::mailbox-item-identity (beside-test-item job "Third")) table))))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook labels-from-beside-kept-when-a-change-follows-a-failed-write-at-once)
  ;; the first write after labels from beside the mailbox fails, and the next change is asked for before that
  ;; failure is taken in: it writes them all, so none is lost
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum))
           (first (beside-test-identity dir sum "First")))
      (beside-test-file dir sum (list (outlook::mailbox-label-line "+" "beside" first)))
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (let ((journal (outlook::mailbox-labels-path job)))
          (tuatara.io:call-with-state-lock
           journal (lambda ()
                     (let ((tuatara.defaults::*state-journal-lock-wait* 0.2))
                       (outlook::mailbox-relabel job (list (beside-test-item job "Second"))
                                                 (lambda (had) (append had '("lost?"))))
                       ;; the write has failed, but the failure is not taken in
                       (wait-for-mailbox-labels))))
          (outlook::mailbox-relabel job (list (beside-test-item job "Third")) (lambda (had) (append had '("kept"))))
          (loop repeat 300 until (tuatara:state-journal-settled journal) do (sleep 0.01) (tuatara.runtime:take-in-jobs))
          (let ((table (outlook::mailbox-replay-labels (tuatara:state-journal-lines journal))))
            (is equal '("beside") (gethash first table))
            (is equal '("lost?") (gethash (outlook::mailbox-item-identity (beside-test-item job "Second")) table))
            (is equal '("kept") (gethash (outlook::mailbox-item-identity (beside-test-item job "Third")) table))))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook label-manager-says-labels-come-from-beside)
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum))
           (first (beside-test-identity dir sum "First")))
      (beside-test-file dir sum (list (outlook::mailbox-label-line "+" "beside" first)))
      (multiple-value-bind (list job) (mailbox-test-list dir *mailbox-label-test-messages* :sum sum)
        (declare (ignore job))
        (push list outlook::*mailboxes*)
        (let ((manager (manager-test-open)))
          (true (search "archive.pst.labels beside the mailbox" (tuatara.buffer:buffer-string manager)))
          (tuatara.buffer:kill-buffer manager))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook labels-copied-out-anywhere-but-evidence)
  ;; a file of labels may be written beside the mailbox, where it is read back; never in a directory set as evidence
  (with-test-directory (dir)
    (let* ((sum (manager-test-sum)) (evidence (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
           (said '()) (was tuatara-user:*evidence-directories*))
      (multiple-value-bind (list job) (manager-test-mailbox dir "one/" sum *manager-test-labelled*)
        (declare (ignore job))
        (let ((manager (manager-test-open)))
          (let ((set (outlook::mailbox-label-set-named (outlook::mailbox-labels-name sum))))
            (sb-int:encapsulate 'tuatara:message 'said
                                (lambda (function control &rest arguments)
                                  (push (apply #'format nil control arguments) said)
                                  (apply function control arguments)))
            (setf tuatara-user:*evidence-directories* (list evidence))
            (unwind-protect
                 (progn
                   (outlook::mailbox-export-labels manager set
                                                   (namestring (merge-pathnames "one/archive.pst.labels" dir)))
                   (outlook::mailbox-export-labels manager set (concatenate 'string evidence "labels"))
                   (loop repeat 500 while (tuatara.runtime:jobs-of manager)
                         do (sleep 0.01) (tuatara.runtime:take-in-jobs)))
              (setf tuatara-user:*evidence-directories* was)
              (sb-int:unencapsulate 'tuatara:message 'said)))
          (true (probe-file (merge-pathnames "one/archive.pst.labels" dir)))
          (is equal '() (tuatara.io:directory-entries evidence))
          (true (find-if (lambda (words) (search "nothing written" words)) said) "~s" said)
          (tuatara.buffer:kill-buffer manager))
        (tuatara.buffer:kill-buffer list)))))

(define-test (outlook carried-labels-join-those-of-the-new-identity)
  ;; labels put on a message under its identity now are kept and those it had before come after them, the
  ;; journal told so once
  (flet ((item (identity earlier) (outlook::make-mailbox-item :identity identity :earlier earlier)))
    (let* ((table (make-hash-table :test 'equal))
           (items (list (item "n" "o") (item "m" "p") (item "q" "q")))
           (folders (list (cons "F" items))))
      (setf (gethash "o" table) '("urgent" "shared") (gethash "n" table) '("todo" "shared") (gethash "p" table) '("solo")
            (gethash "q" table) '("same"))
      (let ((lines (outlook::mailbox-carry-labels folders table)))
        (is equal '("todo" "shared" "urgent") (gethash "n" table))
        (is equal '("solo") (gethash "m" table))
        (is equal '("same") (gethash "q" table))
        (false (gethash "o" table))
        (false (gethash "p" table))
        (is equal '(nil nil nil) (mapcar #'outlook::mailbox-item-earlier items))
        ;; replaying the journal as it was, then these lines, gives the same labels
        (let ((replayed (outlook::mailbox-replay-labels
                         (append (list (outlook::mailbox-label-line "+" "urgent" "o")
                                       (outlook::mailbox-label-line "+" "shared" "o")
                                       (outlook::mailbox-label-line "+" "todo" "n")
                                       (outlook::mailbox-label-line "+" "shared" "n"))
                                 lines))))
          (is equal '("todo" "shared" "urgent") (gethash "n" replayed))
          (false (gethash "o" replayed)))
        ;; nothing is carried twice
        (is equal '() (outlook::mailbox-carry-labels folders table))))))

(define-test (outlook earlier-mail-is-made-as-the-old-reader-made-it)
  ;; the headers of a message as the reader of version 3 wrote them, whatever differs now: a name's quoting, a
  ;; date before 1900; made of the headers and the start of the structure alone, and the message itself when
  ;; they are the same or it holds internet headers
  (flet ((message (&key (date (encode-universal-time 0 15 9 30 4 2026 0)) (with-attachment t))
           (let ((message (pst-test-quoted-message (if with-attachment 1 0))))
             (setf (outlook::pst-message-properties message)
                   (cons (outlook::pst-property #x00390040 (outlook::universal-time-filetime date))
                         (remove #x00390040 (outlook::pst-message-properties message) :key #'car)))
             message))
         (identity-of (octets) (outlook::mailbox-header-identity (outlook::mime-read octets) "F" :earlier t)))
    (dolist (date (list -86400 (encode-universal-time 0 15 9 30 4 2026 0)))
      (let* ((message (message :date date))
             (eml (outlook::item-eml message))
             (then (let ((outlook::*item-earlier-quoting* t)) (outlook::item-eml message)))
             (earlier (outlook::item-earlier-eml message eml nil)))
        (is string= (identity-of then) (identity-of earlier) "~d" date)
        (true (< (length earlier) (length eml)))
        (when (minusp date)
          (true (search (tuatara:string-octets "Date: ") earlier))
          (true (search (tuatara:string-octets "1899") earlier)))))
    ;; headers of its own, as the message holds them: the message as it is
    (let* ((message (message))
           (properties (outlook::pst-message-properties message)))
      (setf (outlook::pst-message-properties message)
            (cons (outlook::pst-property #x007D001F (format nil "From: x@example.org~%Subject: Own~%")) properties))
      (let ((eml (outlook::item-eml message)))
        (true (eq eml (outlook::item-earlier-eml message eml nil)))))
    ;; nothing differs: the message as it is
    (let* ((message (outlook::make-pst-message
                     :properties (list (outlook::pst-property #x0037001F "Plain")
                                       (outlook::pst-property #x1000001F "Hello"))))
           (eml (outlook::item-eml message)))
      (true (eq eml (outlook::item-earlier-eml message eml nil))))))

(define-test (outlook named-properties-told-apart-by-case)
  ;; two names of one property set that differ in case alone are two properties, in an Outlook item and in
  ;; a mailbox written, Outlook's own Keywords among them
  (let ((message (outlook::make-pst-message
                  :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                    (outlook::pst-property #x0037001F "Case")
                                    (outlook::pst-property #x8000001F "lower")
                                    (outlook::pst-property #x8001001F "UPPER")
                                    (outlook::pst-property #x8002001F "small") (outlook::pst-property #x8003001F "big"))
                  :names (list (list* #x8000 (outlook::pst-guid "11223344-5566-7788-99AA-BBCCDDEEFF00") "status")
                               (list* #x8001 (outlook::pst-guid "11223344-5566-7788-99AA-BBCCDDEEFF00") "Status")
                               (list* #x8002 outlook::*pst-public-strings-guid* "keywords")
                               (list* #x8003 outlook::*pst-public-strings-guid* "Keywords")))))
    (let ((fields (outlook::msg-fields (outlook::msg-write message))))
      (is equal "lower" (cdr (assoc "named status" fields :test #'string=)))
      (is equal "UPPER" (cdr (assoc "named Status" fields :test #'string=)))
      (is equal "small" (cdr (assoc "named keywords" fields :test #'string=)))
      (is equal "big" (cdr (assoc "named Keywords" fields :test #'string=))))
    (with-test-directory (dir)
      (let ((path (pst-test-one dir "case.pst" message)))
        (outlook::with-pst-file (file path)
          (is equalp (pst-test-named-values message)
              (pst-test-named-values (outlook::pst-read-message file (first (outlook::pst-message-nids file))))))))))

(define-test (outlook attached-item-left-out-said)
  ;; an attached item past the limit, copied into a mailbox, leaves a file in its place that says so
  (let* ((tuatara-user:*outlook-nesting-limit* 2)
         (cfb (outlook::cfb-read (msg-test-octets :inner-depth 5)))
         (message (outlook::msg-pst-message cfb (aref (outlook::cfb-entries cfb) 0)))
         (deepest message))
    (with-test-directory (dir)
      (let ((path (pst-test-one dir "deep.pst" message)))
        (outlook::with-pst-file (file path)
          (setf deepest (outlook::pst-read-message file (first (outlook::pst-message-nids file)))))))
    (loop for inner = (some (lambda (attachment) (outlook::pst-value attachment #x3701000D))
                            (outlook::pst-message-attachments deepest))
          while inner do (setf deepest inner))
    (let ((attachment (car (last (outlook::pst-message-attachments deepest)))))
      (has (or (outlook::item-text attachment #x3707) "") "(not copied).txt")
      (has (tuatara:octets-string (or (outlook::pst-value attachment #x37010102) (tuatara:string-octets "")))
           "nested too deep"))))

(define-test (outlook label-manager-draws-only-lists-changed)
  ;; the manager read again draws no open list whose labels are as it shows them, and asks the file system
  ;; nothing when it is drawn
  (with-test-directory (dir)
    (multiple-value-bind (list) (manager-test-mailbox dir "one/" (manager-test-sum) *manager-test-labelled*)
      (let ((manager (manager-test-open)) (drawn 0) (asked 0))
        (sb-int:encapsulate 'outlook::mailbox-render 'counted
                            (lambda (function &rest arguments) (incf drawn) (apply function arguments)))
        (sb-int:encapsulate 'outlook::mailbox-label-directory 'counted
                            (lambda (function) (incf asked) (funcall function)))
        (unwind-protect
             (progn (outlook::mailbox-labels-render manager :keep)
                    (is = 0 asked)
                    (manager-test-refresh manager))
          (sb-int:unencapsulate 'outlook::mailbox-render 'counted)
          (sb-int:unencapsulate 'outlook::mailbox-label-directory 'counted))
        (is = 0 drawn)
        (has (tuatara.buffer:buffer-string manager) "Labels are kept in ")
        (tuatara.buffer:kill-buffer manager))
      (tuatara.buffer:kill-buffer list))))

(defun pst-test-blocks-read (function)
  "Call FUNCTION, of no arguments, and return how many octets of blocks of a mailbox it read, each block
counted each time it is read (OUTLOOK::PST-READ-BLOCK); its value is the second value."
  (let ((read 0))
    (sb-int:encapsulate 'outlook::pst-read-block 'counted
                        (lambda (function file bid)
                          (let ((data (funcall function file bid))) (incf read (length data)) data)))
    (let ((value (unwind-protect (funcall function) (sb-int:unencapsulate 'outlook::pst-read-block 'counted))))
      (values read value))))

(define-test (outlook pst-budget-reads-honest-messages-whole)
  ;; a message of one large attachment and many recipients, each part named once, read whole with a
  ;; budget as large as the blocks it is read from, as a message within its budget always was
  (with-test-directory (dir)
    (let* ((attachment (pst-test-octets (* 1536 1024) 3))
           (message (outlook::make-pst-message
                     :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                                       (outlook::pst-property #x0037001F "Large")
                                       (outlook::pst-property #x1000001F (make-string 20000 :initial-element #\k)))
                     :recipients (loop for i below 5000
                                       collect (list (outlook::pst-property #x3001001F (format nil "Kea ~d" i))
                                                     (outlook::pst-property #x3003001F
                                                                            (format nil "kea~d@example.org" i))
                                                     (outlook::pst-property #x0C150003 1)))
                     :attachments (list (list (outlook::pst-property #x3707001F "survey.bin")
                                              (outlook::pst-property #x37050003 1)
                                              (outlook::pst-property #x37010102 attachment)))))
           (path (pst-test-one dir "large.pst" message)))
      (outlook::with-pst-file (file path)
        (let* ((nid (first (outlook::pst-message-nids file)))
               (blocks (pst-test-blocks-read (lambda ()
                                               (let ((outlook::*pst-message-budget* most-positive-fixnum)
                                                     (outlook::*pst-notes* (list '())))
                                                 (outlook::pst-read-message file nid)))))
               (notes (list '()))
               (read (let ((outlook::*pst-message-budget* blocks) (outlook::*pst-notes* notes))
                       (outlook::pst-read-message file nid))))
          (is equal '() (car notes))
          (is = 5000 (length (outlook::pst-message-recipients read)))
          (is equalp attachment (outlook::pst-value (first (outlook::pst-message-attachments read)) #x37010102)))))))

(define-test (outlook pst-table-notes-only-what-was-cut)
  ;; a table whose values spend the budget at its last cell says no rows were left out; one short of that
  ;; says only the cell
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "rows.pst" dir)))
           (nid (pst-test-crafted path 1 8 :rows 50)))
      (outlook::with-pst-file (file path)
        (let ((sub (nth-value 1 (outlook::pst-find-node file nid))))
          (let ((table (gethash #x692 (outlook::pst-subnodes file sub))))
            (flet ((notes (values)
                     (let ((outlook::*pst-notes* (list '())))
                       (outlook::with-pst-budget (most-positive-fixnum)
                         (setf outlook::*pst-value-budget* values)
                         (outlook::pst-read-table file (car table) (cdr table)))
                       (car outlook::*pst-notes*))))
              (let ((spent (outlook::with-pst-budget (most-positive-fixnum)
                             (setf outlook::*pst-value-budget* most-positive-fixnum)
                             (let ((outlook::*pst-notes* (list '())))
                               (outlook::pst-read-table file (car table) (cdr table)))
                             (- most-positive-fixnum outlook::*pst-value-budget*))))
                (is equal '() (notes spent))
                (let ((said (notes (1- spent))))
                  (true (find-if (lambda (note) (search "a cell of a table could not be read" note)) said) "~s" said)
                  (false (find-if (lambda (note) (search "0 rows" note)) said) "~s" said))
                (let ((said (notes (floor spent 2))))
                  (true (find-if (lambda (note) (search "rows after it" note)) said) "~s" said))))))))))

(define-test (outlook pst-copied-out-with-contacts-and-appointments)
  ;; a contact, an appointment, a task and a journal entry copied into a new mailbox go in with all they
  ;; held: read back they are listed as such, their properties, named ones, recipients and attachments kept
  (with-test-directory (dir)
    (let* ((start (outlook::universal-time-filetime (encode-universal-time 0 0 9 2 11 2026 0)))
           (address (outlook::pst-guid "00062004-0000-0000-C000-000000000046"))
           (appointment (outlook::pst-guid "00062002-0000-0000-C000-000000000046"))
           (items (list (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.Contact")
                                           (outlook::pst-property #x3001001F "Kākā, Kea")
                                           (outlook::pst-property #x3A06001F "Kea")
                                           (outlook::pst-property #x8000001F "kea@example.org"))
                         :names (list (list* #x8000 address #x8083))
                         :attachments (list (list (outlook::pst-property #x3707001F "photo.png")
                                                  (outlook::pst-property #x37050003 1)
                                                  (outlook::pst-property #x37010102 *png-test-octets*))))
                        (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.Appointment")
                                           (outlook::pst-property #x0037001F "Bird count")
                                           (outlook::pst-property #x00600040 start)
                                           (outlook::pst-property #x00610040 (+ start (* 3600 10000000)))
                                           (outlook::pst-property #x8000001F "Zealandia"))
                         :names (list (list* #x8000 appointment #x8208))
                         :recipients (list (list (outlook::pst-property #x3001001F "Ruru")
                                                 (outlook::pst-property #x3003001F "ruru@example.org")
                                                 (outlook::pst-property #x0C150003 1)))
                         :attachments (list (list (outlook::pst-property #x3707001F "map.pdf")
                                                  (outlook::pst-property #x37050003 1)
                                                  (outlook::pst-property #x37010102 (pst-test-octets 5000 4)))))
                        (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.Task")
                                           (outlook::pst-property #x0037001F "Fill the feeders")))
                        (outlook::make-pst-message
                         :properties (list (outlook::pst-property #x001A001F "IPM.Activity")
                                           (outlook::pst-property #x0037001F "Called the ranger")))))
           (path (pst-test-write (namestring dir) "kinds.pst" 4 :each (lambda (i) (nth i items))))
           (copies (namestring (ensure-directories-exist (merge-pathnames "copies/" dir)))))
      (flet ((read-back (path)
               (outlook::with-pst-file (file path)
                 (loop for nid in (outlook::pst-message-nids file)
                       for message = (outlook::pst-read-message file nid)
                       collect (list (outlook::item-text (outlook::pst-message-properties message) #x001A)
                                     (or (outlook::item-text (outlook::pst-message-properties message) #x0037)
                                         (outlook::item-text (outlook::pst-message-properties message) #x3001))
                                     (pst-test-named-values message)
                                     (mapcar (lambda (recipient) (outlook::item-text recipient #x3003))
                                             (outlook::pst-message-recipients message))
                                     (mapcar (lambda (attachment) (outlook::pst-value attachment #x37010102))
                                             (outlook::pst-message-attachments message)))))))
        (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "out/" dir) path)
          (let* ((listed (loop for (nil . items) in (outlook::mailbox-job-folders job) append items))
                 (export (outlook::make-mailbox-export-job list listed copies "pst" "kinds.pst"
                                                           (outlook::mailbox-export-folders list listed)
                                                           (outlook::mailbox-job-directory job))))
            (outlook::mailbox-export-pst-work export)
            (is equal '() (outlook::mailbox-export-job-not-copied export))
            (is = 5 (outlook::mailbox-export-job-copied export)))
          (tuatara.buffer:kill-buffer list))
        (let ((written (concatenate 'string copies "kinds.pst")))
          (is equalp (read-back path) (read-back written))
          (multiple-value-bind (list job) (pst-test-mailbox (merge-pathnames "back/" dir) written)
            (is equal '("1.vcf" "2.ics" "3.ics" "4.ics")
                (mapcar #'outlook::mailbox-item-subject (cdr (first (outlook::mailbox-job-folders job)))))
            (tuatara.buffer:kill-buffer list))
          (multiple-value-bind (said read) (pst-test-pffinfo written)
            (if said
                (true read "~a" said)
                (skip "libpff's pffinfo is not installed here" (true nil)))))))))

(define-test (outlook own-item-left-out-said)
  ;; an item an Outlook item holds in a property of its own, left out as too deep, is said in the message
  ;; copied into a mailbox, as an attachment of text
  (let* ((inner (msg-test-storage "inner" '((#x0037 #x001F "Held") (#x001A #x001F "IPM.Note")) :header 24))
         (octets (cfb-test-octets (msg-test-storage "Root Entry"
                                                    `((#x0037 #x001F "Holder") (#x001A #x001F "IPM.Note")
                                                      (#x6100 #x000D ,(cddr inner))))))
         (cfb (outlook::cfb-read octets))
         (message (let ((tuatara-user:*outlook-nesting-limit* 0))
                    (outlook::msg-pst-message cfb (aref (outlook::cfb-entries cfb) 0))))
         (said (first (outlook::pst-message-attachments message))))
    (false (assoc #x6100000D (outlook::pst-message-properties message)))
    (true said)
    (has (outlook::item-text said #x3707) "(not copied).txt")
    (has (tuatara:octets-string (outlook::pst-value said #x37010102)) "property of its own")))

(define-test (outlook folder-name-read-past-large-properties)
  ;; a folder whose other properties pass its budget still has its name read
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "folder.pst" dir)))
           (nid (pst-test-crafted path 2000 3500 :first-id #x1000
                                  :properties (list (outlook::pst-property #x3001001F "Named")))))
      (outlook::with-pst-file (file path)
        (multiple-value-bind (data sub) (outlook::pst-find-node file nid)
          (is string= "Named" (outlook::pst-folder-display-name file nid data sub)))))))

(define-test (outlook icalendar-exchange-addresses)
  ;; an organiser and an attendee known by an Exchange address are written with the internet address the
  ;; item holds for them; one with none is named in the note with the address it has
  (let* ((exchange "/O=EXAMPLE/OU=SITE/CN=RECIPIENTS/CN=KEA")
         (message (outlook::make-pst-message
                   :properties (list (outlook::pst-property #x001A001F "IPM.Appointment")
                                     (outlook::pst-property #x0037001F "Bird count")
                                     (outlook::pst-property #x0042001F "Ruru")
                                     (outlook::pst-property #x0065001F "/O=EXAMPLE/CN=RURU")
                                     (outlook::pst-property #x5D02001F "ruru@example.org"))
                   :recipients (list (list (outlook::pst-property #x3001001F "Kea")
                                           (outlook::pst-property #x3003001F exchange)))))
         (text (remove #\Return (tuatara:octets-string (cdr (first (outlook::item-files message #x2224 1 '())))))))
    (has text "ORGANIZER;CN=Ruru:mailto:ruru@example.org")
    (has text (format nil "Kea (~a)" exchange))
    (false (search "Ruru (" text))))

(define-test (outlook labels-place-unknown-said-so)
  ;; before the place of the labels is known the list says it is being looked up, not where they are
  (let ((words (outlook::mailbox-labels-place-words nil)))
    (false (search "kept for" words))
    (has words "being looked up")
    (has (outlook::mailbox-labels-place-words "~/labels/") "Labels are kept in ~/labels/")))

(define-test (outlook html-text-tag-running-over-markup-said)
  ;; a quoted value that runs over the markup after it hides that text in a mail program; how much is said
  (let ((text (outlook::html-text "<p title=\"open>lost</p><p>Second</p><p>Third \" end</p><p>After</p>")))
    (has text "characters of a tag not shown")
    (has text "After")
    (false (search "not shown" (outlook::html-text "<p title=\"a > b\">Kept</p><img alt=\"x < y\">")))))

(define-test (outlook pst-text-costs-its-octets-alone)
  ;; a string in UTF-16 makes no garbage beyond the octets it is written as, two to a character
  (let ((string (concatenate 'string (make-string 100000 :initial-element #\k) (string (code-char #x1F426)))))
    (outlook::pst-text string)
    (let* ((before (sb-ext:get-bytes-consed))
           (octets (outlook::pst-text string))
           (made (- (sb-ext:get-bytes-consed) before)))
      (is = 200004 (length octets))
      (true (< made (+ (length octets) 1024)) "~:d octets made" made)
      (is equalp #(#x3D #xD8 #x26 #xDC) (subseq octets 200000)))))
