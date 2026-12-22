;;;; test/bench.lisp --- outlook's speed benchmarks on large mailboxes, run by Tuatara's speed harness.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run with the package loaded and Tuatara's test system, by the speed
;;;; harness (speed-env.sh TREE REPOSITORY), which gives the SPEED-...
;;;; functions used here and names the read-only test data in
;;;; TUATARA_SPEED_DATA. One session, 160 x 50, on two mailboxes: the real
;;;; outlook/enron.pst, and one of 20,000 messages in a folder, written for
;;;; the run in the harness's work directory. Each is opened and read in the
;;;; background, keys typed meanwhile, with the time of each step of the
;;;; reading; its list drawn as the cursor moves by a line and by a page
;;;; (each key with its frame, KiB a key); a message shown and left. The large
;;;; one is closed and listed again from what was kept, and the processor is
;;;; timed at rest. The read-only data is never written, and what is kept goes
;;;; to the tests' cache directory alone. Each figure is printed on a SPEED
;;;; line beside its budget, with OVER when it is past it.

(in-package #:tuatara.tests)

(load (merge-pathnames "../test.lisp" *load-truename*))

(defparameter *outlook-bench-real*
  (format nil "~a/outlook/enron.pst" (uiop:getenv "TUATARA_SPEED_DATA"))
  "The real mailbox the benchmarks open, never written.")

(defparameter *outlook-bench-many*
  (format nil "~a/outlook-bench/many.pst" (uiop:getenv "TUATARA_SPEED_WORK"))
  "The large mailbox the benchmarks write and open.")

(defparameter *outlook-bench-messages* 20000
  "How many messages the large mailbox holds, all in one folder.")

(defvar *outlook-bench-time* 0
  "When the phase being timed began, monotonic seconds.")

(defvar *outlook-bench-list* nil
  "The buffer listing the mailbox being timed.")

(defvar *outlook-bench-phases* '()
  "The steps of reading the mailbox so far, the latest first: (NAME SECONDS KIB).")

(defvar *outlook-bench-trace* '()
  "The calls the file system was asked in on the editor's thread during a timed
key, each a few of the functions that made it, the latest first.")

(defun outlook-bench-message (i)
  "Message number I of the large mailbox: a subject, a sender, a date, a text of
a few lines, two recipients and, for each hundredth, a small attachment."
  (outlook::make-pst-message
   :properties (list (outlook::pst-property #x001A001F "IPM.Note")
                     (outlook::pst-property #x0037001F (format nil "Kea survey ~d, ūnga" i))
                     (outlook::pst-property #x0042001F (format nil "Tūī Bird ~d" (mod i 50)))
                     (outlook::pst-property #x0065001F (format nil "tui~d@example.org" (mod i 50)))
                     (outlook::pst-property #x0064001F "SMTP")
                     (outlook::pst-property #x00390040
                                            (outlook::universal-time-filetime (+ (encode-universal-time 0 15 9 30 4 2020 0)
                                                                      (* i 3600))))
                     (outlook::pst-property #x0E070003 (if (evenp i) 1 0))
                     (outlook::pst-property #x1000001F
                                            (format nil "Hello ~d~%The kea ate the bark again.~%~a" i
                                                    (make-string (* 40 (mod i 20)) :initial-element #\k)))
                     (outlook::pst-property #x007D001F
                                            (format nil "From: Tui <tui@example.org>~%To: Kaka <kaka@example.org>~%~
                                                         Subject: Kea survey ~d~%Message-ID: <m~d@example.org>~%" i i)))
   :recipients (list (list (outlook::pst-property #x3001001F "Kākā")
                           (outlook::pst-property #x3003001F "kaka@example.org")
                           (outlook::pst-property #x3002001F "SMTP") (outlook::pst-property #x0C150003 1)))
   :attachments (and (zerop (mod i 100))
                     (list (list (outlook::pst-property #x3707001F (format nil "notes ~d.txt" i))
                                 (outlook::pst-property #x370E001F "text/plain")
                                 (outlook::pst-property #x37010102
                                                        (make-array 2000 :element-type '(unsigned-byte 8)
                                                                         :initial-element 65)))))))

(defun outlook-bench-write-many ()
  "Write the large mailbox, afresh, and say how long it took."
  (let ((t0 (tuatara.bench::monotonic-seconds))
        (directory (directory-namestring *outlook-bench-many*)))
    (ensure-directories-exist directory)
    (uiop:delete-file-if-exists *outlook-bench-many*)
    (tuatara:call-with-free-file directory (file-namestring *outlook-bench-many*)
                                 (lambda (fd path)
                                   (outlook::write-pst fd path "Bench"
                                                       (list (cons '("Inbox") (loop for i below *outlook-bench-messages*
                                                                                    collect i)))
                                                       :each #'outlook-bench-message)))
    (format t "~&SPEED outlook mailbox of ~:d messages written for the run in ~,1f s, ~:d KiB~%"
            *outlook-bench-messages* (/ (speed-ms t0) 1000)
            (round (with-open-file (s *outlook-bench-many*) (file-length s)) 1024))))

(defun outlook-bench-clear-cache ()
  "Forget the mailboxes kept in the tests' cache directory, so that each is read
afresh. Refuses any other directory than the harness's."
  (let ((directory (merge-pathnames "mailboxes/" (tuatara.io:cache-directory))))
    (unless (search "tuatara-speed" (namestring directory)) (error "~a is not the harness's cache" directory))
    (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))

(defun outlook-bench-job ()
  "The job that read the mailbox being timed, or NIL before it started."
  (and *outlook-bench-list* (tuatara:buffer-local *outlook-bench-list* 'outlook::mailbox-job)))

(defun outlook-bench-listed-p ()
  "True when the mailbox being timed has been read and listed."
  (let ((job (outlook-bench-job)))
    (and job (not (tuatara.runtime:job-running-p job)) (outlook::mailbox-job-folders job) t)))

(defun outlook-bench-settle (test &optional (seconds 1800))
  "Take in the jobs that end until TEST, a function of none, is true; SECONDS at
most. True when it came true."
  (loop with until = (+ (tuatara.bench::monotonic-seconds) seconds)
        until (funcall test)
        while (< (tuatara.bench::monotonic-seconds) until)
        do (sleep 0.005) (tuatara.runtime:take-in-jobs))
  (tuatara.runtime:take-in-jobs)
  (funcall test))

(defun outlook-bench-quiet-p ()
  "True when no job runs."
  (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))

(defun outlook-bench-verdict (figure budget)
  "OVER when FIGURE is past BUDGET, else empty."
  (if (> figure budget) "  OVER" ""))

(defun outlook-bench-keys (label box ms-budget &key (p95-budget ms-budget) (kib-budget 64))
  "Print the keys timed in BOX under LABEL with their budgets: the slowest key
in MS-BUDGET, the 95th percentile in P95-BUDGET, KiB a key in KIB-BUDGET, and
no wait on the editor's thread."
  (destructuring-bind (&key count max p95 kib waits &allow-other-keys) (speed-summary (car box))
    (speed-report (format nil "outlook ~a" label) (car box))
    (format t "~&SPEED   budget: max ~d ms~a, p95 ~d ms~a, ~d KiB~a, no wait~a~@[ (only ~d keys)~]~%"
            ms-budget (outlook-bench-verdict max ms-budget) p95-budget (outlook-bench-verdict p95 p95-budget)
            kib-budget (outlook-bench-verdict kib kib-budget) (if waits "  OVER" "") (and (< count 3) count))))

(defvar *outlook-bench-counts* (make-hash-table :test 'eq)
  "What each function the benchmark counts has done since the counts were
cleared: (CALLS SECONDS OCTETS), the time and octets inclusive.")

(defvar *outlook-bench-counts-mutex* (sb-thread:make-mutex :name "bench counts")
  "Held while *OUTLOOK-BENCH-COUNTS* changes.")

(defparameter *outlook-bench-counted*
  '(outlook::mailbox-item-of outlook::mail-data-index outlook::mail-data-json-read outlook::mail-data-place
    tuatara.io:call-with-file tuatara.text:json-read outlook::mailbox-thread-from-data outlook::mail-address-in
    outlook::mailbox-field-name-p outlook::mailbox-folders outlook::mailbox-listed-files outlook::mailbox-thread-tables
    outlook::mailbox-read-labels outlook::mailbox-number-identities)
  "The functions of listing a mailbox the benchmark counts calls, time and octets of.")

(defun outlook-bench-count-calls ()
  "Have each of *OUTLOOK-BENCH-COUNTED* count its calls, seconds and octets in
*OUTLOOK-BENCH-COUNTS*, on any thread."
  (dolist (name *outlook-bench-counted*)
    (let ((name name))
      (unless (sb-int:encapsulated-p name 'count)
        (sb-int:encapsulate name 'count
                            (lambda (function &rest arguments)
                              (let ((t0 (tuatara.bench::monotonic-seconds)) (b0 (tuatara.bench::bytes-consed)))
                                (multiple-value-prog1 (apply function arguments)
                                  (let ((seconds (- (tuatara.bench::monotonic-seconds) t0))
                                        (octets (- (tuatara.bench::bytes-consed) b0)))
                                    (sb-thread:with-mutex (*outlook-bench-counts-mutex*)
                                      (let ((counts (or (gethash name *outlook-bench-counts*)
                                                        (setf (gethash name *outlook-bench-counts*) (list 0 0 0)))))
                                        (incf (first counts))
                                        (incf (second counts) seconds)
                                        (incf (third counts) octets))))))))))))

(defun outlook-bench-report-counts (label)
  "Print the counts of the functions of listing a mailbox, LABEL the mailbox's,
the most octets first, and clear them."
  (format t "~&SPEED outlook ~a listing, by function (calls, ms, KiB; inclusive):~%" label)
  (loop for (name . counts) in (sort (loop for name being the hash-keys of *outlook-bench-counts*
                                           using (hash-value counts)
                                           collect (cons name counts))
                                     #'> :key #'fourth)
        do (format t "~&SPEED   ~(~a~) ~:d ~,1f ~:d~%" name (first counts) (* 1000 (second counts))
                   (round (third counts) 1024)))
  (clrhash *outlook-bench-counts*))

(defun outlook-bench-function (name)
  "The function called NAME, a string, in one of Tuatara's packages, or NIL."
  (loop for package in (list-all-packages)
        for symbol = (and (uiop:string-prefix-p "TUATARA" (package-name package)) (find-symbol name package))
        when (and symbol (fboundp symbol)) return symbol))

(defun outlook-bench-time-steps ()
  "Have each step of reading a mailbox note how long it took on its thread and
the KiB it made, in *OUTLOOK-BENCH-PHASES*, and the file system calls the
editor's thread makes during a key, in *OUTLOOK-BENCH-TRACE*."
  (dolist (name (append '(outlook::mailbox-sum outlook::mailbox-read-pst outlook::mailbox-list outlook::mailbox-render)
                        (loop for name in '("RENDER-TABLE-LIST" "START-TABLE-FILL" "TABLE-FILL-PLAN"
                                           "SET-SEARCH-FILTERING")
                              for symbol = (outlook-bench-function name)
                              when symbol collect symbol)))
    (unless (sb-int:encapsulated-p name 'bench)
      (let ((name name))
        (sb-int:encapsulate name 'bench
                            (lambda (function &rest arguments)
                              (let ((t0 (tuatara.bench::monotonic-seconds)) (b0 (tuatara.bench::bytes-consed)))
                                (multiple-value-prog1 (apply function arguments)
                                  (push (list (string-downcase (symbol-name name)) (/ (speed-ms t0) 1000)
                                              (round (- (tuatara.bench::bytes-consed) b0) 1024))
                                        *outlook-bench-phases*))))))))
  (unless (sb-int:encapsulated-p 'tuatara.io::path-stamp 'trace)
    (sb-int:encapsulate 'tuatara.io::path-stamp 'trace
                        (lambda (function &rest arguments)
                          (when (eq sb-thread:*current-thread* *speed-editor-thread*)
                            (let ((calls (let ((*print-length* 3) (*print-level* 2))
                                           (format nil "~{~a~^ < ~}"
                                                   (loop for frame in (cdr (sb-debug:list-backtrace :count 9))
                                                         collect (car frame))))))
                              (pushnew calls *outlook-bench-trace* :test #'string=)))
                          (apply function arguments)))))

(defun outlook-bench-phase (label path first)
  "The steps of the session for the mailbox at PATH, called LABEL: opened (at
once when FIRST, the session's own file), read with keys typed meanwhile, its
list moved through, a message shown and left."
  (let ((open-keys (list nil)) (line-keys (list nil)) (page-keys (list nil)) (show-keys (list nil))
        (leave-keys (list nil)) (listed-at nil) (shown-at nil))
    (flet ((work (function) (list function :tick))
           (alternate (n a b) (loop for k below n collect (if (evenp k) a b))))
      (append
       (work (lambda ()
               (unless first (setf *outlook-bench-phases* '()) (tuatara:visit-path path))
               (setf *outlook-bench-trace* '())
               (setf *outlook-bench-list* (tuatara.command:current-buffer)
                     *outlook-bench-time* (tuatara.bench::monotonic-seconds))))
       (speed-key-steps (alternate 6000 "C-n" "C-p") open-keys
                        :pause 0.03 :collect nil
                        :before (lambda ()
                                  (or (not (outlook-bench-listed-p))
                                      (progn (unless listed-at (setf listed-at (speed-ms *outlook-bench-time*))) nil))))
       (work (lambda ()
               (outlook-bench-settle #'outlook-bench-listed-p)
               (let* ((job (outlook-bench-job))
                      (folders (outlook::mailbox-job-folders job)))
                 (format t "~&SPEED outlook ~a: ~:d items in ~:d folders, the largest ~:d; read and listed in ~,1f s~%"
                         label (reduce #'+ folders :key (lambda (f) (length (cdr f)))) (length folders)
                         (reduce #'max folders :key (lambda (f) (length (cdr f))))
                         (/ (or listed-at (speed-ms *outlook-bench-time*)) 1000))
                 (format t "~&SPEED outlook ~a steps (the editor's thread draws the list): ~
                            ~{~{~a ~,2f s ~:d KiB~}~^; ~}~%"
                         label (reverse *outlook-bench-phases*))
                 (format t "~&SPEED outlook ~a notes: ~{~a~^; ~}~%" label (outlook::mailbox-job-notes job))
                 (outlook-bench-report-counts label))
               (outlook-bench-keys (format nil "~a, keys while read" label) open-keys 16 :p95-budget 8)))
       ;; the list drawn as the cursor moves
       (list "M-<" :tick "C-n" :tick "C-n" :tick)
       (speed-key-steps (alternate 200 "C-n" "C-p") line-keys)
       (speed-key-steps (alternate 40 "C-v" "M-v") page-keys)
       (work (lambda ()
               (outlook-bench-keys (format nil "~a, list frames (C-n C-p)" label) line-keys 8)
               (outlook-bench-keys (format nil "~a, list frames (C-v M-v)" label) page-keys 8 :kib-budget 200)))
       ;; a message shown and left
       (list "M-<" :tick "C-n" :tick "C-n" :tick)
       (work (lambda () (setf shown-at (tuatara.bench::monotonic-seconds))))
       (speed-key-steps '("RET") show-keys)
       (work (lambda ()
               (outlook-bench-settle #'outlook-bench-quiet-p)
               (format t "~&SPEED outlook ~a, message shown in ~,1f ms (the read in the background)~%" label
                       (speed-ms shown-at))
               (outlook-bench-keys (format nil "~a, message opened (RET)" label) show-keys 16)))
       (speed-key-steps '("q") leave-keys)
       (work (lambda ()
               (outlook-bench-keys (format nil "~a, message left (q)" label) leave-keys 8)
               (format t "~&SPEED outlook ~a, file system calls on the editor's thread:~{~%SPEED   ~a~}~%"
                       label *outlook-bench-trace*)
               (let ((job (outlook-bench-job)))
                 (tuatara.bench::wait-for-others-quiet)
                 (let ((t0 (tuatara.bench::monotonic-seconds)) (b0 (tuatara.bench::bytes-consed)))
                   (outlook::mailbox-render *outlook-bench-list* job)
                   (format t "~&SPEED outlook ~a, list drawn whole: ~,1f ms, ~:d KiB~%" label (speed-ms t0)
                           (round (- (tuatara.bench::bytes-consed) b0) 1024))))))))))

(defun outlook-bench-again (label path)
  "The steps listing the mailbox at PATH, called LABEL, again from what was
kept of its reading, its list closed first."
  (let ((keys (list nil)))
    (append
     (list (lambda ()
             (setf *outlook-bench-phases* '())
             (tuatara.buffer:kill-buffer *outlook-bench-list*)
             (tuatara:visit-path path)
             (setf *outlook-bench-list* (tuatara.command:current-buffer)
                   *outlook-bench-time* (tuatara.bench::monotonic-seconds)))
           :tick
           (lambda ()
             (outlook-bench-settle #'outlook-bench-listed-p)
             (format t "~&SPEED outlook ~a listed again from what was kept: ~,1f s; steps ~
                      ~{~{~a ~,2f s ~:d KiB~}~^; ~}~%"
                     label (/ (speed-ms *outlook-bench-time*) 1000) (reverse *outlook-bench-phases*)))
           :tick)
     (speed-key-steps '("C-n" "C-p" "C-n" "C-p" "C-n" "C-p") keys)
     (list (lambda () (outlook-bench-keys (format nil "~a, listed again, keys" label) keys 8)) :tick))))

(defun outlook-bench-steps ()
  "The steps of the session (RUN-KEYS), each phase printing its SPEED lines."
  (append
   (outlook-bench-phase "enron.pst" *outlook-bench-real* t)
   (outlook-bench-phase "many.pst" *outlook-bench-many* nil)
   (outlook-bench-again "many.pst" *outlook-bench-many*)
   ;; the processor at rest
   (list (lambda ()
           (outlook-bench-settle #'outlook-bench-quiet-p)
           (sleep 2)
           (multiple-value-bind (rows total) (speed-cpu-at-rest 10)
             (format t "~&SPEED outlook at rest over 10 s: ~,2f % of a processor~a~%" total
                     (outlook-bench-verdict total 0))
             (loop for (name tid percent) in rows repeat 8
                   do (format t "~&SPEED   ~a (~d) ~,2f %~%" name tid percent))))
         :tick)))

(let ((*print-right-margin* 100000))
  (outlook-bench-write-many)
  (outlook-bench-clear-cache)
  (outlook-bench-time-steps)
  (outlook-bench-count-calls)
  (run-keys (outlook-bench-steps) :file *outlook-bench-real* :width 160 :height 50 :keep-history nil))
