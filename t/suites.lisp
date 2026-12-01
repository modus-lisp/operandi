;;;; t/suites.lisp — every operandi test, each in its own Lisp and each with a time limit.
;;;;
;;;; bin/test runs (asdf:test-system "operandi"), whose PERFORM calls RUN here.  RUN signals an
;;;; error if anything failed, because test-op ignores what PERFORM returns.  What it runs:
;;;;
;;;;   1. the oracle suites, inspect/*-test.lisp: each is a script that loads operandi and
;;;;      exits 0 or 1, so each gets a fresh Lisp (240 s each);
;;;;   2. t/rc-tests.lisp and t/confidential-tests.lisp, the same way (OPERANDI_TEST_TIMEOUT,
;;;;      default 600 s each);
;;;;   3. the launcher a person types, bin/operandi: the core builds and --help from it prints
;;;;      the usage and exits 0; an unknown flag is exit 2; a backend that is not there
;;;;      (--local http://127.0.0.1:9) is "cannot reach" and exit 2, with no backtrace;
;;;;   4. on macOS, the sandbox launcher's profile, rendered rather than applied.
;;;;
;;;; A TIME LIMIT ON EACH, because the way these failed was not a FAIL line: confidential-tests
;;;; hung in a connect nobody answered (seal's connect had no timeout), and a suite that never
;;;; ends reads as "still running" rather than "broken".  A process past its limit is killed
;;;; with its whole process group -- the launcher's core build is a grandchild.
;;;;
;;;; The core is built in a scratch directory (OPERANDI_CORE), NEVER over the operandi.core a
;;;; running session was started from.
;;;;
;;;; FITNESS is part 1 alone, run against another checkout of operandi: the held-out fitness
;;;; function inspect/self-improve.sh keeps or reverts a proposal by (`bin/test --fitness DIR').
;;;; The test FILES come from this checkout and the code from DIR, so a proposal cannot pass by
;;;; editing its own copy of the tests; DIR is compiled into a fresh fasl cache, never this one's.

(defpackage #:operandi.test-suites
  (:use #:cl)
  (:export #:run #:fitness #:run-process))

(in-package #:operandi.test-suites)

(defvar *root* (asdf:system-source-directory "operandi/test")
  "This checkout of operandi: the one whose tests these are.")

(defun root-file (name) (merge-pathnames name *root*))
(defun native (p) (uiop:native-namestring p))
(defun lisp-program () (or (uiop:getenv "LISP") "sbcl"))
(defun env-seconds (name default)
  (or (ignore-errors (parse-integer (uiop:getenv name))) default))

;;; ---- one process, with a time limit --------------------------------------------------------

(defun slurp (path)
  (if (probe-file path) (uiop:read-file-string path) ""))

(defun environment-with (env)
  "This process's environment with ENV's NAME=VALUE strings put first and replacing their names."
  (let ((names (mapcar (lambda (kv) (subseq kv 0 (1+ (position #\= kv)))) env)))
    (append env
            (remove-if (lambda (kv) (some (lambda (n) (uiop:string-prefix-p n kv)) names))
                       #+sbcl (sb-ext:posix-environ) #-sbcl '()))))

(defun run-process (argv &key env directory (timeout 60) merge)
  "Run ARGV (no shell) with ENV (NAME=VALUE strings) added, in DIRECTORY, for at most TIMEOUT
seconds.  => (values exit-code stdout stderr timed-out-p).  With MERGE, stderr goes to stdout.
Past the limit the process and its process group are killed and EXIT-CODE is NIL."
  (uiop:with-temporary-file (:pathname out :keep nil)
    (uiop:with-temporary-file (:pathname err :keep nil)
      #+sbcl
      (let* ((p (sb-ext:run-program (first argv) (rest argv)
                                    :search t :wait nil
                                    ;; stdin from /dev/null, which also puts the child in a
                                    ;; process group of its own: the group is what we kill
                                    :input nil
                                    :output (native out) :if-output-exists :supersede
                                    :error (if merge :output (native err))
                                    :if-error-exists :supersede
                                    :directory (and directory (native directory))
                                    :environment (environment-with env)))
             (end (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))
             (timed-out nil))
        (loop while (sb-ext:process-alive-p p)
              do (when (> (get-internal-real-time) end)
                   (setf timed-out t)
                   (ignore-errors (sb-ext:process-kill p sb-unix:sigterm :process-group))
                   (sleep 2)
                   (when (sb-ext:process-alive-p p)
                     (ignore-errors (sb-ext:process-kill p sb-unix:sigkill :process-group)))
                   (sb-ext:process-wait p)
                   (return))
                 (sleep 1/20))
        (values (if timed-out nil (sb-ext:process-exit-code p))
                (slurp out) (if merge "" (slurp err)) timed-out))
      #-sbcl
      (multiple-value-bind (o e code)
          (uiop:run-program (if env (append (list "env") env argv) argv)
                            :directory directory :ignore-error-status t
                            :output :string :error-output (if merge :output :string))
        (declare (ignore timeout))
        (values code o (or e "") nil)))))

(defun lines (string)
  (uiop:split-string (string-right-trim '(#\Newline) string) :separator '(#\Newline)))

(defun tail (string n)
  "The last N lines of STRING that are not compiler chatter, indented; and when it holds an
unhandled condition, the lines saying what it was, which a backtrace pushes out of the tail."
  (let* ((ls (remove-if (lambda (l) (uiop:string-prefix-p ";" l)) (lines string)))
         (at (position-if (lambda (l) (search "Unhandled" l)) ls))
         (why (and at (subseq ls at (min (length ls) (+ at 4)))))
         (end (last ls n)))
    (format nil "~{       ~a~^~%~}"
            (if (and why (not (search why end :test #'equal)))
                (append why (list "...") (last end (max 0 (- n 6))))
                end))))

;;; ---- the report ----------------------------------------------------------------------------

(defvar *fails* 0)

(defun check (name ok &optional detail)
  (format t "  ~:[FAIL~;ok  ~] ~a~%" ok name)
  (when (and (not ok) detail) (format t "~a~%" detail))
  (unless ok (incf *fails*))
  (finish-output)
  ok)

(defun heading (name) (format t "~&~%== ~a~%" name) (finish-output))

;;; ---- 1. the oracle suites ------------------------------------------------------------------

(defun lisp-loading (file)
  "ARGV for a fresh Lisp that loads Quicklisp (if there is one) and then FILE.  No init files,
so what it finds is what CL_SOURCE_REGISTRY and Quicklisp say, here and on a runner alike."
  (let ((ql (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
    (append (list (lisp-program) "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit")
            (when (probe-file ql) (list "--load" (native ql)))
            (list "--load" (native file)))))

(defun registry (&rest roots)
  "A CL_SOURCE_REGISTRY of ROOTS, earlier ones winning, and nothing inherited."
  (format nil "(:source-registry (:exclude \"vendor\" \"deps\" \".claude\" \".git\") ~
               ~{(:tree ~s) ~}:ignore-inherited-configuration)"
          (mapcar #'native roots)))

(defun suites ()
  (sort (directory (root-file "inspect/*-test.lisp")) #'string< :key #'native))

(defun run-suites (src &key cache)
  "Every inspect/*-test.lisp of THIS checkout, each in a fresh Lisp, against the operandi at SRC
(its siblings from beside this checkout).  CACHE, when given, is the fasl cache to compile into.
=> the names of the suites that failed."
  (let* ((limit (env-seconds "OPERANDI_SUITE_TIMEOUT" 240))
         (env (append (list (format nil "CL_SOURCE_REGISTRY=~a"
                                    (registry src (uiop:pathname-parent-directory-pathname *root*))))
                      (when cache (list (format nil "XDG_CACHE_HOME=~a" (native cache))))))
         (failed '()))
    (dolist (file (suites) (nreverse failed))
      (let ((name (pathname-name file)))
        (multiple-value-bind (code out) (run-process (lisp-loading file) :env env :timeout limit
                                                                         :merge t)
          (check (format nil "~a~@[ (~a)~]" name
                         (cond ((null code) (format nil "no result after ~d s" limit))
                               ((/= code 0) (format nil "exit ~d" code))))
                 (eql code 0) (tail out 25))
          (unless (eql code 0) (push name failed)))))))

(defun fitness (src)
  "The held-out fitness function: THIS checkout's oracle suites against the operandi at SRC,
compiled into a fresh fasl cache.  => T iff every suite passes."
  (let ((src (uiop:ensure-directory-pathname (truename src)))
        (cache (uiop:ensure-directory-pathname
                (format nil "~afitness-cache-~d-~d/" (native (uiop:temporary-directory))
                        (get-universal-time) (random 1000000)))))
    (unwind-protect
         (let ((*fails* 0))
           (heading (format nil "fitness: the oracle suites against ~a" (native src)))
           (let ((failed (run-suites src :cache cache)))
             (format t "~&fitness(~a): ~d passed, ~d failed;~{ ~a~}~%"
                     (car (last (pathname-directory src)))
                     (- (length (suites)) (length failed)) (length failed) failed)
             (null failed)))
      (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))

;;; ---- 2. t/'s Lisp tests --------------------------------------------------------------------

(defun run-t-tests ()
  (let ((limit (env-seconds "OPERANDI_TEST_TIMEOUT" 600)))
    (dolist (name '("rc-tests" "confidential-tests"))
      (heading name)
      (multiple-value-bind (code out)
          (run-process (lisp-loading (root-file (format nil "t/~a.lisp" name)))
                       :timeout limit :merge t)
        (format t "~a~%" (tail out 60))
        (check (format nil "~a~@[ (~a)~]" name
                       (cond ((null code) (format nil "no result after ~d s" limit))
                             ((/= code 0) (format nil "exit ~d" code))))
               (eql code 0))))))

;;; ---- 3. the launcher a person types --------------------------------------------------------

(defun backtrace-p (text)
  (some (lambda (s) (search s text)) '("Backtrace" "debugger invoked" "Unhandled")))

(defun run-launcher-tests ()
  "bin/operandi the way a person runs it: build a core, then start from it with no init files.
The core goes to a scratch OPERANDI_CORE, and builds from THIS checkout's workspace."
  (heading "launcher")
  (let* ((limit (env-seconds "OPERANDI_LAUNCHER_TIMEOUT" 300))
         (work (uiop:ensure-directory-pathname
                (format nil "~aoperandi-launcher-~d-~d/" (native (uiop:temporary-directory))
                        (get-universal-time) (random 1000000))))
         (core (merge-pathnames "operandi.core" work))
         (launcher (native (root-file "bin/operandi")))
         (env (list (format nil "OPERANDI_CORE=~a" (native core))
                    (format nil "CL_SOURCE_REGISTRY=(:source-registry (:tree ~s) ~
                                 (:exclude \"vendor\" \"deps\" \".claude\" \".git\") :inherit-configuration)"
                            (native (uiop:pathname-parent-directory-pathname *root*))))))
    (ensure-directories-exist work)
    (unwind-protect
         (progn
           ;; 1. build + --help
           (multiple-value-bind (code out) (run-process (list launcher "--help") :env env
                                                         :timeout limit :merge t)
             (cond ((null code)
                    (check (format nil "--help: no answer after ~d s (the build or the start hung)" limit) nil))
                   ((/= code 0) (check (format nil "--help exited ~d" code) nil (tail out 20)))
                   ((notany (lambda (l) (uiop:string-prefix-p "usage: operandi" l)) (lines out))
                    (check "--help printed no usage" nil (tail out 10)))
                   (t (check "the core builds, and --help from it prints the usage" t))))
           (check (format nil "the core went to OPERANDI_CORE~:[ (none at ~a)~;, not over the checkout's~]"
                          (and (probe-file core) (plusp (with-open-file (s core) (file-length s))))
                          (native core))
                  (and (probe-file core) (plusp (with-open-file (s core) (file-length s)))))
           ;; 2. an unknown flag is refused, not sent to the agent as task text
           (multiple-value-bind (code out) (run-process (list launcher "--no-such-flag") :env env
                                                         :timeout 60 :merge t)
             (check (format nil "an unknown flag is exit 2~@[, not ~a~]"
                            (cond ((null code) "a hang") ((/= code 2) (format nil "exit ~d" code))))
                    (and (eql code 2) (not (backtrace-p out))) (tail out 15)))
           ;; 3. a backend that is not there: port 9 on loopback, which nothing listens on
           (multiple-value-bind (code out)
               (run-process (list launcher "--local" "http://127.0.0.1:9" "say hi") :env env
                            :timeout 60 :merge t)
             (cond ((null code) (check "an unreachable backend hung instead of failing" nil))
                   ((and (eql code 2) (search "cannot reach" out))
                    (check "an unreachable backend is a message and exit 2" t))
                   (t (check (format nil "an unreachable backend: exit ~a, not a clean refusal" code)
                             nil (tail out 15))))
             (when (backtrace-p out)
               (check "an unreachable backend printed a backtrace" nil (tail out 15)))))
      (uiop:delete-directory-tree work :validate t :if-does-not-exist :ignore))))

;;; ---- 4. the sandbox launcher's profile (macOS) ---------------------------------------------
;;; Checked without applying a sandbox (nested sandbox-exec is denied), by rendering it.

(defun count-lines (text test)
  (count-if test (lines text)))

(defun containing (s) (lambda (l) (search s l)))
(defun exactly (s) (lambda (l) (string= s l)))

(defun token-p (line)
  "LINE holds __[A-Z_]*__ (what grep's '__[A-Z_]*__' matched)."
  (loop for start = (search "__" line) then (search "__" line :start2 (1+ start))
        while start
        thereis (let ((end (position-if-not (lambda (c) (or (char<= #\A c #\Z) (char= c #\_)))
                                            line :start (+ start 2))))
                  ;; the run of [A-Z_] after the opening __ must itself end in __
                  (let ((run (subseq line (+ start 2) (or end (length line)))))
                    (and (>= (length run) 2) (string= "__" run :start2 (- (length run) 2)))))))

(defun run-sandbox-launcher-tests ()
  (heading "sandbox launcher")
  (let* ((launcher (native (root-file "bin/operandi-sandbox-macos")))
         (tmp (uiop:ensure-directory-pathname
               (format nil "~asandbox-launcher-tests-~d-~d/" (native (uiop:temporary-directory))
                       (get-universal-time) (random 1000000)))))
    (ensure-directories-exist tmp)
    (setf tmp (truename tmp))           ; as pwd -P: the launcher resolves its cwd the same way
    (flet ((dry (argv env dir) (run-process argv :env env :directory dir :timeout 120))
           (sub (rel) (merge-pathnames rel tmp)))
      (unwind-protect
           (let (local profile)
             ;; 1. both dry-run modes produce output
             (setf local (nth-value 1 (dry (list launcher) '("OPERANDI_SANDBOX_DRYRUN=1") *root*)))
             (check "DRYRUN prints the local-project rules" (plusp (length local)))
             ;; one (allow-ancestor-metadata) + one (allow file-read*) pair per project
             (let ((pairs (count-lines local (containing "allow file-read* (subpath \""))))
               (check "every rule is a full pair"
                      (= pairs (count-lines local (containing "allow-ancestor-metadata"))))
               (check "there are projects to grant" (plusp pairs)))
             (setf profile (nth-value 1 (dry (list launcher) '("OPERANDI_SANDBOX_DRYRUN_PROFILE=1") *root*)))
             (check "PROFILE prints a whole profile" (plusp (length profile)))
             (check "PROFILE is a version-1 SBPL profile" (= 1 (count-lines profile (exactly "(version 1)"))))
             (check "PROFILE denies by default" (= 1 (count-lines profile (exactly "(deny default)"))))
             (check "PROFILE carries the local-project rules"
                    (= 1 (count-lines profile (containing (first (lines local))))))
             ;; 2. no unsubstituted token ever reaches sandbox-exec
             (check "no __TOKEN__ left in the profile" (zerop (count-lines profile #'token-p)))
             (let ((fake (sub "fake/bin/")))
               (ensure-directories-exist fake)
               (uiop:copy-file launcher (merge-pathnames "operandi-sandbox-macos" fake))
               #+sbcl (sb-posix:chmod (native (merge-pathnames "operandi-sandbox-macos" fake)) #o755)
               (with-open-file (o (merge-pathnames "sandbox.sb" fake) :direction :output :if-exists :supersede)
                 (dolist (l (lines (uiop:read-file-string (root-file "bin/sandbox.sb"))))
                   (write-line (if (string= l "__EXTRA__") "__BOGUS_TOKEN__" l) o)))
               (multiple-value-bind (code out err)
                   (dry (list (native (merge-pathnames "operandi-sandbox-macos" fake)))
                        '("OPERANDI_SANDBOX_DRYRUN_PROFILE=1") tmp)
                 (check "a stray token is refused (exit 1)" (eql code 1))
                 (check "the stray token is named in the error"
                        (= 1 (count-lines err (containing "__BOGUS_TOKEN__"))))
                 (check "nothing is printed to stdout on refusal" (zerop (length out)))))
             ;; 3. the customization DSL
             (let ((proj (sub "proj/")))
               (ensure-directories-exist (merge-pathnames ".operandi/" proj))
               (ensure-directories-exist (merge-pathnames "out/" proj))
               (with-open-file (o (merge-pathnames ".operandi/sandbox.lisp" proj)
                                  :direction :output :if-exists :supersede)
                 (write-string "(allow-read \"~/definitely-not-a-real-dir-xyz\")   ; dropped, with a warning
(allow-write \"out\")                              ; relative, delivered absolute
(allow-connect \"localhost:11434\")
(deny-connect \"localhost:9931\")
(raw \"(allow mach-lookup (global-name \\\"com.apple.Foo\\\"))\")
" o))
               (multiple-value-bind (code p3 e3)
                   (dry (list launcher) '("OPERANDI_SANDBOX_DRYRUN_PROFILE=1") proj)
                 (declare (ignore code))
                 (check "raw rules reach the profile" (= 1 (count-lines p3 (containing "com.apple.Foo"))))
                 (check "allow-write became file-read*+file-write*"
                        (= 1 (count-lines p3 (containing (format nil "file-read* file-write* (subpath ~s)"
                                                                  (native (merge-pathnames "out" proj)))))))
                 (check "allow-connect became network-outbound"
                        (= 1 (count-lines p3 (containing "network-outbound (remote tcp \"localhost:11434\")"))))
                 (check "deny-connect stayed a deny"
                        (= 1 (count-lines p3 (exactly "(deny network-outbound (remote tcp \"localhost:9931\"))"))))
                 (check "a missing path is dropped with a warning"
                        (= 1 (count-lines e3 (containing "missing path: ~/definitely-not-a-real-dir-xyz"))))
                 (check "the user's rules are the last thing in the profile"
                        (= 1 (count-if (containing "com.apple.Foo") (last (lines p3) 2))))))
             ;; 4. the behaviour that must not change: the local-projects rules are byte for byte
             ;;    what the launcher at HEAD renders
             (let* ((old-bin (sub "bash/bin/"))
                    (old (merge-pathnames "operandi-sandbox-macos" old-bin)))
               (ensure-directories-exist old-bin)
               (uiop:copy-file (root-file "bin/sandbox.sb") (merge-pathnames "sandbox.sb" old-bin))
               (multiple-value-bind (code text)
                   (run-process (list "git" "-C" (native *root*) "show" "HEAD:bin/operandi-sandbox-macos"))
                 (cond ((not (eql code 0)) (check "could not read the old launcher from git" nil))
                       (t
                        (with-open-file (o old :direction :output :if-exists :supersede)
                          (write-string text o))
                        #+sbcl (sb-posix:chmod (native old) #o755)
                        (let ((was (nth-value 1 (dry (list (native old)) '("OPERANDI_SANDBOX_DRYRUN=1") *root*))))
                          (when (zerop (length was))   ; the bash script, run by bash
                            (setf was (nth-value 1 (dry (list "bash" (native old))
                                                        '("OPERANDI_SANDBOX_DRYRUN=1") *root*))))
                          (cond ((zerop (length was))
                                 (check "could not run the old launcher for comparison" nil))
                                (t (check "local-project rules match the launcher at HEAD byte for byte"
                                          (string= was local))))))))))
        (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore)))))

;;; ---- all of it -----------------------------------------------------------------------------

(defun run ()
  "Every operandi test.  Signals an error naming how many failed."
  (let ((*fails* 0))
    (heading "inspect suites")
    (let ((failed (run-suites *root*)))
      (format t "~&fitness(operandi): ~d passed, ~d failed;~{ ~a~}~%"
              (- (length (suites)) (length failed)) (length failed) failed))
    (run-t-tests)
    (run-launcher-tests)
    (if (uiop:os-macosx-p)
        (run-sandbox-launcher-tests)
        (format t "~&~%== sandbox launcher~%SKIP sandbox launcher (macOS only: it renders a sandbox-exec profile)~%"))
    (when (plusp *fails*) (error "operandi: ~d check~:p failed (above)" *fails*))
    t))
