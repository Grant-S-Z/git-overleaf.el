;;; performance-benchmark.el --- Local git-overleaf benchmark -*- lexical-binding: t; -*-

;; Run in the checkout being measured. See docs/performance.md.

(require 'cl-lib)
(require 'git-overleaf)

(defvar git-overleaf-bench--samples nil)
(defvar git-overleaf-bench--archive nil)
(defvar git-overleaf-bench--remote-text nil)
(defvar git-overleaf-bench--wire-bytes 0)

(defun git-overleaf-bench--count-json (payload)
  (cl-incf git-overleaf-bench--wire-bytes
           (string-bytes (encode-coding-string (json-encode payload) 'utf-8))))

(defun git-overleaf-bench--record (stage function &rest args)
  (let ((start (float-time)))
    (unwind-protect
        (apply function args)
      (push (cons stage (- (float-time) start)) git-overleaf-bench--samples))))

(defun git-overleaf-bench--report (case)
  (princ (format "%s" case))
  (dolist (stage '(total zip unzip git cmp planning tree connect ot))
    (let ((samples (mapcar #'cdr (seq-filter (lambda (sample)
                                               (eq (car sample) stage))
                                             git-overleaf-bench--samples))))
      (princ (format " | %s %.3fs/%d" stage (apply #'+ samples) (length samples)))))
  (princ (format " | ZIP %d bytes | HTTP and upgrade %d | WS JSON %d bytes\n"
                 (file-attribute-size (file-attributes git-overleaf-bench--archive))
                 (+ 1 (* 3 (cl-count 'connect git-overleaf-bench--samples :key #'car)))
                 git-overleaf-bench--wire-bytes)))

(defun git-overleaf-bench--write (root path text)
  (let ((coding-system-for-write 'no-conversion))
    (write-region text nil (expand-file-name path root) nil 'silent)))

(defun git-overleaf-bench--archive (root target)
  (when (file-exists-p target)
    (delete-file target))
  (git-overleaf--run "zip" (list "-q" "-r" target ".") root))

(defun git-overleaf-bench--one (case operation)
  (let ((git-overleaf-bench--samples nil)
        (git-overleaf-bench--wire-bytes 0))
    (git-overleaf-bench--record 'total operation)
    (git-overleaf-bench--report case)))

(defun git-overleaf-bench-run ()
  "Run fetch, pull, and push with real curl, ZIP, unzip and Git."
  (let* ((temp (make-temp-file "git-overleaf-bench." t))
         (repo (expand-file-name "repo/" temp))
         (remote (expand-file-name "remote/" temp))
         (git-overleaf-bench--archive (expand-file-name "source.zip" temp))
         (git-overleaf-bench--remote-text (make-hash-table :test #'equal))
         (root-folder (list :name "rootFolder" :_id "root" :fileRefs nil :docs nil))
         (git-overleaf-log-echo nil)
         (git-overleaf-sync-metadata-enabled nil)
         (git-overleaf-local-backups-enabled nil)
         (raw-run (symbol-function 'git-overleaf--run))
         (raw-download (symbol-function 'git-overleaf--curl-download))
         (raw-table (symbol-function 'git-overleaf--fetch-remote-table))
         (raw-plan (symbol-function 'git-overleaf--plan-local-tree-sync))
         (raw-ot (symbol-function 'git-overleaf--update-doc-text-content))
         (delay-ms (string-to-number (or (getenv "OVERLEAF_BENCH_RTT_MS") "0"))))
    (unwind-protect
        (progn
          (make-directory repo)
          (make-directory remote)
          (dotimes (i 256)
            (let ((path (format "figure-%03d.png" i)))
              (git-overleaf--run
               "dd" (list "if=/dev/urandom" (concat "of=" path) "bs=262144" "count=1")
               remote)
              (push (list :_id path :name path) (plist-get root-folder :fileRefs))))
          (dotimes (i 12)
            (let ((path (format "doc-%02d.tex" i)))
              (git-overleaf-bench--write remote path "original\n")
              (puthash path "original\n" git-overleaf-bench--remote-text)
              (push (list :_id path :name path) (plist-get root-folder :docs))))
          (git-overleaf-bench--archive remote git-overleaf-bench--archive)
          (git-overleaf--run "git" '("init" "-q") repo)
          (git-overleaf--git-config-set repo "user.name" "Benchmark")
          (git-overleaf--git-config-set repo "user.email" "benchmark@example.invalid")
          (git-overleaf--git-config-set repo "git-overleaf.projectId" "fixture")
          (let ((base (git-overleaf--commit-directory repo remote nil "Fixture base")))
            (git-overleaf--git-output repo "reset" "--hard" base)
            (git-overleaf--set-base-ref repo base)
            (git-overleaf--set-remote-ref repo base))
          (let* ((default-directory repo)
                 (wire-root (list :name "rootFolder" :_id "root"
                                  :docs (vconcat (plist-get root-folder :docs))
                                  :fileRefs (vconcat (plist-get root-folder :fileRefs))))
                 (join-json (json-encode
                             `(:name "joinProjectResponse"
                                     :args [(:project (:rootFolder [,wire-root]))])))
                 (joined (json-parse-string join-json :object-type 'plist
                                            :array-type 'list)))
            (cl-labels ((pause (&optional n) (sleep-for (/ (* (or n 1) delay-ms) 1000.0))))
              (cl-letf (((symbol-function 'git-overleaf--get-cookies)
                         (lambda () "session=fixture"))
                        ((symbol-function 'git-overleaf--curl-request)
                         (lambda (&rest _) (error "Unexpected request in local benchmark")))
                        ((symbol-function 'git-overleaf--run)
                         (lambda (program &rest args)
                           (let ((name (file-name-nondirectory program)))
                             (if (member name '("git" "unzip" "cmp"))
                                 (apply #'git-overleaf-bench--record
                                        (intern name) raw-run program args)
                               (apply raw-run program args)))))
                        ((symbol-function 'git-overleaf--curl-download)
                         (lambda (_url file _headers &optional _progress _response-headers)
                           (git-overleaf-bench--record
                            'zip (lambda ()
                                   (pause)
                                   (funcall raw-download
                                            (concat "file://" git-overleaf-bench--archive)
                                            file nil)))))
                        ((symbol-function 'git-overleaf--socketio-connect)
                         (lambda (_project)
                           (git-overleaf-bench--record
                            'connect (lambda ()
                                       (pause 3)
                                       (make-git-overleaf--socketio-client)))))
                        ((symbol-function 'git-overleaf--socketio-wait-event)
                         (lambda (&rest _)
                           (cl-incf git-overleaf-bench--wire-bytes
                                    (string-bytes join-json))
                           joined))
                        ((symbol-function 'git-overleaf--fetch-remote-table)
                         (lambda (&rest args)
                           (apply #'git-overleaf-bench--record 'tree raw-table args)))
                        ((symbol-function 'git-overleaf--plan-local-tree-sync)
                         (lambda (&rest args)
                           (apply #'git-overleaf-bench--record 'planning raw-plan args)))
                        ((symbol-function 'git-overleaf--update-doc-text-content)
                         (lambda (&rest args)
                           (apply #'git-overleaf-bench--record 'ot raw-ot args)))
                        ((symbol-function 'git-overleaf--remote-doc-state)
                         (lambda (_client id)
                           (pause)
                           (git-overleaf-bench--count-json
                            `(:name "joinDoc" :args [,id -1 (:encodeRanges t :supportsHistoryOT t)]))
                           (git-overleaf-bench--count-json
                            `[nil [,(gethash id git-overleaf-bench--remote-text)] 1 nil nil "sharejs-text-ot"])
                           (list :version 1 :text (gethash id git-overleaf-bench--remote-text))))
                        ((symbol-function 'git-overleaf--socketio-emit)
                         (lambda (_client name id &rest args)
                           (pause)
                           (git-overleaf-bench--count-json
                            (list :name name :args (vconcat (cons id args))))
                           (git-overleaf-bench--count-json [])
                           (when (equal name "applyOtUpdate")
                             (puthash id "local\n" git-overleaf-bench--remote-text))
                           nil))
                        ((symbol-function 'git-overleaf--wait-doc-update-applied)
                         (lambda (_client id)
                           (pause)
                           (git-overleaf-bench--count-json
                            `(:name "otUpdateApplied" :args [(:doc ,id :v 1)])))))
                (git-overleaf-bench--one "fetch unchanged"
                                         (lambda () (git-overleaf--fetch-sync repo t)))
                (git-overleaf-bench--one "pull unchanged"
                                         (lambda () (git-overleaf--pull-sync repo t)))
                (git-overleaf-bench--write remote "doc-00.tex" "collaborator\n")
                (puthash "doc-00.tex" "collaborator\n" git-overleaf-bench--remote-text)
                (git-overleaf-bench--archive remote git-overleaf-bench--archive)
                (git-overleaf-bench--one "pull one text file"
                                         (lambda () (git-overleaf--pull-sync repo t)))
                (git-overleaf--run "dd" '("if=/dev/urandom" "of=figure-000.png" "bs=1048576" "count=16") remote)
                (git-overleaf-bench--archive remote git-overleaf-bench--archive)
                (git-overleaf-bench--one "pull 16 MiB binary"
                                         (lambda () (git-overleaf--pull-sync repo t)))
                (unless (git-overleaf--files-equal-p
                         (expand-file-name "figure-000.png" repo)
                         (expand-file-name "figure-000.png" remote))
                  (error "Pulled binary differs from the fixture"))
                (dotimes (i 12)
                  (git-overleaf-bench--write repo (format "doc-%02d.tex" i) "local\n"))
                (git-overleaf--git-output repo "commit" "-qam" "Local text edits")
                (git-overleaf-bench--one "push 12 text files"
                                         (lambda () (git-overleaf--push-sync repo nil t)))))))
      (delete-directory temp t))))

(git-overleaf-bench-run)
