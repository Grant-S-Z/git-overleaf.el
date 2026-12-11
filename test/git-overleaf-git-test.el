;;; git-overleaf-git-test.el --- Git integration tests for git-overleaf -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'git-overleaf-core)
(require 'git-overleaf-http)
(require 'git-overleaf-sync)
(require 'git-overleaf)

(defmacro git-overleaf-git-test--with-temp-dir (var &rest body)
  "Bind VAR to a temporary directory while running BODY."
  (declare (indent 1) (debug t))
  `(let ((,var (make-temp-file "git-overleaf-git-test." t)))
     (unwind-protect
         (progn ,@body)
       (ignore-errors (delete-directory ,var t)))))

(defmacro git-overleaf-git-test--with-repo (var &rest body)
  "Bind VAR to a temporary Git repository while running BODY."
  (declare (indent 1) (debug t))
  `(let ((,var (git-overleaf-git-test--init-repo)))
     (unwind-protect
         (progn ,@body)
       (ignore-errors (delete-directory ,var t)))))

(defun git-overleaf-git-test--ensure-git ()
  "Skip the current test when Git is unavailable."
  (unless (executable-find git-overleaf-git-executable)
    (ert-skip "Git executable is unavailable")))

(defun git-overleaf-git-test--git (repo &rest args)
  "Run Git ARGS in REPO and return stdout."
  (apply #'git-overleaf--git-output repo args))

(defun git-overleaf-git-test--init-repo ()
  "Create and return a temporary Git repository."
  (git-overleaf-git-test--ensure-git)
  (let ((repo (make-temp-file "git-overleaf-repo." t)))
    (git-overleaf--run git-overleaf-git-executable '("init") repo)
    (git-overleaf-git-test--git repo "config" "user.name" "Overleaf Test")
    (git-overleaf-git-test--git
     repo "config" "user.email" "overleaf-test@example.invalid")
    repo))

(defun git-overleaf-git-test--write-file (root relative text)
  "Write TEXT to RELATIVE under ROOT and return the absolute path."
  (let ((file (expand-file-name relative root)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert text))
    file))

(defun git-overleaf-git-test--read-file (root relative)
  "Return the contents of RELATIVE under ROOT."
  (with-temp-buffer
    (insert-file-contents (expand-file-name relative root))
    (buffer-string)))

(defun git-overleaf-git-test--commit-all (repo message)
  "Commit all changes in REPO with MESSAGE and return HEAD."
  (git-overleaf-git-test--git repo "add" "--all" ".")
  (git-overleaf-git-test--git repo "commit" "-m" message)
  (git-overleaf-git-test--git repo "rev-parse" "HEAD"))

(defun git-overleaf-git-test--remote-table ()
  "Return a minimal remote entity table with a root folder."
  (let ((table (make-hash-table :test #'equal)))
    (puthash
     ""
     (make-git-overleaf--entity
      :path ""
      :name "rootFolder"
      :id "root"
      :type 'folder)
     table)
    table))

(defun git-overleaf-git-test--mark-managed (repo)
  "Configure REPO as a managed Overleaf repository."
  (git-overleaf--git-config-set repo "git-overleaf.projectId" "project-id")
  (git-overleaf--git-config-set repo "git-overleaf.projectName" "Project")
  (git-overleaf--git-config-set
   repo "git-overleaf.url" "https://www.overleaf.com")
  (git-overleaf--git-config-set
   repo "git-overleaf.baseRef" git-overleaf-base-ref)
  (git-overleaf--git-config-set
   repo "git-overleaf.remoteRef" git-overleaf-remote-ref)
  (git-overleaf--configure-remote repo git-overleaf-remote-name "project-id"))

(defun git-overleaf-git-test--base-commit (repo text)
  "Create a base commit in REPO containing TEXT and set the base ref."
  (git-overleaf-git-test--write-file repo "main.tex" text)
  (let ((commit (git-overleaf-git-test--commit-all repo "base")))
    (git-overleaf-git-test--mark-managed repo)
    (git-overleaf--set-base-ref repo commit)
    (git-overleaf--set-remote-ref repo commit)
    commit))

(defmacro git-overleaf-git-test--without-remote-side-effects (&rest body)
  "Run BODY with Overleaf network side effects stubbed."
  (declare (indent 0) (debug t))
  `(let ((sync-calls nil)
         (metadata-calls nil)
         (messages nil)
         (warnings nil))
     (cl-letf (((symbol-function 'git-overleaf--sync-commit)
                (lambda (&rest args)
                  (push args sync-calls)
                  nil))
               ((symbol-function 'git-overleaf--upload-sync-metadata)
                (lambda (&rest args)
                  (push args metadata-calls)
                  nil))
               ((symbol-function 'git-overleaf--message)
                (lambda (&rest args)
                  (push args messages)
                  nil))
               ((symbol-function 'git-overleaf--warn)
                (lambda (&rest args)
                  (push args warnings)
                  nil)))
       ,@body)))

(ert-deftest git-overleaf-git-test-commit-directory-and-materialize ()
  (git-overleaf-git-test--with-repo repo
    (git-overleaf-git-test--write-file repo "base.tex" "base\n")
    (let ((parent (git-overleaf-git-test--commit-all repo "base"))
          (materialized nil))
      (git-overleaf-git-test--with-temp-dir snapshot
        (git-overleaf-git-test--write-file snapshot "main.tex" "remote\n")
        (git-overleaf-git-test--write-file
         snapshot
         "chapters/intro.tex"
         "intro\n")
        (let ((commit (git-overleaf--commit-directory
                       repo
                       snapshot
                       parent
                       "remote snapshot")))
          (should (string-match-p "\\`[[:xdigit:]]\\{40,64\\}\\'" commit))
          (should (string-match-p
                   parent
                   (git-overleaf-git-test--git
                    repo
                    "rev-list"
                    "--parents"
                    "-n"
                    "1"
                    commit)))
          (unwind-protect
              (progn
                (setq materialized
                      (git-overleaf--materialize-commit repo commit))
                (should (equal (git-overleaf-git-test--read-file
                                materialized
                                "main.tex")
                               "remote\n"))
                (should (equal (git-overleaf-git-test--read-file
                                materialized
                                "chapters/intro.tex")
                               "intro\n"))
                (should-not (file-exists-p
                             (expand-file-name "base.tex" materialized))))
            (when materialized
              (ignore-errors (delete-directory materialized t)))))))))

(ert-deftest git-overleaf-git-test-initialize-base-ref-writes-metadata ()
  (let ((git-overleaf-url "https://example.overleaf.test")
        (git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--write-file repo "local.tex" "local\n")
      (git-overleaf-git-test--commit-all repo "local")
      (git-overleaf--set-pending-pull-state repo "pending")
      (git-overleaf-git-test--with-temp-dir snapshot
        (git-overleaf-git-test--write-file snapshot "remote.tex" "remote\n")
        (let ((commit (git-overleaf--initialize-base-ref
                       repo
                       '(:id "project-id" :name "Project")
                       snapshot))
              (materialized nil))
          (should (equal (git-overleaf--git-config-get
                          repo
                          "git-overleaf.projectId")
                         "project-id"))
          (should (equal (git-overleaf--git-config-get
                          repo
                          "git-overleaf.projectName")
                         "Project"))
          (should (equal (git-overleaf--git-config-get
                          repo
                          "git-overleaf.url")
                         "https://example.overleaf.test"))
          (should-not (git-overleaf--pending-state repo))
          (should (equal (git-overleaf--rev-parse
                          repo
                          (git-overleaf--base-ref repo))
                         commit))
          (should (equal (git-overleaf--rev-parse
                          repo
                          (git-overleaf--remote-ref repo))
                         commit))
          (should (equal (git-overleaf--remote-name repo) "overleaf"))
          (should (equal
                   (git-overleaf--git-config-get
                    repo "remote.overleaf.skipFetchAll")
                   "true"))
          (should (equal
                   (git-overleaf--git-config-get
                    repo "remote.overleaf.skipDefaultUpdate")
                   "true"))
          (unwind-protect
              (progn
                (setq materialized
                      (git-overleaf--materialize-commit repo commit))
                (should (equal (git-overleaf-git-test--read-file
                                materialized
                                "remote.tex")
                               "remote\n"))
                (should-not (file-exists-p
                             (expand-file-name "local.tex" materialized))))
            (when materialized
              (ignore-errors (delete-directory materialized t)))))))))

(ert-deftest git-overleaf-git-test-record-remote-snapshot-uses-metadata ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--write-file repo "main.tex" "same\n")
      (let* ((head (git-overleaf-git-test--commit-all repo "local"))
             (tree (git-overleaf--tree-id repo head))
             (git-overleaf--remote-sync-metadata
              `(:localCommit ,head :localTree ,tree))
             (git-overleaf-sync-metadata-enabled t))
        (git-overleaf-git-test--with-temp-dir snapshot
          (git-overleaf-git-test--write-file snapshot "main.tex" "same\n")
          (should (equal (git-overleaf--record-remote-snapshot
                          repo
                          snapshot)
                         head))
          (should (equal
                   (git-overleaf--rev-parse repo git-overleaf-remote-ref)
                   head)))))))

(ert-deftest git-overleaf-git-test-fetch-reuses-snapshot-and-pull-sees-rename ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-sync-metadata-enabled nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (let ((base (git-overleaf--rev-parse repo "HEAD")))
        (git-overleaf-git-test--with-temp-dir snapshot
          (git-overleaf-git-test--write-file snapshot "main.tex" "remote\n")
          (cl-letf (((symbol-function 'git-overleaf--with-downloaded-snapshot)
                     (lambda (_id function) (funcall function snapshot))))
            (let ((first (git-overleaf--fetch-sync repo t)))
              (should-not (equal first base))
              (should (equal first (git-overleaf--fetch-sync repo t)))
              (should (equal base (git-overleaf--rev-parse repo "HEAD")))
              (rename-file (expand-file-name "main.tex" snapshot)
                           (expand-file-name "renamed.tex" snapshot))
              (let ((second (git-overleaf--fetch-sync repo t)))
                (should-not (equal first second))
                (should (equal (git-overleaf--git-output repo "ls-tree" "--name-only" second)
                               "renamed.tex"))
                (should (file-exists-p (expand-file-name "main.tex" repo)))
                (should (eq (git-overleaf--pull-sync repo t) 'fast-forward))
                (should (equal second (git-overleaf--rev-parse repo "HEAD")))
                (should-not (file-exists-p (expand-file-name "main.tex" repo)))
                (should (equal "remote\n"
                               (git-overleaf-git-test--read-file repo "renamed.tex")))))))))))

(ert-deftest git-overleaf-git-test-small-file-comparison-is-byte-exact ()
  (git-overleaf-git-test--with-temp-dir directory
    (let ((coding-system-for-write 'no-conversion)
          (left (expand-file-name "left" directory))
          (right (expand-file-name "right" directory))
          (bytes (unibyte-string 255 0 ?\r ?\n ?A)))
      (write-region bytes nil left nil 'silent)
      (write-region bytes nil right nil 'silent)
      (should (git-overleaf--files-equal-p left right))
      (write-region (unibyte-string 255 0 ?\r ?\n ?a) nil right nil 'silent)
      (should-not (git-overleaf--files-equal-p left right)))))

(ert-deftest git-overleaf-git-test-interrupted-snapshot-download-keeps-refs ()
  (let ((git-overleaf-log-echo nil)
        (partial-file nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (let ((base (git-overleaf--rev-parse repo "HEAD")))
        (git-overleaf--set-remote-ref repo base)
        (git-overleaf--git-config-set repo "git-overleaf.remoteFetchedAt" "before")
        (cl-letf (((symbol-function 'git-overleaf--curl-download)
                   (lambda (_url file &rest _)
                     (setq partial-file file)
                     (write-region "partial archive" nil file nil 'silent)
                     (error "Connection interrupted"))))
          (should-error (git-overleaf--fetch-sync repo t)))
        (should partial-file)
        (should-not (file-exists-p partial-file))
        (should (equal "before" (git-overleaf--remote-fetched-at repo)))
        (should (equal base (git-overleaf--rev-parse repo (git-overleaf--remote-ref repo))))
        (should (equal base (git-overleaf--rev-parse repo "HEAD")))))))

(ert-deftest git-overleaf-git-test-history-cache-verifies-and-falls-back ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-use-history-cache t)
        (git-overleaf-sync-metadata-enabled nil)
        (zip-count 0)
        (history-count 0)
        (version 41)
        (zip-version 41))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--with-temp-dir snapshot
        (git-overleaf-git-test--write-file snapshot "main.tex" "base\n")
        (cl-letf (((symbol-function 'git-overleaf--download-snapshot)
                   (lambda (_project)
                     (cl-incf zip-count)
                     (make-git-overleaf--snapshot
                      :root snapshot :history-version zip-version)))
                  ((symbol-function 'git-overleaf--latest-history-version)
                   (lambda (_project)
                     (cl-incf history-count)
                     (or version (error "History unavailable")))))
          (let ((first (git-overleaf--fetch-sync repo t)))
            (should (= zip-count 1))
            (should (= history-count 0))
            (git-overleaf--git-config-set repo "git-overleaf.remoteFetchedAt" "before")
            (should (equal first (git-overleaf--fetch-sync repo t)))
            (should-not (equal "before" (git-overleaf--remote-fetched-at repo)))
            (should (eq 'in-sync (git-overleaf--pull-sync repo t)))
            (should (= zip-count 1))
            (should (= history-count 2))

            (setq version 42 zip-version 42)
            (git-overleaf-git-test--write-file snapshot "main.tex" "changed\n")
            (should-not (equal first (git-overleaf--fetch-sync repo t)))
            (should (= zip-count 2))
            ;; The cached snapshot can also carry remote changes through pull.
            (should (eq 'fast-forward (git-overleaf--pull-sync repo t)))
            (should (= zip-count 2))
            (should (equal "changed\n"
                           (git-overleaf-git-test--read-file repo "main.tex")))

            (setq version nil zip-version nil)
            (git-overleaf--fetch-sync repo t)
            (should (= zip-count 3))
            (should-not (git-overleaf--git-config-get
                         repo git-overleaf--history-cache-key))
            (let ((probes history-count))
              (git-overleaf--fetch-sync repo t)
              (should (= zip-count 4))
              (should (= history-count probes)))))))))

(ert-deftest git-overleaf-git-test-incremental-fetch-matches-full-snapshot ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-use-history-cache t)
        (git-overleaf-use-incremental-fetch t)
        (git-overleaf-sync-metadata-enabled nil)
        (version 10)
        (zip-count 0)
        (downloaded nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "before\n")
      (git-overleaf-git-test--with-temp-dir snapshot
        (git-overleaf-git-test--write-file snapshot "main.tex" "before\n")
        (git-overleaf-git-test--write-file snapshot "figure.png" "unchanged binary")
        (git-overleaf-git-test--write-file snapshot "old.tex" "rename\n")
        (cl-letf (((symbol-function 'git-overleaf--download-snapshot)
                   (lambda (_project)
                     (cl-incf zip-count)
                     (make-git-overleaf--snapshot
                      :root snapshot :history-version version :download-size (* 8 1024 1024))))
                  ((symbol-function 'git-overleaf--latest-history-version)
                   (lambda (_project) version))
                  ((symbol-function 'git-overleaf--history-file-tree)
                   (lambda (_project from to)
                     (should (equal (list from to) '(10 11)))
                     [(:pathname "main.tex" :operation "edited")
                      (:pathname "figure.png" :editable :false)
                      (:pathname "old.tex" :operation "removed")
                      (:pathname "nested/new.tex" :operation "added" :editable t)]))
                  ((symbol-function 'git-overleaf--history-text-at-version)
                   (lambda (_project path pinned &optional _binary-ok)
                     (should (= pinned 11))
                     (push path downloaded)
                     (pcase path
                       ("main.tex" "新 α\n")
                       ("nested/new.tex" "rename\n")
                       (_ (ert-fail "Downloaded an unchanged file"))))))
          (let* ((first (git-overleaf--fetch-sync repo t))
                 (before (git-overleaf--tree-entry-map repo first)))
            (setq version 11)
            (git-overleaf-git-test--write-file snapshot "main.tex" "新 α\n")
            (make-directory (expand-file-name "nested" snapshot))
            (rename-file (expand-file-name "old.tex" snapshot)
                         (expand-file-name "nested/new.tex" snapshot))
            (let* ((second (git-overleaf--fetch-sync repo t))
                   (after (git-overleaf--tree-entry-map repo second)))
              (should (= zip-count 1))
              (should (equal (sort downloaded #'string<) '("main.tex" "nested/new.tex")))
              (should (equal (gethash "figure.png" before) (gethash "figure.png" after)))
              (should (equal (git-overleaf--tree-id repo second)
                             (git-overleaf--directory-tree repo snapshot)))
              (should (equal (git-overleaf-git-test--read-file repo "main.tex") "before\n"))
              (should (eq (git-overleaf--pull-sync repo t) 'fast-forward))
              (should (equal (git-overleaf-git-test--read-file repo "main.tex") "新 α\n"))
              (should (= zip-count 1)))))))))

(ert-deftest git-overleaf-git-test-incremental-fetch-falls-back-on-corrupt-binary ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-use-binary-incremental-fetch t)
        (version 1)
        (downloads 0)
        (blobs 0))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--with-temp-dir snapshot
        (git-overleaf-git-test--write-file snapshot "main.tex" "base\n")
        (git-overleaf-git-test--write-file snapshot "figure.png" "old binary")
        (cl-letf (((symbol-function 'git-overleaf--download-snapshot)
                   (lambda (_project)
                     (cl-incf downloads)
                     (make-git-overleaf--snapshot
                      :root snapshot :history-version version :download-size (* 8 1024 1024))))
                  ((symbol-function 'git-overleaf--latest-history-version)
                   (lambda (_project) version))
                  ((symbol-function 'git-overleaf--history-file-tree)
                   (lambda (&rest _)
                     [(:pathname "main.tex" :editable t)
                      (:pathname "figure.png" :operation "edited")]))
                  ((symbol-function 'git-overleaf--history-text-at-version)
                   (lambda (&rest _) :binary))
                  ((symbol-function 'git-overleaf--history-json)
                   (lambda (&rest _)
                     '(:chunk (:startVersion 1 :history
                                              (:changes [(:operations
                                                          [(:pathname "figure.png" :file
                                                            (:hash "0000000000000000000000000000000000000000"
                                                             :byteLength 10))])])))))
                  ((symbol-function 'git-overleaf--get-cookies)
                   (lambda () "session=fixture"))
                  ((symbol-function 'git-overleaf--curl-download)
                   (lambda (_url file &rest _)
                     (cl-incf blobs)
                     (write-region "bad binary" nil file nil 'silent))))
          (git-overleaf--fetch-sync repo t)
          (setq version 2)
          (git-overleaf-git-test--write-file snapshot "figure.png" "new binary")
          (let ((commit (git-overleaf--fetch-sync repo t)))
            (should (= blobs 1))
            (should (= downloads 2))
            (should (equal (git-overleaf--tree-id repo commit)
                           (git-overleaf--directory-tree repo snapshot)))))))))

(ert-deftest git-overleaf-git-test-history-binary-replacement-is-version-bound ()
  (cl-letf (((symbol-function 'git-overleaf--history-json)
             (lambda (_project resource)
               (should (equal resource "latest/history"))
               '(:chunk
                 (:startVersion 10
                  :history
                  (:changes
                   [(:operations [(:pathname "plot.bin" :newPathname "")])
                    (:operations [(:pathname "plot.bin" :file
                                   (:hash "new hash" :byteLength 8))])
                    (:operations [(:pathname "chapter.tex" :textOperation [5 "text"])])]))))))
    (should (equal (git-overleaf--history-binary-descriptors "fixture" 13 '("plot.bin"))
                   '(("plot.bin" :hash "new hash" :byteLength 8))))
    (should-error (git-overleaf--history-binary-descriptors "fixture" 12 '("plot.bin")))
    (should-error (git-overleaf--history-binary-descriptors "fixture" 13 '("old.bin")))))

(ert-deftest git-overleaf-git-test-incremental-plan-requires-complete-safe-paths ()
  (let ((git-overleaf-sync-metadata-enabled nil)
        (previous (make-hash-table :test #'equal)))
    (puthash "main.tex" "100644 blob fixture" previous)
    (should-error (git-overleaf--incremental-file-plan previous []))
    (dolist (path '("../unexpected.tex" "/absolute.tex" "src/.git/config"
                    "src/.gitignore" "src/.gitattributes" "src\\outside.tex"))
      (should-error
       (git-overleaf--incremental-file-plan
        previous (vector '(:pathname "main.tex" :editable t)
                         (list :pathname path :operation "added" :editable t)))))))

(ert-deftest git-overleaf-git-test-incremental-fetch-discards-a-moving-version ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (let* ((base (git-overleaf--rev-parse repo "HEAD"))
             (observation (list :cache (list :commit base :version 1) :latest 2))
             (checked-head nil))
        (cl-letf (((symbol-function 'git-overleaf--history-file-tree)
                   (lambda (&rest _) [(:pathname "main.tex" :operation "edited")]))
                  ((symbol-function 'git-overleaf--history-text-at-version)
                   (lambda (&rest _) "candidate\n"))
                  ((symbol-function 'git-overleaf--latest-history-version)
                   (lambda (_project) (setq checked-head t) 3)))
          (should-not (git-overleaf--try-incremental-tree repo "fixture" observation))
          (should checked-head)
          (should (equal base (git-overleaf--rev-parse repo "HEAD"))))))))

(ert-deftest git-overleaf-git-test-logical-remote-rename-and-remove ()
  (git-overleaf-git-test--with-repo repo
    (git-overleaf--write-repo-metadata
     repo '(:id "project-id" :name "Project"))
    (should (equal (git-overleaf--remote-name repo) "overleaf"))
    (git-overleaf-git-test--git repo "remote" "rename" "overleaf" "paper")
    (should (equal (git-overleaf--remote-name repo) "paper"))
    (git-overleaf-git-test--git repo "remote" "remove" "paper")
    (should-not (git-overleaf--remote-name repo))))

(ert-deftest git-overleaf-git-test-logical-remote-name-collision ()
  (git-overleaf-git-test--with-repo repo
    (git-overleaf-git-test--git
     repo "remote" "add" "overleaf" "https://example.invalid/repo.git")
    (let (warnings)
      (cl-letf (((symbol-function 'git-overleaf--warn)
                 (lambda (&rest args) (push args warnings))))
        (git-overleaf--write-repo-metadata
         repo '(:id "project-id" :name "Project")))
      (should warnings))
    (should-not (git-overleaf--remote-name repo))
    (should (equal
             (git-overleaf--git-config-get repo "remote.overleaf.url")
             "https://example.invalid/repo.git"))
    (git-overleaf-git-test--write-file repo "main.tex" "base\n")
    (let ((head (git-overleaf-git-test--commit-all repo "base")))
      (git-overleaf--set-base-ref repo head)
      (should (equal
               (git-overleaf-register-remote repo "overleaf-project")
               "overleaf-project"))
      (should (equal
               (git-overleaf--remote-name repo)
               "overleaf-project"))
      (should (equal
               (git-overleaf--rev-parse repo (git-overleaf--remote-ref repo))
               head)))))

(ert-deftest git-overleaf-git-test-fresh-push-uploads-local-head ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (let ((head (git-overleaf-git-test--commit-all repo "local")))
        (git-overleaf-git-test--with-temp-dir remote-root
          (git-overleaf-git-test--write-file remote-root "main.tex" "base\n")
          (git-overleaf-git-test--without-remote-side-effects
            (git-overleaf--fresh-push
             repo
             remote-root
             (git-overleaf-git-test--remote-table))
            (should (= (length sync-calls) 1))
            (should (= (length metadata-calls) 1))
            (should (equal (git-overleaf--rev-parse
                            repo
                            (git-overleaf--base-ref repo))
                           head))
            (should (equal (git-overleaf--rev-parse
                            repo
                            (git-overleaf--remote-ref repo))
                           head))))))))

(ert-deftest git-overleaf-git-test-fresh-push-normalizes-matching-refs ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "same\n")
      (git-overleaf-git-test--git repo "commit" "--allow-empty" "-m" "empty")
      (let ((head (git-overleaf--rev-parse repo "HEAD")))
        (git-overleaf-git-test--with-temp-dir remote-root
          (git-overleaf-git-test--write-file remote-root "main.tex" "same\n")
          (git-overleaf-git-test--without-remote-side-effects
            (git-overleaf--fresh-push
             repo
             remote-root
             (git-overleaf-git-test--remote-table))
            (should-not sync-calls)
            (should (= (length metadata-calls) 1))
            (should (equal (git-overleaf--rev-parse
                            repo
                            (git-overleaf--base-ref repo))
                           head))
            (should (equal (git-overleaf--rev-parse
                            repo
                            (git-overleaf--remote-ref repo))
                           head))))))))

(ert-deftest git-overleaf-git-test-force-push-clears-stale-pending-config ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (let ((head (git-overleaf-git-test--base-commit repo "base\n")))
        (git-overleaf--set-pending-pull-state repo head)
        (should (git-overleaf--pending-state repo))
        (git-overleaf-git-test--with-temp-dir remote-root
          (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
          (git-overleaf-git-test--without-remote-side-effects
            (git-overleaf--fresh-push
             repo remote-root (git-overleaf-git-test--remote-table) t)
            (should (= (length sync-calls) 1))))
        (should-not (git-overleaf--pending-state repo))
        (should-not
         (git-overleaf--git-config-get
          repo "git-overleaf.pendingTargetCommit"))))))

(ert-deftest git-overleaf-git-test-fresh-push-rejects-remote-changes ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf-git-test--without-remote-side-effects
          (should-error
           (git-overleaf--fresh-push
            repo
            remote-root
            (git-overleaf-git-test--remote-table))
           :type 'user-error)
          (should-not sync-calls)
          (should-not metadata-calls))))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (git-overleaf-git-test--commit-all repo "local")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf-git-test--without-remote-side-effects
          (should-error
           (git-overleaf--fresh-push
            repo
            remote-root
            (git-overleaf-git-test--remote-table))
           :type 'user-error)
          (should-not sync-calls)
          (should-not metadata-calls))))))

(ert-deftest git-overleaf-git-test-fresh-pull-fast-forwards ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-local-backups-enabled t))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf--fresh-pull repo remote-root)
        (should (equal (git-overleaf-git-test--read-file
                        repo
                        "main.tex")
                       "remote\n"))
        (should (equal (git-overleaf--rev-parse
                        repo
                        (git-overleaf--base-ref repo))
                       (git-overleaf--rev-parse repo "HEAD")))
        (should (equal (git-overleaf--rev-parse
                        repo
                        (git-overleaf--remote-ref repo))
                       (git-overleaf--rev-parse repo "HEAD")))
        (should-not (git-overleaf--pending-state repo))
        (should-not (string-empty-p
                     (git-overleaf-git-test--git
                      repo
                      "for-each-ref"
                      "--format=%(refname)"
                      "refs/git-overleaf/backups")))))))

(ert-deftest git-overleaf-git-test-pull-sync-preserves-unrelated-local-change ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-local-backups-enabled t))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "notes.tex" "base notes\n")
      (let ((base (git-overleaf-git-test--commit-all repo "add notes")))
        (git-overleaf--set-base-ref repo base)
        (git-overleaf--set-remote-ref repo base))
      (git-overleaf-git-test--write-file repo "notes.tex" "local notes\n")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf-git-test--write-file remote-root "notes.tex" "base notes\n")
        (cl-letf (((symbol-function 'git-overleaf--with-downloaded-snapshot)
                   (lambda (_project-id function)
                     (funcall function remote-root))))
          (git-overleaf--pull-sync repo t))
        (should (equal (git-overleaf-git-test--read-file repo "main.tex")
                       "remote\n"))
        (should (equal (git-overleaf-git-test--read-file repo "notes.tex")
                       "local notes\n"))
        (should (git-overleaf--repo-status-unstaged
                 (git-overleaf--read-repo-status repo)))
        (should-not (git-overleaf--pending-state repo))))))

(ert-deftest git-overleaf-git-test-diverged-pull-preserves-unrelated-local-change ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-local-backups-enabled t))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "notes.tex" "base notes\n")
      (let ((base (git-overleaf-git-test--commit-all repo "add notes")))
        (git-overleaf--set-base-ref repo base)
        (git-overleaf--set-remote-ref repo base))
      (git-overleaf-git-test--write-file repo "local.tex" "committed local\n")
      (git-overleaf-git-test--commit-all repo "local change")
      (git-overleaf-git-test--write-file repo "notes.tex" "uncommitted local\n")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf-git-test--write-file remote-root "notes.tex" "base notes\n")
        (git-overleaf--fresh-pull repo remote-root)
        (should (equal (git-overleaf-git-test--read-file repo "main.tex")
                       "remote\n"))
        (should (equal (git-overleaf-git-test--read-file repo "local.tex")
                       "committed local\n"))
        (should (equal (git-overleaf-git-test--read-file repo "notes.tex")
                       "uncommitted local\n"))
        (should (git-overleaf--repo-status-unstaged
                 (git-overleaf--read-repo-status repo)))
        (should-not (git-overleaf--merge-in-progress-p repo))
        (should-not (git-overleaf--pending-state repo))))))

(ert-deftest git-overleaf-git-test-diverged-pull-rejects-overlapping-local-change ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-local-backups-enabled t))
    (git-overleaf-git-test--with-repo repo
      (let ((base (git-overleaf-git-test--base-commit repo "base\n")))
        (git-overleaf-git-test--write-file repo "local.tex" "committed local\n")
        (let ((local-head
               (git-overleaf-git-test--commit-all repo "local change")))
          (git-overleaf-git-test--write-file repo "main.tex" "uncommitted local\n")
          (git-overleaf-git-test--with-temp-dir remote-root
            (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
            (should-error (git-overleaf--fresh-pull repo remote-root))
            (should (equal (git-overleaf--rev-parse repo "HEAD") local-head))
            (should (equal (git-overleaf--rev-parse
                            repo
                            (git-overleaf--base-ref repo))
                           base))
            (should (equal (git-overleaf-git-test--read-file repo "main.tex")
                           "uncommitted local\n"))
            (should-not (git-overleaf--merge-in-progress-p repo))
            (should-not (git-overleaf--repo-status-unmerged
                         (git-overleaf--read-repo-status repo)))
            (should-not (git-overleaf--pending-state repo))))))))

(ert-deftest git-overleaf-git-test-fresh-pull-records-pending-conflict ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-local-backups-enabled t))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (git-overleaf-git-test--commit-all repo "local")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf--fresh-pull repo remote-root)
        (let ((pending (git-overleaf--pending-state repo))
              (status (git-overleaf--read-repo-status repo)))
          (should (equal (plist-get pending :action) 'pull))
          (should (git-overleaf--git-object-id-p
                   (plist-get pending :remote-commit)))
          (should (git-overleaf--merge-in-progress-p repo))
          (should (git-overleaf--repo-status-unmerged status)))
        (should-not (string-empty-p
                     (git-overleaf-git-test--git
                      repo
                      "for-each-ref"
                      "--format=%(refname)"
                      "refs/git-overleaf/backups")))))))

(ert-deftest git-overleaf-git-test-committed-pending-pull-integrates-new-remote ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (git-overleaf-git-test--commit-all repo "local")
      (git-overleaf-git-test--with-temp-dir remote-one
        (git-overleaf-git-test--write-file remote-one "main.tex" "remote\n")
        (should (eq (git-overleaf--fresh-pull repo remote-one) 'conflict)))
      (git-overleaf-git-test--write-file repo "main.tex" "merged\n")
      (git-overleaf-git-test--commit-all repo "resolve remote one")
      (should (eq (git-overleaf--pending-phase repo) 'committed))
      (git-overleaf-git-test--with-temp-dir remote-two
        (git-overleaf-git-test--write-file remote-two "main.tex" "remote\n")
        (git-overleaf-git-test--write-file remote-two "new.tex" "new remote\n")
        (should (eq (git-overleaf--pull-with-remote-state repo remote-two)
                    'merged))
        (should (equal (git-overleaf-git-test--read-file repo "main.tex")
                       "merged\n"))
        (should (equal (git-overleaf-git-test--read-file repo "new.tex")
                       "new remote\n"))
        (should-not (git-overleaf--pending-state repo))))))

(ert-deftest git-overleaf-git-test-pull-abort-active-and-committed-states ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (let ((local-head (git-overleaf-git-test--commit-all repo "local")))
        (git-overleaf-git-test--with-temp-dir remote-root
          (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
          (git-overleaf--fresh-pull repo remote-root))
        (git-overleaf--abort-pending-pull repo)
        (should-not (git-overleaf--pending-state repo))
        (should-not (git-overleaf--merge-in-progress-p repo))
        (should (equal (git-overleaf--rev-parse repo "HEAD") local-head))))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (git-overleaf-git-test--commit-all repo "local")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf--fresh-pull repo remote-root))
      (git-overleaf-git-test--write-file repo "main.tex" "resolved\n")
      (git-overleaf-git-test--commit-all repo "resolve")
      (should-error (git-overleaf--abort-pending-pull repo)
                    :type 'user-error)
      (should (git-overleaf--pending-state repo)))))

(ert-deftest git-overleaf-git-test-push-uploads-head-and-ignores-worktree ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "committed\n")
      (let ((head (git-overleaf-git-test--commit-all repo "local")))
        (git-overleaf-git-test--write-file repo "main.tex" "dirty\n")
        (git-overleaf-git-test--write-file repo "untracked.tex" "untracked\n")
        (git-overleaf-git-test--with-temp-dir remote-root
          (git-overleaf-git-test--write-file remote-root "main.tex" "base\n")
          (git-overleaf-git-test--without-remote-side-effects
            (git-overleaf--fresh-push
             repo remote-root (git-overleaf-git-test--remote-table))
            (should (equal (cadr (car sync-calls)) head))))
        (should (equal (git-overleaf--rev-parse repo "HEAD") head))
        (should (equal (git-overleaf-git-test--read-file repo "main.tex")
                       "dirty\n"))
        (should (file-exists-p (expand-file-name "untracked.tex" repo)))))))

(ert-deftest git-overleaf-git-test-interrupted-push-journal-resumes ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "target\n")
      (let ((target (git-overleaf-git-test--commit-all repo "target")))
        (git-overleaf-git-test--with-temp-dir remote-root
          (git-overleaf-git-test--write-file remote-root "main.tex" "base\n")
          (cl-letf (((symbol-function 'git-overleaf--sync-commit)
                     (lambda (&rest _args) (error "upload interrupted"))))
            (should-error
             (git-overleaf--fresh-push
              repo remote-root (git-overleaf-git-test--remote-table))))
          (let ((pending (git-overleaf--pending-state repo)))
            (should (eq (plist-get pending :action) 'push))
            (should (equal (plist-get pending :target-commit) target)))
          (git-overleaf-git-test--write-file remote-root "main.tex" "target\n")
          (git-overleaf-git-test--without-remote-side-effects
            (git-overleaf--resume-pending-push
             repo (git-overleaf--pending-state repo) remote-root
             (git-overleaf-git-test--remote-table)))
          (should-not (git-overleaf--pending-state repo)))))))

(ert-deftest git-overleaf-git-test-interrupted-push-detects-independent-change ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (let ((base (git-overleaf-git-test--base-commit repo "base\n")))
        (git-overleaf-git-test--write-file repo "main.tex" "target\n")
        (let ((target (git-overleaf-git-test--commit-all repo "target")))
          (git-overleaf--set-pending-push-state repo base target)
          (git-overleaf-git-test--with-temp-dir remote-root
            (git-overleaf-git-test--write-file remote-root "main.tex" "external\n")
            (should-error
             (git-overleaf--resume-pending-push
              repo (git-overleaf--pending-state repo) remote-root
              (git-overleaf-git-test--remote-table))
             :type 'user-error)
            (should (git-overleaf--pending-state repo))))))))

(ert-deftest git-overleaf-git-test-pull-reconciles-pending-push ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (let ((base (git-overleaf-git-test--base-commit repo "base\n")))
        (git-overleaf-git-test--write-file repo "local.tex" "local\n")
        (let ((target (git-overleaf-git-test--commit-all repo "local")))
          (git-overleaf--set-pending-push-state repo base target)
          (git-overleaf-git-test--with-temp-dir remote-root
            (git-overleaf-git-test--write-file remote-root "main.tex" "base\n")
            (git-overleaf-git-test--write-file remote-root "remote.tex" "remote\n")
            (should (eq (git-overleaf--pull-with-remote-state repo remote-root)
                        'merged))
            (should-not (git-overleaf--pending-state repo))
            (should (equal (git-overleaf-git-test--read-file
                            repo "local.tex")
                           "local\n"))
            (should (equal (git-overleaf-git-test--read-file
                            repo "remote.tex")
                           "remote\n"))))))))

(ert-deftest git-overleaf-git-test-status-data-is-cached-and-actionable ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (let ((status (git-overleaf--status-data repo)))
        (should (eq (plist-get status :state) 'in-sync))
        (should-not (plist-get status :worktree))
        (should (equal (plist-get status :recommendation)
                       "No synchronization needed")))
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (git-overleaf-git-test--commit-all repo "local")
      (git-overleaf-git-test--write-file repo "untracked.tex" "dirty\n")
      (let ((status (git-overleaf--status-data repo)))
        (should (eq (plist-get status :state) 'remote-matches-base))
        (should (equal (plist-get status :worktree) '(unstaged)))
        (should (equal (plist-get status :recommendation)
                       "Run git-overleaf-push"))))))

(ert-deftest git-overleaf-git-test-reset-hard-replaces-tracked-worktree ()
  (let ((git-overleaf-log-echo nil)
        (git-overleaf-local-backups-enabled t))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local\n")
      (git-overleaf-git-test--write-file repo "local-only.tex" "local\n")
      (let ((local-head
             (git-overleaf-git-test--commit-all repo "local commit")))
        (git-overleaf-git-test--write-file repo "main.tex" "dirty\n")
        (git-overleaf-git-test--write-file repo "untracked.tex" "preserve\n")
        (git-overleaf--set-pending-pull-state repo local-head)
        (git-overleaf-git-test--with-temp-dir remote-root
          (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
          (let ((remote-commit
                 (git-overleaf--record-remote-snapshot repo remote-root)))
            (git-overleaf--reset-to-remote repo 'hard)
            (should (equal (git-overleaf--rev-parse repo "HEAD")
                           remote-commit))
            (should (equal (git-overleaf-git-test--read-file
                            repo
                            "main.tex")
                           "remote\n"))
            (should-not (file-exists-p
                         (expand-file-name "local-only.tex" repo)))
            (should (equal (git-overleaf-git-test--read-file
                            repo "untracked.tex")
                           "preserve\n"))
            (should (equal (git-overleaf--rev-parse
                            repo
                            (git-overleaf--base-ref repo))
                           remote-commit))
            (should (equal (git-overleaf--rev-parse
                            repo
                            (git-overleaf--remote-ref repo))
                           remote-commit))
            (should-not (git-overleaf--pending-state repo))
            (let ((backup-commits
                   (git-overleaf-git-test--git
                    repo
                    "for-each-ref"
                    "--format=%(objectname)"
                    "refs/git-overleaf/backups")))
              (should (string-match-p (regexp-quote local-head)
                                      backup-commits)))))))))

(ert-deftest git-overleaf-git-test-reset-hard-preserves-ignored-files ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo ".gitignore" "secret.txt\n")
      (git-overleaf-git-test--commit-all repo "ignore secret")
      (git-overleaf-git-test--write-file repo "secret.txt" "preserve\n")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (git-overleaf--record-remote-snapshot repo remote-root)
        (git-overleaf--reset-to-remote repo 'hard)
        (should (equal (git-overleaf-git-test--read-file
                        repo
                        "secret.txt")
                       "preserve\n"))))))

(ert-deftest git-overleaf-git-test-reset-mixed-preserves-worktree-content ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--write-file repo "main.tex" "local commit\n")
      (git-overleaf-git-test--commit-all repo "local")
      (git-overleaf-git-test--write-file repo "main.tex" "working copy\n")
      (git-overleaf-git-test--with-temp-dir remote-root
        (git-overleaf-git-test--write-file remote-root "main.tex" "remote\n")
        (let ((remote (git-overleaf--record-remote-snapshot repo remote-root)))
          (git-overleaf--reset-to-remote repo 'mixed)
          (should (equal (git-overleaf--rev-parse repo "HEAD") remote))
          (should (equal (git-overleaf-git-test--read-file repo "main.tex")
                         "working copy\n"))
          (should (git-overleaf--repo-status-unstaged
                   (git-overleaf--read-repo-status repo))))))))

(ert-deftest git-overleaf-git-test-working-tree-error-branches ()
  (let ((git-overleaf-log-echo nil))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--write-file repo "base.tex" "base\n")
      (git-overleaf-git-test--commit-all repo "base")
      (should-error (git-overleaf--require-managed-repo repo)
                    :type 'user-error))
    (git-overleaf-git-test--with-repo repo
      (git-overleaf-git-test--base-commit repo "base\n")
      (git-overleaf-git-test--git repo "checkout" "--detach" "HEAD")
      (should-error (git-overleaf--current-branch repo)
                    :type 'user-error))))

;;; git-overleaf-git-test.el ends here
