;;; my-test-unit.el --- パスヘルパーの回帰テスト  -*- lexical-binding: t; -*-
;;; Commentary:
;; 保存先の指定と、旧配置からの移行でデータが失われないことを検証する。

;;; Code:

(require 'ert)

;;; バッチ処理中の GC
(ert-deftest my-test-unit-batch-gc-remains-active ()
  "起動フックを実行しない batch でも、破棄した作業データを GC で回収する。"
  :tags '(:unit)
  (should noninteractive)
  ;; ヒープ全体に対する割合の条件を外し、起動時に閾値を抑制したままの
  ;; 退行を検出する。割り当ては有限にして、失敗時にもメモリを使い切らない。
  (let ((gc-cons-percentage 0.0))
    (garbage-collect)
    (let ((before gcs-done)
          (count 0))
      (dotimes (_ 64)
        (setq count (+ count (length (make-list 8192 nil)))))
      (should (= count (* 64 8192)))
      (should (> gcs-done before)))))

;;; パスヘルパー
(defconst my-test-unit--path-cases
  '((my-set-emacs "" ("single.el") "single.el"
                  ("nested/" "multiple.el") "nested/multiple.el")
    (my-set-loads "loads/" ("single.el") "loads/single.el"
                  ("nested/" "multiple.el") "loads/nested/multiple.el")
    (my-set-custom "custom/" ("single.el") "custom/single.el"
                   ("nested/" "multiple.el") "custom/nested/multiple.el")
    (my-set-history "var/state/" ("single.el") "var/state/single.el"
                    ("nested/" "multiple.el") "var/state/nested/multiple.el")
    (my-set-backup "var/backup/" ("single.el") "var/backup/single.el"
                   ("nested/" "multiple.el") "var/backup/nested/multiple.el")
    (my-set-cache "var/cache/" ("one") "var/cache/one"
                  ("nested/" "two") "var/cache/nested/two")
    (my-set-temp "var/tmp/" ("one") "var/tmp/one"
                 ("nested/" "two") "var/tmp/nested/two")
    (my-set-db "var/state/database/" ("single.el") "var/state/database/single.el"
               ("nested/" "multiple.el") "var/state/database/nested/multiple.el")
    (my-set-straight "loads/straight/" ("single.el") "loads/straight/single.el"
                     ("nested/" "multiple.el") "loads/straight/nested/multiple.el")
    (my-set-package "var/packages/" ("single.el") "var/packages/single.el"
                    ("nested/" "multiple.el") "var/packages/nested/multiple.el"))
  "パスヘルパー、基底パス、引数、期待相対パスの一覧。")

(ert-deftest my-test-unit-path-helpers ()
  :tags '(:unit)
  (dolist (test-case my-test-unit--path-cases)
    (pcase-let ((`(,helper ,base ,single-args ,single-path
                           ,multiple-args ,multiple-path)
                 test-case))
      (should (equal (apply helper single-args)
                     (expand-file-name single-path user-emacs-directory)))
      (should (equal (apply helper multiple-args)
                     (expand-file-name multiple-path user-emacs-directory)))
      (should (equal (funcall helper)
                     (directory-file-name
                      (expand-file-name base user-emacs-directory)))))))

;;; バックアップディレクトリ
(ert-deftest my-test-unit-backup-directory-exists ()
  "auto-save の保存先は early-init.el が事前作成する (transforms は作成しない)."
  :tags '(:unit)
  (should (file-directory-p my-backup-dir)))

(ert-deftest my-test-unit-draft-recovery ()
  "ファイルのない下書きも recover-session が組み立てる名前で見つかる。"
  :tags '(:unit)
  (dolist (name (list "draft" (make-string 80 ?日)))
    (with-temp-buffer
      (rename-buffer name t)
      (setq default-directory my-temp-dir)
      (let* ((auto (make-auto-save-file-name))
             (buffer-file-name (my-set-backup (substring (file-name-nondirectory auto) 1 -1))))
        (should (file-in-directory-p auto my-backup-dir))
        (should (equal (make-auto-save-file-name) auto))))))

(ert-deftest my-test-unit-backup-encrypted-file ()
  "短縮後も暗号化ファイルのバックアップを Emacs が判別できる。"
  :tags '(:unit)
  (let ((file (my-set-temp "!sample.gpg")))
    (should (eq (find-file-name-handler (car (find-backup-file-name file))
                                        'insert-file-contents)
                'epa-file-handler))))

(ert-deftest my-test-unit-local-lock-names ()
  "長いパスや改行、区切りの前後の ! があっても別々の短いロック名を使う。"
  :tags '(:unit)
  (let* ((part (make-string 45 ?日))
         (dir (my-set-emacs part "/" part "\n/"))
         (a (make-lock-file-name (expand-file-name "a!/b.txt" dir)))
         (b (make-lock-file-name (expand-file-name "a/!b.txt" dir))))
    (should-not (equal a b))
    (should (equal (file-name-directory a) my-temp-dir))
    (should (<= (string-bytes (file-name-nondirectory a)) 255))
    (should remote-file-name-inhibit-locks)))

(ert-deftest my-test-unit-backup-distinct-paths ()
  "区切りの前後に ! があっても自動保存と世代バックアップを共有しない。"
  :tags '(:unit)
  (let ((version-control t) autosaves backups)
    (dolist (file (list (my-set-temp "a!/b.txt") (my-set-temp "a/!b.txt")))
      (let ((buffer-file-name file))
        (push (make-auto-save-file-name) autosaves)
        (push (car (find-backup-file-name file)) backups)))
    (dolist (names (list autosaves backups))
      (should-not (equal (car names) (cadr names))))
    ;; バッファ固有の別の保存先を指定した場合は、その設定を尊重する。
    (let ((buffer-file-name (my-set-temp "a!/b.txt"))
          (auto-save-file-name-transforms nil)
          (backup-directory-alist nil))
      (should (equal (make-auto-save-file-name) (my-set-temp "a!/#b.txt#")))
      (should (equal (make-backup-file-name buffer-file-name) (my-set-temp "a!/b.txt~"))))))

(ert-deftest my-test-unit-backup-long-paths ()
  "日本語の深いパスも保存でき、255 バイトに収まる自動保存名は維持する。"
  :tags '(:unit)
  (let ((buffer-file-name (concat "/" (make-string 252 ?a))))
    (should (equal (make-auto-save-file-name)
                   (my-set-backup "#!" (make-string 252 ?a) "#"))))
  (let* ((part (make-string 45 ?日))
         (buffer-file-name (my-set-temp part "/" part "/test.txt"))
         (version-control t)
         (auto (make-auto-save-file-name))
         (backup (car (find-backup-file-name buffer-file-name))))
    (should (auto-save-file-name-p (file-name-nondirectory auto)))
    (should (string-suffix-p ".~1~" backup))
    (dolist (name (list auto backup))
      (should (equal (file-name-directory name) my-backup-dir))
      (should (<= (string-bytes (file-name-nondirectory name)) 255))
      (write-region "本文" nil name nil 'silent)
      (should (equal (my-test-unit--read my-backup-dir (file-name-nondirectory name))
                     "本文")))))

(ert-deftest my-test-unit-auto-save-newline-in-directory ()
  "元のディレクトリ名に改行があっても自動保存先がずれない。"
  :tags '(:unit)
  (let* ((buffer-file-name (my-set-temp "a\nb/file.txt"))
         (auto (make-auto-save-file-name)))
    (should (equal (file-name-directory auto) my-backup-dir))
    (write-region "本文" nil auto nil 'silent)
    (should (equal (my-test-unit--read my-backup-dir (file-name-nondirectory auto))
                   "本文"))))

(ert-deftest my-test-unit-backup-compressed-file ()
  "短縮された世代バックアップも Emacs が展開して読める。"
  :tags '(:unit)
  (skip-unless (executable-find "gzip"))
  (let* ((file (my-set-temp "!sample.txt.gz"))
         (version-control t)
         (backup (car (find-backup-file-name file))))
    (with-temp-file file (insert "元の本文\n"))
    (copy-file file backup)
    (should (equal (file-newest-backup file) backup))
    (should (equal (my-test-unit--read my-backup-dir (file-name-nondirectory backup))
                   "元の本文\n"))))

(ert-deftest my-test-unit-compression-in-spaced-directory ()
  "一時ディレクトリの空白で圧縮の出力先が分割されず、本文を復元できる。"
  :tags '(:unit)
  (skip-unless (executable-find "gzip"))
  (let* ((root (make-temp-file "my-compression-" t))
         (temp (expand-file-name "tmp space/" root))
         (file (expand-file-name "sample.txt.gz" root))
         (body "日本語の本文\n"))
    (unwind-protect
        (with-temp-buffer
          (let ((status
                 (call-process
                  (expand-file-name invocation-name invocation-directory)
                  nil (current-buffer) nil "-Q" "--batch"
                  "--eval" (prin1-to-string
                            `(setq user-emacs-directory ,user-emacs-directory
                                   my-straight-base-dir-override ,straight-base-dir
                                   native-comp-jit-compilation nil
                                   my-temp-dir ,temp))
                  "-l" (my-set-emacs "early-init.el")
                  "--eval" (prin1-to-string
                            `(progn
                               (with-temp-file ,file (insert ,body))
                               (with-temp-buffer
                                 (insert-file-contents ,file)
                                 (unless (equal (buffer-string) ,body) (kill-emacs 2))))))))
            (ert-info ((buffer-string))
              (should (eql status 0))))
          (should-not (file-exists-p (expand-file-name "tmp" root)))
          (should (zerop (call-process "gzip" nil nil nil "-t" file))))
      (delete-directory root t))))

;;; 初回起動
(ert-deftest my-test-unit-straight-installer-response ()
  "初回取得が成功したときだけ評価し、エラー時にも応答バッファを残さない。"
  :tags '(:unit)
  (dolist (status '(503 nil 200))
    (let ((my-straight-dir (my-set-temp "empty-straight/"))
          response evaluated)
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (&rest _)
                   (when status
                     (setq response (generate-new-buffer " *installer*"))
                     (with-current-buffer response
                       (setq-local url-http-response-status status))
                     response)))
                ((symbol-function 'eval-print-last-sexp)
                 (lambda ()
                   (setq evaluated t)
                   (my-test-unit--write my-straight-dir "repos/straight.el/bootstrap.el" ""))))
        (if (eq status 200)
            (load (my-set-emacs "early-init.el") nil t)
          (should-error (load (my-set-emacs "early-init.el") nil t)))
        (should (eq evaluated (eq status 200)))
        (should-not (buffer-live-p response))))))

;;; load-path キャッシュ
;; load-path-filter-cache-directory-files は regexp-opt を呼ぶ。regexp-opt を preload
;; するのは X 対応ビルドだけで、端末専用ビルド (CI の Emacs など) では autoload の load が
;; フィルタを再び呼び無限再帰になる。手元の GUI 対応ビルドでは再現しないため、
;; regexp-opt を autoload へ戻した子プロセスで early-init.el の該当箇所までを評価する。
(ert-deftest my-test-unit-load-path-filter-without-preloaded-regexp-opt ()
  :tags '(:unit)
  (let* ((early-init (expand-file-name "early-init.el" user-emacs-directory))
         (driver
          `(progn
             (setq native-comp-jit-compilation nil
                   user-emacs-directory ,user-emacs-directory)
             (setq features (delq 'regexp-opt features))
             (dolist (fn '(regexp-opt regexp-opt-depth regexp-opt-charset))
               (fset fn (list 'autoload "regexp-opt")))
             (with-temp-buffer
               (insert-file-contents ,early-init)
               (let (form done)
                 (while (and (not done)
                             (setq form (ignore-errors (read (current-buffer)))))
                   (eval form t)
                   (setq done (and (eq (car-safe form) 'setq)
                                   (eq (nth 1 form) 'load-path-filter-function))))
                 (unless done (kill-emacs 3))))
             (require 'bytecomp)
             (kill-emacs (if (and load-path-filter-function (featurep 'bytecomp)) 0 4))))
         (status (call-process (expand-file-name invocation-name invocation-directory)
                               nil nil nil "-Q" "--batch"
                               "--eval" (prin1-to-string driver))))
    (should (eql status 0))))

(ert-deftest my-test-unit-load-path-cache-after-package-rebuild ()
  "同一セッションで再ビルドしたパッケージの追加ファイルを require できる。"
  :tags '(:unit)
  (let* ((root (make-temp-file "my-package-rebuild-" t))
         (package-dir "straight/repos/my-test-cache-fixture/")
         (driver
          `(progn
             ;; 子プロセスのビルド先とキャッシュも fixture の中へ隔離する。
             (setq straight-base-dir ,(file-name-as-directory root)
                   straight-recipe-repositories nil)
             (straight-use-package
              '(my-test-cache-fixture :type nil :inherit nil
                                     :local-repo "my-test-cache-fixture"
                                     :files ("*.el") :build (autoloads compile)))
             (require 'my-test-cache-fixture)
             ;; -Q の子 Emacs の標準保存先も、利用者の設定直下に戻らないこと。
             (unless (file-equal-p my-test-compiler-directory my-cache-dir)
               (error "バイトコンパイルの保存先がキャッシュ外です"))
             ;; 対話時のコマンド間と同様に確定し、再ビルドを同じ transaction の
             ;; 重複要求として省略させない。
             (straight--transaction-finalize)
             (with-temp-file
                 ,(expand-file-name (concat package-dir "my-test-cache-extra.el") root)
               (insert ";;; fixture -*- lexical-binding: t; -*-\n"
                       "(provide 'my-test-cache-extra)\n"))
             (straight-rebuild-package "my-test-cache-fixture")
             (unless (file-exists-p (straight--build-file
                                    "my-test-cache-fixture" "my-test-cache-extra.el"))
               (error "追加ファイルがビルドされていません"))
             (require 'my-test-cache-extra)
             (kill-emacs 0))))
    (unwind-protect
        (progn
          (my-test-unit--write
           root (concat package-dir "my-test-cache-fixture.el")
           (concat ";;; fixture -*- lexical-binding: t; -*-\n"
                   "(defconst my-test-compiler-directory (eval-when-compile user-emacs-directory))\n"
                   "(provide 'my-test-cache-fixture)\n"))
          (with-temp-buffer
            (let ((status
                   (call-process
                    (expand-file-name invocation-name invocation-directory)
                    nil (current-buffer) nil "-Q" "--batch"
                    "--eval" (prin1-to-string
                              `(setq user-emacs-directory ,user-emacs-directory
                                     my-straight-base-dir-override ,straight-base-dir
                                     native-comp-jit-compilation nil))
                    "-l" (expand-file-name "early-init.el" user-emacs-directory)
                    "--eval" (prin1-to-string driver))))
              (ert-info ((buffer-string))
                (should (eql status 0))))))
      (delete-directory root t))))

;;; 保存先の移行とデータ保全
(defun my-test-unit--write (root name content)
  "ROOT の NAME へ検査用の CONTENT を書く。"
  (let ((path (expand-file-name name root)))
    (make-directory (file-name-directory path) t)
    (with-temp-file path (insert content))))

(defun my-test-unit--read (root name)
  "ROOT の NAME の内容を返す。"
  (with-temp-buffer
    (insert-file-contents (expand-file-name name root))
    (buffer-string)))

(ert-deftest my-test-unit-runtime-migration-preserves-data ()
  "旧配置の履歴と導入物を分けて引き継ぎ、再実行しても内容を変えない。"
  :tags '(:unit)
  (let ((root (make-temp-file "my-storage-" t)))
    (unwind-protect
        (progn
          (dolist (entry '(("var/hist/history" . "history")
                           ("var/hist/irony/bin/server" . "server")
                           ("var/package/tree-sitter/c.so" . "grammar")
                           ("var/package/eln-cache/a.eln" . "compiled")
                           ("var/database/data" . "database")
                           ("var/backup/file" . "backup")
                           ("transient/values.el" . "values")
                           ("var/hist/transient/history.el" . "transient history")
                           ("projects" . "old projects")
                           ("projects.eld" . "projects")
                           ("ielm-history.eld" . "ielm")
                           ("eww-bookmarks" . "eww")
                           ("org-persist/index.dat" . "org")
                           ("url/cookies" . "cookies")
                           ("url/cache/page" . "cached page")
                           ("copilot-chat/chat.md" . "conversation")
                           (".cache/copilot/server" . "copilot")
                           ("eln-cache/old.eln" . "old compiled")
                           ("request/cookies" . "request cookies")
                           (".bench/now/result" . "benchmark")))
            (my-test-unit--write root (car entry) (cdr entry)))
          (my/runtime-migrate-layout root)
          (my/runtime-migrate-layout root)
          (dolist (entry '(("var/state/history" . "history")
                           ("var/packages/irony/bin/server" . "server")
                           ("var/packages/tree-sitter/c.so" . "grammar")
                           ("var/cache/eln-cache/a.eln" . "compiled")
                           ("var/state/database/data" . "database")
                           ("var/backup/file" . "backup")
                           ("var/state/transient/values.el" . "values")
                           ("var/state/transient/history.el" . "transient history")
                           ("var/state/projects" . "old projects")
                           ("var/state/projects.eld" . "projects")
                           ("var/state/ielm-history.eld" . "ielm")
                           ("var/state/eww-bookmarks" . "eww")
                           ("var/cache/org-persist/index.dat" . "org")
                           ("var/state/url/cookies" . "cookies")
                           ("var/cache/url/page" . "cached page")
                           ("var/state/copilot-chat/chat.md" . "conversation")
                           ("var/packages/copilot/server" . "copilot")
                           ("var/cache/legacy-eln-cache/old.eln" . "old compiled")
                           ("var/state/request/cookies" . "request cookies")
                           ("var/cache/bench/now/result" . "benchmark")))
            (should (equal (my-test-unit--read root (car entry)) (cdr entry))))
          (dolist (name '("var/hist" "var/package" ".cache" "eln-cache" ".bench"
                          "var/state/url/cache"))
            (should-not (file-exists-p (expand-file-name name root)))))
      (delete-directory root t))))

(ert-deftest my-test-unit-runtime-migration-literal-tilde ()
  "旧ディレクトリの「~」をホームに展開せず、その名前のまま移す。"
  :tags '(:unit)
  (let ((root (make-temp-file "my-storage-tilde-" t))
        (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (setenv "HOME" (expand-file-name "external" root))
          (my-test-unit--write root "external/keep" "keep")
          (my-test-unit--write root "var/hist/~" "old")
          (my-test-unit--write root "var/state/current" "new")
          (my/runtime-migrate-layout root)
          (should (equal (my-test-unit--read root "external/keep") "keep"))
          (should (equal (my-test-unit--read root "var/state/~") "old"))
          (should (equal (my-test-unit--read root "var/state/current") "new")))
      (delete-directory root t))))

(ert-deftest my-test-unit-runtime-migration-refuses-overwrite ()
  "移行先に同名ファイルがあれば両方を残す。衝突を解消すれば再開できる。"
  :tags '(:unit)
  (let ((root (make-temp-file "my-storage-conflict-" t)))
    (unwind-protect
        (progn
          (my-test-unit--write root "var/hist/history" "old")
          (my-test-unit--write root "var/state/history" "new")
          (should-error (my/runtime-migrate-layout root))
          (should (equal (my-test-unit--read root "var/hist/history") "old"))
          (should (equal (my-test-unit--read root "var/state/history") "new"))
          (rename-file (expand-file-name "var/state/history" root)
                       (expand-file-name "var/state/history.saved" root))
          (my/runtime-migrate-layout root)
          (should (equal (my-test-unit--read root "var/state/history") "old")))
      (delete-directory root t))))

(ert-deftest my-test-unit-runtime-migration-refuses-linked-entry ()
  "移行対象のリンクを勝手に付け替えたり、リンク先の内容を変更しない。"
  :tags '(:unit)
  (skip-unless (not (eq system-type 'windows-nt)))
  (let ((root (make-temp-file "my-storage-link-" t)))
    (unwind-protect
        (progn
          (my-test-unit--write root "external/history" "keep")
          (make-directory (expand-file-name "var" root))
          (make-symbolic-link "../external" (expand-file-name "var/hist" root))
          (should-error (my/runtime-migrate-layout root))
          (should (file-symlink-p (expand-file-name "var/hist" root)))
          (delete-file (expand-file-name "var/hist" root))
          (make-directory (expand-file-name "var/hist/sub" root) t)
          (make-symbolic-link "../../../external/history" (expand-file-name "var/hist/sub/link" root))
          (should-error (my/runtime-migrate-layout root))
          (should (file-symlink-p (expand-file-name "var/hist/sub/link" root)))
          (should (equal (my-test-unit--read root "external/history") "keep")))
      (delete-directory root t))))

(ert-deftest my-test-unit-runtime-migration-linked-parents ()
  "移行元と移行先の親にリンクがあれば参照先を変更しない。"
  :tags '(:unit)
  (skip-unless (not (eq system-type 'windows-nt)))
  (let ((root (make-temp-file "my-storage-parent-" t)))
    (unwind-protect
        (progn
          (my-test-unit--write root "external/url/cache/page" "keep")
          (make-directory (expand-file-name "var" root))
          (make-symbolic-link "../external" (expand-file-name "var/state" root))
          (my/runtime-migrate-layout root)
          (should (equal (my-test-unit--read root "external/url/cache/page") "keep"))
          (should-not (file-exists-p (expand-file-name "var/cache/url" root)))
          (my-test-unit--write root "projects.eld" "history")
          (should-error (my/runtime-migrate-layout root))
          (should (equal (my-test-unit--read root "projects.eld") "history"))
          (should-not (file-exists-p (expand-file-name "external/projects.eld" root))))
      (delete-directory root t))))

(ert-deftest my-test-unit-runtime-preserves-unrelated-cache ()
  "未知のキャッシュと .cache のリンク先は移動・削除しない。"
  :tags '(:unit)
  (skip-unless (not (eq system-type 'windows-nt)))
  (let ((root (make-temp-file "my-storage-cache-" t)))
    (unwind-protect
        (progn
          (my-test-unit--write root ".cache/unknown/data" "keep")
          (my/runtime-migrate-layout root)
          (should (equal (my-test-unit--read root ".cache/unknown/data") "keep"))
          (rename-file (expand-file-name ".cache" root) (expand-file-name "external" root))
          (my-test-unit--write root "external/copilot/server" "server")
          (make-symbolic-link "external" (expand-file-name ".cache" root))
          (my/runtime-migrate-layout root)
          (should (file-symlink-p (expand-file-name ".cache" root)))
          (should (equal (my-test-unit--read root "external/copilot/server") "server")))
      (delete-directory root t))))

(ert-deftest my-test-unit-runtime-default-destinations ()
  "初回ロード前から、標準機能の保存先と一時領域を var 配下へ指定する。"
  :tags '(:unit)
  (unless IS-WINDOWS
    (dolist (dir (list my-temp-dir my-backup-dir my-history-dir my-cache-dir))
      (should (zerop (logand (file-modes dir) #o077)))))
  (dolist (entry '((project-list-file . "var/state/projects.eld")
                   (url-configuration-directory . "var/state/url/")
                   (url-cache-directory . "var/cache/url/")
                   (transient-levels-file . "var/state/transient/levels.el")
                   (transient-values-file . "var/state/transient/values.el")
                   (transient-history-file . "var/state/transient/history.el")
                   (temporary-file-directory . "var/tmp/")))
    (should (equal (symbol-value (car entry))
                   (expand-file-name (cdr entry) user-emacs-directory))))
  (let ((file (make-temp-file "my-storage-probe-")))
    (unwind-protect
        (should (file-in-directory-p file (expand-file-name "var/tmp" user-emacs-directory)))
      (delete-file file))))

(provide 'my-test-unit)
;;; my-test-unit.el ends here
