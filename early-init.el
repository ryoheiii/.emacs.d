;;; early-init.el --- Emacs の起動前設定  -*- lexical-binding: t; -*-
;;; Commentary:
;; init.el より前に、保存先・個人設定・パッケージ基盤を準備する。
;; 起動中だけ抑える GC とファイルハンドラは、対応する起動フックで復元する。

;;; Code:

;;; 起動時の GC 抑制
;; 対話起動中は GC を抑制し、emacs-startup-hook で適正値に復元（00-core.el）。
;; batch はそのフックに到達せずコンパイルや検査を続けるため、既存の閾値を保つ。
(unless noninteractive
  (setq gc-cons-threshold most-positive-fixnum))

;;; file-name-handler 最適化
;; init 読み込み中はハンドラを無効化し、引数のファイルを開く前に復元する
;; (バッチ実行では復元フックが発火しないため対話起動に限定する)
(defvar my/saved-file-name-handler-alist nil)
(defun my/restore-file-name-handlers ()
  "init 中に追加されたものも含めてハンドラを一度だけ復元する。"
  (setq file-name-handler-alist
        (delete-dups (append file-name-handler-alist
                             my/saved-file-name-handler-alist)))
  (remove-hook 'after-init-hook #'my/restore-file-name-handlers))
(unless noninteractive
  (setq my/saved-file-name-handler-alist file-name-handler-alist
        file-name-handler-alist nil)
  (add-hook 'after-init-hook #'my/restore-file-name-handlers -90))

;;; 定数
;;;; OS判定用定数
(defconst IS-MAC (eq system-type 'darwin))
(defconst IS-LINUX (memq system-type '(gnu gnu/linux gnu/kfreebsd berkeley-unix)))
(defconst IS-WINDOWS (memq system-type '(cygwin windows-nt ms-dos)))

;;; 自動生成ファイル関連制御
;;;; Emacs の各種ディレクトリとファイルパスの設定
(defvar my-emacs-dir    (expand-file-name user-emacs-directory))

(defvar my-loads-dir    (expand-file-name "loads/"    my-emacs-dir))
(defvar my-straight-dir (expand-file-name "straight/" my-loads-dir))

(defvar my-custom-dir   (expand-file-name "custom/"   my-emacs-dir))

(defvar my-var-dir      (expand-file-name "var/"      my-emacs-dir))
(defvar my-history-dir  (expand-file-name "state/"    my-var-dir))
(defvar my-backup-dir   (expand-file-name "backup/"   my-var-dir))
(defvar my-package-dir  (expand-file-name "packages/" my-var-dir))
(defvar my-cache-dir    (expand-file-name "cache/"    my-var-dir))
(defvar my-temp-dir     (expand-file-name "tmp/"      my-var-dir))
(defvar my-db-dir       (expand-file-name "database/" my-history-dir))

;;;; パス設定ヘルパ関数
(defun my-set-emacs (&rest args) (expand-file-name (apply 'concat args) my-emacs-dir))

(defun my-set-loads (&rest args) (expand-file-name (apply 'concat args) my-loads-dir))
(defun my-set-straight (&rest args) (expand-file-name (apply 'concat args) my-straight-dir))

(defun my-set-custom (&rest args) (expand-file-name (apply 'concat args) my-custom-dir))

(defun my-set-history (&rest args) (expand-file-name (apply 'concat args) my-history-dir))
(defun my-set-backup (&rest args) (expand-file-name (apply 'concat args) my-backup-dir))
(defun my-set-package (&rest args) (expand-file-name (apply 'concat args) my-package-dir))
(defun my-set-cache (&rest args) (expand-file-name (apply 'concat args) my-cache-dir))
(defun my-set-temp (&rest args) (expand-file-name (apply 'concat args) my-temp-dir))
(defun my-set-db (&rest args) (expand-file-name (apply 'concat args) my-db-dir))

;;;; eln-cache の保存先を変更
;; native-comp 無効ビルドでは `native-comp-eln-load-path' 自体が無く、
;; `startup-redirect-eln-cache' が void-variable になるため変数の有無で判定する
;; （`my-test-audit-non-native-early-init' が固定する）。
(when (boundp 'native-comp-eln-load-path)
  (startup-redirect-eln-cache (my-set-cache "eln-cache/")))

;;;; 旧配置の移行と保存先の準備
;; init.el より前なので、load-path に依存せず補助ライブラリを読む。
(load (my-set-loads "site-elisp/my-runtime.el") nil t)
;; 新規ディレクトリだけ所有者専用にし、既存の権限やリンク先は変更しない。
(with-file-modes #o700
  (my/runtime-migrate-layout my-emacs-dir)
  (dolist (directory (list my-history-dir my-cache-dir my-package-dir my-temp-dir))
    (make-directory directory t)))
;; Emacs 内で作る一時ファイル。外部ツールの TMPDIR は変更しない。
(setq temporary-file-directory (file-name-as-directory my-temp-dir))
;; 同じ環境の Emacs 間で編集競合を検出する。深いパスも短いロック名にする。
(setq lock-file-name-transforms
      `((,(rx bos (* anything) eos) ,(replace-quote my-temp-dir) sha256))
      remote-file-name-inhibit-locks t)

;; jka-compr はシェル経由のとき一時ファイル名を引用せずにリダイレクトする。
;; 空白などの引用が必要な保存先だけ、圧縮コマンドを直接実行する。
(defvar jka-compr-temp-name-template)
(defvar jka-compr-use-shell)
(with-eval-after-load 'jka-compr
  (when (and (bound-and-true-p jka-compr-use-shell)
             (bound-and-true-p jka-compr-temp-name-template)
             (not (equal jka-compr-temp-name-template
                         (shell-quote-argument jka-compr-temp-name-template))))
    (setq jka-compr-use-shell nil)))

;;;; 履歴とキャッシュの保存先
;; 31.1 より前の projects が残っていれば、その履歴を引き続き使う。
(setq project-list-file
      (if (and (file-exists-p (my-set-history "projects"))
               (not (file-exists-p (my-set-history "projects.eld"))))
          (my-set-history "projects")
        (my-set-history "projects.eld")))
(setq url-configuration-directory (my-set-history "url/")
      url-cache-directory (my-set-cache "url/")
      eww-bookmarks-directory my-history-dir
      ielm-history-file-name (my-set-history "ielm-history.eld"))
;; 既存の ID 一覧には、一覧ファイルを基準とした相対パスがあり得る。
(setq org-id-locations-file
      (let ((old (my-set-emacs ".org-id-locations")))
        (if (file-exists-p old) old (my-set-history ".org-id-locations"))))
;; -Q で Org が用意した終了時削除対象の一時ディレクトリは上書きしない。
(defvar org-persist-directory (my-set-cache "org-persist/"))

;;;; システムのゴミ箱ディレクトリ
(setq trash-directory (my-set-history "trash/"))

;;;; カスタムファイル設定
;; 既定では有効にし、個人設定で上書きできるようにする。
(dolist (command '(narrow-to-region upcase-region downcase-region))
  (put command 'disabled nil))
(setq custom-file (my-set-custom "custom.el"))
(load custom-file 'noerror)

(defun my/save-personal-settings (original &rest args)
  "コマンドの有効・無効も個人設定に保存し、新規ファイルは所有者専用にする。"
  (let ((user-init-file (or custom-file user-init-file)))
    (with-file-modes #o700 (apply original args))))
(advice-add 'en/disable-command :around #'my/save-personal-settings)
(advice-add 'custom-save-all :around #'my/save-personal-settings)

;;;; バックアップ設定
;; 個人設定で変更した保存先も、自動保存の初回から利用できるようにする。
(with-file-modes #o700 (make-directory my-backup-dir t))
(add-to-list 'backup-directory-alist (cons "." my-backup-dir))
;; 元のパスは改行を含めて置換し、保存先のバックスラッシュは文字通りに扱う。
(setq auto-save-file-name-transforms
      ;; recover-session が下書きの #名前#乱数# から作る仮のパスは再変換しない。
      `((,(rx bos (literal my-backup-dir) (* (not "/")) "#" (+ alnum) eos) "\\&" nil)
        (,(rx bos (* anything) eos) ,(replace-quote my-backup-dir) t)))

(defun my/file-name-hash (file)
  "バックアップや Undo 履歴の短縮名を FILE の絶対パスから作る。"
  (secure-hash 'sha256 (encode-coding-string (expand-file-name file) 'utf-8-unix)))

;; Emacs は / を !、! を !! に変換するため、a!/b と a/!b が同じ名前になる。
;; 衝突する場合と長すぎる場合だけ元のパスから短い名前を作り、通常の復旧名を保つ。
(defun my/backup-short-name (file name limit)
  (when (and file name (equal (file-name-directory name) my-backup-dir)
             (or (> (string-bytes (file-name-nondirectory name)) limit)
                 (string-match-p "!/\\|/!" file)))
    (my/file-name-hash file)))

(defun my/auto-save-name (original)
  ;; 未訪問バッファでは Emacs が変換規則を使わず、作業先に一時ファイルを作る。
  (if buffer-file-name
      (let ((name (funcall original)))
        (if-let* ((short (my/backup-short-name buffer-file-name name 255)))
            (my-set-backup "#" short "#")
          name))
    (let ((default-directory my-backup-dir))
      (condition-case nil
          (funcall original)
        ;; 日本語などの符号化後に名前が長すぎるときは短いバッファ名で再試行する。
        (file-error (with-temp-buffer (funcall original)))))))
(advice-add 'make-auto-save-file-name :around #'my/auto-save-name)

;; 世代付き・世代なしに共通の名前を決める段階で、末尾の .~番号~ 用に 15 バイト残す。
(defun my/backup-base-name (original file)
  (let ((name (funcall original file)))
    (if-let* ((short (my/backup-short-name file name 240)))
        ;; 圧縮・暗号化データを再び開くときの形式判定に拡張子を残す。
        (my-set-backup short
                       (when (memq (find-file-name-handler name 'insert-file-contents)
                                   '(jka-compr-handler epa-file-handler))
                         (file-name-extension name t)))
      name)))
(advice-add 'make-backup-file-name-1 :around #'my/backup-base-name)

;;;; オートセーブリスト
(setq auto-save-list-file-prefix (my-set-history "auto-save-list/.saves-" user-full-name))

;;;; ブックマーク設定
(setq bookmark-default-file (my-set-history "bookmark-" user-full-name))

;;;; TRAMP 設定
(setq tramp-persistency-file-name (my-set-history "tramp-" user-full-name))

;;;; Transient の履歴・設定値・表示レベル
(setq transient-history-file (my-set-history "transient/history.el")
      transient-values-file (my-set-history "transient/values.el")
      transient-levels-file (my-set-history "transient/levels.el"))

;;;; yasnippet のデフォルト snippets/ ディレクトリ生成を防止
;; straight.el のビルド過程で yasnippet がロードされる前に設定する必要がある
;; （use-package の :init では間に合わない — :straight が先に処理されるため）
(setq yas-snippet-dirs (list (my-set-custom "snippets")))

;;; 起動時の UI 最適化
(setq frame-inhibit-implied-resize t) ; フレームの暗黙リサイズを抑制
(setq inhibit-compacting-font-caches t) ; フォントキャッシュの圧縮を抑制
(setq use-file-dialog nil)           ; ファイル選択ウィンドウを使用しない
(setq inhibit-startup-buffer-menu t) ; バッファメニューの使用を抑制
;; フレーム生成前にパラメータで UI 要素を無効化する
;; (モード関数の呼び出しより速く、daemon 起動でも GUI クライアントに正しく効く)
(push '(menu-bar-lines . 0) default-frame-alist)          ; メニューバーを消す
(push '(tool-bar-lines . 0) default-frame-alist)          ; ツールバーを消す
(push '(vertical-scroll-bars . nil) default-frame-alist)  ; スクロールバー非表示
;; モード変数も同期し、M-x での再有効化を 1 回のトグルで済むようにする
(setq menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)
(blink-cursor-mode 0)                ; カーソルの点滅を止める

;;; パッケージ管理
;;;; load-path 走査結果のキャッシュ (Emacs 31.1)
;; load/require のたびに load-path の全ディレクトリ (straight の build/ 配下と組み込み) を
;; 拡張子ごとに探索する処理を、ディレクトリ単位のファイル一覧キャッシュで絞り込む。
;; 通常のロードでは一覧を再利用し、straight のビルド前後だけ無効化する。
;; 既存のディレクトリに増えたファイルも、再起動せずに読み込めるようにする。
;; フィルタ自身が regexp-opt を呼ぶが、regexp-opt を preload するのは X 対応ビルドだけ。
;; 端末専用ビルドでは autoload の load がフィルタを再び呼んで無限再帰になるため、先に読み込む。
(require 'regexp-opt)
(setq load-path-filter-function #'load-path-filter-cache-directory-files)

(defun my/reset-load-path-filter-cache (&rest _)
  "パッケージのビルド前後に、古いファイル一覧のキャッシュを捨てる。"
  (setq load-path-filter--cache nil))
(add-hook 'straight-use-package-pre-build-functions #'my/reset-load-path-filter-cache)
(add-hook 'straight-use-package-post-build-functions #'my/reset-load-path-filter-cache)

(defun my/straight-compile-in-cache (compile recipe)
  "早期設定を読まない straight のバイトコンパイル用子 Emacs の保存先を隔離する。"
  ;; 子は -Q で起動するため、親の eln-cache の変更を引き継がない。
  (cl-letf* ((spawn (symbol-function 'call-process))
             ((symbol-function 'call-process)
              (lambda (program in out display &rest args)
                (when (equal program (concat invocation-directory invocation-name))
                  (push (concat "--init-directory=" my-cache-dir) args))
                (apply spawn program in out display args))))
    (funcall compile recipe)))
(advice-add 'straight--build-compile :around #'my/straight-compile-in-cache)

;;;; 'straight.el' の設定
;; ベースディレクトリの指定
;; テストハーネスは my-straight-base-dir-override で実体の loads/ を指定する
;; (一時テストルート経由のビルドで実キャッシュに dangling symlink を作らないため)
(setq straight-base-dir (or (bound-and-true-p my-straight-base-dir-override)
                            (my-set-loads "")))
;; 'package.el' を無効化
(setq package-enable-at-startup nil)
;; パッケージ変更検出を保存時フックへ切り替える
;; 既定値 (find-at-startup find-when-checking only-once) は起動経路で find(1) を発行し、
;; loads/straight/repos 配下を同期走査するため、リポジトリ規模に比例して入力がブロックされる
;; (実測: 26,170 ファイル / 1.9 GB を 0.43〜1.94 秒。コールドキャッシュではさらに伸びる)。
;; check-on-save は before-save-hook で変更を記録する方式で、straight.el が Windows で使う既定でもある。
;; find-when-checking は残すため、M-x straight-check-all による手動の全走査は従来どおり使える。
;; bootstrap.el が本変数を見て straight-live-modifications-mode を切り替えるので、
;; 必ず bootstrap のロードより前に設定する。
(setq straight-check-for-modifications '(check-on-save find-when-checking only-once))
;; 文法だけを導入するバッチ処理は straight.el の取得・起動を必要としない。
(defvar bootstrap-version)
(unless (and noninteractive (bound-and-true-p my/treesit-setup-only))
  (let ((bootstrap-file (my-set-straight "repos/straight.el/bootstrap.el"))
        (bootstrap-version 7))
    (unless (file-exists-p bootstrap-file)
      (let ((response
             (url-retrieve-synchronously
              "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
              'silent 'inhibit-cookies 60)))
        (unless (buffer-live-p response)
          (error "straight.el のインストーラーを取得できませんでした"))
        (unwind-protect
            (with-current-buffer response
              ;; HTTP エラー時も本文を含むバッファが返る。
              (unless (eq (bound-and-true-p url-http-response-status) 200)
                (error "straight.el の取得に失敗しました (HTTP %s)"
                       (or (bound-and-true-p url-http-response-status) "不明")))
              (goto-char (point-max))
              (eval-print-last-sexp))
          (kill-buffer response))))
    (load bootstrap-file nil 'nomessage)))

(provide 'early-init)
;;; early-init.el ends here
