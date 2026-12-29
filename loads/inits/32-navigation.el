;;; 32-navigation.el --- ナビゲーションと検索の設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; ナビゲーション、検索、スペルチェック関連パッケージの設定

;;; Code:

;; 遅延ロード先とプラットフォーム固有定義をコンパイラへ伝える。
(declare-function neo-global--window-exists-p "neotree")
(declare-function migemo-init "migemo")
(defvar orderless-matching-styles)

;; project-root は autoload されないため、コンパイラ警告のみ declare で抑える
;; (実行時は project-current の autoload が project.el をロードする)
(declare-function project-root "project" (project))

;;; ナビゲーションと検索関連
;;;; Popwin - ポップアップウィンドウの管理
(use-package popwin
  :straight t
  :defer 0.5
  :custom
  (popwin:popup-window-position 'bottom) ;; ポップアップの位置を下部に設定
  :config
  (popwin-mode 1))

;;;; Migemo - ローマ字入力で日本語を検索
(use-package migemo
  :straight t
  :if (executable-find "cmigemo")
  :defer 1
  :custom
  (migemo-command "cmigemo")
  (migemo-dictionary "/usr/share/cmigemo/utf-8/migemo-dict")
  (migemo-options '("-q" "--emacs"))
  (migemo-user-dictionary nil)
  (migemo-regex-dictionary nil)
  (migemo-coding-system 'utf-8-unix)
  :config
  ;; 99-private.el で変更できるよう、遅延ロード時に実際の辞書を確認する。
  (when (and (stringp migemo-dictionary)
             (file-regular-p migemo-dictionary)
             (file-readable-p migemo-dictionary))
    (migemo-init)
    (with-eval-after-load 'orderless
      (add-to-list 'orderless-matching-styles 'orderless-migemo))))

;;;; Neotree - ファイルツリー表示とナビゲーション
(use-package neotree
  :straight t
  :bind ("<f8>" . my/neotree-project-toggle)
  :custom
  (neo-theme 'ascii)              ;; アイコンを ASCII にする
  (neo-smart-open t)              ;; カレントディレクトリを自動的に開く
  (neo-autorefresh t)             ;; 自動更新を有効化
  (neo-window-width 35)           ;; ウィンドウ幅を 35 に設定
  :config
  ;; プロジェクトルートまたは現在ファイルの位置で開くトグル
  (defun my/neotree-project-toggle ()
    "プロジェクトルートまたは現在のファイル位置で NeoTree の表示を切り替える。"
    (interactive)
    (if (neo-global--window-exists-p)
        (neotree-hide)
      (let ((project-dir (when-let* ((proj (project-current)))
                           (project-root proj)))
            (file-name (buffer-file-name (buffer-base-buffer))))
        (neotree-show)
        (when project-dir (neotree-dir project-dir))
        (when file-name   (neotree-find file-name))))))

;;;; Imenu List - バッファ内のシンボルリスト表示
(use-package imenu-list
  :straight t
  :bind ("C-c i" . imenu-list-smart-toggle)
  :custom
  (imenu-list-focus-after-activation t)) ; 開いたら自動でフォーカスを移動

;;;; Breadcrumb - header-line に imenu のパスとプロジェクト内パスを表示
;; C/C++ の読解用に 4 モードへ限定して有効化し、他モードの既定の見た目 (header-line
;; なし) は変えない。which-function-mode (モードライン) は維持する。
;; 表示は文字と face だけで tty でも動く。更新は編集後 breadcrumb-idle-time (1 秒) の
;; idle timer で imenu を再走査する方式 (post-command-hook / jit-lock は使わない)。
;; breadcrumb.el の bc-idle-time は read-symbol-shorthands により breadcrumb-idle-time になる。
;; eglot 管理下では入力で更新を中断し、直前のパスを保持する。
;; eglot-imenu が範囲付きの index を返すため正確なパス
;; (namespace > Class > method) になる。ts モードだけの treesit-simple-imenu は
;; 位置しか持たないため「point 以前の最後のリーフ」になり、カテゴリ名 (Function など)
;; も先頭に出る。cc-mode は正規表現の imenu。
;;
;; 依存の project は Emacs 組み込み版が要件 (0.9.8) を満たす。gnu-elpa-mirror に
;; レシピがあるため、固定しないと emacs-straight/project がクローンされて組み込み版を
;; load-path 上で覆い隠す (35-copilot.el の org / jsonrpc と同じ対処。docs/packages.md
;; の表を参照)。
(straight-override-recipe '(project :type built-in))

(use-package breadcrumb
  :straight t
  :commands breadcrumb-local-mode
  :preface
  (declare-function my/breadcrumb-build-plain-cache "my-breadcrumb" (index-alist position))
  (defcustom my/breadcrumb-max-buffer-size (* 10 1024 1024)
    "breadcrumb を自動表示するバッファの文字数上限。nil なら無制限。
上限以上では header-line の関数階層とパスの自動表示を止める。
手動の Imenu・C-c i・タグ検索と、手動で有効化した breadcrumb は制限しない。"
    :type '(choice (const :tag "無制限" nil) natnum)
    :group 'breadcrumb)
  (defvar breadcrumb--idle-timer)
  (defvar-local my/breadcrumb-auto-enabled nil
    "設定フックが breadcrumb を自動有効化した場合に non-nil。")
  (defvar my/breadcrumb--automatic-toggle nil
    "設定による切替と利用者の明示的な切替を区別する。")
  (defun my/breadcrumb-manual-toggle ()
    "明示的な切替後は、自動表示のサイズ制限を適用しない。"
    (unless my/breadcrumb--automatic-toggle
      (setq my/breadcrumb-auto-enabled nil)
      (remove-hook 'after-change-functions #'my/breadcrumb-stop-if-large t)))
  (defun my/breadcrumb-stop-if-large (&rest _)
    "自動有効化したバッファが上限へ達したら、更新と予約済み走査を止める。"
    ;; 文字数の取得だけで判定し、編集のたびに行数や本文を走査しない。
    (when (and my/breadcrumb-auto-enabled my/breadcrumb-max-buffer-size
               (>= (buffer-size) my/breadcrumb-max-buffer-size))
      (setq my/breadcrumb-auto-enabled nil)
      (remove-hook 'after-change-functions #'my/breadcrumb-stop-if-large t)
      (when (timerp breadcrumb--idle-timer)
        (cancel-timer breadcrumb--idle-timer)
        (setq breadcrumb--idle-timer nil))
      (let ((my/breadcrumb--automatic-toggle t))
        (breadcrumb-local-mode -1))))
  (defun my/breadcrumb-cc-setup ()
    "巨大な C/C++ バッファの非必須 Imenu 全走査を自動で始めない。"
    (when (or (null my/breadcrumb-max-buffer-size)
              (< (buffer-size) my/breadcrumb-max-buffer-size))
      (let ((my/breadcrumb--automatic-toggle t))
        (breadcrumb-local-mode 1))
      (setq my/breadcrumb-auto-enabled t)
      (add-hook 'after-change-functions #'my/breadcrumb-stop-if-large nil t)))
  ;; ts モードは c-mode/c++-mode のフックを継承しないため個別に登録する
  :config
  (require 'my-breadcrumb)
  (advice-add 'breadcrumb--ipath-plain :before #'my/breadcrumb-build-plain-cache)
  :hook ((c-mode      . my/breadcrumb-cc-setup)
         (c++-mode    . my/breadcrumb-cc-setup)
         (c-ts-mode   . my/breadcrumb-cc-setup)
         (c++-ts-mode . my/breadcrumb-cc-setup)
         (breadcrumb-local-mode . my/breadcrumb-manual-toggle)))

;;; スペルチェック関連
;;;; ispell - スペルチェック機能の設定と辞書の指定（flyspell のバックエンド）
(use-package ispell
  :straight nil
  :defer t ; スペルチェック・補完の初回利用時に設定も適用する
  :preface
  ;; ispell 辞書未整備時に CAPF エラーを抑制する
  (defvar my/ispell-capf-warned nil
    "Non-nil なら ispell CAPF エラー警告は表示済み.")

  (defun my/safe-ispell-completion-at-point (orig-fn &rest args)
    "ispell エラー時に初回のみ警告を出し nil を返して CAPF として無害化する."
    (condition-case err
        (apply orig-fn args)
      (error
       (unless my/ispell-capf-warned
         (setq my/ispell-capf-warned t)
         (message "ispell: 補完に失敗しました（%s）" (error-message-string err)))
       nil)))
  :custom
  (ispell-silently-savep t) ;; ユーザー辞書の保存時に確認しない
  (ispell-skip-region-alist '(("[^\000-\377]+"))) ;; 日本語など 0〜255 の文字コード範囲外を除外
  (ispell-dictionary "en_US")
  :config
  (cond
   ((executable-find "hunspell")
    (setq ispell-program-name "hunspell"
          ispell-extra-args '("-d" "en_US"))) ;; hunspell に適したオプション
   ((executable-find "aspell")
    (setq ispell-program-name "aspell"
          ispell-extra-args '("--sug-mode=ultra"))))
  (unless (advice-member-p #'my/safe-ispell-completion-at-point 'ispell-completion-at-point)
    (advice-add 'ispell-completion-at-point :around #'my/safe-ispell-completion-at-point)))

;;;; flyspell - リアルタイムスペルチェック機能（フロントエンド）
(use-package flyspell
  :straight nil
  ;; :hook から参照する関数は :preface で定義する (:init だと多重定義警告が出る)
  :preface
  (defvar-local my/flyspell-auto-enabled nil
    "設定フックが自動的に開始した flyspell なら non-nil。")
  (defvar my/flyspell-automatic-toggle nil
    "設定による flyspell の切替中なら non-nil。")
  (defun my/flyspell-forget-auto-state ()
    "このバッファの flyspell 自動管理を解除する。"
    (setq my/flyspell-auto-enabled nil)
    (remove-hook 'after-change-functions #'my/flyspell-stop-auto-on-growth t)
    (remove-hook 'change-major-mode-hook #'my/flyspell-stop-auto t))
  (defun my/flyspell-note-manual-toggle ()
    "明示的な on/off 以降は、利用者が選んだ状態を維持する。"
    (unless my/flyspell-automatic-toggle
      (my/flyspell-forget-auto-state)))
  (defun my/flyspell-stop-auto ()
    "自動開始した flyspell を通常の終了処理で停止する。"
    (when my/flyspell-auto-enabled
      (my/flyspell-forget-auto-state)
      (let ((my/flyspell-automatic-toggle t))
        (flyspell-mode -1))))
  (defun my/flyspell-stop-auto-on-growth (&rest _)
    "自動チェック中のバッファが 3000 文字を超えたら停止する。"
    (when (and my/flyspell-auto-enabled (> (buffer-size) 3000))
      (my/flyspell-stop-auto)))
  (defun my/flyspell-start-auto (function &rest args)
    "FUNCTION を ARGS で呼び、起動に成功した場合だけ自動管理を始める。"
    (let ((my/flyspell-automatic-toggle t))
      (apply function args))
    ;; flyspell-mode は辞書起動の失敗を内部処理し、mode を off に戻す。
    (when (bound-and-true-p flyspell-mode)
      (setq my/flyspell-auto-enabled t)
      (add-hook 'after-change-functions #'my/flyspell-stop-auto-on-growth nil t)
      (add-hook 'change-major-mode-hook #'my/flyspell-stop-auto nil t)))
  (defun my/flyspell-auto-enable-p ()
    "小さなバッファで辞書コマンドを利用できる場合に non-nil を返す。"
    ;; find-file-hook で停止するだけでは、先にプロセスを起動してしまい、
    ;; モード切替でも再有効化される。起動前に既存のサイズ制限を適用する。
    (and (<= (buffer-size) 3000)
         (progn
           (require 'ispell)
           (executable-find ispell-program-name))))
  (defun my/flyspell-text-setup ()
    "小さな Markdown バッファで、辞書があるときだけ自動チェックを始める。"
    (when (my/flyspell-auto-enable-p)
      (my/flyspell-start-auto #'flyspell-mode 1)))
  (defun my/flyspell-prog-setup ()
    "Emacs Lisp を除くプログラムモードで flyspell-prog-mode を有効化する。"
    (when (and (not (derived-mode-p 'emacs-lisp-mode))
               (my/flyspell-auto-enable-p))
      (setq-local ispell-skip-region-alist '(("[^\000-\377]+"))) ; 日本語など 0〜255 の文字コード範囲外を除外
      (my/flyspell-start-auto #'flyspell-prog-mode)))
  (defun my/flyspell-disable ()
    "Markdown 以外の text 系では flyspell を無効化する。"
    (when (and (bound-and-true-p flyspell-mode)
               (not (derived-mode-p 'markdown-mode)))
      (flyspell-mode -1)))
  (defun my/flyspell-disable-in-large-buffer ()
    "大きなバッファ (3000 文字超) で既に動作中の flyspell を停止する。"
    (when (and (bound-and-true-p flyspell-mode) (> (buffer-size) 3000))
      (flyspell-mode -1)))
  :hook ((prog-mode . my/flyspell-prog-setup)
         (flyspell-mode . my/flyspell-note-manual-toggle)
         ((text-mode html-mode) . my/flyspell-disable) ; Markdown 以外の text 系では無効化
         (find-file . my/flyspell-disable-in-large-buffer))
  :bind (:map flyspell-mode-map
              ("C-," . nil)
              ("C-." . nil)
              ("C-;" . nil)
              ("C-c $" . nil))
  :custom
  (flyspell-issue-message-flag nil)) ; ミニバッファメッセージ抑制

;;;; flyspell-correct - スペルチェックの補助ツール
(use-package flyspell-correct
  :straight t
  :after flyspell
  :bind (:map flyspell-mode-map
              ("C-c C-/" . flyspell-correct-wrapper))) ; C-c C-/ で修正候補を開く

(provide '32-navigation)
;;; 32-navigation.el ends here
