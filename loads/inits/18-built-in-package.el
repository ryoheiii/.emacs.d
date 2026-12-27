;;; 18-built-in-package.el --- 組み込みパッケージの設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; 表示・保存・検索などの組み込み機能と、C/C++ の言語サーバーを設定する。

;;; Code:

;; 遅延ロード先とプラットフォーム固有定義をコンパイラへ伝える。
(declare-function eglot-managed-p "eglot")
(declare-function eglot-inlay-hints-mode "eglot")
(declare-function eglot--signal-textDocument/didChange "eglot")
(defvar eglot-inlay-hints-mode)
(defvar eglot-ignored-server-capabilities)
(defvar eglot-stay-out-of nil)
(defvar eglot--outstanding-inlay-hints-last-region)
(defvar eglot--outstanding-inlay-hints-region)
(defvar eglot--outstanding-inlay-regions-timer)
(declare-function my/eglot-imenu-cache-ranges "my-eglot-imenu" (orig symbols))
(declare-function my/eglot-imenu-cached-range "my-eglot-imenu" (orig range &optional markers))
(declare-function my/eglot-xref-match "my-eglot-imenu" (orig name uri range))
(defvar imenu--index-alist)
(defvar my/auto-save-visited-in-progress)

;;; 差分・比較
(use-package ediff
  :straight nil
  :defer t ; 組み込みコマンドの autoload で初回利用時に読み込む
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain) ;; コントロールバッファを同一フレームに表示
  (ediff-split-window-function 'split-window-horizontally)) ;; diff のバッファを左右に配置

;;; 視覚的な補助
;;;; paren - 対応する括弧を強調表示
(use-package paren
  :straight nil
  ;; show-paren-mode は Emacs 28+ でデフォルト有効のため hook 不要
  :custom
  (show-paren-delay 0)      ;; 遅延なしで即時ハイライト
  (show-paren-style 'mixed) ;; 対応する括弧が見えないときは、括弧内の式も強調する
  :custom-face
  (show-paren-match ((t (:background "#6b93b7" :foreground "#2e3440" :weight bold))))) ;; 薄めの青系

;;;; Whitespace - 空白文字の視覚化。スペース、タブ、行末の空白などを明確に表示
(use-package whitespace
  :straight nil
  :hook (after-init . global-whitespace-mode)
  :custom
  (whitespace-style '(face
                      trailing   ; 行末
                      tabs
                      spaces
                      empty      ; 先頭/末尾の空行
                      space-mark ; 表示のマッピング
                      tab-mark
                      newline))
  (whitespace-display-mappings '((space-mark ?\x3000 [?\u25a1]) (tab-mark ?\t [?\u00BB ?\t] [?\\ ?\t])))
  (whitespace-space-regexp "\\(\u3000+\\)") ; スペースは全角のみを可視化
  (whitespace-trailing-regexp "\\([ \u00A0]+\\)$")
  :config
  (set-face-attribute 'whitespace-trailing nil :background "Black" :foreground "DeepPink" :underline t)
  (set-face-attribute 'whitespace-tab nil :background "Black" :foreground "DarkMagenta" :underline t)
  (set-face-attribute 'whitespace-space nil :background "Black" :foreground "GreenYellow" :weight 'bold)
  (set-face-attribute 'whitespace-empty nil :background "Black"))

;;;; display-fill-column-indicator - fill-column の桁に目安の線を表示
(use-package display-fill-column-indicator
  :straight nil
  :hook ((prog-mode . display-fill-column-indicator-mode)
         (markdown-mode . display-fill-column-indicator-mode))
  :custom
  (display-fill-column-indicator-column 120)
  (display-fill-column-indicator-character ?|))

;;;; 表示設定
(use-package time
  :straight nil
  :hook (after-init . display-time-mode)
  :custom
  (display-time-day-and-date t)
  (display-time-string-forms '((format "%s/%s (%s) %s:%s"
                                       month day dayname 24-hours minutes))))

;;; 構文解析基盤
;;;; Treesit - 文法ライブラリの配置先と導入経路
;; 配置先・取得元・導入コマンドは loads/site-elisp/my-treesit.el が持つ。
;; use-package と straight に依存しないライブラリにしてあり、emacs-setup.sh の
;; --setup-treesit が同じファイルを単体ロードして文法をビルドする。
;;
;; 注意: 起動経路で c-ts-mode を require してはならない。ロードすると treesit.el まで
;; 読み込まれ起動が重くなる (遅延は my-test-packages-deferred-features が固定する)。
;; 可用性判定には treesit.el をロードせず警告も出さない treesit-language-available-p を
;; 使う (treesit-ready-p は文法不在時に警告を出す)。
(use-package treesit
  :straight nil
  ;; treesit.el のロードは grammar 導入時だけで足りる (起動経路では読まない)。
  ;; 初期化では導入コマンドだけを用意し、構文解析の本体は必要になってから読む。
  :defer t
  :init
  (require 'my-treesit))

;;; 言語サーバー
;; C/C++ 補完の三段フォールバック (環境に応じて自動選択)
;;   1. clangd + compile_commands.json/.clangd あり → eglot
;;   2. irony-server 実体あり                        → irony (31-editing.el)
;;   3. どちらも無い                                  → cape + ggtags
(use-package eglot
  :straight nil
  ;; ts モードは c-mode/c++-mode のフックを継承しないため個別に登録する
  :hook ((c-mode      . my/eglot-cc-maybe-ensure)
         (c++-mode    . my/eglot-cc-maybe-ensure)
         (c-ts-mode   . my/eglot-cc-maybe-ensure)
         (c++-ts-mode . my/eglot-cc-maybe-ensure)
         (eglot-managed-mode . my/eglot-cc-suppress-irony)
         (eglot-inlay-hints-mode . my/eglot-inlay-reset))
  ;; :hook から参照する関数は :preface で定義する (:init だと多重定義警告が出る)
  :preface
  (defun my/eglot-imenu-keep-index (orig &rest args)
    "breadcrumb の非必須更新を入力で中断し、直前の索引を保持する。
ORIG は eglot-imenu、ARGS はその引数。公開契約の返り値は alist または nil
なので、while-no-input の t は中断として扱う。nil と入力保留の組合せは
取消を推定するヒューリスティックであり、0 件の結果と入力が重なる場合も
次の停止まで直前のパスを保持する。breadcrumb 以外の呼び出しは素通しする。"
    (if (and non-essential (bound-and-true-p breadcrumb-local-mode))
        (let ((prev (and (consp imenu--index-alist)
                         (car imenu--index-alist)
                         imenu--index-alist)))
          ;; 未送信の変更は中断可能区間へ入る前に送り、タイマーの順序に依存しない。
          (eglot--signal-textDocument/didChange)
          (let ((res (while-no-input (apply orig args))))
            (cond
             ((eq res t) prev)
             ((and (null res)
                   (or unread-command-events (input-pending-p)))
              prev)
             (t res))))
      (apply orig args)))
  (defconst my/eglot-cc-file-regexp "\\.\\(c\\|cc\\|C\\|cpp\\|cxx\\|h\\|hh\\|hpp\\|hxx\\)\\'"
    "eglot を自動起動してよい C/C++ 実ソースの拡張子。.log/.cfg (c-mode 割当) を除外する.")
  (defun my/eglot-cc-project-p ()
    "compile_commands.json または .clangd を持つプロジェクトなら non-nil."
    (and buffer-file-name
         ;; .clangd/ などの同名ディレクトリを除外し、設定ファイルへのリンクは認める。
         (locate-dominating-file
          default-directory
          (lambda (dir)
            (or (file-regular-p (expand-file-name "compile_commands.json" dir))
                (file-regular-p (expand-file-name ".clangd" dir))
                (file-regular-p (expand-file-name "build/compile_commands.json" dir)))))))
  (defun my/eglot-cc-maybe-ensure ()
    "clangd があり CDB または .clangd を持つ C/C++ 実ソースのみ eglot を自動起動する.
.clangd 単独 (CDB なし) のプロジェクトも意図的に自動起動対象とする."
    (when (and buffer-file-name
               (string-match-p my/eglot-cc-file-regexp buffer-file-name)
               (executable-find "clangd" t)
               (my/eglot-cc-project-p))
      (eglot-ensure)))
  (defvar-local my/eglot-inlay-session nil
    "現在のヒント表示を識別する値。非表示の間は nil。")
  (defun my/eglot-inlay-reset ()
    "ヒントの切り替え時に、前回の表示範囲と未実行の更新を破棄する。"
    (setq my/eglot-inlay-session (and eglot-inlay-hints-mode (list t)))
    ;; Emacs 31.1 では OFF で表示だけが消え、同じ範囲への再要求が省略される。
    ;; 通常の描画中は Eglot の重複抑止を維持し、再描画は jit-lock に任せる。
    (when (boundp 'eglot--outstanding-inlay-hints-last-region)
      (setq-local eglot--outstanding-inlay-hints-last-region nil))
    (when (bound-and-true-p eglot--outstanding-inlay-regions-timer)
      (cancel-timer eglot--outstanding-inlay-regions-timer)
      (setq-local eglot--outstanding-inlay-regions-timer nil))
    (when (boundp 'eglot--outstanding-inlay-hints-region)
      (setq-local eglot--outstanding-inlay-hints-region (cons nil nil))))
  (defun my/eglot-inlay-guard-response (args)
    "非同期要求 ARGS のうち Eglot の自動ヒントだけを送信時の表示に限定する。"
    (if (and my/eglot-inlay-session
             (eq (nth 1 args) :textDocument/inlayHint)
             (eq (plist-get (nthcdr 3 args) :deferred) 'eglot--update-hints-1)
             (plist-get (nthcdr 3 args) :success-fn))
        (let* ((buffer (current-buffer))
               (session my/eglot-inlay-session)
               (options (copy-sequence (nthcdr 3 args)))
               (success (plist-get options :success-fn)))
          (plist-put options :success-fn
                     (lambda (hints)
                       (when (and (buffer-live-p buffer)
                                  (eq session (buffer-local-value 'my/eglot-inlay-session buffer)))
                         (funcall success hints))))
          (nconc (take 3 args) options))
      args))
  (defvar-local my/eglot-inlay-saved-capabilities nil
    "ヒント表示のために変更した元の無視リスト。既定値を使っていた場合は default。")
  (defun my/eglot-inlay-restore-capabilities ()
    "ヒント表示のために変更した設定だけを戻す。"
    (when-let* ((saved my/eglot-inlay-saved-capabilities))
      (if (eq saved 'default)
          (kill-local-variable 'eglot-ignored-server-capabilities)
        (setq-local eglot-ignored-server-capabilities saved))
      (setq my/eglot-inlay-saved-capabilities nil)))
  (defun my/eglot-inlay-hints-toggle ()
    "現在のバッファで eglot の inlay hints (引数名・推論型のヒント) を切り替える.
既定は `eglot-ignored-server-capabilities' の :inlayHintProvider で常時 OFF。
ON にするときはバッファローカルに :inlayHintProvider を外してから
`eglot-inlay-hints-mode' を有効化する (`eglot-server-capable' は同変数を memq で
見るためローカル値が効く)。OFF または有効化失敗時に元の設定へ戻す。
表示中はローカル値を保つため、`eglot-reconnect' 後の自動有効化
(`eglot--maybe-activate-editing-mode') でも ON が維持される。
eglot 未管理のバッファでは `user-error'。"
    (interactive)
    (unless (and (fboundp 'eglot-managed-p) (eglot-managed-p))
      (user-error "eglot (clangd) が管理していないバッファです"))
    (if eglot-inlay-hints-mode
        (progn
          (eglot-inlay-hints-mode -1)
          (my/eglot-inlay-restore-capabilities)
          (message "引数名・型のヒントを非表示にしました"))
      (when (memq :inlayHintProvider eglot-ignored-server-capabilities)
        (setq my/eglot-inlay-saved-capabilities
              (if (local-variable-p 'eglot-ignored-server-capabilities)
                  eglot-ignored-server-capabilities
                'default))
        (setq-local eglot-ignored-server-capabilities
                    (remq :inlayHintProvider eglot-ignored-server-capabilities)))
      (let (enabled)
        (unwind-protect
            (progn
              (eglot-inlay-hints-mode 1)
              ;; 非対応サーバーではモードが自分を切る。
              (unless eglot-inlay-hints-mode
                (user-error "サーバーが inlay hints に対応していません"))
              (setq enabled t)
              (message "引数名・型のヒントを表示しました"))
          (unless enabled (my/eglot-inlay-restore-capabilities))))))
  ;; eglot 管理バッファでは irony を止める (CAPF 競合防止)。
  ;; eglot-ensure は post-command-hook で遅延接続するため、モードフックでの判定は不可
  (defun my/eglot-cc-suppress-irony ()
    (when (and (eglot-managed-p) (bound-and-true-p irony-mode))
      (irony-mode -1)))
  :init
  ;; Emacs 31.1 の eglot-stay-out-of は defvar なので :custom では反映されない。
  ;; 99-private.el から変更できるよう Eglot の遅延ロード前に設定する。
  (add-to-list 'eglot-stay-out-of 'flymake)
  :custom
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0 :format full))
  ;; doom-modeline-lsp t では進捗を表示しないため、通知自体を要求しない。
  ;; initialize の workDoneProgress が false になり、clangd にも再接続後から反映される。
  (eglot-report-progress nil)
  ;; inlay hints は既定 OFF。C-t l (my/eglot-inlay-hints-toggle) でバッファ単位に ON にできる
  (eglot-ignored-server-capabilities '(:inlayHintProvider :documentHighlightProvider))
  ;; xref で飛んだプロジェクト外のファイル (/usr/include など) も同じサーバーの管理下に
  ;; 入れ、移動先でも C-t の LSP 経路を使えるようにする。別プロジェクトのファイルへ
  ;; 飛んだときは新しいサーバーを立てず元のサーバーを使う
  (eglot-extend-to-xref t)
  (eldoc-echo-area-use-multiline-p nil)
  :config
  (unless (advice-member-p #'my/eglot-inlay-guard-response 'jsonrpc-async-request)
    (advice-add 'jsonrpc-async-request :filter-args #'my/eglot-inlay-guard-response))
  (unless (advice-member-p #'my/eglot-imenu-keep-index 'eglot-imenu)
    (advice-add 'eglot-imenu :around #'my/eglot-imenu-keep-index))
  ;; 大きな関数索引と参照一覧の行走査を共有する。内部変換が無い版は通常経路を保つ。
  (when (and (fboundp 'eglot--imenu-DocumentSymbol)
             (fboundp 'eglot-range-region))
    (require 'my-eglot-imenu)
    (when (and (fboundp 'eglot--xref-make-match)
               (hash-table-p (bound-and-true-p eglot--servers-by-xrefed-file))
               (hash-table-p (bound-and-true-p eglot--temp-location-buffers)))
      (advice-add 'eglot--xref-make-match :around #'my/eglot-xref-match))
    (advice-add 'eglot--imenu-DocumentSymbol :around #'my/eglot-imenu-cache-ranges)
    (advice-add 'eglot-range-region :around #'my/eglot-imenu-cached-range))
  ;; clangd 起動引数 (Doom :lang cc 準拠)。--header-insertion=never は補完確定時の
  ;; #include 自動挿入を止めるために必須 (使用感維持)。--clang-tidy は診断が増えるため不採用。
  ;; --limit-references=0 は参照検索 (C-t u / C-t c の LSP 経路) の既定上限 1000 件を外す。
  ;; --limit-results はコード補完の候補数上限 (100) も兼ねるため変えない
  ;; stderr バッファは events の :size 0 でも切り詰められないため、エラーログだけにする。
  ;; 詳細ログは 99-private.el で引数の --log=error を --log=verbose に上書きし、
  ;; 再接続後に M-x eglot-stderr-buffer で見る (docs/cpp.md を参照)。
  ;; --background-index-priority は clangd 16〜23 で未配線の死にフラグ。
  ;; Linux の索引スレッドは既定 SCHED_IDLE。-j は config を上書きするため固定しない。
  (add-to-list 'eglot-server-programs
               '((c-mode c-ts-mode c++-mode c++-ts-mode)
                 . ("clangd" "--background-index" "--header-insertion=never"
                    "--header-insertion-decorators=0" "--limit-references=0"
                    "--log=error"))))

;;; 検索
;;;; grep - ファイルの内容を検索
;; consult-ripgrep (C-x g) が .gitignore を尊重するのに対し、C-c g は生 grep
(use-package grep
  :straight nil
  :bind ("C-c g" . grep)
  :custom
  ;; 初期入力を "grep -nr -e  ." とし、カーソルを -e の直後へ置く
  ;; (cons 形式は組み込み grep-default-command が string-match で型エラーになるため不可)
  (grep-command "grep -nr -e  .")
  (grep-command-position 13))

;;; 括弧の自動補完
(use-package elec-pair
  :straight nil
  :hook (after-init . electric-pair-mode))

;;; 入力履歴・カーソル位置の保存
;;;; savehist - ミニバッファ入力と検索語の履歴を保存
(use-package savehist
  :straight nil
  :hook (after-init . savehist-mode)
  :custom
  (history-length 3000)
  (savehist-additional-variables '(search-ring regexp-search-ring))
  (savehist-autosave-interval 60)
  (savehist-file (my-set-history "savehist")))

;;;; saveplace - ファイルを開き直したときにカーソル位置を復元
(use-package saveplace
  :straight nil
  :hook (after-init . save-place-mode)
  :custom
  (save-place-file (my-set-history "places")))

;;; ファイルの更新と自動保存
;;;; autorevert - 他プロセスの編集をバッファに反映
(use-package autorevert
  :straight nil
  :hook (after-init . global-auto-revert-mode))

;;;; auto-save-visited - アイドル時に訪問中のファイルへ自動保存
;; タイマーが呼ぶ保存関数を差し替え、00-core.el の保存フックがタイマー経由の保存を
;; 識別できるようにする（入力途中の末尾空白を消さない・モードラインを光らせない）。
;; auto-save-visited-mode は run-with-idle-timer に save-some-buffers と引数を直接渡すため、
;; 関数だけを入れ替えて引数（:no-prompt と述語）は維持する。
(use-package files
  :straight nil
  ;; :hook から参照する関数は :preface で定義する (:init だと多重定義警告が出る)
  :preface
  (defun my/auto-save-visited-save-some-buffers (&rest args)
    "`my/auto-save-visited-in-progress' を束縛して `save-some-buffers' を呼ぶ。"
    (let ((my/auto-save-visited-in-progress t))
      (apply #'save-some-buffers args)))
  (defun my/auto-save-visited-mark-timer ()
    "`auto-save-visited-mode' のタイマーの関数を識別可能なラッパーへ差し替える。
内部変数 `auto-save--timer' が無い Emacs では何もしない（従来どおりの保存になる）。"
    (when (and auto-save-visited-mode
               (bound-and-true-p auto-save--timer)
               (timerp auto-save--timer))
      (timer-set-function auto-save--timer
                          #'my/auto-save-visited-save-some-buffers
                          (timer--args auto-save--timer))))
  :custom (auto-save-visited-interval 30)
  :hook ((after-init . auto-save-visited-mode)
         (auto-save-visited-mode . my/auto-save-visited-mark-timer)))

;;; 選択範囲の置き換え
;; delsel - 入力した文字で選択範囲を置き換える
(use-package delsel
  :straight nil
  :hook (after-init . delete-selection-mode))

;;; ウィンドウ・バッファ管理
;;;; Windmove - ウィンドウ間の移動設定。Shift + 矢印キーでウィンドウ間を移動
(use-package windmove
  :straight nil
  :hook (after-init . windmove-default-keybindings))

;;;; Uniquify - バッファ名のユニーク化。同名ファイルを開いた際にディレクトリ名で区別
(use-package uniquify
  :straight nil
  :custom
  (uniquify-buffer-name-style 'forward)
  (uniquify-separator "/")
  (uniquify-after-kill-buffer-flag t)
  (uniquify-ignore-buffers-re "^\\*"))

;;;; Tab-bar - Emacsのタブ機能をカスタマイズ
(use-package tab-bar
  :straight nil
  :hook (after-init . tab-bar-mode)
  :custom
  (tab-bar-new-tab-choice "*scratch*")
  (tab-bar-new-tab-to 'rightmost)
  (tab-bar-tab-name-function 'tab-bar-tab-name-all)
  ;; C-z をタブ操作のプレフィックスキーにする
  :bind (:prefix-map tab-bar-prefix-map
         :prefix "C-z"
         ("n"   . tab-next)
         ("C-n" . tab-next)
         ("p"   . tab-previous)
         ("C-p" . tab-previous)
         ("f"   . tab-new)
         ("C-f" . tab-new)
         ("k"   . tab-close)
         ("C-k" . tab-close)
         ;; 番号のタブへ移動。引数なしの tab-bar-select-tab は押した数字キーを番号に使う
         ("1" . tab-bar-select-tab)
         ("2" . tab-bar-select-tab)
         ("3" . tab-bar-select-tab)
         ("4" . tab-bar-select-tab)
         ("5" . tab-bar-select-tab)
         ("6" . tab-bar-select-tab)
         ("7" . tab-bar-select-tab)
         ("8" . tab-bar-select-tab)
         ("9" . tab-bar-select-tab)))

;;; 長い行の表示負荷
;; so-long - 非常に長い行があるバッファで、表示の重い機能を抑える
(use-package so-long
  :straight nil
  :hook (after-init . global-so-long-mode))

;;; リモートファイル操作
;; tramp は最初に必要になるまで読み込まない。
(use-package tramp
  :straight nil
  :defer t)

;;; コマンドの繰り返し
;; repeat-map のキーを続けて押せるようにする（multiple-cursors などで利用）。
(use-package repeat
  :straight nil
  :hook (after-init . repeat-mode))

(provide '18-built-in-package)
;;; 18-built-in-package.el ends here
