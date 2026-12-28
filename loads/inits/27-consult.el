;;; 27-consult.el --- 検索・絞り込み・マッチングの設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; Consult, Embark, Orderless 等の検索・絞り込みパッケージの設定

;;; Code:

;; 遅延ロード先とプラットフォーム固有定義をコンパイラへ伝える。
(declare-function migemo-get-pattern "migemo")
(declare-function consult--async-p "consult" (fun))
(declare-function consult--grep "consult" (prompt make-builder dir initial))
(declare-function consult--grep-make-builder "consult" (paths))
(declare-function consult--ripgrep-make-builder "consult" (paths))
(defvar my/breadcrumb-auto-enabled)
(defvar my/copilot-auto-enabled)
(defvar my/flyspell-auto-enabled)
(defvar yas-indent-line)

(defvar-local my/corfu-saved-styles nil
  "Corfu 有効化前の (バッファ固有の設定か . 補完スタイル)。")

;;; Consult - 多機能ミニバッファ補完
(use-package consult
  :straight t
  :after vertico
  :preface
  (defun my/consult-guard-async-lifetime (original async body)
    "ORIGINAL の検索中だけ ASYNC を使い、終了後の入力では再開しない。
BODY の正常終了・quit・エラーを保ち、非同期でない補完はそのまま扱う。"
    (if (not (consult--async-p async))
        (funcall original async body)
      (let ((active t))
        (unwind-protect
            (funcall original
                     (lambda (action)
                       (when active
                         (when (eq action 'destroy) (setq active nil))
                         (funcall async action)))
                     body)
          (setq active nil)))))
  :bind
  (("C-x f"   . consult-find)
   ("C-x C-r" . consult-recent-file)
   ("C-x C-y" . consult-yank-pop)
   ("C-x b"   . consult-buffer)
   ("C-x i"   . consult-imenu)
   ("C-s"     . consult-line)
   ;; 横断検索は C-S へ置けない。Emacs では C-S は C-s と同一のキーイベントであり
   ;; ((equal (kbd "C-s") (kbd "C-S")) は t)、:bind の後勝ちで C-s を奪ってしまう。
   ;; 端末が送出できる M-s l へ逃がして両方を到達可能にする。
   ("M-s l"   . my/consult-line-multi)
   ("C-."     . consult-goto-line)
   ("C-x g"   . my/consult-ripgrep-or-grep)
   ;; 見出し (C/C++ ts モードでは関数定義) へジャンプ。M-s o は Emacs 標準の occur
   ;; なので奪わず、consult 上流の推奨 M-g o を使う
   ("M-g o"   . consult-outline))
  :init
  ;; consult は遅延ロードのため、起動直後から xref 検索へ反映されるよう
  ;; :config でなく :init で設定する (defcustom は setq 済みの値を上書きしない)
  (when (executable-find "rg")
    (setq xref-search-program 'ripgrep))
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :custom-face
  ;; consult-file は font-lock-function-name-face を継承し斜体になるが、
  ;; Ricty Diminished Discord に italic バリアントがなく合成斜体でギザつくため無効化
  (consult-file ((t (:inherit font-lock-function-name-face :slant normal))))
  :config
  ;; 終了直前の after-change timer が次のミニバッファを読み取っても、
  ;; 破棄済みの検索や、既に閉じた検索元バッファへ戻らないようにする。
  (unless (advice-member-p #'my/consult-guard-async-lifetime 'consult--with-async-f)
    (advice-add 'consult--with-async-f :around #'my/consult-guard-async-lifetime))

  (defun my/consult-line-multi (&rest args)
    "1 文字から検索を開始する `consult-line-multi' ラッパー."
    (interactive "P")
    (let ((consult-async-min-input 1))
      (apply #'consult-line-multi args)))

  ;; consult-ripgrep は .gitignore を尊重する。ignore されたファイルも
  ;; 検索したいときは C-c g の生 grep を使う
  (defun my/consult-ripgrep-or-grep (&optional dir initial)
    "検索先で rg が使えれば consult-ripgrep、なければ consult-grep を使う。"
    (interactive "P")
    (if (and dir (not (stringp dir)))
        ;; C-u では Consult が検索先を確定してから、そのホストで rg を探す。
        (consult--grep "Grep"
                       (lambda (paths)
                         (if (executable-find "rg" t)
                             (consult--ripgrep-make-builder paths)
                           (consult--grep-make-builder paths)))
                       dir initial)
      (if (let ((default-directory (if dir (file-name-as-directory (expand-file-name dir))
                                     default-directory)))
            (executable-find "rg" t))
          (consult-ripgrep dir initial)
        (consult-grep dir initial)))))

;;; consult-yasnippet - スニペットを補完一覧から選んで挿入
(use-package consult-yasnippet
  :straight t
  :functions yas-active-snippets
  :preface
  (defun my/consult-yasnippet-preview-state (preview)
    "編集中のフィールドがあるときだけ、プレビューの状態関数を作らない。"
    ;; プレビューは親のスニペットまで確定する。preview-key だけを無効にしても
    ;; return 時に選択範囲を削除・再挿入するため、状態関数ごと外す。
    (unless (yas-active-snippets t) (funcall preview)))
  (defun my/consult-yasnippet-preview (read-template &rest args)
    "候補選択中の挿入・削除で本文が元に戻った場合だけ変更印を戻す。"
    (let* ((buf (current-buffer))
           (before (unless (buffer-modified-p) (buffer-hash)))
           ;; 行頭まで書き換えるモードの字下げは確定後だけ使う。
           (yas-indent-line 'fixed)
           (indent-line-function #'ignore)
           ;; 一時挿入で文字数上限を超えても、確定するまで自動停止しない。
           (my/breadcrumb-auto-enabled nil)
           (my/copilot-auto-enabled nil)
           (my/flyspell-auto-enabled nil)
           ;; 復旧用ファイルにも訪問先にもプレビューを保存しない。
           (buffer-auto-save-file-name nil)
           (auto-save-visited-predicate (my/auto-save-visited-except buf)))
      (unwind-protect
          (apply read-template args)
        (when (and before (buffer-live-p buf))
          (with-current-buffer buf
            (when (and (buffer-modified-p) (equal before (buffer-hash)))
              (set-buffer-modified-p nil)))))))
  :bind ("C-c y" . consult-yasnippet)
  :config
  (advice-add 'consult-yasnippet--preview :around #'my/consult-yasnippet-preview-state)
  ;; RET での実際の展開は候補選択の後に行われる。
  (advice-add 'consult-yasnippet--read-template :around #'my/consult-yasnippet-preview))

;;; Embark - ミニバッファアクション
(use-package embark
  :straight t
  :bind
  (("M-a" . embark-act)))

;;; Embark-consult - `embark` と `consult` の連携
(use-package embark-consult
  :straight t
  ;; embark-collect でのプレビューは embark-consult 自身がフックへ登録する
  :after (embark consult))

;;; Orderless - 高度な補完フィルタ
(use-package orderless
  :straight t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion))))
  :config
  ;; 32-navigation.el で辞書を確認してから検索方法に追加する。
  (defun orderless-migemo (component)
    "COMPONENT をローマ字検索用の正規表現に変換する。失敗時は他の検索方法に任せる。"
    (when (>= (length component) 2)
      (let ((response (condition-case nil (migemo-get-pattern component)
                        (error nil))))
        ;; 空の正規表現は全候補に一致して絞り込みを無効にする。
        (when (and (stringp response) (not (string-empty-p response)))
          (let ((pattern (downcase response)))
            (condition-case nil
                (progn (string-match-p pattern "") pattern)
              (invalid-regexp nil)))))))

  ;; Corfu は orderless-flex で絞り込む。4 文字未満の単一語は前方一致を使う。
  (with-eval-after-load 'corfu
    (defun orderless-fast-dispatch (word index total)
      (and (= index 0) (= total 1) (length< word 4)
           'orderless-literal-prefix))

    (orderless-define-completion-style orderless-fast
      (orderless-style-dispatchers '(orderless-fast-dispatch))
      (orderless-matching-styles '(orderless-flex)))

    (defun my/setup-corfu-for-orderless ()
      "Corfu の有効時だけ補完スタイルを切り替える。"
      (let ((styles '(orderless-fast basic)))
        (if (bound-and-true-p corfu-mode)
            (unless my/corfu-saved-styles
              (setq my/corfu-saved-styles
                    (cons (local-variable-p 'completion-styles) completion-styles))
              (setq-local completion-styles styles))
          (when my/corfu-saved-styles
            ;; 利用中に別の設定へ変更されていたら、その値を優先する。
            (when (equal completion-styles styles)
              (if (car my/corfu-saved-styles)
                  (setq-local completion-styles (cdr my/corfu-saved-styles))
                (kill-local-variable 'completion-styles)))
            (setq my/corfu-saved-styles nil)))))

    (add-hook 'corfu-mode-hook #'my/setup-corfu-for-orderless)))

(provide '27-consult)
;;; 27-consult.el ends here
