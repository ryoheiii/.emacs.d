;;; 25-markdown.el --- Markdown 関連の設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; Markdown モードとその関連パッケージの設定
;; カスタム関数群は loads/site-elisp/my-markdown.el に定義

;;; Code:

;; 遅延ロード先とプラットフォーム固有定義をコンパイラへ伝える。
(declare-function my-markdown-load-css "my-markdown")
(declare-function my/markdown-quote-pandoc-args "my-markdown")

;;; markdown-mode - 編集、表示、HTML 出力
(defvar my/markdown-default-command (list "pandoc")
  "初回変換時に引数を補う既定値。利用者のコマンドとは eq で区別する。")

(use-package markdown-mode
  :straight t
  :init
  ;; 既定値の選択で複数の変換コマンドを探索する前に設定する。
  (defvar markdown-command my/markdown-default-command)
  :mode (("\\.[mM][dD]\\'" . markdown-mode)
         ("README\\.[mM][dD]\\'" . gfm-mode))
  :hook ((markdown-mode . my/markdown-setup))
  :custom
  (markdown-enable-math t)                   ; 数式 ($…$ / $$…$$) を有効に
  (markdown-fontify-code-blocks-natively t)  ; コードブロックを必ず着色
  (markdown-indent-level 4)
  (markdown-link-space-substitution-method 'underscores) ; リンクのスペースをアンダースコアに置換
  (markdown-header-scaling t)                            ; 見出しサイズの自動調整
  ;; コードブロックのシンタックスハイライト
  (markdown-code-lang-modes '(("bash"   . shell-script)
                              ("elisp"  . emacs-lisp)
                              ("python" . python)))
  ;; 画像を表示する設定
  (markdown-image-use-cache t) ; キャッシュして表示
  :bind (:map markdown-mode-map
              ("C-c C-c e" . my-markdown-export)             ; mdh 優先で HTML を出力
              ("C-c C-v h" . markdown-insert-header-dwim)     ; 見出しを挿入
              ("C-c C-v l" . markdown-insert-link)            ; リンクを挿入
              ("C-c C-v c" . markdown-insert-gfm-code-block)  ; コードブロックを挿入
              ("C-c C-v d" . markdown-insert-details)         ; 折り畳み項目を挿入
              ("C-c TAB"   . my-markdown-insert-tab))         ; C-c TAB で 4 スペースを挿入
  :config
  (require 'my-markdown)
  (unless (advice-member-p #'my/markdown-quote-pandoc-args 'markdown)
    (advice-add 'markdown :around #'my/markdown-quote-pandoc-args))
  (setq markdown-xhtml-header-content
        (format "<meta charset='utf-8'>\n
                <meta name='viewport' content='width=device-width, initial-scale=1'>\n
                <title>Markdown Export</title>\n
                <style>\n%s\n</style>\n
                <script src='https://cdnjs.cloudflare.com/ajax/libs/highlight.js/11.5.0/highlight.min.js'></script>\n
                <script>hljs.configure({languages: []});hljs.highlightAll();</script>\n"
                (my-markdown-load-css))))

;;; markdown-toc - 目次生成
(use-package markdown-toc
  :straight t
  :after markdown-mode
  :hook ((markdown-mode . markdown-toc-mode))          ; 目次操作用のマイナーモード
  :bind (:map markdown-mode-map
              ("C-c C-v t" . markdown-toc-generate-toc))) ; 目次を手動で生成・更新
;; 開始・終了の HTML コメントは既存目次を特定して更新・削除するために必要。
;; 現行パッケージに無い without-markdown-toc / headline-style は設定しない。

;;; pandoc-mode - Markdown を他の形式に変換
(use-package pandoc-mode
  :straight t
  :commands (pandoc-mode)
  :custom
  (pandoc-data-dir (if (file-directory-p (my-set-emacs "pandoc-mode/"))
                       (my-set-emacs "pandoc-mode/")
                     (my-set-history "pandoc-mode/")))
  :hook (markdown-mode . pandoc-mode))

(provide '25-markdown)
;;; 25-markdown.el ends here
