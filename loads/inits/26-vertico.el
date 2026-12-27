;;; 26-vertico.el --- ミニバッファ補完の設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; Vertico ベースのミニバッファ補完 UI とその拡張

;;; Code:

;;; Vertico - ミニバッファ補完 UI
(use-package vertico
  :straight t
  :init
  (vertico-mode)
  (vertico-multiform-mode)
  :custom
  (vertico-cycle t)
  (vertico-count 30)
  (vertico-resize nil)
  (enable-recursive-minibuffers t)
  :config
  ;; ディレクトリを先に表示し、ファイルはアルファベット順にソート
  (defun my/vertico-sort-directories-first (files)
    "ディレクトリを先にソートし、それ以外をアルファベット順にする."
    ;; 分類で作ったリストだけを直接ソートする。既定の value< は文字列を
    ;; string-lessp と同じ順に並べ、同名候補の順序も変えない。
    (let ((groups (seq-group-by #'directory-name-p files)))
      (nconc (sort (alist-get t groups) :in-place t)
             (sort (alist-get nil groups) :in-place t))))

  ;; `file` カテゴリに限定してソート適用
  (add-to-list 'vertico-multiform-categories
               '(file (vertico-sort-override-function . my/vertico-sort-directories-first))))

;;; Vertico-repeat - 直前の補完を再実施
(use-package vertico-repeat
  :straight nil
  :after vertico
  :hook (minibuffer-setup . vertico-repeat-save))

;;; Vertico-directory - ディレクトリ補完
(use-package vertico-directory
  :straight nil
  :after vertico
  :bind (:map vertico-map
              ("C-l" . vertico-directory-delete-char)))

;;; Vertico-truncate - vertico の補完候補を横方向に切り詰める
(use-package vertico-truncate
  :straight (:host github :repo "jdtsmith/vertico-truncate")
  :after vertico
  :config
  (vertico-truncate-mode +1))

;;; Marginalia - 詳細な補完情報の表示
(use-package marginalia
  :straight t
  :after vertico
  :init (marginalia-mode)
  :config
  ;; 他カテゴリと標準の切り替え候補を保ち、コマンドの日本語説明を優先する。
  (cl-pushnew #'my/key-guide-annotate-command
              (alist-get 'command marginalia-annotators))
  (cl-pushnew #'my/key-guide-annotate-function
              (alist-get 'function marginalia-annotators)))

(provide '26-vertico)
;;; 26-vertico.el ends here
