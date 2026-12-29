;;; init.el --- Emacs 初期設定  -*- lexical-binding: t; -*-
;;; Commentary:
;; 自作ライブラリの検索パスと use-package を準備し、番号順に設定を読み込む。

;;; Code:

;;; ロードパスの追加
(defun add-to-load-path (&rest paths)
  "指定した PATHS を `load-path` に追加。"
  (dolist (path paths)
    (let ((default-directory (my-set-loads path)))
      (add-to-list 'load-path default-directory)
      (normal-top-level-add-subdirs-to-load-path))))
(add-to-load-path "site-elisp/") ; my-loads-dir 内のディレクトリを指定

;;; Use-package 設定
(eval-when-compile
  (require 'straight))

;; 共通の依存は最初の利用元より前に固定し、組み込み版を優先する。
(dolist (pkg '(compat seq transient))
  (straight-override-recipe (list pkg :type 'built-in)))

(require 'use-package)
(setq straight-use-package-by-default t) ; 'use-package' で ':straight t' を省略可能に

;;; Init-loader 設定
(use-package init-loader
  :straight t
  :custom
  ;; ロードエラーがあったときだけ *init log* を表示する (nil だと黙って握り潰される)
  (init-loader-show-log-after-init 'error-only)
  :config
  (init-loader-load (my-set-loads "inits/")))

(provide 'init)
;;; init.el ends here
