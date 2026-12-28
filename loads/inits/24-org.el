;;; 24-org.el --- Org モードの設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; Org モードとその関連パッケージの設定

;;; Code:

;;; Org の表示とタスク管理
;; org-mode は tab-width 8 を前提にする（構造化テキストの桁がずれる）。
;; 一方 19-language-modes.el の `my/text-mode-setup' は text-mode 派生へ
;; tab-width 2 を設定し、org-mode もその対象になる。org 側で 8 へ戻す。
(defun my/org-mode-setup ()
  "Org モード用の設定。text-mode 側で変更された `tab-width' を org の前提へ戻す。"
  (setq tab-width 8))

(use-package org
  :straight nil
  :functions (org-link-set-parameters
              org-docview-open org-docview-export org-docview-store-link
              org-gnus-open org-gnus-store-link org-eww-open
              my/org-docview-store-link my/org-gnus-store-link)
  :hook ((org-mode . visual-line-mode)   ; 表示上の折り返し（改行文字は挿入しない）
         (org-mode . my/org-mode-setup))
  :defer t
  :custom
  (org-return-follows-link t)            ; Returnキーでリンク先を開く
  (org-hide-leading-stars t)             ; 見出しの先頭に並ぶ余分な * を隠す
  (org-startup-indented t)               ; インデント表示をデフォルトで有効化
  (org-src-fontify-natively t)           ; ソースコードをシンタックスハイライト
  (org-src-tab-acts-natively t)          ; org-babelでタブキーを言語モードに連動
  (org-src-content-indentation 2)        ; org-babelのソースコードインデント
  (org-startup-folded 'content)          ; 起動時は見出しを表示し、本文を折りたたむ
  (org-log-done 'time)                   ; タスク完了時に時間を記録
  (org-log-into-drawer t)                ; ログを :LOGBOOK: に格納
  (org-adapt-indentation nil)            ; インデントの自動調整をオフにする
  (org-cycle-separator-lines 2)          ; 見出し前に空行が 2 行以上あれば、折りたたみ時も 1 行残す
  (org-ellipsis " ▼")                   ; 折りたたみ表示の記号変更
  (org-todo-keywords
   '((sequence "TODO(t)" "IN-PROGRESS(i)" "WAITING(w)" "|" "DONE(d)" "CANCELLED(c)")))
  :config
  ;; リンクの構文は最初から登録し、重い閲覧機能は利用時に読む。
  ;; org-store-link は全種類の :store を呼ぶので対象モードだけ本体に渡す。
  (when (memq 'ol-docview org-modules)
    (setq org-modules (remq 'ol-docview org-modules))
    (autoload 'org-docview-open "ol-docview")
    (autoload 'org-docview-export "ol-docview")
    (defun my/org-docview-store-link (&optional arg)
      (when (eq major-mode 'doc-view-mode)
        (require 'ol-docview)
        (org-docview-store-link arg)))
    (org-link-set-parameters "docview" :follow #'org-docview-open
                             :export #'org-docview-export :store #'my/org-docview-store-link))
  (when (memq 'ol-gnus org-modules)
    (setq org-modules (remq 'ol-gnus org-modules))
    (autoload 'org-gnus-open "ol-gnus")
    (defun my/org-gnus-store-link (&optional arg)
      (when (memq major-mode '(gnus-group-mode gnus-summary-mode gnus-article-mode message-mode))
        (require 'ol-gnus)
        (org-gnus-store-link arg)))
    (org-link-set-parameters "gnus" :follow #'org-gnus-open :store #'my/org-gnus-store-link))
  (when (memq 'ol-eww org-modules)
    (setq org-modules (remq 'ol-eww org-modules))
    (autoload 'org-eww-open "ol-eww")
    (org-link-set-parameters "eww" :follow #'org-eww-open)
    ;; EWW から開いた場合もリンク保存とコピー用キーを登録する。
    (if (featurep 'eww)
        (require 'ol-eww)
      (add-hook 'eww-mode-hook (lambda () (require 'ol-eww))))))

(provide '24-org)
;;; 24-org.el ends here
