;;; my-markdown.el --- Markdown カスタム関数群 -*- lexical-binding: t; -*-
;;; Commentary:
;; Markdown の編集補助と HTML 出力。mdh を優先し、無ければ Pandoc を使う。

;;; Code:

(declare-function markdown-export "markdown-mode")
(declare-function markdown-export-file-name "markdown-mode")
(declare-function my/flyspell-text-setup "32-navigation")

;;; HTML 出力に使うファイル
;; Markdown 用のカスタム CSS ファイルのパス
(defvar my-markdown-css-file
  (my-set-custom "css/markdown-style.css")
  "Markdown の HTML 出力に使う CSS ファイル。")

;; Markdown 用のカスタム JavaScript ファイルのパス
(defvar my-markdown-js-file
  (my-set-custom "js/markdown-script.js")
  "Markdown の HTML 出力に使う JavaScript ファイル。")

;; CSS の内容を読む。HTML への埋め込みは 25-markdown.el で行う。
(defun my-markdown-load-css ()
  "Markdown 用 CSS の内容を文字列で返す。ファイルが無ければ nil。"
  (when (file-exists-p my-markdown-css-file)
    (with-temp-buffer
      (insert-file-contents my-markdown-css-file)
      (buffer-string))))

;; C-c TAB の制御を変更する関数
(defun my-markdown-insert-tab ()
  "C-c TAB を押したときに 4 スペースを挿入する"
  (interactive)
  (insert "    "))

;; Pandoc コマンドの設定（遅延構築: 初回参照時にサブプロセスでバージョン取得）
(defun my-get-pandoc-version ()
  "Pandoc のメジャーバージョンを整数で返す。取得できなければ nil。"
  (with-temp-buffer
    (when (eq 0 (condition-case nil
                    (call-process "pandoc" nil '(t nil) nil "--version")
                  (file-error nil)))
      (goto-char (point-min))
      (when (looking-at "pandoc[ \t]+\\([0-9]+\\)\\.[0-9]+")
        (string-to-number (match-string 1))))))

(defvar my-markdown-pandoc-command nil
  "Pandoc のコマンドと引数のリスト。初回参照時に遅延構築される。")

(defun my-markdown-pandoc-command ()
  "Pandoc コマンドを遅延構築して返す。"
  (or my-markdown-pandoc-command
      (setq my-markdown-pandoc-command
            (let ((pandoc-ver (my-get-pandoc-version)))
              ;; markdown-mode は文字列を空白で分割するため、パスは個別の引数で渡す。
              (list "pandoc" "-s" "--number-sections" "--toc" "--toc-depth=3"
                    (if (and pandoc-ver (>= pandoc-ver 3))
                        "--embed-resources"
                      "--self-contained")
                    "-f" "markdown" "-t" "html5"
                    "--css" my-markdown-css-file
                    "--include-after-body" my-markdown-js-file)))))

(defvar markdown-command)
(defvar markdown-command-needs-filename)
(defvar markdown-export-kill-buffer)
(defvar markdown-before-export-hook)

(defun my/markdown-quote-pandoc-args (original &rest args)
  "ファイル名を渡す設定で Pandoc がシェル経由になる場合だけ引数を引用する。"
  (if (and markdown-command-needs-filename
           (consp markdown-command)
           (eq markdown-command my-markdown-pandoc-command))
      (let ((markdown-command (mapconcat #'shell-quote-argument markdown-command " ")))
        (apply original args))
    (apply original args)))

(defun my/markdown-run-mdh (mdh source output log-buffer)
  "MDH で SOURCE を変換し、成功時だけ OUTPUT を更新する。ログは LOG-BUFFER に残す。"
  ;; シンボリックリンクを置き換えず、実際の出力先と同じ場所で変換する。
  (let ((target (file-truename output)))
    (when (or (file-equal-p source target)
              (not (file-writable-p target))
              (and (file-exists-p target) (not (file-regular-p target))))
      (user-error "HTML の出力先を確認してください: %s" output))
    (let ((temp (make-temp-file (expand-file-name ".mdh-" (file-name-directory target))
                                nil ".html")))
      (unwind-protect
          (let ((status (process-file mdh nil log-buffer nil source "-o" temp)))
            (unless (and (eq status 0) (file-regular-p temp)
                         (> (file-attribute-size (file-attributes temp)) 0))
              (display-buffer log-buffer)
              (user-error "mdh の変換に失敗しました（%s）。*mdh* を確認してください" status))
            (set-file-modes temp (logand #o777 (or (file-modes target)
                                                   (logand #o666 (default-file-modes)))))
            (rename-file temp target t))
        (when (file-exists-p temp) (delete-file temp))))))

(defun my/markdown-export-preserving-restriction (output)
  "原稿全体を退避して、表示範囲だけを OUTPUT に変換する。"
  (if (not (buffer-narrowed-p))
      (markdown-export output)
    ;; markdown-export は表示範囲を退避し、変更時は全文を消して書き戻す。
    ;; 退避時だけ範囲を広げ、変換前のフックからは従来の範囲に戻す。
    (let* ((start (point-min))
           (end (point-max))
           (markdown-before-export-hook
            (cons (lambda () (narrow-to-region start end)) markdown-before-export-hook)))
      (save-restriction
        (widen)
        (markdown-export output))
      ;; 全消去でマーカーも移動するので、元の範囲を位置で復元する。
      (narrow-to-region start end))))

(defun my/markdown-export-pandoc (output)
  "原稿の表示範囲を保ち、変換に成功したときだけ OUTPUT を更新する。"
  (let ((source (current-buffer))
        (html (find-file-noselect output)))
    ;; 失敗時に部分出力や変換用の一時編集が自動保存されないよう、双方を戻す。
    ;; HTML バッファの終了は変更の確定後まで待つ。
    (with-current-buffer html
      (let ((markdown-export-kill-buffer nil)
            (buffer-read-only buffer-read-only))
        (atomic-change-group
          (with-current-buffer source
            (atomic-change-group
              (my/markdown-export-preserving-restriction output))))))
    (when markdown-export-kill-buffer (kill-buffer html))
    output))

(defun my-markdown-export (&optional force-pandoc)
  "現在のファイルを mdh で HTML に変換する。
mdh では未保存の変更を先に保存する。mdh がない場合や FORCE-PANDOC
（対話時は prefix 引数）が非 nil の場合は、従来の `markdown-export' を使う。
mdh の実行失敗は *mdh* バッファに表示する。"
  (interactive "P")
  (unless buffer-file-name
    (user-error "先に Markdown をファイルへ保存してください"))
  (let* ((source (expand-file-name buffer-file-name))
         (output (markdown-export-file-name ".html"))
         (output-buffer (find-buffer-visiting output))
         (mdh (unless (or force-pandoc (file-remote-p source))
                (executable-find "mdh"))))
    ;; markdown-export も変換前に出力先のバッファを消去するため、分岐前に検査する。
    (when (and output-buffer (buffer-modified-p output-buffer))
      (user-error "出力先の HTML バッファに未保存の変更があります"))
    (when (or (eq output-buffer (current-buffer)) (file-equal-p source output))
      (user-error "HTML の出力先が元の Markdown と同じです: %s" output))
    (if (not mdh)
        (progn
          (message "従来の Markdown 変換（Pandoc）を使用します")
          (my/markdown-export-pandoc output))
      (let ((log-buffer (get-buffer-create "*mdh*"))
            (default-directory (file-name-directory source)))
        (save-buffer)
        (with-current-buffer log-buffer
          (let ((inhibit-read-only t)) (erase-buffer)))
        ;; シェルを介さず、空白や日本語を含むパスをそのまま引数で渡す。
        (my/markdown-run-mdh mdh source output log-buffer)
        (when output-buffer
          (with-current-buffer output-buffer (revert-buffer t t)))
        (message "mdh: %s" output)
        output))))

(defun my/markdown-setup ()
  "Markdown バッファでスペルチェック、折り返し、見出し操作などを有効にする。"
  (my/flyspell-text-setup)              ; 小さなバッファで辞書があるときにチェック
  (visual-line-mode 1)                 ; ソフト折り返し
  (display-line-numbers-mode 1)        ; 行番号
  (outline-minor-mode 1)               ; 見出し折りたたみ
  (electric-pair-local-mode 1)         ; 括弧補完をこのバッファだけで有効化
  (setq-local markdown-indent-on-enter t))

;; 折りたたみ `<details>` を挿入
(defun markdown-insert-details ()
  "<summary> を含む <details> 要素を挿入する。"
  (interactive)
  (insert "<details><summary>text</summary><div>\n\n</div></details>"))

(provide 'my-markdown)
;;; my-markdown.el ends here
