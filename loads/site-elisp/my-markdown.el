;;; my-markdown.el --- Markdown カスタム関数群 -*- lexical-binding: t; -*-
;;; Commentary:
;; Markdown の編集補助と HTML 出力。mdh を優先し、無ければ Pandoc を使う。

;;; Code:

(declare-function markdown-standalone "markdown-mode")
(declare-function markdown-export-file-name "markdown-mode")
(declare-function my/flyspell-text-setup "32-navigation")
(defvar my/flyspell-auto-enabled)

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
(defvar my/markdown-default-command)
(defvar markdown-command-needs-filename)
(defvar markdown-export-kill-buffer)
(defvar markdown-before-export-hook)
(defvar markdown-after-export-hook)
(defvar my/preserve-trailing-whitespace)

(defun my/markdown-quote-pandoc-args (original &rest args)
  "既定の Pandoc 引数を変換時に解決し、シェル経由の場合だけ引用する。"
  (let ((markdown-command (if (eq markdown-command my/markdown-default-command)
                              (my-markdown-pandoc-command)
                            markdown-command)))
    (when (and markdown-command-needs-filename
               (consp markdown-command)
               (eq markdown-command my-markdown-pandoc-command))
      (setq markdown-command (mapconcat #'shell-quote-argument markdown-command " ")))
    (apply original args)))

(defun my/markdown-output-stamp (file)
  "更新時刻を維持した差し替えも検出できるよう、FILE の状態を返す。"
  ;; 出力先も新しいリンク先も未作成なら、ファイル属性だけでは区別できない。
  (let ((target (file-truename file)))
    (cons target (file-attribute-collect (file-attributes target)
                                         'modification-time 'status-change-time 'size
                                         'device-number 'inode-number))))

(defun my/markdown-run-mdh (mdh source output log-buffer)
  "MDH で SOURCE を変換し、成功時だけ OUTPUT を更新する。ログは LOG-BUFFER に残す。"
  ;; シンボリックリンクを置き換えず、実際の出力先と同じ場所で変換する。
  (let* ((target (file-truename output))
         (before (my/markdown-output-stamp target)))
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
            ;; 外部コマンドの待機中に、別の Emacs やフックが編集を始める場合がある。
            (let ((html (find-buffer-visiting target)))
              (when (or (and html (buffer-modified-p html))
                        (stringp (file-locked-p target))
                        (not (equal before (my/markdown-output-stamp output))))
                (user-error "出力先の HTML が編集中または更新済みです: %s" output)))
            (set-file-modes temp (logand #o777 (or (file-modes target)
                                                   (logand #o666 (default-file-modes)))))
            (rename-file temp target t))
        (when (file-exists-p temp) (delete-file temp))))))

(defun my/markdown-standalone (output)
  "ファイル入力の外部コマンドにも編集中の内容と範囲を渡す。"
  (if (and markdown-command-needs-filename
           (or (stringp markdown-command) (stringp (car-safe markdown-command)))
           (or (buffer-modified-p) (buffer-narrowed-p) (use-region-p)))
      (let ((input (make-nearby-temp-file "markdown-" nil ".md")))
        (unwind-protect
            (let ((buffer-file-name input))
              (when (use-region-p) (narrow-to-region (region-beginning) (region-end)))
              (write-region (point-min) (point-max) input nil 'silent)
              (markdown-standalone output))
          (delete-file input)))
    (markdown-standalone output)))

(defun my/markdown-render-html (html)
  "現在の原稿を HTML バッファに変換し、変換用の編集だけを取り消す。"
  ;; markdown-export は未保存の原稿を全消去して再挿入するため、本文中の
  ;; マーカーや強調範囲を壊す。同じ markdown-standalone で変換し、
  ;; フックなどが加えた一時的な変更だけを成功・失敗ともに取り消す。
  (save-excursion
    (save-restriction
      (let ((changes (prepare-change-group))
            ;; 変換用の一時編集で文字数が増えても、原稿の自動チェックは続ける。
            (my/flyspell-auto-enabled nil)
            (buffer-auto-save-file-name nil))
        (unwind-protect
            (progn
              (activate-change-group changes)
              (run-hooks 'markdown-before-export-hook)
              (my/markdown-standalone (buffer-name html)))
          (cancel-change-group changes))))))

(defun my/markdown-export-pandoc (output)
  "原稿の表示範囲を保ち、変換に成功したときだけ OUTPUT を更新する。"
  (let* ((source (current-buffer))
         (html (find-file-noselect output))
         (before (my/markdown-output-stamp output))
         ;; 変換中にフォーカスを失っても、原稿の一時編集や部分出力を保存しない。
         (auto-save-visited-predicate (my/auto-save-visited-except source html)))
    (with-current-buffer html
      (let ((buffer-read-only buffer-read-only)
            (buffer-auto-save-file-name nil))
        (atomic-change-group
          (with-current-buffer source
            (my/markdown-render-html html))
          (run-hooks 'markdown-after-export-hook)
          (unless (equal before (my/markdown-output-stamp output))
            (user-error "変換中に出力先の HTML が更新されました: %s" output))
          ;; <pre> などの行末空白は変換結果の一部。
          (let ((my/preserve-trailing-whitespace t))
            (save-buffer)))))
    (when (buffer-modified-p) (save-buffer))
    (when markdown-export-kill-buffer (kill-buffer html))
    output))

(defun my-markdown-export (&optional force-pandoc)
  "現在のファイルを mdh で HTML に変換する。
mdh では未保存の変更を先に保存する。mdh がない場合や FORCE-PANDOC
（対話時は prefix 引数）が非 nil の場合は、Pandoc を使う。
mdh の実行失敗は *mdh* バッファに表示する。"
  (interactive "P")
  (unless buffer-file-name
    (user-error "先に Markdown をファイルへ保存してください"))
  (let* ((source (expand-file-name buffer-file-name))
         (output (markdown-export-file-name ".html"))
         (output-buffer (find-buffer-visiting output))
         (mdh (unless (or force-pandoc (file-remote-p source))
                (executable-find "mdh"))))
    ;; どちらの変換でも、出力先の未保存の編集や原稿を上書きしない。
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
        (when (buffer-live-p output-buffer)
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
