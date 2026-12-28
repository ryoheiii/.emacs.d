;;; my-node-path.el --- Node.js の実行パス検出 -*- lexical-binding: t; -*-
;;; Commentary:
;; 35-copilot.el から呼ぶ Node.js の検出処理。
;; 呼び出し元との互換性のため、既存の my/copilot- 関数名を維持する。
;; PATH の更新は my/copilot-setup-node-path を呼んだときだけ行う。

;;; Code:

(require 'subr-x)

(defun my/copilot--prepend-to-path (dir)
  "DIR を `exec-path' と環境変数 PATH の先頭に移動する.
既に存在する場合は一度除去してから先頭に再挿入し、優先順を保証する."
  (when (and dir (file-directory-p dir))
    ;; 既存エントリを除去してから先頭に追加
    (setq exec-path (delete dir exec-path))
    (push dir exec-path)
    (let* ((current (or (getenv "PATH") ""))
           (entries (split-string current path-separator t))
           (cleaned (delete dir entries)))
      (setenv "PATH" (string-join (cons dir cleaned) path-separator)))))

(defun my/copilot--read-nvm-alias (file)
  "FILE が読み出せる通常ファイルなら、前後の空白を除いた内容を返す。
別名のディレクトリや削除済みのファイルは読み飛ばし、他の導入先を探す。"
  (condition-case nil
      (when (file-regular-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (string-trim (buffer-string))))
    (file-error nil)))

(defun my/copilot--resolve-nvm-alias (alias-value nvm-dir &optional depth)
  "ALIAS-VALUE を再帰的に解決し、バージョン文字列を返す.
NVM-DIR は nvm のルート。DEPTH はループ防止用（最大 10）.
数値バージョン（例: \"22\", \"v22.14.0\"）はそのまま返す。
名前エイリアス（例: \"lts/*\", \"node\"）は NVM-DIR/alias/ から再帰解決する。"
  (let ((depth (or depth 0)))
    (when (< depth 10)
      (cond
       ;; 数値バージョン → そのまま返す
       ((string-match-p "\\`v?[0-9]+\\(?:\\.[0-9]+\\)*\\'" alias-value)
        alias-value)
       ;; 名前エイリアス → NVM-DIR/alias/<name> を読んで再帰
       ((not (string-empty-p alias-value))
        (when-let* ((alias-file (expand-file-name (concat "alias/" alias-value) nvm-dir))
                    (next (my/copilot--read-nvm-alias alias-file)))
          (my/copilot--resolve-nvm-alias next nvm-dir (1+ depth))))))))

(defun my/copilot--nvm-bin (root)
  "ROOT の default 別名に一致する最新の Node.js の bin を返す。"
  (when-let* ((alias (my/copilot--read-nvm-alias (expand-file-name "alias/default" root)))
              (resolved (my/copilot--resolve-nvm-alias alias root))
              (version (concat "v" (string-remove-prefix "v" resolved)))
              (dir (expand-file-name "versions/node" root))
              (pattern (rx bos "v" (+ digit) "." (+ digit) "." (+ digit) eos))
              (names (condition-case nil (directory-files dir nil pattern t)
                       (file-error nil))))
    ;; 親パスを glob 展開せず、版名だけを数値順に比較する。v22.1 は v22.10 に一致しない。
    (let (latest)
      (dolist (name names)
        (when (and (or (equal version name) (string-prefix-p (concat version ".") name))
                   (or (not latest) (string-version-lessp latest name))
                   ;; 導入途中で bin だけがあっても、動く版を隠さない。
                   (let ((exec-path (list (file-name-concat dir name "bin"))))
                     (executable-find "node")))
          (setq latest name)))
      (when latest (file-name-concat dir latest "bin")))))

(defun my/copilot-setup-node-path ()
  "Node.js のパスを検出し PATH 先頭に追加する.
優先順: fnm > nvm > emacs-setup.sh --setup-node のオフライン導入先。
低優先度から処理し、最後に追加したものが先頭に来る.
バージョンマネージャを使っている環境ではそちらの選択を優先し、
スクリプトで入れた実体はフォールバックとして扱う."
  ;; 1. emacs-setup.sh --setup-node が作るシンボリックリンク (最低優先度)
  (my/copilot--prepend-to-path (expand-file-name ".local/node/bin" "~"))
  ;; 2. nvm（フォールバック: default エイリアスから解決）
  (my/copilot--prepend-to-path
   (my/copilot--nvm-bin (or (getenv "NVM_DIR") (expand-file-name ".nvm" "~"))))
  ;; 3. fnm（最優先: 最後に prepend → PATH の先頭に来る）
  (my/copilot--prepend-to-path
   (expand-file-name ".local/share/fnm/aliases/default/bin" "~")))

(provide 'my-node-path)
;;; my-node-path.el ends here
