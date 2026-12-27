;;; 10-functions.el --- ユーティリティ関数集 -*- lexical-binding: t; -*-
;;; Commentary:
;; パッケージ判定、ファイル名のコピー、ウィンドウ操作の共通関数。

;;; Code:

;; 遅延ロード先とプラットフォーム固有定義をコンパイラへ伝える。
(declare-function package-built-in-p "package")

;;; `straight.el` 判定
(defun my/should-use-straight (package)
  "指定した PACKAGE が `straight.el` で管理すべきかを判定する関数。
`t` なら `straight t`、`nil` なら `straight nil` を追加すべき。"
  (interactive
   (list (intern (completing-read "パッケージ名: " obarray))))
  (require 'package)
  (let* ((library (locate-library (symbol-name package)))
         ;; lisp-directory はコアライブラリの配置先を指す組み込み変数。
         (is-built-in (or (package-built-in-p package)
                          (and library (file-in-directory-p library lisp-directory)))))
    (if is-built-in
        (progn
          (message "%s は Emacs に組み込み済みです。`:straight nil` を指定してください。" package)
          nil)
      (progn
        (message "%s は外部パッケージです。`:straight t` を指定してください。" package)
        t))))

;;; ファイル関連
;;;; ファイルパス・ファイル名をキルリングへ保存
(defun my/copy-to-clipboard-and-message (text message)
  "TEXT をキルリングへ保存し、ミニバッファに MESSAGE を表示する。"
  (kill-new text)
  (message "%s" message))

(defun my/copy-file-path ()
  "現在のファイルの絶対パスをキルリングへ保存し、ミニバッファに表示する。"
  (interactive)
  (when buffer-file-name
    (my/copy-to-clipboard-and-message (file-truename buffer-file-name)
                                      (format "ファイルの絶対パスをコピーしました: %s" buffer-file-name))))

(defun my/copy-file-name ()
  "現在のファイル名をキルリングへ保存し、ミニバッファに表示する。"
  (interactive)
  (when buffer-file-name
    (let ((file-name (file-name-nondirectory buffer-file-name)))
      (my/copy-to-clipboard-and-message file-name
                                        (format "ファイル名をコピーしました: %s" file-name)))))

;;; ウィンドウ管理
(defun my/split-window-n (count split size)
  "SIZE で残りの大きさを測り、SPLIT で COUNT 個に分割する。失敗時は元に戻す。"
  (unless (and (integerp count) (>= count 2))
    (user-error "分割数は 2 以上の整数を指定してください"))
  (let ((before (and (> count 2) (current-window-configuration))))
    (unwind-protect
        (progn
          (while (> count 2)
            (funcall split (- (max 1 (/ (funcall size) count))))
            (setq count (1- count)))
          (prog1 (funcall split) (setq before nil)))
      (when before (set-window-configuration before)))))

(defun my/split-window-vertically-n (count)
  "現在のウィンドウを上下に COUNT 個へ分割する。"
  (interactive (list (if current-prefix-arg
                         (prefix-numeric-value current-prefix-arg) 2)))
  (my/split-window-n count #'split-window-vertically #'window-total-height))

(defun my/split-window-horizontally-n (count)
  "現在のウィンドウを左右に COUNT 個へ分割する。"
  (interactive (list (if current-prefix-arg
                         (prefix-numeric-value current-prefix-arg) 2)))
  (my/split-window-n count #'split-window-horizontally #'window-total-width))

;; 他のウィンドウへ移動、または新規分割
(defun my/other-window-or-split ()
  "次のウィンドウへ移動する。1 枚しかない場合は先に左右へ分割する。"
  (interactive)
  (when (one-window-p)
    (if (>= (window-body-width) 270)
        (my/split-window-horizontally-n 3)
      (split-window-horizontally)))
  (other-window 1))

;; ウィンドウリサイズ機能
(defun my/window-resizer ()
  "キー入力で現在のウィンドウの大きさを調整する。
[f] → 増加, [b] ← 減少, [n] ↓ 増加, [p] ↑ 減少, 他のキーで終了。"
  (interactive)
  ;; タブバーやメニューバーの有無にかかわらず、分割領域の端で判定する。
  (let ((dx (if (window-at-side-p nil 'left) 1 -1))
        (dy (if (window-at-side-p nil 'top) 1 -1))
        c)
    (catch 'end-flag
      (while t
        (setq c (read-key "サイズ調整: f→ b← n↓ p↑ / 他のキーで終了"))
        (cond
         ;; ウィンドウが1つだけならリサイズしない
         ((one-window-p)
          (message "ウィンドウが一つだけなので、大きさを変更できません。")
          (throw 'end-flag t))
         ;; 横幅変更
         ((eq c ?f) (ignore-errors (enlarge-window-horizontally dx)))
         ((eq c ?b) (ignore-errors (shrink-window-horizontally dx)))
         ;; 高さ変更
         ((eq c ?n) (ignore-errors (enlarge-window dy)))
         ((eq c ?p) (ignore-errors (shrink-window dy)))
         ;; それ以外のキーなら終了
         (t
          (message "サイズ調整を終了しました")
          (throw 'end-flag t)))))))

(provide '10-functions)
;;; 10-functions.el ends here
