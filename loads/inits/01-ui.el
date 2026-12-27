;;; 01-ui.el --- UI 設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; 行・列の表示、選択文字列の検索、GUI 用フォントを設定する。

;;; Code:

;; tty 専用ビルドには存在しない GUI 用 API をコンパイラへ伝える。
(declare-function set-fontset-font "fontset.c")

;;; 位置表示と確認・評価結果
(column-number-mode t)                  ; カーソル位置の列番号表示
(line-number-mode t)                    ; カーソル位置の行番号表示
(setq frame-title-format (format "%%f - Emacs@%s" (system-name))) ; タイトルバーにフルパス表示
(setq use-short-answers t)              ; yes/no の確認を y/n で答えられるようにする
(setq eval-expression-print-length nil) ; M-: の結果表示でリストの要素数を省略しない

;;; インデントと行の扱い
(setq-default tab-width 4
              indent-tabs-mode nil)

;; 行番号表示
(global-display-line-numbers-mode t)

;; 行設定
(setq kill-whole-line t)                ; 行の先頭でC-kを一回押すだけで行全体を消去する
(setq require-final-newline t)          ; 保存時に最終改行を自動付与(POSIX 準拠)

;;; 選択文字列からの検索
(defun my/isearch-from-region (orig-fn &rest args)
  "選択文字列で検索を始める。履歴の登録は isearch 自身に任せる。"
  ;; 再帰編集では戻った時点で検索が終わっている。検索語を自前で取り込む
  ;; コマンドも対象外にして、同じ語が二度入力されるのを防ぐ。
  (if (and (use-region-p) (/= (point) (mark))
           (not (nth 3 args))
           (not (memq this-command '(isearch-forward-thing-at-point
                                     isearch-forward-symbol-at-point))))
      (let* ((start (region-beginning))
             (end (region-end))
             (text (buffer-substring-no-properties start end)))
        (deactivate-mark)
        (apply orig-fn args)
        ;; 中止時の復帰位置を isearch が記録した後に、検索方向の端へ移る。
        (goto-char (if isearch-forward end start))
        ;; 正規表現検索でも選択部分は文字どおりに検索する。
        (setq isearch-string (if isearch-regexp (regexp-quote text) text)
              isearch-message (mapconcat #'isearch-text-char-description isearch-string ""))
        ;; Migemo は後方検索の初回に現在位置も照合する。選択部分自身を
        ;; 再び拾わないよう、通常の繰り返し検索と同じコマンドとして呼ぶ。
        (let ((this-command (if isearch-forward
                                'isearch-repeat-forward
                              'isearch-repeat-backward)))
          (funcall this-command)))
    (apply orig-fn args)))

(advice-add 'isearch-mode :around #'my/isearch-from-region)

;;; フォント設定
;; Ricty Diminished Discord フォントの設定
;; インストール: sudo apt install fonts-ricty-diminished
;; daemon 起動では初期化時に GUI がないため、通常起動時の即時適用に加えて
;; server-after-make-frame-hook でクライアントフレーム生成時にも適用する
(defun my/setup-fonts ()
  "GUI フレームへ基本フォントと日本語フォントセット(幅統一)を適用する。"
  (when (display-graphic-p)
    (let ((font-name "Ricty Diminished Discord")
          (font-size 15))
      ;; 基本フォントの設定
      (set-face-attribute 'default nil :font (format "%s-%d" font-name font-size))
      ;; 日本語フォントの設定(幅を統一)
      (dolist (charset '(japanese-jisx0208
                         japanese-jisx0212
                         katakana-jisx0201
                         unicode))
        (set-fontset-font t charset (font-spec :family font-name))))))
(my/setup-fonts)
(add-hook 'server-after-make-frame-hook #'my/setup-fonts)

(provide '01-ui)
;;; 01-ui.el ends here
