;;; 21-ime.el --- 日本語入力の設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; 端末と GUI で Mozc を使う。

;;; Code:

(use-package mozc
  ;; 必要な mozc.el に対して履歴が大きいため、初回は固定コミットだけを取得する。
  :straight (:depth 1)
  :no-require t
  :commands mozc-mode
  :init
  (setq default-input-method "japanese-mozc")
  :config
  ;; Mozc は初回に mozc/ だけを作り、親がないと入力を開始できない。
  (require 'xdg)
  (with-file-modes #o700 (make-directory (xdg-config-home) t)))

(provide '21-ime)
;;; 21-ime.el ends here
