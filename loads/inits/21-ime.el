;;; 21-ime.el --- 日本語入力の設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; Windows の GUI は W32-IME、それ以外の OS は Mozc を使う。

;;; Code:

;;; tr-ime - Windows GUI の IME 連携
;; :if より先に straight が取得するので、宣言ごと分岐する。
(when (and IS-WINDOWS (eq window-system 'w32))
  (use-package tr-ime
    :no-require t
    :commands tr-ime-standard-install
    :functions w32-ime-initialize
    :init
    (setq default-input-method "W32-IME")
    (tr-ime-standard-install)
    (w32-ime-initialize)))

;;; mozc - Windows 以外の日本語入力
(unless IS-WINDOWS
  (use-package mozc
    ;; 必要な mozc.el に対して履歴が大きいため、初回は固定コミットだけを取得する。
    :straight (:depth 1)
    :no-require t
    :commands mozc-mode
    :init
    (setq default-input-method "japanese-mozc")
    :config
    ;; Linux の Mozc は初回に mozc/ だけを作り、親がないと入力を開始できない。
    (when IS-LINUX
      (require 'xdg)
      (with-file-modes #o700 (make-directory (xdg-config-home) t)))))

(provide '21-ime)
;;; 21-ime.el ends here
