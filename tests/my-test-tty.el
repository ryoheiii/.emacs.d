;;; my-test-tty.el --- tty ロード条件の回帰テスト  -*- lexical-binding: t; -*-
;;; Commentary:
;; バッチ起動時の非 GUI 分岐と tty 向けロード条件を検証する。
;; GUI 限定 feature の未ロード検査は、after-init 未発火の純ロード状態に限定した
;; 即時ロード（:demand 追加や無条件 require の混入）を検出するための検査である。
;; :if ガードの削除自体は :defer/:hook 遅延によりバッチでは観測できないため、
;; その検出は実 pty で全タイマーを発火させる my-test-tty-live.el 側が担う。
;; 同様に、遅延パッケージの :custom(doom-modeline-icon 等)は未ロードのバッチでは
;; unbound のままで検査が空振りするため、値の検証も my-test-tty-live.el で行う
;; (560da6d の revert 実証でバッチ側検査が緑のままになることを確認済み)。
;; nerd-icons は after-init 発火後に doom-modeline-core から無条件に require されるため、
;; 本ファイルの未ロード検査を実 tty(:tty-live)へそのまま転用してはならない。
;; pixel-scroll は組み込みで他経路からロードされ得るため、検査対象外とする。

;;; Code:

(require 'ert)

(ert-deftest my-test-tty-conditional-packages ()
  "ロードだけでなく、使わないパッケージの初回取得も避ける。"
  :tags '(:tty)
  (dolist (entry `(("corfu-terminal" . ,(not (featurep 'tty-child-frames)))
                   ("tr-ime" . nil)
                   ("mozc" . ,(not IS-WINDOWS))
                   ("xclip" . ,(getenv "DISPLAY"))))
    (ert-info ((car entry))
      (should (eq (and (gethash (car entry) straight--recipe-cache) t)
                  (and (cdr entry) t)))))
  (unless IS-WINDOWS
    (should (equal 1 (plist-get (gethash "mozc" straight--recipe-cache) :depth)))
    (should (locate-library "mozc"))))

(ert-deftest my-test-tty-copilot-chat-public-cache ()
  "他の利用者にも開かれた保存先では Chat の自動ロードも登録しない。"
  :tags '(:tty)
  (skip-unless (and (not IS-WINDOWS) (my/copilot-available-p)))
  (let* ((cache (make-temp-file "my-test-chat-" t))
         (chat (expand-file-name "copilot-chat" cache)))
    (unwind-protect
        (with-temp-buffer
          (make-directory chat)
          (set-file-modes chat #o755)
          (let ((status
                 (call-process
                  (expand-file-name invocation-name invocation-directory)
                  nil (current-buffer) nil "-Q" "--batch"
                  "--eval" (prin1-to-string
                            `(setq user-emacs-directory ,user-emacs-directory
                                   my-cache-dir ,(file-name-as-directory cache)
                                   my-straight-base-dir-override ,straight-base-dir
                                   native-comp-jit-compilation nil))
                  "-l" (my-set-emacs "early-init.el") "-l" (my-set-emacs "init.el")
                  "--eval" "(unless (and (featurep '35-copilot) (commandp 'copilot-mode)
                                         (not (commandp 'copilot-chat-display))
                                         (not (gethash \"copilot-chat\" straight--recipe-cache)))
                                (kill-emacs 2))")))
            (ert-info ((buffer-string))
              (should (eql status 0))
              (should (search-backward "Chat を無効" nil t))))
          (should (= (file-modes chat) #o755)))
      (delete-directory cache t))))

;;; 端末向け Corfu
(ert-deftest my-test-tty-corfu-terminal-enabled ()
  :tags '(:tty)
  (if (featurep 'tty-child-frames)
      (should-not (featurep 'corfu-terminal))
    (should (featurep 'corfu-terminal))
    (should (default-value 'corfu-terminal-mode))))

;;; GUI 限定 feature
(defconst my-test-tty--gui-only-features
  '(pulsar
    spacious-padding
    nerd-icons
    nerd-icons-completion
    nerd-icons-dired
    nyan-mode)
  "after-init 未発火の非 GUI 起動でロードされてはならない feature。
corfu-popupinfo は tty 子フレームで有効にするため対象外とする。")

(ert-deftest my-test-tty-gui-only-features-not-loaded ()
  :tags '(:tty)
  (dolist (feature my-test-tty--gui-only-features)
    (should-not (featurep feature))))

;;; xclip の遅延ロード
(ert-deftest my-test-tty-xclip-deferred ()
  :tags '(:tty)
  ;; 条件が成立する環境でも 0.5 秒の idle timer 前は未ロードが正しい。
  ;; 条件一致だけを根拠に、ロード済みであることを期待してはならない。
  (should-not (featurep 'xclip)))

(ert-deftest my-test-tty-save-flash-and-bell-preserve-face ()
  "保存通知の局所 remap を戻し、ベルと交差しても元の配色を壊さない。"
  :tags '(:tty)
  (require 'mode-line-bell)
  (require 'face-remap)
  (let ((foreground (face-attribute 'mode-line :foreground))
        (background (face-attribute 'mode-line :background))
        (my/auto-save-visited-in-progress nil)
        (my/mode-line-flash-timer nil)
        (mode-line-bell--flashing nil))
    ;; Emacs 29 以降の選択中モードラインも、通知を重ねる mode-line を継承する。
    ;; batch では描画色そのものを取得できないため、実テーマの継承と背景を検査する。
    (let ((inherit (face-attribute 'mode-line-active :inherit)))
      (should (or (eq inherit 'mode-line)
                  (and (listp inherit) (memq 'mode-line inherit)))))
    (should (eq (face-attribute 'mode-line-active :background) 'unspecified))
    (unwind-protect
        (dolist (order '(save-first bell-first))
          (set-face-attribute 'mode-line nil :foreground "white" :background "black")
          (with-temp-buffer
            ;; 既存の局所装飾まで消す「復元」も失敗させる。
            (face-remap-add-relative 'mode-line :foreground "orange")
            (let ((before (copy-tree face-remapping-alist)))
              (when (eq order 'bell-first) (mode-line-bell--begin-flash))
              (my/flash-mode-line-on-save)
              (when (eq order 'save-first) (mode-line-bell--begin-flash))
              (let ((timer my/mode-line-flash-timer)
                    (flash-spec
                     (car (member '(:background "dark green")
                                  (cdr (assq 'mode-line face-remapping-alist))))))
                (should flash-spec)
                (should (local-variable-p 'face-remapping-alist))
                (should (timerp timer))
                ;; 連続入力で idle にならなくても色を戻す。
                (should (memq timer timer-list))
                (cancel-timer timer)
                ;; 別バッファに移ってから発火しても、保存元の cookie を除去する。
                (with-temp-buffer (funcall (timer--function timer)))
                (should-not my/mode-line-flash-timer)
                (should-not (memq flash-spec (cdr (assq 'mode-line face-remapping-alist))))
                (should (equal face-remapping-alist before)))
              (mode-line-bell--end-flash)
              (should (equal (face-attribute 'mode-line :foreground) "white"))
              (should (equal (face-attribute 'mode-line :background) "black"))
              (should (equal (face-attribute 'mode-line-active :background nil t) "black")))))
      (when (timerp my/mode-line-flash-timer)
        (cancel-timer my/mode-line-flash-timer))
      (set-face-attribute 'mode-line nil :foreground foreground :background background))))

(ert-deftest my-test-tty-save-flash-after-source-killed ()
  "保存元を閉じた後の callback はエラーを出さず、別バッファの装飾を保つ。"
  :tags '(:tty)
  (require 'face-remap)
  (let ((source (generate-new-buffer " *save-flash-source*"))
        (other (generate-new-buffer " *save-flash-other*"))
        (my/auto-save-visited-in-progress nil)
        (my/mode-line-flash-timer nil)
        timer other-timer other-before)
    (unwind-protect
        (progn
          (with-current-buffer other
            (face-remap-add-relative 'mode-line :background "blue")
            (setq other-before (copy-tree face-remapping-alist)))
          (with-current-buffer source
            (my/flash-mode-line-on-save)
            (should (member '(:background "dark green")
                            (cdr (assq 'mode-line face-remapping-alist))))
            (setq timer my/mode-line-flash-timer))
          (should (timerp timer))
          ;; 続けて保存した別のバッファも個別に光らせる。
          (with-current-buffer other
            (my/flash-mode-line-on-save)
            (setq other-timer my/mode-line-flash-timer)
            (should (timerp other-timer))
            (should-not (eq timer other-timer)))
          (kill-buffer source)
          (should-not (buffer-live-p source))
          (cancel-timer timer)
          (with-current-buffer other
            (funcall (timer--function timer))
            (should (eq other-timer my/mode-line-flash-timer))
            (cancel-timer other-timer)
            (funcall (timer--function other-timer))
            (should (equal face-remapping-alist other-before)))
          (should-not my/mode-line-flash-timer))
      (when (timerp timer) (cancel-timer timer))
      (when (timerp other-timer) (cancel-timer other-timer))
      (dolist (buffer (list source other))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'my-test-tty)
;;; my-test-tty.el ends here
