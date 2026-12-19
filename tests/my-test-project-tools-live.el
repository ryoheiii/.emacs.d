;;; my-test-project-tools-live.el --- プロジェクト操作の実端末検査 -*- lexical-binding: t; -*-
;;; Commentary:
;; 外部通信を使わず、一時 Git リポジトリと実プロセスで操作結果を確かめる。
;;; Code:

(require 'ert)
(require 'cl-lib)

(defmacro my-test-project-tools--fixture (&rest body)
  "一時リポジトリ内で BODY を実行し、関連バッファを後片付けする。"
  (declare (indent 0) (debug t))
  `(let* ((directory (file-name-as-directory (make-temp-file "my-project-tools-" t)))
          (default-directory directory)
          (existing-buffers (buffer-list))
          (prog-mode-hook (remq #'my/copilot-maybe-enable prog-mode-hook)))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (should (zerop (call-process "git" nil nil nil "init" "-q" directory)))
           ,@body)
       (dolist (buffer (buffer-list))
         (when (and (not (memq buffer existing-buffers))
                    (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (string-prefix-p directory default-directory)))
           (with-current-buffer buffer
             (when-let* ((process (get-buffer-process buffer)))
               (set-process-query-on-exit-flag process nil)
               (delete-process process))
             (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory directory t))))

(defun my-test-project-tools--wait-candidates ()
  "実検索プロセスと UI の更新を待ち、候補が届いたことを検査する。"
  (interactive)
  (let ((attempts 0))
    (while (and (< attempts 200) (zerop vertico--total))
      (accept-process-output nil 0.025)
      (cl-incf attempts))
    (should (> vertico--total 0))))

(defun my-test-project-tools--minibuffer-keys ()
  "試験用の待機キーをミニバッファへ追加する。"
  (use-local-map (copy-keymap (current-local-map)))
  (local-set-key [f12] #'my-test-project-tools--wait-candidates))

(ert-deftest my-test-project-tools-live-consult-async-lifetime ()
  "入力と一時取消は通し、destroy 後と検索終了後の入力を再開しない。"
  :tags '(:tty-live)
  (require 'consult)
  (dolist (explicit-destroy '(nil t))
    (let (calls late)
      (should
       (eq (consult--with-async-f
            (lambda (action) (push action calls))
            (lambda (table)
              (setq late table)
              (funcall table "first")
              (funcall table 'cancel)
              (funcall table "second")
              (when explicit-destroy
                (funcall table 'destroy)
                (funcall table "after-destroy"))
              'complete))
           'complete))
      (should (equal (reverse calls) '("first" cancel "second" destroy)))
      (funcall late "after-return")
      (should (equal (reverse calls) '("first" cancel "second" destroy))))))

(ert-deftest my-test-project-tools-live-consult-async-nested-and-static ()
  "内側の検索終了後も外側を保ち、静的な補完テーブルには干渉しない。"
  :tags '(:tty-live)
  (require 'consult)
  (let (calls outer inner)
    (consult--with-async-f
     (lambda (action) (push (cons 'outer action) calls))
     (lambda (table)
       (setq outer table)
       (consult--with-async-f
        (lambda (action) (push (cons 'inner action) calls))
        (lambda (nested)
          (setq inner nested)
          (funcall nested "inside")))
       (funcall inner "expired-inner")
       (funcall table "outside")))
    (funcall outer "expired-outer")
    (should (equal (reverse calls)
                   '((inner . "inside") (inner . destroy)
                     (outer . "outside") (outer . destroy)))))
  (should (equal (consult--with-async-f '("static") (lambda (table) (funcall table nil)))
                 '("static"))))

(ert-deftest my-test-project-tools-live-consult-async-error-and-quit ()
  "正常な検索中のエラーと quit を伝播し、異常終了後の再入力だけを止める。"
  :tags '(:tty-live)
  (require 'consult)
  (dolist (failure '(body-error body-quit input-error))
    (let (calls late caught)
      (condition-case condition
          (consult--with-async-f
           (lambda (action)
             (push action calls)
             (when (and (eq failure 'input-error) (equal action "input"))
               (error "async fixture error")))
           (lambda (table)
             (setq late table)
             (funcall table "input")
             (if (eq failure 'body-quit)
                 (signal 'quit nil)
               (error "async fixture error"))))
        ((error quit) (setq caught condition)))
      (should (eq (car caught) (if (eq failure 'body-quit) 'quit 'error)))
      (should (equal (reverse calls) '("input" destroy)))
      (funcall late "after-failure")
      (should (equal (reverse calls) '("input" destroy))))))

(defun my-test-project-tools--diff-hl-added-p ()
  "現在のバッファに、実差分から生成された追加行の印があるなら non-nil。"
  (seq-some (lambda (overlay)
              (eq (overlay-get overlay 'diff-hl-hunk-type) 'insert))
            (overlays-in (point-min) (point-max))))

(ert-deftest my-test-project-tools-live-diff-hl-pending-timers-independent ()
  "更新前に一方のバッファを閉じても、別バッファの予約を残す。"
  :tags '(:tty-live)
  (let ((first (generate-new-buffer " *diff-hl-first*"))
        (second (generate-new-buffer " *diff-hl-second*"))
        (diff-hl-timer nil)
        first-timer second-timer)
    (unwind-protect
        (progn
          (with-current-buffer first
            (diff-hl-mode 1)
            (diff-hl-update-once)
            (setq first-timer diff-hl-timer))
          (with-current-buffer second
            (diff-hl-mode 1)
            (diff-hl-update-once)
            (setq second-timer diff-hl-timer))
          (should (timerp first-timer))
          (should (timerp second-timer))
          (should-not (eq first-timer second-timer))
          (kill-buffer first)
          (should-not (memq first-timer timer-idle-list))
          (should (memq second-timer timer-idle-list))
          (with-current-buffer second
            (should (eq second-timer diff-hl-timer))))
      (dolist (timer (list first-timer second-timer))
        (when (timerp timer) (cancel-timer timer)))
      (dolist (buffer (list first second))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest my-test-project-tools-live-diff-hl-mode-exit-cancels-update ()
  "モード終了後の更新を予約せず、次のモードへ表示処理を持ち越さない。"
  :tags '(:tty-live)
  (dolist (change '(disable major-mode))
    (with-temp-buffer
      (let ((diff-hl-timer nil) timer)
        (unwind-protect
            (progn
              (diff-hl-mode 1)
              (diff-hl-update-once)
              (setq timer diff-hl-timer)
              (should (memq timer timer-idle-list))
              (if (eq change 'disable)
                  (diff-hl-mode -1)
                (fundamental-mode))
              (should-not (memq timer timer-idle-list))
              (should-not diff-hl-timer))
          (when (timerp timer) (cancel-timer timer)))))))

(ert-deftest my-test-project-tools-live-diff-hl-partial-undo-then-revert ()
  "部分 undo の予約が終了した後も、モードを保持した revert で実差分を更新する。"
  :tags '(:tty-live)
  (my-test-project-tools--fixture
    (let ((file (expand-file-name "undo-revert.txt" directory)) expired)
      (write-region "base\n" nil file nil 'silent)
      (should (zerop (call-process "git" nil nil nil "add" "--" file)))
      (find-file file)
      (should diff-hl-mode)
      (my/diff-hl-cancel-pending-update)
      (setq buffer-undo-list nil)
      (goto-char (point-max))
      (insert "kept\n")
      (undo-boundary)
      (insert "undone\n")
      (undo-boundary)
      (undo-only 1)
      (should (buffer-modified-p))
      (should (equal (buffer-string) "base\nkept\n"))
      (setq expired diff-hl-timer)
      (should (memq expired timer-idle-list))
      ;; 実タイマーを Emacs 本来のハンドラーで発火させる。実時計には依存しない。
      (timer-event-handler expired)
      (should-not (memq expired timer-idle-list))
      (should (buffer-modified-p))
      (write-region "base\nexternal\n" nil file nil 'silent)
      ;; auto-revert と同じく、モードを維持したままディスク内容へ戻す。
      (revert-buffer t t t)
      (should (equal (buffer-string) "base\nexternal\n"))
      (should-not (eq expired diff-hl-timer))
      (should (memq diff-hl-timer timer-idle-list))
      (timer-event-handler diff-hl-timer)
      (should-not diff-hl-timer)
      (let ((attempts 0))
        (while (and (< attempts 200) (not (my-test-project-tools--diff-hl-added-p)))
          (accept-process-output nil 0.025)
          (cl-incf attempts)))
      (should (my-test-project-tools--diff-hl-added-p)))))

(ert-deftest my-test-project-tools-live-diff-hl-pending-undo-is-preserved ()
  "まだ発火していない当該バッファと別バッファの予約を、手動 callback で消さない。"
  :tags '(:tty-live)
  (let ((first (generate-new-buffer " *diff-hl-undo-first*"))
        (second (generate-new-buffer " *diff-hl-undo-second*"))
        first-timer second-timer)
    (unwind-protect
        (progn
          (dolist (buffer (list first second))
            (with-current-buffer buffer
              (diff-hl-mode 1)
              (insert "modified\n")
              (let ((undo-in-progress t)) (diff-hl-edit 1 1 0))))
          (setq first-timer (buffer-local-value 'diff-hl-timer first)
                second-timer (buffer-local-value 'diff-hl-timer second))
          (diff-hl-after-undo first)
          (should (eq first-timer (buffer-local-value 'diff-hl-timer first)))
          (should (eq second-timer (buffer-local-value 'diff-hl-timer second)))
          (should (memq first-timer timer-idle-list))
          (should (memq second-timer timer-idle-list)))
      (dolist (buffer (list first second))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest my-test-project-tools-live-magit-stage-diff-unstage ()
  "実 Git の index を Magit から変更し、差分と作業ファイルの保全を確かめる。"
  :tags '(:tty-live)
  (my-test-project-tools--fixture
    (let ((file (expand-file-name "sample.txt" directory))
          status-buffer)
      (write-region "stage fixture\n" nil file nil 'silent)
      (find-file file)
      (execute-kbd-macro (kbd "C-x G"))
      (setq status-buffer (current-buffer))
      (should (derived-mode-p 'magit-status-mode))
      ;; 未追跡一覧は遅延描画されるため、実ジャンプメニューで節を選択する。
      (execute-kbd-macro (kbd "j n s"))
      (should (equal (magit-git-string "ls-files") "sample.txt"))
      (execute-kbd-macro (kbd "d s"))
      (should (derived-mode-p 'magit-diff-mode))
      (should (string-match-p "+stage fixture" (buffer-string)))
      (execute-kbd-macro (kbd "q"))
      (should (eq (current-buffer) status-buffer))
      (execute-kbd-macro (kbd "j s u"))
      (should-not (magit-git-string "ls-files"))
      (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                     "stage fixture\n"))
      (execute-kbd-macro (kbd "q"))
      (should-not (buffer-live-p status-buffer))
      (should (equal buffer-file-name file)))))

(ert-deftest my-test-project-tools-live-diff-hl-magit-refresh ()
  "追跡中ファイルの追加行を tty margin に表示し、Magit 更新で消す。"
  :tags '(:tty-live)
  (my-test-project-tools--fixture
    (let ((file (expand-file-name "tracked.txt" directory))
          source-buffer)
      (write-region "tracked fixture\n" nil file nil 'silent)
      ;; コミットを作らず、index に登録した実ファイルを開く。
      (should (zerop (call-process "git" nil nil nil "add" "--" file)))
      (find-file file)
      (setq source-buffer (current-buffer))
      (should diff-hl-mode)
      (should diff-hl-margin-local-mode)
      ;; 初回 idle timer に依存せず、設定した実 Magit 更新フックから描画する。
      (execute-kbd-macro (kbd "C-x G g"))
      (with-current-buffer source-buffer
        (let ((attempts 0))
          (while (and (< attempts 200) (not (my-test-project-tools--diff-hl-added-p)))
            (accept-process-output nil 0.025)
            (cl-incf attempts)))
        (should (my-test-project-tools--diff-hl-added-p))
        (should (seq-some
                 (lambda (overlay)
                   (when-let* ((text (overlay-get overlay 'before-string)))
                     (equal (car-safe (get-text-property 0 'display text))
                            '(margin left-margin))))
                 (overlays-in (point-min) (point-max)))))
      (execute-kbd-macro (kbd "j s u"))
      (should-not (magit-git-string "ls-files"))
      (with-current-buffer source-buffer
        (let ((attempts 0))
          (while (and (< attempts 200) (my-test-project-tools--diff-hl-added-p))
            (accept-process-output nil 0.025)
            (cl-incf attempts)))
        (should-not (my-test-project-tools--diff-hl-added-p)))
      (execute-kbd-macro (kbd "q")))))

(ert-deftest my-test-project-tools-live-consult-project-search ()
  "実 rg/grep の検索結果からファイルへ移動し、結果画面の中止も確かめる。"
  :tags '(:tty-live)
  (my-test-project-tools--fixture
    (let ((source (expand-file-name "source.txt" directory))
          (target (expand-file-name "target.txt" directory))
          (minibuffer-setup-hook
           (cons #'my-test-project-tools--minibuffer-keys minibuffer-setup-hook)))
      (write-region "source fixture\n" nil source nil 'silent)
      (write-region "line one\nproject_search_marker\n" nil target nil 'silent)
      (find-file source)
      (execute-kbd-macro (kbd "C-x g project_search_marker <f12> RET"))
      (should (equal buffer-file-name target))
      (should (= (line-number-at-pos) 2))
      (let ((origin (current-buffer)) (origin-point (point)))
        (condition-case nil
            (execute-kbd-macro (kbd "C-x g source <f12> C-g"))
          (quit nil))
        (should (eq (current-buffer) origin))
        (should (= (point) origin-point))))))

(ert-deftest my-test-project-tools-live-consult-unsaved-multi-buffer ()
  "M-s l は 1 文字から開いたプロジェクト内の未保存本文を検索する。"
  :tags '(:tty-live)
  (my-test-project-tools--fixture
    (let ((source (expand-file-name "source.txt" directory))
          (target (expand-file-name "target.txt" directory))
          (minibuffer-setup-hook
           (cons #'my-test-project-tools--minibuffer-keys minibuffer-setup-hook))
          target-buffer)
      (write-region "origin\n" nil source nil 'silent)
      (write-region "saved\n" nil target nil 'silent)
      (setq target-buffer (find-file-noselect target))
      (with-current-buffer target-buffer
        ;; 検索中にも未保存本文を保つ。自動保存そのものは別検査の責務。
        (setq-local auto-save-visited-mode nil)
        (goto-char (point-max))
        (insert "z_unsaved_fixture\n"))
      (find-file source)
      (execute-kbd-macro (kbd "M-s l z <f12> RET"))
      (should (eq (current-buffer) target-buffer))
      (should (= (line-number-at-pos) 2))
      (should (buffer-modified-p))
      (should (equal (with-temp-buffer (insert-file-contents target) (buffer-string))
                     "saved\n"))
      ;; 同じミニバッファを次の非同期検索が再利用しても、終了済みの
      ;; M-s l の予約が閉じた source/target を検索し直さない。
      (dolist (buffer (list (get-file-buffer source) target-buffer))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (let ((fresh (expand-file-name "fresh.txt" directory)))
        (write-region "fresh_search_marker\n" nil fresh nil 'silent)
        (find-file fresh)
        (execute-kbd-macro (kbd "C-x g fresh_search_marker <f12> RET"))
        (should (equal buffer-file-name fresh))
        (should (equal (buffer-string) "fresh_search_marker\n"))))))

(ert-deftest my-test-project-tools-live-embark-file-other-window ()
  "ファイル名補完の候補へ M-a で操作し、別ウィンドウで実ファイルを開く。"
  :tags '(:tty-live)
  (my-test-project-tools--fixture
    (let ((file (expand-file-name "target.txt" directory)))
      (write-region "embark fixture\n" nil file nil 'silent)
      (switch-to-buffer (get-buffer-create " *project-tools-origin*"))
      (setq default-directory directory)
      (execute-kbd-macro (vconcat (kbd "C-x C-f") file (kbd "M-a o")))
      (should (= (length (window-list)) 2))
      (should (equal buffer-file-name file))
      (should (equal (buffer-string) "embark fixture\n")))))

(ert-deftest my-test-project-tools-live-shell-input-output ()
  "実シェルへの入力と出力表示を、端末のコマンドループから確認する。"
  :tags '(:tty-live)
  (my-test-project-tools--fixture
    (let ((explicit-shell-file-name (executable-find "sh"))
          (buffer (generate-new-buffer " *project-tools-shell*")))
      (unwind-protect
          (progn
            (shell buffer)
            (should (derived-mode-p 'shell-mode))
            (should comint-scroll-show-maximum-output)
            (execute-kbd-macro "printf 'shell_%s\\n' 'fixture'\r")
            (let ((attempts 0))
              (while (and (< attempts 200)
                          (not (string-match-p "shell_fixture" (buffer-string))))
                (accept-process-output (get-buffer-process buffer) 0.025)
                (cl-incf attempts)))
            (should (string-match-p "shell_fixture" (buffer-string)))
            (should (process-live-p (get-buffer-process buffer))))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil)
          (delete-process process))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'my-test-project-tools-live)
;;; my-test-project-tools-live.el ends here
