;;; my-test-large-file-live.el --- 単一の巨大 C ファイルを実端末で検証 -*- lexical-binding: t; -*-
;;; Commentary:
;; MY_LARGE_FILE_LINES 行の合成 C ソースを作り、実キー操作、undo、保存、
;; 次の起動での内容一致を検査する。通常の make test には含めない。
;; 数百万行でもテスト生成時に巨大な Lisp リストを作らない。
;; 時間は機種依存の合否条件にせず、Emacs 自身の CPU 時間として報告する。
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'corfu)
(require 'my-test-startup)
(require 'my-test-live-guard)
(my-test-live-guard-start)

(defvar my-test-large-file-live--imenu-requests 0)
(defvar my-test-large-file-live--imenu-cpu 0.0)

(defun my-test-large-file-live--count-imenu (original &rest args)
  "実際に Imenu のインデックスを要求した回数を観測する。"
  (cl-incf my-test-large-file-live--imenu-requests)
  (let ((started (float-time (current-cpu-time))))
    (unwind-protect (apply original args)
      (cl-incf my-test-large-file-live--imenu-cpu
               (- (float-time (current-cpu-time)) started)))))

(when noninteractive
  (error "my-test-large-file-live は実 pty 専用です"))

(defun my-test-large-file-live--lines ()
  "検証する行数を、範囲を検査して返す。"
  (let* ((value (or (getenv "MY_LARGE_FILE_LINES") "5000000"))
         (number (string-to-number value)))
    (unless (and (string-match-p "\\`[0-9]+\\'" value)
                 (> number 0) (<= number 10000000))
      (error "MY_LARGE_FILE_LINES は 1〜10000000 の整数で指定してください"))
    number))

(defun my-test-large-file-live--record (format-string &rest args)
  "計測結果を端末の描画とは別に出力する。"
  (princ (concat "LARGE_FILE " (apply #'format format-string args) "\n")
         #'external-debugging-output))

(defun my-test-large-file-live--measure (name thunk)
  "NAME と THUNK の CPU 時間を記録する。"
  (my-test-large-file-live--record "phase=%s start=%s"
                                 (getenv "MY_TTY_TEST_PHASE") name)
  (let ((started (float-time (current-cpu-time)))
        (imenu-start my-test-large-file-live--imenu-requests)
        (imenu-cpu my-test-large-file-live--imenu-cpu)
        (idle (current-idle-time)))
    (prog1 (funcall thunk)
      (my-test-large-file-live--record
       "phase=%s metric=%s cpu_seconds=%.6f imenu_requests=%d imenu_cpu_seconds=%.6f idle_at_start=%.3f"
       (getenv "MY_TTY_TEST_PHASE") name
       (- (float-time (current-cpu-time)) started)
       (- my-test-large-file-live--imenu-requests imenu-start)
       (- my-test-large-file-live--imenu-cpu imenu-cpu)
       (if idle (float-time idle) -1.0)))))

(defun my-test-large-file-live--generate (source lines)
  "SOURCE に LINES 行の実 C ソースを小さな塊で書く。"
  (make-directory (file-name-directory source) t)
  (let ((coding-system-for-write 'utf-8-unix)
        (index 0))
    (while (< index lines)
      (with-temp-buffer
        (dotimes (_ (min 10000 (- lines index)))
          (insert (if (= index 0) "int audit_unique = 0;\n"
                    (format "int item_%07d = 0;\n" index)))
          (setq index (1+ index)))
        (write-region (point-min) (point-max) source (> index 10000) 'silent)))))

(defun my-test-large-file-live--max-rss ()
  "Linux が記録した最大 RSS を KiB 単位で返す。"
  (with-temp-buffer
    (insert-file-contents "/proc/self/status")
    (goto-char (point-min))
    (unless (re-search-forward "^VmHWM:[ \t]+\\([0-9]+\\) kB" nil t)
      (error "最大 RSS を取得できません"))
    (string-to-number (match-string 1))))

(defun my-test-large-file-live--declarations ()
  "巨大な宣言列で編集・undo・保存内容一致を検証する。"
  (let* ((lines (my-test-large-file-live--lines))
         (root (expand-file-name "large-file-live/" user-emacs-directory))
         (source (expand-file-name "large.c" root))
         (expected (expand-file-name "saved.sha256" root))
         (marker "/* LARGE_FILE_SAVED */\n")
         (writing (equal (getenv "MY_TTY_TEST_PHASE") "write")))
    (if writing
        (progn
          (should-not (file-exists-p source))
          (my-test-large-file-live--measure
           "generate" (lambda () (my-test-large-file-live--generate source lines))))
      (should (equal (getenv "MY_TTY_TEST_PHASE") "read"))
      (should (file-exists-p source))
      (should (file-exists-p expected)))
    ;; 自分で生成したファイルを開く確認だけ省略し、実設定のモード選択を使う。
    (let ((large-file-warning-threshold nil))
      (my-test-large-file-live--measure "open" (lambda () (find-file source))))
    (should (memq major-mode '(c-mode c-ts-mode)))
    ;; モード名だけ ts で、サイズ上限により解析が無効な状態は成功としない。
    (when (eq major-mode 'c-ts-mode)
      (should (treesit-parser-list)))
    (my-test-large-file-live--record "phase=%s mode=%s source_lines=%d chars=%d"
                                   (getenv "MY_TTY_TEST_PHASE") major-mode lines (buffer-size))
    (if writing
        (progn
          (should (= (buffer-size) (* 22 lines)))
          (my-test-large-file-live--measure "display-start" (lambda () (redisplay t)))
          (my-test-large-file-live--measure
           "move-end" (lambda () (execute-kbd-macro (kbd "M->")))))
      (goto-char (point-max)))
    (when writing
      (my-test-large-file-live--measure "display-end" (lambda () (redisplay t)))
      (my-test-large-file-live--measure
       "edit-end" (lambda ()
                    (execute-kbd-macro "x")
                    (should (eq (char-before) ?x))))
      (my-test-large-file-live--measure
       "undo" (lambda ()
                (execute-kbd-macro (kbd "C-/"))
                (should (= (buffer-size) (* 22 lines)))))
      (let ((start (point)))
        (execute-kbd-macro "audit_uni")
        (my-test-large-file-live--measure
         "manual-completion"
         (lambda ()
           (execute-kbd-macro (kbd "C-M-i"))
           ;; 候補が一つなら即挿入、複数なら Corfu に表示される。
           (should (or (equal (buffer-substring-no-properties start (point))
                              "audit_unique")
                       (member "audit_unique" corfu--candidates)))
           (when completion-in-region-mode
             (execute-kbd-macro (kbd "C-g")))))
        (delete-region start (point-max))
        (should (= (buffer-size) (* 22 lines))))
      (my-test-large-file-live--measure
       "append-comment" (lambda () (execute-kbd-macro (string-trim-right marker))))
      (my-test-large-file-live--measure
       "save" (lambda () (execute-kbd-macro (kbd "C-x C-s")))))
    (should-not (buffer-modified-p))
    (should (= (buffer-size) (+ (* 22 lines) (length marker))))
    (should (equal (buffer-substring-no-properties
                    (- (point-max) (length marker)) (point-max)) marker))
    (let ((digest (secure-hash 'sha256 (current-buffer))))
      (if writing
          (with-temp-file expected (insert digest))
        (should (equal digest
                       (with-temp-buffer
                         (insert-file-contents expected)
                         (buffer-string))))))
    (my-test-large-file-live--record "phase=%s max_rss_kib=%d"
                                   (getenv "MY_TTY_TEST_PHASE")
                                   (my-test-large-file-live--max-rss))))

(defun my-test-large-file-live--generate-mixed (source lines)
  "SOURCE にマクロ・関数・コメントを含む LINES 行の C を生成する。"
  (unless (and (<= 10 lines 100000) (zerop (% lines 10)))
    (error "mixed 検査の行数は 10〜100000 の 10 の倍数で指定してください"))
  (make-directory (file-name-directory source) t)
  (with-temp-file source
    (dotimes (index (/ lines 10))
      (insert (format
               (concat "#define AUDIT_SCALE_%05d(v) ((v) + %d)\n"
                       "/* Function %05d: arithmetic with a local temporary. */\n"
                       "int %s(int value)\n{\n"
                       "    int result = AUDIT_SCALE_%05d(value);\n"
                       "    // Exercise comments alongside executable statements.\n"
                       "    result += value & 7;\n    return result;\n}\n\n")
               index index index
               (if (zerop index) "audit_unique" (format "audit_function_%05d" index))
               index)))))

(defun my-test-large-file-live--idle (label)
  "LABEL の入力後に表示と自動処理を待ち、その CPU を入力時間と分ける。"
  (my-test-large-file-live--measure
   (concat label ".idle")
   (lambda ()
     (redisplay t)
     ;; 既定の breadcrumb 1 秒と Corfu 0.2 秒の処理まで観測する。
     (sit-for 1.25)
     (redisplay t))))

(defun my-test-large-file-live--undo-to (label size digest line)
  "LABEL の実 Undo で SIZE・DIGEST・LINE に戻ることを検証する。"
  (my-test-large-file-live--measure
   (concat label ".undo")
   (lambda ()
     ;; 別々の macro 呼出しで連続 Undo 状態を切らず、同じコマンド列で押す。
     (catch 'restored
       (let ((pre-command-hook
              (cons (lambda ()
                      (when (= (buffer-size) size) (throw 'restored t)))
                    pre-command-hook)))
         (execute-kbd-macro (apply #'vconcat (make-list 40 (kbd "C-/"))))))
     (should (= (buffer-size) size))))
  (should (= (line-number-at-pos) line))
  (should (equal (secure-hash 'sha256 (current-buffer)) digest)))

(defun my-test-large-file-live--edit-sample (label text &optional before-semicolon wait-idle)
  "LABEL の TEXT 入力、idle、Undo を実キーで測る。"
  (end-of-line)
  (when before-semicolon (backward-char))
  (let ((original (secure-hash 'sha256 (current-buffer)))
        (size (buffer-size))
        (line (line-number-at-pos)))
    (undo-boundary)
    (my-test-large-file-live--measure
     label
     (lambda ()
       (dotimes (index (length text))
         (let ((character (aref text index)))
           ;; コメント開始・終了の電気的インデントを平均に埋もれさせない。
           (if (memq character '(?/ ?*))
               (my-test-large-file-live--measure
                (format "%s.key-%02d-u%04x" label index character)
                (lambda () (execute-kbd-macro (string character))))
             (execute-kbd-macro (string character)))))))
    (should (string-suffix-p text (buffer-substring-no-properties
                                  (line-beginning-position) (point))))
    (if wait-idle
        (my-test-large-file-live--idle label)
      (my-test-large-file-live--measure (concat label ".display") (lambda () (redisplay t))))
    (cond
     ((string-match-p "//" text) (should (nth 4 (syntax-ppss))))
     ((string-match-p "/\\*" text)
      (should-not (nth 4 (syntax-ppss)))
      (should (save-excursion (nth 4 (syntax-ppss (- (point) 5)))))))
    (when completion-in-region-mode (corfu-quit))
    (my-test-large-file-live--undo-to label size original line)))

(defun my-test-large-file-live--completion-sample (label)
  "LABEL の実 CAPF と中止・Undo を測り、元の本文へ戻る。"
  (end-of-line)
  (let ((original (secure-hash 'sha256 (current-buffer)))
        (size (buffer-size))
        (line (line-number-at-pos))
        (start (point)))
    (undo-boundary)
    (execute-kbd-macro "audit_uni")
    (my-test-large-file-live--measure
     label
     (lambda ()
       (execute-kbd-macro (kbd "C-M-i"))
       (should (or (equal (buffer-substring-no-properties start (point)) "audit_unique")
                   (member "audit_unique" corfu--candidates)))
       (when completion-in-region-mode (execute-kbd-macro (kbd "C-g")))
       (should-not completion-in-region-mode)))
    (my-test-large-file-live--undo-to label size original line)))

(defun my-test-large-file-live--mixed ()
  "日常利用する 10 万行までの C を複数位置と入力種類で実測する。"
  (let* ((lines (my-test-large-file-live--lines))
         (root (expand-file-name "large-file-mixed/" user-emacs-directory))
         (source (expand-file-name "mixed.c" root))
         (expected (expand-file-name "saved.sha256" root))
         (writing (equal (getenv "MY_TTY_TEST_PHASE") "write")))
    (when writing
      (my-test-large-file-live--measure
       "generate-mixed" (lambda () (my-test-large-file-live--generate-mixed source lines))))
    (my-test-large-file-live--measure "open" (lambda () (find-file source)))
    (let ((expected-mode (getenv "MY_LARGE_FILE_EXPECT_MODE")))
      (when expected-mode (should (eq major-mode (intern expected-mode)))))
    (should (memq major-mode '(c-mode c-ts-mode)))
    (when (eq major-mode 'c-ts-mode) (should (treesit-parser-list)))
    (my-test-large-file-live--record
     "phase=%s mode=%s source_lines=%d chars=%d breadcrumb=%s rainbow=%s"
     (getenv "MY_TTY_TEST_PHASE") major-mode lines (buffer-size)
     (bound-and-true-p breadcrumb-local-mode)
     (bound-and-true-p rainbow-delimiters-mode))
    (when writing
      (should (= (count-lines (point-min) (point-max)) lines))
      (my-test-large-file-live--measure "display-start" (lambda () (redisplay t)))
      ;; 最初に中央へ飛び、先頭からの順次描画で温まった状態だけを測らない。
      (dolist (position `((middle . ,(+ 7 (* 10 (/ lines 20))))
                          (end . ,(- lines 3)) (start . 7)))
        (let ((name (symbol-name (car position)))
              (line (cdr position)))
          (my-test-large-file-live--measure
           (concat name ".move")
           (lambda ()
             (execute-kbd-macro (kbd (format "C-. %d RET" line)))
             (should (= (line-number-at-pos) line))))
          (my-test-large-file-live--measure
           (concat name ".display") (lambda () (redisplay t)))
          (dotimes (sample 3)
            (let ((prefix (format "%s.%d" name (1+ sample))))
              (my-test-large-file-live--edit-sample (concat prefix ".character") "0" t)
              (my-test-large-file-live--edit-sample (concat prefix ".line-comment") " // audit note")
              ;; 時計補正で sit-for が延びる環境でも、各位置一回は入力後の idle を通す。
              (my-test-large-file-live--edit-sample (concat prefix ".block-comment") " /* audit note */" nil (zerop sample))
              (my-test-large-file-live--completion-sample (concat prefix ".completion"))))))
      (goto-char (point-max))
      (execute-kbd-macro "/* MIXED_SAVED */\n")
      (my-test-large-file-live--measure "save" (lambda () (execute-kbd-macro (kbd "C-x C-s")))))
    (my-test-large-file-live--idle "final")
    (should-not (buffer-modified-p))
    (let ((digest (secure-hash 'sha256 (current-buffer))))
      (if writing
          (with-temp-file expected (insert digest))
        (should (equal digest (with-temp-buffer
                               (insert-file-contents expected) (buffer-string))))))
    (my-test-large-file-live--record "phase=%s max_rss_kib=%d"
                                   (getenv "MY_TTY_TEST_PHASE")
                                   (my-test-large-file-live--max-rss))))

(ert-deftest my-test-large-file-live-edit-save-reopen ()
  "単一 C ファイルで実編集・Undo・保存・再起動の内容一致を検証する。"
  :tags '(:large-file-live)
  ;; 外部サービスを使わず、通常の C モードと補完・表示処理を検証する。
  (let ((prog-mode-hook (remq #'my/copilot-maybe-enable prog-mode-hook)))
    (if (equal (getenv "MY_LARGE_FILE_LAYOUT") "mixed")
        (unwind-protect
            (progn
              (advice-add 'imenu--make-index-alist :around #'my-test-large-file-live--count-imenu)
              (my-test-large-file-live--mixed))
          (advice-remove 'imenu--make-index-alist #'my-test-large-file-live--count-imenu))
      (my-test-large-file-live--declarations))))

(defun my-test-large-file-live--run ()
  "実端末で検査し、失敗・skip・未知警告を非ゼロ終了にする。"
  (condition-case err
      (let* ((stats (ert-run-tests-batch '(tag :large-file-live)))
             (warnings (my-test-startup-check-warnings))
             (async-errors (my-test-live-guard-errors))
             (imenu-incomplete
              (when-let* ((messages (get-buffer "*Messages*")))
                (with-current-buffer messages
                  (save-excursion
                    (goto-char (point-min))
                    (search-forward "imenu-max-index-time" nil t)))))
             (ok (and (= (ert-stats-total stats) 1)
                      (= (ert-stats-completed-unexpected stats) 0)
                      (= (ert-stats-skipped stats) 0)
                      (null warnings)
                      (not async-errors)
                      (not imenu-incomplete))))
        (when warnings
          (my-test-large-file-live--record "unexpected-warnings=%S" warnings))
        (when async-errors
          (my-test-large-file-live--record "unexpected-async-errors=%S" async-errors))
        (when imenu-incomplete
          (my-test-large-file-live--record
           "imenu-incomplete=t (索引の時間制限に到達したため速度の成功測定から除外)"))
        (my-test-live-guard-finish ok))
    (error
     (my-test-large-file-live--record "runner-error=%S" err)
     (kill-emacs 1))))

(add-hook 'window-setup-hook
          (lambda () (run-with-idle-timer 1 nil #'my-test-large-file-live--run)) 95)

(provide 'my-test-large-file-live)
;;; my-test-large-file-live.el ends here
