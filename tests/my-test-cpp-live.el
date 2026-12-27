;;; my-test-cpp-live.el --- 実端末で大規模 C ソースを操作する検査 -*- lexical-binding: t; -*-
;;; Commentary:
;; 2 万関数・10 万行超の実ファイルを生成し、実キー入力・GNU Global・保存後の
;; 再起動を検査する。外部サービスへ接続せず、生成物は隔離した起動ルートに置く。
;; 時間は観測値として出力し、機種依存の固定速度を合否条件にしない。
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'my-test-startup)
(require 'my-test-live-guard)
(require 'my-gtags)
(require 'corfu)

(my-test-live-guard-start)

(when noninteractive
  (error "my-test-cpp-live は実 pty 専用"))

;; 認証状態やホストの Copilot 導入有無に依存させず、通信の開始点だけを閉じる。
;; C モード、Cape/Corfu、GNU Global は通常の設定のまま実行する。
(remove-hook 'prog-mode-hook #'my/copilot-maybe-enable)

(defconst my-test-cpp-live--function-count 20000)
(defconst my-test-cpp-live--buffer-count 32)
(defconst my-test-cpp-live--project-lines
  (let ((value (or (getenv "MY_CPP_LIVE_PROJECT_LINES") "100000")))
    (unless (and (string-match-p "\\`[0-9]+\\'" value)
                 (>= (string-to-number value) 100000))
      (error "MY_CPP_LIVE_PROJECT_LINES は 100000 以上の整数が必要です"))
    (string-to-number value)))

(defun my-test-cpp-live--extra-files ()
  "指定行数を満たすために必要な 5000 行の追加ファイル数を返す。"
  (max 0 (ceiling (- my-test-cpp-live--project-lines
                     (+ (* my-test-cpp-live--function-count 5) 1 4
                        (* my-test-cpp-live--buffer-count 128)))
                  5000)))

(defun my-test-cpp-live--clock ()
  "Emacs 自身の CPU 時間と実時計の組を返す。"
  (cons (float-time (current-cpu-time)) (current-time)))

(defun my-test-cpp-live--metric (label started)
  "LABEL と STARTED 以降の時間を記録する。CPU は子プロセスを含まない。"
  ;; 実時計はホスト側で補正されうるため、速度の合否判定には使わない。
  (princ (format "CPP_LIVE phase=%s metric=%s cpu_seconds=%.6f wall_seconds=%.6f\n"
                 (getenv "MY_TTY_TEST_PHASE") label
                 (- (float-time (current-cpu-time)) (car started))
                 (float-time (time-subtract (current-time) (cdr started))))
         #'external-debugging-output))

(defun my-test-cpp-live--root ()
  "検査用プロジェクトを返す。"
  (expand-file-name "cpp-live/" user-emacs-directory))

(defun my-test-cpp-live--check-mode ()
  "指定した文法条件と実モード・パーサーを照合する。"
  (let ((lane (or (getenv "TEST_TREESIT_EXPECT") "auto"))
        (grammar (my/treesit-cc-grammar-ready-p 'c)))
    (unless (member lane '("auto" "with" "without"))
      (error "不正な文法レーン: %s" lane))
    (when (and (equal lane "with") (not grammar))
      (error "with レーンには C 文法が必要です"))
    (when (and (equal lane "without") grammar)
      (error "without レーンに C 文法が見つかりました"))
    ;; 選択対象と同じ独自述語を期待値に使うと、その述語の退行も成功する。
    ;; 固定サイズの検査ソースに対し、上流の解析可否から独立に期待値を作る。
    (require 'treesit)
    (my-test-live-guard-major-mode
     (if (and my/use-treesit-for-cc
              (save-restriction (widen) (treesit-ready-p 'c t)))
         'c-ts-mode 'c-mode))))

(defun my-test-cpp-live--prepare ()
  "初回起動で大規模 C ソースと多数の小さなソースを生成する。"
  (let* ((root (my-test-cpp-live--root))
         (source (expand-file-name "large.c" root))
         (started (my-test-cpp-live--clock)))
    (unless (file-exists-p source)
      (should (equal (getenv "MY_TTY_TEST_PHASE") "write"))
      (make-directory root t)
      (with-temp-file source
        (insert "static int fixture_helper(int n) { return n + 1; }\n")
        (dotimes (i my-test-cpp-live--function-count)
          (insert (format "int fixture_item_%05d(int n)\n{\n    /* deterministic fixture */\n    return fixture_helper(n) + %d;\n}\n" i i))))
      (with-temp-file (expand-file-name "caller.c" root)
        (insert "int fixture_caller(int fixture_parameter)\n{\n    return fixture_item_19999(1) + fixture_parameter;\n}\n"))
      (dotimes (i my-test-cpp-live--buffer-count)
        (with-temp-file (expand-file-name (format "part-%02d.c" i) root)
          (dotimes (line 128)
            (insert (format "int part_%02d_value_%03d = %d;\n" i line line)))))
      (dotimes (i (my-test-cpp-live--extra-files))
        (with-temp-file (expand-file-name (format "unit-%04d.c" i) root)
          (dotimes (j 1000)
            (insert (format "int unit_%04d_function_%04d(int n)\n{\n    /* project scale fixture */\n    return n + %d;\n}\n" i j j))))))
    (my-test-cpp-live--metric "prepare-project" started)
    source))

(defun my-test-cpp-live--check-project ()
  "実ファイルの内容から行数・容量・ファイル数を検査する。"
  (let ((files (directory-files (my-test-cpp-live--root) t "\\.c\\'"))
        (lines 0) (bytes 0))
    (dolist (file files)
      (with-temp-buffer
        (insert-file-contents-literally file)
        (cl-incf lines (count-lines (point-min) (point-max)))
        (cl-incf bytes (buffer-size))))
    (should (= (length files) (+ 2 my-test-cpp-live--buffer-count
                                (my-test-cpp-live--extra-files))))
    (should (>= lines my-test-cpp-live--project-lines))
    (princ (format "CPP_LIVE project_files=%d project_lines=%d project_bytes=%d requested_lines=%d\n"
                   (length files) lines bytes my-test-cpp-live--project-lines)
           #'external-debugging-output)))

(defun my-test-cpp-live--close (buffers)
  "検査に使った BUFFERS を保存確認なしで閉じる。"
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(ert-deftest my-test-cpp-live-large-edit-save-reopen ()
  "10 万行・32 バッファを開き、実キーで編集・undo・検索・補完・保存する。"
  :tags '(:cpp-live)
  (let* ((source (my-test-cpp-live--prepare))
         (expected (expand-file-name "saved.expected" (my-test-cpp-live--root)))
         (started (my-test-cpp-live--clock))
         buffers)
    (unwind-protect
        (progn
          (my-test-cpp-live--check-project)
          (my-test-cpp-live--metric "verify-project-size" started)
          (setq started (my-test-cpp-live--clock))
          (push (find-file-noselect source) buffers)
          (dotimes (i my-test-cpp-live--buffer-count)
            (push (find-file-noselect
                   (expand-file-name (format "part-%02d.c" i) (my-test-cpp-live--root)))
                  buffers))
          (should (= (length (seq-filter #'buffer-live-p buffers)) 33))
          (my-test-cpp-live--metric "open-33-buffers" started)
          (switch-to-buffer (get-file-buffer source))
          (my-test-cpp-live--check-mode)
          (should (> (buffer-size) (* 1024 1024)))
          (should (> (line-number-at-pos (point-max)) 100000))
          (princ (format "CPP_LIVE mode=%s bytes=%d lines=%d buffers=%d\n"
                         major-mode (buffer-size) (line-number-at-pos (point-max))
                         (length buffers)) #'external-debugging-output)
          (setq started (my-test-cpp-live--clock))
          (if (equal (getenv "MY_TTY_TEST_PHASE") "write")
              (progn
                (execute-kbd-macro (kbd "M-< x"))
                (should (eq (char-after (point-min)) ?x))
                (execute-kbd-macro (kbd "C-/"))
                (should (eq (char-after (point-min)) ?s))
                (execute-kbd-macro
                 (vconcat (kbd "M-< C-s") "fixture_item_19999" (kbd "RET")))
                (should (string-match-p "fixture_item_19999" (thing-at-point 'line t)))
                (execute-kbd-macro
                 (vconcat (kbd "M-< C-o") "// CPP_LIVE_SAVED" (kbd "M-< C-o")
                          "// fixture_item_1999" (kbd "C-M-i")))
                (sit-for 0.1)
                (should (consp corfu--candidates))
                (execute-kbd-macro (kbd "C-n TAB"))
                (should (looking-back "fixture_item_1999[0-9]" (line-beginning-position)))
                (execute-kbd-macro (kbd "C-x C-s"))
                (should-not (buffer-modified-p))
                (write-region (point-min) (point-max) expected nil 'silent))
            (should (file-exists-p expected))
            (should (equal (buffer-substring-no-properties (point-min) (point-max))
                           (with-temp-buffer
                             (insert-file-contents expected)
                             (buffer-string))))
            (execute-kbd-macro
             (vconcat (kbd "M-< C-s") "CPP_LIVE_SAVED" (kbd "RET")))
            (should (string-match-p "CPP_LIVE_SAVED" (thing-at-point 'line t))))
          (redisplay t)
          (my-test-cpp-live--metric "edit-search-complete-save-or-reopen" started))
      (corfu-quit)
      (my-test-cpp-live--close buffers))))

(ert-deftest my-test-cpp-live-large-idle-comments ()
  "10 万行末尾のコメント入力後、索引更新と表示キャッシュを実処理で検査する。"
  :tags '(:cpp-live)
  (let* ((source (my-test-cpp-live--prepare))
         (buffer (find-file-noselect source))
         ;; 実時間の idle 待機は専用 mixed ベンチが担当する。この検査では
         ;; 時計補正の影響を避け、予約した timer を標準ハンドラーで発火する。
         (breadcrumb-idle-time 3600)
         (requests 0)
         (counter (lambda (&rest _) (cl-incf requests)))
         timer)
    (unwind-protect
        (progn
          (switch-to-buffer buffer)
          (my-test-cpp-live--check-mode)
          (should breadcrumb-local-mode)
          (imenu--make-index-alist t)
          (advice-add 'imenu--make-index-alist :before counter)
          (dolist (text '("\n// idle line comment\n/* idle block comment */\n"
                          "int idle_fixture;\n"))
            (let ((start (point-max)))
              (execute-kbd-macro (vconcat (kbd "M->") text))
              ;; c-ts-mode はセミコロン後に electric-layout の改行を足す。
              (should (string-match-p
                       (regexp-quote (string-trim text))
                       (buffer-substring-no-properties start (point-max)))))
            (breadcrumb--ipath-alist)
            (setq timer breadcrumb--idle-timer)
            (should (memq timer timer-idle-list))
            (let ((before requests)
                  (started (my-test-cpp-live--clock)))
              (timer-event-handler timer)
              (should (= requests (1+ before)))
              (should-not (memq timer timer-idle-list))
              (should-not breadcrumb--ipath-plain-cache)
              (let ((original (symbol-function 'vconcat)) (copied 0))
                (cl-letf (((symbol-function 'vconcat)
                           (lambda (&rest sequences)
                             (cl-incf copied (apply #'+ (mapcar #'length sequences)))
                             (apply original sequences))))
                  (should (breadcrumb-ipath imenu--index-alist (point))))
                ;; 上流 Imenu は imenu-max-index-time により途中で打ち切れる。
                ;; 実際に得られた多数の葉に対するコピー量を検査する。
                (should (>= (length breadcrumb--ipath-plain-cache) 1000))
                (should (<= copied (* 2 (length breadcrumb--ipath-plain-cache)))))
              (breadcrumb--ipath-alist)
              (breadcrumb-imenu-crumbs)
              (should (= requests (1+ before)))
              (should-not (memq breadcrumb--idle-timer timer-idle-list))
              (my-test-cpp-live--metric "comment-idle-dispatch-and-display" started))))
      (advice-remove 'imenu--make-index-alist counter)
      (when (timerp timer) (cancel-timer timer))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (timerp breadcrumb--idle-timer)
            (cancel-timer breadcrumb--idle-timer)))
        ;; この追加検査の編集は保存せず、既存 write/read の照合ファイルを保つ。
        (my-test-cpp-live--close (list buffer))))))

(ert-deftest my-test-cpp-live-real-global-navigation ()
  "実 GNU Global の 2 万候補・参照と C-t のキー経路を検査する。"
  :tags '(:cpp-live)
  (skip-unless (and (executable-find "global") (executable-find "gtags")))
  (let* ((source (my-test-cpp-live--prepare))
         (default-directory (my-test-cpp-live--root))
         (process-environment (copy-sequence process-environment))
         (caller (expand-file-name "caller.c" default-directory))
         (part (expand-file-name "part-00.c" default-directory))
         (started (my-test-cpp-live--clock))
         buffers)
    (dolist (name '("GTAGSROOT" "GTAGSDBPATH" "GTAGSLIBPATH")) (setenv name nil))
    (should (zerop (call-process "gtags" nil nil nil)))
    (my-test-cpp-live--metric "build-global-database" started)
    (setq started (my-test-cpp-live--clock))
    (let ((my/gtags--candidates-cache nil)
          (my/gtags--db-dirs nil))
      (let ((candidates (my/gtags--candidates "-d")))
        (should (>= (length candidates)
                    (+ my-test-cpp-live--function-count
                       (* 1000 (my-test-cpp-live--extra-files)))))
        (princ (format "CPP_LIVE global_candidates=%d\n" (length candidates))
               #'external-debugging-output)
        (should (member "fixture_item_19999" candidates))
        (my-test-cpp-live--metric "global-candidates-cold" started)
        (setq started (my-test-cpp-live--clock))
        (dotimes (_ 1000) (should (eq candidates (my/gtags--candidates "-d"))))
        (my-test-cpp-live--metric "global-candidates-warm-1000" started)))
    (setq started (my-test-cpp-live--clock))
    (should (= (length (my/gtags--run "-r" "fixture_helper"))
               my-test-cpp-live--function-count))
    (should (= (length (my/gtags--run "-d" "fixture_item_19999")) 1))
    (should (= (length (my/gtags--run "-r" "fixture_item_19999")) 1))
    (my-test-cpp-live--metric "global-20000-references" started)
    (unwind-protect
        (progn
          (push (find-file-noselect source) buffers)
          (push (find-file-noselect caller) buffers)
          (switch-to-buffer (get-file-buffer caller))
          (goto-char (point-min))
          (search-forward "fixture_item_19999")
          (backward-word)
          (setq started (my-test-cpp-live--clock))
          (execute-kbd-macro (kbd "C-t d RET RET"))
          (should (equal (buffer-file-name) source))
          (should (string-match-p "fixture_item_19999" (thing-at-point 'line t)))
          (execute-kbd-macro (kbd "C-t p"))
          (should (equal (buffer-file-name) caller))
          (execute-kbd-macro (kbd "C-t n"))
          (should (equal (buffer-file-name) source))
          (execute-kbd-macro (kbd "C-t p"))
          (should (equal (buffer-file-name) caller))
          (execute-kbd-macro (kbd "C-t d RET RET"))
          (search-forward "fixture_item_19999" (line-end-position) t)
          (backward-word)
          (execute-kbd-macro (kbd "C-t u RET RET"))
          (should (equal (buffer-file-name) caller))
          (my-test-cpp-live--metric "definition-back-forward-references-keys" started)
          (setq started (my-test-cpp-live--clock))
          (goto-char (point-min))
          (search-forward "fixture_parameter")
          (backward-word)
          (execute-kbd-macro (kbd "C-t v RET C-n RET"))
          (should (equal (buffer-file-name) caller))
          (should (string-match-p "return.*fixture_parameter" (thing-at-point 'line t)))
          (execute-kbd-macro (vconcat (kbd "C-t f") "part-00.c" (kbd "RET RET")))
          (should (equal (buffer-file-name) part))
          (push (current-buffer) buffers)
          (my-test-cpp-live--metric "symbol-file-keys" started))
      (my-test-cpp-live--close buffers))))

(defun my-test-cpp-live--run (&optional idle)
  "起動完了後に実操作テストと警告検査を実行する。IDLE は初回待機の識別。"
  (if (not idle)
      (run-with-idle-timer 0 nil #'my-test-cpp-live--run t)
    (condition-case err
        (progn
          ;; 既定の遅延ロード (最長 1 秒) を実イベントループで進める。
          (sit-for 1.5)
          (let* ((stats (ert-run-tests-batch '(tag :cpp-live)))
                 (warnings (progn (redisplay t) (sit-for 0.5)
                                  (my-test-startup-check-warnings)))
                 (async-errors (my-test-live-guard-errors))
                 (failed (or (/= (ert-stats-total stats) 3)
                             (> (ert-stats-completed-unexpected stats) 0)
                             warnings async-errors)))
            (dolist (warning warnings)
              (princ (format "CPP_LIVE warning=%S\n" warning) #'external-debugging-output))
            (dolist (error async-errors)
              (princ (format "CPP_LIVE async-error=%s\n" error) #'external-debugging-output))
            (princ (format "CPP_LIVE total=%d unexpected=%d skipped=%d warnings=%d async_errors=%d\n"
                           (ert-stats-total stats) (ert-stats-completed-unexpected stats)
                           (ert-stats-skipped stats) (length warnings) (length async-errors))
                   #'external-debugging-output)
            (my-test-live-guard-finish (not failed))))
      (error
       (princ (format "CPP_LIVE runner-error=%S\n" err) #'external-debugging-output)
       (kill-emacs 1)))))

(add-hook 'window-setup-hook #'my-test-cpp-live--run 90)
(provide 'my-test-cpp-live)
;;; my-test-cpp-live.el ends here
