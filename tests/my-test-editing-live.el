;;; my-test-editing-live.el --- 端末での日常編集操作の回帰検査 -*- lexical-binding: t; -*-
;;; Commentary:
;; my-test-tty-live から読み込み、実コマンドループと一時ファイルで検査する。
;; キー割り当ての存在だけでなく、本文・選択・画面・保存先の結果を確認する。
;;; Code:

(require 'ert)
(require 'cl-lib)

(defmacro my-test-editing-live--fixture (&rest body)
  "隔離したディレクトリと編集バッファで BODY を実行する。"
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "my-editing-live-" t))
          (default-directory directory)
          (prog-mode-hook (remq #'my/copilot-maybe-enable prog-mode-hook)))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (with-temp-buffer
             (switch-to-buffer (current-buffer))
             (buffer-enable-undo)
             ,@body))
       (dolist (buffer (buffer-list))
         (when (and (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (or (and buffer-file-name
                               (file-in-directory-p buffer-file-name directory))
                          (and (derived-mode-p 'dired-mode)
                               (equal (directory-file-name default-directory)
                                      directory)))))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory directory t))))

(ert-deftest my-test-editing-live-file-japanese-path ()
  "空白と日本語を含むパスを入力し、保存・別名保存・再読込する。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((file (expand-file-name "日本語 file.txt" directory))
          (copy (expand-file-name "別名 copy.txt" directory)))
      (execute-kbd-macro (vconcat (kbd "C-x C-f C-a C-k") file (kbd "RET")))
      (should (equal buffer-file-name file))
      (execute-kbd-macro "日本語の本文\nsecond line")
      (let ((lock (make-lock-file-name file)))
        (should (equal (file-name-directory lock) my-temp-dir))
        (should (file-attributes lock)))
      (should (eq (file-locked-p file) t))
      (execute-kbd-macro (kbd "C-x C-s"))
      (should-not (file-locked-p file))
      (should-not (buffer-modified-p))
      (execute-kbd-macro (vconcat (kbd "C-x C-w C-a C-k") copy (kbd "RET")))
      (should (equal buffer-file-name copy))
      (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                     (with-temp-buffer (insert-file-contents copy) (buffer-string))))
      (let ((visited (current-buffer)))
        (execute-kbd-macro (kbd "C-x k RET"))
        (should-not (buffer-live-p visited)))
      (execute-kbd-macro (vconcat (kbd "C-x C-f C-a C-k") copy (kbd "RET")))
      (should (equal (buffer-string) "日本語の本文\nsecond line\n")))))

(ert-deftest my-test-editing-live-patch-keeps-whitespace ()
  "パッチの明示保存で変更行の末尾空白と空行の文脈記号を保つ。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((file (expand-file-name "sample.patch" directory))
          (patch (concat "--- a/sample.txt\n+++ b/sample.txt\n"
                         "@@ -1,3 +1,3 @@\n before\n-old  \n+new  \n \n")))
      (write-region "before\nold  \n\n" nil "sample.txt" nil 'silent)
      (find-file file)
      (should (derived-mode-p 'diff-mode))
      (insert patch)
      (execute-kbd-macro (kbd "C-x C-s"))
      (should-not (buffer-modified-p))
      (should (equal (with-temp-buffer (insert-file-contents-literally file) (buffer-string))
                     patch))
      ;; 追加行の空白は検査対象なので、Git 側の空白ポリシーとは独立に適用を確認する。
      (should (zerop (call-process "git" nil nil nil "apply" "--check" "--whitespace=nowarn" file))))))

(ert-deftest my-test-editing-live-region-replace-and-narrow ()
  "選択・コピー・切り取り・貼付け・置換・表示範囲の限定を実行する。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((kill-ring nil) (kill-ring-yank-pointer nil))
      (execute-kbd-macro "alpha beta\ngamma beta\n")
      (execute-kbd-macro (kbd "M-< C-SPC M-f M-w M-> C-y"))
      (should (equal (buffer-string) "alpha beta\ngamma beta\nalpha"))
      (execute-kbd-macro (kbd "M-< C-SPC M-f C-w"))
      (should (string-prefix-p " beta" (buffer-string)))
      (execute-kbd-macro (kbd "C-y"))
      (should (string-prefix-p "alpha beta" (buffer-string)))
      (execute-kbd-macro (kbd "M-< M-% beta RET value RET !"))
      (should (equal (buffer-string) "alpha value\ngamma value\nalpha"))
      (execute-kbd-macro (kbd "M-< C-SPC C-n C-x n n"))
      (should (buffer-narrowed-p))
      (should (equal (buffer-string) "alpha value\n"))
      (execute-kbd-macro (kbd "C-x n w"))
      (should-not (buffer-narrowed-p))
      (should (= (count-lines (point-min) (point-max)) 3)))))

(ert-deftest my-test-editing-live-isearch-selection ()
  "選択した文字列で前後を検索し、過去の正規表現や類似語に移動しない。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (insert "A.b old Axb A.b Axb old A.b")
    ;; 選択の向きにかかわらず、いま選んだ箇所を飛ばして検索する。
    (dolist (entry '(("C-M-s" forward) ("C-M-s" forward reverse)
                     ("C-M-r" backward) ("C-M-r" backward reverse)
                     ("C-r" backward) ("C-r" backward reverse)
                     ("M-s M-." thing)))
      (let ((search-ring '("other")) (regexp-search-ring '("old")))
        (goto-char (point-min))
        (search-forward "Axb ")
        (push-mark (point) t t)
        (forward-char 3)
        (when (eq (nth 2 entry) 'reverse)
          (exchange-point-and-mark))
        (execute-kbd-macro (kbd (concat (car entry) " RET")))
        (ert-info ((format "%S" entry))
          (should (= (point) (pcase (cadr entry)
                               ('forward (point-max))
                               ('backward (point-min))
                               ('thing 16))))
          (when (string-prefix-p "C-M-" (car entry))
            (should (equal search-ring '("other")))
            (should (equal (car regexp-search-ring) (regexp-quote "A.b")))))))))

(ert-deftest my-test-editing-live-window-resizer-directions ()
  "2、3 分割のどの窓からも f/b で境界を右/左に、n/p で下/上に動かす。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((resize-mini-windows nil)
          (original tab-bar-mode))
      (unwind-protect
          (dolist (tabs '(1 -1))
            (tab-bar-mode tabs)
            (dolist (count '(2 3))
              (dolist (horizontal '(nil t))
                (delete-other-windows)
                (funcall (if horizontal #'my/split-window-horizontally-n
                           #'my/split-window-vertically-n) count)
                (let ((windows (window-list))
                      (size (if horizontal #'window-total-width #'window-total-height)))
                  (dolist (window windows)
                    (select-window window)
                    ;; 右端・下端の窓だけ、境界を右・下へ動かすと小さくなる。
                    (let ((before (funcall size))
                          (delta (if (eq window (car (last windows))) -1 1)))
                      (execute-kbd-macro (kbd (if horizontal "C-c C-r f q" "C-c C-r n q")))
                      (should (= (funcall size) (+ before delta)))
                      (execute-kbd-macro (kbd (if horizontal "C-c C-r b q" "C-c C-r p q")))
                      (should (= (funcall size) before))))))))
        (tab-bar-mode (if original 1 -1))))))

(ert-deftest my-test-editing-live-windows-tabs-and-buffers ()
  "画面分割とタブを切り替えても、バッファと未保存編集を保つ。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (rename-buffer "editing-live-source" t)
    (let ((source (current-buffer))
          (tabs-before (length (tab-bar-tabs))))
      (unwind-protect
          (progn
            (execute-kbd-macro "unsaved text")
            (execute-kbd-macro (kbd "M-p"))
            (should (= (length (window-list)) 2))
            (execute-kbd-macro (kbd "C-x 1 C-z f"))
            (should (= (length (tab-bar-tabs)) (1+ tabs-before)))
            (execute-kbd-macro (kbd "C-x b *scratch* RET"))
            (should (equal (buffer-name) "*scratch*"))
            (execute-kbd-macro (kbd "C-z p"))
            (should (eq (current-buffer) source))
            (should (equal (buffer-string) "unsaved text"))
            (execute-kbd-macro (kbd "C-z n C-z k"))
            (should (= (length (tab-bar-tabs)) tabs-before))
            (should (eq (current-buffer) source)))
        ;; 途中で assertion が落ちても、追加したタブを後続テストへ持ち越さない。
        (while (> (length (tab-bar-tabs)) tabs-before)
          (tab-bar-close-tab (length (tab-bar-tabs))))))))

(ert-deftest my-test-editing-live-c-fold-comment-and-imenu ()
  "C のインデント・コメント切替・折りたたみ・関数一覧からの移動を行う。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (c-mode)
    (insert "int first(void) {\nreturn 1;\n}\n\nint second(void) {\nreturn 2;\n}\n")
    (execute-kbd-macro (kbd "C-x h C-M-\\"))
    (deactivate-mark)
    (goto-char (point-min))
    (forward-line 1)
    (should (> (current-indentation) 0))
    (execute-kbd-macro (kbd "C-a C-SPC C-e C-c ;"))
    (should (string-match-p "//\\|/\\*" (thing-at-point 'line t)))
    (execute-kbd-macro (kbd "C-a C-SPC C-e C-c ;"))
    (should-not (string-match-p "//\\|/\\*" (thing-at-point 'line t)))
    (deactivate-mark)
    (execute-kbd-macro (kbd "M-< <f9>"))
    (should (seq-some (lambda (overlay) (overlay-get overlay 'hs))
                      (overlays-in (point-min) (point-max))))
    (execute-kbd-macro (kbd "<f9>"))
    (should-not (seq-some (lambda (overlay) (overlay-get overlay 'hs))
                          (overlays-in (point-min) (point-max))))
    (execute-kbd-macro (kbd "C-x i second RET"))
    (should (string-match-p "second" (thing-at-point 'line t)))))

(ert-deftest my-test-editing-live-multiple-cursors ()
  "複数カーソルで一致箇所を同時編集し、解除後は通常の単一入力に戻る。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (execute-kbd-macro "name name name\n")
    (execute-kbd-macro (kbd "M-< C-SPC M-f C-q a"))
    (should (bound-and-true-p multiple-cursors-mode))
    (execute-kbd-macro "item")
    (should (equal (buffer-string) "item item item\n"))
    (execute-kbd-macro (kbd "C-g"))
    (should-not multiple-cursors-mode)
    (execute-kbd-macro "x")
    (should (= (cl-count ?x (buffer-string)) 1))))

(ert-deftest my-test-editing-live-cpp-auto-mode-editing ()
  "実 .cpp のモード選択からコメント・折畳・関数内 rename を往復する。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let* ((file (expand-file-name "scope.cpp" directory))
           (text (concat "int first(int input = 1) {\n"
                         "    int token = input;\n    return token;\n}\n\n"
                         "int second(int input = 2) {\n"
                         "    int token = input;\n    return token + 1;\n}\n")))
      (write-region text nil file nil 'silent)
      (execute-kbd-macro (vconcat (kbd "C-x C-f C-a C-k") file (kbd "RET")))
      (my-test-live-guard-major-mode
       (if (my/treesit-cc-grammar-ready-p 'cpp) 'c++-ts-mode 'c++-mode))
      (goto-char (point-min))
      (search-forward "return token;")
      (execute-kbd-macro (kbd "C-a C-SPC C-e C-c ;"))
      (should (string-match-p "//\\|/\\*" (thing-at-point 'line t)))
      (execute-kbd-macro (kbd "C-a C-SPC C-e C-c ;"))
      (deactivate-mark)
      (should (equal (buffer-string) text))
      (let ((first-body (save-excursion
                          (goto-char (point-min))
                          (search-forward "return token;") (match-beginning 0)))
            (second-body (save-excursion
                           (goto-char (point-min))
                           (search-forward "return token + 1;") (match-beginning 0))))
        (execute-kbd-macro (kbd "M-< <f9>"))
        (should (invisible-p first-body))
        (should-not (invisible-p second-body))
        (execute-kbd-macro (kbd "<f9>"))
        (should-not (invisible-p first-body))
        (should (equal (buffer-string) text)))
      (goto-char (point-min))
      (search-forward "token")
      (execute-kbd-macro (kbd "C-x a local_value RET"))
      (should (equal (buffer-string)
                     (concat "int first(int input = 1) {\n"
                             "    int local_value = input;\n    return local_value;\n}\n\n"
                             "int second(int input = 2) {\n"
                             "    int token = input;\n    return token + 1;\n}\n")))
      (execute-kbd-macro (kbd "C-/"))
      (should (equal (buffer-string) text)))))

(ert-deftest my-test-editing-live-imenu-list-refresh-and-jump ()
  "C-c i の一覧から移動し、編集後に更新した新項目へ移動して閉じる。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let* ((file (expand-file-name "index.cpp" directory))
           (text "int first() { return 1; }\nint second() { return 2; }\n")
           source list-buffer)
      (write-region text nil file nil 'silent)
      (find-file file)
      (setq source (current-buffer))
      (should mode-line-format)
      (unwind-protect
          (progn
            (execute-kbd-macro (kbd "C-c i"))
            (setq list-buffer (current-buffer))
            (should (derived-mode-p 'imenu-list-major-mode))
            (should-not mode-line-format)
            (goto-char (point-min))
            (should (search-forward "second" nil t))
            (execute-kbd-macro (kbd "RET"))
            (should (eq (current-buffer) source))
            (should (= (line-number-at-pos) 2))
            (should (equal (buffer-string) text))
            (execute-kbd-macro (vconcat (kbd "M->") "\nint third() { return 3; }"))
            (let ((edited (buffer-string)))
              ;; 既に開いた一覧を選び、利用者向けの g で再走査する。
              (select-window (get-buffer-window list-buffer))
              (execute-kbd-macro (kbd "g"))
              (goto-char (point-min))
              (should (search-forward "third" nil t))
              (execute-kbd-macro (kbd "RET"))
              (should (eq (current-buffer) source))
              (should (string-match-p "int third" (thing-at-point 'line t)))
              (select-window (get-buffer-window list-buffer))
              (execute-kbd-macro (kbd "q"))
              (should-not (get-buffer-window list-buffer))
              (should-not imenu-list-minor-mode)
              (should (eq (current-buffer) source))
              ;; 一覧を閉じた後もソース側のモードラインは表示する。
              (should-not mode-line-invisible-mode)
              (should-not (string-empty-p (format-mode-line mode-line-format)))
              (should (equal (buffer-string) edited))
              (should (buffer-modified-p))))
        (when (bound-and-true-p imenu-list-minor-mode)
          (imenu-list-minor-mode -1))
        (when (buffer-live-p list-buffer) (kill-buffer list-buffer))))))

(ert-deftest my-test-editing-live-dired-file-lifecycle ()
  "一時ファイルを Dired から開き、名前を変え、削除結果を確認する。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((file (expand-file-name "before.txt" directory))
          (renamed (expand-file-name "after.txt" directory)))
      (write-region "fixture\n" nil file nil 'silent)
      (execute-kbd-macro (vconcat (kbd "C-x d C-a C-k") directory (kbd "RET")))
      (should (derived-mode-p 'dired-mode))
      (dired-goto-file file)
      (execute-kbd-macro (kbd "RET"))
      (should (equal (buffer-string) "fixture\n"))
      (execute-kbd-macro (kbd "C-x k RET"))
      (should (derived-mode-p 'dired-mode))
      (dired-goto-file file)
      (execute-kbd-macro (vconcat (kbd "R C-a C-k") renamed (kbd "RET")))
      (should-not (file-exists-p file))
      (should (file-exists-p renamed))
      (dired-goto-file renamed)
      (execute-kbd-macro (kbd "d x y"))
      (should-not (file-exists-p renamed)))))

(ert-deftest my-test-editing-live-compilation-error-navigation ()
  "実シェルの失敗出力を取り込み、コンパイルエラーの行へ移動する。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (require 'compile)
    (let* ((file (expand-file-name "broken.c" directory))
           (compile-command "printf 'broken.c:2:1: error: fixture failure\\n'; exit 1")
           compilation-buffer process)
      (write-region "int value;\ninvalid code\n" nil file nil 'silent)
      (find-file file)
      ;; 短いコマンドは終了時にプロセスがバッファから外れる。開始時に捕捉する。
      (let ((compilation-start-hook
             (cons (lambda (started) (setq process started)) compilation-start-hook)))
        (execute-kbd-macro (kbd "C-c c RET")))
      (setq compilation-buffer (get-buffer "*compilation*"))
      (should (buffer-live-p compilation-buffer))
      (should (processp process))
      (unwind-protect
          (progn
            (let ((attempts 0))
              ;; 終了直後は出力が未処理のことがある。sentinel がプロセスを外すまで待つ。
              (while (and (< attempts 100) (get-buffer-process compilation-buffer))
                (accept-process-output process 0.05)
                (sit-for 0.01)
                (cl-incf attempts)))
            (should-not (get-buffer-process compilation-buffer))
            (should-not (process-live-p process))
            (should (= (process-exit-status process) 1))
            (with-current-buffer compilation-buffer
              ;; 冒頭に表示される printf コマンド自体を出力と取り違えない。
              (should (string-match-p "^broken\\.c:2:1: error: fixture failure" (buffer-string))))
            (execute-kbd-macro (kbd "C-x `"))
            (should (equal buffer-file-name file))
            (should (= (line-number-at-pos) 2))
            (execute-kbd-macro (kbd "M-g l 1 RET"))
            (should (= (line-number-at-pos) 1))
            (execute-kbd-macro (kbd "M-g e fixture RET"))
            (should (equal buffer-file-name file))
            (should (= (line-number-at-pos) 2)))
        (when (process-live-p process) (delete-process process))
        (when (buffer-live-p compilation-buffer) (kill-buffer compilation-buffer))))))

(ert-deftest my-test-editing-live-markdown-export-narrowed ()
  "範囲を絞って変換しても、範囲外の本文は原稿だけに残る。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((source (expand-file-name "日本語 原稿.md" directory))
          (output (expand-file-name "日本語 原稿.html" directory))
          (text "priorsection\n日本語の本文\nnextsection\n"))
      (find-file source)
      (insert text)
      (execute-kbd-macro (kbd "M-< C-n C-SPC C-n C-x n n"))
      (should (buffer-narrowed-p))
      ;; Pandoc 未導入の環境でも同じ変換経路を検証する。
      (unless (executable-find "pandoc") (setq-local markdown-command "cat"))
      (let ((marker (copy-marker (+ 2 (point-min)))))
        (execute-kbd-macro (kbd "C-u C-c C-c e"))
        (should (= (marker-position marker) (+ 2 (point-min)))))
      (should (equal (buffer-string) "日本語の本文\n"))
      (execute-kbd-macro (kbd "C-x n w"))
      (should (equal (buffer-string) text))
      (should-not (buffer-modified-p))
      (with-temp-buffer
        (insert-file-contents source)
        (should (equal (buffer-string) text)))
      (with-temp-buffer
        (insert-file-contents output)
        (should (search-forward "日本語の本文" nil t))
        (should-not (string-match-p "priorsection\\|nextsection" (buffer-string)))))))

(ert-deftest my-test-editing-live-markdown-and-org ()
  "テキストのタブ幅、Markdown の挿入、Org の見出し・TODO 遷移を確認する。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (text-mode)
    (should (= tab-width 2))
    (markdown-mode)
    (execute-kbd-macro "# Heading\n\n")
    (execute-kbd-macro (kbd "C-c TAB"))
    (should (string-suffix-p "    " (buffer-string)))
    (erase-buffer)
    (org-mode)
    (should (= tab-width 8))
    (should (and subword-mode visual-line-mode))
    (execute-kbd-macro "* TODO Task\nbody\n** Child\ntext\n")
    (execute-kbd-macro (kbd "M-< C-c C-t d"))
    (should (string-prefix-p "* DONE Task" (buffer-string)))
    ;; DONE の時刻記録も通常設定どおり残し、折りたたみが本文を変えないことを見る。
    (let ((text (buffer-string)))
      (execute-kbd-macro (kbd "TAB"))
      (should (invisible-p (save-excursion (forward-line 1) (point))))
      (execute-kbd-macro (kbd "S-TAB S-TAB"))
      (should (equal (buffer-string) text)))))

(ert-deftest my-test-editing-live-persistent-history-and-place ()
  "検索語・最近のファイル・カーソル位置を実終了後の別プロセスで復元する。"
  :tags '(:tty-live)
  (let* ((file (my-set-emacs "editing-live-persistent.txt"))
         (writing (equal (getenv "MY_TTY_TEST_PHASE") "write"))
         buffer)
    (unwind-protect
        (save-window-excursion
          (if writing
              (write-region "first\npersistneedle\nthird position\nlast\n"
                            nil file nil 'silent)
            ;; 開いた結果として履歴に入る前に、前プロセスの状態を検査する。
            ;; recentf の既定 handler は HOME を ~ へ縮めて保存する。
            (should (member file (mapcar #'expand-file-name recentf-list)))
            (should (member "persistneedle" search-ring)))
          (execute-kbd-macro (vconcat (kbd "C-x C-f C-a C-k") file (kbd "RET")))
          (setq buffer (current-buffer))
          (if writing
              (progn
                (execute-kbd-macro (kbd "M-< M-x isearch-forward RET persistneedle RET"))
                (should (member "persistneedle" search-ring))
                (execute-kbd-macro (kbd "C-. 3 RET"))
                (should (= (line-number-at-pos) 3)))
            (should (= (line-number-at-pos) 3))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest my-test-editing-live-autorevert-preserves-unsaved ()
  "外部変更を実イベントで反映し、未保存の編集は上書きしない。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((file (expand-file-name "external.txt" directory)))
      (write-region "original\n" nil file nil 'silent)
      (find-file file)
      ;; 未保存状態を検査するため、この fixture の idle 保存だけを止める。
      (setq-local auto-save-visited-mode nil)
      (should global-auto-revert-mode)
      (write-region "external update\n" nil file nil 'silent)
      (let ((attempts 0))
        (while (and (< attempts 100) (not (equal (buffer-string) "external update\n")))
          (sit-for 0.1)
          (cl-incf attempts)))
      (should (equal (buffer-string) "external update\n"))
      (execute-kbd-macro (vconcat (kbd "M->") "local unsaved"))
      (let ((local (buffer-string)))
        (write-region "second external update\n" nil file nil 'silent)
        ;; 通知タイミングによらず実タイマーと同じ更新経路も通す。
        (auto-revert-buffers)
        (should (buffer-modified-p))
        (should (equal (buffer-string) local))
        (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                       "second external update\n"))))))

(ert-deftest my-test-editing-live-extreme-long-line ()
  "100 万文字の単一行では so-long が働き、端末で末尾編集と undo ができる。"
  :tags '(:tty-live)
  (my-test-editing-live--fixture
    (let ((file (expand-file-name "long-line.c" directory)))
      (with-temp-file file
        (insert "/* ")
        (insert-char ?x 1000000)
        (insert " */\n"))
      (find-file file)
      ;; so-long は非表示バッファへの適用を初回描画まで遅延する。
      (redisplay t)
      (sit-for 0.05)
      (should (eq major-mode 'so-long-mode))
      (should buffer-read-only)
      (execute-kbd-macro (kbd "C-x C-q"))
      (should-not buffer-read-only)
      (execute-kbd-macro (kbd "M-> x"))
      (should (eq (char-before) ?x))
      (execute-kbd-macro (kbd "C-/"))
      (should (eq (char-before) ?\n))
      (redisplay t))))

(provide 'my-test-editing-live)
;;; my-test-editing-live.el ends here
