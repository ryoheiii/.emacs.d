;;; my-test-audit.el --- 監査で発見した操作境界の回帰検証 -*- lexical-binding: t; -*-
;;; Commentary:
;; 各コマンドを固定入力で実行し、結果と対象外データの保全を確認する。
;;; Code:
(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'symbol-overlay)
(require 'my-gtags)

;;; タグ検索の非同期プロセス
(defun my-test-audit--ggtags-output (action status callback &optional launch)
  "実プロセスを STATUS で終了し、CALLBACK の実行中に発生したエラーを返す。
ACTION が kill なら出力バッファを削除し、detach なら出力先だけを外す。"
  (require 'ggtags)
  (unless (executable-find "sh") (ert-skip "sh コマンドが必要です"))
  (let ((buffer (generate-new-buffer " *ggtags-output-fixture*"))
        (process-connection-type nil)
        proc events errors)
    (unwind-protect
        (progn
          ;; 入力を待たせ、バッファを閉じる順序を待ち時間に依存させない。
          (let ((cmds (list "sh" "-c"
                            (format "read -r value; printf '%%s\\n' \"$value\"; exit %d" status))))
            (setq proc (if launch (funcall launch buffer cmds callback)
                         (ggtags-global-output buffer cmds callback))))
          (let ((sentinel (process-sentinel proc)))
            ;; Emacs が message へ変換する前に記録し、非同期エラーを偽 PASS にしない。
            (set-process-sentinel
             proc (lambda (process event)
                    (push event events)
                    (condition-case err
                        (funcall sentinel process event)
                      (error (push err errors))))))
          (pcase action
            ('kill (kill-buffer buffer))
            ('detach (set-process-buffer proc nil))
            ((pred functionp) (funcall action buffer proc)))
          (when (process-live-p proc)
            (process-send-string proc "fixture-output\n"))
          (cl-loop repeat 100
                   while (or (process-live-p proc) (not events))
                   do (accept-process-output proc 0.02))
          (should-not (process-live-p proc))
          (should events)
          errors)
      (when (and proc (process-live-p proc)) (delete-process proc))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest my-test-audit-ggtags-output-live-buffer ()
  "正常な出力先には本文と終了コードを渡す。失敗終了も callback へ届ける。"
  :tags '(:audit)
  (dolist (status '(0 7))
    (let (calls)
      (should-not
       (my-test-audit--ggtags-output
        nil status (lambda (code) (push (list code (buffer-string)) calls))))
      (should (equal calls (list (list status "fixture-output\n")))))))

(ert-deftest my-test-audit-ggtags-output-missing-buffer ()
  "出力先の削除・解除後に終了しても、callback や sentinel エラーを発生させない。"
  :tags '(:audit)
  (dolist (action '(kill detach))
    (let (called)
      (should-not
       (my-test-audit--ggtags-output action 0 (lambda (_) (setq called t))))
      (should-not called))))

(ert-deftest my-test-audit-ggtags-output-callback-error ()
  "出力先が生きている場合の callback のエラーは握り潰さない。"
  :tags '(:audit)
  (should (equal (my-test-audit--ggtags-output
                  nil 0 (lambda (_) (error "fixture-callback-error")))
                 '((error "fixture-callback-error")))))

(defun my-test-audit--ggtags-definition-process (source cmds callback &optional definition)
  "SOURCE から定義表示を要求し、外部検索だけ CMDS のローカル処理に置く。
DEFINITION が非 nil なら、その関数で検索結果を整形する。"
  (let ((output (symbol-function 'ggtags-global-output)))
    (cl-letf (((symbol-function 'ggtags-check-project) #'ignore)
              ((symbol-function 'ggtags-find-project) #'ignore)
              ((symbol-function 'ggtags-program-path) (lambda (_) "sh"))
              ((symbol-function 'ggtags-sort-by-nearness-p) #'ignore)
              ((symbol-function 'ggtags-global-output)
               (lambda (buffer _cmds handler &optional cutoff)
                 (funcall output buffer cmds handler cutoff))))
      (with-current-buffer source
        (let ((ggtags-get-definition-function
               (or definition (lambda (_defs) "fixture-definition")))
              (ggtags-print-definition-function callback))
          (ggtags-show-definition "fixture"))))))

(ert-deftest my-test-audit-ggtags-new-definition-finishes-before-old ()
  "旧検索の停止が遅れても、新検索の結果だけを返し、旧出力を混ぜない。"
  :tags '(:audit)
  (require 'ggtags)
  (skip-unless (executable-find "sh"))
  (let ((source (generate-new-buffer " *ggtags-source-order*"))
        (process-connection-type nil)
        old new output calls events errors)
    (cl-labels
        ((observe (proc)
           (let ((sentinel (process-sentinel proc)))
             (set-process-sentinel
              proc (lambda (process event)
                     (push process events)
                     (condition-case err
                         (funcall sentinel process event)
                       (error (push err errors))))))))
      (unwind-protect
          (progn
            (setq old
                  (my-test-audit--ggtags-definition-process
                   source '("sh" "-c"
                            "trap '' INT; printf '/fixture.c:1:int old(void) {}\n'; read -r value")
                   (lambda (defs) (push (list 'old defs) calls)) #'identity))
            (observe old)
            ;; 出力を待つことで、INT を保留する trap の設定完了も確認する。
            (cl-loop repeat 100
                     while (with-current-buffer (process-buffer old) (= (buffer-size) 0))
                     do (accept-process-output old 0.02))
            (should (> (with-current-buffer (process-buffer old) (buffer-size)) 0))
            (setq output (process-buffer old))
            (setq new
                  (my-test-audit--ggtags-definition-process
                   source '("sh" "-c" "printf '/fixture.c:2:int new(void) {}\n'")
                   (lambda (defs) (push (list 'new defs) calls)) #'identity))
            (observe new)
            (should (eq output (process-buffer new)))
            (should-not (process-buffer old))
            (should (process-live-p old))
            (should (eq my/gtags-definition-process new))
            (cl-loop repeat 100
                     while (or (process-live-p new) (not (memq new events)))
                     do (accept-process-output new 0.02))
            (should (memq new events))
            (should-not errors)
            (should (equal calls '((new (("int new(void) {}" "fixture" "/fixture.c" 2))))))
            (should-not my/gtags-definition-process)
            (when (process-live-p old)
              (process-send-string old "finish\n"))
            (cl-loop repeat 100
                     while (or (process-live-p old) (not (memq old events)))
                     do (accept-process-output old 0.02))
            (should (memq old events))
            (should-not errors)
            (should (equal calls '((new (("int new(void) {}" "fixture" "/fixture.c" 2)))))))
        (dolist (proc (list old new))
          (when (and proc (process-live-p proc)) (delete-process proc)))
        (when (buffer-live-p source) (kill-buffer source))
        (when (get-buffer " *ggtags-definition*")
          (kill-buffer " *ggtags-definition*"))))))

(ert-deftest my-test-audit-ggtags-definition-source-lifetime ()
  "要求元を閉じた eldoc 完了は捨て、元が生きていればそこへ定義を表示する。"
  :tags '(:audit)
  (dolist (action '(nil kill))
    (let (calls)
      (should-not
       (my-test-audit--ggtags-output
        action 0 (lambda (text) (push (list text (buffer-name)) calls))
        #'my-test-audit--ggtags-definition-process))
      (should (equal calls
                     (unless action '(("fixture-definition" " *ggtags-output-fixture*")))))
      (should-not (get-buffer " *ggtags-definition*")))))

(ert-deftest my-test-audit-ggtags-definition-callback-error ()
  "ソースが生きているときの定義表示エラーも、非同期ラッパーで隠さない。"
  :tags '(:audit)
  (should (equal (my-test-audit--ggtags-output
                  nil 0 (lambda (_) (error "fixture-definition-error"))
                  #'my-test-audit--ggtags-definition-process)
                 '((error "fixture-definition-error")))))

(ert-deftest my-test-audit-ggtags-definition-preserves-reused-output ()
  "要求元の生死にかかわらず、出力先を再利用した別プロセスのバッファを残す。"
  :tags '(:audit)
  (dolist (close-source '(nil t))
    (let (output replacement called)
      (unwind-protect
          (progn
            (should-not
             (my-test-audit--ggtags-output
              (lambda (source proc)
                (setq output (process-buffer proc))
                (when close-source (kill-buffer source))
                (setq replacement
                      (start-process "ggtags-replacement" output "sh" "-c" "read -r value"))
                (set-process-query-on-exit-flag replacement nil))
              0 (lambda (_) (setq called t)) #'my-test-audit--ggtags-definition-process))
            (should-not called)
            (should (buffer-live-p output))
            (should (process-live-p replacement))
            (should (eq (process-buffer replacement) output)))
        (when replacement
          (set-process-sentinel replacement #'ignore)
          (delete-process replacement))
        (when (buffer-live-p output) (kill-buffer output))))))

(ert-deftest my-test-audit-gnus-theme-load ()
  :tags '(:audit)
  ;; 遅延ロード時にテーマと標準 face の継承が循環すると Emacs 31 は失敗する。
  (should (require 'gnus)))

(ert-deftest my-test-audit-rename-visible-boundaries ()
  :tags '(:audit)
  (dolist (names '(("foo" "longer_name") ("count" "x") ("foo" "x\\&%s")))
    (pcase-let ((`(,old ,new) names))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert old " " old "bar " old "\n" old)
        (goto-char (point-min))
        (let ((end (line-end-position)))
          (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 1))
                    ((symbol-function 'window-end) (lambda (&rest _) end))
                    ((symbol-function 'read-string) (lambda (&rest _) new)))
            (my-symbol-overlay-rename-visible)))
        (should (equal (buffer-string) (concat new " " old "bar " new "\n" old)))))))

(ert-deftest my-test-audit-rename-function-boundaries ()
  :tags '(:audit)
  (dolist (new '("a_longer_name" "x"))
    (with-temp-buffer
      (c-mode)
      (insert "void first() { int count; count++; }\nvoid next() { int count; }\n")
      (goto-char (point-min))
      (search-forward "count")
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) new)))
        (my-symbol-overlay-rename-in-function))
      (should (equal (buffer-string)
                     (format "void first() { int %s; %s++; }\nvoid next() { int count; }\n" new new))))))

(ert-deftest my-test-audit-rename-visible-partial-symbols ()
  :tags '(:audit)
  ;; 画面の両端が識別子の途中でも、見えている部分だけを一致と見なさない。
  ;; 既に narrowing されている場合も、隠れた前後の文字を境界判定に使う。
  (dolist (narrowed '(nil t))
    (dolist (new '("x" "longer_name" ""))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "barfoo foo foobar foo")
        (when narrowed (narrow-to-region 4 15))
        (goto-char 8)
        (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 4))
                  ((symbol-function 'window-end) (lambda (&rest _) 15))
                  ((symbol-function 'read-string) (lambda (&rest _) new)))
          (my-symbol-overlay-rename-visible))
        (should (= (point-min) (if narrowed 4 1)))
        (should (= (point-max) (+ (if narrowed 15 22) (- (length new) 3))))
        (widen)
        (should (equal (buffer-string) (concat "barfoo " new " foobar foo")))))))

(ert-deftest my-test-audit-rename-truncated-source ()
  "範囲端で欠けた識別子から、別の短い識別子を置換しない。"
  :tags '(:audit)
  (with-temp-buffer
    (insert "barfoo foo foobar")
    (narrow-to-region 4 15)
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (ert-fail "入力前に中止する"))))
      (dolist (pos '(5 13))
        (goto-char pos)
        (should-error (my-symbol-overlay-rename-visible) :type 'user-error)
        (should-error (my-symbol-overlay-rename-in-function) :type 'user-error)))
    (should (equal (buffer-string) "foo foo foo"))))

(ert-deftest my-test-audit-rename-partially-hidden-symbol ()
  :tags '(:audit)
  (with-temp-buffer
    (insert "foo foo foo")
    (goto-char 1)
    (put-text-property 6 7 'invisible t)
    (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 1))
              ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
              ((symbol-function 'read-string) (lambda (&rest _) "longer")))
      (my-symbol-overlay-rename-visible))
    (should (equal (buffer-string) "longer foo longer"))
    ;; 関数内置換には表示の制限を適用しない。
    (my/symbol-overlay-replace-region "foo" "bar" (point-min) (point-max))
    (should (equal (buffer-string) "longer bar longer"))))

(ert-deftest my-test-audit-rename-preserves-narrowed-scope ()
  :tags '(:audit)
  (with-temp-buffer
    (insert "foo foo foo")
    (narrow-to-region 5 8)
    (my/symbol-overlay-replace-region "foo" "longer_name" 1 12)
    (should (= (point-min) 5))
    (should (= (point-max) 16))
    (widen)
    (should (equal (buffer-string) "foo longer_name foo"))))

(ert-deftest my-test-audit-rename-atomic-error ()
  :tags '(:audit)
  (with-temp-buffer
    ;; 末尾から置換するため、先頭を読み取り専用にして 2 回目だけ失敗させる。
    (insert "foo foo")
    (put-text-property 1 4 'read-only t)
    (goto-char 1)
    (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 1))
              ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
              ((symbol-function 'read-string) (lambda (&rest _) "bar")))
      (should-error (my-symbol-overlay-rename-visible) :type 'text-read-only))
    (should (equal (buffer-string) "foo foo"))))

(ert-deftest my-test-audit-rename-no-symbol ()
  :tags '(:audit)
  (with-temp-buffer
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "bar")))
      (should-error (my-symbol-overlay-rename-visible) :type 'user-error))))

(ert-deftest my-test-audit-global-source-colons ()
  :tags '(:audit)
  (dolist (file '("./main.cpp" "./dir%3a12%3a/main%25.cpp"))
    (cl-letf (((symbol-function 'call-process)
               (lambda (_program _in _out _display &rest args)
                 (should (member "--encode-path=:%\n" args))
                 (insert file ":12:printf(\"host:8080:ready\");\n") 0)))
      (let* ((item (car (my/gtags--run "-d" "symbol")))
             (loc (xref-item-location item)))
        (should (= (xref-file-location-line loc) 12))
        (should (equal (xref-file-location-file loc)
                       (expand-file-name
                        (if (equal file "./main.cpp") file "./dir:12:/main%.cpp")
                        (my/gtags--project-root))))))))

(ert-deftest my-test-audit-global-relative-paths ()
  "Global の相対パス先頭の ~ を保ち、不正な行を次のファイル名へ混ぜない。"
  :tags '(:audit)
  (cl-letf (((symbol-function 'my/gtags--call)
             (lambda (&rest _)
               (concat "~/demo%3a1%25.c:1:int first;\n"
                       "invalid\n\n"
                       "src/main.c:2:int second;\n"))))
    (let ((items (my/gtags--run "-d" "symbol"))
          (root (my/gtags--project-root)))
      (should (equal (mapcar (lambda (item)
                               (xref-file-location-file (xref-item-location item)))
                             items)
                     (list (expand-file-name "./~/demo:1%.c" root)
                           (expand-file-name "src/main.c" root))))
      (should (equal (mapcar #'xref-item-summary items) '("int first;" "int second;"))))))

(ert-deftest my-test-audit-global-result-path-reuse ()
  "同一ファイルのパス変換は検索ごとに一度だけ行い、参照の行番号を保つ。"
  :tags '(:audit)
  (let ((convert (symbol-function 'my/gtags--result-path))
        (calls 0))
    (cl-letf (((symbol-function 'my/gtags--call)
               (lambda (&rest _) "a%253a.c:9:x\nb.c:2:y\na%253a.c:15:z\n"))
              ((symbol-function 'my/gtags--result-path)
               (lambda (path root)
                 (cl-incf calls)
                 (funcall convert path root))))
      (dotimes (_ 2)
        (let ((locations (mapcar #'xref-item-location (my/gtags--run "-r" "symbol"))))
          (should (equal (mapcar #'xref-file-location-line locations) '(9 2 15)))
          (should (string-suffix-p "/a%3a.c" (xref-file-location-file (car locations))))))
      (should (= calls 4)))))

(ert-deftest my-test-audit-global-process-failure ()
  :tags '(:audit)
  (dolist (status '(2 "killed"))
    (cl-letf (((symbol-function 'call-process) (lambda (&rest _) status)))
      (should-error (my/gtags--run "-d" "symbol") :type 'user-error))))

(ert-deftest my-test-audit-directory-completion-without-io ()
  :tags '(:audit)
  (let* ((first (propertize "b-dir/" 'index 1))
         (second (propertize "b-dir/" 'index 2))
         (files (list "c-file" first "a-file" "z-dir/" second))
         (original (copy-sequence files))
         (directory-p (symbol-function 'directory-name-p))
         (calls 0))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (&rest _) (error "I/O禁止")))
              ((symbol-function 'directory-name-p)
               (lambda (name) (cl-incf calls) (funcall directory-p name))))
      (let ((sorted (my/vertico-sort-directories-first files)))
        (should (equal sorted '("b-dir/" "b-dir/" "z-dir/" "a-file" "c-file")))
        (should (eq (car sorted) first))
        (should (eq (cadr sorted) second))
        (should (equal files original))
        (should (= calls (length files)))))))

(ert-deftest my-test-audit-copy-format-and-clipboard ()
  :tags '(:audit)
  (with-temp-buffer
    (setq buffer-file-name "/tmp/test-%s.c")
    (dolist (view (list (current-buffer) (clone-indirect-buffer nil nil)))
      (with-current-buffer view
        (let* ((kill-ring nil) copied (select-enable-clipboard t)
               (interprogram-cut-function (lambda (text &optional _) (setq copied text))))
          (my/copy-file-name)
          (should (equal (car kill-ring) "test-%s.c"))
          (should (equal copied "test-%s.c"))
          (cl-letf (((symbol-function 'file-truename) (lambda (_) "/tmp/real-%s.c")))
            (should (string-suffix-p "/tmp/real-%s.c" (my/copy-file-path)))
            (should (equal copied "/tmp/real-%s.c"))))))))

(ert-deftest my-test-audit-package-candidates ()
  :tags '(:audit)
  (cl-letf (((symbol-function 'completing-read)
             (lambda (_prompt collection &rest _)
               (should (member "package" (all-completions "package" collection))) "package")))
    (should-not (call-interactively #'my/should-use-straight))))

(ert-deftest my-test-audit-core-library-classification ()
  :tags '(:audit)
  (dolist (library '(simple subr-x package cl-lib))
    (should-not (my/should-use-straight library)))
  (should (my/should-use-straight 'my-nonexistent-external-library)))

(ert-deftest my-test-audit-consult-search-host ()
  "検索先の rg に応じてコマンドを選び、検索ディレクトリと初期入力を引き継ぐ。"
  :tags '(:audit)
  (require 'consult)
  (require 'tramp)
  (let ((remote-dir "/ssh:stub:/project/"))
    (dolist (installed '(t nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (program &optional remote)
                   (should (equal program "rg"))
                   (when (if (and remote (file-remote-p default-directory))
                             installed (not installed))
                     "/bin/rg")))
                ((symbol-function 'consult-ripgrep) (lambda (&rest args) (cons 'rg args)))
                ((symbol-function 'consult-grep) (lambda (&rest args) (cons 'grep args))))
        (should (equal (my/consult-ripgrep-or-grep remote-dir "init")
                       (list (if installed 'rg 'grep) remote-dir "init")))
        ;; C-u で検索先を選んだ後の実行環境で判定する。
        (cl-letf (((symbol-function 'consult--directory-prompt)
                   (lambda (_prompt dir)
                     (should (equal dir '(4)))
                     (list "検索" '(".") remote-dir)))
                  ((symbol-function 'consult--ripgrep-make-builder)
                   (lambda (_) (throw 'builder 'rg)))
                  ((symbol-function 'consult--grep-make-builder)
                   (lambda (_) (throw 'builder 'grep))))
          (should (eq (catch 'builder (my/consult-ripgrep-or-grep '(4)))
                      (if installed 'rg 'grep))))
        (let ((default-directory remote-dir))
          (should (equal (my/consult-ripgrep-or-grep)
                         (list (if installed 'rg 'grep) nil nil)))
          (should (equal (my/consult-ripgrep-or-grep temporary-file-directory)
                         (list (if installed 'grep 'rg) temporary-file-directory nil))))))))

(ert-deftest my-test-audit-window-input ()
  :tags '(:audit)
  (save-window-excursion
    (delete-other-windows)
    (let ((current-prefix-arg nil))
      (call-interactively #'my/split-window-horizontally-n))
    (should (= (length (window-list)) 2))
    (cl-letf (((symbol-function 'read-key) (lambda (&rest _) 'left)))
      (my/window-resizer))
    (dolist (n '(0 1 -1))
      (should-error (my/split-window-horizontally-n n) :type 'user-error)
      (should-error (my/split-window-vertically-n n) :type 'user-error))
    (delete-other-windows)
    (dolist (split '(my/split-window-horizontally-n my/split-window-vertically-n))
      (let ((before (current-window-configuration)))
        ;; 分割後のウィンドウが最小サイズを下回る指定。
        (let ((window-min-width 8) (window-min-height 4))
          (should-error (funcall split (if (eq split 'my/split-window-horizontally-n)
                                           (window-total-width) (window-total-height)))))
        (should (compare-window-configurations before (current-window-configuration))))
      (funcall split 3)
      (should (= (length (window-list)) 3))
      (delete-other-windows))))

(ert-deftest my-test-audit-nvm-unusable-alias ()
  "default 自体や参照先がディレクトリでも fnm の探索を続ける。"
  :tags '(:audit)
  (let* ((root (make-temp-file "my-test-nvm-" t))
         (alias (expand-file-name "alias/default" root))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (setenv "NVM_DIR" root)
          (make-directory (expand-file-name "alias/lts" root) t)
          (dolist (kind '(directory indirect))
            (if (eq kind 'directory)
                (make-directory alias)
              (delete-directory alias)
              (with-temp-file alias (insert "lts\n")))
            (let (paths)
              (cl-letf (((symbol-function 'my/copilot--prepend-to-path)
                         (lambda (dir) (push dir paths))))
                (my/copilot-setup-node-path))
              (should (string-suffix-p "/fnm/aliases/default/bin" (car paths))))))
      (delete-directory root t))))

(ert-deftest my-test-audit-nvm-version-boundary ()
  :tags '(:audit)
  ;; 親ディレクトリ名の角括弧をワイルドカードとして扱わない。
  (let ((root (make-temp-file "my-test-nvm-[dev]-" t))
        (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "alias" root))
          (dolist (v '("v22.1.0" "v22.1.9" "v22.10.0" "v220.0.0"))
            (let ((bin (file-name-concat root "versions/node" v "bin")))
              (make-directory bin t)
              (make-symbolic-link (expand-file-name invocation-name invocation-directory)
                                  (file-name-concat bin "node"))))
          ;; 新しい版の導入途中で bin だけがあっても、実行可能な版を優先する。
          (make-directory (expand-file-name "versions/node/v22.11.0/bin" root) t)
          (setenv "NVM_DIR" root)
          (dolist (entry '(("v22.1" . "v22.1.9") ("22" . "v22.10.0") ("22.1.0" . "v22.1.0")))
            (with-temp-file (expand-file-name "alias/default" root) (insert (car entry)))
            (let (selected)
              (cl-letf (((symbol-function 'my/copilot--prepend-to-path)
                         (lambda (dir) (when (string-prefix-p root dir) (setq selected dir)))))
                (my/copilot-setup-node-path))
              (should (equal selected (expand-file-name (concat "versions/node/" (cdr entry) "/bin") root)))))
          ;; 版一覧を読めない環境でも、起動と他の導入先の探索を止めない。
          (cl-letf (((symbol-function 'directory-files) (lambda (&rest _) (signal 'file-error nil))))
            (should-not (my/copilot--nvm-bin root))))
      (delete-directory root t))))

(ert-deftest my-test-audit-non-native-early-init ()
  :tags '(:audit)
  ;; 変数自体が存在しないビルドを再現し、ハーネスで補わない。
  (cl-progv '(native-comp-eln-load-path) nil
    (load (expand-file-name "early-init.el" user-emacs-directory) nil t)))

(ert-deftest my-test-audit-rename-single-undo ()
  :tags '(:audit)
  (with-temp-buffer
    (buffer-enable-undo)
    (insert "foo foobar foo")
    (undo-boundary)
    (goto-char 1)
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "longer")))
      (my-symbol-overlay-rename-in-function))
    (undo-boundary)
    (undo-only 1)
    (should (equal (buffer-string) "foo foobar foo"))))

(ert-deftest my-test-audit-markdown-spell-policy ()
  :tags '(:audit)
  (require 'markdown-mode)
  (require 'flyspell)
  ;; 設定フックによる有効・無効の方針を検査し、外部辞書の有無に依存させない。
  (let ((ispell-program-name "my-test-missing-ispell"))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "/fixture/spell"))
              ((symbol-function 'flyspell-mode)
               (lambda (arg) (setq-local flyspell-mode (> arg 0)))))
      (with-temp-buffer
        (markdown-mode)
        (should (bound-and-true-p flyspell-mode))
        (my/flyspell-disable)
        (should (bound-and-true-p flyspell-mode))
        (insert (make-string 3001 ?a))
        (my/flyspell-disable-in-large-buffer)
        (should-not flyspell-mode))
      (with-temp-buffer
        (cl-letf (((symbol-function 'flyspell-mode)
                   (lambda (&rest _) (ert-fail "未起動の Flyspell をロードした"))))
          (text-mode))
        (flyspell-mode 1)
        (my/flyspell-disable)
        (should-not flyspell-mode)))))

(ert-deftest my-test-audit-large-source-skips-spell-process ()
  "大きな C ソースは、モード変更のたびに辞書プロセスを起動しない。"
  :tags '(:audit)
  (dolist (size '(3001 1048576))
    (with-temp-buffer
      (insert "/*" (make-string size ?a) "*/\nint value;\n")
      (cl-letf (((symbol-function 'flyspell-prog-mode)
                 (lambda () (ert-fail "大きなソースで辞書を起動しました"))))
        (c-mode)
        ;; find-file-hook に頼ると、手動のモード切替で再び有効になる。
        (c-mode)))))

(ert-deftest my-test-audit-missing-spell-program ()
  "外部辞書コマンドが無い環境でも C と Markdown の編集を開始できる。"
  :tags '(:audit)
  (require 'ispell)
  (let ((ispell-program-name "my-test-missing-spell-program"))
    (cl-letf (((symbol-function 'flyspell-prog-mode)
               (lambda () (ert-fail "存在しない辞書で prog-mode を有効化しました")))
              ((symbol-function 'flyspell-mode)
               (lambda (arg)
                 (when (> arg 0)
                   (ert-fail "存在しない辞書で flyspell を有効化しました")))))
      (with-temp-buffer (c-mode))
      (with-temp-buffer (markdown-mode)))))

(ert-deftest my-test-audit-source-spell-size-boundary ()
  "辞書がある小さな C バッファのチェックと 3000 文字境界を維持する。"
  :tags '(:audit)
  (require 'ispell)
  (let ((ispell-program-name "my-test-spell-program")
        (find-executable (symbol-function 'executable-find)))
    (dolist (size '(0 2999 3000 3001))
      (with-temp-buffer
        (insert-char ?\s size)
        (let ((calls 0))
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (command &rest args)
                       (if (equal command "my-test-spell-program") "/fixture/spell"
                         (apply find-executable command args))))
                    ((symbol-function 'flyspell-prog-mode)
                     (lambda () (cl-incf calls))))
            (c-mode))
          (should (= calls (if (<= size 3000) 1 0))))))))

(defmacro my-test-audit--with-spell-engine (&rest body)
  "辞書プロセスだけを隔離し、実際の minor-mode と変更フックで BODY を実行する。"
  (declare (indent 0) (debug t))
  `(progn
     (require 'flyspell)
     (require 'markdown-mode)
     (let ((ispell-program-name "my-test-spell-program")
           (find-executable (symbol-function 'executable-find)))
       (cl-letf (((symbol-function 'executable-find)
                  (lambda (command &rest args)
                    (if (equal command "my-test-spell-program") "/fixture/spell"
                      (apply find-executable command args))))
                 ((symbol-function 'flyspell--mode-on) #'ignore))
         ,@body))))

(ert-deftest my-test-audit-auto-spell-stops-on-growth ()
  "空から自動開始した C/Markdown は、実際の挿入で 3001 文字になると停止する。"
  :tags '(:audit)
  (my-test-audit--with-spell-engine
    (dolist (mode '(c-mode markdown-mode))
      (with-temp-buffer
        (funcall mode)
        (should flyspell-mode)
        (insert-char ?a 3001)
        (should-not flyspell-mode)
        ;; 縮小だけでは、編集のたびに辞書を再起動しない。
        (erase-buffer)
        (should-not flyspell-mode)))))

(ert-deftest my-test-audit-auto-spell-growth-boundary ()
  "自動チェックは 3000 文字まで維持し、その次の 1 文字で停止する。"
  :tags '(:audit)
  (my-test-audit--with-spell-engine
    (dolist (mode '(c-mode markdown-mode))
      (with-temp-buffer
        (funcall mode)
        (insert-char ?a 3000)
        (should flyspell-mode)
        (my/consult-yasnippet-preview
         (lambda () (insert "a") (delete-char -1)))
        (should flyspell-mode)
        (when (eq mode 'markdown-mode)
          (let ((markdown-before-export-hook (list (lambda () (insert "a")))))
            (cl-letf (((symbol-function 'my/markdown-standalone) #'ignore))
              (my/markdown-render-html (current-buffer))))
          (should (= (buffer-size) 3000))
          (should flyspell-mode))
        (insert "a")
        (should-not flyspell-mode)))))

(ert-deftest my-test-audit-auto-spell-respects-manual-toggle ()
  "自動開始後の明示的な on/off は、後の入力で自動制御に上書きされない。"
  :tags '(:audit)
  (my-test-audit--with-spell-engine
    (dolist (mode '(c-mode markdown-mode))
      (dolist (arg '(1 -1))
        (with-temp-buffer
          (funcall mode)
          (should flyspell-mode)
          ;; 既に on でも、明示的な on は利用者が選んだ状態として扱う。
          (flyspell-mode arg)
          (should-not (bound-and-true-p my/flyspell-auto-enabled))
          (insert-char ?a 3001)
          (should (eq (not (null flyspell-mode)) (> arg 0))))))))

(ert-deftest my-test-audit-auto-spell-major-mode-cleanup ()
  "モードを切り替えると自動状態を解放し、新モードの手動チェックに干渉しない。"
  :tags '(:audit)
  (my-test-audit--with-spell-engine
    (dolist (mode '(c-mode markdown-mode))
      (with-temp-buffer
        (funcall mode)
        (should (bound-and-true-p my/flyspell-auto-enabled))
        (insert "typo")
        (let ((overlay (make-overlay (point-min) (point-max))))
          (overlay-put overlay 'flyspell-overlay t)
          (fundamental-mode)
          ;; 通常の OFF を通し、旧モードの誤字表示まで片付ける。
          (should-not (overlay-buffer overlay)))
        (should-not (bound-and-true-p my/flyspell-auto-enabled))
        (should-not (memq #'my/flyspell-stop-auto-on-growth after-change-functions))
        (flyspell-mode 1)
        (insert-char ?a 3001)
        (should flyspell-mode)))))

(ert-deftest my-test-audit-auto-spell-failed-start-is-unmanaged ()
  "Flyspell が起動エラーを内部処理した場合は、自動開始済みと記録しない。"
  :tags '(:audit)
  (my-test-audit--with-spell-engine
    (cl-letf (((symbol-function 'flyspell--mode-on)
               (lambda (&rest _) (error "fixture: 辞書の起動失敗"))))
      (dolist (mode '(c-mode markdown-mode))
        (with-temp-buffer
          (let ((inhibit-message t))
            (ert-with-message-capture messages
              (funcall mode)
              (should (string-search "fixture: 辞書の起動失敗" messages))))
          (should-not flyspell-mode)
          (should-not (bound-and-true-p my/flyspell-auto-enabled))
          (should-not (memq #'my/flyspell-stop-auto-on-growth after-change-functions)))))))

(ert-deftest my-test-audit-markdown-export-command ()
  :tags '(:audit)
  (require 'markdown-mode)
  (let ((file (make-temp-file "my-test-export-" nil ".html")))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (insert "# 見出し\n\n本文\n")
          ;; 外部 pandoc を必要としない固定変換器。export が実効コマンドを使うかを確認。
          (let ((markdown-command "cat")
                (buffer-file-name (concat file ".md")))
            (unwind-protect
                (markdown-export file)
              (when (file-exists-p buffer-file-name) (delete-file buffer-file-name))))
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-match-p "見出し" (buffer-string)))
            (should (string-match-p "本文" (buffer-string)))))
      (delete-file file))))

(ert-deftest my-test-audit-markdown-export-protects-edits ()
  "変換器にかかわらず、出力先の編集中の内容と保存済みの内容を両方保つ。"
  :tags '(:audit)
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-html-edits-" t))
         (output (expand-file-name "document.html" directory))
         (real-find (symbol-function 'executable-find))
         html)
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name (expand-file-name "document.md" directory))
          (insert "# 本文\n")
          (with-temp-file output (insert "保存済み\n"))
          (setq html (find-file-noselect output))
          (with-current-buffer html (goto-char (point-max)) (insert "編集中\n"))
          (dolist (method '(mdh fallback forced))
            (let ((markdown-command "cat"))
              (cl-letf (((symbol-function 'executable-find)
                         (lambda (command &rest args)
                           (if (equal command "mdh")
                               (unless (eq method 'fallback) "/test/mdh")
                             (apply real-find command args)))))
                (should-error (my-markdown-export (eq method 'forced)) :type 'user-error)))
            (should (buffer-modified-p html))
            (with-current-buffer html
              (should (equal (buffer-string) "保存済み\n編集中\n")))
            (with-temp-buffer
              (insert-file-contents output)
              (should (equal (buffer-string) "保存済み\n"))))
          ;; 原稿保存のフックや変換待ちの間に始まった編集も消さない。
          (with-current-buffer html (revert-buffer t t))
          (save-buffer)
          (cl-letf (((symbol-function 'process-file)
                     (lambda (&rest args)
                       (with-temp-file (car (last args)) (insert "変換結果"))
                       (with-current-buffer html (insert "変換中の編集"))
                       0)))
            (should-error (my/markdown-run-mdh "mdh" buffer-file-name output nil)
                          :type 'user-error))
          (should (buffer-modified-p html))
          (with-temp-buffer
            (insert-file-contents output)
            (should (equal (buffer-string) "保存済み\n"))))
      (when (buffer-live-p html)
        (with-current-buffer html (set-buffer-modified-p nil))
        (kill-buffer html))
      (delete-directory directory t))))

(ert-deftest my-test-audit-markdown-export-protects-source ()
  "Pandoc でも HTML のリンク先が元の Markdown なら変換前に止める。"
  :tags '(:audit)
  (skip-unless (not (eq system-type 'windows-nt)))
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-html-link-" t))
         (source (expand-file-name "document.md" directory))
         (output (expand-file-name "document.html" directory)))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name source)
          (insert "# 本文\n")
          (save-buffer)
          (make-symbolic-link source output)
          (cl-letf (((symbol-function 'markdown-export)
                     (lambda (&rest _) (ert-fail "元ファイルへ出力してはならない"))))
            (should-error (my-markdown-export t) :type 'user-error)))
      (delete-directory directory t))))

(ert-deftest my-test-audit-markdown-export-narrowed-source ()
  "範囲を絞ったまま変換しても、未保存の本文と前後の原稿を失わない。"
  :tags '(:audit)
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-md-narrow-" t))
         (source (expand-file-name "document.md" directory))
         (output (expand-file-name "document.html" directory))
         (text "前の節\n編集中の本文\n後の節\n"))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name source)
          (insert text)
          (narrow-to-region 5 12)
          (let ((markdown-command "cat")
                (marker (copy-marker 13))
                (overlay (make-overlay 5 7))
                (tick (buffer-chars-modified-tick)))
            (should (equal (my-markdown-export t) output))
            ;; 全文の消去と再挿入は、範囲外のマーカーや強調表示を壊す。
            (should (= (marker-position marker) 13))
            (should (= (overlay-start overlay) 5))
            (should (= (overlay-end overlay) 7))
            (should (= (buffer-chars-modified-tick) tick)))
          (should (equal (buffer-string) "編集中の本文\n"))
          (widen)
          (should (equal (buffer-string) text))
          (with-temp-buffer
            (insert-file-contents output)
            (should (string-search "編集中の本文" (buffer-string)))
            (should-not (string-search "前の節" (buffer-string)))
            (should-not (string-search "後の節" (buffer-string))))
          ;; 保存済みの原稿では、変換フックの編集だけが HTML に反映される。
          (narrow-to-region 5 12)
          (goto-char 7)
          (let ((markdown-command "cat")
                (markdown-before-export-hook
                 (list (lambda () (goto-char (point-min)) (insert "変換用"))))
                (markdown-after-export-hook
                 (list (lambda () (goto-char (point-max)) (insert "<!-- 完了 -->\n")))))
            (my-markdown-export t))
          (should (= (point) 7))
          (should (equal (buffer-string) "編集中の本文\n"))
          (should-not (buffer-modified-p))
          (with-temp-buffer
            (insert-file-contents output)
            (should (search-forward "変換用編集中の本文" nil t))
            (should (search-forward "<!-- 完了 -->" nil t)))
          (with-temp-buffer
            (insert-file-contents source)
            (should (equal (buffer-string) text))))
      (delete-directory directory t))))

(ert-deftest my-test-audit-markdown-uppercase ()
  "大文字や混在した拡張子でも Markdown の明示改行を保つ。"
  :tags '(:audit)
  (dolist (name '("README.MD" "sample.Md" "sample.md"))
    (with-temp-buffer
      (setq buffer-file-name (expand-file-name name temporary-file-directory))
      (set-auto-mode)
      (should (derived-mode-p 'markdown-mode))
      (insert "改行  \n")
      (run-hooks 'before-save-hook)
      (should (equal (buffer-string) "改行  \n")))))

(ert-deftest my-test-audit-markdown-export-file-input ()
  "ファイル入力の変換器にも編集中の範囲だけを渡し、出力の空白を保つ。"
  :tags '(:audit)
  (require 'markdown-mode)
  (let* ((dir (make-temp-file "my-test-markdown-" t))
         (source (expand-file-name "日本語 原稿.md" dir))
         (text "前\n<pre>本文  \n</pre>\n後\n"))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name source)
          (write-region "旧版\n" nil source nil t)
          (insert text)
          (narrow-to-region 3 (- (point-max) 2))
          (let* ((markdown-command-needs-filename t)
                 (markdown-command "cat")
                 saved
                 (markdown-after-export-hook
                  (list (lambda ()
                          (add-hook 'before-save-hook (lambda () (setq saved t)) nil t))))
                 (output (my-markdown-export t)))
            (should saved)
            (with-temp-buffer
              (insert-file-contents output)
              (should (search-forward "<pre>本文  \n</pre>" nil t))
              (should-not (string-match-p "前\n<pre>\\|</pre>\n後" (buffer-string)))))
          (with-temp-buffer
            (insert-file-contents source)
            (should (equal (buffer-string) text))))
      (delete-directory dir t))))

(ert-deftest my-test-audit-markdown-export-failed-converter ()
  "変換中の原稿と HTML だけを自動保存から除き、失敗時に元へ戻す。"
  :tags '(:audit)
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-md-error-" t))
         (output (expand-file-name "document.html" directory))
         (other (expand-file-name "other.txt" directory))
         (was auto-save-visited-mode)
         html side auto-saves)
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name (expand-file-name "document.md" directory))
          (insert "元の本文\n")
          (with-temp-file output (insert "前回の出力\n"))
          (setq html (find-file-noselect output)
                side (find-file-noselect other))
          (with-current-buffer html (read-only-mode 1))
          (with-current-buffer side (insert "別の編集\n"))
          (auto-save-visited-mode 1)
          (let* ((names (mapcar (lambda (buf)
                                  (with-current-buffer buf
                                    (auto-save-mode 1)
                                    buffer-auto-save-file-name))
                                (list (current-buffer) html side)))
                 (markdown-before-export-hook
                  (list (lambda () (insert "変換用の一時変更\n"))))
                 (markdown-command
                  (lambda (_begin _end buffer)
                    (with-current-buffer buffer (insert "変換途中"))
                    ;; 実ファイルの保存で消える前に #…# の有無を調べる。
                    (do-auto-save t)
                    (setq auto-saves (mapcar #'file-exists-p names))
                    (apply (timer--function auto-save--timer) (timer--args auto-save--timer))
                    (user-error "変換失敗"))))
            (should-error (my-markdown-export t) :type 'user-error))
          (should (equal auto-saves '(nil nil t)))
          (should (file-exists-p other))
          (should (equal (buffer-string) "元の本文\n"))
          (should (buffer-modified-p))
          (should-not (file-exists-p buffer-file-name))
          (with-current-buffer html
            (should buffer-read-only)
            (should-not (buffer-modified-p))
            (should (equal (buffer-string) "前回の出力\n")))
          (with-temp-buffer
            (insert-file-contents output)
            (should (equal (buffer-string) "前回の出力\n"))))
      (auto-save-visited-mode (if was 1 -1))
      (dolist (buf (list html side))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (delete-directory directory t))))

(ert-deftest my-test-audit-markdown-pandoc-arguments ()
  "版別のオプションと、空白や記号を含む CSS・JS のパスが変換器へ届く。"
  :tags '(:audit)
  (require 'markdown-mode)
  (let ((my-markdown-css-file "日本語 の/style.css")
        (my-markdown-js-file "資料 (1)/script.js"))
    (dolist (version '(2 3))
      (let ((my-markdown-pandoc-command nil) received)
        (cl-letf (((symbol-function 'my-get-pandoc-version) (lambda () version))
                  ((symbol-function 'executable-find) (lambda (_) "/test/pandoc"))
                  ((symbol-function 'call-process-region)
                   (lambda (_begin _end program _delete _dest _display &rest args)
                     (setq received (cons program args))
                     0)))
          (with-temp-buffer
            (let ((markdown-command (my-markdown-pandoc-command)))
              (markdown (buffer-name)))))
        (should (equal (car received) "pandoc"))
        (should (member (if (= version 3) "--embed-resources" "--self-contained") received))
        (should (equal (cadr (member "--css" received)) my-markdown-css-file))
        (should (equal (cadr (member "--include-after-body" received)) my-markdown-js-file))))))

(ert-deftest my-test-audit-markdown-pandoc-filename-arguments ()
  "ファイル名を渡す設定でのみ、シェル用に Pandoc の各引数を引用する。"
  :tags '(:audit)
  (require 'markdown-mode)
  (with-temp-buffer
    (let* ((buffer-file-name "/tmp/資料 1.md")
           (markdown-command-needs-filename t)
           (my-markdown-pandoc-command '("pandoc" "--css" "資料 (1)/a;b.css"))
           (markdown-command my-markdown-pandoc-command)
           received)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) "/test/pandoc"))
                ((symbol-function 'shell-command-on-region)
                 (lambda (_beg _end command &rest _) (setq received command) 0)))
        (markdown (buffer-name))
        (should (equal received
                       (mapconcat #'shell-quote-argument
                                  (append my-markdown-pandoc-command (list buffer-file-name)) " ")))
        (let ((markdown-command "custom --opt='a b'"))
          (markdown (buffer-name))
          (should (equal received (concat markdown-command " "
                                          (shell-quote-argument buffer-file-name)))))))))

(ert-deftest my-test-audit-markdown-pandoc-version ()
  "版取得の異常終了や不正な出力は、バージョン不明として扱う。"
  :tags '(:audit)
  (require 'markdown-mode)
  (dolist (entry '((0 "pandoc 3.1.3\nFeatures: ..." 3)
                   (0 "unexpected 3.1.3" nil)
                   (1 "pandoc 3.1.3" nil)))
    (cl-letf (((symbol-function 'call-process)
               (lambda (program _input _destination _display &rest args)
                 (should (equal program "pandoc"))
                 (should (equal args '("--version")))
                 (insert (cadr entry))
                 (car entry))))
      (should (equal (my-get-pandoc-version) (nth 2 entry)))))
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _) (signal 'file-missing '("Pandoc がありません")))))
    (should-not (my-get-pandoc-version))))

(ert-deftest my-test-audit-markdown-mdh-export ()
  :tags '(:audit)
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-mdh-" t))
         (source (expand-file-name "資料 ;$(echo test).md" directory))
         (output (concat (file-name-sans-extension source) ".html")))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name source)
          (insert "# 保存前の本文\n")
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (command) (and (equal command "mdh") "/test/mdh")))
                    ((symbol-function 'process-file)
                     (lambda (program infile destination display &rest args)
                       (should (equal program "/test/mdh"))
                       (should-not infile)
                       (should-not display)
                       (should (bufferp destination))
                       (should (equal args (list source "-o" (nth 2 args))))
                       (should (equal (file-name-directory (nth 2 args)) default-directory))
                       (should (string-suffix-p ".html" (nth 2 args)))
                       (should (equal default-directory (file-name-as-directory directory)))
                       (with-temp-buffer
                         (insert-file-contents source)
                         (should (equal (buffer-string) "# 保存前の本文\n")))
                       (with-temp-file (nth 2 args) (insert "<!doctype html><p>本文</p>"))
                       0)))
            (should (equal (my-markdown-export) output))
            (should (file-exists-p output))
            (should-not (buffer-modified-p))
            (unless (eq system-type 'windows-nt)
              (let ((target (expand-file-name "target.html" directory)))
                (rename-file output target)
                (make-symbolic-link target output)
                (with-temp-file target (insert "更新前"))
                (set-file-modes target #o640)
                (should (equal (my-markdown-export) output))
                (should (file-symlink-p output))
                (should (= (file-modes target) #o640))
                (with-temp-buffer
                  (insert-file-contents target)
                  (should (search-forward "本文" nil t)))))))
      (delete-directory directory t))))

(ert-deftest my-test-audit-markdown-mdh-fallback ()
  :tags '(:audit)
  (require 'markdown-mode)
  ;; 未導入時と prefix 指定時は既存の変換器を通して HTML を保存する。
  (dolist (force-pandoc '(nil t))
    (let* ((directory (make-temp-file "my-test-mdh-fallback-" t))
           (source (expand-file-name "document.md" directory))
           (real-executable-find (symbol-function 'executable-find)))
      (unwind-protect
          (with-temp-buffer
            (markdown-mode)
            (setq buffer-file-name source)
            (insert "# フォールバック\n")
            (let ((markdown-command "cat"))
              (cl-letf (((symbol-function 'executable-find)
                         (lambda (command &rest args)
                           (if (equal command "mdh")
                               (and force-pandoc "/test/mdh")
                             (apply real-executable-find command args))))
                        ((symbol-function 'process-file)
                         (lambda (&rest _) (ert-fail "mdh を呼んではならない"))))
                (let ((output (my-markdown-export force-pandoc)))
                  (with-temp-buffer
                    (insert-file-contents output)
                    (should (string-match-p "フォールバック" (buffer-string))))))))
        (delete-directory directory t)))))

(ert-deftest my-test-audit-markdown-mdh-failure ()
  :tags '(:audit)
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-mdh-failure-" t))
         (source (expand-file-name "document.md" directory))
         (output (expand-file-name "document.html" directory)))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name source)
          (insert "# 本文\n")
          (with-temp-file output (insert "既存の HTML"))
          (cl-letf (((symbol-function 'executable-find) (lambda (_) "/test/mdh"))
                    ((symbol-function 'process-file)
                     (lambda (_program _infile destination &rest _)
                       (with-current-buffer destination (insert "変換エラー"))
                       1))
                    ((symbol-function 'markdown-export)
                     (lambda (&rest _) (ert-fail "失敗を別の変換器で隠してはならない"))))
            (should-error (my-markdown-export) :type 'user-error)
            (with-current-buffer "*mdh*"
              (should (string-match-p "変換エラー" (buffer-string))))
            (with-temp-buffer
              (insert-file-contents output)
              (should (equal (buffer-string) "既存の HTML")))))
      (delete-directory directory t))))

(ert-deftest my-test-audit-markdown-mdh-incomplete-output ()
  "出力が不完全な場合や、編集中・更新済みの HTML がある場合は上書きしない。"
  :tags '(:audit)
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-mdh-partial-" t))
         (source (expand-file-name "document.md" directory))
         (output (expand-file-name "document.html" directory)))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name source)
          (insert "# 本文\n")
          (save-buffer)
          (with-temp-file output (insert "前回の出力"))
          (dolist (scenario '(empty failed changed locked))
            (cl-letf (((symbol-function 'executable-find) (lambda (_) "/test/mdh"))
                      ((symbol-function 'file-locked-p) (lambda (_) (and (eq scenario 'locked) "other")))
                      ((symbol-function 'process-file)
                       (lambda (&rest args)
                         (when (eq scenario 'changed)
                           (set-file-times output (seconds-to-time 1)))
                         (unless (eq scenario 'empty)
                           (with-temp-file (car (last args)) (insert "変換途中")))
                         (if (eq scenario 'failed) 1 0))))
              (should-error (my-markdown-export) :type 'user-error))
            (should (equal (directory-files directory nil directory-files-no-dot-files-regexp)
                           '("document.html" "document.md")))
            (with-temp-buffer
              (insert-file-contents output)
              (should (equal (buffer-string) "前回の出力")))))
      (delete-directory directory t))))

(defun my-test-audit--markdown-replaced-output (link)
  "変換中に作られた別の HTML を保護する。LINK ならリンク先も未作成の状態を試す。"
  (require 'markdown-mode)
  (let* ((directory (make-temp-file "my-test-html-replaced-" t))
         (output (expand-file-name "document.html" directory))
         (other (expand-file-name "other.html" directory))
         (replace-output
          (lambda ()
            (if link
                (make-symbolic-link other output)
              (with-temp-file other (insert "他者の編集"))
              (set-file-times other (file-attribute-modification-time (file-attributes output)))
              (rename-file other output t)))))
    (unwind-protect
        (with-temp-buffer
          (markdown-mode)
          (setq buffer-file-name (expand-file-name "document.md" directory))
          (insert "# 本文\n")
          (save-buffer)
          (dolist (pandoc '(nil t))
            (unless link (with-temp-file output (insert "前回の出力")))
            (if pandoc
                (let ((markdown-command "cat") (markdown-after-export-hook (list replace-output)))
                  (should-error (my-markdown-export t) :type 'user-error))
              (cl-letf (((symbol-function 'process-file)
                         (lambda (&rest args)
                           (funcall replace-output)
                           (with-temp-file (car (last args)) (insert "変換結果"))
                           0)))
                (should-error (my/markdown-run-mdh "mdh" buffer-file-name output nil)
                              :type 'user-error)))
            (if link
                (progn
                  (should (equal (file-symlink-p output) other))
                  (should-not (file-exists-p other))
                  (delete-file output))
              (with-temp-buffer
                (insert-file-contents output)
                (should (equal (buffer-string) "他者の編集"))))))
      (when-let* ((html (find-buffer-visiting output))) (kill-buffer html))
      (delete-directory directory t))))

(ert-deftest my-test-audit-markdown-replaced-output ()
  "同じ更新時刻・サイズでの差し替えや、新たなリンクを検出して変換を止める。"
  :tags '(:audit)
  (my-test-audit--markdown-replaced-output nil)
  (unless (eq system-type 'windows-nt)
    (my-test-audit--markdown-replaced-output t)))

(ert-deftest my-test-audit-markdown-mdh-requires-file ()
  :tags '(:audit)
  (require 'markdown-mode)
  (with-temp-buffer
    (markdown-mode)
    (cl-letf (((symbol-function 'process-file)
               (lambda (&rest _) (ert-fail "ファイル未指定では実行しない"))))
      (should-error (my-markdown-export) :type 'user-error))))

(ert-deftest my-test-audit-lint-rejects-new-warning ()
  :tags '(:audit)
  (load (expand-file-name "tests/my-lint-el.el" user-emacs-directory) nil t)
  (let* ((root (make-temp-file "my-test-lint-" t))
         (default-directory (file-name-as-directory root))
         (file "loads/inits/99-probe.el")
         (byte-compile-dest-file-function (lambda (_) (expand-file-name "probe.elc" root))))
    (unwind-protect
        (progn
          (make-directory "loads/inits" t)
          (dolist (entry '(("(setq my-test-new-free-variable 1)" . 1)
                           ("(defvar my-test-lint-value nil)\n(setq my-test-lint-value 1)" . 0)
                           ("(defun broken (" . 1)))
            (with-temp-file file
              (insert ";;; probe.el --- fixture -*- lexical-binding: t; -*-\n" (car entry)))
            (let* ((command-line-args-left (list file))
                   result diagnostics
                   ;; 故意に入れた未定義変数の警告がエラーへ昇格したことも確認する。
                   (byte-compile-log-warning-function
                    (lambda (text _pos _fill level) (push (cons level text) diagnostics)))
                   (inhibit-message t))
              (cl-letf (((symbol-function 'kill-emacs) (lambda (status &rest _) (setq result status))))
                (my-lint-el-run))
              (if (string-search "my-test-new-free-variable" (car entry))
                  (progn
                    (should (= (length diagnostics) 1))
                    (should (eq (caar diagnostics) :error))
                    (should (string-search "my-test-new-free-variable" (cdar diagnostics))))
                (should-not diagnostics))
              (should (eq result (cdr entry))))))
      (delete-directory root t))))

(ert-deftest my-test-audit-ui-compiles-without-gui-api ()
  :tags '(:audit)
  ;; GUI 対応 Emacs 上でも、tty 専用ビルドの未定義 API を再現する。
  (require 'bytecomp)
  (let* ((root (make-temp-file "my-test-ui-compile-" t))
         (byte-compile-error-on-warn t)
         (byte-compile-dest-file-function
          (lambda (_) (expand-file-name "01-ui.elc" root))))
    (unwind-protect
        (cl-letf (((symbol-function 'set-fontset-font) nil)
                  ((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
          (my/setup-fonts)
          (should (byte-compile-file
                   (expand-file-name "loads/inits/01-ui.el" user-emacs-directory))))
      (delete-directory root t))))

(ert-deftest my-test-audit-literal-save-keeps-bytes ()
  "無変換で開いたファイルは明示保存時も空白・改行を含めて保持する。"
  :tags '(:audit)
  (dolist (coding '(literal binary raw-text))
    ;; text-mode が最終改行を要求する拡張子でも、末尾の NUL の後に改行を足さない。
    (let ((file (make-temp-file "my-test-literal-" nil ".txt"))
          (bytes (unibyte-string 65 32 32 10 0 255 9 10 10 0))
          buffer)
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'no-conversion))
              (write-region bytes nil file))
            (let ((coding-system-for-read (unless (eq coding 'literal) coding)))
              (setq buffer (find-file-noselect file nil (eq coding 'literal))))
            (with-current-buffer buffer
              ;; 間接バッファから保存しても、元のバッファに最終改行を追加しない。
              (dolist (view (list buffer (clone-indirect-buffer nil nil)))
                (with-current-buffer view
                  (goto-char (point-min))
                  (insert "B")
                  (save-buffer))))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file)
              (should (equal (buffer-string) (concat "BB" bytes)))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-file file)))))

(ert-deftest my-test-audit-auto-save-visited-keeps-trailing-whitespace ()
  :tags '(:audit)
  ;; idle 自動保存（auto-save-visited-mode のタイマー経路）は入力途中の末尾空白を消さない。
  ;; 明示保存は従来どおり削除する。
  (let* ((dir (make-temp-file "my-test-autosave-" t))
         (file (expand-file-name "sample.txt" dir))
         (was auto-save-visited-mode)
         buffer)
    (when (timerp my/mode-line-flash-timer)
      (cancel-timer my/mode-line-flash-timer))
    (setq my/mode-line-flash-timer nil)
    (unwind-protect
        (with-current-buffer (setq buffer (find-file-noselect file))
          (setq-local require-final-newline nil)
          (insert "int x = ")
          (my/auto-save-visited-save-some-buffers :no-prompt (lambda () t))
          (should-not (buffer-modified-p))
          (should (equal (buffer-string) "int x = "))
          (should (= (point) (point-max)))
          ;; タイマー経由の保存ではモードラインを光らせない（復元タイマーが立たない）
          (should-not my/mode-line-flash-timer)
          ;; フォーカス喪失でも自動保存の無効化とバッファごとの除外を守る。
          (insert "\nint y = ")
          (cl-flet ((unfocus ()
                      (let ((my/all-frames-unfocused-p nil)
                            (my/focus-change-timer nil))
                        (cl-letf (((symbol-function 'frame-focus-state) (lambda (&optional _) nil)))
                          (my/handle-focus-change)))))
            (auto-save-visited-mode -1)
            (unfocus)
            (should (buffer-modified-p))
            (auto-save-visited-mode 1)
            (setq-local auto-save-visited-mode nil)
            (unfocus)
            (should (buffer-modified-p))
            (kill-local-variable 'auto-save-visited-mode)
            (let ((auto-save-visited-predicate #'ignore)) (unfocus))
            (should (buffer-modified-p))
            (unfocus))
          (should-not (buffer-modified-p))
          (should (equal (buffer-string) "int x = \nint y = "))
          (should-not my/mode-line-flash-timer)
          (insert " ")
          (save-buffer)
          (should (equal (buffer-string) "int x =\nint y ="))
          ;; 明示保存では従来どおり光らせる
          (should (timerp my/mode-line-flash-timer)))
      (auto-save-visited-mode (if was 1 -1))
      (when (timerp my/mode-line-flash-timer)
        ;; 復元タイマーを取り消し、その関数を直接呼んで mode-line の色を戻す
        (let ((timer my/mode-line-flash-timer))
          (cancel-timer timer)
          (funcall (timer--function timer))))
      (when (buffer-live-p buffer)
        (set-buffer-modified-p nil)
        (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest my-test-audit-markdown-electric-pair-local ()
  :tags '(:audit)
  (let ((was (default-value 'electric-pair-mode)))
    (unwind-protect
        (progn
          (electric-pair-mode -1)
          (with-temp-buffer
            (markdown-mode)
            (should electric-pair-mode)
            (should-not (default-value 'electric-pair-mode))))
      (electric-pair-mode (if was 1 -1)))))

(ert-deftest my-test-audit-auto-save-visited-timer-wrapped ()
  :tags '(:audit)
  ;; auto-save-visited-mode を有効化するとタイマーの関数がラッパーへ差し替わり、引数は維持される。
  (let ((was auto-save-visited-mode))
    (unwind-protect
        (progn
          (auto-save-visited-mode 1)
          (should (timerp auto-save--timer))
          (should (eq (timer--function auto-save--timer)
                      #'my/auto-save-visited-save-some-buffers))
          (should (eq (car (timer--args auto-save--timer)) :no-prompt))
          (should (functionp (cadr (timer--args auto-save--timer)))))
      (auto-save-visited-mode (if was 1 -1)))))

(ert-deftest my-test-audit-dashboard-setup-draws-immediately ()
  :tags '(:audit)
  ;; after-init の実行中にフックを足しても走らないため、描画はその場で行い、
  ;; 表示とリサイズのフック登録だけを後続へ残す。ファイル引数付き起動では何もしない。
  (require 'dashboard)
  (when (get-buffer dashboard-buffer-name) (kill-buffer dashboard-buffer-name))
  (let ((command-line-args '("emacs")))
    (unwind-protect
        (progn
          (my/dashboard-setup)
          (should (memq #'dashboard-initialize emacs-startup-hook))
          (should (memq #'dashboard-resize-on-hook window-setup-hook))
          (should (memq #'dashboard-resize-on-hook window-size-change-functions))
          (with-current-buffer (get-buffer dashboard-buffer-name)
            (should (derived-mode-p 'dashboard-mode))
            (should (> (buffer-size) 0))))
      (remove-hook 'emacs-startup-hook #'dashboard-initialize)
      (remove-hook 'window-setup-hook #'dashboard-resize-on-hook)
      (remove-hook 'window-size-change-functions #'dashboard-resize-on-hook)
      (when (get-buffer dashboard-buffer-name) (kill-buffer dashboard-buffer-name))))
  (let ((command-line-args '("emacs" "file.txt")))
    (my/dashboard-setup)
    (should-not (get-buffer dashboard-buffer-name))
    (should-not (memq #'dashboard-initialize emacs-startup-hook))))

(ert-deftest my-test-audit-copilot-install-location ()
  "実際のインストールコマンドが var を使うことを、通信せず確認する。"
  :tags '(:audit)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (should (equal copilot-install-dir (my-set-package "copilot/")))
  (let (command)
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "/stub/npm"))
              ((symbol-function 'copilot-async-start-process)
               (lambda (_success _failure &rest args) (setq command args))))
      (copilot-install-server))
    (should (equal (seq-take command 4)
                   (list "/stub/npm" "-g" "--prefix" copilot-install-dir)))
    (should (file-directory-p copilot-install-dir))
    (should-not (file-exists-p (my-set-emacs ".cache")))))

(ert-deftest my-test-audit-command-settings ()
  "コマンドの利用設定も個人設定に保存し、Git 管理下の init.el を変更しない。"
  :tags '(:audit)
  (let ((user-init-file (my-set-temp "init.el"))
        (custom-file (my-set-temp "preferences.el")))
    (disable-command 'ignore)
    (enable-command 'ignore)
    (should-not (file-exists-p user-init-file))
    (should (file-exists-p custom-file))
    (unless IS-WINDOWS (should (= (file-modes custom-file) #o600)))))

(ert-deftest my-test-audit-deferred-storage-locations ()
  "ライブラリを実ロードしても、保存先が既定の場所へ戻らない。"
  :tags '(:audit)
  (dolist (library '(project url-cache transient eww ielm pandoc-mode org-id recentf))
    (require library))
  (should (recentf-include-p (my-set-temp "recentf-test/main.txt")))
  (should-not (recentf-include-p recentf-save-file))
  (dolist (entry '((project-list-file . "var/state/projects.eld")
                   (eww-bookmarks-directory . "var/state/")
                   (ielm-history-file-name . "var/state/ielm-history.eld")
                   (org-id-locations-file . "var/state/.org-id-locations")
                   (pandoc-data-dir . "var/state/pandoc-mode/")
                   (url-cache-directory . "var/cache/url/")
                   (transient-values-file . "var/state/transient/values.el")
                   (transient-levels-file . "var/state/transient/levels.el")))
    (should (equal (symbol-value (car entry)) (my-set-emacs (cdr entry)))))
  (when (my/copilot-available-p)
    (require 'copilot-chat)
    (require 'request)
    (dolist (entry '((request-storage-directory . "var/state/request/")
                     (copilot-chat-default-save-dir . "var/state/copilot-chat/")
                     (copilot-chat-token-cache . "var/cache/copilot-chat/token")
                     (copilot-chat-models-cache-file . "var/cache/copilot-chat/models.json")))
      (should (equal (symbol-value (car entry)) (my-set-emacs (cdr entry)))))
    (let ((dir (my-set-cache "copilot-chat/")))
      (should (file-directory-p dir))
      (unless IS-WINDOWS (should (= (file-modes dir) #o700))))))

(ert-deftest my-test-audit-native-cache-location ()
  "同期・非同期コンパイルの実生成物が、ともに var/cache に収まる。"
  :tags '(:audit)
  (skip-unless (and (fboundp 'native-comp-available-p) (native-comp-available-p)))
  ;; ERT 自体が eln 保存先を差し替えるので、検査対象の設定を読み直す。
  (load (expand-file-name "early-init.el" user-emacs-directory) nil t)
  (let ((source (make-temp-file "my-storage-native-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun my-storage-native-probe () 42)\n"))
          (let ((output (native-compile source)))
            (should (file-exists-p output))
            (should (file-in-directory-p output (my-set-cache "eln-cache/"))))
          ;; straight の native build と同じ子プロセス経路も通す。
          (with-temp-file source
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun my-storage-async-probe () 43)\n"))
          (native-compile-async source nil t)
          (let ((deadline (+ (float-time) 60)))
            (while (and (not (fboundp 'my-storage-async-probe))
                        (< (float-time) deadline))
              (accept-process-output nil 0.1)))
          (should (fboundp 'my-storage-async-probe))
          (let ((output (comp-el-to-eln-filename source)))
            (should (file-exists-p output))
            (should (file-in-directory-p output (my-set-cache "eln-cache/"))))
          (should-not (file-exists-p (my-set-emacs "eln-cache"))))
      (delete-file source))))

(provide 'my-test-audit)
;;; my-test-audit.el ends here
