;;; my-test-plugins-live.el --- 追加パッケージを実端末で操作する検査 -*- lexical-binding: t; -*-
;;; Commentary:
;; スニペット・シンボル強調・履歴・テーマ・ファイルツリー・日本語検索を
;; 実コマンドから操作し、本文や画面の結果を検査する。外部サービスは利用しない。
;;; Code:

(require 'ert)
(require 'cl-lib)

(defmacro my-test-plugins-live--fixture (&rest body)
  "隔離したディレクトリと表示バッファで BODY を実行する。"
  (declare (indent 0) (debug t))
  `(let* ((directory (file-name-as-directory (make-temp-file "my-plugins-live-" t)))
          (default-directory directory)
          ;; 導入済みのホストでもテスト本文を外部サービスへ送らない。
          (prog-mode-hook (remq #'my/copilot-maybe-enable prog-mode-hook)))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (with-temp-buffer
             (rename-buffer "plugins-live-fixture" t)
             (switch-to-buffer (current-buffer))
             (buffer-enable-undo)
             ,@body))
       (dolist (buffer (buffer-list))
         (when (and (buffer-live-p buffer)
                    (buffer-local-value 'buffer-file-name buffer)
                    (file-in-directory-p (buffer-local-value 'buffer-file-name buffer)
                                         directory))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory directory t))))

(define-derived-mode my-test-plugins-live-snippet-mode prog-mode "SnippetFixture"
  "スニペットを他モードの候補から隔離する検査用モード。")

(ert-deftest my-test-plugins-live-snippet-corfu ()
  "同名の通常候補とスニペットを選び分け、一覧外では TAB で直接展開する。"
  :tags '(:tty-live)
  (require 'yasnippet)
  (yas-define-snippets 'my-test-plugins-live-snippet-mode
                      '(("main" "int ${1:name}()$0" "Function")
                        ("main" "other" "Other") ("map" "mapping")))
  (dolist (action '(snippet symbol dismiss direct))
    (my-test-plugins-live--fixture
      (my-test-plugins-live-snippet-mode)
      (corfu-mode 1)
      (insert (if (eq action 'snippet) "mai" "main"))
      (unwind-protect
          (progn
            (unless (eq action 'direct)
              (let ((calls 0))
                (add-hook 'completion-at-point-functions
                          (lambda ()
                            (cl-incf calls)
                            (list (point-min) (point) '("main" "mainA" "mail"))) nil t)
                (corfu-auto--complete-deferred)
                (when (eq action 'snippet)
                  (delete-char -1)
                  (should (funcall completion-in-region-mode--predicate))
                  (corfu--exhibit)
                  (should (member "map" corfu--candidates)))
                (should (= calls 1)))
              (should completion-in-region-mode)
              (should (= 2 (cl-count "main" corfu--candidates :test #'equal)))
              (unless (eq action 'dismiss)
                (let ((index (cl-position-if
                              (lambda (row)
                                (and (equal (car row) "main")
                                     (equal (nth 2 row) (if (eq action 'snippet) " [Snippet]" ""))))
                              (cdr (corfu--affixate corfu--candidates)))))
                  (should index)
                  (execute-kbd-macro (make-string (1+ index) ?\C-n)))))
            (execute-kbd-macro (kbd (pcase action
                                      ((or 'snippet 'direct) "TAB Function RET")
                                      ('symbol "RET")
                                      ('dismiss "TAB"))))
            (should-not completion-in-region-mode)
            (if (memq action '(snippet direct))
                (progn
                  (should (yas-active-snippets))
                  (execute-kbd-macro (vconcat "func" (kbd "TAB")))
                  (should (equal (buffer-string) "int func()")))
              (should (equal (buffer-string) "main"))))
        (corfu-quit)))))

(ert-deftest my-test-plugins-live-snippet-file-completion ()
  "スニペットのキーと重なるファイル名でもパス全体の補完を継続する。"
  :tags '(:tty-live)
  (require 'yasnippet)
  (yas-define-snippets 'my-test-plugins-live-snippet-mode '(("make" "snippet")))
  (my-test-plugins-live--fixture
    (my-test-plugins-live-snippet-mode)
    (corfu-mode 1)
    (set-syntax-table (copy-syntax-table))
    (modify-syntax-entry ?/ ".")
    (add-hook 'completion-at-point-functions
              (lambda () (list (point-min) (point) '("./make" "./maker"))) nil t)
    (insert "./ma")
    (unwind-protect
        (progn
          (corfu-auto--complete-deferred)
          (insert "k")
          (should (funcall completion-in-region-mode--predicate))
          (should (member "./make" corfu--candidates)))
      (corfu-quit))))

(ert-deftest my-test-plugins-live-consult-yasnippet-fields ()
  "一覧から選択して展開し、TAB でフィールドを編集・退出できる。"
  :tags '(:tty-live)
  (require 'yasnippet)
  (my-test-plugins-live--fixture
    (yas-define-snippets 'my-test-plugins-live-snippet-mode
                        '(("zzplugin" "int ${1:name} = ${2:0};\n$0"
                           "PLUGIN fixture")
                          ("zznested" "42" "NESTED fixture")))
    (my-test-plugins-live-snippet-mode)
    (should yas-minor-mode)
    ;; 候補の一時挿入を、訪問先にも復旧用の自動保存ファイルにも書き込まない。
    (require 'consult-yasnippet)
    (let ((file (expand-file-name "preview" directory)))
      (write-region "" nil file)
      (with-current-buffer (find-file-noselect file)
        (let ((draft buffer-auto-save-file-name))
          (cl-letf (((symbol-function 'consult--read)
                     (lambda (&rest _)
                       (insert "preview")
                       (do-auto-save t t)
                       (apply (timer--function auto-save--timer) (timer--args auto-save--timer))
                       (erase-buffer)
                       nil)))
            (consult-yasnippet nil))
          (should (equal buffer-auto-save-file-name draft))
          (should-not (file-exists-p draft))))
      (should (zerop (file-attribute-size (file-attributes file)))))
    ;; 行の途中でプレビューしても、元の字下げと変更印を保つ。
    (insert "  existing")
    (dolist (modified '(nil t))
      (goto-char 2)
      (set-buffer-modified-p modified)
      (let ((before (buffer-chars-modified-tick))
            (yas-also-auto-indent-first-line t)
            (indent-line-function (lambda () (indent-line-to 0))))
        (condition-case nil (execute-kbd-macro (kbd "C-c y zzplugin C-g"))
          (quit nil))
        (should (> (buffer-chars-modified-tick) before)))
      (should (equal (buffer-string) "  existing"))
      (should (eq (buffer-modified-p) modified)))
    (erase-buffer)
    (set-buffer-modified-p nil)
    (execute-kbd-macro (kbd "C-c y zzplugin RET"))
    (should (buffer-modified-p))
    (should (equal (buffer-string) "int name = 0;\n"))
    (should (yas-active-snippets))
    ;; フィールド内で候補を見て中止しても、元のスニペットを確定しない。
    (let ((parent (car (yas-active-snippets)))
          (before (buffer-chars-modified-tick)))
      (dolist (select '(nil t))
        (when select (push-mark (+ (point) 4) t t))
        (condition-case nil (execute-kbd-macro (kbd "C-c y zznested C-g"))
          (quit nil))
        (should (eq parent (car (yas-active-snippets))))
        (should (= before (buffer-chars-modified-tick)))
        (deactivate-mark)))
    ;; 第2フィールドで選択した文字だけを、確定した候補で置き換える。
    (execute-kbd-macro (vconcat "value" (kbd "TAB")))
    (push-mark (1+ (point)) t t)
    (execute-kbd-macro (kbd "C-c y zznested RET TAB"))
    (should (equal (buffer-string) "int value = 42;\n"))
    (should-not (yas-active-snippets))
    (execute-kbd-macro "done")
    (should (equal (buffer-string) "int value = 42;\ndone"))))

(ert-deftest my-test-plugins-live-symbol-overlay-and-scoped-rename ()
  "強調表示の追加・削除と、関数に限定した完全一致置換を実行する。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (c-mode)
    (insert "int first(void) {\n  int token = 1;\n  return token;\n}\n\nint second(void) {\n  int token = 2;\n  return token;\n}\nint token_long = 3;\n")
    (goto-char (point-min))
    (search-forward "token")
    (execute-kbd-macro (kbd "<f3>"))
    (should (= (length (symbol-overlay-get-list 0 "token")) 4))
    (execute-kbd-macro (kbd "<f4>"))
    (should-not (symbol-overlay-get-list 0 "token"))
    (execute-kbd-macro (kbd "C-x a renamed_token RET"))
    (should (equal (buffer-string)
                   "int first(void) {\n  int renamed_token = 1;\n  return renamed_token;\n}\n\nint second(void) {\n  int token = 2;\n  return token;\n}\nint token_long = 3;\n"))))

(ert-deftest my-test-plugins-live-rename-skips-folded-code ()
  "C-x C-a は hideshow で折りたたんだ関数本体を変更しない。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (c-mode)
    (insert "int token;\nint f(void) {\n  return token;\n}\nint copy = token;\n")
    (goto-char (point-min))
    (search-forward "{")
    (hs-hide-block)
    (search-forward "return")
    (should (invisible-p (point)))
    (goto-char (point-min))
    (search-forward "token")
    (redisplay t)
    (execute-kbd-macro (kbd "C-x C-a renamed RET"))
    (should (equal (buffer-string)
                   "int renamed;\nint f(void) {\n  return token;\n}\nint copy = renamed;\n"))))

(ert-deftest my-test-plugins-live-rename-skips-truncated-code ()
  "C-x C-a は長い行の画面外と、横スクロールで隠れた名前を変更しない。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (setq-local truncate-lines t)
    (display-line-numbers-mode -1)
    (let* ((auto-hscroll-mode nil)
           (left "token     token   ")
           (right " token token\nnext\n")
           ;; 先頭・末尾の名前は完全に画面外。左右の切り詰め記号が
           ;; それぞれ二番目の先頭、四番目の末尾に重なる。
           (padding (make-string (- (+ (window-body-width) 10)
                                    (length left) (length "token  token")) ?x)))
      (insert left "token " padding right)
      (goto-char (point-min))
      (forward-char (1+ (length left)))
      (set-window-hscroll nil 10)
      (redisplay t)
      (should (= (window-hscroll) 10))
      (execute-kbd-macro (kbd "C-x C-a renamed RET"))
      (should (equal (buffer-string) (concat left "renamed " padding right))))))

(ert-deftest my-test-plugins-live-vundo-history-and-quit ()
  "履歴を前後へ移動し、q の取消と RET の確定後に通常編集へ戻る。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (let ((source (current-buffer)))
      (unwind-protect
          (progn
            (execute-kbd-macro "alpha")
            (undo-boundary)
            (execute-kbd-macro " beta")
            (undo-boundary)
            (execute-kbd-macro (kbd "C-x u"))
            (should (derived-mode-p 'vundo-mode))
            (execute-kbd-macro (kbd "C-b"))
            (should (equal (with-current-buffer source (buffer-string)) "alpha"))
            (execute-kbd-macro (kbd "C-f"))
            (should (equal (with-current-buffer source (buffer-string)) "alpha beta"))
            (execute-kbd-macro (kbd "C-b q"))
            (should (eq (current-buffer) source))
            (should (equal (buffer-string) "alpha beta"))
            (execute-kbd-macro (kbd "C-x u C-b RET"))
            (should (eq (current-buffer) source))
            (should (equal (buffer-string) "alpha"))
            (should-not buffer-read-only)
            (execute-kbd-macro "!")
            (should (equal (buffer-string) "alpha!")))
        (when (derived-mode-p 'vundo-mode) (vundo-quit))))))

(ert-deftest my-test-plugins-live-theme-toggle ()
  "F6 でテーマを切り替え、元へ戻しても tty の入力が続けられる。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (let ((before (copy-sequence custom-enabled-themes)))
      (unwind-protect
          (progn
            (should-not (display-graphic-p))
            (execute-kbd-macro (kbd "<f6>"))
            (should (equal custom-enabled-themes
                           (if (memq 'doom-dracula before)
                               '(doom-nord-light) '(doom-dracula))))
            (execute-kbd-macro (kbd "<f6>"))
            (should (equal custom-enabled-themes before))
            (execute-kbd-macro "theme restored")
            (should (equal (buffer-string) "theme restored")))
        (unless (equal custom-enabled-themes before)
          (mapc #'disable-theme custom-enabled-themes)
          (dolist (theme (reverse before)) (load-theme theme t)))))))

(ert-deftest my-test-plugins-live-vundo-branch-history ()
  "Undo 後の別編集で作った二つの枝を往復し、取消・確定・再適用で本文を保つ。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (let ((source (current-buffer)))
      (unwind-protect
          (progn
            (execute-kbd-macro "alpha")
            (undo-boundary)
            (execute-kbd-macro " beta")
            (undo-boundary)
            (execute-kbd-macro (kbd "C-/"))
            (should (equal (buffer-string) "alpha"))
            (undo-boundary)
            (execute-kbd-macro " gamma")
            (undo-boundary)
            (execute-kbd-macro (kbd "C-x u"))
            (should (derived-mode-p 'vundo-mode))
            ;; 新しい枝が上、古い枝が下。内部ノード番号には依存しない。
            (dolist (step '(("C-n" . "alpha beta")
                            ("C-p" . "alpha gamma")
                            ("C-b" . "alpha")
                            ("C-f" . "alpha gamma")))
              (execute-kbd-macro (kbd (car step)))
              (should (equal (with-current-buffer source (buffer-string)) (cdr step))))
            (execute-kbd-macro (kbd "C-n q"))
            (should (eq (current-buffer) source))
            (should (equal (buffer-string) "alpha gamma"))
            (execute-kbd-macro (kbd "C-x u C-n RET"))
            (should (eq (current-buffer) source))
            (should (equal (buffer-string) "alpha beta"))
            (execute-kbd-macro (kbd "C-x u C-p RET"))
            (should (eq (current-buffer) source))
            (should (equal (buffer-string) "alpha gamma"))
            (should-not buffer-read-only)
            (execute-kbd-macro (kbd "M-> !"))
            (should (equal (buffer-string) "alpha gamma!")))
        (when (derived-mode-p 'vundo-mode) (vundo-quit))))))

(ert-deftest my-test-plugins-live-neotree-project-toggle ()
  "F8 で実プロジェクトの ASCII ツリーを開閉し、元ファイルへ復帰する。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (should (= (call-process "git" nil nil nil "init" "-q" directory) 0))
    (let ((source (expand-file-name "src/main.txt" directory)))
      (make-directory (file-name-directory source))
      (write-region "tree fixture\n" nil source nil 'silent)
      (find-file source)
      (unwind-protect
          (progn
            ;; 間接バッファでも元ファイルをコピーし、ツリーでその位置まで開く。
            (switch-to-buffer (clone-indirect-buffer nil nil))
            (let ((interprogram-cut-function nil) (kill-ring nil) (kill-ring-yank-pointer nil))
              (execute-kbd-macro (kbd "C-c 0"))
              (should (equal (car kill-ring) "main.txt")))
            (execute-kbd-macro (kbd "<f8>"))
            (should (string-match-p "main.txt" (buffer-string)))
            (execute-kbd-macro (kbd "<f8>"))
            (should (buffer-base-buffer))
            (switch-to-buffer (buffer-base-buffer))
            (execute-kbd-macro (kbd "<f8>"))
            (should (neo-global--window-exists-p))
            (should (derived-mode-p 'neotree-mode))
            (should (eq neo-theme 'ascii))
            (should (file-equal-p neo-buffer--start-node directory))
            (should (string-match-p "main.txt" (buffer-string)))
            (cl-letf (((symbol-function 'project-current)
                       (lambda (&rest _) (ert-fail "閉じるときのプロジェクト再検索"))))
              (execute-kbd-macro (kbd "<f8>")))
            (should-not (neo-global--window-exists-p))
            (should (equal buffer-file-name source))
            (execute-kbd-macro "x")
            (should (string-prefix-p "x" (buffer-string))))
        (when (neo-global--window-exists-p) (neotree-hide))))))

(ert-deftest my-test-plugins-live-migemo-real-search ()
  "cmigemo と辞書があればローマ字で日本語を検索し、無い環境は通常検索する。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (insert "start\n日本語の検索\nlast\n")
    (goto-char (point-min))
    (if (and (executable-find "cmigemo")
             (file-readable-p "/usr/share/cmigemo/utf-8/migemo-dict"))
        (progn
          (require 'migemo)
          (should (string-match-p (migemo-get-pattern "nihongo") "日本語"))
          (execute-kbd-macro (kbd "C-s nihongo RET"))
          ;; C-s は Consult。行頭への移動を確認し、標準 isearch も別途通す。
          (should (looking-at-p "日本語の検索"))
          (execute-kbd-macro (kbd "M-< M-x isearch-forward RET nihongo RET"))
          (should (= (point) (+ (point-min) (length "start\n日本語")))))
      (execute-kbd-macro (kbd "C-s last RET"))
      (should (looking-at-p "last")))))

(ert-deftest my-test-plugins-live-expand-region-and-move-text ()
  "語から式へ選択を広げ、行と選択範囲を上下に移動する。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (emacs-lisp-mode)
    (insert "(alpha beta)\n")
    (goto-char (+ (point-min) 3))
    (execute-kbd-macro (kbd "C-,"))
    (should (use-region-p))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                   "alpha"))
    (execute-kbd-macro (kbd "C-,"))
    (should (string-match-p "alpha beta"
                            (buffer-substring-no-properties
                             (region-beginning) (region-end))))
    (deactivate-mark)
    (erase-buffer)
    (fundamental-mode)
    (execute-kbd-macro "first\nsecond\nthird\n")
    (execute-kbd-macro (kbd "M-< C-n C-M-p"))
    (should (equal (buffer-string) "second\nfirst\nthird\n"))
    (execute-kbd-macro (kbd "C-M-n"))
    (should (equal (buffer-string) "first\nsecond\nthird\n"))
    (execute-kbd-macro (kbd "M-< C-SPC C-n C-n C-M-n"))
    (should (equal (buffer-string) "third\nfirst\nsecond\n"))
    (should (use-region-p))
    (execute-kbd-macro (kbd "C-M-p"))
    (should (equal (buffer-string) "first\nsecond\nthird\n"))))

(ert-deftest my-test-plugins-live-markdown-insertions ()
  "目次・リンク・details・言語付きコードブロックを実キーから挿入する。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (markdown-mode)
    (insert "# Guide\n\n## Setup\n\n### Steps\n\n## Usage\n")
    (goto-char (point-min))
    (execute-kbd-macro (kbd "C-c C-v t"))
    (dolist (link '("[Guide](#guide)" "[Setup](#setup)"
                    "[Steps](#steps)" "[Usage](#usage)"))
      (should (string-match-p (regexp-quote link) (buffer-string))))
    ;; 更新用マーカーを保ち、再生成で目次も元の見出しも重複させない。
    (should (string-match-p "<!-- markdown-toc start" (buffer-string)))
    (let ((generated (buffer-string)))
      (execute-kbd-macro (kbd "C-c C-v t"))
      (should (equal (buffer-string) generated)))
    (erase-buffer)
    ;; URL の挿入だけを検査し、ページへのアクセスは行わない。
    (execute-kbd-macro (kbd "C-c C-v l https://example.invalid/doc RET Guide RET RET"))
    (should (equal (buffer-string) "[Guide](https://example.invalid/doc)"))
    (erase-buffer)
    (execute-kbd-macro (kbd "C-c C-v d"))
    (should (equal (buffer-string)
                   "<details><summary>text</summary><div>\n\n</div></details>"))
    (erase-buffer)
    (let ((markdown-gfm-used-languages nil))
      (execute-kbd-macro "(message \"hello\")")
      ;; corpus に無い elisp は確認付きの自由入力として確定する。
      (execute-kbd-macro (kbd "C-x h C-c C-v c elisp RET RET"))
      (should (string-match-p (concat "^```[ \t]*elisp\n"
                                     (regexp-quote "(message \"hello\")\n```"))
                              (buffer-string))))))

(defun my-test-plugins-live--face-p (position face)
  "POSITION の実際の font-lock 着色に FACE が含まれるか返す。"
  (let ((actual (get-text-property position 'face)))
    (if (listp actual) (memq face actual) (eq actual face))))

(ert-deftest my-test-plugins-live-lisp-font-lock ()
  "括弧の深さ、既知関数、引用記号とシンボルが実際に着色される。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (emacs-lisp-mode)
    (insert "(list (car '(alpha beta)) emacs-version)\n")
    (should rainbow-delimiters-mode)
    (should highlight-defined-mode)
    (should highlight-quoted-mode)
    (font-lock-ensure)
    (redisplay t)
    (should (my-test-plugins-live--face-p (point-min) 'rainbow-delimiters-depth-1-face))
    (goto-char (point-min))
    (search-forward "(car")
    (should (my-test-plugins-live--face-p (- (point) 4) 'rainbow-delimiters-depth-2-face))
    (should (my-test-plugins-live--face-p (- (point) 3)
                                        'highlight-defined-builtin-function-name-face))
    (search-forward "'")
    (should (my-test-plugins-live--face-p (1- (point)) 'highlight-quoted-quote))
    ;; 引用リストと単一シンボルの両方を使い、標準 font-lock との差を確認する。
    (goto-char (point-max))
    (insert "'unbound-plugin-fixture\n")
    (font-lock-ensure)
    (search-backward "unbound-plugin-fixture")
    (should (my-test-plugins-live--face-p (point) 'highlight-quoted-symbol))))

(ert-deftest my-test-plugins-live-flyspell-dictionary-correction ()
  "実辞書で誤綴りを検出・修正し、辞書コマンドが無い環境では起動しない。"
  :tags '(:tty-live)
  (my-test-plugins-live--fixture
    (require 'ispell)
    (markdown-mode)
    (if (executable-find ispell-program-name)
        (progn
          (should flyspell-mode)
          (insert "hello helo world\n")
          (goto-char (point-min))
          (search-forward "helo")
          (flyspell-word)
          (should (cl-some (lambda (overlay)
                             (eq (overlay-get overlay 'face) 'flyspell-incorrect))
                           (overlays-at (1- (point)))))
          (execute-kbd-macro (kbd "C-c C-/ hello RET"))
          (should (equal (buffer-string) "hello hello world\n")))
      (should-not flyspell-mode))))

(provide 'my-test-plugins-live)
;;; my-test-plugins-live.el ends here
