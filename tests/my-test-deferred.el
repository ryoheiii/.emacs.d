;;; my-test-deferred.el --- 遅延ロード設定の回帰テスト  -*- lexical-binding: t; -*-
;;; Commentary:
;; :defer N で遅延される use-package の :config が正しく動くことを検証する。
;; バッチでは idle timer が発火しないため、require で :config を発火させ、
;; 対応するグローバルモードが有効になることを確認する。
;; 注意: このテストは対象 feature をロードするため、未ロードを検証する
;; my-test-packages.el (:invariant) とは別プロセス (test-deferred) で実行する。

;;; Code:

(require 'ert)
(require 'cl-lib)

(ert-deftest my-test-deferred-mozc-config-home ()
  "Mozc の初回ロード時に未作成の XDG 設定先を用意する。"
  :tags '(:deferred)
  (let* ((process-environment (copy-sequence process-environment))
         (root (make-temp-file "my-test-mozc-" t))
         (config (expand-file-name "config" root)))
    (unwind-protect
        (progn
          (setenv "XDG_CONFIG_HOME" config)
          (should-not (featurep 'mozc))
          (require 'mozc)
          (should (file-directory-p config))
          (should (zerop (logand #o077 (file-modes config)))))
      (delete-directory root t))))

(ert-deftest my-test-deferred-recentf-idle-save ()
  "最近使ったファイルの保存は有効な間だけ一つ予約する。"
  :tags '(:deferred)
  (require 'recentf)
  (let ((was recentf-mode))
    (unwind-protect
        (dolist (arg '(1 1 -1 1 -1))
          (recentf-mode arg)
          (should (= (cl-count #'recentf-save-list timer-idle-list :key #'timer--function)
                     (if (> arg 0) 1 0))))
      (recentf-mode (if was 1 -1)))))

(ert-deftest my-test-deferred-org-links ()
  "通常の編集とリンク保存では外部ビューアを読み込まず、リンクは初回から使える。"
  :tags '(:deferred)
  (with-temp-buffer
    (org-mode)
    (dolist (type '("docview" "gnus" "eww"))
      (erase-buffer)
      (insert "[[" type ":test]]")
      (goto-char (point-min))
      (should (equal (org-element-property :type (org-element-context)) type))
      (should (functionp (org-link-get-parameter type :follow)))
      (when-let* ((store (org-link-get-parameter type :store)))
        (should-not (funcall store))))
    (dolist (feature '(ol-docview ol-gnus ol-eww))
      (should-not (featurep feature)))
    (should (string-match-p "test.pdf.*>PDF</a>"
                            (funcall (org-link-get-parameter "docview" :export)
                                     "test.pdf::1" "PDF" 'html nil)))
    (require 'eww)
    (eww-mode)
    (should (eq (key-binding (kbd "C-c C-x M-w")) #'org-eww-copy-for-org-mode))
    (should (functionp (org-link-get-parameter "eww" :store)))))

(ert-deftest my-test-deferred-markdown-pandoc ()
  "編集時に版を調べず、Pandoc 変換を繰り返しても調べるのは初回だけ。"
  :tags '(:deferred)
  (require 'my-markdown)
  (let ((my-markdown-pandoc-command nil) (calls 0)
        (find (symbol-function 'executable-find)))
    (cl-letf (((symbol-function 'my-get-pandoc-version)
               (lambda () (cl-incf calls) 3))
              ((symbol-function 'executable-find)
               (lambda (name &rest args)
                 (should-not (member name '("markdown" "pandoc" "markdown_py" "cmark" "cmark-gfm")))
                 (apply find name args))))
      (with-temp-buffer
        (markdown-mode)
        (should (zerop calls))
        (dotimes (_ 2)
          (should (member "--embed-resources"
                          (my/markdown-quote-pandoc-args (lambda () markdown-command)))))
        (should (= calls 1)))))
  ;; 計測用の関数を元に戻してから、単体再読み込み時の既定値も確認する。
  (load "my-markdown" nil t)
  (should (eq markdown-command my/markdown-default-command)))

;;; 補完の起動待ち
(ert-deftest my-test-deferred-corfu-auto-settings ()
  "Corfu の自動補完設定をフックで上書きせず、補完スタイルだけをローカルにする。"
  :tags '(:deferred)
  (require 'corfu)
  (with-temp-buffer
    (corfu-mode 1)
    (should (= corfu-auto-delay 0.2))
    (should (= corfu-auto-prefix 2))
    (should-not (local-variable-p 'corfu-auto-delay))
    (should-not (local-variable-p 'corfu-auto-prefix))
    (should (local-variable-p 'completion-styles))
    (should (equal completion-styles '(orderless-fast basic)))
    (should (memq 'corfu-auto--post-command post-command-hook))))

(ert-deftest my-test-deferred-corfu-tab-remap-scope ()
  "C/C++・Java で TAB 補完を使っても、開いている他の言語の TAB は変えない。"
  :tags '(:deferred)
  (require 'corfu)
  (with-temp-buffer
    (objc-mode)
    (should (eq (key-binding (kbd "TAB")) #'c-indent-line-or-region))
    (dolist (mode '(c-mode c++-mode java-mode))
      (with-temp-buffer
        (funcall mode)
        (should (eq (key-binding (kbd "TAB")) #'indent-for-tab-command)))
      (should (eq (key-binding (kbd "TAB")) #'c-indent-line-or-region))
      (should-not (command-remapping 'c-indent-line-or-region nil (list global-map))))))

(ert-deftest my-test-deferred-corfu-restores-completion-styles ()
  "Corfu を切ったら有効化前の補完設定に戻し、利用中の明示変更も残す。"
  :tags '(:deferred)
  (require 'corfu)
  (dolist (local '(nil t))
    (with-temp-buffer
      (if local (setq-local completion-styles '(basic))
        (kill-local-variable 'completion-styles))
      (let ((before completion-styles))
        (corfu-mode 1)
        (corfu-mode 1)
        (should (equal completion-styles '(orderless-fast basic)))
        (corfu-mode -1)
        (should (eq (local-variable-p 'completion-styles) local))
        (should (equal completion-styles before))
        (corfu-mode 1)
        (setq-local completion-styles '(substring))
        (corfu-mode -1)
        (should (equal completion-styles '(substring)))))))

(ert-deftest my-test-deferred-migemo-missing-dictionary ()
  "遅延ロード直前に指定した辞書が無ければ、通常の補完を残す。"
  :tags '(:deferred)
  (skip-unless (executable-find "cmigemo"))
  (require 'orderless)
  (should-not (featurep 'migemo))
  (cl-progv '(migemo-dictionary) (list (my-set-temp "missing-migemo-dict"))
    (require 'migemo)
    (should-not (memq 'orderless-migemo orderless-matching-styles))
    (should (equal (car (completion-all-completions "amp" '("example" "other") nil 3))
                   "example"))))

(ert-deftest my-test-deferred-orderless-migemo-fallback ()
  "辞書応答が空、不正な正規表現、プロセスエラーでも通常の絞り込みを妨げない。"
  :tags '(:deferred)
  (require 'orderless)
  (let ((calls 0))
    (dolist (answer '(nil "" "[" file-error "Abc"))
      (cl-letf (((symbol-function 'migemo-get-pattern)
                 (lambda (_)
                   (cl-incf calls)
                   (if (eq answer 'file-error) (signal 'file-error nil) answer))))
        (should-not (orderless-migemo "a"))
        (should (equal (orderless-migemo "abc") (and (equal answer "Abc") "abc")))))
    (should (= calls 5))))

(ert-deftest my-test-deferred-copilot-cc-indent ()
  "C/C++ の tree-sitter モードで Copilot がタブ幅と字下げ幅を区別する。"
  :tags '(:deferred)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (require 'c-ts-mode)
  (dolist (mode '(c-ts-mode c++-ts-mode))
    (with-temp-buffer
      (setq-local major-mode mode c-ts-indent-offset 3 tab-width 5)
      (should (= 3 (copilot--infer-indentation-offset))))))

(ert-deftest my-test-deferred-copilot-idle-delay ()
  "Copilot は入力停止から 0.2 秒待って補完する。"
  :tags '(:deferred)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (should (= copilot-idle-delay 0.2)))

;;; 組み込みコマンドの初回ロード
(ert-deftest my-test-deferred-ediff-settings ()
  :tags '(:deferred)
  ;; 標準のコマンド入口からロードした後もウィンドウ配置を保つ。
  (should (commandp 'ediff-buffers))
  (autoload-do-load (symbol-function 'ediff-buffers) 'ediff-buffers)
  (should (eq ediff-window-setup-function 'ediff-setup-windows-plain))
  (should (eq ediff-split-window-function 'split-window-horizontally)))

(ert-deftest my-test-deferred-ispell-settings ()
  :tags '(:deferred)
  (should (commandp 'ispell-buffer))
  (autoload-do-load (symbol-function 'ispell-buffer) 'ispell-buffer)
  (should (equal ispell-dictionary "en_US"))
  (should ispell-silently-savep)
  (should (equal ispell-skip-region-alist '(("[^\000-\377]+"))))
  (cond
   ((executable-find "hunspell")
    (should (equal ispell-program-name "hunspell"))
    (should (equal ispell-extra-args '("-d" "en_US"))))
   ((executable-find "aspell")
    (should (equal ispell-program-name "aspell"))
    (should (equal ispell-extra-args '("--sug-mode=ultra")))))
  (should (advice-member-p #'my/safe-ispell-completion-at-point
                           'ispell-completion-at-point))
  (let ((my/ispell-capf-warned nil)
        (messages 0))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _) (cl-incf messages))))
      (dotimes (_ 2)
        (should-not
         (my/safe-ispell-completion-at-point
          (lambda () (error "テスト用の辞書エラー")))))
      (should (= messages 1)))))

;;; 一致なしのキャッシュと一時エラーの再試行
(ert-deftest my-test-deferred-flx-cache-results ()
  :tags '(:deferred)
  (require 'flx)
  (let ((my/flx-cache (make-hash-table :test 'equal))
        (calls 0))
    (cl-letf (((symbol-function 'flx-score)
               (lambda (_str query &rest _)
                 (cl-incf calls)
                 (when (equal query "match") '(42)))))
      (dolist (query '("missing" "match"))
        (dotimes (_ 2)
          (should (equal (my/get-flx-score "candidate" query)
                         (if (equal query "match") 42 nil)))))
      (should (= calls 2))
      (my/clear-flx-cache)
      (should-not (my/get-flx-score "candidate" "missing"))
      (should (= calls 3)))))

(ert-deftest my-test-deferred-flx-cache-release ()
  "定期クリアで候補ごとの解析結果も放し、再計算のスコアを保つ。"
  :tags '(:deferred)
  (require 'flx)
  (let* ((my/flx-cache (make-hash-table :test 'equal))
         (flx-file-cache (flx-make-filename-cache))
         (name "src/alpha_beta.c")
         (score (my/get-flx-score name "abc")))
    (should (integerp score))
    (should (gethash name flx-file-cache))
    (my/clear-flx-cache)
    (should-not (gethash name flx-file-cache))
    (should (equal score (my/get-flx-score name "abc")))))

(ert-deftest my-test-deferred-flx-cache-retries-errors ()
  :tags '(:deferred)
  (require 'flx)
  (let ((my/flx-cache (make-hash-table :test 'equal))
        (calls 0))
    (cl-letf (((symbol-function 'flx-score)
               (lambda (&rest _)
                 (cl-incf calls)
                 (if (= calls 1) (error "テスト用の一時エラー") '(42)))))
      (should-not (my/get-flx-score "candidate" "query"))
      (should (= (my/get-flx-score "candidate" "query") 42))
      (should (= (my/get-flx-score "candidate" "query") 42))
      (should (= calls 2)))))

;;; 遅延ロード後のグローバルモード有効化
;; :if ガードが環境依存のもの (xclip, migemo) と GUI 限定のもの
;; (pulsar, spacious-padding, nyan-mode) は対象外とする。
(defconst my-test-deferred--feature-modes
  '((popwin           . popwin-mode)
    (perfect-margin   . perfect-margin-mode)
    (page-break-lines . global-page-break-lines-mode)
    (minions          . minions-mode)
    (yasnippet        . yas-global-mode)
    (diff-hl          . global-diff-hl-mode))
  ":defer 対象の feature と、ロード後に有効化されるべきグローバルモード。")

(ert-deftest my-test-deferred-config-activation ()
  :tags '(:deferred)
  (dolist (entry my-test-deferred--feature-modes)
    (require (car entry))
    (should (default-value (cdr entry)))))

(ert-deftest my-test-deferred-copilot-menu-alignment-before-magit ()
  "Magit を開かなくても全角説明の列揃え設定が届くこと。"
  :tags '(:deferred)
  (skip-unless (my/copilot-available-p))
  (should-not (featurep 'magit))
  (require 'copilot-chat-transient)
  (should transient-align-variable-pitch)
  (should-not (featurep 'magit)))

;;; Difftastic の Magit メニュー
(ert-deftest my-test-deferred-difftastic-magit-menu-before-load ()
  :tags '(:deferred)
  (should-not (featurep 'magit))
  (should-not (featurep 'magit-diff))
  (should-not (featurep 'difftastic))
  ;; 直呼びの autoload 先だけを先に読み、その後の Magit ロードでも検査する。
  (dolist (feature '(magit-diff magit))
    (require feature)
    (should (eq (featurep 'magit) (eq feature 'magit)))
    (should-not (featurep 'difftastic))
    ;; 下位メニューの説明は magit 本体より先の初回ロードでも届く。
    (should (equal (plist-get (cdr (transient-get-suffix 'magit-diff "u"))
                              :description)
                   "未追加の差分"))
    ;; メニュー項目の登録と定義の取得だけでは、本体をロードしない。
    (dolist (entry '(("D" . difftastic-magit-diff)
                     ("S" . difftastic-magit-show)))
      (let ((suffix (transient-get-suffix 'magit-diff (car entry))))
        (should (eq (plist-get (cdr suffix) :command) (cdr entry))))
      (should (commandp (cdr entry)))
      (should (autoloadp (symbol-function (cdr entry)))))
    (should (eq (featurep 'magit) (eq feature 'magit)))
    (should-not (featurep 'difftastic)))
  (dolist (key '("D" "S"))
    (should (eq (lookup-key magit-blame-read-only-mode-map (kbd key))
                'difftastic-magit-show))))

;;; yasnippet のスニペットディレクトリ
;; 31-editing.el の :init は 'yasnippet-snippets-dir を yas-snippet-dirs へ
;; あらかじめ入れる。yasnippet-snippets-initialize (autoload の eval-after-load) は
;; (member 'yasnippet-snippets-dir yas-snippet-dirs) が真なら何もしないため、
;; この事前投入により初期化時の yas--load-snippet-dirs が抑止され、
;; 全ディレクトリ走査は :config の yas-global-mode による 1 回だけで済む。
;; 事前投入が外れると走査が 2 回に戻る (実測 206ms -> 464ms)。
(defconst my-test-deferred--yas-dirs-before-load
  (and (boundp 'yas-snippet-dirs) yas-snippet-dirs)
  "yasnippet をロードする前の `yas-snippet-dirs'。
このファイルのロード時点では、まだどのテストも yasnippet を require していない。")

(defvar my-test-deferred--non-string-value nil
  "値が文字列でない動的変数。`my/yas-resolve-snippet-dirs' の型検査に使う。")

(ert-deftest my-test-deferred-yasnippet-snippets-dir-preseeded ()
  :tags '(:deferred)
  (should (memq 'yasnippet-snippets-dir my-test-deferred--yas-dirs-before-load)))

(ert-deftest my-test-deferred-yasnippet-snippets-dir-registered ()
  :tags '(:deferred)
  (require 'yasnippet)
  (should (memq 'yasnippet-snippets-dir yas-snippet-dirs)))

;; スニペットが実際に供給されるか、内部のテーブルも確認する。
(ert-deftest my-test-deferred-yasnippet-no-leaf-dirs ()
  :tags '(:deferred)
  ;; モード別のリーフディレクトリ (.../snippets/c-mode) を yas-snippet-dirs へ
  ;; 直接入れると、yas-load-directory はその直下をモード名として走査するため
  ;; スニペットが 1 件も供給されない。root 以外の配下指定を禁じる。
  (require 'yasnippet)
  (let ((root (file-name-as-directory (symbol-value 'yasnippet-snippets-dir))))
    (should (yas--subdirs root))
    (dolist (dir (yas-snippet-dirs))
      (should-not (and (not (equal (file-name-as-directory dir) root))
                       (file-in-directory-p dir root))))))

(ert-deftest my-test-deferred-yasnippet-c-mode-snippets-available ()
  :tags '(:deferred)
  (require 'yasnippet)
  ;; with-temp-buffer のバッファ名は先頭が空白のため yas-global-mode は自動適用しない。
  (with-temp-buffer
    (c-mode)
    (yas-minor-mode 1)
    (yas--load-pending-jits)
    (should (memq 'c-mode (mapcar #'yas--table-mode (yas--get-snippet-tables))))
    (should (> (hash-table-count (yas--table-hash (yas--table-get-create 'c-mode))) 0))))

(ert-deftest my-test-deferred-yasnippet-initial-ts-buffer ()
  "既に開いた TS バッファでも再読み込み後の初回から親モードの候補が使える。"
  :tags '(:deferred)
  (require 'yasnippet)
  (with-temp-buffer
    (setq major-mode 'c++-ts-mode)
    (let ((major-mode-remap-alist '((c++-mode . c++-ts-mode)))
          (yas--scheduled-jit-loads (make-hash-table))
          (loads 0))
      (yas-minor-mode 1)
      (yas--schedule-jit 'c++-mode (lambda () (cl-incf loads)))
      (run-hooks 'yas-after-reload-hook)
      (should (zerop loads))
      (yas--get-snippet-tables)
      (should (= loads 1)))))

(ert-deftest my-test-deferred-yasnippet-tag-jump ()
  "タグ移動中は読み込まず、待機前に展開しても初回の候補を落とさない。"
  :tags '(:deferred)
  (require 'yasnippet)
  (require 'xref)
  (dolist (mode '(c-mode c++-mode c-ts-mode c++-ts-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (let ((yas--scheduled-jit-loads (make-hash-table))
            (yas--tables (make-hash-table))
            (loads 0))
        (yas--schedule-jit
         mode (lambda ()
                (cl-incf loads)
                ;; .yas-setup.el から候補を参照しても同じ読み込みに再入しない。
                (when (= loads 1) (yas--get-snippet-tables))
                (yas-define-snippets mode '(("zztest" "expanded")))))
        (let ((xref-show-xrefs-function #'my/gtags--show))
          (yas-minor-mode 1)
          (should yas-minor-mode)
          (should (zerop loads)))
        (insert "zztest")
        (should (yas-expand))
        (should (equal (buffer-string) "expanded"))
        (yas--get-snippet-tables)
        (should (= loads 1))))))

(ert-deftest my-test-deferred-yasnippet-tag-idle ()
  "待機中に中断した読み込みは次の待機時に再試行し、通常の訪問では遅延しない。"
  :tags '(:deferred)
  (require 'yasnippet)
  (require 'xref)
  (with-temp-buffer
    (setq major-mode 'c++-mode)
    (let ((yas--scheduled-jit-loads (make-hash-table))
          (loads 0) idle)
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (_secs _repeat fun &rest args)
                   (setq idle (apply-partially #'apply fun args)))))
        (yas--schedule-jit 'c++-mode (lambda () (cl-incf loads)))
        (yas-minor-mode 1)
        (should (= loads 1))
        (yas--schedule-jit 'c++-mode (lambda () (cl-incf loads)))
        (let ((xref-show-xrefs-function #'my/gtags--show))
          (yas-minor-mode 1))
        ;; 続けて別のタグを選んでいる間も、保留を失わない。
        (let ((xref-show-xrefs-function #'my/gtags--show))
          (funcall (prog1 idle (setq idle nil))))
        (let ((unread-command-events '(?a)))
          (funcall (prog1 idle (setq idle nil))))
        (should (= loads 1))
        (funcall idle)
        (should (= loads 2))))))

(ert-deftest my-test-deferred-yasnippet-wsl-drive ()
  "WSL の環境変数がなくてもリンク先の Windows ドライブだけ一括読み込みする。"
  :tags '(:deferred)
  (let ((process-environment (cons "WSL_DISTRO_NAME" process-environment))
        (release "6.6.0-microsoft-standard-WSL2")
        (system-type 'gnu/linux))
    (cl-letf (((symbol-function 'insert-file-contents-literally)
               (lambda (_) (insert release) (goto-char (point-min))))
              ((symbol-function 'file-truename)
               (lambda (dir) (if (equal dir "link") "/mnt/c/snippets" dir))))
      (should (my/yas--wsl-directory-p "link"))
      (should-not (my/yas--wsl-directory-p "/home/local"))
      (setq release "6.6.0-generic")
      (should-not (my/yas--wsl-directory-p "link"))
      (setenv "WSL_DISTRO_NAME" "Test")
      (should (my/yas--wsl-directory-p "link")))))

(ert-deftest my-test-deferred-yasnippet-external-source ()
  "外部配置は一時領域で解析する。編集先は原本のまま、再読込で変更と削除も反映する。"
  :tags '(:deferred)
  (require 'yasnippet)
  (let* ((root (make-temp-file "my-yas-test-" t))
         (dir (expand-file-name "c++-mode" root))
         (file (expand-file-name "group/日本語 test" dir))
         (yas-snippet-dirs (list root))
         (parse (symbol-function 'yas--parse-template))
         parsed defs)
    (unwind-protect
        (cl-letf (((symbol-function 'my/yas--wsl-directory-p) #'always)
                  ((symbol-function 'yas--parse-template)
                   (lambda (path) (setq parsed path) (funcall parse path)))
                  ((symbol-function 'yas-define-snippets)
                   (lambda (_mode snippets) (setq defs (append snippets defs)))))
          (make-directory (file-name-directory file) t)
          (write-region "" nil (expand-file-name ".yas-make-groups" dir))
          (dolist (body '("初回" "更新" "リンク先"))
            (when (equal body "リンク先")
              (let ((target (expand-file-name "target" root)))
                (rename-file dir target)
                (make-symbolic-link target dir)))
            (write-region body nil file)
            (yas--load-directory-1 dir 'c++-mode)
            (should (equal (nth 1 (car defs)) body))
            (should (equal (nth 4 (car defs)) '("group")))
            (should (equal (nth 6 (car defs)) file))
            (should-not (equal parsed file))
            (should-not (file-exists-p parsed)))
          ;; tar が使えなくても従来どおり原本を読む。
          (let ((exec-path nil))
            (yas--load-directory-1 dir 'c++-mode)
            (should (equal parsed file)))
          ;; 個別の相対リンクと実ファイルの混在。
          (let ((link (expand-file-name "link" dir)))
            (make-symbolic-link "group/日本語 test" link)
            (setq defs nil)
            (yas--load-directory-1 dir 'c++-mode)
            (let ((paths (mapcar (lambda (def) (nth 6 def)) defs)))
              (should (member file paths))
              (should (member link paths)))
            (delete-file link))
          (delete-file file)
          (setq defs nil)
          (yas--load-directory-1 dir 'c++-mode)
          (should-not defs))
      (delete-directory root t))))

(ert-deftest my-test-deferred-yasnippet-prefetch ()
  "起動時に開いた C/C++ の外部配置だけ先読みし、再読込には流用しない。"
  :tags '(:deferred)
  (require 'yasnippet)
  (defvar features)
  (let* ((root (make-temp-file "my-yas-start-" t))
         (yas-snippet-dirs (list root))
         (features (remq 'yasnippet features))
         (my/yas--prefetch nil))
    (unwind-protect
        (dolist (mode '(c++-ts-mode c-mode))
          (with-temp-buffer
            (setq major-mode mode buffer-file-name (expand-file-name "test" root))
            (let* ((dir (expand-file-name (if (eq mode 'c-mode) "c-mode" "c++-mode") root))
                   (file (expand-file-name "test" dir))
                   (read-dir (lambda (path _mode)
                               (with-temp-buffer
                                 (insert-file-contents (expand-file-name "test" path))
                                 (buffer-string)))))
              (make-directory dir)
              (write-region "初回" nil file)
              (cl-letf (((symbol-function 'my/yas--wsl-directory-p) #'ignore))
                (my/yas-prefetch-cc)
                (should-not my/yas--prefetch))
              (cl-letf (((symbol-function 'my/yas--wsl-directory-p) #'always))
                (my/yas-prefetch-cc)
                (should my/yas--prefetch)
                (cl-letf (((symbol-function 'call-process)
                           (lambda (&rest _) (ert-fail "二重読み込み"))))
                  (catch 'stop
                    (my/yas--load-local (lambda (&rest _) (throw 'stop t)) dir mode))
                  (should (equal (my/yas--load-local read-dir dir mode) "初回")))
                (should-not my/yas--prefetch)
                (write-region "更新" nil file)
                (should (equal (my/yas--load-local read-dir dir mode) "更新"))))))
      (delete-directory root t))))

(ert-deftest my-test-deferred-yasnippet-copy-mode ()
  "環境の tar オプションを引き継がず、読み取り専用の原本にも書き込まない。"
  :tags '(:deferred)
  (let* ((dir (make-temp-file "my-yas-source-" t))
         (tmp (make-temp-file "my-yas-copy-" t))
         (process-environment (cons "TAR_OPTIONS=--exclude=test" process-environment)))
    (unwind-protect
        (progn
          (write-region "original" nil (expand-file-name "test" dir))
          (set-file-modes dir #o555)
          (should (my/yas--copy-mode dir tmp))
          (should (file-exists-p (expand-file-name "test" tmp)))
          (should (file-writable-p tmp))
          (should (= (file-modes dir) #o555)))
      (set-file-modes dir #o700)
      (delete-directory dir t)
      (delete-directory tmp t))))

(ert-deftest my-test-deferred-yasnippet-no-fictional-mode ()
  :tags '(:deferred)
  ;; custom/snippets を無条件に top-level dir として登録すると、直下の
  ;; snippets ディレクトリ名がメジャーモードとして intern され、架空モード
  ;; 'snippets が登録される。
  (require 'yasnippet)
  (should-not (gethash 'snippets yas--scheduled-jit-loads))
  (should-not (gethash 'snippets yas--tables)))

(defun my-test-deferred--yas-call (patterns function &rest args)
  "FUNCTION を ARGS で呼び、PATTERNS に合う警告だけが順に出たことを確認する。"
  (require 'warnings)
  ;; 出力の抑制はこの呼び出し中の my-config に限る。記録は種別・本文・レベルを全件照合する。
  (let ((warning-suppress-log-types (cons '(my-config) warning-suppress-log-types))
        (my-test--recorded-warnings nil))
    (prog1 (apply function args)
      (should (= (length my-test--recorded-warnings) (length patterns)))
      (cl-mapc (lambda (pattern warning)
                 (should (eq (car warning) 'my-config))
                 (should (eq (nth 2 warning) :warning))
                 (should (string-match-p pattern (cadr warning))))
               patterns (reverse my-test--recorded-warnings)))))

(ert-deftest my-test-deferred-yasnippet-personal-dirs-layouts ()
  :tags '(:deferred)
  (let ((my-test--recorded-warnings nil)
        (root (make-temp-file "my-test-yas-" t)))
    (unwind-protect
        (let ((linked (expand-file-name "snippets" root)))
          ;; 空 root: 何も返さない
          (should-not (my/yas-personal-snippet-dirs root))
          ;; レイアウト A のみ: root を返す
          (make-directory (expand-file-name "c-mode" root) t)
          (should (equal (my/yas-personal-snippet-dirs root) (list root)))
          (should-not my-test--recorded-warnings)
          ;; レイアウト A+B 混在: 非対応構成として linked のみ + 警告 1 件
          (make-directory (expand-file-name "snippets/c-mode" root) t)
          (should (equal (my-test-deferred--yas-call
                          '("混在.*優先") #'my/yas-personal-snippet-dirs root)
                         (list linked)))
          ;; レイアウト B のみ: linked を返す (警告なし)
          (delete-directory (expand-file-name "c-mode" root) t)
          (should (equal (my/yas-personal-snippet-dirs root) (list linked)))
          (should-not my-test--recorded-warnings))
      (delete-directory root t))))

(ert-deftest my-test-deferred-yasnippet-mixed-layout-loads-no-fictional-mode ()
  :tags '(:deferred)
  ;; 返却リストだけでなく、実際に yasnippet がロードした結果にも架空モードが
  ;; 現れないことを検証する。
  (require 'yasnippet)
  (let ((root (make-temp-file "my-test-yas-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "c-mode" root) t)
          (make-directory (expand-file-name "snippets/c-mode" root) t)
          (let ((yas-snippet-dirs (my-test-deferred--yas-call
                                   '("混在.*優先") #'my/yas-personal-snippet-dirs root)))
            (yas-reload-all)
            (should-not (gethash 'snippets yas--scheduled-jit-loads))
            (should-not (gethash 'snippets yas--tables))))
      (delete-directory root t)
      ;; let を抜けた本来の yas-snippet-dirs でグローバル状態を復元する
      (yas-reload-all))))

(ert-deftest my-test-deferred-yasnippet-resolve-drops-invalid ()
  :tags '(:deferred)
  ;; 未 bound シンボル・非文字列値・不存在ディレクトリを、型エラーを起こさずに
  ;; 警告付きで除去する。file-directory-p を先に呼ぶと非文字列値で
  ;; wrong-type-argument になる。
  (let* ((valid (my-set-custom ""))
         (invalid (list 'my-test-definitely-unbound-symbol
                        'my-test-deferred--non-string-value
                        (expand-file-name "no-such-dir" valid))))
    (should (equal (my-test-deferred--yas-call
                    '("除外した.*my-test-definitely-unbound-symbol"
                      "除外した.*my-test-deferred--non-string-value"
                      "除外した.*no-such-dir")
                    #'my/yas-resolve-snippet-dirs (cons valid invalid))
                   (list valid)))))

(ert-deftest my-test-deferred-yasnippet-setup-degrades-when-all-invalid ()
  :tags '(:deferred)
  ;; yas-snippet-dirs が nil になると yas--load-snippet-dirs が
  ;; (call-interactively 'yas-load-directory) を呼び、起動が対話プロンプトで止まる。
  ;; その経路へ入らず、警告を出して縮退することを検証する。
  (require 'yasnippet)
  (let ((yas-snippet-dirs (list 'my-test-definitely-unbound-symbol "/no/such/dir")))
    (should-not (my-test-deferred--yas-call
                 '("除外した.*my-test-definitely-unbound-symbol"
                   "除外した.*/no/such/dir"
                   "yas-global-mode を有効化しない")
                 #'my/yas-setup))
    (should-not yas-snippet-dirs))
  ;; グローバルの yas-global-mode は上記に影響されず有効なまま
  (should (default-value 'yas-global-mode)))

(ert-deftest my-test-deferred-yasnippet-no-default-user-dir ()
  :tags '(:deferred)
  ;; early-init.el が yas-snippet-dirs を先に設定して ~/.emacs.d/snippets/ の
  ;; 自動生成を防いでいる。その効果が失われていないことを結果側で担保する。
  (require 'yasnippet)
  (should-not (member yas--default-user-snippets-dir (yas-snippet-dirs)))
  (should-not (file-directory-p yas--default-user-snippets-dir)))

;;; 遅延ロード時の警告
;; 遅延 :config が出す警告は my-test-startup.el のロード時点では未発生のため、
;; 起動検査を素通りする。require 後にここで検査する。
(ert-deftest my-test-deferred-no-unexpected-warnings ()
  :tags '(:deferred)
  (dolist (entry my-test-deferred--feature-modes)
    (require (car entry)))
  (should-not (my-test-startup-check-warnings)))

(provide 'my-test-deferred)
;;; my-test-deferred.el ends here
