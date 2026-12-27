;;; my-snippets.el --- 個人スニペットの配置と初期化 -*- lexical-binding: t; -*-
;;; Commentary:
;; 31-editing.el から読み込む補助処理。
;; 個人スニペットの2種類の配置を解決し、利用できるときだけ有効化する。
;; このライブラリを読むだけでは yasnippet 本体をロードしない。

;;; Code:

(require 'cl-lib)
(require 'seq)

(declare-function my-set-custom "early-init")
(declare-function cape-wrap-choose "cape")
(declare-function cape-wrap-super "cape")
(declare-function yas-active-keys "yasnippet")
(declare-function yas-expand "yasnippet")
(declare-function yas-global-mode "yasnippet")
(declare-function yas--load-pending-jits "yasnippet")
(declare-function yas--modes-to-activate "yasnippet")
(declare-function yas--parse-template "yasnippet")
(defvar yas-snippet-dirs)
(defvar yas--creating-compiled-snippets)
(defvar yas--scheduled-jit-loads)
(defvar xref-show-xrefs-function)

(defun my/yas--merge-capf (beg keys)
  "BEG からの補完に、スニペットの展開キー KEYS を注釈付きで加える。"
  (let* ((completion-at-point-functions (remq #'my/yas-capf completion-at-point-functions))
         (normal (run-hook-wrapped 'completion-at-point-functions #'cape-wrap-choose)))
    ;; ファイル名など置換範囲が異なるときは、元の補完関数に処理を任せる。
    (when (or (not normal) (and (= beg (car normal)) (= (point) (cadr normal))))
      (cape-wrap-super
       (lambda () normal)
       (lambda ()
         (list beg (point) keys
               :annotation-function (lambda (_) " [Snippet]")
               :exit-function (lambda (_ status)
                                (when (eq status 'finished) (yas-expand)))))))))

(defun my/yas-capf ()
  "入力と前方一致するスニペットを通常の補完候補に加える。"
  (when-let* (((bound-and-true-p corfu-mode))
              ((not (minibufferp)))
              (bounds (bounds-of-thing-at-point 'symbol))
              (beg (car bounds))
              ((= (point) (cdr bounds))))
    ;; 一覧表示中は補完の開始位置を再確認するだけ。入力ごとに clangd 等を引き直さない。
    (if completion-in-region-mode
        (list beg (point) nil :exclusive 'no)
      (when-let* (((>= (- (point) beg) (or (bound-and-true-p corfu-auto-prefix) 1)))
                  (prefix (buffer-substring-no-properties beg (point)))
                  (keys (yas-active-keys))
                  ;; 削除で入力が短くなったときも絞り直せるよう全キーを渡す。
                  ((try-completion prefix keys)))
        (my/yas--merge-capf beg keys)))))

(defun my/yas-setup-capf ()
  "yasnippet が有効な間だけ通常の補完より先にスニペットの有無を調べる。"
  (if (bound-and-true-p yas-minor-mode)
      (add-hook 'completion-at-point-functions #'my/yas-capf -90 t)
    (remove-hook 'completion-at-point-functions #'my/yas-capf t)))

(defun my/yas--wsl-directory-p (dir)
  "DIR が WSL の Windows ドライブ上にあるか判定する。"
  (and (or (getenv "WSL_DISTRO_NAME")
           ;; 起動元から環境変数が渡らない場合もある。
           (and (eq system-type 'gnu/linux)
                (ignore-error file-error
                  (with-temp-buffer
                    (insert-file-contents-literally "/proc/sys/kernel/osrelease")
                    (search-forward "microsoft" nil t)))))
       (string-match-p "\\`/mnt/[a-z]/" (file-truename dir))))

(defvar my/yas--prefetch nil
  "起動時に開いた C/C++ ファイル用の一括読み込みプロセス。")

(defun my/yas--archive-command (dir)
  "DIR 自体のリンクはたどり、権限変更はコピーだけに適用する。"
  (list "tar" "-C" dir "--mode=u+rwX,go-rwx" "-cf" "-" "."))

(defun my/yas-prefetch-cc ()
  "外部ドライブの個人スニペットを、初回のファイル初期化と並行して読む。"
  (when (and buffer-file-name (not my/yas--prefetch)
             (not (featurep 'yasnippet)) (stringp (car yas-snippet-dirs)))
    (let ((dir (expand-file-name (if (derived-mode-p 'c++-mode 'c++-ts-mode)
                                     "c++-mode" "c-mode")
                                 (car yas-snippet-dirs)))
          (process-environment (cons "TAR_OPTIONS" process-environment)))
      (condition-case nil
          (when (and (my/yas--wsl-directory-p dir) (file-directory-p dir))
            (setq my/yas--prefetch
                  (make-process
                   :name "yas-prefetch" :command (my/yas--archive-command dir)
                   :connection-type 'pipe :coding 'no-conversion :noquery t
                   :sentinel #'ignore
                   :filter (lambda (proc bytes)
                             (process-put proc 'chunks (cons bytes (process-get proc 'chunks)))))))
        (file-error nil)))))

(defun my/yas--insert-archive (dir)
  "DIR の先読みがあれば使い、なければ原本を読む。"
  (let ((cmd (my/yas--archive-command dir))
        (proc my/yas--prefetch))
    (if (not (and proc (equal cmd (process-command proc))))
        (equal 0 (apply #'call-process (car cmd) nil '(t nil) nil (cdr cmd)))
      (while (accept-process-output proc nil nil t))
      (when (and (eq (process-status proc) 'exit) (zerop (process-exit-status proc)))
        (mapc #'insert (reverse (process-get proc 'chunks)))
        t))))

(defun my/yas--copy-mode (dir tmp)
  "DIR を TMP へまとめて読み込む。原本での処理が必要なら nil を返す。"
  (let ((process-environment (cons "TAR_OPTIONS" process-environment))
        (coding-system-for-read 'no-conversion)
        (coding-system-for-write 'no-conversion))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (and (not (locate-dominating-file (file-name-directory dir) ".yas-make-groups"))
           (my/yas--insert-archive dir)
           (equal 0 (call-process-region (point-min) (point-max) "tar" nil nil nil
                                         "-C" tmp "-xf" "-"))
           ;; リンク先や初期化コードの基準ディレクトリを変えない。
           (not (seq-some (lambda (file)
                            (or (file-symlink-p file)
                                (string-prefix-p ".yas-setup" (file-name-nondirectory file))))
                          (directory-files-recursively tmp "." t)))))))

(defun my/yas--load-local (load-dir dir mode)
  "WSL の個人スニペットだけ一時領域で解析し、編集先は原本に保つ。"
  (if (not (and (not yas--creating-compiled-snippets)
                (member (directory-file-name (file-name-directory dir)) yas-snippet-dirs)
                (my/yas--wsl-directory-p dir)))
      (funcall load-dir dir mode)
    (let (tmp)
      (unwind-protect
          (if (not (condition-case nil
                       (my/yas--copy-mode dir (setq tmp (make-temp-file "yas-" t)))
                     (file-error nil)))
              (funcall load-dir dir mode)
            (let ((parse (symbol-function 'yas--parse-template)))
              ;; yas-define-snippets の定義の第 7 要素が LOAD-FILE。
              (cl-letf (((symbol-function 'yas--parse-template)
                         (lambda (file)
                           (let ((def (funcall parse file)))
                             (setf (nth 6 def) (expand-file-name (file-relative-name file tmp) dir))
                             def))))
                (prog1 (funcall load-dir tmp mode)
                  ;; 入力で中断したときだけ次の試行にも先読みを残す。
                  (when (and my/yas--prefetch
                             (equal (my/yas--archive-command dir)
                                    (process-command my/yas--prefetch)))
                    (setq my/yas--prefetch nil))))))
        (when tmp (delete-directory tmp t))))))

;; 起動時に開いた c++-ts-mode では親モードの読み込みが保留され、
;; 次のタグ移動で外部ドライブの全スニペットを同期走査することがある。
(defvar-local my/yas--deferred nil
  "スニペットの初回読み込みを保留したか。")

(defun my/yas--tag-jump-p ()
  "Eglot と GNU Global で共通のタグ選択処理が実行中か返す。"
  (eq (bound-and-true-p xref-show-xrefs-function) #'my/gtags--show))

(defun my/yas--ensure-cc (&optional _mode)
  "待機前や入力による中断後でも、候補を取得する時点で読み込む。"
  (when (and my/yas--deferred (bound-and-true-p yas-minor-mode))
    ;; .yas-setup.el からの再入を防ぐ。入力で中断した場合は保留を残す。
    (let ((my/yas--deferred nil))
      (yas--load-pending-jits))
    (setq my/yas--deferred nil)))

(defun my/yas--idle-load (buffer)
  "BUFFER が残っていれば読み込み、入力があれば次の待機時に再試行する。"
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and my/yas--deferred
                 (or (my/yas--tag-jump-p)
                     (eq t (while-no-input (my/yas--ensure-cc)))))
        (run-with-idle-timer 2 nil #'my/yas--idle-load buffer)))))

(defun my/yas--defer-cc ()
  "C/C++ の未読スニペットを入力待ちか最初の利用時に読み込む。"
  (when (and (bound-and-true-p yas-minor-mode)
             (derived-mode-p 'c-mode 'c++-mode 'c-ts-mode 'c++-ts-mode)
             (seq-some (lambda (mode) (gethash mode yas--scheduled-jit-loads))
                       (yas--modes-to-activate)))
    (unless my/yas--deferred
      (setq my/yas--deferred t)
      (run-with-idle-timer (if my/yas--prefetch 0.6 2) nil
                           #'my/yas--idle-load (current-buffer)))
    t))

(defun my/yas--defer-tag-jump ()
  "タグ移動中の初回走査を、移動先での入力待ちまで延期する。"
  (and (my/yas--tag-jump-p) (my/yas--defer-cc)))

(defun my/yas-defer-open-cc ()
  "再読み込み時に既存の派生モードで保留された親モードの候補も補う。"
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (my/yas--defer-cc))))

(defun my/yas-personal-snippet-dirs (&optional root)
  "個人スニペットの top-level ディレクトリ一覧を返す。
ROOT の既定は `custom/snippets/'。

2 つのレイアウトを支える (どちらの環境も実在する)。
  A: ROOT/<mode>/ に実体のモードディレクトリを直接置く    -> ROOT を返す
  B: ROOT/snippets を外部ディレクトリへの symlink にする  -> ROOT/snippets を返す

yasnippet は top-level dir 直下のディレクトリ名をメジャーモード名として intern する
ため、B の構成で ROOT を登録すると架空モード `snippets' が作られ、同じツリーを二重に
走査する。A と B が同時に成立する構成は yasnippet の契約では表現できないため非対応と
し、B を優先して警告する (A 側のモードディレクトリはロードしない)。"
  (let* ((root (or root (my-set-custom "snippets")))
         (linked (expand-file-name "snippets" root))
         (linked-p (file-directory-p linked))
         (root-mode-dirs
          (and (file-directory-p root)
               (seq-remove (lambda (dir)
                             (equal (file-name-nondirectory dir) "snippets"))
                           (seq-filter #'file-directory-p
                                       (directory-files root t "\\`[^.]" t))))))
    ;; `file-directory-p' は壊れた symlink に対して nil を返すため、検出しないと
    ;; リンク先の消失が無警告で握り潰される。
    (dolist (path (list root linked))
      (when (and (file-symlink-p path) (not (file-directory-p path)))
        (display-warning 'my-config
                         (format "スニペットディレクトリの symlink が壊れている: %s" path)
                         :warning)))
    (cond
     ((and linked-p root-mode-dirs)
      (display-warning
       'my-config
       (format "個人スニペットの 2 レイアウトが混在している。%s を優先し、%s 直下のモードディレクトリはロードしない"
               linked root)
       :warning)
      (list linked))
     (linked-p (list linked))
     (root-mode-dirs (list root))
     (t nil))))

(defun my/yas-resolve-snippet-dirs (dirs)
  "DIRS のうち解決できる要素だけを返し、除外した要素を `display-warning' で報告する。
`yas-snippet-dirs' (関数) は解決できない要素に対して error を送出するため、
そのままでは `yas-global-mode' ごと失敗する。パス参照ミスを黙って握り潰さない
よう、除外は必ず可視化する。"
  (let (kept dropped)
    (dolist (entry dirs)
      (let ((path (cond ((stringp entry) entry)
                        ((and (symbolp entry)
                              (boundp entry)
                              (stringp (symbol-value entry)))
                         (symbol-value entry)))))
        (if (and path (file-directory-p path))
            (push entry kept)
          (push entry dropped))))
    (dolist (entry (nreverse dropped))
      (display-warning 'my-config
                       (format "yas-snippet-dirs から解決できない要素を除外した: %S" entry)
                       :warning))
    (nreverse kept)))

(defun my/yas--discard-prefetch (&rest _)
  "初回の先読みを破棄する。"
  (setq my/yas--prefetch nil)
  (advice-remove 'yas-reload-all #'my/yas--discard-prefetch))

(defun my/yas-setup ()
  "`yas-snippet-dirs' を解決済みの値へ確定し、可能なら `yas-global-mode' を有効にする。
有効化した場合は non-nil を返す。

全エントリが解決できず `yas-snippet-dirs' が nil になると、`yas--load-snippet-dirs'
は `(call-interactively \\='yas-load-directory)' を呼び、起動が対話プロンプトで
停止する。その場合はモードを有効化せず、警告して縮退する。"
  (setq yas-snippet-dirs (my/yas-resolve-snippet-dirs yas-snippet-dirs))
  (cond
   (yas-snippet-dirs
    (advice-add 'yas--load-directory-2 :around #'my/yas--load-local)
    (advice-add 'yas--load-pending-jits :before-until #'my/yas--defer-tag-jump)
    (advice-add 'yas--get-snippet-tables :before #'my/yas--ensure-cc)
    (yas-global-mode 1)
    ;; 入力による中断後も再利用する。明示的な再読み込みには残さない。
    (when my/yas--prefetch
      (advice-add 'yas-reload-all :before #'my/yas--discard-prefetch)
      (run-at-time 5 nil #'my/yas--discard-prefetch))
    t)
   (t (display-warning
       'my-config
       "利用できるスニペットディレクトリが無いため yas-global-mode を有効化しない"
       :warning)
      nil)))

(provide 'my-snippets)
;;; my-snippets.el ends here
