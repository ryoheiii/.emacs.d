;;; my-test-completion-stress.el --- 補完の大容量バッファ回帰テスト -*- lexical-binding: t; -*-
;;; Commentary:
;; 実際の CAPF を通して、検索対象の上限と通常の候補を検証する。

;;; Code:

(require 'ert)
(require 'cl-lib)

(ert-deftest my-test-completion-stress-flx-current-candidates ()
  "直前の候補数が違っていても、今回の候補が 3000 件未満のときだけ採点する。"
  :tags '(:completion-stress)
  (require 'flx)
  (require 'prescient)
  (let ((my/input-query "abc")
        (my/flx-cache (make-hash-table :test 'equal))
        (calls 0))
    (cl-letf (((symbol-function 'flx-score)
               (lambda (str _query _cache)
                 (cl-incf calls)
                 (list (if (equal str "abc-long") 100 1)))))
      ;; 初回の候補数はどちらの UI もまだ 0。履歴が同じなら短い候補が先。
      (let ((vertico--total 0) (corfu--total 0))
        (should (equal (car (prescient-completion-sort
                             (cons "abc-long" (make-list 2999 "abc-s"))))
                       "abc-s"))
        (should (zerop calls)))
      ;; 直前の大量候補を絞った直後にはスコアを使う。
      (let ((vertico--total 3000) (corfu--total 3000))
        (should (equal (car (prescient-completion-sort
                             (cons "abc-long" (make-list 2998 "abc-s"))))
                       "abc-long"))
        (should (= calls 2))))))

(ert-deftest my-test-completion-stress-flx-cache-bounded ()
  "異なる候補を検索し続けても、古い解析結果を手放し、再検索の順序を保つ。"
  :tags '(:completion-stress)
  (require 'flx)
  (let ((my/input-query nil)
        (my/flx-cache (make-hash-table :test 'equal))
        (flx-file-cache (flx-make-filename-cache))
        (names (list (propertize "abc-long" 'display "候補") "ab-c" "a-b-c"))
        order)
    ;; 入力側の属性に含まれるマーカーもキャッシュに残さない。
    (completion-all-completions (propertize "a bc" 'marker (point-marker)) '("abc") nil 4)
    (should (equal my/input-query "abc"))
    (setq order (prescient-completion-sort (copy-sequence names)))
    (should (gethash "abc-long" flx-file-cache))
    (should-not (seq-some (lambda (key) (or (text-properties-at 0 (car key))
                                            (text-properties-at 0 (cdr key))))
                          (hash-table-keys my/flx-cache)))
    ;; 同じ候補を絞り直しただけなら、解析結果とスコアを再利用する。
    (dotimes (i 6000)
      (puthash (cons "abc-long" (number-to-string i)) nil my/flx-cache))
    (should (equal order (prescient-completion-sort (copy-sequence names))))
    (should (gethash "abc-long" flx-file-cache))
    (should (> (hash-table-count my/flx-cache) 6000))
    (dotimes (i 6000)
      (puthash (number-to-string i) nil flx-file-cache))
    (prescient-completion-sort (list "abc" "abcd"))
    (should-not (gethash "abc-long" flx-file-cache))
    (should (= 2 (hash-table-count my/flx-cache)))
    (should (equal order (prescient-completion-sort (copy-sequence names))))))

(ert-deftest my-test-completion-stress-minibuffer-before-password-library ()
  "パスワード機能の初回ロード前も通常の入力を開き、機密入力では補完しない。"
  :tags '(:completion-stress)
  (require 'corfu)
  (let ((was-bound (boundp 'read-passwd-map))
        (old (and (boundp 'read-passwd-map) read-passwd-map))
        (mct--active nil)
        (vertico--input nil))
    (unwind-protect
        (with-temp-buffer
          (makunbound 'read-passwd-map)
          (use-local-map minibuffer-local-map)
          (should-not (funcall global-corfu-minibuffer))
          (use-local-map (make-sparse-keymap))
          (should (funcall global-corfu-minibuffer))
          (setq read-passwd-map (current-local-map))
          (should-not (funcall global-corfu-minibuffer)))
      (if was-bound (setq read-passwd-map old) (makunbound 'read-passwd-map)))))

(ert-deftest my-test-completion-stress-copilot-absent-server ()
  "未導入時は Copilot をロードせず、未定義の遅延設定も参照しない。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (let ((lookups 0)
        (was-bound (boundp 'copilot-max-char))
        (old (and (boundp 'copilot-max-char) copilot-max-char)))
    (unwind-protect
        (progn
          (makunbound 'copilot-max-char)
          (cl-letf (((symbol-function 'my/copilot-server-available-p)
                     (lambda () (cl-incf lookups) nil))
                    ((symbol-function 'require)
                     (lambda (&rest _) (ert-fail "未導入時にパッケージをロードした"))))
            (with-temp-buffer
              (setq buffer-file-name "demo.c")
              (insert-char ?a 1000000)
              (my/copilot-maybe-enable)
              (should (zerop lookups))
              (delete-char -1)
              (my/copilot-maybe-enable)
              (should (= lookups 1)))))
      (if was-bound (setq copilot-max-char old) (makunbound 'copilot-max-char)))))

(ert-deftest my-test-completion-stress-copilot-scratch ()
  "起動時の *scratch* ではサーバーの探索にも入らない。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (with-temp-buffer
    (cl-letf (((symbol-function 'my/copilot-server-available-p)
               (lambda () (ert-fail "ファイルなしで Copilot を探索した"))))
      (lisp-interaction-mode))))

(ert-deftest my-test-completion-stress-copilot-startup-send-error ()
  "初回送信前にサーバーが終了してもファイルを開き、変更追跡を残さない。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "test.c" temporary-file-directory))
    (let ((copilot--connection nil)
          (copilot--opened-buffers nil))
      (cl-letf (((symbol-function 'my/copilot-server-available-p) (lambda () t))
                ((symbol-function 'copilot--workspace-root) #'ignore)
                ((symbol-function 'copilot--start-server)
                 (lambda () (error "起動失敗"))))
        (my/copilot-maybe-enable)
        (should-not copilot-mode)
        (should-not copilot--track-changes-id)
        (should-not copilot--opened-buffers)))))

(ert-deftest my-test-completion-stress-copilot-server-location ()
  "自動開始の判定と起動コマンドが、明示したパスと導入先で一致する。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (let* ((copilot-install-dir (make-temp-file "copilot-server-" t))
         (windows (eq system-type 'windows-nt))
         (name (if windows "test-server.exe" "test-server"))
         (dir (if windows copilot-install-dir (file-name-concat copilot-install-dir "bin")))
         (file (file-name-concat dir name))
         (exec-path (list temporary-file-directory)))
    (unwind-protect
        (progn
          (make-directory dir t)
          (with-temp-file file)
          (set-file-modes file #o700)
          (dolist (copilot-server-executable (list file name))
            (should (equal file (copilot-server-executable)))
            (should (my/copilot-server-available-p)))
          ;; 本体の defcustom が未評価なら、Customize の保存値だけがある。
          (cl-letf (((symbol-value 'copilot-server-executable) nil)
                    ((get 'copilot-server-executable 'saved-value) (list file)))
            (makunbound 'copilot-server-executable)
            (should (my/copilot-server-available-p)))
          (let ((copilot-server-executable "missing"))
            (should-not (my/copilot-server-available-p))))
      (delete-directory copilot-install-dir t))))

(ert-deftest my-test-completion-stress-copilot-executable ()
  "起動処理の中だけ探索結果を共有する。再起動時は PATH の変更を反映する。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (let ((copilot-server-executable "copilot-language-server")
        (copilot-lsp-server-version nil)
        (calls 0))
    (dolist (path (list invocation-directory temporary-file-directory))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (name &optional _remote)
                   (should (equal name "copilot-language-server"))
                   (cl-incf calls)
                   path))
                ((symbol-function 'copilot-installed-version) #'ignore)
                ((symbol-function 'copilot--make-connection)
                 (lambda () (throw 'command (car (copilot--command))))))
        (should (equal path (catch 'command (copilot--start-server))))))
    (should (= calls 2))))

(ert-deftest my-test-completion-stress-copilot-startup ()
  "初期化応答を待たずに編集でき、応答後に元の順序で通知する。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (dolist (result '(success error shutdown))
    (with-temp-buffer
      (setq buffer-file-name (expand-file-name "test.c" temporary-file-directory))
      (let* ((proc (make-pipe-process :name "test-copilot" :noquery t))
             (conn (make-instance 'jsonrpc-process-connection
                                  :name "test-copilot" :process proc))
             (copilot--connection nil)
             (copilot--opened-buffers nil)
             (copilot--workspace-folders nil)
             (kill-emacs-hook nil)
             id sent opened-text)
        (unwind-protect
            (cl-letf (((symbol-function 'my/copilot-server-available-p) (lambda () t))
                      ((symbol-function 'copilot-server-executable) (lambda () invocation-directory))
                      ((symbol-function 'copilot--make-connection) (lambda () conn))
                      ((symbol-function 'copilot--workspace-root) #'ignore)
                      ((symbol-function 'jsonrpc-connection-send)
                       (lambda (_connection &rest args)
                         (when (eq (plist-get args :method) 'textDocument/didOpen)
                           (setq opened-text (thread-first args (plist-get :params)
                                                           (plist-get :textDocument)
                                                           (plist-get :text))))
                         (if (eq (plist-get args :method) 'initialize)
                             (setq id (plist-get args :id))
                           (push (plist-get args :method) sent)))))
              (with-timeout (1 (ert-fail "初期化応答を同期的に待った"))
                (my/copilot-maybe-enable))
              (should id)
              (should copilot-mode)
              (insert "int value;")
              ;; track-changes の 0 秒タイマーを処理する。
              (sleep-for 0.01)
              (should-not sent)
              (jsonrpc-notify 'other 'unrelated nil)
              ;; jsonrpc--reply には :method も含まれる。応答を保留すると
              ;; サーバー側が初期化を完了できなくなる。
              (jsonrpc--reply conn 2 'query :result nil)
              (should (equal sent '(query unrelated)))
              (setq sent nil)
              ;; 初期化中に同期要求を待つと、初期化の応答処理も止まる。
              (should-error (jsonrpc-request conn 'checkStatus nil :timeout 0.05)
                            :type 'user-error)
              (pcase result
                ('success
                 (jsonrpc-connection-receive conn (list :id id :result nil))
                 (should (equal (reverse sent)
                                '(initialized workspace/didChangeConfiguration
                                  textDocument/didOpen textDocument/didChange)))
                 ;; モード切替で古い文書を閉じ、戻った際は変更後の本文で開き直す。
                 (setq sent nil)
                 (text-mode)
                 (should-not copilot--opened-buffers)
                 (should (equal sent '(textDocument/didClose)))
                 (insert "\nint other;")
                 (prog-mode)
                 (should (eq (car sent) 'textDocument/didOpen))
                 (should (equal opened-text (buffer-string))))
                ('error
                 (jsonrpc-connection-receive conn (list :id id :error '(:code -1)))
                 (should-not copilot--connection)
                 (should-not copilot--opened-buffers)
                 (should-not copilot-mode)
                 (should-not sent))
                ('shutdown
                 (with-timeout (1 (ert-fail "終了時に初期化を待った"))
                   (copilot--shutdown-server))
                 (should-not (process-live-p proc))
                 (should-not copilot--connection))))
          (delete-process proc))))))

(ert-deftest my-test-completion-stress-copilot-automatic-size-limit ()
  "上限境界と narrowing 下でも、切り詰めを伴う Copilot 自動起動を避ける。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (pcase-dolist (`(,limit ,size ,enable)
                '((16 0 t) (16 15 t) (16 16 nil) (16 17 nil)
                  (0 0 nil) (-1 32 t) (1000000 1000001 nil)))
    (with-temp-buffer
      (let ((copilot-max-char limit)
            (copilot-max-char-warning-disable nil)
            calls warnings)
        (setq buffer-file-name (expand-file-name "completion-stress.cpp"
                                                 temporary-file-directory))
        (insert-char ?あ size)
        ;; 見えている範囲が小さくても本文全体の大きさで判断する。
        (narrow-to-region (point) (point))
        (cl-letf (((symbol-function 'my/copilot-server-available-p)
                   (lambda () (should enable) t))
                  ((symbol-function 'copilot-mode)
                   (lambda (arg)
                     (push arg calls)
                     ;; 実送信する本文だけを取得し、接続と通信は行わない。
                     (should (= (length (copilot--get-source)) size))))
                  ((symbol-function 'display-warning)
                   (lambda (&rest warning) (push warning warnings))))
          (my/copilot-maybe-enable)
          (should (equal calls (and enable '(1))))
          (should-not warnings))))))

(ert-deftest my-test-completion-stress-snippet-breadcrumb ()
  "一時表示で上限を超えても関数階層の表示を止めず、確定後は上限を守る。"
  :tags '(:completion-stress)
  (with-temp-buffer
    (let ((my/breadcrumb-max-buffer-size 16))
      (c-mode)
      (should breadcrumb-local-mode)
      (my/consult-yasnippet-preview (lambda () (insert-char ?a 16) (erase-buffer)))
      (should breadcrumb-local-mode)
      (insert-char ?a 16)
      (should-not breadcrumb-local-mode))))

(ert-deftest my-test-completion-stress-copilot-growth-stops-before-reconnect ()
  "自動開始後に上限を越えたら停止し、再接続で本文を切り詰めない。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (with-temp-buffer
    (let ((copilot-max-char 16)
          (copilot--opened-buffers nil)
          notifications warnings)
      (setq buffer-file-name (expand-file-name "completion-growth.cpp"
                                               temporary-file-directory))
      (insert "int value;")
      (cl-letf (((symbol-function 'my/copilot-server-available-p) (lambda () t))
                ((symbol-function 'copilot--workspace-root) (lambda () nil))
                ((symbol-function 'copilot--connection-alivep) (lambda () nil))
                ((symbol-function 'copilot--start-server) #'ignore)
                ((symbol-function 'jsonrpc-notify)
                 (lambda (_connection method params)
                   (push (cons method params) notifications)))
                ((symbol-function 'display-warning)
                 (lambda (&rest warning) (push warning warnings))))
        (unwind-protect
            (progn
              (my/copilot-maybe-enable)
              (should copilot-mode)
              (should (equal (plist-get (plist-get (cdar notifications) :textDocument)
                                         :text)
                             "int value;"))
              (my/consult-yasnippet-preview (lambda () (insert-char ?a 16) (delete-char -16)))
              (should copilot-mode)
              (insert "\nint another_value;")
              (should (> (buffer-size) copilot-max-char))
              (should-not copilot-mode)
              (should-not copilot--track-changes-id)
              ;; サーバー再起動で opened 状態を失っても、自動では再送しない。
              (setq copilot--opened-buffers nil)
              (my/copilot-maybe-enable)
              (should-not copilot-mode)
              (should (= (cl-count 'textDocument/didOpen notifications :key #'car) 1))
              (should-not warnings))
          (copilot-mode -1))))))

(ert-deftest my-test-completion-stress-copilot-manual-and-unlimited-growth ()
  "手動有効化と無制限設定は、編集中の自動サイズ停止を受けない。"
  :tags '(:completion-stress)
  (skip-unless (my/copilot-available-p))
  (require 'copilot)
  (dolist (manual '(nil t))
    (with-temp-buffer
      (let ((copilot-max-char (if manual 16 -1))
            (copilot--opened-buffers nil))
        (setq buffer-file-name (expand-file-name "manual-growth.c" temporary-file-directory))
        (insert "int n;")
        (cl-letf (((symbol-function 'my/copilot-server-available-p) (lambda () t))
                  ((symbol-function 'copilot--workspace-root) (lambda () nil))
                  ((symbol-function 'copilot--connection-alivep) (lambda () nil))
                  ((symbol-function 'copilot--start-server) #'ignore)
                  ((symbol-function 'jsonrpc-notify) #'ignore))
          (unwind-protect
              (progn
                (my/copilot-maybe-enable)
                (should copilot-mode)
                (when manual (copilot-mode 1))
                (insert-char ?あ 32)
                (should copilot-mode)
                (copilot-mode -1)
                (insert-char ?x 32)
                (should-not copilot-mode))
            (copilot-mode -1)))))))

(ert-deftest my-test-completion-stress-native-tty-byte-compile ()
  "tty 子フレーム対応環境ではコンパイル時も旧描画拡張を先読みしない。"
  :tags '(:completion-stress)
  (skip-unless (featurep 'tty-child-frames))
  (require 'bytecomp)
  (let* ((output (make-temp-file "corfu-compile-" nil ".elc"))
         (byte-compile-dest-file-function (lambda (_) output))
         (byte-compile-error-on-warn t)
         warnings)
    (unwind-protect
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (&rest warning) (push warning warnings))))
          (should (byte-compile-file (my-set-loads "inits/28-corfu.el")))
          (should-not warnings)
          (should-not (featurep 'corfu-terminal)))
      (delete-file output))))

(defun my-test-completion-stress--candidates ()
  "現在位置で Cape の実 CAPF が返す全候補を取得する。"
  (pcase-let ((`(,beg ,end ,table . ,_) (cape-dabbrev)))
    (all-completions (buffer-substring-no-properties beg end) table)))

(ert-deftest my-test-completion-stress-dabbrev-large-other-buffers ()
  "多数の同一モードバッファから、大容量だけを除いて実候補を生成する。"
  :tags '(:completion-stress)
  (require 'cape)
  (let ((my/cape-dabbrev-max-buffer-size (* 1024 1024))
        buffers)
    (unwind-protect
        (with-temp-buffer
          ;; 他のテストや通常バッファを候補元へ混入させない。
          (setq major-mode 'my-test-completion-stress-mode)
          (dotimes (i 64)
            (let ((buffer (generate-new-buffer " completion-stress")))
              (push buffer buffers)
              (with-current-buffer buffer
                (setq major-mode 'my-test-completion-stress-mode)
                (insert (format "auditcandidateSmall%d " i)))))
          (dolist (size (list (1- (* 1024 1024)) (* 1024 1024)
                             (* 4 1024 1024)))
            (let ((buffer (generate-new-buffer " completion-stress-large")))
              (push buffer buffers)
              (with-current-buffer buffer
                (setq major-mode 'my-test-completion-stress-mode)
                (insert (format "auditcandidateSize%d " size))
                (insert-char ?\s (- size (buffer-size))))))
          (insert "auditcandidateLocal auditcandidate")
          (let ((candidates (my-test-completion-stress--candidates)))
            (should (member "auditcandidateLocal" candidates))
            (dotimes (i 64)
              (should (member (format "auditcandidateSmall%d" i) candidates)))
            (should (member "auditcandidateSize1048575" candidates))
            (should-not (member "auditcandidateSize1048576" candidates))
            (should-not (member "auditcandidateSize4194304" candidates))))
      (mapc #'kill-buffer buffers))))

(ert-deftest my-test-completion-stress-dabbrev-100k-other-buffer ()
  "通常の 10 万行ファイルにしか無い識別子も、別バッファから補完できる。"
  :tags '(:completion-stress)
  (require 'cape)
  (let ((source (generate-new-buffer " completion-100k.c")))
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'my-test-completion-100k-mode)
          (with-current-buffer source
            (setq major-mode 'my-test-completion-100k-mode)
            (dotimes (i 100000)
              (insert (format "int field_%06d = %d;\n" i i)))
            (goto-char (point-min))
            (insert "auditOtherSourceOnly ")
            (should (> (buffer-size) (* 2 1024 1024))))
          (insert "auditOtherSource")
          (should (member "auditOtherSourceOnly"
                          (my-test-completion-stress--candidates))))
      (kill-buffer source))))

(ert-deftest my-test-completion-stress-dabbrev-unlimited-other-buffer ()
  "上限を nil にすると他バッファを切り捨てず、0 でも現在バッファは保つ。"
  :tags '(:completion-stress)
  (require 'cape)
  (let ((source (generate-new-buffer " completion-limit")))
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'my-test-completion-limit-mode)
          (with-current-buffer source
            (setq major-mode 'my-test-completion-limit-mode)
            (insert-char ?x (* 1024 1024)))
          (let ((my/cape-dabbrev-max-buffer-size nil))
            (should (memq source (my/cape-dabbrev-buffers))))
          (let ((my/cape-dabbrev-max-buffer-size 0))
            (should (equal (my/cape-dabbrev-buffers) (list (current-buffer))))))
      (kill-buffer source))))

(ert-deftest my-test-completion-stress-dabbrev-large-current-buffer ()
  "現在の大容量バッファ内の補完は引き続き利用できる。"
  :tags '(:completion-stress)
  (require 'cape)
  (with-temp-buffer
    (setq major-mode 'my-test-completion-stress-mode)
    (insert "auditcandidateLocal ")
    (insert-char ?\s (* 1024 1024))
    (insert "auditcandidate")
    (should (member "auditcandidateLocal"
                    (my-test-completion-stress--candidates)))))

(provide 'my-test-completion-stress)
;;; my-test-completion-stress.el ends here
