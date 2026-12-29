;;; 35-copilot.el --- GitHub Copilot の設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; GitHub Copilot のインライン補完と Chat 機能の設定
;;
;; 有効・無効の切り替えは `my/copilot-enabled' で行う (既定は 'auto)。
;;   M-x my/copilot-toggle                  … 切り替えて custom.el へ保存
;;   M-x customize-variable my/copilot-enabled … 3 値から選ぶ
;; 環境が揃わない場合は段階的に縮退する (C/C++ の三段フォールバックと同じ方針)。
;;   auto で Node.js が無い  → 宣言をロードしない（クローンも行わない）
;;   language server が無い  → copilot-mode を有効化しない (M-x copilot-install-server)
;;   本文が送信上限以上     → 自動有効化しない（手動の C-c j m は利用者の判断で使う）
;; パッケージが有効な環境では C-c j m (copilot-mode) で現在のバッファだけ切り替える。
;; Chat モデル変更: C-c J m (copilot-chat-set-model) で切り替え

;;; Code:

;; 遅延ロード先とプラットフォーム固有定義をコンパイラへ伝える。
(declare-function my/copilot--request "35-copilot")
(declare-function my/copilot--resolve-server "35-copilot")
(declare-function my/copilot--initialize "35-copilot")
(declare-function my/copilot--startup-failed "35-copilot")
(declare-function jsonrpc--process "jsonrpc")
(declare-function copilot-server-executable "copilot")
(defvar copilot-server-executable)
(defvar copilot-install-dir)
(defvar copilot--connection)
(defvar copilot--opened-buffers)
(defvar copilot-max-char)
(defvar copilot-mode-map)
(defvar jsonrpc-default-request-timeout)
(defvar-local my/copilot-auto-enabled nil
  "設定フックによって Copilot を自動開始した場合に non-nil。")

;;; 設定グループとトグル
(defgroup my/copilot nil
  "GitHub Copilot の設定."
  :prefix "my/copilot-"
  :group 'tools)

(defcustom my/copilot-enabled 'auto
  "GitHub Copilot を有効にするか.
auto … Node.js が見つかる環境でだけ有効にする (既定)
t    … Node.js の有無に関わらず有効にする
nil  … 完全に無効。パッケージのクローンとビルドも行わない

Copilot を使えない環境 (Node.js を導入できない、GitHub へ到達できない等) では
nil にする。`my/copilot-toggle' から切り替えると custom.el へ保存される."
  :type '(choice (const :tag "自動判定 (Node.js があれば有効)" auto)
                 (const :tag "常に有効" t)
                 (const :tag "無効" nil))
  :group 'my/copilot)

(defconst my/copilot-install-dir (my-set-package "copilot/")
  "copilot language server の導入先。`copilot-install-dir' と一致させる。
既定の .emacs.d/.cache/ はリポジトリ直下に自動生成物を作るため使わない。")

(defconst my/copilot-default-max-char 1000000
  "Copilot のロード前後で共通の送信上限。")

;;; パス検出
;; Node.js の検出処理は my-node-path.el にまとめる。実行は可用性判定の直前。
(require 'my-node-path)

;;; 可用性判定と切り替え
;; PATH の整備は可用性判定より前に行う
;; (nvm/fnm 配下の node を executable-find が拾えるようにするため)。
(when my/copilot-enabled
  (my/copilot-setup-node-path))

(defun my/copilot-available-p ()
  "この環境で Copilot のパッケージ宣言をロードしてよいなら non-nil.
`my/copilot-enabled' が \\='auto のときは Node.js の有無で決める."
  (pcase my/copilot-enabled
    ('nil nil)
    ('auto (and (executable-find "node") t))
    (_ t)))

(defun my/copilot-toggle ()
  "Copilot の有効・無効を切り替え、`custom-file' へ保存する.
有効化は \\='auto (Node.js があるときだけ動く) へ倒す。
パッケージのロード可否は起動時に決まるため、反映には再起動が必要。
一時的に補完だけ止めたい場合は C-c j m (`copilot-mode') を使う."
  (interactive)
  (let ((next (if my/copilot-enabled nil 'auto)))
    (customize-save-variable 'my/copilot-enabled next)
    (message "Copilot: %s。反映には Emacs の再起動が必要です"
             (if next "有効 (auto)" "無効"))))

(defun my/copilot-server-available-p ()
  "Copilot 本体を読み込まずに、指定されたサーバーの実行ファイルを探す。"
  ;; 遅延ロード前でも Customize に保存した値を使う。設定済みの値は維持する。
  (custom-initialize-default 'copilot-server-executable "copilot-language-server")
  (custom-initialize-default 'copilot-install-dir 'my/copilot-install-dir)
  ;; npm の実行ファイルは Windows では導入先直下、ほかでは bin/ にある。
  ;; 有無だけを調べるので、WSL で遅い PATH 探索より先に導入先を確認する。
  (let* ((dir (if (eq system-type 'windows-nt) copilot-install-dir
                (file-name-concat copilot-install-dir "bin")))
         (exec-path (cons dir exec-path)))
    (and (executable-find copilot-server-executable) t)))

(when (my/copilot-available-p)

  ;; copilot / copilot-chat の依存解決は、組み込みで足りるパッケージでも
  ;; レシピリポジトリに存在すればそちらを優先してクローンする
  ;; (straight--convert-recipe が built-in へ落ちるのはレシピが見つからないときだけ)。
  ;; その結果 straight の build が組み込み版を load-path 上で覆い隠し、
  ;; 24-org.el の `:straight nil' や eglot が使う jsonrpc の前提が崩れる。
  ;; Emacs 31.1 の組み込み版が要件を満たすものだけ built-in へ固定する。
  ;;   org           9.8.7  >= 9.4.6  (copilot-chat の要件)
  ;;   jsonrpc       1.0.29 >= 1.0.14 (copilot の要件)
  ;;   track-changes 1.5    >= 1.4    (copilot の要件。straight 版 1.5 とコードも同一)
  ;; transient (0.13.3 >= 0.8.3) も要件を満たすが、magit が使う transient の
  ;; 差し替えを含めて未検証のため対象にしない。
  ;; compat / seq は全パッケージ共通の依存のため init.el で固定している。
  (dolist (pkg '(org jsonrpc track-changes))
    (straight-override-recipe (list pkg :type 'built-in)))

;;; インライン補完
;;;; Copilot - GitHub Copilot によるインライン補完
  ;; copilot.el リポジトリは独自の copilot-chat.el を同梱しており、そのまま
  ;; ビルドすると chep/copilot-chat.el と同名 feature (copilot-chat) が二重になる。
  ;; どちらがロードされるかは load-path 順に依存し、非互換な実装が選ばれ得るため
  ;; 同梱版を recipe から除外する（Chat は chep 版に一本化する）。
  ;; Node.js がない環境ではこれらの依存も未導入なので、コンパイル時に先読みしない。
  (use-package copilot
    :no-require t
    :straight (:host github :repo "copilot-emacs/copilot.el"
                     :files ("*.el" (:exclude "copilot-chat.el")))
    :hook ((prog-mode . my/copilot-maybe-enable)
           (copilot-mode . my/copilot-mode-setup))
    :bind (;; copilot-mode OFF 時もトグルできるようグローバルに配置
           ("C-c j m" . copilot-mode)                             ; モード ON/OFF
           :map copilot-mode-map
           ;; 全キーを copilot-mode-map に統一（which-key 常時表示のため）
           ("C-c j j" . copilot-accept-completion)                ; 補完を確定
           ("C-c j w" . copilot-accept-completion-by-word)        ; 単語単位で確定
           ("C-c j l" . copilot-accept-completion-by-line)        ; 行単位で確定
           ("C-c j n" . copilot-next-completion)                  ; 次の候補
           ("C-c j p" . copilot-previous-completion)              ; 前の候補
           ("C-c j c" . copilot-complete)                         ; 手動で補完トリガー
           ("C-c j s" . copilot-panel-complete)                   ; パネルで複数候補
           ("C-c j d" . copilot-diagnose)                         ; 診断情報
           ("C-c j e" . copilot-select-completion-model))         ; モデル選択
    :custom
    ;; サーバー側のデバウンスは既定 0。0.2 秒待つと、71 打鍵の実測で発火が 71 回から 1 回に減った。
    ;; Copilot 同梱 NES の既定 200 ms と同じ待ち時間にし、連続入力中の要求をまとめる。
    (copilot-idle-delay 0.2)
    (copilot-indent-offset-warning-disable t)
    ;; 既定の 100,000 文字を超えるバッファは didOpen でカーソル周辺だけを送り、
    ;; 以後の差分通知はその切り詰め範囲を前提にした行番号 (copilot--line-bias)
    ;; で送るため、範囲外へ移動・編集するとサーバー側と食い違い得る。
    ;; 併せて tty では *Warnings* ウィンドウが開く。100KB 超の C++ ソースは
    ;; 日常的に扱うため上限を 10 倍にする。didOpen の実送信 (本文取得 + 通知) は
    ;; バッファごとに 1 回で、実測 106KB で 0.02 秒、560KB で 0.27 秒、
    ;; 上限付近の 997KB で 0.36 秒 (2026-10-22, WSL2)。
    ;; 上限以上は my/copilot-maybe-enable で自動有効化を避ける。
    ;; 無制限 (-1) にしないのは .log が c-mode に割り当てられており、
    ;; 巨大なログをそのまま送ってしまうため。
    (copilot-max-char my/copilot-default-max-char)
    (copilot-install-dir my/copilot-install-dir)                   ; language server の保存先
    :preface
    (defvar my/copilot--automatic-toggle nil)
    (defun my/copilot-before-mode-change ()
      "文書登録と変更追跡が残らないよう、メジャーモード切替前に停止する。"
      (copilot-mode -1))
    (defun my/copilot-mode-setup ()
      "モード切替時の終了処理を管理し、手動切替後は自動サイズ制限を外す。"
      (if (bound-and-true-p copilot-mode)
          (add-hook 'change-major-mode-hook #'my/copilot-before-mode-change nil t)
        (remove-hook 'change-major-mode-hook #'my/copilot-before-mode-change t))
      (unless my/copilot--automatic-toggle
        (setq my/copilot-auto-enabled nil)
        (remove-hook 'after-change-functions #'my/copilot-stop-if-large t)))
    (defun my/copilot-too-large-p ()
      "本文全体が Copilot の送信上限以上なら non-nil。負の上限は無制限。"
      (and (>= copilot-max-char 0) (>= (buffer-size) copilot-max-char)))
    (defun my/copilot-stop-if-large (&rest _)
      "自動開始した本文が上限へ達したら停止し、再接続時の切り詰めを防ぐ。"
      (when (and my/copilot-auto-enabled (my/copilot-too-large-p))
        (setq my/copilot-auto-enabled nil)
        (remove-hook 'after-change-functions #'my/copilot-stop-if-large t)
        (let ((my/copilot--automatic-toggle t))
          (copilot-mode -1))))
    (defun my/copilot-maybe-enable ()
      "ファイルの本文を切り詰めずに送れるときだけ `copilot-mode' を有効にする.
未導入のまま有効化すると `copilot--start-server' が user-error を送出し、
prog-mode のバッファを開くたびにエラーになる。導入は M-x copilot-install-server。
上限以上では自動起動を避け、自動開始後の増加でも停止する。
手動の C-c j m はそのまま利用できる。"
      ;; 上流は point-max と上限を比較するため、サイズが上限と等しい場合も
      ;; 切り詰め警告になる。buffer-size は narrowing の外も含めて判定する。
      ;; 起動時の *scratch* も prog-mode 派生。ファイルを開くまで起動しない。
      (when buffer-file-name
        ;; 上限以上なら、WSL で時間のかかる PATH 探索も本体のロードも省く。
        (custom-initialize-default 'copilot-max-char 'my/copilot-default-max-char)
        (when (and (not (my/copilot-too-large-p))
                   (my/copilot-server-available-p)
                   (require 'copilot)
                   ;; ロード後の個人設定で上限が下がる場合も、送信前に確認する。
                   (not (my/copilot-too-large-p)))
          (condition-case err
              (let ((my/copilot--automatic-toggle t)
                    (inhibit-message t))
                (copilot-mode 1))
            ;; 初回送信前に終了すると非同期のエラー処理には届かない。
            (error
             (when (and copilot--connection (not (jsonrpc-running-p copilot--connection)))
               (setq copilot--connection nil))
             (copilot-mode -1)
             (message "Copilot を起動できませんでした (%s)" (error-message-string err))))
          (when (bound-and-true-p copilot-mode)
            (setq my/copilot-auto-enabled t)
            ;; track-changes の変更通知を完了してから unregister する。
            (add-hook 'after-change-functions #'my/copilot-stop-if-large 90 t)))))
    :config
    (defun my/copilot--resolve-server (start)
      "存在確認と起動コマンドで PATH 探索を重複させず、START の間だけ結果を使う。"
      (let ((copilot-server-executable (copilot-server-executable)))
        (funcall start)))
    (advice-add 'copilot--start-server :around #'my/copilot--resolve-server)

    ;; copilot.el は initialize の応答を使わず、その直後に initialized と
    ;; 設定を通知する。自動起動時だけ待機を外し、応答まで送信順を保つ。
    (defvar my/copilot--starting nil "初期化の応答を待っている接続。")
    (defun my/copilot--startup-failed (connection reason)
      "初期化に失敗した CONNECTION の追跡を解除し、理由 REASON を表示する。"
      (setq copilot--connection nil)
      (dolist (buf copilot--opened-buffers)
        (when (buffer-live-p buf)
          (with-current-buffer buf (copilot-mode -1))))
      (setq copilot--opened-buffers nil)
      (when (jsonrpc-running-p connection)
        (delete-process (jsonrpc--process connection)))
      (message "Copilot の初期化に失敗しました (%s)。C-c j m で再試行できます" reason))
    (defun my/copilot--initialize (connection params)
      "PARAMS で CONNECTION を非同期に初期化し、応答後に保留分を順に送る。"
      (let* ((pending nil)
             (queue
              (lambda (send conn &rest args)
                ;; サーバーからの問い合わせへの応答は初期化中でも通す。
                (if (and (eq conn connection)
                         (not (plist-member args :result))
                         (not (plist-member args :error)))
                    (push args pending)
                  (apply send conn args))))
             (finish
              (lambda (&optional failure)
                (advice-remove 'jsonrpc-connection-send queue)
                (when (eq connection my/copilot--starting)
                  (setq my/copilot--starting nil)
                  (when (eq connection copilot--connection)
                    (if failure
                        (my/copilot--startup-failed connection failure)
                      (dolist (args (nreverse pending))
                        (apply #'jsonrpc-connection-send connection args))))))))
        (jsonrpc-async-request
         connection 'initialize params
         :success-fn (lambda (_) (funcall finish))
         :error-fn (lambda (_) (funcall finish "接続エラー"))
         :timeout-fn (lambda () (funcall finish "時間切れ")))
        (setq my/copilot--starting connection)
        (advice-add 'jsonrpc-connection-send :around queue)))
    (defun my/copilot--request (original connection method params &rest args)
      "Copilot の自動起動だけ非同期にし、WSL2 向けに応答を 30 秒まで待つ。"
      (cond
       ((not (eq connection copilot--connection))
        (apply original connection method params args))
       ;; 同期要求の待機中は jsonrpc が initialize の応答処理を保留する。
       ((eq connection my/copilot--starting)
        (if (eq method 'shutdown)
            (progn
              (setq my/copilot--starting nil)
              (delete-process (jsonrpc--process connection)))
          (user-error "Copilot は初期化中です。少し待って再実行してください")))
       (t
        (let ((jsonrpc-default-request-timeout 30))
          (if (and my/copilot--automatic-toggle (eq method 'initialize))
              (my/copilot--initialize connection params)
            (apply original connection method params args))))))
    (advice-add 'jsonrpc-request :around #'my/copilot--request)

    ;; warning-suppress を上書きせず追加（00-core.el の既存設定を保護）
    (add-to-list 'warning-suppress-log-types '(copilot copilot-no-mode-indent))
    (add-to-list 'warning-suppress-types '(copilot copilot-no-mode-indent))

    ;; 操作ごとの説明は my-key-guide の共通辞書から表示する。
    (with-eval-after-load 'which-key
      (which-key-add-key-based-replacements
        "C-c j" "Copilot 補完")))

;;; チャット
;;;; request - copilot-chat の依存パッケージ
  (use-package request
    :no-require t
    :straight t
    :defer t
    :custom
    (request-storage-directory (my-set-history "request/")))

;;;; Copilot Chat - GitHub Copilot Chat によるコード分析・対話
  ;; モデル一覧の保存処理は親ディレクトリを作らないため、先に準備する。
  ;; GitHub の共通認証ファイルは他のクライアントも使うので既定の場所を維持する。
  (with-file-modes #o700
    (make-directory (my-set-cache "copilot-chat/") t))
  ;; :if では straight が先に自動ロードを登録する。共有領域なら宣言ごと省く。
  (if (and (not IS-WINDOWS)
           (not (zerop (logand (file-modes (my-set-cache "copilot-chat/")) #o077))))
      (display-warning 'copilot-chat "var/cache/copilot-chat/ の権限を確認してください（推奨 0700）。Chat を無効にしました。")
    (use-package copilot-chat
      :no-require t
      ;; 開発用の .dir-locals.el は native-comp で空のバイトコードになる。
      :straight (:host github :repo "chep/copilot-chat.el"
                       :files ("*.el" (:exclude ".dir-locals.el")))
      :commands (copilot-chat-display copilot-chat-transient
                 copilot-chat-explain copilot-chat-review
                 copilot-chat-fix copilot-chat-optimize
                 copilot-chat-test copilot-chat-doc
                 copilot-chat-reset copilot-chat-insert-commit-message
                 copilot-chat-add-current-buffer copilot-chat-add-workspace
                 copilot-chat-list copilot-chat-ask-and-insert
                 copilot-chat-explain-defun copilot-chat-review-whole-buffer
                 copilot-chat-custom-prompt-selection copilot-chat-custom-prompt-mini-buffer
                 copilot-chat-set-model copilot-chat-cancel)
      :bind (;; C-c J プレフィックス（Copilot Chat 操作）
             ;; --- チャット表示 ---
             ("C-c J J" . copilot-chat-display)                   ; チャットを開く
             ("C-c J h" . copilot-chat-hide)                      ; チャットを隠す
             ("C-c J t" . copilot-chat-transient)                  ; トランジェントメニュー
             ;; --- コード分析（リージョン選択） ---
             ("C-c J e" . copilot-chat-explain)                    ; コード説明
             ("C-c J r" . copilot-chat-review)                     ; コードレビュー
             ("C-c J f" . copilot-chat-fix)                        ; バグ修正提案
             ("C-c J o" . copilot-chat-optimize)                   ; 最適化提案
             ("C-c J T" . copilot-chat-test)                       ; テスト生成
             ("C-c J d" . copilot-chat-doc)                        ; ドキュメント生成
             ;; --- コード分析（選択不要） ---
             ("C-c J E" . copilot-chat-explain-defun)              ; カーソル位置の関数を説明
             ("C-c J R" . copilot-chat-review-whole-buffer)        ; バッファ全体をレビュー
             ;; --- プロンプト・挿入 ---
             ("C-c J p" . copilot-chat-custom-prompt-selection)    ; カスタムプロンプト（リージョン付）
             ("C-c J P" . copilot-chat-custom-prompt-mini-buffer)  ; ミニバッファから質問
             ("C-c J i" . copilot-chat-ask-and-insert)             ; 回答をカーソル位置に挿入
             ("C-c J s" . copilot-chat-send-to-buffer)            ; コードブロックをバッファに送信
             ("C-c J w" . copilot-chat-copy-code-at-point)        ; コードブロックをコピー
             ;; --- コンテキスト管理 ---
             ("C-c J a" . copilot-chat-add-current-buffer)         ; バッファをコンテキストに追加
             ("C-c J A" . copilot-chat-add-workspace)              ; ワークスペース全体を追加
             ("C-c J x" . copilot-chat-del-current-buffer)         ; バッファをコンテキストから除去
             ("C-c J l" . copilot-chat-list)                       ; コンテキスト一覧
             ;; --- その他 ---
             ("C-c J g" . copilot-chat-insert-commit-message)      ; コミットメッセージ生成
             ("C-c J m" . copilot-chat-set-model)                  ; モデル切り替え
             ("C-c J c" . copilot-chat-cancel)                     ; 応答を中断
             ("C-c J q" . copilot-chat-reset))                     ; チャットリセット
      :init
      ;; 遅延ロードを保ち、子メニューも初回表示から日本語にする。
      (with-eval-after-load 'copilot-chat-transient
        (dolist (entry
                 `(((0 0) . "操作")
                   ((0 1) . "会話")
                   ((0 2) . "質問")
                   ((0 3) . "コード")
                   ((0 4) . "補助")
                   ("d" . "開く")
                   ("h" . "隠す")
                   ("x" . "リセット")
                   ("g" . ,(my/key-guide-description 'copilot-chat-switch-to-buffer))
                   ("q" . "戻る")
                   ("M" . "モデル選択")
                   ("C" . "コミット用")
                   ("S" . ,(my/key-guide-description 'copilot-chat-save))
                   ("L" . ,(my/key-guide-description 'copilot-chat-load))
                   ("k" . ,(my/key-guide-description 'copilot-chat-kill-instance))
                   ("p" . "選択に質問")
                   ("i" . "回答を挿入")
                   ("m" . "コミット文")
                   ("y" . "コード挿入")
                   ("s" . "コード送信")
                   ("b" . ,(my/key-guide-description 'copilot-chat-transient-buffers))
                   ("c" . ,(my/key-guide-description 'copilot-chat-transient-code))))
          (transient-suffix-put 'copilot-chat-transient (car entry) :description (cdr entry)))
        (dolist (entry
                 `(((0 0) . "質問に添える資料")
                   ("a" . ,(my/key-guide-description 'copilot-chat-add-buffers))
                   ("A" . ,(my/key-guide-description 'copilot-chat-add-buffers-in-current-window))
                   ("d" . ,(my/key-guide-description 'copilot-chat-del-buffers))
                   ("D" . ,(my/key-guide-description 'copilot-chat-list-clear-buffers))
                   ("f" . ,(my/key-guide-description 'copilot-chat-add-files-under-dir))
                   ("l" . "資料の一覧")
                   ("c" . ,(my/key-guide-description 'copilot-chat-list-clear-buffers))
                   ("q" . "戻る")))
          (transient-suffix-put 'copilot-chat-transient-buffers (car entry) :description (cdr entry)))
        (dolist (entry
                 `(((0 0) . "コード操作")
                   ("e" . ,(my/key-guide-description 'copilot-chat-explain))
                   ("E" . ,(my/key-guide-description 'copilot-chat-explain-symbol-at-line))
                   ("r" . ,(my/key-guide-description 'copilot-chat-review))
                   ("d" . ,(my/key-guide-description 'copilot-chat-doc))
                   ("f" . ,(my/key-guide-description 'copilot-chat-fix))
                   ("o" . ,(my/key-guide-description 'copilot-chat-optimize))
                   ("t" . ,(my/key-guide-description 'copilot-chat-test))
                   ("F" . ,(my/key-guide-description 'copilot-chat-explain-defun))
                   ("c" . ,(my/key-guide-description 'copilot-chat-custom-prompt-function))
                   ("R" . ,(my/key-guide-description 'copilot-chat-review-whole-buffer))
                   ("q" . "戻る")))
          (transient-suffix-put 'copilot-chat-transient-code (car entry) :description (cdr entry))))
      :custom
      (copilot-chat-default-save-dir (my-set-history "copilot-chat/"))
      (copilot-chat-token-cache (my-set-cache "copilot-chat/token"))
      (copilot-chat-models-cache-file (my-set-cache "copilot-chat/models.json"))
      ;; モデルはサーバー側デフォルトに委ねる（C-c J m で切り替え可能）
      (copilot-chat-frontend 'org)                                 ; org-mode フロントエンド
      ;; org フロントエンド用システムプロンプト（日本語回答指示を末尾に追加）
      (copilot-chat-org-prompt
       "The user works in an IDE called Emacs which has an org major mode for keeping notes, authoring documents, computational notebooks, literate programming, maintaining to-do lists, planning projects, and more — in a fast and effective plain text system.

Use only Emacs org-mode formatting in your answers.
When using heading to structure your answer, please start at level 3 (i.e with 3 stars or more)
Make sure to include the programming language name at the start of the org-mode code blocks.
This is an example of python code block in emacs org-mode syntax:
#+BEGIN_SRC python
def hello_world():
	print('Hello, World!')
#+END_SRC
Avoid wrapping the whole response in the block code.

Don't forget the most important rule when you are formatting your response: use emacs org-mode syntax only.

Always respond in Japanese.")
      :config
      ;; キーだけに依存する説明はグループ名に限定する。
      (with-eval-after-load 'which-key
        (which-key-add-key-based-replacements
          "C-c J" "Copilot チャット")))))

(provide '35-copilot)
;;; 35-copilot.el ends here
