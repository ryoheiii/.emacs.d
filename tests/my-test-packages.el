;;; my-test-packages.el --- パッケージロードの回帰テスト  -*- lexical-binding: t; -*-
;;; Commentary:
;; 削除済みパッケージと遅延ロード対象の feature 状態を検証する。

;;; Code:

(require 'ert)

;;; 削除済み feature
;; 廃止したパッケージが起動経路へ戻らないよう、この一覧で検査する。
(defconst my-test-packages--banned-features
  '(paradox amx smooth-scroll affe
    diminish smart-mode-line volatile-highlights highlight-symbol
    undo-fu flyspell-correct-popup hide-mode-line)
  "起動直後にロードされていてはならない削除済み feature。")

(ert-deftest my-test-packages-banned-features ()
  :tags '(:invariant)
  (dolist (feature my-test-packages--banned-features)
    (should-not (featurep feature))))

;;; 意図しない即時ロードの検知
(defconst my-test-packages--deferred-features
  '(irony
    mozc
    ediff
    ispell
    yasnippet
    magit
    difftastic
    org
    tramp
    consult
    which-key
    doom-modeline
    multiple-cursors
    copilot
    copilot-chat
    breadcrumb
    eglot
    ggtags
    my-gtags
    my-lsp-nav
    ;; c-ts-mode.el をロードすると treesit.el まで読み込まれる。
    ;; ts モードのバッファを開くまで不要なので、起動経路では絶対にロードしない。
    c-ts-mode
    treesit)
  "フル起動直後に遅延ロード状態でなければならない feature。")

(ert-deftest my-test-packages-deferred-features ()
  :tags '(:invariant)
  (dolist (feature my-test-packages--deferred-features)
    (should-not (featurep feature))))

(ert-deftest my-test-packages-mozc-input-method ()
  "本体のロード前から日本語入力を切り替えられる。"
  :tags '(:invariant)
  (unless IS-WINDOWS
    (should (assoc "japanese-mozc" input-method-alist))
    (should (commandp 'mozc-mode))))

(ert-deftest my-test-packages-prescient-first-sort ()
  "アイドル待ちを挟まなくても、初回の整列で保存済み履歴を使う。"
  :tags '(:invariant)
  (should-not prescient--cache-loaded)
  (let ((prescient--cache-loaded nil)
        (prescient--history (make-hash-table :test 'equal)))
    (cl-letf (((symbol-function 'prescient--load-save-file)
               (lambda () (puthash "previous" 0 prescient--history))))
      (should (equal (prescient-sort (list "new" "previous"))
                     '("previous" "new")))
      (should prescient--cache-loaded))))

;;; ts モードのフック登録
;; c-ts-mode / c++-ts-mode は derived-mode-p 上は c-mode / c++-mode の派生だが、
;; 親モードのフックは実行されない。ts モードへ切り替わった環境でも C-t タグ
;; ナビゲーション・LSP 自動起動・補完フォールバックを失わないよう、cc-mode 側と
;; 同じフックが個別に登録されていることを固定する。
(defconst my-test-packages--ts-mode-hook-entries
  '(ggtags-mode                 ; C-t タグナビゲーション (ggtags-mode-map)
    my/eglot-cc-maybe-ensure    ; clangd と CDB または .clangd がある環境の自動起動
    my/irony-maybe-enable       ; 非 LSP 環境の補完フォールバック
    my/yas-prefetch-cc          ; 初回の個人スニペット読み込み
    hs-minor-mode               ; コード折りたたみ
    smart-newline-mode          ; 改行時のインデント調整
    my/c-ts-mode-setup          ; C-c c = compile / indent-tabs-mode nil
    ;; outline は cc-mode 側に無い意図的な例外 (treesit 連動の見出しが取れる ts モード限定)。
    ;; cc-mode 側に無いことは my-test-cpp-config-outline-hook-ts-only が固定する
    outline-minor-mode          ; 関数単位の折りたたみ (<f9>) と consult-outline
    my/breadcrumb-cc-setup)     ; サイズを考慮した header-line のパス表示
  "c-ts-mode-hook / c++-ts-mode-hook に登録されていなければならない関数。")

(ert-deftest my-test-packages-ts-mode-hook-parity ()
  :tags '(:invariant)
  (dolist (hook '(c-ts-mode-hook c++-ts-mode-hook))
    (should (boundp hook))
    (dolist (fn my-test-packages--ts-mode-hook-entries)
      (should (memq fn (default-value hook))))))

;;; Copilot のロードゲート
;; straight.el の use-package 統合は :straight を :if より先に処理する
;; (use-package-keywords 上で :ensure/:straight は 2 番目、:if は 9 番目)。
;; そのため :if で無効化しても straight-use-package は実行され、GitHub からの
;; クローンが走る。Copilot を用意できない環境 (Node.js を入れられない、
;; GitHub へ到達できない) を壊さないため、宣言はトップレベルへ置かず
;; (when (my/copilot-available-p) ...) の内側へ入れなければならない。
(defun my-test-packages--top-level-forms (file)
  "FILE のトップレベルフォームをリストで返す。"
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun my-test-packages--use-package-forms (forms)
  "FORMS のうち `use-package' 宣言だけを返す。"
  (seq-filter (lambda (form) (eq (car-safe form) 'use-package)) forms))

(ert-deftest my-test-packages-copilot-declarations-guarded ()
  :tags '(:invariant)
  (let* ((forms (my-test-packages--top-level-forms
                 (my-set-loads "inits/35-copilot.el")))
         (guard (seq-find (lambda (form)
                            (and (eq (car-safe form) 'when)
                                 (equal (cadr form) '(my/copilot-available-p))))
                          forms)))
    ;; トップレベルに use-package があると :if を迂回してクローンが走る
    (should-not (my-test-packages--use-package-forms forms))
    (should guard)
    (should (my-test-packages--use-package-forms (cddr guard)))))

(ert-deftest my-test-packages-copilot-available-p-contract ()
  :tags '(:invariant)
  (should (fboundp 'my/copilot-available-p))
  (let ((my/copilot-enabled nil))
    (should-not (my/copilot-available-p)))
  (let ((my/copilot-enabled t))
    (should (my/copilot-available-p)))
  (let ((my/copilot-enabled 'auto))
    (should (eq (and (executable-find "node") t)
                (my/copilot-available-p)))))

;; language server 未導入のまま copilot-mode を有効化すると
;; copilot--start-server が user-error を送出し、prog-mode のバッファを
;; 開くたびに失敗する。irony と同じくゲート関数を経由させる。
(ert-deftest my-test-packages-copilot-mode-gated ()
  :tags '(:invariant)
  (skip-unless (my/copilot-available-p))
  (should (memq 'my/copilot-maybe-enable (default-value 'prog-mode-hook)))
  (should-not (memq 'copilot-mode (default-value 'prog-mode-hook))))

(ert-deftest my-test-packages-copilot-chat-build ()
  "Chat の本体だけを使い、開発用のディレクトリ設定をコンパイルしない。"
  :tags '(:invariant)
  (skip-unless (my/copilot-available-p))
  (let ((library (locate-library "copilot-chat")))
    (should library)
    (should-not (file-exists-p (expand-file-name ".dir-locals.el" (file-name-directory library))))))

;;; 起動時ブロッキング
;; find-at-startup は loads/straight/repos 配下を同期走査するため、起動が
;; リポジトリ規模とページキャッシュの温度に比例してブロックする。
;; 代替の検出経路まで含めて固定しないと、find-at-startup を外しただけで
;; 変更が一切検出されない状態でもテストが緑のままになる。
(ert-deftest my-test-packages-no-find-at-startup ()
  :tags '(:invariant)
  (should (boundp 'straight-check-for-modifications))
  (should-not (memq 'find-at-startup straight-check-for-modifications))
  ;; 代替の自動検出 (保存時フック) が設定されていること
  (should (memq 'check-on-save straight-check-for-modifications))
  ;; 手動チェック手段 (M-x straight-check-all) を失っていないこと
  (should (memq 'find-when-checking straight-check-for-modifications)))

;; check-on-save は bootstrap.el が straight-live-modifications-mode を
;; 有効化して初めて機能する。bootstrap より後で設定しても無効になるため、
;; 変数値だけでなくモードの実効状態を検査する。
(ert-deftest my-test-packages-live-modifications-enabled ()
  :tags '(:invariant)
  (should (bound-and-true-p straight-live-modifications-mode))
  (should (memq #'straight-register-file-modification
                (default-value 'before-save-hook))))

;;; ライブラリ解決先
(defun my-test-packages--straight-build-p (library)
  "LIBRARY の解決先が straight のビルドディレクトリ配下なら non-nil を返す。
ディレクトリ名は公開変数 `straight-build-dir' から取る。既定値 \"build\" を
文字列で仮定すると、`straight-use-version-specific-build-dir' 有効時
(例 \"build-31.1\") に判定が静かに外れる。"
  (let ((path (locate-library library)))
    (and path
         (file-in-directory-p path (my-set-straight straight-build-dir "/")))))

(ert-deftest my-test-packages-straight-build-p-follows-build-dir ()
  :tags '(:invariant)
  ;; straight-build-dir を変更したとき判定が追随することを検証する
  ;; (ディレクトリ名を文字列でハードコードする実装への退行を検出する)。
  (should (my-test-packages--straight-build-p "yasnippet"))
  (let ((straight-build-dir "build-does-not-exist"))
    (should-not (my-test-packages--straight-build-p "yasnippet"))))

(ert-deftest my-test-packages-which-key-built-in ()
  :tags '(:invariant)
  ;; 存在しない場合も straight-build-p は nil を返すため、実在を先に検証する
  (should (locate-library "which-key"))
  (require 'package)
  (should (package-built-in-p 'which-key))
  (should-not (my-test-packages--straight-build-p "which-key")))

;; breadcrumb の依存 project は組み込み版で足りる。32-navigation.el の
;; straight-override-recipe が外れると emacs-straight/project がクローンされ、
;; 組み込み版を覆い隠す (lockfile にも project が現れる)。
(ert-deftest my-test-packages-project-built-in ()
  :tags '(:invariant)
  (should (locate-library "project"))
  (require 'package)
  (should (package-built-in-p 'project))
  (should-not (my-test-packages--straight-build-p "project")))

;; 31.1 の組み込み版で要件を満たす依存。init.el (compat / seq) と
;; 35-copilot.el (track-changes) の straight-override-recipe が外れると
;; straight のクローンが組み込み版を覆い隠す (lockfile にも現れる)。
;; seq は preload 済みだが、locate-library は load-path を探すため覆い隠しを検出できる。
(ert-deftest my-test-packages-common-deps-built-in ()
  :tags '(:invariant)
  (require 'package)
  (dolist (pkg '(compat seq track-changes))
    (let ((library (symbol-name pkg)))
      (should (locate-library library))
      (should (package-built-in-p pkg))
      (should-not (my-test-packages--straight-build-p library)))))

;; hide-mode-line は 31.1 組み込みの mode-line-invisible-mode へ置き換えた。
;; 共有ビルドに残る旧パッケージが load-path へ戻っていないことと、
;; 同じモードでモードラインを隠し続けていることを固定する。
(ert-deftest my-test-packages-mode-line-invisible-built-in ()
  :tags '(:invariant)
  (should-not (locate-library "hide-mode-line"))
  (should (fboundp 'mode-line-invisible-mode))
  (should-not (memq 'mode-line-invisible-mode (bound-and-true-p imenu-list-minor-mode-hook)))
  (dolist (hook '(neotree-mode-hook imenu-list-major-mode-hook minimap-mode-hook))
    (should (memq 'mode-line-invisible-mode (default-value hook)))))

;; eglot 管理下の C/C++ バッファで irony の CAPF を外す関数は :hook で登録する。
;; 登録が外れると eglot と irony の補完が競合するが、起動検査では気づけないため固定する
(ert-deftest my-test-packages-eglot-suppress-irony-hook ()
  :tags '(:invariant)
  (should (fboundp 'my/eglot-cc-suppress-irony))
  (should (memq 'my/eglot-cc-suppress-irony (default-value 'eglot-managed-mode-hook))))

;; recentf の自動保存で "Wrote ..." を出さないため、31.1 の組み込み option を使う
(ert-deftest my-test-packages-recentf-quiet-save ()
  :tags '(:invariant)
  ;; :custom の値はテーマ値として記録され、defcustom のロード時に適用される
  (require 'recentf)
  (should (boundp 'recentf-show-messages))
  (should-not (default-value 'recentf-show-messages)))

(provide 'my-test-packages)
;;; my-test-packages.el ends here
