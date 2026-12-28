;;; 31-editing.el --- コード編集とタグナビゲーションの設定 -*- lexical-binding: t; -*-
;;; Commentary:
;; コード編集、C/C++ スタイル、タグナビゲーション、スニペットの設定。
;; スニペットの配置解決は my-snippets.el にまとめる。
;; ggtags カスタム関数群は loads/site-elisp/my-gtags.el、
;; LSP 階層ナビゲーション (C-t c/e/t/o/s) は loads/site-elisp/my-lsp-nav.el に定義

;;; Code:

;; 遅延ロード先とプラットフォーム固有定義をコンパイラへ伝える。
(declare-function python-nav-end-of-defun "python")
(declare-function python-nav-beginning-of-defun "python")
(declare-function c-defun-name-and-limits "cc-cmds" (near))
(declare-function c-back-over-member-initializer-braces "cc-engine" ())
(declare-function c-looking-at-decl-block "cc-engine" (goto-start &optional limit))
(declare-function c-syntactic-re-search-forward "cc-engine")
(declare-function treesit-node-at "treesit")
(declare-function treesit-parent-until "treesit")
(declare-function treesit-node-start "treesit.c")
(declare-function treesit-node-end "treesit.c")
(declare-function irony-cdb-autosetup-compile-options "irony-cdb" ())
(declare-function my/safe-irony-completion-at-point "31-editing")
(declare-function my/gtags-guard-output-sentinel "my-gtags")
(declare-function my/gtags-guard-definition-source "my-gtags" (original &rest args))

;;; コード編集関連
;;;; Google C Style - Google の C スタイルガイドを適用
(use-package google-c-style
  :straight t
  :hook (c-mode-common . my/google-c-style-setup)
  :config
  (defun my/google-c-style-setup ()
    "Google C スタイルを適用し、プロジェクト標準の offset 4 を明示する.
19-language-modes.el の my/cc-mode-setup とのフック実行順に依存しないための再明示."
    (google-set-c-style)
    (google-make-newline-indent)
    (setq c-basic-offset 4)))

;;;; Aggressive Indent - コード編集時の自動インデント調整
(use-package aggressive-indent
  :straight t
  :hook (emacs-lisp-mode . aggressive-indent-mode))

;;;; Smart Newline - 改行時の自動インデントと位置調整
;; 参考: https://ainame.hateblo.jp/entry/2013/12/08/162032
(use-package smart-newline
  :straight t
  ;; ts モードは c-mode/c++-mode のフックを継承しないため個別に登録する。
  ;; C-m は smart-newline-mode-map が束縛するためグローバルには束縛しない
  ;; （グローバル束縛はフックで限定したモード以外の RET まで置き換えていた）。
  :hook ((c++-mode c-mode c-ts-mode c++-ts-mode emacs-lisp-mode lisp-mode)
         . smart-newline-mode))

;;;; move-text - テキスト行の移動機能
(use-package move-text
  :straight t
  :bind (("C-M-p" . move-text-up)
         ("C-M-n" . move-text-down)))

;;;; Irony - C/C++ のコード補完とシンボル情報の提供
;; C/C++ 補完の三段フォールバックの 2 段目。
;;   1. clangd + compile_commands.json/.clangd あり → eglot (18-built-in-package.el)
;;   2. irony-server 実体あり                        → irony (ここ)
;;   3. どちらも無い                                  → cape + ggtags (28-corfu.el / 本ファイル)
;; irony-server が未導入の環境では irony 自体をロードせず 3 段目へ落とす。
;; 導入するには M-x irony-install-server（cmake と libclang が必要）。
;; eglot 管理下では 18-built-in-package.el の my/eglot-cc-suppress-irony が irony を止める。
(use-package irony
  :straight t
  :defer t
  ;; irony-install-server には autoload cookie が無く、irony 本体をロードするまで
  ;; M-x から見えない。かつ未導入環境では my/irony-maybe-enable がロードを止めるため、
  ;; サーバー導入前は到達できなくなる。autoload を張って M-x 単独で呼べるようにする。
  :commands (irony-install-server)
  ;; :custom より前に評価される節。導入先を 1 箇所で決めて可用性判定と共有する。
  ;; :hook から参照する関数もここで定義する (:init だと多重定義警告が出る)
  :preface
  (defconst my/irony-server-prefix (my-set-package "irony")
    "irony-server の導入先。`irony-server-install-prefix' と一致させる。")

  (defun my/irony-server-available-p ()
    "irony-server の実体が見つかるなら non-nil.
irony 本体の `irony--locate-server-executable' と同じ探索経路を使う
（導入先の bin/ を優先しつつ PATH 上の実体と Windows の .exe も拾う）。"
    (let ((exec-path (cons (expand-file-name "bin" my/irony-server-prefix) exec-path)))
      (and (executable-find "irony-server") t)))

  (defun my/irony-maybe-enable ()
    "irony-server が導入済みの環境でだけ `irony-mode' を有効にする.
未導入の環境では irony をロードせず、cape + ggtags のフォールバックに任せる。"
    (when (my/irony-server-available-p)
      (irony-mode 1)))

  (defun my/irony-setup-compile-options ()
    "irony 有効時だけコンパイル設定を探し、Eglot への切り替え時には再探索しない。"
    (when (bound-and-true-p irony-mode)
      (irony-cdb-autosetup-compile-options)))
  :hook ((c-mode      . my/irony-maybe-enable)
         (c++-mode    . my/irony-maybe-enable)
         (c-ts-mode   . my/irony-maybe-enable)
         (c++-ts-mode . my/irony-maybe-enable)
         (irony-mode  . my/irony-setup-compile-options))
  :custom
  ;; irony-server の導入先 (実体は <prefix>/bin/irony-server)
  (irony-server-install-prefix my/irony-server-prefix)
  :config
  ;; ts モードでも irony を使えるようにする（既定は cc-mode 系のみ）。
  ;; irony--lang-compile-option は major-mode を assq で引くため、言語対応も
  ;; 併せて登録しないと clang へ渡す -x が落ちる（.h が C 扱いになる）。
  (dolist (entry '((c-ts-mode   . "c")
                   (c++-ts-mode . "c++")))
    (add-to-list 'irony-supported-major-modes (car entry))
    (unless (assq (car entry) irony-lang-compile-option-alist)
      (add-to-list 'irony-lang-compile-option-alist entry)))

  ;; irony-server が壊れている場合に CAPF エラーを抑制する
  (defvar my/irony-capf-warned nil
    "Non-nil なら irony CAPF エラー警告は表示済み.")

  (defun my/safe-irony-completion-at-point (orig-fn &rest args)
    "irony エラー時に初回のみ警告を出し nil を返して CAPF として無害化する."
    (condition-case err
        (apply orig-fn args)
      (error
       (unless my/irony-capf-warned
         (setq my/irony-capf-warned t)
         (message "irony: 補完に失敗しました（%s）" (error-message-string err)))
       nil)))
  (unless (advice-member-p #'my/safe-irony-completion-at-point 'irony-completion-at-point)
    (advice-add 'irony-completion-at-point :around #'my/safe-irony-completion-at-point)))

;;;; Yasnippet Snippets - 追加スニペット集
;; yasnippet の :config 内で宣言すると straight の登録とビルドが遅れ、
;; フレーム表示後に同期処理が走って入力がブロックされる。トップレベルへ出して起動中に済ませる。
;; ロード自体は :after で yasnippet に追随させる。yasnippet-snippets.el は冒頭で
;; yasnippet を require するため、無条件ロードにすると yasnippet の遅延が壊れる
;; (tests/my-test-packages.el の deferred-features 検査が検出する)。
(use-package yasnippet-snippets
  :straight t
  :after yasnippet
  :demand t)

;;;; Yasnippet - コードスニペットの管理と挿入
(require 'my-snippets)

(use-package yasnippet
  :straight t
  ;; 起動直後から入力を続けても、最初の入力待ちで TAB の判定を有効にする。
  :defer 0
  :hook (((c-mode c++-mode c-ts-mode c++-ts-mode) . my/yas-prefetch-cc)
         (yas-minor-mode . my/yas-setup-capf)
         (yas-after-reload . my/yas-defer-open-cc))
  :custom
  (yas-prompt-functions '(yas-completing-prompt yas-no-prompt)) ; 同じキーの候補は Vertico で選ぶ
  :init
  ;; ロードスニペットの設定
  ;; 'yasnippet-snippets-dir (パッケージが公開する defconst) をあらかじめ入れておく。
  ;; yasnippet ロード時に走る yasnippet-snippets-initialize (autoload の eval-after-load)
  ;; は (member 'yasnippet-snippets-dir yas-snippet-dirs) が真なら何もしない。事前投入に
  ;; より初期化時の yas--load-snippet-dirs が抑止され、全ディレクトリ走査は :config の
  ;; yas-global-mode による 1 回だけになる (事前投入なしでは 2 回走る)。
  ;; straight のビルドパスを自前で組み立てず、パッケージ公開のシンボルで参照する。
  ;; :custom を使わないのは yas-snippet-dirs の :set が yas-reload-all を呼ぶため。
  (setq yas-snippet-dirs
        (append (my/yas-personal-snippet-dirs)
                (list 'yasnippet-snippets-dir)))
  :config
  (my/yas-setup))

;;; タグナビゲーション
;;;; Ggtags - GNU Global によるソースコード内のシンボル検索とナビゲーション
;; ggtags の xref バックエンドを経由せず、global コマンドを process-file で直接実行し
;; 結果を consult-xref → vertico で高速表示する
(use-package ggtags
  :straight t
  :defer t
  ;; :hook から参照する関数はここで定義する (:init だと多重定義警告が出る)
  :preface
  (declare-function my/gtags-use-cached-capf "my-gtags")
  (defun my/ggtags-use-cached-capf ()
    "ggtags の補完を、C-t と候補キャッシュを共有する補完へ差し替える.
本体は my-gtags.el の `my/gtags-use-cached-capf' (:config で読み込み済み)。"
    (my/gtags-use-cached-capf))
  ;; ts モードは c-mode/c++-mode のフックを継承しないため個別に登録する
  ;; （C-t タグナビゲーションの不変条件を ts モードでも維持するために必須）
  :hook ((c-mode      . ggtags-mode)
         (c++-mode    . ggtags-mode)
         (c-ts-mode   . ggtags-mode)
         (c++-ts-mode . ggtags-mode)
         ;; 補完の差し替えは ggtags-mode 経由なので 4 モードすべてに効く
         (ggtags-mode . my/ggtags-use-cached-capf))
  :bind (:map ggtags-mode-map
              ("C-t d"   . my/gtags-find-definition)     ; 関数の定義場所の検索 (define)
              ("C-t C-d" . my/gtags-find-definition)
              ("C-t u"   . my/gtags-find-references)     ; 関数の使用箇所の検索 (use)
              ("C-t C-u" . my/gtags-find-references)
              ("C-t v"   . my/gtags-find-symbol)         ; 変数の使用箇所の検索 (variable)
              ("C-t C-v" . my/gtags-find-symbol)
              ("C-t f"   . my/gtags-find-file)           ; ファイルの検索 (find)
              ("C-t C-f" . my/gtags-find-file)
              ("C-t p"   . xref-go-back)                 ; 前の履歴へ移動 (previous)
              ("C-t C-p" . xref-go-back)
              ("C-t n"   . xref-go-forward)              ; 次の履歴へ移動 (next)
              ("C-t C-n" . xref-go-forward)
              ;; --- 読解補助の追加キー (上の固定表の対象外。LSP 優先 + フォールバック) ---
              ("C-t c"   . my/lsp-find-callers)          ; 呼び出し元 (callers)。非 LSP と C-u は Global
              ("C-t C-c" . my/lsp-find-callers)
              ("C-t e"   . my/lsp-find-callees)          ; 呼び出し先 (callees)。LSP のみ (clangd 20 以降)
              ("C-t C-e" . my/lsp-find-callees)
              ("C-t t"   . my/lsp-find-type-hierarchy)   ; 基底・派生 (type)。LSP のみ
              ("C-t C-t" . my/lsp-find-type-hierarchy)
              ("C-t o"   . my/lsp-find-other-file)       ; ヘッダ/ソース切替 (other file)
              ("C-t C-o" . my/lsp-find-other-file)
              ("C-t s"   . my/lsp-find-workspace-symbol) ; 横断シンボル検索 (symbol)
              ("C-t C-s" . my/lsp-find-workspace-symbol)
              ("C-t l"   . my/eglot-inlay-hints-toggle)  ; inlay hints 切替 (eglot 管理下のみ、既定 OFF)
              ("C-t C-l" . my/eglot-inlay-hints-toggle))
  :custom
  (ggtags-update-on-save t)           ; ファイル保存時にタグを更新
  (ggtags-highlight-tag nil)          ; パフォーマンス: カーソル位置のタグハイライト無効化
  :config
  (require 'my-gtags)
  (unless (advice-member-p #'my/gtags-guard-output-sentinel 'ggtags-global-output)
    (advice-add 'ggtags-global-output :filter-return #'my/gtags-guard-output-sentinel))
  (unless (advice-member-p #'my/gtags-guard-definition-source 'ggtags-show-definition)
    (advice-add 'ggtags-show-definition :around #'my/gtags-guard-definition-source))
  (require 'my-lsp-nav))

;;; 複数編集
;;;; Multiple Cursors - 複数カーソルによる編集機能
(use-package multiple-cursors
  :straight t
  ;; 遅延ロードする。本体を起動時にロードすると初回描画までに約 170ms を要し、
  ;; これは外部パッケージが起動経路で消費する時間の 82% を占めていた
  ;; （docs/eval/7-elpaca-ceiling/ の実測）。
  ;; mc/* は autoload されるため、実際にコマンドを使うまでロードされない。
  :defer t
  :custom
  (mc/list-file (my-set-history "mc-lists.el"))
  ;; repeat-map と C-q プレフィックスは本体をロードせずに使える必要があるため
  ;; :config ではなく :init で定義する（束縛はシンボル参照のみで本体を要求しない）。
  :init
  ;; `repeat-mode` 用の `repeat-map` を作成
  (defvar-keymap my/mc-repeat-map
    :doc "multiple-cursors の操作を続けて実行するためのキーマップ。"
    :repeat t
    "p"  'mc/mark-previous-like-this
    "C-p" 'mc/mark-previous-like-this
    "n"  'mc/mark-next-like-this
    "C-n" 'mc/mark-next-like-this
    "*"  'mc/mark-all-like-this
    "a"  'mc/mark-all-like-this
    "C-a" 'mc/mark-all-like-this
    "d"  'mc/mark-all-like-this-dwim
    "C-d" 'mc/mark-all-like-this-dwim
    "m"  'mc/mark-more-like-this-extended
    "C-m" 'mc/mark-more-like-this-extended
    "u"  'mc/unmark-next-like-this
    "C-u" 'mc/unmark-next-like-this
    "U"  'mc/unmark-previous-like-this
    "s"  'mc/skip-to-next-like-this
    "C-s" 'mc/skip-to-next-like-this
    "S"  'mc/skip-to-previous-like-this
    "i"  'mc/insert-numbers
    "C-i" 'mc/insert-numbers
    "l"  'mc/insert-letters
    "C-l" 'mc/insert-letters
    "o"  'mc/sort-regions
    "C-o" 'mc/sort-regions
    "O"  'mc/reverse-regions)
  ;; C-q をプレフィックスにしたため、標準の quoted-insert は C-q C-q で呼ぶ。
  ;; defvar-keymap の後に足すので :repeat の対象にならず、repeat-mode は継続しない。
  (keymap-set my/mc-repeat-map "C-q" #'quoted-insert)
  (keymap-global-set "C-q" my/mc-repeat-map)) ; `C-q` をプレフィックスキーとして設定

;;;; Expand Region - 選択範囲をインクリメンタルに拡大・縮小
(use-package expand-region
  :straight t
  :bind (("C-," . er/expand-region)))

;;;; symbol-overlay - シンボルのハイライトと置換
;; ※ Auto Highlight Symbol の ahs-edit-mode が Emacs 29 で正常に動作しないため置き換え
(use-package symbol-overlay
  :straight t
  :hook (prog-mode . symbol-overlay-mode)
  :bind (("<f3>"    . symbol-overlay-put)                   ; シンボルの永続ハイライトをトグル
         ("<f4>"    . symbol-overlay-remove-all)            ; ハイライトを全解除
         ("C-x C-a" . my-symbol-overlay-rename-visible)     ; ウィンドウ内のシンボルを置換
         ("C-x a"   . my-symbol-overlay-rename-in-function) ; 関数・メソッド内の置換
         ("C-x C-g" . symbol-overlay-rename))               ; バッファ全体のシンボルを置換
  :preface
  (defun my/symbol-overlay-on-screen-p (start end)
    "横方向の切り詰めで START から END の両端が隠れていなければ non-nil。"
    ;; 右端より先でも pos-visible-in-window-p は真になり、posn-at-point は
    ;; 右端の表示位置を返す。両端が実際に対応する文字を指すことを確かめる。
    (let ((first (posn-at-point start))
          (last (1- end)))
      (and (eq start (posn-point first))
           (eq last (posn-point (posn-at-point last)))
           ;; tty の切り詰め記号は本文の左右端に重なる。右端では次の文字も
           ;; 同じ位置を指す。GUI のフリンジは本文の文字を隠さない。
           (or (display-graphic-p)
               (and (or (zerop (window-hscroll)) (> (car (posn-col-row first)) 0))
                    (not (eq last (posn-point (posn-at-point end)))))))))

  (defun my/symbol-overlay-visible-p (start end)
    "START から END に折りたたみなどの不可視部分がなければ non-nil。"
    (while (and (< start end) (not (invisible-p start)))
      (setq start (next-char-property-change start end)))
    (= start end))

  (defun my/symbol-overlay-replace-visible (regexp new-name limit)
    "現在位置から LIMIT までの、画面に見える REGEXP を NEW-NAME に置換する。"
    (let ((truncated (or truncate-lines (> (window-hscroll) 0)
                         (truncated-partial-width-window-p)))
          matches)
      ;; 境界判定時だけ範囲を広げ、実際の表示は元の narrowing 内で調べる。
      ;; 先の置換で後続の位置がずれないよう、対象を確定してから末尾側から置換する。
      (while (save-restriction (widen) (re-search-forward regexp limit t))
        (let ((start (match-beginning 0)) (end (match-end 0)))
          (when (and (my/symbol-overlay-visible-p start end)
                     (or (not truncated) (my/symbol-overlay-on-screen-p start end)))
            (push (match-data t) matches))))
      (dolist (match matches)
        (set-match-data match)
        (replace-match new-name t t))))

  (defun my/symbol-overlay-replace-region (symbol new-name start end &optional visible-only)
    "START から END の完全一致 SYMBOL を NEW-NAME へ一括置換する。
既存の narrowing 内だけを編集し、シンボル境界はバッファ全体で判定する。
VISIBLE-ONLY が non-nil なら一部でも隠れているシンボルは変更しない。"
    (unless (and (stringp symbol) (not (string-empty-p symbol)))
      (user-error "カーソル位置にシンボルがありません"))
    (save-excursion
      (save-restriction
        (let ((start (max start (point-min)))
              (limit (copy-marker (min end (point-max)) t))
              (case-fold-search nil)
              (regexp (concat "\\_<" (regexp-quote symbol) "\\_>")))
          (unwind-protect
              (progn
                ;; narrowing の端をシンボル境界と誤認しないよう、前後も参照する。
                ;; 編集範囲の終端はマーカーで保持し、置換による長さの変化へ追随する。
                (goto-char start)
                (atomic-change-group
                  (if visible-only
                      (my/symbol-overlay-replace-visible regexp new-name limit)
                    (widen)
                    (while (re-search-forward regexp limit t)
                      (replace-match new-name t t)))))
            (set-marker limit nil))))))

  (defun my/symbol-overlay-name ()
    "カーソル位置のシンボルが編集可能範囲に収まる場合だけ、その名前を返す。"
    (let ((bounds (save-restriction (widen) (bounds-of-thing-at-point 'symbol))))
      (unless (and bounds (<= (point-min) (car bounds) (cdr bounds) (point-max)))
        (user-error "カーソル位置に完全なシンボルがありません"))
      (buffer-substring-no-properties (car bounds) (cdr bounds))))

  ;; 現在のウィンドウ内のシンボルをリネーム
  (defun my-symbol-overlay-rename-visible ()
    "現在のウィンドウ内に表示されているシンボルのみをリネームする."
    (interactive)
    (let* ((symbol (my/symbol-overlay-name))
           (new-name (read-string (format "「%s」の置換後の名前: " symbol)))
           (start (window-start))
           (end (window-end nil t)))
      (my/symbol-overlay-replace-region symbol new-name start end t)))

  (defun my/symbol-overlay-cc-bounds ()
    "cc-mode が検出した宣言を、現在位置を含む置換範囲に絞る。"
    (when-let* ((pos (point))
                (bounds (cdr (c-defun-name-and-limits nil))))
      ;; cc-mode は行単位で前後のコメントまで含めるため、宣言の両端に絞る。
      (goto-char (car bounds))
      (forward-comment (point-max))
      (let ((start (point)))
        (goto-char (cdr bounds))
        ;; 最終改行のない // コメントは末尾がまだコメント内にある。
        (when-let* ((comment (and (eobp) (nth 8 (syntax-ppss)))))
          (goto-char comment))
        (forward-comment (- (point-max)))
        (when (and (<= start pos (point))
                   ;; コンストラクタの初期化子で範囲が切れる場合は部分置換を防ぐ。
                   (not (and (derived-mode-p 'c++-mode)
                             (eq (char-before) ?\})
                             (save-excursion (c-back-over-member-initializer-braces)))))
          (cons start (point))))))

  (defun my/symbol-overlay-function-bounds ()
    "現在位置を含む関数の範囲を返す。関数外なら nil を返す。
関数単位の置換に対応していないモードでは、従来どおり編集可能範囲を返す。"
    ;; 前後を別々に探すと、関数間の変数を選んだとき両隣の関数も巻き込む。
    ;; 範囲の検出だけはバッファ全体で行い、編集時には元の narrowing を守る。
    (save-excursion
      (save-restriction
        (cond
         ;; ts モードは cc-mode の派生だが内部状態が無いため、先に振り分ける。
         ;; 行頭に戻る beginning-of-defun では同じ行の別の関数も対象になる。
         ((derived-mode-p 'c-ts-mode 'c++-ts-mode)
          (widen)
          (when-let* ((node (treesit-parent-until
                             (treesit-node-at (point)) "\\`function_definition\\'" t)))
            (cons (treesit-node-start node) (treesit-node-end node))))
         ((derived-mode-p 'c-mode 'c++-mode 'objc-mode)
          (widen)
          (when-let* ((bounds (my/symbol-overlay-cc-bounds)))
            ;; alignas(16) などの丸括弧を関数引数と誤認しないよう、
            ;; 本体の開き波括弧で cc-mode に宣言ブロックかどうかを確認する。
            (goto-char (car bounds))
            (when (and (c-syntactic-re-search-forward "[({]" (cdr bounds) t)
                       (eq (char-before) ?\()
                       (c-syntactic-re-search-forward "{" (cdr bounds) t)
                       (not (progn (backward-char) (c-looking-at-decl-block nil))))
              bounds)))
         ((derived-mode-p 'python-mode)
          (widen)
          (let ((pos (point)))
            (end-of-line)
            (when (and (python-nav-beginning-of-defun)
                       (not (looking-at-p "[ \t]*class\\_>")))
              (let ((start (point)))
                (when (and (python-nav-end-of-defun)
                           (or (< pos (point)) (eobp)))
                  (cons start (point)))))))
         (t (cons (point-min) (point-max)))))))

  ;; 現在の関数・メソッド内のシンボルをリネーム
  (defun my-symbol-overlay-rename-in-function ()
    "現在の関数・メソッド内で、カーソル位置のシンボルと同名の箇所を置換する。
関数の境界を扱わないモードでは、現在の編集可能範囲全体を対象にする。"
    (interactive)
    (let* ((bounds (or (my/symbol-overlay-function-bounds)
                       (user-error "カーソル位置を含む関数の範囲を特定できません")))
           (symbol (my/symbol-overlay-name))
           (new-name (read-string (format "「%s」の置換後の名前: " symbol))))
      (my/symbol-overlay-replace-region symbol new-name (car bounds) (cdr bounds)))))

(provide '31-editing)
;;; 31-editing.el ends here
