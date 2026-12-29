<!-- -*- gfm -*- -->
# C/C++ の検索と補完

**関数の定義へ移動する**には、関数名にカーソルを置き、`C-t C-d` を押します。
`RET` で検索する名前を確定し、移動先を選んでもう一度 `RET` を押します。読み終えたら `C-t C-p` で戻ります。

`C-t d` と `C-t C-d` は同じ操作です。以下の `C-t` で始まるキーは、どれも Ctrl を押したまま使えます。

## タグナビゲーション

[外部ツール](../README.md#外部ツール)のうち、定義や参照の検索には clangd または GNU Global を使います。
[clangd に接続済み](#clangd-を使う)なら、そのまま関数名から検索できます。

### GTAGS の作成と更新

GNU Global を使う場合は、最初に検索用の索引（GTAGS）を作ります。

1. C/C++ ファイルを開き、`M-x ggtags-create-tags` でプロジェクトのルートを指定します。
   シェルならそのディレクトリで `gtags` を実行します。
2. 以後は保存時に自動更新されます。ブランチを切り替えた後などは、C/C++ ファイルで `M-x update-gtags` を実行して既存の索引を更新します。

TRAMP で開いたファイルでは、接続先の `global` と GTAGS を使います。

### 4 つの検索の使い分け

`run` が `parse` を呼び、`parse` が `validate` を呼ぶとします。`parse` にカーソルを置いて試してください。

| 知りたいこと | キー | 表示される場所 |
|---|---|---|
| どこで定義しているか | `C-t d` | `parse` の実装 |
| どこで使っているか | `C-t u` | `parse()` の呼び出しや `&parse` を渡す箇所 |
| どの関数から呼ばれるか | `C-t c` | `run` 内の呼び出し箇所 |
| 中で何を呼ぶか | `C-t e` | `validate` の定義（clangd 20 以降が必要） |

**変数や型の使用箇所も、まず `C-t u` で探します。**
ローカル変数など、GTAGS に定義がない名前の出現箇所を探すには `C-t v`、ファイル名で探すには `C-t f` を使います。この 2 つには GTAGS が必要です。

### 名前を指定して移動する

1. `C-t d` / `C-t u` / `C-t v` / `C-t f` で入力欄を開きます。カーソル位置の名前をそのまま使うか、名前を編集し、`C-n` / `C-p` で候補を選びます。
2. `RET` で検索します。候補にない名前や正規表現をそのまま渡すには `M-RET`（端末では `ESC RET`）を押します。
3. 結果が複数ならプレビューを見ながら選びます。**1 件でも `RET` で移動を確定します。** 中止は `C-g`、移動後に戻るには `C-t p`、進むには `C-t n` です。

`C-t d` と `C-t u` は、カーソル位置の名前を変えずに検索すると clangd を優先します。
未接続、名前の変更、該当なし、通信エラーの場合は GNU Global で探します。

**参照が少ないとき**は GTAGS を更新し、`C-u C-t u` で GNU Global を直接検索してください。
定義なら `C-u C-t d` です。同名の別の変数や関数も結果に含まれることがあります。

## コードリーディング補助

| したいこと | 操作 |
|---|---|
| 呼び出し元をさらにたどる | 呼ぶ側の関数名に移り、もう一度 `C-t c`。未接続時や `C-u C-t c` では GNU Global の参照検索になり、呼び出し以外も含む |
| 基底・派生クラスを調べる | `C-t t` で 1 階層ずつ表示（clangd） |
| ヘッダとソースを切り替える | `C-t o`。`#include` 行でも現在のファイルと対になるものを開く。対が見つからないときや `C-u C-t o` では Emacs 標準の方法で探す |
| 名前の一部から探す | `C-t s`。接続中はシンボル名のあいまい検索、未接続なら GTAGS に登録されたソース本文の正規表現検索 |
| 引数名や推論した型を見る | `C-t l` で今のバッファのヒント表示を切り替える（clangd） |

## 編集と補完

### clangd を使う

ソースと同じディレクトリかその親に `compile_commands.json`、`build/compile_commands.json`、`.clangd` のどれかがあれば、ファイルを開くと Eglot が clangd に自動接続します。
インクルード先やマクロを伝えるには、ビルドツールで `compile_commands.json` を生成してください。補完時に `#include` は自動挿入されません。

clangd が自動起動しない場合は、導入済みの irony-server を使います（導入は `M-x irony-install-server`）。
どちらもなければ単語、キーワード、ファイル名、GNU Global のタグから補完します。

**`C-M-i` で候補を表示し、`C-n` / `C-p` で選んで `TAB` で確定**します。[スニペットも同じ一覧から選べます](keybindings.md#補完とスニペット)。

### 文法の導入と cc-mode への固定

tree-sitter 対応の Emacs、Git、C コンパイラがあれば、`~/.emacs.d` で `./emacs-setup.sh --setup-treesit` を実行し、Emacs を再起動します。
Emacs 内からは `M-x my/treesit-install-c-grammars` でも導入できます。

- 文法がある言語では `c-ts-mode` / `c++-ts-mode` を使います。`.h` は C++ として開きます。
  `M-g o` で関数を探し、`<f9>` で関数、`C-u <f9>` で全体を折りたためます。
- 文法がない場合や `treesit-max-buffer-size` の上限（バイト）を超える場合は cc-mode を使います。
  常に cc-mode で開くには `custom/custom.el` に `(setq my/use-treesit-for-cc nil)` を書いて再起動します。

どちらも字下げは 4 桁です。ts モードでは `Widget w{...}` のような初期化の `{` を同じ行に置きます。

## 動作が重いとき・検索できないとき

| 症状 | 試すこと |
|---|---|
| 入力中に引っかかる | `loads/inits/99-private.el` に `(setq corfu-auto-delay 0.4 copilot-idle-delay 0.4)` を書き、再起動して自動補完までの待ち時間を延ばす |
| 大きなファイルで色付けが重い | 接続中に `M-x eglot-semantic-tokens-mode` で clangd による色付けを切り替える |
| clangd が CPU を使い続ける | `CLANGD_FLAGS=-j=2 emacs -nw` で並列数を抑える。索引の再作成を避けるため `.cache/clangd/index` は残す |
| clangd に接続できない | `clangd` が PATH 上にあるか、[プロジェクト設定](#clangd-を使う)があるか確認する。TRAMP なら接続先で確認する。起動後のログは接続中に `M-x eglot-stderr-buffer` で見る |

詳細なログが必要な間だけ、`loads/inits/99-private.el` で Eglot の読み込み後に `eglot-server-programs` の clangd 引数を `--log=error` から `--log=verbose` に変え、再接続します。

### 巨大ファイルの自動走査

10,485,760 文字以上になると、画面上端の関数階層の自動更新が止まります。
`C-x i` で関数を探すか、`C-c i` で一覧を開けます。階層表示を再開するには `M-x breadcrumb-local-mode` を使います。

単語補完も同じ大きさの別バッファを検索対象から外します。編集中のバッファは対象です。
上限を変えるには[個人設定](../README.md#環境ごとの設定)で、階層表示は `my/breadcrumb-max-buffer-size`、単語補完は `my/cape-dabbrev-max-buffer-size` に文字数を指定します。`nil` なら無制限です。

[キー一覧](keybindings.md#cc-タグナビゲーション) · [大規模 C のテスト](testing.md#大規模-c-の実操作)
