<!-- -*- gfm -*- -->
# C/C++ 開発環境

C/C++ の入力補完は、導入済みのツールとプロジェクトの設定に応じて候補を作る仕組みを選ぶ。
候補を表示・選択する操作は共通で、Corfu が担当する。コードを読むための `C-t` の検索は、キーごとに検索対象と必要なツールが異なる。
GNU Global が無いと、`C-t v` / `C-t f` と各検索の GNU Global を使う経路は使えない。
clangd、GNU Global、irony-server の導入は README の [外部ツール](../README.md#外部ツール) を参照。

## メジャーモードの選択

メジャーモードは、言語に応じた色付けやインデントなどを決める編集モード。
tree-sitter の「文法」は C/C++ の構文を読み取るためのライブラリで、導入すると構文解析を使う ts モードを選べる。

| 条件 | モード |
|---|---|
| tree-sitter 文法（`c` / `cpp`）が導入済みで、解析上限以内 | `c-ts-mode` / `c++-ts-mode`（以下 ts モード） |
| 文法が無い、サイズ上限を超える、または `my/use-treesit-for-cc` が `nil` | `c-mode` / `c++-mode`（cc-mode + google-c-style） |

- `c` と `cpp` は独立に判定する。片方の文法だけを導入した場合は、その言語だけが ts モードで開く。
- 開く／モードを選び直す時点で、`treesit-max-buffer-size` のバイト数上限に従い、狭窄している場合もファイル全体で判定する。
  上限を超えたまま ts モードへ入って警告・解析停止になることを防ぐ。
- `.h` は C++ として開く。
- `.log` / `.cfg`（この設定ではログ閲覧用に `c-mode` を割り当てている）と `.nut`（Squirrel）は、文法があっても cc-mode のまま開く。
- cc-mode と同様に、ts モードでも google-c-style 相当のインデント（offset 4）、`{` `}` `;` と `public:` などの後の自動改行、
  `DEL` の hungry delete（直前の空白をまとめて削除）が効く。ts モードでは `#define` などの前処理指令とその継続行を自動改行せず、次の文も指令へ結合しない。主な違いは次の 2 点。
  - `Widget w{...}` のような波括弧による初期化の `{` は、次行へ送らず同じ行に置く（意図的な差分）。
  - `{` を閉じていない入力途中は、一部の行が cc-mode より 1 段浅くなることがある。

### 文法の導入と cc-mode への固定

```sh
./emacs-setup.sh --setup-treesit     # tree-sitter 対応の Emacs、git、C コンパイラが必要
```

Emacs からは `M-x my/treesit-install-c-grammars`（`C-u` 付きで導入済みでも再ビルド）。
導入先は `var/packages/tree-sitter/`。導入後に再起動すると ts モードへ切り替わる。

cc-mode を使い続けるには `custom/custom.el` に `(setq my/use-treesit-for-cc nil)` を書く（次の起動から効く）。
再起動せずに切り替えるには `M-: (setq my/use-treesit-for-cc nil)` を評価し、開いているバッファで `M-x normal-mode` を実行する。

## 補完バックエンドの選択

バックエンドは補完候補を作る仕組み。clangd がコードを解析し、eglot が LSP という通信方式で Emacs とつなぐ。
この接続が有効なバッファを、以下では「eglot 管理下」と呼ぶ。

| 段 | 条件 | 補完 |
|---|---|---|
| 1 | `clangd` があり、プロジェクトに `compile_commands.json` または `.clangd` がある | eglot（LSP） |
| 2 | 1 が不成立で、irony-server が導入済み（`M-x irony-install-server`） | irony |
| 3 | どちらも無い | cape（バッファ内の単語・言語のキーワード・ファイル名）+ GNU Global のタグ補完（`C-t` と共有するキャッシュ） |

- 段 1 の条件を満たすプロジェクトでは、`.c` `.cc` `.C` `.cpp` `.cxx` `.h` `.hh` `.hpp` `.hxx` を開いた時点で eglot が自動起動する。
  TRAMP で開いた場合は接続先に `clangd` があるかを確認する。
  `compile_commands.json` は各ソースのコンパイルコマンドを記録したファイルで、解析時のインクルード先やマクロを clangd に伝える。
  上位ディレクトリと `build/` 配下から探す。この設定では生成しないので、CMake などのビルド系で作る。`.clangd` は clangd 用の設定ファイル。
- 補完を確定しても `#include` は自動挿入しない。
- clangd は `--log=error` で起動する。詳細ログは `99-private.el` で引数を上書きし、再接続後に `M-x eglot-stderr-buffer` で見る（[調整手順](#大規模プロジェクト低性能-pc-での調整)）。
- 解析によるエラー・警告の表示（flymake）は既定で無効。有効にするには `loads/inits/99-private.el` で `eglot-stay-out-of` から `flymake` を外す。
  inlay hints も既定で無効（[inlay hints](#inlay-hints)）。
- `C-t d` などで移動した先のプロジェクト外のファイル（`/usr/include` など）も同じ clangd の管理下に入り、移動先でも LSP で検索できる。
- irony-server の導入先は `var/packages/irony/`。導入後に C/C++ バッファを開き直すと irony が有効になる。eglot 管理下のバッファでは irony を自動的に止める。

## 大規模プロジェクト・低性能 PC での調整

### 巨大ファイルの自動走査

10 Mi 文字以上の C/C++ バッファでは、header-line の関数階層・パス表示（breadcrumb）を
自動有効化しない。編集中に上限へ達した場合も、自動表示の予約済み Imenu 走査を止める。
上限未満のファイルでは表示し、`C-x i`・`C-c i`・タグ検索はサイズによらず使える。
必要なら `M-x breadcrumb-local-mode` で手動有効化できる。
上限を変える場合は `my/breadcrumb-max-buffer-size` を設定する（文字数、`nil` なら無制限）。

Cape の単語補完では、同じモードの他バッファを既定で 10 Mi 文字未満に限定する。
10 万行程度のソースも候補元に含めるための上限で、
`my/cape-dabbrev-max-buffer-size` で変更できる（`nil` なら無制限）。
現在のバッファは大きくても検索する。Copilot は送信上限以上では自動起動しない。
自動起動後に上限へ達した場合も停止する。手動で明示的に有効化したバッファには
この自動停止を適用しないが、上流側の本文切り詰め制約は残る。

ジャンプ先を開くときは、モードライン用の Imenu 索引を先に作らない。
入力が止まって breadcrumb が更新されるときや、手動で Imenu を使うときに作成する。
cc-mode は初回の Imenu 作成で構文を走査するため、10 万行程度でも秒単位で待つ場合がある。
関数一覧はキャッシュされるが、初回の負荷は残る。実環境での比較には
[大規模 C の実操作テスト](testing.md#大規模-c-の実操作)を使う。

### 自動補完と色付け

既定では Corfu は 2 文字以上入力して 0.2 秒停止後、Copilot は 0.2 秒停止後に補完を始める。
入力中の負荷が気になる PC では、`loads/inits/99-private.el` で待ち時間を延ばせる。例えば次のようにする。
Corfu をすぐに出したいときは `C-M-i` を使う。候補を表示した後の入力では同期的な問い合わせが残るため、
clangd の応答が極端に遅い環境では待ち時間を延ばしてももたつく場合がある。

```elisp
(setq corfu-auto-delay 0.4
      copilot-idle-delay 0.4)
```

semantic tokens（clangd の解析結果による色付け）は既定で ON。大きなファイルで負荷を比べるには、
現在のバッファで `M-x eglot-semantic-tokens-mode` を実行して OFF にする。もう一度実行すると再有効化できる。
毎回 OFF で開くには `99-private.el` に次を追加する。既に開いている管理バッファでは同じコマンドで OFF にする。
常時 ON に戻すときは、この設定を取り除いて再起動する。

```elisp
(add-hook 'eglot-managed-mode-hook
          (lambda () (eglot-semantic-tokens-mode -1)))
```

### clangd の負荷と索引

CPU やメモリに余裕がない PC では、Emacs を起動するシェルで `CLANGD_FLAGS=-j=2` を指定すると
clangd のワーカー数を 2 に制限できる。索引作成だけでなく対話要求の並列数も減るため、解析や応答が遅くなる場合がある。
起動済みの Emacs には外のシェルでの変更は届かないので、次のように起動し直して比較する。

```sh
CLANGD_FLAGS=-j=2 emacs -nw
```

Emacs 側の共通の起動引数には `-j` など機種・プロジェクト依存の値を固定しない。
コマンドライン引数は clangd の config や `CLANGD_FLAGS` より優先され、環境ごとの調整を上書きするため。
`--background-index-priority` は clangd 16〜23 で未配線で、Linux の索引スレッドは既定で `SCHED_IDLE` を使う。

索引対象を絞るには、プロジェクトの `.clangd` に条件付きフラグメントを追加する。
`PathMatch` は `.clangd` からの相対パスに一致する正規表現で、次の例では外部コードと生成コードの
バックグラウンド索引作成を省く。対象の名前がプロジェクト全体の検索で見つかりにくくなるため、除外範囲は絞る。
`.cache/clangd/index` は再利用のために残す。消すと次回に索引を作り直し、起動直後の負荷が増える。

```yaml
---
If:
  PathMatch: [third_party/.*, generated/.*]
Index:
  Background: Skip
```

任意で、別の無条件フラグメントとして次も追加できる。現在のスコープから見えない名前を補完候補から減らせるが、
未修飾の名前から広く探す補完は使いにくくなる。

```yaml
---
Completion:
  AllScopes: No
```

### サーバーの常駐

既定の `eglot-autoshutdown t` は、最後の管理バッファを閉じると clangd も終了してメモリを解放する。
同じプロジェクトを開き直すことが多ければ、`99-private.el` に `(setq eglot-autoshutdown nil)` を書くと
サーバーを残して再接続時の解析待ちを減らせる。一方、閉じたプロジェクトのサーバーもメモリを使い続ける。
不要になったら `M-x eglot-shutdown` で終了する。

### 会社 PC での計測と詳細ログ

会社 PC の実際のプロジェクトで `M-x profiler-start`（`cpu`）を実行し、普段遅さを感じる入力・補完・移動を再現してから
`M-x profiler-report` で Emacs 側の時間を確認する。記録を終えたら `M-x profiler-stop`。
同じファイル・操作で調整前後を比べる。clangd 側の詳細が必要なときはログも確認する。

通常は `--log=error` でエラーだけを記録する。stderr バッファは `eglot-events-buffer-config` のサイズ設定でも切り詰められない。
コマンドラインの `--log=error` が優先されるため、`CLANGD_FLAGS` では詳細ログへ変更できない。
`99-private.el` に次を書いて読み込んだら、管理バッファで `M-x eglot-shutdown` → `M-x eglot` と実行し、
新しい引数で接続し直す（`eglot-reconnect` は以前の起動引数を再利用する）。Emacs の再起動でも反映できる。
現在の clangd 引数のうち `--log=error` だけを `--log=verbose` に置き換え、ほかの引数を保つ。

```elisp
(with-eval-after-load 'eglot
  (let ((entry (assoc '(c-mode c-ts-mode c++-mode c++-ts-mode)
                      eglot-server-programs)))
    (setcdr entry
            (mapcar (lambda (arg)
                      (if (equal arg "--log=error") "--log=verbose" arg))
                    (cdr entry)))))
```

`M-x eglot-stderr-buffer` で詳細ログを見る。`eglot-report-progress nil` による進捗通知の抑制も再接続後から効く。
調査が済んだら上のログ設定を取り除いて Emacs を再起動し、エラーログだけに戻す。

## タグナビゲーション

キーは [キーバインド一覧の C/C++ タグナビゲーション](keybindings.md#cc-タグナビゲーション) を参照。

### GTAGS の作成と更新

GTAGS は、関数名などとソース内の位置を GNU Global が検索するための索引。
初回だけ、検索したいプロジェクトのルートを指定して作る（シェルで `gtags` を使う場合は、そのディレクトリで実行する）。
`M-x update-gtags` は既存の GTAGS を更新するだけで新しく作らない。
TRAMP でリモートのファイルを開いた場合、タグ検索と `M-x update-gtags` は接続先の `global` を使う。

| 状況 | 操作 |
|---|---|
| GTAGS 未作成 | C/C++ バッファで `M-x ggtags-create-tags`（またはシェルで `gtags`） |
| 作成済み・全体を更新 | C/C++ バッファで `M-x update-gtags` |
| 作成済み・保存時 | 自動更新 |

### 4 つの検索の使い分け

`d` / `u` は関数・変数・型などが対象。`c` / `e` の呼び出し階層検索は関数（メンバー関数を含む）が対象。
`parse` という関数に注目して読む場合、4 つの検索は次のように使い分ける。

```cpp
void read_data() {}
void validate() {}
void parse() { read_data(); validate(); }
void run() { parse(); }
```

| キー | 知りたいこと | この例で探す場所 |
|---|---|---|
| `C-t d` 定義 | `parse` 自体はどこに実装されているか | `void parse() { ... }` の定義 |
| `C-t u` 参照 | `parse` という名前はどこで使われているか | `run` 内の `parse();` |
| `C-t c` 関数の呼び出し元 | どの関数が `parse` を呼ぶか | `run` 内の `parse();`。LSP では呼ぶ側の関数名 `run` も結果に付く |
| `C-t e` 関数の呼び出し先 | `parse` は中でどの関数を呼ぶか | `read_data` と `validate` の定義 |

この例では `u` と `c` の移動先は同じ。`u` は変数・型の使用箇所や、関数のアドレスを渡す
`&parse` のような使い方も調べるための検索で、`c` は関数同士の呼び出し関係を調べるための検索。
`d` は注目している関数そのもの、`e` はその関数が処理を委譲する関数を探す。

LSP で上の例を試すときは、`void parse()` の `parse` にカーソルを置いて実行する。
`d` / `u` は入力された名前をそのまま確定する。`c` は LSP 管理外や `C-u` 付きでは `u` と同じ参照検索になり、
`e` は eglot 管理下で対応サーバー（clangd 20 以降）が必要。

### 検索の操作

`C-t d` / `C-t u` / `C-t v` / `C-t f` は 2 段階で検索する。

1. ミニバッファで名前を補完する。カーソル位置のシンボル名・ファイル名が初期入力になり、GNU Global の候補を
   Orderless（途中一致、スペース区切りの複数語）で絞り込める。`C-n` / `C-p` で候補移動、`TAB` で入力欄へ挿入、`RET` で確定。
   候補に無い名前や正規表現を使うときは `M-RET`（端末では `ESC RET`）で入力そのものを確定する。
   `C-t f` で入力がファイル候補と一致した場合は、`+` や `[` もファイル名の一部としてパス全体を検索する。
2. 検索結果から移動先を選ぶ。結果が 1 件でも自動では移動せず、`RET` で確定する。複数件のときはプレビューが付く。

定義・参照（`C-t d` / `C-t u`）は、eglot 管理下でカーソル位置の名前をそのまま確定したときだけ LSP で検索する。
名前を変えたとき、LSP で見つからないときや通信エラーが返ったとき、eglot 管理外のバッファでは GNU Global で検索する。
LSP と GNU Global の両方で検索に失敗した場合は、最初の LSP エラーを表示する。`C-g` ならそのまま中断する。
`C-u C-t d` / `C-u C-t u` は常に GNU Global で検索する。`C-t v` / `C-t f` は常に GNU Global を使う。
索引作成中などに `C-t C-u` で現在のシンボル位置しか返らない場合、ローカルでは GNU Global の定義も照合する。
定義が同じファイルの同じ行に1件だけあれば、元の候補を先頭に残し、他の行の参照に `[GNU Global]` を付けて表示する。
複数の結果が返っても参照が揃っていない場合は、更新済みの GTAGS があれば `C-u C-t C-u` で探せる。
GNU Global は名前で検索するため、同名の別シンボルも含み得る。

名前の候補（GNU Global に登録された全ての名前）は、検索の種類と GTAGS ごとにキャッシュする。
一覧の取得は Emacs を起動するたび・種類ごとの初回だけで、キャッシュに保持されている間はタグファイル（GTAGS / GRTAGS / GPATH）が
更新されるまで取り直さない。保持数を超えると最も古く使った一覧から捨て、次に使うときに取り直す。保存時の自動更新や `M-x update-gtags` の後は、次の検索で取り直す。

- 保持する一覧の数は `my/gtags-candidates-cache-size`（既定 2、`0` でキャッシュしない）。
  名前が十数万ある大規模プロジェクトでは、2 件で数十 MB のメモリを使う。
- 環境変数 `GTAGSLIBPATH` を設定しているとき（候補がほかの GTAGS にも依存する）と、リモートのファイルではキャッシュしない。
- GNU Global のタグ補完（段 3 や、eglot が候補を返さない位置での補完）も `C-t d` と同じ一覧を使う。
  ただし `ggtags-process-environment` を設定したプロジェクトでは ggtags 本来の補完のままとなり、この高速化は効かない。
- 初回の一覧の取得と、一覧からの絞り込み（大規模プロジェクトでは 1 打鍵あたり数十 ms）の時間は残る。

## コードリーディング補助

### 呼び出し階層・型階層・ヘッダ/ソース切替・横断シンボル検索

eglot 管理下では clangd に問い合わせる。`C-t c` / `C-t e` / `C-t t` / `C-t s` の結果は `C-t d` と同じ選択 UI に出し、
1 件でも自動では移動しない。`C-t o` は `#include` 行でも対のファイルを直接開く。どのキーも移動前の位置へ `C-t p` で戻れる。

| キー | eglot 管理下 | eglot 管理外 |
|---|---|---|
| `C-t c` 関数の呼び出し元 | 呼び出す関数名付きで、呼び出し箇所ごとに 1 件 | `C-t u` と同じ参照検索 |
| `C-t e` 関数の呼び出し先 | 呼び出している関数の定義へ移動（clangd 20 以降） | エラー |
| `C-t t` 型階層 | 直接の基底クラス `[基底]` と派生クラス `[派生]` を一覧 | エラー |
| `C-t o` ヘッダ/ソース | clangd が判定した対のファイル（`src/` と `include/` のような別ディレクトリの対も見つかる）。無ければ `ff-find-other-file` | `ff-find-other-file`（新規ファイルは作らない） |
| `C-t s` シンボル検索 | 名前のあいまい一致 | GTAGS があれば GNU Global の正規表現でソースの全行を検索（コメント・文字列も対象）。無ければエラー |

- `C-u` を付けると、eglot 管理下でも `C-t c` は GNU Global での参照検索、`C-t o` は `ff-find-other-file` を使う。
- 階層は直接つながる 1 階層だけを表示する。さらに辿るときは移動先で同じキーをもう一度押す。
  `C-t c` の移動先は呼び出し箇所なので、呼び出し元の関数名へカーソルを移してから押す。

### 関数単位の折りたたみと一覧

ts モードでは `<f9>` でカーソル位置の関数を折りたたみ、`C-u <f9>` でバッファ全体を切り替える。
`M-g o` で関数定義の一覧からプレビュー付きでジャンプする。cc-mode では `<f9>` は `<f5>` と同じブロックの折りたたみになり、
`M-g o` の一覧は関数単位にならない。

### inlay hints

inlay hints は、コードに書かれていない引数名や、`auto` から推論された型を横に表示するヒント。
`set_enabled(true)` の `true` が何を指定するのかを読む助けになる。ソース自体には書き込まない。
`C-t l` または `C-t C-l` で現在のバッファだけ ON / OFF する。既定は OFF。eglot 管理下のみ。

### header-line のパス表示

C/C++ の各ウィンドウ上端（header-line）に、プロジェクト内のファイルの場所と、カーソル位置が属する名前空間・クラス・メソッド
（`namespace > Class > method`）を表示する。長いファイルで「今どのクラスの関数を読んでいるか」を確認できる。
パスは eglot 管理下で最も正確になる。表示は文字だけなので、端末でもそのまま使える。
eglot 管理下では、入力を再開すると更新を中断して直前のパスを表示したまま次の停止で更新する
（0 件の結果と入力が重なった場合も直前のパスを保持する）。
