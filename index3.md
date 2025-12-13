この記事は [FOLIO Advent Calendar 2025](https://adventar.org/calendars/11591) - Adventar 12 日目です。

昨日は tabe さんの記事でした。

[自分の思考に合わせて設定した開発環境の紹介 in 2025](https://zenn.dev/folio_sec/articles/f8135d63595846?redirected=1)


社内で「serena MCP for scala ハンズオン」を実施したので、その時の記事をアドベントカレンダーのために加筆修正して共有します。

前半はうんちくを話しているだけなので、ハンズオンの内容だけ見たい人は後半まで飛ばしてください。

---

## LLM（Large Language Model）とは

- 自然言語処理に特化した生成 AI
- 多数のパラメータを持つニューラルネットワークで構成されるコンピュータ大規模言語モデル
- 代表的なもの: ChatGPT, Gemini, Claude, Claude Code など

---

## MCP（Model Context Protocol）とは

<https://modelcontextprotocol.io/docs/getting-started/intro>

- AI モデルが外部ツールやサービスとインタラクションするための標準規格
- クライアント / サーバ構成で、JSON-RPC や SSE を用いてツールやデータにアクセスできる
- MCP アーキテクチャは 3 つのコンポーネントで構成されている

### MCP ホスト

- 1 つまたは複数の MCP クライアントを調整および管理する AI アプリケーション  
  例: Claude Code, Codex, Cursor, Gemini, DeepSeek など

### MCP クライアント

- MCP サーバへの接続を維持し、MCP ホストが使用するために MCP サーバからコンテキストを取得するコンポーネント

### MCP サーバ

- MCP クライアントにコンテキストを提供するプログラム
- 例: SequentialThinking MCP、Rovo MCP、Figma MCP など
- MCP サーバは **Prompts / Resources / Tools** の 3 つの要素で構成されている

#### Prompts

- CLI 内でスラッシュコマンド、メニューオプションなどのインタラクティブなコマンドを提供する

#### Resources

- コンテキストデータを提供する
- いわゆるプロンプトエンジニアリングでの Prompt を MCP の単位で提供する

#### Tools

- LLM に公開するアクションを実行する関数を提供する

---

## LSP（Language Server Protocol）とは

エディタ/IDE と言語サーバの間で、補完・定義ジャンプ・リファレンス検索などの言語機能をやり取りするためのプロトコル。

- 仕様: <https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/>
- 概観（この記事がとてもわかりやすかったです）: <https://zenn.dev/mtshiba/books/language_server_protocol/viewer/03_basics#fnref-103c-3>

scala なら Metals が scala の LSP になる。  
今回は **Serena が LSP client**, **Metals が LSP server** となる。

---

## Serena とは

<https://github.com/oraios/serena>

- セマンティック検索および編集機能を提供する強力なコーディングエージェントツールキット
- LSP を利用したコード検索/編集機能を持つ
- 単に LSP を利用するのではなく symbol の検索結果をキャッシュしたり指示を保存したりすることで **大幅な token 削減** が行える。また、副次的効果として LLM の思考が賢くなる
- Cursor や Windsurf が VS Code を fork してやりたかったことを、Serena は MCP として実現している

---

## serena の tool

### 主要なもの（ユーザーが直接知っておくと良いもの）

- `activate_project`  
  プロジェクト名またはパスに基づいてプロジェクトをアクティブ化する
- `onboarding`  
  オンボーディングを実行する（プロジェクトの構造と重要なタスク（テストやビルドなど）を特定する）
- `summarize_changes`  
  コードベースに加えられた変更を要約するための手順を示す
- `write_memory`  
  名前付きメモリ（将来の参照用）を Serena のプロジェクト固有のメモリストアに書き込む

### 全体（tool 一覧）

<details>
<summary>詳細</summary>
- `activate_project`  
  プロジェクト名またはパスに基づいてプロジェクトをアクティブ化する
- `check_onboarding_performed`  
  プロジェクトのオンボーディングがすでに実行されているかどうかを確認する
- `create_text_file`  
  プロジェクトディレクトリにファイルを作成/上書きする
- `delete_lines`  
  ファイル内の行の範囲を削除する
- `delete_memory`  
  Serena のプロジェクト固有のメモリストアからメモリを削除する
- `execute_shell_command`  
  シェルコマンドを実行する
- `find_file`  
  指定された相対パス内のファイルを検索する
- `find_referencing_symbols`  
  指定された場所にあるシンボルを参照するシンボルを検索する（オプションでタイプ別にフィルタリング）
- `find_symbol`  
  指定された名前/部分文字列を持つ/含むシンボルのグローバル（またはローカル）検索を実行する（オプションでタイプ別にフィルタリング）
- `get_current_config`  
  アクティブで使用可能なプロジェクト、ツール、コンテキスト、モードなど、エージェントの現在の構成を出力する
- `get_symbols_overview`  
  指定されたファイルで定義されている最上位レベルのシンボルの概要を取得する
- `initial_instructions`  
  Serena ツールボックスの使用方法について説明する
- `insert_after_symbol`  
  指定されたシンボルの定義の末尾にコンテンツを挿入する
- `insert_at_line`  
  ファイル内の指定された行にコンテンツを挿入する
- `insert_before_symbol`  
  指定されたシンボルの定義の先頭の前にコンテンツを挿入する
- `jet_brains_find_referencing_symbols`  
  指定されたシンボルを参照するシンボルを検索する
- `jet_brains_find_symbol`  
  指定された名前/部分文字列を持つ/含むシンボルのグローバル（またはローカル）検索を実行する（オプションでタイプ別にフィルタリング）
- `jet_brains_get_symbols_overview`  
  指定されたファイル内のトップレベルシンボルの概要を取得する
- `list_dir`  
  指定されたディレクトリ内のファイルとディレクトリを一覧表示する（オプションで再帰）
- `list_memories`  
  Serena のプロジェクト固有のメモリストア内のメモリを一覧表示する
- `onboarding`  
  オンボーディングを実行する（プロジェクトの構造と重要なタスク（テストやビルドなど）を特定する）
- `prepare_for_new_conversation`  
  新しい会話を準備するための手順を示す（必要なコンテキストを続行するため）
- `read_file`  
  プロジェクトディレクトリ内のファイルを読み取る
- `read_memory`  
  Serena のプロジェクト固有のメモリストアから指定された名前のメモリを読み取る
- `remove_project`  
  Serena 構成からプロジェクトを削除する
- `rename_symbol`  
  言語サーバーのリファクタリング機能を使用して、コードベース全体でシンボルの名前を変更する
- `replace_lines`  
  ファイル内の一定範囲の行を新しい内容に置き換える
- `replace_regex`  
  正規表現を使用してファイル内の内容を置き換える
- `replace_symbol_body`  
  シンボルの完全な定義を置き換える
- `restart_language_server`  
  言語サーバーを再起動する（Serena を経由しない編集が行われた場合に必要になることがある）
- `search_for_pattern`  
  プロジェクト内のパターンの検索を実行する
- `summarize_changes`  
  コードベースに加えられた変更を要約するための手順を示す
- `switch_modes`  
  モード名のリストを提供してモードをアクティブにする
- `think_about_collected_information`  
  収集した情報の完全性を熟考するための思考ツール
- `think_about_task_adherence`  
  エージェントが現在のタスクを順調に進めているかどうかを判断するための思考ツール
- `think_about_whether_you_are_done`  
  タスクが本当に完了したかどうかを判断するための思考ツール
- `write_memory`  
  名前付きメモリ（将来の参照用）を Serena のプロジェクト固有のメモリストアに書き込む
</details>

---

## serena の template

色々存在するが、これが一番有効に作用していると推察される。

<https://github.com/oraios/serena/blob/main/src/serena/resources/config/modes/editing.yml>

（一部抜粋）

- 「Use symbolic editing tools whenever possible for precise code modifications.」  
  → 正確なコード変更をするには、可能な限りシンボリック編集ツールを使用してください
- 「If no editing task has yet been provided, wait for the user to provide one.」  
  → 編集タスクがまだ提供されていない場合は、ユーザーが提供してくれるまで待機してください

他にも、正規表現での置換をするときの具体的な戦略などが記載されている。

---

## serena の利用がマッチするユースケース

- 既存実装の仕様理解
- 新規実装/実装修正

逆に、次のようなものにはあまり向いていないように推察される。（serena の旨みが活きない）

- コードレビュー

---

## Serena ハンズオン

前提: kiro-cli が利用できる環境であること。

### 依存関係の install

```bash
$ brew tap sdkman/tap
$ brew install ghq uv coursier sdkman-cli

$ sdk install java 11.0.28-amzn
$ sdk use java 11.0.28-amzn
$ coursier setup  # install sbt and scala
```

### ハンズオンのゴール

- お手持ちの LLM に serena MCP を設定して利用できること
- serena MCP の有効な使い方を理解すること

### ハンズオンの概要

- LLM に serena MCP の設定を追加する
- scala を利用している repository に対して serena を利用できるように設定する
- 実際に serena MCP で scala を利用している repository に対して symbol 検索を行う

---

## 1. kiro-cli と serena の設定

※ 社内でのハンズオンは 2025/11/21 に実施したのですが、直前に amazonq => kiro に変わっていて、気が付かずハンズオンを実施したら amazonq が install できないという問題に出くわしました。
[Amazon Q Developer の IDE プラグインから Kiro に乗り換える準備](https://aws.amazon.com/jp/blogs/news/kiroweeeeeeek-in-japan-day-2-q-dev-ide-to-kiro/)

### 1.1 serena repository を clone

```bash
$ brew install uv

$ ghq get https://github.com/oraios/serena.git
```

### 1.2 kiro-cli に serena 用の agent を作成

~~amazonq の導入方法:~~

kiro-cliの導入方法: <https://aws.amazon.com/jp/blogs/news/introducing-kiro-cli/>

```bash
$ kiro-cli agent create --name serena-agent
```

### 1.3 kiro-cli の MCP に serena を登録

※ repository を clone せずに `uvx` で常に master を利用する方法もありますが、現状　release TAG などで stable なバージョンがわからないので、現状のような固定の commit を利用する形で良いと思います。

※ serena の起動には最大 17 秒ほどかかるので、kiro-cli デフォルトの `timeout = 12秒` の設定だと起動せずエラーになる場合があるため、`timeout` は長めに設定している。

```bash
$ kiro-cli mcp add --agent serena-agent --timeout 20000 --name serena --command uv --args "[\"run\", \"--directory\", \"/Users/$USER/ghq/github.com/oraios/serena\", \"serena\", \"start-mcp-server\", \"--context\", \"agent\"]"
✓ Added MCP server 'serena' to agent serena-agent
```

`serena-agent.json` の編集

```bash
$ vim ~/.kiro/agents/serena-agent.json
```

```json
{
  "mcpServers": {
    "serena": {
      "type": "stdio",
      "url": "",
      "headers": {},
      "command": "uv",
      "args": [
        "run",
        "--directory",
        "/Users/xxxx/ghq/github.com/oraios/serena",
        "serena",
        "start-mcp-server",
        "--context",
        "agent"
      ],
      "env": {
        "timeout": 120000
      },
      "disabled": false
    }
  }
}
```

### 1.4 kiro-cli の agent の設定

- `allowedTools` key の value を  `["*"]` → `["@serena"]` に変更する
  - kiro-cli のデフォルトの tool を無効化して、serena の機能だけ利用する

---

## 2. serena の動作設定

参考:  
<https://github.com/oraios/serena/blob/main/docs/03-special-guides/scala_setup_guide_for_serena.md>

### 2.1 coursier を install する

```bash
$ brew install coursier
```

### 2.2 serena MCP を利用する scala repository を clone して移動する

```bash
$ brew tap sdkman/tap
$ brew install sdkman-cli
$ sdk install java 11.0.28-amzn
$ sdk use java 11.0.28-amzn
$ coursier setup  # install sbt and scala
```

```bash
$ ghq get git@github.com:YuMuuu/fastcsv4s3.git # ※社内のハンズオンでは実際にプロダクトで利用しているrepositoryを利用したが、外部公開できないため、筆者が昔作成した repository を代わりに利用する。コード量が少なくオンボーディングが物足りないので、コード量が多い repository を指定して試すことをおすすめする
$ cd /Users/$USER/ghq/github.com/YuMuuu/fastcsv4s3
```



### 2.3 `plugins.sbt` に sbt-bloop を追加する

```scala
// project/plugins.sbt
addSbtPlugin("ch.epfl.scala" % "sbt-bloop" % "2.0.16")
```

### 2.4 bloop install を行う

```bash
$ sbt -Dbloop.export-jar-classifiers=sources bloopInstall
```

### 2.5 compile する

```bash
$ sbt compile
```

### 2.6 kiro-cli を起動する

```bash
$ kiro-cli --agent serena-agent
```

実行した際に、ブラウザで serena の dashboard が開けば正しく MCP が登録できている。

### 2.7 project をアクティベートする

（activate project の画像略）

```bash
# kiro-cli 内で実行
$ execute serena.activate_project /Users/xxxx/ghq/github.com/YuMuuu/fastcsv4s3
```

### 2.8 project のオンボーディングを実施する

```bash
# kiro-cli 内で実行
$ execute serena.onboarding fastcsv4s3
```

いくつか tool の使用を許可していくと、最終的に `project_overview.md` を含むいくつかの project の概要が作成される。  

### 2.9 serena で symbol アクセス/検索ができるか確認してみよう！

例として `CsvRecordDecoder` の `decodeElems` 関数を呼び出している箇所を取得してみる。

- 使用 tool: `serena.find_referencing_symbols`
  - `namepath: fastcsv4s3.fastCsvDecoderInstance/CsvRecordDecoder/decodeElems`
  - `relative_path: core/src/main/scala/fastcsv4s3/fastCsvDecoderInstance/CsvRecordDecoder.scala`

```bash
execute serena.find_referencing_symbols "name_path": "fastcsv4s3.fastCsvDecoderInstance/CsvRecordDecoder/decodeElems", "relative_path": "core/src/main/scala/fastcsv4s3/fastCsvDecoderInstance/CsvRecordDecoder.scala"
```

これにより、

- 同一ファイル内の25行目、31行目で利用されていること
- 利用箇所のシグネチャ

などが取得できる。

> LSP 経由で symbol 検索しているので token の利用量が少ない  
> （serena 無しで kiro-cli の LLM をそのまま利用した場合、
> それっぽいファイルを全部 `cat` して `read_file` するのを見つけるまで繰り返すため token の使用量が多くなる。  
> token の使用量が多くなるということはコンテキストが大きくなって LLM の性能が落ちる


### 2.10 チケットを実装してみよう！

#### 2.10.1 実際のチケットを実装してみよう

※公開用の記事では記載できないが、社内で実施したハンズオンでは、Rovo MCP を追加して知見がない別チームの reposiotry と別チームのチケットを指定し、ある程度の精度の成果物ができることを確認した。

---

## 3. Q&A

※ 事前に質問の対応のためにこの項目を作成したが、実際に質問されることはなかった。

### metals MCP を直接使えば良いのでは？

※ metals MCP は scala の LSP の MCP。 v1.5.3 で導入された。

- overview や symbol のキャッシュ機能などがあるので現時点では、**serena 経由で使うほうが有用**
  - ※と記事執筆時点では思ったが serena MCP の symbol のキャッシュ機能相当のことは semanticdb を利用しているで metals MCP でも同等の事ができるので優位性はないかも
- 将来的にどうなるのかは（成長の早い業界なので）不明

### tool 名がわかりにくい

- 日本語で 
 「アクティベートして」「オンボーディングして」「〜という調査をおこなって」「〜のナレッジを元に実装をして」  
  などでも指示できる
- 今回は（ハンズオンで想定外の動作をしないように）厳密に tool 名や argument を指定している
- （日本語指示の画像略）
- memory の抜粋（画像略）

### 既存の問題点/デメリットは？
- LSP 未対応の言語には対応できない
  - 例えば(LSP 未実装の)自作言語やとんでも無く古い言語は serena で対応できない
- serena の機能として `overview`, `write_memory` などの平文で repository の情報や実施タスクについて保存する機能がある
  - この機能が他の SequentialThinking MCP やそれに類似したものと競合してしまい、やりたいことがあべこべになることがある
  - この辺りの連携をうまくすると、他の MCP との連携や、現時点で相性が微妙な LLM への対応などが可能になって serena の有用性がより向上すると推察される
- 指示するタスクによっては symbol 検索をうまく利用できないことがある
  - symbol 検索が利用できないと serena MCP を利用する大きなモチベーションの 1 つの利用 token 削減が望めないので旨みがなくなる
  - これは「人間が IDE の補完を利用しながらコードを書く」みたいな行動そのものをまだエミュレートできていないのが原因だと推察される
  - serene MCP に LSP の `Completion` や `InlayHints`、 `Hover` API に対応する tool が存在しないので、その機能を追加して tool に対応した専用の template を作成すればより内部的に LSP を利用した動作をすると考えられる（時間があったら試してみます）
- （scala の話に限定すると）Metals 側の LSP 対応が完璧ではなく、symbol 検索で一部検索対象にならないものがある  
  例えば`case class` の field など 
  それらは Metals 側が対応するまでは利用できない
  - 2025/12/11 追記: metals v 1.8.4 で対応した　[improvement: Include constructor params in document symbol #7953](https://github.com/scalameta/metals/pull/7953)


### serena MCP の設定を削除したい

```bash
$ kiro-cli mcp remove --name serena

✓ Removed MCP server 'serena' from global config (path ...
```

---

## Reference

- <https://modelcontextprotocol.io/specification/2025-06-18>
- <https://scalameta.org/metals/>
- <https://zenn.dev/mtshiba/books/language_server_protocol/viewer/02_introduction>
- <https://github.com/oraios/serena>
- <https://learn.microsoft.com/ja-jp/visualstudio/extensibility/language-server-protocol?view=vs-2022>
