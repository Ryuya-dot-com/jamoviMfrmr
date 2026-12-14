# jamoviMfrmr

作文やスピーキングの採点票から、評価者の厳しさ、受験者の能力、課題や観点の難しさを推定する jamovi モジュールです。課題数と評価者数を変えたときの信頼性も比較できます。日本語と英語に対応しています。

[多相ラッシュモデルと一般化可能性理論の JASP 版 0.2.0](https://github.com/Ryuya-dot-com/jaspMfrmr/tree/v0.2.0) の分析、翻訳、教材を基に、jamovi 用の入力画面、結果表、図、得点列を実装しました。計算には [mfrmr 0.4.3](https://github.com/Ryuya-dot-com/mfrmr) を使います。

## 導入と最初の分析

[試用版 0.1.0](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/tag/v0.1.0) は jamovi 2.7.41 で確認しています。お使いの環境に合わせて、[Windows x64 用](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/download/v0.1.0/jamoviMfrmr_0.1.0-Windows-x64.jmo) または [Apple Silicon Mac 用](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/download/v0.1.0/jamoviMfrmr_0.1.0-macOS-arm64.jmo) の `.jmo` ファイルをダウンロードしてください。推定用のパッケージは同梱しているため、通常の R 環境にパッケージを追加する必要はありません。

1. jamovi の「分析」タブ右端で「＋ モジュール」→「モジュール管理」→「外部モジュール」を開きます。
2. 中央の大きな上向き矢印を押して、このモジュールの `.jmo` ファイルを選びます。
3. 左上の「ファイル」→「開く」→「データライブラリ」→「jamoviMfrmr」から作例を開きます。結果をクリックすると分析の設定を変更できます。
4. 自分の採点票を使う場合は CSV などを開き、「分析」→「MFRM」から分析を選びます。分析設定と結果は jamovi 形式（`.omv`）で保存できます。JASP の保存ファイルを直接読み込む機能はありません。

| 作例 | 確認できること |
|---|---|
| [評価者の厳しさの比較](data/rubric-comparisons.omv) | R01 と、R02・R03 の平均との差を推定します。両班が採点した受験者は5人、同じ答案は2件です。差は 1.248 ロジットで、95%区間は −0.150 から 2.645 です。区間がゼロを含むため、どちらが厳しいかは確定できません。 |
| [個人の能力推定値と調整平均](data/rubric-jml.omv) | 通常 JML の能力推定値と、各ファセットの平均位置での期待評点 Fair(M) が元の採点票の末尾に入ります。同じ受験者の行には同じ得点が入ります。 |
| [観点を固定した採点計画](data/rubric-planning.omv) | 1課題を2人が採点する案と、2課題を1人が採点する案を比べます。例のデータでは、相対評価の G はともに 0.788、絶対評価の Φ は順に 0.597、0.552 です。 |

## 多相ラッシュモデル

[作文の横持ち採点票](inst/examples/rubric-wide.csv) と [同じ評定の縦持ち採点票](inst/examples/rubric-long.csv) で、次のように列を割り当てます。どちらも受験者6人、答案12件、評価者3人です。45評定のうち欠測1件を除く44件を使用します。

| 画面の項目 | 横持ち | 縦持ち |
|---|---|---|
| 採点票の形式 | 観点ごとに1列 | 評点が1列 |
| 受験者 ID | Person | Person |
| 評価者 ID | Rater | Rater |
| 答案・録音 ID | EssayID | EssayID |
| 他のファセット（課題など） | Task | Task |
| 観点 ID（ロング形式） | 空欄 | Criterion |
| 評点（ロング形式） | 空欄 | Score |
| 観点別評点（ワイド形式） | Content、Organization、Language の3列 | 空欄 |

作文例の評点範囲は 0～3 です。対象のルーブリックで使える最小値・最大値が決まっていれば、採点票に出現しなかった段階も含めて指定します。「モデル推定前に採点割当のみ点検」を選ぶと、推定せずに欠測や採点の重なりを調べられます。[スピーキングの採点票](inst/examples/speaking-wide.csv) も用意しています。

- **測定モデル**　共通閾値の RSM と観点別閾値の PCM には MML と通常 JML を使えます。閾値と識別力を観点別に推定する GMFRM には MML を使います。縦持ちで観点別モデルを使う場合は、観点列を「観点 ID」に割り当てます。
- **得点と比較**　MML の EAP または JML の能力推定値と Fair(M) をデータ列に保存できます。通常 JML で全評点が最低または最高の受験者は、能力を固定している場合を除き、有限の能力推定値が得られません。モデルが推論を保留した場合は、理由を結果欄で確認してください。
- **診断**　評価者・採点班の差、同一答案の評点、カテゴリ使用、適合度、評価者と観点の交互作用、残差の主成分分析、Wright マップ、カテゴリ確率曲線と測定精度を確認できます。

## G-Study と D-Study

[採点計画の比較用データ](inst/examples/rubric-planning.csv) では、受験者に Person、評価者に Rater、課題に Task、観点別評点に Content、Organization、Language を割り当てます。課題ごとに別の評価者集団を使う場合は、課題内に評価者が入れ子になる計画を選びます。

観点を固定した合成得点について、すべての観点と必要な ID が揃う採点機会を使って分散成分を求めます。観点の重みは入力した値をそのまま使います。加重平均にする場合は合計を1にします。課題数と評価者数を変えたときの G、Φ、測定の標準誤差を比較できます。Φ は合格確率を表す値ではありません。

## 評価者 ID と表の入力

採点班の欄では複数の ID を半角カンマで区切ります。表を指定する欄では先頭に見出しを置き、列を半角カンマ、行を半角セミコロンで区切ります。これらの区切り文字を含む ID は、入力前に別の符号に置き換えてください。jamovi の行の重み付けには対応していません。

| 目的 | 作文例の入力値 |
|---|---|
| 評価者・採点班の厳しさを比較（A − B） | A に `R01`、B に `R02,R03` |
| 個人の能力値を固定（通常 JML の RSM・PCM） | `Facet,Level,Anchor;Person,P02,-0.5;Person,P04,1` |
| 全員に共通の採点計画で期待評点を算出 | `Rater,Task,Criterion,Weight;R01,Essay A,Content,1;R02,Essay B,Language,3` |
| 採点計画の比較で観点の重みを指定 | `Criterion,Weight;Content,0.5;Organization,0.3;Language,0.2` |

## 開発と検証

両 OS で jamovi 2.7.41、同梱の R 4.5.0、Node.js、[jamovi 公式コンパイラ](https://github.com/jamovi/jamovi-compiler/tree/0f554f58fd32bb5fd817306ba139d0f6edd9e697) を使います。コンパイラのディレクトリで `npm ci` を実行しておきます。

ビルドには [mfrmr 0.4.3 の固定ソース](https://ryuya-dot-com.r-universe.dev/src/contrib/sha256-2dc3b49d7c0ad117e0a933e6d0e2a27253059378d344bd89011a5bcb71d88e04) と [lpSolve 5.6.23 のソース](https://cran.r-project.org/src/contrib/lpSolve_5.6.23.tar.gz) を使います。以下はリポジトリの先頭で実行します。

### Windows x64

[Windows 用スクリプト](tools/build-windows.py) には Python 3、Rtools45、開発用の R 4.5.1 の `include` と cpp11 0.5.5 が必要です。`--jamovi` に `bin`、`Frameworks`、`Resources` のあるフォルダーを指定します。パスは手元の配置に合わせてください。

```powershell
python tools/build-windows.py mfrmr_0.4.3.tar.gz lpSolve_5.6.23.tar.gz jamoviMfrmr_0.1.0-Windows-x64.jmo `
  --jamovi 'C:\jamovi' --jmc 'C:\jamovi-compiler\index.js' `
  --include 'C:\Program Files\R\R-4.5.1\include' --cpp11 "$env:LOCALAPPDATA\R\win-library\4.5\cpp11"
```

Windows では標準の `-O2` で R の回帰テストに通っても、jamovi の分析エンジンがスタック容量を超えて終了する例があります。スクリプトは一時ディレクトリで C++ に `-Os` を指定します。作成後は jamovi で同梱の3例を開き、設定を変えて再計算も確認してください。

### Apple Silicon Mac

[Mac 用スクリプト](tools/build-macos.sh) には Xcode Command Line Tools と Rscript から参照できる cpp11 0.5.4 以上が必要です。コンパイラを jmc という名前で実行できないときは、環境変数 `JMC` にコンパイラの `index.js` の絶対パスを指定します。

```sh
tools/build-macos.sh mfrmr_0.4.3.tar.gz lpSolve_5.6.23.tar.gz jamoviMfrmr.jmo
```

両スクリプトは2つのソースの SHA-256 と動的リンク先を確認し、生成したモジュールを展開して[回帰テスト](tests/regression.R)を実行します。画面・分析定義の変更は `jamovi/` 以下の YAML と翻訳原稿に行います。`R/*.h.R`、`R/00jmv.R`、`inst/i18n/ja.json` はコンパイラが生成します。

## ライセンス

[GNU GPL 第2版以降](LICENSE)。分析・翻訳・教材は Ryuya Komuro による JASP 版を基にしています。
