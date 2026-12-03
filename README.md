# generate-game-tables

> **開発中** — このリポジトリは現在開発中です。使い方や出力形式は予告なく変わる可能性があります。

2人非同時ゲームの利得行列を `flextable` で組み、`webshot2` でPNG画像として出力するRスクリプトです。Nash均衡のハイライト付きPNGも出力できます。

## 出力例

既定設定 (`game_settings.json`) で生成したサンプルです。

**通常版**

![利得表 (通常版)](docs/samples/three-strategies_custom.png)

**Nash均衡ハイライト付き**

![利得表 (Nash均衡ハイライト付き)](docs/samples/three-strategies_custom_with_nash.png)

## Nash均衡のハイライトについて

主目的は利得表の画像生成です。Nash均衡は**純粋戦略**に限り、該当セルを表上でハイライトする補助機能です。混合戦略均衡の計算や、複数均衡がある場合の理論的な整理・説明は行いません。

## 文字の利得とNash均衡セルの指定

`payoff_matrix`のセルには、数値のほかに文字も書けます。文字はそのまま表に表示されます (例: 一般形のナッシュ要求ゲーム)。

```json
"payoff_matrix": [
  ["L", "L"], ["L", 5], ["L", "H"],
  [5, "L"],   [5, 5],   [0, 0],
  ["H", "L"], [0, 0],   [0, 0]
]
```

文字を含む利得行列からはNash均衡を計算できません。`calculate_nash`が`true`のときは、ハイライトするセルを`nash_cells`に`[[row, col], ...]` (1始まり) で指定してください。指定がないとエラーで止まります。

```json
"nash_cells": [[1, 3], [2, 2], [3, 1]]
```

`nash_cells`は数値の利得行列でも使えます。その場合は計算せず、指定したセルをハイライトします。ハイライトは`calculate_nash`が`true`のときだけ反映されます (`false`のときは`nash_cells`を無視し、`_with_nash`の画像も作りません)。

`"nash_cells": []`は未指定と同じ扱いにはなりません。文字列の利得行列でも、空の配列ならエラーにならず、ハイライトのない画像になり、標準出力に「No Nash equilibrium exists」と出ます。

## セル注釈

特定の利得セルに `※` マークを付け、表の直下に解説を右寄せで並べられます。`game_settings.json`の`cell_annotations_enabled`を`false`にすると注釈は描画されません (設定内容は残しておいても構いません)。

`cell_annotations`に、注釈1件につき1要素を書きます。

- `text` … 表下に出す説明文 (必須)
- `row`, `col` … 対象セル (1始まり。`row` = 左のプレイヤー、`col` = 上のプレイヤー)
- `cells` … 同じ解説を複数セルに付けるときは`[[row, col], ...]`で指定
- `mark` … 記号の番号 (省略時は自動。解説が1種類だけのときは `※` のみ、2種類以上で `※1`, `※2`, …)

```json
{
  "cell_annotations_enabled": true,
  "cell_annotations": [
    {
      "cells": [[2, 2]],
      "text": "無駄なく、平等に分割"
    },
    {
      "cells": [[3, 1], [1, 3]],
      "text": "無駄はないが、不平等な分割"
    }
  ]
}
```

## セル色

特定の利得セルだけ背景色を変えられます。`game_settings.json`の`cell_colors_enabled`を`true`にし、`cell_colors`に対象セルと色を書きます。行・列はセル注釈と同じく1始まりです。

- `row`, `col` … 対象セル (1始まり。`row` = 左のプレイヤー、`col` = 上のプレイヤー)
- `cells` … 同じ色を複数セルに付けるときは`[[row, col], ...]`で指定
- `color` … 背景色。`"#FFF2CC"`のような16進カラー、または`"lightgray"`のようなRで使える色名

```json
{
  "cell_colors_enabled": true,
  "cell_colors": [
    {
      "cells": [[2, 2]],
      "color": "#FFF2CC"
    },
    {
      "cells": [[3, 1], [1, 3]],
      "color": "#DDEBF7"
    }
  ]
}
```

Nash均衡ハイライトと同じセルに指定した場合は、`cell_colors`の色が優先されます。

## 必要なもの

- R (4.x 系を推奨)
- [webshot2](https://cran.r-project.org/package=webshot2) が利用できる **Chrome / Chromium** (初回実行時や `install_chromium()` の案内に従ってください)

## 依存パッケージ

`flextable`, `webshot2`, `magrittr`, `officer`, `grid`, `gridExtra`, `png`, `jsonlite`

初回実行時はプロンプトに従ってCRANからインストールできます。

## 使い方

リポジトリのルートで:

```sh
Rscript generate_game_tables.R
```

PNGは既定で`output/`に保存されます (`game_settings.json`の`output_dir`で変更できます)。`output/`内のPNGは`.gitignore`対象です。README用のサンプル画像は`docs/samples/`に置きます (再生成したあと、必要ならここへコピーしてください)。

## カスタマイズ

設定は`game_settings.json`だけを編集します。戦略集合・利得行列・プレイヤー表示ラベル・セル注釈・出力先などはこのJSONに集約されています。処理を実行したくない場合は`enabled`を`false`にしてください。

別の設定ファイルを使う場合:

```sh
Rscript generate_game_tables.R --settings-json="path/to/settings.json"
```

## ライセンス

MIT License を [`LICENSE`](LICENSE) に記載しています。
