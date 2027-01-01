# あめつち · Ametsuchi

[English](README.md) · [公式ページ](https://m-simplifier.github.io/ametsuchi/) · [港町を開く](https://m-simplifier.github.io/ametsuchi/harbour.html) · [Windows x64 版](https://github.com/M-simplifier/ametsuchi/releases/latest/download/Ametsuchi-Windows-x64.zip)

列車が路地を横切る一秒だけ、遠くに灯台が見える。その一瞬を残したまま、通りを別の場所へ移せるだろうか。移した先でも、荷車は軒下を通れるだろうか。

あめつちは、Masaya’s Studio の世界制作ツールです。純粋な Haskell の関数や JSON で世界を記述します。世界を歩いたら何が見えるかを調べる。見せたい景色から、どんな世界を作ればいいかを探す。その両方を、同じ制作データで行えます。

![HGIO で描いた日没の港町](https://m-simplifier.github.io/ametsuchi/harbour-vulkan-dusk.png)

## 0.3.2 で渡し船の速さを測る

船が隣の地図に入ると、位置を示す数字が半秒で 1023.5 から −5.5 に変わりました。船の速さは秒速何メートルでしょう。`Ametsuchi.Atlas.Seam` で船と乗客を同じ地図にそろえ、`Ametsuchi.Surface.Ride` で足元の波の高さを追います。[Haskell の作例](examples/Ferry.hs) · [座標の変換と波への接地](docs/ferry.md)

## 0.3.1 で門を通れるか調べる

門の中央を通れる旅人が、進路を60 cmずらすとアーチに頭をぶつけます。`Ametsuchi.Volume` は、建物を描く形から、移動中に初めて触れる時刻と面の向き、すでに壁に埋まっていた場合の退避候補を求めます。[Haskell の作例](examples/Doorway.hs) · [移動と復帰の判定](docs/volume.md)

## 0.3 で門と木を作る

[海風の回廊を開く](https://m-simplifier.github.io/ametsuchi/arcade.html)。アーチを4分割から64分割にして、壁と縁のつなぎ目を見比べます。風のない庭で育った木を岬へ移すと、幹と梢はどう変わるでしょう。Windows 版は `arcade.html` を開くと手元で試せます。

Haskell の [Masonry](examples/Arcade.hs) は門、窓枠、ガラス、縁石を三角形から組み立てます。[Botany](examples/Grove.hs) は枝の太さと葉のまとまり、草花の位置を決めます。両方ともライブラリ用の追加です。従来の JSON と CLI はそのまま使えます。[寸法と使い方](docs/arcade.md)

## 0.2 で足跡を追う

[中庭の木箱を動かす](https://m-simplifier.github.io/ametsuchi/yard.html)と、箱の上の足跡は一緒に回り、芝生の跡はその場で薄れていきます。Windows 版では `yard.html` をオフラインで開けます。

```powershell
.\ametsuchi.exe trail examples/yard.json examples/footsteps.json examples/yard-moved.json
```

`Ametsuchi.Trail` は面の識別子とその面の上の座標で接点を記録します。`Ametsuchi.Placement` は同じ箱の形から、立てる場所、底の支え、視線の遮りを調べます。既存の世界ファイルと 0.1 の API をそのまま使えます。[いかだの作例](examples/MovingDeck.hs) · [踏み跡と回復の計算](docs/trails.md)

## 夕暮れの港町に手を入れる

[Windows 版](https://github.com/M-simplifier/ametsuchi/releases/latest) を展開して **harbour.html** を開きます。宿屋の窓を一枚選び、色を変えて編集 JSON を保存してください。ファイルに `edits.json` と名前をつけ、展開したフォルダーに置きます。その場所で PowerShell を開きます。

```powershell
.\ametsuchi.exe inspect examples/harbour.json inn/front/0/left/glass
.\ametsuchi.exe apply examples/harbour.json edits.json my-town.json
.\ametsuchi.exe review examples/harbour.json compare.html my-town.json
```

`compare.html` を開くと、カメラを動かさずに二つの版を見比べられます。監督が気になった窓にメモを残すと、担当者はその位置、その視点、その版から制作を続けられます。[ブラウザーでの操作](docs/review.md) · [CLI](docs/cli.md) · [AI からの操作](docs/mcp.md)

## 灯台の見える一秒から街を作る

```powershell
.\ametsuchi.exe solve
.\ametsuchi.exe baseline old.json
.\ametsuchi.exe witness 0 moved.json
.\ametsuchi.exe review old.json street.html moved.json
.\ametsuchi.exe trace old.json examples/trace.json
.\ametsuchi.exe search old.json examples/search.json
```

`solve` は路地の位置と幅と軒の張り出しを変えた104案を、平面の幾何モデルで調べます。灯台が見える時間を守る案が3つ。荷車が通れるものは、そのうち1つです。`trace` と `search` は、立体になった建物に対して指定した時刻ごとの視線を調べます。壁に厚みがあり、観測する時刻も離れているため、結果には違いが出ます。[条件を変えて試す](docs/experience.md)

## Haskell で使う

GHC 9.6 以降の対応版と Cabal を用意し、リポジトリ直下で実行します。本体は GHC 同梱のパッケージだけでビルドできます。Windows のツールチェーンが日本語のパスを扱えない場合、半角英数字の短い場所でビルドしてください。

```sh
cabal build all --offline
cabal test all --offline
cabal run ametsuchi --offline -- review examples/harbour.json harbour.html
```

- [家と街路の生成](docs/generator.md)や[部分修正](docs/world.md)から、[夜の展示室で視線を遮る](docs/gallery.md)ところまで。
- [道のりに沿った配置](docs/design.md)、[経路とゲート](docs/route.md)、[地形と動く足場](docs/terrain.md)を組み合わせて、ゲームの土台を作れます。
- [海食洞の地形](docs/landform.md)や[風と水面](docs/field.md)を関数で表し、[体験の条件](docs/observe.md)を作品ごとに定義できます。
- [HGIO 連携](integrations/hgio/)は独立した追加パッケージです。[glTF・OBJ・SVG への出力](docs/export.md)にも対応しています。

0.1 系では、ブラウザーから生成部品を修正できます。構造の変更や生成規則の追加には CLI と Haskell を使います。[JSON](docs/format.md) が記録するのは名前のある場面、生成の指定、親子関係、部分修正です。連続場や作品固有の動作は Haskell 側で扱います。観測結果が成立する範囲は、指定したモデルや標本に限られます。遊んだときの面白さは、実際のゲームで確かめてください。0.x の間は API や形式が変わる場合があります。

## ライセンスと窓口

本体と作例は [MIT](LICENSE) です。Windows 配布版には別の条件が適用される処理系のランタイムと、交換可能な GNU MP が含まれます。[同梱物とソース](docs/windows.md)をご覧ください。ご意見は [Issues](https://github.com/M-simplifier/ametsuchi/issues) で受け付けます。外部からの PR やコードの提供は受け付けていません。[詳しい方針](CONTRIBUTING.md)
