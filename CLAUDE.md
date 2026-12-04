[講義資料](https://ayakanakamuraecon.github.io/handout/index.html)で公開している講義資料のファイルです。

## seminar_*.html のデザイン規約

`seminar_*.html`（`seminar_kiso.html` `seminar_r.html` `seminar_tokei.html` 等、Quartoを経由しない手書きHTML＋インラインCSSのページ群）は、`docs/`配下がビルド成果物、ルート直下のファイルが原本。

- 本文（地の文）を運ぶボックスパーツ（`.callout` `.note` `.alert` `.tip` `.compare-box` など）のフォントサイズは、固定pxで個別に小さくせず、`body`（16px）と同じ`font-size:1em`にする。
  - 理由：各ボックスに13.5px〜14.5px等の値が個別にハードコードされ、`body`のデフォルト16pxより小さく見える不具合が複数回発生したため。
  - 一方、キャプション（`.table-caption`）・コード（`.codebox` は15px、`.resultbox pre` も15px、インラインの `code` は`.92em`。2026-11に13px/12pxから拡大。コードは地の文より小さい前提を保ちつつ読みやすさを優先）・ナビ/タグ的UI要素（`.jumpnav a` `.related-nav a` `.toc-return`）は本文ではなくメタ情報/UI要素なので、これまで通り小さめのpxのままでよい。
  - `.table-caption`は、図表の出典・データ識別など**純粋なメタ情報**の表記に限定して使う。図の内容を解説する説明文（グラフの読み方の補足など、実質的に地の文の一部）には使わず、`.fig-note`（`seminar_tokei.html`で導入、`font-size:1em`・色のみ`var(--sub)`）か、プレーンな`<p>`を使う。判断基準：その注釈を読まないと図の意味が追えないなら地の文（`.fig-note`等）、単なる出典表記ならメタ情報（`.table-caption`）（2026-10時点、`seminar_tokei.html`での指摘を機に明文化）。
- `.note-label`（補足・まとめ等のラベル見出し）は、上記のメタ情報/UI要素の例外として、`.tag`等とは異なり本文と同じ`font-size:1em`にする（2026-10時点の方針変更。以前は小さめpxだったが、視認性のためサイズアップした）。新規ページ作成時・既存ページ修正時とも、この1em版で統一する。
  - 例外：`.note`（補足ブロック）は `font-size:.9em`（地の文の90%）。コードブロックが15pxで、その直後に補足が続くことが多く、1emだと補足が大きく見えるため（2026-11試行。`seminar_r.html` `seminar_tokei.html`で適用）。`.note-label` は `.note` 内で `1em` のため、補足本文と同じ0.9em相当になる。
- 新規ページを作る際は、既存の`seminar_*.html`（特に`seminar_kiso.html`のトーン、`seminar_r.html`のパーツ一式：callout/note/tip/alert/codebox/resultbox/compare/steps等）からCSSとコーディング規約をそのまま踏襲する。
- `<head>`には`<meta charset>` → viewportメタタグ → `<link rel="icon" href="favicon.svg" type="image/svg+xml">`（タブアイコン、2026-10-08追加）の順で入れる。`favicon.svg`（ルート直下、`#2e5476`の円＋白い角帽シルエット）を既存ページからコピーする形で踏襲すれば自動的に引き継がれる。なお`labor_*.qmd`/`dataintro_*.qmd`等のQuarto生成ページは`_quarto.yml`の`website.favicon`で全ページに一括適用されるため、個別対応は不要。
- Rコード・練習用データ（`mpg`等）を扱う場合は、`seminar_r.html`の記述と数値・出力を完全に一致させる。

## seminar_tokei.html・seminar_r.html・seminar_bunseki.html の章の書き方

- 章は`.page`直下の`<h2 id="..."><span class="num">NN</span>タイトル</h2>`で区切る。目次・章の切り替え・「前の章／次の章」は末尾のscriptがh2から自動生成するので、手で書かない。「↑ トップに戻る」は置かない。
- 見出しが「もう少し詳しく」で始まる節は、次のh3の直前（次のh3がなければ章の末尾）までを次の形で包む。idが必要な場合はh3に付ける。

```html
  <details class="more">
  <summary><h3>もう少し詳しく：〇〇</h3><span class="more-hint">講義では扱いません・クリックで開く</span></summary>
  ...
  </details>
```
