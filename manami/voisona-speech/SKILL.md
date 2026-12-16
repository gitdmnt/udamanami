---
name: voisona-speech
description: OpenVoiSona で日本語の文章を音声（WAV）に合成し、Discord に提示するときに使う。
---

# OpenVoiSona 音声合成

OpenVoiSona のツールは MCP サーバー `voisona` のツールで、直接は呼べない。`mcp_list`（`server` に `voisona` を指定できる）でツールと引数の定義を確かめ、`mcp_call` の `name` に `voisona__list_voices` または `voisona__synthesize` を、`arguments` に引数のオブジェクトを渡して呼ぶ。

声は基本的に雨衣（voice_id `techno-sp_ja_JP_f850_tts`）を使う。合成の前に `voisona__list_voices` で使えるボイスと、その `id`、`styles`、`default_style_weights` を確認する。雨衣のスタイルは `Normal`、`Happy`、`Angry`、`Sad`、`Sweet` の順に並ぶ。一覧に雨衣がないときは、合成せずにそのことを報告する。

`voisona__synthesize` の `arguments` に `voice_id` と読み上げる `text` を渡す。必要なときだけ次の値を足す。省略した値はサーバーの既定値になる。

- `speed`: 話す速さの倍率。0.2 から 5.0 で、1.0 が標準。
- `pitch`: 声の高さの変化量。セント単位で -600 から 600。
- `intonation`: 抑揚の強さ。0 から 2 で、0 は平坦、1 が標準。
- `volume`: 音量の変化量。dB 単位で -8 から 8。
- `alpha_shift`: 声質（フォルマント）の変化量。-1 から 1。
- `husky`: かすれ具合。-20 から 20。
- `style_weights`: スタイルごとの重みの配列。`voisona__list_voices` の `styles` と同じ順に並べ、合計は 1 に正規化される。雨衣なら `[0, 1, 0, 0, 0]` で `Happy` だけになる。
- `readings`: 文の一部の読みの指定。各要素は `start` と `end`（文字位置、`end` は含まない）、カタカナの `pronunciation`、省略できる `accent`（アクセント核のモーラ位置、0 は平板）を持つ。読み間違いを直すときに使う。

`voisona__synthesize` は work に保存した WAV のファイル名（`voisona-<16進数>.wav`）を返す。このパスを変更せず、最終回答に `![音声](相対パス)` の形式で含める。音声データ自体をツール結果として返さない。接続や合成に失敗したらエラーを報告する。
