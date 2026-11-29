---
name: comfyui-image-generation
description: ComfyUI で健全な画像を生成し、Discord に提示するときに使う。
---

# ComfyUI 画像生成

成人向けや露骨な性的画像は生成しない。依頼の内容を確認し、健全な画像のみ扱う。

`get_comfyui_info` でノード定義とモデルの選択肢を調べる。`node` にクラス名を指定するとそのノードに絞れる。ワークフローは ComfyUI の API 形式の JSON オブジェクトで、各ノードの ID をキーとし、値に `class_type` と `inputs` を持つ。画面保存用の形式ではない。

`generate_image` の `workflow` に API 形式の JSON オブジェクトまたは JSON 文字列を渡すと実行できる。モデルや設定はワークフロー内に指定する。結果の `prompt_id` を `get_image` に渡し、`pending` なら同じ ID で再度確認する。画像が複数ある場合は最初の画像を取得する。接続や生成に失敗したらエラーを報告する。送信がタイムアウトした場合も生成が続いている可能性があるため、再実行時は注意する。

再利用するワークフローは `workflow` に `action: save` と `name`、`workflow` を渡して保存する。保存時はノードと入力を実際の ComfyUI の定義と照合する。`action: list` で一覧し、`action: update` と `name`、`workflow` で全体を置き換え、`action: delete` と `name` で削除できる。

入力値には `{{positive}}` や `{{seed}}` のようなプレースホルダーを置ける。`run_workflow` に保存名 `name` と `parameters` オブジェクトを渡すと展開して実行する。値全体がプレースホルダーの場合は数値などの型を保ち、文字列の一部の場合は文字列に変換する。未指定のプレースホルダーはエラーになる。実行時にも展開後のワークフローを照合する。

プロンプトは `prompt` に `action: save` と `name`、用途の `purpose`、`positive`、`negative`、推奨値をまとめた `settings` オブジェクトを渡して保存する。`action: list` で一覧し、`action: update` と `name`、変更する項目で更新し、`action: delete` と `name` で削除できる。`run_workflow` の `prompt_name` に保存名を指定すると `positive`、`negative` と `settings` の各項目がパラメータになる。`parameters` に同じ名前を指定した場合はそちらを優先する。

`get_image` が返した work からの相対パスを変更せず、最終回答に `![](相対パス)` の形式で含める。画像データ自体をツール結果として返さない。
