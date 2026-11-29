---
name: comfyui-image-generation
description: ComfyUI で健全な画像を生成し、Discord に提示するときに使う。
---

# ComfyUI 画像生成

成人向けや露骨な性的画像は生成しない。依頼の内容を確認し、健全な画像のみ扱う。

ComfyUI の generate_image ツールに英語のプロンプトを渡す。必要なら negative_prompt、幅、高さ、seed を指定する。モデルは既存の Anima 設定を使う。返された prompt_id を get_image に渡す。pending の場合は同じ prompt_id で再度確認する。接続や生成に失敗したらエラーを報告する。送信がタイムアウトした場合も生成が続いている可能性があるため、再実行時は注意する。

get_image が返した work からの相対パスを変更せず、最終回答に `![](相対パス)` の形式で含める。画像データ自体をツール結果として返さない。
