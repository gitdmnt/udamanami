## 概要

ioti-core の上で動く Discord bot「うだまなみ」（`manami/`）。
DMに送ったメッセージを指定チャンネルに送る代筆機能と、LLMに接続されたChat bot機能、そして各種のコマンドを実行する機能を持つ。

## docs routing

以下のファイルは必要なときだけ読むこと。

[[docs/001_sketch.md]]: これからの改修方針とか機能拡張予定とか
[[docs/003_observability.md]]: アーキテクチャ全体像と、Cloudflare側のログの見方（GCEの記述は旧実装のもの）（障害調査の起点）
[[manami/README.md]]: まなみのコマンドと、3つのプロバイダ（openai-codex、antigravity-cli、anthropic）のログイン手順
[[infra/udasaba/README.md]]: まなみを udasaba で動かす手順（配置、資格情報、ログイン、ログ、再起動）
