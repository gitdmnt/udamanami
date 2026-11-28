## 概要

Selenity製Discord bot「うだまなみ」。
DMに送ったメッセージを指定チャンネルに送る代筆機能と、LLMに接続されたChat bot機能、そして各種のコマンドを実行する機能を持つ。

## docs routing

以下のファイルは必要なときだけ読むこと。

[[docs/001_sketch.md]]: これからの改修方針とか機能拡張予定とか
[[docs/002_deploy.md]]: 廃止したGCEへのデプロイ手順（履歴）
[[docs/003_observability.md]]: アーキテクチャ全体像と、GCE/Cloudflare両側のログの見方（障害調査の起点）
[[infra/udasaba/README.md]]: ioti-core の上で動く新しいまなみ（manami/）を udasaba で動かす手順（配置、資格情報、ログイン、ログ、再起動）
