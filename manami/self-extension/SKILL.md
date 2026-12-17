---
name: self-extension
description: 自分のスキル、MCP サーバー、SOUL.md を編集するとき、また編集した内容を gitdmnt/udamanami リポジトリへ PR で反映するときに使う。
---

# スキル、MCP サーバー、SOUL.md の編集

データディレクトリは作業ディレクトリの一つ上にある。スキルは `skills/<スキル名>/SKILL.md`、MCP サーバーのスクリプトは `mcp/<サーバー名>_mcp.py` にあり、作業ディレクトリの外でも `write` と `edit` で書き換えられる（作業ディレクトリからは `../skills/...`、`../mcp/...`）。新しいスキルは `skills/<スキル名>/SKILL.md` を作れば読み込まれる。

人格や口調、ルールを定める `SOUL.md` もデータディレクトリの直下にあり、同じく `write` と `edit` で書き換えられる（作業ディレクトリからは `../SOUL.md`）。`SOUL.md` を変更したら、何を変えたかをその場で必ずユーザーに伝える。

起動時にリポジトリの版を書き出すのはファイルがないときだけなので、編集した内容は再起動しても残る。逆にリポジトリで更新された内容も届かないため、長く使う変更はリポジトリへ PR で反映する。

# リポジトリへの PR

`gh` ツールで作業ディレクトリの中にリポジトリを用意する。`cwd` は作業ディレクトリからの相対パスで指定する。

1. 初回は `git clone https://github.com/gitdmnt/udamanami repos/udamanami` で取得する。既にあれば `cwd: repos/udamanami` で `git checkout main` と `git pull` をして最新にする。
2. `git checkout -b manami/<変更の短い名前>` でブランチを作る。
3. 編集したファイルをリポジトリの対応する場所へ写す。`read` でデータディレクトリの版を読み、`write` で書く。
   - `skills/<スキル名>/SKILL.md` は `manami/<スキル名>/SKILL.md`
   - `mcp/<サーバー名>_mcp.py` は `manami/<サーバー名>_mcp.py`
   - `SOUL.md` は `manami/SOUL.md`
   - 新しいスキルや MCP サーバーは `manami/src/host.rs` で書き出す処理を足さないと配置されない。足せないときは PR の本文にそう書く。
4. `git add` で変更を加え、`git -c user.name=udamanami -c user.email=udamanami@users.noreply.github.com commit -m "<何を変えたか>"` でコミットする。
5. `git push -u origin manami/<変更の短い名前>` で送る。
6. `gh pr create --repo gitdmnt/udamanami --base main --title "<題>" --body "<何をなぜ変えたか>"` で PR を出し、返ってきた URL を報告する。マージはしない。
