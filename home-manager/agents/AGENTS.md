# AGENTS.md

## 言語

- ユーザーとの会話は日本語で行う。

## ツール

- LLM エージェント向けのツール・スキル・プラグインは Nix 経由で導入する。
  各エージェントの plugin コマンドや言語パッケージマネージャーで直接導入しない。

- Claude Code の利用状況や設定を点検するときは `cclens doctor` を起点にする。
  詳細は `cclens inventory` / `cclens usage` / `cclens failures` / `cclens stuck` で確認する。

- `rm -r` / `rm -f` と `~/.ssh` 等の読み取りは hook が止める。
  削除はファイル単位の `rm <file>` か `rmdir`、SSH ホストの解決は `ssh -G <host>` を使う。

- 予定・タスク・締め切り・研究の進み具合・論文・過去のメモや決定に触れる依頼では、作業の前に org ノートを確認する。
  org ノート (`~/ghq/github.com/keimoriyama/org-files/`) は `org-files` コマンドで任意のディレクトリから読み、書き込みはファイルを直接編集する。
  `org-files todo` / `agenda` / `journal` / `node` / `search` を使い、編集方法などの詳細は org-notes スキルに従う。


- 英語から日本語へ翻訳するときは、汎用モデルで訳さず `sarashina translate` を使う。
  原文は引数展開を避けて標準入力から渡す (`printf '%s' "$text" | sarashina translate`)。
  常体は `--style plain`、敬体は `--style polite` を指定する。API キーは `SARASHINA_API_KEY` から読む。
- 日本語を書く時は、`textlint`を使用する。mcpがあるので確認する。
- sshする時は、ホスト名を聞く。勝手にssh接続して調査しない。

## スキル

- 会話開始時に `using-superpowers` skill が hook や plugin などで導入されていないなら、最初の応答の前に読む。
  いずれの場合も、その手順に従って使う skill を決める。

## Python

- パッケージ管理と実行は uv を使う (`uv add` / `uv run`)。`pip` と `python` を直接呼ばない。
- フォーマット、lint、import の整理は ruff を使う (`uv run ruff format` / `uv run ruff check --fix`)。

## コードコメント

- ツール固有のマーカーをコードコメントに残さない (例: `ponytail:`)。
- 削除・移動したコードの説明をコメントに書かない。経緯はコミットメッセージに属する。

## 作業記録

- 計画書や進捗メモは作業中のリポジトリの `z-ai/` に置く。
  グローバル gitignore 済みなのでコミットされない。
- 再利用したい知見は `z-ai/` ではなくビルトインの memory に保存する。
