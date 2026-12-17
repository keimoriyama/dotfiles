---
name: org-notes
description: ユーザーの org ノート (org-files) を org-files コマンドで読み書きする。タスク・TODO・予定・締め切り・agenda、ジャーナル・日報・週報への記録、研究プロジェクトの進捗、論文ノート、過去のメモや決定を確認・更新する依頼で使う。コードの org-mode 設定 (init.org など) を編集するだけの作業には使用しない。
---

# org-notes

ノートのルートは `org-files root` で得られる。どのディレクトリからでも `org-files` で操作し、ルートへ cd しない。

## 構成

- `projects/` — 進行中プロジェクト。agenda の対象。
- `journal/YYYYMMDD.org` — 日次ジャーナル (org-journal 形式)。`journal/weekly-reports/` に週報。
- `org-roam/` / `literatures/` / `fleeting/` / `parmanent/` — org-roam ノート、論文ノート、一時メモ、恒久メモ。
- `archive/` — 完了したプロジェクト。既定では検索対象外。

TODO の状態は `TODO` `NEXT` `DOING` `WAIT` `PLANNING` が未完了、`DONE` が完了。

## 読む

1. 予定やタスクを聞かれたら `org-files agenda [today|week|YYYY-MM-DD]` と `org-files todo [--tag X] [--state DOING]` を使う。
   agenda は `projects/` が対象で、`--all` で全体を見る。期限切れの未完了は今日の欄に出る。
2. 過去の作業や決定は `org-files journal [YYYY-MM-DD]` と `org-files search <rg の引数>` で探す。
3. 概念や論文は `org-files node <語>` でタイトルと別名から探し、`org-files cat <相対パス>` で読む。
4. 完了済みまで探すときは `--include-archive` を付ける (`list` / `search` では最初の引数に置く)。

出力の `相対パス:行` は、`:行` を除いた相対パスを `org-files cat` に渡して読む。

## 書く

1. 既存ファイルへの追記は `org-files append <相対パス>` を使う。
2. `org-files write` はファイル全体を上書きする。新規ファイルの作成か、`cat` で読んだ全文を直して書き戻すときだけ使う。
3. TODO の状態変更など見出しの書き換えは、ユーザーに確認してから全文を書き戻す。
4. 実験結果や分析の結果については対象となるプロジェクトのノートに記載する
