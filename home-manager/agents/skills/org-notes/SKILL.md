---
name: org-notes
description: ユーザーの org ノート (org-files) を読み書きする。タスク・TODO・予定・締め切り・agenda、ジャーナル・日報・週報への記録、研究プロジェクトの進捗、論文ノート、過去のメモや決定を確認・更新する依頼で使う。コードの org-mode 設定 (init.org など) を編集するだけの作業には使用しない。
---

# org-notes

ノートのルートは `org-files root` で得られる。読み取りと検索は、どのディレクトリからでも `org-files` で行う。
書き込みは、ルート配下のファイルを直接編集する。ルートへ cd しない。

## 構成

- `projects/` — 進行中プロジェクト。agenda の対象。
- `journal/YYYYMMDD.org` — 日次ジャーナル (org-journal 形式)。`journal/weekly-reports/` に週報。
- `org-roam/` / `literatures/` / `fleeting/` / `parmanent/` — org-roam ノート、論文ノート、一時メモ、恒久メモ。
- `experiment/<プロジェクト名>/YYYYMMDD_<内容>.org` — 実験結果・分析結果のノート。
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

1. 対象を `org-files` で探し、編集する直前にファイルを読み直す。Emacs 側で変更されていることがある。
2. 依頼された箇所だけを、前後の行を含めて一意に特定して置き換える。ファイル全体を書き直さない。
   `:PROPERTIES:` から `:END:` までのドロワーと `:ID:` は、依頼がない限り変えない。
3. 編集後に差分を確かめ、依頼と関係のない行が変わっていれば戻す。
4. 実験結果や分析結果は、結果ごとに実験ノートを新規作成して個別に書く。
   プロジェクトノートや既存の実験ノートには書き足さない。

### TODO の状態を変える

見出しのキーワードだけを置き換え、タイトルとタグは残す。
DONE にするときは、見出しの直後の行に `CLOSED: [YYYY-MM-DD Dow HH:MM]` を書く。
`DEADLINE:` や `SCHEDULED:` があれば、同じ行の先頭に `CLOSED:` を足す。

```org
** TODO 論文を読む
DEADLINE: <2026-12-24 Thu>
```

```org
** DONE 論文を読む
CLOSED: [2026-12-24 Thu 13:52] DEADLINE: <2026-12-24 Thu>
```

DONE から未完了に戻すときは `CLOSED: [...]` を消す。
`+1w` のような繰り返し指定がある TODO は、DONE にせず日付を次回へ進める。

### TODO を追加する

`* Archive` の見出しがあれば、その直前に挿入する。なければファイルの末尾に書く。
期限や予定は、見出しの直後の行に `DEADLINE: <YYYY-MM-DD Dow>` / `SCHEDULED: <YYYY-MM-DD Dow>` で書く。

### ジャーナルに追記する

`journal/YYYYMMDD.org` の末尾に、`** HH:MM タイトル` の見出しと本文を足す。
その日のファイルがなければ、先頭行を英語の曜日と月/日/年の見出しにして作る。

```org
* Monday, 12/28/2026
** 15:36 タイトル
本文
```

### ファイルを新規作成する

`org-files list` で同じパスがないことを確かめてから作る。
書式は、同じディレクトリの既存ノートを 1 つ読んで合わせる。

## 実験結果を記録する

1. `experiment/<プロジェクト名>/YYYYMMDD_<内容>.org` を新規作成する。
   既存の `experiment/` のノートを 1 つ `cat` して書式を合わせる。
2. 冒頭は次の形にする。ID は `uuidgen` で作る。

   ```org
   :PROPERTIES:
   :ID:       <uuidgen の出力>
   :END:
   #+title: YYYYMMDD_<内容>
   #+DATE: YYYY-MM-DD

   プロジェクト: [[id:<プロジェクトノートの ID>][<プロジェクト名>]]
   ```

3. 本文には、比較した対象、データの場所、集計に使ったスクリプト、集計方法の注意点、結果の表、所見を書く。
   確かめていない推測は、推測だと明記する。
4. プロジェクトとの関係は、冒頭の `プロジェクト:` のリンクで示す。プロジェクトノートには書き足さない。
5. 関連する既存の実験ノートがあれば、新しいノートの `* 関連` の見出しにリンクを書く。既存ノートには書き足さない。
6. 結果を書いたことで TODO を DONE にできそうなら、ユーザーに確認してから状態を変える。
