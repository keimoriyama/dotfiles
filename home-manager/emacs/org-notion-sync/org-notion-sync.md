# Org ファイルを Notion に同期する

この Emacs モジュールは、`sync` ファイルタグの付いた Org ファイルを Notion のデータソースに反映します。Org ファイル1件につき Notion ページ1件を作ります。Home Manager の Emacs 設定を反映すると、同期コマンドを使えます。

## Notion の準備

1. 同期先の Notion データベースを用意し、タイトル列に加えて、テキスト型の `Org ID` 列を作ります。タイトル列名は任意です。`Org ID` の列名を変える場合は、Emacs の `org-notion-sync-org-id-property` に名前またはプロパティ ID を指定します。
2. Notion の内部接続を作り、コンテンツの読み取り・追加・更新を許可します。同期先のデータベースを開き、接続を追加します。 [Notion の内部接続の設定](https://developers.notion.com/guides/connections-and-tokens/internal-connections)
3. データソース ID を取得し、Emacs で `M-x customize-variable RET org-notion-sync-data-source-id RET` を開いて保存します。Notion のデータベースメニューにある「データソースを管理」からデータソース ID をコピーできます。 [Notion のデータソース API](https://developers.notion.com/reference/retrieve-a-data-source)

相対パスも同期する場合は、専用のテキスト列を追加し、その名前または ID を `org-notion-sync-org-path-property` に指定します。本文とパスが同時に変わった場合は、本文を反映してから次のプレビューでパスを更新します。

## API キーの設定

内部接続の設定画面で発行された API トークンを、Emacs の `auth-source` が読む `~/.authinfo.gpg` などに次の形式で追加します。

```text
machine api.notion.com login org-notion-sync password YOUR_NOTION_TOKEN
```

`YOUR_NOTION_TOKEN` を実際のトークンに置き換えてください。Emacs をシェルから起動する場合は、起動元の環境に `NOTION_API_KEY` を設定する方法もあります。環境変数を設定すると、そちらが優先されます。トークンはローカルの認証情報に保存してください。

## 同期の操作

対象ファイルの冒頭に `#+FILETAGS: :sync:` を追加して保存します。既存タグと併記する場合は `#+FILETAGS: :research:sync:` のように書けます。対象ルートは既定で `org-directory` です。変更する場合は `org-notion-sync-directory` を設定します。

1. `M-x org-notion-sync-preview` で同期先と対象を確認します。対象行で `d` を押すと Notion の現在の内容と送信予定の Markdown の差分が表示されます。
2. 対象行で `a` を押して適用します。対象行以外で `a` を押すと、ファイルを選ぶか、適用可能な変更をまとめて反映できます。ファイルレベルの Org ID がない場合は、この操作で付与されます。
3. `M-x org-notion-sync-status` で前回確認した結果を確認できます。対象行の `RET` で Org ファイルを、`n` で Notion ページを開きます。

`sync` を外すと同期が止まり、既存の Notion ページは残ります。同期範囲の開始行と終了行の外に Notion の追記欄を置けます。同期範囲内に加えた変更は、次回のプレビューで `conflict` と表示されます。Notion から Org へのメモ取り込みは第2段階です。

未対応の Org 構文がある場合は `blocked`、照合結果が不明な作成は `unknown-create` と表示されます。次のプレビューで作成済みのページが見つかれば、`recover` を適用して同期記録を確定できます。Notion 上でページが作成されていないことを確認できた場合は、`unknown-create` の行から作成を再試行できます。`adopt` や `rebind` は、表示された Notion ページを確認してから適用してください。
