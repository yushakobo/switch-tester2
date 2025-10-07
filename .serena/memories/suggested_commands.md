# 推奨コマンド

## 開発コマンド

### 開発サーバーの起動
```bash
yarn dev
# または個別に
yarn dev:reason  # ReasonMLのウォッチモード
yarn dev:next    # Next.js開発サーバー
```

### ビルド
```bash
yarn build
```
ReasonMLのコンパイルとNext.jsのビルドを実行します。

### 本番サーバーの起動
```bash
yarn start
```

## BuckleScriptコマンド

### クリーンビルド
```bash
bsb -clean-world -make-world
```

### ウォッチモード
```bash
bsb -clean-world -make-world -w
```

## システムコマンド（Linux）

### ファイル操作
```bash
ls          # ファイル一覧
ls -la      # 詳細表示（隠しファイル含む）
cd <dir>    # ディレクトリ移動
pwd         # 現在のディレクトリ
```

### 検索
```bash
grep -r "pattern" .     # 再帰的検索
find . -name "*.re"     # ファイル名検索
```

### Git操作
```bash
git status              # 変更状態確認
git diff                # 差分確認
git add .               # ステージング
git commit -m "msg"     # コミット
git log                 # ログ確認
```

## パッケージ管理

### 依存関係のインストール
```bash
yarn install
# または
yarn
```

### パッケージの追加
```bash
yarn add <package-name>
yarn add -D <package-name>  # 開発依存関係
```

## 注意事項
- このプロジェクトはYarnを使用しています（npm非推奨）
- ReasonMLファイル(.re)を編集した場合、BuckleScriptが自動的に.bs.jsファイルを生成します
- 開発時は`yarn dev`で両方のウォッチモードを同時に起動することを推奨