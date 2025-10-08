# スイッチテスター君

キーボードスイッチの情報を物理キーボードの入力で表示するWebアプリケーション

![トップ画像](public/top_image.gif)

## 📋 目次

- [概要](#概要)
- [システムアーキテクチャ](#システムアーキテクチャ)
- [キーマッピングの仕組み](#キーマッピングの仕組み)
- [セットアップ手順](#セットアップ手順)
- [Vercelへのデプロイ](#vercelへのデプロイ)
- [キーボードの拡張・縮小](#キーボードの拡張縮小)
- [デバッグモード](#デバッグモード)
- [技術スタック](#技術スタック)

## 概要

このアプリケーションは、物理キーボードで入力されたキーに対応するキースイッチの詳細情報を画面に表示します。スイッチの情報はGoogleスプレッドシートで管理されており、キー入力とスプレッドシートのデータをマッピングして表示する仕組みになっています。

### 主な機能

- 🎹 **リアルタイムキー検出**: 物理キーボードの入力を即座に検出
- 📊 **スプレッドシート連携**: Googleスプレッドシートからスイッチ情報を取得
- 🖼️ **詳細情報表示**: スイッチの画像、価格、仕様、在庫状況などを表示
- ⏱️ **自動クリア**: 20秒間入力がない場合、表示を自動的にクリア
- 🔍 **デバッグモード**: 開発者向けのデバッグ情報表示機能

## システムアーキテクチャ

### 全体構成

```
┌─────────────────┐
│ ユーザー         │
│ (物理キーボード) │
└────────┬────────┘
         │ キー入力
         ↓
┌─────────────────────────────────────┐
│ ブラウザ (Vercelでホスティング)      │
│                                     │
│  ┌──────────────────────────────┐  │
│  │ SwitchViewer Component       │  │
│  │ - keydownイベントをリッスン   │  │
│  │ - キー情報を取得              │  │
│  └──────────┬───────────────────┘  │
│             │                       │
│             ↓                       │
│  ┌──────────────────────────────┐  │
│  │ KeyMapping.useKeyMatcher     │  │
│  │ - キーとスイッチをマッピング  │  │
│  └──────────┬───────────────────┘  │
│             │                       │
│             ↓                       │
│  ┌──────────────────────────────┐  │
│  │ StockDescription.useMatcher  │  │
│  │ - スイッチ名と在庫情報を照合  │  │
│  └──────────┬───────────────────┘  │
│             │                       │
│             ↓                       │
│  ┌──────────────────────────────┐  │
│  │ SwitchView Component         │  │
│  │ - スイッチ情報を画面に表示    │  │
│  └──────────────────────────────┘  │
└─────────────────────────────────────┘
         ↑
         │ TSVデータ取得
         │
┌────────┴─────────┐
│ Google           │
│ Spreadsheet      │
│ (公開TSV)        │
└──────────────────┘
```

### データフロー

1. **初期化フェーズ**
   ```
   アプリ起動
     ↓
   useKeyMatcher/useStockMatcher実行
     ↓
   Googleスプレッドシートから TSVデータ取得
     ↓
   SheetDecoder でパース
     ↓
   メモリにキーマッピングデータを保持
   ```

2. **キー入力フェーズ**
   ```
   ユーザーがキーを押す
     ↓
   ブラウザがkeydownイベントをキャッチ
     ↓
   キー名 + Ctrl状態を取得 (例: "a", Ctrl=false)
     ↓
   KeyMatcher でマッピングデータを検索
     ↓
   マッチしたスイッチ情報を取得
     ↓
   StockMatcher で在庫情報を取得
     ↓
   画面に表示
     ↓
   20秒後に自動クリア
   ```

### コンポーネント構成

```
src/
├── pages/
│   └── index.re              # エントリーポイント
├── components/
│   └── SwitchViewer.re       # メインコンポーネント
│       ├── HelpView          # ヘルプモーダル表示
│       ├── DefaultView       # 初期画面
│       ├── HelpButton        # ヘルプボタン
│       ├── SwitchAttributesView  # スイッチ属性表示
│       ├── SwitchView        # スイッチ詳細表示
│       └── DebugView         # デバッグ情報表示
├── models/
│   ├── KeyMapping.re         # キーとスイッチのマッピング
│   ├── SheetDecoder.re       # TSV/CSVパーサー
│   └── StockDescription.re   # 在庫情報管理
└── utils/
    ├── Consts.re             # 定数定義
    └── CollectionUtils.re    # ユーティリティ関数
```

## キーマッピングの仕組み

### スプレッドシートの構造

#### スイッチ情報シート

| 列番号 | 列名 | 説明 | 例 |
|--------|------|------|-----|
| 1 | ID | 内部ID | 1 |
| 2 | (空白) | 未使用 | - |
| 3 | key | キー名 | "a" |
| 4 | isCtrl | Ctrl併用フラグ | "TRUE" / "FALSE" |
| 5 | name | スイッチ名 | "Cherry MX Red" |
| 6 | imageUrl | 画像URL | "https://..." |
| 7 | type_ | 軸タイプ | "リニア" |
| 8 | price | 価格 | "100" |
| 9 | weight | 重さ | "45" |
| 10 | comment | コメント | "滑らかな打鍵感" |
| 11 | pin | ピン数 | "3pin" |
| 12 | order_no | 注文番号 | "SW-001" |
| 13~ | その他属性 | 追加属性 | 任意 |

#### 在庫情報シート

| 列番号 | 列名 | 説明 |
|--------|------|------|
| 1 | name | スイッチ名（スイッチ情報シートと一致） |
| 2-3 | (未使用) | - |
| 4 | description | 在庫状況の説明文 |

### マッピングロジック

#### 1. データ取得とパース

```reasonml
// Consts.re で定義されたURL
let urlOfSwitchesSpreadsheetTsv = 
  "https://docs.google.com/spreadsheets/d/e/.../pub?gid=0&single=true&output=tsv";

// KeyMapping.re
let useKeyMatcher = keyMappingTsvUrl => {
  // 1. fetch APIでTSVデータを取得
  fetch(keyMappingTsvUrl)
  |> then_(response => response##text())
  // 2. TSVをパース
  |> then_(tsv => tsv |> tsvToRows |> parseRows)
}
```

#### 2. キーマッチング

```reasonml
// キー入力情報
type keyInfo = {
  key: string,        // 例: "a"
  isCtrl: bool,       // 例: false
};

// マッチング関数
let isKeyEq = (key: ReactEvent.Keyboard.t, keyMap: keyInfo): bool =>
  ReactEvent.Keyboard.key(key) == keyMap.key
  && ReactEvent.Keyboard.ctrlKey(key) == keyMap.isCtrl;

// 使用例
// ユーザーが "a" を押す → keyMap.key="a", keyMap.isCtrl=false とマッチ
// ユーザーが "Ctrl+a" を押す → keyMap.key="a", keyMap.isCtrl=true とマッチ
```

#### 3. 動的属性の処理

スプレッドシートの12列目以降は動的に属性として扱われます：

```reasonml
let makeAttributes = (cols: list(col), headers: list(col)): attributeType => {
  // ヘッダー行から列名を取得
  // データ行から値を取得
  // Map構造で保持: {"ストローク": "4.0mm", "耐久性": "5000万回", ...}
}
```

### キー入力からデータ取得までの詳細フロー

```
1. ユーザーがキーを押す (例: "a")
   ↓
2. SwitchViewer.handleKeyDown が発火
   ↓
3. ReactEvent.Keyboard.key(e) で "a" を取得
   ReactEvent.Keyboard.ctrlKey(e) で false を取得
   ↓
4. setCurrentKey で状態を更新
   ↓
5. keyMatcher(currentKey) が実行される
   ↓
6. メモリ内のマッピングデータを検索
   keyMappings.find(m => m.keyInfo.key == "a" && m.keyInfo.isCtrl == false)
   ↓
7. マッチしたスイッチ情報を返す
   {
     name: "Cherry MX Red",
     imageUrl: "https://...",
     type_: "リニア",
     price: "100",
     ...
   }
   ↓
8. stockMatcher(keySwitch) で在庫情報を取得
   ↓
9. SwitchView コンポーネントで表示
   ↓
10. 20秒後、タイマーで自動クリア
```

## セットアップ手順

### 必要な環境

- Node.js 12.x 以上
- Yarn または npm

### インストール

```bash
# リポジトリのクローン
git clone https://github.com/yushakobo/switch-tester2.git
cd switch-tester2

# 依存関係のインストール
yarn install
# または
npm install
```

### 開発サーバーの起動

```bash
# ReasonMLのコンパイルとNext.jsの開発サーバーを同時起動
yarn dev

# または個別に起動
yarn dev:reason  # ReasonMLのウォッチモード
yarn dev:next    # Next.js開発サーバー
```

ブラウザで `http://localhost:3000` を開きます。

### ビルド

```bash
# プロダクションビルド
yarn build

# ビルドしたアプリを起動
yarn start
```

## Vercelへのデプロイ

### Vercelデプロイとローカルキーボードの連携

このアプリケーションは**ブラウザベース**で動作するため、以下のように連携します：

```
┌──────────────┐
│ Vercel       │
│ (ホスティング)│
└──────┬───────┘
       │ HTTPSでアクセス
       ↓
┌──────────────────────────┐
│ ユーザーのブラウザ        │
│ - JavaScriptが実行される  │
│ - キーボードイベントを検出│
└──────┬───────────────────┘
       │
       ↓
┌──────────────┐
│ ローカル      │
│ キーボード    │
└──────────────┘
```

**重要なポイント:**
- すべての処理はブラウザ（クライアントサイド）で実行されます
- サーバーサイドの処理は不要です
- ブラウザがフォーカスされている状態でキーボード入力が検出されます
- Googleスプレッドシートへのアクセスもブラウザから直接行われます

### デプロイ手順

#### 1. GitHubリポジトリの準備

```bash
# GitHubにプッシュ
git add .
git commit -m "Initial commit"
git push origin main
```

#### 2. Vercelプロジェクトの作成

1. [Vercel](https://vercel.com)にアクセスしてログイン
2. "New Project" をクリック
3. GitHubリポジトリを選択
4. プロジェクト設定:
   - **Framework Preset**: Next.js
   - **Build Command**: `yarn build` (デフォルト)
   - **Output Directory**: `.next` (デフォルト)
   - **Install Command**: `yarn install` (デフォルト)

#### 3. ビルド設定

Vercelは自動的に以下を実行します：

```bash
# 1. 依存関係のインストール
yarn install

# 2. ReasonMLのコンパイル + Next.jsビルド
yarn build
# これは内部的に以下を実行:
# bsb -clean-world -make-world && next build
```

#### 4. デプロイ

"Deploy" ボタンをクリックすると、自動的にデプロイが開始されます。

#### 5. 自動デプロイの設定

- `main` ブランチへのプッシュで自動的に本番環境にデプロイ
- プルリクエストごとにプレビュー環境が自動生成

### 使用方法

1. デプロイされたURLにブラウザでアクセス
2. ブラウザウィンドウをクリックしてフォーカス
3. 物理キーボードでキーを押す
4. 対応するスイッチ情報が表示される

### 対応ブラウザ

- Chrome / Edge (推奨)
- Firefox
- Safari

**注意**: ブラウザがフォーカスされていない場合、キーボードイベントは検出されません。

## キーボードの拡張・縮小

### スイッチの追加

#### 1. Googleスプレッドシートに行を追加

スイッチ情報シートに新しい行を追加します：

| ID | (空白) | key | isCtrl | name | imageUrl | type_ | price | weight | comment | pin | order_no | ... |
|----|--------|-----|--------|------|----------|-------|-------|--------|---------|-----|----------|-----|
| 10 | | "z" | FALSE | "Gateron Yellow" | "https://..." | "リニア" | "80" | "50" | "コスパ良好" | "5pin" | "SW-010" | ... |

#### 2. 在庫情報シートに対応する行を追加（オプション）

| name | (空白) | (空白) | description |
|------|--------|--------|-------------|
| "Gateron Yellow" | | | "在庫あり" |

#### 3. 確認

- スプレッドシートを保存（自動保存）
- ブラウザでアプリをリロード
- 新しいキー（この例では "z"）を押して動作確認

### スイッチの削除

1. スプレッドシートから該当する行を削除
2. 在庫情報シートからも対応する行を削除（存在する場合）
3. ブラウザでアプリをリロード

### 新しい属性列の追加

#### 1. ヘッダー行に列を追加

スプレッドシートの1行目（ヘッダー行）の12列目以降に新しい列名を追加：

例: "防水性能" 列を追加

#### 2. データ行に値を入力

各スイッチの行に対応する値を入力：

例: "IPX4", "なし", "IPX7" など

#### 3. 自動的に表示される

アプリケーションは動的に属性を読み込むため、コード変更は不要です。
`SwitchAttributesView` コンポーネントが自動的に新しい属性を表示します。

### メンテナンスのベストプラクティス

#### ✅ 推奨事項

1. **キー名の一貫性**: 
   - 小文字で統一（"a", "b", "c"）
   - 特殊キーは明確に（"Enter", "Space", "Tab"）

2. **画像URLの管理**:
   - 安定したホスティングサービスを使用
   - 画像が削除されないように管理

3. **価格の形式**:
   - 数値のみ（"100", "150"）
   - 単位は表示時に自動追加される

4. **テスト**:
   - 新しいスイッチを追加したら必ず動作確認
   - Ctrl併用キーも忘れずにテスト

#### ⚠️ 注意点

1. **列の順序を変更しない**:
   - `KeyMapping.re` の `rowToKeyMapping` 関数は列の順序に依存
   - 列を追加する場合は12列目以降に追加

2. **必須フィールド**:
   - key, name, imageUrl は必須
   - 空の場合、スイッチが表示されない可能性

3. **重複キーの回避**:
   - 同じ key + isCtrl の組み合わせは避ける
   - 重複がある場合、最初にマッチしたものが表示される

4. **スプレッドシートの公開設定**:
   - TSV形式で公開されている必要がある
   - URLが変更された場合、`Consts.re` を更新

### 列の順序を変更する場合

もし列の順序を変更する必要がある場合は、`src/models/KeyMapping.re` を更新：

```reasonml
let rowToKeyMapping = (row: row, header: row): t => {
  switch row.cols {
  // この部分を新しい列順序に合わせて変更
  | [_, _, key, isCtrl, name, imageUrl, type_, price, weight, comment, pin, order_no, ...rest] => {
    // ...
  }
  | _ => {keyInfo: defaultKeyInfo, keySwitch: defaultKeySwitch}
  };
};
```

## デバッグモード

### 起動方法

キーボードで以下の順序でキーを押します：

```
P → I → O → Y → 0
```

### 表示内容

- 現在押されているキー名
- Ctrlキーの状態（true/false）

### 用途

- キーマッピングのデバッグ
- キー名の確認（特殊キーの場合）
- Ctrl併用の動作確認

## 技術スタック

### フロントエンド

- **ReasonML**: 型安全なReactコンポーネント開発
- **React**: UIライブラリ（v16.12.0）
- **Next.js**: Reactフレームワーク（v10.0.7）

### ビルドツール

- **BuckleScript (bs-platform)**: ReasonMLからJavaScriptへのコンパイラ
- **Babel**: JavaScriptトランスパイラ
- **next-transpile-modules**: Next.jsでのモジュールトランスパイル

### データ管理

- **Google Spreadsheet**: スイッチ情報と在庫情報の管理
- **TSV形式**: データ取得フォーマット

### デプロイ

- **Vercel**: ホスティングプラットフォーム

### 開発ツール

- **concurrently**: 複数のnpmスクリプトを同時実行

## ライセンス

このプロジェクトのライセンスについては、リポジトリのLICENSEファイルを参照してください。

## 貢献

プルリクエストを歓迎します。大きな変更の場合は、まずissueを開いて変更内容を議論してください。

## サポート

問題が発生した場合は、GitHubのIssuesで報告してください。
