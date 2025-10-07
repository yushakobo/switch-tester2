# スイッチテスター君 - プロジェクト概要

## プロジェクトの目的
キーボードスイッチのテスター用Webアプリケーション。キーボード入力に応じてスイッチの情報（価格、タイプ、重さ、ピン数など）を表示する。

## 技術スタック
- **フロントエンド**: ReasonML (ReasonReact)
- **フレームワーク**: Next.js v10
- **ビルドシステム**: BuckleScript (bs-platform v7.1.0)
- **パッケージマネージャー**: Yarn
- **言語**: ReasonML (.re) → JavaScript (.bs.js)

## プロジェクト構造
```
switch-tester2/
├── src/
│   ├── bindings/      # Next.jsのReasonMLバインディング
│   ├── components/    # Reactコンポーネント (SwitchViewer)
│   ├── models/        # データモデル (KeyMapping, SheetDecoder, StockDescription)
│   ├── pages/         # Next.jsページ (index.re)
│   └── utils/         # ユーティリティ (CollectionUtils, Consts)
├── public/            # 静的ファイル (画像、CSS)
├── bsconfig.json      # BuckleScript設定
├── next.config.js     # Next.js設定
└── package.json       # 依存関係とスクリプト
```

## 主要な機能
1. キーボード入力のリスニング
2. TSVファイルからスイッチ情報の読み込み
3. キー入力に基づくスイッチ情報の表示
4. 在庫情報の表示
5. ヘルプモーダル（スイッチタイプ、ピン数の説明）
6. デバッグモード（特定のキーシーケンスで有効化）

## データソース
- スイッチ情報: TSVスプレッドシート
- 在庫情報: TSVスプレッドシート