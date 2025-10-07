# コーディングスタイルと規約

## ReasonML規約

### ファイル命名
- ReasonMLファイル: `.re`拡張子
- コンパイル後のJavaScript: `.bs.js`拡張子（自動生成）
- モジュール名はファイル名と一致（PascalCase）

### コンポーネント構造
```reason
[@react.component]
let make = (~prop1, ~prop2) => {
  // コンポーネントロジック
  <div> ... </div>;
};
```

### モジュール定義
```reason
module ComponentName = {
  [@react.component]
  let make = (~props) => {
    // ...
  };
};
```

### 命名規則
- **変数・関数**: camelCase (例: `handleKeyDown`, `currentKey`)
- **モジュール**: PascalCase (例: `SwitchViewer`, `HelpView`)
- **型**: camelCase (例: `keySwitch`, `attributeType`)
- **バリアント**: PascalCase (例: `SwitchPins`, `SwitchType`)

### 型アノテーション
- 関数の戻り値型は明示的に記述することを推奨
- 複雑な型は別途定義
```reason
type help =
  | SwitchPins
  | SwitchType;
```

### Reactフック
- `React.useState`: 状態管理
- `React.useEffect0`: マウント時の副作用
- `React.useEffect1`: 依存配列付き副作用
- `React.useRef`: 参照の保持

### イベントハンドリング
```reason
let handleEvent = (e: ReactEvent.Keyboard.t): unit => {
  e->ReactEvent.Keyboard.preventDefault;
  // 処理
};
```

### パイプ演算子
- `|>`: 左から右へのパイプ
- `->`: メソッドチェーン風のパイプ
```reason
data
|> Array.map(fn)
|> Array.filter(pred)
|> React.array
```

### Option型の扱い
```reason
Belt.Option.map(value, fn)
Belt.Option.getWithDefault(value, default)
```

## プロジェクト固有の規約

### ディレクトリ構造
- `bindings/`: 外部ライブラリのバインディング
- `components/`: 再利用可能なReactコンポーネント
- `models/`: データモデルとビジネスロジック
- `pages/`: Next.jsページコンポーネント
- `utils/`: ユーティリティ関数と定数

### コンポーネント分割
- 大きなコンポーネントは内部モジュールで分割
- 例: `SwitchViewer`内に`HelpView`, `DefaultView`, `SwitchView`など

### 定数管理
- すべての定数は`utils/Consts.re`で管理
- URLやタイムアウト値などの設定値を集約

### スタイリング
- CSSクラス名: kebab-case (例: `switch-image`, `help-icon`)
- インラインスタイルは最小限に

## BuckleScript設定

### bsconfig.json
- `react-jsx: 3`: React JSX v3を使用
- `in-source: true`: ソースファイルと同じ場所に.bs.jsを生成
- `bs-super-errors`: より読みやすいエラーメッセージ

### 依存関係
- `reason-react`: ReasonReactライブラリ
- `@glennsl/bs-json`: JSON処理

## ベストプラクティス

1. **型安全性**: 可能な限り型を明示的に定義
2. **不変性**: データは不変として扱う
3. **パターンマッチング**: switch文を活用
4. **Option型**: nullの代わりにOption型を使用
5. **関数型プログラミング**: 副作用を最小限に
6. **コンポーネント分割**: 単一責任の原則に従う