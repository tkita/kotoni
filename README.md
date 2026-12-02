# kotoni.el --- Yet another SKK-like implementation for GNU Emacs 30

Kotoni (琴似) は、Emacs 30 以上で動く、最小構成の軽快な SKK クローン（マイナーモード）です。

名称は札幌市の地名「琴似」（ことに）に由来しています。

https://ja.wikipedia.org/wiki/%E7%90%B4%E4%BC%BC

---

## スクリーンショット

![Kotoni Operation Screenshot](img/screenshot.png)

---

## 特長

- 爆速:
  * 共有辞書には Trie っぽい json 辞書を導入。瞬時に補完や候補が表示されます。

- コードの見通しが良い（はず）:
  * 機能拡張や保守が容易（だと思う）。E2Eテストを同梱。

- 自動 off 機能:
  * プログラミング系メジャーモードにおいて、カーソル（ポイント）がコメントの外 or 文字列の外に出たら、自動で off するマイナーモード `kotoni-auto.el` を同梱。
    + `(derived-mode-p 'prog-mode)` が `t` なメジャーモードと連携

- そのほか:
  * 機能不足: DDSKK と比べ、まったく足りてません。
  * Overlay 表示: 見出し語（▽みだしご）の表示は Overlay を活用
  * 個人辞書: 確定した単語の回数を自動学習（何に活用できるのやら...）

---

## 動作要件

- **Emacs**: 30.1 以降
- **依存ライブラリ**: `cl-lib`, `json`, `ccc`

---

## 辞書データの変換 (`skk2triejson.el`)

従来の「行指向テキスト形式」の SKK 辞書（`SKK-JISYO.L` など）を kotoni 辞書（Trie-JSON）へ変換するためのユーティリティ

### 使い方
1. Emacs で `skk2triejson.el` を開き (`C-x` `C-f` `skk2triejson.el`)、そのままバッファ全体を評価します (`M-x` `eval-buffer`)。
2. scratch バッファで次の式を評価します。

```elisp
== *scratch* ==
(let* ((root (expand-file-name "~/jisyo"))
       (files '("SKK-JISYO.L"
                "SKK-JISYO.geo"
                "SKK-JISYO.jinmei"
                "SKK-JISYO.law"
                "SKK-JISYO.propernoun"
                "SKK-JISYO.station"))
       (skk-files (mapcar (lambda (file)
                            (expand-file-name file root)) files)))
  (skk2json-merge-skk-dicts-to-json skk-files (expand-file-name "SKK-JISYO.trie.json" root)))
== *scratch* ==
```

3. 生成された JSON ファイルを `ktn-jisyo-file` に指定してください。

4. 参考

- kotoni で指定できる共有辞書ファイルはひとつのみです。複数の skk 辞書を活用したい場合は、上記のとおりあらかじめ統合して使用してください。

- 統合処理の過程において、英字や数字、記号で始まる見出し語のエントリはスキップします。

---

## インストールと設定

各ファイル `kotoni*.el` をロードパスの通ったディレクトリに配置し、以下の内容を `init.el` に設定します。

```elisp
(add-to-list 'load-path "/path/to/kotoni")

;; 辞書ファイルや個人統計ファイルのパス設定（任意）
(setq ktn-jisyo-file (expand-file-name ".emacs.d/SKK-JISYO.trie.json" "~/")
      ktn-stats-file (expand-file-name ".jisyo.json" "~/"))

;; ユーザー独自のローマ字・記号変換ルールを追加（任意）
;; (setq ktn-user-roma-table '(("z," . "‥") ("z." . "…")))

(require 'kotoni)
(global-set-key (kbd "C-x C-j") #'ktn-mode) ; C-x C-j で ktn-mode をトグる

;; (require 'kotoni-auto) ; 任意
;; (add-hook 'prog-mode-hook #'kotoni-auto-mode)
```

---

## 操作方法

`M-x` `ktn-mode` または設定したキー（例: `C-x` `C-j`）でマイナーモードを有効化します。

 - skk で言う「かなモード」のみです。カナモード、全英モード、アスキーモードはありません。
   * カタカナを入力したい: カタカナ変換確定は実装済み
   * 全角の英数字を入力したい: `M-x` `fullwidth-region`
   * ASCII を入力したい: ktn-mode を抜けましょう。

### 基本的な入力・変換
| 操作・入力                      | 挙動                                                                   |
| :------------------------------ | :--------------------------------------------------------------------- |
| **小文字入力** (`kanji`)        | そのまま「かんじ」と通常入力されます。                                 |
| **大文字入力** (`K` → `kanji`) | **▽ モード（見出し語入力）開始**。                                    |
| `SPC` (スペース)                | **変換開始（▼ モード）**。候補を順送りします。                        |
| `q`                             | **カタカナ変換確定**（▽モード時）。                                   |
| `C-j`                           | **確定**。現在の選択候補または入力文字列をバッファに挿入します。       |
| `RET` / `C-m`                   | **確定＋改行**。                                                       |
| `C-g`                           | **キャンセル**（変換中なら▽モードへ戻り、▽モード中ならキャンセル）。 |
| `C-h` / `DEL`                   | **バックスペース**（入力文字を1文字ずつ削除）。                        |

### 送り仮名の例

- `U` `g` `o` **`K`** `u`
  - 動く

- `H` `a` `s` `i` **`T`** `t` `a`
  - 走った

### 見出し語の補完機能

▽モードでは、入力されていくかな文字に応じてインクリメンタルに「見出し語補完」が行われます。`ktn--render-inline-content()`

| 操作・入力            | 挙動                                                                     |
| :-------------------- | :----------------------------------------------------------------------- |
| `TAB` / `<tab>`       | ▽モード時に前方一致する見出し語を**順方向**に補完・候補一覧表示します。 |
| `<backtab>` / `S-TAB` | ▽モード時に補完候補を**逆方向**に巡回します。                           |
| `<meta>-SPC`      | 補完し、変換します（TAB 押して, SPC 押すよりも気軽な気がします）                 |

- 補完のソースは辞書です。

- 見出し語の入力と連動し、辞書内の見出し語と一致するものが補完表示されます。

    M a t i d a ※「おだきゅう」が補完される

    ![comp1](img/comp1.png)

    M a t i d a k a ※ 補完を無視し、そのまま続けることも可。インクリメンタルに補完されます。

    ![comp2](img/comp2.png)

    M a t i d a TAB ※ `TAB` で補完を採用。`SPC` で漢字変換。

    M a t i d a TAB TAB ※ `SPC` ではなく、続けてもういちど `TAB` を押すと、エコーエリアに列挙されます。

    ![comp3](img/comp3.png)

    `TAB` と `S-TAB` で選択し、`SPC` で漢字変換してください。

### 変換中の候補選択
| 操作・入力                               | 挙動 |
| :--------------------------------------- | :------------------------------------------------------------------- |
| 数字キー (`1`〜`7`)                      | 画面上の対応するインデックスの候補を**一発確定**します。             |
| `SPC`                                    | 次の候補へ進みます。候補を出し切ると辞書登録プロンプトへ移行します。 |
| `x` / `X`                                | 前の候補へ戻ります（最初の候補で押すと▽モードに戻ります）。         |
| `<next>` (PageDown) / `<prior>` (PageUp) | 候補のページを次/前へ送ります。                                      |

### ライブ変換

- **`ktn-enable-live-conversion`**: `t` の場合、見出し語の入力と連動し、「いま `SPC` 打鍵したら」が Child Frame で表示されます。

- 既定値: nil ※要改善のため

    ![live1](img/live1.png)

画面表示上は、見出し語の補完 (overlay) よりも、ライブ変換 (Child Frame) を優先しますが、`TAB` による見出し語の補完は有効です。


### 辞書登録
辞書にヒットしない状態で `SPC` を押すか候補を出し切ると、ミニバッファで新しい単語の登録プロンプトが起動します。
- `C-c C-c`: 入力した単語を登録して終了します。

### 囲って変換
▽モードで見出し語を入力し、`SPC` に代え、句読点でも変換が開始される。
同様に、`SPC` に代え、`(` や `[` でも変換が開始され、語句を確定した際に囲われる。

    `K a n j i`
    => ▽かんじ
    `(`
    => ▼漢字
    `C-j`
    => （漢字）

---

## カスタマイズ（ユーザ変数・フェイス）

`M-x customize-group RET kotoni RET` から、各種パスや見た目（フェイス）をカスタマイズできます。

### 主要なカスタマイズ変数
- **`ktn-jisyo-file`**: システム辞書（Trie-json形式）のファイルパス
- **`ktn-stats-file`**: ユーザーの変換統計・学習データを保存する JSON ファイルのパス（デフォルト: `~/.jisyo.json`）
- **`ktn-user-roma-table`**: ユーザー独自のローマ字・記号変換ルールのリスト
- **`ktn-newline-on-enter`**: デフォルト値は t。nil にすると、▽や▼において、選択した候補を `ENTER` で確定する際に改行を伴ないません
- **`ktn-auto-insert-paren`**: 自動で括弧を補完するかどうか
- **`ktn-candidate-style '`**: nil なら、フレーム最下段にバッファを開きます。シンボル 'child なら、カーソル付近に child-frame で表示します。

### フェイスのカスタマイズ例
```elisp
;; ▽ / ▼ モード中のインライン表示の見た目
(custom-set-faces
 '(ktn-headword-face ((t (:background "#3a3a3a" :underline t)))))

;; 選択中候補のハイライトフェイス
(custom-set-faces
 '(ktn-selected-face ((t (:background "darkslateblue" :foreground "white")))))
```

---

## ライセンス

[GPL-3.0-or-later](LICENSE)
