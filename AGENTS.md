# AGENTS.md
# ac1965/.emacs.d — Agent Instructions

> 見出しは英語、本文は日本語。短く保つ。詳しい設計は Org 文書の散文と Commentary に書き、食い違うときはそちらを優先します。

## 1. Overview

YAMASHITA Takao (ac1965) の個人用 Emacs 設定。Org 文書とコードを一体で管理する literate program で、
**Org 文書が元になるファイルで、`.el` などはそこから tangle で作る生成物**。直すときは Org 文書を直し、生成物は手で編集しない。

| 生成物 | 元になる文書 |
|---|---|
| `early-init.el`、`init.el`、`lisp/modules.el` | `org/boot.org` |
| `lisp/core/*.el`、`lisp/features/*.el` | `org/<層>.org`（`core` / `ui` / `auth` / `completion` / `orgx` / `vcs` / `dev` / `utils`） |
| `personal/*.el`、`user-lisp/*.el` | `org/personal.org` |
| `scripts/*` | `org/tools.org` |
| `Makefile`、`LICENSE`、`ChangeLog`、`svg/*.dot` / `svg/*.mmd` | `README.org` |

`org-babel-tangle` により、101 個の `.el` ターゲット（`lisp/` 配下 85 個〔`lisp/modules.el` を含む〕、
`personal/` 配下 7 個、`user-lisp/` 配下 1 個、ルートの `early-init.el` と `init.el`、
`scripts/` の 6 個の `.el`）が生成される。数を変えたら `make check-docs` が教える。

`README.org` の散文は日本語（`#+LANGUAGE: ja`）。英語にするのは、見出し、`:CUSTOM_ID:` の値、
`;;; <file>.el ends here`、`lexical-binding` クッキー、ライセンスのヘッダー、docstring、
コード上のシンボル、パッケージ名だけ。

Installation 節の `# build-info:begin` と `# build-info:end` の間は
`scripts/update_build_info.py` が書き換える。手で編集しない。

## 2. Source of Truth

- 変更の前に、対象の `.el` がどの Org 文書のどの `#+begin_src` から生成されるかを確認する。
- 生成済みの `.el` は、現在の結果の確認・コンパイルエラーの調査・差分の確認に限って読んでよい。編集はしない。
- Org 文書と生成物が食い違っていたら、**調査してから**直す。`make reload` は生成物を上書きするので、
  調査より前に実行しない。見るのは、手で編集された生成物、`:tangle` と header args の変更、
  noweb 参照の破損、source block の重複、同じファイルへの複数 tangle。
- header args は `:lexical t :noweb no-export :mkdirp yes :comments no`。emacs-lisp ブロックに
  `:comments link` を入れない（`lexical-binding` クッキーが 2 行目に下がって壊れる）。
  `org/tools.org` の Python ブロックには、`:comments link` を使う節がある。これは意図した設定。

## 3. Layout

```
.emacs.d/
├── README.org      設計・索引・Makefile・図のソース・Changelog
├── org/            層ごとの元になる文書（boot, core, ui, auth, completion, orgx, vcs, dev, utils, personal, tools）
├── early-init.el
├── init.el
├── lisp/
│   ├── modules.el
│   ├── core/       (12)
│   └── features/   (72; ui 16 / auth 3 / completion 9 / orgx 14 / vcs 4 / dev 18 / utils 8)
├── personal/       (7) ユーザー・デバイス別。lisp/modules.el より前にロード
├── user-lisp/      (1) 個人用ライブラリ（Emacs 31 の user-lisp）
├── scripts/        (23) org/tools.org から tangle したヘルパー
├── svg/            図ソースと描画済み .svg
├── .var/           実行時の状態。削除しない
└── .etc/           外部リソース
```

- キャッシュ（`eln-cache/`、`straight/`）の場所は、環境変数で変わる `my:d:cache`（`early-init.el`）。
  パスを仮定せず、変数を参照する。
- `lisp/features/` のファイル名の接頭辞（`ui-` など）が、元の層を表す。

## 4. Architecture

ロード順: `early-init → core → features（ui → auth → completion → orgx → vcs → dev → utils）→ personal`。

- ロードは決定的で、`lisp/modules.el` の `my:modules` が駆動する。依存の自動探索はしない。
- 起動中に同期で読むのは `my:modules-startup`（`my:modules` の部分集合）だけ。残りはフレームが出たあとの
  アイドル時間に、`my:modules` の順で少しずつ読む（`my:modules-defer` が nil なら従来どおり、バッチは常に一括）。
  後から読んだモジュールが `after-init-hook` などに足した関数は、`modules--require-and-replay` が読み込み直後に呼ぶ。
  読み込みの完了前に開いたファイルのバッファは、完了時に `modules--refresh-file-buffers` が `normal-mode` をやり直す。
  すぐ目に見える設定（フォント、テーマ、UI バンドルの登録 `ui-bundles`）は `my:modules-startup` に足す。
  `after-init-hook` で登録簿を引くもの（`core-switches`）は、登録が遅れると空振りする。遅れた登録は
  `core-switches-register` が、選ばれているものだけその場で有効にする。
- 任意の拡張は `my:modules-extra`（`personal/user.el` で設定）。
- `core` は `features` を `require` しない。`features` は `my:modules` で後ろにあるモジュールを `require`
  しない。`make check-modules` が検査する。
  起動中の読み込みで反した場合と、どの一覧にも無いモジュールが読み込まれた場合は、ローダが
  `*Messages*` に `[modules] 違反:` の行を出す（`modules--report-violations`）。
- `ui-keys` 以外のモジュールが `ui-leader-*map` へ割り当てるときは、`boundp` で守り、
  `after-init-hook` の depth を 1 以上にする（`ui-keys` が depth 0 で map を作る）。
- autoload 専用のモジュール（`dev-lsp-eglot`、`dev-lsp-mode`、`ui-doom-modeline`、`ui-nano-modeline`、
  `ui-nano-modeline-items`、`ui-doom-nano-modeline`、`ui-nano-palette`）は、どちらのリストにも現れず、
  オンデマンドでロードされる。`orgx-roam-ui` は、起動時に Org を強制ロードしないよう、意図して外している。
  一覧は `org/boot.org` の
  `modules--on-demand`（`make check-modules` もここを読む）。
- `user-lisp/` の下ごしらえ（autoload の収集とコンパイル）は、変更があった起動だけで行う
  （`early-init.el` の `user-lisp-auto-scrape`）。
- LSP バックエンドは `core-switches` で選ぶ。コードはバックエンド非依存にする。
- `ui-keys` の公開 API（`ui-keymap-bind`、`ui-leader-key`、`ui-leader-map`、`ui-leader-*-map`）は、
  他の層が参照するので名前を変えない。ファイル内の実行順と `after-init-hook` の登録順は、暗黙の前提になっているので変えない。
- LLM の API キーは personal 層（`personal/personal-credentials.el`）だけが扱う。下位層は関数を受け取る
  変数（`dev-ai-anthropic-key-function`）だけを持ち、`auth-source-search` を書かない。
- AI は `agent-shell`（Claude Code。`M-SPC a c`）だけ。Claude API を直接呼ぶ経路は無い。
- メール系モジュールはこのリポジトリに無い（mu4e だけ `personal/ac1965.el` の leaf で設定）。
- `orgx` 層は、起動時に Org を強制ロードしない。`:require t` ではなく、`declare-function` と関数内部の
  `require` を使う。

## 5. Modification Rules

**Minimal changes.** 頼まれた最小の変更にする。無関係な書き換え、頼まれていない再編成、機能上の理由の無い
整形、動いているコードの置き換え、別案が良さそうというだけの削除はしない。

**Autonomy limits.** 次は、ユーザーの**明示的な要求**があるときだけ行う（「続ける」では足りない）:
`README.org` の大規模な再構成、source block の分割・統合、noweb 依存の変更、tangle 先の変更、
API・外部インターフェースの変更、テストや検証の削除、セキュリティ制約の緩和。

**Org-Babel source blocks.**
- 新しいブロックには、可能なら `#+NAME:` を付ける。
- README のコードブロックは全行を 2 文字字下げする。tangle のとき、ブロックごとに最小の字下げが取り除かれる。
  桁 0 の行（docstring の継続行など）が 1 行でもあると、そのブロックでは何も取り除かれない。
  docstring の継続行は、そのブロックの共通の字下げの桁に置く。生成された `.el` の字下げを基準に README を編集しない。
- `org/ui.org` の `ui-window.el` と `org/utils.org` の `utils-diagnostics.el` のブロックは `-i` を付けて
  いる。書いた字下げが、そのまま `.el` に出る（1 行目の `;;;` は行頭に置く）。
- `Makefile` のブロックだけは、タブを保つため `org-src-preserve-indentation` を `t` で tangle する。

**Coding rules.**（`README.org` と各 Org 文書が番号で引用している。番号を振り直さない。）

1. すべての tangle 済みファイルは `lexical-binding: t` クッキーで始める。
2. `provide` のシンボルは、拡張子を除いたファイル名と一致させる。
3. 組み込みパッケージは `leaf` 宣言で `:straight nil` を使う。
4. `leaf` のキーワード順: `:straight` → `:ensure` → `:after` → `:require` → `:pre-setq` → `:custom` →
   `:bind` → `:hook` → `:init` → `:config`。
5. `leaf :custom` は式を評価できない。実行時評価が要るものは `:config` で `setopt` を使う。
   ロード前に実行時評価で決めたい値（`no-littering-var-directory` 配下のパスなど）は、`:preface` の `setq` で設定する。
   `:pre-setq` にバッククォートで式を書かない（`leaf` が展開時に評価し、コンパイル時のパスが `.elc` / `.eln` に
   埋め込まれ、`init.el` を読まない子プロセスのコンパイルが `void-variable` で失敗する）。
6. 変数代入: `defcustom` には `setopt`、`defvar` と内部の可変状態には `setq`。
   `setq` のままにする例外: `org-agenda-files`、`org-capture-templates`、`org-todo-keywords`、
   `org-refile-targets`、`my:modules-extra`、`package-enable-at-startup`、`package-quickstart`、
   `custom-file`。`setopt` は自動読み込みの対象の `defcustom`（Org など）でライブラリを読み込むことがある。
   起動時に Org を読み込まないため、Org 関連の `setopt` は `with-eval-after-load` の中で実行する。
7. 命名: パス変数は `my:`、公開コマンドは `my/`、公開 API は `module-`、非公開は `module--`。
8. `defun` はモジュールのトップレベルにだけ置く。`leaf` や `with-eval-after-load` の内側に置かない。
9. `defcustom` を持つモジュールは、自身の `defgroup` を宣言する。
10. 公開 `defun` には docstring を付ける。
11. docstring は各行 80 桁以内（全角は 2 桁）。README のブロックの字下げを数えず、tangle 後の桁で数える。
    `make check-bytecomp` が検出する。

**Style.** 入れ子の `if` / `when` と `let` の連鎖より、フラットな `if-let*` / `when-let*` を使う。
コミットメッセージとユーザーへの説明は、コードを読んでいない人にも分かる平易な言葉で書く。独自の用語を作らず、
そのものが何をするかを説明する。

**Daemon mode.**
- ロード時に `(display-graphic-p)` で分岐しない（`emacsclient -c` でパッケージのロードが恒久的に壊れる）。
  `(daemonp)` で分岐し、`after-make-frame-functions` を使う。
- フレームの状態（色・フェイス）を参照するコードは、さらに `(run-with-timer 0 nil ...)` で 1 tick 遅らせる。
- 常駐デーモンは launchd（`com.ac1965.emacs-daemon`）で動く。plist はこのリポジトリの管理外。
  確認は `emacsclient -e t` が `t` を返すか。

## 6. Changelog

`README.org` の `* Changelog` の `#+NAME: changelog` ブロック（`:tangle ChangeLog`）の**先頭**に、
GNU 標準の ChangeLog 形式で足す。古い Fix-ID 方式には戻さない。

```
YYYY-MM-DD  氏名  <メールアドレス>

<TAB>* ファイル (関数名): 変更内容の日本語による説明。
<TAB>続きの行も同じ TAB で字下げする。
```

- 日付と氏名の間は空白 2 つ。同じ日・同じ作者は 1 つの見出しにまとめる。字下げは TAB 文字。
- 変更の理由は、モジュールの Commentary に書く。
- 主張は、Changelog の文章ではなく、実際の source block と照合して確かめる。

## 7. Org Markup

- 太字で verbatim / code スパンを囲めない（`*なぜ =foo= なのか*` は無効）。強調を分割する。
- `org-emphasis-regexp-components` は `(with-eval-after-load 'org ...)` の内側で設定する。
- 図ブロック（Graphviz / Mermaid）は `bgcolor="white"` を使う。

## 8. Build and Verification

手で tangle せず、`Makefile`（`README.org` の `* Makefile`）を使う。`make help` の説明は古いことがあるので、
レシピを正とする。

| Target | 内容 |
|---|---|
| `make reload` | `clean-generated`（`lisp/`・`personal/`・`user-lisp/` をディレクトリごと削除）+ `tangle` + `check-cookies` + `clean-orphans`。単独の `tangle` より推奨 |
| `make compile` | `lisp/`・`personal/`・`user-lisp/` を byte-compile と native-compile する（起動が約 0.1 秒速くなる）。`reload` が `*.elc` ごとディレクトリを消すので、そのあとに実行する |
| `make freeze` | 全パッケージの commit を `versions/default.el` に書き出す。更新して `make verify` を通したあとに実行し、コミットする |
| `make thaw` | `versions/default.el` の commit にパッケージを戻す。キャッシュを消して作り直したときに実行する（clone は full なので古い commit も取れる） |
| `make lint` | `check-tangle`、`check-emphasis`、`check-cookies`、`check-fboundp-guards`、`check-modules`、`check-orphans`、`check-docs`、`checkdoc` |
| `make check-bytecomp` | 全 `.el` をバイトコンパイルし、警告があれば失敗する（約 40 秒） |
| `make smoketest` | 起動、主要なキー、各層の状態を一時ファイルで確かめる（約 40 秒） |
| `make smoketest-daemon` | `emacs --daemon` で起動して確かめる。画面が無いときは `SMOKETEST_DAEMON_ARGS=--no-frame` |
| `make check-packages` | `versions/default.el` にあるパッケージが、全部 clone されているかを調べる（`verify` と `smoketest` が先に呼ぶ） |
| `make verify` | `check-packages` + `lint` + `check-bytecomp` + `check-cheatsheet` + `smoketest`。コミット前の確認 |
| `make test-fresh` | 一時ディレクトリへ clone し、README の手順で組み立てて動くかを確かめる（数分） |
| `make stage` | `README.org`、`org`、`AGENTS.md` などの追跡対象だけを `git add -A` する |
| `make pipeline` | `reload` → `compile` → `verify` → `restart-daemon` を順に実行する。途中で失敗したら止まる。`RESTART_DAEMON=0` で再起動を省く。Emacs を作り直したあとは `REBUILD_PACKAGES=1` で、最初に `clean-straight-build` も実行する。clone されていないパッケージがあるときは、`compile` の前に `thaw` を実行する |
| `make clean-straight-build` | `straight/build-*`（パッケージの `.elc` など）だけを消す。clone は残す。次の `make compile` が作り直す |
| `make restart-daemon` | launchd のデーモンを再起動し、`emacsclient -e t` が `t` を返すまで待つ |
| `make install-hooks` | pre-commit（ステージした内容を一時ディレクトリで tangle して `make lint`）を入れる。`SKIP_HOOKS=1 git commit` で飛ばせる |
| `make copyright` | `org/*.org` の著作権表示の終わりの年を、`.el` ごとにコードを最後に直した年に合わせる。古いと `make lint`（`check-docs`）が失敗する |
| `make cheatsheet` | キーバインド一覧の SVG を、実際のキーマップから書き直す |

そのほか、`make bench-startup`、`make stats`、`make auto-refactor` などは README の `* Makefile` を見る。

標準の流れ: Org 文書を編集 → `make reload` → `make compile` → `make lint` → Emacs を再起動（デーモンは再起動）。
`org/*.org`（`README.org` を含む）を修正してコミットしたら、毎回、続けて `make pipeline` を実行する
（`reload` → `compile` → `verify` → デーモンの再起動。`REBUILD_PACKAGES` は既定の `0` のままにする。
確認は `emacsclient -e t` が `t` を返すこと）。
`REBUILD_PACKAGES=1` を付けるのは、Emacs 本体を作り直したときだけ。
途中で失敗したら、そこで止まり、デーモンは再起動されない。原因を報告する。push は、これとは別にユーザーの指示を待つ。
パッケージの更新: `straight-pull-all` → `make compile` → `make verify` → `make freeze` → コミット。
キャッシュを消した作り直し: `make reload` → `make thaw` → `make compile`。
`.elc` が無いと、自前のモジュールは毎回ソースを解釈実行し、JIT も働かない。電池駆動だと、設定（`core-native`）が
非同期の native-compile を止めるので、`make compile` で先に作る。

- tangle だけで完了としない。`git diff` と `git status` で、生成物の差分が想定どおりか確かめる。
- バッチの Emacs は straight のキャッシュを書き換える。専用のキャッシュ（`XDG_CACHE_HOME`）で実行するか、
  Makefile の対象（開始時に退避して戻す）を使う。

## 9. Working with the user

- ユーザーは日本語で、簡潔にやり取りする。短い確認（「続ける」など）は、再確認せず進めてよい。
  ただし §5 の Autonomy limits には当てはまらない。
- 生のエラーメッセージで届く修正指示は、確認の質問を先にせず、そのまま修正の仕様として扱う。
- `README.org` を編集したら、`AGENTS.md` の事実（数、構成図、`make` のターゲット、コーディング規則）が
  無効になっていないか確かめ、同じ変更の中で直す。迷ったら実際のコードで確かめる。
- 作業の終わりに、5 項目を 1〜2 行ずつ報告する: **Changed**（変更した Org の節と再生成したファイル）、
  **Design**（理由）、**Generated**（tangle で生成・更新したファイル）、**Validation**（実行した検証と結果）、
  **Remaining**（未解決の問題、未実施の検証）。
