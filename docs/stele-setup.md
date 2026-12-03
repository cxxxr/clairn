# Stele を真っさらな環境で使えるようにする

Stele(Common Lisp で書いたデスクトップアプリを Clairn が描く仕組み。[desktop-apps.md](desktop-apps.md))を、
何も入っていない Linux のマシンで使えるようにする手順。Ubuntu 26.04(x86-64)で確かめた。macOS(arm64)でもテストは
通るが、この文書と配布の道具は Linux だけを扱う。

SBCL で開発する(`stele new`、`stele run`、SLIME)だけなら、要るのは SBCL、Quicklisp、共有ライブラリと Clairn だけで、
1、3、4、5、6 の前半で済む。配る実行ファイルを作る(`stele build`)ときに、clysm、Node.js、GCC を足す(2 と 4 の後半)。

## 何が要るか

| もの | 何に使うか | `stele run` | `stele build` | 作った実行ファイル |
|---|---|---|---|---|
| git、curl | Clairn と Quicklisp(と clysm)を取ってくる | 最初だけ | 最初だけ | |
| SBCL(2.6.0 で確かめた) | 開発中にアプリを動かす。clysm のコンパイラも SBCL で動く | 要る | 要る | |
| Clairn | エンジン、Stele のフレームワーク、`stele` コマンド | 要る | 要る | |
| clysm | ネイティブの実行ファイルを作るコンパイラ | | 要る | |
| Quicklisp(`~/quicklisp`) | Clairn が使うライブラリ(cl+ssl、cffi など)を取ってくる | 要る | 要る | |
| Node.js 24 | clysm がビルドするときに Wasm のイメージを動かす | | 要る | |
| GCC(15 で確かめた) | clysm が出した C を実行ファイルにする。15 より前は末尾呼び出しが普通の呼び出しになる(動くがスタックを多く使う) | | 要る | |
| SDL3、SDL3_image | ウィンドウ、入力、画像 | 要る | | 要る |
| FreeType、HarfBuzz、fontconfig(`fc-match`) | 文字を描く | 要る | | 要る |
| OpenSSL 3、zlib | HTTPS、圧縮 | 要る | | 要る |
| libX11 | X11 で動かすとき(Wayland なら要らない) | あれば | | あれば |
| 日本語のフォント(Noto Sans CJK など) | 日本語を描く | 要る | | 要る |
| zenity と xdg-desktop-portal | `message-box` とファイルのダイアログ | あれば | | あれば |
| メモリ 8 GB 以上 | ビルドは 3 GB 以上を使う | | 要る | |

## 1. OS のパッケージ

```sh
sudo apt install git curl build-essential sbcl \
  libsdl3-0 libsdl3-image0 libfreetype6 libharfbuzz0b fontconfig libssl3t64 zlib1g libx11-6 \
  fonts-noto-cjk zenity xdg-desktop-portal
gcc --version     # 15 を勧める(Ubuntu 26.04 の既定は 15)
```

デスクトップ環境の入ったマシンなら、SDL3 と zenity 以外はたいてい入っている。

## 2. Node.js 24(`stele build` を使うときだけ)

Ubuntu 26.04 の `apt` の `nodejs` は 22 なので、[nodejs.org](https://nodejs.org/) の 24 の Linux x64 版を入れる。

```sh
V=24.22.3        # https://nodejs.org/dist/latest-v24.x/ にある版
mkdir -p ~/.local/lib/nodejs ~/.local/bin
curl -fsSL https://nodejs.org/dist/v$V/node-v$V-linux-x64.tar.xz | tar -xJ -C ~/.local/lib/nodejs
ln -sf ~/.local/lib/nodejs/node-v$V-linux-x64/bin/node ~/.local/bin/node
node --version   # v24...(~/.local/bin が PATH の先にあること)
```

## 3. Quicklisp

Clairn は `~/quicklisp/setup.lisp` を読むので、`~/quicklisp` に入れる(既定の場所)。

```sh
curl -fsSLO https://beta.quicklisp.org/quicklisp.lisp
sbcl --non-interactive --load quicklisp.lisp --eval '(quicklisp-quickstart:install)'
rm quicklisp.lisp
```

## 4. Clairn(と clysm)

```sh
mkdir -p ~/src
git clone https://github.com/cxxxr/clairn ~/src/clairn
git clone https://github.com/cxxxr/clysm ~/src/clysm      # stele build を使うときだけ
```

Clairn はどこに置いてもよい。clysm は `~/src/clysm` に置くか、環境変数 `CLYSM` にそのディレクトリ(か `bin/clysm`)を
設定する。Clairn の submodule(`third_party/html5lib-tests`)は Clairn のテストにだけ使うので、要らない。

## 5. `stele` コマンドを PATH に通す

```sh
ln -s ~/src/clairn/bin/stele ~/.local/bin/stele
stele help
```

## 6. 動くか確かめる

```sh
cd ~/work                      # 好きな場所
stele new hello
cd hello
stele run                      # ウィンドウが開く(閉じれば終わる)
```

- 最初の `stele run` は、Quicklisp からライブラリを取ってきて Clairn をコンパイルするので、数分かかる(インターネットが要る)。
  2 回目からは数秒で開く。
- 開発中は `stele run --watch`(保存したら反映)。使い方は `hello/README.md` と [desktop-apps.md](desktop-apps.md)。

ネイティブの実行ファイルにする:

```sh
stele build -O 1               # build/hello。-O 1 は C のコンパイルが半分ほどの開発向け
./build/hello
```

- 最初の `stele build` は、clysm のコンパイラのイメージを SBCL で作るので、さらに数分かかる。
- 毎回すべてをコンパイルするので、6〜9 分と 3 GB 以上のメモリを使う。進み具合とエラーは `build/hello.log`。
- 配るときは `stele build`(`-O 2`)のあとで `stele package build/hello dist --name hello`
  (AppDir、`install.sh`、tar.gz。`--appimage` は `appimagetool` があるとき)。

## 7. SLIME や Lem から読む

`stele new` は、このマシンの Clairn の場所を書いた `asdf.conf` もプロジェクトに作る(`.gitignore` に入っている)。
`.asd` は、ASDF が Stele のシステム `stele` を知らないときにこれを読むので、`stele run` を使わずに読める
(Stele のフレームワークは素の SBCL で読める。clysm は要らない)。

```lisp
(asdf:load-asd #p"~/work/hello/hello.asd")
(asdf:load-system "hello")
```

ウィンドウも REPL から開ける(Lisp のメインスレッドで開くので、SLIME や Lem の REPL はそのまま使える。
端末の REPL からは閉じるまで戻らない):

```lisp
(asdf:load-system "stele/dev")
(stele/dev:run "hello" :watch t)
```

clone した直後など `asdf.conf` がないときは、一度 `stele run` か `stele build` を実行すると作られる。
ウィンドウを開いたまま SLIME から評価するには `stele run --swank 4005` で動かして `M-x slime-connect`。

## 8. 日本語入力

fcitx5 か IBus が動いていれば、入力欄で日本語を入力できる(変換中の文字はアプリの中に下線付きで出る)。

## 9. 作った実行ファイルを別のマシンで動かす

実行ファイルにはアプリのコードとスタイルシートが入っていて、配る先に SBCL、Node.js、GCC、Clairn、clysm は要らない。
要るのは表の「作った実行ファイル」の列の共有ライブラリとフォントだけ。配る先にないものは `stele package` の
`--lib SONAME`(共有ライブラリ)と `--font FILE`(フォント)で一緒に入れられる。

## うまくいかないとき

| 出たもの | 原因と直し方 |
|---|---|
| `Unable to load any of the alternatives: ("libSDL3.so.0" ...)` | 共有ライブラリがない。1 のパッケージを入れる |
| `~/quicklisp/setup.lisp` がない | 3 の Quicklisp を `~/quicklisp` に入れる |
| `stele: build: no clysm in ... (set CLYSM to its directory)` | clysm が `~/src/clysm` にない。clone するか `CLYSM` を設定する |
| SLIME で `Component "stele" not found` | `asdf.conf` がない。プロジェクトで一度 `stele run` を実行する |
| `stele build` が `node: not found` で止まる | 2 の Node.js 24 を入れ、PATH に通す |
| `stele build` が SBCL では動くコードで止まる | clysm がまだ扱えない書き方か依存ライブラリ。`build/NAME.log` を見る |
| 日本語が豆腐(□)になる | 日本語のフォントがない。`fonts-noto-cjk` を入れる |
| `Symbol "..." not found in the STELE/UI package` | Clairn が古い。`git -C ~/src/clairn pull` |
