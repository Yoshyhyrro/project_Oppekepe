# oppekepe — おっぺけぺー節 DSL → Linux MIDI 2.0 コンパイラ
```markdown
# oppekepe — おっぺけぺー節 DSL → Linux MIDI 2.0 コンパイラ

川上音二郎「オッペケペー節」(1889) をはじめとする、
**現存データが少ない邦楽・口承芸能**を構造化DSLで記述し、
Linux MIDI 2.0 / ALSA rawmidi へ出力するツールチェインです。

```
.song (DSL)
  └─ src/lexer.mll (ocamllex)
  └─ src/oppekepe.mly (menhir)
    └─ Ast.song
      └─ src/midi2.ml → /dev/snd/midiC*D*  (ALSA MIDI 1.0互換出力)
            → oppekepe_out.mid    (SMF, デバッグ用)
```

## セットアップ（Linux 推奨）

```bash
# OCaml 開発ツール
opam install dune menhir

# ALSA 開発ヘッダ (Debian/Ubuntu 系の例)
sudo apt install libasound2-dev

# ビルド
dune build
```

注意: `alsa` は通常 opam パッケージではなく OS 側のライブラリです。Windows 環境では `/dev/snd/*` デバイスは存在しないため、リアルタイム演奏は Linux 上で実行してください。

## 使い方（現プロジェクト構成に合わせた推奨コマンド）

```bash
# ALSA リアルタイム演奏（dune 経由で実行、入力ファイルは data/ に移動済み）
dune exec -- ./bin/main.exe -- data/oppekepe.song

# SMF ファイル生成 (DAW 読み込み用)
dune exec -- ./bin/main.exe -- --smf --out out.mid data/oppekepe.song

# ALSA デバイス指定例
dune exec -- ./bin/main.exe -- --device /dev/snd/midiC1D0 data/oppekepe.song
```

```
TEMPO 160 KEY Dmin

SECTION:
  VERSE "権利幸福きらいな人に"
  CHANT oppekepe
  END
```

| トークン      | 意味                        |
|---------------|-----------------------------|
| `TEMPO <int>` | テンポ (BPM)                |
| `KEY <ident>` | 調 (Dmin / Amin / Emin ...) |
| `SECTION:`    | セクション (番) 開始        |
| `VERSE "..."` | 歌詞行 → 音符列に変換       |
| `CHANT <id>`  | 囃子詞パターン参照          |
| `END`         | セクション終止              |

## MIDI 2.0 UMP について

`midi2.ml` は UMP (Universal MIDI Packet) 32-bit フォーマットで  
ノートイベントを構築します。現在は **MT=0x2 (MIDI 1.0互換)** を使用し、  
ALSA rawmidi `/dev/snd/midiC*D*` へ直接書き出します。

MT=0x4 (MIDI 2.0 Channel Voice) への拡張ポイントは  
`make_ump_note_on` / `make_ump_note_off` 関数に集約してあります。

## 今後の拡張

- [ ] 三味線・箏の音高マップ精緻化
- [ ] ALSA Sequencer API 対応 (タイミング精度向上)
- [ ] MT=0x4 MIDI 2.0 完全対応
- [ ] 民謡・祭囃子への DSL 拡張 (`KUCHI "タン" / "ドン"` など)
- [ ] LLM補助による歌詞→音高推定パイプライン
