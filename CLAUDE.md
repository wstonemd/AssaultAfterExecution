# CLAUDE.md — AssaultAfterExecution

研究「死刑執行報道後の第三者行為による重症外傷の短期変化」(JTDB、差分の差分法)の解析プロジェクト。
JTDB_DatasetPrep(上流)の canonical データを**読むだけ**の下流プロジェクト。

## 仕様書と参照文書

- 仕様書は `./SAP.md`(第1.3版、2026-12-28)。変数の定義は SAP 第7節。
- 来院経路による限定はしない(SAP 第1.3版 第5節)。転院の症例も解析対象に含める。転院の列は記録として残すが、解析対象の判定には使わない。書かれていないことを独自に決めない。判断が必要な点は質問する。
- canonical の入口文書は `~/RProjects/JTDB_DatasetPrep/JTDB_Changes_and_Canonical_Summary.md`。
  変数仕様は同じフォルダの `CODEBOOK_<build>.md` / `.csv` で確認する。上流の他の md は読まない。

## フォルダ

- 作業フォルダ(このリポジトリ):`~/RProjects/AssaultAfterExecution/`
- データフォルダ(派生データの出力先):`~/Dropbox/Datahouse/AssaultAfterExecution/`
- canonical(読み取り専用)
  - Era1:`~/Dropbox/Datahouse/JTDB/2021/JTDB2021_SuppFix20260719.RData`(object `JTDB2021`、338,744 × 382、build 属性なし)
  - Era2:`~/Dropbox/Datahouse/JTDB/2025/JTDB2025_ReconcileFix20260922.RData`(object `JTDB2025`、230,528 × 444、`attr(,"build")` で版を確認)

## 守ること

- canonical ファイルと上流リポジトリは一切変更しない。読み込み前後で md5 を記録する。
- 症例単位のデータはリポジトリに置かない。派生データはデータフォルダに出力する(`.gitignore` でデータ類を除外)。
- **執行日は、白石の承認があるまでデータに結合しない**(SAP 第15節:計画を確定してから結合)。
- 各フェーズの前に計画を提示し、承認を得てから実行する。コミットも承認後。
- 変更を伴う作業の前に、必ず読み取り専用の確認を行う。
- 確認用スクリプトは base R で自己完結させ、`audit/` に置く(`Rscript --vanilla` で動くこと)。
- SAP からの逸脱が必要になったら、実行せずに理由を添えて報告する。
- 記録や CODEBOOK で確認できないことは推測で埋めず、「記録なし」と書く。
- 報告は平易な日本語で書く。確認事項は小出しにせず、まとめて一度に尋ねる。
- md ファイルは増やさない。恒久的な知識は本ファイル、セッション間の引き継ぎは `TaskGap.md` に集約する。例外は `report.md` だけ(下記)。

## 報告の規則(2026-12-28 制定)

- プロンプトの実行が終わるたびに、作業フォルダ直下の `report.md` に報告を書く。白石は `report.md` を読んでから次の指示を出す。
- `report.md` は毎回上書きする。ファイルは1つだけとし、日付入りの別名や追加の md は作らない。
- 画面への返答は「report.md に書きました」と要点の数行にとどめ、内容は `report.md` にまとめる。
- `report.md` だけを読めば状況が分かるように書く。画面の出力や以前の報告を参照させない。
- 平易な日本語で書く。症例単位のデータは載せず、集計値だけを載せる。
- 執行日を結合する前の段階では、執行日に関わる集計を載せない。

`report.md` の構成(この順で、毎回すべての見出しを置く)

1. 日時と、今回受けた指示の要約
2. 実施したこと
3. 結果(表や数値)
4. 作成・変更したファイルの一覧
5. SAP からの逸脱、または逸脱が必要と考える点(なければ「なし」)
6. 確認できなかったこと(「記録なし」として列挙)
7. 判断をお願いしたい点(まとめて一度に)
8. 次に行う作業の提案

## フェーズ

- 0:準備と読み取り専用の確認(済)
- 1:解析用データの作成と、執行日を使わない集計(日次件数、受傷日が使えない症例数、見込まれる精度)(実行済み、2026-12-28)
- 2:執行日一覧の作成(法務省発表から作成、白石が照合)、スタックの構築、除外規則の適用
- 3:主解析、副次解析、感度分析

## canonical を読むときの技術的な注意(フェーズ0で実測)

- **受傷日のタイムゾーンが Era で違う。**
  - Era1 `OnsetDate`:POSIXct、tzone 属性は空。中身は日本時間 0:00(= UTC 15:00)。
    日付にするときは `as.Date(x, tz = "Asia/Tokyo")`。既定(UTC)で変換すると**全行が1日前にずれる**。
  - Era2 `OnsetDate`(= `InjuryDate`、内容同一):POSIXct、tzone = UTC、時刻は 0:00。`as.Date(x, tz = "UTC")`。
- 施設ID `InstituteID` は Era1(整数 2–291)と Era2(8–9 桁の数値)で体系が別。連結できない。Era ごとに別施設として扱う。
- Era2 の患者キーは `UniqueID`。`sid` は患者キーではない。Era1 は `sid`。
- 2019 年は両 Era に症例がある(Era1 は 2019-05-28 まで)。同じ患者が両方に入りうるが突合はできない。SAP 第2節の境界で分ける:受傷日が 2018-12-31 までは Era1、2019-01-01 以降は Era2(Era2 の期間は 2024-12-31 まで。SAP 第4節)。
- Era2 の受傷日には 1905 年などの範囲外の値がある。修正・除外はしない(SAP 第12節)。どの窓にも入らない。
- 元の数値コードと canonical のラベルの対応は、改訂後の CODEBOOK(2026-12-28 改訂。Summary §10.4)の `notes` と `fill_rule` に載っている。外傷原因(`Ctrauma` / `CauseTrauma`)、来院経路(`Transfer`)、Era2 の受傷機転(`MT_` 41 列)、Era2 の院内死亡(`OutcomeHospital`)が対象。
- **Era1 の `OnsetWeekday` は使わない。** 全行が実際の曜日より1日後ろにずれている(CODEBOOK に記載の上流の不具合。訂正ビルドは未発行)。曜日は受傷日から作る。
- SAP 第12節により、CODEBOOK が勧める「範囲外の受傷日の NA 化」と「ISS2008 の 607 行の NA 化」は行わない。記録値のまま使う。

## 実行方法

```bash
Rscript R/01_PrepareDataset.R                        # 解析用データの作成(出力はデータフォルダ)
Rscript R/02_Phase1_Descriptive.R                    # 執行日を使わない集計
Rscript --vanilla audit/00_phase0_variable_check.R   # 確認用(base R、読み取り専用)
Rscript --vanilla audit/01_phase1_recheck.R          # フェーズ1の独立の数え直し
```

- パッケージは renv で管理する(`renv.lock` をコミット、`renv/library/` は除外)。フェーズ1のスクリプトは base R だけで書いてあり、lockfile に入っているのは R の版と renv だけ。パッケージを使い始めたら `renv::snapshot()` で記録する。
- `audit/` のスクリプトは `--vanilla` で動かす(renv を通さない)。
- データフォルダの出力:`cases.rds`(症例単位)、`facility_day.rds`(施設×日、1件以上ある日だけ)、`phase1_key_counts.rds`(照合用の集計値)、`log_*.txt`(実行ログ、集計値のみ)。
