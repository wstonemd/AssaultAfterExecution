# 死刑執行報道後の第三者行為による重症外傷の短期変化:日本外傷データバンクを用いた階層ベイズ差分の差分法

*Short-term changes in severe trauma caused by third-party violence after news reports of executions in Japan: a Bayesian hierarchical difference-in-differences analysis of the Japan Trauma Data Bank*

[English](#english)

## この保存について

このリポジトリは、**実データの解析の前に確定した統計解析計画書(SAP)と解析スクリプト**を公開保存するものです。

- SAP は第2.6版([SAP.md](SAP.md))です。
- SAP とスクリプトは、コミット `21ce61c` で確定しました。その後、リリース `sap-v2.6` までに足したのは、この README とライセンスの文書だけです。`git diff --stat 21ce61c sap-v2.6` で確かめられます。
- リリース `sap-v2.6` の時点で、実際の件数にはモデルを当てはめていません。執行年・前年×前・後の4セル別の件数と、効果の推定値も見ていません。スクリプトの動作は、人工的に作った件数で確かめました。
- この時点までに見ていたのは、執行日と結び付けない集計と、4セルを合わせた件数(第三者行為582例など)、施設数です。
- 計画の変更の経緯は、SAP の改版履歴に書いてあります。計画から外れた点があれば、日付と理由を記録して論文で報告します。

## データは含みません

**このリポジトリに、日本外傷データバンク(JTDB)のデータは含まれていません。** 症例単位のデータ、施設別のデータ、それらから作った解析用のデータは、今後もここでは公開しません。スクリプトを実データで動かすには、JTDB のデータを利用する手続きが別に必要です。

`reference/` にあるのは、死刑の執行日、祝日、執行日の判定の一覧で、患者の情報は含みません。

## 研究の概要

- 問い:死刑執行の報道後7日間に、第三者行為による重症外傷の発生は変化するか。
- 方法:執行があった年の前後7日間と、前年の同じ時期を比べる、階層ベイズ差分の差分法。
- 示すもの:発生が10%、20%、30%以上減る確率と、逆方向に同じ大きさで増える確率。有意差の考え方や、区切りによる判定は用いません。
- 範囲:執行という出来事の短期の変化だけを扱います。死刑制度の是非や、制度の存在そのものの効果を結論するものではありません。

## ファイル

| ファイル | 内容 |
|---|---|
| `SAP.md` | 統計解析計画書。研究の計画として正しいのは、このファイルです |
| `R/00_MakeHolidays.R` | 祝日の一覧(`reference/holidays.csv`)を、内閣府の CSV の写しから作る |
| `R/01_PrepareDataset.R` | JTDB のデータから解析用データを作る(執行日は使わない) |
| `R/02_Phase1_Descriptive.R` | 執行日を使わない集計 |
| `R/03_BuildStacks.R` | 日付だけを使うスタックの判定(読むのは執行日の一覧だけ) |
| `R/04_BuildCells.R` | 執行日の結合、施設の条件の適用、セルデータの作成。画面とログには、4セルを合わせた値と施設数だけを出す |
| `R/05_ModelFunctions.R` | 解析の関数(階層ベイズ差分の差分法)。`R/06_RunAnalysis.R` が読み込む |
| `R/06_RunAnalysis.R` | 解析の実行。既定は人工データ |
| `R/fn_StacksCells.R` | スタックの判定とセルの作成の関数 |
| `audit/00_phase0_variable_check.R` | SAP に必要な変数の確認(読み取り専用、集計値だけを出す) |
| `audit/01_phase1_recheck.R` | 執行日を使わない集計の、独立の数え直し |
| `audit/02_stack_recheck.R` | スタックの判定を、別の書き方で照合する |
| `audit/03_cells_recheck.R` | セルデータの、独立の数え直し(一致・不一致と不一致の数だけを出す) |
| `audit/04_placebo_recheck.R` | 偽の執行日の組が SAP 第17節の規則を満たすことを、別の書き方で確かめる |
| `reference/execution_dates.csv` | 執行日の一覧(2006年10月〜2024年、1執行日1行、氏名は載せない)。本研究で作成。出典は、国立国会図書館の保存ページにある法務省の会見概要、国会会議録、報道で、行ごとに記載 |
| `reference/holidays.csv` | 祝日の一覧(2006〜2024年)。内閣府「国民の祝日」CSV に、12月29日〜1月3日を加えたもの。`R/00_MakeHolidays.R` の出力 |
| `reference/source_syukujitsu_cao_20261228.csv` | 内閣府「国民の祝日」CSV(https://www8.cao.go.jp/chosei/shukujitsu/syukujitsu.csv )の写し。2026-12-28 取得、取得したままの内容(Shift_JIS) |
| `reference/stacks_provisional.csv` | 日付だけで判定したスタックの一覧。`R/03_BuildStacks.R` の出力 |
| `renv.lock`、`renv/` | R のパッケージの版の記録 |
| `.Rprofile`、`.gitignore`、`AssaultAfterExecution.Rproj` | R と git の設定 |
| `CLAUDE.md`、`TaskGap.md` | 作業の決まりと記録。以前の版の計画にもとづく記述が残っています |

`audit/` のスクリプトは、`R/` のスクリプトとは別の書き方で同じものを数え、結果を照合するためのものです。

## 動かし方

R 4.6.2、CmdStan 2.40.0 を使いました。パッケージは `renv::restore()` で入ります。`Rscript R/06_RunAnalysis.R` は、既定では人工データで動きます。ただし、人工データは、公開していない解析用データの構造(施設、スタック、期間などの列)を読み込み、件数の列を捨てて作ります。そのため、人工データで動かすときにも、JTDB から作った解析用データが必要です。スクリプトには、作成者のパソコン内のフォルダの場所がそのまま書いてあります。

このリポジトリのファイルだけで動くのは、`R/00_MakeHolidays.R`、`R/03_BuildStacks.R`、`audit/02_stack_recheck.R` です。

## ライセンス

- コード(`R/`、`audit/` のスクリプト):MIT License([LICENSE](LICENSE))
- 文書(`SAP.md`、この README など)と、本研究で作った一覧:CC BY 4.0([LICENSE-docs](LICENSE-docs))
- `reference/source_syukujitsu_cao_20261228.csv` は内閣府が公開している CSV の写し、`renv/` は renv パッケージが作るファイルです。これらには、それぞれの出典元の条件が適用されます。

## 連絡先

白石 淳(亀田総合病院 救命救急科)。ご質問は、このリポジトリの [Issues](https://github.com/wstonemd/AssaultAfterExecution/issues) へお願いします。

---

## English

### About this archive

This repository is a public archive of the **statistical analysis plan (SAP) and analysis scripts, finalised before the real data were analysed**.

- The SAP is version 2.6 ([SAP.md](SAP.md), in Japanese).
- The SAP and scripts were finalised at commit `21ce61c`. Only this README and the licence documents were added between that commit and release `sap-v2.6`; run `git diff --stat 21ce61c sap-v2.6` to check.
- As of release `sap-v2.6`, no model had been fitted to the real counts, and neither the counts in the four cells (execution year or previous year, before or after) nor any effect estimate had been seen. The scripts were tested on artificial counts.
- What had been seen by then: summaries not linked to execution dates, counts pooled over the four cells (for example, 582 cases of third-party violence), and numbers of hospitals.
- Changes to the plan are recorded in the revision history of the SAP. Any deviation will be reported in the paper with its date and reason.

### No data are included

**This repository contains no data from the Japan Trauma Data Bank (JTDB).** Patient-level data, hospital-level data and the analysis data sets derived from them will not be published here. Running the scripts on the real data requires separate permission to use the JTDB.

The files in `reference/` list execution dates, public holidays and the eligibility of execution dates. They contain no patient information.

### Study outline

- Question: does the occurrence of severe trauma caused by third-party violence change in the seven days after an execution is reported?
- Method: a Bayesian hierarchical difference-in-differences analysis comparing the seven days before and after each execution with the same period of the previous year.
- Reported quantities: the probabilities that the occurrence falls by at least 10%, 20% and 30%, and the probabilities of rises of the same size in the opposite direction. No significance testing or threshold-based verdicts are used.
- Scope: short-term changes after executions only. The study does not draw conclusions about the death penalty as an institution.

### Licence

- Code (scripts in `R/` and `audit/`): MIT License ([LICENSE](LICENSE))
- Documents (`SAP.md`, this README and others) and lists compiled for this study: CC BY 4.0 ([LICENSE-docs](LICENSE-docs))
- `reference/source_syukujitsu_cao_20261228.csv` is a copy of a CSV file published by the Cabinet Office of Japan, and `renv/` is generated by the renv package. The terms of their respective sources apply.

### Contact

Atsushi Shiraishi, Department of Emergency and Critical Care Medicine, Kameda Medical Center. Please use the [Issues](https://github.com/wstonemd/AssaultAfterExecution/issues) of this repository for questions.
