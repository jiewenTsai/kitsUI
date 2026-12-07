# kitsUI: Shiny User Interface for 'kits'

English | [中文](README.zh-TW.md)

kitsUI is a Shiny interface for [kits](https://github.com/jiewenTsai/kits).
kits does all the computing. kitsUI only shows the screens, runs the checks and gives the downloads.

You work through four pages in order:

1. ① 資料 (Data): upload long-format data (several files at once, .csv.gz too) and tick the cohorts and waves of this round.
2. ② 題目校準 (Item calibration): with no item bank, the items are calibrated freely. With a fixed set, the old items are fixed
   at their bank values, only the new items are estimated, and drift is checked.
   「固定了哪些題」 (Fixed items) lists the status of every item and checks that the fixed values are identical to the bank.
3. ③ 連結 (Linking): the internal link (other cohort → reference cohort; in KIT, M36 → M03) and the external link
   (reference cohort → D; in KIT, M03 → D). Each link is made once and frozen. You pick the reference cohort in ① in the
   first round. With no anchor items that have D scores, the external link does not apply.
   The vertical linking plot adds the points of earlier rounds.
4. ④ 受試者評分 (Scoring): the scores of this round, the raw-score table and the item table, and the download of the new
   fixed set (zip). In the item table you can set the pass step (the lowest score that counts as a pass).

In the next round, upload the new waves and the fixed set of the last round, and start again at ①.
The last page, 「使用手冊」 (Manual), has every step with screenshots (the source is in `tools/manual/`).
Old parameters do not change, and earlier scores are not computed again.

You can tick several waves in one round. The waves of one scale go into one fixed calibration, and drift is judged on
them together. For waves you have already collected, tick them all at once; after that, tick only each new wave as it
comes in. The manual compares the two ways and shows how kitsUI handles them, under 「任務二 → 一次加好幾波」
(Task 2 → Adding several waves at once).

## Simple mode (簡易模式)

The 「簡易模式」 (Simple mode) tab (from 0.9.0) is for people who do not need the KIT workflow (fixed sets, rounds,
links) and know no psychometrics.

1. Upload a wide table: one row per person and occasion, one column per item (or use the demo data: four waves of
   emotion expression).
2. Pick the id column, the wave column and the item columns. With many columns, type the start of
   the item names (for example emo) and press 「勾開頭是這個的欄」 (Tick the columns that start with
   this). Missing-value codes (for example 99) go in 「遺漏值代碼」; a new file clears the codes of
   the last one, and codes an SPSS file labels as missing (90 and above, or negative) are filled
   in.
3. Press 「開始計算」 (Start).

All items are calibrated at once with the partial credit model (CML). Items not given in a wave are missing by design.
The common items put all waves on one scale. For example, emotion expression has five items in G1–G3 and four in G4,
and three of them are common: keep all items.

Before you press Start, a design plot shows which items each wave answered. The results come in two
parts; the less used tables are folded away:

1. 「題目」 (Items): a Wright map (abilities and item steps on one scale), item fit (0.6–1.4), and
   the item parameters (folded). Stability of the common items across waves follows. There is one
   rule: a step difference between two waves of at least 0.43 logits that is significant at .05 is
   「注意」 (Check). This is the ETS category A boundary in logits; the LR test is for reference
   only. When every item passes, this part stays folded; when an item is marked, it opens with the
   ways to handle it.
2. 「每個人的能力值」 (Ability of each person): the median (P25 to P75) of each wave, and the ability
   (WLE) of each person, one row per person (wide format, ready for SEM). The raw-score table of
   every response combination is folded below.

After the downloads and the R code, two folded blocks: 「接下來：成長模式」 (Next: growth model;
lavaan code for a latent growth model, with a method paragraph to paste), and 「名詞小辭典」
(Glossary; each term with its English name, abbreviation, reference and formula).

The tab 「測驗資訊」 (Test information), next to the simple mode, shows the result of the last run,
one row per wave: items, persons, the shares of zero and perfect scores (floor and ceiling; a note
above 5%, a warning above 15%), Cronbach's α and McDonald's ω of the raw total score (omega total
from a one-factor model on the covariance matrix, as in JASP; both use the persons who answered
every item, `n_complete`), the person separation reliability, and `ability_rel`, the reliability
of the estimated abilities (Bechger et al., 2003; `bechger` of `summary(item, data = )$reliability`
in kits, computed from the item parameters and the estimated ability distribution of the wave,
with no retest data). One score, one reliability: report ω with the raw total score and
`ability_rel` with the WLE. The hint under the table cites studies for each; separation is a
reference only. The tab also gives the lavaan code for the single-indicator reliability
correction (SI), with each error variance fixed at (1 − `ability_rel`) × Var(WLE), and a method
paragraph. `ability_rel` needs the item parameters and the item responses, so the tab takes only
the simple-mode result, not a score file with abilities and SEs.

To compute the abilities, set 「計算能力值時用哪些題」 (Items used for the abilities) in part 2 to
「全部的題都算」 (All items, the default) or 「排除某些題」 (Exclude some items), for example a common
item that is not stable. The item parameters stay those of the joint calibration, so the abilities
stay on the same scale.

Downloads: each table as CSV, and a zip with a method paragraph (Chinese and English), the references and the R code.
The page shows the rules and the references under 「判斷依據與文獻」 (Rules and references).

## Changes in each version

See [NEWS.md](NEWS.md).

## New in 0.4.0

This version lets data from outside KIT (for example, cohorts not named M03 or M36, or scales that are not
developmental) go all the way through. KIT data work as before: for the demo data, the item banks, links and scores of
the two rounds M03 + M36 are identical to 0.3.12 (only the text of the drift log changed, see below).

- ① You can pick the reference cohort. In the first round, pick it under 「這一回合的世代與波次」 (Cohorts and waves of
  this round). The default is M03 when the data have M03, otherwise the first cohort.
  The reference cohort is written into the fixed set. Later rounds keep it, and you cannot change it. The titles and
  notes of ③ and ④ use the real cohort names. With several cohorts, each cohort and each domain has its own internal
  link to the reference cohort, and ③ has an overview table.
- The external link (to D) is made only when the reference cohort has anchor items with D scores
  (`kits::gsed_anchors`: lan, motor, cog).
  With no anchor items, ③ says 「不適用」 (Does not apply). This is not an error. In ④, the final score in the score
  table is `ref_score` on the scale of the reference cohort (instead of an empty `d_score`).
- The VERSION file of the fixed set now has the SHA-256 of each file (`Checksums`). kitsUI checks them on upload.
  A fixed set that was changed is stopped first; you can press
  「仍然使用這個固定檔（我知道它被改過）」 (Use this fixed set anyway, I know it was changed).
  Fixed sets from 0.3.12 and earlier still load, and the fixed set info says 「沒有核對碼」 (No checksums).
  Only files in the root of the zip (or in its only folder) are read. A file with the same name in a subfolder
  (for example `old/bank.csv`) no longer overwrites the real file.
- ① The unit of the wave (wave_m): months (age at testing, the default), years, or wave number. You pick it in the
  first round, and it is written into the fixed set (`WaveUnit` in VERSION).
  When the unit is not months, kitsUI does not borrow the item bank of another cohort by age, and the item table does
  not compute age50. Earlier fixed sets are read as months.
- ② When one scale stops, you can set only that scale to 「這一回合不做」 (Skip this round). The other scales finish and
  the fixed set is made. A skipped scale is not calibrated, its item bank and links do not change, and checks.csv
  gets an `excluded` row. The red box of a stopped scale has a one-click button
  「這一回合不做…，再校準一次」 (Skip … this round and calibrate again).
- ② When this round has too little information to estimate (for example, each row has only one item left that can be
  estimated, or fewer than 2 steps can be estimated), the red text says so plainly:
  「tsupport B82 這一回合資訊不足，無法估計（…）。按「這一回合不做」跳過這個量尺；題庫與連結不會改變。」
  (tsupport B82 has too little information this round to estimate (…). Press 「這一回合不做」 to skip this scale; the
  item bank and links do not change.) The original kits message is shown below it.
  kitsUI does not force an estimate, and does not switch drifting or new items to bank values. It skips the scale only
  when you press the button. After you press it, the `excluded` row of checks.csv says
  "insufficient information to estimate: …", and the summary and scale overview of ② and the fixed set note of ④
  say that this scale was skipped for too little information. When a scale stops for other reasons (a problem in
  the data), nothing changes.
- ② When the data of this round cannot judge drift (fewer than 2 items can be calibrated freely, or fewer than 3 steps
  have enough people above and below), the bank items are fixed at their bank values and flagged instead of stopping
  (checks.csv records `drift not judged, kept fixed`).
- ② The default of 「可固定的題少於幾題」 (Flag when fixable items are fewer than) depends on the number of items of the scale:
  min(5, half the items). It is still 5 for the long KIT scales, so short scales with 4 or 5 items are not flagged every
  round.
- ② Common English errors of kits are now shown in plain Chinese. The original kits text is in the expandable
  「kits 的原文」 (Original kits message).
- ② The drift table now explains the two lines: the judging line (drawn from all judged steps) and the final line
  (drawn after removing the drifting steps).
  New columns: `steps`, `steps_judged` (number of judged steps), `steps_dropped` (removed steps), and
  `max_dist_judging` (the largest distance of a judged step from the judging line; this is the number used to judge).
  `max_abs_resid` of kits is renamed `max_dist_final`. It includes steps that were not judged and is computed from the
  final line, for reference only.
  Under the table is the boundary of this scale (2 × the SD of the residuals). The log now reads, for example,
  「第 3 步離判斷用的線 0.40 logit，超過界線 0.31 logit」 (Step 3 is 0.40 logits from the judging line, beyond the
  boundary of 0.31 logits).
  The judgment itself did not change.
- Cohort names can contain spaces (for example "C 1"), and domain names can contain commas.
- ① Reading files:
  - A CSV that is neither UTF-8 nor Big5 (for example Latin-1) no longer crashes R. Instead, kitsUI explains how to
    save it in Excel as "CSV UTF-8".
  - Columns outside the data format are removed, and kitsUI lists them.
  - Rows with an empty wave_m are left out, with a note of how many.
  - Scores that look like missing codes (for example 95–99 on a 0–3 item) get a warning that points to
    「遺漏值處理」 (Missing values) in kitJoin.
  - Empty files, files with only column names, semicolon or tab separators, and upper-case column names all get a
    clear message.
- The creation date of the fixed set is the date in Taiwan.
- 0.3.12 can read fixed sets written by 0.4.0 (tested with 0.3.12):
  for a KIT fixed set (reference cohort M03, unit months, no spaces in cohort names), the item bank, links and logs
  that 0.3.12 reads are the same as those 0.4.0 reads, and the scores of the next round are the same too. But 0.3.12
  does not check the Checksums.
  Do not give a fixed set that uses new 0.4.0 features to an old version: 0.3.12 can read it, but ignores `WaveUnit`
  (it treats everything as months, and its next fixed set drops this line), still accepts only M03 for internal and
  external links, and stops in the next round on scales whose cohort names contain spaces. Everyone should move to
  0.4.0.
- The code font is now JetBrains Mono (it was M PLUS Code Latin), in the app and in the manual.

## New in 0.3.8

- ② The result of each scale now starts with 「固定了哪些題」 (Fixed items).
  Each item has one status: 固定（沿用題庫） (fixed, from the bank), 固定（不判斷偏移，沿用題庫） (fixed, drift not
  judged, from the bank), 偏移 → 新版本 (drift → new version), 新題（這一回合估計） (new item, estimated this round),
  這一回合拿掉 (removed this round), 自由校準 (free calibration).
  A check line sits on top, for example 「固定的 N 題、M 個步驟，參數和題庫完全相同（最大差 0）」 (The N fixed items, M
  steps, have parameters identical to the bank (largest difference 0)).
  If any fixed step differs from the bank, this line becomes a red box.
  The fixed items are under 「看全部固定的題」 (Show all fixed items); in the first round, which is a free calibration,
  it says 「看全部自由校準的題」 (Show all freely calibrated items). You can download the whole table as CSV.
- The plots of ② now include 「偏移把關圖」 (Drift check plot).
  The x-axis is the threshold from the free trial calibration of this round (before fixing). The y-axis is the
  threshold in the item bank (the fixed value).
  The dashed line is the judging line, and the grey band is the allowed range. The solid line is the line after the
  drifting steps are removed.
  Blue is fixed, grey diamonds are items fixed without judging drift, orange crosses are drift → new version, and
  grey open circles are steps that were not judged.
- The order of calibration: first fix no item and run a free trial calibration on this wave only.
  Compare the trial thresholds with the bank thresholds; steps too far from the mean/sigma line are drift.
  Items without drift are fixed at their bank beta, so after fixing their thresholds equal the bank.
  Drifting items get a new version (for example `lanc09_rR2`) that is estimated again from this wave. Last comes the
  fixed calibration.
  So drift is judged before fixing, and fixed items cannot drift.
- kitsUI compares thresholds, not beta. The betas of the steps of one item move together and can change order.
  Thurstonian thresholds are more stable and easier to read.
- ④ The item table now has 「通過步驟」 (Pass step): the lowest score that counts as a pass. The default for each item
  is 1.
  From 0.3.9 it is a collapsed section: pick items, enter the pass step, and press 「套用到選的題」 (Apply to selected
  items). The section opens by itself when any item is not 1.
  With many items, upload a CSV (item_id, step) under 「用檔案設定」 (Set from a file), or download the template first.
  「全部改回 1」 (Reset all to 1) goes back to the default.
  The item table has a new column `step`, and the three thresholds and age50 are computed from it.
  Red text means a setting was not applied. Orange text means an item is not in this round; the setting is kept for
  later rounds.
  Calibration, linking and scores use all scores and are not affected. The pass rates in the response design plot of ①
  also use it.
  For example, use it when a later cognitive item is scored 0–4 and only 3 or more counts as a pass.
- age50 is computed only from the data of this round: at least two waves, the pass rate crosses 50%, and inside the
  age range of the data.
  With only one wave it is empty; kitsUI does not extrapolate.
- ③ Vertical linking plot: it can now be drawn for a round with only one cohort (for example, M03 at 84 months
  borrowing the M36 item bank).
  The points of earlier rounds come from the wave summary in the fixed set, converted with the current links. The plot
  tells this round apart from earlier rounds.
  Fixed sets from before 0.3.8 have no summary. It appears from the next round on, or after you rerun the earlier
  rounds with this version.
- The fixed set has two new files: `wave_summary.csv` and `pass_steps.csv` (see "Fixed set" below).
- 0.3.6–0.3.7: ① has a 「開啟 kitJoin」 (Open kitJoin) button when an upload fails; the code font is M PLUS Code Latin;
  ③ the independent check of the internal link (kits_link_check()) is collapsed by default.

## Fixed set

The `kitsui_fixed_R1.zip`, `kitsui_fixed_R2.zip`, … downloaded on page ④ are one and the same ruler.
You must upload it in the next round. Do not unzip it, edit it and zip it again: VERSION records the SHA-256 of each
file, and a changed file is stopped on upload.

| File | Content |
| --- | --- |
| VERSION | Version, creation date, names of the rounds, reference cohort (picked in the first round), scales, data files of each round (md5), unit of the wave (`WaveUnit`, from 0.4.0; no such line means months), SHA-256 of each file (`Checksums`, from 0.4.0) |
| bank.csv | Item bank: beta and standard error of each step of each item of each scale |
| versions.csv | Item versions: the original item id and the new item id of drifting items |
| waves.csv | The waves calibrated in each item bank |
| wave_summary.csv | For each scale, cohort and wave: number of people, P25, median and P75 of the ability (on the calibrated scale), and the median real age in months (from 0.3.11); summaries only, no personal data |
| pass_steps.csv | Pass steps; items not listed use 1. Kept for the next round; a new version uses the setting of its original item |
| links.csv | Points and settings of the links |
| checks.csv | Check log of each round (from 0.4.0 also `excluded`: scales skipped this round; `drift not judged, kept fixed`: drift could not be judged, fixed at the bank values) |
| README.txt | Notes on the fixed set |

- The fixed set accumulates: the fixed set of R2 already holds the item banks, links and waves of R1. For R3, upload
  only the fixed set of R2.
- The contents of the fixed set and README.txt are in English, so they never show as garbled text.
  CSV files that hold Chinese (for example your own Chinese item ids or domain names) are written with a UTF-8 BOM, so
  Excel opens them correctly.
  The app screens are still in Chinese.

## Install and run

```r
install.packages("pak")
pak::pkg_install("jiewenTsai/kitsUI")   # also installs kits and kitDesign, and updates packages that are too old
kitsUI::run_kitsui()
```

If `pak` fails, use `remotes` instead (`upgrade = "always"` is needed to update packages that are too old):

```r
install.packages("remotes")
remotes::install_github("jiewenTsai/kitsUI", upgrade = "always")
```

On Windows you can also double-click `run.bat`. The first time, it installs the packages it needs. Each later time,
it checks the versions and updates packages that are too old (against the minimum versions in DESCRIPTION).
If it says 「bslib 版本太舊」 (bslib is too old), run `install.packages("bslib")` in R and open it again.
Downloading plots (HTML) needs pandoc, which comes with RStudio or Quarto.

## Data format

Long format: one row is the response to one item at one visit (one child at one wave).

If your data are in wide format (one column per item), have different column names, or have scores that do not start
at 0, convert them first with 「kits 作答檔」 (kits response file) in
[kitJoin](https://jiewentsai-kitjoin.share.connect.posit.cloud/), then upload (local version: run
`kitJoin::run_kitjoin()` in R; the data stay on your computer).
The upload notes and the red messages on page ① also have an 「開啟 kitJoin」 (Open kitJoin) button.

| Column | Required | Meaning |
| --- | --- | --- |
| visit_id | yes | Visit id, different for each child at each wave |
| subj_id | no | Child id |
| cohort | yes | Cohort, for example M03, M36; names can contain spaces |
| sex | no | Sex |
| wave_m | yes | Wave. In KIT, the age at testing in months; it can also be years or a wave number (pick the unit in ① in the first round) |
| age_m | no | Real age in months |
| item_id | yes | Item id |
| item_score | yes | Score, an integer starting at 0 |
| domain | yes | Domain, for example lan, motor, cog |

You can download an example file of the columns on page ①.
The external link uses the anchor items of `kits::gsed_anchors`, so the domain names must match them (lan, motor,
cog).
When the reference cohort has no anchor items (for example, a scale that is not developmental), the external link does
not apply, and the scores stay on the scale of the reference cohort (`ref_score`).

## Cloud deployment

`app.R` is the main file for Posit Connect Cloud, and `manifest.json` records the package versions.
After you add or remove files in `R/`, or update packages, make `manifest.json` again:

```r
rsconnect::writeManifest(appPrimaryDoc = "app.R")
```

Upload only de-identified data to the cloud version.

## License

GPL-3.
