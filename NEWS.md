# kitsUI 1.0.18

* The `n_complete` note in 「估計能力值的信度」 (panel text, column description, manual) now says
  when alpha and omega fail: when one wave mixes different test forms, `n_complete` is usually 0 and
  alpha and omega cannot be computed, so use WLE with `ability_rel`. When everyone in a wave takes the
  same form (as in KIT), only the persons with missing answers drop out.
* New test: two forms in one wave give `ability_rel` equal to kits, `n_complete` 0 and NA alpha/omega.

# kitsUI 1.0.17

* ④ 受試者評分 has a new panel, 「估計能力值的信度」: one row per scale x cohort x wave with
  `ability_rel` (the reliability of the estimated abilities, rho^2_WLE; Bechger et al., 2003),
  `separation`, `var_wle`, `error_var` = (1 - ability_rel) x var_wle, and the same error variance
  for the final score (`var_score`, `error_var_score`, on d_score or ref_score; linking is linear,
  so the reliability is the same). As on the test information page, kits computes it
  (`summary(item, data = , type = "reliability")`, i.e. `kits_marginal_rel()`) with this round's
  item parameters: the fixed file's bank and this round's calibration, so a run with the official
  bank gets it too. Only the rows of that cohort and wave are used. It is computed when the panel
  is opened, and can be downloaded as `reliability_round_<round>.csv`. The note under the table:
  for single-indicator correction, the WLE goes with ability_rel; scores as the outcome of a
  growth model need no correction; separation is a reference only and is not used to correct.
* ④ checks: kits' `reliability, wave X` (1 - mean(se^2) / var(theta)) is now explained as
  「分離信度」, not ability_rel, and points to the new panel. Before, it said 「信度低」.
* ④ 「估計能力值的信度」 also lists the raw total score's (`raw`) `alpha` and `omega` (omega total),
  with `n_complete` (the people who answered every item of that wave), `var_sum` and
  `error_var_omega` = (1 - omega) x var_sum. They come from the same kits call
  (`summary(item, data = , type = "reliability")`); nothing is recomputed in kitsUI. The note:
  the WLE goes with ability_rel, the raw total score with omega (alpha is a reference); with
  several forms in a wave, n_complete can be much smaller than n, and then use the WLE.
* Manual: ④ has a section on the new panel (the later sections are renumbered).

# kitsUI 1.0.4

* Needs kits 1.0.2 (alpha and omega of the raw total score); Remotes and manifest.json point at
  `jiewenTsai/kits@v1.0.2`.
* Simple mode, an SPSS file uploaded as it is (codes 8888, 9999 still in the items): the red box
  says the items have 8888, 9999, that they look like missing-value codes, and what to type in
  「遺漏值代碼」. Before, it said fewer than 2 items could be computed "see below" with nothing
  below, and a note said 200 rows had no answers (they only became empty because every item was
  dropped). Which data can be computed does not change.
* Simple mode: an item column named like a person column (sex, age_m, cohort, subj_id...) gets a
  Chinese warning to untick it if it is not an item. The design plot is drawn for it; before, the
  plot's place showed kits' English error.
* Simple mode, a file with many columns (items not ticked first): type the start of the column
  names (for example emo) and press 「勾開頭是這個的欄」 to tick that scale's items, or 「全部取消」.
  The hint mentions SPSS variable labels only when the file has them.
* Test information: the hint under the table gives two ways to report reliability. (1) The usual
  way in the literature: the raw total score with omega (omega total, items treated as
  continuous), and alpha, the most common; both use only the people who answered every item
  (n_complete). A footnote says an ordinal omega (Green & Yang, 2009) exists but is not computed.
  (2) The way we recommend: the WLE abilities with the reliability of the WLE. separation stays as
  a reference.
* Test information: the column `bechger` is now `ability_rel` (估計能力值的信度, the reliability
  of the estimated abilities), on screen, in test_info.csv and in the zip. The texts say
  「估計能力值的信度」 instead of 「Bechger 信度」 (the software's "WLE reliability" is a different
  number); the method paragraph still cites Bechger et al. (2003). Its place and values do not
  change.
* Test information: the hint cites the literature instead of "we recommend": studies that report
  alpha or omega for the raw total score, why omega rather than alpha, an example of correcting IRT
  abilities with a single indicator, and studies that fix the reliability at .80 or .90 without
  saying why. One score, one reliability: the total score with omega, the WLE with the reliability
  of the estimated abilities. The references are listed under 「文獻」.
* Simple mode: changing the data (another file, or the demo) clears the missing-value codes of
  the last file. For an SPSS file, the codes its value labels mark as missing (90 and above, or
  negative) are filled in, and the note says so. Before, the codes of the last file stayed and
  could blank valid values of the new one.
* ① data page (demo data): the hint says to tick every wave (「全選」, as the manual) to do it in
  one go, or M03 at 3 months only to practise adding one wave a round (task 2).
* Test information: alpha and omega come from kits (1.0.2). omega is now fitted by maximum
  likelihood on the covariance matrix, so it is the reliability of the unweighted total score (as
  JASP's omega); before, it used the correlation matrix (the sum of standardized items), which
  gives a slightly different number (for example .689 against .707). Loadings keep their signs (a
  reverse-coded item lowers omega, as it lowers the total score's reliability). The column names
  and their order in test_info.csv do not change.
* Manual: a section on simple mode and test information; the version lines are current, and the
  footer says the screenshots of the two tasks are from 0.8.2.

# kitsUI 1.0.3

* run.bat uses the newest R on the computer. Before, it took the R the registry or PATH named
  first, which can be an older R that the R installer left as the default (a computer with R 4.5.3
  and 4.6.2 used 4.5.3). The new `scripts/find_r.ps1` looks at every R in the registry and in the
  usual folders and prints the one with the highest version; the kitverse installer follows the
  same rule. When PowerShell is blocked, run.bat searches in the old order.
* `scripts/run_app.R` installs the other packages from the same place as the kitverse installers:
  pre-built packages from Posit Package Manager on Windows and Ubuntu, CRAN elsewhere. CRAN's
  Windows pre-built packages can be a day or two behind their source (openssl, S7, lavaan), and
  without Rtools R then installed the older version.
* Remotes point at kitDesign 0.11.1 (`jiewenTsai/kitDesign@v0.11.1`), which opens the Windows
  browser when the app runs in WSL.
* No change to the app.

# kitsUI 1.0.2

* Simple mode: 「開始計算」 no longer runs the structural validity (one-factor CFA per wave). The
  test information tab has a button 「計算結構效度」 for it. With many items the CFA took minutes
  and a lot of memory (about k^4 / 4 numbers for k items): a student with 197 items had the app
  killed for running out of memory. A wave with more than 60 items now gets only the eigenvalues
  and the parallel analysis, and the method paragraph says so (no CFA sentences or references).
* Simple mode estimates, before 「開始計算」, how long the calibration takes. CML computes each item
  pattern (the set of items a person answered) separately, so scattered missing responses on many
  items make it slow: about patterns x steps^3 when every pattern has nearly all items. Forms (each
  person one form of a few items) stay fast: 93 items of 0-2 in 10 forms with 2% scattered missing
  calibrate in 5 seconds. Over a minute, the check says how long; over 20 minutes or 8 GB of
  memory, it stops and asks to calibrate the scales one at a time (197 items of 1-5 with 9% missing:
  about 28 hours and 145 GB). The hint under 「開始計算」 no longer promises under a minute.
* Simple mode, 「分開估計」: when only one pair of waves is flagged for an item, the default is the
  later wave (G2–G3 → G3). Before, both waves were split, the new item still differed between
  them, and pressing the button again gave the same result.

# kitsUI 1.0.1

* run.bat installs the KIT packages (Remotes) from the KIT release on GitHub, the same tarballs
  the kitverse installers use. These downloads do not go through the GitHub API, so a room of
  people opening the app at once does not hit its limit of 60 requests an hour. The packages they
  need come from CRAN first. When the release cannot be downloaded or installed, run.bat falls back
  to `remotes::install_github()` as before. `scripts/run_app.R` is the same file in kitJoin and
  kitsUI.
* No change to the app.

# kitsUI 1.0.0

kitsUI 1.0 runs on the kits 1.0 study container and needs kits (>= 1.0.0). The code for
kits 0.3x is gone. On the demo data the numbers are the same as kitsUI 0.9.9 with kits 0.35.0
(thresholds, bank, waves, wave summary, links, scores).

* Rounds, links and scores use the kits study: `update(study, data =, details = TRUE)` for a
  round, `update(study, anchors =, link =)` for a link, and the kits queries
  (`as.data.frame(what =)`, `summary()`, `predict()`) for the tables. Anchors come from
  `kits::gsed_anchors` (key gsed2406).

* The download zip also holds `study.rds`. When a zip has it, kitsUI reads it, checks it
  against the csv files and says so if they differ (the rds wins). Old zips still read.
  `links.csv` has a `key` column (NA in old zips). Numbers are read exactly, so reading and
  writing a zip gives the same bytes.

* The check names and Chinese text in `checks.csv` are as in 0.9.9. The log keeps kitsUI's
  wording for drift, excluded scales and the D extension.

* When one scale stops, kits 1.0 stops the whole round and the fixed file does not change.
  The link page now says to use "skip and rerun" in step 2. The vertical page no longer
  crashes. A scale that stops because no item can be fixed still shows its drift.

* Plots are drawn with kits `autoplot()`. Most are static PNG with the KIT look; downloads are
  PNG, so pandoc is no longer needed. The drift and link plots stay interactive, since hover
  is the only way to see which item a point is. The drift plot's grey band and judging line
  come from `kits_drift`. Item plots show at most 9 items.

* The progress bar moves once per scale, through `options(kits.progress =)` of kits.

* A manual bank choice that borrows another cohort's bank is now logged as `borrowed_bank`
  (it was `bank_choice`).

* The zip README says what each md5 is: the row with file "data" is the md5 of the data
  itself; the other rows are the md5 of each uploaded file.

* The R code shown in the app uses only exported kits 1.0 functions.

# kitsUI 0.9.9

* 測驗資訊 no longer takes a score file (one ability and SE per domain and wave). The Bechger
  reliability, the one to report, needs the item parameters and the item responses, so a score
  file could only offer typed-in reliabilities; the tab now shows the simple-mode result only.
  The Mplus growth syntax lives on in simple mode (growth_mplus.R). The EAP glossary entry goes
  with it. The READMEs no longer call the Bechger reliability a retest correlation.

* 測驗資訊's SI example (si.R) is the autoregressive latent trajectory (ALT) model with a random
  intercept only (Bollen & Curran, 2004), with SI: a stable trait plus one wave predicting the
  next (one autoregression for all waves), each wave's error variance fixed at `error_var`.
  With four waves the slope ALT and STARTS were tried and dropped: they were not identified or
  gave negative variances on the demo data. A wave not recommended for longitudinal models (for
  example G4, 滿分 25%) is not SI-corrected: its error variance is estimated (fixed, its residual
  variance is significantly negative), and for the last wave the residual is fixed at 0, as the
  residual and the error cannot be separated. The file, the page and the SI method paragraph say
  so. This is done only when the model keeps at least 1 df; otherwise the file gives the steps to
  drop the wave. With two waves si.R is one wave predicting the next. si_mplus.R is the same
  model in Mplus via MplusAutomation; on the demo data Mplus and lavaan gave the same estimates
  (chi-square 13.17, df 5, autoregression .78, trait variance .064). The glossary has an ALT entry.
  Seventh student pass: si.R says how to report fit and that a residual near 0 but not negative
  needs no change, no longer asks to add a line already in the model, and says the method
  paragraph must name any other wave left uncorrected. The page and the glossary keep one short
  sentence each and point to si.R, since this is only an example.
  Error check: with three waves and a middle wave not recommended, si.R no longer says to delete
  the lines with that wave (that also deleted the trait line); it says the wave cannot be freed
  and that dropping it leaves a two-wave model. With three waves the negative-variance note says
  only the last wave can be freed. The raw comparison model uses `fixed.x = FALSE`, so people
  who missed wave 1 are kept, as in fit_si. si.R and the page no longer say the ALT
  autoregression is usually larger than the raw one: removing the trait makes it smaller. The
  Mplus files name each column's wave from the data (T2 was always called wave 2).

* Eighth student pass, on real panel data (TDCYP, five waves, BSRS-5, 6,851 persons):
  * When more than half the waves have over 15% at the minimum or maximum score, this is taken
    as a property of the scale (a symptom scale, say), not of one wave: no wave is marked as not
    recommended, growth.R and si.R keep every wave, and si.R applies SI to every wave. 測驗資訊
    says so and asks to report the proportions. Before, all five waves were marked not
    recommended and si.R freed every error variance, so it applied no correction at all.
  * si.R no longer frees the error variance of waves not recommended when they are half the waves
    or more. Its comment no longer says a fixed residual is usually negative.
  * A value far above the other scores (95 on a 1–7 item) is now flagged as a likely missing
    code, as 9 or 99 already were.
  * A wave whose highest score is 2 or more above the other waves' (a 1–5 item that reaches 7 in
    W5) gets a warning: the item or the scale may have changed in that wave.
  * An item with a negative item–rest correlation gets a note: most likely a reversed item not
    reverse-scored.
  * When many items are flagged in the same wave, the page says that wave may differ as a whole
    (mode, age, form). Each item that cannot be split now says why (no single changed wave, or
    fewer than 2 common items left); the old sentence said every pair differed, which was often
    untrue.
  * Uploading a whole SPSS questionnaire no longer preselects hundreds of columns: only integer
    columns with 2–11 scores are preselected, and none when more than 60 qualify. The item list
    shows the SPSS variable labels, and the page lists codes 90 and above that the SPSS value
    labels mark as missing but that were read as numbers.
  * growth_mplus.R and si_mplus.R set COVERAGE = 0, so Mplus gives fit indices when few persons
    have both of some pair of waves (before, the fit was missing without an error).
  * With two waves, growth.R is a paired t test (the growth model is not identified), and the
    SI method paragraph and the glossary no longer cite the ALT model.
  * A fit index that rounds to its cutoff is shown with three decimals (RMSEA .061, not .06,
    which read as meeting "at most .06"), in the warning and in the method paragraph.
  * Simple mode says once that 能力值 is the IRT name for the level of whatever the scale
    measures (for a symptom scale, how many symptoms). The two pages and si.R say 每個人 instead
    of 孩子 outside the demo.
  * Lists in the warnings end with their full stop on the same line.
  * The likely-missing-code message no longer says "check the scores are continuous": it says
    nobody has the scores in between, so the item cannot be scored, and to check its scoring.

* Fourth student pass:
  * The SI growth syntax said to delete three lines to drop a wave; lavaan then fails. Each
    syntax file (growth.R, growth_mplus.R, si.R, si_mplus.R; on the page and in the
    zip) now names the
    exact lines and terms to delete, from one shared comment, and a test drops a wave that way
    and refits. The reason a wave is not recommended (for example 滿分 25%) is written only on
    the page, not in every file.
  * The SI section starts with a small table: growth.R for means and for predicting from i and
    s, si.R for one wave predicting the next or another variable. The SI method paragraph
    says item parameters, not item bank parameters.
  * The stability text gives each unclear item's largest difference (for example emo1 0.97
    logit) instead of the cut-off, and the split hint names the pre-checked item and its
    difference among the items that can be split.
  * The Bechger range in simple mode says when it is below the common .70; the glossary adds
    .70 for groups and .90 for decisions about a child (Nunnally & Bernstein, 1994).
  * README: scores_long.csv lists pattern_id, raw and raw_max and says the growth time is
    time − 1; test_info.csv lists every column. test_info.csv is rounded to four decimals, and
    the 測驗資訊 table shows all reliabilities with four decimals.
  * Shorter 測驗資訊 table note; the summary() reading hint and the Mplus licence note appear once
    (in simple mode); code comments are wrapped by hand so no word is split.
* Fifth student pass: si.R (and the Mplus file) says what to do when lavaan warns of a negative
  latent variance (estimate that wave's error variance instead of fixing it, and say so).
  The split hint says to recompute before reading the method text. README says when to use
  si.R. "Squeezed, reliability cannot fix it", "the difference is relative" and the
  DIF rule are each explained in one place; the ETS glossary entry keeps the conversion only.

Changes from the paper on scale scores and reliability correction in longitudinal surveys (its
frozen report); items 1, 2, 3, 5 and 6 of the change list of 2026-12-05.

* 測驗資訊 warns in two levels for 0 or perfect scores. Above 5% (a plain note): in a latent
  growth model the slope variance and the intercept-slope correlation come out too low, and a
  reliability correction cannot fix it; the slope mean changes little. Above 15% (orange, as
  before) it now also says these waves are not recommended for longitudinal models. The results
  page of simple mode keeps listing only the 15% level.
* A wave with fewer than 3 items gets an orange note: its scores take very few values, so it is
  not recommended for longitudinal models (also on the results page of simple mode).
* Bechger reliability below .5 now says that the personal scores of these waves have large errors
  and should be interpreted with care. The sentence that the SI results are unreliable is gone
  (here and in the SI method paragraph of simple mode).
* The Bechger reliability is no longer called a retest reliability. The formula note, the glossary,
  the column note and both method paragraphs now say that it is computed from the item parameters
  and the estimated ability distribution of the wave, with no retest data needed.
* Fixes from a usability test with a student reader (simple mode and 測驗資訊):
  * Simple mode: the wave-order hint now says the growth model codes time 0, 1, 2…, as the
    syntax does. growth.R and its method paragraph follow the scored waves (a wave left with no
    item after an exclusion is named and dropped), and waves above 15% or with fewer than 3
    items are named in a comment and a note.
  * 測驗資訊 opens with which waves can go into a growth model. The notes carry 【要處理】,
    【留意】 or 【參考】, and the text says yellow, the color they have. The Bechger column comes
    before α, ω and separation, with a line on why separation is low when many children have 0
    or a perfect score. The glossary is on this page too, with LGM, FIML, error_var, the
    structural-validity terms and EAP added, and a plainer Bechger entry.
  * Item stability: a large but not significant difference is now 「無法判斷」, not 「通過」;
    the plot legend is explained in Chinese.
  * Growth syntax says what to read in `summary()`, and the Mplus part says Mplus needs a
    license (growth.R gives the same model).
* One explanation per thing (a second usability pass):
  * The glossary is split: reliability, floor and ceiling, SI (with `error_var`), growth model,
    FIML, structural validity and EAP are only on 測驗資訊; model, ability, item fit and item
    stability terms are only in simple mode. Each glossary ends with a line pointing to the other.
    The separate `error_var` entry is folded into the SI entry.
    The structural-validity entry is gone; its one new point (TLI above 1 is normal) moved
    into the note under the validity table.
  * 測驗資訊 drops the formula box (the Bechger formula is in the glossary), the long column note
    (now three short lines that point to the glossary) and the SI definition above si.R.
  * Simple mode's 「判斷依據與文獻」 lists only the item-stability rule and the limits; the other
    items repeated the 「怎麼看」 hints and the glossary. method.txt keeps the full list.
  * `bechger` and `error_var` in the 測驗資訊 table show four decimals.
* Second student pass (high and medium):
  * The glossary's separation entry says how it differs from Bechger (mean SE² as the error
    variance); the Bechger entry drops its repeated sentence on squashed ends. 測驗資訊 gets a
    short WLE/logit/SE entry.
  * The 測驗資訊 table puts the SI columns last: `var_wle` (now on screen) and `error_var`, both
    with four decimals; the note says the paper reports two. In test_info.csv the model-based
    distribution is `latent_mean`, `latent_sd` (was `ability_mean`, `ability_sd`, which differed
    from waves.csv with no explanation).
  * The 「縱貫分析」 line alone says which waves to leave out; the yellow boxes below it no longer
    repeat it. Simple mode's growth paragraph drops its repeat of why there is no
    reliability correction.
  * growth_mplus.R names the waves T1, T2… (no 「構面」), lists the waves not recommended with how
    to drop them, and the growth method paragraph says what to change when Mplus is used. The
    section title reads 「成長模式（lavaan／Mplus）」.
* The Mplus note in simple mode says the short names are T1…, as the syntax uses (it said D1T1).
* Simple mode has Mplus syntax for the growth model (growth_mplus.R, MplusAutomation), the same
  model as growth.R; it is in the page and in the zip. The Mplus note is one helper for both pages.
# kitsUI 0.9.8

* Simple mode is faster on large data; the results are unchanged.
  * The results page no longer scores everything a second time: with no item left out of
    scoring it shows the scores the run already computed.
  * Leaving items out of scoring (計分時排除) recomputes only the abilities, patterns and wave
    means at once. The score table, reliability (測驗資訊) and structural validity are computed
    when they are shown (the score table or the method opened, the code, the zip, or the 測驗資訊
    tab), with a progress message.
  * A run keeps each wave's reliability and validity and each pattern's score table, so leaving
    items out recomputes only the waves and patterns that change (for example, an item given in
    one wave recomputes that wave only), and going back to all items recomputes nothing.
  * With items left out, a line under the reliability says that it is from all items and that
    the reliability without them is in 測驗資訊.
  * The score tables of all item patterns come from one `kits_subj_table(pars, design = )` call
    instead of one call per pattern (same numbers within 1e-10). The R code (程式碼) does the same:
    it builds a `design` from the patterns and calls `kits_subj_table(coef(item), design = )`
    once (the result is `score_table`), and no longer loads purrr.
* Needs kits 0.32.2 (`kits_subj_table()` with `design`; faster `kits_subj()`, and a faster
  `kits_marginal_rel()`: the latent normal distribution with closed-form derivatives and the
  Bechger reliability sharing common item prefixes, with the same numbers). Remotes now pins kits
  to its tag (`jiewenTsai/kits@v0.32.2`), as it does kitDesign; the manifest has kits 0.32.2.

# kitsUI 0.9.7

* Needs kits 0.28.1 (fixes from a review of kits; the D scores of the KIT data are unchanged).
* The Chinese explanation of the link's domain check also matches its kits 0.28.1 name
  (`max |domain line - line| at domain means`), which compares the lines at each domain's mean.

# kitsUI 0.9.6

* 測驗資訊 reports structural validity (unidimensionality) for each wave: a one-factor CFA with the
  items as ordinal (WLSMV, lavaan; scaled CFI, TLI, RMSEA with its 90% CI, SRMR, noted below the
  Hu & Bentler, 1999, cutoffs), and the eigenvalues of the polychoric correlation matrix (psych):
  the first-to-second ratio, the share of the first component and the number of components
  suggested by parallel analysis (Horn, 1965). With 3 items the model is just identified and has
  no fit indices. A method paragraph (Chinese and English) and a CSV download come with it.
  kitsUI now imports lavaan and psych; kits does not.
* The SI method paragraph and the formula box use the author's wording: the reliability of the
  estimated abilities (Bechger et al., 2003), computed from the item bank parameters and the
  ability distribution of each wave; SI error variance = (1 − ρ) × sample Var(WLE).
* 測驗資訊, score file: the columns are chosen by the user instead of a fixed naming rule
  (`<domain>_<wave>_wle`). Each row of a mapping table picks a domain, a wave, a score column and
  an optional SE column; kitsUI fills it in first from the column names (`lan_t1_wle`/`lan_t1_se`,
  `cog_eap_w03`/`cog_se_w03` of merged KIT files, or `cog_eap` of a one-wave KIT file), and the
  user can change or add rows. The id column and the missing-value codes are chosen too (9999 and
  similar codes found in the data are filled in), and the scores can be WLE, EAP or other.
* The SE is optional: without it the separation reliability is not available, so that cell needs
  a typed reliability; cells with neither have no error variance, and their domains get no growth
  model (with a warning).
* EAP scores get a warning: SI corrects measurement error but not the shrinkage of EAP, so with
  different reliabilities across waves the growth means and slopes are distorted (correlations and
  standardized results are mostly unaffected); use WLE when available.
* Wave times default to the numbers in the wave names when every name has one (w03, w06, w12 give
  3, 6, 12); plain numbering (t1, t2, t3) keeps 0, 1, 2.
* The table column `var_wle` is now `var_score`.

# kitsUI 0.9.5

* The reliability reported is now the reliability of the WLE itself, rho_B (Bechger et al., 2003;
  kits 0.28.0, column `bechger`): Var(E[WLE | theta]) / Var(WLE), the retest correlation of the
  WLE, exact under the PCM. It replaces the marginal reliability in 測驗資訊, the method
  paragraphs, the glossary and the SI code: the SI error variance is (1 − rho_B) × Var(WLE), so the
  latent variable is the true score of the WLE and its error is uncorrelated with it exactly. The
  floor and ceiling note now says that more than 15% zero or perfect scores compress the abilities
  at that end, which no reliability corrects. α, ω and the separation reliability stay as
  references.
* 測驗資訊 has a second source: a score file with one row per person and, for each domain and
  wave, a WLE and its SE (columns `<domain>_<wave>_wle`, `<domain>_<wave>_se`; CSV or SAV). For
  each domain and wave it gives n, Var(WLE), the mean squared SE, the separation reliability, the
  reliability used and the SI error variance (1 − reliability) × Var(WLE). The marginal
  reliability cannot be computed from WLEs and SEs alone (the true-score variance needs the item
  responses; with many perfect scores Var(WLE) − mean SE² is far too small), so the user types
  each reliability (for example from kitsUI or KIT); empty cells use the separation reliability,
  with a warning. The user also sets the time of each wave (default 0, 1, 2, …). It writes a
  latent growth model with SI at every wave for each domain with at least three waves, for lavaan
  (`lgm_si.R`) and Mplus (`lgm_<domain>.inp`, with `scores_mplus.dat` using short names D1T1…, -999
  for missing, and `id_map.csv`), and a method paragraph. The lavaan code was run on simulated
  data (growth recovered; with marginal reliabilities the wave residual variances were near the
  true 0.09); the Mplus files were not run here (no Mplus).
* The SI code of the simple mode (`si.R`) writes the model line by line with the numbers, and
  shows above it how each error variance comes from the table: (1 − marginal) × var_wle, with one
  line to check it on `scores.csv`.
* The SI code works for data without a wave column (`scores.csv` then has `ability`, not
  `ability_t1`).

# kitsUI 0.9.4

* New tab 「測驗資訊」 (Test information) next to the simple mode, for the result of the last run,
  one row per wave: items, persons, floor and ceiling (shares of zero and perfect scores, noted
  above 15%, the KIT screening rule), Cronbach's α, McDonald's ω, the person separation
  reliability and the marginal reliability. The marginal reliability is the corrected one of
  kits 0.27.0 (`kits::kits_marginal_rel()`): the conditional reliability
  σ²I(θ) / (σ²I(θ) + 1) averaged over the ability distribution N(μ, σ²) estimated from the wave
  (Green et al., 1984), where `mirt::marginal_rxx()` puts 1 for σ² and N(0, 1) for the
  distribution. The tab also has the lavaan code for the single-indicator reliability correction
  (SI) with each error variance fixed at (1 − marginal reliability) × Var(WLE) for this data, and
  its method paragraph. On the demo data the standardized residual variance of the last wave
  goes from −3.69 (error variance = mean SE², as before) to −0.23.
* The simple mode no longer shows the reliability table (it is in the new tab) and drops the
  separation reliability without the extreme SEs. Part 2 says where to look, and names the waves
  with more than 15% zero or perfect scores or a marginal reliability below .5.
* The method paragraph reports the marginal reliability (Green et al., 1984) instead of the
  separation reliability, α and ω, and names the waves with more than 15% zero or perfect scores.
* `growth.R` keeps only the latent growth model; the SI code is `si.R` (in the zip and the new
  tab). `reliability.csv` in the zip is now `test_info.csv`.
* Needs kits (>= 0.27.0).

# kitsUI 0.9.3

* 「2 每個人的能力值」 has a reliability table, one row per wave (`reliability.csv` in the zip):
  Cronbach's α (Cronbach, 1951) and McDonald's ω (omega total of a one-factor model; McDonald,
  1999) of the raw scores, on the rows that answered every item of the wave; the person separation
  reliability of the abilities (Wright & Masters, 1982); and the separation reliability with the
  SEs of zero and perfect scores left out of the error variance (the variance of the abilities
  still uses everyone). Excluding items from scoring changes them too. Each has a glossary entry
  with its formula.
* The method paragraph follows the author's edit: 「採用」, one sentence per point on missing
  data, no row count, no logit-unit sentence and no software sentence; the estimation paragraph
  reports the four reliabilities with their references.
* Wright map legend in the order of the plot: Person-waves first, then the highest step at the top
  and Step 1 at the bottom (simple mode and ② 題目校準).

# kitsUI 0.9.2

* New title: 「kitsUI: Shiny User Interface for 'kits'」 (DESCRIPTION, README, GitHub, the
  reference in the method paragraph, and `citation("kitsUI")`, which is new).
* The method paragraph is about half as long. The stability part keeps the rule, the ETS
  category A reference and the result; how 0.43 logits comes from 1.0 delta is in 名詞小辭典 only.
* One wave of data: checked that the results show (the blank page was the folded design plot of
  0.9.1 before d2f5422).

# kitsUI 0.9.1

Simple mode (「簡易模式」), from the first feedback:

* Wording: 「模型」 is now 「模式」 and 「部分給分」 is 「部分計分」 (部分計分模式), in the whole app.
* The method paragraph (「方法描述」) gave an error on the cloud: the kitsUI version is now read like
  the header does, not with `packageVersion()` (the cloud does not install kitsUI as a package).
* Shorter page (about a third of the length) in three parts: 「1 題目」, 「2 每個人的能力值」,
  「3 接下來：成長模式」. The stability of the common items is now under the item fit: folded when
  every item passes, open with the ways to handle it when an item is marked. The raw-score table is
  folded under the abilities; the item parameters, the per-wave table, the lavaan code and the
  explanation at the top are folded too.
* The method paragraph (「方法描述」) is rewritten with the mentor-writing rules: one paragraph per
  point (model and design, estimation, fit, stability, scoring), plain words, every term defined
  at first use (PCM, CML, WLE, infit/outfit, logit), the fit range and the largest difference in
  the sentences, and the 0.43 logit rule derived step by step (ETS category A, Zwick, 2012;
  1.0 delta ÷ 2.35, Holland & Thayer, 1986). kits is cited (Tsai, 2026). All references were
  checked against Crossref/OpenAlex; Wright & Linacre (1994) against rasch.org.
* Two rounds of an undergraduate reader (an agent playing a third-year psychology student) read
  the glossary and the method paragraph; their points are fixed: one name for each thing on the
  whole page, every term as 中文（English full name, abbreviation; reference）, the scoring range,
  the MAR assumption (Rubin, 1976), the origin of the logit scale, the per-wave reliability
  (1 − mean SE² ÷ variance; Wright & Masters, 1982) with the low waves named, why the LR test is
  only a reference, what happens to a flagged item that is kept, and the delta step written out.
  The reference list under the method paragraph has exactly the works it cites; the other works are
  listed apart in method.txt. Chinese item names are put in 「」 and no space is left between
  Chinese words.
* 名詞小辭典 has LaTeX formulas (MathJax) after the KIT scale-score documentation: PCM, logit,
  WLE, reliability, the single-indicator reliability correction (SI; Savalei, 2019), outfit/infit,
  DIF with the Wald z, the ETS delta, and missing data. It moved to the bottom, after the R code.
* Scoring from 1 (1–4) or from 0 (0–3) gives identical results (checked); the page says so, and an
  item scored from a different start than the others gets its own message instead of the advice to
  merge categories. Blank cells are not 0 and each ability uses only the answered items.
* 「接下來：成長模式」 is folded after the R code. growth.R has a second part, the SI correction
  for one wave predicting the next (in a growth model itself the residuals already hold the
  measurement error, so i and s do not change), and a method paragraph to paste with its
  references (Bollen & Curran, 2006; Enders & Bandalos, 2001; Rosseel, 2012). The waves table has
  `reliability` and `n_extreme`, and the page warns about waves with reliability below .5.
* Fixes from the third round of the undergraduate app test:
  - With long Chinese item names the results stayed blank in the browser: a plotly plot drawn
    inside a folded block (0 wide) threw "axis scaling" and stopped the page. No plot is in a folded
    block now, the design plot is its own output and taller, and long item names are shortened on
    the plots (full names in the tables).
  - 「分開估計」 ticks only the item with the largest difference, and only when a wave can be split
    off and at least 2 common items remain; inputs use item numbers, not item names; a
    「取消分開估計」 button returns to the joint result; pairs of waves follow the wave order.
  - Tables list items in the order of the data file; the wave column is guessed from columns with
    few values (not a time stamp), preferring wave, then grade, then time.
* The lavaan code no longer starts with four spaces (it is a `kit_code()` block with a copy
  button).
* New plots, all drawn with kits: a design plot in the data check (`plot(kits_resp())`), a Wright
  map (`plot(item, type = "wright")`) and the median (P25 to P75) of each wave
  (`plot(kits_vertical(), type = "median")`). The R code (「用 R 怎麼做」, code.R) draws them too.

# kitsUI 0.9.0

New tab 「簡易模式」 (simple mode), for people who do not need the KIT workflow (fixed sets, rounds,
links) and know no psychometrics: upload a wide table (one row per person and occasion, one column
per item), pick the id, wave and item columns, and press 「開始計算」.

* All items are calibrated at once with the partial credit model (CML); items not given in a wave
  are missing by design, and the common items put all waves on one scale. For example, emotion
  expression with five items in G1–G3 and four in G4 (three common) keeps all items.
* Results, each with a 「怎麼看」 line: item parameters, item fit (0.6–1.4), the stability of the
  common items across waves, the ability (WLE) of every row, and the raw-score table of every
  response combination. Downloads: each table (CSV) and everything in one zip, with a method
  paragraph (Chinese and English) and the R code.
* Stability of the common items: one rule, the ETS category A boundary in logits. A step difference
  between two waves of at least 0.43 logits that is significant at .05 is 「注意」; otherwise
  「通過」. Andersen's LR test is shown for reference only. The rule, its limits and the references
  (checked in OpenAlex) are on the page under 「判斷依據與文獻」.
* Scores from 1 (for example 1–5 Likert items) are shifted to start at 0; items with a score
  category problem are left out with a note; duplicated id × wave, non-integer scores and fewer
  than 2 items stop with a message.
* The demo data are four waves of emotion expression (400 children), where emo3 becomes harder in
  G4 on purpose.
* An unstable common item can be estimated separately in the waves where it changed (「分開估計」,
  for example emo3 in G4 becomes the item emo3_G4): it no longer links those waves, but its
  responses still count. The suggested wave is the one in every flagged pair. The page explains
  the three choices (split, exclude from scoring, keep) and why splitting is preferred
  (Kolen & Brennan, 2014).
* When computing the abilities, all items (default) or only some can be used (「排除某些題」); the
  item parameters stay those of the joint calibration.
* Missing-value codes: a field 「遺漏值代碼」 (for example 9) turns those values into blanks, and a
  score that looks like a missing code (9 on a 1–4 item) stops with a message that says so.
  Text, decimals and negative scores stop with a message naming the column.
* Waves are ordered by the number in their label (G1, G2…, 一年級, 二年級…) and the order can be
  changed by dragging; the scores have a column `time` (1, 2, 3…) for growth models.
* Before the run, the data check is a note, not 【完成】, and it warns when the wave column does not
  look like waves (more waves than half the people), when there are fewer than 3 common items, and
  when some rows have fewer than 4 items. Score problems are described with the original scores.
* Results add: a glossary (logit, step, WLE, CML, infit/outfit, n, pvalue, rir), the mean and SD of
  the abilities per wave, a growth-model example (a lavaan latent growth model, one column per
  wave, FIML for missed waves), a note when a large difference is not significant ("data not
  enough to judge"), and a method paragraph that names the design (items
  per wave, common items), recoded and dropped items, misfitting items, the handling of unstable
  items and the kitsUI version. The zip adds stability.csv, waves.csv, growth.R, README.txt and,
  for the demo, emo_demo.csv; code.R reads SAV and Big5 files as the app did.
* The abilities are given one row per person (`scores.csv`: `id`, `ability_t1`, `ability_t2`…,
  `ability_se_t1`…, with t in wave order), ready for SEM; the long table (one row per person and
  wave) is `scores_long.csv`. The growth example reads `scores.csv` directly.
* Item names with Chinese characters no longer stop the run (names from Shiny are marked UTF-8).
* Splitting is refused, with a reason, when it would leave the waves without a shared item (for
  example the only common item); a failed split keeps the earlier result. Waves that share no
  item stop at the data check, and kits errors (no shared item, no convergence) are explained in
  Chinese. After a split the method paragraph lists the new item (emo3_G4) and the remaining common
  items, and excluding emo3 from scoring also excludes emo3_G4.

# kitsUI 0.8.9

The R code of 「用 R 怎麼做」 is written in the tidyverse style of the kits tutorials. Every result is
identical (the tests run the code and compare it with the app).

* Pipes with the data first and one step per line, for example
  `resp <- responses |> filter(domain == "lan", cohort == "M03") |> kits_resp()` instead of
  `kits_resp(filter(responses, paste(domain, cohort) == "lan M03"))`; the same for reading the
  fixed set, the link points, the item tables on the linked scales and the vertical linking.
* Every line is at most 70 columns, the width of the code panel, so the app no longer wraps a line
  in the middle of a call (a test checks it). Comments are on their own line.
* The picked cohort × wave and the data of a borrowed bank are a `tibble()` used with
  `semi_join()`; `do.call()` is `purrr::exec()`; the columns of `wave_summary.csv` are made with
  `mutate()`.

# kitsUI 0.8.8

* The version line of the header ends with a link "驗證報告" to the validation report
  (`inst/validation/validation.md`, kitDesign 0.8.0). The report has a snapshot of the whole report
  of a demo scenario (`inst/validation/snapshot.R`, MD5 in `results/snapshot_md5.txt`).
* The drift flag rule is one function (`kitsui_flag_rule()`), with tests exactly at its thresholds:
  drifting items equal to max(1, flag_share × judged items), and fixable items equal to
  `flag_fixed`, are not flagged (found by mutation testing). Results do not change.
* ② warns when kits cannot really estimate a scale: a warning of `kits_item()`'s diagnostics (for
  example a step with an SE in the thousands) becomes a round log row "estimate warning" (status
  warn, also in `checks.csv`), a line under the scale and a point in the status box. Before, the
  round looked ok and the bank kept values such as beta = -19 with SE 8665, for example with only
  M03 3, 36 and 48 months picked: the two groups of booklets share only lanc01, whose scores do not
  overlap between them, so the two groups cannot be placed on one scale.

# kitsUI 0.8.7

The downloaded R code of a round (② 「用 R 怎麼做」) now gives the same result as the app when an
item has a score category problem (no 0 score, a score gap, one score only). Before, the app left
such an item out (or kept it at the bank values) but the code did not, so `kits_item()` stopped,
for example with only M03 3 and 36 months picked (lanc02 has no 0 score at 36 months). The code
now lists the items from the round log: `out` (not in the bank, left out this round) and `kept`
(in the bank: not judged for drift, no new steps, fixed at the bank values). The step that merges
scores above the bank's top step also follows the app: a score counts as a new step only when the
score below it occurs too.

# kitsUI 0.8.6

Tests only; nothing changes on screen. kits 0.26.0 has new demo data (`kitm03` at 60 and 72 months
from the real M03 children), so the tests that named the items of the demo data follow it: which
items drift in the language rounds of `kitm03` (now lana04, lana06 at 18 months, lana05 at 24,
lanc03, lanc09 at 48), the item counts, and the waves picked in the code test (12 and 36 months,
where every item has a 0 score). The merged scores (capped) are tested on simulated data
(`test-pipeline_categories.R`), not on the demo data, which no longer has such a case.

# kitsUI 0.8.5

`R CMD check` passes on every platform (r-universe showed 2 WARNINGs). Nothing changes on screen.

* Chinese text in the R code is written as `\uXXXX`, with the original on a `# 原文：` line above
  (`tools/escape_non_ascii.R`, the same tool as kitDesign and kitItemBank). R CMD check allows only
  ASCII in R code.
* `run_kitsui()`'s help page shows the default `launch.browser = kitDesign::kit_open_browser`, as in the code.

# kitsUI 0.8.4

* Uses kitDesign 0.7.1. The header's version line lists the packages first and the date last, each
  with a "v": "kitsUI v0.8.4 · kits v0.25.2 · 2026-11-02" (the user manual's header too).

# kitsUI 0.8.3

* Uses kitDesign 0.7.0 (the same version as kitJoin, kitverse and kitItemBank). Nothing changes on screen.

# kitsUI 0.8.2

## Fixes

* ④ 「下一步：用這一回合的固定檔開始下一回合」: ① could stay as it was (still showing 「沒有（第一回合）」,
  and checking the new wave did nothing). The ① 作答設計 plot was drawn while its section was closed, at
  76 px wide; plotly failed with "axis scaling" and that stopped the other ① outputs from updating. The plot
  could also open squashed. Closed sections are now really hidden, so plots inside are drawn when opened
  (kitDesign 0.6.1).
* The message when pandoc is missing now says to run `kitverse::kitverse_update()` (it installs pandoc),
  or install RStudio or Quarto.
* The local hint for kitJoin mentions `run_kitjoin()` after `library(kitverse)` and kitJoin's title,
  KIT 資料處理工具.
* ② no longer logs a `map2_lgl` warning when the next round has fewer scales than the last.

# kitsUI 0.8.1

## Changes you can see

* The 使用手冊 (manual) is up to date with this version: every screenshot retaken with the demo data,
  and the text covers what changed since 0.3.11 — how a page reads (status boxes, one main button,
  details), the reference cohort and wave unit in round 1, the round name under 進階設定, pass steps
  in ④, the full raw-score table, the plot toolbar (PNG 300 dpi, SVG), and the local version through
  kitverse (`library(kitverse)`, `run_kitsui()`, `kitverse_check()`). New FAQ entries.

# kitsUI 0.8.0

## Changes you can see

* Plots for papers: the toolbar above every plot saves a PNG that is always 2100 pixels wide with
  300 dpi written in the file (7 inches, the width of a two-column paper; Word inserts it at that
  size), whatever the window size. A new button saves an SVG (vector) for journals that want 600 dpi
  or more, EPS or PDF; its text uses the fonts on your computer. Both also work in a downloaded
  plot HTML file. (kitDesign 0.6.0)

# kitsUI 0.7.2

## Fixes

* Firefox with some add-ons (for example Google PDF Viewer and other "document viewer" add-ons): clicking
  a download button left the page and the download was "Not Found". The add-on takes over download
  links on the page. Download buttons now come from kitDesign 0.5.2, where they are buttons, not links,
  so there is nothing for an add-on to take over. The buttons look the same.

# kitsUI 0.7.1

## Fixes

* ② 偏移把關圖: for a scale with no bank (round 1, free calibration) the plot area explains why there is
  no drift plot, but the download button was still there; clicking it failed with two red
  notifications saying the plot had no content. Plot download buttons now appear only when their plot
  can be drawn, and a failed plot download shows one notification with the real reason.
* The cloud version and run.bat sourced `R/` twice at start-up (shiny loaded it before `app.R` could
  turn that off) and warned that the folder looks like an R package. `R/_disable_autoload.R` now turns
  shiny's autoload off; start-up is a little faster and the warning is gone.

# kitsUI 0.7.0

## Changes you can see

* ④ 分數對照表 now shows every possible raw score by default, with a note that it is the table of all
  possible raw scores (a raw score nobody in this round's data got has n = 0). The option 「只顯示本次
  資料中實際出現的原始分數」 ("only the raw scores that occur in this round's data", off by default)
  replaces 「顯示沒有人的原始分數」. The download is the full table either way, as before.

# kitsUI 0.6.0

## Changes you can see

* The version line in the header starts with the package name: "kitsUI v0.6.0 · 2026-11-01 ·
  kits 0.25.2" (kitDesign 0.5.0).
* ③ 各世代的垂直連結: when a domain has only one cohort and no earlier-round points (for
  example round 1 with only M03), the unlinked chart (each wave's median with P25–P75) is now
  drawn, under a note saying that the linked charts need another cohort or earlier-round
  points. Before, the section showed only the note. The 內部連結後 and 外部連結後 tabs are
  left out in this case because they cannot be drawn in this round. The same applies to an old
  fixed file without wave summaries and to a fixed file with no earlier points for the domain.
  The domain menu now lists every calibrated domain.
* After calibration and scoring, a short notice appears and the page scrolls to the status box,
  following the design language's status flow (like kitJoin).

## Under the hood

* The download button and the cloud footer come from kitDesign 0.4.0
  (`kit_download_button()`, `kit_cloud_footer()`); `R/download.R` is gone. `.onLoad()` sets
  `options(kitDesign.app = "kitsUI")`, so file names, headers and log lines are unchanged and
  every download is byte-identical.
* The file helpers come from kitDesign; five helpers that were never called are gone. All 36
  flow outputs are identical.
* The version line and the fixed file's VERSION use `kit_app_description("kitsUI")`; the
  manual's header uses `kit_header(logo = "inline")`.
* Uses kitDesign 0.5.0 (`Imports: kitDesign (>= 0.5.0)`, `Remotes: jiewenTsai/kitDesign@v0.5.0`);
  `manifest.json` regenerated.
* NEWS.md replaces the README's 「0.5.0 的新功能」 section; the history is filled in from 0.3.0.

# kitsUI 0.5.0

## Changes you can see

* The interface comes from **kitDesign**: the Bootswatch Brite theme with the KIT colors, the
  full KIT logo in the header and the bean as the tab icon, step tabs, status boxes, the page
  guide, the "用 R 怎麼做" code panel (code lines wrap at 70 columns), callouts and buttons.
* Charts use kits' English labels and `kit_plotly_style()`; categorical colors are the
  Okabe–Ito palette.
* Every page puts the result first: ① data, ② items, ③ link and ④ scores each have one status
  box, the main button, and details collapsed below. ② explains why a scale stopped; ③ keeps
  all built links visible and marks the tab ✓ only after ②; ④ shows the summary first, and
  0 rows is 【停下來】.
* ① A typed round label is no longer reset to R1. ② Changing settings after a run marks the
  result stale. A failed download shows an error notification.
* The local version (`run.bat`) installs or upgrades packages that are too old.

## Under the hood

* `Imports: kitDesign (>= 0.2.0)`; the app's own copies of the theme, CSS, header, logo and
  UI helpers are gone. NAMESPACE exports only `kit_app()` and `run_kitsui()`.

# kitsUI 0.4.0

## Changes you can see

* The reference cohort is chosen in round 1 (no longer always M03). Without anchor items the
  external link is marked as not applicable.
* The wave unit (months, years or wave number) is chosen in round 1.
* The drift table shows the judging line, the judged steps and the dropped steps.
* A scale that stops no longer blocks the round; the flag threshold depends on the scale size.
* Common kits errors are shown in plain Chinese, with the original text in a details block.
* ① The data page catches problems that used to stop every scale.

## Crashes and broken files

* A CSV that is neither UTF-8 nor CP950 (for example Latin-1, GBK, Shift-JIS) is refused with
  a clear message instead of crashing R.
* Cohort names with spaces and domain names with commas work end to end.
* The fixed file has checksums; only the zip root is read.

# kitsUI 0.3.12

* Drift plot: title, axes, legend and hover text in English.
* Vertical plot: the x axis says which age it uses (median actual age of each wave, or nominal
  age); a plot never mixes the two. Waves calibrated on another cohort's bank are their own
  series, for example "M03 (motor M36 bank)".

# kitsUI 0.3.11

* ③ Vertical plots put every point, this round's and earlier rounds', at the actual median age.
  `wave_summary.csv` gains `age_med`; fixed files made before 0.3.11 fall back to the nominal
  wave and the caption names those rounds.

# kitsUI 0.3.10

* ③ Vertical plot: x-axis ticks at every plotted wave (kits' default stopped at 96 months).
* ③ 未連結: waves calibrated on another cohort's bank are their own series, 「M03（motor M36 題庫）」.

# kitsUI 0.3.9

* ④ 通過步驟 is a collapsible block: pick items, enter a step and press 「套用到選的題」;
  「改回 1」 per item and 「全部改回 1」. The CSV upload moved into 「用檔案設定（題目很多時）」.
* The item table note, manual and README say when age50 is empty.

# kitsUI 0.3.8

* ③ Vertical plot also for rounds with one cohort: each round stores per-wave summaries
  (`wave_summary.csv`) in the fixed file, and later rounds draw them next to this round's points.
* ④ Pass steps per item (`pass_steps.csv`), kept in the fixed file and reused next round.
* ② 「固定了哪些題」: status per item and a check that fixed steps equal the bank.

# kitsUI 0.3.7

* ③ 「內部連結的獨立檢核」 is collapsed by default.

# kitsUI 0.3.6

* ① When an uploaded file fails the checks, the red box points to kitJoin's
  「⑥ 轉成 kits 作答檔」 with an 「開啟 kitJoin」 button.

# kitsUI 0.3.5

* The 「使用手冊」 tab shows the manual in the app's own style, with a sticky table of contents.

# kitsUI 0.3.4

* New last tab 「使用手冊」 with the operation manual.

# kitsUI 0.3.3

* The item table shows the first-step threshold on three scales (`ability_threshold`,
  `ability_linked_threshold`, `d_threshold`).

# kitsUI 0.3.2

* Clearer score columns: `ability`/`ability_se` and `d_score`/`d_score_se`; the raw-score table
  adds `ability_int`.

# kitsUI 0.3.0

* KIT 量尺建構工具: a Shiny app over kits with four pages (data, item calibration, links,
  scores), wave-by-wave updates with a fixed file, and borrowing another cohort's bank by wave age.
