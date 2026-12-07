# kitJoin 1.0.3

* Stacking and merging raw data (「執行轉換」 not run, cells that look like missing-value codes
  remain): the status box says 【完成，但請注意】 with a line pointing to the yellow note above the
  download, instead of 【完成】. The result and the download do not change.
* File upload: long file names wrap in their cell, so 「下移」 and 「移除」 stay on screen in a
  window 800 px wide.
* Attrition: while the baseline and follow-up are still the defaults, they follow the current order
  of the files (after 「照檔名排順序」 or the arrows): the baseline is the first file, the follow-up
  the next one. Before, they stayed on the first files uploaded. A choice the user made stays.
* File upload, 「照檔名排順序」: wave names the user typed are never changed, even t + a number
  (a typed t9 on emo_w1 stays t9); they may be on purpose. The note under the table still says the
  name and the file name do not match, and adds 「是特意的就不用改；不是的話請在下面的表格改」. The
  button shows only when pressing it changes something (the order, or an automatic name). Before,
  the button changed a typed t9 back to t1 without saying so.

# kitJoin 1.0.2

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

# kitJoin 1.0.1

* run.bat installs the KIT packages (Remotes) from the KIT release on GitHub, the same tarballs
  the kitverse installers use. These downloads do not go through the GitHub API, so a room of
  people opening the app at once does not hit its limit of 60 requests an hour. The packages they
  need come from CRAN first. When the release cannot be downloaded or installed, run.bat falls back
  to `remotes::install_github()` as before. `scripts/run_app.R` is the same file in kitJoin and
  kitsUI.
* No change to the app.

# kitJoin 1.0.0

* Apart from the SAV item below, no change in what kitJoin does: the tabs, the download files
  and `run_kitjoin()` are the same as in 0.11.4. Version 1.0.0 says they are now stable. A later
  change to an output file (its columns, types, values or row order) will be listed in NEWS.
* Released together with kits 1.0.0 and kitsUI 1.0.0. kitJoin does not use kits, so kits 1.0
  changes nothing here.
* Works with haven 2.6.0 (on CRAN since 2026-12-02) as well as haven 2.5. A SAV download now
  always removes control characters and leading or trailing spaces from the value labels of text
  columns before writing. Before, it did so only when haven could not read the written file back;
  haven 2.6 can, so without this change the same data gave a different SAV with each haven. A label
  such as "99" followed by 78 spaces and a control character is still written as "99", as in
  0.11.4. The message for this case now says the labels were cleaned, not that the file could not
  be read back.

# kitJoin 0.11.4

Fixes from a usability test in which an agent played a hurried third-year psychology student
(three waves of an SPSS questionnaire, missing codes 8888 and 9999 written only as value labels).

## Missing-value codes no longer slip through to the downloads

* 「遺漏值處理」, by value labels: the default keywords now include 「未填」, so labels such as
  「未填答」 and 「未填寫」 are found. When nothing is found the hint no longer says "CSV files have
  no value labels" for SPSS files; it says to add the word the label uses, or to use the code list.
* A run that replaces no cell is now 【完成，但請注意】 (yellow) with what to check, not a green
  success.
* The upload page no longer calls 「遺漏值處理」 optional when the data hold missing codes, and the
  page itself says the step is needed when such codes are there.
* Download areas (join, stack, attrition, reshape, filter) warn when the result was built from raw
  data that still hold missing-looking codes: the file would keep 9999 as a number.
* 「篩選與摘要」: the summary warns that unprocessed codes enter the mean, SD and maximum.
* 「kits 作答檔」: after 「它們是真的分數，不是遺漏」 the finished status stays yellow with one line on how
  many code-like scores the file holds and how to undo it.
* 「檔案格式轉換」: says it only changes the format (no missing-value handling, no codebook) and where to
  do those; after converting an SPSS file it warns when code-like values are left as they are.

## Other fixes

* Several ID columns: when the first one alone identifies everyone but the extra ones differ across
  files (for example sex entered differently in one wave), join and attrition warn with how many
  people match with the first column alone and how many with all of them.
* 「流失樣本」: the flag column carries the follow-up wave, for example `attrition_t3`, so running
  t1→t2 and t1→t3 gives two columns that can be told apart.
* Pressing a run button before uploading left 【停下來】 「請先到「檔案上傳」加入檔案」 on the page after
  the files were uploaded; the message is now cleared when the uploaded files change.
* The several-ID-columns warning does not depend on the order the columns were picked (sex＋id
  warns like id＋sex).
* 「長/寬格式轉換」 says that several wave files become one long file (one row per person per wave)
  through 「直向波次疊加」, not this page.

## Second round: medium issues

* Upload, missing values and filter
  * The upload page and 「篩選與摘要」 end with a next step; other uses sit in a collapsible
    「其他用途」.
  * A missing colon in the code list is a format error, not a silent skip; codes still left after a
    run give a yellow warning that names them.
  * Pages after 「遺漏值處理」 say 「已處理，但沒有勾選」 (with a link back to tick the box) when the
    data were processed but the box is unticked, instead of 「請先處理」.
  * Summary: n alone only when no statistic is ticked; non-numeric columns are skipped with a note.
    A filter error clears when the settings change.
* Join, stack and attrition
  * Join stops when the ID columns identify too few rows; the constant-columns message gives example
    IDs; the pre-run ID check uses the several-ID-columns warning.
  * Attrition: warns when the follow-up wave looks earlier than the base wave; the button is
    「標記流失（加一個流失直欄）」; the flag column has a variable label and value labels
    (0 留存, 1 流失). Stacked `wave` and suffixed join columns carry labels too.
* kits 作答檔
  * Explains 世代 and the difference between kits and kitsUI; a 1..k wave column defaults to
    波次序號; the visit_id note shows an example; 「不用改」 and 「它們是真的分數」 are notes, not a
    green tick.
* 長/寬格式轉換
  * Split fields ask for column names (item, wave); wide-to-long warns about kept columns that still
    carry wave suffixes and points to stacking; the wrong-direction message says so; the missing-code
    count covers only the selected file.
* 檔案格式轉換
  * The variables file is optional and explained in a collapsible block.

## Third round: medium and low issues

* Upload, missing values and filter
  * The upload page also says 「已處理，但沒有勾選」 when the missing-value result is not passed on.
  * Next steps on upload, missing and filter show two equal choices, 並排 (join) and 疊起來 (stack),
    and say the SAV and codebook download is on the page that combines the files.
  * Filter: 「同一組條件套用到所有檔案」 copies one file's settings to the others; the run line lists files
    with no filter.
  * Summary: explains only the columns in the table; notes that a mean of a categorical labelled column
    (such as sex) may mean little.
* Join, stack and attrition
  * Several ID columns: stops when fewer than half of the people matched on the first column still
    match; the summary says 「ID 組合對不上」 instead of "not in t1".
  * Attrition: the reversed-wave warning shows before running and uses wave labels (t1, t2…); the page
    has the same pre-run ID check as join; a column that does not look like an ID says so before running.
  * 「不分波次的直欄」 names the columns whose later-wave values are dropped.
  * SAV and codebook: labelled two-value codes (sex) and the attrition flag are nominal, wave is ordinal.
  * 「保留哪些人」 shows plain names only.
* kits 作答檔
  * Warns when the same child has different cohorts in different files; the format table matches the
    page; no 「第 0 步」; the wave-unit note is plain; the technical note gives an example visit_id.
* 長/寬格式轉換
  * Long-to-wide warns when the values column looks like an ID or the names column looks like a person
    attribute; wide detection calls them 分波次的直欄.
* 檔案格式轉換
  * Warns when a file has no data rows or one column; the done message is one line, details are
    collapsible; says how the variables file relates to a codebook.

## Fourth round

* Upload: wave labels default from numbers in file names (emo_w3 → t3); when the upload order disagrees
  with the file names a yellow warning with 「照檔名排順序」 shows.
* Filter: the status follows the 「後面的分頁使用篩選後的資料」 box; 「套用到所有檔案」 names files whose
  settings were replaced and says conditions are checked in each wave separately; files where nothing
  was excluded are named; value labels show next to the number box; a grouping column picked as a
  variable is explained; 「設定改了，請再按執行篩選」 after changes.
* Missing values: 「KIT 資料庫」 codes are now 「常用代碼」.
* Download areas say the last run stopped instead of 「先按執行」.
* Join and attrition with several ID columns: attrition names people lost only through the ID
  combination; 全樣本 names people split across rows; Chinese wave labels (第一波…) are ordered; the
  warning names the extra column; reversed-wave examples use the real labels.
* Stack: the row-count check shows each wave's numbers.
* kits: step 1 stops when the child-id column looks like sex or a group, warns when files of one cohort
  share a wave and children, and when wave values look like months under 波次序號; the cohort-split
  note is repeated at the end; 通過年齡 is explained; final errors point back to step 1.
* 長/寬: item groups without wave suffixes are 「同一開頭的直欄」; long-to-wide shows at most two warnings
  with plainer wording.
* 檔案格式轉換: points to the codebook downloads; notes when a SAV has no labels.

## Fifth round

* Join and stack warn (before running and when done) when the first file is not the earliest wave,
  with a link back to 「檔案上傳」; the 向後追蹤樣本 text names the file that comes first.
* Codebook: a 「疑似遺漏值代碼」 column lists code-like values still counted as valid.
* Attrition stops when base and follow-up look reversed and nobody is lost.
* Missing values: lists the codes found in the uploaded files; reordering files no longer says files
  were removed; results use 「t3（檔名）」 like the other pages.
* Filter: the total says it is rows over several files, not people; per-file results come before
  warnings; the settings line shows the conditions.
* Upload: a Chinese wave label (第三波) that disagrees with the file name is flagged; the order
  warning starts with a bold line.
* Download areas: no contradiction about blank CSV cells; with no files they say so.
* kits: a time-point column with many values in one file (actual age) is flagged; repeated waves
  give one plain message; the stop message lists step-1 problems; keeping codes and 「分數全部減 1」
  notes that codes shift too; the same-wave warning lists every file.
* 長/寬: at most two warnings visible; 「認出同一個人的直欄」 replaces 「辨認同一個橫列的直欄」.
* 檔案格式轉換: one sentence on how the variables file relates to a codebook.

## Sixth round

* Upload: the same file added twice is flagged (same name or same content) with no sort button; the
  row total says it is summed over files, not people; sorting with no files says so.
* Missing values: when nothing is replaced, the codes found in the files are listed; source notes and
  download warnings use the codes actually found (8888 不適用、9999 未填答).
* Filter: the summary source names the file.
* Join: the method example and diagram say 「排在第一個的檔案」; several ID columns use 「ID 組合」
  throughout. Codebook of a join splits 遺漏筆數 into 這一波沒來 and 有來但沒填.
* Attrition stops whenever wave labels or file names show base and follow-up reversed; the page says
  how to handle three waves.
* kits: a per-child age used as the time point needs a confirmation before converting; the wave_m
  note says it is one value per wave; stop messages show only the problem; 「還有…」 is spelled out.
* 長/寬: 「辨認每一橫列的直欄」 (例如 id，或 id＋wave); the warning about the chosen columns comes first;
  wide-to-long preselects the guessed columns; the stacking hint stays visible.
* 檔案格式轉換: a 「下載 codebook」 button; Stata (.dta) as a target; the variables-file sentence shows once.

## Seventh round

* Upload: a second copy of the same file is named t1_2 and does not shift the other waves; the next
  step stays hidden until duplicates are removed. Join, stack and attrition stop on duplicates too.
* Missing values: examples use the codes found in your files; full-width codes such as ９９９９ are
  read; excluding every column says so; label mode with no match lists the label words found;
  unknown per-column names are listed apart; the re-run note says filter needs pressing again.
* Filter: a condition on a code already turned into NA (for example emo1 等於 9999) points to 「是空白」;
  switching files asks for the summary again.
* Attrition: with three or more waves, several follow-up waves can be chosen at once, one flag column
  each. A certain base/follow-up reversal stops left join as well. The people table splits 「其他波沒來」
  from 「ID 組合對不上」; Chinese wave names give attrition_3.
* Codebook of a join: 「有來但沒填（不含代碼）」 and 「有來但填遺漏值代碼（目前算成有效值）」 are separate columns.
* kits: 「分數全部減 1」 never shifts missing-value codes, and the message now says so (it used to say the
  codes were shifted too). The per-file note shows when the unit is 月; the confirm button reads
  「我確定時間點這一欄沒選錯」.
* 長/寬: wide-to-long preselects every wave-like group and says which; long-to-wide warns when the
  names column is not a wave or item column (for example age_m).
* 檔案格式轉換: codebook download right after upload; .dta files can be converted; a SAV given as the
  variables file gets a clear message; the measure in _variables.csv matches the codebook.

## Eighth round: errors, ambiguity, speed and memory

* IDs: attrition, stack and kits warn when IDs match only after removing leading zeros (001 and 1)
  or ignoring case, and offer the join page's options. Stack maps a different ID column name per
  wave into one.
* A duplicate upload means identical content; the same file name with different content is a note,
  not a stop. Messages say 「移除」.
* Reading: semicolon CSV with decimal commas (4,5 → 4.5); unnamed empty columns dropped and renamed
  columns listed; Chinese column names kept in DTA; date columns listed as dates in the filter.
* Wording: filter status per file; 「不適用」 found in label mode is treated as a code; 「加上流失直欄」;
  attrition counts the same before and after running; blank IDs named; long-to-wide says the ID
  columns are too many instead of suggesting the other direction; wide-to-long preselects item groups
  only; type mismatches name the columns; a 0-row file no longer shows an R error on the kits page.
* Speed: SAV dictionary 32 s → 0.3 s on 20000×300; long-to-wide with many names 139 s → 5 s;
  attrition and kits no longer recompute on each keystroke in the wave names; faster codebook.
* Memory: each page's result (join, stack, attrition, kits, reshape) is kept in a per-session temp
  file and read when downloading; memory holds only a preview. On 3 × 20000 × 300 the session heap
  falls from about 790 MB to 410 MB. Downloads are unchanged.

## Sixteenth round: narrower in-range rule

* Missing values, labels mode: in a yes/no item labelled 「1 有／2 沒有_請跳答／95 不適用／97 不知道」 the
  answer 2 is kept again (a small code whose label also carries answer words, such as 沒有, keeps 97
  as the bound when fewer than two ordinary options exist); plain 跳答 / 不適用 codes and 95-type codes
  still follow round 15. The in-range sentence names each column with its own kept code and count
  (「yn2 的 2 沒有_請跳答（44 格）、only 的 95 不適用（3 格）」) instead of one run of codes. TDCYP is unchanged by this. The unlabelled-code
  sentence says it counts cells without a label for that value.

## Fifteenth round: in-range rule (approved data change)

* Missing values, labels mode: a labelled code that is not treated as missing (for example 97 不知道)
  no longer sets the top of the answer range. Labelled missing codes between the answers and it (95
  不適用, 7 跳答) are now replaced like other labelled missing codes; 97 不知道 still stays. On TDCYP this
  replaces 771 more cells of 95 不適用 in four columns; emo and ord are unchanged.
* The in-range sentence names the codes the rule still keeps and the reason; the code line lists
  labelled 1-9 missing codes that are safe to enter; the unlabelled-code sentence counts only columns
  without labels. kits clears the old stop message when the stack result changes.

## Fourteenth round: wording follow-up

* kits: a single multi-wave wide file now points to its own 「轉成一個橫列一個波次」 button; a stack result
  with wave names without numbers says to rename the waves and stack again (or use the wave files);
  a type clash is described in Chinese; the finished box gives the actual codes as examples.
* Missing values: unlabelled code-like values (97, 999) are mentioned next to labelled codes; when the
  in-range rule keeps labelled codes such as 7 跳答, the status says so.
* Join code: a comment says text IDs sort as text.

## Thirteenth round: real-data fixes

* kits: the stack result as the source no longer shows 「像是多波寬檔」 and its button (which closed the
  app on mixed column types). It offers taking the time point from the wave column, like the wave files.
  Columns from different waves that never share a row can map to the same item. A failed source change
  shows a message and keeps the data as it was.
* Missing values: the 1-9 notice no longer suggests the code list (it applies to every column and
  replaced real values such as weight 99 kg); it suggests leaving the listed columns out.
* Wording: missing-code examples agree across the page; reshape says when columns start with a wave
  code; kits notes wave tags in a single file; strip-zeros note says the ID is text. Generated stack
  code puts the ID first like the download; join code comments say when row order differs.

## Twelfth round: verification fixes

* Upload: 「照檔名排順序」 renames t-labels to the new order, so pre, post, followup_1, followup_2 become
  t1-t4 whether they were added at once or one by one (followup waves no longer swap t3 and t4).
* kits: the domain-clash message no longer offers "clear the domain and upload again", which did not
  work in the same session. Step 1 guesses pre/post/followup_1/followup_2 as 1-4. Step 2 lists items
  in natural order (fam1, fam2, ..., fam10). An old full item table no longer counts include = FALSE
  rows or ID/text columns as "not found".
* Missing values: the 1-9 notice suggests all large codes in the data, not just two.
* Join and stack: the base R join code sorts by ID after turning it back into a number (1, 2, 10, not
  1, 10, 2). Neither page changes the ID type it gave before: with "strip leading zeros" the ID stays
  text, and a stacked ID that files store differently stays text, so later pages see the same type.
  The 「調整順序」 link sits at the end of the status box.
* Reshape: the guess no longer calls all w1.../w2... columns one group; it says how many columns start
  with a wave code.

## Eleventh round: follow-through on real data

* Missing values: files whose codes are SPSS user-missing (already blank when read) no longer get
  "put the codes in the list"; the page says so before the run. Code lists and examples count only
  values present in the data and prefer codes outside 1-9. The 1-9 notice skips plain missing
  words (拒答), lists all columns, and suggests code mode with the data's large codes (98, 99), which
  keeps the real answers.
* Attrition: a follow-up ID of another type is compared as text, but the baseline ID keeps its type
  in the result; one sentence says so. A reversed-order reminder appears once for all follow-ups.
* Join: IDs stored as text but all numeric are matched as text without stopping; the result keeps
  the first file's type when that is lossless (also in the R code).
* Stack: columns the app converted are left out of the measurement-level warning; non-numeric ID
  examples name the column once.
* kits: an item table with only item_id_out filled now runs (default group names in domain are
  ignored for merged items); a domain clash shows at steps 2 and 3, not only at the run. Label
  checks ignore leading wave codes; item ids sort naturally; the item table holds the picked rows.
* Upload: followup_1 sorts before followup_2. Convert: SAV to CSV names blanked user-missing values.

## Tenth round: real panel data (TDCYP)

* Downloads: when SAV and DTA renames differ, the note is one sentence again (round 9 broke the
  download area on every page for Google-form column names).
* Wave names: pre/post/follow names no longer use a trailing number, so followup_1 and followup_2
  both read as the third wave and keep their upload order.
* Attrition: each follow-up can use its own ID column (w1_id → w2id, w3_id) in one run; the R code
  follows. The "nobody lost" stop names both files.
* Stack: when the waves share almost no columns (w1a2 vs w2a2), the first warning says the result
  is not a long file and points to kits or renaming. IDs stored as text but all numeric get a plain
  note instead of "check the non-numeric values".
* Join: when column names differ by wave, a note explains the wave suffix (w1a2_t1).
* Missing values: by-label mode lists columns where a converted code lies in 1-9 (often a real
  answer with a skip note) and says how to keep them; it no longer counts unlabelled values as
  left-over codes; examples use the data's own codes (e.g. 98, 99). SPSS user-missing values that
  became blank at reading are named on the upload and missing pages.
* kits: unequal item counts point to item_id_out in the item table; time points are guessed from
  pre/post/follow names.
* Reshape: long-to-wide on very wide files is fast (55 s → 3.6 s, 216 s → 4.3 s on 2,000+ columns):
  tables show the first 30 columns and the code box wraps long column lists by name.
* Filter: a date "contains" filter with no rows gives the date-format hint.

## Ninth round: last mediums and lows

* Wave names: file names with pre/post/follow(-up) or 前測/後測/追蹤 give t1/t2/t3, so an
  alphabetical upload is flagged and 「照檔名排順序」 fixes it.
* Attrition: when wave names only follow the upload order, a possible reversal is a yellow warning,
  not a stop (no more back-and-forth). Stops name both files and point to the upload page.
  The pre-run ID check only warns about baseline duplicates. Follow-ups with different ID column
  names get a hint to run them one at a time.
* IDs after leading-zero or case normalisation keep the first file's writing (001 stays 001) in
  join and stack, as in attrition; the R code does the same.
* Reading: a quoted "4,5" in a comma CSV (read as 45 by readr) is flagged in the file list.
* Downloads list column renames for both SAV and DTA. SAV → DTA says which labels were dropped
  (yellow) and mentions SPSS user-missing values only when there are some.
* Filter: typed dates accept 2017/4/15, 2017-4-15 and 2017.4.15; the hint shows the format.
* kits: the visit-ID example follows the leading-zero option; picking a date column by prefix says
  why it cannot be an item.
* Speed: typing a wave name waits 400 ms before other pages recompute (0.18 s and 160 MB per
  keystroke → 0.01 s on 3 × 2000 × 200).

## kitDesign 0.11.0

* Needs kitDesign 0.11.0; the cloud manifest moves from kitDesign 0.8.0 to 0.11.0 (only that
  package changed). From kitDesign: fonts served by the app, fewer redraws, faster
  `kit_static_table()`, and `kit_preview_table()` using less memory on large labelled files.
* The download buttons use `kit_download_writer()` instead of kitJoin's own copy. The two
  「kits 作答檔」 downloads also read the result when pressed, so a cleared result is no longer held
  in memory by the buttons.

# kitJoin 0.11.3

* Less memory after a result is cleared. The download buttons (CSV, CSV.GZ, SAV, DTA, codebook)
  now read the result when they are pressed instead of holding their own copy of it. Before,
  a cleared or replaced result stayed in memory through the buttons; on 15 files of 6,000 rows x
  600 columns this was about 800 MB.
* Faster join with less memory. When the ID is unique in each file (the usual case), each step of
  「橫向資料串接」 matches rows directly and reuses the columns already joined, instead of copying the
  whole growing result at every step. On 15 files of 6,000 rows x 600 columns: about 4.4 s and
  1.6 GB extra before, now about 0.5 s and 0.6 GB extra. The result is the same; files with
  repeated IDs still use dplyr as before.

# kitJoin 0.11.2

* Faster upload of many large files. Adding 10 files of 6,000 rows × 600 columns took about 24 s
  (SAV) and 35 s (CSV) on a test computer; now about 17 s and 18 s, and a progress bar shows which
  file is being read (「讀取檔案中… 第 3 / 10 個」).
* The count of missing-value codes (used by the upload page's next-step hint and by 「遺漏值處理」)
  is worked out once per file when it is read, for each default code, instead of scanning every
  cell several times. Columns with the same SPSS value labels are checked once.
* Pages not yet opened no longer do their heavy work at upload time: the ID choices of
  「橫向資料串接」 (share of distinct values of every column) and the item settings of
  「kits 作答檔」 are computed when that page is opened.
* CSV: the bytes are checked for UTF-8 first, so a BIG5 file is parsed once instead of twice; and
  readr reads with one thread, which is faster on Windows.

# kitJoin 0.11.1

* Wording on screen: 「欄」 (column) is now 「直欄」 and 「列」 (row) is now 「橫列」 everywhere in the
  interface (labels, hints, status messages, table headers, the comments in 「用 R 怎麼做」), so
  people do not mix them up. Size lines read 「6 橫列 × 5 直欄」; kitJoin has its own `kit_dims()`
  and `kit_rows_note()` with this wording, so kitDesign and kitsUI are unchanged.
* Not changed: words where 列 does not mean a row (列出, 排列, 列在), the term 列次 (one child at one
  wave), and file contents — the codebook column 「欄位」 and the Chinese variables-file headers
  (欄位、變項標籤…) are read and written as before.

# kitJoin 0.11.0

* New page 「篩選與摘要」 (Filter & summary), in the 「準備」 group after 「遺漏值處理」. Each file
  gets its own settings, chosen by clicking only, with no regular expressions: which columns to keep
  or drop, row conditions combined with "all" or "any", and optional sorting. Condition operators
  depend on the column type: equal, not equal, greater or less than, between, one of, not one of,
  contains literal text, blank, not blank. Labelled values are shown as 「1 = 男」.
* Downstream pages (join, stack, attrition, kits response file, long/wide) use the filtered data
  while 「後面的分頁使用篩選後的資料」 is ticked, and say so in their source note. If the filter
  settings or ②'s data change, the old result is cleared and those pages show a reminder.
* Rows dropped because a condition met a blank (NA, as in `dplyr::filter()`) are counted per file in
  the status box, so no rows are lost silently. SPSS value and variable labels of kept columns are
  preserved.
* The same page offers a group summary that is not passed on: n, valid values, missing, mean, SD,
  median, min, max; labelled groups are shown as 「[1] 男」. It can be downloaded as CSV or Excel.
* 「用 R 怎麼做」 gives tidyverse code (`filter()`, `arrange()`, `select()`, `summarise()`) that
  reproduces both results; tests run it on the example files.
* Wide to long: how column names become values is now set by clicking, with no regular
  expressions. After the columns are picked, a new panel 「欄名怎麼變成值」 lists the starts and
  ends that all picked names share (cut at `_ . -`, spaces, letter/digit and lower/upper
  boundaries). It can also split names on a shared separator or into letters and digits, with a
  name box for each part and an option to turn digit parts into integers. A preview shows what the
  first 10 columns become.
* Running is blocked, with the columns named, when two columns would get the same value or names
  split into different numbers of parts.
* The app writes the tidyr rule itself (`names_prefix`, `names_sep` or `names_pattern`, plus
  `names_transform`), escapes special characters, and labels it in 「用 R 怎麼做」. The old
  free-text boxes moved to 「自己寫規則」 in the advanced settings. They keep tidyr's
  regular-expression meaning, now stated in their labels, and take precedence over the clicks.
* SPSS measurement levels (名義 nominal, 次序 ordinal, 尺度 scale) are kept. haven neither reads
  nor writes them: every numeric column, Likert items with value labels included, came out as
  "scale". kitJoin now reads each variable's level from the SAV header on upload and writes it back
  after `haven::write_sav()`, changing only those bytes. Levels survive missing codes, join, stack,
  attrition, filter and long/wide. When the same column has different levels across stacked waves,
  the first file's level is used and the status box lists those columns. A text column cannot be
  "scale" in SPSS, so it is written as nominal. Checked against pyreadstat (ReadStat).
* The codebook has a new column 「測量水準」. The ⑧ variables file has a new column `measure`
  (`nominal`, `ordinal`, `scale`; Chinese 名義/次序/尺度 is accepted too), so CSV → SPSS with the
  variables file restores the levels. The R code in 「用 R 怎麼做」 leaves `measure` empty because no
  R package reads it.
* Fixed: the 「欄名要去掉的開頭」 box was read as a regular expression without saying so, so
  `score.` also removed `scoreX` and `a(1)` did not match itself. Tab ⑥ is unchanged.

# kitJoin 0.10.2

* The version line of the header ends with a link "驗證報告" to the validation report
  (`inst/validation/validation.md`, kitDesign 0.8.0).
* Tests for missing codes (found by mutation testing): a code in an excluded column (an ID of 9999)
  stays as it is; a negative labelled code (-9 = 遺漏值) counts as a missing code. Results do not change.
* ⑦ long to wide: a new advanced setting 「新欄照欄名來源的值排序」(`names_sort`). Unticked, as in
  tidyr, the new columns follow their first appearance in the data, so shuffled rows give another
  column order (the hint now says so); ticked, they are sorted (numbers by size, text alphabetically).
  The R code writes `names_sort = TRUE` when it is ticked.
* A report snapshot (`inst/validation/snapshot.R`): the example files through missing codes, the
  merge, attrition, stacking, long to wide and a kits response file; the MD5 of each file is in
  `results/snapshot_md5.txt`.

# kitJoin 0.10.1

* ⑧ CSV → SPSS: "下載空白變項檔" next to the variables-file upload gives the five columns that
  matter (`variable`, `label`, `value_labels`, `na_values`, `na_range`) with `variable` already
  filled with the CSV's column names, so people know what to fill in.
* ⑧ variables file: column names may be English or Chinese (`欄位`、`變項標籤`、`數值標籤`、
  `使用者自訂遺漏值`), mixed freely and case-insensitively; value labels may be written
  `[1] 男; [2] 女` or `1 = 男；2 = 女` whatever the column names; missing values may use `;`, `、`
  or `,` and ranges `90; 99` or `90～99`. Before, the header language also fixed the syntax.

# kitJoin 0.10.0

* ⑧ SPSS → CSV / CSV.GZ also writes a variables file, `<name>_variables.csv`: one row per
  variable with the variable label, value labels (`[1] 男; [2] 女`) and user-missing values
  (`na_values`, `na_range`). It is exactly `labelled::generate_dictionary(details = "full")` after
  `convert_list_columns_to_character()`, so the same two lines in R give the same file.
* ⑧ CSV / CSV.GZ → SPSS takes an optional variables file and puts the labels and user-missing
  settings back by column name, so `w1.csv` + `w1_variables.csv` round-trips to a `w1.sav` with the
  original labels. The codebook downloaded on ②–⑦ is accepted too (`1 = 男；2 = 女`, `97、90～99`).
  Columns that do not match, value labels whose type does not fit the column, and columns missing
  from either side are listed in the status message.
* ⑧ now has "用 R 怎麼做" (tidyverse only), including the code that rebuilds the `.sav` from the CSV
  and the variables file.
* New dependency: labelled.

# kitJoin 0.9.1

* ⑥ One file per wave whose item names carry that file's wave at the end (`socC20_w1` in
  `w1.sav`, `socC20_w2` in `w2.sav`…): the output item ID now drops the wave tag (`socC20`), so the
  same item across waves is one item and one group in step 2. Before, 10 items × 3 waves showed as
  30 separate items. A note in step 2 says so; "輸出題號：還原成欄名" undoes it. Wave tags at the
  start (TDCYP's `w1d5_1`) are still left to "輸出題號：去掉欄名的一段", because the same code in
  different waves' questionnaires is not always the same item.
* ⑥ "用欄名挑" ignored any prefix containing the letter s (`soc`, `sdq`): the separator pattern
  treated `\s` inside `[]` as a literal backslash and s. Fixed.

# kitJoin 0.9.0

⑥ (kits response file) now accepts data that is not "one file per wave". Nothing changes for KIT
files that already are.

* **Data source.** ⑥ can use only some of the uploaded files (checkboxes at the top), or the result
  of ④ (stack) as one file.
* **Merged wide multi-wave files** (`soc01_t1`, `soc01_t2`…, also `w1q1`, `lana01_M12`): ⑥ detects
  the wave suffix or prefix and offers "轉成一列一個波次". The wave tag goes to `wave_label` and its
  number to `wave_m`; items lose the wave tag (`soc01`). Before, these files produced a silently
  wrong response file (each wave a separate item, all in one time point). Without the conversion,
  the build now warns about items that differ only by a wave tag.
* **Long files with a text wave column** (`W1`, `t2`): one click takes the number as `wave_m`. The
  error for a non-numeric `wave_m` now points to this (or to "波次標籤") instead of "自己填".
* **Single cohort, single wave**: with one file and no cohort or wave information, step 1 fills
  cohort `S1` and time point `0` (used only to build `visit_id`) and says so.
* Better step-1 guesses: a `cohort` column, a numeric `wave`/`time` column as `wave_m`, the second
  `M12` or a `W2`/`T3` in the file name as `wave_m`, and general ID names (participant, subject,
  child…).
* A 9, 98, 99 sitting above a small scale (for example 1–4 plus 9) is now a suspected missing code,
  like 99 on a 1–5 scale already was: it is listed in the step-3 check and the conversion warning,
  and +/− and reverse scoring no longer touch it (before, −1 turned it into a score of 8).
* "用 R 怎麼做" includes the file selection, the ④ source and the conversions above, and gives the
  same response file as the app.

# kitJoin 0.8.0

For ordinary psychology research data, not only KIT. KIT workflows keep their defaults; every new
option is off unless chosen.

## Reading and writing

* ① reads Excel (`.xlsx`, `.xls`; the first sheet, with a notice when there are more) and Stata
  (`.dta`). Adds `readxl` to Imports.
* SPSS/Stata user-defined missing values (for example 99 = refused): ① "進階設定" has a new option to
  keep them. They then survive join and stack, a downloaded SAV still marks them as missing in SPSS,
  and ② can turn them into NA. Default unchanged: they are read as NA.
* Every result can also be downloaded as DTA (Stata; column names made Stata-safe) and as a
  codebook (one row per column: variable label, value labels, user-missing values, valid and missing
  counts, distinct values, min, max).

## ② Missing values

* Codes can differ by column: one line per column, `age: 999` or `q1, q2: 8, 9` (`weight:` with no
  code leaves that column alone). Listed columns use only their own codes, so a real age of 99 is no
  longer turned into NA by a global 99.
* "預設代碼": KIT (7777, 8888, 9995, 9996, 9999, as before) or general research data (empty; fill in
  your own). The KIT/general defaults live in one place, `KIT_PRESETS` in `R/constants.R`.
* ID guessing also recognises participant, subject, PROLIFIC_PID, record_id, worker_id and similar.

## ③ Join

* ID normalisation (進階設定): drop leading zeros (`001` = `1`) and/or ignore case (`a01` = `A01`).
  Without it, the status box now warns when normalising would match more people (before, `1` and
  `001` were silently two people).
* Time-invariant columns (sex, birth date…): keep one column without a wave suffix, taking the
  earliest wave with a value; the status box lists how many people differ between waves.

## Pipeline log

* Below all tabs, "流程紀錄" lists every run. Download one R script (reading the files, then each
  tab's last run, in the order they ran) and a JSON log (every run, plus an MD5 fingerprint of each
  input file).

## Tests

* The launcher test now checks kitDesign (>= 0.7.1) instead of bslib, which left Imports in 0.7.7.

# kitJoin 0.7.7

`R CMD check` passes on every platform (r-universe showed a WARNING and 2 NOTEs). Nothing changes on screen.

* Chinese text in the R code is written as `\uXXXX`, with the original on a `# 原文：` line above
  (`tools/escape_non_ascii.R`, the same tool as kitDesign and kitItemBank). Chinese column names in
  tables are written as strings (`"檔案" = `, `x[["合計"]]`) instead of names, so they can be escaped too.
* bslib is no longer in Imports (kitJoin does not call it; kitDesign already needs bslib 0.11.0).
* `.env` in `stack_waves()` is declared for R CMD check.

# kitJoin 0.7.6

* Uses kitDesign 0.7.1 (the same version as kitsUI, kitverse and kitItemBank). The header still reads
  "kitJoin v0.7.6 · 2026-11-02"; nothing changes on screen.

# kitJoin 0.7.5

* Uses kitDesign 0.7.0 (the same version as kitsUI, kitverse and kitItemBank). Nothing changes on screen.

# kitJoin 0.7.4

* Uses kitDesign 0.6.1: plots and tables inside closed sections are drawn when the section is opened
  (no more squashed plots). Nothing else changes.

# kitJoin 0.7.3

* Uses kitDesign 0.6.0 (the same version as kitsUI and kitverse). Nothing changes on screen.

# kitJoin 0.7.2

## Fixes

* Firefox with some add-ons (for example Google PDF Viewer and other "document viewer" add-ons): clicking
  a download button left the page and the download was "Not Found". The add-on takes over download
  links on the page. Download buttons now come from kitDesign 0.5.2, where they are buttons, not links,
  so there is nothing for an add-on to take over. The buttons look the same.

# kitJoin 0.7.1

## Fixes

* ⑧ 格式轉換: CSV.GZ → CSV now starts the CSV with a BOM when the text is UTF-8, so Windows Excel shows
  Chinese correctly (kitJoin's own .csv.gz files have no BOM, so converting them back never had one).
* File names with a time stamp (for example `long_20261031_194357`) use Taiwan time; on the cloud they
  were in UTC.
* Re-running ② after ③ or ④ had a result no longer prints `Error in if: missing value` in the R
  console (the preview line read an emptied result).
* The cloud version and run.bat sourced `R/` twice at start-up and warned that the folder looks like an
  R package. `R/_disable_autoload.R` now turns shiny's autoload off.

# kitJoin 0.7.0

## Changes you can see

* The app is now called 「KIT 資料處理工具」 (KIT data processing tool) instead of
  「KIT 資料串接工具」 (KIT data join tool): it does more than joining (stacking, attrition,
  missing values, validation, kits response files). The package name stays `kitJoin`.
* The version line in the header starts with the package name: "kitJoin v0.7.0 · 2026-11-01"
  (kitDesign 0.5.0).

## Under the hood

* Uses kitDesign 0.5.0 (`Imports: kitDesign (>= 0.5.0)`, `Remotes: jiewenTsai/kitDesign@v0.5.0`);
  `manifest.json` regenerated.

# kitJoin 0.6.0

## Changes you can see

* ⑥ kits 作答檔: step 2 only picks the item columns. Domain and scoring are set in step 3's
  item table, which is shown open and can be downloaded at any time
  (`kits_item_settings.csv`). The default domain is the item group's name without a
  trailing `_`, `.` or `-`.
* ⑦ The reshape diagram shows wide → long first, with a double arrow: both directions work.
* 「用 R 怎麼做」: code boxes stay inside the page, and every code line fits in 70 columns.
* Danger buttons are salmon, as the KIT design language says.

## Under the hood

* kitJoin now uses **kitDesign** (`Imports: kitDesign (>= 0.4.0)`, installed from GitHub
  `jiewenTsai/kitDesign`) for the page, the shared components and the styles. Its own
  copies (`kit_brite.R`, `code_wrap.R`, `kit_theme.R`, the logo) are gone, about 2,000 lines.
  Every output file is byte-identical to 0.5.0's.
* The download button (`R/download.R`) and the cloud-version check and footer moved into
  kitDesign 0.4.0 (`kit_download_button()`, `kit_is_cloud()`, `kit_cloud_footer()`);
  `R/cloud.R` keeps only kitJoin's text. Same file names, headers and bytes as before.
* The six run tabs (join, stack, attrition, missing values, reshape, file conversion) use
  kitDesign's `kit_run_tab_ui()` / `kit_run_tab_server()` for the page skeleton and the
  status flow (ready line, run with progress, status box, notification, scroll, stale after a
  change, result details, 「用 R 怎麼做」); each tab keeps only its own settings, run and
  result. The ⑥ kits tab uses the server part for its run and status. Same page HTML, ids,
  statuses and output files as before.
* `run.bat` installs or upgrades the packages that are missing or older than DESCRIPTION
  asks for (an old bslib used to break the app on the first screen), including the GitHub
  ones (kitDesign).

# kitJoin 0.5.0

Generality fixes found by running every tab on another panel survey (TDCYP, five waves of
SPSS files whose ID column, item names and missing-value codes differ from KIT's).

## Wrong results that were reported as success

* ⑥ no longer writes suspected missing-value codes as scores without saying so. Values
  labelled 遺漏值 / 跳答 / 不適用 / 拒答 (and similar), ②'s code list, values of 7777 and
  above, and values clearly apart from the item's range (e.g. 95–99 next to 1–5) are listed
  per item in 「3. 題目設定」 and in the result, which then shows 「完成，但請注意」 with a
  link to ②: turn them into NA in 「② 遺漏值轉 NA」 first, then come back to ⑥. ⑥ itself
  never turns values into NA (the data are assumed correct): if you go on, these values are
  written unchanged as scores, and shifting or reversing the scores leaves them alone. The
  gap warning no longer suggests 「合併」 for values that look like codes. The same warning
  covers codes in the sex, `wave_m` and `age_m` columns. For KIT data nothing changes:
  values of 7777 and above are still written unchanged, with the new warning.
* ⑦ wide → long no longer copies the first column's value labels onto every item. When
  value or variable labels differ between the stacked columns they are dropped with a
  visible note.
* ⑤ stops when most baseline IDs are duplicated (e.g. a birth year chosen as the ID)
  instead of reporting 「完成」; ③ asks for confirmation when a join would multiply the rows
  and refuses joins that are far too large. ID choices show each column's share of unique
  values.
* ④ a column named `w` (e.g. a survey weight) no longer overwrites the wave column.
* Numeric IDs of six or more digits are no longer turned into scientific notation
  (`1e+05`) when compared with text IDs or written to `subj_id` / `visit_id`. Text IDs are
  trimmed before matching.
* ② can convert per variable from SPSS value labels: only values whose label says missing
  (遺漏、跳答、跳題、不適用、拒答、未作答、missing、refused, skip…) become NA, so a real
  weight of 99 kg stays. 不知道 / 不清楚 / "don't know" are not in the default keywords
  (they can be a valid answer); add them in ② when you want them turned into NA. ⑥ uses
  the same rule when it looks for suspected codes. This mode is chosen automatically when
  the labels mark missing values and the KIT codes are absent or at least ten times rarer
  (TDCYP has a few dozen real values that happen to equal 9999); when labels mark more
  cells but not that many more, ② only suggests it. The code list is still available.
* ② results are cleared when the codes, excluded columns or text matching change, and
  ③–⑦ say that ② must be run again instead of silently using the raw data.
* SPSS files saved as Big5 without a proper encoding record are re-read as CP950 (①
  can also be set by hand).

## Crashes and broken files

* SAV downloads are read back after writing; when haven cannot read them, problematic
  text value labels are cleaned and the file is rewritten, and the affected columns are
  named on screen (also in ⑧'s notes).
* Columns whose value labels were all missing codes no longer break the preview in ②–⑤.
* 「用 R 怎麼做？」 code uses `data_1`, `data_2`… and runs (and matches the app) with numeric
  or Chinese wave names, quotes, blank or mixed-type IDs and column names with spaces;
  this is now checked by tests that evaluate the generated code.

## Data with other naming schemes

* ③ ⑤ each file can use its own ID column(s) (e.g. `w1_id`, `w2_id`, `w3id`); they are
  renamed to one key before matching. Files that share the ID name work as before.
* ⑥ 「2. 對應欄位」: `subj_id`, the wave label, `wave_m`, `age_m` and `sex` can be chosen per
  file.
* ⑥ common output item IDs across waves: an `item_id_out` column in the item table or
  settings file, or the rule 「欄名去掉 `^w[0-9]+`」. Two columns of one file mapping to the
  same ID are refused; merged IDs are listed, with a warning when their variable labels
  differ.
* ⑥ reverse-item naming rule: trailing `r` (default, as before), leading `r`, or off.
* ⑥ `wave_m` is called 「時間點」 with a selectable unit (months by default). Negative or
  non-numeric values and `visit_id` collisions caused by `_` are refused.
* ⑥ labelled cohort / sex columns can be written as codes or labels; missing codes in them
  are flagged. An item that is text in one file is skipped only in that file. The item
  table / settings parser accepts BOM, SAV label columns, Y/N and `1=0,2=1`, and stops with
  an explanation when it cannot read a row; items with no answers need no domain.
* Other: empty or header-only files are errors; semicolon and tab separated CSV files are
  detected; uploading the same file twice is flagged; wave names that differ only in case
  are refused; ID detection also recognises `w3id`, 學號 and 編號.
* Code and monospace text use JetBrains Mono (Google Fonts, loaded by the browser) instead
  of M PLUS Code Latin.

# kitJoin 0.4.3

* Downloads now always carry the file name and extension, including names with Chinese
  characters, in every browser. The app serves each file itself: the download URL ends with
  the file name, the response has an RFC 6266 `Content-Disposition` (`filename` plus
  `filename*=UTF-8''...`, no redirect), and the button has `download="<name>"`. This covers
  every download (②③④⑤⑦ CSV / CSV.GZ / SAV, ⑥ response file and item settings, ⑧).
  Before, some browsers saved e.g. `missing-download_sav` without `.sav`.

# kitJoin 0.4.2

* ⑥ 「2. 對應欄位」: the wave label, `wave_m`, `sex` and `age_m` rows can now come from a
  column, be typed per file (「自己填」), or be left out (optional rows only). Typed values
  get one input per file in section 1 (the wave label is prefilled with the wave name from
  ①); `wave_m` and `age_m` must be numbers. Typed values are written exactly like a column
  holding that value, and `visit_id` uses the typed wave label. This covers one file per
  wave with no wave columns. The allowed sources are defined in `KITS_MAP_ROWS`.
* ⑥ section 3 is now 「題目設定」: one row per candidate item column with include/exclude,
  domain, observed raw scores, a raw → score map (shown as a two-row table: 原分數 / 計分),
  the resulting scores and alerts. Bulk actions on selected rows: set domain, shift,
  reverse (max − score; max defaults to the item's current maximum), merge
  (「原分數 4、5 → 計分 3」), restore, exclude/include; selection helpers 全選 / 全不選 /
  name filter. The regex rules box and the separate 「進階調整」 steps are gone.
* ⑥ item settings can be downloaded (`item_id`, `include`, `domain`, `map_raw_to_score`
  written as `1=0;2=1`) and uploaded again for the next wave; a plain `item_id` + `domain`
  table still works (with the `r` fallback). Maps that were changed and miss a newly
  observed raw score block the run until fixed.
* ⑥ suggests (never applies by itself) "select all and shift −m" when every included item
  starts at the same m > 0. At run time, final scores must be integers ≥ 0.
* ⑥ 「用 R 怎麼做？」 reads the settings file and writes only changed maps, grouped:
  `\(x) x - 1`, `\(x) 4 - x`, or `case_when()`.
* ⑥ 加上「開啟 kitsUI」按鈕 (in the tab guide and next to the downloads; opens kitsUI in a
  new tab).
* ⑥ top callout: several files are merged into one response file; upload only the file
  you need for a single wave or domain.
* ⑥ 「3. 題目設定」 stays fast with 150–300 items: the table is built as one HTML string
  (same markup as before), and the name filter hides rows in the browser instead of
  redrawing the table. The filter is now case-insensitive.
* ⑦ wide → long: 「要轉成長格式的欄（cols）」 is click-only. The `matches()` regex box is
  gone. Pick the columns to convert, or pick the columns to keep (`cols = !c(id, sex)`) and
  convert the rest. 全選 / 清除 and name-group buttons (「lan 開頭（10 欄）」) add whole groups;
  a live line says how many columns convert and how many stay. The R code writes
  `!c(...)`, `starts_with()` (only when it selects exactly the picked columns) or the names.
* ⑦ looks at the file first and says whether it looks long (an ID repeats) or wide (one row
  per ID with groups of item columns). The ID column can be changed. When the chosen
  direction contradicts the guess, an orange note appears by the run button (it does not
  block or switch direction).
* ⑧ downloads keep the file name for non-ASCII names: 第一波.csv.gz → 第一波.sav. Before,
  the browser saved `convert-download_file` without the `.sav` extension (Shiny sends no
  file name for non-ASCII names; the button now carries it in its `download` attribute).
* Code and monospace text use M PLUS Code Latin (Google Fonts, loaded by the browser).
* README: the ⑥ section is complete again (part of it had moved into the ⑦ and ⑧
  sections), with FAQ entries for "every item is one domain" and "no wave column".

# kitJoin 0.4.1

* ②（選用）遺漏值轉 NA: its texts now say that ③–⑦ (not only ③④⑤) use the processed
  data, and the result has its own 「下載處理後的檔案」 section (CSV, CSV.GZ, SAV), so a user
  with one file can fix missing codes and download without going further.
* ① 上傳檔案: with one file, the next-step box lists what works with one file (②, ⑥, ⑦)
  and says ③④⑤ need at least two; the box for two or more files also links to ⑦.
* ⑥ no longer has its own missing-code step; use ②. ⑥'s adjustments are now 1 shift
  scores by -1 and 2 reverse scoring. When item, `wave_m` or `age_m` columns still hold
  values of 7777 or more and ② was not applied, ⑥ shows a warning with a link to ②, and the
  "shift by 1" suggestion ignores those values. The 「用 R 怎麼做？」 code notes when ② was
  applied.

# kitJoin 0.4.0

## New features

* New tab "⑥ 轉成 kits 作答檔" turns wide item data (one row per child and wave, one column
  per item) into the long response file that kits and kitsUI read. The output always has the
  nine kits columns in fixed order and type (`visit_id`, `subj_id`, `cohort`, `sex`, `wave_m`,
  `age_m`, `item_id`, `item_score`, `domain`); unmapped optional columns are written empty.
  - Cohort is typed per file or taken from a column (never guessed from the file name).
  - `visit_id` is built as `{cohort}_{subj_id}_{wave label}`, falling back to `wave_m`
    (with an on-screen note) when no wave-label column is mapped.
  - Domains come from an uploaded item table (`item_id`, `domain`) and/or typed regex
    rules; `r`-suffixed items missing from the table use their base item. Columns without
    a domain must be excluded or assigned one.
  - Opt-in adjustments run in a fixed order: missing codes to NA, shift scores by -1,
    reverse scoring (max - x on the 0-based scale). Shifting to 1-based data is suggested,
    never ticked automatically.
  - Checks block duplicates (visit x item), empty required columns, visit ids shared by two
    cohorts, non-integer or negative scores; warnings flag items without a 0, score gaps,
    likely missing codes, and non-anchor domain names.
  - Memory-light: all checks and adjustments run on the wide data, and the long file is
    streamed to `.csv.gz` in chunks at download, so ~10M long rows peak around 0.6 GB.
  - Downloads one merged `.csv.gz` (or `.csv`); the "用 R 怎麼做？" panel shows tidyverse code
    with only the ticked steps.
* New tab "⑦ 長寬互轉" reshapes one uploaded file with `tidyr::pivot_wider()` or
  `pivot_longer()`. Controls map 1:1 to tidyr arguments with tidyr defaults.
  - Wider: duplicated id x names_from blocks and lists the rows (no `values_fn`); id
    columns that vary within an id are flagged; new names may not collide with id
    columns; SPSS renames are announced.
  - A "套用 kitsUI 分數表預設" button fills (never runs) a preset for kitsUI score tables,
    and an empty-cell table separates "no row" from "row present but empty".
  - The "用 R 怎麼做？" panel prints the `pivot_*()` call with non-default arguments only.
* Shared `pivot_longer()` control module (`mod_pivot_longer_ui()`,
  `mod_pivot_longer_server()`, `pivot_longer_code()`, `pivot_longer_run()`), used by ⑥
  and ⑦: each control maps to one tidyr argument, defaults follow tidyr, and the
  generated code lists only non-default arguments.
* New tab "⑧ 檔案格式轉換" (file format conversion): a standalone converter
  that takes one CSV, CSV.GZ or SPSS `.sav` file and converts it to one of the
  other two formats. CSV <-> CSV.GZ is streamed in chunks without parsing (UTF-8
  bytes are kept as is; BIG5 is re-encoded to UTF-8 line by line), so large
  files are not held in memory. Conversions involving `.sav` use haven; IDs
  with leading zeros stay text, invalid SPSS names are renamed, and SPSS value
  labels are written as codes unless "數值標籤轉成文字" is ticked.
* Every result download area gains a "下載 CSV.GZ" button
  (`readr::write_csv()` to a gzip-compressed file).
* "① 上傳檔案" now tells users who pick a `.csv.gz` file to convert it in ⑧ first.
* tidyr and vctrs are now imported.

## Bug fixes

* ① 上傳檔案: when several files were uploaded at once, only the last file's wave name,
  move and remove buttons worked; the others looked edited but the server kept `t1`, `t2`.
