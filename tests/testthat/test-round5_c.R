# 大學生對抗測試第五輪（C）：kits 的波次與孩子編號、代碼和減分、長轉寬的提醒數、格式轉換的 codebook

r5c_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：同一批 30 個孩子，每個孩子的 age_m 不一樣（一個檔案裡 10 種以上的值）
r5c_waves <- function(dir, n = 30, code = FALSE) {
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = sprintf("K%03d", seq_len(n)),
      sex = haven::labelled(rep(1:2, length.out = n), c("男" = 1, "女" = 2)),
      age_m = 30 + 12 * (w - 1) + seq_len(n) %% 11,
      emo1 = seq_len(n) %% 3 + 1, emo2 = (seq_len(n) + 1) %% 3 + 1
    )
    if (code) df$emo1[1:2] <- c(9999, 8888)
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}
r5c_dfs <- function(n = 30) {
  replicate(3, tibble::tibble(id = sprintf("K%03d", seq_len(n)), sex = rep(1:2, length.out = n),
                              age_m = 30 + seq_len(n) %% 11, emo1 = seq_len(n) %% 3),
            simplify = FALSE)
}
r5c_files <- paste0("emo_w", 1:3, ".sav")
r5c_cells <- function(wave = c("1", "2", "3"), id = "id") {
  list(cohort = rep("S1", 3), wave_m = wave, subj_id = rep(id, 3))
}
r5c_build <- function(dfs, cells) {
  s1 <- kits_step1_spec(dfs, r5c_files, cells)
  st <- kits_domain_defaults(kits_item_settings(dfs, "emo1"))
  spec <- kits_spec(s1$cohort, s1$map, kits_settings_items(st), kits_settings_undecided(st),
                    s1$typed, per_file = s1$per_file)
  kits_build(dfs, r5c_files, spec)
}

# 1 ---------------------------------------------------------------------------
test_that("1 波次選到 age_m（單位月）：說一個檔案裡有 N 種值，像實際月齡", {
  s <- kits_step1_spec(r5c_dfs(), r5c_files, r5c_cells(wave = rep("age_m", 3)))
  expect_length(s$problems, 0)
  expect_length(s$wave_spread, 1)
  expect_match(s$wave_spread, "age_m 這一欄在同一個檔案裡有 11 種值", fixed = TRUE)
  expect_match(s$wave_spread, "像每個孩子的實際月齡，不像波次", fixed = TRUE)
  expect_match(s$wave_spread, "波次要填每個檔案一個值", fixed = TRUE)
  expect_match(s$wave_spread, "「還有性別、實際月齡、波次標籤」裡的「實際月齡」", fixed = TRUE)
  expect_true(s$wave_spread %in% s$notes)
  # 單位是波次序號：那一句指回這裡，不只叫人改單位
  unit <- kits_step1_unit_note(r5c_dfs(), s, "index")
  expect_match(unit, "像每個孩子的實際月齡（見上面）", fixed = TRUE)
  expect_match(unit, "不用改單位", fixed = TRUE)
  # 填 1、2、3：不提醒
  expect_length(kits_step1_spec(r5c_dfs(), r5c_files, r5c_cells())$wave_spread, 0)
  # 長格式（一個孩子好幾波）：不提醒
  long <- tibble::tibble(id = rep(sprintf("K%02d", 1:10), each = 6), wave = rep(1:6, 10), emo1 = 1)
  s2 <- kits_step1_spec(list(long), "long.csv", list(cohort = "S1", wave_m = "wave", subj_id = "id"))
  expect_length(s2$wave_spread, 0)
  # 自己填的大值、沒有實際月齡：還是說「如果每個檔案真的是一個月齡，單位改成月」
  s3 <- kits_step1_spec(r5c_dfs(), r5c_files, r5c_cells(wave = c("36", "48", "60")))
  expect_match(kits_step1_unit_note(r5c_dfs(), s3, "index"), "單位改成月", fixed = TRUE)
  expect_match(kits_step1_unit_note(r5c_dfs(), s3, "index"), "「還有性別、實際月齡、波次標籤」裡的「實際月齡」", fixed = TRUE)
})

test_that("1 畫面：單位選月也提醒；完成時再說一次", {
  dir <- withr::local_tempdir()
  paths <- r5c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("age_m", "age_m", "age_m"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_set(session, wave_unit = "month")
    expect_match(kd_out(output, "step1_problems"), "像每個孩子的實際月齡")
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    kd_domain(session, "emo", "distress")
    try(kd_click(session, "do_shift"), silent = TRUE)
    # 第六輪：時間點像實際月齡時，要先按「我確定…」才能轉換
    kd_click(session, "ack_wave")
    kd_click(session, "run")
    status <- kd_out(output, "status")
    expect_match(status, "完成")
    expect_match(status, "像每個孩子的實際月齡")
  })
})

# 2、7 ------------------------------------------------------------------------
test_that("2 三個檔案都填波次 1：最後只有一句，列出三個檔案，不說寬資料、visit_id", {
  out <- r5c_build(r5c_dfs(), r5c_cells(wave = c("1", "1", "1")))
  expect_null(out$prep)
  expect_equal(
    out$problems,
    "波次重複：emo_w1.sav、emo_w2.sav、emo_w3.sav 都填 1，同一個孩子會有好幾筆。請回第 1 步把波次改成不一樣。"
  )
  all <- paste(out$problems, collapse = "")
  expect_no_match(all, "寬資料")
  expect_no_match(all, "visit_id")
  expect_no_match(all, "不一致")
  # 只有兩個檔案同波次
  out2 <- r5c_build(r5c_dfs(), r5c_cells(wave = c("1", "1", "2")))
  expect_equal(out2$problems[1],
               "波次重複：emo_w1.sav、emo_w2.sav 都填 1，同一個孩子會有好幾筆。請回第 1 步把波次改成不一樣。")
  # 同一個檔案裡重複的孩子：還是原來那一句（不說寬資料）
  d <- r5c_dfs()
  d[[1]] <- dplyr::bind_rows(d[[1]], d[[1]][1, ])
  out3 <- r5c_build(d, r5c_cells())
  expect_match(out3$problems, "同一列次同一題有好幾橫列", all = FALSE)
  expect_no_match(paste(out3$problems, collapse = ""), "寬資料")
  expect_no_match(paste(out3$problems, collapse = ""), "波次重複")
})

test_that("7 第 1 步的同波次提醒列出所有同波次的檔案", {
  s <- kits_step1_spec(r5c_dfs(), r5c_files, r5c_cells(wave = c("1", "1", "1")))
  expect_match(paste(s$notes, collapse = ""), "emo_w1.sav、emo_w2.sav、emo_w3.sav 的世代和波次都一樣", fixed = TRUE)
  s2 <- kits_step1_spec(r5c_dfs(), r5c_files, r5c_cells(wave = c("1", "1", "2")))
  expect_match(paste(s2$notes, collapse = ""), "emo_w1.sav 和 emo_w2.sav 的世代和波次都一樣", fixed = TRUE)
})

# 4 ---------------------------------------------------------------------------
test_that("4 畫面：後來把孩子編號改成 sex，停下來的訊息說第 1 步的問題", {
  dir <- withr::local_tempdir()
  paths <- r5c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    kd_domain(session, "emo", "distress")
    try(kd_click(session, "do_shift"), silent = TRUE)
    kd_cells(session, "subj_id", c("sex", "sex", "sex"))
    kd_click(session, "run")
    status <- kd_out(output, "status")
    expect_match(status, "第 1 步確認")
    expect_match(status, "sex 這一欄只有 2 種值")
  })
})

# 5 ---------------------------------------------------------------------------
test_that("5 代碼當成分數、又全部減 1：說代碼不會減（第七輪改）", {
  expect_null(kits_codes_shift_note(c(8888, 9999), 0))
  expect_null(kits_codes_shift_note(c(8888, 9999), NULL))
  expect_match(kits_codes_shift_note(c(8888, 9999), 1), "代碼不會減，作答檔裡還是 8888、9999", fixed = TRUE)
  dir <- withr::local_tempdir()
  paths <- r5c_waves(dir, code = TRUE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    kd_domain(session, "emo", "distress")
    kd_click(session, "ack_codes")
    expect_no_match(kd_out(output, "checks"), "代碼不會減")
    kd_click(session, "do_shift")
    expect_match(kd_out(output, "checks"), "代碼不會減")
    kd_click(session, "run")
    expect_match(kd_out(output, "status"), "代碼不會減")
  })
})

# 3 ---------------------------------------------------------------------------
test_that("3 長轉寬選錯：狀態框只看到兩點提醒，其餘收進「還有 n 點」；不說「辨認同一個橫列」", {
  d <- tibble::tibble(id = sprintf("K%03d", 1:20), sex = rep(1:2, 10), age_m = rep(30:33, 5))
  for (k in 1:8) d[[paste0("emo", k)]] <- (seq_len(20) + k) %% 5
  out <- reshape_wider(d, wider_args(names_from = "sex", values_from = "id"), check_id = "age_m")
  expect_gte(length(out$warnings), 3)
  st <- reshape_done_status(out)
  expect_length(st$warnings, 2)
  # 其餘的提醒和摘要收成一個「還有 n 點」
  expect_length(st$points, 1)
  html <- as.character(kit_status_ui(st))
  n_more <- length(out$warnings) - 2 + length(out$summary)
  expect_match(html, paste0("還有 ", n_more, " 點"), fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("還有 [0-9]+ 點", html))), 1L)
  expect_no_match(html, "辨認同一個橫列")
  expect_true(any(grepl("辨認每一橫列的直欄", out$warnings, fixed = TRUE)))
  # 只有一點提醒：照舊（摘要可以接著列）
  one <- list(result = d, warnings = "a", summary = c("s1", "s2"))
  expect_equal(reshape_done_status(one)$warnings, "a")
})

test_that("3 長轉寬的畫面不再出現「辨認同一個橫列」", {
  files <- c("R/mod_reshape.R", "R/reshape_pipeline.R")
  root <- testthat::test_path("..", "..")
  skip_if_not(all(file.exists(file.path(root, files))))
  code <- unlist(lapply(file.path(root, files), readLines, encoding = "UTF-8"))
  expect_false(any(grepl("\\\\u8fa8\\\\u8a8d\\\\u540c\\\\u4e00\\\\u500b\\\\u6a6b\\\\u5217", code)))
})

# 6 ---------------------------------------------------------------------------
test_that("6 變項檔和 codebook：兩個方向用同一句", {
  note <- convert_dict_note()
  expect_match(note, "變項檔（_variables.csv）是精簡的 codebook", fixed = TRUE)
  # 第六輪：這一頁可以下載 codebook；說明裡不再重複這一句
  expect_match(note, "完整的 codebook 選好檔案就可以按「下載 codebook」", fixed = TRUE)
  ui <- as.character(mod_convert_ui("cv"))
  expect_no_match(ui, note, fixed = TRUE)
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "a.csv")
  utils::write.csv(data.frame(id = 1:3, x = 1:3), csv, row.names = FALSE)
  shiny::testServer(mod_convert_server, {
    session$setInputs(file = data.frame(name = "a.csv", size = file.size(csv), type = "",
                                        datapath = csv, stringsAsFactors = FALSE))
    session$setInputs(target = "sav")
    expect_match(output$dict_ui$html, note, fixed = TRUE)
    expect_no_match(output$dict_ui$html, "在串接、疊加或長/寬的分頁下載", fixed = TRUE)
  })
})
