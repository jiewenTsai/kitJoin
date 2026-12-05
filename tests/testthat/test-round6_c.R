# 大學生對抗測試第六輪（C）：長/寬的用詞與提醒順序、格式轉換的 codebook 與 DTA、kits 的時間點確認

r6c_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：同一批 30 個孩子，每個孩子的 age_m 不一樣
r6c_waves <- function(dir, n = 30) {
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = sprintf("K%03d", seq_len(n)),
      sex = haven::labelled(rep(1:2, length.out = n), c("男" = 1, "女" = 2)),
      age_m = 30 + 12 * (w - 1) + seq_len(n) %% 11,
      emo1 = seq_len(n) %% 3 + 1, emo2 = (seq_len(n) + 1) %% 3 + 1
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

# 一波的寬資料（id、sex、age_m、emo1…emo8）
r6c_wide <- function(n = 20) {
  d <- tibble::tibble(id = sprintf("K%03d", seq_len(n)), sex = rep(1:2, length.out = n),
                      age_m = rep(30:33, length.out = n))
  for (k in 1:8) d[[paste0("emo", k)]] <- (seq_len(n) + k) %% 5
  d
}

# 1 ---------------------------------------------------------------------------
test_that("1 長轉寬：「辨認每一橫列的直欄」，不再說「認出同一個人」；不把 age_m 當成人", {
  root <- testthat::test_path("..", "..")
  files <- file.path(root, c("R/mod_reshape.R", "R/reshape_pipeline.R"))
  skip_if_not(all(file.exists(files)))
  code <- unlist(lapply(files, readLines, encoding = "UTF-8"))
  expect_false(any(grepl("認出同一個人", code, fixed = TRUE)))
  # 原文：認出同一個人
  expect_false(any(grepl("\\u8a8d\\u51fa\\u540c\\u4e00\\u500b\\u4eba", code, fixed = TRUE)))
  expect_equal(WIDER_LABELS[["id_cols"]], "辨認每一橫列的直欄")
  ui <- as.character(wider_controls_ui(shiny::NS("x")))
  expect_match(ui, "其餘的直欄都用來辨認每一橫列（預設）", fixed = TRUE)
  expect_match(ui, "例如 id，或 id＋wave", fixed = TRUE)

  out <- reshape_wider(r6c_wide(), wider_args(names_from = "sex", values_from = "id"), check_id = "age_m")
  w <- out$warnings[grepl("不像長資料", out$warnings)]
  expect_length(w, 1)
  expect_match(w, "age_m 相同的資料被拆成好幾個橫列", fixed = TRUE)
  expect_no_match(w, "同一個 age_m", fixed = TRUE)
})

# 4 ---------------------------------------------------------------------------
test_that("4 長轉寬選 sex 當新直欄名稱：那一點排第一，畫面看得到", {
  out <- reshape_wider(r6c_wide(), wider_args(names_from = "sex", values_from = "id"), check_id = "age_m")
  expect_match(out$warnings[1], "^新直欄名稱來自 sex")
  expect_match(out$warnings[2], "^要填進新直欄的值選了 id")
  html <- as.character(kit_status_ui(reshape_done_status(out)))
  shown <- sub("(?s)<details.*", "", html, perl = TRUE)
  expect_match(shown, "新直欄名稱來自 sex", fixed = TRUE)
  # 只選錯新直欄名稱時：仍是第一點
  out2 <- reshape_wider(r6c_wide(), wider_args(names_from = "sex", values_from = "emo1"))
  expect_match(out2$warnings[1], "^新直欄名稱來自 sex")
})

# 9 ---------------------------------------------------------------------------
test_that("9 寬轉長完成：「直向波次疊加」那一句一直看得到", {
  out <- reshape_longer(r6c_wide(), list(cols = paste0("emo", 1:8)))
  expect_false(any(grepl("直向波次疊加", out$summary, fixed = TRUE)))
  expect_match(out$note, "請用「直向波次疊加」", fixed = TRUE)
  # 有兩點以上提醒、其他收進「還有 n 點」時也看得到
  out$warnings <- c("a", "b", "c")
  html <- as.character(kit_status_ui(reshape_done_status(out)))
  shown <- gsub("(?s)<details.*?</details>", "", html, perl = TRUE)
  expect_match(shown, "直向波次疊加", fixed = TRUE)
  html1 <- as.character(kit_status_ui(reshape_done_status(list(result = out$result, warnings = "a",
                                                                summary = out$summary, note = out$note))))
  expect_match(gsub("(?s)<details.*?</details>", "", html1, perl = TRUE), "直向波次疊加", fixed = TRUE)
})

# 8 ---------------------------------------------------------------------------
test_that("8 寬轉長：只猜到一組直欄時先選好那一組", {
  g <- reshape_guess_format(r6c_wide())
  expect_equal(reshape_longer_preselect(g), paste0("emo", 1:8))
  expect_equal(reshape_longer_preselect(NULL), character(0))
  # 長格式：不先選
  long <- tibble::tibble(id = rep(1:3, each = 2), wave = rep(1:2, 3), score = 1:6)
  expect_equal(reshape_longer_preselect(reshape_guess_format(long)), character(0))
  # 兩組：不猜
  two <- tibble::tibble(id = 1:4, emo1 = 1, emo2 = 1, emo3 = 1, lan1 = 1, lan2 = 1, lan3 = 1)
  g2 <- reshape_guess_format(two)
  if (nrow(g2$groups) > 1) expect_equal(reshape_longer_preselect(g2), character(0))
})

# 2、5、10 --------------------------------------------------------------------
test_that("2 CSV 轉 SAV：變項檔那一句只出現一次", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "a.csv")
  utils::write.csv(data.frame(id = 1:3, x = 1:3), csv, row.names = FALSE)
  note <- convert_dict_note()
  expect_no_match(as.character(mod_convert_ui("convert")), note, fixed = TRUE)
  shiny::testServer(mod_convert_server, {
    session$setInputs(file = data.frame(name = "a.csv", size = file.size(csv), type = "",
                                        datapath = csv, stringsAsFactors = FALSE))
    session$setInputs(target = "sav")
    html <- as.character(output$dict_ui$html)
    expect_equal(lengths(regmatches(html, gregexpr(note, html, fixed = TRUE))), 1L)
  })
})

test_that("5 格式轉換：轉換後可以下載 codebook（SAV 的標籤都在）", {
  dir <- withr::local_tempdir()
  sav <- r6c_waves(dir)[1]
  out_dir <- file.path(dir, "out")
  dir.create(out_dir)
  res <- convert_file(sav, basename(sav), "csv", out_dir)
  expect_equal(convert_codebook_name(res$out_name), "emo_w1_codebook.csv")
  f <- file.path(dir, "cb.csv")
  convert_write_codebook(res, f)
  cb <- readr::read_csv(f, show_col_types = FALSE)
  expect_equal(cb[["欄位"]], c("id", "sex", "age_m", "emo1", "emo2"))
  expect_match(cb[["數值標籤"]][2], "1 = 男", fixed = TRUE)
  expect_match(convert_dict_note(), "下載 codebook", fixed = TRUE)

  shiny::testServer(mod_convert_server, {
    session$setInputs(file = data.frame(name = basename(sav), size = file.size(sav), type = "",
                                        datapath = sav, stringsAsFactors = FALSE))
    session$setInputs(target = "csv", run = 1)
    html <- as.character(output$result$html)
    expect_match(html, "下載 codebook", fixed = TRUE)
    expect_match(html, "codebook 是資料字典", fixed = TRUE)
    path <- kit_test_download_file(session, "download_codebook")
    expect_true(file.exists(path))
    expect_equal(nrow(readr::read_csv(path, show_col_types = FALSE)), 5L)
  })
})

test_that("10 格式轉換可以轉成 DTA（標籤留著）", {
  expect_true("dta" %in% convert_targets("sav"))
  expect_true("dta" %in% convert_targets("csv"))
  dir <- withr::local_tempdir()
  sav <- r6c_waves(dir)[1]
  out_dir <- file.path(dir, "out")
  dir.create(out_dir)
  res <- convert_file(sav, basename(sav), "dta", out_dir)
  expect_equal(res$out_name, "emo_w1.dta")
  expect_null(res$dict_path)
  back <- haven::read_dta(res$out_path)
  expect_equal(nrow(back), 30L)
  expect_equal(attr(back$sex, "labels"), c("男" = 1, "女" = 2))
  # CSV 也可以
  csv <- file.path(dir, "a.csv")
  utils::write.csv(data.frame(id = 1:3, x = 1:3), csv, row.names = FALSE)
  res2 <- convert_file(csv, "a.csv", "dta", out_dir)
  expect_equal(nrow(haven::read_dta(res2$out_path)), 3L)
  # 用 R 怎麼做
  code <- code_convert("w1.sav", "dta")
  expect_match(code, "write_dta(data, \"w1.dta\", version = 15)", fixed = TRUE)
  expect_match(code_convert("a.csv", "dta"), "read_csv", fixed = TRUE)
})

# 3、6、7 ---------------------------------------------------------------------
test_that("3 時間點選 age_m（單位月）：要按「我確定」才能轉換；單位說明講清楚", {
  dir <- withr::local_tempdir()
  paths <- r6c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("age_m", "age_m", "age_m"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_set(session, wave_unit = "month")
    expect_match(kd_out(output, "step1_problems"), "我確定時間點是每個孩子的月齡", fixed = TRUE)
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    kd_domain(session, "emo", "distress")
    try(kd_click(session, "do_shift"), silent = TRUE)
    expect_match(kd_out(output, "ready"), "第 1 步確認時間點", fixed = TRUE)
    kd_click(session, "run")
    status <- kd_out(output, "status")
    expect_match(status, "還不能轉換", fixed = TRUE)
    expect_match(status, "像每個孩子的實際月齡", fixed = TRUE)
    kd_click(session, "ack_wave")
    expect_match(kd_out(output, "step1_problems"), "已確認時間點是每個孩子的月齡", fixed = TRUE)
    kd_click(session, "run")
    expect_match(kd_out(output, "status"), "完成")
    # 改回 1、2、3：不用再確認
  })
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_set(session, wave_unit = "index")
    expect_no_match(kd_out(output, "step1_problems"), "我確定", fixed = TRUE)
    note <- kd_out(output, "wave_unit_note")
    expect_match(note, "這裡的月齡是每個檔案（每一波）一個值，不是每個孩子自己的月齡", fixed = TRUE)
  })
})

test_that("6 波次重複停下來時只說問題；7 說「還有」那一節的全名", {
  dir <- withr::local_tempdir()
  paths <- r6c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("1", "1", "1"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_set(session, wave_unit = "index")
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    kd_domain(session, "emo", "distress")
    try(kd_click(session, "do_shift"), silent = TRUE)
    kd_click(session, "run")
    status <- kd_out(output, "status")
    expect_match(status, "波次重複", fixed = TRUE)
    expect_no_match(status, "visit_id", fixed = TRUE)
    expect_no_match(status, "計分對照", fixed = TRUE)
  })
  dfs <- replicate(3, tibble::tibble(id = sprintf("K%03d", 1:30), age_m = 30 + 1:30 %% 11, emo1 = 1),
                   simplify = FALSE)
  s <- kits_step1_spec(dfs, paste0("emo_w", 1:3, ".sav"),
                       list(cohort = rep("S1", 3), wave_m = rep("age_m", 3), subj_id = rep("id", 3)))
  expect_match(s$wave_spread, "「還有性別、實際月齡、波次標籤」裡的「實際月齡」", fixed = TRUE)
  expect_no_match(s$wave_spread, "還有…", fixed = TRUE)
})
