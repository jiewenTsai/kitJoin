# 第十輪 C：kits 題數不同時指出 item_id_out、kits 第 1 步認 pre/post/follow、
# 長轉寬在上千直欄的疊加檔上不再慢、格式轉換頁「例如」用資料裡的代碼

# 1 ---------------------------------------------------------------------------
test_that("1 題數不同不能合成時，訊息指出題目表的 item_id_out（不多停一次）", {
  df <- tibble::tibble(w1b_1 = 1:3, w1b_2 = 1:3, w2b_1 = 1:3, w2b_2 = 1:3, w2b_3 = 1:3)
  s <- kits_item_settings(list(df), names(df), include = TRUE)
  g <- kits_item_groups(s, list(df))
  err <- tryCatch(kits_merge_groups(s, g, c("w1b_", "w2b_"), "fam"), error = conditionMessage)
  expect_match(err, "題數不一樣", fixed = TRUE)
  expect_match(err, "不能一題對一題合成", fixed = TRUE)
  expect_match(err, "「下載題目表（CSV）」", fixed = TRUE)
  expect_match(err, "item_id_out", fixed = TRUE)
  expect_match(err, "「有題目表就上傳」", fixed = TRUE)
  # 題數一樣照舊合成
  df2 <- tibble::tibble(w1b_1 = 1:3, w1b_2 = 1:3, w2b_1 = 1:3, w2b_2 = 1:3)
  s2 <- kits_item_settings(list(df2), names(df2), include = TRUE)
  out <- kits_merge_groups(s2, kits_item_groups(s2, list(df2)), c("w1b_", "w2b_"), "fam")
  expect_equal(out$item_id_out, c("fam1", "fam2", "fam1", "fam2"))
})

test_that("1 按鈕與上傳區的名字和頁面上一樣", {
  ui <- paste(as.character(mod_kitsdata_ui("k")), collapse = "")
  expect_match(ui, "有題目表就上傳", fixed = TRUE)
  expect_match(kits_settings_export(kits_item_settings(list(tibble::tibble(q1 = 1:2)), "q1")) |> names() |>
                 paste(collapse = ","), "item_id_out", fixed = TRUE)
})

# 3 ---------------------------------------------------------------------------
test_that("3 kits 第 1 步：emo_pre/post/follow 和 emo_w1–3 一樣猜到 1、2、3，單位是波次序號", {
  dfs <- list(tibble::tibble(id = 1), tibble::tibble(id = 1), tibble::tibble(id = 1))
  g <- kits_step1_guess(dfs, c("emo_pre.sav", "emo_post.sav", "emo_follow.sav"), c("t1", "t2", "t3"))
  expect_equal(g$wave_m, c("1", "2", "3"))
  expect_equal(kits_guess_wave_unit(g, dfs), "index")
  # 倒著上傳也一樣：每個檔名各自認
  g2 <- kits_step1_guess(dfs, c("emo_follow.sav", "emo_post.sav", "emo_pre.sav"))
  expect_equal(g2$wave_m, c("3", "2", "1"))
  # 原本的規則先用：W/T/M 加數字、KIT 檔名的月齡
  expect_equal(kits_step1_guess(dfs, c("emo_w1.sav", "emo_w2.sav", "emo_w3.sav"))$wave_m, c("1", "2", "3"))
  kit <- kits_step1_guess(dfs[1:2], c("kit_M03_M12.csv", "kit_M03_M24.csv"))
  expect_equal(kit$wave_m, c("12", "24"))
  # 單一檔案：照舊是單一世代、單一波次
  one <- kits_step1_guess(dfs[1], "emo_pre.sav")
  expect_true(attr(one, "single"))
  expect_equal(one$wave_m, "0")
  # 猜不到的檔名：照舊空白
  expect_equal(kits_step1_guess(dfs[1:2], c("alpha.sav", "beta.sav"))$wave_m, c("", ""))
})

test_that("3 kits 頁：直接上傳 emo_pre/post/follow，第 1 步填 1、2、3（波次序號）", {
  dir <- withr::local_tempdir()
  paths <- file.path(dir, c("emo_pre.sav", "emo_post.sav", "emo_follow.sav"))
  for (w in 1:3) {
    haven::write_sav(tibble::tibble(id = sprintf("K%03d", 1:6), emo1 = haven::labelled(c(1:5, w), c("never" = 1, "always" = 5))),
                     paths[w])
  }
  up <- data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
                   stringsAsFactors = FALSE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up, tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_click(session, "ok1")
    head1 <- kd_out(output, "head1")
    expect_match(head1, "1、2、3（波次序號）", fixed = TRUE)
    expect_no_match(head1, "（月）", fixed = TRUE)
  })
})

# 4 ---------------------------------------------------------------------------
test_that("4 格式轉換：像遺漏值代碼的提醒用這個檔案裡的代碼當例子；沒有候選時 9999", {
  dir <- withr::local_tempdir()
  df <- tibble::tibble(
    id = c("01", "02", "03", "04", "05", "06"),
    q1 = haven::labelled(c(1, 2, 97, 98, 98, 3), c("skip" = 97, "missing" = 98)),
    q2 = c(1, 2, 3, 4, 5, 98)
  )
  sav <- file.path(dir, "codes.sav")
  haven::write_sav(df, sav)
  out <- file.path(dir, "o"); dir.create(out)
  res <- convert_file(sav, "codes.sav", "csv", out)
  expect_gt(res$code_cells, 0)
  expect_equal(res$code_examples, c("97", "98"))

  shiny::testServer(mod_convert_server, {
    session$setInputs(file = upload_files(sav))
    session$setInputs(target = "csv", labels_as_text = FALSE, run = 1)
    html <- output$status$html
    expect_match(html, "格像遺漏值代碼（例如 97、98）", fixed = TRUE)
    expect_no_match(html, "例如 9999", fixed = TRUE)
  })

  # 沒有像代碼的值：不提醒，也沒有例子
  plain <- file.path(dir, "plain.sav")
  haven::write_sav(tibble::tibble(id = c("01", "02"), q = c(1, 2)), plain)
  out2 <- file.path(dir, "o2"); dir.create(out2)
  res2 <- convert_file(plain, "plain.sav", "csv", out2)
  expect_equal(res2$code_cells, 0)
  expect_length(res2$code_examples, 0)
})

# 2 ---------------------------------------------------------------------------
# 和 test-mod_reshape.R 的 fake_files()、reshape_args() 一樣（各測試檔的函式不共用）
r10c_reshape_args <- function(dfs) {
  n <- length(dfs)
  files <- list(
    keys = shiny::reactive(sprintf("f%d", seq_len(n))),
    names = shiny::reactive(sprintf("file%d.csv", seq_len(n))),
    labels = shiny::reactive(sprintf("t%d", seq_len(n))),
    data = shiny::reactive(dfs),
    encodings = shiny::reactive(rep("UTF-8", n))
  )
  working <- list(data = files$data, source = shiny::reactive("raw"), code_cells = shiny::reactive(0L))
  list(files = files, working = working, goto = function(tab) NULL)
}

test_that("2 長轉寬：重複的橫列表沒有重複時和逐列算的一樣（快的路）", {
  d <- tibble::tibble(id = c(1, 1, 2, NA, NA), w = c("t1", "t2", "t1", "t1", "t1"), x = 1:5)
  dup <- check_key_unique(d, c("id", "w"))
  expect_false(dup$ok)
  expect_equal(dup$n_keys, 1)
  expect_equal(dup$rows[["列次"]], 4:5)
  ok <- check_key_unique(d[1:3, ], c("id", "w"))
  expect_true(ok$ok)
  expect_equal(names(ok$rows), c("列次", "id", "w", "重複次數"))
  expect_equal(nrow(ok$rows), 0)
})

test_that("2 長轉寬：上千直欄時，細節的表只列前 30 直欄並說出來；一般的檔案照舊", {
  n_id <- 6
  long <- tibble::tibble(id = rep(seq_len(n_id), each = 2), wave = rep(c("t1", "t2"), n_id),
                         stamp = seq_len(2 * n_id))
  for (j in seq_len(40)) long[[paste0("v", j)]] <- ifelse(long$wave == "t1", j, NA)
  vals <- paste0("v", 1:40)
  shiny::testServer(mod_reshape_server, args = r10c_reshape_args(list(long)), {
    session$setInputs(
      file = "f1", direction = "wider", id_auto = TRUE,
      names_from = "wave", values_from = vals, name_mode = "sep",
      names_sep = "_", names_prefix = "", names_vary = "fastest", values_fill = ""
    )
    session$setInputs(run = 1)
    expect_match(output$status$html, "轉換完成")
    # 結果本身不受影響：每一個值直欄都攤開
    expect_equal(kit_result_dims(result()$result), c(12, 2 + 80))
    expect_equal(ncol(result()$empty), 3 + 40)
    details <- output$result_details$html
    expect_match(details, "以下全部的橫列、前 30 直欄", fixed = TRUE)
    expect_match(details, "被拆開的橫列（共 12 橫列 × 44 直欄，以下全部的橫列、前 30 直欄。）", fixed = TRUE)
    expect_equal(lengths(regmatches(output$empty_table, gregexpr("<th[ >]", output$empty_table))), 30)
    expect_equal(lengths(regmatches(output$id_rows, gregexpr("<th[ >]", output$id_rows))), 30)
  })
  # 一般的檔案：沒有「前 30 直欄」
  small <- long[, c("id", "wave", "stamp", "v1", "v2")]
  shiny::testServer(mod_reshape_server, args = r10c_reshape_args(list(small)), {
    session$setInputs(
      file = "f1", direction = "wider", id_auto = TRUE,
      names_from = "wave", values_from = c("v1", "v2"), name_mode = "sep",
      names_sep = "_", names_prefix = "", names_vary = "fastest", values_fill = ""
    )
    session$setInputs(run = 1)
    details <- output$result_details$html
    expect_no_match(details, "前 30 直欄", fixed = TRUE)
    expect_match(details, "被拆開的橫列（共 12 橫列，以下是全部。）", fixed = TRUE)
  })
})

test_that("2 長轉寬：要填的值上千直欄時，看值像不像編號只算一次 ID 欄（結果不變）", {
  d <- tibble::tibble(id = rep(1:3, each = 2), wave = rep(c("t1", "t2"), 3), code = letters[1:6],
                      student_id = 101:106, score = c(1, 2, 3, 4, 5, 6))
  w <- wider_choice_warnings(d, wider_args(id_cols = "id", names_from = "wave",
                                           values_from = c("student_id", "score", "code")))
  expect_true(any(grepl("student_id", w)))
  w2 <- wider_choice_warnings(d, wider_args(id_cols = "id", names_from = "wave", values_from = "code"))
  expect_true(any(grepl("code 是文字直欄", w2, fixed = TRUE)))
})

test_that("2 長轉寬的程式碼：上千直欄時先按欄名換行（畫面上的程式碼框不用逐字斷行）；一般長度照舊一行", {
  nm <- c("id", "wave", sprintf("w%da%d", rep(1:5, each = 400), rep(1:400, 5)))
  df <- as.data.frame(stats::setNames(replicate(length(nm), 1, simplify = FALSE), nm))
  code <- code_wider(wider_args(id_cols = "id", names_from = "wave", values_from = nm[-(1:2)]), df)$tidy
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  code_only <- lines[!grepl("^#", lines)]
  expect_true(all(nchar(code_only) <= 70))
  expect_silent(parse(text = code))
  expect_true(any(grepl("^    values_from = c\\($", lines)))
  t <- system.time(kitDesign:::kit_code_text(list(code = code, width = 70, label = "x")))[["elapsed"]]
  expect_lt(t, 5)
  small <- code_wider(wider_args(id_cols = "id", names_from = "wave", values_from = c("w1a1", "w1a2")), df)$tidy
  expect_match(small, "values_from = c(w1a1, w1a2)", fixed = TRUE)
})
