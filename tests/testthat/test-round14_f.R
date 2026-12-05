# 第十四輪 F：只改文字（資料、下載都不變）
# 1 kits 單一個真正的多波寬檔：single_note 指向上面的「轉成一個橫列一個波次」
# 2 kits 用 ④ 疊加的結果、波次名稱不帶數字：擋下的訊息說怎麼改波次名稱再疊加，或改用各波原檔
# 3 遺漏值頁：列出的代碼以外，還有沒有標籤的 97、999 時接上 na_unlabelled_code_text() 那一句
# 4 依標籤、有換到格子時，也說範圍內沒換的「7 跳答」
# 5 低：整理出錯的型別訊息用中文；完成框「例如」放實際代碼；串接 base R 文字 ID 的排序註解

r14f_write <- function(dfs, files) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  paths <- file.path(dir, files)
  for (i in seq_along(dfs)) haven::write_sav(dfs[[i]], paths[i])
  paths
}

# 第 2 步挑題目、第 3 步把要決定的事都按掉、轉換
r14f_finish <- function(session, output, prefix) {
  kd_pick(session, prefix)
  kd_click(session, "ok2")
  for (b in c("do_shift", "ack_codes", "ack_dom", "ack_common")) kd_click(session, b)
  kd_click(session, "run")
  kd_out(output, "status")
}

# 三波、每波一個檔：id、e1–e3（1–4）
r14f_waves <- function() {
  set.seed(1401)
  lapply(1:3, function(w) {
    n <- 10
    tibble::tibble(id = as.numeric(seq_len(n)), e1 = sample(1:4, n, TRUE), e2 = sample(1:4, n, TRUE),
                   e3 = sample(1:4, n, TRUE))
  })
}

test_that("1 單一個多波寬檔：single_note 指向上面的轉換按鈕；照做走到【完成", {
  set.seed(1402)
  n <- 12
  wide <- tibble::tibble(id = as.numeric(seq_len(n)))
  for (s in c("a", "b")) for (t in 1:3) wide[[paste0(s, "_t", t)]] <- sample(1:4, n, TRUE)
  path <- r14f_write(list(wide), "wide.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "kitsdata")
    expect_match(kd_out(output, "shape_ui"), "轉成一個橫列一個波次", fixed = TRUE)
    note <- kd_out(output, "single_note")
    expect_match(note, "要分波次的話，請按上面的「轉成一個橫列一個波次」。", fixed = TRUE)
    expect_no_match(note, "改用各波的原檔", fixed = TRUE)
    # 照字面按上面的按鈕
    session$setInputs(`kitsdata-tf` = list(key = files$keys()[1], kind = "pivot"))
    expect_match(kd_out(output, "shape_ui"), "已轉成一個橫列一個孩子的一個波次", fixed = TRUE)
    expect_no_match(kd_out(output, "single_note"), "要分波次的話", fixed = TRUE)
    kd_set(session, cell_cohort_f1__pivot = "S1")
    kd_click(session, "ok1")
    expect_equal(kd_head_state(output, 1), "done")
    status <- r14f_finish(session, output, "a, b")
    expect_match(status, "【完成", fixed = TRUE)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"))
    expect_setequal(long$wave_m, c("1", "2", "3"))
    expect_equal(nrow(long), n * 3 * 2)
  })
})

test_that("1 串接結果（直欄帶 _t1、_t2 但沒有轉換可以按）：照舊說改用各波原檔或疊加的結果", {
  set.seed(1403)
  n <- 8
  joined <- tibble::tibble(id = as.numeric(seq_len(n)),
                           w1b14_1_t1 = sample(1:4, n, TRUE), w1b14_2_t1 = sample(1:4, n, TRUE),
                           w2b16_1_t2 = sample(1:4, n, TRUE), w2b16_2_t2 = sample(1:4, n, TRUE))
  path <- r14f_write(list(joined), "join.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "kitsdata")
    expect_no_match(kd_out(output, "shape_ui"), "轉成一個橫列一個波次", fixed = TRUE)
    note <- kd_out(output, "single_note")
    expect_match(note, "要分波次的話，請改用各波的原檔，或 ④ 疊加的結果。", fixed = TRUE)
    expect_no_match(note, "請按上面的", fixed = TRUE)
  })
})

test_that("1 一般的單一檔（沒有波次記號）：single_note 沒有波次那一句", {
  path <- r14f_write(r14f_waves()[1], "w1.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "kitsdata")
    expect_no_match(kd_out(output, "single_note"), "要分波次的話", fixed = TRUE)
  })
})

test_that("2 疊加結果、波次名稱 pre/post/fu：訊息說改波次名稱再疊加；兩條路照字面都走到【完成", {
  paths <- r14f_write(r14f_waves(), sprintf("w%d.sav", 1:3))
  # 文字的波次欄（pre、post）在 app 裡會有 as.numeric() 的 NAs introduced by coercion（以前就有）
  withr::local_options(warn = -1)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths))
    session$elapse(500)
    session$setInputs(`upload-label_f1` = "pre", `upload-label_f2` = "post", `upload-label_f3` = "fu")
    session$elapse(500)
    session$setInputs(tabs = "stack", `stack-run` = 1)
    session$setInputs(tabs = "kitsdata", `kitsdata-source` = "stack")
    expect_no_match(kd_out(output, "shape_ui"), "取出數字當時間點", fixed = TRUE)
    kd_set(session, cell_cohort_stack = "S1", cell_wave_m_stack = "wave")
    kd_click(session, "ok1")
    status <- r14f_finish(session, output, "e")
    expect_match(status, "④ 疊加的結果裡沒有數字的時間點直欄", fixed = TRUE)
    expect_match(status, "請到「檔案上傳」把波次名稱改成帶數字的（例如 t1、t2、2019）", fixed = TRUE)
    expect_match(status, "到「直向波次疊加」再按一次「執行疊加」，回到這一頁按「取出數字當時間點」", fixed = TRUE)
    expect_match(status, "或把資料來源改成「上傳的檔案」，用各波的原檔", fixed = TRUE)
    expect_no_match(status, "時間點另外選一個數字直欄", fixed = TRUE)

    # 路一：照字面到「檔案上傳」改名 t1、t2、t3，到「直向波次疊加」再按「執行疊加」，回來按「取出數字當時間點」
    session$setInputs(tabs = "upload", `upload-label_f1` = "t1", `upload-label_f2` = "t2", `upload-label_f3` = "t3")
    session$elapse(500)
    session$setInputs(tabs = "stack", `stack-run` = 2)
    session$setInputs(tabs = "kitsdata")
    expect_match(kd_out(output, "shape_ui"), "取出數字當時間點", fixed = TRUE)
    session$setInputs(`kitsdata-tf` = list(key = "stack", kind = "wave_num"))
    expect_match(kd_out(output, "shape_ui"), "已從 wave 直欄取出數字", fixed = TRUE)
    kd_set(session, cell_cohort_stack__wave_num = "S1")
    kd_click(session, "ok1")
    expect_equal(kd_head_state(output, 1), "done")
    status <- r14f_finish(session, output, "e")
    expect_match(status, "【完成", fixed = TRUE)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"))
    expect_setequal(long$wave_m, c("1", "2", "3"))
  })
  # 路二：資料來源改成「上傳的檔案」，用各波原檔（波次名稱還是 pre/post/fu）
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths))
    session$elapse(500)
    session$setInputs(`upload-label_f1` = "pre", `upload-label_f2` = "post", `upload-label_f3` = "fu")
    session$elapse(500)
    session$setInputs(tabs = "stack", `stack-run` = 1)
    session$setInputs(tabs = "kitsdata", `kitsdata-source` = "stack")
    session$setInputs(`kitsdata-source` = "files")
    kd_cells(session, "cohort", rep("S1", 3))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_click(session, "ok1")
    expect_equal(kd_head_state(output, 1), "done")
    status <- r14f_finish(session, output, "e")
    expect_match(status, "【完成", fixed = TRUE)
  })
})

test_that("2 上傳的檔案、波次欄是不帶數字的文字：訊息照舊（請回原檔改…）", {
  dfs <- lapply(r14f_waves(), function(d) {
    d$wv <- "pre"
    d
  })
  p <- kits_number_problems(dfs[1], "w1.sav", list(wave_m = "wv"))
  expect_length(p$problems, 1)
  expect_match(p$problems, "請回原檔改", fixed = TRUE)
  expect_no_match(p$problems, "疊加的結果裡", fixed = TRUE)
  q <- kits_number_problems(dfs[1], "x", list(wave_m = "wv"), from_stack = TRUE)
  expect_match(q$problems, "④ 疊加的結果裡沒有數字的時間點直欄", fixed = TRUE)
})

# 遺漏值頁的測試資料
r14f_nolab7 <- function() {
  set.seed(1404)
  n <- 60
  d <- tibble::tibble(id = sprintf("C%03d", seq_len(n)))
  for (j in 1:3) {
    v <- sample(c(1:5, 97, 999), n, TRUE, prob = c(rep(.17, 5), .08, .07))
    v[sample(n, 6)] <- 7
    d[[paste0("x", j)]] <- haven::labelled(as.numeric(v), c(`低` = 1, `高` = 5, `跳答` = 7))
  }
  d
}
r14f_emo <- function() {
  set.seed(1405)
  n <- 40
  d <- tibble::tibble(id = as.numeric(seq_len(n)))
  for (j in 1:4) {
    v <- sample(c(1:5, 8888, 9999), n, TRUE, prob = c(rep(.18, 5), .05, .05))
    d[[paste0("emo", j)]] <- haven::labelled(as.numeric(v), c(`從不` = 1, `總是` = 5, `不適用` = 8888, `未填答` = 9999))
  }
  d$age <- as.numeric(sample(18:30, n, TRUE))
  d
}
r14f_tdc <- function() {
  set.seed(1406)
  n <- 80
  lab <- c(`非常不同意` = 1, `不同意` = 2, `普通` = 3, `同意` = 4, `非常同意` = 5,
           `沒有上網過_跳答` = 7, `不知道` = 97, `拒答` = 98, `未填答` = 99)
  d <- tibble::tibble(id = sprintf("T%03d", seq_len(n)))
  for (j in 1:3) {
    v <- sample(c(1:5, 7, 97, 98, 99), n, TRUE, prob = c(rep(.15, 5), .1, .05, .05, .05))
    d[[paste0("q", j)]] <- haven::labelled(as.numeric(v), lab)
  }
  d
}

test_that("3 有標籤的代碼以外還有沒有標籤的 97、999：代碼那一行、依標籤的預覽都接上那一句", {
  path <- r14f_write(list(r14f_nolab7()), "nolab7.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    found <- kd_text(output[["missing-codes_found"]])
    expect_match(found, "你的檔案裡出現的代碼：7 跳答。你的檔案裡有像遺漏值代碼的值：97、999（只算沒有這個值的數值標籤的格子，請先確認不是真的值）", fixed = TRUE)
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default())
    lf <- kd_text(output[["missing-label_found"]])
    expect_match(lf, "偵測到 3 個直欄有遺漏值標籤", fixed = TRUE)
    expect_match(lf, "你的檔案裡有像遺漏值代碼的值：97、999", fixed = TRUE)
    session$setInputs(`missing-run` = 1)
    expect_match(kd_text(output[["missing-status"]]), "【完成", fixed = TRUE)
  })
})

test_that("3 有標籤標成遺漏的 99 不再說成「沒有數值標籤」", {
  d <- r14f_nolab7()
  d$age <- haven::labelled(as.numeric(c(rep(99, 5), sample(18:30, nrow(d) - 5, TRUE))), c(`未填答` = 99))
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  extra <- na_unlabelled_extra(list(d), kw)
  expect_match(extra, "：97、999（", fixed = TRUE)
  expect_true(99 %in% na_listed_code_values(list(d), kw))
  # 不給 skip 時照舊（round 13 的說法和例子不變）
  expect_identical(na_unlabelled_code_text(list(r14f_nolab7()[, c("id", "x1")])),
                   na_unlabelled_code_text(list(r14f_nolab7()[, c("id", "x1")]), skip = NULL))
})

test_that("3、4 一般資料（emo 這種）：不出現新的句子", {
  path <- r14f_write(list(r14f_emo()), "emo.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    found <- kd_text(output[["missing-codes_found"]])
    expect_match(found, "你的檔案裡出現的代碼：8888 不適用、9999 未填答", fixed = TRUE)
    expect_no_match(found, "像遺漏值代碼的值", fixed = TRUE)
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default())
    expect_no_match(kd_text(output[["missing-label_found"]]), "像遺漏值代碼的值", fixed = TRUE)
    session$setInputs(`missing-run` = 1)
    st <- kd_text(output[["missing-status"]])
    expect_match(st, "【完成】", fixed = TRUE)
    expect_no_match(st, "範圍內", fixed = TRUE)
    session$setInputs(`missing-na_mode` = "codes", `missing-codes` = "8888, 9999", `missing-run` = 2)
    expect_match(kd_text(output[["missing-status"]]), "【完成】", fixed = TRUE)
  })
})

test_that("4 依標籤、有換到格子：7 跳答（同欄有 97 不知道）第十五輪起照樣換掉，97 留著；範圍內那一句不出現", {
  # 第十五輪（使用者同意改資料）：97 不知道不算選項上界，7 沒有上網過_跳答 算代碼
  d <- r14f_tdc()
  path <- r14f_write(list(d), "tdc.sav")
  n_rep <- sum(vapply(d[c("q1", "q2", "q3")], function(x) sum(as.numeric(x) %in% c(7, 98, 99)), numeric(1)))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-run` = 1)
    st <- kd_text(output[["missing-status"]])
    expect_match(st, paste0("共替換 ", n_rep, " 格為 NA"), fixed = TRUE)
    expect_match(st, "q1（7）、q2（7）、q3（7）", fixed = TRUE)
    expect_no_match(st, "範圍", fixed = TRUE)
    expect_no_match(st, "改用「依代碼清單」填這個代碼", fixed = TRUE)
    expect_match(output[["missing-result"]]$html, "下載處理後的檔案")
    session$setInputs(`missing-view_file` = "1")
    out <- utils::read.csv(kit_test_download_file(session, "missing-download_csv"))
    expect_true(97 %in% out$q1)
    expect_false(any(out$q1 %in% c(7, 98, 99)))
  })
})

test_that("5 整理出錯：型別不同時用中文說；其他錯誤照舊用第一行", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "wide.csv")
  readr::write_csv(tibble::tibble(id = 1:4, a_t1 = c("x", "y", "x", "y"), a_t2 = c(1, 2, 3, 4),
                                  b_t1 = c(1, 2, 1, 2), b_t2 = c(2, 1, 2, 1)), path)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "kitsdata")
    session$setInputs(`kitsdata-tf` = list(key = files$keys()[1], kind = "pivot"))
    shape <- kd_out(output, "shape_ui")
    expect_match(shape, "沒辦法這樣整理（a_t1 是文字、a_t2 是數字）", fixed = TRUE)
    expect_no_match(shape, "Can't combine", fixed = TRUE)
    # 還沒轉成功：single_note 照舊說改用各波原檔或疊加的結果
    expect_match(kd_out(output, "single_note"), "改用各波的原檔", fixed = TRUE)
  })
  expect_equal(kits_error_text(simpleError("boom\nmore lines")), "boom")
})

test_that("5 完成框：「例如」後面是作答檔裡真的有的代碼", {
  set.seed(1407)
  d <- tibble::tibble(id = as.numeric(1:20), e1 = c(97, 99, sample(1:4, 18, TRUE)),
                      e2 = c(99, sample(1:4, 19, TRUE)))
  path <- r14f_write(list(d), "w1.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), `missing-codes` = "97, 99", tabs = "kitsdata")
    kd_set(session, cell_cohort_f1 = "S1")
    kd_click(session, "ok1")
    st <- r14f_finish(session, output, "e")
    expect_match(st, "看起來像遺漏值代碼（例如 97、99）", fixed = TRUE)
    expect_no_match(st, "8888", fixed = TRUE)
  })
})

test_that("5 串接 base R：ID 一開始就是文字時也說照文字排（1、10、2…）", {
  dir <- withr::local_tempdir()
  files <- c("w1.sav", "w2.sav")
  haven::write_sav(tibble::tibble(id = as.character(c(1, 2, 10)), q = 1:3), file.path(dir, files[1]))
  haven::write_sav(tibble::tibble(id = as.character(c(1, 10, 11)), q = 1:3), file.path(dir, files[2]))
  read <- lapply(files, function(x) read_data_file(file.path(dir, x), x)$data)
  f <- code_files(files, c("t1", "t2"), lapply(read, names), 2L, types = lapply(read, code_col_types))
  snip <- code_join(f, "id", "full_join")
  expect_match(snip$base, "# ID 是文字：merge() 照文字排（1、10、2…）", fixed = TRUE)
  expect_no_match(snip$tidy, "照文字排", fixed = TRUE)
  # 去前導 0（先轉成文字）也說
  snip_z <- code_join(f, "id", "full_join", id_normalize = "zeros")
  expect_match(snip_z$base, "# ID 是文字：merge() 照文字排", fixed = TRUE)
  # 數字 ID：不說
  haven::write_sav(tibble::tibble(id = c(1, 2, 10), q = 1:3), file.path(dir, files[1]))
  haven::write_sav(tibble::tibble(id = c(1, 10, 11), q = 1:3), file.path(dir, files[2]))
  read <- lapply(files, function(x) read_data_file(file.path(dir, x), x)$data)
  f <- code_files(files, c("t1", "t2"), lapply(read, names), 2L, types = lapply(read, code_col_types))
  expect_no_match(code_join(f, "id", "full_join")$base, "照文字排", fixed = TRUE)
})
