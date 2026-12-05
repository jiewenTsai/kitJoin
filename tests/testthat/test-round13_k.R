# 第十三輪 K：kits 用 ④ 疊加的結果（w1a2、w2a2 這種開頭是波次的直欄）：
# 不再說成多波寬檔，改提「取出數字當時間點」；整理出錯只顯示訊息、session 不關；
# 各波直欄合成同一題號、從來沒有同一列都有值時放行；第 2 步清單的自然順序；單一串接檔的提醒

# 三波、TDCYP 那種命名：各波 ID 名稱不同、題目欄開頭是波次、w1a7 是文字（w2a7 是數字）
r13k_files <- function(dir) {
  set.seed(1313)
  mk <- function(w, idn, n, item_pre, txt) {
    df <- tibble::tibble(!!idn := seq_len(n) + 100)
    df[[paste0("w", w, "a2")]] <- sample(1:5, n, TRUE)
    df[[paste0("w", w, "a7")]] <- if (txt) sample(c("x", "y"), n, TRUE) else sample(1:5, n, TRUE)
    for (j in 1:3) {
      v <- sample(1:4, n, TRUE)
      v[sample(n, 2)] <- NA
      df[[paste0(item_pre, "_", j)]] <- v
    }
    df
  }
  w <- list(mk(1, "w1_id", 12, "w1b14", TRUE), mk(2, "w2_id", 10, "w2b16", FALSE), mk(3, "w3id", 8, "w3b14", FALSE))
  paths <- file.path(dir, sprintf("td_w%d.sav", 1:3))
  for (i in 1:3) haven::write_sav(w[[i]], paths[i])
  items <- file.path(dir, "items.csv")
  readr::write_csv(tibble::tibble(
    item_id = c(paste0("w1b14_", 1:3), paste0("w2b16_", 1:3), paste0("w3b14_", 1:3)),
    domain = "fam", item_id_out = rep(paste0("fam", 1:3), 3)
  ), items)
  list(paths = paths, items = items)
}

r13k_finish <- function(session, output, items) {
  kd_set(session, item_file = kd_upload(items))
  st <- kd_out(output, "items_status")
  kd_click(session, "ok2")
  for (b in c("do_shift", "ack_codes", "ack_dom", "ack_common")) kd_click(session, b)
  kd_click(session, "run")
  list(items_status = st, status = kd_out(output, "status"),
       long = readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                              col_types = readr::cols(.default = "c")))
}

test_that("疊加的結果：提「取出數字當時間點」，照做走到【完成，作答檔和用各波原檔轉的一樣", {
  dir <- withr::local_tempdir()
  f <- r13k_files(dir)
  a <- b <- NULL
  # 用各波原檔轉（原本的路）
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(f$paths), tabs = "kitsdata")
    kd_cells(session, "cohort", rep("S1", 3))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("w1_id", "w2_id", "w3id"))
    kd_click(session, "ok1")
    a <<- r13k_finish(session, output, f$items)
  })
  # 用 ④ 疊加的結果
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(f$paths))
    keys <- files$keys()
    session$setInputs(tabs = "stack", `stack-id_per_file` = TRUE)
    do.call(session$setInputs, stats::setNames(list("w1_id", "w2_id", "w3id"), paste0("stack-id_", keys)))
    session$setInputs(`stack-run` = 1)
    session$setInputs(tabs = "kitsdata", `kitsdata-source` = "stack")
    shape <- kd_out(output, "shape_ui")
    expect_match(shape, "取出數字當時間點", fixed = TRUE)
    expect_match(shape, "t1 → 1", fixed = TRUE)
    expect_no_match(shape, "多波寬檔", fixed = TRUE)
    expect_no_match(shape, "轉成一個橫列一個波次", fixed = TRUE)
    # 舊的按鈕送進來也不會出錯、session 不會關
    session$setInputs(`kitsdata-tf` = list(key = "stack", kind = "pivot"))
    expect_false(isTRUE(session$isClosed()))
    # 照畫面按「取出數字當時間點」
    session$setInputs(`kitsdata-tf` = list(key = "stack", kind = "wave_num"))
    expect_match(kd_out(output, "shape_ui"), "已從 wave 直欄取出數字", fixed = TRUE)
    kd_set(session, cell_cohort_stack__wave_num = "S1")
    kd_click(session, "ok1")
    expect_equal(kd_head_state(output, 1), "done")
    b <<- r13k_finish(session, output, f$items)
  })
  # 各波的直欄合成同一題號（fam1 ← w1b14_1、w2b16_1、w3b14_1）：疊加檔裡不會同一列都有值，放行
  expect_no_match(b$items_status, "不能是同一題", fixed = TRUE)
  expect_match(b$items_status, "沒問題", fixed = TRUE)
  expect_match(b$status, "【完成", fixed = TRUE)
  expect_no_match(b$status, "轉成一個橫列一個波次", fixed = TRUE)
  expect_setequal(b$long$wave_m, c("1", "2", "3"))
  expect_setequal(b$long$item_id, paste0("fam", 1:3))
  key <- function(d) {
    d <- as.data.frame(d[, c("subj_id", "wave_m", "item_id", "item_score", "domain")])
    rownames(d) <- NULL
    d[do.call(order, d), ]
  }
  expect_equal(nrow(b$long), 3 * (10 + 8 + 6))
  expect_equal(key(b$long), key(a$long), ignore_attr = TRUE)
})

test_that("同一個檔案兩直欄合成同一題號：有一列兩欄都有值時照樣擋下", {
  items <- tibble::tibble(column = c("a1", "b1"), domain = "d", item_id_out = c("q1", "q1"))
  rename <- kits_item_rename(items)
  apart <- tibble::tibble(a1 = c(1, NA, 2), b1 = c(NA, 3, NA))
  both <- tibble::tibble(a1 = c(1, NA, 2), b1 = c(NA, 3, 4))
  expect_length(kits_rename_problems(list(apart), "f", items, rename), 0)
  p <- kits_rename_problems(list(both), "f", items, rename)
  expect_length(p, 1)
  expect_match(p, "不能是同一題", fixed = TRUE)
})

test_that("多波寬檔轉換出錯（各波同一題的型別不同）：只顯示訊息、資料照原樣、session 不關", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "wide.csv")
  readr::write_csv(tibble::tibble(id = 1:4, a_t1 = c("x", "y", "x", "y"), a_t2 = c(1, 2, 3, 4),
                                  b_t1 = c(1, 2, 1, 2), b_t2 = c(2, 1, 2, 1)), path)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "kitsdata")
    expect_match(kd_out(output, "shape_ui"), "轉成一個橫列一個波次", fixed = TRUE)
    session$setInputs(`kitsdata-tf` = list(key = files$keys()[1], kind = "pivot"))
    expect_false(isTRUE(session$isClosed()))
    shape <- kd_out(output, "shape_ui")
    expect_match(shape, "沒辦法這樣整理", fixed = TRUE)
    expect_match(shape, "還原", fixed = TRUE)
    # 資料照原樣（第 1 步的表還是原本的直欄）
    expect_match(kd_out(output, "files_table"), "a_t1", fixed = TRUE)
    session$setInputs(`kitsdata-tf` = list(key = files$keys()[1], kind = "off"))
    expect_match(kd_out(output, "shape_ui"), "轉成一個橫列一個波次", fixed = TRUE)
  })
})

test_that("第 2 步的題目清單：題號中間有數字（w2b16_10_t2）也照自然順序；kits_natural_sort 不變", {
  x <- c("w2b16_1_t2", "w2b16_10_t2", "w2b16_2_t2")
  expect_equal(kits_display_sort(x), c("w2b16_1_t2", "w2b16_2_t2", "w2b16_10_t2"))
  expect_equal(kits_display_sort(c("a10", "a2", "a1", "b")), c("a1", "a2", "a10", "b"))
  # kits_natural_sort() 照舊（只看結尾的數字）；寫資料的地方不受影響
  expect_equal(kits_natural_sort(x), c("w2b16_10_t2", "w2b16_1_t2", "w2b16_2_t2"))
  dir <- withr::local_tempdir()
  path <- file.path(dir, "j.csv")
  df <- tibble::tibble(id = 1:3)
  for (j in c(1, 10, 2)) df[[paste0("w2b16_", j, "_t2")]] <- c(1, 2, 1)
  df$w1b14_1_t1 <- c(2, 1, 2)
  readr::write_csv(df, path)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "kitsdata")
    kd_click(session, "ok1")
    kd_pick(session, "w2b16_")
    lst <- kd_out(output, "items_list")
    expect_lt(regexpr("w2b16_2_t2", lst, fixed = TRUE), regexpr("w2b16_10_t2", lst, fixed = TRUE))
  })
})

test_that("單一檔案、直欄帶著兩種以上的波次記號：多說一句改用各波原檔或疊加的結果；一般單一檔案不說", {
  dir <- withr::local_tempdir()
  j <- file.path(dir, "j.csv")
  readr::write_csv(tibble::tibble(id = 1:3, x_t1 = c(1, 2, 1), y_t1 = 1, x_t2 = c(2, 1, 2), y_t2 = 2), j)
  o <- file.path(dir, "o.csv")
  readr::write_csv(tibble::tibble(id = 1:3, emo1 = c(1, 2, 1), emo2 = c(2, 1, 2)), o)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(j), tabs = "kitsdata")
    note <- kd_out(output, "single_note")
    expect_match(note, "時間點先填 0", fixed = TRUE)
    expect_match(note, "（_t1、_t2…）", fixed = TRUE)
    # 第十四輪：這個檔案上面有「轉成一個橫列一個波次」可以按，改成指向那個按鈕
    expect_match(note, "請按上面的「轉成一個橫列一個波次」", fixed = TRUE)
  })
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(o), tabs = "kitsdata")
    note <- kd_out(output, "single_note")
    expect_match(note, "時間點先填 0", fixed = TRUE)
    expect_no_match(note, "疊加的結果", fixed = TRUE)
  })
})

test_that("TDCYP w1–w5 疊加的結果：取出數字當時間點、題目表合成 fam，走到【完成（只看筆數）", {
  paths <- kg_tdcyp(sprintf("w%d_jsq.sav", 1:5))
  skip_if_not(all(file.exists(paths)), "TDCYP files not available")
  skip_on_cran()
  dir <- withr::local_tempdir()
  items <- file.path(dir, "items.csv")
  readr::write_csv(tibble::tibble(
    item_id = c(paste0("w1b14_", 1:9), paste0("w2b16_", 1:10), paste0("w3b14_", 1:15)),
    domain = "fam", item_id_out = c(paste0("fam", 1:9), paste0("fam", 1:10), paste0("fam", 1:15))
  ), items)
  idmap <- c(w1_jsq.sav = "w1_id", w2_jsq.sav = "w2_id", w3_jsq.sav = "w3id", w4_jsq.sav = "w4id", w5_jsq.sav = "w5_id")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths))
    keys <- files$keys()
    session$setInputs(tabs = "stack", `stack-id_per_file` = TRUE)
    do.call(session$setInputs, stats::setNames(as.list(unname(idmap[files$names()])), paste0("stack-id_", keys)))
    session$setInputs(`stack-run` = 1)
    session$setInputs(tabs = "kitsdata", `kitsdata-source` = "stack")
    expect_no_match(kd_out(output, "shape_ui"), "多波寬檔", fixed = TRUE)
    session$setInputs(`kitsdata-tf` = list(key = "stack", kind = "wave_num"))
    kd_set(session, cell_cohort_stack__wave_num = "S1")
    kd_click(session, "ok1")
    r <- r13k_finish(session, output, items)
    expect_no_match(r$items_status, "不能是同一題", fixed = TRUE)
    expect_match(r$status, "【完成", fixed = TRUE)
    expect_setequal(r$long$wave_m, c("1", "2", "3"))
    expect_equal(length(unique(r$long$item_id)), 15)
  })
})
