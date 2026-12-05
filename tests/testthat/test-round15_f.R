# 第十五輪 F
# 1 依標籤的範圍規則（使用者同意改資料）：一串 9、標籤不是遺漏值字的代碼（97 不知道或不清楚）不算選項上界，
#   同欄的「95 不適用」照樣換掉；狀態框的範圍內那一句只說還留著的值、真正的原因，不說「可能是真的答案」
# 2 依代碼清單：「你的檔案裡出現的代碼」也列每個直欄都標成遺漏的 1–9 代碼（7 跳答）；照字面填會換掉
# 3 「像遺漏值代碼的值」：每個出現的直欄都有標籤的值不列；說法改成「只算沒有這個值的數值標籤的格子」
# 4 kits 疊加來源：疊加的結果變了，上一次的【停下來】拿掉

r15f_write <- function(dfs, files) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  paths <- file.path(dir, files)
  for (i in seq_along(dfs)) haven::write_sav(dfs[[i]], paths[i])
  paths
}

# TDCYP 的樣子：1–5 題有 95 不適用、97 不知道或不清楚、99 遺漏值；是非題「1 沒有_請跳答」；沒有標籤的體重
r15f_tdcyp <- function() {
  set.seed(1501)
  n <- 120
  d <- tibble::tibble(w1_id = as.numeric(10000 + seq_len(n)))
  lab18 <- c(`沒有` = 1, `少數` = 2, `一半` = 3, `多數` = 4, `全部` = 5,
             `不適用_目前身份非學生` = 95, `不知道或不清楚` = 97, `遺漏值` = 99)
  d$w1a18 <- haven::labelled(as.numeric(sample(c(1:5, 95, 97, 99), n, TRUE)), lab18)
  d$w1a22 <- haven::labelled(as.numeric(sample(c(1:5, 95, 97, 99), n, TRUE)), lab18)
  d$w1a28 <- haven::labelled(as.numeric(sample(c(1, 2, 99), n, TRUE)),
                             c(`沒有_請跳答A31題` = 1, `有_請續答A30-1題` = 2, `遺漏值` = 99))
  d$weight <- as.numeric(sample(c(40:99), n, TRUE))
  d
}

r15f_emo <- function() {
  set.seed(1502)
  n <- 40
  d <- tibble::tibble(id = as.numeric(seq_len(n)))
  for (j in 1:4) {
    v <- sample(c(1:5, 8888, 9999), n, TRUE, prob = c(rep(.18, 5), .05, .05))
    d[[paste0("emo", j)]] <- haven::labelled(as.numeric(v), c(`從不` = 1, `總是` = 5, `不適用` = 8888, `未填答` = 9999))
  }
  d$age <- as.numeric(sample(18:30, n, TRUE))
  d
}

test_that("1 規則：97 不知道不算上界，95 不適用換掉；1 沒有_請跳答、97、沒有標籤的值不動", {
  d <- r15f_tdcyp()
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  expect_setequal(unname(label_na_codes_of(d$w1a18, kw)), c(95, 99))
  expect_setequal(unname(label_na_codes_of(d$w1a28, kw)), 99)
  # 沒有其他一般選項時照舊（97 當上界）
  only <- haven::labelled(c(95, 97, 95), c(`不適用` = 95, `不知道` = 97))
  expect_null(label_na_codes_of(only, kw))
  path <- r15f_write(list(d), "w1.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-run` = 1)
    st <- kd_text(output[["missing-status"]])
    n_rep <- sum(as.numeric(d$w1a18) %in% c(95, 99)) + sum(as.numeric(d$w1a22) %in% c(95, 99)) +
      sum(as.numeric(d$w1a28) == 99)
    expect_match(st, paste0("共替換 ", n_rep, " 格為 NA"), fixed = TRUE)
    expect_no_match(st, "可能是真的答案", fixed = TRUE)
    expect_no_match(st, "95 不適用", fixed = TRUE)
    expect_match(st, paste0("依數值標籤：標籤含上面關鍵字的值在同一直欄其他選項的範圍內，",
                            "照範圍規則當成答案留著，沒有換成 NA：w1a28 的 1 沒有_請跳答A31題（", sum(as.numeric(d$w1a28) == 1), " 格）。"),
                 fixed = TRUE)
    expect_no_match(st, "依代碼清單」填", fixed = TRUE)
    session$setInputs(`missing-view_file` = "1")
    out <- utils::read.csv(kit_test_download_file(session, "missing-download_csv"))
    expect_false(any(out$w1a18 %in% c(95, 99)))
    expect_equal(sum(out$w1a18 == 97, na.rm = TRUE), sum(as.numeric(d$w1a18) == 97))
    expect_equal(sum(out$w1a28 == 1, na.rm = TRUE), sum(as.numeric(d$w1a28) == 1))
    expect_equal(out$weight, d$weight)
  })
})

test_that("1 還留著的 95（直欄沒有其他一般選項）：說是哪個直欄、因為同欄有 97 不知道", {
  d <- r15f_tdcyp()
  d$w1a50 <- haven::labelled(as.numeric(rep(c(95, 97, 95), 40)), c(`不適用` = 95, `不知道或不清楚` = 97))
  info <- label_na_in_range_info(list(d), parse_na_keywords(kit_na_label_keywords_default()))
  expect_equal(info$col[nzchar(info$blocker)], "w1a50")
  path <- r15f_write(list(d), "w1.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-run` = 1)
    st <- kd_text(output[["missing-status"]])
    expect_match(st, paste0("依數值標籤：這些直欄還有不當成遺漏值的代碼（97 不知道或不清楚），",
                            "比它小的有標籤代碼照範圍規則當成答案留著，沒有換成 NA：w1a50 的 95 不適用（80 格）。",
                            "分析前請先檢查這些直欄。"), fixed = TRUE)
    expect_no_match(st, "可能是真的答案", fixed = TRUE)
  })
  # 一格都沒有的值不說
  d$w1a50 <- haven::labelled(as.numeric(rep(c(97, 1), 60)), c(`不適用` = 95, `不知道或不清楚` = 97))
  info <- label_na_in_range_info(list(d), parse_na_keywords(kit_na_label_keywords_default()))
  expect_null(na_in_range_text(info[info$col == "w1a50", ]))
})

test_that("1 一般資料（emo 這種）：狀態框沒有範圍的句子", {
  path <- r15f_write(list(r15f_emo()), "emo.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-run` = 1)
    st <- kd_text(output[["missing-status"]])
    expect_match(st, "【完成】", fixed = TRUE)
    expect_no_match(st, "範圍", fixed = TRUE)
  })
})

test_that("1 TDCYP（真的資料，只看格數）：w1a18、w1a22 的 95 不適用換掉，狀態框不再說它", {
  path <- kg_tdcyp("w1_jsq.sav")
  skip_if_not(file.exists(path), "TDCYP data not available")
  w1 <- haven::read_sav(path, col_select = c("w1a18", "w1a22"))
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  expect_true(95 %in% label_na_codes_of(w1$w1a18, kw))
  expect_false(97 %in% label_na_codes_of(w1$w1a18, kw))
  withr::local_options(warn = -1)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-run` = 1)
    st <- kd_text(output[["missing-status"]])
    expect_no_match(st, "可能是真的答案", fixed = TRUE)
    expect_no_match(st, "95 不適用", fixed = TRUE)
    session$setInputs(`missing-view_file` = "1")
    out <- utils::read.csv(kit_test_download_file(session, "missing-download_csv"))
    expect_equal(sum(out$w1a18 == 95, na.rm = TRUE), 0)
    expect_equal(sum(out$w1a22 == 95, na.rm = TRUE), 0)
    expect_equal(sum(out$w1a18 == 97, na.rm = TRUE), sum(as.numeric(w1$w1a18) == 97, na.rm = TRUE))
  })
})

# multi_nolab 的樣子：q01–q04 有 7 跳答（標籤），沒有標籤的 97、98、999；age 有 99 未填答
r15f_multi <- function() {
  set.seed(1503)
  n <- 80
  d <- tibble::tibble(id = sprintf("M%03d", seq_len(n)))
  lab <- c(`非常不同意` = 1, `不同意` = 2, `普通` = 3, `同意` = 4, `非常同意` = 5, `沒有上網過_跳答` = 7)
  for (j in 1:4) {
    v <- sample(c(1:5, 7, 97, 98, 999), n, TRUE, prob = c(rep(.15, 5), .1, .05, .05, .05))
    d[[sprintf("q%02d", j)]] <- haven::labelled(as.numeric(v), lab)
  }
  d$age <- haven::labelled(as.numeric(c(rep(99, 6), sample(18:30, n - 6, TRUE))), c(`未填答` = 99))
  d
}

# 代碼框下面那一行裡的數字（「7 沒有上網過_跳答、99 未填答。…：97、98、999（…）」）
r15f_line_codes <- function(line) {
  line <- sub("（.*$", "", line)
  hits <- regmatches(line, gregexpr("(?<![0-9A-Za-z_])[0-9]+(?![0-9])", line, perl = TRUE))[[1]]
  unique(hits)
}

test_that("2 依代碼清單：那一行列出 7 跳答；照字面把那一行的代碼填進清單，7 跳答換掉、其他值不動", {
  d <- r15f_multi()
  path <- r15f_write(list(d), "multi_nolab.sav")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "missing")
    found <- kd_text(output[["missing-codes_found"]])
    expect_match(found, "你的檔案裡出現的代碼：7 沒有上網過_跳答、99 未填答。", fixed = TRUE)
    codes <- r15f_line_codes(found)
    expect_setequal(codes, c("7", "99", "97", "98", "999"))
    session$setInputs(`missing-codes` = paste(codes, collapse = ", "), `missing-run` = 1)
    st <- kd_text(output[["missing-status"]])
    expect_match(st, "【完成", fixed = TRUE)
    session$setInputs(`missing-view_file` = "1")
    out <- utils::read.csv(kit_test_download_file(session, "missing-download_csv"))
    for (q in sprintf("q%02d", 1:4)) {
      expect_true(all(out[[q]] %in% c(1:5, NA)))
      expect_equal(sum(is.na(out[[q]])), sum(as.numeric(d[[q]]) %in% c(7, 97, 98, 999)))
    }
    expect_equal(sum(is.na(out$age)), 6)
    expect_equal(out$age[!is.na(out$age)], as.numeric(d$age)[7:80])
  })
})

test_that("2 有直欄把 7 當一般答案（1–7 分、沒有標籤）：7 不列進那一行", {
  d <- r15f_multi()
  d$x7 <- as.numeric(sample(1:7, nrow(d), TRUE))
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  expect_length(na_small_codes_safe(list(d), 7, kw), 0)
  line <- na_codes_found_text(list(d), kw, max = 6L, safe_small = TRUE)
  expect_false("7" %in% r15f_line_codes(line))
  # 預設（上傳頁等其他地方用的）照舊
  expect_identical(na_codes_found_text(list(r15f_multi()), kw, max = 6L), "99 未填答…")
})

test_that("2 一般資料（emo 這種）：那一行不變", {
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  e <- list(r15f_emo())
  expect_identical(na_codes_found_text(e, kw, max = 6L, safe_small = TRUE), na_codes_found_text(e, kw, max = 6L))
})

test_that("3 每個出現的直欄都有標籤的 97（不知道）不列；只在沒有標籤的直欄出現的值才列", {
  d <- r15f_tdcyp()
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  d$weight <- as.numeric(sample(40:90, nrow(d), TRUE))
  d$income <- as.numeric(c(rep(999, 3), sample(1:500, nrow(d) - 3)))
  extra <- na_unlabelled_extra(list(d), kw)
  expect_match(extra, "你的檔案裡有像遺漏值代碼的值：", fixed = TRUE)
  expect_match(extra, "（只算沒有這個值的數值標籤的格子，請先確認不是真的值）", fixed = TRUE)
  expect_no_match(extra, "97", fixed = TRUE)
  expect_match(extra, "999", fixed = TRUE)
  # 97 也出現在沒有標籤的直欄：列出來
  d$income[4] <- 97
  expect_match(na_unlabelled_extra(list(d), kw), "97", fixed = TRUE)
  expect_identical(na_unlabelled_extra(list(r15f_emo()), kw), "")
})

test_that("4 kits 疊加來源：回上傳改波次名稱、再疊加，上一次的【停下來】拿掉；照字面走到【完成", {
  set.seed(1504)
  waves <- lapply(1:3, function(w) {
    n <- 10
    tibble::tibble(id = as.numeric(seq_len(n)), e1 = sample(1:4, n, TRUE), e2 = sample(1:4, n, TRUE),
                   e3 = sample(1:4, n, TRUE))
  })
  paths <- r15f_write(waves, sprintf("w%d.sav", 1:3))
  finish <- function(session, output) {
    kd_pick(session, "e")
    kd_click(session, "ok2")
    for (b in c("do_shift", "ack_codes", "ack_dom", "ack_common")) kd_click(session, b)
    kd_click(session, "run")
    kd_out(output, "status")
  }
  withr::local_options(warn = -1)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths))
    session$elapse(500)
    session$setInputs(`upload-label_f1` = "pre", `upload-label_f2` = "mid", `upload-label_f3` = "post")
    session$elapse(500)
    session$setInputs(tabs = "stack", `stack-run` = 1)
    session$setInputs(tabs = "kitsdata", `kitsdata-source` = "stack")
    kd_set(session, cell_cohort_stack = "S1", cell_wave_m_stack = "wave")
    kd_click(session, "ok1")
    expect_match(finish(session, output), "【停下來】", fixed = TRUE)
    # 回上傳改名：疊加的結果拿掉了，舊訊息也拿掉
    session$setInputs(tabs = "upload", `upload-label_f1` = "t1", `upload-label_f2` = "t2", `upload-label_f3` = "t3")
    session$elapse(500)
    session$setInputs(tabs = "kitsdata")
    expect_no_match(kd_out(output, "status"), "pre", fixed = TRUE)
    expect_no_match(kd_out(output, "status"), "【停下來】", fixed = TRUE)
    session$setInputs(tabs = "stack", `stack-run` = 2)
    session$setInputs(tabs = "kitsdata")
    expect_no_match(kd_out(output, "status"), "【停下來】", fixed = TRUE)
    session$setInputs(`kitsdata-tf` = list(key = "stack", kind = "wave_num"))
    kd_set(session, cell_cohort_stack__wave_num = "S1")
    kd_click(session, "ok1")
    expect_match(finish(session, output), "【完成", fixed = TRUE)
  })
})

test_that("第十六輪：是非題「1 有／2 沒有_請跳答／95 不適用／97 不知道」的 2 不換、95 照第十五輪換掉", {
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  yn <- haven::labelled(c(1, 2, 2, 95, 97),
                        labels = c("有" = 1, "沒有_請跳答第5題" = 2, "不適用" = 95, "不知道" = 97))
  expect_equal(unname(label_na_codes_of(yn, kw)), 95)
  # 1–5 量尺仍照第十五輪：95 不適用、7 跳答換掉，97 留著
  sc <- haven::labelled(c(1, 5, 7, 95, 97),
                        labels = c("非常不同意" = 1, "非常同意" = 5, "跳答" = 7, "不適用" = 95, "不知道" = 97))
  expect_setequal(unname(label_na_codes_of(sc, kw)), c(7, 95))
})

test_that("第十七輪：只寫「跳答」「不適用」的小代碼照第十五輪換掉（1 有／7 跳答／97 不知道）", {
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  a <- haven::labelled(c(1, 7, 97), labels = c("有" = 1, "跳答" = 7, "不知道" = 97))
  expect_equal(unname(label_na_codes_of(a, kw)), 7)
  b <- haven::labelled(c(1, 8, 97), labels = c("有使用" = 1, "不適用" = 8, "不知道" = 97))
  expect_equal(unname(label_na_codes_of(b, kw)), 8)
})

test_that("第十七輪：範圍規則句子照直欄分開寫，不同直欄的代碼不寫成一串", {
  info <- data.frame(col = c("yn2", "only", "only"), text = c("2 沒有_請跳答第5題", "95 不適用", "95 不適用"),
                     blocker = "97 不知道", n = c(44L, 2L, 1L), stringsAsFactors = FALSE)
  expect_equal(na_in_range_text(info), paste0(
    "依數值標籤：這些直欄還有不當成遺漏值的代碼（97 不知道），比它小的有標籤代碼照範圍規則當成答案留著，",
    "沒有換成 NA：yn2 的 2 沒有_請跳答第5題（44 格）、only 的 95 不適用（3 格）。分析前請先檢查這些直欄。"))
  many <- data.frame(col = paste0("c", 1:6), text = "1 沒有_請跳答", blocker = "", n = 10L, stringsAsFactors = FALSE)
  expect_match(na_in_range_text(many), "c1 的 1 沒有_請跳答（10 格）、c2 的 1 沒有_請跳答（10 格）、c3 的 1 沒有_請跳答（10 格）、c4 的 1 沒有_請跳答（10 格）… 等 6 個直欄，共 60 格。", fixed = TRUE)
})
