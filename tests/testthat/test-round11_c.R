# 第十一輪 C：kits 照「題數不一樣」的訊息走（下載題目表、只填 item_id_out、上傳）能跑完；
# 領域衝突在第 2、3 步就說；變項標籤比較去掉波次代號、題號自然排序；題目表只寫挑出來的題；
# 格式轉換 SAV 轉 CSV 也說自訂遺漏值變成空白

# 兩波：w1 有 w1q_1–w1q_5，w2 有 w2q_1–w2q_6（題數不同，不能用「合成同一組題號」）；
# 另有一個不是題目的數字直欄 wt（很多種值，像權重）
r11c_files <- function(dir) {
  set.seed(11)
  n <- 8
  w1 <- tibble::tibble(id = sprintf("K%02d", 1:n), wt = round(stats::runif(n, 0.5, 2), 3))
  for (j in 1:5) w1[[paste0("w1q_", j)]] <- sample(rep(1:4, 2))
  w2 <- tibble::tibble(id = sprintf("K%02d", 1:n), wt = round(stats::runif(n, 0.5, 2), 3))
  for (j in 1:6) w2[[paste0("w2q_", j)]] <- sample(rep(1:4, 2))
  paths <- file.path(dir, c("nq_w1.csv", "nq_w2.csv"))
  readr::write_csv(w1, paths[1])
  readr::write_csv(w2, paths[2])
  paths
}

r11c_step1 <- function(session, n = 2, ids = rep("id", n)) {
  kd_cells(session, "cohort", rep("S1", n))
  kd_cells(session, "subj_id", ids)
  kd_cells(session, "wave_m", as.character(seq_len(n)))
  kd_click(session, "ok1")
}

# 第 3 步還要決定的事：都照建議或「這樣就好」
r11c_ack_all <- function(session) {
  for (b in c("do_shift", "ack_codes", "ack_dom", "ack_common")) kd_click(session, b)
}

# 1 ---------------------------------------------------------------------------
test_that("1 照訊息字面走：下載題目表、只填 item_id_out、回第 2 步上傳，轉換跑得完", {
  dir <- withr::local_tempdir()
  paths <- r11c_files(dir)
  edited <- file.path(dir, "items_edit.csv")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    r11c_step1(session)
    kd_pick(session, "w1q_, w2q_")
    # 先試「合成同一組題號」：題數不一樣，訊息叫人去下載題目表
    kd_set(session, merge_groups = c("w1q_", "w2q_"), merge_name = "q")
    kd_click(session, "merge_apply")
    kd_click(session, "ok2")
    # 第 3 步按「下載題目表（CSV）」
    tab <- readr::read_csv(kit_test_download_file(session, "kitsdata-table_dl"),
                           col_types = readr::cols(.default = "c"))
    # 只寫挑出來的題（wt 沒挑，不寫進去）
    expect_setequal(tab$item_id, c(paste0("w1q_", 1:5), paste0("w2q_", 1:6)))
    expect_equal(unique(tab$domain), c("w1q", "w2q"))   # 預設的組名照樣寫出來
    # 只填 item_id_out（各波的同一題填同一個題號），其他都不動
    tab$item_id_out <- sub("^w[12]q_", "q", tab$item_id)
    readr::write_csv(tab, edited, na = "")
    # 回第 2 步「有題目表就上傳」
    kd_click(session, "edit2")
    kd_set(session, item_file = kd_upload(edited))
    st2 <- kd_out(output, "items_status")
    expect_no_match(st2, "對到不同的領域", fixed = TRUE)
    expect_match(st2, "用 item_id_out 合成一題", fixed = TRUE)
    expect_match(as.character(output[["kitsdata-items_status"]]$html), "kit-check ok", fixed = TRUE)
    expect_match(kd_out(output, "items_list"), "q6 w2q_6", fixed = TRUE)
    kd_click(session, "ok2")
    expect_true(is.na(kd_check_state(output, "不只一個領域")))
    r11c_ack_all(session)
    expect_match(kd_out(output, "ready"), "三步都好了", fixed = TRUE)
    kd_click(session, "run")
    expect_match(kd_out(output, "status"), "【完成", fixed = TRUE)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"))
    expect_setequal(unique(long$item_id), paste0("q", 1:6))
    expect_equal(unique(long$domain), "q")      # 合成同一個題號的直欄是同一個領域（合成後的組名）
    expect_equal(nrow(long), 8 * 5 + 8 * 6)
    expect_equal(sort(unique(long$wave_m[long$item_id == "q6"])), "2")
    # 結果區下載的題目表：領域是合成後的組名，再上傳一次也一樣
    again <- readr::read_csv(kit_test_download_file(session, "kitsdata-settings_dl"),
                             col_types = readr::cols(.default = "c"))
    expect_equal(unique(again$domain), "q")
  })
})

test_that("1 題目表給了不一樣的領域：第 2、3 步就說（不打勾）；照第 3 步說的改、或清空 domain 上傳，都跑得完", {
  dir <- withr::local_tempdir()
  paths <- r11c_files(dir)
  ab <- file.path(dir, "items_ab.csv")
  blank <- file.path(dir, "items_blank.csv")
  ids <- c(paste0("w1q_", 1:5), paste0("w2q_", 1:6))
  out <- sub("^w[12]q_", "q", ids)
  readr::write_csv(tibble::tibble(item_id = ids, domain = ifelse(startsWith(ids, "w1"), "a", "b"),
                                  item_id_out = out), ab)
  readr::write_csv(tibble::tibble(item_id = ids, domain = "", item_id_out = out), blank, na = "")

  # 照第 3 步說的：在題目表勾選這些直欄，用「對勾選的列」設成同一個領域
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    r11c_step1(session)
    kd_set(session, item_file = kd_upload(ab))
    st2 <- kd_out(output, "items_status")
    expect_match(st2, "這些輸出題號對到不同的領域：q1、q2、q3、q4、q5", fixed = TRUE)
    expect_match(st2, "請在第 3 步的題目表把這些直欄設成同一個領域", fixed = TRUE)
    expect_no_match(as.character(output[["kitsdata-items_status"]]$html), "kit-check ok", fixed = TRUE)
    kd_click(session, "ok2")
    expect_equal(kd_check_state(output, "5 個題號有不只一個領域"), "todo")
    expect_true(is.na(kd_check_state(output, "每一題都有領域")))
    expect_match(kd_out(output, "checks"), "用「對勾選的列」設成同一個領域", fixed = TRUE)
    expect_match(kd_out(output, "ready"), "第 3 步有", fixed = TRUE)
    kd_domain(session, "w1q_, w2q_", "emo")
    expect_true(is.na(kd_check_state(output, "不只一個領域")))
    r11c_ack_all(session)
    kd_click(session, "run")
    expect_match(kd_out(output, "status"), "【完成", fixed = TRUE)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"))
    expect_equal(unique(long$domain), "emo")
  })
  # 新的 session 上傳 domain 清空的題目表也跑得完（訊息不再提這條路，同一個 session 裡舊的領域會留著）（只有 item_id、domain、item_id_out 的表也可以）
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    r11c_step1(session)
    kd_set(session, item_file = kd_upload(blank))
    expect_no_match(kd_out(output, "items_status"), "對到不同的領域", fixed = TRUE)
    kd_click(session, "ok2")
    expect_true(is.na(kd_check_state(output, "不只一個領域")))
    r11c_ack_all(session)
    kd_click(session, "run")
    expect_match(kd_out(output, "status"), "【完成", fixed = TRUE)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"))
    expect_equal(unique(long$domain), "q")
    expect_setequal(unique(long$item_id), paste0("q", 1:6))
  })
})

test_that("1 題目表的領域是自己取的（和組名不同）時照用；沒合成的題，上傳的組名照舊算看過", {
  df <- tibble::tibble(w1q_1 = 1:3, w1q_2 = 1:3, w2q_1 = 1:3)
  s <- kits_domain_defaults(kits_item_settings(list(df), names(df), include = TRUE))
  up <- list(type = "table", data = tibble::tibble(
    item_id = names(df), domain = c("w1q", "w1q", "w2q"), item_id_out = c("q1", NA, "q1")
  ))
  got <- kits_domain_defaults(kits_settings_apply(s, up))
  expect_equal(got$domain, c("q", "w1q", "q"))
  expect_equal(got$source[2], "題目表")
  expect_length(kits_domain_clash(got), 0)
  up$data$domain <- c("emo", "emo", "mood")
  got <- kits_domain_defaults(kits_settings_apply(s, up))
  expect_equal(got$domain, c("emo", "emo", "mood"))
  expect_equal(kits_domain_clash(got), "q1")
  expect_match(kits_rename_problems(list(df), "a.csv", got, kits_item_rename(got)),
               "對到不同的領域：q1", all = FALSE)
})

# 2 ---------------------------------------------------------------------------
test_that("2 變項標籤比較：開頭的波次代號、題目代號、各波題幹不算不一樣；題號照自然順序", {
  core <- kits_label_core(c("W1:B14-1 家人很親近", "W2:B16-1下列是家人相處的情形？_家人很親近",
                            "第三波 家人很親近", "w1_q1 家人很親近"))
  expect_equal(unique(core$tail), "家人很親近")
  expect_equal(kits_natural_sort(c("fam10", "fam2", "fam1", "fam")), c("fam", "fam1", "fam2", "fam10"))

  mk <- function(w, labs) {
    df <- tibble::tibble(id = 1:3)
    for (j in seq_along(labs)) {
      df[[paste0("w", w, "b_", j)]] <- haven::labelled(c(1, 2, 3), label = labs[j])
    }
    df
  }
  same <- paste0("題目內容", 1:10)
  w2 <- paste0("W2:B16-", 1:10, "題幹？_", same)
  w2[2] <- "W2:B16-2題幹？_完全不同的題目"
  w2[10] <- "W2:B16-10題幹？_另一個不同的題目"
  dfs <- list(mk(1, paste0("W1:B14-", 1:10, " ", same)), mk(2, w2))
  cols <- c(paste0("w1b_", 1:10), paste0("w2b_", 1:10))
  items <- tibble::tibble(column = cols, domain = "fam", item_id_out = paste0("fam", rep(1:10, 2)))
  w <- kits_rename_warning(dfs, items, kits_item_rename(items))
  expect_match(w, "10 個輸出題號由不同的直欄合成（fam1 ← w1b_1、w2b_1；fam2 ← w1b_2、w2b_2；fam3", fixed = TRUE)
  expect_match(w, "這些題的變項標籤不一樣，請特別確認：fam2、fam10。", fixed = TRUE)
})

# 3 ---------------------------------------------------------------------------
test_that("3 題目表只寫挑出來的題；沒挑任何題時寫全部；短的表上傳回來設定一樣", {
  dir <- withr::local_tempdir()
  paths <- r11c_files(dir)
  saved <- file.path(dir, "saved.csv")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    r11c_step1(session)
    full <- readr::read_csv(kit_test_download_file(session, "kitsdata-table_dl"),
                            col_types = readr::cols(.default = "c"))
    expect_true("wt" %in% full$item_id)
    kd_pick(session, "w1q_", "emo")
    kd_click(session, "ok2")
    kd_click(session, "do_shift")
    file.copy(kit_test_download_file(session, "kitsdata-table_dl"), saved)
  })
  tab <- readr::read_csv(saved, col_types = readr::cols(.default = "c"))
  expect_equal(tab$item_id, paste0("w1q_", 1:5))
  expect_equal(unique(tab$domain), "emo")
  expect_equal(unique(tab$map_raw_to_score), "1=0;2=1;3=2;4=3")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    r11c_step1(session)
    kd_set(session, item_file = kd_upload(saved))
    expect_match(kd_out(output, "items_status"), "saved.csv：挑出 5 直欄", fixed = TRUE)
    again <- readr::read_csv(kit_test_download_file(session, "kitsdata-table_dl"),
                             col_types = readr::cols(.default = "c"))
    expect_equal(again, tab)
  })
})

# 4 ---------------------------------------------------------------------------
test_that("4 格式轉換 SAV 轉 CSV：和轉 DTA 一樣說幾個直欄的 SPSS 自訂遺漏值變成空白", {
  dir <- withr::local_tempdir()
  sav <- file.path(dir, "n.sav")
  haven::write_sav(tibble::tibble(
    id = 1:3,
    a = haven::labelled_spss(c(1, 99, 2), c("是" = 1, "否" = 2), na_values = 99),
    b = haven::labelled_spss(c(1, 2, 98), c("是" = 1), na_range = c(90, 99)),
    c = haven::labelled_spss(c(1, 2, 1), c("是" = 1), na_values = 99)
  ), sav)
  for (target in c("csv", "csv.gz")) {
    out <- file.path(dir, target); dir.create(out)
    res <- convert_file(sav, "n.sav", target, out)
    expect_true(any(grepl("2 個直欄的 SPSS 自訂遺漏值已變成空白。", res$notes, fixed = TRUE)))
  }
  # 沒有自訂遺漏值的 SAV 不說
  plain <- file.path(dir, "p.sav")
  haven::write_sav(tibble::tibble(id = 1:3, a = haven::labelled(c(1, 2, 1), c("是" = 1))), plain)
  out <- file.path(dir, "p"); dir.create(out)
  res <- convert_file(plain, "p.sav", "csv", out)
  expect_false(any(grepl("SPSS 自訂遺漏值", res$notes, fixed = TRUE)))
  shiny::testServer(kit_server, {
    session$setInputs(tabs = "convert", `convert-file` = kd_upload(sav), `convert-target` = "csv")
    session$setInputs(`convert-run` = 1)
    expect_match(kd_text(output[["convert-status"]]), "2 個直欄的 SPSS 自訂遺漏值已變成空白", fixed = TRUE)
  })
})

# TDCYP（真實資料；沒有檔案時略過）：w1b14、w2b16、w3b14 照訊息字面走 ----------------
test_that("TDCYP：家庭量表三波題數不同，只填 item_id_out 上傳就轉得出來；標籤提醒只列真的不同的題", {
  files <- kg_tdcyp(sprintf("w%d_jsq.sav", 1:3))
  skip_if_not(all(file.exists(files)), "TDCYP files not found")
  dir <- withr::local_tempdir()
  edited <- file.path(dir, "k_table_edit.csv")
  up <- data.frame(name = basename(files), size = file.size(files), type = "", datapath = files,
                   stringsAsFactors = FALSE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up, tabs = "kitsdata")
    r11c_step1(session, 3, c("w1_id", "w2_id", "w3id"))
    kd_pick(session, "w1b14_, w2b16_, w3b14_")
    kd_click(session, "ok2")
    tab <- readr::read_csv(kit_test_download_file(session, "kitsdata-table_dl"),
                           col_types = readr::cols(.default = "c"))
    hit <- grepl("^(w1b14_|w2b16_|w3b14_)[0-9]+$", tab$item_id)
    expect_true(all(hit))                       # 只寫挑出來的題，不是上千直欄
    expect_lt(max(nchar(tab$map_raw_to_score)), 200)
    tab$item_id_out <- paste0("fam", sub(".*_", "", tab$item_id))
    readr::write_csv(tab, edited, na = "")
    kd_click(session, "edit2")
    kd_set(session, item_file = kd_upload(edited))
    expect_no_match(kd_out(output, "items_status"), "對到不同的領域", fixed = TRUE)
    kd_click(session, "ok2")
    expect_true(is.na(kd_check_state(output, "不只一個領域")))
    r11c_ack_all(session)
    kd_click(session, "run")
    st <- kd_out(output, "status")
    expect_match(st, "【完成", fixed = TRUE)
    n_items <- length(unique(tab$item_id_out))
    expect_match(st, paste0(n_items, " 題。"), fixed = TRUE)
    # 標籤提醒：照自然順序，而且不是每一題都列
    m <- regmatches(st, regexpr("請特別確認：[^。]*", st))
    if (length(m) == 1) {
      listed <- strsplit(sub("請特別確認：", "", m), "、")[[1]]
      expect_equal(listed, kits_natural_sort(listed))
      expect_lt(length(listed), 5)
    }
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"), col_select = c("item_id", "domain", "wave_m"))
    expect_equal(unique(long$domain), "fam")
    expect_equal(length(unique(long$item_id)), n_items)
    expect_gte(sum(tapply(long$wave_m, long$item_id, function(x) length(unique(x))) >= 2), 9)
  })
})
