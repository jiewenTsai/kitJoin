# 第十二輪 C：kits 第 2 步「看挑出來的題目」照自然順序；第 1 步 pre／post／followup_1／followup_2
# 猜成 1–4；舊的全欄題目表（include FALSE 的列、ID 和文字直欄）不算「找不到」；
# 長寬頁的猜測不把 w1…、w2… 開頭的各波各題說成一組

r12c_write <- function(dir, names, cols, n = 8) {
  set.seed(12)
  paths <- file.path(dir, names)
  for (k in seq_along(paths)) {
    d <- tibble::tibble(id = sprintf("K%02d", seq_len(n)))
    for (cl in cols[[k]]) d[[cl]] <- sample(rep(1:4, length.out = n))
    readr::write_csv(d, paths[k])
  }
  paths
}

# 1 ---------------------------------------------------------------------------
test_that("1 看挑出來的題目：題號照自然順序（a1、a2、…、a10、a11）", {
  dir <- withr::local_tempdir()
  paths <- r12c_write(dir, "one.csv", list(paste0("a", 1:11)))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    kd_cells(session, "subj_id", "id")
    kd_click(session, "ok1")
    kd_pick(session, "a")
    txt <- kd_out(output, "items_list")
    pos <- vapply(paste0("a", c(1, 2, 9, 10, 11)), function(x) regexpr(paste0(x, " ", x, "( |$)"), txt), integer(1))
    expect_true(all(pos > 0))
    expect_false(is.unsorted(pos))
  })
})

# 2 ---------------------------------------------------------------------------
test_that("2 第 1 步：pre、post、followup_1、followup_2 猜成 1、2、3、4，不說波次重複", {
  df <- tibble::tibble(id = 1:3, emo1 = 1)
  dfs <- rep(list(df), 4)
  fn <- c("emo_pre.csv", "emo_post.csv", "emo_followup_1.csv", "emo_followup_2.csv")
  expect_equal(kits_step1_guess(dfs, fn)$wave_m, c("1", "2", "3", "4"))
  # 上傳順序倒過來：每個檔還是自己的時間點
  expect_equal(kits_step1_guess(dfs, rev(fn))$wave_m, c("4", "3", "2", "1"))
  # 不變的：W／T 編號、只有一個檔、兩個世代的同一波（編號和結尾數字一樣）
  expect_equal(kits_step1_guess(rep(list(df), 3), c("emo_w1.csv", "emo_w2.csv", "emo_w3.csv"))$wave_m,
               c("1", "2", "3"))
  expect_equal(kits_step1_guess(rep(list(df), 2), c("emo_T1.csv", "emo_T3.csv"))$wave_m, c("1", "3"))
  one <- kits_step1_guess(list(df), "emo_followup_2.csv")
  expect_true(attr(one, "single"))
  expect_equal(one$wave_m, "0")
  expect_equal(kits_step1_guess(rep(list(df), 2), c("groupA_2.csv", "groupB_2.csv"))$wave_m, c("2", "2"))
  # 看不出波次的檔還是空白
  expect_equal(kits_step1_guess(rep(list(df), 3), c("emo_pre.csv", "emo_post.csv", "other.csv"))$wave_m,
               c("1", "2", ""))

  # 整頁走一次：不填時間點，照猜的跑完，四個時間點
  dir <- withr::local_tempdir()
  paths <- r12c_write(dir, fn, rep(list(paste0("emo", 1:3)), 4))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", rep("S1", 4))
    kd_cells(session, "subj_id", rep("id", 4))
    expect_no_match(kd_out(output, "step1_problems"), "重複", fixed = TRUE)
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    for (b in c("do_shift", "ack_codes", "ack_dom", "ack_common")) kd_click(session, b)
    kd_click(session, "run")
    st <- kd_out(output, "status")
    expect_match(st, "【完成", fixed = TRUE)
    expect_no_match(st, "波次重複", fixed = TRUE)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"))
    expect_setequal(unique(long$wave_m), c("1", "2", "3", "4"))
  })
})

# 3 ---------------------------------------------------------------------------
test_that("3 舊的全欄題目表：include FALSE 的列、資料裡有的 ID／文字直欄不算找不到", {
  dir <- withr::local_tempdir()
  set.seed(3)
  n <- 8
  w1 <- tibble::tibble(w1_id = sprintf("K%02d", 1:n), w1a2_1_k = sample(c("x", "y z"), n, TRUE))
  w2 <- tibble::tibble(w2_id = sprintf("K%02d", 1:n), w2a2_1_k = sample(c("x", "y z"), n, TRUE))
  for (j in 1:3) {
    w1[[paste0("w1q_", j)]] <- sample(rep(1:4, 2))
    w2[[paste0("w2q_", j)]] <- sample(rep(1:4, 2))
  }
  paths <- file.path(dir, c("t_w1.csv", "t_w2.csv"))
  readr::write_csv(w1, paths[1])
  readr::write_csv(w2, paths[2])
  items <- c(paste0("w1q_", 1:3), paste0("w2q_", 1:3))
  tab <- tibble::tibble(
    item_id = c("w1_id", "w1a2_1_k", "w2_id", "w2a2_1_k", items, "w1q_9", "w2a2_1_k_old"),
    include = c("FALSE", "FALSE", "FALSE", "TRUE", rep("TRUE", 6), "TRUE", "FALSE"),
    domain = c("", "", "", "", rep("q", 6), "q", ""),
    map_raw_to_score = c("", "", "", "", rep("1=1;2=2;3=3;4=4", 6), "", ""),
    item_id_out = c("", "", "", "", sub("^w[12]q_", "q", items), "", "")
  )
  full <- file.path(dir, "items_full.csv")
  readr::write_csv(tab, full, na = "")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", rep("S1", 2))
    kd_cells(session, "subj_id", c("w1_id", "w2_id"))
    kd_cells(session, "wave_m", c("1", "2"))
    kd_click(session, "ok1")
    kd_set(session, item_file = kd_upload(full))
    st <- kd_out(output, "items_status")
    # 只有真的找不到、又要納入的 w1q_9 算（w2a2_1_k 是文字直欄、include FALSE 的列都不算）
    expect_match(st, "題目表有 1 題在資料裡找不到（w1q_9）", fixed = TRUE)
    expect_no_match(st, "w1_id", fixed = TRUE)
    expect_no_match(st, "w2a2_1_k", fixed = TRUE)
    expect_match(st, "合成 3 題", fixed = TRUE)
    kd_click(session, "ok2")
    for (b in c("do_shift", "ack_codes", "ack_dom", "ack_common")) kd_click(session, b)
    kd_click(session, "run")
    expect_match(kd_out(output, "status"), "【完成", fixed = TRUE)
  })
})

# 4 ---------------------------------------------------------------------------
test_that("4 長寬猜測：w1…、w2… 開頭的各波各題不說成一組；emo 寬檔照舊", {
  mk <- function(cols) {
    d <- tibble::tibble(id = 1:5)
    for (cl in cols) d[[cl]] <- 1:5
    d
  }
  joined <- c(paste0("w1", c("a2", "b14_1", "b14_2", "_gender"), "_t1"),
              paste0("w2", c("a2", "b16_1", "b16_2"), "_t2"),
              paste0("w3", c("a2", "b14_1"), "_t3"), "W_t1", "W_t2")
  txt <- reshape_guess_text(reshape_guess_format(mk(joined)))
  expect_no_match(txt, "w 開頭", fixed = TRUE)
  expect_match(txt, "有 1 組分波次的直欄（W_ 開頭 2 直欄）；另有 9 直欄的開頭是波次（w1…、w2…、w3…）。", fixed = TRUE)
  plain <- c("w1a2", "w1b14_1", "w2a2", "w2b16_1")
  txt <- reshape_guess_text(reshape_guess_format(mk(plain)))
  expect_match(txt, "有 4 直欄的開頭是波次（w1…、w2…）。通常要選「寬轉長」。", fixed = TRUE)
  expect_no_match(txt, "組", fixed = TRUE)
  # 去掉波次後是同一個名稱（T1_emo、T2_emo）：還是一組
  expect_match(reshape_guess_text(reshape_guess_format(mk(c("T1_emo", "T2_emo")))), "1 組分波次的直欄", fixed = TRUE)
  # emo 的寬檔（串接後）照舊
  emo <- unlist(lapply(1:3, function(t) c(paste0("sex_t", t), paste0("age_m_t", t), paste0("emo", 1:8, "_t", t))))
  expect_match(reshape_guess_text(reshape_guess_format(mk(emo))),
               "有 3 組分波次的直欄（emo 開頭 24 直欄、sex_ 開頭 3 直欄、age_ 開頭 3 直欄）。", fixed = TRUE)

  # 長寬頁：畫面上的猜測渲染得出來
  dir <- withr::local_tempdir()
  path <- file.path(dir, "joined.csv")
  readr::write_csv(mk(joined), path)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(path), tabs = "reshape")
    session$setInputs(`reshape-direction` = "longer", `reshape-file` = "f1")
    g <- kd_text(output[["reshape-guess"]])
    # 猜測那一句（後面「已先選好」那一句照開頭列，不在這次改的範圍）
    first <- sub("通常要選.*$", "", g)
    expect_match(first, "另有 9 直欄的開頭是波次", fixed = TRUE)
    expect_no_match(first, "w 開頭", fixed = TRUE)
  })
})
