# 第十三輪 M：遺漏值頁 1–9 提醒照字面走只動列出的直欄（不再建議「改用依代碼清單、只填大的代碼」）；
# 「你的檔案裡出現的代碼」和選項例子一致；「但 SPSS」空格；串接 base R 註解；疊加程式碼的直欄順序和下載一樣；
# 去前導零的附註說用文字；長/寬猜測句的「開頭是波次」

r13m_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}
r13m_text <- function(x) {
  if (is.list(x)) x <- x$html
  paste(gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x))), collapse = " ")
}
# 各檔各直欄：轉換後才變成 NA 的格子（邏輯矩陣）
r13m_mask <- function(raw, out) {
  lapply(seq_along(raw), function(i) {
    sapply(names(raw[[i]]), function(c) is.na(out[[i]][[c]]) & !is.na(raw[[i]][[c]]))
  })
}
# 1–9 提醒裡列出的直欄名稱（「確認：q1（7）、q2（3）。要留著」）
r13m_notice_cols <- function(txt) {
  part <- sub(".*確認：(.*?)。要留著.*", "\\1", txt, perl = TRUE)
  sub("（.*$", "", strsplit(part, "、(?=[^）]*（)", perl = TRUE)[[1]])
}

# TDCYP 的樣子：1–6 題加「7 沒有上網過_跳答」、99 遺漏值；量表題有 97 不知道、98 拒答、99 未填；
# 「6 不適用_非學生」加 95 不適用；沒有標籤的體重（40–99）、收入（9999、99999）、工時（96、99、999）
r13m_write_tdcyp_like <- function(dir) {
  set.seed(13)
  paths <- character(0)
  for (w in 1:2) {
    n <- 120
    p <- paste0("w", w)
    lik <- c("非常不同意" = 1, "不同意" = 2, "普通" = 3, "同意" = 4, "非常同意" = 5,
             "不知道" = 97, "拒答" = 98, "未填" = 99)
    df <- tibble::tibble(!!paste0(p, "id") := sprintf("%05d", seq_len(n) + 1000 * w))
    df[[paste0(p, "a34")]] <- haven::labelled(
      sample(c(1:7, 99), n, TRUE),
      c("家裡" = 1, "學校" = 2, "網咖" = 3, "補習班" = 4, "親友家" = 5, "其他_請說明" = 6,
        "沒有上網過_請跳答B1題" = 7, "遺漏值" = 99)
    )
    for (k in 1:3) df[[paste0(p, "q", k)]] <- haven::labelled(sample(c(1:5, 97, 98, 99), n, TRUE), lik)
    df[[paste0(p, "a54_5")]] <- haven::labelled(
      sample(c(1:6, 95, 99), n, TRUE),
      c("貼補家用" = 1, "學費" = 2, "零用" = 3, "儲蓄" = 4, "經驗" = 5, "不適用_目前身份非學生" = 6,
        "不適用" = 95, "遺漏值" = 99)
    )
    df[[paste0(p, "wt")]] <- c(95:99, sample(40:99, n - 5, TRUE))
    df[[paste0(p, "inc")]] <- sample(c(20000, 35000, 9999, 99999), n, TRUE)
    df[[paste0(p, "hrs")]] <- sample(c(0:60, 96, 99, 999), n, TRUE)
    path <- file.path(dir, sprintf("w%d_jsq.sav", w))
    haven::write_sav(df, path)
    paths <- c(paths, path)
  }
  paths
}

# 照提醒字面走：依標籤執行 → 讀提醒 → 把列出的直欄加到「不要處理的直欄」→ 再執行。回傳格數
r13m_walk <- function(paths) {
  out <- NULL
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r13m_up(paths))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    ex0 <- input$`missing-exclude_cols`
    session$setInputs(`missing-run` = 1)
    raw <- files$data()
    a <- r13m_mask(raw, working$data())
    txt <- r13m_text(output[["missing-status"]])
    cols <- r13m_notice_cols(txt)
    session$setInputs(`missing-exclude_cols` = union(ex0, cols))
    session$setInputs(`missing-run` = 2)
    b <- r13m_mask(raw, working$data())
    kept_small <- 0
    kept_other <- numeric(0)
    for (i in seq_along(raw)) {
      for (cl in intersect(cols, names(raw[[i]]))) {
        v <- as.numeric(unclass(raw[[i]][[cl]]))[a[[i]][, cl] & !b[[i]][, cl]]
        kept_small <- kept_small + sum(v >= 1 & v <= 9)
        kept_other <- c(kept_other, v[!(v >= 1 & v <= 9)])
      }
    }
    out <<- list(
      txt = txt, cols = cols, state = working$state(),
      txt2 = r13m_text(output[["missing-status"]]),
      n_a = sum(vapply(a, sum, 0)), n_b = sum(vapply(b, sum, 0)),
      # 照做之後多換掉的格子（不該有）
      extra = sum(mapply(function(x, y) sum(y & !x), a, b)),
      # 少換的格子都在列出的直欄裡
      lost_cols = unique(unlist(mapply(function(x, y) {
        d <- colSums(x & !y)
        names(d)[d > 0]
      }, a, b, SIMPLIFY = FALSE))),
      kept_small = kept_small, kept_other = sort(unique(kept_other))
    )
  })
  out
}

test_that("1 1–9 提醒：照字面加到「不要處理的直欄」，只有列出的直欄不換，其他直欄的結果和依標籤一樣", {
  dir <- withr::local_tempdir()
  w <- r13m_walk(r13m_write_tdcyp_like(dir))
  expect_match(w$txt, "這些直欄有 1–9 之間的代碼被換成空白", fixed = TRUE)
  expect_match(w$txt, "把這些直欄加到「不要處理的直欄」", fixed = TRUE)
  # 代碼清單會套到每一個直欄：說清楚，不再叫人「只填」大的代碼
  expect_match(w$txt, "清單裡的代碼會套到每一個直欄", fixed = TRUE)
  expect_false(grepl("只填", w$txt, fixed = TRUE))
  expect_setequal(w$cols, c("w1a34", "w1a54_5", "w2a34", "w2a54_5"))
  # 這些直欄依標籤換掉的其他代碼也會留著：提醒照實列出
  expect_match(w$txt, "（95、99 也會留著）", fixed = TRUE)
  expect_equal(w$state, "success")
  expect_false(grepl("1–9 之間", w$txt2, fixed = TRUE))
  # 照做不會多換任何一格；少換的都在列出的直欄裡，而且是 1–9 的代碼和提醒列的 95、99
  expect_equal(w$extra, 0)
  expect_true(all(w$lost_cols %in% w$cols))
  expect_gt(w$kept_small, 0)
  expect_equal(w$kept_other, c(95, 99))
  # 沒有標籤的體重、收入、工時一格都沒動（依標籤、照做之後都一樣）
})

test_that("1 TDCYP（本機有檔案才跑）：照字面走不會多換，少換的只在列出的直欄", {
  paths <- kg_tdcyp(sprintf("w%d_jsq.sav", 1:5))
  skip_if_not(all(file.exists(paths)), "TDCYP data not available")
  w <- r13m_walk(paths)
  expect_length(w$cols, 10)
  expect_equal(w$extra, 0)
  expect_true(all(w$lost_cols %in% w$cols))
  expect_equal(w$kept_other, 99)
  expect_match(w$txt, "（99 也會留著）", fixed = TRUE)
  expect_equal(w$n_a - w$n_b, 4628)
})

test_that("1 1–9 提醒：沒有其他代碼時不說「也會留著」；畫面渲染成一段字", {
  txt <- na_small_codes_text(c(q1 = "7"))
  expect_length(txt, 1)
  expect_match(txt, "這些直欄整欄不處理，其他直欄換的格子不變。", fixed = TRUE)
  expect_false(grepl("也會留著", txt, fixed = TRUE))
  expect_identical(na_small_codes_big(list(), character(0), "x"), character(0))
})

test_that("1 emo、ord 這種一般資料：依標籤執行不會出現 1–9 提醒", {
  dir <- withr::local_tempdir()
  df <- tibble::tibble(id = sprintf("K%04d", 1:30),
                       emo1 = haven::labelled(c(1:5, 8888, 9999)[rep_len(1:7, 30)],
                                              c("從不" = 1, "總是" = 5, "不適用" = 8888, "未填答" = 9999)))
  p <- file.path(dir, "emo_w1.sav")
  haven::write_sav(df, p)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r13m_up(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels")
    session$setInputs(`missing-run` = 1)
    expect_false(grepl("1–9", r13m_text(output[["missing-status"]]), fixed = TRUE))
  })
})

test_that("2 沒有標籤的大代碼：「出現的代碼」那一行列出和選項例子同一套值，不說「沒有找到」", {
  dir <- withr::local_tempdir()
  p <- file.path(dir, "nolab.csv")
  set.seed(2)
  readr::write_csv(data.frame(id = 1:40, q1 = sample(c(1:5, 97, 999), 40, TRUE),
                              q2 = sample(c(1:5, 97), 40, TRUE)), p)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r13m_up(p))
    session$setInputs(tabs = "missing")
    found <- r13m_text(output[["missing-codes_found"]])
    expect_false(grepl("沒有找到", found, fixed = TRUE))
    expect_match(found, "你的檔案裡有像遺漏值代碼的值：97、999", fixed = TRUE)
    ex <- kit_example_missing_codes(files$data())
    expect_true(all(ex %in% c("97", "999")))
    # 照這一行的值填代碼清單：跑得完，97、999 換掉
    session$setInputs(`missing-na_mode` = "codes", `missing-codes` = "97, 999", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    expect_equal(working$state(), "success")
    expect_false(any(working$data()[[1]]$q1 %in% c(97, 999)))
  })
  # 一般資料（有常用代碼）照舊
  expect_identical(na_unlabelled_code_text(list(data.frame(id = 1:3, q = c(1, 2, 3)))), "")
})

test_that("2 「但 SPSS」中間有空格", {
  s <- na_mode_suggestion(5, 500)
  expect_match(s$note, "但 SPSS 數值標籤", fixed = TRUE)
  s0 <- na_mode_suggestion(0, 500)
  expect_match(s0$note, "但 SPSS 數值標籤", fixed = TRUE)
})

r13m_files <- function(dfs, files = sprintf("w%d.sav", seq_along(dfs))) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  for (i in seq_along(dfs)) haven::write_sav(dfs[[i]], file.path(dir, files[i]))
  read <- lapply(files, function(x) read_data_file(file.path(dir, x), x)$data)
  f <- code_files(files, sprintf("t%d", seq_along(files)), lapply(read, names), 2L,
                  types = lapply(read, code_col_types))
  list(dir = dir, files = files, dfs = read, f = f)
}
r13m_run <- function(x, snip, style) {
  code <- paste(c(code_read(x$f)[[style]], snip[[style]]), collapse = "\n")
  env <- new.env(parent = globalenv())
  withr::with_dir(x$dir, suppressMessages(eval(parse(text = code, encoding = "UTF-8"), envir = env)))
  env
}

test_that("3a 串接 base R：ID 留文字時註解不說「轉回數字」；註解說橫列順序可能和下載不同", {
  x <- r13m_files(list(
    tibble::tibble(id = as.numeric(1:12), q = 1:12),
    tibble::tibble(id = as.character(c(1, 2, 10, 11, 13)), q = 1:5)
  ))
  snip <- code_join(x$f, "id", "full_join")
  expect_match(snip$base, "上面轉回數字時照數字排（1、2…10）；留文字時照文字排（1、10、2…）", fixed = TRUE)
  expect_no_match(snip$base, "ID 轉回數字後再照 ID 排一次", fixed = TRUE)
  expect_match(snip$base, "橫列順序可能和 app 的下載不同", fixed = TRUE)
  expect_no_match(snip$tidy, "橫列順序可能", fixed = TRUE)
  # 程式碼本身沒變：轉回數字、照數字排
  base <- r13m_run(x, snip, "base")$joined$id
  expect_true(is.numeric(base))
  expect_false(is.unsorted(base))
})

test_that("3b 疊加「用 R 怎麼做」：tidy、base 的直欄順序和下載一樣（ID 在前、wave 在後）", {
  dir <- withr::local_tempdir()
  emo <- lapply(1:3, function(w) {
    tibble::tibble(id = sprintf("K%03d", 1:(10 - w)), sex = rep(1:2, length.out = 10 - w),
                   emo1 = seq_len(10 - w), emo2 = rev(seq_len(10 - w)))
  })
  emo[[3]]$extra <- 1
  z <- list(tibble::tibble(id = sprintf("%03d", 1:5), q = 1:5),
            tibble::tibble(id = sprintf("%03d", 3:7), q = 1:5, r = 2))
  for (set in list(list(dfs = emo, norm = NULL), list(dfs = z, norm = NULL), list(dfs = z, norm = "zeros"))) {
    fnames <- sprintf("w%d.sav", seq_along(set$dfs))
    sub <- file.path(dir, paste0(length(set$dfs), set$norm %||% ""))
    dir.create(sub)
    for (i in seq_along(set$dfs)) haven::write_sav(set$dfs[[i]], file.path(sub, fnames[i]))
    paths <- file.path(sub, fnames)
    shiny::testServer(kit_server, {
      session$setInputs(`upload-files` = r13m_up(paths))
      session$setInputs(tabs = "stack")
      if (!is.null(set$norm)) session$setInputs(`stack-id_normalize` = set$norm)
      session$setInputs(`stack-run` = 1)
      dl <- readr::read_csv(kit_test_download_file(session, "stack-download_csv"), show_col_types = FALSE)
      # 和 mod_stack.R 的 page_code 一樣（files 是 app 裡的檔案）
      dfs <- files$data()
      snip <- code_stack(code_files_from(files, 2L), id_vars = stack_id_vars(dfs),
                         id_normalize = set$norm %||% character(0))
      f <- code_files_from(files, 2L)
      for (style in c("tidy", "base")) {
        code <- paste(c(code_read(f)[[style]], snip[[style]]), collapse = "\n")
        env <- new.env(parent = globalenv())
        withr::with_dir(sub, suppressMessages(eval(parse(text = code, encoding = "UTF-8"), envir = env)))
        expect_identical(names(env$stacked), names(dl), info = paste(style, sub))
        expect_equal(nrow(env$stacked), nrow(dl))
      }
      expect_identical(names(dl)[1:2], c("id", "wave"))
    })
  }
  snip <- code_stack(code_files(c("a.sav", "b.sav"), c("t1", "t2"), list(c("id", "q"), c("id", "q")), 2L),
                     id_vars = "id")
  expect_no_match(snip$base, "波次直欄放第一個直欄", fixed = TRUE)
  expect_match(snip$base, "ID 直欄放最前面，接著是 wave", fixed = TRUE)
  expect_match(snip$tidy, "stacked <- relocate(stacked, all_of(c(\"id\", \"wave\")))", fixed = TRUE)
})

test_that("3c 去前導零的附註：結果裡的 ID 用文字", {
  expect_match(id_normalize_note("zeros"), "結果裡的 ID 用文字，照第一個檔案的寫法", fixed = TRUE)
  expect_match(id_normalize_note("zeros", kept = TRUE), "還是原本的寫法", fixed = TRUE)
})

test_that("4 長寬猜測：單一波的原檔說開頭是同一個波次、通常不用轉；已先選好那一句也說開頭是波次", {
  mk <- function(cols) {
    d <- tibble::tibble(id = 1:5)
    for (cl in cols) d[[cl]] <- 1:5
    d
  }
  one <- reshape_guess_format(mk(c("w1a2", "w1b14_1", "w1b14_2", "w1c3")))
  txt <- reshape_guess_text(one)
  expect_match(txt, "有 4 直欄的開頭是同一個波次（w1…）。一個檔案只有一波時，通常不用做長/寬轉換。", fixed = TRUE)
  expect_no_match(txt, "w 開頭", fixed = TRUE)
  expect_no_match(txt, "通常要選", fixed = TRUE)
  # 先選的直欄不變
  expect_setequal(reshape_longer_preselect(one), c("w1a2", "w1b14_1", "w1b14_2", "w1c3"))
  # 好幾波：第二句和第一句一樣說「開頭是波次」
  joined <- c(paste0("w1", c("a2", "b14_1", "b14_2", "_gender"), "_t1"),
              paste0("w2", c("a2", "b16_1", "b16_2"), "_t2"),
              paste0("w3", c("a2", "b14_1"), "_t3"), "W_t1", "W_t2")
  g <- reshape_guess_format(mk(joined))
  expect_match(reshape_guess_text(g), "另有 9 直欄的開頭是波次", fixed = TRUE)
  note <- reshape_longer_preselect_note(g)
  expect_match(note, "開頭是波次的 9 直欄、W_ 開頭 2 直欄（共 11 直欄）", fixed = TRUE)
  expect_no_match(note, "w 開頭", fixed = TRUE)
  # emo 寬檔照舊
  emo <- unlist(lapply(1:3, function(t) c(paste0("sex_t", t), paste0("emo", 1:4, "_t", t))))
  ge <- reshape_guess_format(mk(emo))
  expect_match(reshape_guess_text(ge), "通常要選「寬轉長」", fixed = TRUE)
  expect_no_match(reshape_guess_text(ge), "波次（", fixed = TRUE)
  # 畫面渲染得出來
  dir <- withr::local_tempdir()
  path <- file.path(dir, "w1.csv")
  readr::write_csv(mk(c("w1a2", "w1b14_1", "w1b14_2", "w1c3")), path)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r13m_up(path), tabs = "reshape")
    session$setInputs(`reshape-direction` = "longer", `reshape-file` = "f1")
    g <- r13m_text(output[["reshape-guess"]])
    expect_match(g, "開頭是同一個波次", fixed = TRUE)
    expect_match(g, "開頭是波次的 4 直欄", fixed = TRUE)
  })
})

test_that("4 TDCYP w1_jsq（本機有檔案才跑）：不說「w 開頭 404 直欄。通常要選寬轉長」", {
  path <- kg_tdcyp("w1_jsq.sav")
  skip_if_not(file.exists(path), "TDCYP data not available")
  d <- read_data_file(path, "w1_jsq.sav")$data
  txt <- reshape_guess_text(reshape_guess_format(d))
  expect_match(txt, "直欄的開頭是同一個波次（w1…）。一個檔案只有一波時，通常不用做長/寬轉換。", fixed = TRUE)
  expect_no_match(txt, "w 開頭", fixed = TRUE)
})
