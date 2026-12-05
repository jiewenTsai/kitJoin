# 大學生對抗測試第九輪（B）：檔名看不出波次又倒著上傳時流失頁不再停下來、流失執行前的 ID 檢查
# 只說前期重複、各後期 ID 欄名不同時說要分開執行、串接與疊加的 ID 照最先出現的寫法

r9b_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r9b_args <- function(dfs, labels = sprintf("t%d", seq_along(dfs)),
                     names = sprintf("w%d.sav", seq_along(dfs))) {
  f <- list(
    keys = shiny::reactive(sprintf("f%d", seq_along(dfs))),
    names = shiny::reactive(names),
    labels = shiny::reactive(labels),
    data = shiny::reactive(dfs),
    encodings = shiny::reactive(rep("UTF-8", length(dfs)))
  )
  list(files = f, goto = function(tab) NULL, working = list(
    data = f$data, source = shiny::reactive("raw"), code_cells = shiny::reactive(0L)
  ))
}

test_that("1 波次名稱是照上傳順序自動給的：選反只提醒（order），說出兩個檔；不給 auto 時和以前一樣", {
  labels <- c("t1", "t2", "t3")
  files <- c("c.sav", "b.sav", "a.sav")
  r <- attrition_reversed_reason(labels, c(3L, 1L), files, auto = c(TRUE, TRUE, TRUE))
  expect_identical(attr(r, "source"), "order")
  expect_match(r, "自動給的")
  expect_match(r, "t1（c.sav）", fixed = TRUE)
  expect_match(r, "t3（a.sav）", fixed = TRUE)
  expect_match(r, "改波次名稱")
  expect_false(attrition_reversed_sure(r))
  # 看不出哪一波較早：整句不舉「例如 t1」
  expect_no_match(attrition_reversed_text(r, example = c("t1", "t3")), "例如")
  # 順序沒問題：不提醒
  expect_null(attrition_reversed_reason(labels, c(1L, 3L), files, auto = c(TRUE, TRUE, TRUE)))
  # 沒給 auto、或只有一個是自動給的：照名稱，停下來
  expect_identical(attr(attrition_reversed_reason(labels, c(3L, 1L), files), "source"), "label")
  expect_identical(
    attr(attrition_reversed_reason(labels, c(3L, 1L), files, auto = c(TRUE, TRUE, FALSE)), "source"),
    "label"
  )
})

test_that("1 自動給的名稱選反：照常執行（黃色）；名稱看得出選反時停下來，說出兩個檔和改波次名稱", {
  base <- tibble::tibble(id = 1:20, x = 1:20)
  follow <- tibble::tibble(id = 1:15)
  auto <- attrition_reversed_reason(c("t1", "t2"), c(2L, 1L), c("b.sav", "a.sav"), auto = c(TRUE, TRUE))
  out <- build_attrition(base, follow, "id", order_reversed = auto)
  expect_equal(sum(out$result$attrition == 1), 5)
  expect_true(any(grepl("自動給的", out$warnings)))

  sure <- attrition_reversed_reason(c("t1", "t2"), c(2L, 1L), c("b.sav", "a.sav"))
  err <- tryCatch(
    build_attrition_waves(base, list(follow), "id", order_reversed = list(sure),
                          follow_shown = "t1（b.sav）", base_shown = "t2（a.sav）"),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "對調（前期選 t1（b.sav）、後期選 t2（a.sav））", fixed = TRUE)
  expect_match(err, "或到「檔案上傳」改波次名稱", fixed = TRUE)
  # 沒有檔名時也說可以改波次名稱
  err2 <- tryCatch(build_attrition(base, follow, "id", order_reversed = sure),
                   error = function(e) conditionMessage(e))
  expect_match(err2, "對調再執行，或到「檔案上傳」改波次名稱", fixed = TRUE)
})

test_that("1 流失頁：a.sav、b.sav 倒著上傳，前期選 a.sav 照常執行，不會停下來", {
  dir <- withr::local_tempdir()
  a <- file.path(dir, "a.sav")
  b <- file.path(dir, "b.sav")
  haven::write_sav(tibble::tibble(id = 1:20, q1 = 1:20), a)
  haven::write_sav(tibble::tibble(id = 1:15, q1 = 1:15), b)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9b_up_df(c(b, a)))
    # files$labels_auto() 由「檔案上傳」提供（第九輪 A）；還沒有時這個測試跳過
    skip_if_not(is.function(files$labels_auto), "files$labels_auto() not available yet")
    expect_equal(files$labels(), c("t1", "t2"))
    expect_true(all(files$labels_auto()))
    session$setInputs(`attrition-baseline` = "f2", `attrition-followup` = "f1",
                      `attrition-id_vars` = "id")
    expect_match(output[["attrition-order_check"]]$html, "自動給的")
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    expect_no_match(html, "停下來")
    expect_match(html, "alert-warning")
    expect_match(html, "留存 15 人、流失 5 人")
  })
})

test_that("2 流失執行前的 ID 檢查：後期重複只說不影響結果，前期重複才提醒；串接照舊", {
  base <- tibble::tibble(id = 1:10)
  follow <- tibble::tibble(id = c(1:8, 8L, 8L))
  shiny::testServer(mod_attrition_server, args = r9b_args(list(base, follow)), {
    session$setInputs(baseline = "f1", followup = "f2", id_vars = "id")
    html <- output$id_check$html
    expect_no_match(html, "暴增")
    expect_no_match(html, "⚠")
    expect_match(html, "前期的 ID 不重複")
    expect_match(html, "後期的 ID 重複不影響結果")
  })
  dup_base <- tibble::tibble(id = c(1:9, 9L))
  shiny::testServer(mod_attrition_server, args = r9b_args(list(dup_base, base)), {
    session$setInputs(baseline = "f1", followup = "f2", id_vars = "id")
    html <- output$id_check$html
    expect_match(html, "前期的 ID 重複")
    expect_match(html, "人數")
    expect_no_match(html, "暴增")
  })
  # 串接頁：照舊（任何檔重複都提醒結果會暴增）
  j <- as.character(id_check_ui(list(base, follow), c("t1", "t2"), "id"))
  expect_match(j, "暴增")
  expect_match(j, "有檔案的 ID 重複")
})

test_that("3 好幾個後期、ID 欄名各不同：執行前說出各後期的 ID 直欄，要分開執行（第二次會取代第一次）", {
  dfs <- list(
    tibble::tibble(ID = 1:10, q1 = 1:10),
    tibble::tibble(id = 1:8, q1 = 1:8),
    tibble::tibble(編號 = 1:6, q1 = 1:6)
  )
  hint <- attrition_follow_id_hint(dfs[2:3], c("t2（w2.sav）", "t3（w3.sav）"))
  expect_match(hint, "t2（w2.sav）：id；t3（w3.sav）：編號", fixed = TRUE)
  expect_match(hint, "分開執行")
  expect_match(hint, "取代第一次")
  # 選了的直欄有後期沒有：說出是哪個後期
  expect_match(attrition_follow_id_hint(dfs[2:3], c("t2", "t3"), "id"), "後期 t3 沒有 id 直欄")
  # 各後期同名：沒有提醒
  expect_null(attrition_follow_id_hint(list(dfs[[2]], dfs[[2]]), c("t2", "t3")))
  expect_null(attrition_follow_id_hint(dfs[2], "t2"))

  shiny::testServer(mod_attrition_server, args = r9b_args(dfs), {
    session$setInputs(baseline = "f1", followup = c("f2", "f3"), id_per_file = TRUE, id_vars = "ID")
    html <- output$id_check$html
    expect_match(html, "分開執行")
    expect_match(html, "t3（w3.sav）：編號", fixed = TRUE)
  })
  err <- tryCatch(build_attrition_waves(dfs[[1]], dfs[2:3], "ID", follow_id_vars = "id",
                                        follow_shown = c("t2", "t3")),
                  error = function(e) conditionMessage(e))
  expect_match(err, "後期 t3 沒有 id 直欄")
  expect_match(err, "取代第一次")
})

test_that("4 串接、疊加的 ID 標準化：結果照最先出現的寫法（001 還是 001），程式碼也一樣", {
  z <- list(
    tibble::tibble(id = c("001", "002", "a03"), q = 1:3),
    tibble::tibble(id = c(1, 2, 4), q = 4:6),
    tibble::tibble(id = c("A03", "0004"), q = 7:8)
  )
  j <- join_waves(z, c("a.csv", "b.csv", "c.csv"), c("t1", "t2", "t3"), "id", "full_join",
                  id_normalize = c("zeros", "case"))
  expect_equal(j$result$id, c("001", "002", "a03", "4"))
  expect_equal(j$result$q_t3, c(NA, NA, 7L, 8L))
  expect_true(any(grepl("照第一個檔案的寫法", j$notes)))
  s <- stack_waves(z, c("a.csv", "b.csv", "c.csv"), c("t1", "t2", "t3"), id_normalize = c("zeros", "case"))
  expect_equal(s$result$id, c("001", "002", "a03", "001", "002", "4", "a03", "4"))
  expect_true(any(grepl("照第一個檔案的寫法", s$notes)))

  # 程式碼跑出來和 app 一樣
  f <- list(obj = c("t1", "t2"), wave = c("t1", "t2"), name = c("a.csv", "b.csv"))
  code <- code_normalize_ids(f, "id", c("zeros", "case"))
  env <- new.env()
  env$t1 <- data.frame(id = c("001", "a03"))
  env$t2 <- data.frame(id = c("A03", "0001", "5"))
  eval(parse(text = code), envir = env)
  expect_equal(env$t1$id, c("001", "a03"))
  expect_equal(env$t2$id, c("a03", "001", "5"))
})

test_that("4 串接、疊加的下載：CSV、SAV、DTA、codebook 的 ID 寫法一樣", {
  dir <- withr::local_tempdir()
  w1 <- file.path(dir, "w1.csv")
  w2 <- file.path(dir, "w2.csv")
  readr::write_csv(data.frame(pid = c("001", "002", "003"), score = 1:3), w1)
  readr::write_csv(data.frame(pid = c("1", "2", "4"), score = 4:6), w2)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9b_up_df(c(w1, w2)))
    session$setInputs(`join-by_vars` = "pid", `join-method` = "full_join", `join-id_normalize` = "zeros")
    session$setInputs(`join-run` = 1)
    expect_match(output[["join-status"]]$html, "照第一個檔案的寫法")
    csv <- readr::read_csv(kit_test_download_file(session, "join-download_csv"),
                           col_types = readr::cols(.default = "c"))
    sav <- haven::read_sav(kit_test_download_file(session, "join-download_sav"))
    dta <- haven::read_dta(kit_test_download_file(session, "join-download_dta"))
    cb <- readr::read_csv(kit_test_download_file(session, "join-download_codebook"),
                          show_col_types = FALSE)
    expect_equal(csv$pid, c("001", "002", "003", "4"))
    expect_equal(as.character(sav$pid), csv$pid)
    expect_equal(as.character(dta$pid), csv$pid)
    expect_equal(cb[["不同的值"]][cb[[1]] == "pid"], 4)
    expect_equal(cb[["型別"]][cb[[1]] == "pid"], "文字")

    session$setInputs(`stack-id_normalize` = "zeros", `stack-run` = 1)
    st <- readr::read_csv(kit_test_download_file(session, "stack-download_csv"),
                          col_types = readr::cols(.default = "c"))
    expect_equal(st$pid, c("001", "002", "003", "001", "002", "4"))
    st_sav <- haven::read_sav(kit_test_download_file(session, "stack-download_sav"))
    expect_equal(as.character(st_sav$pid), st$pid)
  })
})
