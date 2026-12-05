# 大學生對抗測試第八輪（B）：流失、疊加檢查 ID 的前導零與大小寫、疊加時各檔 ID 欄名不同、
# 重複只看內容、「加上流失直欄」、後期依波次排、id＋sex 執行前後同一個算法、後期 ID 空白、
# 流失頁看不到時不算 ID 選單、「ID 組合」的單位

r8b_args <- function(dfs, labels = sprintf("t%d", seq_along(dfs)),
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

# 前期 ID 是文字 001～020，後期是數字 1～20（同一批人）
r8b_zeros <- function() {
  list(
    tibble::tibble(id = sprintf("%03d", 1:20), q1 = 1:20),
    tibble::tibble(id = as.numeric(1:20), q1 = 21:40)
  )
}

test_that("1 流失：ID 只差在前導零時黃色提醒（和串接頁同一句），勾了就都配得上、前期 ID 不改", {
  z <- r8b_zeros()
  out <- build_attrition(z[[1]], z[[2]], "id")
  expect_true(any(grepl("只差在前導零", out$warnings)))
  expect_true(any(grepl("ID 比對時去掉前導零", out$warnings)))
  expect_false(any(grepl("不分大小寫", out$warnings)))
  # 串接頁同一句
  j <- join_waves(z, c("a.sav", "b.sav"), c("t1", "t2"), "id")
  expect_true(any(out$warnings %in% j$warnings))

  ok <- build_attrition(z[[1]], z[[2]], "id", id_normalize = "zeros")
  expect_equal(sum(ok$result$attrition == 1), 0)
  expect_identical(ok$result$id, sprintf("%03d", 1:20))
  expect_false(any(grepl("前導零", ok$warnings)))
  expect_true(any(grepl("結果裡的 ID 還是原本的寫法", ok$notes)))

  # 大小寫：a02 和 A02
  a <- tibble::tibble(id = c("a01", "a02", "a03"), x = 1:3)
  b <- tibble::tibble(id = c("A01", "a02", "A03"))
  w <- build_attrition(a, b, "id")$warnings
  expect_true(any(grepl("只差在大小寫", w)))
  expect_true(any(grepl("ID 比對時不分大小寫", w)))
  expect_equal(sum(build_attrition(a, b, "id", id_normalize = "case")$result$attrition), 0)
})

test_that("1 流失頁：狀態框黃色，有「進階設定」的標準化選項，執行前的 ID 檢查也說", {
  shiny::testServer(mod_attrition_server, args = r8b_args(r8b_zeros()), {
    session$setInputs(baseline = "f1", followup = "f2", id_vars = "id")
    expect_match(output$id_check$html, "只差在前導零")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_match(html, "alert-warning")
    expect_match(html, "只差在前導零")
    session$setInputs(id_normalize = "zeros")
    expect_no_match(output$id_check$html, "只差在前導零")
    session$setInputs(run = 2)
    expect_match(output$status$html, "alert-success")
    expect_match(output$code$html, "norm_id")
  })
  ui <- as.character(mod_attrition_ui("attrition"))
  expect_match(ui, "attrition-id_normalize", fixed = TRUE)
})

test_that("1 疊加：ID 只差在前導零時黃色提醒；勾了就是同一個 ID", {
  z <- r8b_zeros()
  s <- stack_waves(z, c("a.sav", "b.sav"), c("t1", "t2"))
  expect_true(any(grepl("只差在前導零", s$warnings)))
  s2 <- stack_waves(z, c("a.sav", "b.sav"), c("t1", "t2"), id_normalize = "zeros")
  expect_equal(length(unique(s2$result$id)), 20)
  expect_false(any(grepl("前導零", s2$warnings)))
  # 第九輪起附註說「照第一個檔案的寫法」，不再說「標準化後的寫法」
  expect_true(any(grepl("照第一個檔案的寫法", s2$notes)))
  shiny::testServer(mod_stack_server, args = r8b_args(z), {
    session$setInputs(run = 1)
    expect_match(output$status$html, "alert-warning")
    expect_match(output$status$html, "只差在前導零")
    session$setInputs(id_normalize = "zeros")
    session$setInputs(run = 2)
    expect_match(output$status$html, "alert-success")
    expect_equal(length(unique(kit_read_result(tab$result()$result)$id)), 20)
  })
})

test_that("1 id_format_mismatch()：給 kits 頁用，ID 欄名可以每個檔案不同", {
  z <- r8b_zeros()
  expect_match(id_format_mismatch(z, "id"), "只差在前導零")
  z2 <- z
  names(z2[[2]])[1] <- "pid"
  expect_match(id_format_mismatch(z2, list("id", "pid")), "只差在前導零")
  expect_null(id_format_mismatch(list(z[[1]], z[[1]]), "id"))
  expect_null(id_format_mismatch(z2, "id"))
  expect_null(id_format_mismatch(z[1], "id"))
})

# 三波，ID 欄名各不同
r8b_names <- function() {
  list(
    tibble::tibble(ID = 1:10, q1 = 1:10),
    tibble::tibble(id = 1:10, q1 = 11:20),
    tibble::tibble(編號 = 1:10, q1 = 21:30)
  )
}

test_that("2 疊加：各波 ID 欄名不同時黃色、說出是哪幾欄；分別指定就改成同一個名稱", {
  v <- r8b_names()
  s <- stack_waves(v, c("a.sav", "b.sav", "c.sav"), c("t1", "t2", "t3"))
  expect_true(any(grepl("像 ID 的直欄只出現在部分波次", s$warnings)))
  expect_true(any(grepl("t3（c.sav）的 編號", s$warnings, fixed = TRUE)))
  s2 <- stack_waves(v, c("a.sav", "b.sav", "c.sav"), c("t1", "t2", "t3"),
                    id_cols = list("ID", "id", "編號"))
  expect_identical(names(s2$result), c("wave", "ID", "q1"))
  expect_equal(sum(!is.na(s2$result$ID)), 30)
  expect_false(any(grepl("部分波次", s2$warnings)))
  expect_true(any(grepl("各檔的 ID 已對應到 ID", s2$notes)))
  expect_error(stack_waves(v, c("a.sav", "b.sav", "c.sav"), c("t1", "t2", "t3"),
                           id_cols = list("ID", "id", "nope")), "沒有 nope", class = "kit_user_error")
  code <- code_stack(code_files(c("a.sav", "b.sav", "c.sav"), c("t1", "t2", "t3"), lapply(v, names)),
                     id_cols = list("ID", "id", "編號"))
  expect_match(code$tidy, "rename(data_3, ID = 編號)", fixed = TRUE)
  expect_silent(parse(text = code$tidy))
  expect_silent(parse(text = code$base))
})

test_that("2 疊加頁：勾「各檔的 ID 直欄名稱不同」、選好後結果只有一個 ID 直欄", {
  shiny::testServer(mod_stack_server, args = r8b_args(r8b_names()), {
    session$setInputs(id_per_file = TRUE)
    session$setInputs(id_f1 = "ID", id_f2 = "id", id_f3 = "編號")
    session$setInputs(run = 1)
    expect_match(output$status$html, "alert-success")
    expect_identical(names(kit_read_result(tab$result()$result)), c("wave", "ID", "q1"))
  })
  shiny::testServer(mod_stack_server, args = r8b_args(r8b_names()), {
    session$setInputs(id_per_file = FALSE, run = 1)
    expect_match(output$status$html, "alert-warning")
    expect_match(output$status$html, "部分波次")
  })
})

test_that("3 重複只看內容：檔名相同、內容不同不擋；內容相同才擋，用「移除」", {
  a <- tibble::tibble(id = 1:5, x = 1:5)
  b <- tibble::tibble(id = 1:5, x = 6:10)
  same_name <- r8b_args(list(a, b), names = c("emo.sav", "emo.sav"))
  expect_identical(shiny::isolate(upload_duplicates(same_name$files)), character(0))
  shiny::testServer(mod_join_server, args = same_name, {
    expect_no_match(output$order_note$html, "內容完全相同")
    session$setInputs(id_per_file = FALSE, by_vars = "id", method = "full_join", run = 1)
    expect_match(output$status$html, "串接完成")
  })
  shiny::testServer(mod_stack_server, args = same_name, {
    session$setInputs(run = 1)
    expect_match(output$status$html, "疊加完成")
  })
  shiny::testServer(mod_attrition_server, args = same_name, {
    session$setInputs(baseline = "f1", followup = "f2", id_vars = "id", run = 1)
    expect_match(output$status$html, "流失直欄加好了")
  })
  dup <- r8b_args(list(a, a, b), names = c("a.sav", "b.sav", "c.sav"))
  expect_identical(shiny::isolate(upload_duplicates(dup$files)), "第 1 個 a.sav 和第 2 個 b.sav")
  text <- dup_files_text(shiny::isolate(upload_duplicates(dup$files)))
  expect_match(text, "內容完全相同")
  expect_match(text, "移除")
  expect_no_match(text, "刪掉")
  expect_no_match(as.character(dup_files_link(identity, "x")), "刪掉")
})

r8b_three <- function() {
  list(
    tibble::tibble(id = 1:20, q = 1:20),
    tibble::tibble(id = 1:15, q = 1:15),
    tibble::tibble(id = c(1:12, 16:20), q = 1:17)
  )
}

test_that("4 流失：按鈕說「加上流失直欄」；後期依波次排，不照點選的順序", {
  ui <- as.character(mod_attrition_ui("attrition"))
  expect_match(ui, "標記流失（加上流失直欄）", fixed = TRUE)
  expect_no_match(ui, "加一個流失直欄")
  expect_identical(attrition_follow_order(c(3L, 2L), c("t1", "t2", "t3")), c(2L, 3L))
  expect_identical(attrition_follow_order(c(3L, 2L), c("", "", ""), c("x_w1.sav", "x_w2.sav", "x_w3.sav")), c(2L, 3L))
  expect_identical(attrition_follow_order(c(3L, 2L), c("a", "b", "c")), c(2L, 3L))
  shiny::testServer(mod_attrition_server, args = r8b_args(r8b_three()), {
    session$setInputs(baseline = "f1", followup = c("f3", "f2"), id_vars = "id", run = 1)
    expect_identical(tab$result()$flag_cols, c("attrition_t2", "attrition_t3"))
    expect_match(output$status$html, "attrition_t2：留存 15 人.*attrition_t3：留存 17 人")
  })
})

test_that("5 流失三波 id＋sex：執行前的 ID 檢查和停下來的句子是同一個算法，說出是哪個後期", {
  set.seed(8)
  base <- tibble::tibble(id = 1:40, sex = rep(1:2, 20))
  t2 <- base[1:30, ]
  t2$sex <- 3L - t2$sex            # t2 的 sex 全部對調：只用 id 30 人，加上 sex 0 個
  t3 <- base[1:35, ]
  dfs <- list(base, t2, t3)
  shiny::testServer(mod_attrition_server, args = r8b_args(dfs), {
    session$setInputs(baseline = "f1", followup = c("f2", "f3"), id_vars = c("id", "sex"))
    pre <- output$id_check$html
    session$setInputs(run = 1)
    post <- output$status$html
    expect_match(post, "alert-danger")
    expect_match(pre, "後期 t2（w2.sav）：ID 選了 id＋sex：只用 id 時有 30 人", fixed = TRUE)
    expect_match(post, "後期 t2（w2.sav）：ID 選了 id＋sex：只用 id 時有 30 人", fixed = TRUE)
  })
})

test_that("6 流失：後期 ID 空白的橫列，用串接頁的句子提醒（黃色）", {
  base <- tibble::tibble(id = 1:10)
  follow <- tibble::tibble(id = c(1:8, NA, NA))
  out <- build_attrition(base, follow, "id")
  expect_true(any(grepl("後期有 2 橫列的 ID 是空白，無法比對，這些橫列不會和其他檔案配對。", out$warnings, fixed = TRUE)))
  expect_false(any(grepl("重複的 ID", out$notes)))
})

test_that("7 流失頁：分頁看不到時不算 ID 下拉選單，切過來才算", {
  calls <- 0L
  real <- id_choices
  local_mocked_bindings(id_choices = function(dfs, cols) {
    calls <<- calls + 1L
    real(dfs, cols)
  })
  root <- shiny::MockShinySession$new()
  active <- shiny::reactiveVal("upload")
  root$userData$kit_active_tab <- active
  shiny::testServer(mod_attrition_server, args = r8b_args(r8b_three()), session = root, {
    session$setInputs(baseline = "f1", followup = "f2")
    expect_equal(calls, 0L)
    active("attrition")
    session$flushReact()
    expect_gt(calls, 0L)
  })
})

test_that("8 好幾個 ID 直欄：ID 檢查表、人數表、流失頁都說「ID 組合」", {
  a <- tibble::tibble(id = 1:20, sex = rep(1:2, 10))
  b <- a[1:15, ]
  tbl <- id_check_table(list(a, b), c("t1", "t2"), c("id", "sex"))
  expect_true("不重複ID組合數" %in% names(tbl))
  expect_true("不重複ID數" %in% names(id_check_table(list(a, b), c("t1", "t2"), "id")))
  j <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"))
  expect_identical(names(j$people)[2], "ID 組合數")
  expect_identical(names(join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), "id")$people)[2], "人數")
  out <- build_attrition(a, b, c("id", "sex"))
  expect_true("後期樣本不重複 ID 組合數" %in% out$summary[[1]])
  shiny::testServer(mod_attrition_server, args = r8b_args(list(a, b)), {
    session$setInputs(baseline = "f1", followup = "f2", id_vars = c("id", "sex"), run = 1)
    expect_match(output$status$html, "前期 20 個 ID 組合中，留存 15 個、流失 5 個")
  })
})

test_that("8 不分波次的直欄：整欄比，各波的值不一樣的人數不變", {
  a <- data.frame(id = 1:6, sex = c(1, 2, NA, 1, 2, NA))
  b <- data.frame(id = 1:6, sex = c(1, 1, 2, NA, 2, NA))
  c3 <- data.frame(id = 1:6, sex = c(2, 2, 2, 1, NA, NA))
  out <- join_waves(list(a, b, c3), c("a", "b", "c"), c("t1", "t2", "t3"), "id",
                    constant_cols = "sex")
  # 1：1、1、2 不同；2：2、1、2 不同；3：NA、2、2 相同；4：1、NA、1 相同；5、6 相同
  expect_true(any(grepl("sex：有 2 人各波的值不一樣", out$warnings)))
  expect_equal(out$result$sex, c(1, 2, 2, 1, 2, NA))
})

test_that("讀檔程式碼：分號分隔、逗號當小數點的 CSV 用 read_delim() 和 decimal_mark", {
  f <- code_files(c("semi.csv", "w2.csv", "w3.sav"), c("t1", "t2", "t3"),
                  delims = c(";", ",", NA), decimals = c(",", ".", NA), encodings = c("UTF-8", "BIG5", NA))
  code <- code_read(f)
  expect_match(code$tidy, 'data_1 <- read_delim("semi.csv", delim = ";", locale = locale(decimal_mark = ","))', fixed = TRUE)
  expect_match(code$tidy, 'data_2 <- read_csv("w2.csv", locale = locale(encoding = "CP950"))', fixed = TRUE)
  expect_match(code$base, 'read.csv("semi.csv", sep = ";", dec = ","', fixed = TRUE)
  expect_silent(parse(text = code$tidy))
  expect_silent(parse(text = code$base))
  # 沒有給分隔符號（舊的 files）：照舊用 read_csv()
  old <- code_read(code_files(c("a.csv", "b.csv"), c("t1", "t2")))
  expect_no_match(old$tidy, "read_delim")
  # 分號分隔的檔讀成 data_1 以後，程式碼真的讀得出 4.5
  dir <- withr::local_tempdir()
  writeLines(c("id;x", "1;4,5", "2;3,25"), file.path(dir, "semi.csv"))
  env <- new.env()
  withr::with_dir(dir, {
    suppressMessages(eval(parse(text = code_read(code_files("semi.csv", "t1", delims = ";", decimals = ","))$tidy), env))
  })
  expect_equal(env$data_1$x, c(4.5, 3.25))
})
