# 大學生對抗測試第十輪（B）：流失頁每個後期各選自己的 ID 直欄、疊出「階梯檔」時第一句就說、
# 流失選反停下來的句子寫出檔名、串接後綴、ID 轉文字的說明

r10b_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r10b_args <- function(dfs, labels = sprintf("t%d", seq_along(dfs)),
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

# 三波、各波 ID 欄名不同（id、w2id、w3_id）：t2 有 1–8，t3 有 1–6 和 9
r10b_waves <- function() {
  list(
    tibble::tibble(id = 1:10, q1 = 1:10),
    tibble::tibble(w2id = 1:8, q1 = 1:8),
    tibble::tibble(w3_id = c(1:6, 9L), q1 = 1:7)
  )
}

test_that("1 流失：各後期的 ID 直欄名稱不同時，一次執行就加好每個後期的流失直欄", {
  dfs <- r10b_waves()
  out <- build_attrition_waves(dfs[[1]], dfs[2:3], "id",
                               follow_id_vars = list("w2id", "w3_id"),
                               flag_names = c("attrition_t2", "attrition_t3"),
                               wave_labels = c("t1", "t2", "t3"),
                               follow_shown = c("t2", "t3"))
  expect_equal(sum(out$result$attrition_t2 == 1), 2)
  expect_equal(sum(out$result$attrition_t3 == 1), 3)
  expect_equal(out$waves$n_lost, c(2, 3))
  expect_true(any(grepl("w3_id 對應到前期的 id", out$notes)))
  # 給一組名稱時照舊：每個後期都用同一組，缺的後期停下來，不再說要分開執行
  err <- tryCatch(build_attrition_waves(dfs[[1]], dfs[2:3], "id", follow_id_vars = "w2id",
                                        follow_shown = c("t2", "t3")),
                  error = function(e) conditionMessage(e))
  expect_match(err, "後期 t3 沒有 w2id 直欄")
  expect_no_match(err, "分開執行")
  # 單一後期給 list 也可以
  one <- build_attrition_waves(dfs[[1]], dfs[3], "id", follow_id_vars = list("w3_id"))
  expect_equal(sum(one$result$attrition == 1), 3)

  # 程式碼：每個後期用自己的 ID 直欄，跑出來和 app 一樣
  f <- code_files(c("w1.csv", "w2.csv", "w3.csv"), c("t1", "t2", "t3"),
                  lapply(dfs, names))
  code <- code_attrition(f, 1L, 2:3, "id", list("w2id", "w3_id"),
                         flag_name = c("attrition_t2", "attrition_t3"))
  tidy <- paste(code$tidy, collapse = "\n")
  expect_match(tidy, "data_2$w2id", fixed = TRUE)
  expect_match(tidy, "data_3$w3_id", fixed = TRUE)
  env <- new.env()
  env$data_1 <- dfs[[1]]
  env$data_2 <- dfs[[2]]
  env$data_3 <- dfs[[3]]
  suppressMessages(eval(parse(text = tidy), envir = env))
  expect_equal(as.numeric(env$attrition_df$attrition_t2), as.numeric(out$result$attrition_t2))
  expect_equal(as.numeric(env$attrition_df$attrition_t3), as.numeric(out$result$attrition_t3))
  base_env <- new.env()
  base_env$data_1 <- as.data.frame(dfs[[1]])
  base_env$data_2 <- as.data.frame(dfs[[2]])
  base_env$data_3 <- as.data.frame(dfs[[3]])
  eval(parse(text = paste(code$base, collapse = "\n")), envir = base_env)
  expect_equal(as.numeric(base_env$attrition_df$attrition_t3), as.numeric(out$result$attrition_t3))
  # 同名時照舊（給字串向量）
  same <- code_attrition(f, 1L, 2:3, "id", flag_name = c("attrition_t2", "attrition_t3"))
  expect_match(paste(same$tidy, collapse = "\n"), "data_3$id", fixed = TRUE)
})

test_that("1 流失頁：分別指定時每個後期一個 ID 選單（和串接頁同一句），一次執行，狀態與程式碼跟著各檔的 ID", {
  dfs <- r10b_waves()
  shiny::testServer(mod_attrition_server, args = r10b_args(dfs), {
    session$setInputs(baseline = "f1", followup = c("f2", "f3"), id_per_file = TRUE, id_vars = "id")
    ui <- output$follow_ids$html
    expect_match(ui, "t2（w2.sav）的 ID 直欄", fixed = TRUE)
    expect_match(ui, "t3（w3.sav）的 ID 直欄", fixed = TRUE)
    # 預設猜的是各檔自己的 ID 直欄（default_id_choice()，和串接頁一樣）
    expect_match(ui, "<option value=\"w2id\" selected>", fixed = TRUE)
    expect_match(ui, "<option value=\"w3_id\" selected>", fixed = TRUE)
    expect_no_match(output$id_check$html %||% "", "分開執行")
    session$setInputs(follow_id_f2 = "w2id", follow_id_f3 = "w3_id")
    expect_match(output$id_check$html, "w3_id")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_match(html, "attrition_t2：留存 8 人、流失 2 人；attrition_t3：留存 7 人、流失 3 人")
    expect_match(html, "w3_id 對應到前期的 id")
    expect_no_match(html, "alert-danger")
    code <- output$code$html
    expect_match(code, "data_2$w2id", fixed = TRUE)
    expect_match(code, "data_3$w3_id", fixed = TRUE)
  })
  # 檢查框和串接頁同一句
  ui <- as.character(mod_attrition_ui("attrition"))
  expect_match(ui, "各檔的 ID 直欄名稱不同（例如 w1_id、w2_id、w3id），分別指定每個檔案的 ID 直欄", fixed = TRUE)
  expect_no_match(ui, "好幾個後期時用同一個")
})

test_that("1 流失頁：各檔 ID 同名時照舊（不用勾、選單只有共同直欄）", {
  dfs <- list(tibble::tibble(id = 1:10, q1 = 1:10), tibble::tibble(id = 1:8, q1 = 1:8),
              tibble::tibble(id = c(1:6, 9L), q1 = 1:7))
  shiny::testServer(mod_attrition_server, args = r10b_args(dfs), {
    session$setInputs(baseline = "f1", followup = c("f2", "f3"), id_vars = "id")
    expect_false(isTRUE(input$id_per_file))
    session$setInputs(run = 1)
    expect_match(output$status$html, "attrition_t2：留存 8 人、流失 2 人；attrition_t3：留存 7 人、流失 3 人")
    expect_no_match(output$status$html, "對應到前期")
    expect_match(output$code$html, "data_3$id", fixed = TRUE)
  })
})

test_that("1 流失：TDCYP w1–w3 各波 ID 欄名不同，一次執行（只看人數）", {
  paths <- kg_tdcyp(sprintf("w%d_jsq.sav", 1:3))
  skip_if_not(all(file.exists(paths)), "TDCYP data not available")
  shiny::testServer(kit_server, {
    suppressWarnings(session$setInputs(`upload-files` = r10b_up_df(paths)))
    session$setInputs(tabs = "attrition", `attrition-baseline` = "f1", `attrition-followup` = c("f2", "f3"),
                      `attrition-id_per_file` = TRUE, `attrition-id_vars` = "w1_id")
    ui <- output[["attrition-follow_ids"]]$html
    expect_match(ui, "<option value=\"w2_id\" selected>", fixed = TRUE)
    expect_match(ui, "<option value=\"w3id\" selected>", fixed = TRUE)
    session$setInputs(`attrition-follow_id_f2` = "w2_id", `attrition-follow_id_f3` = "w3id")
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    # 和分開跑兩次的人數一樣（D10：t2 留存 2,390、t3 留存 2,012）
    expect_match(html, "attrition_t2：留存 2,390 人")
    expect_match(html, "attrition_t3：留存 2,012 人")
    expect_no_match(html, "alert-danger")
  })
})

test_that("3 流失選反、後期人比較多又沒人流失：停下來的句子寫出兩個檔名和改波次名稱（和另一種停下來同一句）", {
  base <- tibble::tibble(id = 1:10, x = 1:10)
  later <- tibble::tibble(id = 1:20)
  sure <- attrition_reversed_reason(c("t1", "t3"), c(2L, 1L), c("emo_w1.sav", "emo_w3.sav"))
  for (k in 1:2) {
    follows <- rep(list(later), k)
    err <- tryCatch(
      build_attrition_waves(base, follows, "id", order_reversed = rep(list(sure), k),
                            follow_shown = rep("t1（emo_w1.sav）", k), base_shown = "t3（emo_w3.sav）",
                            flag_names = paste0("attrition_", seq_len(k))),
      error = function(e) conditionMessage(e)
    )
    expect_match(err, "每個人都算留存")
    expect_match(err, "對調（前期選 t1（emo_w1.sav）、後期選 t3（emo_w3.sav））", fixed = TRUE)
    expect_match(err, "或到「檔案上傳」改波次名稱", fixed = TRUE)
  }
  # 沒有檔名時照舊說可以改波次名稱
  err <- tryCatch(build_attrition(base, later, "id", order_reversed = sure),
                  error = function(e) conditionMessage(e))
  expect_match(err, "對調再執行，或到「檔案上傳」改波次名稱", fixed = TRUE)
})

test_that("4 波次名稱是自動給的又倒著上傳：黃色提醒加上流失直欄的名稱照波次名稱取", {
  r <- attrition_reversed_reason(c("t1", "t2", "t3"), c(3L, 1L), c("c.sav", "b.sav", "a.sav"),
                                 auto = c(TRUE, TRUE, TRUE))
  expect_match(r, "流失直欄的名稱照波次名稱取", fixed = TRUE)
  out <- build_attrition(tibble::tibble(id = 1:20), tibble::tibble(id = 1:15), "id",
                         order_reversed = r, flag_name = "attrition_t1")
  expect_true(any(grepl("流失直欄的名稱照波次名稱取", out$warnings, fixed = TRUE)))
  # 名稱看得出先後時（不是自動給的）不加這半句
  expect_no_match(attrition_reversed_reason(c("t1", "t2", "t3"), c(3L, 1L)), "流失直欄")
})

# 各波題目直欄帶波次前綴（w1a2、w2a2），ID 欄名也不同
r10b_prefixed <- function() {
  mk <- function(w, n) {
    df <- tibble::tibble(!!paste0("w", w, "_id") := seq_len(n))
    for (q in 1:5) df[[sprintf("w%da%d", w, q)]] <- seq_len(n) %% 5
    df[[sprintf("w%dst_month", w)]] <- 1
    df
  }
  list(mk(1, 6), mk(2, 5), mk(3, 4))
}

test_that("2 疊加：各波的直欄名稱大多不同時，第一句就說這不是長格式（舉 w1a2 和 w2a2），不擋執行", {
  dfs <- r10b_prefixed()
  ids <- list("w1_id", "w2_id", "w3_id")
  out <- stack_waves(dfs, sprintf("w%d.sav", 1:3), c("t1", "t2", "t3"), id_cols = ids)
  expect_match(out$warnings[1], "w1a1 和 w2a1 被當成不同直欄", fixed = TRUE)
  expect_match(out$warnings[1], "這不是同一題上下疊在一起的長格式，大部分格子會是空白", fixed = TRUE)
  expect_match(out$warnings[1], "「kits 作答檔」合成同一組題號", fixed = TRUE)
  expect_equal(nrow(out$result), 15)

  # 同名的題目（emo_w1..3 這種）、各波多幾個自己的直欄：不提醒
  same <- lapply(1:3, function(w) {
    df <- tibble::tibble(id = 1:5, emo1 = 1:5, emo2 = 1:5, emo3 = 1:5, emo4 = 1:5, emo5 = 1:5)
    df[[paste0("extra_w", w)]] <- 1
    df
  })
  s2 <- stack_waves(same, sprintf("emo_w%d.sav", 1:3), c("t1", "t2", "t3"))
  expect_false(any(grepl("長格式", s2$warnings)))
  expect_length(stack_ladder_text(same, "id"), 0)
  # 200 個同名題目、各波只有 ID 和一兩個直欄不同（ord_w1..3 這種）：不提醒
  wide <- lapply(1:3, function(w) {
    df <- as.data.frame(matrix(1, 3, 200, dimnames = list(NULL, sprintf("q%03d", 1:200))))
    df$id <- 1:3
    df[[paste0("note_w", w)]] <- "x"
    df
  })
  expect_length(stack_ladder_text(wide, "id"), 0)

  # 頁面：狀態框第一句（黃色），還能下載
  shiny::testServer(mod_stack_server, args = r10b_args(dfs), {
    session$setInputs(id_per_file = TRUE, id_f1 = "w1_id", id_f2 = "w2_id", id_f3 = "w3_id")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_match(html, "alert-warning")
    expect_match(html, "w1a1 和 w2a1 被當成不同直欄", fixed = TRUE)
    first_warn <- regexpr("被當成不同直欄", html)
    expect_true(first_warn < regexpr("共疊加", html))
    expect_true(nchar(kit_test_download_file(session, "download_csv")) > 0)
  })
})

test_that("2 疊加：TDCYP w1–w3 各波 ID 分別指定，第一句是階梯檔提醒", {
  paths <- kg_tdcyp(sprintf("w%d_jsq.sav", 1:3))
  skip_if_not(all(file.exists(paths)), "TDCYP data not available")
  dfs <- lapply(paths, haven::read_sav)
  out <- stack_waves(dfs, basename(paths), c("t1", "t2", "t3"), id_cols = list("w1_id", "w2_id", "w3id"))
  expect_match(out$warnings[1], "w1a2 和 w2a2 被當成不同直欄", fixed = TRUE)
})

test_that("5 串接：各檔的直欄名稱大多不同時，說明每個直欄都加上波次名稱；同名時不說", {
  dfs <- r10b_prefixed()
  j <- join_waves(dfs, sprintf("w%d.sav", 1:3), c("t1", "t2", "t3"), "w1_id",
                  method = "full_join", id_cols = list("w1_id", "w2_id", "w3_id"))
  expect_true("w1a1_t1" %in% names(j$result))
  expect_true(any(grepl("每個直欄都加上波次名稱（例如 w1a1_t1）", j$notes, fixed = TRUE)))
  same <- list(tibble::tibble(id = 1:3, emo1 = 1:3), tibble::tibble(id = 1:3, emo1 = 3:1))
  j2 <- join_waves(same, c("a.sav", "b.sav"), c("t1", "t2"), "id")
  expect_false(any(grepl("每個直欄都加上波次名稱", j2$notes)))
  expect_named(j2$result, c("id", "emo1_t1", "emo1_t2"))
})

test_that("6 疊加：ID 只是存成文字（值都是數字）時只說明；真的有非數字的值才請人檢查，並舉例", {
  num_text <- list(tibble::tibble(id = 1:3, q = 1:3), tibble::tibble(id = c("4", "5"), q = 4:5))
  out <- stack_waves(num_text, c("a.sav", "b.sav"), c("t1", "t2"))
  expect_false(any(grepl("非數字", c(out$warnings, out$notes))))
  expect_true(any(grepl("id 在有的檔案存成文字（值都是數字）", out$notes, fixed = TRUE)))
  expect_false(any(grepl("存成文字", out$warnings)))

  mixed <- list(tibble::tibble(id = 1:3, q = 1:3), tibble::tibble(id = c("4", "A05", "n/a"), q = 4:6))
  out2 <- stack_waves(mixed, c("a.sav", "b.sav"), c("t1", "t2"))
  w <- paste(out2$warnings, collapse = "")
  expect_match(w, "請回原檔檢查非數字的值（例如 id 的「A05」、id 的「n/a」）", fixed = TRUE)
  expect_false(any(grepl("值都是數字", out2$notes)))
  # 頁面渲染沒問題
  shiny::testServer(mod_stack_server, args = r10b_args(mixed), {
    session$setInputs(run = 1)
    expect_match(output$status$html, "A05")
  })
})
