# 大學生對抗測試第十一輪（B）：流失頁後期 ID 型別不同時只拿文字複本比對（前期 ID 照舊）、
# 串接頁 ID 值都是數字時不停下、疊加頁自己轉成文字的直欄不提醒測量水準、例子只寫一次欄名、
# 倒著上傳兩個後期時選反提醒只說一次

r11b_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r11b_args <- function(dfs, labels = sprintf("t%d", seq_along(dfs)),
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

# TDCYP w1、w2、w4、w5 的樣子：w1_id 是有標籤的數字，w4id 存成文字（值都是數字），w5_id 又是數字
r11b_waves <- function() {
  list(
    tibble::tibble(w1_id = haven::labelled(as.numeric(1:10), label = "ID"), q1 = 1:10),
    tibble::tibble(w2_id = as.numeric(1:8), q1 = 1:8),
    tibble::tibble(w4id = c(as.character(1:6), " 9"), q1 = 1:7),
    tibble::tibble(w5_id = c(1, 2, 3, 100000), q1 = 1:4)
  )
}

test_that("1 流失：後期 ID 是文字時只拿文字複本比對，前期 ID 的型別與標籤不變，說明只說一次", {
  dfs <- r11b_waves()
  out <- build_attrition_waves(dfs[[1]], dfs[2:4], "w1_id",
                               follow_id_vars = list("w2_id", "w4id", "w5_id"),
                               flag_names = c("attrition_t2", "attrition_t4", "attrition_t5"),
                               follow_shown = c("t2（w2.sav）", "t4（w4.sav）", "t5（w5.sav）"))
  expect_true(is.numeric(out$result$w1_id))
  expect_equal(attr(out$result$w1_id, "label"), "ID")
  expect_equal(out$waves$n_lost, c(2, 3, 7))
  type_notes <- grep("轉成文字再比對", out$notes, value = TRUE)
  expect_length(type_notes, 1)
  expect_equal(
    type_notes,
    "前期的 w1_id 是數字，後期 t4（w4.sav）的 w4id 是文字，已自動把 ID 轉成文字再比對；結果裡的 w1_id 還是數字。"
  )
  expect_false(any(grepl("前期的 w1_id 是文字", out$notes, fixed = TRUE)))

  # 兩個後期都是文字：合成一句，寫出是哪兩個後期
  dfs[[4]]$w5_id <- as.character(dfs[[4]]$w5_id)
  out2 <- build_attrition_waves(dfs[[1]], dfs[2:4], "w1_id",
                                follow_id_vars = list("w2_id", "w4id", "w5_id"),
                                flag_names = c("attrition_t2", "attrition_t4", "attrition_t5"),
                                follow_shown = c("t2（w2.sav）", "t4（w4.sav）", "t5（w5.sav）"))
  type_notes <- grep("轉成文字再比對", out2$notes, value = TRUE)
  expect_length(type_notes, 1)
  expect_match(type_notes, "後期 t4（w4.sav）的 w4id、後期 t5（w5.sav）的 w5_id 是文字", fixed = TRUE)
  expect_true(is.numeric(out2$result$w1_id))

  # 單一後期：同一句（不寫是哪個後期）
  one <- build_attrition(dfs[[1]], dfs[[3]], "w1_id", "w4id")
  expect_true(any(grepl("前期的 w1_id 是數字，後期的 w4id 是文字，已自動把 ID 轉成文字再比對；結果裡的 w1_id 還是數字。",
                        one$notes, fixed = TRUE)))
  # 型別相同時沒有這句
  same <- build_attrition(dfs[[1]], dfs[[2]], "w1_id", "w2_id")
  expect_false(any(grepl("轉成文字", same$notes)))
})

test_that("1 流失頁：狀態只說一次、下載的 SAV 前期 ID 還是數字，「用 R 怎麼做」跑出一樣的結果", {
  dfs <- r11b_waves()
  shiny::testServer(mod_attrition_server, args = r11b_args(dfs, labels = c("t1", "t2", "t4", "t5")), {
    session$setInputs(baseline = "f1", followup = c("f2", "f3", "f4"), id_per_file = TRUE, id_vars = "w1_id")
    session$setInputs(follow_id_f2 = "w2_id", follow_id_f3 = "w4id", follow_id_f4 = "w5_id")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_match(html, "attrition_t2：留存 8 人、流失 2 人；attrition_t4：留存 7 人、流失 3 人；attrition_t5：留存 3 人、流失 7 人")
    expect_equal(lengths(regmatches(html, gregexpr("轉成文字再比對", html))), 1)
    expect_no_match(html, "前期的 w1_id 是文字", fixed = TRUE)
    expect_no_match(html, "alert-danger")
    sav <- haven::read_sav(kit_test_download_file(session, "download_sav"))
    expect_true(is.numeric(sav$w1_id))
    expect_equal(attr(sav$w1_id, "label"), "ID")
    expect_equal(as.numeric(sav$attrition_t4), c(rep(0, 6), 1, 1, 0, 1))
  })

  # 程式碼：tidyverse 版、base R 版都跑出一樣的流失直欄，前期 ID 還是數字
  dir <- withr::local_tempdir()
  files <- c("w1.sav", "w2.sav", "w4.sav", "w5.sav")
  for (i in seq_along(dfs)) haven::write_sav(dfs[[i]], file.path(dir, files[i]))
  read <- lapply(files, function(x) read_data_file(file.path(dir, x), x)$data)
  ids <- list("w2_id", "w4id", "w5_id")
  flags <- c("attrition_t2", "attrition_t4", "attrition_t5")
  app <- build_attrition_waves(read[[1]], read[2:4], "w1_id", ids, flag_names = flags)$result
  f <- code_files(files, c("t1", "t2", "t4", "t5"), lapply(read, names), 2L,
                  types = lapply(read, code_col_types))
  for (style in c("tidy", "base")) {
    code <- paste(c(code_read(f)[[style]], code_attrition(f, 1L, 2:4, "w1_id", ids, flag_name = flags)[[style]]),
                  collapse = "\n")
    env <- new.env(parent = globalenv())
    withr::with_dir(dir, suppressMessages(eval(parse(text = code, encoding = "UTF-8"), envir = env)))
    for (fl in flags) {
      expect_equal(as.numeric(env$attrition_df[[fl]]), as.numeric(app[[fl]]), info = paste(style, fl))
    }
    expect_true(is.numeric(env$attrition_df$w1_id), info = style)
    expect_false(grepl("data_1$w1_id <-", code, fixed = TRUE), info = style)
  }
  # 單一後期也一樣
  one_app <- build_attrition(read[[1]], read[[3]], "w1_id", "w4id")$result
  for (style in c("tidy", "base")) {
    code <- paste(c(code_read(f)[[style]], code_attrition(f, 1L, 3L, "w1_id", "w4id")[[style]]), collapse = "\n")
    env <- new.env(parent = globalenv())
    withr::with_dir(dir, suppressMessages(eval(parse(text = code, encoding = "UTF-8"), envir = env)))
    expect_equal(as.numeric(env$attrition_df$attrition), as.numeric(one_app$attrition), info = style)
    expect_true(is.numeric(env$attrition_df$w1_id), info = style)
  }
})

test_that("1 流失：TDCYP w1 對 w2–w5 一次執行，人數對、前期 ID 還是數字、型別說明只有一句（只看人數與型別）", {
  paths <- kg_tdcyp(sprintf("w%d_jsq.sav", 1:5))
  skip_if_not(all(file.exists(paths)), "TDCYP data not available")
  shiny::testServer(kit_server, {
    suppressWarnings(session$setInputs(`upload-files` = r11b_up_df(paths)))
    session$setInputs(tabs = "attrition", `attrition-baseline` = "f1",
                      `attrition-followup` = c("f2", "f3", "f4", "f5"),
                      `attrition-id_per_file` = TRUE, `attrition-id_vars` = "w1_id")
    session$setInputs(`attrition-follow_id_f2` = "w2_id", `attrition-follow_id_f3` = "w3id",
                      `attrition-follow_id_f4` = "w4id", `attrition-follow_id_f5` = "w5_id")
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    # D11 自己算的：t2 2,390、t3 2,012、t4 1,555、t5 688
    expect_match(html, "attrition_t2：留存 2,390 人")
    expect_match(html, "attrition_t3：留存 2,012 人")
    expect_match(html, "attrition_t4：留存 1,555 人")
    expect_match(html, "attrition_t5：留存 688 人")
    expect_no_match(html, "前期的 w1_id 是文字", fixed = TRUE)
    expect_lte(lengths(regmatches(html, gregexpr("轉成文字再比對", html))), 1)
    sav <- haven::read_sav(kit_test_download_file(session, "attrition-download_sav"))
    expect_true(is.numeric(sav$w1_id))
    expect_equal(nrow(sav), 3389)
  })
})

test_that("2 串接：ID 一檔數字、一檔文字但值都是數字時不停下，說明和疊加頁同一句，結果照第一個檔案用數字", {
  a <- tibble::tibble(id = haven::labelled(as.numeric(1:5), label = "ID"), x = 1:5)
  b <- tibble::tibble(id = as.character(c(1, 2, 3, 6)), y = 1:4)
  for (kat in c(FALSE, TRUE)) {
    out <- join_waves(list(a, b), c("t_w1.sav", "t_w2.sav"), c("t1", "t2"), "id", "full_join",
                      keys_as_text = kat)
    expect_true(is.numeric(out$result$id))
    expect_equal(attr(out$result$id, "label"), "ID")
    expect_equal(sort(as.numeric(out$result$id)), c(1, 2, 3, 4, 5, 6))
    expect_true(any(grepl("id 在有的檔案存成文字（值都是數字）；比對時用文字，結果裡照第一個檔案用數字。",
                          out$notes, fixed = TRUE)))
  }
  # 第一個檔案是文字：結果用文字（和疊加頁完全同一句）
  out <- join_waves(list(b, a), c("t_w2.sav", "t_w1.sav"), c("t1", "t2"), "id", keys_as_text = FALSE)
  expect_true(is.character(out$result$id))
  expect_true(any(grepl("id 在有的檔案存成文字（值都是數字）；為了讓各檔對得上，結果裡用文字。",
                        out$notes, fixed = TRUE)))
  # 真的有不是數字的值：沒勾時照舊停下來；勾了（預設）轉成文字，全樣本的結果用文字
  u <- tibble::tibble(id = c("1", "2", "A03", "x7"), y = 1:4)
  expect_error(join_waves(list(a, u), c("t_w1.sav", "u_w2.sav"), c("t1", "t2"), "id", keys_as_text = FALSE),
               "請勾選「ID 型別不一致時，自動轉成文字再比對」", class = "kit_user_error")
  full <- join_waves(list(a, u), c("t_w1.sav", "u_w2.sav"), c("t1", "t2"), "id", "full_join")
  expect_true(is.character(full$result$id))
  # 照訊息勾選後做得完（向後追蹤：結果裡的 ID 都是第一個檔案的，照第一個檔案用數字）
  left <- join_waves(list(a, u), c("t_w1.sav", "u_w2.sav"), c("t1", "t2"), "id", keys_as_text = TRUE)
  expect_true(is.numeric(left$result$id))
  expect_equal(sum(!is.na(left$result$y_t2)), 2)
})

test_that("2 串接頁：testServer 沒設勾選框也不停下；B11 的 t_w1/t_w2 跑得完、程式碼結果一樣", {
  dir <- withr::local_tempdir()
  haven::write_sav(tibble::tibble(id = as.numeric(1:6), q = 1:6), file.path(dir, "t_w1.sav"))
  haven::write_sav(tibble::tibble(id = as.character(c(1, 2, 3, 7)), q = 1:4), file.path(dir, "t_w2.sav"))
  files <- c("t_w1.sav", "t_w2.sav")
  dfs <- lapply(files, function(x) read_data_file(file.path(dir, x), x)$data)
  shiny::testServer(mod_join_server, args = r11b_args(dfs, names = files), {
    session$setInputs(by_vars = "id", method = "full_join")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_no_match(html, "alert-danger")
    expect_no_match(html, "請勾選")
    expect_match(html, "id 在有的檔案存成文字（值都是數字）", fixed = TRUE)
  })
  f <- code_files(files, c("t1", "t2"), lapply(dfs, names), 2L, types = lapply(dfs, code_col_types))
  for (method in unname(KIT_JOIN_METHODS)) {
    app <- join_waves(dfs, files, f$wave, "id", method)$result
    for (style in c("tidy", "base")) {
      code <- paste(c(code_read(f)[[style]], code_join(f, "id", method)[[style]]), collapse = "\n")
      env <- new.env(parent = globalenv())
      withr::with_dir(dir, suppressMessages(eval(parse(text = code, encoding = "UTF-8"), envir = env)))
      expect_equal(is.numeric(env$joined$id), is.numeric(app$id), info = paste(method, style))
      expect_equal(sort(as.numeric(env$joined$id)), sort(as.numeric(app$id)), info = paste(method, style))
    }
  }
})

test_that("3 疊加：ID 轉成文字後不提醒測量水準不同，狀態不是黃色；4 非數字的例子只寫一次欄名", {
  t1 <- tibble::tibble(id = structure(as.numeric(1:5), measure = "scale"), q = 1:5)
  t2 <- tibble::tibble(id = structure(as.character(1:5), measure = "nominal"), q = 1:5)
  out <- stack_waves(list(t1, t2), c("t_w1.sav", "t_w2.sav"), c("t1", "t2"))
  expect_false(any(grepl("測量水準", out$warnings)))
  expect_length(out$warnings, 0)
  # 第十二輪：ID 值都是數字時，疊加結果和串接一樣照第一個檔案用數字
  expect_true(any(grepl("id 在有的檔案存成文字（值都是數字）；比對時用文字，結果裡照第一個檔案用數字。", out$notes, fixed = TRUE)))
  expect_true(is.numeric(out$result$id))
  # 沒轉型別的直欄，測量水準不同時照舊提醒
  t1$q <- structure(1:5, measure = "scale")
  t2$q <- structure(1:5, measure = "ordinal")
  out2 <- stack_waves(list(t1, t2), c("t_w1.sav", "t_w2.sav"), c("t1", "t2"))
  expect_true(any(grepl("測量水準不同.*q（尺度、次序）", out2$warnings)))
  expect_false(any(grepl("id（", out2$warnings, fixed = TRUE)))
  shiny::testServer(mod_stack_server, args = r11b_args(list(t1[1], t2[1]), names = c("t_w1.sav", "t_w2.sav")), {
    session$setInputs(run = 1)
    html <- output$status$html
    expect_no_match(html, "alert-warning")
    expect_no_match(html, "測量水準")
  })

  u2 <- tibble::tibble(id = c("1", "2", "A03", "4", "x7"), q = 1:5)
  out3 <- stack_waves(list(t1, u2), c("t_w1.sav", "u_w2.sav"), c("t1", "t2"))
  w <- grep("回原檔檢查", out3$warnings, value = TRUE)
  expect_match(w, "（例如 id 的「A03」、「x7」）", fixed = TRUE)
  expect_no_match(w, "id 的「x7」", fixed = TRUE)
  expect_equal(non_number_examples(list(id = c("A03"), code = c("z"))), "id 的「A03」、code 的「z」")
})

test_that("5 流失：倒著上傳（c,b,a）、兩個後期時，選反的長提醒只說一次並寫出兩個後期", {
  dir <- withr::local_tempdir()
  for (nm in c("c.sav", "b.sav", "a.sav")) {
    n <- c(c.sav = 15, b.sav = 17, a.sav = 20)[[nm]]
    haven::write_sav(tibble::tibble(id = as.numeric(seq_len(n)), q = 1), file.path(dir, nm))
  }
  paths <- file.path(dir, c("c.sav", "b.sav", "a.sav"))
  shiny::testServer(kit_server, {
    suppressWarnings(session$setInputs(`upload-files` = r11b_up_df(paths)))
    k <- files$keys()
    session$setInputs(tabs = "attrition", `attrition-baseline` = k[3], `attrition-followup` = k[1:2],
                      `attrition-id_vars` = "id")
    pre <- output[["attrition-order_check"]]$html
    expect_equal(lengths(regmatches(pre, gregexpr("是不是選反了", pre))), 1)
    expect_match(pre, "後期樣本（t1（c.sav）、t2（b.sav））在上傳順序裡排在前期樣本（t3（a.sav））前面", fixed = TRUE)
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    expect_equal(lengths(regmatches(html, gregexpr("是不是選反了", html))), 1)
    expect_match(html, "後期樣本（t1（c.sav）、t2（b.sav））", fixed = TRUE)
    expect_match(html, "attrition_t1：留存 15 人")
    # 照提醒說的「可以不用管這個提醒」：結果可以下載
    expect_true(nchar(kit_test_download_file(session, "attrition-download_csv")) > 0)
    # 單一後期照舊
    session$setInputs(`attrition-followup` = k[2], `attrition-run` = 2)
    html1 <- output[["attrition-status"]]$html
    expect_equal(lengths(regmatches(html1, gregexpr("是不是選反了", html1))), 1)
    expect_match(html1, "後期樣本（t2（b.sav））在上傳順序裡", fixed = TRUE)
  })
  # 理由不是自動給名稱的那一種：不合併
  r <- list(attrition_reversed_reason(c("t1", "t3"), c(2L, 1L)), NULL)
  expect_identical(attrition_reversed_merge(r), r)
})
