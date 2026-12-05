# 大學生對抗測試第十二輪（B、D）：串接 base R 程式碼轉回數字後照 ID 排、勾去前導零時數字 ID 照第一個檔案用數字、
# 「到檔案上傳調整順序」連結放在狀態框最後、疊加的 ID 和串接一樣照第一個檔案用數字

r12b_args <- function(dfs, labels = sprintf("t%d", seq_along(dfs)),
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

# 存成 sav、讀回來（和上傳一樣），回傳 list(dir, files, dfs, f)
r12b_files <- function(dfs, files = sprintf("w%d.sav", seq_along(dfs))) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  for (i in seq_along(dfs)) haven::write_sav(dfs[[i]], file.path(dir, files[i]))
  read <- lapply(files, function(x) read_data_file(file.path(dir, x), x)$data)
  f <- code_files(files, sprintf("t%d", seq_along(files)), lapply(read, names), 2L,
                  types = lapply(read, code_col_types))
  list(dir = dir, files = files, dfs = read, f = f)
}

r12b_run <- function(x, snip, style) {
  code <- paste(c(code_read(x$f)[[style]], snip[[style]]), collapse = "\n")
  env <- new.env(parent = globalenv())
  withr::with_dir(x$dir, suppressMessages(eval(parse(text = code, encoding = "UTF-8"), envir = env)))
  env
}

test_that("1 串接 base R：merge() 照文字排序，ID 轉回數字後再照 ID 排（1、2、…、10、11）", {
  x <- r12b_files(list(
    tibble::tibble(id = as.numeric(1:12), q = 1:12),
    tibble::tibble(id = as.character(c(1, 2, 10, 11, 13)), q = 1:5)
  ))
  for (method in unname(KIT_JOIN_METHODS)) {
    app <- join_waves(x$dfs, x$files, x$f$wave, "id", method)$result
    expect_true(is.numeric(app$id))
    snip <- code_join(x$f, "id", method)
    expect_match(snip$base, "merge() 照文字排序（1、10、2…）：ID 轉回數字後再照 ID 排一次", fixed = TRUE)
    expect_match(snip$base, "joined <- joined[order(joined$id), ]", fixed = TRUE)
    expect_no_match(snip$tidy, "order(joined", fixed = TRUE)
    for (style in c("tidy", "base")) {
      env <- r12b_run(x, snip, style)
      expect_true(is.numeric(env$joined$id), info = paste(method, style))
      expect_equal(sort(env$joined$id), sort(as.numeric(app$id)), info = paste(method, style))
    }
    base <- r12b_run(x, snip, "base")$joined$id
    expect_false(is.unsorted(base), info = method)
    expect_equal(rownames(r12b_run(x, snip, "base")$joined)[1:3], c("1", "2", "3"))
  }
})

test_that("2 勾去前導零：每個檔案的 ID 都是數字時，結果照第一個檔案用數字；程式碼一樣", {
  # v_w1..3 的樣子：各檔 ID 欄名不同，都是數字
  v <- r12b_files(list(
    tibble::tibble(ID = haven::labelled(as.numeric(1:12), label = "ID"), q1 = 1:12),
    tibble::tibble(id = as.numeric(c(1:8, 15)), q1 = 1:9),
    tibble::tibble(sid = as.numeric(c(2:6, 20)), q1 = 1:6)
  ))
  ids <- list("ID", "id", "sid")
  for (method in unname(KIT_JOIN_METHODS)) {
    out <- join_waves(v$dfs, v$files, v$f$wave, "ID", method, id_cols = ids, id_normalize = "zeros")
    expect_true(is.numeric(out$result$ID), info = method)
    expect_equal(attr(out$result$ID, "label"), "ID")
    note <- grep("去掉前導零", out$notes, value = TRUE)
    expect_length(note, 1)
    expect_match(note, "結果裡照第一個檔案用數字。", fixed = TRUE)
    snip <- code_join(v$f, "ID", method, id_cols = ids, id_normalize = "zeros")
    for (style in c("tidy", "base")) {
      env <- r12b_run(v, snip, style)
      expect_true(is.numeric(env$joined$ID), info = paste(method, style))
      expect_equal(sort(as.numeric(env$joined$ID)), sort(as.numeric(out$result$ID)), info = paste(method, style))
    }
    expect_false(is.unsorted(r12b_run(v, snip, "base")$joined$ID), info = method)
  }

  # t_w1（數字）＋ t_w2（文字，值都是數字）：一樣改回數字
  t <- r12b_files(list(
    tibble::tibble(id = as.numeric(1:11), q = 1:11),
    tibble::tibble(id = as.character(c(1:5, 12)), q = 1:6)
  ))
  out <- join_waves(t$dfs, t$files, t$f$wave, "id", "full_join", id_normalize = "zeros")
  expect_true(is.numeric(out$result$id))
  env <- r12b_run(t, code_join(t$f, "id", "full_join", id_normalize = "zeros"), "base")
  expect_true(is.numeric(env$joined$id))
  expect_equal(env$joined$id, sort(as.numeric(out$result$id)))

  # 只在後面檔案出現的人寫 0013：不能原樣寫成數字，留文字，不說「用數字」
  t2 <- t$dfs
  t2[[2]]$id[6] <- "0013"
  out <- join_waves(t2, t$files, t$f$wave, "id", "full_join", id_normalize = "zeros")
  expect_true(is.character(out$result$id))
  expect_true("0013" %in% out$result$id)
  expect_false(any(grepl("用數字", out$notes, fixed = TRUE)))

  # z_w1 是文字 001：第一個檔案不是數字，照舊留文字
  z <- r12b_files(list(
    tibble::tibble(id = sprintf("%03d", 1:5), q = 1:5),
    tibble::tibble(id = as.numeric(1:5), q = 1:5)
  ))
  out <- join_waves(z$dfs, z$files, z$f$wave, "id", "full_join", id_normalize = "zeros")
  expect_identical(out$result$id[1:2], c("001", "002"))
  expect_false(any(grepl("用數字", out$notes, fixed = TRUE)))

  # 疊加頁勾去前導零也一樣
  s <- stack_waves(v$dfs, v$files, v$f$wave, id_cols = ids, id_normalize = "zeros")
  expect_true(is.numeric(s$result$ID))
  expect_match(grep("去掉前導零", s$notes, value = TRUE), "結果裡照第一個檔案用數字。", fixed = TRUE)
  snip <- code_stack(v$f, id_cols = ids, id_normalize = "zeros")
  for (style in c("tidy", "base")) {
    env <- r12b_run(v, snip, style)
    expect_true(is.numeric(env$stacked$ID), info = style)
    expect_equal(as.numeric(env$stacked$ID), as.numeric(s$result$ID), info = style)
  }
})

test_that("3 z_w2、z_w1 倒序：「到檔案上傳調整順序」連結在狀態框最後（ID 型別說明之後）", {
  dfs <- list(
    tibble::tibble(id = as.numeric(1:6), q1 = 1:6),
    tibble::tibble(id = sprintf("%03d", 1:6), q1 = 1:6)
  )
  files <- c("z_w2.sav", "z_w1.sav")
  for (method in c("full_join", "inner_join")) {
    shiny::testServer(mod_join_server, args = r12b_args(dfs, labels = c("w2", "w1"), names = files), {
      session$setInputs(by_vars = "id", method = method, keys_as_text = TRUE)
      session$setInputs(run = 1)
      html <- output$status$html
      expect_match(html, "alert-warning")
      link <- regexpr("goto_upload_order_2", html, fixed = TRUE)
      note <- regexpr("存成文字（值都是數字）", html, fixed = TRUE)
      expect_true(link > 0 && note > 0, info = method)
      expect_true(link > note, info = method)
      expect_no_match(html, "kit-status-action")
    })
  }
  shiny::testServer(mod_stack_server, args = r12b_args(dfs, labels = c("w2", "w1"), names = files), {
    session$setInputs(run = 1)
    html <- output$status$html
    link <- regexpr("goto_upload_order_2", html, fixed = TRUE)
    note <- regexpr("存成文字（值都是數字）", html, fixed = TRUE)
    expect_true(link > 0 && note > 0)
    expect_true(link > note)
  })
})

test_that("4 疊加：ID 值都是數字時照第一個檔案用數字（和串接一樣）；A03、001 留文字；程式碼一樣", {
  # TDCYP 的樣子：w1_id 是有標籤的數字，w4id 存成文字
  x <- r12b_files(list(
    tibble::tibble(w1_id = haven::labelled(as.numeric(1:10), label = "ID"), q1 = 1:10),
    tibble::tibble(w4id = as.character(c(1:6, 12)), q1 = 1:7)
  ))
  ids <- list("w1_id", "w4id")
  s <- stack_waves(x$dfs, x$files, x$f$wave, id_cols = ids)
  expect_true(is.numeric(s$result$w1_id))
  expect_equal(attr(s$result$w1_id, "label"), "ID")
  expect_true("w1_id 在有的檔案存成文字（值都是數字）；比對時用文字，結果裡照第一個檔案用數字。" %in% s$notes)
  j <- join_waves(x$dfs, x$files, x$f$wave, "w1_id", "full_join", id_cols = ids)
  expect_equal(class(s$result$w1_id), class(j$result$w1_id))
  snip <- code_stack(x$f, id_cols = ids)
  for (style in c("tidy", "base")) {
    env <- r12b_run(x, snip, style)
    expect_true(is.numeric(env$stacked$w1_id), info = style)
    expect_equal(as.numeric(env$stacked$w1_id), as.numeric(s$result$w1_id), info = style)
  }
  # 狀態框照常（不是紅色）
  shiny::testServer(mod_stack_server, args = r12b_args(x$dfs, names = x$files), {
    session$setInputs(id_per_file = TRUE, id_f1 = "w1_id", id_f2 = "w4id")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_no_match(html, "alert-danger")
    expect_match(html, "結果裡照第一個檔案用數字", fixed = TRUE)
  })

  # 有 A03：留文字，照舊提醒
  u <- x$dfs
  u[[2]]$w4id[7] <- "A03"
  s <- stack_waves(u, x$files, x$f$wave, id_cols = ids)
  expect_true(is.character(s$result$w1_id))
  expect_false(any(grepl("用數字", s$notes, fixed = TRUE)))

  # z：第一個檔案寫 001（文字）留文字；倒過來（數字在前）也留文字，因為 001 不能原樣寫成數字
  z <- list(tibble::tibble(id = sprintf("%03d", 1:5), q = 1:5), tibble::tibble(id = as.numeric(1:5), q = 1:5))
  for (dd in list(z, rev(z))) {
    s <- stack_waves(dd, c("a.sav", "b.sav"), c("t1", "t2"))
    expect_true(is.character(s$result$id))
    expect_true("001" %in% s$result$id)
    expect_true(any(grepl("結果裡用文字", s$notes, fixed = TRUE)))
  }

  # emo、ord 這種都是數字的：不變，也沒有多的說明
  emo <- list(tibble::tibble(id = as.numeric(1:5), a = 1:5), tibble::tibble(id = as.numeric(1:5), a = 1:5))
  s <- stack_waves(emo, c("e1.sav", "e2.sav"), c("t1", "t2"))
  expect_true(is.numeric(s$result$id))
  expect_length(s$notes, 0)
  expect_null(code_ids_restore(code_files(c("e1.sav", "e2.sav"), c("t1", "t2"), lapply(emo, names), 2L,
                                          types = lapply(emo, code_col_types)),
                               list("id", "id"), "id", obj = "stacked"))
})

test_that("4 TDCYP jsq w1–w5 疊加（各檔 ID 欄名不同）：ID 照第一個檔案用數字", {
  dir <- kg_tdcyp_dir()
  skip_if_not(dir.exists(dir))
  files <- sprintf("w%d_jsq.sav", 1:5)
  skip_if_not(all(file.exists(file.path(dir, files))))
  ids <- list("w1_id", "w2_id", "w3id", "w4id", "w5_id")
  dfs <- purrr::map2(files, ids, function(f, id) {
    df <- read_data_file(file.path(dir, f), f)$data
    df[c(id, setdiff(names(df), id)[1:3])]
  })
  s <- stack_waves(dfs, files, paste0("t", 1:5), id_cols = ids)
  j <- join_waves(dfs, files, paste0("t", 1:5), "w1_id", "inner_join", id_cols = ids)
  expect_true(is.numeric(s$result$w1_id))
  expect_equal(is.numeric(s$result$w1_id), is.numeric(j$result$w1_id))
  expect_equal(nrow(s$result), sum(vapply(dfs, nrow, integer(1))))
})
