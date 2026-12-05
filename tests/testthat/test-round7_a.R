# 大學生對抗測試第七輪 A：遺漏值頁不再寫 7777、全形代碼、全部直欄都不處理、依標籤時列出標籤字、
# 重複加入同一個檔案不影響別的檔案的波次名稱（duplicates 給別的分頁）、重複時不放下一步按鈕、
# 上傳頁說「在下面的表格改」、個別代碼只算有的直欄、篩選的值已換成空白、勾回來要再篩選、
# 摘要換了檔案要再按

r7a_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：emo1 有 8888（不適用）、9999（未填答）兩個數值標籤
r7a_write_waves <- function(dir, prefix = "emo_w") {
  ids <- sprintf("K%03d", 1:8)
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = ids,
      sex = haven::labelled(rep(1:2, 4), c("男" = 1, "女" = 2)),
      age_m = 30 + 0:7 + (w - 1) * 12,
      emo1 = haven::labelled(c(1, 2, 3, 8888, 5, 9999, 2, 3),
                             c("從不" = 1, "總是" = 5, "不適用" = 8888, "未填答" = 9999))
    )
    path <- file.path(dir, sprintf("%s%d.sav", prefix, w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

r7a_set <- function(session, name, value) {
  do.call(session$setInputs, stats::setNames(list(value), name))
}

test_that("1. 遺漏值頁的固定文字不寫 7777；ID 的提醒用檔案裡的代碼", {
  ui <- as.character(mod_missing_ui("missing"))
  expect_no_match(ui, "7777、9999")
  expect_no_match(ui, "7777 不適用")
  expect_no_match(ui, "已預填常用的 7777")
  # 常用代碼的選項不變
  expect_match(ui, "常用代碼（7777、8888、9995、9996、9999")
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    expect_match(output[["missing-id_hint"]]$html, "等於遺漏值代碼（例如 9999）")
    session$setInputs(`upload-files` = r7a_up_df(paths))
    html <- output[["missing-id_hint"]]$html
    expect_match(html, "ID 可能剛好等於遺漏值代碼（例如 8888、9999）")
    expect_no_match(html, "7777")
  })
})

test_that("2. 全形的代碼、逗號、冒號、負號照樣讀得懂", {
  p <- parse_na_codes("９９９９，８８８８")
  expect_equal(p$codes, c(9999, 8888))
  expect_length(p$invalid, 0)
  expect_equal(parse_na_codes("－９９　９９８")$codes, c(-99, 998))
  by <- parse_na_codes_by_col("emo1：９９９９，８８８８", cols = "emo1")
  expect_equal(by$map$emo1, c(9999, 8888))
  expect_length(by$invalid, 0)
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    session$setInputs(`missing-codes` = "９９９９，８８８８")
    html <- output[["missing-codes_parsed"]]$html
    expect_match(html, "9999、8888")
    expect_no_match(html, "這些不是數字")
    session$setInputs(`missing-run` = 1)
    expect_match(output[["missing-status"]]$html, "共替換 6 格為 NA")
  })
})

test_that("3. 全部直欄都放進「不要處理的直欄」：直接說，不叫人檢查代碼", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    session$setInputs(`missing-codes` = "8888, 9999")
    session$setInputs(`missing-exclude_cols` = c("id", "sex", "age_m", "emo1"))
    session$setInputs(`missing-run` = 1)
    html <- output[["missing-status"]]$html
    expect_match(html, "「不要處理的直欄」選了全部的直欄（ID 以外），所以沒有直欄會處理")
    expect_no_match(html, "請確認代碼")
    # ID 留著、其他全部排除也一樣
    session$setInputs(`missing-exclude_cols` = c("sex", "age_m", "emo1"))
    session$setInputs(`missing-run` = 2)
    expect_match(output[["missing-status"]]$html, "選了全部的直欄（ID 以外）")
  })
})

test_that("4. 依數值標籤、關鍵字只有「拒答」：列出要加的標籤字", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = "拒答")
    expect_match(output[["missing-label_found"]]$html, "標籤寫著：不適用、未填答")
    session$setInputs(`missing-run` = 1)
    html <- output[["missing-status"]]$html
    expect_match(html, "共替換 0 格為 NA")
    expect_match(html, "你的檔案裡遺漏值代碼的標籤寫著：不適用、未填答。請把這些字加進上面的關鍵字")
    # 加上以後就換了
    session$setInputs(`missing-keywords` = "拒答, 不適用, 未填答")
    session$setInputs(`missing-run` = 2)
    expect_match(output[["missing-status"]]$html, "共替換 6 格為 NA")
  })
  expect_equal(na_label_words_found(list(data.frame(x = 1)), skip = "a"), character(0))
})

test_that("5. 同一個檔案加兩次：其他檔案的波次名稱不變；duplicates 給別的分頁", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  # 一次加入 w1、w1、w2、w3
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths[c(1, 1, 2, 3)]))
    expect_equal(files$labels(), c("t1", "t1_2", "t2", "t3"))
    expect_equal(files$duplicates(), "第 1 個 emo_w1.sav 和第 2 個 emo_w1.sav 是同一個檔案")
    # 移除原來的那一個：複本改回 t1
    r7a_set(session, paste0("upload-remove_", files$keys()[1]), 1)
    expect_equal(files$labels(), c("t1", "t2", "t3"))
    expect_equal(files$duplicates(), character(0))
  })
  # 分次加入：w1、w1、再 w2 和 w3
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths[1]))
    session$setInputs(`upload-files` = r7a_up_df(paths[1]))
    session$setInputs(`upload-files` = r7a_up_df(paths[2:3]))
    expect_equal(files$labels(), c("t1", "t1_2", "t2", "t3"))
    expect_length(files$duplicates(), 1)
    # 移除複本：其他的名稱不變
    r7a_set(session, paste0("upload-remove_", files$keys()[2]), 1)
    expect_equal(files$labels(), c("t1", "t2", "t3"))
  })
  # 沒有編號的檔案不先拿走這一批後面的檔案的編號
  other <- file.path(dir, "extra.sav")
  haven::write_sav(data.frame(id = 1), other)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(c(paths[1], other, paths[2])))
    expect_equal(files$labels(), c("t1", "t3", "t2"))
  })
  # 內容相同、檔名不同
  expect_equal(
    duplicate_file_problems(list(
      list(name = "a.sav", data = data.frame(x = 1)), list(name = "b.sav", data = data.frame(x = 1))
    ), short = TRUE),
    "第 1 個 a.sav 和第 2 個 b.sav 是同一個檔案（內容完全相同）"
  )
})

test_that("6. 有重複的檔案時，下一步不放按鈕，說先移除", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths[c(1, 1, 2, 3)]))
    html <- output[["upload-next_step"]]$html
    expect_match(html, "先移除重複的檔案")
    expect_no_match(html, "下一步：遺漏值處理")
    expect_no_match(html, "upload-go_next")
    expect_no_match(html, "upload-go_join")
    r7a_set(session, paste0("upload-remove_", files$keys()[2]), 1)
    html <- output[["upload-next_step"]]$html
    expect_no_match(html, "先移除重複的檔案")
    expect_match(html, "下一步：遺漏值處理")
  })
})

test_that("7. 上傳頁的波次名稱錯誤說「在下面的表格」，不說「請到「檔案上傳」」", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    keys <- files$keys()
    r7a_set(session, paste0("upload-label_", keys[2]), "")
    html <- output[["upload-status"]]$html
    expect_match(html, "請在下面的表格填寫，例如 t2")
    expect_no_match(html, "請到「檔案上傳」")
    r7a_set(session, paste0("upload-label_", keys[2]), "t1")
    html <- output[["upload-status"]]$html
    expect_match(html, "請在下面的表格把每個檔案的波次名稱改成不同的")
    expect_no_match(html, "請到「檔案上傳」")
  })
})

test_that("8. 個別代碼：檔案裡沒有的直欄不算進「個別設定」", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    session$setInputs(`missing-codes_by_col` = "age: 999\nemo1: 9999")
    html <- output[["missing-by_col_parsed"]]$html
    expect_match(html, "個別設定 1 直欄：emo1 → 9999")
    expect_no_match(html, "age → 999")
    expect_match(html, "檔案裡沒有這些直欄，不會用：age")
  })
})

test_that("9. 篩選的值已經在遺漏值處理換成空白：說要選「是空白」", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    session$setInputs(`missing-codes` = "8888, 9999", `missing-use_downstream` = TRUE, `missing-run` = 1)
    keys <- files$keys()
    session$setInputs(`filter-file` = keys[1])
    session$setInputs(`filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "emo1", `filter-c1_op` = "eq", `filter-c1_num` = 9999)
    session$setInputs(`filter-run` = 1)
    html <- output[["filter-status"]]$html
    expect_match(html, "emo1：9999 已經在「遺漏值處理」換成空白；要找沒填的人，條件選「是空白」")
    # 條件的值本來就沒有被換掉：不說
    session$setInputs(`filter-c1_num` = 3)
    session$setInputs(`filter-run` = 2)
    expect_no_match(output[["filter-status"]]$html, "已經在「遺漏值處理」換成空白")
  })
})

test_that("10. 勾掉「後面的分頁使用處理後的資料」：說篩選要再按一次", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    session$setInputs(`missing-codes` = "8888, 9999", `missing-run` = 1)
    session$setInputs(`missing-use_downstream` = FALSE)
    html <- output[["missing-next_step"]]$html
    expect_match(html, "遺漏值不用重新執行；篩選過的話，篩選要再按一次「執行篩選」")
    expect_no_match(html, "（不用重新執行）")
    expect_match(output[["filter-source_note"]]$html, "遺漏值不用重新執行")
  })
})

test_that("11. 摘要換了檔案：說要再按「計算摘要」", {
  dir <- withr::local_tempdir()
  paths <- r7a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7a_up_df(paths))
    keys <- files$keys()
    session$setInputs(`filter-file` = keys[1])
    session$setInputs(`filter-sum_vars` = "age_m", `filter-sum_run` = 1)
    expect_match(output[["filter-sum_result"]]$html, "共 1 橫列")
    session$setInputs(`filter-file` = keys[2])
    html <- output[["filter-sum_result"]]$html
    expect_match(html, "換了檔案，請再按「計算摘要」")
    session$setInputs(`filter-sum_run` = 2)
    expect_no_match(output[["filter-sum_result"]]$html, "換了檔案")
  })
})
