# 長/寬格式轉換模組：用假的 files / working 直接驅動

fake_files <- function(dfs) {
  n <- length(dfs)
  list(
    keys = shiny::reactive(sprintf("f%d", seq_len(n))),
    names = shiny::reactive(sprintf("file%d.csv", seq_len(n))),
    labels = shiny::reactive(sprintf("t%d", seq_len(n))),
    data = shiny::reactive(dfs),
    encodings = shiny::reactive(rep("UTF-8", n))
  )
}

reshape_args <- function(dfs) {
  files <- fake_files(dfs)
  working <- list(
    data = files$data,
    source = shiny::reactive("raw"),
    code_cells = shiny::reactive(0L)
  )
  list(files = files, working = working, goto = function(tab) NULL)
}

# 套用 kitsUI 分數表預設後的控制項值（按鈕只填控制項；testServer 不會回填 input）
set_preset_inputs <- function(session) {
  session$setInputs(
    file = "f1", direction = "wider", id_auto = FALSE,
    id_cols = c("visit_id", "subj_id", "cohort", "wave_m", "age_m", "sex", "round"),
    names_from = "domain", values_from = c("d_score", "d_score_se", "scale"),
    name_mode = "glue", names_glue = "{.value}_{domain}", names_vary = "slowest",
    names_sep = "_", names_prefix = "", values_fill = ""
  )
}

test_that("kitsUI 分數表：顯示預設按鈕，轉換後可下載並看到空白格來源", {
  shiny::testServer(
    mod_reshape_server,
    args = reshape_args(list(sim_kitsui_scores())),
    {
      session$setInputs(file = "f1")
      expect_match(output$preset$html, "套用 kitsUI 分數表預設")
      expect_match(output$downloads$html, "disabled")

      set_preset_inputs(session)
      session$setInputs(run = 1)
      expect_match(output$status$html, "轉換完成")
      expect_equal(dim(kit_read_result(result()$result)), c(6, 13))
      expect_match(output$downloads$html, "download_csv")
      expect_match(output$preview_meta, "11 橫列 × 17 直欄.*6 橫列 × 13 直欄")
      expect_match(output$result_details$html, "空白格從哪裡來")
      expect_match(output$empty_table, "motor")
      expect_match(output$code$html, 'names_vary = "slowest"')
      expect_no_match(output$code$html, "base R 版")
    }
  )
})

test_that("一般資料不顯示 kitsUI 預設按鈕；id_cols 預設為其餘全部欄位", {
  df <- tibble::tibble(id = c(1, 1, 2), k = c("a", "b", "a"), x = 1:3, y = 4:6)
  shiny::testServer(mod_reshape_server, args = reshape_args(list(df)), {
    session$setInputs(
      file = "f1", direction = "wider", id_auto = TRUE,
      names_from = "k", values_from = c("x", "y"), name_mode = "sep",
      names_sep = "_", names_prefix = "", names_vary = "fastest", values_fill = ""
    )
    expect_null(output$preset)
    expect_match(output$id_note$html, "辨認每一橫列的直欄（1 直欄）：id")
    session$setInputs(run = 1)
    expect_named(kit_read_result(result()$result), c("id", "x_a", "x_b", "y_a", "y_b"))
    expect_no_match(output$code$html, "id_cols =")
  })
})

test_that("id × names_from 重複時停下並列出重複列", {
  scores <- sim_kitsui_scores()
  doubled <- dplyr::bind_rows(scores, scores[1, ])
  shiny::testServer(mod_reshape_server, args = reshape_args(list(doubled)), {
    set_preset_inputs(session)
    session$setInputs(run = 1)
    expect_match(output$status$html, "停下來")
    expect_null(result())
    expect_match(output$blocked$html, "重複的橫列（共 2 橫列")
    expect_match(output$blocked_rows, "M03_001_12")
    expect_match(output$downloads$html, "disabled")

    # 改設定後，重複列的表會清掉
    session$setInputs(values_from = "d_score")
    expect_null(output$blocked)
  })
})

test_that("round 在同一個 visit 內不同：提醒並列出不一致的列", {
  scores <- sim_kitsui_scores()
  scores$round[scores$visit_id == "M03_001_12" & scores$domain == "motor"] <- 2L
  shiny::testServer(mod_reshape_server, args = reshape_args(list(scores)), {
    set_preset_inputs(session)
    session$setInputs(run = 1)
    expect_match(output$status$html, "完成，但請注意")
    expect_match(output$status$html, "round")
    expect_match(output$result_details$html, "被拆開的橫列")
    expect_match(output$id_rows, "M03_001_12")
  })
})

test_that("寬轉長（暫時控制項）與換方向後結果失效", {
  wide <- tibble::tibble(id = 1:2, score_t1 = c(1, 2), score_t2 = c(3, 4))
  shiny::testServer(mod_reshape_server, args = reshape_args(list(wide)), {
    session$setInputs(file = "f1", direction = "longer")
    session$setInputs(
      `longer-cols` = c("score_t1", "score_t2"),
      `longer-names_to` = "wave", `longer-values_to` = "score",
      `longer-names_prefix` = "score_", `longer-names_pattern` = "",
      `longer-values_drop_na` = FALSE
    )
    session$setInputs(run = 1)
    expect_named(kit_read_result(result()$result), c("id", "wave", "score"))
    expect_equal(kit_read_result(result()$result)$wave, c("t1", "t2", "t1", "t2"))
    expect_match(output$code$html, 'names_prefix = "score_"')
    expect_match(output$code$html, "pivot_longer")

    session$setInputs(direction = "wider")
    expect_match(output$status$html, "要重新執行")
    expect_null(result())
  })
})

test_that("選第二個檔案、② 處理後的資料也會被使用", {
  a <- tibble::tibble(id = 1, k = "a", x = 1)
  b <- tibble::tibble(id = c(1, 1), k = c("a", "b"), x = c(9999, 2))
  args <- reshape_args(list(a, b))
  processed <- list(a, dplyr::mutate(b, x = dplyr::na_if(x, 9999)))
  args$working$data <- shiny::reactive(processed)
  args$working$source <- shiny::reactive("na")
  shiny::testServer(mod_reshape_server, args = args, {
    session$setInputs(
      file = "f2", direction = "wider", id_auto = TRUE,
      names_from = "k", values_from = "x", name_mode = "sep",
      names_sep = "_", names_prefix = "", names_vary = "fastest", values_fill = ""
    )
    expect_match(output$source_note$html, "遺漏值處理")
    session$setInputs(run = 1)
    expect_equal(kit_read_result(result()$result)$a, NA_real_)
    expect_equal(kit_read_result(result()$result)$b, 2)
    expect_match(output$code$html, "data_2")
  })
})

test_that("沒有檔案時提示先上傳", {
  shiny::testServer(mod_reshape_server, args = reshape_args(list()), {
    expect_null(output$source_note)
    expect_match(output$ready$html, "kit-ready todo")
    expect_match(output$ready$html, "先加入檔案")
    session$setInputs(direction = "wider", run = 1)
    expect_match(output$status$html, "請先到")
  })
})

test_that("整個 app：⑦ 分頁存在，只上傳 1 個檔案也能轉換", {
  expect_match(as.character(kit_ui(NULL)), "長/寬格式轉換")
  dir <- withr::local_tempdir()
  path <- file.path(dir, "scores.csv")
  readr::write_csv(sim_kitsui_scores(), path, na = "")
  upload <- data.frame(
    name = "scores.csv", size = file.size(path), type = "", datapath = path
  )
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = upload)
    session$setInputs(`reshape-file` = "f1")
    expect_match(output[["reshape-preset"]]$html, "kitsUI")
    session$setInputs(
      `reshape-direction` = "wider", `reshape-id_auto` = FALSE,
      `reshape-id_cols` = c("visit_id", "cohort", "wave_m", "age_m", "sex"),
      `reshape-names_from` = "domain", `reshape-values_from` = c("d_score", "scale"),
      `reshape-name_mode` = "sep", `reshape-names_sep` = "_",
      `reshape-names_prefix` = "", `reshape-names_vary` = "fastest",
      `reshape-values_fill` = ""
    )
    session$setInputs(`reshape-run` = 1)
    expect_match(output[["reshape-status"]]$html, "轉換完成")
    expect_match(output[["reshape-downloads"]]$html, "download_sav")
  })
})

test_that("轉換前提示格式；方向相反時提醒；寬轉長的程式碼用 starts_with()", {
  wide <- tibble::tibble(
    id = 1:2, sex = c(1, 2), score_t1 = c(1, 2), score_t2 = c(3, 4)
  )
  shiny::testServer(mod_reshape_server, args = reshape_args(list(wide)), {
    session$setInputs(file = "f1", direction = "wider")
    # 一個提示框：方向和判斷相反時是黃色；「改選…」的按鈕在框外面
    html <- output$guess$html
    expect_match(html, "寬格式")
    expect_match(html, "kit-callout-warn")
    expect_match(html, "現在選的是「長轉寬」")
    expect_match(html, "</div>\\s*<div class=\"mb-3\">\\s*<button[^>]*guess_flip_btn")
    expect_no_match(html, "selectize|pivot_wider")

    session$setInputs(direction = "longer")
    expect_no_match(output$guess$html, "kit-callout-warn|guess_flip_btn")
    session$setInputs(
      `longer-cols_mode` = "include", `longer-cols` = c("score_t1", "score_t2")
    )
    expect_match(output$code$html, "starts_with")
    session$setInputs(run = 1)
    expect_equal(dim(kit_read_result(result()$result)), c(4, 4))

    # 自己選 ID：sex 每個值一列 → 還是寬格式
    session$setInputs(guess_id = "sex")
    expect_match(output$guess$html, "每個 sex 一個橫列")
  })

  long <- sim_kitsui_scores()
  shiny::testServer(mod_reshape_server, args = reshape_args(list(long)), {
    session$setInputs(file = "f1", direction = "longer")
    expect_match(output$guess$html, "長格式")
    expect_match(output$guess$html, "kit-callout-warn")
    session$setInputs(direction = "wider")
    expect_no_match(output$guess$html, "kit-callout-warn")
  })
})

test_that("寬轉長分頁：點選去掉開頭，結果與程式碼一致", {
  wide <- tibble::tibble(id = 1:2, `score.t1` = c(1, 2), `score.t2` = c(3, 4))
  shiny::testServer(mod_reshape_server, args = reshape_args(list(wide)), {
    session$setInputs(file = "f1", direction = "longer")
    session$setInputs(`longer-cols` = c("score.t1", "score.t2"), `longer-names_to` = "wave",
                      `longer-name_start` = "score.t")
    session$setInputs(run = 1)
    expect_equal(kit_read_result(result()$result)$wave, c("1", "2", "1", "2"))
    expect_match(output$code$html, "names_prefix 是 app")
  })
})
