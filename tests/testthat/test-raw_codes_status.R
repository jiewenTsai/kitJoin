# 疊加、串接用了沒處理過的原始資料（還有 8888、9999 這類代碼）時，狀態框是黃色的「完成，但請注意」，
# 下載區上方的黃色提醒照舊

rc_dfs <- function() {
  list(
    tibble::tibble(id = 1:4, emo = c(1, 9999, 3, 8888)),
    tibble::tibble(id = 1:3, emo = c(2, 9999, 4))
  )
}

rc_args <- function(dfs, source = "raw", n_codes = 3L) {
  f <- list(
    keys = shiny::reactive(sprintf("f%d", seq_along(dfs))),
    names = shiny::reactive(sprintf("emo_w%d.sav", seq_along(dfs))),
    labels = shiny::reactive(sprintf("t%d", seq_along(dfs))),
    data = shiny::reactive(dfs),
    encodings = shiny::reactive(rep("UTF-8", length(dfs)))
  )
  list(files = f, goto = function(tab) NULL, working = list(
    data = f$data, source = shiny::reactive(source), code_cells = shiny::reactive(n_codes)
  ))
}

test_that("raw_codes_status_note()：有代碼時一句附註，沒有時空的", {
  expect_match(raw_codes_status_note(3), "沒處理過的原始資料（有 3 格像遺漏值代碼）", fixed = TRUE)
  expect_identical(raw_codes_status_note(0), character(0))
  expect_identical(raw_codes_status_note(NULL), character(0))
})

test_that("疊加：用原始資料時狀態框是「完成，但請注意」，黃色提醒還在", {
  shiny::testServer(mod_stack_server, args = rc_args(rc_dfs()), {
    session$setInputs(run = 1)
    st <- output$status$html
    expect_match(st, "完成，但請注意", fixed = TRUE)
    expect_match(st, "alert-warning", fixed = TRUE)
    expect_match(st, "疊加完成", fixed = TRUE)
    expect_match(st, "請看下面的黃色提醒", fixed = TRUE)
    dl <- output$downloads$html
    expect_match(dl, "用的是沒處理過的原始資料", fixed = TRUE)
    expect_match(dl, "CSV 裡會是", fixed = TRUE)
  })
})

test_that("串接：用原始資料時狀態框是「完成，但請注意」，黃色提醒還在", {
  shiny::testServer(mod_join_server, args = rc_args(rc_dfs()), {
    session$setInputs(id_per_file = FALSE, by_vars = "id", method = "full_join")
    session$setInputs(run = 1)
    st <- output$status$html
    expect_match(st, "完成，但請注意", fixed = TRUE)
    expect_match(st, "alert-warning", fixed = TRUE)
    expect_match(st, "串接完成", fixed = TRUE)
    expect_match(st, "請看下面的黃色提醒", fixed = TRUE)
    dl <- output$downloads$html
    expect_match(dl, "用的是沒處理過的原始資料", fixed = TRUE)
    expect_match(dl, "CSV 裡會是", fixed = TRUE)
  })
})

test_that("疊加、串接：處理過或沒有代碼時還是綠色的「完成」", {
  for (args in list(rc_args(rc_dfs(), source = "na"), rc_args(rc_dfs(), n_codes = 0L))) {
    shiny::testServer(mod_stack_server, args = args, {
      session$setInputs(run = 1)
      st <- output$status$html
      expect_match(st, "alert-success", fixed = TRUE)
      expect_no_match(st, "完成，但請注意", fixed = TRUE)
      expect_no_match(output$downloads$html, "沒處理過的原始資料", fixed = TRUE)
    })
    shiny::testServer(mod_join_server, args = args, {
      session$setInputs(id_per_file = FALSE, by_vars = "id", method = "full_join")
      session$setInputs(run = 1)
      st <- output$status$html
      expect_match(st, "alert-success", fixed = TRUE)
      expect_no_match(st, "完成，但請注意", fixed = TRUE)
    })
  }
})
