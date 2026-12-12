# 大學生對抗測試第四輪（B）：ID 多選時流失、全樣本說出人數，中文波次名稱，
# 單一多選欄的說法，疊加核對表的各波橫列數，選反提醒用實際的波次名稱

# 兩波：t1 20 人、t2 16 人；t2 的前 flip 人 sex 登錄成相反
r4_dfs <- function(flip = 3L) {
  base <- tibble::tibble(id = sprintf("K%03d", 1:20), sex = rep(1:2, 10), x = 1:20)
  follow <- tibble::tibble(id = sprintf("K%03d", 1:16), sex = rep(1:2, 8), y = 1:16)
  follow$sex[seq_len(flip)] <- 3L - follow$sex[seq_len(flip)]
  list(base, follow)
}

test_that("1 流失：ID 選 id＋sex、少數對不上時，說出幾人只用 id 配得上", {
  dfs <- r4_dfs(flip = 3)
  out <- build_attrition(dfs[[1]], dfs[[2]], c("id", "sex"))
  expect_equal(sum(out$result[[out$flag_col]] == 1), 7)
  expect_equal(out$n_lost_id_only, 3)
  expect_match(out$id_only_text, "其中 3 人只用 id 配得上，可能不是真的流失")
  expect_match(out$id_only_text, "只選 id")
  expect_true(any(grepl("只用 id 就配得上", out$summary$項目)))
  expect_equal(nrow(out$summary), 7)
  # 只選 id：沒有這句、表也不多一列
  ok <- build_attrition(dfs[[1]], dfs[[2]], "id")
  expect_equal(ok$n_lost_id_only, 0)
  expect_null(ok$id_only_text)
  expect_equal(nrow(ok$summary), 6)
})

test_that("2 全樣本：ID 組合對不上時，提醒說出幾人分成不只一個橫列", {
  dfs <- r4_dfs(flip = 3)
  out <- join_waves(dfs, c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"), method = "full_join")
  expect_equal(nrow(out$result), 23)
  w <- grep("出現不只一個橫列", out$warnings, value = TRUE)
  expect_length(w, 1)
  expect_match(w, "有 3 人（id 相同）在結果中各出現不只一個橫列")
  expect_match(w, "只選 id")
  # 向後追蹤樣本不會把同一人分成兩列：沒有這句
  left <- join_waves(dfs, c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"), method = "left_join")
  expect_false(any(grepl("出現不只一個橫列", left$warnings)))
})

test_that("3 中文波次名稱看得出先後", {
  expect_equal(wave_label_numbers(c("第一波", "第二波", "第三波")), c(1, 2, 3))
  expect_equal(wave_label_numbers(c("一波", "二波")), c(1, 2))
  expect_equal(wave_label_numbers(c("第九波", "第十波", "第十一波", "第二十波")), c(9, 10, 11, 20))
  expect_equal(wave_label_numbers(c("第1波", "第2波")), c(1, 2))
  expect_null(wave_label_numbers(c("前測", "後測")))
  expect_null(attrition_reversed_reason(c("第一波", "第二波"), c(1L, 2L)))
  expect_match(attrition_reversed_reason(c("第二波", "第一波"), c(1L, 2L)), "後期樣本（第一波）的波次排在前期樣本（第二波）前面")
  # 名稱看得出先後時不看上傳順序
  expect_null(attrition_reversed_reason(c("第二波", "第一波"), c(2L, 1L)))
})

test_that("4 ID 只多選一欄時說欄名，不說「其他幾欄」", {
  dfs <- r4_dfs(flip = 3)
  w <- extra_key_warning(dfs, c("id", "sex"))
  expect_false(grepl("其他幾欄", w))
  expect_false(grepl("它們", w))
  expect_match(w, "但 sex 在各檔案的值不完全一樣")
  expect_match(w, "請只選 id，sex 會照樣留在資料裡")
  dfs3 <- lapply(dfs, function(d) { d$grp <- 1; d })
  dfs3[[2]]$grp[1] <- 2
  w3 <- extra_key_warning(dfs3, c("id", "sex", "grp"))
  expect_match(w3, "sex、grp")
  expect_match(w3, "這幾欄會照樣留在資料裡")
})

test_that("5 疊加的核對表：各波橫列數列出每一波的數字", {
  dfs <- list(
    tibble::tibble(id = 1:3, x = 1:3),
    tibble::tibble(id = 1:2, x = 4:5)
  )
  out <- stack_waves(dfs, c("a.sav", "b.sav"), c("t1", "t2"))
  chk <- out$audit$checks
  expect_equal(chk$結果[3], "3、2")
  expect_equal(chk$預期[3], "3、2")
  expect_equal(chk$結果[1], "5")
  expect_equal(chk$核對, c("符合", "符合", "符合"))
  expect_false(any(is.na(chk$結果)))
})

test_that("6 選反的提醒：例子用實際的波次名稱", {
  txt <- attrition_reversed_text("x", example = attrition_reversed_example(c("w3", "w1")))
  expect_match(txt, "較早的那一波（例如 w1）")
  expect_match(txt, "較晚的那一波（例如 w3）")
  expect_false(grepl("t1", txt))
  # 看不出先後：把前期、後期對調
  expect_equal(attrition_reversed_example(c("pre", "base")), c("base", "pre"))
  # 沒有名稱：用 t1、t2
  expect_match(attrition_reversed_text("x"), "例如 t1")
  dfs <- r4_dfs(flip = 0)
  # 第六輪起看名稱得出的選反會停下來：停下來的說明裡也用實際的波次名稱
  w <- tryCatch(build_attrition(dfs[[1]], dfs[[2]], "id", wave_labels = c("w3", "w1"),
                                order_reversed = attrition_reversed_reason(c("w1", "w3"), c(2L, 1L))),
                error = function(e) conditionMessage(e))
  expect_match(w, "選反")
  expect_match(w, "例如 w1）")
  expect_match(w, "例如 w3）")
})
