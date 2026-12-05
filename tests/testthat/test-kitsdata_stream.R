# 分段寫出的 .csv.gz 和舊的做法（整張長表放在記憶體，helper-kitsdata-old.R）一列一列相同

stream_wide <- function(ids, wave, wave_m, seed) {
  set.seed(seed)
  n <- length(ids)
  score <- function(p_na = 0.3) {
    x <- sample(1:5, n, replace = TRUE)
    x[stats::runif(n) < p_na] <- NA
    x
  }
  tibble::tibble(
    release_id = ids, wave = wave, wave_m = wave_m, age_m = wave_m + stats::runif(n),
    sex = sample(c("boy", "girl"), n, replace = TRUE), city = "臺北市",
    lana01 = score(), lana02 = score(), bodyaf01 = score(), bodyef01 = score(0.8),
    cogd01r = score(), coga01 = score(1)
  )
}

stream_dfs <- function() {
  a <- dplyr::bind_rows(
    stream_wide(sprintf("K%03d", 1:23), "m03g01", 3, 1),
    stream_wide(sprintf("K%03d", 1:19), "m06g02", 6, 2)
  )
  a$lana01[c(2, 9)] <- 9999
  b <- stream_wide(sprintf("J%03d", 1:17), "m36g01", 36, 3)
  b$bodyaf01[4] <- 7777
  c <- stream_wide(sprintf("L%03d", 1:11), "m60g02", 60, 4)
  c$co <- "M60"
  c$lana02 <- NULL   # 這個檔案沒有 lana02
  list(a, b, c)
}

# 題目設定：題目表給領域，bodyef01（題目表沒有）自己設 motor；fun 是計分對照的批次動作
stream_settings <- function(dfs, map, fun = NULL, map_drop = character(0)) {
  table <- tibble::tibble(
    item_id = c("lana01", "lana02", "bodyaf01", "cogd01", "coga01"),
    domain = c("lan", "lan", "motor", "cog", "cog")
  )
  cand <- kits_candidate_cols(dfs, c(kits_mapped_cols(map), "co"))
  s <- kits_item_settings(dfs, cand$numeric) |>
    kits_settings_apply(list(type = "table", data = table)) |>
    kits_bulk_domain("bodyef01", "motor") |>
    kits_bulk_include(map_drop, FALSE)   # 沒對應的欄（例如 age_m）不是題目：排除
  if (!is.null(fun)) s <- fun(s)
  s
}

stream_spec <- function(dfs, fun = NULL, map_drop = character(0)) {
  map <- kits_guess_map(unique(unlist(purrr::map(dfs, names))))
  map[map_drop] <- ""
  s <- stream_settings(dfs, map, fun, map_drop)
  cohorts <- list(list(type = "text", value = "M03"), list(type = "text", value = "M36"),
                  list(type = "column", value = "co"))
  kits_spec(cohorts, map, kits_settings_items(s), kits_settings_undecided(s))
}

# 舊做法的結果寫成 .csv.gz（和舊的 write_kits_long_gz() 相同：write_csv 到 gzfile）
read_gz_lines <- function(path) {
  con <- gzfile(path, open = "rb")
  on.exit(close(con))
  readLines(con, encoding = "UTF-8")
}

old_lines <- function(long) {
  path <- withr::local_tempfile(fileext = ".csv.gz")
  con <- gzfile(path, open = "wb")
  readr::write_csv(long, con, na = "")
  close(con)
  read_gz_lines(path)
}

new_lines <- function(dfs, spec, chunk_rows) {
  path <- withr::local_tempfile(fileext = ".csv.gz")
  write_kits_long_gz(dfs, spec, path, chunk_rows = chunk_rows)
  read_gz_lines(path)
}

# 遺漏值處理 的結果（⑥ 不處理遺漏值代碼）
after_missing_all <- function(dfs) {
  purrr::map(dfs, function(df) replace_na_codes(df, c(7777, 9999), exclude = "release_id")$data)
}

shifted <- c("lana01", "lana02", "bodyaf01", "bodyef01", "cogd01r", "coga01")
reversed <- c("lana02", "coga01")
# 計分對照：全部平移 −1，再把 lana02、coga01 反向（最高分 4）
all_maps <- function(s) {
  s |> kits_bulk_shift(shifted, -1) |> kits_bulk_reverse(reversed, 4)
}
# 同樣的計分，直接在資料上算（獨立的參考做法）
by_hand <- function(dfs) {
  purrr::map(dfs, function(df) {
    for (col in intersect(shifted, names(df))) df[[col]] <- df[[col]] - 1
    for (col in intersect(reversed, names(df))) df[[col]] <- 4 - df[[col]]
    df
  })
}

test_that("分段寫出和整張長表一列一列相同：多個檔案、r 題、平移與反向、各種分段大小", {
  dfs <- after_missing_all(stream_dfs())
  old <- kits_build_old(by_hand(dfs), c("a", "b", "c"), stream_spec(dfs))
  expect_length(old$problems, 0)
  want <- old_lines(old$long)
  expect_gt(length(want), 100)
  spec <- stream_spec(dfs, all_maps)
  for (chunk in c(1, 2, 7, 5000)) {
    expect_identical(new_lines(dfs, spec, chunk), want)
  }
  expect_true(any(grepl(",cogd01r,", want)))
  # 沒改計分（原分數 = 計分）時也相同
  plain <- stream_spec(dfs)
  expect_identical(new_lines(dfs, plain, 3), old_lines(kits_build_old(dfs, c("a", "b", "c"),
                                                                      plain)$long))
})

test_that("分段寫出相同：沒對應的選填欄（sex、age_m）、沒有波次標籤（用 wave_m）", {
  dfs <- after_missing_all(stream_dfs())
  spec <- stream_spec(dfs, map_drop = c("sex", "age_m", "wave"))
  old <- kits_build_old(dfs, c("a", "b", "c"), spec)
  expect_length(old$problems, 0)
  want <- old_lines(old$long)
  expect_identical(new_lines(dfs, spec, 4), want)
  expect_match(want[2], "^M03_K001_3,K001,M03,,3,,")
})

test_that("摘要、列數、預覽、檔案大小估計和舊做法相同", {
  dfs <- after_missing_all(stream_dfs())
  old <- kits_build_old(by_hand(dfs), c("a", "b", "c"), stream_spec(dfs))
  new <- kits_build(dfs, c("a", "b", "c"), stream_spec(dfs, all_maps))
  expect_equal(new$summary, old$summary)
  expect_equal(new$n_rows, nrow(old$long))
  expect_equal(new$n_visits, dplyr::n_distinct(old$long$visit_id))
  expect_equal(new$n_items, dplyr::n_distinct(old$long$item_id))
  expect_equal(new$preview, utils::head(old$long, nrow(new$preview)))
  expect_equal(new$csv_mb, kits_csv_mb_old(old$long))
  # 第一行（列次編號）改成舉例，不再講組成規則；其餘和舊做法相同
  expect_match(new$notes[1], "會長這樣", fixed = TRUE)
  expect_equal(new$notes[-1][!grepl("^計分對照", new$notes[-1])], old$notes[-1])
})

test_that("在寬資料上檢查：擋下的情況和舊做法相同", {
  dfs <- after_missing_all(stream_dfs())
  dfs[[1]] <- dplyr::bind_rows(dfs[[1]], dfs[[1]][3, ])   # 重複的孩子
  spec <- stream_spec(dfs)
  old <- kits_build_old(dfs, c("a", "b", "c"), spec)
  new <- kits_build(dfs, c("a", "b", "c"), spec)
  expect_null(new$prep)
  expect_match(old$problems, "同一列次同一題有好幾橫列", all = FALSE)
  expect_match(new$problems, "同一列次同一題有好幾橫列", all = FALSE)
  expect_match(new$problems, "K003", all = FALSE)
  path <- withr::local_tempfile(fileext = ".csv.gz")
  expect_no_error(write_kits_long_gz(dfs, spec, path))   # 寫檔本身不重做重複的檢查
})

test_that("在寬資料上的提醒：沒有 0 分、疑似遺漏值代碼、沒有作答的題", {
  dfs <- stream_dfs()
  new <- kits_build(dfs, c("a", "b", "c"), stream_spec(dfs))
  w <- paste(new$warnings, collapse = "\n")
  expect_match(w, "沒有 0 分")
  expect_match(w, "7777 以上")
  expect_match(w, "沒有任何作答")
  expect_match(w, "coga01")
})

test_that("沒有任何作答時，仍寫出欄名", {
  dfs <- stream_dfs()
  dfs <- purrr::map(dfs, function(df) {
    df[c("lana01", "bodyaf01", "bodyef01", "cogd01r", "coga01")] <- NA
    if ("lana02" %in% names(df)) df$lana02 <- NA
    df
  })
  spec <- stream_spec(dfs)
  path <- withr::local_tempfile(fileext = ".csv.gz")
  write_kits_long_gz(dfs, spec, path)
  expect_equal(read_gz_lines(path), paste(KITS_COLUMNS$column, collapse = ","))
})
