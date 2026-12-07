# run.bat 的啟動腳本（scripts/run_app.R）：照 DESCRIPTION 決定要裝或更新哪些套件
# （kitJoin 與 kitsUI 共用同一份測試）

launcher <- function() {
  path <- testthat::test_path("..", "..", "scripts", "run_app.R")
  testthat::skip_if_not(file.exists(path), "scripts/ 不在打包好的套件裡")
  env <- new.env()
  withr::with_envvar(c(KIT_LAUNCHER_TEST = "1"), sys.source(path, envir = env))
  env
}

fake_desc <- function() {
  f <- withr::local_tempfile(fileext = ".dcf", .local_envir = parent.frame())
  writeLines(c(
    "Package: kitTest",
    "Depends: R (>= 4.1)",
    "Imports: bslib (>= 0.11.0), dplyr (>= 1.1.0), haven, stats, kits (>= 0.25.2)",
    "Remotes: jiewenTsai/kits"
  ), f)
  f
}

test_that("讀 DESCRIPTION：套件、最低版本、GitHub 的位置；R 和內建套件不算", {
  env <- launcher()
  req <- env$read_requirements(fake_desc())
  expect_identical(req$pkg, c("bslib", "dplyr", "haven", "kits"))
  expect_identical(req$min, c("0.11.0", "1.1.0", NA, "0.25.2"))
  expect_identical(req$github, c(NA, NA, NA, "jiewenTsai/kits"))
})

test_that("沒裝的、版本太舊的要裝；夠新的不動（舊的 bslib 沒有 Brite 主題）", {
  env <- launcher()
  req <- env$read_requirements(fake_desc())
  versions <- c(bslib = "0.9.0", dplyr = "1.1.4", haven = NA, kits = "0.25.2")
  todo <- env$needs_install(req, version_of = function(p) unname(versions[[p]]))
  expect_identical(todo$pkg, c("bslib", "haven"))
  expect_match(todo$why[1], "版本太舊（0.9.0，需要 0.11.0 以上）")
  expect_identical(todo$why[2], "沒有安裝")
})

test_that("這個 app 自己的 DESCRIPTION 讀得出 kitDesign (>= 0.11.0)", {
  env <- launcher()
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  req <- env$read_requirements(desc)
  # 0.7.7 起 bslib 不在 Imports（kitDesign 自己需要 bslib 0.11.0）
  expect_identical(req$min[req$pkg == "kitDesign"], "0.11.0")
  expect_false(any(req$pkg %in% c("R", "stats", "utils", "tools")))
})

# KIT release 的清單（kitverse 的 bundle/kit-bundle.dcf 的格式）
fake_bundle <- function(dir) {
  f <- file.path(dir, "kit-bundle.dcf")
  write.dcf(data.frame(
    Tag = "kit-test",
    Package = c("kitDesign", "kits", "kitsUI"),
    Version = c("0.11.0", "1.0.0", "1.0.0"),
    URL = file.path("file://", dir, c("kitDesign_0.11.0.tar.gz", "kits_1.0.0.tar.gz", "kitsUI_1.0.0.tar.gz")),
    Mirror = "",
    Needs = c("R (>= 4.1.0), bslib (>= 0.11.0), shiny, utils",
              "R (>= 4.1.0), RTMB (>= 1.7), kitDesign (>= 0.11.0), stats",
              "bslib (>= 0.11.0), kits (>= 1.0.0), kitDesign (>= 0.8.0)")
  ), f, width = 1000)
  f
}

test_that("讀得出 KIT release 的清單；讀不到時是 NULL", {
  env <- launcher()
  dir <- withr::local_tempdir()
  b <- env$read_bundle(fake_bundle(dir))
  expect_identical(b$pkg, c("kitDesign", "kits", "kitsUI"))
  expect_identical(b$version[2], "1.0.0")
  expect_match(b$needs[2], "RTMB")
  expect_null(env$read_bundle(file.path(dir, "no-such-list.dcf")))
})

test_that("從 KIT release 裝：連同它需要、但太舊的 KIT 套件，和要先從 CRAN 裝的套件", {
  env <- launcher()
  b <- env$read_bundle(fake_bundle(withr::local_tempdir()))
  versions <- c(kitDesign = "0.10.0", kits = NA, bslib = "0.11.0", RTMB = NA, shiny = "1.9.0")
  version_of <- function(p) if (p %in% names(versions)) unname(versions[[p]]) else "9.9.9"
  github <- data.frame(pkg = "kits", min = "1.0.0", github = "jiewenTsai/kits")
  plan <- env$release_plan(github, b, version_of)
  # kits 需要 kitDesign 0.11.0，裝的是 0.10.0：一起從 release 裝，而且排在 kits 前面
  expect_identical(plan$kit, c("kitDesign", "kits"))
  # RTMB 沒裝；bslib 夠新、R 和 stats 是內建的、KIT 套件不從 CRAN 裝
  expect_identical(plan$cran, "RTMB")
})

test_that("release 的版本比 DESCRIPTION 要的舊時，不從 release 裝", {
  env <- launcher()
  b <- env$read_bundle(fake_bundle(withr::local_tempdir()))
  github <- data.frame(pkg = "kits", min = "2.0.0", github = "jiewenTsai/kits")
  plan <- env$release_plan(github, b, function(p) "9.9.9")
  expect_length(plan$kit, 0)
  expect_length(env$release_plan(github[0, ], b, function(p) NA)$kit, 0)
})

test_that("下載會試下一個位址", {
  env <- launcher()
  dir <- withr::local_tempdir()
  writeLines("x", file.path(dir, "a.txt"))
  dest <- file.path(dir, "b.txt")
  ok <- env$fetch(c(file.path("file://", dir, "missing.txt"), file.path("file://", dir, "a.txt")), dest)
  expect_true(ok)
  expect_identical(readLines(dest), "x")
  expect_false(env$fetch(file.path("file://", dir, "missing.txt"), file.path(dir, "c.txt")))
})

test_that("KIT 套件先從 KIT release 裝；裝好就不用 install_github()", {
  env <- launcher()
  installed <- c(kits = NA_character_)
  env$installed_version <- function(p) if (p == "kits") unname(installed[["kits"]]) else "9.9.9"
  env$read_bundle <- function(...) data.frame(pkg = "kits", version = "1.0.0")
  env$install_from_release <- function(github, bundle) installed[["kits"]] <<- "1.0.0"
  env$install_from_github <- function(github) stop("install_github() should not run")
  env$log_msg <- function(...) invisible(NULL)
  req <- env$read_requirements(fake_desc())
  expect_null(env$install_requirements(req))
  expect_identical(installed[["kits"]], "1.0.0")
})

test_that("KIT release 裝不起來時，改用 install_github()", {
  env <- launcher()
  installed <- c(kits = NA_character_)
  used <- character(0)
  env$installed_version <- function(p) if (p == "kits") unname(installed[["kits"]]) else "9.9.9"
  env$read_bundle <- function(...) data.frame(pkg = "kits", version = "1.0.0")
  env$install_from_release <- function(github, bundle) stop("no network")
  env$install_from_github <- function(github) {
    used <<- github$github
    installed[["kits"]] <<- "1.0.0"
  }
  env$log_msg <- function(...) invisible(NULL)
  expect_null(env$install_requirements(env$read_requirements(fake_desc())))
  expect_identical(used, "jiewenTsai/kits")
})
