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

test_that("套件從哪裡裝：Windows 與 Ubuntu/Debian 用 Posit 編好的版本，其他用 CRAN", {
  env <- launcher()
  os <- withr::local_tempfile(lines = c('ID=ubuntu', 'VERSION_CODENAME=noble'))
  fedora <- withr::local_tempfile(lines = c('ID="fedora"', 'VERSION_ID=41'))
  expect_identical(env$default_cran("Windows"), "https://packagemanager.posit.co/cran/latest")
  expect_identical(env$default_cran("Linux", os),
                   "https://packagemanager.posit.co/cran/__linux__/noble/latest")
  expect_identical(env$default_cran("Linux", fedora), "https://cloud.r-project.org")
  expect_identical(env$default_cran("Darwin"), "https://cloud.r-project.org")
})

test_that("run.bat 用版本最新的 R（scripts/find_r.ps1），不是登錄檔或修改日期最新的", {
  testthat::skip_on_os(c("mac", "linux", "solaris"))
  script <- testthat::test_path("..", "..", "scripts", "find_r.ps1")
  testthat::skip_if_not(file.exists(script), "scripts/ 不在打包好的套件裡")
  root <- withr::local_tempdir()
  # 4.10.0 比 4.9.9 新（照版本比，不是照字串）；R-4.6.2-patched 這種名稱不算；最後建的是舊的
  for (v in c("R-4.10.0", "R-4.9.9", "R-4.6.2-patched", "R-4.5.3")) {
    dir.create(file.path(root, v, "bin", "x64"), recursive = TRUE)
    file.create(file.path(root, v, "bin", "x64", "Rscript.exe"))
    Sys.sleep(0.05)
  }
  dir.create(file.path(root, "bin"))
  out <- system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File",
                                 shQuote(script), "-Roots", shQuote(root), "-NoRegistry", "-NoRunCheck"),
                 stdout = TRUE)
  expect_identical(normalizePath(out), normalizePath(file.path(root, "R-4.10.0", "bin", "x64", "Rscript.exe")))
  empty <- withr::local_tempdir()
  out <- system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File",
                                 shQuote(script), "-Roots", shQuote(empty), "-NoRegistry", "-NoRunCheck"),
                 stdout = TRUE)
  expect_length(out, 0)
})

test_that("run.bat 只有英文字元，中文訊息都在 scripts/msg（chcp 65001 之後 cmd 會讀錯中文）", {
  bat <- testthat::test_path("..", "..", "run.bat")
  testthat::skip_if_not(file.exists(bat), "run.bat 不在打包好的套件裡")
  raw <- readBin(bat, "raw", file.size(bat))
  expect_true(all(as.integer(raw) < 128L))
  # Windows 批次檔要 CRLF（.gitattributes 的 *.bat eol=crlf）
  lf <- which(raw == as.raw(10L))
  expect_true(all(lf > 1L) && all(raw[lf - 1L] == as.raw(13L)))
  lines <- readLines(bat, warn = FALSE)
  said <- unique(sub("^call :say ([a-z_]+) .*$", "\\1", grep("^call :say ", lines, value = TRUE)))
  expect_gt(length(said), 5L)
  msg <- file.path(dirname(bat), "scripts", "msg", paste0(said, ".txt"))
  expect_true(all(file.exists(msg)), info = paste(said[!file.exists(msg)], collapse = ", "))
})
