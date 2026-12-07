# run.bat 呼叫的啟動腳本：照 DESCRIPTION 安裝缺少或版本太舊的套件，再開啟根目錄的 app.R
# （kitJoin 與 kitsUI 共用同一份；改的時候兩邊一起改）
#
# 要裝哪些套件、最低版本，都讀 DESCRIPTION 的 Imports；不在 CRAN 的（Remotes，例如 kits）
# 從 GitHub 的 KIT release 下載（kitverse 的 bundle/kit-bundle.dcf 列出版本和下載位址），
# 下載不到時才用 remotes::install_github()。KIT release 的下載不經過 GitHub API，
# 一間教室的人同時打開也不會碰到每小時 60 次的上限。
# 只看有沒有裝、不看版本時，舊版的 bslib 沒有 Brite 主題，app 一打開就壞掉。
#' 套件從哪裡裝：Windows 與 Ubuntu/Debian 用 Posit Package Manager 編好的版本，其他用 CRAN。
#' 和 kitverse 的 install.R、kitverse_repos() 一樣。CRAN 的 Windows 安裝檔常常晚一兩天才跟上
#' 原始碼（2026-12-07：openssl、S7、lavaan）：有 Rtools 的電腦會改從原始碼編譯，沒有的裝舊一版，
#' 兩條路裝到的版本就不一樣。
default_cran <- function(sysname = Sys.info()[["sysname"]], os_release = "/etc/os-release") {
  cran <- "https://cloud.r-project.org"
  if (identical(sysname, "Windows")) return("https://packagemanager.posit.co/cran/latest")
  if (!identical(sysname, "Linux") || !file.exists(os_release)) return(cran)
  rel <- readLines(os_release, warn = FALSE)
  get <- function(key) {
    line <- grep(paste0("^", key, "="), rel, value = TRUE)
    if (length(line) == 0) "" else gsub("\"", "", sub("^[^=]*=", "", line[1]))
  }
  codename <- get("VERSION_CODENAME")
  if (!get("ID") %in% c("ubuntu", "debian") || !nzchar(codename)) return(cran)
  paste0("https://packagemanager.posit.co/cran/__linux__/", codename, "/latest")
}

options(
  repos = c(CRAN = default_cran()),
  # Posit Package Manager 照 user agent 給這個 R 版本的安裝檔（Linux 一定要；Windows 看網址）
  HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
    paste(getRversion(), R.version[["platform"]], R.version[["arch"]], R.version[["os"]]))
)

log_path <- NULL

log_msg <- function(...) {
  line <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "  ", paste0(...))
  message(line)
  if (!is.null(log_path)) cat(line, "\n", file = log_path, append = TRUE)
}

get_project_root <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) >= 1 && nzchar(args[1])) {
    p <- gsub('^"+|"+$', "", args[1])
    p <- gsub("[/\\\\]+$", "", p)
    return(normalizePath(p, winslash = "/", mustWork = TRUE))
  }
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) >= 1) {
    return(dirname(dirname(
      normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/")
    )))
  }
  normalizePath(getwd(), winslash = "/")
}

# 剛裝好的 R 還沒有個人套件資料夾，非互動模式下 install.packages() 會直接失敗；
# 先建立資料夾並放到搜尋路徑最前面
use_user_library <- function() {
  lib <- Sys.getenv("R_LIBS_USER")
  if (!nzchar(lib)) return(invisible(NULL))
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(lib, .libPaths()))
  invisible(lib)
}

# R 本身就有的套件：不用裝
BASE_PKGS <- c("stats", "tools", "utils", "methods", "graphics", "grDevices", "grid",
               "parallel", "splines", "tcltk", "compiler", "datasets")

# KIT 的套件，照安裝的順序（每個只需要排在它前面的）
KIT_PKGS <- c("kitDesign", "kits", "kitJoin", "kitsUI", "kitverse")

# KIT release 的清單；KIT_BUNDLE 可以改指到別的位置（例如工作坊的 USB 隨身碟）
BUNDLE_URL <- "https://raw.githubusercontent.com/jiewenTsai/kitverse/main/bundle/kit-bundle.dcf"

#' "bslib (>= 0.11.0), dplyr, R (>= 4.1)" 這樣的字串：套件名稱與最低版本（沒有寫時是 NA）
parse_deps <- function(x) {
  items <- unlist(strsplit(paste(x[!is.na(x)], collapse = ","), ","))
  items <- trimws(gsub("\\s+", " ", items))
  items <- items[nzchar(items)]
  pkg <- sub("^([A-Za-z0-9.]+).*$", "\\1", items)
  min <- ifelse(grepl(">=", items), sub("^.*>=\\s*([0-9.-]+).*$", "\\1", items), NA_character_)
  data.frame(pkg = pkg, min = min, stringsAsFactors = FALSE)
}

#' DESCRIPTION 的 Imports（和 Depends 裡的套件）：套件名稱與最低版本（沒有寫時是 NA）
#' Remotes 寫的套件另外記下 GitHub 的位置（例如 kits = "jiewenTsai/kits"）
read_requirements <- function(desc_file = "DESCRIPTION") {
  d <- read.dcf(desc_file, fields = c("Imports", "Depends", "Remotes"))[1, ]
  deps <- parse_deps(d[c("Imports", "Depends")])
  pkg <- deps$pkg
  min <- deps$min
  keep <- !pkg %in% c("R", BASE_PKGS)
  remotes <- if (is.na(d[["Remotes"]])) character(0) else {
    r <- trimws(unlist(strsplit(d[["Remotes"]], ",")))
    r <- sub("@.*$", "", sub("^github::", "", r[nzchar(r)]))
    stats::setNames(r, basename(r))
  }
  data.frame(pkg = pkg[keep], min = min[keep],
             github = unname(remotes[pkg[keep]]), stringsAsFactors = FALSE)
}

#' 已經裝的版本（沒裝時 NA）。只讀 DESCRIPTION、不載入套件：Windows 上載入中的套件不能覆蓋
installed_version <- function(pkg) {
  path <- system.file(package = pkg)
  if (!nzchar(path)) return(NA_character_)
  as.character(utils::packageDescription(pkg, fields = "Version"))
}

#' 哪些要裝：沒裝的，或版本比 DESCRIPTION 寫的舊的
needs_install <- function(req, version_of = installed_version) {
  have <- vapply(req$pkg, version_of, character(1), USE.NAMES = FALSE)
  old <- !is.na(have) & !is.na(req$min) &
    mapply(function(h, m) utils::compareVersion(h, m) < 0, have, ifelse(is.na(req$min), "0", req$min))
  req$have <- have
  req$why <- ifelse(is.na(have), "沒有安裝", ifelse(old, paste0("版本太舊（", have, "，需要 ", req$min, " 以上）"), ""))
  req[is.na(have) | old, , drop = FALSE]
}

#' 現在的 KIT release（kitverse 的 bundle/kit-bundle.dcf）：pkg、version、url、mirror、needs。
#' 讀不到時是 NULL
read_bundle <- function(url = Sys.getenv("KIT_BUNDLE", BUNDLE_URL)) {
  old <- options(timeout = max(60, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  d <- tryCatch({
    con <- if (grepl("^https?://", url)) url(url) else file(url)
    on.exit(close(con), add = TRUE)
    read.dcf(con, fields = c("Package", "Version", "URL", "Mirror", "Needs"))
  }, error = function(e) NULL, warning = function(w) NULL)
  if (is.null(d) || nrow(d) == 0 || anyNA(d[, c("Package", "Version", "URL")])) return(NULL)
  data.frame(pkg = d[, "Package"], version = d[, "Version"], url = d[, "URL"],
             mirror = ifelse(is.na(d[, "Mirror"]), "", d[, "Mirror"]),
             needs = ifelse(is.na(d[, "Needs"]), "", d[, "Needs"]), stringsAsFactors = FALSE)
}

#' 沒裝、或比 min 舊
too_old <- function(pkg, min, version_of = installed_version) {
  have <- version_of(pkg)
  is.na(have) || (!is.na(min) && utils::compareVersion(have, min) < 0)
}

#' 要從 KIT release 裝哪些：
#' kit 是 KIT 套件（照安裝順序；它們需要、但沒裝或太舊的 KIT 套件也算進來），
#' cran 是它們需要、但沒裝或太舊的其他套件（先從 CRAN 裝）。
#' release 的版本比 DESCRIPTION 要的舊時不從 release 裝（之後改用 install_github）
release_plan <- function(github, bundle, version_of = installed_version) {
  # 每一列（套件、最低版本）各算一次 f，得到 TRUE/FALSE
  each <- function(d, f) vapply(seq_len(nrow(d)), function(i) f(d$pkg[i], d$min[i]), logical(1))
  in_release <- function(p, min) {
    v <- bundle$version[bundle$pkg == p]
    length(v) == 1 && (is.na(min) || utils::compareVersion(v, min) >= 0)
  }
  missing_or_old <- function(p, min) too_old(p, min, version_of)
  kit <- github$pkg[each(github, in_release)]
  repeat {
    needs <- parse_deps(bundle$needs[bundle$pkg %in% kit])
    more <- needs[needs$pkg %in% bundle$pkg & !needs$pkg %in% kit, , drop = FALSE]
    more <- more[each(more, missing_or_old) & each(more, in_release), , drop = FALSE]
    if (nrow(more) == 0) break
    kit <- union(kit, more$pkg)
  }
  kit <- bundle$pkg[bundle$pkg %in% kit]
  needs <- parse_deps(bundle$needs[bundle$pkg %in% kit])
  needs <- needs[!needs$pkg %in% c("R", BASE_PKGS, KIT_PKGS), , drop = FALSE]
  needs <- needs[each(needs, missing_or_old), , drop = FALSE]
  list(kit = kit, cran = unique(needs$pkg))
}

#' 下載一個檔案：依序試每個位址。有些 Windows 電腦的 R 連不上 github.com（SSL connect error），
#' 但連得上 raw.githubusercontent.com；有些網路擋憑證撤銷檢查，第二次就跳過它
fetch <- function(urls, dest) {
  urls <- urls[!is.na(urls) & nzchar(urls)]
  tries <- list(list(), list(revoke = TRUE))
  if (.Platform$OS.type == "windows") tries <- c(tries, list(list(method = "wininet")))
  for (u in urls) for (t in tries) {
    if (isTRUE(t$revoke)) Sys.setenv(R_LIBCURL_SSL_REVOKE_BEST_EFFORT = "TRUE")
    ok <- tryCatch({
      suppressWarnings(utils::download.file(u, dest, mode = "wb", quiet = TRUE,
                                            method = if (is.null(t$method)) "libcurl" else t$method))
      file.exists(dest) && file.size(dest) > 0
    }, error = function(e) FALSE)
    if (ok) return(TRUE)
  }
  FALSE
}

#' 從 KIT release 裝 KIT 套件（先從 CRAN 裝它們需要的套件）
install_from_release <- function(github, bundle) {
  plan <- release_plan(github, bundle)
  if (length(plan$kit) == 0) return(invisible(character(0)))
  if (length(plan$cran) > 0) {
    log_msg("正在安裝 KIT 套件需要的套件：", paste(plan$cran, collapse = ", "))
    install.packages(plan$cran, lib = .libPaths()[1])
  }
  log_msg("從 GitHub 的 KIT release 下載：", paste(plan$kit, collapse = ", "))
  rel <- bundle[match(plan$kit, bundle$pkg), , drop = FALSE]
  files <- character(0)
  for (i in seq_len(nrow(rel))) {
    dest <- file.path(tempdir(), basename(rel$url[i]))
    if (fetch(c(rel$url[i], rel$mirror[i]), dest)) {
      files <- c(files, dest)
    } else {
      log_msg("  ", rel$pkg[i], " 下載失敗")
    }
  }
  if (length(files) > 0) {
    install.packages(files, lib = .libPaths()[1], repos = NULL, type = "source")
  }
  invisible(plan$kit)
}

#' 從 GitHub 的原始碼裝（KIT release 下載不到時）。這會用 GitHub API：沒登入時每小時 60 次
install_from_github <- function(github) {
  if (!nzchar(system.file(package = "remotes"))) install.packages("remotes", lib = .libPaths()[1])
  for (i in seq_len(nrow(github))) {
    log_msg("從 GitHub 安裝 ", github$pkg[i], "（第一次需要幾分鐘）……")
    tryCatch(
      remotes::install_github(github$github[i], lib = .libPaths()[1], upgrade = "never"),
      error = function(e) stop(github$pkg[i], " 安裝失敗：", conditionMessage(e), call. = FALSE)
    )
  }
}

install_requirements <- function(req) {
  todo <- needs_install(req)
  if (nrow(todo) == 0) return(invisible(NULL))
  for (i in seq_len(nrow(todo))) log_msg("  ", todo$pkg[i], "：", todo$why[i])
  cran <- todo$pkg[is.na(todo$github)]
  github <- todo[!is.na(todo$github), , drop = FALSE]
  if (length(cran) > 0) {
    log_msg("正在安裝或更新套件（第一次約 3–10 分鐘，請勿關閉視窗）：", paste(cran, collapse = ", "))
    tryCatch(
      install.packages(cran, lib = .libPaths()[1]),
      error = function(e) stop("套件安裝失敗：", conditionMessage(e), call. = FALSE)
    )
  }
  # KIT 套件：先從 KIT release 下載；下載不到或裝不起來時，才用 install_github()
  if (nrow(github) > 0) {
    bundle <- read_bundle()
    if (!is.null(bundle)) {
      tryCatch(
        install_from_release(github, bundle),
        error = function(e) log_msg("從 KIT release 安裝失敗：", conditionMessage(e))
      )
      github <- github[github$pkg %in% needs_install(req)$pkg, , drop = FALSE]
      if (nrow(github) > 0) {
        log_msg("KIT release 沒有裝好 ", paste(github$pkg, collapse = ", "), "，改從 GitHub 原始碼安裝")
      }
    } else {
      log_msg("讀不到 KIT release 的清單，改從 GitHub 原始碼安裝")
    }
  }
  if (nrow(github) > 0) install_from_github(github)
  still <- needs_install(req)
  if (nrow(still) > 0) {
    stop(
      "這些套件還是不能用：",
      paste0(still$pkg, "（", still$why, "）", collapse = "、"),
      "。請確認電腦有連上網路後再執行一次 run.bat；",
      "還是不行時，請把這個資料夾裡的 log 檔寄給我們。",
      call. = FALSE
    )
  }
  invisible(NULL)
}

run_app <- function() {
  root <- get_project_root()
  setwd(root)
  if (!file.exists("DESCRIPTION") || !file.exists("app.R")) {
    stop("找不到 app.R 或 DESCRIPTION，請重新解壓縮 ZIP 檔。", call. = FALSE)
  }
  info <- read.dcf("DESCRIPTION", fields = c("Package", "Title"))[1, ]
  log_path <<- file.path(root, paste0(tolower(info[["Package"]]), "_log.txt"))
  cat("", file = log_path)
  log_msg(info[["Package"]], " 資料夾：", root)

  use_user_library()
  install_requirements(read_requirements("DESCRIPTION"))

  log_msg("啟動中，瀏覽器會自動開啟 ", info[["Package"]], "。")
  log_msg("使用期間請不要關閉這個黑色視窗；用完直接關閉視窗即可結束。")
  Sys.setenv(KIT_DEPLOY = "local")
  shiny::runApp(root, launch.browser = TRUE)
}

# 測試時只載入上面的函式（KIT_LAUNCHER_TEST=1），不啟動 app
if (!nzchar(Sys.getenv("KIT_LAUNCHER_TEST"))) {
  status <- tryCatch(
    {
      run_app()
      0L
    },
    error = function(e) {
      if (is.null(log_path)) log_path <<- file.path(getwd(), "kit_log.txt")
      log_msg("錯誤：", conditionMessage(e))
      1L
    }
  )
  quit(save = "no", status = status)
}
