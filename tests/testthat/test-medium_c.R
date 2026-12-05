# 大學生可用性測試（中等難度 C）：kits 作答檔、長/寬格式轉換、檔案格式轉換的說明與提醒

# 三波 SAV（emo_w1、emo_w2、emo_w3）：id、sex、age_m、emo1–emo8（1–5 分）；
# 8888 不適用、9999 未填答只寫在數值標籤
mc_waves <- function(dir, n = 10) {
  labs <- c("從不" = 1, "很少" = 2, "有時" = 3, "常常" = 4, "總是" = 5, "不適用" = 8888, "未填答" = 9999)
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = sprintf("K%03d", seq_len(n)),
      sex = haven::labelled(rep(1:2, length.out = n), c("男" = 1, "女" = 2)),
      age_m = 30 + 12 * (w - 1) + seq_len(n) %% 3
    )
    for (k in 1:8) {
      v <- ((seq_len(n) + k + w) %% 5) + 1
      if (k == 1) v[2] <- 9999
      if (k == 2) v[3] <- 8888
      df[[paste0("emo", k)]] <- haven::labelled(v, labs)
    }
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

mc_upload <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

mc_text <- function(x) {
  if (is.null(x)) return("")
  if (is.list(x) && !is.null(x$html)) x <- x$html
  trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", as.vector(unclass(as.character(x))))))
}

# 1 ---------------------------------------------------------------------------
test_that("1 世代：表下面與還沒填的訊息都說明世代是什麼", {
  expect_equal(KITS_COHORT_HELP, "世代：同一批出生、一起追蹤的孩子。只有一批就填一個名字，例如 S1。")
  html <- as.character(mod_kitsdata_ui("kitsdata"))
  expect_match(html, KITS_COHORT_HELP, fixed = TRUE)

  dfs <- list(tibble::tibble(id = 1:2, q1 = 1:2), tibble::tibble(id = 1:2, q1 = 1:2))
  cells <- list(cohort = c("", ""), wave_m = c("1", "2"), subj_id = c("id", "id"))
  p <- kits_step1_spec(dfs, c("emo_w1.sav", "emo_w2.sav"), cells)$problems
  expect_true(any(grepl("同一批出生、一起追蹤的孩子", p, fixed = TRUE)))
  expect_true(any(grepl("例如 S1", p, fixed = TRUE)))
  expect_false(any(grepl("M03", p, fixed = TRUE)))

  spec_p <- kits_spec_problems(dfs[1], "emo_w1.sav", list(
    cohort = list(list(type = "text", value = "")), items = tibble::tibble(column = "q1"),
    map = list(subj_id = "id")
  ))
  expect_match(spec_p[1], "同一批出生", fixed = TRUE)
})

test_that("1 世代：格子的提示字是例如 S1", {
  dir <- withr::local_tempdir()
  paths <- mc_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mc_upload(paths), tabs = "kitsdata")
    html <- as.character(output[["kitsdata-files_table"]]$html)
    expect_match(html, "例如 S1", fixed = TRUE)
    expect_no_match(html, "例如 M03", fixed = TRUE)
  })
})

# 2 ---------------------------------------------------------------------------
test_that("2 從檔名猜到 1、2、3 時，單位預設波次序號", {
  dfs <- list(tibble::tibble(id = 1), tibble::tibble(id = 1), tibble::tibble(id = 1))
  g <- kits_step1_guess(dfs, c("emo_w1.sav", "emo_w2.sav", "emo_w3.sav"))
  expect_equal(g$wave_m, c("1", "2", "3"))
  expect_equal(kits_guess_wave_unit(g, dfs), "index")
  # 月齡（KIT 檔名）不是 1..k：照原本的預設（月）
  g2 <- kits_step1_guess(dfs, c("kit_M03_M12.csv", "kit_M03_M24.csv", "kit_M03_M36.csv"))
  expect_null(kits_guess_wave_unit(g2, dfs))
  # 時間點是檔案裡的直欄：不猜
  dfs3 <- list(tibble::tibble(wave = 1), tibble::tibble(wave = 2))
  expect_null(kits_guess_wave_unit(list(wave_m = c("wave", "wave")), dfs3))
  # 只有一個檔案、或沒猜到：不猜
  expect_null(kits_guess_wave_unit(list(wave_m = "1"), dfs[1]))
  expect_null(kits_guess_wave_unit(list(wave_m = c("1", "")), dfs[1:2]))
  expect_null(kits_guess_wave_unit(list(wave_m = c("1", "3")), dfs[1:2]))
})

test_that("2 三個 emo_w 檔：第 1 步收起來的一行寫波次序號，不寫月", {
  dir <- withr::local_tempdir()
  paths <- mc_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mc_upload(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_click(session, "ok1")
    head1 <- kd_out(output, "head1")
    expect_match(head1, "1、2、3（波次序號）", fixed = TRUE)
    expect_no_match(head1, "（月）", fixed = TRUE)
  })
})

# 3 ---------------------------------------------------------------------------
test_that("3 頁首一句說清楚 kitsUI 與 kits", {
  txt <- mc_text(mod_kitsdata_ui("kitsdata"))
  expect_match(txt, "kitsUI 是估題目參數的網頁工具（在自己電腦上用 kitsUI::run_kitsui() 開），kits 是它背後的 R 套件。",
               fixed = TRUE)
})

# 4 ---------------------------------------------------------------------------
test_that("4 轉換完的列次編號：舉一個例子，不講 {cohort}_{subj_id}_{wave_m}", {
  files <- list(list(persons = tibble::tibble(visit_id = c(NA, "S1_K001_1"))))
  rule <- list(parts = c("cohort", "subj_id", "wave_m"), note = "old")
  note <- kits_visit_example_note(files, rule)
  expect_equal(note, "作答檔裡的列次編號（visit_id）會長這樣：S1_K001_1（世代_孩子編號_時間點）。")
  # 直接用 visit_id 直欄：沿用原本的一句
  expect_equal(kits_visit_example_note(files, list(parts = NULL, note = "visit_id 直接用 v 直欄。")),
               "visit_id 直接用 v 直欄。")
})

# 5 ---------------------------------------------------------------------------
test_that("5 「不用改」「它們是真的分數」之後是提醒（i），不是綠色的沒問題", {
  dir <- withr::local_tempdir()
  paths <- mc_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mc_upload(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    expect_equal(kd_check_state(output, "8888"), "todo")
    kd_click(session, "ack_shift")
    kd_click(session, "ack_codes")
    checks <- kd_out(output, "checks")
    expect_equal(kd_check_state(output, "你選了不改"), "note")
    expect_equal(kd_check_state(output, "你選了照原樣"), "note")
    expect_match(checks, "沒有 0 分的題估不出來", fixed = TRUE)
    expect_match(checks, "你選了照原樣：", fixed = TRUE)
    expect_no_match(checks, "（你選的）", fixed = TRUE)
    expect_no_match(checks, "自由校準", fixed = TRUE)
    kd_click(session, "ack_dom")
    kd_click(session, "run")
    status <- kd_out(output, "status")
    expect_match(status, "完成")
    expect_no_match(status, "自由校準", fixed = TRUE)
    expect_match(status, "沒有 0 分的題估不出來", fixed = TRUE)
    # 4：完成時的列次編號是例子
    expect_match(status, "列次編號（visit_id）會長這樣：S1_K001_1", fixed = TRUE)
    expect_no_match(status, "{cohort}", fixed = TRUE)
    expect_no_match(status, "如果之前做的作答檔", fixed = TRUE)
  })
})

# 6 ---------------------------------------------------------------------------
test_that("6 名稱切段：例子是直欄名稱（item、wave），預設也是", {
  info <- pivot_name_split(c("emo1_w1", "emo2_w1", "emo1_w2"), "_")
  expect_equal(pivot_part_default_names(info$digit, info$parts), c("item", "wave"))
  # 沒有像波次的段：照舊
  info2 <- pivot_name_split(c("lan_a", "lan_b"), "_")
  expect_equal(pivot_part_default_names(info2$digit, info2$parts), c("name1", "name2"))
  expect_equal(pivot_part_default_names(c(FALSE, TRUE)), c("name", "number"))

  df <- tibble::tibble(id = 1:2, emo1_w1 = 1:2, emo2_w1 = 2:3, emo1_w2 = 3:4, emo2_w2 = 4:5)
  shiny::testServer(mod_pivot_longer_server, args = list(data = shiny::reactive(df)), {
    session$setInputs(cols_mode = "include", cols = c("emo1_w1", "emo2_w1", "emo1_w2", "emo2_w2"),
                      name_split = "_")
    html <- mc_text(output$names_parts)
    expect_match(html, "第 1 段（像 emo1）放到哪一個直欄？填直欄名稱，例如 item、wave", fixed = TRUE)
    expect_no_match(html, "（例如 emo1）", fixed = TRUE)
    expect_equal(session$returned()$names_to, c("item", "wave"))
  })
})

# 7、11 ------------------------------------------------------------------------
test_that("7 寬轉長後，留下來的直欄還有各波一個直欄時提醒；11 完成時提到直向波次疊加", {
  expect_null(reshape_kept_wave_note(c("id", "sex", "age_m")))
  expect_null(reshape_kept_wave_note(c("id", "sex_w1")))
  note <- reshape_kept_wave_note(c("id", "sex_w1", "age_m_w1", "sex_w2", "age_m_w2", "sex_w3", "age_m_w3"))
  expect_match(note, "留下來的直欄裡有 6 直欄還是各波一個直欄", fixed = TRUE)
  expect_match(note, "直向波次疊加", fixed = TRUE)

  wide <- tibble::tibble(id = 1:2, sex_w1 = 1:2, sex_w2 = 1:2, emo1_w1 = 1:2, emo1_w2 = 2:3)
  out <- reshape_longer(wide, list(cols = c("emo1_w1", "emo1_w2")))
  expect_true(any(grepl("sex_w1", out$warnings, fixed = TRUE)))
  expect_true(any(grepl("請用「直向波次疊加」", out$summary, fixed = TRUE)))
  out2 <- reshape_longer(wide, list(cols = c("sex_w1", "sex_w2", "emo1_w1", "emo1_w2")))
  expect_false(any(grepl("各波一個直欄", out2$warnings, fixed = TRUE)))
})

# 8 ---------------------------------------------------------------------------
test_that("8 不像長資料的長轉寬：先講一句白話（方向可能選錯了）", {
  df <- tibble::tibble(id = c("K1", "K2", "K3", "K4"), sex = c(1, 2, 1, 2), age_m = c(30, 30, 31, 31),
                       emo1 = c(1, 2, 3, 4))
  out <- reshape_wider(df, wider_args(names_from = "sex", values_from = "id"))
  w <- out$warnings[grepl("不只一個值", out$warnings)]
  expect_length(w, 1)
  expect_match(w, "^選的組合看起來不像長資料：")
  expect_match(w, "方向可能選錯了", fixed = TRUE)
})

# 9、10 -----------------------------------------------------------------------
test_that("9 遺漏值代碼只算選的檔案；10 寬轉長時辨認同一個橫列的直欄是留下來的直欄", {
  dir <- withr::local_tempdir()
  paths <- mc_waves(dir)
  one <- haven::read_sav(paths[1])
  n_one <- reshape_code_cells(one)
  expect_equal(n_one, 2)
  expect_equal(reshape_code_cells(NULL), 0L)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mc_upload(paths), tabs = "reshape")
    session$setInputs(`reshape-file` = "f1", `reshape-direction` = "longer")
    note <- mc_text(output[["reshape-source_note"]])
    expect_match(note, "2 格", fixed = TRUE)
    expect_no_match(note, "6 格", fixed = TRUE)

    session$setInputs(`reshape-longer-cols_mode` = "include",
                      `reshape-longer-cols` = paste0("emo", 1:8))
    count <- mc_text(output[["reshape-longer-cols_count"]])
    expect_match(count, "會轉 8 直欄", fixed = TRUE)
    expect_match(count, "保留 3 直欄", fixed = TRUE)
    id_txt <- mc_text(output[["reshape-longer_id_note"]])
    expect_match(id_txt, "辨認同一個橫列的直欄是留下來的 3 直欄：id、sex、age_m", fixed = TRUE)
    expect_no_match(id_txt, "emo1", fixed = TRUE)
    # 長轉寬的那一行在寬轉長時不列
    expect_null(output[["reshape-id_note"]])
  })
})

# 12 --------------------------------------------------------------------------
test_that("12 變項檔：先一句可以不理，細節收起來", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "a.csv")
  readr::write_csv(tibble::tibble(id = 1:2, sex = 1:2), csv)
  sav <- write_labelled_sav(file.path(dir, "b.sav"))
  shiny::testServer(mod_convert_server, {
    session$setInputs(file = upload_files(csv), target = "sav")
    html <- as.character(output$dict_ui$html)
    txt <- mc_text(output$dict_ui)
    expect_match(txt, "變項檔可以不理；有 _variables.csv 就一起上傳", fixed = TRUE)
    lead_at <- regexpr("變項檔可以不理", txt, fixed = TRUE)
    expect_true(lead_at < regexpr("na_range", txt, fixed = TRUE))
    # na_range、[1] 男 這些細節在 <details> 裡
    details <- regmatches(html, regexpr("(?s)<details.*</details>", html, perl = TRUE))
    expect_match(details, "na_range", fixed = TRUE)
    expect_match(details, "[1] 男", fixed = TRUE)

    session$setInputs(file = upload_files(sav), target = "csv")
    html <- as.character(output$target_ui$html)
    expect_match(mc_text(output$target_ui), "可以不理", fixed = TRUE)
    details <- regmatches(html, regexpr("(?s)<details.*</details>", html, perl = TRUE))
    expect_match(details, "generate_dictionary()", fixed = TRUE)
  })
})
