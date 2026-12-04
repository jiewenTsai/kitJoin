# join_unique_right() must give exactly what dplyr gives
dplyr_step <- function(l, r, by, method) {
  getExportedValue("dplyr", method)(l, r, by = by, na_matches = "never", relationship = "many-to-many")
}

test_that("join_unique_right() matches dplyr for left, inner and full joins", {
  set.seed(1)
  for (method in c("left_join", "inner_join", "full_join")) {
    for (rep in 1:20) {
      nl <- sample(0:30, 1); nr <- sample(0:30, 1)
      l <- tibble::tibble(
        id = sample(c(1:25, NA), nl, replace = TRUE),
        g = sample(c("a", "b"), nl, replace = TRUE),
        x_t1 = haven::labelled(sample(1:3, nl, replace = TRUE), c(low = 1, high = 3), label = "x"),
        s_t1 = sample(c(letters, NA), nl, replace = TRUE)
      )
      rid <- sample(c(1:40), nr)
      r <- tibble::tibble(
        id = rid,
        g = sample(c("a", "b"), nr, replace = TRUE),
        x_t2 = haven::labelled(sample(1:3, nr, replace = TRUE), c(low = 1, high = 3), label = "x"),
        d_t2 = as.Date("2020-01-01") + seq_len(nr)
      )
      if (nr > 0 && rep %% 3 == 0) r$id[1] <- NA
      for (by in list("id", c("id", "g"))) {
        rr <- if (length(by) == 1) r[!duplicated(r$id), setdiff(names(r), "g")] else r[!duplicated(r[by]), ]
        ll <- if (length(by) == 1) l[setdiff(names(l), "g")] else l
        fast <- join_unique_right(ll, rr, by, method)
        expect_false(is.null(fast))
        expect_identical(fast, dplyr_step(ll, rr, by, method))
      }
    }
  }
})

test_that("join_unique_right() steps aside for duplicated right keys and right_join", {
  l <- tibble::tibble(id = 1:3, a = 1:3)
  r <- tibble::tibble(id = c(1, 1, 2), b = 1:3)
  expect_null(join_unique_right(l, r, "id", "left_join"))
  expect_null(join_unique_right(l, r[-1, ], "id", "right_join"))
})

test_that("join_waves() result is the same with the fast path and with dplyr only", {
  set.seed(2)
  dfs <- lapply(1:4, function(w) {
    n <- 50
    tibble::tibble(id = sample(1:70, n), score = haven::labelled(sample(0:2, n, TRUE), c(no = 0, yes = 2)),
                   txt = sample(letters, n, TRUE))
  })
  nm <- paste0("w", 1:4, ".sav"); labs <- paste0("t", 1:4)
  for (method in c("left_join", "inner_join", "full_join")) {
    fast <- join_waves(dfs, nm, labs, "id", method)
    slow <- testthat::with_mocked_bindings(
      join_waves(dfs, nm, labs, "id", method),
      join_unique_right = function(...) NULL
    )
    expect_identical(fast$result, slow$result)
    expect_identical(fast$audit, slow$audit)
  }
})
