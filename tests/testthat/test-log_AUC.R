test_that("Correction works", {
  test_dat <- tibble(
    delay = c(0, 1 / 7, 1, 2, 4, 26, 52),
    indiff = c(100, 95, 75, 50, 20, 5, 1)
  )

  corr <- 1

  log_delays <- prep_log_AUC(
    dat = test_dat,
    x_axis = "delay",
    log_base = 10,
    dec_offset = TRUE,
    type = "corr",
    correction = corr
  ) %>%
    pull(log_delay)

  expect_equal(log_delays[1], 0)
  expect_equal(log_delays[2], log((1 / 7) + corr, base = 10))
})


test_that("Shift and adjust works", {
  test_dat <- tibble(
    delay = c(0, 1 / 7, 1, 2, 4, 26, 52),
    indiff = c(100, 95, 75, 50, 20, 5, 1)
  )

  base <- 10

  log_delays <- prep_log_AUC(
    dat = test_dat,
    x_axis = "delay",
    log_base = base,
    dec_offset = TRUE,
    type = "adjust"
  ) %>%
    pull(log_delay)

  expect_equal(log_delays[1], 0)

  adjustment_correction <- test_dat %>%
    filter(delay != 0) %>%
    pull(delay) %>%
    log(base = base) %>%
    diff() %>%
    mean()

  expect_equal(
    log_delays[2],
    log(1 / 7, base = base) +
      adjustment_correction +
      abs(log(1 / 7, base = base))
  )
})

test_that("Adjust and Shift are the same", {
  test_dat <- tibble::tibble(
    delay = c(0, 1 / 7, 1, 2, 4, 26, 52),
    indiff = c(100, 95, 75, 50, 20, 5, 1)
  )

  base <- 10

  adjust_delays <- prep_log_AUC(
    dat = test_dat,
    x_axis = "delay",
    log_base = base,
    dec_offset = TRUE,
    type = "adjust"
  ) %>%
    pull(log_delay)

  shift_delays <- prep_log_AUC(
    dat = test_dat,
    x_axis = "delay",
    log_base = base,
    dec_offset = TRUE,
    type = "shift"
  ) %>%
    pull(log_delay)

  expect_equal(adjust_delays, shift_delays)
})

test_that("IHS with no theta works", {
  test_dat <- tibble(
    delay = c(0, 1 / 7, 1, 2, 4, 26, 52),
    indiff = c(100, 95, 75, 50, 20, 5, 1)
  )

  base <- 10

  log_delays <- prep_log_AUC(
    dat = test_dat,
    x_axis = "delay",
    log_base = base,
    dec_offset = TRUE,
    type = "IHS"
  ) %>%
    pull(log_delay)

  expect_equal(log_delays[1], 0)

  expect_equal(
    log_delays[2],
    asinh(1 / 7)
  )
})

test_that("IHS with theta equals 1 works", {
  test_dat <- tibble(
    delay = c(0, 1 / 7, 1, 2, 4, 26, 52),
    indiff = c(100, 95, 75, 50, 20, 5, 1)
  )

  base <- 10

  log_delays <- prep_log_AUC(
    dat = test_dat,
    x_axis = "delay",
    log_base = base,
    dec_offset = TRUE,
    type = "IHS",
    ihs_theta = 1
  ) %>%
    pull(log_delay)

  expect_equal(log_delays[1], 0)

  expect_equal(
    log_delays[2],
    asinh(1 / 7)
  )
})

test_that("IHS with theta equals 2 works", {
  test_dat <- tibble(
    delay = c(0, 1 / 7, 1, 2, 4, 26, 52),
    indiff = c(100, 95, 75, 50, 20, 5, 1)
  )

  base <- 10

  log_delays <- prep_log_AUC(
    dat = test_dat,
    x_axis = "delay",
    log_base = base,
    dec_offset = TRUE,
    type = "IHS",
    ihs_theta = 2
  ) %>%
    pull(log_delay)

  expect_equal(log_delays[1], 0)

  expect_equal(
    log_delays[2],
    log(2 * 1 / 7 + sqrt(2^2 * (1 / 7)^2 + 1))
  )
})

test_that("log AUC does not depend on row order", {
  sorted_dat <- tibble(
    delay = c(1 / 7, 1, 2, 4, 26, 52),
    indiff = c(95, 75, 50, 20, 5, 1)
  )

  shuffled_dat <- sorted_dat[c(4, 1, 6, 2, 5, 3), ]

  sorted_auc <- AUC(
    sorted_dat,
    indiff = "indiff",
    x_axis = "delay",
    amount = 100,
    type = "log"
  ) |>
    pull(AUC)

  shuffled_auc <- AUC(
    shuffled_dat,
    indiff = "indiff",
    x_axis = "delay",
    amount = 100,
    type = "log"
  ) |>
    pull(AUC)

  expect_equal(shuffled_auc, sorted_auc)
})

test_that("prep_log_AUC gives the same log values for any row order", {
  sorted_dat <- tibble(delay = c(0, 1 / 7, 1, 2, 4, 26, 52))
  shuffled_dat <- sorted_dat[c(5, 1, 2, 7, 3, 4, 6), ]

  sorted_logs <- prep_log_AUC(sorted_dat, x_axis = "delay", type = "adjust")
  shuffled_logs <- prep_log_AUC(shuffled_dat, x_axis = "delay", type = "adjust")

  # A zero delay must map to a log value of 0
  expect_equal(
    shuffled_logs |> filter(delay == 0) |> pull(log_delay),
    0
  )

  # Every delay gets the same log value regardless of input order
  expect_equal(
    shuffled_logs |> arrange(delay),
    sorted_logs |> arrange(delay)
  )
})
