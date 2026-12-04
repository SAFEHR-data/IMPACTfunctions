# Tests for proccess_pca_data() on made-up flowsheet rows shaped like the
# output of fetch_pca_data(). Each admission has hourly readings over 10 hours
# within one nursing shift (08:00-17:00).

# Build fetch_pca_data()-style rows for one flowsheet row id.
pca_rows <- function(csn, epic_id, values, start = as.POSIXct("2024-01-01 08:00:00", tz = "UTC")) {
  lookup <- dictionary_flowsheet_pca %>%
    filter(flowsheet_row_epic_id == epic_id) %>%
    slice(1) %>%
    mutate(multiplier = as.numeric(stringr::str_extract(concentration, "[0-9,.]+")),
           multiplier = if_else(stringr::str_detect(concentration, "mcg"), multiplier / 1000, multiplier))
  times <- start + lubridate::hours(seq_along(values) - 1)
  tibble::tibble(admission_csn = csn,
                 flowsheet_row_epic_id = epic_id,
                 first_documented_date = times,
                 recorded_date = times,
                 value = values) %>%
    left_join(lookup, by = "flowsheet_row_epic_id")
}

pca_total <- function(result, csn, delivery_type = "PCA") {
  result %>%
    filter(admission_csn == csn, delivery == delivery_type) %>%
    pull(binned_value) %>%
    sum(na.rm = TRUE)
}

run_pca <- function(df) {
  suppressMessages(proccess_pca_data(df, verbose = FALSE))
}

doses <- 1:10

test_that("dose counts are multiplied by the fitted bolus size (#107)", {
  df <- bind_rows(
    # morphine 1 mg/ml, 2 mg bolus
    pca_rows(1, 3040104590, doses),
    pca_rows(1, 3040104592, doses * 2)
  )
  expect_equal(pca_total(run_pca(df), 1), 20)
})

test_that("fentanyl and oxycodone bolus sizes are fitted in mg (#108)", {
  df <- bind_rows(
    # fentanyl 20 mcg/ml, 20 mcg bolus; mg_given is charted in mcg
    pca_rows(2, 3040104546, doses),
    pca_rows(2, 3040104548, doses * 20),
    # oxycodone 10 mg/ml, 1.5 mg bolus
    pca_rows(3, 30415240, doses),
    pca_rows(3, 30415242, doses * 1.5)
  )
  result <- run_pca(df)
  expect_equal(pca_total(result, 2), 0.2)
  expect_equal(pca_total(result, 3), 15)
})

test_that("bolus size is fitted against volume when there is no mg row (#109)", {
  df <- bind_rows(
    # morphine 1 mg/ml: 2 mL per 2 mg dose
    pca_rows(4, 3040104590, doses),
    pca_rows(4, 3040104593, doses * 2)
  )
  expect_no_warning(result <- run_pca(df))
  expect_equal(pca_total(result, 4), 20)
})

test_that("dose counts with nothing to fit against warn instead of defaulting (#109)", {
  df <- bind_rows(
    pca_rows(5, 3040104590, doses),
    pca_rows(6, 3040104590, doses),
    pca_rows(6, 3040104592, doses * 2)
  )
  expect_message(result <- proccess_pca_data(df, verbose = FALSE),
                 "No PCA bolus size could be fitted")
  expect_equal(pca_total(result, 5), 0)
  expect_equal(pca_total(result, 6), 20)
})

test_that("custom bolus_candidates are used and validated", {
  df <- bind_rows(
    pca_rows(7, 3040104590, doses),
    pca_rows(7, 3040104592, doses * 3)
  )
  custom <- tibble::tibble(simple_generic_name = "morphine sulfate",
                           mg_per_dose_candidate = c(1, 3))
  result <- suppressMessages(proccess_pca_data(df, verbose = FALSE, bolus_candidates = custom))
  expect_equal(pca_total(result, 7), 30)
  expect_error(suppressMessages(proccess_pca_data(df, verbose = FALSE,
                                                   bolus_candidates = tibble::tibble(x = 1))),
               "bolus_candidates")
})

test_that("NCA rows are hourly amounts returned with delivery = 'NCA' (#110)", {
  df <- bind_rows(
    pca_rows(8, 3040104590, doses),
    pca_rows(8, 3040104592, doses * 2),
    # fentanyl NCA, 20 mcg each hour
    pca_rows(8, 4081220005, rep(20, 10)),
    # oxycodone NCA (older "dose_given_nca" label), 1 mg each hour
    pca_rows(8, 4081220009, rep(1, 10))
  )
  result <- run_pca(df)
  expect_setequal(unique(result$delivery), c("PCA", "NCA"))
  expect_equal(pca_total(result, 8, "PCA"), 20)
  nca <- result %>% filter(delivery == "NCA")
  expect_equal(sum(nca$binned_value[nca$simple_generic_name == "fentanyl"]), 0.2)
  expect_equal(sum(nca$binned_value[nca$simple_generic_name == "oxycodone hydrochloride"]), 10)
  expect_false(any(is.na(nca$binned_value_ome)))
  # Running total is the cumulative sum of the hourly amounts
  fent <- nca %>% filter(simple_generic_name == "fentanyl") %>% arrange(recorded_date)
  expect_equal(fent$cumulative_sum, cumsum(rep(0.02, 10)))
})

test_that("admissions with only NCA rows are processed (#110)", {
  result <- run_pca(pca_rows(9, 4081220005, rep(20, 10)))
  expect_equal(unique(result$delivery), "NCA")
  expect_equal(pca_total(result, 9, "NCA"), 0.2)
})
