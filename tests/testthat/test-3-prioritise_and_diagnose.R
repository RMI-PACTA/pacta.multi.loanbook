test_that("with known input, runs without error", {
  config <-
    list(
      directories = list(
        dir_input = file.path(test_tmpdir, "input"),
        dir_prepared_abcd = file.path(test_tmpdir, "output", "prepared_abcd"),
        dir_matched_loanbooks = file.path(test_tmpdir, "output", "matched_loanbooks"),
        dir_prioritized_loanbooks_and_diagnostics = file.path(test_tmpdir, "output", "prioritized_loanbooks_and_diagnostics")
      ),
      project_parameters = list(
        scenario_source = "weo_2022",
        scenario_select = "sds",
        region_select = "global",
        start_year = 2022L,
        time_frame = 5L,
        by_group = "group_id"
      ),
      sector_split = list(
        apply_sector_split = FALSE
      ),
      matching = list(
        manual_sector_classification = list(
          use_manual_sector_classification = FALSE
        )
      ),
      match_prioritize = list(
        priority =  NULL
      ),
      match_success_rate = list(
        plot_width = 12L,
        plot_height = 8L,
        plot_units = "in",
        plot_resolution = 300L
      )
    )

  matched_path <- file.path(test_tmpdir, "output/matched_loanbooks/matched_lbk_raw_loanbook_1.csv")
  manual_path <- file.path(test_tmpdir, "output/matched_loanbooks/matched_lbk_raw_loanbook_1_manual.csv")

  readr::read_csv(matched_path, show_col_types = FALSE) %>%
    dplyr::slice_max(order_by = score, by = id_loan) %>%
    dplyr::slice_head(by = id_loan) %>%
    readr::write_csv(manual_path, na = "")

  expect_no_error(suppressWarnings(prioritise_and_diagnose(config)))
})

test_that("informative error is thrown when no _manual matched files exist", {
  tmp_dir <- withr::local_tempdir()
  dir_abcd <- file.path(tmp_dir, "prepared_abcd")
  dir_matched <- file.path(tmp_dir, "matched_loanbooks")
  dir_prio <- file.path(tmp_dir, "prioritized_loanbooks_and_diagnostics")

  dir.create(dir_abcd, recursive = TRUE)
  file.create(file.path(dir_abcd, "abcd_final.csv"))
  dir.create(dir_matched, recursive = TRUE)

  config <- list(
    directories = list(
      dir_input = file.path(test_tmpdir, "input"),
      dir_prepared_abcd = dir_abcd,
      dir_matched_loanbooks = dir_matched,
      dir_prioritized_loanbooks_and_diagnostics = dir_prio
    ),
    project_parameters = list(
      scenario_source = "weo_2022",
      scenario_select = "sds",
      region_select = "global",
      start_year = 2022L,
      time_frame = 5L,
      by_group = "group_id"
    ),
    sector_split = list(
      apply_sector_split = FALSE
    ),
    matching = list(
      manual_sector_classification = list(
        use_manual_sector_classification = FALSE
      )
    ),
    match_prioritize = list(
      priority = NULL
    ),
    match_success_rate = list(
      plot_width = 12L,
      plot_height = 8L,
      plot_units = "in",
      plot_resolution = 300L
    )
  )

  err <- expect_error(
    prioritise_and_diagnose(config),
    regexp = paste0(
      "(?s)No manually matched loan book CSVs matching the pattern.*",
      "`\\^matched_lbk_\\.\\*_manual\\[\\.\\]csv\\$`.*",
      "Have you inspected.*_manual.*match_loanbooks\\(\\).*",
      "cookbook_running_the_analysis\\.html#matching-process"
    ),
    perl = TRUE
  )
  msg <- conditionMessage(err)
  expect_false(grepl("{.code", msg, fixed = TRUE))
  expect_false(grepl("{.fn", msg, fixed = TRUE))
  expect_false(grepl("{.url", msg, fixed = TRUE))
})
