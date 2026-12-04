test_that("plot_reason_proportion_differences() plots proportion_a - proportion_b", {
  # 2020: R1 in 2/4 of `a` and 1/4 of `b`; 2021 only exists in `a`
  a <- tibble::tibble(`Record ID` = 1:5,
                      publication_year = c(2020, 2020, 2020, 2020, 2021),
                      Reason = c("R1;", "R1;R2;", "R2;", "R3;", "R1;"))
  b <- tibble::tibble(`Record ID` = 1:4,
                      publication_year = 2020,
                      Reason = c("R1;", "R3;", "R3;", "R3;"))

  p <- plot_reason_proportion_differences(a, b, reasons_list = c("R1", "R2"),
                                          labels = c("A", "B"), year_col = "publication_year")

  expect_s3_class(p, "ggplot")
  data <- dplyr::arrange(p$data, Reason)
  expect_equal(data$year, c(2020, 2020))
  expect_equal(data$Reason, c("R1", "R2"))
  expect_equal(data$difference, c(2 / 4 - 1 / 4, 2 / 4 - 0))
  expect_equal(p$labels$y, "Proportion difference (A - B)")
})

test_that("plot_reason_proportions_forest() shows each dataset's proportion over the period", {
  # A: R1 in 3 of 6 papers, R2 in 1; B: R1 in 1 of 6, R2 in none. The mean of
  # the yearly proportions of R2 in A would be (1/4 + 0) / 2 = 1/8, not 1/6
  a <- tibble::tibble(`Record ID` = 1:6,
                      publication_year = c(2020, 2020, 2020, 2020, 2021, 2021),
                      Reason = c("R1;", "R1;R2;", "R3;", "R3;", "R1;", "R3;"))
  b <- tibble::tibble(`Record ID` = 1:6,
                      publication_year = c(2020, 2020, 2020, 2020, 2021, 2021),
                      Reason = c("R1;", "R3;", "R3;", "R3;", "R3;", "R3;"))

  p <- plot_reason_proportions_forest(a, b, reasons_list = c("R1", "R2"),
                                      labels = c("A", "B"), year_col = "publication_year")

  expect_s3_class(p, "ggplot")
  data <- dplyr::arrange(p$data, Reason, group)
  expect_equal(data$Reason, c("R1", "R1", "R2", "R2"))
  expect_equal(as.character(data$group), c("A", "B", "A", "B"))
  expect_equal(data$papers, c(3, 1, 1, 0))
  expect_equal(data$total, c(6, 6, 6, 6))
  expect_equal(data$proportion, c(3, 1, 1, 0) / 6)
  # Exact binomial intervals
  expect_equal(data$lower, c(stats::qbeta(0.025, c(3, 1, 1), c(4, 6, 6)), 0))
  expect_equal(data$upper, stats::qbeta(0.975, c(4, 2, 2, 1), c(3, 5, 5, 6)))
  # Reasons sorted by their proportion in A (R2 < R1), with A just above B
  expect_equal(data$y, c(2.15, 1.85, 1.15, 0.85))
  expect_match(p$labels$x, "95% CI")

  # Year limits: only 2021 is left
  limited <- plot_reason_proportions_forest(a, b, "R1", labels = c("A", "B"),
                                            year_limits = c(2021, 2021), year_col = "publication_year")
  expect_equal(limited$data$proportion, c(1 / 2, 0))
})

test_that("plot_all_scenarios() combines the scenarios when ncol is given", {
  dat <- tibble::tibble(
    scenario = rep(c("S1", "S2", "S3"), times = c(3, 3, 2)),
    Country = c("United Kingdom", "A", "B", "United Kingdom", "A", "B", "A", "B"),
    ai_retraction_rate_per_100k = c(2, 1, 3, 1, 3, 2, 5, 4),
    ai_retractions = c(4, 2, 6, 2, 6, 4, 10, 8),
    total_papers = 2e5
  )

  p <- plot_all_scenarios(dat, ncol = 2)
  expect_s3_class(p, "ggplot")
  expect_null(p$labels$title)
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_equal(nrow(layout), 3)
  expect_equal(max(layout$COL), 2)
  # Countries are ordered by value within each scenario
  s2 <- dplyr::arrange(dplyr::filter(p$data, scenario == "S2"), Country)
  expect_equal(as.character(s2$label), paste0("  ", c("United Kingdom", "B", "A")))

  fig <- plot_all_scenarios(dat, ncol = 2, interactive = TRUE)
  expect_s3_class(fig, "plotly")
  titles <- vapply(plotly::plotly_build(fig)$x$layout$annotations,
                   function(a) a$text, character(1))
  expect_true(all(c("S1", "S2", "S3") %in% titles))

  # Without ncol, one plot per scenario as before
  expect_length(plot_all_scenarios(dat), 3)
  expect_equal(plot_scenario(dat, "S1")$labels$title, "S1")
})

test_that("ggplotly_free_space() sizes the panel rows like space = 'free_y'", {
  # 6 reasons in "Post" and 2 in "Pre"
  data <- tibble::tibble(
    flag = c(paste0("r", 1:6), "r1", "r2"),
    period = rep(c("Post", "Pre"), times = c(6, 2)),
    proportion = seq(0.1, 0.8, by = 0.1),
    group = "A"
  )
  p <- ggplot2::ggplot(data, ggplot2::aes(proportion, flag)) +
    ggplot2::geom_point() +
    ggplot2::facet_grid(period ~ ., scales = "free_y", space = "free_y")

  layout <- ggplotly_free_space(p)$x$layout

  top <- diff(layout$yaxis$domain)
  bottom <- diff(layout$yaxis2$domain)
  # A discrete y range spans the categories (n - 1) plus 0.6 on each side
  expect_equal(top / bottom, (6 + 0.2) / (2 + 0.2))
  # The strip boxes follow the panels
  expect_equal(c(layout$shapes[[2]]$y0, layout$shapes[[2]]$y1),
               layout$yaxis2$domain)
})

test_that("plot_reason_proportions_across_groups_by_year() summarises across publishers or countries", {
  proportions <- tibble::tibble(
    Publisher = rep(c("P1", "P2", "P3"), each = 2),
    year = rep(c(2020, 2021), times = 3),
    Reason = "R1",
    proportion = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6)
  )

  p <- plot_reason_proportions_across_groups_by_year(proportions)

  expect_s3_class(p, "ggplot")
  data <- dplyr::arrange(p$data, year)
  expect_equal(data$mean_proportion, c(0.3, 0.4))
  expect_equal(data$q25, c(0.2, 0.3))
  expect_equal(data$q75, c(0.4, 0.5))
  expect_equal(data$n_groups, c(3, 3))
  expect_match(p$labels$title, "across\\s+publishers$")

  by_country <- dplyr::rename(proportions, Country = Publisher)
  expect_match(plot_reason_proportions_across_groups_by_year(by_country)$labels$title,
               "across\\s+countries$")
  expect_error(plot_reason_proportions_across_groups_by_year(proportions[-1]),
               "Publisher` or `Country")
})

test_that("plot_reason_proportions_across_groups_by_year() gives each band its line's legend entry", {
  proportions <- tibble::tibble(
    Publisher = rep(c("P1", "P2"), each = 4),
    year = rep(c(2020, 2020, 2021, 2021), times = 2),
    Reason = rep(c("R1", "R2"), times = 4),
    proportion = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8)
  )

  widget <- plot_reason_proportions_across_groups_by_year(proportions, interactive = TRUE)

  traces <- widget$x$data
  names <- vapply(traces, function(t) t$name, character(1))
  in_legend <- vapply(traces, function(t) !isFALSE(t$showlegend), logical(1))
  expect_setequal(names, c("R1", "R2"))
  expect_equal(sort(names[in_legend]), c("R1", "R2"))
  expect_equal(vapply(traces, function(t) t$legendgroup, character(1)), names)
})

test_that("plot_number_of_total_retractions_per_year() counts distinct papers per year", {
  # Paper 1 has two countries, so it has two rows; paper 4 has no year
  data <- tibble::tibble(
    `Record ID` = c(1, 1, 2, 3, 4, 5),
    Country = c("A", "B", "A", "A", "A", "B"),
    retraction_year = c(2019, 2019, 2019, 2020, NA, 2021),
    publication_year = c(2018, 2018, 2018, 2018, 2020, 2020)
  )

  p <- plot_number_of_total_retractions_per_year(data, year_col = "retraction_year")
  expect_s3_class(p, "ggplot")
  expect_equal(p$data$year, c(2019, 2020, 2021))
  expect_equal(p$data$retractions, c(2, 1, 1))
  expect_equal(p$labels$x, "Retraction year")

  limited <- plot_number_of_total_retractions_per_year(data, year_limits = c(2020, 2021), year_col = "retraction_year")
  expect_equal(limited$data$year, c(2020, 2021))

  by_publication <- plot_number_of_total_retractions_per_year(data, year_col = "publication_year")
  expect_equal(by_publication$data$retractions, c(3, 2))
  expect_equal(by_publication$labels$x, "Publication year")
})

test_that("plot_number_of_distinct_reasons_per_year() counts each reason once per year", {
  # 2019: R1, R2 (R1 cited twice, paper 1 has two country rows); 2020: R1, R2, R3
  data <- tibble::tibble(
    `Record ID` = c(1, 1, 2, 3, 4),
    Country = c("A", "B", "A", "A", "B"),
    publication_year = c(2019, 2019, 2019, 2020, 2020),
    Reason = c("R1;R2;", "R1;R2;", "R1;", "R1;R2;", "R3;")
  )

  p <- plot_number_of_distinct_reasons_per_year(data, year_col = "publication_year")
  expect_s3_class(p, "ggplot")
  expect_equal(p$data$year, c(2019, 2020))
  expect_equal(p$data$reasons, c(2, 3))

  expect_equal(plot_number_of_distinct_reasons_per_year(data, year_limits = c(2020, 2020), year_col = "publication_year")$data$reasons, 3)
  expect_equal(plot_number_of_distinct_reasons_per_year(data, exclude_reasons = "R1", year_col = "publication_year")$data$reasons, c(1, 2))
})

test_that("plot_first_year_occurrence_per_reason() finds each reason's first year", {
  # R1 cited in 1975, 1990 and 2000; R2 in 1990 (twice); R3 in 2000 and 2010
  data <- tibble::tibble(
    `Record ID` = 1:5,
    publication_year = c(1975, 1990, 1990, 2000, 2010),
    Reason = c("R1;", "R2;", "R1;R2;", "R3;R1;", "R3;")
  )

  p <- plot_first_year_occurrence_per_reason(data, year_col = "publication_year")
  expect_s3_class(p, "ggplot")
  data_shown <- dplyr::arrange(p$data, first_year)
  expect_equal(as.character(data_shown$Reason), c("R1", "R2", "R3"))
  expect_equal(data_shown$first_year, c(1975, 1990, 2000))
  expect_equal(data_shown$n, c(1, 2, 1))
  expect_equal(data_shown$last_year, c(2000, 1990, 2010))
  expect_equal(data_shown$last_n, c(1, 2, 1))
  expect_equal(data_shown$line_end, data_shown$last_year)
  expect_length(p$layers, 3)
  # Oldest reason at the top of the y axis
  expect_equal(levels(p$data$Reason), c("R3", "R2", "R1"))

  # The first year is computed on all the data, not only within the limits
  limited <- plot_first_year_occurrence_per_reason(data, year_limits = c(1980, 2005), year_col = "publication_year")
  expect_equal(as.character(dplyr::arrange(limited$data, first_year)$Reason),
               c("R2", "R3"))
  # R3 is last cited in 2010, after the period, so its last year is 2000
  expect_equal(dplyr::arrange(limited$data, first_year)$last_year, c(1990, 2000))

  # Without show_last, every line runs to the end of the period
  to_end <- plot_first_year_occurrence_per_reason(data, year_limits = c(1980, 2005),
                                                  year_col = "publication_year", show_last = FALSE)
  expect_equal(unique(to_end$data$line_end), 2005)
  expect_length(to_end$layers, 2)

  # reason_list keeps only the listed reasons
  listed <- plot_first_year_occurrence_per_reason(data, reason_list = list("R1", "R3"), year_col = "publication_year")
  expect_setequal(as.character(listed$data$Reason), c("R1", "R3"))
  expect_match(limited$labels$title, "1 reason first cited before 1980 not shown")
})

test_that("plot_number_of_retractions_per_year_per_publisher() counts papers per publisher and year", {
  # Paper 1 has two country rows; paper 6 has no publisher
  data <- tibble::tibble(
    `Record ID` = c(1, 1, 2, 3, 4, 5, 6),
    Publisher = c("P1", "P1", "P1", "P1", "P2", "P3", NA),
    publication_year = c(2019, 2019, 2019, 2020, 2020, 2021, 2020)
  )

  p <- plot_number_of_retractions_per_year_per_publisher(data, year_col = "publication_year")
  expect_s3_class(p, "ggplot")
  counts <- dplyr::arrange(p$data, Publisher, year)
  expect_equal(as.character(counts$Publisher), c("P1", "P1", "P2", "P3"))
  expect_equal(counts$year, c(2019, 2020, 2020, 2021))
  expect_equal(counts$retractions, c(2, 1, 1, 1))
  expect_equal(p$theme$legend.position, "none")

  top <- plot_number_of_retractions_per_year_per_publisher(data, top_n = 1,
                                                           show_legend = TRUE, year_col = "publication_year")
  expect_equal(unique(as.character(top$data$Publisher)), "P1")
  expect_equal(top$theme$legend.position, "right")

  # Only the retractions of 2020-2021 are counted
  limited <- plot_number_of_retractions_per_year_per_publisher(data, year_limits = c(2020, 2021), year_col = "publication_year")
  expect_equal(sum(limited$data$retractions), 3)

  expect_equal(p$labels$y, "Number of retractions")
  log_scale <- plot_number_of_retractions_per_year_per_publisher(data, yscale = "log", year_col = "publication_year")
  expect_equal(log_scale$scales$get_scales("y")$trans$name, "log-10")
  expect_equal(log_scale$labels$y, "Number of retractions (log scale)")
  expect_error(plot_number_of_retractions_per_year_per_publisher(data, yscale = "sqrt", year_col = "publication_year"))
})

test_that("plot_proportion_of_total_retractions_per_publisher() groups the rest of publishers", {
  # P1: 3 papers (paper 1 has two rows), P2: 2, P3: 1, P4: 1, no publisher: 1
  data <- tibble::tibble(
    `Record ID` = c(1, 1, 2, 3, 4, 5, 6, 7, 8),
    Publisher = c("P1", "P1", "P1", "P1", "P2", "P2", "P3", "P4", NA),
    retraction_year = c(2020, 2020, 2020, 2021, 2020, 2021, 2021, 2010, 2020)
  )

  p <- plot_proportion_of_total_retractions_per_publisher(data, top_n = 2, year_col = "retraction_year")
  expect_s3_class(p, "ggplot")
  # Plotting order: other publishers at the bottom, largest publisher on top
  expect_equal(levels(p$data$Publisher), c("Other publishers", "P2", "P1"))
  expect_equal(as.character(p$data$Publisher), c("P1", "P2", "Other publishers"))
  expect_equal(p$data$retractions, c(3, 2, 2))
  expect_equal(p$data$proportion, c(3, 2, 2) / 7)

  # No "other" bar when the top publishers are all of them
  all_shown <- plot_proportion_of_total_retractions_per_publisher(data, top_n = 10,
                                                                  year_col = "retraction_year")
  expect_equal(nrow(all_shown$data), 4)
  expect_equal(sum(all_shown$data$proportion), 1)

  # Year limits leave out P4 (2010)
  limited <- plot_proportion_of_total_retractions_per_publisher(data, top_n = 1,
                                                                year_limits = c(2020, 2021),
                                                                year_col = "retraction_year")
  expect_equal(limited$data$retractions, c(3, 3))
})

test_that("plot_reasons_coocurrence_matrix() counts papers citing each pair of reasons", {
  # Paper 1 has two country rows; paper 4 is from 2010
  data <- tibble::tibble(
    `Record ID` = c(1, 1, 2, 3, 4),
    publication_year = c(2020, 2020, 2020, 2021, 2010),
    Reason = c("R1;R2;", "R1;R2;", "R1;R3;", "R1;", "R2;R3;")
  )
  pair <- function(p, a, b) {
    p$data$papers[p$data$reason_a == a & p$data$reason_b == b]
  }

  p <- plot_reasons_coocurrence_matrix(data, year_col = "publication_year")
  expect_s3_class(p, "ggplot")
  expect_equal(pair(p, "R1", "R1"), 3)
  expect_equal(pair(p, "R1", "R2"), 1)
  expect_equal(pair(p, "R2", "R1"), 1)
  expect_equal(pair(p, "R2", "R3"), 1)
  # Most cited reason first on the x axis and at the top of the y axis
  expect_equal(levels(p$data$reason_b), c("R1", "R2", "R3"))
  expect_equal(levels(p$data$reason_a), c("R3", "R2", "R1"))
  expect_equal(p$data$share[p$data$reason_a == "R1" & p$data$reason_b == "R2"], 1 / 3)
  # Reasons numbered by rank: "R1 (1)" on the y axis, "1" on the x axis
  built <- ggplot2::ggplot_build(p)
  expect_equal(built$layout$panel_params[[1]]$x$get_labels(), c("1", "2", "3"))
  expect_equal(built$layout$panel_params[[1]]$y$get_labels(),
               c("R3 (3)", "R2 (2)", "R1 (1)"))

  # Year limits leave out paper 4, so R2 and R3 are never cited together
  limited <- plot_reasons_coocurrence_matrix(data, year_limits = c(2020, 2021), year_col = "publication_year")
  expect_length(pair(limited, "R2", "R3"), 0)

  top <- plot_reasons_coocurrence_matrix(data, top_n = 2, year_col = "publication_year")
  expect_equal(levels(top$data$reason_b), c("R1", "R2"))
  listed <- plot_reasons_coocurrence_matrix(data, reasons_list = list("R2", "R3"), year_col = "publication_year")
  expect_setequal(as.character(listed$data$reason_b), c("R2", "R3"))
})

test_that("plot_reasons_coocurrence_matrix() shows Jaccard indices with proportion = TRUE", {
  # R1 is cited by 3 papers, R2 and R3 by 2; each pair is cited together once
  data <- tibble::tibble(
    `Record ID` = c(1, 2, 3, 4),
    publication_year = 2020,
    Reason = c("R1;R2;", "R1;R3;", "R1;", "R2;R3;")
  )
  jaccard <- function(p, a, b) {
    p$data$jaccard[p$data$reason_a == a & p$data$reason_b == b]
  }

  p <- plot_reasons_coocurrence_matrix(data, proportion = TRUE, year_col = "publication_year")
  expect_equal(jaccard(p, "R1", "R2"), 1 / (3 + 2 - 1))
  expect_equal(jaccard(p, "R2", "R1"), 1 / (3 + 2 - 1))
  expect_equal(jaccard(p, "R2", "R3"), 1 / (2 + 2 - 1))
  # Coloured by the Jaccard index, except the diagonal
  expect_equal(p$data$value[p$data$reason_a == "R2" & p$data$reason_b == "R3"], 1 / 3)
  expect_true(all(is.na(p$data$value[p$data$reason_a == p$data$reason_b])))
  expect_equal(p$labels$fill, "Jaccard index")
  # R2 and R3 have the highest Jaccard index (1/3), ahead of R1 (1/4)
  expect_equal(levels(p$data$reason_b), c("R2", "R3", "R1"))

  top <- plot_reasons_coocurrence_matrix(data, proportion = TRUE, top_n = 2, year_col = "publication_year")
  expect_equal(levels(top$data$reason_b), c("R2", "R3"))
  # Without proportion, top_n keeps the most cited reasons
  expect_equal(levels(plot_reasons_coocurrence_matrix(data, top_n = 2, year_col = "publication_year")$data$reason_b),
               c("R1", "R2"))
})

test_that("plot_auc() computes the ROC curve and its area", {
  # Score ranks: of the 2 x 2 (UK, OECD) pairs, the UK paper scores higher in 3
  data <- tibble::tibble(
    `Record ID` = 1:5,
    country_class = c("United Kingdom", "Other OECD", "United Kingdom", "Other OECD",
                      "Rest of World"),
    score = c(4, 3, 2, 1, 5)
  )
  model <- suppressWarnings(train_logistic_regressor(
    data, targets = c("United Kingdom", "Other OECD")
  ))

  p <- plot_auc(model, data)

  expect_s3_class(p, "ggplot")
  expect_equal(p$auc, 3 / 4)
  expect_match(p$labels$title, "AUC = 0.750")
  # From (0, 0) to (1, 1), one point per threshold; Rest of World is ignored
  expect_equal(p$data$fpr, c(0, 0, 0.5, 0.5, 1))
  expect_equal(p$data$tpr, c(0, 0.5, 0.5, 1, 1))
})

test_that("roc_curve() shares one threshold between tied scores", {
  roc <- roc_curve(c(0.9, 0.5, 0.5, 0.1), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(roc$tpr, c(0, 0.5, 1, 1))
  expect_equal(roc$fpr, c(0, 0, 0.5, 1))
})

test_that("plot_all_scenarios() skips all-NA scenarios and draws intervals and zeros", {
  dat <- tibble::tibble(
    scenario = rep(c("S1", "S2"), each = 2),
    Country = rep(c("United Kingdom", "A"), 2),
    ai_retraction_rate_per_100k = c(0, 2, NA, NA),
    ai_retraction_rate_per_100k_lower = c(0, 1, NA, NA),
    ai_retraction_rate_per_100k_upper = c(1, 4, NA, NA)
  )

  plots <- plot_all_scenarios(dat)
  expect_named(plots, "S1")
  layers <- vapply(plots$S1$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomSegment" %in% layers)
  # The zero is kept and labels start after the interval
  expect_equal(nrow(plots$S1$data), 2)
  expect_equal(sort(plots$S1$data$label_x), c(1, 4))
  expect_s3_class(plot_all_scenarios(dat, interactive = TRUE), "shiny.tag.list")
})

test_that("plot_all_scenarios() draws intervals without the UK in ggplotly()", {
  dat <- tibble::tibble(
    scenario = "S1",
    Country = c("A", "B"),
    ai_retraction_rate_per_100k = c(1, 2),
    ai_retraction_rate_per_100k_lower = c(0.5, 1),
    ai_retraction_rate_per_100k_upper = c(2, 4)
  )

  expect_s3_class(plot_all_scenarios(dat, interactive = TRUE), "shiny.tag.list")
})

test_that("plot_ai_ts() draws confidence bands when interval columns exist", {
  props <- tibble::tibble(publication_year = c(2020, 2021), country_class = "United Kingdom",
                          scenario = "All", prop_ai = c(0, 0.5),
                          prop_ai_lower = c(0, 0.1), prop_ai_upper = c(0.4, 0.9))

  p <- plot_ai_ts(props, "prop_ai", labels = scales::label_percent())
  layers <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomRibbon" %in% layers)
  expect_false("GeomRibbon" %in% vapply(
    plot_ai_ts(props[c("publication_year", "country_class", "scenario", "prop_ai")], "prop_ai")$layers,
    function(l) class(l$geom)[1], character(1)))
})

test_that("plot_reasons_over_time_by_group() stacks one panel per group", {
  uk <- tibble::tibble(`Record ID` = 1:2, publication_year = 2020, Reason = c("R1;", "R2;"))
  oecd <- tibble::tibble(`Record ID` = 1:3, publication_year = 2020, Reason = c("R1;", "R1;", "R3;"))

  p <- plot_reasons_over_time_by_group(list(UK = uk, OECD = oecd), c("R1", "R2"))
  expect_equal(levels(p$data$group), c("UK", "OECD"))
  expect_equal(levels(p$data$Reason), c("R1", "R2"))
  oecd_r1 <- dplyr::filter(p$data, group == "OECD", Reason == "R1")
  expect_equal(oecd_r1$proportion, 2 / 3)
  expect_equal(ggplot2::ggplot_build(p)$layout$layout$ROW, c(1, 2))
})

test_that("plot_reason_proportion_per_publisher() gives each publisher's share with a binomial CI", {
  # P1: 2 of 4 papers cite R1 (paper 1 has two rows); P2: 1 of 2; P3 is not listed
  data <- tibble::tibble(
    `Record ID` = c(1, 1, 2, 3, 4, 5, 6, 7),
    Publisher = c("P1", "P1", "P1", "P1", "P1", "P2", "P2", "P3"),
    retraction_year = c(2020, 2020, 2020, 2021, 2010, 2020, 2021, 2020),
    Reason = c("R1;R2;", "R1;R2;", "R1/b;", "R2;", "R1;", "R1;", "R3;", "R1;")
  )

  p <- plot_reason_proportion_per_publisher(data, "R1", publisher_list = c("P1", "P2"),
                                            year_col = "retraction_year")
  expect_s3_class(p, "ggplot")
  shares <- dplyr::arrange(p$data, as.character(Publisher))
  expect_equal(as.character(shares$Publisher), c("P1", "P2"))
  # "R1/b" does not count as R1
  expect_equal(shares$papers, c(2, 1))
  expect_equal(shares$total, c(4, 2))
  expect_equal(shares$lower, stats::qbeta(0.025, c(2, 1), c(3, 2)))
  expect_equal(shares$upper, stats::qbeta(0.975, c(3, 2), c(2, 1)))
  expect_equal(p$labels$title, "R1")

  # Year limits leave out P1's 2010 paper
  limited <- plot_reason_proportion_per_publisher(
    data, "R1", tibble::tibble(Publisher = c("P1", "P2")), year_limits = c(2020, 2021),
    year_col = "retraction_year"
  )
  expect_equal(dplyr::arrange(limited$data, as.character(Publisher))$proportion, c(1 / 3, 1 / 2))

  no_ci <- plot_reason_proportion_per_publisher(data, "R1", "P1", confidence_interval = FALSE,
                                                year_col = "retraction_year")
  expect_false(any(vapply(no_ci$layers, function(l) inherits(l$geom, "GeomSegment"), logical(1))))
  expect_error(plot_reason_proportion_per_publisher(data, character(0), "P1"),
               "single reason")
})

test_that("proportion_heterogeneity() separates real differences from noise", {
  # Same proportion in every group: no heterogeneity
  same <- proportion_heterogeneity(c(100, 200, 50), c(1000, 2000, 500))
  expect_equal(same$Q, 0)
  expect_equal(same$I2, 0)
  expect_equal(same$tau, 0)
  expect_equal(same$p_value, 1)
  # Very different proportions: I2 close to 1 and a significant Q test
  different <- proportion_heterogeneity(c(100, 500, 900), c(1000, 1000, 1000))
  expect_gt(different$I2, 0.99)
  expect_lt(different$p_value, 1e-10)
  expect_true(different$tau_lower <= different$tau && different$tau <= different$tau_upper)
  expect_true(different$I2_lower <= different$I2 && different$I2 <= different$I2_upper)
  # Fewer than two groups with retractions: nothing to compare
  expect_true(is.na(proportion_heterogeneity(c(1, 0), c(10, 0))$I2))
})

test_that("plot_reason_heterogeneity() compares reasons among publishers or countries", {
  # R1 is in half the papers of every publisher; R2 in all of P1's, none of P2's
  data <- tibble::tibble(
    `Record ID` = 1:40,
    Publisher = rep(c("P1", "P2"), each = 20),
    Country = rep(c("A", "B"), times = 20),
    publication_year = 2020,
    Reason = c(rep(c("R1;R2;", "R2;"), 10), rep(c("R1;", "R3;"), 10))
  )

  p <- plot_reason_heterogeneity(data, c("P1", "P2"), c("R1", "R2"))
  expect_s3_class(p, "ggplot")
  expect_match(p$labels$x, "^\u03c4: SD of the true log-odds among publishers")
  expect_match(plot_reason_heterogeneity(data, c("P1", "P2"), "R1", measure = "I2")$labels$x,
               "^I\u00b2: variation among publishers")
  result <- dplyr::arrange(p$data, as.character(Reason))
  expect_equal(result$groups, c(2, 2))
  expect_equal(result$I2[1], 0)
  expect_gt(result$I2[2], 0.9)
  expect_equal(c(result$min_proportion[2], result$max_proportion[2]), c(0, 1))
  # Least heterogeneous reason first (at the bottom of the plot)
  expect_equal(levels(p$data$Reason), c("R1", "R2"))
  expect_match(p$labels$title, "among 2 publishers")

  by_country <- plot_reason_heterogeneity(data, tibble::tibble(Country = c("A", "B")),
                                          "R2", group_col = "Country")
  expect_match(by_country$labels$title, "among 2 countries$")
  expect_equal(by_country$labels$x, "\u03c4: SD of the true log-odds among countries (95% CI)")
})

test_that("plots with nothing to show return an empty plot that ggplotly accepts", {
  data <- tibble::tibble(`Record ID` = 1:2, publication_year = 2020,
                         Reason = c("R1;", "R2;"))

  over_time <- plot_retraction_reasons_over_time(data, n_top = NULL,
                                                 reasons_list = character(0),
                                                 min_retractions_per_year = 0)
  forest <- plot_reason_proportions_forest(data, data, reasons_list = character(0))
  # No reasons, and reasons but no year shared by both groups
  differences <- plot_reason_proportion_differences(
    data, data, reasons_list = character(0), show_separated = TRUE,
    show_confidence_intervals = TRUE)
  no_years <- plot_reason_proportion_differences(
    data, dplyr::mutate(data, publication_year = 2021), reasons_list = "R1",
    create_subplots = TRUE, show_counts = TRUE)

  for (p in list(over_time, forest, differences, no_years)) {
    expect_s3_class(p, "ggplot")
    expect_s3_class(plotly::ggplotly(p), "plotly")
  }
})

test_that("plot_reason_proportion_differences() can show both proportions", {
  # 2020: R1 in 2/4 of `a` and 1/4 of `b`; 2021 only exists in `a`
  a <- tibble::tibble(`Record ID` = 1:5,
                      publication_year = c(2020, 2020, 2020, 2020, 2021),
                      Reason = c("R1;", "R1;R2;", "R2;", "R3;", "R1;"))
  b <- tibble::tibble(`Record ID` = 1:4,
                      publication_year = 2020,
                      Reason = c("R1;", "R3;", "R3;", "R3;"))

  p <- plot_reason_proportion_differences(a, b, reasons_list = c("R1", "R2"),
                                          labels = c("A", "B"),
                                          show_separated = TRUE)

  expect_s3_class(p, "ggplot")
  data <- dplyr::arrange(p$data, Reason, group)
  expect_equal(as.character(data$group), c("A", "B", "A", "B"))
  expect_equal(data$year, rep(2020, 4))
  expect_equal(data$proportion, c(2 / 4, 1 / 4, 2 / 4, 0))
  expect_s3_class(plotly::ggplotly(p), "plotly")
})

test_that("plot_reason_proportion_differences() can show binomial confidence intervals", {
  # 2020: R1 in 2/4 of `a` and 1/4 of `b`
  a <- tibble::tibble(`Record ID` = 1:4, publication_year = 2020,
                      Reason = c("R1;", "R1;R2;", "R2;", "R3;"))
  b <- tibble::tibble(`Record ID` = 1:4, publication_year = 2020,
                      Reason = c("R1;", "R3;", "R3;", "R3;"))
  ci_a <- binomial_ci(2, 4)
  ci_b <- binomial_ci(1, 4)

  p <- plot_reason_proportion_differences(a, b, reasons_list = "R1",
                                          labels = c("A", "B"),
                                          show_confidence_intervals = TRUE,
                                          interval_method = "clopper-pearson")
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1))))
  expect_equal(p$data$lower_a, ci_a$lower)
  expect_equal(p$data$upper_b, ci_b$upper)
  # Newcombe's interval of the difference
  expect_equal(p$data$lower, 1 / 4 - sqrt((2 / 4 - ci_a$lower)^2 + (ci_b$upper - 1 / 4)^2))
  expect_equal(p$data$upper, 1 / 4 + sqrt((ci_a$upper - 2 / 4)^2 + (1 / 4 - ci_b$lower)^2))
  expect_s3_class(plotly::ggplotly(p), "plotly")

  separated <- plot_reason_proportion_differences(a, b, reasons_list = "R1",
                                                  labels = c("A", "B"),
                                                  show_separated = TRUE,
                                                  show_confidence_intervals = TRUE,
                                                  interval_method = "clopper-pearson")
  data <- dplyr::arrange(separated$data, group)
  expect_equal(data$lower, c(ci_a$lower, ci_b$lower))
  expect_equal(data$upper, c(ci_a$upper, ci_b$upper))
  expect_s3_class(plotly::ggplotly(separated), "plotly")

  # No bands by default
  plain <- plot_reason_proportion_differences(a, b, reasons_list = "R1")
  expect_false(any(vapply(plain$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1))))
})

test_that("plot_reason_proportions_boxplot() draws Tukey boxplots with outliers", {
  # Six publishers with two papers each in 2020; R1 is cited by 0, 1, 1, 1, 1
  # and 2 of them: proportions 0, 1/2 x 4 and 1, so the IQR is 0 and both
  # P1 (0) and P6 (1) are outliers. A 2010 paper of P1 is outside the years
  r1_papers <- c(0, 1, 1, 1, 1, 2)
  data <- tibble::tibble(
    `Record ID` = 1:12,
    Publisher = rep(paste0("P", 1:6), each = 2),
    publication_year = 2020,
    Reason = unlist(lapply(r1_papers, function(k) c(rep("R1;", k), rep("R2;", 2 - k))))
  )
  data <- dplyr::bind_rows(data, tibble::tibble(`Record ID` = 13, Publisher = "P1",
                                                publication_year = 2010, Reason = "R1;"))

  p <- plot_reason_proportions_boxplot(data, paste0("P", 1:6), "R1",
                                       year_limits = c(2020, 2021))
  expect_s3_class(p, "ggplot")
  expect_equal(p$data$groups, 6)
  expect_equal(c(p$data$min, p$data$q25, p$data$median, p$data$q75, p$data$max),
               c(0, 0.5, 0.5, 0.5, 1))
  expect_equal(c(p$data$lower_whisker, p$data$upper_whisker), c(0.5, 0.5))
  expect_equal(p$data$outliers, 2)

  outliers <- p$layers[[length(p$layers)]]
  expect_equal(outliers$aes_params$shape, 8)
  expect_equal(sort(outliers$data$group), c("P1", "P6"))
  # Every other publisher is a point too, for its hover text
  inliers <- p$layers[[length(p$layers) - 1]]
  expect_s3_class(inliers$geom, "GeomPoint")
  expect_equal(sort(inliers$data$group), paste0("P", 2:5))
  expect_s3_class(plotly::ggplotly(p), "plotly")

  # Without outliers the whiskers reach the minimum and maximum and there is
  # no outlier layer; groups can be passed as a data frame
  no_outliers <- plot_reason_proportions_boxplot(
    data, tibble::tibble(Publisher = c("P2", "P6")), "R1", year_limits = c(2020, 2021))
  expect_equal(c(no_outliers$data$lower_whisker, no_outliers$data$upper_whisker), c(0.5, 1))
  expect_equal(no_outliers$data$outliers, 0)
  points <- Filter(function(l) inherits(l$geom, "GeomPoint"), no_outliers$layers)
  expect_length(points, 1)
  expect_equal(sort(points[[1]]$data$group), c("P2", "P6"))
  expect_s3_class(plotly::ggplotly(no_outliers), "plotly")

  expect_s3_class(plot_reason_proportions_boxplot(data, "P9", "R1"), "ggplot")
})

test_that("plot_reason_proportions_boxplot() highlights groups outside the boxplot", {
  # P1-P3 in the boxplot (R1 in 0/2, 1/2, 2/2); UK only highlighted (R1 in 1/4)
  data <- tibble::tibble(
    `Record ID` = 1:10,
    Country = c(rep(c("P1", "P2", "P3"), each = 2), rep("UK", 4)),
    publication_year = 2020,
    Reason = c("R2;", "R2;", "R1;", "R2;", "R1;", "R1;", "R1;", "R2;", "R2;", "R2;")
  )

  p <- plot_reason_proportions_boxplot(data, c("P1", "P2", "P3"), "R1",
                                       group_col = "Country", highlight = "UK")
  # The UK is not part of the box statistics
  expect_equal(p$data$groups, 3)
  expect_equal(c(p$data$min, p$data$median, p$data$max), c(0, 0.5, 1))
  last <- p$layers[[length(p$layers)]]
  expect_equal(last$data$group, "UK")
  expect_equal(last$data$proportion, 1 / 4)
  expect_equal(last$aes_params$colour, "red")
  expect_equal(last$aes_params$shape, 18)
  expect_match(p$labels$title, "red diamond: UK")
  expect_s3_class(plotly::ggplotly(p, tooltip = "text"), "plotly")

  # A highlighted group of the boxplot counts in it but is drawn as a diamond
  inside <- plot_reason_proportions_boxplot(data, c("P1", "P2", "P3"), "R1",
                                            group_col = "Country", highlight = "P3")
  expect_equal(inside$data$groups, 3)
  points <- Filter(function(l) inherits(l$geom, "GeomPoint"), inside$layers)
  expect_false("P3" %in% unlist(lapply(points[-length(points)], function(l) l$data$group)))
  expect_equal(points[[length(points)]]$data$group, "P3")
})

test_that("plot_publication_counts_and_retractions() shows documents and retractions per country", {
  publications <- tibble::tibble(Country = c("A", "B", "C"), total_papers = c(1000, 50000, 200))
  # Paper 1 has two rows in A and one in B; paper 5 is outside the years and
  # D is not in the publication counts
  retractions <- tibble::tibble(
    `Record ID` = c(1, 1, 1, 2, 3, 4, 5, 6),
    Country = c("A", "A", "B", "A", "B", "B", "A", "D"),
    publication_year = c(2020, 2020, 2020, 2021, 2018, 2019, 2010, 2020)
  )

  p <- plot_publication_counts_and_retractions(publications, retractions,
                                               year_limits = c(2017, 2026))
  expect_s3_class(p, "ggplot")
  # Sorted by documents, the largest at the top
  expect_equal(p$data$Country, c("C", "A", "B"))
  expect_equal(p$data$retractions, c(0, 2, 3))
  expect_equal(p$data$retractions_per_100k, c(0, 200, 6))
  expect_equal(p$scales$get_scales("x")$trans$name, "log-10")
  # Layers: legend keys, documents bars, retractions bars (no highlighted
  # countries, so no layers for them); C has no retractions, so no inner bar
  expect_length(p$layers, 3)
  expect_equal(p$layers[[2]]$data$Country, c("C", "A", "B"))
  expect_equal(p$layers[[3]]$data$Country, c("A", "B"))
  expect_s3_class(plotly::ggplotly(p, tooltip = "text"), "plotly")

  # SCImago counts with a Year column are limited to the years
  sjr <- tibble::tibble(Country = c("A", "A", "B"), Year = c(2010, 2020, 2020),
                        Documents = c(999, 1000, 50000))
  from_sjr <- plot_publication_counts_and_retractions(sjr, retractions,
                                                      year_limits = c(2017, 2026))
  expect_equal(from_sjr$data$total_papers, c(1000, 50000))
})

test_that("plot_publication_counts_and_retractions() highlights countries", {
  publications <- tibble::tibble(Country = c("A", "UK"), total_papers = c(1000, 2000))
  retractions <- tibble::tibble(`Record ID` = 1:3, Country = c("A", "UK", "UK"),
                                publication_year = 2020)

  p <- plot_publication_counts_and_retractions(publications, retractions,
                                               highlight_countries = "UK")
  expect_equal(p$data$highlighted, c(FALSE, TRUE))
  built <- ggplot2::ggplot_build(p)
  # Layers: legend keys, then documents and retractions of A (blue) and UK (red)
  fills <- lapply(built$data[-1], function(d) d$fill)
  expect_equal(fills, list(scales::alpha("steelblue", 0.35), scales::alpha("red", 0.35),
                           "steelblue", "red"))
  bar_countries <- unname(lapply(p$layers[-1], function(l) l$data$Country))
  expect_equal(bar_countries, list("A", "UK", "A", "UK"))

  # The legend only has the grey Documents and Retractions keys
  fill_scale <- built$plot$scales$get_scales("fill")
  expect_equal(fill_scale$get_limits(), c("Documents", "Retractions"))
  expect_equal(unname(fill_scale$map(c("Documents", "Retractions"))), c("grey80", "grey45"))

  widget <- plotly::plotly_build(plotly::ggplotly(p, tooltip = "text"))
  shown <- vapply(widget$x$data, function(t) isTRUE(t$showlegend), logical(1))
  expect_equal(vapply(widget$x$data[shown], function(t) t$name, ""), c("Documents", "Retractions"))
})

test_that("plot_publication_counts_and_retractions() can write the retraction ratio", {
  # A: 2 of 3000 (0.067%); B: none; C: 4 of 10000 (0.040%, trailing zero kept),
  # all written in parentheses
  publications <- tibble::tibble(Country = c("A", "B", "C"), total_papers = c(3000, 2000, 10000))
  retractions <- tibble::tibble(`Record ID` = 1:6, Country = c("A", "A", "C", "C", "C", "C"),
                                publication_year = 2020)

  p <- plot_publication_counts_and_retractions(publications, retractions, show_ratio = TRUE)
  expect_equal(p$data$retraction_ratio, c(0, 2 / 3000, 4 / 10000))
  labels <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
  expect_length(labels, 1)
  built <- ggplot2::ggplot_build(p)
  text <- built$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomText"), logical(1)))]]
  expect_equal(text$label, c("(0%)", "(0.067%)", "(0.040%)"))
  expect_s3_class(plotly::ggplotly(p, tooltip = "text"), "plotly")

  # No labels by default
  plain <- plot_publication_counts_and_retractions(publications, retractions)
  expect_false(any(vapply(plain$layers, function(l) inherits(l$geom, "GeomText"), logical(1))))
})

test_that("autorange_axes() shows one legend entry per group of a faceted plot", {
  # 4 scenarios (panels) and 3 country classes, with confidence bands
  data <- tidyr::crossing(publication_year = 2015:2020,
                          country_class = c("United Kingdom", "Other OECD", "Rest of World"),
                          scenario = paste("Scenario", 1:4)) %>%
    dplyr::mutate(ai_retractions = publication_year - 2014,
                  ai_retractions_lower = ai_retractions - 1,
                  ai_retractions_upper = ai_retractions + 1)

  widget <- autorange_axes(plotly::ggplotly(plot_ai_ts(data, year_limits = c(2015, 2020))))
  traces <- widget$x$data
  shown <- vapply(traces, function(t) !identical(t$showlegend, FALSE), logical(1))
  expect_setequal(vapply(traces[shown], function(t) t$name, ""),
                  c("United Kingdom", "Other OECD", "Rest of World"))
  expect_equal(sum(shown), 3)
  # The entries come from the lines, not from the filled confidence bands
  expect_true(all(vapply(traces[shown], function(t) is.null(t$fill) || t$fill == "none", logical(1))))
  # Every trace of a class, in every panel, toggles with its legend entry
  groups <- unique(vapply(traces, function(t) t$legendgroup, ""))
  expect_setequal(groups, c("United Kingdom", "Other OECD", "Rest of World"))
  # Every axis still autoranges
  axes <- grep("^[xy]axis[0-9]*$", names(widget$x$layout), value = TRUE)
  expect_true(all(vapply(axes, function(a) isTRUE(widget$x$layout[[a]]$autorange), logical(1))))
})

test_that("merge_facet_legends() leaves other trace names alone", {
  widget <- plotly::plot_ly(x = 1:2, y = 1:2, type = "scatter", mode = "lines", name = "(a,b)")
  merged <- merge_facet_legends(widget)
  expect_equal(merged$x$data[[1]]$name, "(a,b)")
})

test_that("plot_reason_proportion_differences() can plot one reason per row", {
  a <- tibble::tibble(`Record ID` = 1:8, publication_year = rep(2020:2021, 4),
                      Reason = c("R1;", "R2;", "R1;R3;", "R2;", "R3;", "R1;", "R2;", "R3;"))
  b <- dplyr::mutate(a, Reason = rev(Reason))
  reasons <- c("R1", "R2", "R3")

  for (separated in c(TRUE, FALSE)) {
    single <- plot_reason_proportion_differences(a, b, reasons, labels = c("UK", "OECD"),
                                                 show_separated = separated,
                                                 show_confidence_intervals = TRUE)
    panels <- plot_reason_proportion_differences(a, b, reasons, labels = c("UK", "OECD"),
                                                 show_separated = separated,
                                                 create_subplots = TRUE,
                                                 show_confidence_intervals = TRUE)
    # One panel per reason, in a single column
    expect_s3_class(single$facet, "FacetNull")
    expect_s3_class(panels$facet, "FacetWrap")
    layout <- ggplot2::ggplot_build(panels)$layout$layout
    expect_equal(nrow(layout), 3)
    expect_equal(unique(layout$COL), 1)
    # Each reason has the same colour as in the single panel, and there is
    # no legend
    line_colours <- function(p) {
      colour_scale <- ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")
      stats::setNames(colour_scale$map(reasons), reasons)
    }
    expect_equal(line_colours(panels), line_colours(single))
    expect_equal(panels$theme$legend.position, "none")
    widget <- plotly::plotly_build(plotly::ggplotly(panels))
    expect_false(widget$x$layout$showlegend)
  }
})

test_that("plot_reason_proportion_differences() can write the reasons to the right of the subplots", {
  a <- tibble::tibble(`Record ID` = 1:6, publication_year = rep(2020:2021, 3),
                      Reason = c("Concerns/Issues about Referencing/Attributions;",
                                 "Duplication of/in Image;", "Error in Data;",
                                 "Duplication of/in Image;", "Error in Data;",
                                 "Concerns/Issues about Referencing/Attributions;"))
  b <- dplyr::mutate(a, Reason = rev(Reason))
  reasons <- c("Concerns/Issues about Referencing/Attributions",
               "Duplication of/in Image", "Error in Data")

  for (separated in c(TRUE, FALSE)) {
    p <- plot_reason_proportion_differences(a, b, reasons, show_separated = separated,
                                            create_subplots = TRUE, reason_labels = "right",
                                            reason_width = 20)
    # One row per reason with its label on the right, horizontal and wrapped
    expect_s3_class(p$facet, "FacetGrid")
    layout <- ggplot2::ggplot_build(p)$layout$layout
    expect_equal(nrow(layout), 3)
    expect_equal(p$theme$strip.text.y$angle, 0)
    labels <- p$facet$params$labeller(data.frame(Reason = reasons))[[1]]
    expect_equal(labels[1], "Concerns/Issues\nabout\nReferencing/Attributions")
    expect_equal(p$theme$legend.position, "none")
    widget <- plotly::plotly_build(plotly::ggplotly(p))
    texts <- vapply(widget$x$layout$annotations, function(a) a$text, "")
    expect_true("Duplication of/in<br />Image" %in% texts)
  }

  # The reasons are still the panel titles by default
  top <- plot_reason_proportion_differences(a, b, reasons, create_subplots = TRUE)
  expect_s3_class(top$facet, "FacetWrap")
  expect_error(plot_reason_proportion_differences(a, b, reasons, create_subplots = TRUE,
                                                  reason_labels = "left"))
})

test_that("plot_ai_ts() can plot a single scenario", {
  data <- tidyr::crossing(publication_year = 2015:2020,
                          country_class = c("United Kingdom", "Other OECD"),
                          scenario = c("All", "All without mass retractions")) %>%
    dplyr::mutate(ai_retractions = publication_year - 2014,
                  ai_retractions_lower = ai_retractions - 1,
                  ai_retractions_upper = ai_retractions + 1)

  p <- plot_ai_ts(data, year_limits = c(2015, 2020), scenario = "All without mass retractions")
  expect_equal(unique(p$data$scenario), "All without mass retractions")
  expect_s3_class(p$facet, "FacetNull")
  expect_equal(p$labels$title, "All without mass retractions")
  expect_s3_class(p$scales$get_scales("y"), "ScaleContinuousPosition")
  widget <- autorange_axes(plotly::ggplotly(p))
  shown <- vapply(widget$x$data, function(t) !identical(t$showlegend, FALSE), logical(1))
  expect_setequal(vapply(widget$x$data[shown], function(t) t$name, ""),
                  c("United Kingdom", "Other OECD"))
  # The legend shows the lines, not the confidence bands
  expect_true(all(vapply(widget$x$data[shown],
                         function(t) is.null(t$fill) || t$fill == "none", logical(1))))

  # Plain ggplotly() shows the class names, without "(Other OECD,1)"
  plain <- plotly::plotly_build(plotly::ggplotly(p))
  shown <- vapply(plain$x$data, function(t) !identical(t$showlegend, FALSE), logical(1))
  expect_setequal(vapply(plain$x$data[shown], function(t) t$name, ""),
                  c("United Kingdom", "Other OECD"))

  # Without a scenario, one panel per scenario as before
  all <- plot_ai_ts(data, year_limits = c(2015, 2020))
  plain_all <- plotly::plotly_build(plotly::ggplotly(all))
  shown <- vapply(plain_all$x$data, function(t) !identical(t$showlegend, FALSE), logical(1))
  expect_setequal(vapply(plain_all$x$data[shown], function(t) t$name, ""),
                  c("United Kingdom", "Other OECD"))
  expect_s3_class(all$facet, "FacetWrap")
  expect_equal(length(unique(all$data$scenario)), 2)
  # Several scenarios are faceted too
  both <- plot_ai_ts(data, year_limits = c(2015, 2020),
                     scenario = c("All", "All without mass retractions"))
  expect_s3_class(both$facet, "FacetWrap")
  expect_error(plot_ai_ts(data, scenario = "Nope"), "Unknown scenario: Nope")
})

test_that("plot_publication_counts_and_retractions() can write the document counts", {
  publications <- tibble::tibble(Country = c("A", "B"), total_papers = c(3000, 2500000))
  retractions <- tibble::tibble(`Record ID` = 1:2, Country = c("A", "B"),
                                publication_year = 2020)

  p <- plot_publication_counts_and_retractions(publications, retractions, show_counts = TRUE)
  text_layers <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomText"), logical(1)))
  expect_length(text_layers, 1)
  text <- ggplot2::ggplot_build(p)$data[[text_layers]]
  expect_equal(text$label, c("3,000", "2,500,000"))
  # Inside the bars: each label is centred before the end of its bar
  expect_true(all(10^text$x < c(3000, 2500000)))
  expect_s3_class(plotly::ggplotly(p, tooltip = "text"), "plotly")

  # With the ratios too, and none by default
  both <- plot_publication_counts_and_retractions(publications, retractions,
                                                  show_counts = TRUE, show_ratio = TRUE)
  expect_equal(sum(vapply(both$layers, function(l) inherits(l$geom, "GeomText"), logical(1))), 2)
  plain <- plot_publication_counts_and_retractions(publications, retractions)
  expect_false(any(vapply(plain$layers, function(l) inherits(l$geom, "GeomText"), logical(1))))
})

test_that("plot_reason_proportion_differences() can write the counts of each point", {
  # 2020: R1 in 2 of 4 papers of `a` and 1 of 4 of `b`
  a <- tibble::tibble(`Record ID` = 1:4, publication_year = 2020,
                      Reason = c("R1;", "R1;R2;", "R2;", "R3;"))
  b <- tibble::tibble(`Record ID` = 1:4, publication_year = 2020,
                      Reason = c("R1;", "R3;", "R3;", "R3;"))

  for (separated in c(FALSE, TRUE)) {
    p <- plot_reason_proportion_differences(a, b, c("R1", "R2"), labels = c("UK", "OECD"),
                                            show_separated = separated,
                                            create_subplots = TRUE, show_counts = TRUE,
                                            show_confidence_intervals = TRUE,
                                            group_colours = c("red", "blue"))
    text <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
    expect_length(text, 2)
    # Group A above group B, each in its colour
    a_labels <- dplyr::arrange(text[[1]]$data, Reason)
    b_labels <- dplyr::arrange(text[[2]]$data, Reason)
    expect_equal(paste(a_labels$n_a, a_labels$total_a, sep = "/"), c("2/4", "2/4"))
    expect_equal(paste(b_labels$n_b, b_labels$total_b, sep = "/"), c("1/4", "0/4"))
    expect_equal(c(text[[1]]$aes_params$colour, text[[2]]$aes_params$colour), c("red", "blue"))
    top <- if (separated) pmax(a_labels$upper_a, a_labels$upper_b) else a_labels$upper
    expect_true(all(b_labels$label_y_b > top))
    expect_true(all(a_labels$label_y > b_labels$label_y_b))
    # The group names in the title have the same colours
    expect_match(p$labels$title, "<span style='color:red'>UK</span>", fixed = TRUE)
    expect_match(p$labels$title, "<span style='color:blue'>OECD</span>", fixed = TRUE)
    expect_s3_class(plotly::ggplotly(p), "plotly")
  }

  expect_error(plot_reason_proportion_differences(a, b, "R1", show_counts = TRUE),
               "requires `create_subplots = TRUE`")
  plain <- plot_reason_proportion_differences(a, b, "R1", labels = c("UK", "OECD"),
                                              create_subplots = TRUE)
  expect_false(any(vapply(plain$layers, function(l) inherits(l$geom, "GeomText"), logical(1))))
  expect_false(grepl("<span", plain$labels$title, fixed = TRUE))
})

test_that("plot_reason_proportion_differences() uses Newcombe's Wilson interval by default", {
  # Group A: 2 of 25 papers cite R1; group B: 7 of 77. Reference values from
  # Newcombe's (1998) method 10, as given by online calculators
  a <- tibble::tibble(`Record ID` = 1:25, publication_year = 2020,
                      Reason = c(rep("R1;", 2), rep("R2;", 23)))
  b <- tibble::tibble(`Record ID` = 1:77, publication_year = 2020,
                      Reason = c(rep("R1;", 7), rep("R2;", 70)))

  p <- plot_reason_proportion_differences(a, b, "R1", show_confidence_intervals = TRUE)
  expect_equal(round(p$data$difference, 4), -0.0109)
  expect_equal(round(c(p$data$lower, p$data$upper), 4), c(-0.1137, 0.1649))
  # The Wilson intervals of each group
  expect_equal(round(c(p$data$lower_a, p$data$upper_a), 4), c(0.0222, 0.2497))

  # The exact intervals give a wider interval of the difference
  exact <- plot_reason_proportion_differences(a, b, "R1", show_confidence_intervals = TRUE,
                                              interval_method = "clopper-pearson")
  expect_equal(round(c(exact$data$lower, exact$data$upper), 4), c(-0.1230, 0.1772))
  expect_error(plot_reason_proportion_differences(a, b, "R1", interval_method = "wald"))
})

test_that("wilson_ci() gives Wilson score intervals", {
  ci <- wilson_ci(c(0, 2, 25, 0), c(25, 25, 25, 0))
  expect_equal(ci$lower[1], 0)
  expect_equal(ci$upper[3], 1)
  expect_equal(round(c(ci$lower[2], ci$upper[2]), 4), c(0.0222, 0.2497))
  expect_true(is.na(ci$lower[4]) && is.na(ci$upper[4]))
})

test_that("plot_retraction_rates() facets by scenario or uses line types in one panel", {
  rates <- tidyr::expand_grid(
    publication_year = 2000:2002,
    country_class = c("United Kingdom", "Other OECD"),
    scenario = c("All", "All without mass retractions", "Domestic")
  )
  rates$retraction_rate_per_100k <- seq_len(nrow(rates))

  p <- plot_retraction_rates(rates)
  expect_s3_class(p$facet, "FacetWrap")
  expect_null(p$mapping$linetype)
  expect_equal(levels(p$data$scenario), c("All", "All without mass retractions", "Domestic"))

  p <- plot_retraction_rates(rates, create_subplots = FALSE,
                             scenarios = c("All without mass retractions", "All"))
  expect_s3_class(p$facet, "FacetNull")
  expect_false(is.null(p$mapping$linetype))
  expect_equal(levels(p$data$scenario), c("All without mass retractions", "All"))
  expect_setequal(as.character(p$data$scenario), c("All", "All without mass retractions"))
  expect_no_error(ggplot2::ggplot_build(p))

  expect_error(plot_retraction_rates(rates, scenarios = "Unknown"), "Unknown scenario")
})

test_that("plot_retraction_rates() plots the requested column", {
  rates <- tidyr::expand_grid(publication_year = 2000:2002,
                              country_class = c("United Kingdom", "Other OECD"),
                              scenario = "All")
  rates$retraction_rate <- seq_len(nrow(rates)) / 1e5
  rates$retraction_rate_per_100k <- 1e5 * rates$retraction_rate

  built <- ggplot2::ggplot_build(plot_retraction_rates(rates, column = "retraction_rate"))
  expect_equal(sort(built$data[[1]]$y), sort(rates$retraction_rate))
  p <- plot_retraction_rates(rates)
  expect_equal(sort(ggplot2::ggplot_build(p)$data[[1]]$y), sort(rates$retraction_rate_per_100k))
  expect_equal(p$labels$y, "Retractions per 100,000 papers")

  expect_error(plot_retraction_rates(rates, column = "missing"), "must be one of")
})

test_that("split_colour_linetype_legend() shows colours and black line types separately", {
  rates <- tidyr::expand_grid(publication_year = 2000:2002,
                              country_class = c("United Kingdom", "Other OECD"),
                              scenario = c("All", "All without mass retractions"))
  rates$retraction_rate_per_100k <- seq_len(nrow(rates))
  widget <- split_colour_linetype_legend(plotly::ggplotly(
    plot_retraction_rates(rates, create_subplots = FALSE)))

  shown <- Filter(function(t) isTRUE(t$showlegend), widget$x$data)
  names <- vapply(shown, function(t) t$name, character(1))
  legends <- vapply(shown, function(t) t$legend, character(1))
  colours <- vapply(shown, function(t) t$line$color, character(1))
  dashes <- vapply(shown, function(t) t$line$dash, character(1))

  expect_setequal(names[legends == "legend"], c("United Kingdom", "Other OECD"))
  expect_setequal(names[legends == "legend2"], c("All", "All without mass retractions"))
  expect_true(all(colours[legends == "legend2"] == "black"))
  expect_true(all(dashes[legends == "legend"] == "solid"))
  expect_setequal(dashes[legends == "legend2"], c("solid", "dash"))
  expect_false(is.null(widget$x$layout$legend2))

  # The data traces stay, hidden from the legend and grouped by colour
  data_traces <- Filter(function(t) isFALSE(t$showlegend) && !is.null(t$legendgroup), widget$x$data)
  expect_length(data_traces, 4)
  expect_setequal(vapply(data_traces, function(t) t$legendgroup, character(1)),
                  c("United Kingdom", "Other OECD"))
})

test_that("plot_retraction_lag() shows the proportion of each group's retractions per year of delay", {
  # A: two papers retracted after 0 years and one after 2; B: one after 1.
  # Paper 5 is outside the publication years and paper 6 has no group
  data <- tibble::tibble(`Record ID` = c(1, 1, 2, 3, 4, 5, 6),
                         country_class = c("A", "A", "A", "A", "B", "B", NA),
                         publication_year = c(2010, 2010, 2012, 2015, 2018, 2019, 2012),
                         retraction_year = c(2010, 2010, 2012, 2017, 2019, 2020, 2013))

  p <- plot_retraction_lag(data, publication_years = c(2010, 2018))
  expect_s3_class(p, "ggplot")
  d <- dplyr::arrange(p$data, group, years)
  expect_equal(d$group, c("A", "A", "B"))
  expect_equal(d$years, c(0, 2, 1))
  expect_equal(d$retractions, c(2, 1, 1))
  expect_equal(d$proportion, c(2 / 3, 1 / 3, 1))
  expect_s3_class(plotly::ggplotly(p, tooltip = "text"), "plotly")

  expect_no_error(plot_retraction_lag(data, publication_years = c(1990, 1995)))
  expect_error(plot_retraction_lag(dplyr::select(data, -retraction_year)))
})
