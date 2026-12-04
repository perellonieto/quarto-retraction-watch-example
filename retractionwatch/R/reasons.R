#' One row per retraction with a logical column per retraction reason
#'
#' Mass retractions are excluded. Each reason becomes an `is_<Reason>` column,
#' keeping the original reason text (e.g. `` `is_Error in Data` ``) so that
#' [compare_reason_groups()] can report it unchanged, and a `period` column
#' splits papers published before and after `split_year`.
#'
#' @param data Cleaned retraction data.
#' @param group_col Name of the column defining the groups to compare
#'   (e.g. `"country_class"` or `"international"`).
#' @param split_year Publication year separating the two periods. The second
#'    group will include the split_year.
#' @return A wide tibble of reason flags.
#' @export
reason_flags <- function(data, group_col = "country_class", split_year = 2017) {
  papers <- data %>%
    filter(Mass_Retraction == "Other") %>%
    select(RetractionID, publication_year, all_of(group_col), Reason) %>%
    stats::na.omit()
  id_cols <- c("RetractionID", "publication_year", group_col)
  flags <- papers %>%
    separate_rows(Reason, sep = ";") %>%
    mutate(Reason = str_trim(Reason)) %>%
    filter(Reason != "") %>%
    mutate(value = TRUE) %>%
    # Keep the group in the key, so a paper whose group differs between its
    # rows is counted in each group rather than in its first-listed one
    distinct(across(all_of(id_cols)), Reason, .keep_all = TRUE) %>%
    pivot_wider(
      id_cols = all_of(id_cols),
      names_from = Reason,
      values_from = value,
      values_fill = FALSE,
      names_prefix = "is_"
    )
  # Papers with no reason left (e.g. after remove_retraction_reasons()) are
  # kept with every flag FALSE, so they still count in the totals
  papers %>%
    distinct(across(all_of(id_cols))) %>%
    left_join(flags, by = id_cols) %>%
    mutate(across(starts_with("is_"), ~ coalesce(.x, FALSE))) %>%
    rename(retraction_id = RetractionID) %>%
    mutate(
      period = if_else(
        publication_year < split_year,
        paste0("Pre-", split_year),
        paste0("Post-", split_year)
      )
    )
}

#' Compare the proportion of each retraction reason between two groups
#'
#' For each period and reason computes the proportion and count of
#' retractions in every group, the difference in proportions between
#' `group_a` and `group_b`, a two-sample proportion test p-value and its
#' Benjamini-Hochberg adjustment (`p_adj`).
#'
#' Output columns are named `proportion_<group>`, `count_<group>` and
#' `<group>` (number of retractions in the group).
#'
#' @param flags Output of [reason_flags()].
#' @param group_col Column defining the groups.
#' @param group_a,group_b Values of `group_col` to compare.
#' @param adjust_within_period If `TRUE` (default), the p-values are adjusted
#'   separately within each period, so the adjusted p-values of a period
#'   only depend on the tests of that period. If `FALSE`, they are adjusted
#'   over all the reasons of all the periods together, as in the original
#'   analysis.
#' @return A tibble with one row per period and reason, sorted by the
#'   absolute difference in proportions.
#' @export
compare_reason_groups <- function(flags, group_col = "country_class",
                                  group_a = "United Kingdom",
                                  group_b = "Other OECD",
                                  adjust_within_period = TRUE) {
  reasons_compare_wide <- flags %>%
    group_by(period, .data[[group_col]]) %>%
    summarise(
      across(
        starts_with("is_"),
        list(
          proportion = ~mean(.x, na.rm = TRUE),
          count = ~sum(.x, na.rm = TRUE)
        )
      ),
      .groups = "drop"
    ) %>%
    pivot_longer(
      -c(period, all_of(group_col)),
      names_to = c("flag", ".value"),
      # Drop the `is_` prefix so `flag` holds the original reason
      names_pattern = "^is_(.*)_(proportion|count)$"
    ) %>%
    select(period, all_of(group_col), flag, proportion, count) %>%
    pivot_wider(
      names_from = all_of(group_col),
      values_from = c(proportion, count)
    )

  group_sizes <- flags %>%
    count(period, .data[[group_col]], name = "n") %>%
    pivot_wider(names_from = all_of(group_col), values_from = n)

  results <- reasons_compare_wide %>%
    left_join(group_sizes, by = "period")

  count_a <- results[[paste0("count_", group_a)]]
  count_b <- results[[paste0("count_", group_b)]]
  n_a <- results[[as.character(group_a)]]
  n_b <- results[[as.character(group_b)]]

  results %>%
    mutate(
      diff = .data[[paste0("proportion_", group_a)]] -
        .data[[paste0("proportion_", group_b)]],
      p_value = mapply(
        function(xa, xb, na, nb) stats::prop.test(x = c(xa, xb), n = c(na, nb))$p.value,
        count_a, count_b, n_a, n_b
      )
    ) %>%
    group_by(across(any_of(if (adjust_within_period) "period"))) %>%
    mutate(p_adj = stats::p.adjust(p_value, method = "BH")) %>%
    ungroup() %>%
    arrange(desc(abs(diff)))
}

#' Ratio between the reason counts of two groups in each period
#'
#' Fits `count_<group_a> ~ count_<group_b> - 1` per period and returns the
#' inverse of the slope, i.e. how many `group_b` retractions there are per
#' `group_a` retraction.
#'
#' @param results Output of [compare_reason_groups()].
#' @inheritParams compare_reason_groups
#' @return A named numeric vector with one ratio per period.
#' @export
group_count_ratios <- function(results, group_a = "United Kingdom",
                               group_b = "Other OECD") {
  formula <- stats::as.formula(
    sprintf("`count_%s` ~ `count_%s` - 1", group_a, group_b)
  )
  periods <- unique(results$period)
  ratios <- vapply(periods, function(p) {
    fit <- stats::lm(formula, data = filter(results, period == p))
    as.numeric(1 / stats::coef(fit))
  }, numeric(1))
  stats::setNames(ratios, periods)
}

#' Flag reasons with low counts and recompute adjusted p-values without them
#'
#' A reason is low count when `ratio * count_<group_a> + count_<group_b>` is
#' below `threshold`, with `ratio` from [group_count_ratios()]. Adds the
#' columns `significant`, `low_count`, `p_adj_filtered` (BH adjustment over
#' non low-count reasons only) and `significant_filtered`.
#'
#' Use the same `adjust_within_period` as in [compare_reason_groups()], so
#' that `p_adj` and `p_adj_filtered` are adjusted over the same periods.
#'
#' @param results Output of [compare_reason_groups()].
#' @param ratios Output of [group_count_ratios()].
#' @inheritParams compare_reason_groups
#' @param adjust_within_period If `TRUE` (default), `p_adj_filtered` is
#'   adjusted separately within each period; if `FALSE`, over the non
#'   low-count reasons of all the periods together.
#' @param threshold Minimum adjusted total count.
#' @param alpha Significance level.
#' @return `results` with the added columns.
#' @export
flag_low_counts <- function(results, ratios, group_a = "United Kingdom",
                            group_b = "Other OECD", threshold = 500,
                            alpha = 0.05, adjust_within_period = TRUE) {
  results %>%
    mutate(
      significant = p_adj < alpha,
      low_count = unname(ratios[period]) * .data[[paste0("count_", group_a)]] +
        .data[[paste0("count_", group_b)]] < threshold
    ) %>%
    group_by(across(any_of(if (adjust_within_period) "period"))) %>%
    mutate(
      p_adj_filtered = NA_real_,
      p_adj_filtered = replace(
        p_adj_filtered,
        !low_count,
        stats::p.adjust(p_value[!low_count], method = "BH")
      )
    ) %>%
    ungroup() %>%
    mutate(significant_filtered = p_adj_filtered < alpha)
}

#' Significant reasons in long format, ready for [plot_significant_reasons()]
#'
#' @param results Output of [compare_reason_groups()] (optionally passed
#'   through [flag_low_counts()]).
#' @inheritParams compare_reason_groups
#' @param labels Names for the two groups in the plot legend.
#' @param p_col Column with the adjusted p-values to use.
#' @param alpha Significance level.
#' @param exclude_low_count Drop reasons flagged by [flag_low_counts()].
#' @param min_total_count If not `NULL`, keep only reasons whose combined
#'   count across both groups is greater than this value.
#' @return A long tibble with `period`, `flag`, `group` and `proportion`.
#' @export
significant_reasons_long <- function(results, group_a = "United Kingdom",
                                     group_b = "Other OECD",
                                     labels = c(group_a, group_b),
                                     p_col = "p_adj", alpha = 0.05,
                                     exclude_low_count = FALSE,
                                     min_total_count = NULL) {
  prop_a <- paste0("proportion_", group_a)
  prop_b <- paste0("proportion_", group_b)

  sig <- results %>%
    filter(!is.na(p_adj), .data[[p_col]] < alpha)
  if (exclude_low_count) {
    sig <- filter(sig, !low_count)
  }
  if (!is.null(min_total_count)) {
    sig <- filter(
      sig,
      .data[[paste0("count_", group_a)]] + .data[[paste0("count_", group_b)]] >
        min_total_count
    )
  }

  sig %>%
    mutate(flag = reorder_within(flag, abs(diff), period)) %>%
    select(period, flag, !!labels[1] := all_of(prop_a),
           !!labels[2] := all_of(prop_b)) %>%
    pivot_longer(
      all_of(labels),
      names_to = "group",
      values_to = "proportion"
    )
}

#' Yearly proportion of retractions citing each of the top reasons
#'
#' Computes, for each year, the proportion of retractions that cite each
#' retraction reason. A retraction citing several reasons counts once for
#' each of them, so proportions within a year can add up to more than one.
#' The reasons kept are those ranked in the top `n_top` of at least one
#' year (all reasons if `n_top = NULL`), restricted to `reasons_list` if
#' given; their proportions are then returned for every year. Proportions
#' are always relative to all the retractions of the year, so they do not
#' depend on which reasons are kept.
#'
#' @param retraction_data Output of [load_retraction_data()]. Rows are
#'   de-duplicated by `Record ID`, so the one-row-per-country format is fine.
#' @param n_top Number of top reasons selected in each year, or `NULL` to
#'   keep every reason.
#' @param year_col Year column to use, `"publication_year"` (the default) or
#'   `"retraction_year"`.
#' @param min_retractions_per_year Years with fewer retractions are dropped,
#'   as their top reasons are dominated by noise.
#' @param year_limits Optional length-2 vector with the first and last year.
#' @param exclude_reasons Optional character vector of reasons to ignore
#'   (e.g. administrative notices).
#' @param reasons_list Optional character vector of reasons to return. A
#'   reason in the list that is never cited gets a proportion of 0.
#' @return A tibble with columns `year`, `Reason`, `n` (retractions citing
#'   the reason), `total` (retractions that year) and `proportion`.
#' @export
compute_top_reasons_over_time <- function(retraction_data,
                                          n_top = 3,
                                          year_col = "publication_year",
                                          min_retractions_per_year = 100,
                                          year_limits = NULL,
                                          exclude_reasons = NULL,
                                          reasons_list = NULL) {
  counts <- yearly_reason_counts(retraction_data, year_col,
                                 min_retractions_per_year, year_limits,
                                 exclude_reasons)
  # Accept a list of reasons too, e.g. list("Error in Data", "Removed")
  if (!is.null(reasons_list)) {
    reasons_list <- as.character(unlist(reasons_list))
  }
  if (is.null(n_top) && !is.null(reasons_list)) {
    reasons <- reasons_list
  } else {
    reasons <- top_reasons_per_year(counts$reason_counts, n_top)
    if (!is.null(reasons_list)) {
      reasons <- intersect(reasons, reasons_list)
    }
  }

  # Years in which a selected reason does not appear get a proportion of 0
  counts$reason_counts %>%
    filter(Reason %in% reasons) %>%
    tidyr::complete(year = counts$totals$year, Reason = reasons,
                    fill = list(n = 0L)) %>%
    select(-total) %>%
    left_join(counts$totals, by = "year") %>%
    mutate(proportion = n / total) %>%
    arrange(year, desc(proportion))
}

#' The most cited retraction reasons over a whole period
#'
#' Unlike the per-year selection of [compute_top_reasons_over_time()], this
#' returns a single list: the `n` reasons cited by most retractions across
#' all years in `year_limits` together. Each retraction counts once per
#' reason, however many rows it has.
#'
#' @param n Number of reasons to return.
#' @inheritParams compute_top_reasons_over_time
#' @return A character vector of reasons, from most to least cited.
#' @export
top_reasons_overall <- function(retraction_data, n = 10,
                                year_col = "publication_year",
                                year_limits = NULL,
                                exclude_reasons = NULL) {
  yearly_reason_counts(retraction_data, year_col, 0, year_limits,
                       exclude_reasons)$reason_counts %>%
    group_by(Reason) %>%
    summarise(retractions = sum(.data$n), .groups = "drop") %>%
    arrange(desc(retractions), Reason) %>%
    pull(Reason) %>%
    utils::head(n)
}

#' Yearly proportion of retractions citing each reason, per country
#'
#' For each country in `country_list` and each year between `yearmin` and
#' `yearmax`, computes the proportion of that country's retractions citing
#' each reason in `reasons`, as in [compute_top_reasons_over_time()].
#' Proportions are relative to all the retractions of the country in the
#' year, so a retraction citing several reasons counts once for each of
#' them. A paper with authors in several countries counts for each country.
#' Years without retractions in a country are not returned.
#'
#' @param retraction_data Output of [load_retraction_data()].
#' @param country_list Character vector of countries, or a data frame with a
#'   `Country` column (e.g. a [dplyr::count()] of retractions by country).
#' @param reasons Character vector (or list) of reasons to return, or `NULL`
#'   for every reason. A reason never cited gets a proportion of 0.
#' @param yearmin,yearmax First and last year (inclusive).
#' @inheritParams compute_top_reasons_over_time
#' @return A tibble with columns `Country`, `year`, `Reason`, `n`
#'   (retractions citing the reason), `total` (retractions that year) and
#'   `proportion`.
#' @export
calculate_proportion_of_retractions_per_year <- function(retraction_data,
                                                         country_list,
                                                         reasons = NULL,
                                                         yearmin = NULL,
                                                         yearmax = NULL,
                                                         year_col = "publication_year") {
  if (is.data.frame(country_list)) {
    country_list <- country_list$Country
  }
  year_limits <- c(
    if (is.null(yearmin)) -Inf else yearmin,
    if (is.null(yearmax)) Inf else yearmax
  )

  bind_rows(lapply(stats::setNames(country_list, country_list), function(country) {
    compute_top_reasons_over_time(
      filter(retraction_data, Country == country),
      n_top = NULL,
      year_col = year_col,
      min_retractions_per_year = 0,
      year_limits = year_limits,
      reasons_list = reasons
    )
  }), .id = "Country")
}

#' Yearly proportion of retractions citing each reason, per publisher
#'
#' For each publisher in `publisher_list` and each year between `yearmin` and
#' `yearmax`, computes the proportion of that publisher's retractions citing
#' each reason in `reasons`, as in [compute_top_reasons_over_time()].
#' Proportions are relative to all the retractions of the publisher in the
#' year, so a retraction citing several reasons counts once for each of
#' them. Years without retractions for a publisher are not returned.
#'
#' @param retraction_data Output of [load_retraction_data()].
#' @param publisher_list Character vector of publishers, or a data frame with
#'   a `Publisher` column (e.g. the output of
#'   [count_number_of_retractions_per_column()] for `"Publisher"`).
#' @param reasons Character vector (or list) of reasons to return, or `NULL`
#'   for every reason. A reason never cited gets a proportion of 0.
#' @param yearmin,yearmax First and last year (inclusive).
#' @inheritParams compute_top_reasons_over_time
#' @return A tibble with columns `Publisher`, `year`, `Reason`, `n`
#'   (retractions citing the reason), `total` (retractions that year) and
#'   `proportion`.
#' @export
calculate_proportion_of_retractions_per_year_by_publisher <- function(retraction_data,
                                                                      publisher_list,
                                                                      reasons = NULL,
                                                                      n_top_reasons = NULL,
                                                                      yearmin = NULL,
                                                                      yearmax = NULL,
                                                                      year_col = "publication_year") {
  if (is.data.frame(publisher_list)) {
    publisher_list <- publisher_list$Publisher
  }
  year_limits <- c(
    if (is.null(yearmin)) -Inf else yearmin,
    if (is.null(yearmax)) Inf else yearmax
  )

  # TODO: I added n_top_reasons that may conflict with reasons if used in the wrong way. Consider a warning and a default solution

  bind_rows(lapply(stats::setNames(publisher_list, publisher_list), function(publisher) {
    compute_top_reasons_over_time(
      filter(retraction_data, Publisher == publisher),
      n_top = n_top_reasons,
      year_col = year_col,
      min_retractions_per_year = 0,
      year_limits = year_limits,
      reasons_list = reasons
    )
  }), .id = "Publisher")
}

#' Number of retracted papers per value of a column
#'
#' A paper can appear in several rows (e.g. one per author country), so each
#' `Record ID` is counted once per value of the column.
#'
#' @param retraction_data Output of [load_retraction_data()].
#' @param column_name Column to count by, e.g. `"Publisher"` or `"Journal"`.
#' @param year_limits Optional length-2 vector with the first and last year
#'   (inclusive) of the retractions counted. Retractions without a year are
#'   then left out. All retractions if `NULL`.
#' @param year_col Year column used by `year_limits`, `"publication_year"`
#'   (the default) or `"retraction_year"`.
#' @return A tibble with one row per value of `column_name` and a column
#'   `retractions` with the number of distinct `Record ID`s, sorted from the
#'   most to the least retractions.
#' @export
count_number_of_retractions_per_column <- function(retraction_data, column_name,
                                                   year_limits = NULL,
                                                   year_col = "publication_year") {
  if (!is.null(year_limits)) {
    retraction_data <- retraction_data %>%
      filter(.data[[year_col]] >= year_limits[1],
             .data[[year_col]] <= year_limits[2])
  }
  retraction_data %>%
    distinct(.data$`Record ID`, .data[[column_name]]) %>%
    count(.data[[column_name]], name = "retractions", sort = TRUE)
}

#' Top retraction reasons shared, or not, by two datasets
#'
#' Selects in each dataset the reasons ranked in the top `n_top` of at least
#' one year (as in [compute_top_reasons_over_time()]) and compares the two
#' sets of reasons.
#'
#' @param retraction_data_a,retraction_data_b Two outputs of
#'   [load_retraction_data()], or subsets of it (e.g. one per country group).
#' @inheritParams compute_top_reasons_over_time
#' @return A list with three sorted character vectors:
#'   * `overlapping`: top reasons in both datasets.
#'   * `only_in_a`: top reasons in `retraction_data_a` but not in
#'     `retraction_data_b`.
#'   * `only_in_b`: top reasons in `retraction_data_b` but not in
#'     `retraction_data_a`.
#' @export
find_top_overlapping_reasons <- function(retraction_data_a,
                                         retraction_data_b,
                                         n_top = 3,
                                         year_col = "publication_year",
                                         min_retractions_per_year = 100,
                                         year_limits = NULL,
                                         exclude_reasons = NULL) {
  top_reasons <- lapply(list(retraction_data_a, retraction_data_b), function(data) {
    counts <- yearly_reason_counts(data, year_col, min_retractions_per_year,
                                   year_limits, exclude_reasons)
    top_reasons_per_year(counts$reason_counts, n_top)
  })

  list(
    overlapping = sort(intersect(top_reasons[[1]], top_reasons[[2]])),
    only_in_a = sort(setdiff(top_reasons[[1]], top_reasons[[2]])),
    only_in_b = sort(setdiff(top_reasons[[2]], top_reasons[[1]]))
  )
}

# Number of retractions citing each reason per year (`reason_counts`, with
# columns year, Reason, n, total) and number of retractions per year
# (`totals`). Rows are de-duplicated by Record ID, and years with fewer than
# `min_retractions_per_year` retractions are dropped.
yearly_reason_counts <- function(retraction_data, year_col,
                                 min_retractions_per_year, year_limits,
                                 exclude_reasons) {
  retractions <- retraction_data %>%
    distinct(`Record ID`, year = .data[[year_col]], Reason) %>%
    filter(!is.na(year))
  if (!is.null(year_limits)) {
    retractions <- retractions %>%
      filter(year >= year_limits[1], year <= year_limits[2])
  }

  totals <- retractions %>%
    count(year, name = "total") %>%
    filter(total >= min_retractions_per_year)

  reason_counts <- retractions %>%
    separate_rows(Reason, sep = ";") %>%
    mutate(Reason = str_trim(Reason)) %>%
    filter(Reason != "", !Reason %in% exclude_reasons) %>%
    distinct() %>%
    count(year, Reason) %>%
    inner_join(totals, by = "year")

  list(reason_counts = reason_counts, totals = totals)
}

# Reasons ranked in the top `n_top` of at least one year (all reasons if
# `n_top` is NULL)
top_reasons_per_year <- function(reason_counts, n_top) {
  if (is.null(n_top)) {
    return(unique(reason_counts$Reason))
  }
  reason_counts %>%
    group_by(year) %>%
    slice_max(n, n = n_top, with_ties = FALSE) %>%
    pull(Reason) %>%
    unique()
}


#' Most frequent retraction reasons over a period
#'
#' Ranks the retraction reasons by the proportion of retractions citing them
#' over all the years in `year_limits` together, and returns the top
#' `n_top`. Unlike [compute_top_reasons_over_time()], which keeps the
#' reasons in the top of any single year, this gives one ranking for the
#' whole period. Retractions are de-duplicated by `Record ID`, and one
#' citing several reasons counts once for each of them.
#'
#' @param retraction_data Output of [load_retraction_data()].
#' @param n_top Number of reasons to return.
#' @param year_limits Optional length-2 vector with the first and last year
#'   (inclusive). All years if `NULL`.
#' @inheritParams compute_top_reasons_over_time
#' @return A character vector with the `n_top` reasons cited in the largest
#'   proportion of retractions, from the most to the least cited.
#' @export
select_top_retraction_reasons <- function(retraction_data,
                                          n_top = 10,
                                          year_limits = NULL,
                                          year_col = "publication_year",
                                          exclude_reasons = NULL) {
  counts <- yearly_reason_counts(retraction_data, year_col,
                                 min_retractions_per_year = 0, year_limits,
                                 exclude_reasons)
  n_retractions <- sum(counts$totals$total)

  counts$reason_counts %>%
    group_by(Reason) %>%
    summarise(proportion = sum(n) / n_retractions, .groups = "drop") %>%
    arrange(desc(proportion), Reason) %>%
    slice_head(n = n_top) %>%
    pull(Reason)
}

#' Retraction reasons not cited in a given year
#'
#' Returns the reasons cited by at least one retraction in
#' `retraction_data` but by none in `year`. This includes reasons that were
#' no longer used by then and reasons first cited after `year`. Reasons are
#' split and cleaned as in [compute_top_reasons_over_time()].
#'
#' @param retraction_data Output of [load_retraction_data()].
#' @param year Year to check.
#' @inheritParams compute_top_reasons_over_time
#' @return A sorted character vector of reasons.
#' @export
find_reasons_not_reported_in_year <- function(retraction_data,
                                              year,
                                              year_col = "publication_year",
                                              exclude_reasons = NULL) {
  reason_counts <- yearly_reason_counts(retraction_data, year_col,
                                        min_retractions_per_year = 0,
                                        year_limits = NULL,
                                        exclude_reasons)$reason_counts
  sort(setdiff(unique(reason_counts$Reason),
               reason_counts$Reason[reason_counts$year == year]))
}

#' One-hot encoding of the retraction reasons, one row per paper
#'
#' Builds a modelling table with one row per retracted paper (`Record ID`),
#' its country class and one 0/1 integer column per retraction reason (1 if
#' the paper cites the reason). Reasons are split and cleaned as in
#' [compute_top_reasons_over_time()], and their column names are made
#' syntactic with [janitor::make_clean_names()] (e.g. `"Paper Mill"` becomes
#' `paper_mill`) so that they can be used in model formulas. Papers without
#' any reason have 0 in every reason column.
#'
#' @param retraction_data Output of [load_retraction_data()], or a subset of
#'   it (e.g. without mass retractions).
#' @param country_col Column with the class of each paper. It must have a
#'   single value per paper, as `country_class` does (see
#'   [add_paper_country_class()]).
#' @return A tibble with columns `Record ID`, `country_col` and one column
#'   per reason, sorted alphabetically. The `"reasons"` attribute maps each
#'   column name to its reason text.
#' @export
one_hot_encoding_reasons_and_country_type <- function(retraction_data,
                                                      country_col = "country_class") {
  papers <- distinct(retraction_data, `Record ID`, .data[[country_col]])
  if (anyDuplicated(papers$`Record ID`)) {
    stop("`", country_col, "` has several values for some papers; ",
         "use a column with one value per paper, such as `country_class`.")
  }

  paper_reasons <- retraction_data %>%
    distinct(`Record ID`, Reason) %>%
    separate_rows(Reason, sep = ";") %>%
    mutate(Reason = str_trim(Reason)) %>%
    filter(!is.na(Reason), Reason != "") %>%
    distinct()
  reasons <- sort(unique(paper_reasons$Reason))
  column_names <- stats::setNames(janitor::make_clean_names(reasons), reasons)

  encoded <- paper_reasons %>%
    mutate(Reason = factor(column_names[Reason], levels = column_names),
           value = 1L) %>%
    pivot_wider(id_cols = `Record ID`, names_from = Reason, values_from = value,
                values_fill = 0L, names_expand = TRUE)

  result <- papers %>%
    left_join(encoded, by = "Record ID") %>%
    mutate(across(all_of(unname(column_names)), ~ coalesce(.x, 0L)))
  attr(result, "reasons") <- stats::setNames(names(column_names), column_names)
  result
}

#' Remove some retraction reasons, keeping the papers
#'
#' Deletes `reasons` from the `;`-separated `Reason` of every paper, so that
#' they are not counted in any reason analysis, while the papers themselves
#' are kept (and still count in the totals). A paper whose only reasons are
#' in `reasons` is left with an empty `Reason`. Other columns derived from the
#' reasons, such as the reason group flags and `ReasonGroups`, are not
#' changed.
#'
#' @param retraction_data Output of [load_retraction_data()].
#' @param reasons Character vector (or list) of reasons to remove.
#' @return `retraction_data` with the same rows and the `reasons` removed
#'   from `Reason`.
#' @export
remove_retraction_reasons <- function(retraction_data, reasons) {
  reasons <- as.character(unlist(reasons))
  retraction_data$Reason <- vapply(
    strsplit(retraction_data$Reason, ";", fixed = TRUE),
    function(paper_reasons) {
      if (length(paper_reasons) == 1 && is.na(paper_reasons)) return(NA_character_)
      kept <- paper_reasons[!str_trim(paper_reasons) %in% c(reasons, "")]
      if (length(kept) == 0) "" else paste0(kept, ";", collapse = "")
    },
    character(1))
  retraction_data
}

#' Reasons of a reason group
#'
#' @param group Name of the reason group (e.g. `"Mechanism"`).
#' @param reason_groupings_path Path to the CSV mapping each retraction
#'   reason to a reason group, as in [load_retraction_data()].
#' @param invert If `TRUE`, returns instead the reasons of every other group,
#'   leaving out any reason that is also in `group`.
#' @return Character vector with the reasons of `group` (or, with
#'   `invert = TRUE`, of all the other groups).
#' @export
reasons_in_group <- function(group,
                             reason_groupings_path = "data/retraction_reason_groupings.csv",
                             invert = FALSE) {
  groupings <- readr::read_csv(reason_groupings_path, show_col_types = FALSE,
                               col_types = RETRACTION_REASON_GROUPINGS_TYPES)
  if (!group %in% groupings$Group) {
    stop("Unknown reason group `", group, "`. Available groups: ",
         paste(unique(groupings$Group), collapse = ", "))
  }
  group_reasons <- unique(groupings$Reason[groupings$Group == group])
  if (invert) {
    return(setdiff(unique(groupings$Reason), group_reasons))
  }
  group_reasons
}
