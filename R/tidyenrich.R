# Main Interface ----------------------------------------------------------

#' Run enrichment (Fisher's exact tests) for multiple binary features
#'
#' Computes 2x2 contingency tables between a **binary outcome** (`col_group`)
#' and each **binary feature** listed in `col_features`, then runs
#' [stats::fisher.test()] for each feature. Results can be returned either as
#' a tidy `data.frame` (one row per feature) or as a named `list` of `htest`
#' objects (one per feature).
#'
#' The odds ratio (OR) returned by `fisher.test()` is interpreted on the
#' oriented contingency table as:
#' \deqn{ OR = (a/c) / (b/d) = (a \* d) / (b \* c), }
#' i.e., the odds of the first row level given the first column level
#' relative to the second row/column levels. See the `odds_ratio_explained`
#' field in the tidy output for a human-readable sentence built from the
#' actual row/column level names.
#'
#' @param data A data frame containing the outcome and feature columns.
#' @param col_group A scalar character string giving the **binary outcome**
#'   column name (e.g. `"Survived"`). Must have exactly two distinct values.
#' @param col_features A character vector of **binary feature** column names
#'   to test against `col_group`. Each must have exactly two distinct values.
#' @param alternative Character string passed to [stats::fisher.test()]
#'   specifying the alternative hypothesis. One of `"two.sided"`,
#'   `"greater"`, or `"less"`. Default `"two.sided"`.
#' @param output Return type. One of `"data.frame"` or `"list"`.
#'   - `"data.frame"` (default): returns one tidy row per feature with
#'     p-value, OR, confidence interval, FDR, and contingency annotations.
#'   - `"list"`: returns a named list of `htest` objects as produced by
#'     [stats::fisher.test()], each augmented with an `"explanation"` attribute.
#' @param primary_group_level Optional level of `col_group` to place in the
#'   first row of each contingency table. This controls the orientation of the
#'   odds ratio and the interpretation of `"greater"` and `"less"`. If `NULL`,
#'   the default level order is used. 
#'    The explanation field will be updated accordingly.
#'
#' @returns
#' If `output = "data.frame"`, a `data.frame` with one row per feature and the
#' following columns:
#' \itemize{
#'   \item `element` — feature name (list name).
#'   \item `p.value` — Fisher exact test p-value.
#'   \item `odds_ratio` — estimated OR (conditional MLE).
#'   \item `conf_level` — confidence level used for the interval.
#'   \item `conf.int.lower`, `conf.int.upper` — OR confidence interval bounds.
#'   \item `null.value` — null OR (always 1).
#'   \item `alternative` — alternative hypothesis used.
#'   \item `odds_ratio_explained` — text describing the OR meaning using actual levels.
#'   \item `p.value_explained` — text describing what the p value represents.
#'   \item `group` — name of the outcome column (`col_group`).
#'   \item `feature` — current feature name.
#'   \item `group_numerator`, `group_denominator` — the two levels of `col_group`
#'         in the oriented table (row 1 and row 2 respectively).
#'   \item `feature_numerator`, `feature_denominator` — the two levels of the
#'         feature (column 1 and column 2 respectively).
#'   \item `tally_a`, `tally_b`, `tally_c`, `tally_d` — cell counts of the oriented 2x2 table.
#'   \item `a`, `b`, `c`, `d` — human-readable labels for each cell
#'         (e.g., `"Survived & Female"`).
#'   \item `fdr` — Benjamini–Hochberg adjusted p-value across features.
#' }
#'
#' If `output = "list"`, a named `list` of `htest` objects (one per feature)
#' as returned by [stats::fisher.test()], each with an `"explanation"` attribute
#' giving a one-line interpretation of the OR for that feature.
#'
#' @section Assumptions:
#' * `col_group` and each `col_features` column are binary (exactly two levels).
#' * Internally, levels are taken as-is from the data. The first level of the
#'   outcome becomes the first row (numerator row) and the first level of the
#'   feature becomes the first column (numerator column) when composing the OR.
#'   The `odds_ratio_explained` field spells this out for each feature.
#'
#' @seealso [plot_forest()]
#'
#' @export
#'
#' @examples
#' # Start with a tidy dataset (package helper)
#' titanic <- load_titanic_data()
#'
#' # Enrich: is Sex and Age associated with survival?
#' enrichments <- tidyenrich(
#'   data = titanic,
#'   col_group = "Survived",
#'   col_features = c("Age", "Sex")
#' )
#' enrichments
#'
#' # Visualise as a forest plot (if you provide plot_forest())
#' # plot_forest(enrichments)
tidyenrich <- function(data, col_group, col_features, alternative = "two.sided",primary_group_level = NULL, output = c("data.frame", "list")){

  # Assertions
  output <- rlang::arg_match(output)

  if (length(col_features) == 0) stop("`col_features` must contain at least one column name.")

  # Compute contingencies
  ls_contingencies <- create_contingency_tables(data, col_group, col_features, primary_group_level = primary_group_level)

  # Run Fisher Tests
  ls_fisher <- compute_fisher_tests(ls_contingencies, alternative = alternative)

  # Return list
  if(output == "list")
    return(ls_fisher)

  # Convert to data.frame
  df_fisher <- fishers_to_df(ls_fisher)

  # Convert contingencies to tidy form
  df_contingencies <- flatten_contingencies(ls_contingencies)

  # Bind columns
  df_fisher <- cbind(df_fisher, df_contingencies)

  # Add group column
  df_fisher[["group"]] <- col_group

  return(df_fisher)
  # OR = increased increased risk of survival = NO given gender = Female
}



## Data Loading ------------------------------------------------------------

#' Load titanic data
#'
#' @returns data.frame of tidy titanic data.frame
#' @export
#'
#' @examples
#' load_titanic_data()
load_titanic_data <- function(){
  path = system.file("titanic.csv", package = "tidyenrich")
  df = utils::read.csv(path)
  df$Survived[df$Survived == "No"] <- "Died"
  df$Survived[df$Survived == "Yes"] <- "Survived"
  return(df)
}



load_titanic_count_data <- function(){
  df_titanic <- load_titanic_data()
  table(df_titanic$Age, df_titanic$Survived)
}


## Contingencies and Fisher Test -------------------------------------------

#' Create contingency tables
#'
#' Creates one 2 x 2 contingency table for each binary feature against a
#' binary grouping variable.
#'
#' @param data A data frame containing the variables.
#' @param col_group Name of the binary variable placed in the table rows.
#' @param col_features Names of binary variables placed in the table columns.
#' @param primary_group_level Optional level of `col_group` to place first.
#'
#' @return A named list of 2 x 2 contingency tables, one per feature.
#' 
#' @export
create_contingency_tables <- function(data, col_group, col_features, primary_group_level = NULL){

  assertions::assert_dataframe(data)
  assertions::assert_string(col_group)
  assertions::assert_character(col_features)
  assertions::assert_names_include(data, col_features)

  group <- as.character(stats::na.omit(data[[col_group]]))
  if(!is.null(primary_group_level)) assertions::assert_one_of(primary_group_level, group)
  group <- c(primary_group_level, setdiff(group, primary_group_level))
  n_group_lvls <- length(unique(group))
  assertions::assert_equal(n_group_lvls, y = 2, msg = "col_group must only have 2 values, not {n_group_lvls}")

  ls_contingency_tables = lapply(
    col_features, function(cur_feature){
      # Check current feature col has only 2 values
      n_lvls <- length(unique(stats::na.omit(data[[cur_feature]])))
      assertions::assert_equal(n_lvls, y = 2, msg = "{cur_feature} column must have exactly 2 values, not {n_lvls}")
      tbl <- table(data[[col_group]], data[[cur_feature]], useNA = "no")

      # If logical variable, ensure TRUE is first
      if(all(c("TRUE", "FALSE") %in% colnames(tbl)))
        tbl <- tbl[,c("TRUE", "FALSE"),drop=FALSE]

      if(all(c("TRUE", "FALSE") %in% rownames(tbl))){
        tbl <- tbl[c("TRUE", "FALSE"),,drop=FALSE]
      }

      # Override if primary_group_level is supplied
      if(!is.null(primary_group_level)){
       tbl <- tbl[group, , drop=FALSE]
      }

      # Embed group & feature as attributes
      attr(tbl, "group") <- col_group
      attr(tbl, "feature") <- cur_feature

      # Add counts of missing values in each col
      attr(tbl, "n_missing_group") <- sum(is.na(data[[col_group]]))
      attr(tbl, "n_missing_feature") <- sum(is.na(data[[cur_feature]]))

      return(tbl)
    }
  )
  names(ls_contingency_tables) <- col_features
  return(ls_contingency_tables)
}


#' Run Fisher's exact tests on contingency tables
#'
#' Applies [stats::fisher.test()] to each element of a named list of 2x2
#' contingency tables.
#'
#' @param contingency_tables A named list of 2x2 contingency tables
#'   (e.g. from [create_contingency_tables()]).
#' @param alternative Character string specifying the alternative hypothesis;
#'   one of `"two.sided"`, `"greater"`, or `"less"`. Default is `"two.sided"`.
#'
#' @return A named list of `htest` objects (results of [stats::fisher.test()]),
#'   each with an `"explanation"` attribute describing the odds ratio.
#'
#' @export
#'
#' @examples
#' tbls <- create_contingency_tables(load_titanic_data(),
#'                                   col_group = "Survived",
#'                                   col_features = "Sex")
#' compute_fisher_tests(tbls)
compute_fisher_tests <- function(contingency_tables, alternative = "two.sided"){
  assertions::assert_list(contingency_tables)
  assertions::assert_non_null(names(contingency_tables), msg = "all contingency tables in list `contingency_tables` must be named")
  assertions::assert_no_missing(names(contingency_tables), msg = "all contingency tables in list `contingency_tables` must be named")

  if(length(alternative) > 1 || !alternative %in% c("two.sided", "greater", "less")){
    stop("'alternative' must be one of 'two.sided', 'greater', or 'less', not [", paste0(as.character(alternative), collapse = ","), "]")
  }

  # Grab elements
  elements <- names(contingency_tables)
  
  # If contingencies list is empty return empty dataframe
  if(length(contingency_tables) == 0) stop("No contingency tables in `contingency_tables` argument of `compute_fisher_tests`")


  # Validate input
  if (is.null(elements) || any(nchar(elements) == 0)) {
    stop("`input_list` must be a named list with no unnamed elements")
  }

  # Check each contingency table is sensible
  for(contingency_table in contingency_tables) {
    if(!is.matrix(contingency_table)) stop("contingency tables must be a matrix")
    if(!is.numeric(contingency_table)) stop("contingency tables must be a numeric matrix")
    if(ncol(contingency_table) < 2) stop("contingency tables must have >=2 columns")
    if(nrow(contingency_table) < 2) stop("contingency tables must have >=2 rows")
    if(is.null(colnames(contingency_table))) stop("contingency tables must have column names")
    if(!all(nzchar(colnames(contingency_table)))) stop("contingency tables must have column names")
    if(is.null(rownames(contingency_table))) stop("contingency tables must have row names")
    if(!all(nzchar(rownames(contingency_table)))) stop("contingency tables must have row names")
  }

  # Run fisher test
  ls_fisher <- lapply(contingency_tables, function(tbl){
    # Run fisher tst
    fisher <- stats::fisher.test(x = tbl, alternative = alternative)
    # Explain the odds ratio
    attr(fisher, "explanation") <- explain_odds_ratio(tbl)
    # Explain the p.value
    attr(fisher, "p_explanation") <- explain_p_value(group = attr(tbl, "group"), feature = attr(tbl, "feature"), alternative = alternative)
    return(fisher)
  })


  # Inherit names from contingency_tables list
  names(ls_fisher) <- names(contingency_tables)

  # Return list of fisher models
  return(ls_fisher)
}




## Utils -------------------------------------------------------------------
fisher_to_df <- function(fisher){
  if(!"htest" %in% class(fisher)) stop("expected the results of a fisher test, got a ", class(fisher))
  df <- data.frame(
    p.value = pluck(fisher, "p.value"),
    odds_ratio = pluck(fisher, "estimate"),
    conf_level = null_to_na(attr(pluck(fisher, "conf.int"), "conf.level")),
    conf.int.lower = pluck(fisher, "conf.int")[1],
    conf.int.upper = pluck(fisher, "conf.int")[2],
    null.value = pluck(fisher, "null.value"),
    alternative = pluck(fisher, "alternative"),
    odds_ratio_explained = null_to_na(attributes(fisher)[["explanation"]]),
    p.value_explained = null_to_na(attributes(fisher)[["p_explanation"]])
  )

  rownames(df) <- NULL

  if(nrow(df) == 0) stop("fisher_to_df should never return an empty dataframe. Please create a new issue on github")
  return(df)
}

# Convert a list of fisher htests to a data.frame
fishers_to_df <- function(ls_fisher){
  # Convert to list of dataframes
  ls_fisher_df <- lapply(ls_fisher, fisher_to_df)

  # Bind rows to create dataframe
  df_fisher <- do.call("rbind", ls_fisher_df)

  # Add fdr / other correction method
  df_fisher[["fdr"]] <- stats::p.adjust(df_fisher[["p.value"]], method = "fdr")

  # Add total present
  # df_fisher <- cbind(df_fisher, df_contingencies, df_sums_cols)

  # Add Element
  df_fisher[["element"]] <- rownames(df_fisher)


  # Put element first
  df_fisher <- df_fisher[,c("element", setdiff(colnames(df_fisher), "element")), drop = FALSE]

  rownames(df_fisher) <- NULL

  return(df_fisher)
}

lpluck <- function(list, value){
  lapply(list, function(element){pluck(element, value)})
}

pluck <- function(x, value){
  if(value %in% c(colnames(x), names(x)))
    x[[value]]
  else
    NA
}


null_to_na <- function(x){
  if(is.null(x)) return(NA) else return(x)
}

explain_odds_ratio <- function(contingency_table){
  paste0("OR: The increase in odds of [",rownames(contingency_table)[1],"] given [", colnames(contingency_table)[1], "]")
}

explain_p_value <- function(group, feature, alternative = c("two.sided", "greater", "less")) {
  alternative <- match.arg(alternative)

  switch(
    alternative,
    two.sided = sprintf("Assuming there is no association between [%s] and [%s] (odds ratio = 1), the p-value is the probability of obtaining, among contingency tables with the same row and column totals, a table at least as incompatible with no association as the observed table, in either direction.", group, feature),
    greater = sprintf("Assuming there is no association between [%s] and [%s] (odds ratio = 1), the p-value is the probability of obtaining, among contingency tables with the same row and column totals, a table showing an association at least as strong as the observed association in the direction of an odds ratio greater than 1.", group, feature),
    less = sprintf("Assuming there is no association between [%s] and [%s] (odds ratio = 1), the p-value is the probability of obtaining, among contingency tables with the same row and column totals, a table showing an association at least as strong as the observed association in the direction of an odds ratio less than 1.", group, feature)
  )
}


explain_odds_ratio_full <- function(contingency_table, col_group, col_features){
  paste0("OR: The increase in odds of [",col_group, "=", rownames(contingency_table)[1], "] given [", col_features, "=", colnames(contingency_table)[1], "]")
}


flatten_contingency <- function(contingency_table){
  rows <- rownames(contingency_table)
  cols <- colnames(contingency_table)

  df_flat <- data.frame(
    group = null_to_na(attr(contingency_table, "group")),
    n_missing_group = attr(contingency_table, "n_missing_group"),
    n_missing_feature = attr(contingency_table, "n_missing_feature"),
    group_numerator = rows[1],
    group_denominator = rows[2],
    feature_numerator = cols[1],
    feature_denominator = cols[2],
    feature = attr(contingency_table, "feature"),
    tally_a = contingency_table[1, 1],
    tally_b = contingency_table[1, 2],
    tally_c = contingency_table[2, 1],
    tally_d = contingency_table[2, 2],
    a = paste0(rows[1], " & ", cols[1]),
    b = paste0(rows[1], " & ", cols[2]),
    c = paste0(rows[2], " & ", cols[1]),
    d = paste0(rows[2], " & ", cols[2])
  )

  return(df_flat)
}

flatten_contingencies <- function(contingency_tables){
  if(!is.list(contingency_tables)) stop("`contingency_tables` must be a list of data.frame / matrix contingency tables")
  ls_flattened_contingencies <- lapply(contingency_tables, flatten_contingency)
  df_contingencies <- do.call("rbind",ls_flattened_contingencies)

  rownames(df_contingencies) <- NULL

  return(df_contingencies)
}


