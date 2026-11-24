# ==== DOCUMENTATION ====

#' Multiple imputation per variable (mimpute)
#'
#' `mimpute()` imputes one or more numeric variables, one at a time, with
#' multiple imputation by chained equations ([mice::mice()]). For each variable
#' a separate imputation model is fitted using only the variable itself and the
#' chosen predictors. The `m` imputations are kept (as `mids` objects) for
#' correct pooling with Rubin's rules, and are additionally combined into one
#' new column per variable (`<var><suffix>`) for descriptive use.
#'
#' The combined column is a convenience: analysing it as if it were observed
#' data ignores the between-imputation variance and gives too narrow confidence
#' intervals. Use [assumptions()] to check the imputations; it also fits the
#' analysis model in each imputed dataset and pools the results with Rubin's
#' rules ([mice::pool()]), which is the correct analysis for inference.
#'
#' @name mimpute
#'
#' @usage mimpute(data, vars, predictors,
#' m = 20, maxit = 10, method = "pmm",
#' combine = c("mean", "median", "first"),
#' round_integers = TRUE, seed = 123,
#' verbose = TRUE, suffix = "_imputation")
#'
#' @param data a data.frame.
#' @param vars character vector of the numeric variables to impute. If named,
#'   the names are used as labels (e.g. `c("Pain at rest" = "nrs_rest90")`).
#' @param predictors character vector of variables used as predictors in the
#'   imputation model (e.g. allocation, stratification variables, baseline
#'   values). Missing values in predictors are imputed as well. A variable is
#'   never used as its own predictor, so other outcomes in `vars` can be
#'   listed as auxiliary predictors.
#' @param m number of imputations (20-50 is usually enough).
#' @param maxit number of iterations; also used for the convergence checks in
#'   [assumptions()].
#' @param method imputation method for the target variable, passed to
#'   [mice::mice()]. Predictive mean matching (`"pmm"`) is recommended.
#' @param combine how the `m` imputations are combined into one column:
#'   `"mean"` (default), `"median"` or `"first"` (the first imputation, i.e.
#'   `mice::complete(imp, 1)`).
#' @param round_integers if `TRUE`, variables where all observed values are
#'   integers (e.g. NRS 0-10) have the combined value rounded to an integer.
#' @param seed seed passed to [mice::mice()]. The global random number
#'   stream is restored afterwards, so calling `mimpute()` does not change
#'   later random draws.
#' @param verbose if `TRUE`, one line per variable is printed.
#' @param suffix suffix of the new columns, e.g. `"prwe_total_imputation"`.
#'
#' @return An object of class `mimpute`; a list with
#' \describe{
#'   \item{data}{`data` with the new `<var><suffix>` columns added.}
#'   \item{mids}{named list with one `mids` object per variable (`NULL` when
#'     the variable had no missing values). Use these with `with()` and
#'     [mice::pool()].}
#'   \item{vars}{the named vector of imputed variables.}
#'   \item{suffix}{the suffix used.}
#'   \item{summary}{data.frame with number and proportion missing per variable.}
#'   \item{settings}{list with the settings used.}
#' }
#'
#' @seealso [assumptions()] for diagnostics of the imputations.
#'
#' @examples
#' \donttest{
#' df <- data.frame(group = rep(c("A", "B"), each = 50),
#'                  age   = round(rnorm(100, 60, 10)),
#'                  score = round(rnorm(100, 50, 10)))
#' df$score[sample(100, 20)] <- NA
#'
#' res <- mimpute(df, c("Score" = "score"),
#'                 predictors = c("group", "age"), m = 5, maxit = 5)
#' res
#' head(res$data)
#'
#' # Diagnostics and pooled analysis (Rubin's rules)
#' chk <- assumptions(res, formula = ~ group, plot = FALSE)
#' chk
#' chk$score$pooled
#' }
#'
#' @aliases print.mimpute
#'
#' @importFrom stats median
#' @export
#
# ==== FUNCTION ====

mimpute <- function(data,
                    vars,
                    predictors,
                    m              = 20,
                    maxit          = 10,
                    method         = "pmm",
                    combine        = c("mean", "median", "first"),
                    round_integers = TRUE,
                    seed           = 123,
                    verbose        = TRUE,
                    suffix         = "_imputation") {

   combine <- match.arg(combine)

   # ---- Input checks --------------------------------------------------------
   if (!is.data.frame(data)) stop("`data` must be a data.frame.", call. = FALSE)
   data <- as.data.frame(data)

   if (missing(predictors) || length(predictors) == 0)
      stop("Specify at least one predictor, e.g. predictors = \"allocation\".",
           call. = FALSE)
   if (!is.character(vars) || length(vars) == 0)
      stop("`vars` must be a (named) character vector of column names.", call. = FALSE)

   if (is.null(names(vars))) names(vars) <- vars
   names(vars)[is.na(names(vars)) | names(vars) == ""] <-
      vars[is.na(names(vars)) | names(vars) == ""]

   if (anyDuplicated(vars))
      stop("Duplicated variables in `vars`: ",
           paste(unique(vars[duplicated(vars)]), collapse = ", "), call. = FALSE)

   missing_cols <- setdiff(c(vars, predictors), names(data))
   if (length(missing_cols) > 0)
      stop("Columns not found in data: ", paste(missing_cols, collapse = ", "),
           call. = FALSE)

   not_num <- vars[!vapply(data[vars], is.numeric, logical(1))]
   if (length(not_num) > 0)
      stop("Only numeric variables can be imputed with mimpute(): ",
           paste(not_num, collapse = ", "), call. = FALSE)

   is_count <- function(z, min) is.numeric(z) && length(z) == 1 && !is.na(z) &&
      z >= min && z == round(z)
   if (!is_count(m, 2))     stop("`m` must be a whole number >= 2.", call. = FALSE)
   if (!is_count(maxit, 1)) stop("`maxit` must be a whole number >= 1.", call. = FALSE)
   if (!is.character(suffix) || length(suffix) != 1 || suffix == "")
      stop("`suffix` must be a non-empty string.", call. = FALSE)

   newcols  <- paste0(vars, suffix)
   existing <- intersect(newcols, names(data))
   if (length(existing) > 0)
      warning("Overwriting existing columns: ", paste(existing, collapse = ", "),
              call. = FALSE)

   # mice() calls set.seed(); restore the user's RNG stream afterwards
   if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
      on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
   } else {
      on.exit(if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
         rm(".Random.seed", envir = globalenv()), add = TRUE)
   }

   # ---- Imputation per variable --------------------------------------------
   out      <- data
   mids     <- stats::setNames(vector("list", length(vars)), vars)
   int_vars <- character(0)
   n_miss   <- integer(length(vars))

   for (i in seq_along(vars)) {
      lab <- names(vars)[i]
      v   <- vars[[i]]

      x      <- data[[v]]
      miss   <- is.na(x)
      obs    <- x[!miss]
      is_int <- length(obs) > 0 && all(abs(obs - round(obs)) < 1e-8)
      if (is_int) int_vars <- c(int_vars, v)
      n_miss[i] <- sum(miss)

      if (length(obs) == 0)
         stop(lab, " (", v, ") has no observed values.", call. = FALSE)

      newcol <- x

      if (any(miss)) {
         preds_v <- setdiff(predictors, v)
         if (length(preds_v) == 0)
            stop(lab, " (", v, "): needs at least one predictor other than itself.",
                 call. = FALSE)
         dfmi   <- data[, c(preds_v, v), drop = FALSE]
         dfmi[] <- lapply(dfmi, function(z) if (is.character(z)) factor(z) else z)

         # mice builds formulas from column names, which fails for names such
         # as "ADOS-2 CSS (14 months)". Impute with safe names, then rename back.
         orig_names  <- names(dfmi)
         safe_names  <- paste0("v", seq_along(orig_names))
         names(dfmi) <- safe_names

         meth <- mice::make.method(dfmi)
         meth[safe_names[length(safe_names)]] <- method

         # mice's own "Number of logged events" warning is replaced by the
         # more specific warning below
         imp <- withCallingHandlers(
            mice::mice(dfmi, m = m, maxit = maxit, method = meth,
                       seed = seed, print = FALSE),
            warning = function(w)
               if (grepl("logged events", conditionMessage(w)))
                  invokeRestart("muffleWarning"))
         imp <- .mids_rename(imp, safe_names, orig_names)

         # Predictors silently dropped by mice (constant / collinear)
         le <- imp$loggedEvents
         if (!is.null(le) && nrow(le) > 0) {
            dropped <- unique(unlist(strsplit(as.character(le$out), ", ")))
            dropped <- dropped[dropped != "" & !is.na(dropped)]
            dropped <- ifelse(dropped %in% safe_names,
                              orig_names[match(dropped, safe_names)], dropped)
            if (length(dropped) > 0)
               warning(lab, " (", v, "): mice removed predictor(s): ",
                       paste(dropped, collapse = ", "),
                       " (constant or collinear).", call. = FALSE)
         }

         imps <- as.matrix(imp$imp[[v]])          # rows = missing obs, cols = m
         vals <- switch(combine,
                        mean   = rowMeans(imps),
                        median = apply(imps, 1, stats::median),
                        first  = imps[, 1])
         if (is_int && round_integers) {
            vals <- round(vals)
            if (is.integer(newcol)) vals <- as.integer(vals)   # keep integer type
         }
         newcol[miss] <- vals

         mids[v] <- list(imp)
      }

      out[[paste0(v, suffix)]] <- newcol

      if (verbose)
         message(sprintf("%-22s %3d/%d missing (%4.1f%%) -> %s%s",
                         lab, sum(miss), length(miss), 100 * mean(miss),
                         paste0(v, suffix),
                         if (is_int && round_integers) " [integer]" else ""))
   }

   summary_tab <- data.frame(Label      = names(vars),
                             Variable   = unname(vars),
                             N          = nrow(data),
                             Missing    = n_miss,
                             Pct        = round(100 * n_miss / nrow(data), 1),
                             New_column = newcols,
                             stringsAsFactors = FALSE)

   res <- list(data     = out,
               mids     = mids,
               vars     = vars,
               suffix   = suffix,
               summary  = summary_tab,
               settings = list(predictors = predictors, m = m, maxit = maxit,
                               method = method, combine = combine,
                               round_integers = round_integers,
                               integer_vars = int_vars, seed = seed))
   class(res) <- "mimpute"
   res
}

#' @rdname mimpute
#' @param x an object of class `mimpute`.
#' @param ... not used.
#' @method print mimpute
#' @export
print.mimpute <- function(x, ...) {
   s <- x$settings
   cat("Multiple imputation (mimpute)\n")
   cat(sprintf("  m = %d, maxit = %d, method = %s, combine = %s, seed = %s\n",
               s$m, s$maxit, s$method, s$combine, format(s$seed)))
   cat("  Predictors:", paste(s$predictors, collapse = ", "), "\n\n")
   tab <- x$summary
   tab$Integer <- ifelse(tab$Variable %in% s$integer_vars & s$round_integers,
                         "yes", "")
   print(tab, row.names = FALSE)
   cat("\nUse assumptions() to check the imputations and get the pooled",
       "analysis (Rubin's rules).\n")
   invisible(x)
}

# Rename the variables of a mids object (safe names used by mice -> original)
.mids_rename <- function(imp, from, to) {
   rn  <- function(z) { i <- match(z, from); z[!is.na(i)] <- to[i[!is.na(i)]]; z }
   rnn <- function(x) { if (!is.null(names(x))) names(x) <- rn(names(x)); x }

   imp$data <- rnn(imp$data)
   imp$imp  <- rnn(imp$imp)
   for (k in c("method", "nmis", "post", "blots", "formulas"))
      if (!is.null(imp[[k]])) imp[[k]] <- rnn(imp[[k]])
   if (!is.null(imp$where)) colnames(imp$where) <- rn(colnames(imp$where))
   if (!is.null(imp$predictorMatrix))
      dimnames(imp$predictorMatrix) <- lapply(dimnames(imp$predictorMatrix), rn)
   if (!is.null(imp$blocks)) {
      ct <- attr(imp$blocks, "calltype")
      imp$blocks <- lapply(rnn(imp$blocks), rn)
      if (!is.null(ct)) attr(imp$blocks, "calltype") <- rnn(ct)
   }
   if (!is.null(imp$visitSequence)) imp$visitSequence <- rn(imp$visitSequence)
   for (k in c("chainMean", "chainVar"))
      if (!is.null(imp[[k]])) dimnames(imp[[k]])[[1]] <- rn(dimnames(imp[[k]])[[1]])
   if (!is.null(imp$loggedEvents) && nrow(imp$loggedEvents) > 0)
      imp$loggedEvents$out <- vapply(strsplit(as.character(imp$loggedEvents$out), ", "),
                                     function(z) paste(rn(z), collapse = ", "),
                                     character(1))
   imp
}
