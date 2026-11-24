# ==== DOCUMENTATION ====

#' Assumption checks for linear regression (assumptions, data.frame method)
#'
#' @description
#' `assumptions()` called with a data.frame as first argument fits one linear
#' model per outcome
#' (`outcome ~ strata + strata.fixed`) and presents the assumption checks in a
#' single figure with three columns:
#'
#' 1. a histogram (with density curve) of the outcome,
#' 2. four small diagnostic plots (residuals vs fitted, normal Q-Q,
#'    scale-location and Cook's distance),
#' 3. a table with formal tests, model-robustness checks and missingness.
#'
#' Several outcomes give one figure each (or one stacked figure with
#' `stack = TRUE`). The function is designed for
#' randomised trials analysed with ANCOVA-type models, where `strata` is the
#' randomisation arm and `strata.fixed` holds stratification factors and
#' baseline covariates.
#'
#' @details
#' The table contains the following rows. Rows with a flag are coloured green
#' (no concern) or red (worth a closer look); the other rows are grey and
#' purely descriptive.
#'
#' * **Global test, Skewness, Kurtosis, Link function, Heteroscedasticity**:
#'   the global validation procedure of Peña & Slate (2006) via
#'   [gvlma::gvlma()]. Flagged at the 5\% level. Omitted with a warning if
#'   gvlma fails for the model.
#' * **Linearity: _covariate_**: one row per numeric covariate in
#'   `strata.fixed` with at least `min.unique` distinct values. F-test of the
#'   linear term against a natural cubic spline with 3 df. Flagged at 5\%.
#' * **Residual SD ratio (arms)**: largest/smallest residual SD across the
#'   arms in `strata`. Flagged if above `sd.ratio.max` (default 2, i.e. a
#'   variance ratio of 4). Unequal residual variance between arms is what
#'   invalidates model-based standard errors under unequal allocation
#'   (Bartlett, 2019).
#' * **Robust/model SE (treatment)**: ratio of the HC3 sandwich standard
#'   error to the model-based standard error for the `strata`
#'   coefficient(s); the ratio furthest from 1 is shown. Flagged if it
#'   deviates from 1 by more than `se.ratio.tol`. A ratio close to 1
#'   indicates that heteroscedasticity or misspecification has little
#'   practical impact on inference for the treatment effect.
#' * **Influential obs (Cook's D > 4/n)**: number and percentage of
#'   observations above the conventional 4/n cut-off. Flagged if any
#'   observation has Cook's distance above 1.
#' * **Floor / ceiling**: percentage of observations at the lower and upper
#'   limit of the outcome (`limits`, default the observed range). Flagged if
#'   either exceeds `floor.ceiling.max` (default 15\%, Terwee et al., 2007).
#' * **Missing overall / outcome / covariates**: coloured green below 5\%,
#'   yellow from 5\% to 20\% and red above 20\% (`miss.limits`). Percentage
#'   and count of rows
#'   in `data` with missing values in any model variable, the outcome, or
#'   any covariate. A row can be missing both outcome and covariates, so
#'   "overall" may be smaller than the sum of the other two.
#'
#' `strata` may be a factor, character, logical or numeric variable. A numeric
#' `strata` with at most 10 distinct values (e.g. 0/1 coding) is treated as
#' categorical for the SD ratio; the model itself uses the variable as given.
#'
#' With large samples the formal tests (in particular skewness and kurtosis)
#' will often be significant for deviations that do not matter in practice.
#' The diagnostic plots and the robust/model SE ratio are usually more
#' informative than the p-values.
#'
#' @param x A data frame (or tibble).
#' @param vars Numeric outcome variables, as a character vector or a (named)
#'   list, e.g. `c(PRWE = "prwe_total")` or
#'   `list(PRWE = "prwe_total", DASH = "dash")`. Names are used as labels;
#'   unnamed elements use the variable name.
#' @param strata Name of the randomisation/grouping variable (the treatment
#'   arm). Optional.
#' @param strata.fixed Character vector of additional covariates to adjust for,
#'   e.g. stratification factors and baseline values.
#' @param tests Type of model. Currently only `"lm"`.
#' @param limits Optional numeric vector of length 2 with the theoretical range
#'   of the outcome (e.g. `c(0, 100)`), used for floor/ceiling effects. Use a
#'   list with one element per outcome (positional, or named by variable or
#'   label) when outcomes have different ranges. Defaults to the observed
#'   range.
#' @param bins Number of histogram bins.
#' @param table.size Font size of the table.
#' @param sd.ratio.max Flag threshold for the residual SD ratio between arms.
#' @param se.ratio.tol Flag tolerance for the robust/model SE ratio.
#' @param floor.ceiling.max Flag threshold (proportion) for floor/ceiling
#'   effects.
#' @param min.unique Minimum number of distinct values for a covariate to be
#'   tested for linearity.
#' @param miss.limits Two proportions for colouring the missingness rows:
#'   green below the first, yellow up to the second and red above it
#'   (default 5\% and 20\%).
#' @param plot Logical; print the figure(s)?
#' @param stack Logical; with several outcomes, combine them into one figure
#'   (stacked rows) instead of printing one figure per outcome.
#' @param ... not used.
#'
#' @return Invisibly, an object of class `assumptions_lm`; a list with
#' \describe{
#'   \item{plot}{The combined patchwork figure (all outcomes stacked).}
#'   \item{plots}{A named list with one patchwork figure per outcome.}
#'   \item{table}{A data frame with all rows for all outcomes, including a
#'     logical `flag_ok` column (`NA` for descriptive rows) and a `level`
#'     column (`"ok"`, `"check"`, `"flag"` or `"info"`).}
#'   \item{models}{A named list of the fitted `lm` objects.}
#'   \item{gvlma}{A named list of the `gvlma` objects (`NULL` if gvlma
#'     failed).}
#' }
#' Use `print()` for the table and `plot()` for the figure(s).
#'
#' @references
#' Peña EA, Slate EH (2006). Global validation of linear model assumptions.
#' *Journal of the American Statistical Association*, 101(473), 341–354.
#'
#' Bartlett JW (2019). Robustness of ANCOVA in randomised trials with unequal
#' randomisation. *arXiv:1905.08693*.
#'
#' Ye T, Shao J, Yi Y, Zhao Q (2020). Toward better practice of covariate
#' adjustment in analyzing randomized clinical trials. *arXiv:2009.11828*.
#'
#' Terwee CB, et al. (2007). Quality criteria were proposed for measurement
#' properties of health status questionnaires. *Journal of Clinical
#' Epidemiology*, 60(1), 34–42.
#'
#' Cook RD, Weisberg S (1982). *Residuals and Influence in Regression*.
#' Chapman & Hall.
#'
#' European Medicines Agency (2015). Guideline on adjustment for baseline
#' covariates in clinical trials. EMA/CHMP/295050/2013.
#'
#' @examples
#' \dontrun{
#' assumptions(df, strata = "rand", vars = c(PRWE = "prwe_total"),
#'             tests = "lm", strata.fixed = "site", limits = c(0, 100))
#'
#' # A named list of outcomes: one figure per outcome, no loop needed
#' tblsecc <- list(PRWE = "prwe_total", DASH = "dash_total")
#' assumptions(df, vars = tblsecc, strata = "rand", strata.fixed = "site")
#'
#' # Several outcomes in one stacked figure (fig.height = 4 per outcome)
#' res <- assumptions(df, strata = "allocation",
#'                    vars = c(`KIDSCREEN week 16` = "KIDSCREEN_d_16",
#'                             `KIDSCREEN week 32` = "KIDSCREEN_d_32"),
#'                    strata.fixed = c("strata_age", "strata_cybocs",
#'                                     "KIDSCREEN_d_0"),
#'                    stack = TRUE)
#' res                      # table
#' plot(res)                # figure(s)
#' knitr::kable(res$table)
#' }
#'
#' @importFrom ggplot2 ggplot aes geom_histogram geom_density geom_point
#'   geom_smooth geom_hline geom_segment stat_qq stat_qq_line stat_summary labs
#'   theme_minimal theme element_text element_blank margin after_stat
#' @importFrom patchwork wrap_plots wrap_elements plot_annotation
#' @importFrom ggplot2 .data
#' @importFrom stats lm reformulate fitted residuals rstandard cooks.distance
#'   model.matrix nobs anova complete.cases coef vcov sd terms
#' @importFrom utils capture.output
#' @importFrom splines ns
#' @seealso [assumptions()] for the generic and the `mimpute` method.
#' @method assumptions data.frame
#' @export
#
# ==== FUNCTION ====

assumptions.data.frame <- function(x, vars, strata = NULL, strata.fixed = NULL,
                                   tests = "lm", limits = NULL, bins = 20,
                                   table.size = 7, sd.ratio.max = 2,
                                   se.ratio.tol = 0.1, floor.ceiling.max = 0.15,
                                   min.unique = 5, miss.limits = c(0.05, 0.40),
                                   plot = TRUE,
                                   stack = FALSE, ...) {

   data <- as.data.frame(x)
   if (missing(vars)) stop("`vars` (the outcome variables) must be given.", call. = FALSE)

   # ---- Input checks -------------------------------------------------------
   tests <- match.arg(tests, "lm")
   # vars: character vector or (named) list -> named character vector
   if (is.list(vars)) {
      if (is.null(names(vars))) names(vars) <- rep("", length(vars))
      lens <- lengths(vars)
      nm <- rep(names(vars), lens)
      nm[lens[rep(seq_along(vars), lens)] > 1] <- ""   # multi-element: use var names
      vars <- stats::setNames(unlist(vars, use.names = FALSE), nm)
   }
   stopifnot(is.character(vars), length(vars) >= 1)
   if (length(strata) > 1) stop("`strata` must be a single variable.")
   if (is.null(names(vars))) names(vars) <- vars
   names(vars)[is.na(names(vars)) | names(vars) == ""] <-
      vars[is.na(names(vars)) | names(vars) == ""]
   if (anyDuplicated(names(vars)))
      stop("Duplicated outcome labels: ",
           paste(unique(names(vars)[duplicated(names(vars))]), collapse = ", "),
           call. = FALSE)

   strata.fixed <- setdiff(unique(strata.fixed), strata)
   covars <- c(strata, strata.fixed)
   unknown <- setdiff(c(vars, covars), names(data))
   if (length(unknown)) stop("Not found in data: ", paste(unknown, collapse = ", "))
   overlap <- intersect(vars, covars)
   if (length(overlap)) stop("Outcome also used as covariate: ",
                             paste(overlap, collapse = ", "))
   not_num <- vars[!vapply(vars, function(v) is.numeric(data[[v]]), logical(1))]
   if (length(not_num)) stop("Outcome must be numeric: ",
                             paste(not_num, collapse = ", "))

   # limits: NULL, one vector for all, or a list (positional or named)
   if (!is.list(limits)) {
      limits <- rep(list(limits), length(vars))
   } else if (!is.null(names(limits))) {
      unmatched <- setdiff(names(limits), c(vars, names(vars)))
      if (length(unmatched))
         warning("`limits` names not matching any outcome (ignored): ",
                 paste(unmatched, collapse = ", "), call. = FALSE)
      limits <- lapply(seq_along(vars), function(i)
         limits[[vars[i]]] %||% limits[[names(vars)[i]]])
   } else if (length(limits) != length(vars)) {
      stop("`limits` must have one element per outcome.")
   }
   bad_lim <- !vapply(limits, function(l) is.null(l) ||
                         (is.numeric(l) && length(l) == 2 && all(is.finite(l))),
                      logical(1))
   if (any(bad_lim)) stop("Each element of `limits` must be NULL or two finite numbers: ",
                          paste(names(vars)[bad_lim], collapse = ", "), call. = FALSE)

   if (!is.numeric(miss.limits) || length(miss.limits) != 2 || any(is.na(miss.limits)) ||
       miss.limits[1] > miss.limits[2])
      stop("`miss.limits` must be two increasing proportions, e.g. c(0.05, 0.20).",
           call. = FALSE)

   # Backtick-quote non-syntactic names so formulas work for any column name
   bq  <- function(v) ifelse(make.names(v) == v, v, paste0("`", v, "`"))
   rhs <- if (length(covars)) bq(covars) else "1"

   # ---- Shared styling -----------------------------------------------------
   blue <- "#4C78A8"; red <- "#E45756"
   th <- ggplot2::theme_minimal(base_size = 9) +
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 9),
                     panel.grid.minor = ggplot2::element_blank())
   th_small <- ggplot2::theme_minimal(base_size = 6) +
      ggplot2::theme(plot.title  = ggplot2::element_text(face = "bold", size = 7,
                                                         margin = ggplot2::margin(b = 1)),
                     axis.text   = ggplot2::element_blank(),
                     axis.title  = ggplot2::element_blank(),
                     panel.grid.minor = ggplot2::element_blank(),
                     plot.margin = ggplot2::margin(2, 4, 2, 4))

   pct  <- function(k, n) sprintf("%.1f%%", 100 * k / n)
   frac <- function(k, n) paste0(k, "/", n)
   fmt  <- function(x) formatC(x, format = "f", digits = 2)
   fmtp <- function(p) format.pval(p, digits = 2, eps = 0.001)
   gvlma_labels <- c("Global Stat" = "Global test", "Skewness" = "Skewness",
                     "Kurtosis" = "Kurtosis", "Link Function" = "Link function",
                     "Heteroscedasticity" = "Heteroscedasticity")

   one_var <- function(y, label, lim) {
      f <- reformulate(rhs, response = as.name(y))
      n_total <- nrow(data)

      # ---- Missingness & analysis data -------------------------------------
      miss_y <- is.na(data[[y]])
      miss_x <- if (length(covars))
         !complete.cases(data[, covars, drop = FALSE]) else rep(FALSE, n_total)
      n_miss <- c(sum(miss_y | miss_x), sum(miss_y), sum(miss_x))
      dd <- data[!(miss_y | miss_x), c(y, covars), drop = FALSE]
      if (nrow(dd) < 3) stop("Too few complete cases for ", y, ".")

      m <- lm(f, data = dd)
      n <- nobs(m)
      cd <- cooks.distance(m)
      d <- data.frame(
         outcome   = dd[[y]],
         fitted    = fitted(m),
         resid     = residuals(m),
         std_resid = rstandard(m),
         cooks     = cd,
         index     = seq_len(n)
      )
      # Few distinct fitted values = only categorical covariates. Round away
      # floating-point noise so each covariate pattern is one group.
      discrete_fit <- length(unique(signif(d$fitted, 8))) < 10
      if (discrete_fit) d$fitted <- signif(d$fitted, 8)
      d_ok <- d[is.finite(d$std_resid), ]   # drop hat = 1 points from plots

      # ---- 1) Histogram -----------------------------------------------------
      p_hist <- ggplot2::ggplot(d, ggplot2::aes(x = .data$outcome)) +
         ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(.data$density)), bins = bins,
                                 fill = blue, colour = "white", alpha = 0.85) +
         ggplot2::labs(title = paste("Distribution of", label), x = NULL, y = NULL) +
         th +
         ggplot2::theme(axis.text.y = ggplot2::element_blank(),
                        panel.grid.major.y = ggplot2::element_blank())
      if (length(unique(d$outcome)) > 1)
         p_hist <- p_hist + ggplot2::geom_density(colour = red, linewidth = 0.6)

      # ---- 2) Diagnostics ---------------------------------------------------
      pts    <- ggplot2::geom_point(alpha = 0.5, size = 0.5, colour = blue)
      # Trend line: with few distinct fitted values (only categorical
      # covariates) a smoother is ill-posed, so show the mean per fitted value as points.
      # loess is O(n^2) in memory, so use a GAM smoother for large n.
      if (discrete_fit) {
         smooth <- ggplot2::stat_summary(fun = mean, geom = "point",
                                         colour = red, size = 1.6, shape = 18,
                                         na.rm = TRUE)
      } else {
         use_gam <- n > 3000 && requireNamespace("mgcv", quietly = TRUE)
         smooth <- ggplot2::geom_smooth(
            method  = if (use_gam) "gam" else "loess",
            formula = if (use_gam) y ~ s(x, bs = "cs") else y ~ x,
            se = FALSE, colour = red, linewidth = 0.5, na.rm = TRUE)
      }
      zero   <- ggplot2::geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3)

      p_rf <- ggplot2::ggplot(d, ggplot2::aes(.data$fitted, .data$resid)) + pts + zero + smooth +
         ggplot2::labs(title = "Residuals vs fitted") + th_small
      p_qq <- ggplot2::ggplot(d_ok, ggplot2::aes(sample = .data$std_resid)) +
         ggplot2::stat_qq(alpha = 0.5, size = 0.5, colour = blue) +
         ggplot2::stat_qq_line(colour = red, linewidth = 0.5) +
         ggplot2::labs(title = "Normal Q-Q") + th_small
      p_sl <- ggplot2::ggplot(d_ok, ggplot2::aes(.data$fitted, sqrt(abs(.data$std_resid)))) +
         pts + smooth + ggplot2::labs(title = "Scale-location") + th_small
      p_cd <- ggplot2::ggplot(d_ok, ggplot2::aes(.data$index, .data$cooks)) +
         ggplot2::geom_segment(ggplot2::aes(xend = .data$index, yend = 0),
                               colour = blue, linewidth = 0.3, alpha = 0.7) +
         ggplot2::geom_hline(yintercept = 4 / n, linetype = "dashed",
                             colour = red, linewidth = 0.4) +
         ggplot2::labs(title = "Cook's distance (line = 4/n)") + th_small

      p_diag <- patchwork::wrap_plots(p_rf, p_qq, p_sl, p_cd, ncol = 2)

      # ---- 3) Table rows ----------------------------------------------------
      rows <- list()
      add <- function(a, v, p, ok, level = NULL) {
         ok <- as.logical(ok)
         if (is.null(level))
            level <- if (is.na(ok)) "info" else if (ok) "ok" else "flag"
         rows[[length(rows) + 1]] <<-
            data.frame(Assumption = a, Value = v, p = p, flag_ok = ok, level = level)
      }

      # gvlma (can fail for degenerate models; then skip with a warning)
      g <- tryCatch(gvlma::gvlma(m), error = function(e) {
         warning("gvlma failed for ", y, ": ", conditionMessage(e), call. = FALSE)
         NULL
      })
      if (!is.null(g)) {
         invisible(capture.output(s <- summary(g)))
         for (i in seq_len(nrow(s))) {
            nm <- rownames(s)[i]
            add(if (nm %in% names(gvlma_labels)) gvlma_labels[[nm]] else nm,
                fmt(s$Value[i]), fmtp(s$`p-value`[i]),
                !grepl("NOT", s$Decision[i]))
         }
      }

      # Linearity of numeric covariates (linear vs natural spline, 3 df)
      for (x in strata.fixed) {
         if (!is.numeric(dd[[x]]) || length(unique(dd[[x]])) < min.unique) next
         rhs_ns <- ifelse(covars == x, sprintf("ns(%s, df = 3)", bq(x)), rhs)
         f_ns <- reformulate(rhs_ns, response = as.name(y))
         environment(f_ns) <- list2env(list(ns = splines::ns),
                                       parent = environment())
         m_ns <- lm(f_ns, data = dd)
         p_lin <- anova(m, m_ns)$`Pr(>F)`[2]
         add(paste("Linearity:", x), "", fmtp(p_lin), p_lin >= 0.05)
      }

      # Arm-level checks
      if (!is.null(strata)) {
         arm <- dd[[strata]]
         if (!is.numeric(arm) || length(unique(arm)) <= 10) {
            sds <- tapply(d$resid, as.factor(arm), sd)
            sds <- sds[is.finite(sds)]
            if (length(sds) >= 2) {
               sdr <- max(sds) / min(sds)
               add("Residual SD ratio (arms)", fmt(sdr), "", sdr <= sd.ratio.max)
            }
         }

         # Robust (HC3) vs model-based SE for the treatment coefficient(s)
         mm  <- model.matrix(m)
         tl  <- attr(terms(m), "term.labels")
         cf  <- colnames(mm)[attr(mm, "assign") %in% which(tl == bq(strata))]
         cf  <- intersect(cf, names(coef(m))[!is.na(coef(m))])
         if (length(cf)) {
            se_rob <- sqrt(diag(sandwich::vcovHC(m, type = "HC3")))[cf]
            ser <- se_rob / sqrt(diag(vcov(m)))[cf]
            ser <- ser[is.finite(ser)]
            if (length(ser)) {
               ser <- ser[which.max(abs(log(ser)))]
               add("Robust/model SE (treatment)", fmt(ser), "",
                   abs(ser - 1) <= se.ratio.tol)
            }
         }
      }

      # Influential observations
      n_inf <- sum(cd > 4 / n, na.rm = TRUE)
      add("Influential obs (Cook's D > 4/n)", pct(n_inf, n), frac(n_inf, n),
          max(cd, na.rm = TRUE) <= 1)

      # Floor / ceiling (tolerance guards against floating-point scores)
      yy  <- dd[[y]]
      lim <- if (is.null(lim)) range(yy) else sort(lim)
      eps <- sqrt(.Machine$double.eps) * max(1, abs(lim))
      n_fl <- sum(yy <= lim[1] + eps); n_ce <- sum(yy >= lim[2] - eps)
      add("Floor / ceiling", paste(pct(n_fl, n), "/", pct(n_ce, n)), "",
          max(n_fl, n_ce) / n <= floor.ceiling.max)

      # Missingness
      miss_lab <- c("Missing overall", "Missing outcome", "Missing covariates")
      # green < miss.limits[1], yellow in between, red > miss.limits[2]
      for (i in 1:3) {
         pm <- n_miss[i] / n_total
         lev <- if (pm < miss.limits[1]) "ok" else if (pm <= miss.limits[2]) "check" else "flag"
         add(miss_lab[i], pct(n_miss[i], n_total), frac(n_miss[i], n_total),
             c(ok = TRUE, check = NA, flag = FALSE)[[lev]], level = lev)
      }

      tab <- do.call(rbind, rows)
      tab$OK <- c(ok = "Yes", check = "Check", flag = "No", info = "")[tab$level]
      show <- tab[, c("Assumption", "Value", "p", "OK")]

      # ---- Table grob -------------------------------------------------------
      fills <- unname(c(ok = "#E8F3EC", check = "#FFF4CC", flag = "#FBE5E5",
                        info = "#F2F2F2")[tab$level])
      hj <- c(0, 1, 1, 0.5); xx <- c(0.04, 0.96, 0.96, 0.5)
      tg <- gridExtra::tableGrob(
         show, rows = NULL,
         theme = gridExtra::ttheme_minimal(
            base_size = table.size,
            padding   = grid::unit(c(2.5, 1.4), "mm"),
            core    = list(bg_params = list(fill = rep(fills, ncol(show)),
                                            col = "white"),
                           fg_params = list(hjust = rep(hj, each = nrow(show)),
                                            x     = rep(xx, each = nrow(show)))),
            colhead = list(fg_params = list(fontface = "bold", hjust = hj, x = xx),
                           bg_params = list(fill = "#EEEEEE", col = "white"))
         )
      )
      # Columns scale to the available width, so the table is never clipped
      # Width per column from the longest entry (no graphics device needed,
      # so no blank page is opened in Quarto/R Markdown)
      w <- vapply(names(show), function(cn)
         max(nchar(c(cn, as.character(show[[cn]])), type = "width")), numeric(1)) + 2
      tg$widths <- grid::unit(w / sum(w), "npc")
      p_tab <- patchwork::wrap_elements(full = tg)

      # ---- Combine row ------------------------------------------------------
      row <- patchwork::wrap_plots(p_hist, p_diag, p_tab, widths = c(1, 1.7, 1.6)) +
         patchwork::plot_annotation(
            title    = label,
            subtitle = paste0(paste(deparse(f, width.cutoff = 500), collapse = " "),
                              "   (n = ", n, ")"),
            theme = ggplot2::theme(plot.title    = ggplot2::element_text(face = "bold", size = 12),
                                   plot.subtitle = ggplot2::element_text(size = 8, colour = "grey30"))
         )

      list(plot = row, model = m, gvlma = g,
           table = cbind(data.frame(Variable = label),
                         tab[, c("Assumption", "Value", "p", "OK", "flag_ok", "level")]))
   }

   out <- Map(one_var, unname(vars), names(vars), limits)
   names(out) <- names(vars)

   fig_all <- if (length(out) == 1) out[[1]]$plot else
      patchwork::wrap_plots(lapply(out, function(o) patchwork::wrap_elements(full = o$plot)), ncol = 1)

   plots <- lapply(out, `[[`, "plot")
   tab <- do.call(rbind, lapply(out, `[[`, "table"))
   rownames(tab) <- NULL
   res <- structure(list(plot = fig_all, plots = plots, table = tab,
                         models = lapply(out, `[[`, "model"),
                         gvlma  = lapply(out, `[[`, "gvlma")),
                    class = "assumptions_lm", stack = stack)
   if (isTRUE(plot)) plot.assumptions_lm(res)
   invisible(res)
}

#' @rdname assumptions.data.frame
#' @method print assumptions_lm
#' @export
print.assumptions_lm <- function(x, ...) {
   for (v in unique(x$table$Variable)) {
      t <- x$table[x$table$Variable == v, c("Assumption", "Value", "p", "OK")]
      cat(sprintf("\n== Assumptions: %s ==\n", v))
      cat(paste(deparse(stats::formula(x$models[[v]]), width.cutoff = 500),
                collapse = " "), "\n")
      print(t, row.names = FALSE, right = FALSE)
      n_no <- sum(t$OK == "No")
      if (n_no > 0) cat(sprintf("-> %d check(s) flagged, see plot().\n", n_no))
   }
   invisible(x)
}

#' @rdname assumptions.data.frame
#' @method plot assumptions_lm
#' @export
plot.assumptions_lm <- function(x, ...) {
   if (isTRUE(attr(x, "stack")) || length(x$plots) == 1) base::print(x$plot) else
      for (p in x$plots) base::print(p)
   invisible(x)
}

# `%||%` is in base R from 4.4.0; defined here for older versions
`%||%` <- function(x, y) if (is.null(x)) y else x
