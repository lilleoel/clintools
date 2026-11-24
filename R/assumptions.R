# ==== DOCUMENTATION ====

#' Check model assumptions (assumptions)
#'
#' `assumptions()` is a generic function for checking the assumptions behind
#' an analysis. The checks depend on the class of the object:
#'
#' * `data.frame`: assumption checks for linear regression; fits one model per
#'   outcome, see [assumptions.data.frame()] (formerly `lmassumptions()`).
#' * `mimpute`: diagnostics of the multiple imputation from [mimpute()].
#'
#' For a `mimpute` object, one figure is produced per imputed variable:
#' \enumerate{
#'   \item Density: observed vs imputed
#'   \item Density per imputation
#'   \item Values per imputation (0 = observed)
#'   \item Convergence: mean per iteration
#'   \item Convergence: SD per iteration
#'   \item Q-Q: observed vs imputed
#'   \item Observed vs imputed by group (default: first predictor)
#'   \item Table: missing, SMD, variance ratio, KS-test, range, integers, R-hat,
#'     number of imputations
#'   \item Pooled analysis (Rubin's rules), see below
#'   \item Interpretation: a plain-language summary of the flags and the pooled
#'     result (also in `$interpretation` and printed by `print()`)
#' }
#' In addition, the analysis model (`formula`) is fitted in each of the `m`
#' imputed datasets and pooled with Rubin's rules ([mice::pool()]). This is
#' the correct analysis of the imputed data: analysing the combined
#' `<var>_imputation` column as if it were observed ignores the uncertainty of
#' the imputations and gives too narrow confidence intervals. The pooled table
#' therefore also shows the standard error from the combined column
#' (`SE_single`) and the ratio `SE_single / SE`; a ratio below 1 shows how much
#' the single-column analysis understates the uncertainty. Each term is checked
#' against a fraction of missing information (FMI) below 0.3, and the effect of
#' interest (the first term in `formula`) is shown in bold in the figure.
#'
#' The interpretation panel colours each statement like the check table:
#' green (OK), orange (Inspect) and grey (Info).
#' Differences between observed and imputed values are not necessarily a
#' problem: under missing at random (MAR) the imputed values may legitimately
#' differ from the observed. Flags marked "Inspect" are prompts to look at the
#' plots, not verdicts.
#'
#' @name assumptions
#'
#' @param x object to check, e.g. the output of [mimpute()].
#' @param var for `mimpute`: variable(s) to check, given by name or label.
#'   `NULL` (default) checks all imputed variables.
#' @param group for `mimpute`: variable used in plot 7. Defaults to the first
#'   predictor. Set to `NULL` to omit.
#' @param alpha significance level for the KS-test flag.
#' @param formula for `mimpute`: right-hand side of the analysis model, e.g.
#'   `~ rand + site`. The outcome is added automatically for each variable.
#'   Defaults to all predictors from [mimpute()]. Set to `NULL` to skip the
#'   pooled analysis.
#' @param conf.level confidence level of the pooled confidence intervals.
#' @param plot if `TRUE`, the figures are printed.
#' @param base_size base font size of the figures.
#' @param ... further arguments passed to methods.
#'
#' @return For `mimpute`: an object of class `assumptions_mimpute`; a named
#' list with one element per variable containing `checks` (table of checks),
#' `summary` (observed / imputed / combined), `bygroup` (means by group),
#' `pooled` (the pooled analysis, see Details), `fit` (the `mipo` object from
#' [mice::pool()]), `interpretation` (character vector) and `figure` (a patchwork object, e.g. for
#' [ggplot2::ggsave()]). Variables
#' without missing values are omitted. Use `print()` for the tables and
#' `plot()` for the figures.
#'
#' @seealso [mimpute()]
#'
#' @examples
#' \donttest{
#' df <- data.frame(group = rep(c("A", "B"), each = 50),
#'                  age   = round(rnorm(100, 60, 10)),
#'                  score = round(rnorm(100, 50, 10)))
#' df$score[sample(100, 20)] <- NA
#' res <- mimpute(df, c("Score" = "score"), predictors = c("group", "age"),
#'                 m = 5, maxit = 5, verbose = FALSE)
#'
#' chk <- assumptions(res, plot = FALSE)
#' chk                      # tables
#' chk$score$checks         # one table as data.frame
#' chk$score$pooled         # pooled analysis (Rubin's rules)
#' plot(chk)                # figures
#'
#' # Analysis model with only the randomisation variable
#' assumptions(res, formula = ~ group, plot = FALSE)
#' }
#'
#' @export
#
# ==== FUNCTION ====

assumptions <- function(x, ...) {
   # Allow assumptions(data = df, ...) as in the former lmassumptions()
   if (missing(x)) {
      dots <- list(...)
      if (!"data" %in% names(dots))
         stop("argument \"x\" is missing, with no default", call. = FALSE)
      x <- dots$data
      dots$data <- NULL
      return(do.call(assumptions, c(list(x), dots)))
   }
   UseMethod("assumptions")
}

#' @rdname assumptions
#' @export
assumptions.default <- function(x, ...) {
   stop("assumptions() has no method for objects of class '",
        paste(class(x), collapse = "/"), "'.", call. = FALSE)
}

#' @rdname assumptions
#' @method assumptions mimpute
#' @importFrom ggplot2 .data
#' @importFrom stats sd median quantile aggregate reshape na.omit
#' @export
assumptions.mimpute <- function(x, var = NULL,
                                group     = x$settings$predictors[1],
                                alpha     = 0.05,
                                formula   = NULL,
                                conf.level = 0.95,
                                plot      = TRUE,
                                base_size = 9, ...) {

   if (missing(formula))
      formula <- stats::reformulate(
         ifelse(make.names(x$settings$predictors) == x$settings$predictors,
                x$settings$predictors, paste0("`", x$settings$predictors, "`")))
   if (!is.null(formula) && !inherits(formula, "formula"))
      stop("`formula` must be a formula, e.g. ~ rand + site, or NULL.", call. = FALSE)

   if (is.null(var)) var <- unname(x$vars)
   # Accept labels as well as variable names
   is_lab <- var %in% names(x$vars) & !var %in% x$vars
   var[is_lab] <- unname(x$vars[var[is_lab]])
   unknown <- setdiff(var, x$vars)
   if (length(unknown) > 0)
      stop("Not imputed by mimpute(): ", paste(unknown, collapse = ", "),
           call. = FALSE)

   if (!is.null(group) && !group %in% names(x$data)) {
      warning("`group` '", group, "' not found in data; plot 7 omitted.", call. = FALSE)
      group <- NULL
   }

   out <- list()
   for (v in unique(var)) {
      r <- .mi_check_one(x, v, group = group, alpha = alpha, base_size = base_size,
                         formula = formula, conf.level = conf.level)
      if (is.null(r)) next
      out[[v]] <- r
      if (plot) print(r$figure)
   }

   class(out) <- "assumptions_mimpute"
   invisible(out)
}

#' @rdname assumptions
#' @method print assumptions_mimpute
#' @export
print.assumptions_mimpute <- function(x, ...) {
   if (length(x) == 0) {
      cat("No variables with missing values to check.\n")
      return(invisible(x))
   }
   for (v in names(x)) {
      r <- x[[v]]
      cat(sprintf("\n== Imputation check: %s (%s) ==\n", r$label, r$variable))
      print(r$checks, row.names = FALSE, right = FALSE)
      n_insp <- sum(r$checks$Result == "Inspect")
      if (n_insp > 0) cat(sprintf("-> %d check(s) to inspect, see plot().\n", n_insp))
      if (!is.null(r$pooled)) {
         cat(sprintf("\nPooled analysis (Rubin's rules, m = %d): %s\n",
                     r$fit$m,
                     paste(deparse(r$formula, width.cutoff = 500), collapse = " ")))
         tab <- r$pooled[, setdiff(names(r$pooled), "Primary")]
         num <- vapply(tab, is.numeric, logical(1))
         tab[num] <- lapply(tab[num], function(z) signif(z, 3))
         tab$p <- format.pval(r$pooled$p, digits = 2, eps = .001)
         print(tab, row.names = FALSE)
      }
      cat("\nInterpretation:\n")
      st <- names(r$interpretation)
      for (i in seq_along(r$interpretation))
         cat(strwrap(r$interpretation[[i]], width = 90,
                     initial = sprintf("[%s] ", st[i]), prefix = "   "), sep = "\n")
   }
   invisible(x)
}

#' @rdname assumptions
#' @method plot assumptions_mimpute
#' @export
plot.assumptions_mimpute <- function(x, ...) {
   for (r in x) print(r$figure)
   invisible(x)
}

#' @export
`[.assumptions_mimpute` <- function(x, i) {
   structure(unclass(x)[i], class = class(x))
}

# ---- Internal: checks for one imputed variable ------------------------------

.mi_check_one <- function(res, var, group, alpha, base_size,
                          formula = NULL, conf.level = 0.95) {

   imp   <- res$mids[[var]]
   label <- names(res$vars)[res$vars == var]
   if (length(label) == 0 || is.na(label) || label == "") label <- var

   orig  <- res$data[[var]]
   miss  <- is.na(orig)
   obs   <- orig[!miss]
   final <- res$data[[paste0(var, res$suffix)]]

   if (!any(miss) || is.null(imp)) {
      message(label, " (", var, "): no missing values - nothing to check.")
      return(NULL)
   }

   impmat <- as.matrix(imp$imp[[var]])            # n_miss x m
   m      <- ncol(impmat)
   imps   <- as.vector(impmat)
   long   <- data.frame(value = imps,
                        imp   = rep(seq_len(m), each = nrow(impmat)))
   is_int <- var %in% res$settings$integer_vars

   col_obs <- "#1f77b4"
   col_imp <- "#d62728"
   cols    <- c(Observed = col_obs, Imputed = col_imp)
   th <- ggplot2::theme_minimal(base_size = base_size) +
      ggplot2::theme(legend.position = "none",
                     plot.title    = ggplot2::element_text(face = "bold", size = base_size + 1),
                     plot.subtitle = ggplot2::element_text(size = base_size - 1))

   d_both <- rbind(data.frame(value = obs,  Status = "Observed"),
                   data.frame(value = imps, Status = "Imputed"))

   # ---- Calculations ------------------------------------------------------
   it <- imp$iteration
   cm <- matrix(imp$chainMean[var, , ], nrow = it)          # iterations x chains
   cs <- sqrt(matrix(imp$chainVar[var, , ], nrow = it))

   ks       <- suppressWarnings(stats::ks.test(obs, imps))
   sd_obs   <- stats::sd(obs)
   smd      <- if (isTRUE(sd_obs > 0)) (mean(imps) - mean(obs)) / sd_obs else NA_real_
   vr       <- if (isTRUE(sd_obs > 0)) stats::var(imps) / stats::var(obs) else NA_real_
   oor      <- mean(imps < min(obs) | imps > max(obs))
   n_nonint <- sum(abs(final - round(final)) > 1e-8, na.rm = TRUE)
   rh_mean  <- .rhat(cm)
   rh_sd    <- .rhat(cs)

   flag <- function(ok) if (is.na(ok)) "NA" else if (ok) "OK" else "Inspect"
   f2   <- function(z) if (is.na(z)) "NA" else formatC(z, format = "f", digits = 2)

   checks <- data.frame(
      Check = c("Missing",
                "Mean observed vs imputed",
                "Std. mean difference (SMD)",
                "Variance ratio (imp/obs)",
                "KS-test (distribution)",
                "Imputed outside obs. range",
                "Non-integer values",
                "R-hat, chain mean",
                "R-hat, chain SD",
                "Number of imputations"),
      Value = c(sprintf("%d/%d (%.1f%%)", sum(miss), length(miss), 100 * mean(miss)),
                sprintf("%.2f vs %.2f", mean(obs), mean(imps)),
                f2(smd),
                f2(vr),
                sprintf("D = %.3f, p %s", ks$statistic,
                        sub("^([0-9])", "= \\1",
                            format.pval(ks$p.value, digits = 2, eps = .001))),
                sprintf("%.1f%%", 100 * oor),
                if (is_int) as.character(n_nonint) else "-",
                f2(rh_mean),
                f2(rh_sd),
                sprintf("m = %d", m)),
      Criterion = c("-", "-", "|SMD| < 0.5", "0.5 - 2",
                    paste0("p >= ", alpha), "0%",
                    if (is_int) "0 (integer scale)" else "Continuous scale",
                    "< 1.1", "< 1.1",
                    sprintf("m >= %% missing (%.0f)", ceiling(100 * mean(miss)))),
      Result = c("Info", "Info",
                 flag(abs(smd) < 0.5),
                 flag(vr >= 0.5 && vr <= 2),
                 flag(ks$p.value >= alpha),
                 flag(oor == 0),
                 if (is_int) flag(n_nonint == 0) else "Info",
                 flag(rh_mean < 1.1),
                 flag(rh_sd < 1.1),
                 flag(m >= 100 * mean(miss))),
      stringsAsFactors = FALSE)

   fills <- c(OK = "#d9f2d9", Inspect = "#fde2c4", Info = "grey96", `NA` = "grey96")
   tg <- gridExtra::tableGrob(
      checks, rows = NULL,
      theme = gridExtra::ttheme_minimal(
         base_size = base_size,
         core    = list(bg_params = list(fill = fills[checks$Result], col = "white"),
                        fg_params = list(hjust = 0, x = 0.04)),
         colhead = list(bg_params = list(fill = "grey85", col = "white"),
                        fg_params = list(fontface = "bold", hjust = 0, x = 0.04))))

   # ---- Plots -------------------------------------------------------------
   p1 <- ggplot2::ggplot(d_both, ggplot2::aes(.data$value, colour = .data$Status,
                                              fill = .data$Status)) +
      ggplot2::geom_density(alpha = .2) +
      ggplot2::scale_colour_manual(values = cols) +
      ggplot2::scale_fill_manual(values = cols) +
      ggplot2::labs(title = "1. Density: observed vs imputed", x = label, y = "Density") + th

   # A density per imputation needs >= 2 imputed values; otherwise show a rug
   imp_layer <- if (nrow(impmat) >= 2) {
      ggplot2::geom_density(data = long, ggplot2::aes(.data$value, group = .data$imp),
                            colour = scales::alpha(col_imp, .4), linewidth = .3)
   } else {
      ggplot2::geom_rug(data = long, ggplot2::aes(.data$value), colour = col_imp)
   }
   p2 <- ggplot2::ggplot() + imp_layer +
      ggplot2::geom_density(data = data.frame(value = obs), ggplot2::aes(.data$value),
                            colour = col_obs, linewidth = 1) +
      ggplot2::labs(title = "2. Density per imputation", x = label, y = "Density") + th

   d3  <- rbind(data.frame(imp = 0, value = obs), long)
   d3$observed <- d3$imp == 0
   brk <- unique(c(0, pretty(seq_len(m))))
   p3 <- ggplot2::ggplot(d3, ggplot2::aes(.data$imp, .data$value, colour = .data$observed)) +
      ggplot2::geom_jitter(width = .25, height = if (is_int) .15 else 0,
                           size = .5, alpha = .5) +
      ggplot2::scale_colour_manual(values = c(`TRUE` = col_obs, `FALSE` = col_imp)) +
      ggplot2::scale_x_continuous(breaks = brk[brk >= 0 & brk <= m]) +
      ggplot2::labs(title = "3. Values per imputation (0 = observed)",
                    x = "Imputation", y = label) + th

   conv <- data.frame(it    = rep(seq_len(it), m),
                      chain = rep(seq_len(m), each = it),
                      mean  = as.vector(cm),
                      sd    = as.vector(cs))
   p4 <- ggplot2::ggplot(conv, ggplot2::aes(.data$it, .data$mean, group = .data$chain)) +
      ggplot2::geom_line(colour = col_imp, alpha = .4) +
      ggplot2::labs(title = "4. Convergence: mean", subtitle = "Chains should mix, no trend",
                    x = "Iteration", y = "Mean of imputed") + th
   p5 <- ggplot2::ggplot(conv, ggplot2::aes(.data$it, .data$sd, group = .data$chain)) +
      ggplot2::geom_line(colour = col_imp, alpha = .4) +
      ggplot2::labs(title = "5. Convergence: SD", subtitle = "Chains should mix, no trend",
                    x = "Iteration", y = "SD of imputed") + th

   pr <- seq(.01, .99, by = .01)
   qq <- data.frame(obs = stats::quantile(obs, pr), imp = stats::quantile(imps, pr))
   p6 <- ggplot2::ggplot(qq, ggplot2::aes(.data$obs, .data$imp)) +
      ggplot2::geom_abline(linetype = 2, colour = "grey50") +
      ggplot2::geom_point(colour = col_imp, size = .8) +
      ggplot2::labs(title = "6. Q-Q: observed vs imputed",
                    x = "Observed quantiles", y = "Imputed quantiles") + th

   bygroup <- NULL
   if (!is.null(group) && group %in% names(res$data)) {
      g  <- res$data[[group]]
      d7 <- rbind(data.frame(Group = g[!miss], value = obs, Status = "Observed"),
                  data.frame(Group = rep(g[miss], times = m), value = imps,
                             Status = "Imputed"))
      d7$Status <- factor(d7$Status, levels = c("Observed", "Imputed"))

      if (is.numeric(g) && length(unique(stats::na.omit(g))) > 10) {
         p7 <- ggplot2::ggplot(d7, ggplot2::aes(.data$Group, .data$value,
                                                colour = .data$Status)) +
            ggplot2::geom_point(size = .5, alpha = .3, na.rm = TRUE) +
            ggplot2::geom_smooth(method = "loess", se = FALSE, linewidth = .8, na.rm = TRUE,
                                 formula = y ~ x) +
            ggplot2::scale_colour_manual(values = cols) +
            ggplot2::labs(title = paste0("7. By ", group), x = group, y = label) + th
      } else {
         d7$Group <- factor(d7$Group)
         p7 <- ggplot2::ggplot(d7, ggplot2::aes(.data$Group, .data$value,
                                                fill = .data$Status)) +
            ggplot2::geom_boxplot(outlier.size = .4, alpha = .6) +
            ggplot2::scale_fill_manual(values = cols) +
            ggplot2::labs(title = paste0("7. By ", group), x = group, y = label) + th

         d7c <- d7[!is.na(d7$Group), ]
         if (nrow(d7c) > 0) {
            bygroup <- stats::aggregate(value ~ Group + Status, data = d7c, FUN = mean)
            bygroup <- stats::reshape(bygroup, idvar = "Group", timevar = "Status",
                                      direction = "wide")
            names(bygroup) <- sub("value\\.", "Mean_", names(bygroup))
            bygroup$N_missing <- as.vector(table(factor(g[miss], levels = bygroup$Group)))
            num <- vapply(bygroup, is.numeric, logical(1))
            bygroup[num] <- lapply(bygroup[num], round, 2)
            rownames(bygroup) <- NULL
         }
      }
   } else {
      p7 <- patchwork::plot_spacer()
   }

   p8 <- patchwork::wrap_elements(panel = tg)

   # ---- Pooled analysis and interpretation ----------------------------------
   pl <- if (!is.null(formula)) .mi_pool(res, var, formula, conf.level) else
      list(table = NULL, fit = NULL, formula = NULL)
   interpretation <- .mi_interpret(checks, pl, var = var, suffix = res$suffix,
                                   pct_miss = 100 * mean(miss), m = m,
                                   conf.level = conf.level)

   title_grob <- function(txt)
      grid::textGrob(txt, x = 0, hjust = 0,
                     gp = grid::gpar(fontface = "bold", fontsize = base_size + 1))

   panels <- list(p1, p2, p3, p4, p5, p6, p7, p8)
   design <- "ABC\nDEF\nGHH"
   # Plot rows share the free space ("null"); table rows get the absolute
   # height of their table, so tables never overlap at any figure size
   heights <- grid::unit.c(grid::unit(c(1, 1), "null"),
                           sum(tg$heights) + grid::unit(1, "lines"))

   fills <- c(OK = "#d9f2d9", Inspect = "#fde2c4", Info = "grey96", `NA` = "grey96")
   tab_theme <- function(fill, face = "plain", hjust = 0, x = 0.04)
      gridExtra::ttheme_minimal(
         base_size = base_size,
         core    = list(bg_params = list(fill = fill, col = "white"),
                        fg_params = list(hjust = hjust, x = x, fontface = face)),
         colhead = list(bg_params = list(fill = "grey85", col = "white"),
                        fg_params = list(fontface = "bold", hjust = 0, x = 0.04)))

   if (!is.null(pl$table)) {
      pt   <- pl$table
      ci_l <- formatC(conf.level * 100, format = "fg")
      show <- data.frame(
         Term = pt$Term,
         Est  = sprintf("%s (%s to %s)", .f3(pt$Estimate), .f3(pt$CI_lower), .f3(pt$CI_upper)),
         p    = format.pval(pt$p, digits = 2, eps = .001),
         FMI  = formatC(pt$FMI, format = "f", digits = 2),
         SE   = sprintf("%s vs %s (%s)", .f3(pt$SE), .f3(pt$SE_single),
                        formatC(pt$SE_ratio, format = "f", digits = 2)),
         Criterion = pt$Criterion,
         Result    = pt$Result,
         stringsAsFactors = FALSE)
      names(show) <- c("Term", sprintf("Estimate (%s%% CI)", ci_l), "p", "FMI",
                       "SE pooled vs single column (ratio)", "Criterion", "Result")
      # Effect of interest (first term in the formula) in bold
      face <- ifelse(pt$Primary, "bold", "plain")
      ptg <- gridExtra::tableGrob(
         show, rows = NULL,
         theme = tab_theme(fill = rep(fills[pt$Result], ncol(show)),
                           face = rep(face, ncol(show))))
      model_txt <- gsub("`", "", paste(deparse(pl$formula, width.cutoff = 500),
                                       collapse = " "))
      ttl <- paste0(sprintf("9. Pooled analysis (Rubin's rules, m = %d)\n", m),
                    paste(strwrap(paste("Model:", model_txt),
                                  width = round(110 * 9 / base_size)),
                          collapse = "\n"))
      g9 <- gridExtra::arrangeGrob(ptg, top = title_grob(ttl),
                                   padding = grid::unit(1, "line"))
      p9 <- patchwork::wrap_elements(full = g9)
      panels <- c(panels, list(p9))
      design <- paste0(design, "\nIII")
      heights <- grid::unit.c(heights, sum(ptg$heights) + grid::unit(2.5, "lines"))
   }

   it_status <- names(interpretation)
   it_text   <- vapply(interpretation, function(t)
      paste(strwrap(t, width = round(100 * 9 / base_size)), collapse = "\n"),
      character(1))
   itg <- gridExtra::tableGrob(
      data.frame(Result = it_status, Interpretation = unname(it_text),
                 stringsAsFactors = FALSE),
      rows = NULL,
      theme = tab_theme(fill = rep(fills[it_status], 2)))
   # Fill the panel width so long text is never clipped
   itg$widths <- grid::unit(c(0.08, 0.92), "npc")
   p10 <- patchwork::wrap_elements(full = gridExtra::arrangeGrob(
      itg, top = title_grob(paste0(if (is.null(pl$table)) "9" else "10", ". Interpretation")),
      padding = grid::unit(1, "line")))
   panels <- c(panels, list(p10))
   design <- paste0(design, "\n", strrep(LETTERS[length(panels)], 3))
   heights <- grid::unit.c(heights, sum(itg$heights) + grid::unit(2.5, "lines"))

   # ---- Combined figure ---------------------------------------------------
   s <- res$settings
   fig <- patchwork::wrap_plots(panels) +
      patchwork::plot_layout(design = design, heights = heights) +
      patchwork::plot_annotation(
         title    = if (identical(label, var)) sprintf("Imputation check: %s", var) else
            sprintf("Imputation check: %s (%s)", label, var),
         subtitle = sprintf(paste0("m = %d, maxit = %d, method = %s, combine = %s%s  |  ",
                                   "Blue = observed, red = imputed\nPredictors: %s"),
                            s$m, s$maxit, s$method, s$combine,
                            if (is_int && isTRUE(s$round_integers)) " (rounded)" else "",
                            paste(s$predictors, collapse = ", ")),
         theme = ggplot2::theme(
            plot.title    = ggplot2::element_text(face = "bold", size = base_size + 4),
            plot.subtitle = ggplot2::element_text(size = base_size)))

   summary_tab <- data.frame(
      Data   = c("Observed", "Imputed (all m)", "Complete (imputation column)"),
      N      = c(length(obs), length(imps), length(final)),
      Mean   = round(c(mean(obs), mean(imps), mean(final)), 2),
      SD     = round(c(stats::sd(obs), stats::sd(imps), stats::sd(final)), 2),
      Median = round(c(stats::median(obs), stats::median(imps), stats::median(final)), 2),
      Min    = round(c(min(obs), min(imps), min(final)), 2),
      Max    = round(c(max(obs), max(imps), max(final)), 2))

   list(variable = var, label = label,
        checks = checks, summary = summary_tab, bygroup = bygroup,
        pooled = pl$table, fit = pl$fit, formula = pl$formula,
        interpretation = interpretation,
        figure = fig)
}

# ---- Internal: pooled analysis (Rubin's rules) ------------------------------

.mi_pool <- function(res, var, formula, conf.level) {
   imp <- res$mids[[var]]
   if (is.null(imp)) return(list(table = NULL, fit = NULL, formula = NULL))

   tl <- attr(stats::terms(formula), "term.labels")
   if (length(tl) == 0) tl <- "1"
   bare <- gsub("`", "", all.vars(formula))
   if (var %in% bare)
      stop("`formula` must not contain the outcome '", var, "'.", call. = FALSE)
   unknown <- setdiff(bare, names(res$data))
   if (length(unknown) > 0)
      stop("Variables in `formula` not found in data: ",
           paste(unknown, collapse = ", "), call. = FALSE)
   f <- stats::reformulate(tl, response = as.name(var))

   fit <- tryCatch({
      fits <- lapply(seq_len(imp$m), function(i) {
         d  <- res$data
         ci <- mice::complete(imp, i)
         d[names(ci)] <- ci                 # imputed outcome and predictors
         stats::lm(f, data = d)
      })
      mice::pool(mice::as.mira(fits))
   }, error = function(e) {
      warning(var, ": pooled analysis failed: ", conditionMessage(e), call. = FALSE)
      NULL
   })
   if (is.null(fit)) return(list(table = NULL, fit = NULL, formula = f))

   s <- summary(fit, conf.int = TRUE, conf.level = conf.level)
   ci_cols <- grep("%", names(s), value = TRUE)

   # Same model on the combined column (single imputation) for comparison
   d1 <- res$data
   d1[[var]] <- d1[[paste0(var, res$suffix)]]
   se1 <- tryCatch(sqrt(diag(stats::vcov(stats::lm(f, data = d1)))),
                   error = function(e) NULL)
   se_single <- if (is.null(se1)) NA_real_ else unname(se1[as.character(s$term)])

   tab <- data.frame(Term      = gsub("`", "", as.character(s$term)),
                     Estimate  = s$estimate,
                     SE        = s$std.error,
                     CI_lower  = s[[ci_cols[1]]],
                     CI_upper  = s[[ci_cols[2]]],
                     p         = s$p.value,
                     FMI       = fit$pooled$fmi,
                     SE_single = se_single,
                     SE_ratio  = se_single / s$std.error,
                     stringsAsFactors = FALSE)
   tl1 <- gsub("`", "", tl[1])
   tab$Primary   <- tl1 != "1" & startsWith(tab$Term, tl1)
   tab$Criterion <- ifelse(tab$Term == "(Intercept)", "-", "FMI < 0.3")
   tab$Result    <- ifelse(tab$Term == "(Intercept)", "Info",
                           ifelse(is.na(tab$FMI), "NA",
                                  ifelse(tab$FMI < 0.3, "OK", "Inspect")))
   list(table = tab, fit = fit, formula = f)
}

# ---- Internal: plain-language interpretation -------------------------------

.f3 <- function(z) formatC(z, format = "fg", digits = 3, flag = "#")

.mi_interpret <- function(checks, pl, var, suffix, pct_miss, m, conf.level) {
   res <- checks$Result
   names(res) <- checks$Check
   val <- checks$Value
   names(val) <- checks$Check
   txt <- character(0)
   bad <- function(k) isTRUE(res[[k]] == "Inspect")

   imp_checks <- c("Std. mean difference (SMD)", "Variance ratio (imp/obs)",
                   "KS-test (distribution)", "Imputed outside obs. range",
                   "Non-integer values", "R-hat, chain mean", "R-hat, chain SD")
   if (!any(res[imp_checks] == "Inspect", na.rm = TRUE))
      txt <- c(txt, OK = paste("Imputations: no flags. Observed and imputed values have similar",
                               "distributions and the chains have converged."))
   if (bad("Std. mean difference (SMD)"))
      txt <- c(txt, Inspect = sprintf(paste(
         "The imputed mean differs from the observed (SMD = %s). This is expected under",
         "missing at random if missingness depends on the predictors, e.g. more missing",
         "in one arm (see plot 7). If not explained by the predictors, review the",
         "imputation model."), val[["Std. mean difference (SMD)"]]))
   if (bad("Variance ratio (imp/obs)"))
      txt <- c(txt, Inspect = sprintf(paste(
         "The imputed values are %s spread out than the observed (variance ratio %s).",
         "See plots 1 and 2."),
         if (suppressWarnings(as.numeric(val[["Variance ratio (imp/obs)"]])) > 1) "more" else "less",
         val[["Variance ratio (imp/obs)"]]))
   if (bad("KS-test (distribution)"))
      txt <- c(txt, Inspect = paste(
         "The distribution of imputed values differs from the observed (KS-test). The test",
         "is sensitive with many missing values; judge the size of the difference in plots 1,",
         "2 and 6."))
   if (bad("Imputed outside obs. range"))
      txt <- c(txt, Inspect = sprintf(paste(
         "%s of the imputed values lie outside the observed range. Use method = \"pmm\",",
         "which only imputes observed values."), val[["Imputed outside obs. range"]]))
   if (bad("Non-integer values"))
      txt <- c(txt, Inspect = paste0(
         "The ", var, suffix, " column has non-integer values on an integer scale. ",
         "Use round_integers = TRUE or combine = \"first\"."))
   if (bad("R-hat, chain mean") || bad("R-hat, chain SD"))
      txt <- c(txt, Inspect = paste(
         "The chains have not fully converged (R-hat > 1.1). Increase maxit (e.g. 20-50)",
         "and check that the lines in plots 4 and 5 mix without trend."))
   if (bad("Number of imputations"))
      txt <- c(txt, Inspect = sprintf(paste(
         "m = %d is lower than the percentage of missing values (%.0f%%). Increase m to at",
         "least %d for stable standard errors and p-values (White et al., 2011)."),
         m, pct_miss, as.integer(ceiling(pct_miss))))

   pt <- pl$table
   if (!is.null(pt)) {
      tl  <- attr(stats::terms(pl$formula), "term.labels")
      eff <- pt[pt$Primary, , drop = FALSE]
      ci_l <- formatC(conf.level * 100, format = "fg")
      for (i in seq_len(min(nrow(eff), 3)))
         txt <- c(txt, Info = sprintf(paste(
            "Pooled effect of %s: %s (%s%% CI %s to %s), p %s. Report this pooled result,",
            "not an analysis of the %s%s column."),
            eff$Term[i], .f3(eff$Estimate[i]), ci_l, .f3(eff$CI_lower[i]),
            .f3(eff$CI_upper[i]),
            sub("^([0-9])", "= \\1", format.pval(eff$p[i], digits = 2, eps = .001)),
            var, suffix))
      ref <- if (nrow(eff)) eff else pt[pt$Term != "(Intercept)", , drop = FALSE]
      fmi <- suppressWarnings(max(ref$FMI, na.rm = TRUE))
      if (is.finite(fmi))
         txt <- c(txt, stats::setNames(sprintf("Fraction of missing information (FMI) = %.2f: %s", fmi,
                                               if (fmi < 0.1) "little information is lost to missing data." else
                                                  if (fmi < 0.3) "a moderate part of the uncertainty is due to missing data." else
                                                     paste("a large part of the uncertainty is due to missing data. The result",
                                                           "depends on the imputation model; consider a sensitivity analysis",
                                                           "(e.g. complete-case or delta-adjusted analysis).")),
                                       if (fmi < 0.3) "OK" else "Inspect"))
      ratio <- suppressWarnings(min(ref$SE_ratio, na.rm = TRUE))
      if (is.finite(ratio) && ratio < 0.95)
         txt <- c(txt, Info = sprintf(paste(
            "Analysing the %s%s column as if it were observed would understate the",
            "standard error by %.0f%% (ratio %.2f), giving too narrow confidence intervals."),
            var, suffix, 100 * (1 - ratio), ratio))
   }
   txt
}

# Gelman-Rubin R-hat on the second half of the iterations (iterations x chains)
.rhat <- function(x) {
   x <- x[(floor(nrow(x) / 2) + 1):nrow(x), , drop = FALSE]
   n <- nrow(x)
   if (n < 2 || ncol(x) < 2) return(NA_real_)
   W <- mean(apply(x, 2, stats::var))
   B <- n * stats::var(colMeans(x))
   if (!is.finite(W) || W == 0) return(NA_real_)
   sqrt(((n - 1) / n * W + B / n) / W)
}
