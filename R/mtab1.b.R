
# This file is a part of the jYS package for jamovi

mTAB1Class <- if (requireNamespace("jmvcore", quietly=TRUE)) R6::R6Class(
    "mTAB1Class",
    inherit = mTAB1Base,
    private = list(
        .with_seed = function(seed, fn) {
            old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
            } else {
                NULL
            }
            on.exit({
                if (!is.null(old_seed)) {
                    assign(".Random.seed", old_seed, envir = .GlobalEnv)
                } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                    rm(".Random.seed", envir = .GlobalEnv)
                }
            }, add = TRUE)
            set.seed(seed)
            fn()
        },

        .getDecSymbol = function() {
            opt_dec <- tryCatch(self$options$decSymbol, error = function(e) NULL)
            if (is.null(opt_dec)) {
                opt_dec <- tryCatch(self$options$get("decSymbol"), error = function(e) NULL)
            }
            if (identical(opt_dec, ",") || identical(opt_dec, "comma")) return(",")
            if (identical(opt_dec, ".") || identical(opt_dec, "period")) return(".")
            if (identical(getOption("OutDec"), ",")) "," else "."
        },

        .ensurePostHocColumns = function() {
            ph <- self$results$postHoc
            if (!("stat_name" %in% names(ph$columns))) {
                stat_pos <- which(names(ph$columns) == "stat")
                idx <- if (length(stat_pos) == 1L) stat_pos else NA_integer_
                ph$addColumn(name = "stat_name", index = idx, title = .("Stat"), type = "text")
            }
        },

        .isCatVar = function(vec, has_data = TRUE) {
            if (is.factor(vec) || is.character(vec)) return(TRUE)
            if (has_data && is.numeric(vec)) {
                v_valid <- stats::na.omit(vec)
                if (length(v_valid) > 0 && length(unique(v_valid)) <= 2 && all(v_valid %in% c(0, 1))) {
                    return(TRUE)
                }
            }
            FALSE
        },

        .setNotice = function(name, type, content) {
            if (name %in% names(self$results)) {
                n_obj <- self$results$get(name)
                n_obj$set(type = type, content = content)
                n_obj$setVisible(TRUE)
            } else {
                n_obj <- jmvcore::Notice$new(self$options, name = name, type = type, content = content)
                self$results$insert(1, n_obj)
            }
        },

        .hideNotice = function(name) {
            if (name %in% names(self$results)) {
                tryCatch(self$results$get(name)$setVisible(FALSE), error = function(e) {})
            }
        },

        .init = function() {
            # HTML Instructions (shown only when no variables are selected)
            vars_init <- self$options$vars
            show_instr <- is.null(vars_init) || length(vars_init) == 0
            html <- self$results$instructions
            if (show_instr) {
                htmlContent <- paste0(
                    "<div style='font-family: inherit; font-size: 13px; line-height: 1.5;'>",
                    "<h3 style='margin-top: 0; margin-bottom: 8px;'>", .("Baseline Characteristics (Table 1)"), "</h3>",
                    "<p>", .("Automated publication-ready summary table (Table 1) generator for research datasets and group comparisons."), "</p>",
                    "<ul>",
                    "<li>", .("<b>Continuous variables</b>: automatic normality audit (Shapiro-Wilk) selects Mean ± SD (parametric) or Median\u00A0[Q1; Q3] (non-parametric)."), "</li>",
                    "<li>", .("<b>Categorical variables</b>: summarized as n (%) with automatic Chi-square or Fisher's exact test when expected cell counts < 5."), "</li>",
                    "<li>", .("<b>Group comparisons</b>: Two-sample Student/Welch t, Mann-Whitney U, One-way/Welch ANOVA, Kruskal-Wallis, and Standardized Mean Difference (SMD)."), "</li>",
                    "</ul>",
                    "</div>"
                )
                html$setContent(htmlContent)
            }
            html$setVisible(show_instr)

            # Table 1 dynamic columns
            tab1 <- self$results$tab1
            group_name <- self$options$group
            has_data <- !is.null(self$data) && nrow(self$data) > 0

            grp_levels <- character(0)
            grp_counts_init <- NULL
            has_group_init <- FALSE
            if (!is.null(group_name) && group_name != "" && !is.null(self$data) && group_name %in% names(self$data)) {
                # In jamovi Desktop, .init() receives a 0-row header-only data frame;
                # droplevels() on 0 rows would erase all factor levels from metadata.
                grp_raw <- as.factor(self$data[[group_name]])
                grp_col <- if (has_data) droplevels(grp_raw) else grp_raw
                grp_levels <- levels(grp_col)
                grp_levels <- grp_levels[!is.na(grp_levels)]
                if (length(grp_levels) >= 2) {
                    has_group_init <- TRUE
                    if (has_data) {
                        grp_counts_init <- vapply(grp_levels, function(lvl) sum(grp_col == lvl, na.rm = TRUE), integer(1))
                    }
                }
            }

            # Determine whether df column is applicable (final visibility is refined in .finalizeTab1Notes)
            has_df_tests <- has_group_init && isTRUE(self$options$showStat)

            private$.syncTab1Columns(
                tab1 = tab1,
                group_name = group_name,
                grp_levels = grp_levels,
                has_group = has_group_init,
                grp_counts = grp_counts_init,
                has_df_tests = has_df_tests
            )

            if (has_group_init && self$options$padjust != "none") {
                padj_method_title <- switch(self$options$padjust,
                    holm = .("Holm"),
                    bonferroni = .("Bonferroni"),
                    BH = .("Benjamini-Hochberg (FDR)"),
                    BY = .("Benjamini-Yekutieli"),
                    self$options$padjust
                )
                tab1$setNote("padj_note", jmvcore::format(.("p (adj) values adjusted for multiple comparisons using {method} method."), method = padj_method_title))
            } else {
                tab1$setNote("padj_note", NULL)
            }

            # Update overall column title
            tot_title <- if (has_data) jmvcore::format(.("Overall (N = {n})"), n = nrow(self$data)) else .("Overall")
            col_tot <- tryCatch(tab1$getColumn("total"), error = function(e) NULL)
            if (!is.null(col_tot)) {
                col_tot$setTitle(tot_title)
            }

            # Pre-populate plots array if showPlot is enabled
            if (self$options$showPlot) {
                plots_array <- self$results$plots
                vars <- self$options$vars
                p_vars <- private$.getPlotVars(vars)
                plots_array$clear()
                if (!is.null(p_vars) && length(p_vars) > 0) {
                    for (v in p_vars) {
                        item <- plots_array$addItem(key = v)
                        item$setTitle(v)
                    }
                }
            } else {
                self$results$plots$clear()
            }

            private$.hideNotice(".oneGroup")

            # Post-Hoc visibility: hide table and show Notice if group has < 3 levels
            if (self$options$showPostHoc) {
                has_3_levels <- FALSE
                grp_levels_init <- character(0)
                if (!is.null(group_name) && group_name != "" && !is.null(self$data) && group_name %in% names(self$data)) {
                    grp_vals <- as.factor(self$data[[group_name]])
                    if (has_data) grp_vals <- droplevels(grp_vals)
                    grp_levels_init <- levels(grp_vals)
                    grp_levels_init <- grp_levels_init[!is.na(grp_levels_init)]
                    has_3_levels <- length(grp_levels_init) >= 3
                }
                self$results$postHoc$setVisible(has_3_levels)
                if (!has_3_levels) {
                    private$.setNotice(
                        ".postHoc",
                        jmvcore::NoticeType$INFO,
                        .("Pairwise post-hoc analysis requires more than 2 comparison groups.")
                    )
                } else {
                    private$.hideNotice(".postHoc")
                }
                self$results$postHoc$setNote("method_note", NULL)
            } else {
                self$results$postHoc$setVisible(FALSE)
                private$.hideNotice(".postHoc")
                self$results$postHoc$setNote("method_note", NULL)
            }

            # Pre-populate Table 1 rows in .init()
            tab1$deleteRows()
            if (!is.null(self$data) && !is.null(self$options$vars) && length(self$options$vars) > 0) {
                header_lbl <- switch(self$options$statFormatCat, n_pct = .("n (%)"), pct_n = .("% (n)"), n = .("n"), pct = .("%"))
                cont_lbl <- if (self$options$method == "param") {
                    .("Mean ± SD")
                } else if (self$options$method == "nonparam") {
                    .("Median [Q1; Q3]")
                } else if (self$options$statFormatCont == "mean_ci") {
                    .("Mean (95% CI)")
                } else if (self$options$statFormatCont == "median_iqr") {
                    .("Median [Q1; Q3]")
                } else if (self$options$statFormatCont == "both") {
                    .("Mean ± SD / Median [Q1; Q3]")
                } else {
                    .("Mean ± SD")
                }

                for (v in self$options$vars) {
                    if (!v %in% names(self$data)) next
                    vec <- self$data[[v]]
                    is_cat <- private$.isCatVar(vec, has_data = has_data)
                    has_na <- if (has_data) any(is.na(vec)) else FALSE
                    show_na <- (self$options$missing == "always") || (self$options$missing == "ifany" && has_na)

                    if (!is_cat) {
                        tab1$addRow(rowKey = paste0("var_", v), values = list(var = v, level = cont_lbl))
                        if (show_na) {
                            tab1$addRow(rowKey = paste0("var_", v, "_na"), values = list(var = v, level = .("Missing")))
                        }
                    } else {
                        f_raw <- as.factor(vec)
                        f_v <- if (has_data) droplevels(f_raw) else f_raw
                        cat_lvls <- levels(f_v)
                        cat_lvls <- cat_lvls[!is.na(cat_lvls)]
                        tab1$addRow(rowKey = paste0("var_", v), values = list(var = v, level = header_lbl))
                        for (lvl in cat_lvls) {
                            tab1$addRow(rowKey = paste0("var_", v, "_lvl_", lvl), values = list(var = v, level = as.character(lvl)))
                        }
                        if (show_na) {
                            tab1$addRow(rowKey = paste0("var_", v, "_na"), values = list(var = v, level = .("Missing")))
                        }
                    }
                }
            }

            # Pre-populate Distribution & Normality Audit rows in .init()
            self$results$normAudit$deleteRows()
            if (isTRUE(self$options$showNormAudit) && !is.null(self$data) && !is.null(self$options$vars) && length(self$options$vars) > 0) {
                grp_levels_audit <- if (has_group_init) grp_levels else character(0)
                for (v in self$options$vars) {
                    if (!v %in% names(self$data)) next
                    vec <- self$data[[v]]
                    is_cat <- private$.isCatVar(vec, has_data = has_data)
                    if (!is_cat) {
                        self$results$normAudit$addRow(rowKey = paste0("na_", v, "_tot"), values = list(var = v, grp = .("Overall")))
                        if (length(grp_levels_audit) >= 2) {
                            for (g in grp_levels_audit) {
                                self$results$normAudit$addRow(rowKey = paste0("na_", v, "_", g), values = list(var = v, grp = as.character(g)))
                            }
                        }
                    }
                }
            }

            # Pre-populate Post-Hoc rows in .init()
            private$.ensurePostHocColumns()
            self$results$postHoc$deleteRows()
            if (isTRUE(self$options$showPostHoc) && !is.null(self$data) && !is.null(self$options$vars) && length(self$options$vars) > 0) {
                grp_levels_ph <- if (has_group_init) grp_levels else character(0)
                if (length(grp_levels_ph) >= 3) {
                    pairs <- combn(grp_levels_ph, 2, simplify = FALSE)
                    for (v in self$options$vars) {
                        if (!v %in% names(self$data)) next
                        for (k in seq_along(pairs)) {
                            comp_name <- jmvcore::format(.("{group1} vs {group2}"), group1 = pairs[[k]][1], group2 = pairs[[k]][2])
                            self$results$postHoc$addRow(rowKey = paste0("ph_", v, "_", k), values = list(var = v, comp = comp_name))
                        }
                    }
                }
            }
        },

        .addSigSymbol = function(table_obj, row_key, col_name, p_val) {
            if (!self$options$flag || is.na(p_val) || is.null(p_val)) return()
            if (p_val < 0.001) {
                table_obj$addSymbol(rowKey = row_key, col = col_name, symbol = "***")
            } else if (p_val < 0.01) {
                table_obj$addSymbol(rowKey = row_key, col = col_name, symbol = "**")
            } else if (p_val < 0.05) {
                table_obj$addSymbol(rowKey = row_key, col = col_name, symbol = "*")
            }
        },

        .formatTab1Num = function(val, dec_sym, digits = 2, suffix = "") {
            if (is.na(val) || is.null(val)) return("–")
            s <- sprintf(paste0("%.", digits, "f", suffix), val)
            if (identical(dec_sym, ",")) s <- gsub(".", ",", s, fixed = TRUE)
            s
        },

        .formatCatCount = function(count, pct, dec_sym) {
            pct_str <- private$.formatTab1Num(pct, dec_sym, digits = 1, suffix = "%%")
            switch(self$options$statFormatCat,
                n_pct = paste0(count, " (", pct_str, ")"),
                pct_n = paste0(pct_str, " (", count, ")"),
                n = as.character(count),
                pct = pct_str,
                paste0(count, " (", pct_str, ")")
            )
        },

        .setOrAddRow = function(table_obj, row_key, row_values) {
            tryCatch(
                table_obj$setRow(rowKey = row_key, values = row_values),
                error = function(e) table_obj$addRow(rowKey = row_key, values = row_values)
            )
        },

        .runShapiroTest = function(x) {
            n <- length(x)
            if (n < 3) return(list(statistic = NA_real_, p.value = NA_real_))
            if (n <= 5000) {
                tryCatch(stats::shapiro.test(x), error = function(e) list(statistic = NA_real_, p.value = NA_real_))
            } else {
                private$.with_seed(42, function() {
                    tryCatch(stats::shapiro.test(sample(x, 5000)), error = function(e) list(statistic = NA_real_, p.value = NA_real_))
                })
            }
        },

        .skewness = function(x) {
            s <- stats::sd(x)
            if (is.na(s) || s == 0) return(NA_real_)
            mean((x - mean(x))^3) / (s^3)
        },

        .kurtosis = function(x) {
            s <- stats::sd(x)
            if (is.na(s) || s == 0) return(NA_real_)
            (mean((x - mean(x))^4) / (s^4)) - 3
        },

        .calcCatSmd = function(col1, col2) {
            s1 <- sum(col1)
            s2 <- sum(col2)
            if (s1 == 0 || s2 == 0) return(list(value = NA_real_, sep = FALSE))
            p1 <- as.numeric(col1 / s1)
            p2 <- as.numeric(col2 / s2)
            keep <- (col1 + col2) > 0
            p1 <- p1[keep]
            p2 <- p2[keep]
            k <- length(p1)
            if (k < 2) {
                if (k == 1 && all(abs(p1 - p2) <= 1e-12)) return(list(value = 0, sep = FALSE))
                return(list(value = NA_real_, sep = FALSE))
            }
            if (k == 2) {
                p1_val <- p1[2]
                p2_val <- p2[2]
                if (abs(p1_val - p2_val) <= 1e-12) return(list(value = 0, sep = FALSE))
                denom <- sqrt((p1_val * (1 - p1_val) + p2_val * (1 - p2_val)) / 2)
                if (is.na(denom) || denom <= 0) return(list(value = NA_real_, sep = TRUE))
                return(list(value = abs(p1_val - p2_val) / denom, sep = FALSE))
            }
            # Austin (2009) / Yang & Dalton (2012)
            p1_sub <- p1[1:(k - 1)]
            p2_sub <- p2[1:(k - 1)]
            diff_p <- p1_sub - p2_sub
            if (all(abs(diff_p) <= 1e-12)) return(list(value = 0, sep = FALSE))
            cov1 <- diag(p1_sub, nrow = k - 1, ncol = k - 1) - outer(p1_sub, p1_sub)
            cov2 <- diag(p2_sub, nrow = k - 1, ncol = k - 1) - outer(p2_sub, p2_sub)
            S <- 0.5 * (cov1 + cov2)
            S_inv <- tryCatch(solve(S), error = function(e) NULL)
            if (is.null(S_inv)) return(list(value = NA_real_, sep = TRUE))
            d2 <- as.numeric(t(diff_p) %*% S_inv %*% diff_p)
            if (is.na(d2) || d2 < 0) return(list(value = NA_real_, sep = FALSE))
            list(value = sqrt(d2), sep = FALSE)
        },

        .setupGroupContext = function(data) {
            group_name <- self$options$group
            group_selected <- !is.null(group_name) && group_name != "" && (group_name %in% names(data))
            has_group <- group_selected
            n_grp_na <- 0L
            group_col <- NULL
            grp_levels <- character(0)

            if (has_group) {
                group_col <- droplevels(as.factor(data[[group_name]]))
                grp_levels <- levels(group_col)
                grp_levels <- grp_levels[!is.na(grp_levels)]
                n_grp_na <- sum(is.na(group_col))
                if (length(grp_levels) < 2) has_group <- FALSE
            }

            if (group_selected && !has_group) {
                private$.setNotice(
                    ".oneGroup", jmvcore::NoticeType$INFO,
                    jmvcore::format(.("Grouping variable '{var}' has fewer than 2 observed levels; group comparisons were omitted."), var = group_name)
                )
            } else {
                private$.hideNotice(".oneGroup")
            }

            if (self$options$showPostHoc) {
                if (!has_group || length(grp_levels) < 3) {
                    self$results$postHoc$setVisible(FALSE)
                    self$results$postHoc$deleteRows()
                    private$.setNotice(".postHoc", jmvcore::NoticeType$INFO, .("Pairwise post-hoc analysis requires more than 2 comparison groups."))
                } else {
                    self$results$postHoc$setVisible(TRUE)
                    private$.hideNotice(".postHoc")
                }
            } else {
                self$results$postHoc$setVisible(FALSE)
                self$results$postHoc$deleteRows()
                private$.hideNotice(".postHoc")
            }

            list(
                group_name = group_name,
                has_group = has_group,
                group_col = group_col,
                grp_levels = grp_levels,
                n_grp_na = n_grp_na
            )
        },

        .getContDigits = function(x) {
            if (is.null(x) || length(x) == 0) return(2L)
            iqr_v <- tryCatch(stats::IQR(x, na.rm = TRUE), error = function(e) NA_real_)
            sd_v <- if (length(x) > 1) tryCatch(stats::sd(x, na.rm = TRUE), error = function(e) NA_real_) else NA_real_
            max_abs <- max(abs(x), na.rm = TRUE)
            spread_v <- if (is.finite(iqr_v) && iqr_v > 0) iqr_v else if (is.finite(sd_v) && sd_v > 0) sd_v else 0
            scale_ref <- if (is.finite(spread_v) && spread_v > 1e-12 * max(1, max_abs)) {
                spread_v
            } else {
                nz <- abs(x[x != 0])
                if (length(nz) > 0) stats::median(nz) else 1
            }
            if (!is.finite(scale_ref) || scale_ref <= 0) return(2L)
            digits <- as.integer(-floor(log10(scale_ref)) + 1L)
            max(2L, min(6L, digits))
        },

        .formatContSummary = function(mean_v, sd_v, med_v, q1_v, q3_v, ci_l, ci_h, norm_flag, dec_sym, digits = 2L) {
            f <- function(x) private$.formatTab1Num(x, dec_sym, digits = digits)
            fmt_choice <- self$options$statFormatCont
            if (self$options$method == "auto") {
                if (fmt_choice == "mean_sd") {
                    if (norm_flag) paste0(f(mean_v), " ± ", f(sd_v)) else paste0(f(med_v), " [", f(q1_v), "; ", f(q3_v), "]")
                } else if (fmt_choice == "median_iqr") {
                    paste0(f(med_v), " [", f(q1_v), "; ", f(q3_v), "]")
                } else if (fmt_choice == "mean_ci") {
                    paste0(f(mean_v), " (", f(ci_l), "; ", f(ci_h), ")")
                } else {
                    paste0(f(mean_v), " ± ", f(sd_v), "; ", f(med_v), " [", f(q1_v), "; ", f(q3_v), "]")
                }
            } else if (self$options$method == "param") {
                paste0(f(mean_v), " ± ", f(sd_v))
            } else {
                paste0(f(med_v), " [", f(q1_v), "; ", f(q3_v), "]")
            }
        },

        .testContinuousVar = function(df_sub, grp_levels, is_normal) {
            test_name <- ""
            stat_val <- NA_real_
            df_val <- NA_real_
            pval <- NA_real_
            smd_val <- NA_real_
            has_any_df <- FALSE

            if (length(unique(df_sub$g)) < 2) {
                return(list(test_name = test_name, stat_val = stat_val, df_val = df_val, pval = pval, smd_val = smd_val, has_any_df = has_any_df))
            }

            if (length(grp_levels) == 2) {
                if (is_normal) {
                    use_var_eq <- if (self$options$varEqual == "equal") {
                        TRUE
                    } else if (self$options$varEqual == "levene") {
                        p_lev <- tryCatch(car::leveneTest(y ~ g, data = df_sub)$"Pr(>F)"[1], error = function(e) NA_real_)
                        !is.na(p_lev) && p_lev >= 0.05
                    } else {
                        FALSE
                    }
                    tt <- tryCatch(stats::t.test(y ~ g, data = df_sub, var.equal = use_var_eq), error = function(e) NULL)
                    if (!is.null(tt)) {
                        pval <- tt$p.value
                        stat_val <- as.numeric(tt$statistic)
                        df_val <- as.numeric(tt$parameter)
                        has_any_df <- TRUE
                        test_name <- if (use_var_eq) .("Student's t-test") else .("Welch's t-test")
                    }
                } else {
                    wt <- tryCatch(stats::wilcox.test(y ~ g, data = df_sub, exact = FALSE), error = function(e) NULL)
                    if (!is.null(wt)) {
                        pval <- wt$p.value
                        stat_val <- as.numeric(wt$statistic)
                        df_val <- NA_real_
                        test_name <- .("Mann-Whitney U")
                    }
                }
                g1 <- df_sub$y[df_sub$g == grp_levels[1]]
                g2 <- df_sub$y[df_sub$g == grp_levels[2]]
                if (length(g1) > 1 && length(g2) > 1) {
                    s_pool <- sqrt(((length(g1) - 1) * stats::var(g1) + (length(g2) - 1) * stats::var(g2)) / (length(g1) + length(g2) - 2))
                    if (!is.na(s_pool) && s_pool > 0) smd_val <- abs(mean(g1) - mean(g2)) / s_pool
                }
            } else {
                if (is_normal) {
                    use_welch <- if (self$options$varEqual == "welch") {
                        TRUE
                    } else if (self$options$varEqual == "levene") {
                        p_lev <- tryCatch(car::leveneTest(y ~ g, data = df_sub)$"Pr(>F)"[1], error = function(e) NA_real_)
                        !is.na(p_lev) && p_lev < 0.05
                    } else {
                        FALSE
                    }
                    if (use_welch) {
                        ow <- tryCatch(stats::oneway.test(y ~ g, data = df_sub, var.equal = FALSE), error = function(e) NULL)
                        if (!is.null(ow)) {
                            pval <- ow$p.value; stat_val <- as.numeric(ow$statistic); df_val <- as.numeric(ow$parameter[2])
                            has_any_df <- TRUE; test_name <- .("Welch's ANOVA")
                        }
                    } else {
                        fit <- tryCatch(stats::aov(y ~ g, data = df_sub), error = function(e) NULL)
                        if (!is.null(fit)) {
                            sfit <- summary(fit)[[1]]
                            pval <- sfit$"Pr(>F)"[1]; stat_val <- as.numeric(sfit$"F value"[1]); df_val <- as.numeric(sfit$Df[2])
                            has_any_df <- TRUE; test_name <- .("One-way ANOVA")
                        }
                    }
                } else {
                    kt <- tryCatch(stats::kruskal.test(y ~ g, data = df_sub), error = function(e) NULL)
                    if (!is.null(kt)) {
                        pval <- kt$p.value; stat_val <- as.numeric(kt$statistic); df_val <- as.numeric(kt$parameter)
                        has_any_df <- TRUE; test_name <- .("Kruskal-Wallis")
                    }
                }
                pairs <- utils::combn(grp_levels, 2, simplify = FALSE)
                smd_pairs <- numeric(0)
                for (pr in pairs) {
                    g1 <- df_sub$y[df_sub$g == pr[1]]; g2 <- df_sub$y[df_sub$g == pr[2]]
                    if (length(g1) > 1 && length(g2) > 1) {
                        sp <- sqrt(((length(g1) - 1) * stats::var(g1) + (length(g2) - 1) * stats::var(g2)) / (length(g1) + length(g2) - 2))
                        if (!is.na(sp) && sp > 0) smd_pairs <- c(smd_pairs, abs(mean(g1) - mean(g2)) / sp)
                    }
                }
                if (length(smd_pairs) > 0) smd_val <- max(smd_pairs)
            }

            list(test_name = test_name, stat_val = stat_val, df_val = df_val, pval = pval, smd_val = smd_val, has_any_df = has_any_df)
        },

        .runContPostHoc = function(v, df_sub, grp_levels, is_normal) {
            pairs <- utils::combn(grp_levels, 2, simplify = FALSE)
            k_grp <- length(grp_levels)
            ph_raw_p <- numeric(0)
            ph_adj_p_direct <- numeric(0)
            ph_items <- list()
            used <- list(gh = FALSE, dscf = FALSE, tukey = FALSE, dunn = FALSE)

            for (pr in pairs) {
                sub_d <- df_sub[df_sub$g %in% pr, ]
                sub_d$g <- factor(sub_d$g, levels = pr)
                fn_ph <- NULL

                if (self$options$postHocMethod == "dscf") {
                    if (is_normal) {
                        d1 <- df_sub$y[df_sub$g == pr[1]]; d2 <- df_sub$y[df_sub$g == pr[2]]
                        n1 <- length(d1); n2 <- length(d2)
                        if (n1 > 1 && n2 > 1) {
                            s1 <- stats::sd(d1); s2 <- stats::sd(d2)
                            diff_val <- abs(mean(d1) - mean(d2))
                            se <- sqrt(s1^2 / n1 + s2^2 / n2)
                            df_gh <- if (isTRUE(se > 0)) (s1^2/n1 + s2^2/n2)^2 / (((s1^2/n1)^2 / (n1 - 1)) + ((s2^2/n2)^2 / (n2 - 1))) else NA_real_
                            if (isTRUE(se > 0) && isTRUE(is.finite(df_gh) && df_gh > 0)) {
                                t_val <- diff_val / se; q_stat <- sqrt(2) * t_val
                                p_ph <- 2 * stats::pt(t_val, df = df_gh, lower.tail = FALSE)
                                p_adj <- stats::ptukey(q_stat, nmeans = k_grp, df = df_gh, lower.tail = FALSE)
                                st_name <- "t"; st_val <- as.numeric(t_val)
                            } else {
                                p_ph <- NA_real_; p_adj <- NA_real_; st_name <- ""; st_val <- NA_real_
                            }
                        } else {
                            p_ph <- NA_real_; p_adj <- NA_real_; st_name <- ""; st_val <- NA_real_
                        }
                        nm_ph <- .("Games-Howell")
                        fn_ph <- .("Games-Howell adjustment across k groups (unequal variances).")
                        used$gh <- TRUE
                    } else {
                        y_pr <- sub_d$y
                        g_pr <- factor(sub_d$g, levels = pr)
                        n1 <- sum(g_pr == pr[1]); n2 <- sum(g_pr == pr[2]); N_pr <- n1 + n2
                        if (n1 >= 1 && n2 >= 1 && N_pr > 1) {
                            r <- rank(y_pr)
                            W1 <- sum(r[g_pr == pr[1]])
                            E_W <- n1 * (N_pr + 1) / 2
                            ties <- table(y_pr)
                            tie_adj <- sum(ties^3 - ties)
                            var_W <- (n1 * n2 * (N_pr + 1) / 12) - (n1 * n2 * tie_adj / (12 * N_pr * (N_pr - 1)))
                            if (isTRUE(var_W > 0)) {
                                z <- (W1 - E_W) / sqrt(var_W)
                                q_stat <- sqrt(2) * abs(z)
                                p_ph <- 2 * stats::pnorm(abs(z), lower.tail = FALSE)
                                p_adj <- stats::ptukey(q_stat, nmeans = k_grp, df = Inf, lower.tail = FALSE)
                                st_name <- "W"; st_val <- as.numeric(q_stat)
                            } else {
                                p_ph <- NA_real_; p_adj <- NA_real_; st_name <- ""; st_val <- NA_real_
                            }
                        } else {
                            p_ph <- NA_real_; p_adj <- NA_real_; st_name <- ""; st_val <- NA_real_
                        }
                        nm_ph <- .("Dwass-Steel-Critchlow-Fligner")
                        fn_ph <- .("Dwass-Steel-Critchlow-Fligner (DSCF) Studentized range adjustment across k groups.")
                        used$dscf <- TRUE
                    }
                    ph_raw_p <- c(ph_raw_p, p_ph)
                    ph_adj_p_direct <- c(ph_adj_p_direct, p_adj)
                } else if (self$options$postHocMethod == "tukey_dunn") {
                    if (is_normal) {
                        aov_fit <- tryCatch(stats::aov(y ~ g, data = df_sub), error = function(e) NULL)
                        s_aov <- if (!is.null(aov_fit)) tryCatch(summary(aov_fit)[[1]], error = function(e) NULL) else NULL
                        res_idx <- if (!is.null(s_aov)) which(trimws(rownames(s_aov)) == "Residuals") else integer(0)
                        ms_err <- if (length(res_idx) == 1) s_aov[res_idx, "Mean Sq"] else NA_real_
                        df_err <- if (length(res_idx) == 1) s_aov[res_idx, "Df"] else NA_real_
                        d1 <- df_sub$y[df_sub$g == pr[1]]; d2 <- df_sub$y[df_sub$g == pr[2]]
                        n1 <- length(d1); n2 <- length(d2)
                        if (n1 >= 1 && n2 >= 1 && isTRUE(df_err > 0) && isTRUE(ms_err > 0)) {
                            diff_val <- abs(mean(d1) - mean(d2))
                            se <- sqrt(ms_err * (1/n1 + 1/n2))
                            if (isTRUE(se > 0)) {
                                t_val <- diff_val / se; q_stat <- sqrt(2) * t_val
                                p_ph <- 2 * stats::pt(t_val, df = df_err, lower.tail = FALSE)
                                p_adj <- stats::ptukey(q_stat, nmeans = k_grp, df = df_err, lower.tail = FALSE)
                                st_name <- "q"; st_val <- as.numeric(q_stat)
                            } else {
                                p_ph <- NA_real_; p_adj <- NA_real_; st_name <- ""; st_val <- NA_real_
                            }
                        } else {
                            p_ph <- NA_real_; p_adj <- NA_real_; st_name <- ""; st_val <- NA_real_
                        }
                        nm_ph <- .("Tukey HSD")
                        fn_ph <- .("Tukey HSD adjustment across k groups.")
                        used$tukey <- TRUE
                        ph_raw_p <- c(ph_raw_p, p_ph)
                        ph_adj_p_direct <- c(ph_adj_p_direct, p_adj)
                    } else {
                        r_all <- rank(df_sub$y)
                        N_tot <- length(r_all)
                        ties <- table(df_sub$y)
                        tie_adj <- sum(ties^3 - ties)
                        n1 <- sum(df_sub$g == pr[1]); n2 <- sum(df_sub$g == pr[2])
                        if (n1 >= 1 && n2 >= 1 && N_tot > 1) {
                            r1_mean <- mean(r_all[df_sub$g == pr[1]]); r2_mean <- mean(r_all[df_sub$g == pr[2]])
                            se_var <- (N_tot * (N_tot + 1) / 12 - tie_adj / (12 * (N_tot - 1))) * (1/n1 + 1/n2)
                            if (isTRUE(se_var > 0)) {
                                z_dunn <- abs(r1_mean - r2_mean) / sqrt(se_var)
                                p_ph <- 2 * stats::pnorm(z_dunn, lower.tail = FALSE)
                                st_name <- "z"; st_val <- as.numeric(z_dunn)
                            } else {
                                p_ph <- NA_real_; st_name <- ""; st_val <- NA_real_
                            }
                        } else {
                            p_ph <- NA_real_; st_name <- ""; st_val <- NA_real_
                        }
                        nm_ph <- .("Dunn's test")
                        fn_ph <- .("Dunn's test with Holm correction across pairwise comparisons.")
                        used$dunn <- TRUE
                        ph_raw_p <- c(ph_raw_p, p_ph)
                    }
                } else {
                    if (is_normal) {
                        ph_t <- tryCatch(stats::t.test(y ~ g, data = sub_d, var.equal = FALSE), error = function(e) NULL)
                        p_ph <- if (!is.null(ph_t)) ph_t$p.value else NA_real_
                        st_name <- if (!is.null(ph_t)) "t" else ""
                        st_val <- if (!is.null(ph_t)) as.numeric(ph_t$statistic) else NA_real_
                        nm_ph <- .("Welch's t-test")
                    } else {
                        ph_t <- tryCatch(stats::wilcox.test(y ~ g, data = sub_d, exact = FALSE), error = function(e) NULL)
                        p_ph <- if (!is.null(ph_t)) ph_t$p.value else NA_real_
                        st_name <- if (!is.null(ph_t)) "W" else ""
                        st_val <- if (!is.null(ph_t)) as.numeric(ph_t$statistic) else NA_real_
                        nm_ph <- .("Mann-Whitney U")
                    }
                    ph_raw_p <- c(ph_raw_p, p_ph)
                }

                ph_items[[length(ph_items) + 1]] <- list(
                    comp = jmvcore::format(.("{group1} vs {group2}"), group1 = pr[1], group2 = pr[2]),
                    stat_name = st_name, stat = st_val, p_raw = p_ph, test = nm_ph, footnote = fn_ph
                )
            }

            final_adj_p <- if (length(ph_adj_p_direct) == length(ph_raw_p)) {
                ph_adj_p_direct
            } else {
                adj_m <- switch(self$options$postHocMethod, holm = "holm", bonferroni = "bonferroni", fdr = "BH", tukey_dunn = "holm", "holm")
                stats::p.adjust(ph_raw_p, method = adj_m)
            }

            ph_pairs_info <- list()
            for (k in seq_along(ph_items)) {
                item <- ph_items[[k]]
                ph_key <- paste0("ph_", v, "_", k)
                private$.setOrAddRow(self$results$postHoc, ph_key, list(
                    var = v, comp = item$comp, stat_name = item$stat_name, stat = item$stat,
                    p_raw = item$p_raw, p_adj = final_adj_p[k], test = item$test
                ))
                if (!is.null(item$footnote) && nzchar(item$footnote)) {
                    cell_t <- tryCatch(self$results$postHoc$getCell(rowKey = ph_key, col = "test"), error = function(e) NULL)
                    if (is.null(cell_t) || !(item$footnote %in% cell_t$footnotes)) {
                        self$results$postHoc$addFootnote(rowKey = ph_key, col = "test", note = item$footnote)
                    }
                }
                private$.addSigSymbol(self$results$postHoc, ph_key, "p_raw", item$p_raw)
                private$.addSigSymbol(self$results$postHoc, ph_key, "p_adj", final_adj_p[k])
                pr <- pairs[[k]]
                ph_pairs_info[[k]] <- list(i = which(grp_levels == pr[1]), j = which(grp_levels == pr[2]), grp1 = pr[1], grp2 = pr[2], p_adj = final_adj_p[k])
            }

            list(pairs_info = ph_pairs_info, used = used)
        },

        .populateNormAuditRows = function(v, vec_valid, vec_num, group_col, grp_levels, has_group,
                                          sw_tot, m_tot, s_tot, med_tot, iqr_tot) {
            n_total <- length(vec_valid)
            is_auto <- identical(self$options$method, "auto")
            fmt_dec <- function(p) {
                is_n <- is.na(p) || p >= self$options$normAlpha
                if (is_auto) {
                    if (is_n) .("Normal (Parametric)") else .("Non-normal (Non-parametric)")
                } else {
                    if (is_n) .("Normal") else .("Non-normal")
                }
            }
            dec_tot <- if (n_total == 0) {
                .("Insufficient data")
            } else if (has_group) {
                ""
            } else if (n_total < 3) {
                .("Too few observations (n < 3)")
            } else {
                fmt_dec(sw_tot$p.value)
            }
            private$.setOrAddRow(self$results$normAudit, paste0("na_", v, "_tot"), list(
                var = v, grp = .("Overall"), n = n_total, mean = m_tot, sd = s_tot,
                median = med_tot, iqr = iqr_tot,
                skew = if (n_total > 0) private$.skewness(vec_valid) else NA_real_,
                kurt = if (n_total > 0) private$.kurtosis(vec_valid) else NA_real_,
                sw_w = if (!is.na(sw_tot$statistic)) as.numeric(sw_tot$statistic) else NA_real_,
                sw_p = if (!is.na(sw_tot$p.value)) sw_tot$p.value else NA_real_,
                decision = dec_tot
            ))

            small_groups <- character(0)
            if (n_total > 0 && has_group) {
                for (g in grp_levels) {
                    v_g <- stats::na.omit(vec_num[group_col == g])
                    if (length(v_g) >= 3) {
                        sw_g <- private$.runShapiroTest(v_g)
                        dec_g <- fmt_dec(sw_g$p.value)
                        private$.setOrAddRow(self$results$normAudit, paste0("na_", v, "_", g), list(
                            var = v, grp = as.character(g), n = length(v_g), mean = mean(v_g), sd = stats::sd(v_g),
                            median = stats::median(v_g), iqr = stats::IQR(v_g),
                            skew = private$.skewness(v_g), kurt = private$.kurtosis(v_g),
                            sw_w = if (!is.na(sw_g$statistic)) as.numeric(sw_g$statistic) else NA_real_,
                            sw_p = if (!is.na(sw_g$p.value)) sw_g$p.value else NA_real_,
                            decision = dec_g
                        ))
                    } else {
                        small_groups <- c(small_groups, jmvcore::format("{var} ({grp}: n = {n})", var = v, grp = g, n = length(v_g)))
                    }
                }
            }
            small_groups
        },

        .processContinuousVar = function(v, vec, group_col, grp_levels, has_group, dec_sym, has_df_col) {
            vec_num <- as.numeric(vec)
            vec_valid <- stats::na.omit(vec_num)
            n_total <- length(vec_valid)

            if (n_total > 0) {
                m_tot <- mean(vec_valid); s_tot <- stats::sd(vec_valid)
                med_tot <- stats::median(vec_valid)
                q1_tot <- as.numeric(stats::quantile(vec_valid, 0.25))
                q3_tot <- as.numeric(stats::quantile(vec_valid, 0.75))
                iqr_tot <- q3_tot - q1_tot
                se_tot <- if (n_total > 1) s_tot / sqrt(n_total) else 0
                ci_l_tot <- m_tot - stats::qt(0.975, df = max(1, n_total - 1)) * se_tot
                ci_h_tot <- m_tot + stats::qt(0.975, df = max(1, n_total - 1)) * se_tot
                sw_tot <- private$.runShapiroTest(vec_valid)
            } else {
                m_tot <- NA_real_; s_tot <- NA_real_; med_tot <- NA_real_
                q1_tot <- NA_real_; q3_tot <- NA_real_; iqr_tot <- NA_real_
                ci_l_tot <- NA_real_; ci_h_tot <- NA_real_
                sw_tot <- list(statistic = NA_real_, p.value = NA_real_)
            }

            is_normal <- TRUE
            if (self$options$method == "nonparam") {
                is_normal <- FALSE
            } else if (self$options$method == "auto" && n_total > 0) {
                alpha_norm <- self$options$normAlpha
                if (has_group && length(grp_levels) >= 2) {
                    for (g in grp_levels) {
                        v_g <- stats::na.omit(vec_num[group_col == g])
                        if (length(v_g) >= 3) {
                            sw_g <- private$.runShapiroTest(v_g)
                            if (!is.na(sw_g$p.value) && sw_g$p.value < alpha_norm) {
                                is_normal <- FALSE
                                break
                            }
                        }
                    }
                } else if (!is.na(sw_tot$p.value) && sw_tot$p.value < alpha_norm) {
                    is_normal <- FALSE
                }
            }

            summary_label <- if (self$options$method == "auto") {
                switch(self$options$statFormatCont,
                    mean_sd = if (is_normal) .("Mean ± SD") else .("Median [Q1; Q3]"),
                    median_iqr = .("Median [Q1; Q3]"),
                    mean_ci = .("Mean (95% CI)"),
                    .("Mean ± SD / Median [Q1; Q3]")
                )
            } else if (self$options$method == "param") {
                .("Mean ± SD")
            } else {
                .("Median [Q1; Q3]")
            }

            cont_digits <- if (n_total > 0) private$.getContDigits(vec_valid) else 2L

            total_str <- if (n_total > 0) {
                private$.formatContSummary(m_tot, s_tot, med_tot, q1_tot, q3_tot, ci_l_tot, ci_h_tot, is_normal, dec_sym, digits = cont_digits)
            } else {
                "–"
            }

            grp_vals <- list()
            if (has_group) {
                for (i in seq_along(grp_levels)) {
                    v_g <- stats::na.omit(vec_num[group_col == grp_levels[i]])
                    if (length(v_g) > 0) {
                        m_g <- mean(v_g); s_g <- stats::sd(v_g); med_g <- stats::median(v_g)
                        q1_g <- as.numeric(stats::quantile(v_g, 0.25)); q3_g <- as.numeric(stats::quantile(v_g, 0.75))
                        se_g <- if (length(v_g) > 1) s_g / sqrt(length(v_g)) else 0
                        ci_l_g <- m_g - stats::qt(0.975, df = max(1, length(v_g) - 1)) * se_g
                        ci_h_g <- m_g + stats::qt(0.975, df = max(1, length(v_g) - 1)) * se_g
                        grp_vals[[paste0("grp_", i)]] <- private$.formatContSummary(m_g, s_g, med_g, q1_g, q3_g, ci_l_g, ci_h_g, is_normal, dec_sym, digits = cont_digits)
                    } else {
                        grp_vals[[paste0("grp_", i)]] <- "–"
                    }
                }
            }

            test_res <- list(test_name = "", stat_val = NA_real_, df_val = NA_real_, pval = NA_real_, smd_val = NA_real_, has_any_df = FALSE)
            df_sub <- NULL
            if (n_total > 0 && has_group) {
                df_sub <- stats::na.omit(data.frame(y = vec_num, g = group_col))
                df_sub$g <- droplevels(df_sub$g)
                test_res <- private$.testContinuousVar(df_sub, grp_levels, is_normal)
            }

            row_data <- list(var = v, level = summary_label, total = total_str)
            for (nm in names(grp_vals)) row_data[[nm]] <- grp_vals[[nm]]
            if (self$options$showStat) {
                row_data[["stat"]] <- test_res$stat_val
                if (has_df_col) row_data[["df"]] <- test_res$df_val
            }
            if (self$options$showPval) row_data[["p"]] <- test_res$pval
            if (self$options$showSmd) row_data[["smd"]] <- test_res$smd_val
            if (self$options$showTestName) row_data[["test"]] <- test_res$test_name

            cur_key <- paste0("var_", v)
            private$.setOrAddRow(self$results$tab1, cur_key, row_data)
            if (has_group && self$options$showPval && !is.na(test_res$pval)) {
                private$.addSigSymbol(self$results$tab1, cur_key, "p", test_res$pval)
            }

            n_na_tot <- sum(is.na(vec_num))
            if ((self$options$missing == "always") || (self$options$missing == "ifany" && n_na_tot > 0)) {
                na_row_data <- list(
                    var = v, level = .("Missing"),
                    total = paste0(n_na_tot, " (", private$.formatTab1Num(100 * n_na_tot / length(vec_num), dec_sym, 1, "%%"), ")")
                )
                if (has_group) {
                    for (i in seq_along(grp_levels)) {
                        g <- grp_levels[i]
                        n_g_tot <- sum(group_col == g, na.rm = TRUE)
                        n_g_na <- sum(is.na(vec_num[group_col == g]))
                        pct_g_na <- if (n_g_tot > 0) 100 * n_g_na / n_g_tot else 0
                        na_row_data[[paste0("grp_", i)]] <- paste0(n_g_na, " (", private$.formatTab1Num(pct_g_na, dec_sym, 1, "%%"), ")")
                    }
                }
                private$.setOrAddRow(self$results$tab1, paste0("var_", v, "_na"), na_row_data)
            }

            norm_audit_small_groups <- character(0)
            if (self$options$showNormAudit) {
                norm_audit_small_groups <- private$.populateNormAuditRows(v, vec_valid, vec_num, group_col, grp_levels, has_group, sw_tot, m_tot, s_tot, med_tot, iqr_tot)
            }

            ph_res <- list(pairs_info = list(), used = list(gh = FALSE, dscf = FALSE, tukey = FALSE, dunn = FALSE))
            if (n_total > 0 && self$options$showPostHoc && has_group && length(grp_levels) >= 3) {
                ph_res <- private$.runContPostHoc(v, df_sub, grp_levels, is_normal)
            }

            list(
                pval = test_res$pval, row_key = cur_key,
                has_any_df = test_res$has_any_df,
                has_norm = n_total > 0 && is_normal,
                has_nonnorm = n_total > 0 && !is_normal,
                norm_audit_small_groups = norm_audit_small_groups,
                ph_used = ph_res$used,
                plot_stat = list(pval = test_res$pval, test_name = test_res$test_name, is_normal = is_normal, post_hoc = ph_res$pairs_info, is_cat = FALSE)
            )
        },

        .testCategoricalVar = function(f_vec, group_col) {
            test_name <- ""; stat_val <- NA_real_; df_val <- NA_integer_; pval <- NA_real_; smd_val <- NA_real_; smd_sep <- FALSE; has_any_df <- FALSE
            ord_mode <- "none"
            valid_mask <- !is.na(f_vec) & !is.na(group_col)
            f_sub <- droplevels(f_vec[valid_mask])
            g_sub <- droplevels(group_col[valid_mask])
            row_ord <- is.ordered(f_sub)
            grp_ord <- is.ordered(g_sub)
            tab <- table(f_sub, g_sub)
            if (nrow(tab) < 2 || ncol(tab) < 2) {
                return(list(test_name = test_name, stat_val = stat_val, df_val = df_val, pval = pval, smd_val = smd_val, smd_sep = smd_sep, has_any_df = has_any_df, ord_mode = ord_mode))
            }

            run_fisher_fallback <- function(allow_chisq = FALSE) {
                ft <- tryCatch(stats::fisher.test(tab, workspace = 2e7), error = function(e) NULL)
                is_mc <- FALSE
                if (is.null(ft)) {
                    err_fn <- if (allow_chisq) function(e) stats::chisq.test(tab, correct = (nrow(tab) == 2 && ncol(tab) == 2)) else function(e) NULL
                    ft <- private$.with_seed(42, function() {
                        tryCatch(stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000), error = err_fn)
                    })
                    is_mc <- TRUE
                }
                if (is.null(ft)) return(NULL)
                if (inherits(ft, "htest") && grepl("Fisher", ft$method)) {
                    list(pval = ft$p.value, stat_val = NA_real_, df_val = NA_integer_, has_df = FALSE,
                         test_name = if (is_mc) .("Fisher's exact test (Monte Carlo)") else .("Fisher's exact test"))
                } else {
                    df_c <- if (!is.null(ft$parameter)) as.integer(round(ft$parameter)) else NA_integer_
                    list(pval = ft$p.value,
                         stat_val = if (!is.null(ft$statistic)) as.numeric(ft$statistic) else NA_real_,
                         df_val = df_c, has_df = !is.na(df_c),
                         test_name = .("Chi-square (continuity corr.)"))
                }
            }

            res_t <- NULL
            if (identical(self$options$ordTest, "trend") && (row_ord || grp_ord)) {
                if ((row_ord && grp_ord) || (row_ord && ncol(tab) == 2L) || (grp_ord && nrow(tab) == 2L)) {
                    r_sc <- as.numeric(f_sub)
                    c_sc <- as.numeric(g_sub)
                    n_tot <- length(r_sc)
                    if (n_tot >= 2 && stats::sd(r_sc) > 0 && stats::sd(c_sc) > 0) {
                        cor_rc <- stats::cor(r_sc, c_sc)
                        m2 <- (n_tot - 1) * (cor_rc^2)
                        res_t <- list(
                            pval = stats::pchisq(m2, df = 1, lower.tail = FALSE),
                            stat_val = m2,
                            df_val = 1L,
                            has_df = TRUE,
                            test_name = .("Linear-by-linear trend")
                        )
                        ord_mode <- "linear_trend"
                    }
                } else if (row_ord && !grp_ord && ncol(tab) >= 3L) {
                    kt <- tryCatch(stats::kruskal.test(as.numeric(f_sub) ~ factor(g_sub)), error = function(e) NULL)
                    if (!is.null(kt)) {
                        res_t <- list(
                            pval = kt$p.value,
                            stat_val = as.numeric(kt$statistic),
                            df_val = as.integer(round(kt$parameter)),
                            has_df = TRUE,
                            test_name = .("Kruskal-Wallis (ordinal)")
                        )
                        ord_mode <- "kruskal_ord"
                    }
                } else {
                    ord_mode <- "unordered_fallback"
                }
            }

            if (is.null(res_t)) {
                if (self$options$catTest == "fisher") {
                    res_t <- run_fisher_fallback(allow_chisq = FALSE)
                } else if (self$options$catTest == "chisq") {
                    ct <- tryCatch(stats::chisq.test(tab, correct = FALSE), error = function(e) NULL)
                    if (!is.null(ct)) {
                        res_t <- list(pval = ct$p.value, stat_val = as.numeric(ct$statistic),
                                      df_val = as.integer(round(ct$parameter)), has_df = TRUE, test_name = .("Chi-square test"))
                    }
                } else {
                    exp_c <- tryCatch(outer(rowSums(tab), colSums(tab)) / sum(tab), error = function(e) NULL)
                    if (!is.null(exp_c) && any(exp_c < 5)) {
                        res_t <- run_fisher_fallback(allow_chisq = TRUE)
                    } else {
                        ct <- tryCatch(stats::chisq.test(tab, correct = FALSE), error = function(e) NULL)
                        if (!is.null(ct)) {
                            res_t <- list(pval = ct$p.value, stat_val = as.numeric(ct$statistic),
                                          df_val = as.integer(round(ct$parameter)), has_df = TRUE, test_name = .("Chi-square test"))
                        }
                    }
                }
                if (identical(self$options$ordTest, "nominal") && (row_ord || grp_ord)) {
                    ord_mode <- "nominal_note"
                }
            }
            if (!is.null(res_t)) {
                pval <- res_t$pval; stat_val <- res_t$stat_val; df_val <- res_t$df_val
                has_any_df <- res_t$has_df; test_name <- res_t$test_name
            }

            if (ncol(tab) == 2) {
                smd_res <- private$.calcCatSmd(tab[, 1], tab[, 2])
                smd_val <- smd_res$value
                smd_sep <- isTRUE(smd_res$sep)
            } else if (ncol(tab) >= 3) {
                all_pairs <- utils::combn(ncol(tab), 2, simplify = FALSE)
                pair_res <- lapply(all_pairs, function(pr) private$.calcCatSmd(tab[, pr[1]], tab[, pr[2]]))
                pair_seps <- vapply(pair_res, function(r) isTRUE(r$sep), logical(1))
                if (any(pair_seps)) {
                    smd_val <- NA_real_
                    smd_sep <- TRUE
                } else {
                    pair_smds <- vapply(pair_res, function(r) r$value, numeric(1))
                    pair_smds <- pair_smds[!is.na(pair_smds)]
                    if (length(pair_smds) > 0) smd_val <- max(pair_smds)
                }
            }

            list(test_name = test_name, stat_val = stat_val, df_val = df_val, pval = pval, smd_val = smd_val, smd_sep = smd_sep, has_any_df = has_any_df, ord_mode = ord_mode)
        },

        .runCatPostHoc = function(v, f_vec, group_col, grp_levels) {
            pairs <- utils::combn(grp_levels, 2, simplify = FALSE)
            ph_raw_p <- numeric(0)
            ph_items <- list()
            used_cat <- FALSE

            for (pr in pairs) {
                sub_mask <- group_col %in% pr & !is.na(f_vec)
                tab_pr <- table(droplevels(f_vec[sub_mask]), factor(group_col[sub_mask], levels = pr))
                if (nrow(tab_pr) < 2 || ncol(tab_pr) < 2) {
                    p_ph <- NA_real_; st_name <- ""; st_val <- NA_real_; nm_ph <- ""
                } else {
                    ft_pr <- tryCatch(stats::fisher.test(tab_pr, workspace = 2e7), error = function(e) NULL)
                    is_mc_pr <- FALSE
                    if (is.null(ft_pr)) {
                        ft_pr <- private$.with_seed(42, function() {
                            tryCatch(stats::fisher.test(tab_pr, simulate.p.value = TRUE, B = 10000), error = function(e) stats::chisq.test(tab_pr))
                        })
                        is_mc_pr <- TRUE
                    }
                    p_ph <- if (!is.null(ft_pr)) ft_pr$p.value else NA_real_
                    st_name <- if (!is.null(ft_pr$statistic)) "χ²" else ""
                    st_val <- if (!is.null(ft_pr$statistic)) as.numeric(ft_pr$statistic) else NA_real_
                    nm_ph <- if (inherits(ft_pr, "htest") && grepl("Fisher", ft_pr$method)) {
                        if (is_mc_pr) .("Fisher's exact test (Monte Carlo)") else .("Fisher's exact test")
                    } else {
                        .("Chi-square test")
                    }
                }
                if (nzchar(nm_ph)) used_cat <- TRUE
                fn_ph_cat <- if (self$options$postHocMethod %in% c("tukey_dunn", "dscf") && nzchar(nm_ph)) {
                    .("Pairwise categorical test with Holm correction.")
                } else {
                    NULL
                }
                ph_raw_p <- c(ph_raw_p, p_ph)
                ph_items[[length(ph_items) + 1]] <- list(
                    comp = jmvcore::format(.("{group1} vs {group2}"), group1 = pr[1], group2 = pr[2]),
                    stat_name = st_name, stat = st_val, p_raw = p_ph, test = nm_ph, footnote = fn_ph_cat
                )
            }

            adj_m <- switch(self$options$postHocMethod, holm = "holm", bonferroni = "bonferroni", fdr = "BH", tukey_dunn = "holm", dscf = "holm", "holm")
            ph_adj_p <- stats::p.adjust(ph_raw_p, method = adj_m)
            ph_pairs_info <- list()

            for (k in seq_along(ph_items)) {
                item <- ph_items[[k]]
                ph_key <- paste0("ph_", v, "_", k)
                private$.setOrAddRow(self$results$postHoc, ph_key, list(
                    var = v, comp = item$comp, stat_name = item$stat_name, stat = item$stat,
                    p_raw = item$p_raw, p_adj = ph_adj_p[k], test = item$test
                ))
                if (!is.null(item$footnote) && nzchar(item$footnote)) {
                    cell_t <- tryCatch(self$results$postHoc$getCell(rowKey = ph_key, col = "test"), error = function(e) NULL)
                    if (is.null(cell_t) || !(item$footnote %in% cell_t$footnotes)) {
                        self$results$postHoc$addFootnote(rowKey = ph_key, col = "test", note = item$footnote)
                    }
                }
                private$.addSigSymbol(self$results$postHoc, ph_key, "p_raw", item$p_raw)
                private$.addSigSymbol(self$results$postHoc, ph_key, "p_adj", ph_adj_p[k])
                pr <- pairs[[k]]
                ph_pairs_info[[k]] <- list(i = which(grp_levels == pr[1]), j = which(grp_levels == pr[2]), grp1 = pr[1], grp2 = pr[2], p_adj = ph_adj_p[k])
            }

            list(pairs_info = ph_pairs_info, used_cat = used_cat)
        },

        .processCategoricalVar = function(v, vec, group_col, grp_levels, has_group, dec_sym, has_df_col) {
            f_vec <- droplevels(as.factor(vec))
            cat_levels <- levels(f_vec)
            n_total_cat <- sum(!is.na(f_vec))

            test_res <- if (has_group) {
                private$.testCategoricalVar(f_vec, group_col)
            } else {
                list(test_name = "", stat_val = NA_real_, df_val = NA_integer_, pval = NA_real_, smd_val = NA_real_, smd_sep = FALSE, has_any_df = FALSE, ord_mode = "none")
            }

            header_label <- switch(self$options$statFormatCat, n_pct = .("n (%)"), pct_n = .("% (n)"), n = .("n"), pct = .("%"))
            head_row_data <- list(var = v, level = header_label, total = jmvcore::format(.("N = {n}"), n = n_total_cat))
            if (has_group) {
                for (i in seq_along(grp_levels)) {
                    n_g_tot <- sum(!is.na(f_vec[group_col == grp_levels[i]]))
                    head_row_data[[paste0("grp_", i)]] <- jmvcore::format(.("N = {n}"), n = n_g_tot)
                }
                if (self$options$showStat) {
                    head_row_data[["stat"]] <- test_res$stat_val
                    if (has_df_col) head_row_data[["df"]] <- test_res$df_val
                }
                if (self$options$showPval) head_row_data[["p"]] <- test_res$pval
                if (self$options$showSmd) head_row_data[["smd"]] <- test_res$smd_val
                if (self$options$showTestName) head_row_data[["test"]] <- test_res$test_name
            }

            cur_key <- paste0("var_", v)
            private$.setOrAddRow(self$results$tab1, cur_key, head_row_data)
            if (has_group && self$options$showPval && !is.na(test_res$pval)) {
                private$.addSigSymbol(self$results$tab1, cur_key, "p", test_res$pval)
            }
            if (has_group && self$options$showSmd && isTRUE(test_res$smd_sep)) {
                smd_sep_note <- .("SMD is undefined due to complete separation (zero within-group variance).")
                cell_s <- tryCatch(self$results$tab1$getCell(rowKey = cur_key, col = "smd"), error = function(e) NULL)
                if (is.null(cell_s) || !(smd_sep_note %in% cell_s$footnotes)) {
                    self$results$tab1$addFootnote(rowKey = cur_key, col = "smd", note = smd_sep_note)
                }
            }

            for (lvl in cat_levels) {
                cnt_tot <- sum(f_vec == lvl, na.rm = TRUE)
                lvl_row_data <- list(
                    var = v, level = as.character(lvl),
                    total = private$.formatCatCount(cnt_tot, if (n_total_cat > 0) 100 * cnt_tot / n_total_cat else 0, dec_sym)
                )
                if (has_group) {
                    row_grp_tot <- sum(f_vec == lvl & !is.na(group_col), na.rm = TRUE)
                    for (i in seq_along(grp_levels)) {
                        g <- grp_levels[i]
                        cnt_g <- sum(f_vec == lvl & group_col == g, na.rm = TRUE)
                        base_g <- if (self$options$pctType == "col") sum(!is.na(f_vec[group_col == g])) else row_grp_tot
                        lvl_row_data[[paste0("grp_", i)]] <- private$.formatCatCount(cnt_g, if (base_g > 0) 100 * cnt_g / base_g else 0, dec_sym)
                    }
                }
                private$.setOrAddRow(self$results$tab1, paste0("var_", v, "_lvl_", lvl), lvl_row_data)
            }

            n_na_cat <- sum(is.na(f_vec))
            if ((self$options$missing == "always") || (self$options$missing == "ifany" && n_na_cat > 0)) {
                na_cat_data <- list(
                    var = v, level = .("Missing"),
                    total = paste0(n_na_cat, " (", private$.formatTab1Num(100 * n_na_cat / length(f_vec), dec_sym, 1, "%%"), ")")
                )
                if (has_group) {
                    for (i in seq_along(grp_levels)) {
                        g <- grp_levels[i]
                        n_g_tot <- sum(group_col == g, na.rm = TRUE)
                        n_g_na <- sum(is.na(f_vec[group_col == g]))
                        pct_g_na <- if (n_g_tot > 0) 100 * n_g_na / n_g_tot else 0
                        na_cat_data[[paste0("grp_", i)]] <- paste0(n_g_na, " (", private$.formatTab1Num(pct_g_na, dec_sym, 1, "%%"), ")")
                    }
                }
                private$.setOrAddRow(self$results$tab1, paste0("var_", v, "_na"), na_cat_data)
            }

            ph_pairs_info <- list()
            used_cat <- FALSE
            if (self$options$showPostHoc && has_group && length(grp_levels) >= 3) {
                ph_res <- private$.runCatPostHoc(v, f_vec, group_col, grp_levels)
                ph_pairs_info <- ph_res$pairs_info
                used_cat <- ph_res$used_cat
            }

            list(
                pval = test_res$pval, row_key = cur_key,
                has_any_df = test_res$has_any_df, used_cat = used_cat,
                ord_mode = test_res$ord_mode,
                plot_stat = list(pval = test_res$pval, test_name = test_res$test_name, is_normal = FALSE, post_hoc = ph_pairs_info, is_cat = TRUE)
            )
        },

        .finalizeTab1Notes = function(has_cont_vars, has_cat_vars, has_norm_cont, has_nonnorm_cont,
                                     has_group, n_grp_na, grp_levels, p_raw_vector, p_row_keys,
                                     ph_flags, has_df_col, has_any_df, ord_vars = NULL,
                                     norm_audit_small_groups = character(0)) {
            if (self$options$padjust != "none" && length(p_raw_vector) > 0) {
                p_adj_vector <- stats::p.adjust(p_raw_vector, method = self$options$padjust)
                for (k in seq_along(p_row_keys)) {
                    rk <- p_row_keys[k]
                    self$results$tab1$setCell(rowKey = rk, col = "padj", value = p_adj_vector[k])
                    private$.addSigSymbol(self$results$tab1, rk, "padj", p_adj_vector[k])
                }
            }

            if (self$options$showStat && has_df_col) {
                col_df <- tryCatch(self$results$tab1$getColumn("df"), error = function(e) NULL)
                if (!is.null(col_df)) col_df$setVisible(has_any_df)
            }

            # NBSP before [Q1; Q3] prevents jmvcore::Translator$translate() in setNote()
            # from parsing " [...]" in interpolated strings as gettext [context]
            cont_str <- if (self$options$method == "param") {
                .("Mean ± SD")
            } else if (self$options$method == "nonparam") {
                .("Median\u00A0[Q1; Q3]")
            } else if (self$options$statFormatCont == "mean_ci") {
                .("Mean (95% CI)")
            } else if (self$options$statFormatCont == "median_iqr") {
                .("Median\u00A0[Q1; Q3]")
            } else if (self$options$statFormatCont == "both") {
                .("Mean ± SD and Median\u00A0[Q1; Q3]")
            } else if (has_norm_cont && has_nonnorm_cont) {
                .("Mean ± SD or Median\u00A0[Q1; Q3]")
            } else if (has_norm_cont && !has_nonnorm_cont) {
                .("Mean ± SD")
            } else if (!has_norm_cont && has_nonnorm_cont) {
                .("Median\u00A0[Q1; Q3]")
            } else {
                .("Mean ± SD or Median\u00A0[Q1; Q3]")
            }

            cat_str <- switch(self$options$statFormatCat, n_pct = "n (%)", pct_n = "% (n)", n = "n", pct = "%", "n (%)")
            summary_desc <- if (has_cont_vars && has_cat_vars) {
                jmvcore::format(.("Values are {cont} for continuous variables; {cat} for categorical variables."), cont = cont_str, cat = cat_str)
            } else if (has_cont_vars) {
                jmvcore::format(.("Values are {cont} for continuous variables."), cont = cont_str)
            } else if (has_cat_vars) {
                jmvcore::format(.("Values are {cat} for categorical variables."), cat = cat_str)
            } else {
                ""
            }

            note_text <- paste(Filter(nzchar, c(summary_desc, if (has_group) .("p-values test for differences across groups.") else "")), collapse = " ")
            self$results$tab1$setNote("summary_note", note_text)

            if (has_group && n_grp_na > 0) {
                self$results$tab1$setNote("grp_na_note", jmvcore::format(
                    .("Observations with missing grouping values (n = {n}) are included in Overall totals and excluded from group columns and comparisons."), n = n_grp_na
                ))
            } else {
                self$results$tab1$setNote("grp_na_note", NULL)
            }

            if (has_group && self$options$showSmd && length(grp_levels) >= 3) {
                self$results$tab1$setNote("smd_max_note", .("Standardized mean difference (SMD) for ≥ 3 groups represents the maximum pairwise SMD across all group comparisons."))
            } else {
                self$results$tab1$setNote("smd_max_note", NULL)
            }

            if (has_group && self$options$padjust != "none" && length(p_raw_vector) > 0) {
                padj_method_title <- switch(self$options$padjust,
                    holm = .("Holm"), bonferroni = .("Bonferroni"),
                    BH = .("Benjamini-Hochberg (FDR)"), BY = .("Benjamini-Yekutieli"), self$options$padjust
                )
                self$results$tab1$setNote("padj_note", jmvcore::format(
                    .("p (adj) values adjusted for multiple comparisons using {method} method."), method = padj_method_title
                ))
            } else {
                self$results$tab1$setNote("padj_note", NULL)
            }

            if (self$results$postHoc$visible && self$results$postHoc$rowCount > 0) {
                adj_parts <- character(0)
                if (self$options$postHocMethod == "holm") {
                    adj_parts <- c(adj_parts, .("Holm"))
                } else if (self$options$postHocMethod == "bonferroni") {
                    adj_parts <- c(adj_parts, .("Bonferroni"))
                } else if (self$options$postHocMethod == "fdr") {
                    adj_parts <- c(adj_parts, .("Benjamini-Hochberg (FDR)"))
                } else if (self$options$postHocMethod == "tukey_dunn") {
                    if (ph_flags$tukey) adj_parts <- c(adj_parts, .("Tukey HSD (parametric)"))
                    if (ph_flags$dunn && ph_flags$cat) {
                        adj_parts <- c(adj_parts, .("Holm (Dunn's test and categorical comparisons)"))
                    } else if (ph_flags$dunn) {
                        adj_parts <- c(adj_parts, .("Holm (Dunn's test)"))
                    } else if (ph_flags$cat) {
                        adj_parts <- c(adj_parts, .("Holm (categorical comparisons)"))
                    }
                } else if (self$options$postHocMethod == "dscf") {
                    if (ph_flags$gh) adj_parts <- c(adj_parts, .("Games-Howell (parametric)"))
                    if (ph_flags$dscf) adj_parts <- c(adj_parts, .("DSCF (non-parametric)"))
                    if (ph_flags$cat) adj_parts <- c(adj_parts, .("Holm (categorical comparisons)"))
                }
                if (length(adj_parts) > 0) {
                    self$results$postHoc$setNote("method_note", jmvcore::format(
                        .("Pairwise post-hoc p-values adjusted using {method} method."), method = paste(adj_parts, collapse = "; ")
                    ))
                } else {
                    self$results$postHoc$setNote("method_note", NULL)
                }
            } else {
                self$results$postHoc$setNote("method_note", NULL)
            }

            has_ph_rows <- isTRUE(self$results$postHoc$visible) && self$results$postHoc$rowCount > 0
            if (has_group && self$options$flag && (self$options$showPval || self$options$padjust != "none" || has_ph_rows)) {
                sign_note <- "* p < .05, ** p < .01, *** p < .001"
                if (self$options$showPval || self$options$padjust != "none") {
                    self$results$tab1$setNote("flag_note", sign_note)
                } else {
                    self$results$tab1$setNote("flag_note", NULL)
                }
                if (has_ph_rows) {
                    self$results$postHoc$setNote("flag_note", sign_note)
                } else {
                    self$results$postHoc$setNote("flag_note", NULL)
                }
            } else {
                self$results$tab1$setNote("flag_note", NULL)
                self$results$postHoc$setNote("flag_note", NULL)
            }

            if (has_group && has_norm_cont && identical(self$options$varEqual, "levene")) {
                self$results$tab1$setNote("levene_note", .("Homogeneity of variance was assessed with Levene's test (α = .05); Student's t / One-way ANOVA is used when p ≥ .05 and Welch's test when p < .05."))
            } else {
                self$results$tab1$setNote("levene_note", NULL)
            }

            if (isTRUE(self$options$showNormAudit) && length(norm_audit_small_groups) > 0) {
                self$results$normAudit$setNote("small_groups_note", jmvcore::format(
                    .("Groups with n < 3 were omitted from Shapiro-Wilk normality testing: {groups}."),
                    groups = paste(norm_audit_small_groups, collapse = "; ")
                ))
            } else {
                self$results$normAudit$setNote("small_groups_note", NULL)
            }

            ord_notes <- character(0)
            if (has_group && !is.null(ord_vars)) {
                if (length(ord_vars$nominal) > 0) {
                    ord_notes <- c(ord_notes, jmvcore::format(
                        .("Ordered categorical variable(s) ({vars}) were analyzed using nominal tests (Pearson's chi-square / Fisher's exact test) per the Nominal option."),
                        vars = paste(ord_vars$nominal, collapse = ", ")
                    ))
                }
                if (length(ord_vars$trend) > 0) {
                    ord_notes <- c(ord_notes, jmvcore::format(
                        .("Ordered variable(s) ({vars}) were analyzed using the Linear-by-Linear Mantel-Haenszel trend test based on integer level scores (1..k)."),
                        vars = paste(ord_vars$trend, collapse = ", ")
                    ))
                }
                if (length(ord_vars$kw) > 0) {
                    ord_notes <- c(ord_notes, jmvcore::format(
                        .("Ordered categorical variable(s) ({vars}) across unordered groups were analyzed using the Kruskal-Wallis test on integer level scores (1..k)."),
                        vars = paste(ord_vars$kw, collapse = ", ")
                    ))
                }
                if (length(ord_vars$fallback) > 0) {
                    ord_notes <- c(ord_notes, jmvcore::format(
                        .("Nominal variable(s) with >= 3 levels ({vars}) across ordered groups fell back to unordered contingency tests."),
                        vars = paste(ord_vars$fallback, collapse = ", ")
                    ))
                }
            }
            self$results$tab1$setNote("ord_note", if (length(ord_notes) > 0) paste(ord_notes, collapse = " ") else NULL)

            self$results$tab1$setRefs(if (has_group && isTRUE(self$options$showSmd)) "austin2009" else character(0))

            ph_refs <- character(0)
            if (self$results$postHoc$visible && self$results$postHoc$rowCount > 0) {
                if (isTRUE(ph_flags$gh)) ph_refs <- c(ph_refs, "games1976")
                if (isTRUE(ph_flags$dscf)) ph_refs <- c(ph_refs, "dwass1960", "steel1960", "critchlow1991")
                if (isTRUE(ph_flags$dunn)) ph_refs <- c(ph_refs, "dunn1964")
            }
            self$results$postHoc$setRefs(ph_refs)
        },

        .syncPlotsArray = function(vars, data_names, plot_stats_map) {
            if (!isTRUE(self$options$showPlot)) {
                self$results$plots$clear()
                return()
            }
            plots_array <- self$results$plots
            p_vars <- intersect(private$.getPlotVars(vars), data_names)
            current_keys <- as.character(unlist(plots_array$itemKeys))
            if (!identical(current_keys, p_vars)) {
                plots_array$clear()
                for (v in p_vars) {
                    item <- plots_array$addItem(key = v)
                    item$setTitle(v)
                    item$setState(list(var = v, stat = plot_stats_map[[v]]))
                }
            } else {
                for (v in p_vars) {
                    item <- plots_array$get(key = v)
                    item$setTitle(v)
                    item$setState(list(var = v, stat = plot_stats_map[[v]]))
                }
            }
        },

        .reconcileInitTables = function(data, vars, ctx) {
            tab1 <- self$results$tab1
            normAudit <- self$results$normAudit
            postHoc <- self$results$postHoc

            exp_tab1 <- character(0)
            exp_na <- character(0)
            exp_ph <- character(0)

            do_na <- isTRUE(self$options$showNormAudit)
            do_ph <- isTRUE(self$options$showPostHoc) && ctx$has_group && length(ctx$grp_levels) >= 3
            n_pairs <- if (do_ph) choose(length(ctx$grp_levels), 2) else 0L

            for (v in vars) {
                if (!v %in% names(data)) next
                vec <- data[[v]]
                is_cat <- private$.isCatVar(vec, has_data = TRUE)
                if (!is_cat) {
                    vec_num <- as.numeric(vec)
                    exp_tab1 <- c(exp_tab1, paste0("var_", v))
                    if ((self$options$missing == "always") || (self$options$missing == "ifany" && any(is.na(vec_num)))) {
                        exp_tab1 <- c(exp_tab1, paste0("var_", v, "_na"))
                    }
                    if (do_na) {
                        exp_na <- c(exp_na, paste0("na_", v, "_tot"))
                        if (sum(!is.na(vec_num)) > 0 && ctx$has_group) {
                            for (g in ctx$grp_levels) {
                                if (sum(!is.na(vec_num[ctx$group_col == g])) >= 3) {
                                    exp_na <- c(exp_na, paste0("na_", v, "_", g))
                                }
                            }
                        }
                    }
                    if (do_ph && sum(!is.na(vec_num)) > 0) {
                        exp_ph <- c(exp_ph, paste0("ph_", v, "_", seq_len(n_pairs)))
                    }
                } else {
                    f_vec <- droplevels(as.factor(vec))
                    cat_lvls <- levels(f_vec)
                    exp_tab1 <- c(exp_tab1, paste0("var_", v))
                    if (length(cat_lvls) > 0) {
                        exp_tab1 <- c(exp_tab1, paste0("var_", v, "_lvl_", cat_lvls))
                    }
                    if ((self$options$missing == "always") || (self$options$missing == "ifany" && any(is.na(f_vec)))) {
                        exp_tab1 <- c(exp_tab1, paste0("var_", v, "_na"))
                    }
                    if (do_ph) {
                        exp_ph <- c(exp_ph, paste0("ph_", v, "_", seq_len(n_pairs)))
                    }
                }
            }

            cur_tab1 <- as.character(unlist(tab1$rowKeys))
            if (!identical(cur_tab1, exp_tab1)) {
                tab1$deleteRows()
            }
            if (do_na) {
                cur_na <- as.character(unlist(normAudit$rowKeys))
                if (!identical(cur_na, exp_na)) {
                    normAudit$deleteRows()
                }
            } else {
                normAudit$deleteRows()
            }
            if (do_ph) {
                cur_ph <- as.character(unlist(postHoc$rowKeys))
                if (!identical(cur_ph, exp_ph)) {
                    postHoc$deleteRows()
                }
            }
        },

        .run = function() {
            vars <- self$options$vars
            if (is.null(vars) || length(vars) == 0) return()

            self$results$instructions$setVisible(FALSE)
            if (is.null(self$data) || nrow(self$data) == 0) return()

            data <- self$data
            ctx <- private$.setupGroupContext(data)
            tab1 <- self$results$tab1
            if (self$options$showTotal) {
                col_tot <- tryCatch(tab1$getColumn("total"), error = function(e) NULL)
                if (!is.null(col_tot)) col_tot$setTitle(jmvcore::format(.("Overall (N = {n})"), n = nrow(data)))
            }
            grp_counts_run <- if (ctx$has_group) {
                vapply(ctx$grp_levels, function(lvl) sum(ctx$group_col == lvl, na.rm = TRUE), integer(1))
            } else {
                NULL
            }
            private$.syncTab1Columns(
                tab1 = tab1, group_name = ctx$group_name, grp_levels = ctx$grp_levels,
                has_group = ctx$has_group, grp_counts = grp_counts_run, has_df_tests = self$options$showStat
            )
            private$.ensurePostHocColumns()
            private$.reconcileInitTables(data, vars, ctx)

            dec_sym <- private$.getDecSymbol()
            has_df_col <- !is.null(tryCatch(tab1$getColumn("df"), error = function(e) NULL))

            p_raw_vector <- numeric(0)
            p_row_keys <- character(0)
            has_cont_vars <- FALSE
            has_cat_vars <- FALSE
            has_norm_cont <- FALSE
            has_nonnorm_cont <- FALSE
            has_any_df <- FALSE
            norm_audit_small_groups <- character(0)
            ph_flags <- list(gh = FALSE, dscf = FALSE, tukey = FALSE, dunn = FALSE, cat = FALSE)
            ord_vars <- list(nominal = character(0), trend = character(0), kw = character(0), fallback = character(0))
            plot_stats_map <- list()

            for (v in vars) {
                vec <- data[[v]]
                is_cat <- private$.isCatVar(vec, has_data = TRUE)

                if (!is_cat) {
                    has_cont_vars <- TRUE
                    res <- private$.processContinuousVar(v, vec, ctx$group_col, ctx$grp_levels, ctx$has_group, dec_sym, has_df_col)
                    if (res$has_norm) has_norm_cont <- TRUE
                    if (res$has_nonnorm) has_nonnorm_cont <- TRUE
                    if (length(res$norm_audit_small_groups) > 0) {
                        norm_audit_small_groups <- c(norm_audit_small_groups, res$norm_audit_small_groups)
                    }
                    if (res$ph_used$gh) ph_flags$gh <- TRUE
                    if (res$ph_used$dscf) ph_flags$dscf <- TRUE
                    if (res$ph_used$tukey) ph_flags$tukey <- TRUE
                    if (res$ph_used$dunn) ph_flags$dunn <- TRUE
                } else {
                    has_cat_vars <- TRUE
                    res <- private$.processCategoricalVar(v, vec, ctx$group_col, ctx$grp_levels, ctx$has_group, dec_sym, has_df_col)
                    if (res$used_cat) ph_flags$cat <- TRUE
                    if (identical(res$ord_mode, "nominal_note")) ord_vars$nominal <- c(ord_vars$nominal, v)
                    else if (identical(res$ord_mode, "linear_trend")) ord_vars$trend <- c(ord_vars$trend, v)
                    else if (identical(res$ord_mode, "kruskal_ord")) ord_vars$kw <- c(ord_vars$kw, v)
                    else if (identical(res$ord_mode, "unordered_fallback")) ord_vars$fallback <- c(ord_vars$fallback, v)
                }

                if (res$has_any_df) has_any_df <- TRUE
                if (!is.na(res$pval)) {
                    p_raw_vector <- c(p_raw_vector, res$pval)
                    p_row_keys <- c(p_row_keys, res$row_key)
                }
                plot_stats_map[[v]] <- res$plot_stat
            }

            private$.finalizeTab1Notes(
                has_cont_vars = has_cont_vars, has_cat_vars = has_cat_vars,
                has_norm_cont = has_norm_cont, has_nonnorm_cont = has_nonnorm_cont,
                has_group = ctx$has_group, n_grp_na = ctx$n_grp_na, grp_levels = ctx$grp_levels,
                p_raw_vector = p_raw_vector, p_row_keys = p_row_keys,
                ph_flags = ph_flags, has_df_col = has_df_col, has_any_df = has_any_df,
                ord_vars = ord_vars, norm_audit_small_groups = norm_audit_small_groups
            )

            private$plot_stats_map <- plot_stats_map
            private$.syncPlotsArray(vars, names(data), plot_stats_map)
        },

        .formatPlotP = function(p, dec_sym = ".", pDigits = 3) {
            if (is.na(p) || is.null(p)) return("")
            threshold <- 10^(-pDigits)
            if (p < threshold) {
                val_str <- sprintf(paste0("%.", pDigits, "f"), threshold)
                if (identical(dec_sym, ",")) val_str <- gsub(".", ",", val_str, fixed = TRUE)
                paste0("p < ", val_str)
            } else {
                val_str <- sprintf(paste0("%.", pDigits, "f"), p)
                if (identical(dec_sym, ",")) val_str <- gsub(".", ",", val_str, fixed = TRUE)
                paste0("p = ", val_str)
            }
        },

        .allocateBracketLayers = function(pairs_to_draw) {
            spans <- vapply(pairs_to_draw, function(pr) pr$j - pr$i, numeric(1))
            starts <- vapply(pairs_to_draw, function(pr) pr$i, numeric(1))
            pairs_sorted <- pairs_to_draw[order(spans, starts)]

            pair_layers <- integer(length(pairs_sorted))
            layer_alloc <- list()
            for (idx in seq_along(pairs_sorted)) {
                pr <- pairs_sorted[[idx]]
                placed_layer <- 0L
                for (l_idx in seq_along(layer_alloc)) {
                    has_overlap <- FALSE
                    for (placed in layer_alloc[[l_idx]]) {
                        if (max(placed[1], pr$i) < min(placed[2], pr$j)) {
                            has_overlap <- TRUE
                            break
                        }
                    }
                    if (!has_overlap) {
                        placed_layer <- l_idx
                        break
                    }
                }
                if (placed_layer == 0L) {
                    placed_layer <- length(layer_alloc) + 1L
                    layer_alloc[[placed_layer]] <- list()
                }
                layer_alloc[[placed_layer]][[length(layer_alloc[[placed_layer]]) + 1L]] <- c(pr$i, pr$j)
                pair_layers[idx] <- placed_layer
            }
            list(pairs = pairs_sorted, layers = pair_layers)
        },

        .addSignifBrackets = function(p, stat_info, k_grp, y_base, tick_h, step_h, base_offset,
                                      y_min_plot, top_margin, dec_sym, pct_scale = FALSE, x_levels = NULL) {
            add_pct <- function(pl, with_expand = FALSE) {
                if (!pct_scale) return(pl)
                lbl_fn <- function(z) paste0(round(z * 100), "%")
                if (with_expand) {
                    pl + ggplot2::scale_y_continuous(labels = lbl_fn, expand = ggplot2::expansion(mult = c(0, 0)))
                } else {
                    pl + ggplot2::scale_y_continuous(labels = lbl_fn)
                }
            }

            if (is.null(stat_info) || k_grp < 2) return(add_pct(p))

            draw_overall <- function(pl) {
                if (is.na(stat_info$pval)) return(add_pct(pl))
                p_lbl <- private$.formatPlotP(stat_info$pval, dec_sym)
                y_bar <- y_base + base_offset
                b_df <- data.frame(
                    x = c(1, 1, k_grp, k_grp),
                    y = c(y_bar - tick_h, y_bar, y_bar, y_bar - tick_h)
                )
                y_top <- y_bar + tick_h + top_margin
                pl <- pl +
                    ggplot2::geom_path(data = b_df, ggplot2::aes(x = x, y = y), color = "#e74c3c", linewidth = 0.7, inherit.aes = FALSE) +
                    ggplot2::annotate("text", x = (1 + k_grp) / 2, y = y_bar + tick_h * 0.5, label = p_lbl, color = "#e74c3c", size = 3.6, fontface = "bold", vjust = 0)
                add_pct(pl, with_expand = TRUE) + ggplot2::coord_cartesian(ylim = c(y_min_plot, y_top))
            }

            if (k_grp == 2) return(draw_overall(p))

            ph_pairs <- stat_info$post_hoc
            use_post_hoc <- isTRUE(self$options$showPostHoc) && !is.null(ph_pairs) && length(ph_pairs) > 0
            if (!use_post_hoc) return(draw_overall(p))

            valid_pairs <- if (!is.null(x_levels)) {
                mapped <- list()
                for (item in ph_pairs) {
                    if (is.na(item$p_adj)) next
                    i_idx <- if (!is.null(item$grp1)) match(item$grp1, x_levels) else item$i
                    j_idx <- if (!is.null(item$grp2)) match(item$grp2, x_levels) else item$j
                    if (is.na(i_idx) || is.na(j_idx) || i_idx == j_idx) next
                    item$i <- min(i_idx, j_idx)
                    item$j <- max(i_idx, j_idx)
                    mapped[[length(mapped) + 1L]] <- item
                }
                mapped
            } else {
                Filter(function(item) !is.na(item$p_adj), ph_pairs)
            }
            pairs_to_draw <- if (k_grp <= 3) {
                valid_pairs
            } else {
                Filter(function(item) item$p_adj < 0.05, valid_pairs)
            }
            if (length(pairs_to_draw) == 0) return(draw_overall(p))

            layout <- private$.allocateBracketLayers(pairs_to_draw)
            pairs_sorted <- layout$pairs
            pair_layers <- layout$layers
            dx <- 0.05
            highest_y <- y_base

            for (idx in seq_along(pairs_sorted)) {
                pr <- pairs_sorted[[idx]]
                layer <- pair_layers[idx]
                y_bar <- y_base + base_offset + (layer - 1) * step_h
                if (y_bar > highest_y) highest_y <- y_bar

                left_touches <- any(vapply(seq_along(pairs_sorted), function(k) {
                    k != idx && pair_layers[k] == layer && pairs_sorted[[k]]$j == pr$i
                }, logical(1)))
                right_touches <- any(vapply(seq_along(pairs_sorted), function(k) {
                    k != idx && pair_layers[k] == layer && pairs_sorted[[k]]$i == pr$j
                }, logical(1)))

                x_start <- if (left_touches) pr$i + dx else pr$i
                x_end   <- if (right_touches) pr$j - dx else pr$j
                b_df <- data.frame(
                    x = c(x_start, x_start, x_end, x_end),
                    y = c(y_bar - tick_h, y_bar, y_bar, y_bar - tick_h)
                )
                p_lbl <- private$.formatPlotP(pr$p_adj, dec_sym)
                p <- p +
                    ggplot2::geom_path(data = b_df, ggplot2::aes(x = x, y = y), color = "#e74c3c", linewidth = 0.7, inherit.aes = FALSE) +
                    ggplot2::annotate("text", x = (x_start + x_end) / 2, y = y_bar + tick_h * 0.5, label = p_lbl, color = "#e74c3c", size = 3.5, fontface = "bold", vjust = 0)
            }

            y_top <- highest_y + tick_h + top_margin
            add_pct(p, with_expand = TRUE) + ggplot2::coord_cartesian(ylim = c(y_min_plot, y_top))
        },

        .plotContinuousVar = function(vec, plot_type, plotVar, group_name, has_group, stat_info, dec_sym, ggtheme, theme) {
            df_plot <- if (has_group) {
                data.frame(x = as.factor(self$data[[group_name]]), y = as.numeric(vec))
            } else {
                data.frame(x = factor(.("Sample")), y = as.numeric(vec))
            }
            df_plot <- na.omit(df_plot)
            df_plot$x <- droplevels(df_plot$x)

            if (isTRUE(self$options$plotRemoveOutliers) && nrow(df_plot) > 0) {
                keep_rows <- integer(0)
                for (lvl in levels(df_plot$x)) {
                    sub_idx <- which(df_plot$x == lvl)
                    sub_y <- df_plot$y[sub_idx]
                    if (length(sub_y) >= 4) {
                        qs <- stats::quantile(sub_y, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
                        iqr <- qs[2] - qs[1]
                        if (iqr > 0) {
                            valid <- sub_idx[sub_y >= (qs[1] - 1.5 * iqr) & sub_y <= (qs[2] + 1.5 * iqr)]
                            keep_rows <- c(keep_rows, valid)
                        } else {
                            keep_rows <- c(keep_rows, sub_idx)
                        }
                    } else {
                        keep_rows <- c(keep_rows, sub_idx)
                    }
                }
                if (length(keep_rows) > 0) {
                    df_plot <- df_plot[sort(keep_rows), , drop = FALSE]
                } else {
                    df_plot <- df_plot[0, , drop = FALSE]
                }
            }

            if (nrow(df_plot) == 0) return(NULL)
            df_plot$x <- droplevels(df_plot$x)
            x_levels <- levels(df_plot$x)
            n_levels <- length(x_levels)
            effective_group <- has_group && n_levels >= 2L

            if (plot_type == "density") {
                p <- if (has_group) {
                    ggplot2::ggplot(df_plot, ggplot2::aes(x = y, fill = x, color = x)) +
                        ggplot2::geom_density(alpha = 0.35, linewidth = 0.8) +
                        ggplot2::labs(x = plotVar, y = .("Density"))
                } else {
                    ggplot2::ggplot(df_plot, ggplot2::aes(x = y)) +
                        ggplot2::geom_density(alpha = 0.45, fill = "#3498db", color = "#2980b9", linewidth = 0.8) +
                        ggplot2::labs(x = plotVar, y = .("Density"))
                }
                if (!is.null(theme) && !is.null(theme$palette) && has_group) {
                    cols <- jmvcore::colorPalette(n = max(1, n_levels), theme$palette, type = "fill")
                    p <- p + ggplot2::scale_fill_manual(values = cols) + ggplot2::scale_color_manual(values = cols)
                }
                if (!is.null(ggtheme)) p <- p + ggtheme
                if (has_group) {
                    p <- p +
                        ggplot2::guides(fill = ggplot2::guide_legend(title = NULL, nrow = 1),
                                        color = ggplot2::guide_legend(title = NULL, nrow = 1)) +
                        ggplot2::theme(
                            legend.position = "bottom", legend.direction = "horizontal",
                            legend.title = ggplot2::element_blank(),
                            plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5)
                        )
                } else {
                    p <- p + ggplot2::theme(
                        legend.position = "none",
                        plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5)
                    )
                }
                if (isTRUE(self$options$plotSignif) && effective_group && !is.null(stat_info) && !is.na(stat_info$pval)) {
                    p <- p + ggplot2::annotate("label", x = Inf, y = Inf, label = private$.formatPlotP(stat_info$pval, dec_sym),
                                               hjust = 1.1, vjust = 1.4, color = "#e74c3c", fill = "white", fontface = "bold", size = 3.6)
                }
                return(p)
            }

            p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = x, y = y, fill = x))
            if (plot_type == "box_clean") {
                box_outlier_shape <- if (isTRUE(self$options$plotRemoveOutliers)) NA else 16
                p <- p + ggplot2::geom_boxplot(alpha = 0.8, width = 0.5, outlier.size = 1.8, outlier.shape = box_outlier_shape, outlier.colour = "#2c3e50")
            } else if (plot_type == "violin") {
                p <- p +
                    ggplot2::geom_violin(trim = FALSE, alpha = 0.5, color = "#2c3e50") +
                    ggplot2::geom_boxplot(width = 0.2, outlier.shape = NA, alpha = 0.8, fill = "white") +
                    ggplot2::geom_jitter(width = 0.1, alpha = 0.4, size = 1.5, color = "#34495e")
            } else if (plot_type == "mean_ci") {
                mean_ci_fun <- function(y_vals) {
                    m <- mean(y_vals)
                    se <- if (length(y_vals) > 1) sd(y_vals) / sqrt(length(y_vals)) else 0
                    ci <- qt(0.975, df = max(1, length(y_vals) - 1)) * se
                    data.frame(y = m, ymin = m - ci, ymax = m + ci)
                }
                p <- p +
                    ggplot2::stat_summary(fun.data = mean_ci_fun, geom = "errorbar", width = 0.2, linewidth = 0.9, color = "#2c3e50") +
                    ggplot2::stat_summary(fun.data = mean_ci_fun, geom = "point", size = 3.5, shape = 21, stroke = 1.5, color = "#2c3e50")
            } else {
                p <- p +
                    ggplot2::geom_boxplot(alpha = 0.7, outlier.shape = NA, width = 0.45) +
                    ggplot2::geom_jitter(width = 0.15, alpha = 0.4, size = 1.8, color = "#2c3e50")
            }

            p <- p + ggplot2::labs(x = if (has_group) group_name else "", y = plotVar)
            if (!is.null(theme) && !is.null(theme$palette)) {
                cols <- jmvcore::colorPalette(n = max(1, n_levels), theme$palette, type = "fill")
                p <- p + ggplot2::scale_fill_manual(values = cols)
            }
            if (!is.null(ggtheme)) p <- p + ggtheme
            if (has_group) {
                p <- p +
                    ggplot2::guides(fill = ggplot2::guide_legend(title = NULL, nrow = 1)) +
                    ggplot2::theme(
                        legend.position = "bottom", legend.direction = "horizontal",
                        legend.box = "horizontal", legend.title = ggplot2::element_blank(),
                        plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5)
                    )
            } else {
                p <- p + ggplot2::theme(
                    legend.position = "none",
                    plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5)
                )
            }

            if (isTRUE(self$options$plotSignif) && effective_group && !is.null(stat_info)) {
                k_grp <- n_levels
                y_vals <- df_plot$y
                y_max <- max(y_vals, na.rm = TRUE)
                y_min <- min(y_vals, na.rm = TRUE)
                if (plot_type == "mean_ci") {
                    ci_max <- tryCatch(max(tapply(y_vals, df_plot$x, function(v) {
                        v <- na.omit(v)
                        if (length(v) <= 1) return(mean(v))
                        mean(v) + qt(0.975, df = length(v) - 1) * sd(v) / sqrt(length(v))
                    }), na.rm = TRUE), error = function(e) y_max)
                    if (!is.na(ci_max) && ci_max > y_max) y_max <- ci_max
                }
                y_rng <- y_max - y_min
                if (y_rng <= 0) y_rng <- if (abs(y_max) > 0) abs(y_max) * 0.1 else 1
                p <- private$.addSignifBrackets(
                    p = p, stat_info = stat_info, k_grp = k_grp,
                    y_base = y_max, tick_h = y_rng * 0.018, step_h = y_rng * 0.075,
                    base_offset = y_rng * 0.04, y_min_plot = y_min - y_rng * 0.05,
                    top_margin = y_rng * 0.035, dec_sym = dec_sym, pct_scale = FALSE,
                    x_levels = x_levels
                )
            }
            p
        },

        .isDarkColor = function(col_val) {
            if (is.null(col_val) || is.na(col_val) || !nzchar(col_val)) return(FALSE)
            tryCatch({
                rgb_vals <- grDevices::col2rgb(col_val)[, 1]
                lum <- (0.299 * rgb_vals[1] + 0.587 * rgb_vals[2] + 0.114 * rgb_vals[3]) / 255
                lum < 0.52
            }, error = function(e) FALSE)
        },

        .getCatThemeInfo = function(theme, ggtheme) {
            fg <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L && !is.na(theme$color[1])) {
                theme$color[1]
            } else {
                "#333333"
            }
            bg <- if (!is.null(theme) && !is.null(theme$fill) && length(theme$fill) >= 1L && !is.na(theme$fill[1])) {
                theme$fill[1]
            } else {
                "#FFFFFF"
            }
            pal <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) {
                theme$palette
            } else {
                "jmv"
            }
            ggtheme_obj <- if (is.null(ggtheme)) {
                ggplot2::theme_bw()
            } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                ggtheme[[1]]
            } else {
                ggtheme
            }
            is_dark <- private$.isDarkColor(bg)
            list(
                fg = fg,
                bg = bg,
                pal = pal,
                ggtheme = ggtheme_obj,
                is_dark = is_dark,
                border = if (is_dark) "#3b4252" else "#2c3e50",
                grid_muted = if (is_dark) "#8b949e" else "#95a5a6"
            )
        },

        .buildCatPlotData = function(df_plot, has_group, pct_mode = "col") {
            cat_levels <- levels(df_plot$Category)
            grp_levels <- levels(df_plot$Group)
            tab <- table(df_plot$Category, df_plot$Group)
            tot_n <- sum(tab)
            cat_totals <- rowSums(tab)
            grp_totals <- colSums(tab)

            # Compute Pearson standardized residuals directly so sparse cells never trigger chisq warnings
            stdres_mat <- matrix(NA_real_, nrow = nrow(tab), ncol = ncol(tab))
            if (has_group && tot_n > 0 && nrow(tab) >= 2L && ncol(tab) >= 2L) {
                for (i in seq_len(nrow(tab))) {
                    for (j in seq_len(ncol(tab))) {
                        ri <- cat_totals[i]
                        cj <- grp_totals[j]
                        if (ri > 0 && cj > 0) {
                            e_ij <- (ri * cj) / tot_n
                            denom <- e_ij * (1 - ri / tot_n) * (1 - cj / tot_n)
                            if (!is.na(denom) && denom > 1e-12) {
                                stdres_mat[i, j] <- (tab[i, j] - e_ij) / sqrt(denom)
                            }
                        }
                    }
                }
            }

            grid <- expand.grid(
                cat_idx = seq_along(cat_levels),
                grp_idx = seq_along(grp_levels),
                KEEP.OUT.ATTRS = FALSE
            )
            grid$Category <- factor(cat_levels[grid$cat_idx], levels = cat_levels, ordered = is.ordered(df_plot$Category))
            grid$Group <- factor(grp_levels[grid$grp_idx], levels = grp_levels, ordered = is.ordered(df_plot$Group))
            grid$n <- as.integer(tab[cbind(grid$cat_idx, grid$grp_idx)])
            grid$cat_n <- as.integer(cat_totals[grid$cat_idx])
            grid$grp_n <- as.integer(grp_totals[grid$grp_idx])
            grid$tot_n <- tot_n
            grid$pct_col <- ifelse(grid$grp_n > 0, 100 * grid$n / grid$grp_n, 0)
            grid$pct_row <- ifelse(grid$cat_n > 0, 100 * grid$n / grid$cat_n, 0)
            grid$pct <- if (identical(pct_mode, "row") && has_group) grid$pct_row else grid$pct_col
            grid$std_res <- as.numeric(stdres_mat[cbind(grid$cat_idx, grid$grp_idx)])
            grid
        },

        .getCatSignifSubtitle = function(stat_info, has_group, dec_sym) {
            if (!isTRUE(self$options$plotSignif) || !has_group || is.null(stat_info) || is.na(stat_info$pval)) {
                return(NULL)
            }
            p_lbl <- private$.formatPlotP(stat_info$pval, dec_sym)
            if (!nzchar(p_lbl)) return(NULL)
            t_name <- if (!is.null(stat_info$test_name) && nzchar(stat_info$test_name)) stat_info$test_name else ""
            if (nzchar(t_name)) paste0(t_name, ": ", p_lbl) else p_lbl
        },

        .addCatOverallSignif = function(p, stat_info, n_x, y_max, dec_sym, y_is_pct = FALSE, pct_lbl_fn = NULL) {
            if (y_max <= 0) y_max <- if (y_is_pct) 1.0 else 10
            show_sig <- isTRUE(self$options$plotSignif) && !is.null(stat_info) && !is.na(stat_info$pval)
            if (y_is_pct) {
                p <- p + ggplot2::scale_y_continuous(labels = pct_lbl_fn, expand = ggplot2::expansion(mult = c(0, 0)))
            } else {
                p <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0)))
            }
            if (!show_sig) {
                return(p + ggplot2::coord_cartesian(ylim = c(0, y_max)))
            }

            p_lbl <- private$.formatPlotP(stat_info$pval, dec_sym)
            y_bar <- y_max * 1.04
            tick_h <- y_max * 0.018
            y_top <- y_bar + tick_h + y_max * 0.06
            if (n_x >= 2L) {
                b_df <- data.frame(x = c(1, 1, n_x, n_x), y = c(y_bar - tick_h, y_bar, y_bar, y_bar - tick_h))
                p <- p +
                    ggplot2::geom_path(data = b_df, ggplot2::aes(x = x, y = y), color = "#e74c3c", linewidth = 0.7, inherit.aes = FALSE) +
                    ggplot2::annotate("text", x = (1 + n_x) / 2, y = y_bar + tick_h * 0.5, label = p_lbl, color = "#e74c3c", size = 3.6, fontface = "bold", vjust = 0)
            } else {
                p <- p + ggplot2::annotate("text", x = 1, y = y_bar, label = p_lbl, color = "#e74c3c", size = 3.6, fontface = "bold", vjust = 0)
            }
            p + ggplot2::coord_cartesian(ylim = c(0, y_top))
        },

        .applyCatStyle = function(pl, pal_cols, grouped, tinfo, has_subtitle = FALSE) {
            if (!is.null(pal_cols)) {
                pl <- pl + ggplot2::scale_fill_manual(values = pal_cols, drop = FALSE)
            }
            if (!is.null(tinfo$ggtheme)) pl <- pl + tinfo$ggtheme
            sub_elem <- if (has_subtitle) ggplot2::element_text(size = 10, hjust = 0.5, color = tinfo$fg) else ggplot2::element_blank()
            if (grouped) {
                pl +
                    ggplot2::guides(fill = ggplot2::guide_legend(title = NULL, nrow = 1)) +
                    ggplot2::theme(
                        legend.position = "bottom", legend.direction = "horizontal",
                        legend.box = "horizontal", legend.title = ggplot2::element_blank(),
                        plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5, color = tinfo$fg),
                        plot.subtitle = sub_elem
                    )
            } else {
                pl + ggplot2::theme(
                    legend.position = "none",
                    plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5, color = tinfo$fg),
                    plot.subtitle = sub_elem
                )
            }
        },

        .renderCatGroupedBar = function(df_cat, plotVar, has_group, is_pct, pct_mode, show_labels,
                                        stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn) {
            n_cat <- length(levels(df_cat$Category))
            n_grp <- length(levels(df_cat$Group))
            df_cat$y_val <- if (is_pct) df_cat$pct / 100 else as.numeric(df_cat$n)
            df_cat$val_lbl <- if (is_pct) {
                ifelse(df_cat$n > 0, vapply(df_cat$pct, fmt_pct, character(1)), "")
            } else {
                ifelse(df_cat$n > 0, as.character(df_cat$n), "")
            }
            y_title <- if (!is_pct) {
                .("Count")
            } else if (!has_group) {
                .("Percent")
            } else if (identical(pct_mode, "row")) {
                .("Percent (within category)")
            } else {
                .("Percent (within group)")
            }

            if (has_group) {
                pd <- ggplot2::position_dodge(width = 0.85)
                pal_cols <- jmvcore::colorPalette(n = max(1L, n_grp), pal = tinfo$pal, type = "fill")
                p <- ggplot2::ggplot(df_cat, ggplot2::aes(x = Category, y = y_val, fill = Group)) +
                    ggplot2::geom_col(position = pd, width = 0.78, alpha = 0.88, color = tinfo$border) +
                    ggplot2::labs(x = plotVar, y = y_title)
                if (show_labels) {
                    lbl_df <- df_cat[nzchar(df_cat$val_lbl), , drop = FALSE]
                    if (nrow(lbl_df) > 0L) {
                        p <- p + ggplot2::geom_text(
                            data = lbl_df, ggplot2::aes(x = Category, y = y_val, group = Group, label = val_lbl),
                            position = pd, vjust = -0.35, size = 3.0, color = tinfo$fg, show.legend = FALSE
                        )
                    }
                }
                p <- private$.applyCatStyle(p, pal_cols, TRUE, tinfo)
                y_peak <- max(c(0, df_cat$y_val), na.rm = TRUE)
                if (y_peak <= 0) y_peak <- if (is_pct) 1.0 else 10
                y_max <- y_peak * (if (show_labels) 1.12 else 1.05)
                if (is_pct && isTRUE(self$options$plotSignif)) y_max <- min(max(y_max, 0.25), 1.15)
                return(private$.addCatOverallSignif(
                    p = p, stat_info = stat_info, n_x = n_cat, y_max = y_max,
                    dec_sym = dec_sym, y_is_pct = is_pct, pct_lbl_fn = pct_scale_fn
                ))
            }

            pal_cols <- jmvcore::colorPalette(n = max(1L, n_cat), pal = tinfo$pal, type = "fill")
            p <- ggplot2::ggplot(df_cat, ggplot2::aes(x = Category, y = y_val, fill = Category)) +
                ggplot2::geom_col(width = 0.75, alpha = 0.88, color = tinfo$border) +
                ggplot2::labs(x = plotVar, y = y_title)
            if (show_labels) {
                lbl_df <- df_cat[nzchar(df_cat$val_lbl), , drop = FALSE]
                if (nrow(lbl_df) > 0L) {
                    p <- p + ggplot2::geom_text(
                        data = lbl_df, ggplot2::aes(x = Category, y = y_val, label = val_lbl),
                        vjust = -0.35, size = 3.1, color = tinfo$fg, show.legend = FALSE
                    )
                }
            }
            top_mult <- if (show_labels) 0.12 else 0.05
            if (is_pct) {
                p <- p + ggplot2::scale_y_continuous(labels = pct_scale_fn, expand = ggplot2::expansion(mult = c(0, top_mult)))
            } else {
                p <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, top_mult)))
            }
            private$.applyCatStyle(p, pal_cols, FALSE, tinfo)
        },

        .renderCatStacked = function(df_cat, plotVar, group_name, has_group, is_pct, pct_mode,
                                     show_labels, stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn) {
            n_cat <- length(levels(df_cat$Category))
            if (!has_group) {
                pal_cols <- jmvcore::colorPalette(n = max(1L, n_cat), pal = tinfo$pal, type = "fill")
                fill_map <- stats::setNames(pal_cols, levels(df_cat$Category))
                df_cat$lbl_col <- ifelse(vapply(fill_map[as.character(df_cat$Category)], private$.isDarkColor, logical(1)), "#FFFFFF", "#1a1a1a")
                if (is_pct) {
                    df_cat$y_val <- df_cat$pct / 100
                    p <- ggplot2::ggplot(df_cat, ggplot2::aes(x = Category, y = y_val, fill = Category)) +
                        ggplot2::geom_col(width = 0.75, alpha = 0.88, color = tinfo$border) +
                        ggplot2::scale_y_continuous(labels = pct_scale_fn, expand = ggplot2::expansion(mult = c(0, if (show_labels) 0.12 else 0.05))) +
                        ggplot2::labs(x = plotVar, y = .("Percent"))
                    if (show_labels) {
                        lbl_df <- df_cat[df_cat$n > 0, , drop = FALSE]
                        if (nrow(lbl_df) > 0L) {
                            lbl_df$lbl <- vapply(lbl_df$pct, fmt_pct, character(1))
                            p <- p + ggplot2::geom_text(data = lbl_df, ggplot2::aes(x = Category, y = y_val, label = lbl),
                                                        vjust = -0.35, size = 3.1, color = tinfo$fg, show.legend = FALSE)
                        }
                    }
                    return(private$.applyCatStyle(p, pal_cols, FALSE, tinfo))
                }
                df_draw <- df_cat[df_cat$n > 0, , drop = FALSE]
                p <- ggplot2::ggplot(df_draw, ggplot2::aes(x = Group, y = n, fill = Category)) +
                    ggplot2::geom_col(position = "stack", width = 0.45, alpha = 0.88, color = tinfo$border) +
                    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
                    ggplot2::labs(x = "", y = .("Count"), title = plotVar)
                if (show_labels) {
                    df_for_lbl <- df_draw
                    df_for_lbl$lbl <- ifelse(
                        df_for_lbl$pct >= 7,
                        paste0(df_for_lbl$n, " (", vapply(df_for_lbl$pct, fmt_pct, character(1)), ")"),
                        ""
                    )
                    if (any(nzchar(df_for_lbl$lbl))) {
                        p <- p + ggplot2::geom_text(
                            data = df_for_lbl, ggplot2::aes(x = Group, y = n, group = Category, label = lbl, colour = lbl_col),
                            position = ggplot2::position_stack(vjust = 0.5), size = 3.0, fontface = "bold", show.legend = FALSE
                        ) + ggplot2::scale_colour_identity()
                    }
                }
                return(private$.applyCatStyle(p, pal_cols, TRUE, tinfo))
            }

            row_mode <- identical(pct_mode, "row")
            if (row_mode) {
                df_draw <- df_cat[df_cat$cat_n > 0, , drop = FALSE]
                fill_levels <- levels(df_draw$Group)
                x_var_name <- plotVar
                df_draw$XAxis <- df_draw$Category
                df_draw$FillVar <- df_draw$Group
                stack_totals <- tapply(df_draw$n, df_draw$XAxis, sum)
            } else {
                df_draw <- df_cat[df_cat$grp_n > 0, , drop = FALSE]
                fill_levels <- levels(df_draw$Category)
                x_var_name <- group_name
                df_draw$XAxis <- df_draw$Group
                df_draw$FillVar <- df_draw$Category
                stack_totals <- tapply(df_draw$n, df_draw$XAxis, sum)
            }
            pal_cols <- jmvcore::colorPalette(n = max(1L, length(fill_levels)), pal = tinfo$pal, type = "fill")
            fill_map <- stats::setNames(pal_cols, fill_levels)
            df_draw$lbl_col <- ifelse(vapply(fill_map[as.character(df_draw$FillVar)], private$.isDarkColor, logical(1)), "#FFFFFF", "#1a1a1a")
            df_draw$y_val <- if (is_pct) df_draw$pct / 100 else as.numeric(df_draw$n)
            max_stack_n <- max(c(1, stack_totals), na.rm = TRUE)

            pos_obj <- if (is_pct) ggplot2::position_fill() else ggplot2::position_stack()
            lbl_pos <- if (is_pct) ggplot2::position_fill(vjust = 0.5) else ggplot2::position_stack(vjust = 0.5)
            y_title <- if (is_pct) .("Percent") else .("Count")
            title_val <- if (!row_mode) plotVar else NULL

            p <- ggplot2::ggplot(df_draw, ggplot2::aes(x = XAxis, y = y_val, fill = FillVar)) +
                ggplot2::geom_col(position = pos_obj, width = 0.72, alpha = 0.88, color = tinfo$border) +
                ggplot2::labs(x = x_var_name, y = y_title, title = title_val)

            if (show_labels) {
                df_for_lbl <- df_draw[df_draw$y_val > 0, , drop = FALSE]
                keep_lbl <- if (is_pct) df_for_lbl$pct >= 6 else (df_for_lbl$n / max_stack_n) >= 0.07
                if (any(keep_lbl)) {
                    # Keep all positive cells in data so position_stack/position_fill centers labels on true bar geometry
                    pct_vec <- vapply(df_for_lbl$pct, fmt_pct, character(1))
                    df_for_lbl$lbl <- ifelse(
                        keep_lbl,
                        if (is_pct) pct_vec else paste0(df_for_lbl$n, " (", pct_vec, ")"),
                        ""
                    )
                    p <- p + ggplot2::geom_text(
                        data = df_for_lbl, ggplot2::aes(x = XAxis, y = y_val, group = FillVar, label = lbl, colour = lbl_col),
                        position = lbl_pos, size = 3.0, fontface = "bold", show.legend = FALSE
                    ) + ggplot2::scale_colour_identity()
                }
            }

            p <- private$.applyCatStyle(p, pal_cols, TRUE, tinfo)
            k_x <- length(unique(df_draw$XAxis))

            if (row_mode) {
                # X axis shows Category levels rather than Group levels, so draw overall omnibus p bracket
                y_max <- if (is_pct) 1.0 else max_stack_n * 1.04
                return(private$.addCatOverallSignif(
                    p = p, stat_info = stat_info, n_x = k_x, y_max = y_max,
                    dec_sym = dec_sym, y_is_pct = is_pct, pct_lbl_fn = pct_scale_fn
                ))
            }

            if (is_pct) {
                if (isTRUE(self$options$plotSignif) && !is.null(stat_info)) {
                    return(private$.addSignifBrackets(
                        p = p, stat_info = stat_info, k_grp = k_x,
                        y_base = 1.0, tick_h = 0.015, step_h = 0.05,
                        base_offset = 0.035, y_min_plot = 0,
                        top_margin = 0.025, dec_sym = dec_sym, pct_scale = TRUE
                    ))
                }
                return(p + ggplot2::scale_y_continuous(labels = pct_scale_fn, expand = ggplot2::expansion(mult = c(0, 0.04))))
            }

            p <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.04)))
            if (isTRUE(self$options$plotSignif) && !is.null(stat_info)) {
                p <- private$.addSignifBrackets(
                    p = p, stat_info = stat_info, k_grp = k_x,
                    y_base = max_stack_n, tick_h = max_stack_n * 0.018, step_h = max_stack_n * 0.08,
                    base_offset = max_stack_n * 0.04, y_min_plot = 0,
                    top_margin = max_stack_n * 0.05, dec_sym = dec_sym, pct_scale = FALSE
                )
            }
            p
        },

        .renderCatLollipop = function(df_cat, plotVar, has_group, pct_mode, show_labels,
                                      stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn) {
            y_levels <- rev(levels(df_cat$Category))
            n_cat <- length(y_levels)
            k_grp <- if (has_group) length(levels(df_cat$Group)) else 1L
            df_cat$Category_y <- factor(df_cat$Category, levels = y_levels)
            df_cat$x_val <- df_cat$pct / 100
            df_cat$pct_lbl <- vapply(df_cat$pct, fmt_pct, character(1))
            df_cat$lbl <- paste0(df_cat$pct_lbl, " (", df_cat$n, ")")
            x_lbl <- if (!has_group) {
                .("Percent")
            } else if (identical(pct_mode, "row")) {
                .("Percent (within category)")
            } else {
                .("Percent (within group)")
            }
            signif_sub <- private$.getCatSignifSubtitle(stat_info, has_group, dec_sym)
            x_peak <- max(c(0.1, df_cat$x_val), na.rm = TRUE)
            x_limit <- if (!show_labels) {
                max(1.02, x_peak * 1.06)
            } else if (!has_group || k_grp == 2L) {
                max(1.16, x_peak + 0.32)
            } else {
                max(1.14, x_peak + 0.24)
            }
            x_lbl_offset <- 0.042 * x_limit

            if (!has_group) {
                pal_cols <- jmvcore::colorPalette(n = max(1L, n_cat), pal = tinfo$pal, type = "fill")
                p <- ggplot2::ggplot(df_cat, ggplot2::aes(x = x_val, y = Category_y)) +
                    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = x_val, y = Category_y, yend = Category_y),
                                          color = tinfo$fg, alpha = 0.65, linewidth = 0.95) +
                    ggplot2::geom_point(ggplot2::aes(fill = Category), shape = 21, size = 4.4, color = tinfo$fg, stroke = 0.8) +
                    ggplot2::scale_x_continuous(labels = pct_scale_fn, breaks = seq(0, 1, 0.25), expand = ggplot2::expansion(mult = c(0.02, 0.02))) +
                    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.55, 0.55))) +
                    ggplot2::coord_cartesian(xlim = c(0, x_limit)) +
                    ggplot2::labs(x = x_lbl, y = plotVar, subtitle = signif_sub)
                if (show_labels) {
                    p <- p + ggplot2::geom_text(
                        ggplot2::aes(x = x_val + x_lbl_offset, label = lbl),
                        hjust = 0, size = 4.0, color = tinfo$fg, show.legend = FALSE
                    )
                }
                return(private$.applyCatStyle(p, pal_cols, FALSE, tinfo, has_subtitle = !is.null(signif_sub)))
            }

            pal_cols <- jmvcore::colorPalette(n = max(1L, k_grp), pal = tinfo$pal, type = "fill")
            if (k_grp == 2L) {
                range_df <- stats::aggregate(x_val ~ Category_y, data = df_cat, FUN = function(z) c(xmin = min(z), xmax = max(z)))
                range_mat <- range_df$x_val
                seg_df <- data.frame(Category_y = range_df$Category_y, xmin = range_mat[, "xmin"], xmax = range_mat[, "xmax"])
                ord_key <- order(df_cat$Category_y, df_cat$x_val, as.numeric(df_cat$Group))
                df_cat <- df_cat[ord_key, , drop = FALSE]
                # Place the two group labels on opposite sides of each dumbbell bar to prevent circle/segment overlap
                df_cat$lbl_nudge <- stats::ave(seq_len(nrow(df_cat)), df_cat$Category_y, FUN = function(idx) {
                    if (length(idx) >= 2L) c(0.26, rep(-0.26, length(idx) - 1L)) else 0.26
                })
                p <- ggplot2::ggplot(df_cat, ggplot2::aes(x = x_val, y = Category_y)) +
                    ggplot2::geom_segment(data = seg_df, ggplot2::aes(x = xmin, xend = xmax, y = Category_y, yend = Category_y),
                                          color = tinfo$grid_muted, linewidth = 1.4, inherit.aes = FALSE) +
                    ggplot2::geom_point(ggplot2::aes(fill = Group), shape = 21, size = 4.4, color = tinfo$fg, stroke = 0.8) +
                    ggplot2::scale_x_continuous(labels = pct_scale_fn, breaks = seq(0, 1, 0.25), expand = ggplot2::expansion(mult = c(0.02, 0.02))) +
                    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.60, 0.60))) +
                    ggplot2::coord_cartesian(xlim = c(0, x_limit)) +
                    ggplot2::labs(x = x_lbl, y = plotVar, subtitle = signif_sub)
                if (show_labels) {
                    p <- p + ggrepel::geom_text_repel(
                        ggplot2::aes(label = lbl),
                        size = 3.7, color = tinfo$fg, direction = "both",
                        nudge_y = df_cat$lbl_nudge,
                        box.padding = 0.35, point.padding = 0.55, force = 1.5,
                        xlim = c(0.02, x_limit * 0.98), ylim = c(0.45, n_cat + 0.55),
                        min.segment.length = 0.35, max.overlaps = Inf, seed = 42, show.legend = FALSE
                    )
                }
                return(private$.applyCatStyle(p, pal_cols, TRUE, tinfo, has_subtitle = !is.null(signif_sub)))
            }

            dodge_w <- if (k_grp >= 4L) 0.76 else 0.72
            pt_sz <- if (k_grp >= 4L || n_cat >= 5L) 3.6 else 4.0
            lbl_sz <- if (k_grp >= 4L || n_cat >= 5L) 3.5 else 3.9
            pd <- ggplot2::position_dodge(width = dodge_w)
            p <- ggplot2::ggplot(df_cat, ggplot2::aes(y = Category_y, x = x_val, fill = Group, group = Group)) +
                ggplot2::geom_linerange(ggplot2::aes(xmin = 0, xmax = x_val, color = Group), position = pd, linewidth = 0.95, alpha = 0.85) +
                ggplot2::geom_point(position = pd, shape = 21, size = pt_sz, color = tinfo$fg, stroke = 0.75) +
                ggplot2::scale_color_manual(values = pal_cols, guide = "none") +
                ggplot2::scale_x_continuous(labels = pct_scale_fn, breaks = seq(0, 1, 0.25), expand = ggplot2::expansion(mult = c(0.02, 0.02))) +
                ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.55, 0.55))) +
                ggplot2::coord_cartesian(xlim = c(0, x_limit)) +
                ggplot2::labs(x = x_lbl, y = plotVar, subtitle = signif_sub)
            if (show_labels) {
                p <- p + ggplot2::geom_text(
                    ggplot2::aes(x = x_val + x_lbl_offset, label = pct_lbl),
                    position = pd, hjust = 0, size = lbl_sz, color = tinfo$fg, show.legend = FALSE
                )
            }
            private$.applyCatStyle(p, pal_cols, TRUE, tinfo, has_subtitle = !is.null(signif_sub))
        },

        .renderCatMosaic = function(df_cat, plotVar, group_name, has_group, pct_mode, show_labels,
                                    stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn) {
            row_mode <- has_group && identical(pct_mode, "row")
            if (!has_group) {
                active_cols <- as.character(df_cat$Category[df_cat$n > 0])
                col_levels <- intersect(levels(df_cat$Category), active_cols)
                stack_levels <- levels(df_cat$Category)
                col_ns <- vapply(col_levels, function(lv) sum(df_cat$n[df_cat$Category == lv]), numeric(1))
                x_title <- plotVar
                title_val <- NULL
            } else if (row_mode) {
                active_cols <- as.character(unique(df_cat$Category[df_cat$cat_n > 0]))
                col_levels <- intersect(levels(df_cat$Category), active_cols)
                stack_levels <- levels(df_cat$Group)
                col_ns <- vapply(col_levels, function(lv) df_cat$cat_n[df_cat$Category == lv][1], numeric(1))
                x_title <- plotVar
                title_val <- NULL
            } else {
                active_cols <- as.character(unique(df_cat$Group[df_cat$grp_n > 0]))
                col_levels <- intersect(levels(df_cat$Group), active_cols)
                stack_levels <- levels(df_cat$Category)
                col_ns <- vapply(col_levels, function(lv) df_cat$grp_n[df_cat$Group == lv][1], numeric(1))
                x_title <- group_name
                title_val <- plotVar
            }

            k_col <- length(col_levels)
            sum_col_ns <- sum(col_ns)
            gap <- if (k_col > 1L) min(0.015, 0.20 / (k_col - 1L)) else 0
            usable_w <- 1 - gap * max(0L, k_col - 1L)

            cum_x <- 0
            col_xmin <- numeric(k_col)
            col_xmax <- numeric(k_col)
            col_xmid <- numeric(k_col)
            for (idx in seq_len(k_col)) {
                w <- usable_w * (col_ns[idx] / sum_col_ns)
                col_xmin[idx] <- cum_x
                col_xmax[idx] <- cum_x + w
                col_xmid[idx] <- (col_xmin[idx] + col_xmax[idx]) / 2
                cum_x <- col_xmax[idx] + gap
            }
            names(col_xmin) <- col_levels
            names(col_xmax) <- col_levels
            names(col_xmid) <- col_levels

            rect_list <- list()
            stack_rev <- rev(stack_levels)
            for (c_lvl in col_levels) {
                if (!has_group) {
                    sub <- df_cat[df_cat$Category == c_lvl & df_cat$n > 0, , drop = FALSE]
                    rect_list[[length(rect_list) + 1L]] <- data.frame(
                        xmin = col_xmin[c_lvl], xmax = col_xmax[c_lvl], xmid = col_xmid[c_lvl],
                        ymin = 0, ymax = 1, ymid = 0.5,
                        n = sub$n[1], pct = sub$pct_col[1], FillLvl = c_lvl, stringsAsFactors = FALSE
                    )
                } else {
                    sub <- if (row_mode) df_cat[df_cat$Category == c_lvl, , drop = FALSE] else df_cat[df_cat$Group == c_lvl, , drop = FALSE]
                    cum_y <- 0
                    for (s_lvl in stack_rev) {
                        row_match <- if (row_mode) sub[sub$Group == s_lvl, , drop = FALSE] else sub[sub$Category == s_lvl, , drop = FALSE]
                        if (nrow(row_match) == 0L || row_match$n[1] <= 0L) next
                        h <- row_match$pct[1] / 100
                        ymin <- cum_y
                        ymax <- min(1, cum_y + h)
                        cum_y <- ymax
                        rect_list[[length(rect_list) + 1L]] <- data.frame(
                            xmin = col_xmin[c_lvl], xmax = col_xmax[c_lvl], xmid = col_xmid[c_lvl],
                            ymin = ymin, ymax = ymax, ymid = (ymin + ymax) / 2,
                            n = row_match$n[1], pct = row_match$pct[1], FillLvl = s_lvl, stringsAsFactors = FALSE
                        )
                    }
                }
            }
            rect_df <- do.call(rbind, rect_list)
            rect_df$FillVar <- factor(rect_df$FillLvl, levels = stack_levels)
            pal_cols <- jmvcore::colorPalette(n = max(1L, length(stack_levels)), pal = tinfo$pal, type = "fill")
            fill_map <- stats::setNames(pal_cols, stack_levels)
            rect_df$lbl_col <- ifelse(vapply(fill_map[rect_df$FillLvl], private$.isDarkColor, logical(1)), "#FFFFFF", "#1a1a1a")

            signif_sub <- private$.getCatSignifSubtitle(stat_info, has_group, dec_sym)
            p <- ggplot2::ggplot(rect_df, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = FillVar)) +
                ggplot2::geom_rect(color = tinfo$bg, linewidth = 0.6) +
                ggplot2::scale_x_continuous(
                    breaks = unname(col_xmid),
                    labels = paste0(col_levels, "\n(n = ", col_ns, ")"),
                    expand = ggplot2::expansion(mult = c(0.02, 0.02))
                ) +
                ggplot2::scale_y_continuous(labels = pct_scale_fn, breaks = seq(0, 1, 0.25), expand = ggplot2::expansion(mult = c(0, 0))) +
                ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
                ggplot2::labs(x = x_title, y = .("Percent"), title = title_val, subtitle = signif_sub)

            if (show_labels) {
                dx <- rect_df$xmax - rect_df$xmin
                dy <- rect_df$ymax - rect_df$ymin
                pct_str <- vapply(rect_df$pct, fmt_pct, character(1))
                rect_df$lbl <- ifelse(
                    dx >= 0.13 & dy >= 0.13, paste0(pct_str, "\n(n = ", rect_df$n, ")"),
                    ifelse(dx >= 0.085 & dy >= 0.075, pct_str, "")
                )
                lbl_df <- rect_df[nzchar(rect_df$lbl), , drop = FALSE]
                if (nrow(lbl_df) > 0L) {
                    p <- p + ggplot2::geom_text(
                        data = lbl_df, ggplot2::aes(x = xmid, y = ymid, label = lbl, colour = lbl_col),
                        size = 3.0, lineheight = 0.9, fontface = "bold", inherit.aes = FALSE, show.legend = FALSE
                    ) + ggplot2::scale_colour_identity()
                }
            }
            private$.applyCatStyle(p, pal_cols, has_group, tinfo, has_subtitle = !is.null(signif_sub))
        },

        .renderCatDonut = function(df_cat, plotVar, has_group, pct_mode, show_labels,
                                   stat_info, dec_sym, tinfo, fmt_pct) {
            row_mode <- has_group && identical(pct_mode, "row")
            if (!has_group) {
                df_cat$FacetKey <- ".__sample__"
                facet_keys <- ".__sample__"
                facet_labels <- .("Sample")
                facet_ns <- df_cat$tot_n[1]
                slice_levels <- levels(df_cat$Category)
                df_cat$SliceLvl <- as.character(df_cat$Category)
            } else if (row_mode) {
                facet_keys <- intersect(levels(df_cat$Category), as.character(unique(df_cat$Category[df_cat$cat_n > 0])))
                facet_ns <- vapply(facet_keys, function(lv) df_cat$cat_n[df_cat$Category == lv][1], numeric(1))
                facet_labels <- paste0(facet_keys, "\n(N = ", facet_ns, ")")
                df_cat$FacetKey <- as.character(df_cat$Category)
                slice_levels <- levels(df_cat$Group)
                df_cat$SliceLvl <- as.character(df_cat$Group)
            } else {
                facet_keys <- intersect(levels(df_cat$Group), as.character(unique(df_cat$Group[df_cat$grp_n > 0])))
                facet_ns <- vapply(facet_keys, function(lv) df_cat$grp_n[df_cat$Group == lv][1], numeric(1))
                facet_labels <- paste0(facet_keys, "\n(N = ", facet_ns, ")")
                df_cat$FacetKey <- as.character(df_cat$Group)
                slice_levels <- levels(df_cat$Category)
                df_cat$SliceLvl <- as.character(df_cat$Category)
            }

            slice_rows <- list()
            center_rows <- list()
            for (idx in seq_along(facet_keys)) {
                fk <- facet_keys[idx]
                flbl <- facet_labels[idx]
                sub <- df_cat[df_cat$FacetKey == fk & df_cat$n > 0, , drop = FALSE]
                ord <- match(sub$SliceLvl, slice_levels)
                sub <- sub[order(ord), , drop = FALSE]
                frac <- sub$pct / 100
                cum_f <- cumsum(frac)
                ymin <- c(0, utils::head(cum_f, -1L))
                ymax <- cum_f
                slice_rows[[idx]] <- data.frame(
                    FacetLbl = flbl, SliceLvl = sub$SliceLvl,
                    ymin = ymin, ymax = ymax, ymid = (ymin + ymax) / 2,
                    pct = sub$pct, frac = frac, stringsAsFactors = FALSE
                )
                center_rows[[idx]] <- data.frame(
                    FacetLbl = flbl, x = 0.5, y = 0, lbl = paste0("N = ", facet_ns[idx]), stringsAsFactors = FALSE
                )
            }
            slice_df <- do.call(rbind, slice_rows)
            center_df <- do.call(rbind, center_rows)
            slice_df$FacetLbl <- factor(slice_df$FacetLbl, levels = facet_labels)
            center_df$FacetLbl <- factor(center_df$FacetLbl, levels = facet_labels)
            slice_df$FillVar <- factor(slice_df$SliceLvl, levels = slice_levels)

            pal_cols <- jmvcore::colorPalette(n = max(1L, length(slice_levels)), pal = tinfo$pal, type = "fill")
            fill_map <- stats::setNames(pal_cols, slice_levels)
            slice_df$lbl_col <- ifelse(vapply(fill_map[slice_df$SliceLvl], private$.isDarkColor, logical(1)), "#FFFFFF", "#1a1a1a")
            signif_sub <- private$.getCatSignifSubtitle(stat_info, has_group, dec_sym)

            p <- ggplot2::ggplot(slice_df, ggplot2::aes(xmin = 1.75, xmax = 3.95, ymin = ymin, ymax = ymax, fill = FillVar)) +
                ggplot2::geom_rect(color = tinfo$bg, linewidth = 0.8) +
                ggplot2::coord_polar(theta = "y", clip = "off") +
                ggplot2::scale_x_continuous(limits = c(0.5, 4.08), breaks = NULL, labels = NULL, expand = ggplot2::expansion(mult = c(0, 0))) +
                ggplot2::scale_y_continuous(breaks = NULL, labels = NULL, expand = ggplot2::expansion(mult = c(0, 0))) +
                ggplot2::geom_text(
                    data = center_df, ggplot2::aes(x = x, y = y, label = lbl),
                    size = 3.5, fontface = "bold", color = tinfo$fg, inherit.aes = FALSE
                ) +
                ggplot2::labs(x = NULL, y = NULL, title = plotVar, subtitle = signif_sub)

            if (show_labels) {
                lbl_wide <- slice_df[slice_df$frac >= 0.08, , drop = FALSE]
                if (nrow(lbl_wide) > 0L) {
                    lbl_wide$lbl <- vapply(lbl_wide$pct, fmt_pct, character(1))
                    p <- p + ggplot2::geom_text(
                        data = lbl_wide, ggplot2::aes(x = 2.85, y = ymid, label = lbl, colour = lbl_col),
                        size = 3.4, fontface = "bold", inherit.aes = FALSE, show.legend = FALSE
                    ) + ggplot2::scale_colour_identity()
                }
                lbl_narrow <- slice_df[slice_df$frac >= 0.035 & slice_df$frac < 0.08, , drop = FALSE]
                if (nrow(lbl_narrow) > 0L) {
                    lbl_narrow$lbl <- vapply(lbl_narrow$pct, fmt_pct, character(1))
                    pill_bg <- grDevices::adjustcolor(tinfo$bg, alpha.f = 0.88)
                    p <- p + ggplot2::geom_label(
                        data = lbl_narrow, ggplot2::aes(x = 3.35, y = ymid, label = lbl),
                        size = 2.9, fontface = "bold", color = tinfo$fg, fill = pill_bg,
                        linewidth = 0, label.padding = grid::unit(0.11, "lines"),
                        inherit.aes = FALSE, show.legend = FALSE
                    )
                }
            }
            if (has_group && length(facet_labels) > 1L) {
                p <- p + ggplot2::facet_wrap(~ FacetLbl)
            }
            p <- private$.applyCatStyle(p, pal_cols, TRUE, tinfo, has_subtitle = !is.null(signif_sub))
            p + ggplot2::theme(
                panel.background = ggplot2::element_rect(fill = tinfo$bg, color = NA),
                panel.grid = ggplot2::element_blank(),
                panel.grid.major = ggplot2::element_blank(),
                panel.grid.minor = ggplot2::element_blank(),
                panel.border = ggplot2::element_blank(),
                panel.spacing = grid::unit(1.0, "lines"),
                axis.line = ggplot2::element_blank(),
                axis.line.x = ggplot2::element_blank(),
                axis.line.y = ggplot2::element_blank(),
                axis.line.theta = ggplot2::element_blank(),
                axis.line.r = ggplot2::element_blank(),
                axis.text = ggplot2::element_blank(),
                axis.text.x = ggplot2::element_blank(),
                axis.text.x.top = ggplot2::element_blank(),
                axis.text.x.bottom = ggplot2::element_blank(),
                axis.text.y = ggplot2::element_blank(),
                axis.text.y.left = ggplot2::element_blank(),
                axis.text.y.right = ggplot2::element_blank(),
                axis.text.theta = ggplot2::element_blank(),
                axis.text.r = ggplot2::element_blank(),
                axis.ticks = ggplot2::element_blank(),
                axis.ticks.x = ggplot2::element_blank(),
                axis.ticks.y = ggplot2::element_blank(),
                axis.ticks.theta = ggplot2::element_blank(),
                axis.ticks.r = ggplot2::element_blank(),
                axis.title = ggplot2::element_blank(),
                axis.title.x = ggplot2::element_blank(),
                axis.title.x.top = ggplot2::element_blank(),
                axis.title.x.bottom = ggplot2::element_blank(),
                axis.title.y = ggplot2::element_blank(),
                axis.title.y.left = ggplot2::element_blank(),
                axis.title.y.right = ggplot2::element_blank(),
                strip.background = ggplot2::element_rect(fill = if (tinfo$is_dark) "#2b303a" else "#f2f4f6", color = NA),
                strip.text = ggplot2::element_text(face = "bold", color = tinfo$fg, size = 10),
                strip.text.x = ggplot2::element_text(face = "bold", color = tinfo$fg, size = 10),
                strip.text.x.top = ggplot2::element_text(face = "bold", color = tinfo$fg, size = 10),
                strip.text.y = ggplot2::element_text(face = "bold", color = tinfo$fg, size = 10)
            )
        },

        .renderCatBalloon = function(df_cat, plotVar, group_name, has_group, pct_mode, show_labels,
                                     stat_info, dec_sym, tinfo, fmt_pct) {
            y_levels <- rev(levels(df_cat$Category))
            df_cat$Category_y <- factor(df_cat$Category, levels = y_levels)
            df_draw <- df_cat[df_cat$n > 0, , drop = FALSE]
            df_zero <- df_cat[df_cat$n == 0, , drop = FALSE]
            use_resid <- has_group && any(!is.na(df_draw$std_res))

            signif_sub <- private$.getCatSignifSubtitle(stat_info, has_group, dec_sym)
            pct_note <- if (!has_group) {
                .("Balloon size: % of sample")
            } else if (identical(pct_mode, "row")) {
                .("Balloon size: row % (within category)")
            } else {
                .("Balloon size: column % (within group)")
            }
            sub_txt <- if (!is.null(signif_sub)) paste0(pct_note, " | ", signif_sub) else pct_note

            n_rows <- max(1L, length(y_levels))
            n_cols <- max(1L, length(levels(df_cat$Group)))
            grid_dim <- max(n_rows, n_cols)
            balloon_max <- if (grid_dim <= 3L) 24 else if (grid_dim <= 4L) 20 else 16
            lbl_nudge <- if (grid_dim <= 3L) -0.34 else if (grid_dim <= 4L) -0.35 else -0.36

            p <- ggplot2::ggplot(df_draw, ggplot2::aes(x = Group, y = Category_y))
            if (use_resid) {
                res_lim <- max(2.5, max(abs(df_draw$std_res), na.rm = TRUE))
                mid_col <- if (tinfo$is_dark) "#2b303a" else "#f7f7f7"
                p <- p +
                    ggplot2::geom_point(ggplot2::aes(size = pct, fill = std_res), shape = 21, color = tinfo$fg, stroke = 0.75) +
                    ggplot2::scale_fill_gradient2(
                        low = "#2b5c8f", mid = mid_col, high = "#c0392b",
                        midpoint = 0, limits = c(-res_lim, res_lim), name = .("Std. residual"),
                        guide = ggplot2::guide_colourbar(
                            title.position = "left",
                            title.vjust = 0.75,
                            barwidth = grid::unit(5.0, "cm"),
                            barheight = grid::unit(0.45, "cm"),
                            frame.colour = tinfo$border,
                            ticks.colour = tinfo$fg
                        )
                    )
            } else {
                pal_cols <- jmvcore::colorPalette(n = max(1L, length(y_levels)), pal = tinfo$pal, type = "fill")
                p <- p +
                    ggplot2::geom_point(ggplot2::aes(size = pct, fill = Category), shape = 21, color = tinfo$fg, stroke = 0.75) +
                    ggplot2::scale_fill_manual(values = stats::setNames(pal_cols, levels(df_cat$Category)), guide = "none")
            }

            size_title <- if (!has_group) .("Percent (%)") else if (identical(pct_mode, "row")) .("Row %") else .("Col %")
            size_guide <- if (show_labels) "none" else ggplot2::guide_legend(title = size_title, nrow = 1)
            p <- p +
                ggplot2::scale_size_area(max_size = balloon_max, limits = c(0, 100), guide = size_guide) +
                ggplot2::scale_x_discrete(drop = FALSE, expand = ggplot2::expansion(add = c(0.60, 0.60))) +
                ggplot2::scale_y_discrete(drop = FALSE, expand = ggplot2::expansion(add = c(0.78, 0.55))) +
                ggplot2::labs(x = if (has_group) group_name else "", y = plotVar, subtitle = sub_txt)

            if (show_labels) {
                df_draw$cell_lbl <- paste0(df_draw$n, " (", vapply(df_draw$pct, fmt_pct, character(1)), ")")
                p <- p + ggplot2::geom_text(
                    data = df_draw, ggplot2::aes(x = Group, y = Category_y, label = cell_lbl),
                    position = ggplot2::position_nudge(y = lbl_nudge), vjust = 1, size = 3.1, color = tinfo$fg
                )
                if (nrow(df_zero) > 0L) {
                    p <- p + ggplot2::geom_text(
                        data = df_zero, ggplot2::aes(x = Group, y = Category_y, label = "0"),
                        size = 3.0, color = tinfo$grid_muted
                    )
                }
            }

            if (!is.null(tinfo$ggtheme)) p <- p + tinfo$ggtheme
            show_any_legend <- use_resid || !show_labels
            p + ggplot2::theme(
                legend.position = if (show_any_legend) "bottom" else "none",
                legend.direction = "horizontal",
                legend.title = ggplot2::element_text(size = 10.5, face = "bold", color = tinfo$fg),
                legend.text = ggplot2::element_text(size = 9.5, color = tinfo$fg),
                legend.margin = ggplot2::margin(t = 4, b = 2),
                plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5, color = tinfo$fg),
                plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5, color = tinfo$fg),
                panel.grid.major = ggplot2::element_line(linetype = "dotted", color = if (tinfo$is_dark) "#3b4252" else "#e0e4e8")
            )
        },

        .plotCategoricalVar = function(vec, plot_type, plotVar, group_name, has_group, stat_info, dec_sym, ggtheme, theme) {
            df_plot <- if (has_group) {
                data.frame(Category = as.factor(vec), Group = as.factor(self$data[[group_name]]))
            } else {
                data.frame(Category = as.factor(vec), Group = factor(.("Sample")))
            }
            df_plot <- na.omit(df_plot)
            if (nrow(df_plot) == 0) return(NULL)
            df_plot$Category <- droplevels(df_plot$Category)
            df_plot$Group <- droplevels(df_plot$Group)

            effective_group <- has_group && length(levels(df_plot$Group)) >= 2L
            pct_mode <- if (effective_group && identical(self$options$pctType, "row")) "row" else "col"
            show_labels <- isTRUE(self$options$plotCatLabels)
            tinfo <- private$.getCatThemeInfo(theme, ggtheme)
            df_cat <- private$.buildCatPlotData(df_plot, effective_group, pct_mode)
            fmt_pct <- function(x) private$.formatTab1Num(x, dec_sym, digits = 1, suffix = "%%")
            pct_scale_fn <- function(z) paste0(round(z * 100), "%")

            switch(plot_type,
                bar_grouped_pct = private$.renderCatGroupedBar(df_cat, plotVar, effective_group, TRUE, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn),
                bar_stacked = private$.renderCatStacked(df_cat, plotVar, group_name, effective_group, FALSE, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn),
                bar_pct = private$.renderCatStacked(df_cat, plotVar, group_name, effective_group, TRUE, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn),
                lollipop = private$.renderCatLollipop(df_cat, plotVar, effective_group, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn),
                mosaic = private$.renderCatMosaic(df_cat, plotVar, group_name, effective_group, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn),
                donut = private$.renderCatDonut(df_cat, plotVar, effective_group, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct),
                balloon = private$.renderCatBalloon(df_cat, plotVar, group_name, effective_group, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct),
                private$.renderCatGroupedBar(df_cat, plotVar, effective_group, FALSE, pct_mode, show_labels, stat_info, dec_sym, tinfo, fmt_pct, pct_scale_fn)
            )
        },

        .plot = function(image, ggtheme = NULL, theme = NULL, ...) {
            plotVar <- if (!is.null(image$state) && !is.null(image$state$var)) {
                image$state$var
            } else if (!is.null(image$key)) {
                image$key
            } else {
                NULL
            }
            if (is.null(plotVar) || !(plotVar %in% names(self$data))) return(FALSE)

            p_vars <- private$.getPlotVars(self$options$vars)
            if (!(plotVar %in% p_vars)) return(FALSE)

            stat_info <- if (!is.null(image$state) && !is.null(image$state$stat)) {
                image$state$stat
            } else {
                private$plot_stats_map[[plotVar]]
            }
            dec_sym <- private$.getDecSymbol()

            group_name <- self$options$group
            has_group <- !is.null(group_name) && group_name != "" && (group_name %in% names(self$data))
            vec <- self$data[[plotVar]]
            v_valid <- na.omit(vec)
            is_cat <- is.factor(vec) || is.character(vec) || (is.numeric(vec) && length(v_valid) > 0 && length(unique(v_valid)) <= 2 && all(v_valid %in% c(0, 1)))

            plot_type_cont <- self$options$plotTypeCont
            plot_type_cat  <- self$options$plotTypeCat
            legacy_pt <- self$options$plotType
            if (!is.null(legacy_pt) && legacy_pt != "auto") {
                if (legacy_pt %in% c("box", "box_clean", "violin", "mean_ci", "density")) {
                    plot_type_cont <- legacy_pt
                } else if (legacy_pt %in% c("bar", "bar_grouped_pct", "bar_stacked", "bar_pct", "lollipop", "mosaic", "donut", "balloon")) {
                    plot_type_cat <- legacy_pt
                }
            }

            p <- if (!is_cat) {
                private$.plotContinuousVar(vec, plot_type_cont, plotVar, group_name, has_group, stat_info, dec_sym, ggtheme, theme)
            } else {
                private$.plotCategoricalVar(vec, plot_type_cat, plotVar, group_name, has_group, stat_info, dec_sym, ggtheme, theme)
            }
            if (is.null(p)) return(FALSE)

            print(p)
            return(TRUE)
        },

        .getPlotVars = function(vars) {
            if (is.null(vars) || length(vars) == 0) return(character(0))
            data <- self$data
            scope <- self$options$plotScope

            # 1. If plotVars was passed explicitly in R call, honor it
            explicit_pv <- self$options$plotVars
            if (!is.null(explicit_pv) && length(explicit_pv) > 0) {
                matched <- intersect(explicit_pv, vars)
                if (length(matched) > 0) return(matched)
            }

            is_cat_var <- function(v) {
                if (is.null(data) || !(v %in% names(data))) return(FALSE)
                vec <- data[[v]]
                if (is.factor(vec) || is.character(vec)) return(TRUE)
                v_valid <- na.omit(vec)
                if (is.numeric(vec) && length(v_valid) > 0 && length(unique(v_valid)) <= 2 && all(v_valid %in% c(0, 1))) {
                    return(TRUE)
                }
                return(FALSE)
            }

            # 2. Scope-based selection from vars
            if (identical(scope, "cont")) {
                if (!is.null(data) && ncol(data) > 0) {
                    p_vars <- vars[!sapply(vars, is_cat_var)]
                    return(p_vars)
                }
            } else if (identical(scope, "cat")) {
                if (!is.null(data) && ncol(data) > 0) {
                    p_vars <- vars[sapply(vars, is_cat_var)]
                    return(p_vars)
                }
            }

            # Default: all variables from vars
            return(vars)
        },

        plot_stats_map = list(),

        .syncTab1Columns = function(tab1, group_name, grp_levels, has_group, grp_counts = NULL, has_df_tests = TRUE) {
            # Ensure dynamic group and inference columns exist in canonical order and match observed levels.
            stat_cols_order <- c("stat", "df", "p", "padj", "smd", "test")

            add_or_show_col <- function(cname, ctitle, ctype, cformat = "", cvisible = TRUE, csuper = NULL, insert_before_cols = character(0)) {
                cur_names <- names(tab1$columns)
                if (cname %in% cur_names) {
                    col_obj <- tab1$getColumn(cname)
                    col_obj$setTitle(ctitle)
                    if (!is.null(csuper)) {
                        col_obj$setSuperTitle(csuper)
                    }
                    col_obj$setVisible(cvisible)
                } else {
                    idx <- NA_integer_
                    if (length(insert_before_cols) > 0) {
                        pos <- which(cur_names %in% insert_before_cols)
                        if (length(pos) > 0) {
                            idx <- min(pos)
                        }
                    }
                    tab1$addColumn(
                        name = cname,
                        index = idx,
                        title = ctitle,
                        superTitle = csuper,
                        visible = cvisible,
                        type = ctype,
                        format = cformat
                    )
                }
            }

            show_grp_cols <- isTRUE(has_group && length(grp_levels) >= 2)
            if (show_grp_cols) {
                n_grps <- length(grp_levels)
                for (i in seq_len(n_grps)) {
                    lvl <- grp_levels[i]
                    n_lvl <- if (!is.null(grp_counts) && length(grp_counts) >= i) grp_counts[i] else NA_integer_
                    col_title <- if (!is.na(n_lvl) && n_lvl > 0) jmvcore::format(.("{group} (N = {n})"), group = lvl, n = n_lvl) else as.character(lvl)
                    cname <- paste0("grp_", i)
                    later_grp <- if (i < n_grps) paste0("grp_", (i + 1):n_grps) else character(0)
                    add_or_show_col(
                        cname = cname,
                        ctitle = col_title,
                        ctype = "text",
                        cvisible = TRUE,
                        csuper = group_name,
                        insert_before_cols = c(later_grp, stat_cols_order)
                    )
                }
                for (cname in names(tab1$columns)) {
                    if (grepl("^grp_[0-9]+$", cname)) {
                        idx_num <- suppressWarnings(as.integer(sub("^grp_", "", cname)))
                        if (!is.na(idx_num) && idx_num > n_grps) {
                            tab1$getColumn(cname)$setVisible(FALSE)
                        }
                    }
                }
            } else {
                for (cname in names(tab1$columns)) {
                    if (grepl("^grp_[0-9]+$", cname)) {
                        tab1$getColumn(cname)$setVisible(FALSE)
                    }
                }
            }

            if (show_grp_cols) {
                if (isTRUE(self$options$showStat)) {
                    add_or_show_col("stat", .("Statistic"), "number", cvisible = TRUE, insert_before_cols = c("df", "p", "padj", "smd", "test"))
                    add_or_show_col("df", .("df"), "number", cvisible = isTRUE(has_df_tests), insert_before_cols = c("p", "padj", "smd", "test"))
                } else {
                    for (sc in c("stat", "df")) {
                        if (sc %in% names(tab1$columns)) tab1$getColumn(sc)$setVisible(FALSE)
                    }
                }

                if (isTRUE(self$options$showPval)) {
                    add_or_show_col("p", .("p"), "number", cformat = "zto,pvalue", cvisible = TRUE, insert_before_cols = c("padj", "smd", "test"))
                } else if ("p" %in% names(tab1$columns)) {
                    tab1$getColumn("p")$setVisible(FALSE)
                }

                if (!identical(self$options$padjust, "none")) {
                    add_or_show_col("padj", .("p (adj)"), "number", cformat = "zto,pvalue", cvisible = TRUE, insert_before_cols = c("smd", "test"))
                } else if ("padj" %in% names(tab1$columns)) {
                    tab1$getColumn("padj")$setVisible(FALSE)
                }

                if (isTRUE(self$options$showSmd)) {
                    add_or_show_col("smd", .("SMD"), "number", cformat = "zto", cvisible = TRUE, insert_before_cols = c("test"))
                } else if ("smd" %in% names(tab1$columns)) {
                    tab1$getColumn("smd")$setVisible(FALSE)
                }

                if (isTRUE(self$options$showTestName)) {
                    add_or_show_col("test", .("Test"), "text", cvisible = TRUE)
                } else if ("test" %in% names(tab1$columns)) {
                    tab1$getColumn("test")$setVisible(FALSE)
                }
            } else {
                for (sc in stat_cols_order) {
                    if (sc %in% names(tab1$columns)) {
                        tab1$getColumn(sc)$setVisible(FALSE)
                    }
                }
            }
        }
    )
)
