# This file is a generated template, your changes will not be overwritten

mPWRClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mPWRClass",
    inherit = mPWRBase,
    private = list(
        .last_interpretation_html = "",
        .last_methodology_html = "",

        .getPwrOpt = function(name, default = NULL) {
            if (!is.null(self$options) && name %in% names(self$options)) {
                val <- self$options[[name]]
                if (!is.null(val)) return(val)
            }
            default
        },

        .getOptionalResult = function(name) {
            if (!is.null(self$results) && name %in% names(self$results)) {
                return(self$results$get(name))
            }
            NULL
        },

        .getPwrColors = function(n, theme = NULL) {
            pal_name <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
            jmvcore::colorPalette(n = max(1L, as.integer(n)), pal = pal_name, type = "fill")
        },

        .getPwrGGTheme = function(ggtheme) {
            if (is.null(ggtheme)) {
                ggplot2::theme_bw()
            } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                ggtheme[[1]]
            } else {
                ggtheme
            }
        },

        .normalizeDesign = function(design) {
            if (identical(design, "one_sample")) return("one.sample")
            if (identical(design, "one_sample_np")) return("one.sample_np")
            return(design)
        },
        
        .validateMarginAndAlt = function(design, alt, margin, calc, es) {
            has_margin_support <- design %in% c("independent", "welch", "independent_np", "paired", "paired_np", "one.sample", "one.sample_np")

            if (alt %in% c("equivalent", "non-inferior", "superior")) {
                if (!has_margin_support) {
                    jmvcore::reject(.("Equivalence, non-inferiority, and superiority hypotheses are only supported for t-test and Wilcoxon designs."))
                    return(FALSE)
                }
                if (is.null(margin) || is.na(margin) || margin <= 0) {
                    jmvcore::reject(.("For equivalence, non-inferiority, or superiority hypotheses, the hypothesis margin (δ) must be strictly greater than 0."))
                    return(FALSE)
                }
            }

            if (alt == "equivalent") {
                if (calc == "es") {
                    jmvcore::reject(.("Effect size calculation is not supported for equivalence designs. Please calculate Sample Size (N) or Power instead."))
                    return(FALSE)
                }
                if (has_margin_support && calc == "n" && !is.null(es) && !is.na(es) && abs(es) >= margin) {
                    jmvcore::reject(.("For equivalence tests, the expected effect size (|d|) must be strictly less than the hypothesis margin (δ)."))
                    return(FALSE)
                }
            }
            return(TRUE)
        },
        
        .run = function() {

            if (!requireNamespace("pwrss", quietly = TRUE)) {
                jmvcore::reject(.("The 'pwrss' package is not installed. Please install it in R."))
                return()
            }

            calc      <- self$options$calc
            design    <- private$.normalizeDesign(self$options$design)
            es        <- self$options$es
            power     <- self$options$power
            n_g1      <- self$options$n
            alt       <- self$options$alt
            alpha     <- as.numeric(self$options$alpha)
            n_ratio   <- self$options$n_ratio
            var_ratio <- self$options$var_ratio
            margin    <- self$options$margin

            if (!private$.validateMarginAndAlt(design, alt, margin, calc, es)) return()



            is_cor       <- design %in% c("onecor", "onecor_np")
            is_spearman  <- design == "onecor_np"
            are_spearman <- 0.912 # Asymptotic Relative Efficiency for Spearman
            
            built_args <- private$.buildArgs(calc, design, es, power, n_g1, alt, alpha, n_ratio, var_ratio, include_n_es_power = TRUE)
            args_list <- built_args$args_list
            func_to_call <- built_args$func_to_call
            es_arg <- built_args$es_arg
            n_arg <- built_args$n_arg
            n_mult <- built_args$n_mult

            if (design == "survival") {
                # Survival / Log-Rank calculation (Schoenfeld formula)
                if (alt %in% c("two.sided", "equivalent")) {
                    z_crit <- qnorm(1 - alpha / 2)
                } else {
                    z_crit <- qnorm(1 - alpha)
                }
                
                p1_alloc <- 1 / (1 + n_ratio)
                p2_alloc <- n_ratio / (1 + n_ratio)
                p1_p2 <- p1_alloc * p2_alloc
                
                if (calc == "n") {
                    z_beta <- qnorm(power)
                    if (abs(log(es)) < 1e-4) {
                        res <- try(stop("Hazard Ratio cannot be 1 when calculating sample size/events."), silent = TRUE)
                    } else {
                        d_events <- (z_crit + z_beta)^2 / (p1_p2 * (log(es))^2)
                        res_n1 <- ceiling(d_events)
                        res_n2 <- NA
                        res_pw <- power
                        res_es <- es
                        
                        res <- list(
                            n = res_n1,
                            power = res_pw,
                            parms = list(
                                alpha = alpha,
                                alternative = alt,
                                es = res_es
                            )
                        )
                        class(res) <- "pwrss"
                    }
                } else if (calc == "power") {
                    d_events <- n_g1
                    z_beta <- sqrt(d_events * p1_p2) * abs(log(es)) - z_crit
                    res_pw <- pnorm(z_beta)
                    res_n1 <- n_g1
                    res_n2 <- NA
                    res_es <- es
                    
                    res <- list(
                        n = res_n1,
                        power = res_pw,
                        parms = list(
                            alpha = alpha,
                            alternative = alt,
                            es = res_es
                        )
                    )
                    class(res) <- "pwrss"
                } else if (calc == "es") {
                    d_events <- n_g1
                    z_beta <- qnorm(power)
                    log_hr <- - (z_crit + z_beta) / sqrt(d_events * p1_p2)
                    res_es <- exp(log_hr)
                    res_n1 <- n_g1
                    res_n2 <- NA
                    res_pw <- power
                    
                    res <- list(
                        n = res_n1,
                        power = res_pw,
                        parms = list(
                            alpha = alpha,
                            alternative = alt,
                            es = res_es
                        )
                    )
                    class(res) <- "pwrss"
                }
            } else if (calc == "es") {
                get_pwr <- function(d_val) {
                    tmp_args <- args_list
                    tmp_args[[es_arg]] <- d_val
                    tmp_args$power <- NULL
                    tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                    if (inherits(tmp, "try-error")) return(-0.99)
                    return(tmp$power - power)
                }
                
                if (es_arg %in% c("rho", "r.squared.change", "eta.squared", "w", "prob", "p1", "prob1")) {
                    interval <- c(1e-4, 0.99)
                } else if (es_arg == "odds.ratio") {
                    interval <- c(1.0001, 10)
                } else {
                    interval <- c(1e-4, 5)
                }
                
                opt <- try(uniroot(get_pwr, interval = interval, extendInt = "yes"), silent = TRUE)
                if (inherits(opt, "try-error")) {
                    res <- opt
                } else {
                    args_list[[es_arg]] <- opt$root
                    args_list$power <- NULL
                    res <- try(do.call(func_to_call, args_list), silent = TRUE)
                }
            } else if (calc == "n") {
                res <- try(do.call(func_to_call, args_list), silent = TRUE)
                if (inherits(res, "try-error")) {
                    get_n <- function(n_val) {
                        tmp_args <- args_list
                        if (n_arg == "n2") {
                            tmp_args$n2 <- max(2, round(n_val * n_mult))
                        } else if (is_cor) {
                            eff_n <- if (is_spearman) max(4, round(n_val * are_spearman)) else max(4, round(n_val))
                            tmp_args$n <- eff_n
                        } else {
                            tmp_args[[n_arg]] <- max(4, round(n_val))
                        }
                        tmp_args$power <- NULL
                        tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                        if (inherits(tmp, "try-error")) return(-0.99) 
                        return(tmp$power - power)
                    }
                    opt <- try(uniroot(get_n, interval = c(4, 5000), extendInt = "yes"), silent = TRUE)
                    
                    if (inherits(opt, "try-error")) {
                        # Keep the original res (the initial do.call error) to make troubleshooting easier
                    } else {
                        if (n_arg == "n2") {
                            args_list$n2 <- max(2, round(opt$root * n_mult))
                        } else if (is_cor) {
                            calc_n <- max(4, round(opt$root))
                            args_list$n <- if (is_spearman) max(4, round(calc_n * are_spearman)) else calc_n
                        } else {
                            args_list[[n_arg]] <- max(4, round(opt$root))
                        }
                        args_list$power <- NULL
                        res <- try(do.call(func_to_call, args_list), silent = TRUE)
                        if (!inherits(res, "try-error") && is_spearman) res$n <- calc_n
                    }
                } else {
                    if (is_spearman) res$n <- ceiling(res$n / are_spearman)
                }
            } else {
                res <- try(do.call(func_to_call, args_list), silent = TRUE)
            }

            if (inherits(res, "try-error")) {
                jmvcore::reject(jmvcore::format(.("Calculation error: {err}"), err = as.character(res)))
                return()
            } else {
                table <- self$results$powerTable
                
                show_n2 <- !(design %in% c("one.sample", "one.sample_np", "onecor", "onecor_np", "linear", "logistic", "chisq", "anova", "survival"))
                
                table$getColumn("n1")$setVisible(calc == "n")
                table$getColumn("n2")$setVisible(calc == "n" && show_n2)
                table$getColumn("power")$setVisible(calc == "power")
                table$getColumn("es")$setVisible(calc == "es")
                
                table$getColumn("n1_user")$setVisible(calc != "n")
                table$getColumn("n2_user")$setVisible(calc != "n" && show_n2)
                table$getColumn("es_user")$setVisible(calc != "es")
                table$getColumn("power_user")$setVisible(calc != "power")
                
                res_n1 <- if (n_arg == "n.total") res$n.total else res$n
                if (length(res_n1) > 0) res_n1 <- res_n1[1]
                if (is_spearman && calc != "n") res_n1 <- n_g1
                
                if (design %in% c("independent", "welch", "independent_np")) {
                    res_n2 <- if (length(res$n) > 1) res$n[2] else res_n1
                } else if (design %in% c("paired", "paired_np")) {
                    res_n2 <- if (length(res$n) > 1) res$n[2] else res_n1
                } else {
                    res_n2 <- NA 
                }
                
                # CRT calculation for table values
                if (self$options$crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                    de <- 1 + (self$options$cluster_size - 1) * self$options$icc
                    if (calc == "n") {
                        k1 <- ceiling(res_n1 * de / self$options$cluster_size)
                        res_n1 <- k1 * self$options$cluster_size
                        if (!is.na(res_n2)) {
                            k2 <- ceiling(res_n2 * de / self$options$cluster_size)
                            res_n2 <- k2 * self$options$cluster_size
                        } else {
                            k2 <- NA
                        }
                    } else {
                        k1 <- n_g1
                        k2 <- if (!is.na(res_n2)) round(n_g1 * n_ratio) else NA
                        res_n1 <- k1 * self$options$cluster_size
                        if (!is.na(res_n2)) res_n2 <- k2 * self$options$cluster_size
                    }
                } else {
                    k1 <- NA
                    k2 <- NA
                }
                
                res_es <- if (!is.null(res$parms[[es_arg]])) res$parms[[es_arg]] else es
                res_pw <- if (!is.null(res$power)) res$power else power
                res_a  <- if (!is.null(res$parms$alpha)) res$parms$alpha else alpha
                
                res_al_raw <- if (!is.null(res$parms$alternative)) res$parms$alternative else alt
                alt_map <- list(
                    "two.sided" = .("two-tailed"),
                    "one.sided" = .("one-tailed"),
                    "two.one.sided" = .("two one-tailed"),
                    "equivalent" = .("equivalence"),
                    "non-inferior" = .("non-inferiority"),
                    "superior" = .("superiority")
                )
                res_al <- if (!is.null(alt_map[[res_al_raw]])) alt_map[[res_al_raw]] else res_al_raw

                table$setRow(rowNo = 1, values = list(
                    n1         = res_n1,
                    n2         = res_n2,
                    k1         = k1,
                    k2         = k2,
                    power      = res_pw,
                    es         = res_es,
                    n1_user    = res_n1,
                    n2_user    = res_n2,
                    es_user    = res_es,
                    power_user = res_pw,
                    alpha      = res_a,
                    alt        = res_al
                ))
                
                calc_map <- list(
                    n = .("Sample Size (N)"), 
                    power = .("Power"), 
                    es = .("Effect size")
                )
                
                design_text <- switch(design,
                    independent = .("Independent Samples (Student)"),
                    welch = .("Independent Samples (Welch)"),
                    independent_np = .("Independent Samples (Wilcoxon)"),
                    paired = .("Paired Samples (Student)"),
                    paired_np = .("Paired Samples (Wilcoxon)"),
                    one.sample = .("One Sample (Student)"),
                    one.sample_np = .("One Sample (Wilcoxon)"),
                    onecor = .("One Sample Correlation (Pearson)"),
                    onecor_np = .("One Sample Correlation (Spearman)"),
                    linear = .("Linear Regression (F-Test)"),
                    logistic = .("Logistic Regression (Wald Z-Test)"),
                    chisq = .("Chi-square Goodness-of-Fit / Independence (Chi-square Test)"),
                    anova = .("ANOVA / ANCOVA (F-Test)"),
                    survival = .("Survival / Log-Rank Test")
                )
                
                table$setNote("calc_note", paste0(.("<b>Calculated parameter</b>:"), " ", calc_map[[calc]]))
                table$setNote("design_note", paste0(.("<b>Design</b>:"), " ", design_text))
                
                es_measure_text <- switch(es_arg,
                    d = .("<b>Effect size measure</b>: Cohen's d"),
                    rho = .("<b>Effect size measure</b>: correlation coefficient (r)"),
                    r.squared.change = .("<b>Effect size measure</b>: R-squared change (\u0394R\u00B2)"),
                    odds.ratio = .("<b>Effect size measure</b>: Odds Ratio"),
                    w = .("<b>Effect size measure</b>: Cohen's w"),
                    eta.squared = .("<b>Effect size measure</b>: Eta-squared (\u03B7\u00B2)"),
                    es = .("<b>Effect size measure</b>: Hazard Ratio (HR)")
                )
                table$setNote("es_measure_note", es_measure_text)

                is_wilcoxon <- design %in% c("independent_np", "paired_np", "one.sample_np")
                is_paired <- design %in% c("paired", "paired_np")
                crt_active <- isTRUE(self$options$crt) && (design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample"))

                table$setNote("spearman", NULL)
                table$setNote("wilcoxon_note", NULL)
                table$setNote("survival_note", NULL)
                table$setNote("crt_note", NULL)

                if (is_spearman) {
                    table$setNote("spearman", .("Power calculation for Spearman's correlation is a penalized asymptotic approximation based on Fisher's Z-transformation (ARE = 0.912)."))
                }
                if (is_wilcoxon) {
                    table$setNote("wilcoxon_note", .("<b>Nonparametric penalty (Wilcoxon)</b>: Assumes an underlying normal distribution using Pitman Asymptotic Relative Efficiency (ARE = 3/\u03c0 \u2248 0.955), inflating sample size by \u03c0/3 \u2248 1.047 (+4.7% vs Student's t-test; Guenther, 1981)."))
                }
                if (design == "survival") {
                    table$setNote("survival_note", .("Calculations for survival log-rank test are based on Schoenfeld's asymptotic approximation. N1 represents the total number of events required."))
                }
                if (crt_active) {
                    de_val <- 1 + (self$options$cluster_size - 1) * self$options$icc
                    table$setNote("crt_note", jmvcore::format(
                        .("<b>Cluster Randomized Trial (CRT)</b>: Individual-level sample size is multiplied by Design Effect DE = 1 + (m \u2212 1) \u00d7 ICC = {de} (m = {m}, ICC = {icc}; +{pct}% inflation)."),
                        de = sprintf("%.2f", de_val),
                        m = as.integer(self$options$cluster_size),
                        icc = sprintf("%.3f", as.numeric(self$options$icc)),
                        pct = sprintf("%.1f", (de_val - 1) * 100)
                    ))
                }

                part1 <- if (design == "survival") {
                    .("<b>Events (N1)</b> represents the required number of target events (e.g., deaths or failures) to achieve the desired power. In survival analysis, statistical power is driven by the number of events rather than the total number of subjects.")
                } else if (crt_active) {
                    .("<b>Clusters (k1/k2)</b> represent the required number of clusters (e.g., clinics or schools) per group. This is adjusted for similarity among subjects within the same cluster using the Intraclass Correlation Coefficient (<b>ICC</b>) and average cluster size via the Design Effect.")
                } else if (is_paired) {
                    jmvcore::format(
                        .("<b>N1 / N2</b> represent the required number of <b>matched pairs</b> (e.g., before\u2013after measurements on the same subjects), corresponding to {n} pairs ({tot} measurements)."),
                        n = as.integer(round(res_n1)),
                        tot = as.integer(round(2 * res_n1))
                    )
                } else if (show_n2) {
                    .("<b>N1</b> and <b>N2</b> represent the required number of subjects in Group 1 and Group 2. The ratio of their sizes is determined by the specified allocation ratio.")
                } else {
                    .("<b>N1</b> represents the required sample size (total number of subjects in the single group, model, or omnibus test).")
                }

                part2 <- .("<b>Power</b> is the probability of correctly detecting a statistically significant difference when a true difference exists in the population (1 - Type II error rate, or the probability of avoiding a false negative).")

                part3 <- if (design == "survival") {
                    .("<b>Hazard Ratio (HR)</b> represents the ratio of event rates between the two groups. A Hazard Ratio of 1 indicates no difference in risk, while values further from 1 represent stronger effects.")
                } else {
                    .("<b>Effect Size</b> measures the standardized magnitude of the difference or association (e.g., Cohen's d for means, or correlation coefficient). Unlike p-values, it is independent of the sample size.")
                }

                part4 <- .("<b>Alpha (α)</b> is the significance level, representing the maximum acceptable probability of committing a Type I error (detecting a false positive difference when none actually exists).")

                table$setNote("metrics_discussion", paste(part1, part2, part3, part4, sep = " "))

                ctx <- list(
                    calc = calc,
                    design = design,
                    design_text = design_text,
                    alt = alt,
                    res_al = res_al,
                    alpha = res_a,
                    es_arg = es_arg,
                    res_n1 = res_n1,
                    res_n2 = res_n2,
                    k1 = k1,
                    k2 = k2,
                    res_pw = res_pw,
                    res_es = res_es,
                    n_ratio = n_ratio,
                    var_ratio = var_ratio,
                    margin = margin,
                    crt = crt_active,
                    cluster_size = as.integer(self$options$cluster_size),
                    icc = as.numeric(self$options$icc),
                    k_total = as.integer(self$options$k_total),
                    k_tested = as.integer(self$options$k_tested),
                    base_prob = as.numeric(self$options$base_prob),
                    r2_predictor = as.numeric(self$options$r2_predictor),
                    df_chisq = as.integer(self$options$df_chisq),
                    factor_levels = as.integer(self$options$factor_levels),
                    k_covariates = as.integer(self$options$k_covariates),
                    is_wilcoxon = is_wilcoxon,
                    is_spearman = is_spearman,
                    is_paired = is_paired,
                    show_n2 = show_n2
                )

                show_interp <- isTRUE(private$.getPwrOpt("show_interpretation", TRUE))
                interp_html <- if (show_interp) private$.buildInterpretationHtml(ctx) else ""
                private$.last_interpretation_html <- interp_html
                interp_el <- private$.getOptionalResult("interpretationHtml")
                if (!is.null(interp_el)) {
                    interp_el$setContent(interp_html)
                }

                show_meth <- isTRUE(private$.getPwrOpt("show_methodology", TRUE))
                meth_html <- if (show_meth) private$.buildMethodologyHtml(ctx) else ""
                private$.last_methodology_html <- meth_html
                meth_el <- private$.getOptionalResult("methodologyHtml")
                if (!is.null(meth_el)) {
                    meth_el$setContent(meth_html)
                    refs_use <- c("pwrss_pkg", "cohen_1988")
                    if (is_wilcoxon) refs_use <- c(refs_use, "hodges_1956", "guenther_1981")
                    if (is_spearman) refs_use <- c(refs_use, "fieller_1957")
                    if (design == "survival") refs_use <- c(refs_use, "schoenfeld_1983")
                    if (design == "logistic") refs_use <- c(refs_use, "demidenko_2007")
                    if (crt_active) refs_use <- c(refs_use, "donner_2000")
                    if (alt %in% c("equivalent", "non-inferior", "superior")) refs_use <- c(refs_use, "lakens_2017")
                    meth_el$setRefs(unique(refs_use))
                }
            }
        },

        .formatEsBenchmark = function(es_arg, val, base_prob = 0.15) {
            v <- as.numeric(val)
            if (is.na(v) || !is.finite(v)) {
                return(list(label = .("not evaluated"), detail = ""))
            }
            av <- abs(v)
            if (es_arg == "d") {
                lbl <- if (av < 0.2) .("very small (< 0.20)") else if (av < 0.5) .("small (~0.20–0.49)") else if (av < 0.8) .("medium (~0.50–0.79)") else .("large (≥ 0.80)")
                det <- jmvcore::format(.("Cohen's d = {d} (standard benchmarks: 0.20 small, 0.50 medium, 0.80 large)"), d = sprintf("%.3f", v))
                return(list(label = lbl, detail = det))
            }
            if (es_arg == "rho") {
                lbl <- if (av < 0.1) .("very weak (< 0.10)") else if (av < 0.3) .("small (~0.10–0.29)") else if (av < 0.5) .("medium (~0.30–0.49)") else .("strong (≥ 0.50)")
                det <- jmvcore::format(.("Correlation r/ρ = {r} (standard benchmarks: 0.10 small, 0.30 medium, 0.50 large)"), r = sprintf("%.3f", v))
                return(list(label = lbl, detail = det))
            }
            if (es_arg == "r.squared.change") {
                f2 <- if (v > 0 && v < 1) v / (1 - v) else NA_real_
                lbl <- if (v < 0.02) .("very small (< 0.02)") else if (v < 0.13) .("small (~0.02–0.12)") else if (v < 0.26) .("medium (~0.13–0.25)") else .("large (≥ 0.26)")
                det <- jmvcore::format(.("Variance explained ΔR² = {r2}, corresponding to Cohen's f² = ΔR²/(1 − ΔR²) = {f2}"), r2 = sprintf("%.3f", v), f2 = if (is.finite(f2)) sprintf("%.3f", f2) else "NA")
                return(list(label = lbl, detail = det))
            }
            if (es_arg == "odds.ratio") {
                or_dist <- if (v > 0) max(v, 1 / v) else Inf
                lbl <- if (abs(v - 1) < 1e-4) .("null effect (OR = 1)") else if (or_dist < 1.5) .("very small (< 1.50)") else if (or_dist < 2.5) .("small to moderate (~1.50–2.49)") else if (or_dist < 4.3) .("moderate to large (~2.50–4.29)") else .("large (≥ 4.30)")
                det <- jmvcore::format(.("Odds Ratio OR = {or} at baseline event probability p₀ = {p0} (clinical magnitude also depends on p₀)"), or = sprintf("%.3f", v), p0 = sprintf("%.3f", base_prob))
                return(list(label = lbl, detail = det))
            }
            if (es_arg == "w") {
                lbl <- if (av < 0.1) .("very small (< 0.10)") else if (av < 0.3) .("small (~0.10–0.29)") else if (av < 0.5) .("medium (~0.30–0.49)") else .("large (≥ 0.50)")
                det <- jmvcore::format(.("Cohen's w = {w} (standard benchmarks: 0.10 small, 0.30 medium, 0.50 large)"), w = sprintf("%.3f", v))
                return(list(label = lbl, detail = det))
            }
            if (es_arg == "eta.squared") {
                f2 <- if (v > 0 && v < 1) v / (1 - v) else NA_real_
                lbl <- if (v < 0.01) .("very small (< 0.01)") else if (v < 0.06) .("small (~0.01–0.059)") else if (v < 0.14) .("medium (~0.06–0.139)") else .("large (≥ 0.14)")
                det <- jmvcore::format(.("Partial η² = {eta}, corresponding to Cohen's f² = η²/(1 − η²) = {f2}"), eta = sprintf("%.3f", v), f2 = if (is.finite(f2)) sprintf("%.3f", f2) else "NA")
                return(list(label = lbl, detail = det))
            }
            # Survival Hazard Ratio
            inv_hr <- if (v > 0) 1 / v else NA_real_
            dir_lbl <- if (abs(v - 1) < 1e-4) {
                .("no hazard difference (HR = 1.00)")
            } else if (v < 1) {
                jmvcore::format(.("protective effect ({pct}% hazard reduction; reciprocal HR = {inv})"), pct = sprintf("%.1f", (1 - v) * 100), inv = sprintf("%.2f", inv_hr))
            } else {
                jmvcore::format(.("elevated hazard (+{pct}% event rate; reciprocal HR = {inv})"), pct = sprintf("%.1f", (v - 1) * 100), inv = sprintf("%.2f", inv_hr))
            }
            list(label = dir_lbl, detail = jmvcore::format(.("Hazard Ratio HR = {hr} (reciprocal 1/HR = {inv})"), hr = sprintf("%.3f", v), inv = sprintf("%.3f", inv_hr)))
        },

        .pwrCardStyle = function(border_px = 4) {
            paste0(
                "font-family: system-ui, -apple-system, sans-serif; ",
                "padding: 12px 14px; margin: 10px 0; ",
                "border-left: ", border_px, "px solid currentColor; ",
                "background-color: rgba(128, 128, 128, 0.06); ",
                "border-radius: 4px; line-height: 1.5; font-size: 13px;"
            )
        },

        .buildInterpretationHtml = function(ctx) {
            es_bench <- private$.formatEsBenchmark(ctx$es_arg, ctx$res_es, ctx$base_prob)
            pw_pct <- sprintf("%.1f%%", ctx$res_pw * 100)
            beta_pct <- sprintf("%.1f%%", max(0, (1 - ctx$res_pw) * 100))
            alpha_str <- format(ctx$alpha, trim = TRUE)
            es_str <- sprintf("%.3f", ctx$res_es)
            n1_int <- as.integer(round(ctx$res_n1))
            n2_int <- if (!is.na(ctx$res_n2)) as.integer(round(ctx$res_n2)) else NA_integer_

            # 1. Key finding paragraph by calc mode
            finding_html <- if (ctx$calc == "n") {
                if (ctx$design == "survival") {
                    paste0(
                        "<p>",
                        jmvcore::format(
                            .("To detect a Hazard Ratio of <b>{es}</b> ({es_desc}) with <b>{pw}</b> power at α = {alpha} ({alt}), at least <b>{d} observed target events</b> are required."),
                            es = es_str, es_desc = es_bench$label, pw = pw_pct, alpha = alpha_str, alt = ctx$res_al, d = n1_int
                        ),
                        " ",
                        jmvcore::format(
                            .("Because survival power depends on observed events rather than total enrollment, recruit approximately N<sub>total</sub> ≈ ⌈{d} / P<sub>event</sub>⌉ participants based on the expected cumulative event proportion P<sub>event</sub> (e.g., ~{d2} participants if 50% experience the event, or ~{d3} if 30% do)."),
                            d = n1_int, d2 = as.integer(ceiling(n1_int / 0.5)), d3 = as.integer(ceiling(n1_int / 0.3))
                        ),
                        "</p>"
                    )
                } else if (ctx$crt) {
                    tot_subj <- n1_int + if (!is.na(n2_int)) n2_int else 0L
                    de_val <- 1 + (ctx$cluster_size - 1) * ctx$icc
                    cl_desc <- if (!is.na(ctx$k2)) {
                        jmvcore::format(.("<b>{k1} clusters</b> in Group 1 and <b>{k2} clusters</b> in Group 2 (average {m} subjects per cluster; <b>{tot} total participants</b>)"), k1 = as.integer(ctx$k1), k2 = as.integer(ctx$k2), m = ctx$cluster_size, tot = tot_subj)
                    } else {
                        jmvcore::format(.("<b>{k1} clusters</b> (average {m} subjects per cluster; <b>{tot} total subjects</b>)"), k1 = as.integer(ctx$k1), m = ctx$cluster_size, tot = tot_subj)
                    }
                    paste0(
                        "<p>",
                        jmvcore::format(
                            .("Under cluster randomization (ICC = {icc}, Design Effect DE = {de}), achieving <b>{pw}</b> power at α = {alpha} for effect size {es} ({es_desc}) requires {cl_desc}."),
                            icc = sprintf("%.3f", ctx$icc), de = sprintf("%.2f", de_val), pw = pw_pct, alpha = alpha_str, es = es_str, es_desc = es_bench$label, cl_desc = cl_desc
                        ),
                        "</p>"
                    )
                } else if (ctx$is_paired) {
                    paste0(
                        "<p>",
                        jmvcore::format(
                            .("Achieving <b>{pw}</b> power at α = {alpha} ({alt}) to detect an effect size of <b>{es}</b> ({es_desc}) requires <b>{n1} matched pairs</b> (i.e., {n1} participants measured twice, totaling {tot} observations)."),
                            pw = pw_pct, alpha = alpha_str, alt = ctx$res_al, es = es_str, es_desc = es_bench$label, n1 = n1_int, tot = as.integer(2L * n1_int)
                        ),
                        "</p>"
                    )
                } else if (ctx$show_n2 && !is.na(n2_int)) {
                    tot_n <- n1_int + n2_int
                    drop10 <- as.integer(ceiling(tot_n / 0.90))
                    paste0(
                        "<p>",
                        jmvcore::format(
                            .("Achieving <b>{pw}</b> power at α = {alpha} ({alt}) for an effect size of <b>{es}</b> ({es_desc}) requires <b>N1 = {n1}</b> subjects in Group 1 and <b>N2 = {n2}</b> subjects in Group 2 (<b>{tot} total</b>)."),
                            pw = pw_pct, alpha = alpha_str, alt = ctx$res_al, es = es_str, es_desc = es_bench$label, n1 = n1_int, n2 = n2_int, tot = tot_n
                        ),
                        " ",
                        jmvcore::format(
                            .("To safeguard against anticipated attrition (dropout rate d), inflate planned enrollment via N<sub>recruit</sub> = ⌈N / (1 − d)⌉ (e.g., ~{d10} total subjects if 10% dropout is expected)."),
                            d10 = drop10
                        ),
                        "</p>"
                    )
                } else {
                    anova_extra <- if (ctx$design == "anova") {
                        paste0(" (", jmvcore::format(.("approximately {per_g} subjects per group across {g} balanced groups"), per_g = as.integer(ceiling(n1_int / max(2L, ctx$factor_levels))), g = ctx$factor_levels), ")")
                    } else ""
                    drop10 <- as.integer(ceiling(n1_int / 0.90))
                    paste0(
                        "<p>",
                        jmvcore::format(
                            .("Achieving <b>{pw}</b> power at α = {alpha} to detect an effect size of <b>{es}</b> ({es_desc}) requires a total sample size of <b>N = {n1}</b>{extra}."),
                            pw = pw_pct, alpha = alpha_str, es = es_str, es_desc = es_bench$label, n1 = n1_int, extra = anova_extra
                        ),
                        " ",
                        jmvcore::format(
                            .("To safeguard against anticipated attrition (dropout rate d), inflate planned enrollment via N<sub>recruit</sub> = ⌈N / (1 − d)⌉ (e.g., ~{d10} subjects if 10% dropout is expected)."),
                            d10 = drop10
                        ),
                        "</p>"
                    )
                }
            } else if (ctx$calc == "power") {
                verdict <- if (ctx$res_pw < 0.70) {
                    .("<b>Insufficient power (< 70%)</b>: high risk of a false-negative result; consider increasing sample size, reducing measurement noise, or targeting only larger effects.")
                } else if (ctx$res_pw < 0.80) {
                    .("<b>Borderline power (70–79.9%)</b>: slightly below the conventional 80% threshold; modest additional recruitment is advisable.")
                } else if (ctx$res_pw < 0.90) {
                    .("<b>Adequate power (80–89.9%)</b>: meets the standard minimum threshold (80%) for exploratory and observational studies.")
                } else {
                    .("<b>High confirmatory power (≥ 90%)</b>: well suited for confirmatory and clinical trials.")
                }
                unit_desc <- if (ctx$design == "survival") {
                    jmvcore::format(.("{n1} events"), n1 = n1_int)
                } else if (ctx$is_paired) {
                    jmvcore::format(.("{n1} matched pairs"), n1 = n1_int)
                } else if (ctx$show_n2 && !is.na(n2_int)) {
                    jmvcore::format(.("N1 = {n1}, N2 = {n2} (total {tot})"), n1 = n1_int, n2 = n2_int, tot = n1_int + n2_int)
                } else {
                    jmvcore::format(.("N = {n1}"), n1 = n1_int)
                }
                paste0(
                    "<p>",
                    jmvcore::format(
                        .("With <b>{units}</b> at α = {alpha} ({alt}) and target effect <b>{es}</b> ({es_desc}), statistical power is <b>{pw}</b> (Type II error probability β = {beta})."),
                        units = unit_desc, alpha = alpha_str, alt = ctx$res_al, es = es_str, es_desc = es_bench$label, pw = pw_pct, beta = beta_pct
                    ),
                    "</p><p>", verdict, "</p>"
                )
            } else {
                # calc == "es" (Minimum Detectable Effect)
                unit_desc <- if (ctx$design == "survival") {
                    jmvcore::format(.("{n1} observed events"), n1 = n1_int)
                } else if (ctx$is_paired) {
                    jmvcore::format(.("{n1} matched pairs"), n1 = n1_int)
                } else if (ctx$show_n2 && !is.na(n2_int)) {
                    jmvcore::format(.("N1 = {n1}, N2 = {n2}"), n1 = n1_int, n2 = n2_int)
                } else {
                    jmvcore::format(.("N = {n1}"), n1 = n1_int)
                }
                paste0(
                    "<p>",
                    jmvcore::format(
                        .("With <b>{units}</b>, <b>{pw}</b> power, and α = {alpha} ({alt}), the <b>Minimum Detectable Effect (MDE)</b> is <b>{es}</b> ({es_detail}; categorized as {es_desc})."),
                        units = unit_desc, pw = pw_pct, alpha = alpha_str, alt = ctx$res_al, es = es_str, es_detail = es_bench$detail, es_desc = es_bench$label
                    ),
                    " ",
                    .("True population effects smaller in magnitude than the MDE have less than the target power of reaching statistical significance in this design."),
                    "</p>"
                )
            }

            # 2. Option choice guide
            calc_guide <- switch(ctx$calc,
                "n" = .("<b>Calculation Purpose – N per group</b>: Used during study planning before data collection to determine minimal enrollment. Switch to <i>Power</i> when recruitment capacity is fixed, or <i>Effect size</i> to audit what magnitude of effect a completed sample could reliably detect."),
                "power" = .("<b>Calculation Purpose – Power</b>: Evaluates whether a fixed available sample size is sufficient (aim for ≥ 80% for observational studies or ≥ 90% for confirmatory trials). Switch to <i>N per group</i> if sample size can still be increased."),
                "es" = .("<b>Calculation Purpose – Effect size (MDE)</b>: Performs a sensitivity analysis showing the smallest effect detectable at your fixed N and desired power. Compare this MDE against the minimal clinically important difference (MCID) in your field.")
            )

            design_guide <- switch(ctx$design,
                "independent" = .("<b>Design Choice – Independent Samples (Student)</b>: Assumes approximately normal distributions and equal group variances (SD₁ ≈ SD₂). Choose <b>Welch</b> if variances may differ noticeably (recommended default in many biostatistics guidelines), or <b>Wilcoxon</b> if data are strongly skewed, heavy-tailed, or ordinal."),
                "welch" = .("<b>Design Choice – Independent Samples (Welch)</b>: Does not assume equal variances (uses SD₁² / SD₂²) and preserves Type I error better than Student's t-test under heteroscedasticity without requiring a preliminary variance test. Choose <b>Wilcoxon</b> if distributions are heavily skewed or ordinal."),
                "independent_np" = .("<b>Design Choice – Independent Samples (Wilcoxon / Mann–Whitney U)</b>: Rank-based comparison of two independent groups; robust against outliers, heavy skew, and ordinal scales. Choose <b>Student</b> or <b>Welch</b> only if approximate normality holds on the raw scale and mean differences are of direct interest."),
                "paired" = .("<b>Design Choice – Paired Samples (Student)</b>: Evaluates within-subject mean changes or matched pairs assuming approximate normality of paired differences. Choose <b>Paired Wilcoxon</b> if paired differences show skewness or outliers, or <b>Independent Samples</b> when subjects are not matched."),
                "paired_np" = .("<b>Design Choice – Paired Samples (Wilcoxon Signed-Rank)</b>: Nonparametric alternative for paired or repeated measurements when difference scores are skewed, ordinal, or contain outliers. Choose <b>Paired Student</b> if paired difference scores are roughly symmetric and bell-shaped."),
                "one.sample" = .("<b>Design Choice – One Sample (Student)</b>: Compares a single sample mean against a known reference constant or normative value assuming approximate normality. Choose <b>One Sample Wilcoxon</b> for skewed or ordinal data."),
                "one.sample_np" = .("<b>Design Choice – One Sample (Wilcoxon Signed-Rank)</b>: Tests whether a single sample median/pseudo-median differs from a reference constant without requiring normality. Choose <b>One Sample Student</b> if the variable is normally distributed without extreme outliers."),
                "onecor" = .("<b>Design Choice – Pearson Correlation</b>: Tests linear association between two approximately bivariate-normal continuous variables. Choose <b>Spearman</b> for monotonic non-linear relationships, ordinal variables, or data with extreme values."),
                "onecor_np" = .("<b>Design Choice – Spearman Correlation</b>: Rank-based monotonic association test that resists outliers and non-linear monotonic curvature. Choose <b>Pearson</b> when linearity and bivariate normality hold, saving ~9% sample size."),
                "linear" = .("<b>Design Choice – Linear Regression (F-Test)</b>: Powers either the full model (when Tested predictors = Total predictors) or a specific incremental subset of predictors (hierarchical regression when Tested predictors &lt; Total predictors) via variance explained ΔR². Choose <b>ANOVA/ANCOVA</b> when predictors are primarily categorical group indicators."),
                "logistic" = .("<b>Design Choice – Logistic Regression (Wald Z-Test)</b>: Evaluates a binary outcome predictor using Odds Ratio, baseline risk p₀, and collinearity with covariates (R² of predictor X). Choose <b>Chi-square</b> for unadjusted cross-tabulated proportions or <b>Survival (Log-Rank)</b> when time-to-event and censoring matter."),
                "chisq" = .("<b>Design Choice – Chi-square Test</b>: Evaluates goodness-of-fit or independence across categorical contingency tables using Cohen's w. Ensure expected counts per cell will be ≥ 5; choose <b>Logistic Regression</b> to adjust for continuous confounders."),
                "anova" = .("<b>Design Choice – ANOVA / ANCOVA (F-Test)</b>: Compares means across 2+ groups via η², optionally adjusting for k covariates (ANCOVA). Adding strong prognostic covariates lowers residual variance and raises effective power, though omnibus F power does not automatically guarantee adequate power for multiplicity-adjusted pairwise post-hoc tests."),
                "survival" = .("<b>Design Choice – Survival / Log-Rank Test</b>: Plans time-to-event comparisons under right censoring where statistical information comes from event count D and Hazard Ratio. Use <b>Logistic Regression</b> only when follow-up time is identical for all subjects and censoring is absent.")
            )

            alt_guide <- if (ctx$design %in% c("linear", "chisq", "anova")) {
                .("<b>Alternative Hypothesis Note</b>: Omnibus F and χ² tests evaluate squared deviations across parameters and are inherently upper-tail (non-directional) tests; therefore two-sided/one-sided/margin options do not alter these three designs.")
            } else {
                switch(ctx$alt,
                    "two.sided" = .("<b>Hypothesis Direction – Two-tailed</b>: Standard confirmatory choice allowing effects in either direction (+ or −). Recommended unless opposite-direction differences are theoretically impossible or practically irrelevant."),
                    "one.sided" = .("<b>Hypothesis Direction – One-tailed</b>: Concentrates the entire Type I error rate α in one pre-specified tail, reducing required N (~15–20% smaller), but provides zero statistical inference if the true effect goes in the unexpected direction."),
                    "equivalent" = jmvcore::format(.("<b>Hypothesis Framework – Equivalence (TOST)</b>: Demonstrates that groups differ by less than the equivalence margin δ = {m} in either direction, requiring expected |d| &lt; δ. Often requires substantially larger N than standard superiority testing."), m = sprintf("%.3f", ctx$margin)),
                    "non-inferior" = jmvcore::format(.("<b>Hypothesis Framework – Non-inferiority</b>: Shows that the new intervention is not worse than the control by more than the clinically acceptable margin δ = {m}."), m = sprintf("%.3f", ctx$margin)),
                    "superior" = jmvcore::format(.("<b>Hypothesis Framework – Clinical Superiority</b>: Tests whether the intervention exceeds the active comparator by more than a minimal superiority margin δ = {m}, rather than merely differing from zero."), m = sprintf("%.3f", ctx$margin))
                )
            }

            paste0(
                "<div style='font-family: system-ui, -apple-system, sans-serif;'>",
                "<div style='", private$.pwrCardStyle(4), "'>",
                "<div style='font-weight: 700; margin-bottom: 6px;'>", .("Practical Interpretation of Result"), "</div>",
                finding_html,
                "<div style='font-size: 12px; opacity: 0.85;'>", .("Note: Effect size thresholds (Cohen's d, r, ΔR², OR, η²) are statistical rules of thumb; sample size planning should prioritize the smallest difference that is clinically or practically meaningful."), "</div>",
                "</div>",
                "<div style='", private$.pwrCardStyle(3), "'>",
                "<div style='font-weight: 700; margin-bottom: 6px;'>", .("Selection & Option Guide"), "</div>",
                "<ul style='margin: 4px 0 0 18px; padding: 0;'>",
                "<li style='margin-bottom: 5px;'>", calc_guide, "</li>",
                "<li style='margin-bottom: 5px;'>", design_guide, "</li>",
                "<li>", alt_guide, "</li>",
                "</ul>",
                "</div>",
                "</div>"
            )
        },

        .buildMethodologyHtml = function(ctx) {
            cards <- character(0)

            # Card 1: Nonparametric Efficiency Penalties (prominent when applicable)
            if (ctx$is_wilcoxon) {
                norm_equiv_txt <- if (ctx$calc == "n" && !ctx$crt) {
                    n_param_approx <- as.integer(round(ctx$res_n1 * (3 / pi)))
                    paste0(
                        " ",
                        jmvcore::format(
                            .("In this calculation, the penalized requirement is <b>N1 = {n1}</b> compared with an approximate parametric baseline of ~<b>{np}</b> under exact normality."),
                            n1 = as.integer(round(ctx$res_n1)), np = n_param_approx
                        )
                    )
                } else ""
                cards <- c(cards, paste0(
                    "<div style='", private$.pwrCardStyle(4), "'>",
                    "<div style='font-weight: 700; margin-bottom: 6px;'>", .("Methodological Rationale: Nonparametric Penalty (Wilcoxon / Mann–Whitney)"), "</div>",
                    "<ul style='margin: 4px 0 0 18px; padding: 0;'>",
                    "<li style='margin-bottom: 5px;'>",
                    .("<b>Pitman Asymptotic Relative Efficiency (ARE = 3/π ≈ 0.955)</b>: Replacing metric observations with ranks sacrifices ~4.5% of Fisher information when the underlying population is genuinely normal. Consequently, the sample size is multiplied by the inflation factor <b>π/3 ≈ 1.047 (+4.7%)</b> relative to Student's t-test (Guenther, 1981; evaluated via <code>pwrss::power.np.wilcoxon</code> using the Guenther normal-parent approximation)."),
                    norm_equiv_txt,
                    "</li>",
                    "<li style='margin-bottom: 5px;'>",
                    .("<b>Worst-Case Bound vs Heavy-Tail Advantage (Hodges & Lehmann, 1956)</b>: Across all continuous symmetric distributions, Wilcoxon's ARE never falls below <b>0.864</b> (a theoretical maximum penalty of <b>+15.7%</b>, which motivates the classic \"+15%\" rule of thumb). Conversely, for heavy-tailed distributions or outlier-prone clinical measurements, rank tests often <i>outperform</i> Student's t-test (e.g., Laplace distribution ARE = <b>1.50</b>, Logistic distribution ARE ≈ <b>1.097</b>), requiring <i>smaller</i> samples than parametric tests."),
                    "</li>",
                    "<li>",
                    .("<b>Practical Caution for Ties</b>: Extensive ties (many identical discrete or rounded scores) reduce rank variance and lower actual power slightly further; if heavy ties are anticipated, add a conservative +10–15% buffer."),
                    "</li>",
                    "</ul>",
                    "</div>"
                ))
            } else if (ctx$is_spearman) {
                n_param_approx <- if (ctx$calc == "n") as.integer(round(ctx$res_n1 * 0.912)) else as.integer(round(ctx$res_n1 * 0.912))
                cards <- c(cards, paste0(
                    "<div style='", private$.pwrCardStyle(4), "'>",
                    "<div style='font-weight: 700; margin-bottom: 6px;'>", .("Methodological Rationale: Nonparametric Penalty (Spearman Rank Correlation)"), "</div>",
                    "<ul style='margin: 4px 0 0 18px; padding: 0;'>",
                    "<li style='margin-bottom: 5px;'>",
                    jmvcore::format(
                        .("<b>Double-Ranking Pitman Efficiency (ARE = (3/π)² = 9/π² ≈ 0.912)</b>: Because Spearman correlation applies rank transformation to <i>both</i> variables (X and Y), the normal-theory asymptotic efficiency factor squares to (3/π)² ≈ 0.912 (Fieller et al., 1957). This applies a <b>+9.6% sample-size inflation</b> (1 / 0.912 ≈ 1.0965) compared with Pearson's r, equivalently reducing effective N in Fisher's z formula to N<sub>eff</sub> = round(0.912 × N) ≈ {neff} (vs N = {n1})."),
                        neff = n_param_approx, n1 = as.integer(round(ctx$res_n1))
                    ),
                    "</li>",
                    "<li style='margin-bottom: 5px;'>",
                    .("<b>Why the Penalty Is Twice Wilcoxon's (~9.6% vs ~4.7%)</b>: Two-group and paired Wilcoxon tests rank only a single response variable, whereas correlation ranks two continuous variables simultaneously, losing ~4.5% efficiency per axis under exact bivariate normality."),
                    "</li>",
                    "<li>",
                    .("<b>Justification for Use</b>: Despite the ~10% penalty under ideal normality, Spearman correlation avoids distortion from bivariate outliers, ordinal scales, or monotonic curved relationships where Pearson's r breaks down."),
                    "</li>",
                    "</ul>",
                    "</div>"
                ))
            }

            # Card 2: Design-specific analytical engine & allocation / collinearity
            alloc_note <- ""
            if (ctx$design %in% c("independent", "welch", "independent_np", "survival") && abs(ctx$n_ratio - 1) > 1e-6 && ctx$n_ratio > 0) {
                rel_eff_pct <- (4 * ctx$n_ratio / (1 + ctx$n_ratio)^2) * 100
                alloc_note <- paste0(
                    "<li style='margin-top: 5px;'>",
                    jmvcore::format(
                        .("<b>Unequal Allocation Efficiency (N₂/N₁ = {r})</b>: Balanced 1:1 allocation minimizes total sample size. An unbalanced ratio of {r}:1 lowers statistical allocation efficiency to 4r / (1 + r)² = <b>{eff}%</b>, requiring roughly {infl}% more total participants to achieve the same precision."),
                        r = sprintf("%.2f", ctx$n_ratio),
                        eff = sprintf("%.1f", rel_eff_pct),
                        infl = sprintf("%.1f", (100 / rel_eff_pct - 1) * 100)
                    ),
                    "</li>"
                )
            }

            engine_body <- switch(ctx$design,
                "independent" = .("Uses the <b>exact non-central Student's t-distribution</b> (via <code>pwrss::power.t.student</code>) with pooled variance and df = N₁ + N₂ − 2. Unlike normal Z approximations, the exact non-central t accounts for heavier critical tails in small samples."),
                "welch" = jmvcore::format(
                    .("Uses <b>Welch's unpooled non-central t-test</b> with Welch–Satterthwaite effective degrees of freedom adjusted for variance ratio SD₁² / SD₂² = {vr}. Under heteroscedasticity, variance-matched (Neyman) allocation N₂/N₁ ≈ SD₂/SD₁ can maximize power."),
                    vr = sprintf("%.2f", ctx$var_ratio)
                ),
                "independent_np" = .("Evaluates Mann–Whitney U / Wilcoxon rank-sum power using Guenther's (1981) normal-distribution t-test analogue adjusted by Pitman ARE = 3/π (≈ 0.955) for two independent groups with df ≈ N<sub>1,eff</sub> + N<sub>2,eff</sub> − 2."),
                "paired" = .("Uses the <b>exact non-central one-sample / paired t-distribution</b> on within-pair difference scores with df = N₁ − 1 (d = mean difference / SD of differences, which already incorporates within-pair correlation)."),
                "paired_np" = .("Evaluates Wilcoxon signed-rank power for matched pairs via Guenther's t-test analogue (df = N<sub>eff</sub> − 1) inflated by Pitman ARE factor π/3 (≈ +4.7%) to account for rank transformation of difference scores."),
                "one.sample" = .("Uses the <b>exact non-central one-sample t-distribution</b> with df = N₁ − 1 for comparing a sample mean against a fixed target value."),
                "one.sample_np" = .("Evaluates single-sample Wilcoxon signed-rank power via Guenther's t-test analogue (df = N<sub>eff</sub> − 1) inflated by Pitman ARE factor π/3 (≈ +4.7%)."),
                "onecor" = .("Uses <b>Fisher's Z variance-stabilizing transformation</b> (Z = ½ ln[(1 + r)/(1 − r)], SE = 1/√(N − 3)) via <code>pwrss::power.z.onecor</code>, which corrects skewness of Pearson's r sampling distribution when ρ ≠ 0."),
                "onecor_np" = .("Uses <b>Fisher's Z-transformation</b> with variance SE = 1/√(N<sub>eff</sub> − 3) where N<sub>eff</sub> = round(0.912 × N), combining Fisher stabilization with Spearman's bivariate rank ARE = 9/π²."),
                "linear" = {
                    f2_lin <- if (ctx$res_es > 0 && ctx$res_es < 1) sprintf("%.3f", ctx$res_es / (1 - ctx$res_es)) else "NA"
                    jmvcore::format(
                        .("Uses the <b>exact non-central F-distribution</b> (<code>pwrss::power.f.regression</code>) with df₁ = k<sub>tested</sub> = {kt}, df₂ = N − k<sub>total</sub> − 1 (k<sub>total</sub> = {ktot}), transforming ΔR² = {r2} into Cohen's f² = ΔR²/(1 − ΔR²) = {f2} and non-centrality λ = f² × N."),
                        kt = ctx$k_tested, ktot = ctx$k_total, r2 = sprintf("%.3f", ctx$res_es), f2 = f2_lin
                    )
                },
                "logistic" = {
                    vif <- 1 / (1 - min(0.9899, ctx$r2_predictor))
                    base_msg <- jmvcore::format(
                        .("Uses <b>Demidenko's (2007) variance-corrected Wald Z-test</b> (<code>pwrss::power.z.logistic</code>, method = 'demidenko(vc)') assuming a standardized normal predictor X ~ N(0,1), baseline event probability p₀ = {p0}, and covariate collinearity R²<sub>X</sub> = {r2x}."),
                        p0 = sprintf("%.3f", ctx$base_prob), r2x = sprintf("%.2f", ctx$r2_predictor)
                    )
                    vif_msg <- if (ctx$r2_predictor > 0) {
                        jmvcore::format(
                            .("Multicollinearity inflates variance by Variance Inflation Factor <b>VIF = 1/(1 − R²<sub>X</sub>) = {vif}</b> (+{pct}% sample size required vs an uncorrelated predictor)."),
                            vif = sprintf("%.2f", vif), pct = sprintf("%.1f", (vif - 1) * 100)
                        )
                    } else {
                        .("Note that logistic power is highest around p₀ = 0.50 and drops sharply for rare outcomes because Fisher information scales with p₀(1 − p₀).")
                    }
                    paste0(base_msg, " ", vif_msg)
                },
                "chisq" = jmvcore::format(
                    .("Uses the <b>non-central χ² distribution</b> (<code>pwrss::power.chisq.gof</code>) with non-centrality λ = N × w² and df = {df}. For 2 × 2 independence tables (df = 1), Cohen's w equals the φ correlation coefficient. Valid asymptotic χ² power assumes expected cell frequencies ≥ 5."),
                    df = ctx$df_chisq
                ),
                "anova" = {
                    f2_aov <- if (ctx$res_es > 0 && ctx$res_es < 1) sprintf("%.3f", ctx$res_es / (1 - ctx$res_es)) else "NA"
                    jmvcore::format(
                        .("Uses the <b>exact non-central F-distribution</b> (<code>pwrss::power.f.ancova</code>) across g = {g} groups and k<sub>cov</sub> = {kc} covariates with df₁ = g − 1 = {df1}, df₂ = N − g − k<sub>cov</sub>, transforming η² = {eta} into f² = η²/(1 − η²) = {f2}. Covariates that explain outcome variance raise η² and power at a small cost of {kc} error degrees of freedom."),
                        g = ctx$factor_levels, kc = ctx$k_covariates, df1 = ctx$factor_levels - 1L,
                        eta = sprintf("%.3f", ctx$res_es), f2 = f2_aov
                    )
                },
                "survival" = .("Uses <b>Schoenfeld's (1983) event-driven asymptotic log-rank formula</b>: D = (z<sub>α</sub> + z<sub>β</sub>)² / [p₁p₂ (ln HR)²], where p₁ = 1/(1 + r) and p₂ = r/(1 + r). Assumes proportional hazards across follow-up and non-informative censoring; accrual sample size follows N<sub>total</sub> ≈ ⌈D / P<sub>event</sub>⌉.")
            )

            cards <- c(cards, paste0(
                "<div style='", private$.pwrCardStyle(3), "'>",
                "<div style='font-weight: 700; margin-bottom: 6px;'>", .("Statistical Engine & Parameter Assumptions"), "</div>",
                "<ul style='margin: 4px 0 0 18px; padding: 0;'>",
                "<li>", engine_body, "</li>",
                alloc_note,
                "</ul>",
                "</div>"
            ))

            # Card 3: Hypothesis Margin / CRT Design Effect when active
            extra_items <- character(0)
            if (ctx$alt %in% c("equivalent", "non-inferior", "superior") && !(ctx$design %in% c("linear", "chisq", "anova"))) {
                m_str <- sprintf("%.3f", ctx$margin)
                hyp_msg <- switch(ctx$alt,
                    "equivalent" = jmvcore::format(.("<b>TOST Equivalence Hypotheses</b>: H₀: |d| ≥ δ vs H₁: −δ &lt; d &lt; +δ (δ = {m}). Two simultaneous one-sided tests each run at significance α, matching a (1 − 2α) confidence interval contained inside (−δ, +δ) (Lakens, 2017). Sample size grows sharply as |d| approaches δ."), m = m_str),
                    "non-inferior" = jmvcore::format(.("<b>Non-inferiority Hypothesis</b>: H₀: d ≤ −δ vs H₁: d &gt; −δ (margin δ = {m}), ruling out harm worse than −δ while permitting slight numeric differences."), m = m_str),
                    "superior" = jmvcore::format(.("<b>Clinical Superiority Hypothesis</b>: H₀: d ≤ δ vs H₁: d &gt; δ (margin δ = {m}), requiring the intervention to beat the comparator by more than minimal margin δ."), m = m_str)
                )
                extra_items <- c(extra_items, paste0("<li style='margin-bottom: 5px;'>", hyp_msg, "</li>"))
            }
            if (ctx$crt) {
                de_val <- 1 + (ctx$cluster_size - 1) * ctx$icc
                extra_items <- c(extra_items, paste0(
                    "<li>",
                    jmvcore::format(
                        .("<b>Cluster Design Effect (Donner & Klar, 2000)</b>: DE = 1 + (m − 1) × ICC = 1 + ({m} − 1) × {icc} = <b>{de}</b> (+{pct}% sample-size multiplier). Observations within the same cluster correlate (ICC &gt; 0), reducing effective independent information. Increasing the number of clusters (k) improves power far more effectively than expanding cluster size (m), whose benefit plateaus once m·ICC ≫ 1."),
                        m = ctx$cluster_size, icc = sprintf("%.3f", ctx$icc), de = sprintf("%.2f", de_val), pct = sprintf("%.1f", (de_val - 1) * 100)
                    ),
                    "</li>"
                ))
            }
            if (length(extra_items) > 0L) {
                cards <- c(cards, paste0(
                    "<div style='", private$.pwrCardStyle(3), "'>",
                    "<div style='font-weight: 700; margin-bottom: 6px;'>", .("Hypothesis Margin & Clustering Adjustments"), "</div>",
                    "<ul style='margin: 4px 0 0 18px; padding: 0;'>",
                    paste(extra_items, collapse = ""),
                    "</ul>",
                    "</div>"
                ))
            }

            paste0("<div style='font-family: system-ui, -apple-system, sans-serif;'>", paste(cards, collapse = ""), "</div>")
        },
        
        .plot = function(image, ggtheme, theme, ...) {
            if (!requireNamespace("pwrss", quietly = TRUE)) return(FALSE)
            if (!self$options$plot_err) return(FALSE)
            
            calc      <- self$options$calc
            design    <- private$.normalizeDesign(self$options$design)
            es        <- self$options$es
            power     <- self$options$power
            n_g1      <- self$options$n
            alt       <- self$options$alt
            alpha     <- as.numeric(self$options$alpha)
            n_ratio   <- self$options$n_ratio
            var_ratio <- self$options$var_ratio
            margin    <- self$options$margin

            is_cor       <- design %in% c("onecor", "onecor_np")
            is_spearman  <- design == "onecor_np"
            are_spearman <- 0.912
            
            built_args <- private$.buildArgs(calc, design, es, power, n_g1, alt, alpha, n_ratio, var_ratio, include_n_es_power = TRUE)
            args_list <- built_args$args_list
            func_to_call <- built_args$func_to_call
            es_arg <- built_args$es_arg
            n_arg <- built_args$n_arg
            n_mult <- built_args$n_mult

            if (design == "survival") {
                # Survival / Log-Rank calculation (Schoenfeld formula)
                if (alt %in% c("two.sided", "equivalent")) {
                    z_crit <- qnorm(1 - alpha / 2)
                } else {
                    z_crit <- qnorm(1 - alpha)
                }
                
                p1_alloc <- 1 / (1 + n_ratio)
                p2_alloc <- n_ratio / (1 + n_ratio)
                p1_p2 <- p1_alloc * p2_alloc
                
                if (calc == "n") {
                    z_beta <- qnorm(power)
                    if (abs(log(es)) < 1e-4) {
                        res <- try(stop("Hazard Ratio cannot be 1 when calculating sample size/events."), silent = TRUE)
                    } else {
                        d_events <- (z_crit + z_beta)^2 / (p1_p2 * (log(es))^2)
                        res_n1 <- ceiling(d_events)
                        res_n2 <- NA
                        res_pw <- power
                        res_es <- es
                        
                        res <- list(
                            n = res_n1,
                            power = res_pw,
                            parms = list(
                                alpha = alpha,
                                alternative = alt,
                                es = res_es
                            )
                        )
                        class(res) <- "pwrss"
                    }
                } else if (calc == "power") {
                    d_events <- n_g1
                    z_beta <- sqrt(d_events * p1_p2) * abs(log(es)) - z_crit
                    res_pw <- pnorm(z_beta)
                    res_n1 <- n_g1
                    res_n2 <- NA
                    res_es <- es
                    
                    res <- list(
                        n = res_n1,
                        power = res_pw,
                        parms = list(
                            alpha = alpha,
                            alternative = alt,
                            es = res_es
                        )
                    )
                    class(res) <- "pwrss"
                } else if (calc == "es") {
                    d_events <- n_g1
                    z_beta <- qnorm(power)
                    log_hr <- - (z_crit + z_beta) / sqrt(d_events * p1_p2)
                    res_es <- exp(log_hr)
                    res_n1 <- n_g1
                    res_n2 <- NA
                    res_pw <- power
                    
                    res <- list(
                        n = res_n1,
                        power = res_pw,
                        parms = list(
                            alpha = alpha,
                            alternative = alt,
                            es = res_es
                        )
                    )
                    class(res) <- "pwrss"
                }
            } else if (calc == "es") {
                get_pwr <- function(d_val) {
                    tmp_args <- args_list
                    tmp_args[[es_arg]] <- d_val
                    tmp_args$power <- NULL
                    tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                    if (inherits(tmp, "try-error")) return(-0.99)
                    return(tmp$power - power)
                }
                
                if (es_arg %in% c("rho", "r.squared.change", "eta.squared", "w", "prob", "p1", "prob1")) {
                    interval <- c(1e-4, 0.99)
                } else if (es_arg == "odds.ratio") {
                    interval <- c(1.0001, 10)
                } else {
                    interval <- c(1e-4, 5)
                }
                
                opt <- try(uniroot(get_pwr, interval = interval, extendInt = "yes"), silent = TRUE)
                if (inherits(opt, "try-error")) return(FALSE)
                
                args_list[[es_arg]] <- opt$root
                args_list$power <- NULL
                res <- try(do.call(func_to_call, args_list), silent = TRUE)
                
            } else if (calc == "n") {
                res <- try(do.call(func_to_call, args_list), silent = TRUE)
                if (inherits(res, "try-error")) {
                    get_n <- function(n_val) {
                        tmp_args <- args_list
                        if (n_arg == "n2") {
                            tmp_args$n2 <- max(2, round(n_val * n_mult))
                        } else if (is_cor) {
                            eff_n <- if (is_spearman) max(4, round(n_val * are_spearman)) else max(4, round(n_val))
                            tmp_args$n <- eff_n
                        } else {
                            tmp_args[[n_arg]] <- max(4, round(n_val))
                        }
                        tmp_args$power <- NULL
                        tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                        if (inherits(tmp, "try-error")) return(-0.99)
                        return(tmp$power - power)
                    }
                    opt <- try(uniroot(get_n, interval = c(4, 5000), extendInt = "yes"), silent = TRUE)
                    if (inherits(opt, "try-error")) return(FALSE)
                    
                    if (n_arg == "n2") {
                        args_list$n2 <- max(2, round(opt$root * n_mult))
                    } else if (is_cor) {
                        calc_n <- max(4, round(opt$root))
                        args_list$n <- if (is_spearman) max(4, round(calc_n * are_spearman)) else calc_n
                    } else {
                        args_list[[n_arg]] <- max(4, round(opt$root))
                    }
                    args_list$power <- NULL
                    res <- try(do.call(func_to_call, args_list), silent = TRUE)
                } else {
                    if (is_spearman) res$n <- ceiling(res$n / are_spearman)
                }
            } else {
                res <- try(do.call(func_to_call, args_list), silent = TRUE)
            }

            if (!inherits(res, "try-error")) {
                if (design == "survival") {
                    p1_alloc <- 1 / (1 + n_ratio)
                    p2_alloc <- n_ratio / (1 + n_ratio)
                    p1_p2 <- p1_alloc * p2_alloc
                    
                    pwrss::power.z.test(
                        mean        = log(res$parms$es) * sqrt(res$n * p1_p2),
                        sd          = 1,
                        null.mean   = 0,
                        null.sd     = 1,
                        alpha       = res$parms$alpha,
                        alternative = ifelse(res$parms$alternative %in% c("two.sided", "equivalent"), "two.sided", "one.sided"),
                        plot        = TRUE,
                        verbose     = FALSE
                    )
                } else if (!is.null(res$df1) && !is.null(res$df2)) {
                    pwrss::power.f.test(
                        ncp         = res$ncp,
                        null.ncp    = if (!is.null(res$null.ncp)) res$null.ncp else 0,
                        df1         = res$df1,
                        df2         = res$df2,
                        alpha       = res$parms$alpha,
                        plot        = TRUE,
                        verbose     = FALSE
                    )
                } else if (!is.null(res$df) && res$test == "Chi-square Test") {
                    pwrss::power.chisq.test(
                        ncp         = res$ncp,
                        null.ncp    = if (!is.null(res$null.ncp)) res$null.ncp else 0,
                        df          = res$df,
                        alpha       = res$parms$alpha,
                        plot        = TRUE,
                        verbose     = FALSE
                    )
                } else if (!is.null(res$df)) {
                    pwrss::power.t.test(
                        ncp         = res$ncp,
                        null.ncp    = if (!is.null(res$null.ncp)) res$null.ncp else 0,
                        df          = res$df,
                        alpha       = res$parms$alpha,
                        alternative = res$parms$alternative,
                        plot        = TRUE,
                        verbose     = FALSE
                    )
                } else {
                    pwrss::power.z.test(
                        mean        = res$mean,
                        sd          = res$sd,
                        null.mean   = res$null.mean,
                        null.sd     = res$null.sd,
                        alpha       = res$parms$alpha,
                        alternative = res$parms$alternative,
                        plot        = TRUE,
                        verbose     = FALSE
                    )
                }
                return(TRUE)
            } else {
                return(FALSE)
            }
        },
        
        .powerCurve = function(image, ggtheme, theme, ...) {
            if (!requireNamespace("pwrss", quietly = TRUE)) return(FALSE)
            if (!requireNamespace("ggplot2", quietly = TRUE)) return(FALSE)
            if (!self$options$power_curve) return(FALSE)
            
            calc      <- self$options$calc
            design    <- private$.normalizeDesign(self$options$design)
            es        <- self$options$es
            power_val <- self$options$power
            n_g1      <- self$options$n
            alt       <- self$options$alt
            alpha     <- as.numeric(self$options$alpha)
            n_ratio   <- self$options$n_ratio
            var_ratio <- self$options$var_ratio
            margin    <- self$options$margin

            is_cor       <- design %in% c("onecor", "onecor_np")
            is_spearman  <- design == "onecor_np"
            are_spearman <- 0.912
            
            built_args <- private$.buildArgs(calc, design, es, power_val, n_g1, alt, alpha, n_ratio, var_ratio, include_n_es_power = FALSE)
            args_list <- built_args$args_list
            func_to_call <- built_args$func_to_call
            es_arg <- built_args$es_arg
            n_arg <- built_args$n_arg
            n_mult <- built_args$n_mult

            # 1. Determine arg_d (minimally interesting ES or HR)
            if (design == "survival") {
                if (calc == "es") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(power_val)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    log_hr <- - (z_crit + z_beta) / sqrt(n_g1 * p1_p2)
                    arg_d <- exp(log_hr)
                } else {
                    arg_d <- es
                }
            } else if (calc == "es") {
                get_pwr <- function(d_val) {
                    tmp_args <- args_list
                    tmp_args[[es_arg]] <- d_val
                    if (n_arg == "n2") {
                        tmp_args$n2 <- max(2, round(n_g1 * n_mult))
                    } else if (is_cor) {
                        tmp_args$n <- if (is_spearman) max(4, round(n_g1 * are_spearman)) else max(4, round(n_g1))
                    } else {
                        tmp_args[[n_arg]] <- max(4, round(n_g1))
                    }
                    tmp_args$power <- NULL
                    tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                    if (inherits(tmp, "try-error")) return(-0.99)
                    return(tmp$power - power_val)
                }
                
                if (es_arg %in% c("rho", "r.squared.change", "eta.squared", "w", "prob", "p1", "prob1")) {
                    interval <- c(1e-4, 0.99)
                } else if (es_arg == "odds.ratio") {
                    interval <- c(1.0001, 10)
                } else {
                    interval <- c(1e-4, 5)
                }
                
                opt <- try(uniroot(get_pwr, interval = interval, extendInt = "yes"), silent = TRUE)
                if (inherits(opt, "try-error")) return(FALSE)
                arg_d <- opt$root
            } else { arg_d <- es }
            
            # 2. Determine target_n1 (effective individual sample size / event count)
            if (design == "survival") {
                target_n1 <- if (calc == "n") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(power_val)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    ceiling((z_crit + z_beta)^2 / (p1_p2 * (log(arg_d))^2))
                } else {
                    n_g1
                }
            } else if (calc == "n") {
                tmp_args <- args_list
                tmp_args[[es_arg]] <- arg_d
                tmp_args$power <- power_val
                if (n_arg == "n2") tmp_args$n2 <- NULL else if (is_cor) tmp_args$n <- NULL else tmp_args[[n_arg]] <- NULL
                res <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                if (inherits(res, "try-error")) {
                    get_n <- function(n_val) {
                        t_args <- args_list
                        t_args[[es_arg]] <- arg_d
                        if (n_arg == "n2") {
                            t_args$n2 <- max(2, round(n_val * n_mult))
                        } else if (is_cor) {
                            t_args$n <- if (is_spearman) max(4, round(n_val * are_spearman)) else max(4, round(n_val))
                        } else {
                            t_args[[n_arg]] <- max(4, round(n_val))
                        }
                        t_args$power <- NULL
                        tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                        if (inherits(tmp, "try-error")) return(-0.99)
                        return(tmp$power - power_val)
                    }
                    opt <- try(uniroot(get_n, interval = c(4, 5000), extendInt = "yes"), silent = TRUE)
                    if (inherits(opt, "try-error")) return(FALSE)
                    target_n1 <- opt$root
                } else {
                    res_n1 <- if (n_arg == "n.total") res$n.total else res$n
                    if (length(res_n1) > 0) res_n1 <- res_n1[1]
                    target_n1 <- if(is_spearman) ceiling(res_n1 / are_spearman) else res_n1
                }
            } else { target_n1 <- n_g1 }
            
            # 3. Determine target_pwr
            if (design == "survival") {
                if (calc == "power") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    z_beta <- sqrt(target_n1 * p1_p2) * abs(log(arg_d)) - z_crit
                    target_pwr <- pnorm(z_beta)
                } else {
                    target_pwr <- power_val
                }
            } else if (calc == "power") {
                tmp_args <- args_list
                tmp_args[[es_arg]] <- arg_d
                if (n_arg == "n2") {
                    tmp_args$n2 <- max(2, round(target_n1 * n_mult))
                } else if (is_cor) {
                    tmp_args$n <- if (is_spearman) max(4, round(target_n1 * are_spearman)) else max(4, round(target_n1))
                } else {
                    tmp_args[[n_arg]] <- max(4, round(target_n1))
                }
                tmp_args$power <- NULL
                res <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                target_pwr <- if (!inherits(res, "try-error")) res$power else NA
            } else { target_pwr <- power_val }
            
            # 4. CRT and Sequence preparation
            crt <- self$options$crt
            cluster_size <- self$options$cluster_size
            icc <- self$options$icc
            de <- 1 + (cluster_size - 1) * icc
            
            if (crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                if (calc == "n") {
                    target_plot_n <- ceiling(target_n1 * de / cluster_size)
                } else {
                    target_plot_n <- target_n1
                }
                x_label <- .("Number of Clusters (k1)")
            } else {
                target_plot_n <- target_n1
                x_label <- if (design == "survival") .("Number of Events") else .("Sample Size (N1)")
            }
            
            n_seq <- seq(if(is_cor) 4 else 2, max(50, ceiling(target_plot_n * 2.5)), length.out = 50)
            pwr_seq <- numeric(length(n_seq))
            
            for (i in seq_along(n_seq)) {
                if (design == "survival") {
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- sqrt(n_seq[i] * p1_p2) * abs(log(arg_d)) - z_crit
                    pwr_seq[i] <- pnorm(z_beta)
                } else {
                    t_args <- args_list
                    t_args[[es_arg]] <- arg_d
                    
                    # Convert cluster count to effective N if CRT
                    if (crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                        eff_n_i <- (n_seq[i] * cluster_size) / de
                    } else {
                        eff_n_i <- n_seq[i]
                    }
                    
                    if (n_arg == "n2") {
                        t_args$n2 <- max(2, round(eff_n_i * n_mult))
                    } else if (is_cor) {
                        t_args$n <- if (is_spearman) max(4, round(eff_n_i * are_spearman)) else max(4, round(eff_n_i))
                    } else {
                        t_args[[n_arg]] <- max(4, round(eff_n_i))
                    }
                    t_args$power <- NULL
                    tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                    pwr_seq[i] <- if (!inherits(tmp, "try-error")) tmp$power else NA
                }
            }
            
            df_plot <- na.omit(data.frame(N = n_seq, Power = pwr_seq))
            if (nrow(df_plot) == 0) return(FALSE)
            
            cols <- private$.getPwrColors(2L, theme)
            p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = N, y = Power)) +
                ggplot2::geom_line(color = cols[1], linewidth = 1.2) +
                ggplot2::geom_point(color = cols[1], size = 2) +
                ggplot2::geom_hline(yintercept = target_pwr, linetype = "dashed", color = cols[2], linewidth = 0.8) +
                ggplot2::geom_vline(xintercept = target_plot_n, linetype = "dashed", color = cols[2], linewidth = 0.8) +
                ggplot2::labs(title = .("Power Curve"), x = x_label, y = .("Power")) +
                ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
                private$.getPwrGGTheme(ggtheme)
            
            print(p)
            return(TRUE)
        },
        
        .powerEsCurve = function(image, ggtheme, theme, ...) {
            if (!requireNamespace("pwrss", quietly = TRUE)) return(FALSE)
            if (!requireNamespace("ggplot2", quietly = TRUE)) return(FALSE)
            if (!self$options$power_es_curve) return(FALSE)
            
            calc      <- self$options$calc
            design    <- private$.normalizeDesign(self$options$design)
            es        <- self$options$es
            power_val <- self$options$power
            n_g1      <- self$options$n
            alt       <- self$options$alt
            alpha     <- as.numeric(self$options$alpha)
            n_ratio   <- self$options$n_ratio
            var_ratio <- self$options$var_ratio
            margin    <- self$options$margin

            is_cor       <- design %in% c("onecor", "onecor_np")
            is_spearman  <- design == "onecor_np"
            are_spearman <- 0.912
            
            built_args <- private$.buildArgs(calc, design, es, power_val, n_g1, alt, alpha, n_ratio, var_ratio, include_n_es_power = FALSE)
            args_list <- built_args$args_list
            func_to_call <- built_args$func_to_call
            es_arg <- built_args$es_arg
            n_arg <- built_args$n_arg
            n_mult <- built_args$n_mult

            # 1. Determine arg_d (minimally interesting ES or HR)
            if (design == "survival") {
                if (calc == "es") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(power_val)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    log_hr <- - (z_crit + z_beta) / sqrt(n_g1 * p1_p2)
                    arg_d <- exp(log_hr)
                } else {
                    arg_d <- es
                }
            } else if (calc == "es") {
                get_pwr <- function(d_val) {
                    tmp_args <- args_list
                    tmp_args[[es_arg]] <- d_val
                    if (n_arg == "n2") {
                        tmp_args$n2 <- max(2, round(n_g1 * n_mult))
                    } else if (is_cor) {
                        tmp_args$n <- if (is_spearman) max(4, round(n_g1 * are_spearman)) else max(4, round(n_g1))
                    } else {
                        tmp_args[[n_arg]] <- max(4, round(n_g1))
                    }
                    tmp_args$power <- NULL
                    tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                    if (inherits(tmp, "try-error")) return(-0.99)
                    return(tmp$power - power_val)
                }
                
                if (es_arg %in% c("rho", "r.squared.change", "eta.squared", "w", "prob", "p1", "prob1")) {
                    interval <- c(1e-4, 0.99)
                } else if (es_arg == "odds.ratio") {
                    interval <- c(1.0001, 10)
                } else {
                    interval <- c(1e-4, 5)
                }
                
                opt <- try(uniroot(get_pwr, interval = interval, extendInt = "yes"), silent = TRUE)
                if (inherits(opt, "try-error")) return(FALSE)
                arg_d <- opt$root
            } else { arg_d <- es }
            
            # 2. Determine target_n1 (effective individual sample size / event count)
            if (design == "survival") {
                target_n1 <- if (calc == "n") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(power_val)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    ceiling((z_crit + z_beta)^2 / (p1_p2 * (log(arg_d))^2))
                } else {
                    n_g1
                }
            } else if (calc == "n") {
                tmp_args <- args_list
                tmp_args[[es_arg]] <- arg_d
                tmp_args$power <- power_val
                if (n_arg == "n2") tmp_args$n2 <- NULL else if (is_cor) tmp_args$n <- NULL else tmp_args[[n_arg]] <- NULL
                res <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                if (inherits(res, "try-error")) {
                    get_n <- function(n_val) {
                        t_args <- args_list
                        t_args[[es_arg]] <- arg_d
                        if (n_arg == "n2") {
                            t_args$n2 <- max(2, round(n_val * n_mult))
                        } else if (is_cor) {
                            t_args$n <- if (is_spearman) max(4, round(n_val * are_spearman)) else max(4, round(n_val))
                        } else {
                            t_args[[n_arg]] <- max(4, round(n_val))
                        }
                        t_args$power <- NULL
                        tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                        if (inherits(tmp, "try-error")) return(-0.99)
                        return(tmp$power - power_val)
                    }
                    opt <- try(uniroot(get_n, interval = c(4, 5000), extendInt = "yes"), silent = TRUE)
                    if (inherits(opt, "try-error")) return(FALSE)
                    target_n1 <- opt$root
                } else {
                    res_n1 <- if (n_arg == "n.total") res$n.total else res$n
                    if (length(res_n1) > 0) res_n1 <- res_n1[1]
                    target_n1 <- if(is_spearman) ceiling(res_n1 / are_spearman) else res_n1
                }
            } else { target_n1 <- n_g1 }
            
            # 3. Determine target_pwr
            if (design == "survival") {
                if (calc == "power") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    z_beta <- sqrt(target_n1 * p1_p2) * abs(log(arg_d)) - z_crit
                    target_pwr <- pnorm(z_beta)
                } else {
                    target_pwr <- power_val
                }
            } else if (calc == "power") {
                tmp_args <- args_list
                tmp_args[[es_arg]] <- arg_d
                if (n_arg == "n2") {
                    tmp_args$n2 <- max(2, round(target_n1 * n_mult))
                } else if (is_cor) {
                    tmp_args$n <- if (is_spearman) max(4, round(target_n1 * are_spearman)) else max(4, round(target_n1))
                } else {
                    tmp_args[[n_arg]] <- max(4, round(target_n1))
                }
                tmp_args$power <- NULL
                res <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                target_pwr <- if (!inherits(res, "try-error")) res$power else NA
            } else { target_pwr <- power_val }
            
            # 4. CRT Adjustment for sample size
            crt <- self$options$crt
            cluster_size <- self$options$cluster_size
            icc <- self$options$icc
            de <- 1 + (cluster_size - 1) * icc
            
            if (crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                if (calc != "n") {
                    target_eff_n <- (target_n1 * cluster_size) / de
                } else {
                    target_eff_n <- target_n1
                }
            } else {
                target_eff_n <- target_n1
            }
            
            if (es_arg %in% c("rho", "r.squared.change", "eta.squared")) {
                d_seq <- seq(max(0.01, arg_d * 0.2), min(0.99, arg_d * 2.5), length.out = 50)
            } else {
                d_seq <- seq(max(0.01, arg_d * 0.2), arg_d * 2.5, length.out = 50)
            }
            pwr_seq <- numeric(length(d_seq))
            
            for (i in seq_along(d_seq)) {
                if (design == "survival") {
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- sqrt(target_eff_n * p1_p2) * abs(log(d_seq[i])) - z_crit
                    pwr_seq[i] <- pnorm(z_beta)
                } else {
                    t_args <- args_list
                    t_args[[es_arg]] <- d_seq[i]
                    if (n_arg == "n2") {
                        t_args$n2 <- max(2, round(target_eff_n * n_mult))
                    } else if (is_cor) {
                        t_args$n <- if (is_spearman) max(4, round(target_eff_n * are_spearman)) else max(4, round(target_eff_n))
                    } else {
                        t_args[[n_arg]] <- max(4, round(target_eff_n))
                    }
                    t_args$power <- NULL
                    tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                    pwr_seq[i] <- if (!inherits(tmp, "try-error")) tmp$power else NA
                }
            }
            
            df_plot <- na.omit(data.frame(ES = d_seq, Power = pwr_seq))
            if (nrow(df_plot) == 0) return(FALSE)
            
            x_label <- if (design == "survival") .("Hazard Ratio") else .("Effect size")
            cols <- private$.getPwrColors(2L, theme)
            p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = ES, y = Power)) +
                ggplot2::geom_line(color = cols[1], linewidth = 1.2) +
                ggplot2::geom_point(color = cols[1], size = 2) +
                ggplot2::geom_hline(yintercept = target_pwr, linetype = "dashed", color = cols[2], linewidth = 0.8) +
                ggplot2::geom_vline(xintercept = arg_d, linetype = "dashed", color = cols[2], linewidth = 0.8) +
                ggplot2::labs(title = .("Power by Effect Size"), x = x_label, y = .("Power")) +
                ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
                private$.getPwrGGTheme(ggtheme)
            
            print(p)
            return(TRUE)
        },
        
        .nEsCurve = function(image, ggtheme, theme, ...) {
            if (!requireNamespace("pwrss", quietly = TRUE)) return(FALSE)
            if (!requireNamespace("ggplot2", quietly = TRUE)) return(FALSE)
            if (!self$options$n_es_curve) return(FALSE)
            
            calc      <- self$options$calc
            design    <- private$.normalizeDesign(self$options$design)
            es        <- self$options$es
            power_val <- self$options$power
            n_g1      <- self$options$n
            alt       <- self$options$alt
            alpha     <- as.numeric(self$options$alpha)
            n_ratio   <- self$options$n_ratio
            var_ratio <- self$options$var_ratio
            margin    <- self$options$margin

            is_cor       <- design %in% c("onecor", "onecor_np")
            is_spearman  <- design == "onecor_np"
            are_spearman <- 0.912
            
            built_args <- private$.buildArgs(calc, design, es, power_val, n_g1, alt, alpha, n_ratio, var_ratio, include_n_es_power = FALSE)
            args_list <- built_args$args_list
            func_to_call <- built_args$func_to_call
            es_arg <- built_args$es_arg
            n_arg <- built_args$n_arg
            n_mult <- built_args$n_mult

            # 1. Determine arg_d
            if (design == "survival") {
                if (calc == "es") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(power_val)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    log_hr <- - (z_crit + z_beta) / sqrt(n_g1 * p1_p2)
                    arg_d <- exp(log_hr)
                } else {
                    arg_d <- es
                }
            } else if (calc == "es") {
                get_pwr <- function(d_val) {
                    tmp_args <- args_list
                    tmp_args[[es_arg]] <- d_val
                    if (n_arg == "n2") {
                        tmp_args$n2 <- max(2, round(n_g1 * n_mult))
                    } else if (is_cor) {
                        tmp_args$n <- if (is_spearman) max(4, round(n_g1 * are_spearman)) else max(4, round(n_g1))
                    } else {
                        tmp_args[[n_arg]] <- max(4, round(n_g1))
                    }
                    tmp_args$power <- NULL
                    tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                    if (inherits(tmp, "try-error")) return(-0.99)
                    return(tmp$power - power_val)
                }
                
                if (es_arg %in% c("rho", "r.squared.change", "eta.squared", "w", "prob", "p1", "prob1")) {
                    interval <- c(1e-4, 0.99)
                } else if (es_arg == "odds.ratio") {
                    interval <- c(1.0001, 10)
                } else {
                    interval <- c(1e-4, 5)
                }
                
                opt <- try(uniroot(get_pwr, interval = interval, extendInt = "yes"), silent = TRUE)
                if (inherits(opt, "try-error")) return(FALSE)
                arg_d <- opt$root
            } else { arg_d <- es }
            
            # 2. Determine target_pwr
            if (design == "survival") {
                if (calc == "power") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    z_beta <- sqrt(n_g1 * p1_p2) * abs(log(arg_d)) - z_crit
                    target_pwr <- pnorm(z_beta)
                } else {
                    target_pwr <- power_val
                }
            } else if (calc == "power") {
                tmp_args <- args_list
                tmp_args[[es_arg]] <- arg_d
                if (n_arg == "n2") {
                    tmp_args$n2 <- max(2, round(n_g1 * n_mult))
                } else if (is_cor) {
                    tmp_args$n <- if (is_spearman) max(4, round(n_g1 * are_spearman)) else max(4, round(n_g1))
                } else {
                    tmp_args[[n_arg]] <- max(4, round(n_g1))
                }
                tmp_args$power <- NULL
                res <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                target_pwr <- if (!inherits(res, "try-error")) res$power else NA
            } else { target_pwr <- power_val }
            
            # 3. Determine target_n1
            if (design == "survival") {
                target_n1 <- if (calc == "n") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(target_pwr)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    ceiling((z_crit + z_beta)^2 / (p1_p2 * (log(arg_d))^2))
                } else {
                    n_g1
                }
            } else if (calc == "n") {
                tmp_args <- args_list
                tmp_args[[es_arg]] <- arg_d
                tmp_args$power <- target_pwr
                if (n_arg == "n2") tmp_args$n2 <- NULL else if (is_cor) tmp_args$n <- NULL else tmp_args[[n_arg]] <- NULL
                res <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                if (inherits(res, "try-error")) {
                    get_n <- function(n_val) {
                        t_args <- args_list
                        t_args[[es_arg]] <- arg_d
                        if (n_arg == "n2") {
                            t_args$n2 <- max(2, round(n_val * n_mult))
                        } else if (is_cor) {
                            t_args$n <- if (is_spearman) max(4, round(n_val * are_spearman)) else max(4, round(n_val))
                        } else {
                            t_args[[n_arg]] <- max(4, round(n_val))
                        }
                        t_args$power <- NULL
                        tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                        if (inherits(tmp, "try-error")) return(-0.99)
                        return(tmp$power - target_pwr)
                    }
                    opt <- try(uniroot(get_n, interval = c(4, 5000), extendInt = "yes"), silent = TRUE)
                    if (inherits(opt, "try-error")) return(FALSE)
                    target_n1 <- opt$root
                } else {
                    res_n1 <- if (n_arg == "n.total") res$n.total else res$n
                    if (length(res_n1) > 0) res_n1 <- res_n1[1]
                    target_n1 <- if(is_spearman) ceiling(res_n1 / are_spearman) else res_n1
                }
            } else { target_n1 <- n_g1 }

            # 4. CRT and Sequence preparation
            crt <- self$options$crt
            cluster_size <- self$options$cluster_size
            icc <- self$options$icc
            de <- 1 + (cluster_size - 1) * icc
            
            if (crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                if (calc == "n") {
                    target_plot_n <- ceiling(target_n1 * de / cluster_size)
                } else {
                    target_plot_n <- target_n1
                }
                y_label <- .("Number of Clusters (k1)")
            } else {
                target_plot_n <- target_n1
                y_label <- if (design == "survival") .("Number of Events") else .("Sample Size (N1)")
            }

            if (es_arg %in% c("rho", "r.squared.change", "eta.squared")) {
                d_seq <- seq(max(0.01, arg_d * 0.2), min(0.99, arg_d * 2.5), length.out = 50)
            } else {
                d_seq <- seq(max(0.01, arg_d * 0.2), arg_d * 2.5, length.out = 50)
            }
            n_seq <- numeric(length(d_seq))
            
            for (i in seq_along(d_seq)) {
                if (design == "survival") {
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(target_pwr)
                    if (abs(log(d_seq[i])) < 1e-4) {
                        n_seq[i] <- NA
                    } else {
                        n_seq[i] <- min(5000, (z_crit + z_beta)^2 / (p1_p2 * (log(d_seq[i]))^2))
                    }
                } else {
                    t_args <- args_list
                    t_args[[es_arg]] <- d_seq[i]
                    t_args$power <- target_pwr
                    if (n_arg == "n2") {
                        t_args$n2 <- NULL
                    } else if (is_cor) {
                        t_args$n <- NULL
                    } else {
                        t_args[[n_arg]] <- NULL
                    }
                    tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                    
                    if (!inherits(tmp, "try-error")) {
                        res_n1 <- if (n_arg == "n.total") tmp$n.total else tmp$n
                        if (length(res_n1) > 0) res_n1 <- res_n1[1]
                        eff_n <- if (is_spearman) ceiling(res_n1 / are_spearman) else res_n1
                        
                        if (crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                            n_seq[i] <- ceiling(eff_n * de / cluster_size)
                        } else {
                            n_seq[i] <- eff_n
                        }
                    } else {
                        get_n_loop <- function(n_val) {
                            tt_args <- args_list
                            tt_args[[es_arg]] <- d_seq[i]
                            
                            # Convert search value if CRT
                            if (crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                                eff_search_n <- (n_val * cluster_size) / de
                            } else {
                                eff_search_n <- n_val
                            }
                            
                            if (n_arg == "n2") {
                                tt_args$n2 <- max(2, round(eff_search_n * n_mult))
                            } else if (is_cor) {
                                tt_args$n <- if (is_spearman) max(4, round(eff_search_n * are_spearman)) else max(4, round(eff_search_n))
                            } else {
                                tt_args[[n_arg]] <- max(4, round(eff_search_n))
                            }
                            tt_args$power <- NULL
                            tmp2 <- try(do.call(func_to_call, tt_args), silent = TRUE)
                            if (inherits(tmp2, "try-error")) return(-0.99)
                            return(tmp2$power - target_pwr)
                        }
                        
                        opt <- try(uniroot(get_n_loop, interval = c(4, 5000), extendInt = "yes"), silent = TRUE)
                        n_seq[i] <- if (!inherits(opt, "try-error")) opt$root else NA
                    }
                }
            }
            
            df_plot <- na.omit(data.frame(ES = d_seq, N = n_seq))
            if (nrow(df_plot) == 0) return(FALSE)
            
            x_label <- if (design == "survival") .("Hazard Ratio") else .("Effect size")
            cols <- private$.getPwrColors(2L, theme)
            p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = ES, y = N)) +
                ggplot2::geom_line(color = cols[1], linewidth = 1.2) +
                ggplot2::geom_point(color = cols[1], size = 2) +
                ggplot2::geom_hline(yintercept = target_plot_n, linetype = "dashed", color = cols[2], linewidth = 0.8) +
                ggplot2::geom_vline(xintercept = arg_d, linetype = "dashed", color = cols[2], linewidth = 0.8) +
                ggplot2::labs(title = .("N by Effect Size"), x = x_label, y = y_label) +
                private$.getPwrGGTheme(ggtheme)
            
            print(p)
            return(TRUE)
        },
        .powerEsAlphaCurve = function(image, ggtheme, theme, ...) {
            if (!requireNamespace("pwrss", quietly = TRUE)) return(FALSE)
            if (!requireNamespace("ggplot2", quietly = TRUE)) return(FALSE)
            if (!self$options$power_es_alpha_curve) return(FALSE)
            
            calc      <- self$options$calc
            design    <- private$.normalizeDesign(self$options$design)
            es        <- self$options$es
            power_val <- self$options$power
            n_g1      <- self$options$n
            alt       <- self$options$alt
            alpha     <- as.numeric(self$options$alpha)
            n_ratio   <- self$options$n_ratio
            var_ratio <- self$options$var_ratio
            margin    <- self$options$margin

            is_cor       <- design %in% c("onecor", "onecor_np")
            is_spearman  <- design == "onecor_np"
            are_spearman <- 0.912
            
            # 1. Get arg_d (minimally interesting effect size)
            if (design == "survival") {
                arg_d <- es
                target_n1 <- if (calc == "n") {
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - alpha / 2) else z_crit <- qnorm(1 - alpha)
                    z_beta <- qnorm(power_val)
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    ceiling((z_crit + z_beta)^2 / (p1_p2 * (log(es))^2))
                } else {
                    n_g1
                }
            } else {
                built_args <- private$.buildArgs(calc, design, es, power_val, n_g1, alt, alpha, n_ratio, var_ratio, include_n_es_power = FALSE)
                args_list <- built_args$args_list
                func_to_call <- built_args$func_to_call
                es_arg <- built_args$es_arg
                n_arg <- built_args$n_arg
                n_mult <- built_args$n_mult

                if (calc == "es") {
                    get_pwr <- function(d_val) {
                        tmp_args <- args_list
                        tmp_args[[es_arg]] <- d_val
                        if (n_arg == "n2") {
                            tmp_args$n2 <- max(2, round(n_g1 * n_mult))
                        } else if (is_cor) {
                            tmp_args$n <- if (is_spearman) max(4, round(n_g1 * are_spearman)) else max(4, round(n_g1))
                        } else {
                            tmp_args[[n_arg]] <- max(4, round(n_g1))
                        }
                        tmp_args$power <- NULL
                        tmp <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                        if (inherits(tmp, "try-error")) return(-0.99)
                        return(tmp$power - power_val)
                    }
                    
                    if (es_arg %in% c("rho", "r.squared.change", "eta.squared", "w", "prob", "p1", "prob1")) {
                        interval <- c(1e-4, 0.99)
                    } else if (es_arg == "odds.ratio") {
                        interval <- c(1.0001, 10)
                    } else {
                        interval <- c(1e-4, 5)
                    }
                    
                    opt <- try(uniroot(get_pwr, interval = interval, extendInt = "yes"), silent = TRUE)
                    if (inherits(opt, "try-error")) return(FALSE)
                    arg_d <- opt$root
                } else { arg_d <- es }
                
                if (calc == "n") {
                    tmp_args <- args_list
                    tmp_args[[es_arg]] <- arg_d
                    tmp_args$power <- power_val
                    if (n_arg == "n2") tmp_args$n2 <- NULL else if (is_cor) tmp_args$n <- NULL else tmp_args[[n_arg]] <- NULL
                    res <- try(do.call(func_to_call, tmp_args), silent = TRUE)
                    if (inherits(res, "try-error")) {
                        get_n <- function(n_val) {
                            t_args <- args_list
                            t_args[[es_arg]] <- arg_d
                            if (n_arg == "n2") {
                                t_args$n2 <- max(2, round(n_val * n_mult))
                            } else if (is_cor) {
                                t_args$n <- if (is_spearman) max(4, round(n_val * are_spearman)) else max(4, round(n_val))
                            } else {
                                t_args[[n_arg]] <- max(4, round(n_val))
                            }
                            t_args$power <- NULL
                            tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                            if (inherits(tmp, "try-error")) return(-0.99)
                            return(tmp$power - power_val)
                        }
                        opt <- try(uniroot(get_n, interval = c(4, 5000), extendInt = "yes"), silent = TRUE)
                        if (inherits(opt, "try-error")) return(FALSE)
                        target_n1 <- opt$root
                    } else {
                        res_n1 <- if (n_arg == "n.total") res$n.total else res$n
                        if (length(res_n1) > 0) res_n1 <- res_n1[1]
                        target_n1 <- if(is_spearman) ceiling(res_n1 / are_spearman) else res_n1
                    }
                } else { target_n1 <- n_g1 }
            }

            # 2. Define sequence of effect sizes
            if (design == "survival") {
                d_seq <- seq(max(0.01, arg_d * 0.2), arg_d * 2.5, length.out = 50)
            } else if (es_arg %in% c("rho", "r.squared.change", "eta.squared")) {
                d_seq <- seq(max(0.01, arg_d * 0.2), min(0.99, arg_d * 2.5), length.out = 50)
            } else {
                d_seq <- seq(max(0.01, arg_d * 0.2), arg_d * 2.5, length.out = 50)
            }

            # 3. Calculate power for alpha = 0.05, 0.01, 0.005
            alphas_to_test <- c(0.05, 0.01, 0.005)
            plot_list <- list()

            for (a in alphas_to_test) {
                pwr_seq <- numeric(length(d_seq))
                
                if (design == "survival") {
                    p1_p2 <- (n_ratio) / (1 + n_ratio)^2
                    if (alt %in% c("two.sided", "equivalent")) z_crit <- qnorm(1 - a / 2) else z_crit <- qnorm(1 - a)
                    for (i in seq_along(d_seq)) {
                        z_beta <- sqrt(target_n1 * p1_p2) * abs(log(d_seq[i])) - z_crit
                        pwr_seq[i] <- pnorm(z_beta)
                    }
                } else {
                    built_args_a <- private$.buildArgs(calc, design, es, power_val, target_n1, alt, a, n_ratio, var_ratio, include_n_es_power = FALSE)
                    t_args <- built_args_a$args_list
                    func_to_call <- built_args_a$func_to_call
                    es_arg <- built_args_a$es_arg
                    n_arg <- built_args_a$n_arg
                    n_mult <- built_args_a$n_mult

                    for (i in seq_along(d_seq)) {
                        t_args[[es_arg]] <- d_seq[i]
                        if (n_arg == "n2") {
                            t_args$n2 <- max(2, round(target_n1 * n_mult))
                        } else if (is_cor) {
                            t_args$n <- if (is_spearman) max(4, round(target_n1 * are_spearman)) else max(4, round(target_n1))
                        } else {
                            t_args[[n_arg]] <- max(4, round(target_n1))
                        }
                        t_args$power <- NULL
                        tmp <- try(do.call(func_to_call, t_args), silent = TRUE)
                        pwr_seq[i] <- if (!inherits(tmp, "try-error")) tmp$power else NA
                    }
                }
                
                a_label <- if (abs(a - 0.05) < 1e-4) "0.05" else if (abs(a - 0.01) < 1e-4) "0.01" else "0.005"
                plot_list[[a_label]] <- data.frame(ES = d_seq, Power = pwr_seq, Alpha = a_label)
            }

            df_plot <- do.call(rbind, plot_list)
            df_plot <- na.omit(df_plot)
            df_plot$Alpha <- factor(df_plot$Alpha, levels = c("0.05", "0.01", "0.005"))
            if (nrow(df_plot) == 0) return(FALSE)
            
            x_label <- if (design == "survival") .("Hazard Ratio") else .("Effect size")
            
            p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = ES, y = Power, color = Alpha)) +
                ggplot2::geom_line(linewidth = 1.2) +
                ggplot2::labs(title = .("Power by Effect Size and Alpha"), x = x_label, y = .("Power")) +
                ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
                (if (is.null(ggtheme)) private$.getPwrGGTheme(ggtheme) else ggtheme) +
                ggplot2::theme(legend.position = "bottom")
            
            print(p)
            return(TRUE)
        },
        
        .buildArgs = function(calc, design, es, power, n_g1, alt, alpha, n_ratio, var_ratio, include_n_es_power = TRUE) {
            design       <- private$.normalizeDesign(design)
            is_cor       <- design %in% c("onecor", "onecor_np")
            is_spearman  <- design == "onecor_np"
            are_spearman <- 0.912
            
            # Map alternative hypotheses for pwrss package
            pwrss_alt <- switch(alt,
                two.sided = "two.sided",
                one.sided = "one.sided",
                equivalent = "two.one.sided",
                `non-inferior` = "one.sided",
                superior = "one.sided"
            )
            
            # CRT Adjustment for sample size
            if (self$options$crt && design %in% c("independent", "welch", "independent_np", "paired_np", "one.sample_np", "paired", "one.sample")) {
                de <- 1 + (self$options$cluster_size - 1) * self$options$icc
                if (calc != "n") {
                    n_g1 <- (n_g1 * self$options$cluster_size) / de
                }
            }
            
            arg_d     <- if (calc == "es") NULL else es
            arg_power <- if (calc == "power") NULL else power
            
            es_arg <- "d"
            n_arg  <- "n2"
            
            args_list <- list(
                alpha       = alpha,
                alternative = pwrss_alt,
                verbose     = FALSE
            )
            
            if (include_n_es_power) {
                args_list$power <- arg_power
            }
            
            if (design == "survival") {
                func_to_call <- NULL
                es_arg <- "es"
                n_arg <- "n"
                n_mult <- 1
                args_list <- list()
            } else if (is_cor) {
                n_mult <- 1
                if (include_n_es_power) args_list$rho <- arg_d
                args_list$null.rho <- 0
                func_to_call <- pwrss::power.z.onecor
                es_arg <- "rho"
                n_arg  <- "n"
                if (include_n_es_power) {
                    eff_n <- if (is_spearman) max(4, round(n_g1 * are_spearman)) else max(4, n_g1)
                    args_list$n <- if (calc == "n") NULL else eff_n
                }
            } else if (design == "linear") {
                n_mult <- 1
                if (include_n_es_power) args_list$r.squared.change <- arg_d
                args_list$k.total  <- self$options$k_total
                args_list$k.tested <- self$options$k_tested
                func_to_call <- pwrss::power.f.regression
                es_arg <- "r.squared.change"
                n_arg  <- "n"
                if (include_n_es_power) {
                    args_list$n <- if (calc == "n") NULL else max(4, n_g1)
                }
            } else if (design == "logistic") {
                n_mult <- 1
                if (include_n_es_power) args_list$odds.ratio <- arg_d
                args_list$base.prob           <- self$options$base_prob
                args_list$r.squared.predictor <- self$options$r2_predictor
                func_to_call <- pwrss::power.z.logistic
                es_arg <- "odds.ratio"
                n_arg  <- "n"
                if (include_n_es_power) {
                    args_list$n <- if (calc == "n") NULL else max(4, n_g1)
                }
            } else if (design == "chisq") {
                n_mult <- 1
                if (include_n_es_power) args_list$w <- arg_d
                args_list$df      <- self$options$df_chisq
                func_to_call <- pwrss::power.chisq.gof
                es_arg <- "w"
                n_arg  <- "n"
                if (include_n_es_power) {
                    args_list$n <- if (calc == "n") NULL else max(4, n_g1)
                }
            } else if (design == "anova") {
                n_mult <- 1
                if (include_n_es_power) args_list$eta.squared <- arg_d
                args_list$factor.levels <- self$options$factor_levels
                args_list$k.covariates  <- self$options$k_covariates
                func_to_call <- pwrss::power.f.ancova
                es_arg <- "eta.squared"
                n_arg  <- "n.total"
                if (include_n_es_power) {
                    args_list$n.total <- if (calc == "n") NULL else max(4, n_g1)
                }
            } else {
                if (include_n_es_power) args_list$d <- arg_d
                if (alt == "equivalent") {
                    args_list$margin <- self$options$margin
                } else if (alt == "non-inferior") {
                    args_list$margin <- -self$options$margin
                } else if (alt == "superior") {
                    args_list$margin <- self$options$margin
                } else {
                    args_list$margin <- 0
                }
                
                if (design == "independent") {
                    n_mult <- if (n_ratio > 0) n_ratio else 1
                    if (include_n_es_power) args_list$n2 <- if (calc == "n") NULL else max(2, round(n_g1 * n_mult))
                    args_list$n.ratio <- if (n_ratio > 0) 1 / n_ratio else 1
                    args_list$design <- "independent"
                    func_to_call <- pwrss::power.t.student
                } else if (design == "welch") {
                    n_mult <- if (n_ratio > 0) n_ratio else 1
                    if (include_n_es_power) args_list$n2 <- if (calc == "n") NULL else max(2, round(n_g1 * n_mult))
                    args_list$n.ratio <- if (n_ratio > 0) 1 / n_ratio else 1
                    args_list$var.ratio <- var_ratio
                    func_to_call <- pwrss::power.t.welch
                } else if (design == "independent_np") {
                    n_mult <- if (n_ratio > 0) n_ratio else 1
                    if (include_n_es_power) args_list$n2 <- if (calc == "n") NULL else max(2, round(n_g1 * n_mult))
                    args_list$n.ratio <- if (n_ratio > 0) 1 / n_ratio else 1
                    args_list$design <- "independent"
                    func_to_call <- pwrss::power.np.wilcoxon
                } else if (design == "paired_np") {
                    n_mult <- 1
                    if (include_n_es_power) args_list$n2 <- if (calc == "n") NULL else max(2, n_g1)
                    args_list$n.ratio <- 1
                    args_list$design <- "paired"
                    func_to_call <- pwrss::power.np.wilcoxon
                } else if (design == "one.sample_np") {
                    n_mult <- 1
                    if (include_n_es_power) args_list$n2 <- if (calc == "n") NULL else max(2, n_g1)
                    args_list$n.ratio <- 1
                    args_list$design <- "one.sample"
                    func_to_call <- pwrss::power.np.wilcoxon
                } else {
                    n_mult <- 1
                    if (include_n_es_power) args_list$n2 <- if (calc == "n") NULL else max(2, n_g1)
                    args_list$n.ratio <- 1
                    args_list$design <- design
                    func_to_call <- pwrss::power.t.student
                }
            }
            
            if (design %in% c("linear", "chisq", "anova")) {
                args_list$alternative <- NULL
            }
            
            return(list(
                args_list    = args_list,
                func_to_call = func_to_call,
                es_arg       = es_arg,
                n_arg        = n_arg,
                n_mult       = n_mult
            ))
        }
    )
)
