
# ==============================================================================
# Helper: Shared Restricted Cubic Splines (RCS) Engine & Dose-Response Plotter
# Used across mLR (Logistic Regression) and mSRV (Survival Analysis)
# Implements Harrell (2015) quantile knots and truncated cubic power basis
# ==============================================================================

.rcsParseKnotCount <- function(knots_opt, default = 4L) {
    raw_str <- gsub("^k", "", trimws(as.character(knots_opt)[1L]))
    val <- suppressWarnings(as.integer(raw_str))
    if (length(val) == 1L && !is.na(val) && val %in% c(3L, 4L, 5L)) {
        return(val)
    }
    as.integer(default)
}

.rcsHarrellProbs <- function(n_knots) {
    switch(as.character(n_knots),
        "3" = c(0.10, 0.50, 0.90),
        "4" = c(0.05, 0.35, 0.65, 0.95),
        "5" = c(0.05, 0.275, 0.50, 0.725, 0.95),
        c(0.05, 0.35, 0.65, 0.95)
    )
}

.rcsHarrellKnots <- function(x, n_knots = 4L) {
    n_knots <- .rcsParseKnotCount(n_knots, default = 4L)
    x_fin <- as.numeric(x)
    x_fin <- x_fin[is.finite(x_fin)]
    if (length(x_fin) < 3L || length(unique(x_fin)) < 3L) {
        return(list(
            ok = FALSE,
            knots = numeric(0),
            k_req = n_knots,
            k_eff = 0L,
            reduced = TRUE,
            reason = "insufficient_unique"
        ))
    }

    probs <- .rcsHarrellProbs(n_knots)
    knots <- as.numeric(stats::quantile(x_fin, probs = probs, na.rm = TRUE, names = FALSE))
    reduced <- FALSE

    if (anyDuplicated(knots) > 0L) {
        ux <- sort(unique(x_fin))
        if (length(ux) >= n_knots) {
            knots_u <- as.numeric(stats::quantile(ux, probs = probs, na.rm = TRUE, names = FALSE))
            if (anyDuplicated(knots_u) == 0L) {
                knots <- knots_u
            } else {
                knots <- sort(unique(knots))
            }
        } else {
            knots <- sort(unique(knots))
        }
        if (length(knots) < 3L && length(ux) >= 3L) {
            knots <- as.numeric(stats::quantile(ux, probs = .rcsHarrellProbs(3L), na.rm = TRUE, names = FALSE))
            knots <- sort(unique(knots))
        }
        reduced <- (length(knots) < n_knots)
    }

    knots <- sort(unique(knots))
    if (length(knots) < 3L) {
        return(list(
            ok = FALSE,
            knots = numeric(0),
            k_req = n_knots,
            k_eff = 0L,
            reduced = TRUE,
            reason = "insufficient_unique"
        ))
    }

    list(
        ok = TRUE,
        knots = knots,
        k_req = n_knots,
        k_eff = length(knots),
        reduced = (length(knots) < n_knots),
        reason = if (length(knots) < n_knots) "ties_reduced" else NULL
    )
}

.rcsEvalBasis <- function(x, knots) {
    x_num <- as.numeric(x)
    k <- length(knots)
    if (k < 3L) {
        stop("Restricted cubic splines require at least 3 distinct knots.")
    }
    t1 <- knots[1L]
    tk_1 <- knots[k - 1L]
    tk <- knots[k]
    denom <- (tk - t1)^2
    denom_end <- tk - tk_1
    if (!is.finite(denom) || denom <= 0 || !is.finite(denom_end) || denom_end <= 0) {
        stop("Spline knot positions must be strictly increasing.")
    }

    p3 <- function(v) pmax(v, 0)^3
    mat <- matrix(NA_real_, nrow = length(x_num), ncol = k - 1L)
    mat[, 1L] <- x_num
    for (j in seq_len(k - 2L)) {
        tj <- knots[j]
        term1 <- p3(x_num - tj)
        term2 <- p3(x_num - tk_1) * (tk - tj) / denom_end
        term3 <- p3(x_num - tk) * (tk_1 - tj) / denom_end
        mat[, j + 1L] <- (term1 - term2 + term3) / denom
    }
    attr(mat, "knots") <- knots
    mat
}

.rcsBasisLabels <- function(var_name, k_eff, translate_fn = NULL) {
    tr <- function(txt) {
        if (is.function(translate_fn)) translate_fn(txt) else txt
    }
    n_cols <- k_eff - 1L
    labels <- character(n_cols)
    labels[1L] <- jmvcore::format(tr("{var} (RCS linear)"), var = var_name)
    for (j in seq_len(n_cols - 1L)) {
        labels[j + 1L] <- jmvcore::format(tr("{var} (RCS spline {idx})"), var = var_name, idx = j)
    }
    labels
}

.rcsBuildSpec <- function(dat,
                          rcs_vars,
                          n_knots = 4L,
                          existing_knots_map = NULL,
                          translate_fn = NULL) {
    n_knots <- .rcsParseKnotCount(n_knots, default = 4L)
    if (is.null(rcs_vars) || length(rcs_vars) == 0L) {
        return(list(
            items = list(),
            col_to_var = character(0),
            col_to_label = character(0),
            all_cols = character(0),
            warnings = character(0),
            fallback_linear = character(0)
        ))
    }

    items <- list()
    col_to_var <- character(0)
    col_to_label <- character(0)
    all_cols <- character(0)
    warnings <- character(0)
    fallback_linear <- character(0)
    tr <- function(txt) if (is.function(translate_fn)) translate_fn(txt) else txt

    v_counter <- 0L
    for (v in rcs_vars) {
        if (!(v %in% names(dat))) next
        col_raw <- dat[[v]]
        if (!(is.numeric(col_raw) || is.integer(col_raw))) {
            warnings <- c(warnings, jmvcore::format(
                tr("Predictor '{var}' is non-numeric and cannot be modeled with restricted cubic splines."),
                var = v
            ))
            next
        }
        x_num <- as.numeric(col_raw)

        k_info <- if (!is.null(existing_knots_map) && !is.null(existing_knots_map[[v]])) {
            list(
                ok = TRUE,
                knots = as.numeric(existing_knots_map[[v]]),
                k_req = n_knots,
                k_eff = length(existing_knots_map[[v]]),
                reduced = (length(existing_knots_map[[v]]) < n_knots),
                reason = NULL
            )
        } else {
            .rcsHarrellKnots(x_num, n_knots = n_knots)
        }

        if (!isTRUE(k_info$ok)) {
            fallback_linear <- c(fallback_linear, v)
            warnings <- c(warnings, jmvcore::format(
                tr("Predictor '{var}' has fewer than 3 distinct values; modeled as a linear term instead of a restricted cubic spline."),
                var = v
            ))
            next
        }

        if (isTRUE(k_info$reduced)) {
            warnings <- c(warnings, jmvcore::format(
                tr("Predictor '{var}' had duplicate quantile knots due to ties; reduced from {req} to {eff} knots."),
                var = v, req = k_info$k_req, eff = k_info$k_eff
            ))
        }

        v_counter <- v_counter + 1L
        basis_mat <- .rcsEvalBasis(x_num, k_info$knots)
        n_b <- ncol(basis_mat)
        c_names <- paste0("..rcs_", v_counter, "_", seq_len(n_b))
        c_labels <- .rcsBasisLabels(v, k_info$k_eff, translate_fn = translate_fn)
        colnames(basis_mat) <- c_names

        for (j in seq_len(n_b)) {
            col_to_var[c_names[j]] <- v
            col_to_label[c_names[j]] <- c_labels[j]
        }
        all_cols <- c(all_cols, c_names)

        items[[v]] <- list(
            var = v,
            idx = v_counter,
            knots = k_info$knots,
            k_req = k_info$k_req,
            k_eff = k_info$k_eff,
            reduced = k_info$reduced,
            col_names = c_names,
            col_labels = c_labels,
            block_name = paste0("..rcs_blk_", v_counter),
            basis = basis_mat,
            x_obs = x_num[is.finite(x_num)]
        )
    }

    list(
        items = items,
        col_to_var = col_to_var,
        col_to_label = col_to_label,
        all_cols = all_cols,
        warnings = unique(warnings),
        fallback_linear = unique(fallback_linear)
    )
}

.rcsParseNumericList <- function(spec_val, n_vars) {
    out <- rep(NA_real_, n_vars)
    if (is.null(spec_val) || length(spec_val) == 0L || n_vars == 0L) {
        return(out)
    }
    if (is.numeric(spec_val)) {
        m <- min(length(spec_val), n_vars)
        out[seq_len(m)] <- as.numeric(spec_val[seq_len(m)])
        return(out)
    }
    raw_str <- trimws(as.character(spec_val)[1L])
    if (!nzchar(raw_str)) return(out)
    parts <- trimws(unlist(strsplit(raw_str, "[,;]")))
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) return(out)
    vals <- suppressWarnings(as.numeric(parts))
    m <- min(length(vals), n_vars)
    out[seq_len(m)] <- vals[seq_len(m)]
    out
}

.rcsResolveRefValue <- function(x_obs, ref_mode = "median", custom_val = NA_real_) {
    x_fin <- x_obs[is.finite(x_obs)]
    if (length(x_fin) == 0L) {
        return(list(value = NA_real_, mode = ref_mode, out_of_range = FALSE))
    }
    if (identical(ref_mode, "custom") && is.finite(custom_val)) {
        return(list(
            value = as.numeric(custom_val),
            mode = "custom",
            out_of_range = (custom_val < min(x_fin) || custom_val > max(x_fin))
        ))
    }
    if (identical(ref_mode, "mean")) {
        return(list(
            value = as.numeric(mean(x_fin, na.rm = TRUE)),
            mode = "mean",
            out_of_range = FALSE
        ))
    }
    list(
        value = as.numeric(stats::median(x_fin, na.rm = TRUE)),
        mode = if (identical(ref_mode, "custom")) "median_fallback" else "median",
        out_of_range = FALSE
    )
}

.rcsWaldTest <- function(beta, V) {
    beta <- as.numeric(beta)
    V <- as.matrix(V)
    df <- length(beta)
    if (df == 0L || nrow(V) != df || ncol(V) != df || any(!is.finite(beta)) || any(!is.finite(V))) {
        return(list(stat = NA_real_, df = df, p = NA_real_))
    }
    stat <- tryCatch(
        as.numeric(crossprod(beta, solve(V, beta))),
        error = function(e) {
            tryCatch(
                as.numeric(crossprod(beta, qr.solve(V, beta))),
                error = function(e2) NA_real_
            )
        }
    )
    if (!is.finite(stat) || stat < 0) {
        return(list(stat = NA_real_, df = df, p = NA_real_))
    }
    p_val <- as.numeric(stats::pchisq(stat, df = df, lower.tail = FALSE))
    list(stat = stat, df = df, p = p_val)
}

.rcsExtractCovSubmatrix <- function(coef_vec, vcov_mat, target_names) {
    if (is.null(coef_vec) || is.null(vcov_mat) || length(target_names) == 0L) {
        return(list(ok = FALSE))
    }
    cnames <- names(coef_vec)
    cnames_clean <- gsub("^`|`$", "", cnames)
    idx <- match(target_names, cnames_clean)
    if (any(is.na(idx))) {
        return(list(ok = FALSE))
    }
    V_mat <- as.matrix(vcov_mat)
    if (nrow(V_mat) != length(coef_vec) || ncol(V_mat) != length(coef_vec)) {
        return(list(ok = FALSE))
    }
    beta <- as.numeric(coef_vec[idx])
    V <- V_mat[idx, idx, drop = FALSE]
    if (any(!is.finite(beta)) || any(!is.finite(V))) {
        return(list(ok = FALSE))
    }
    list(ok = TRUE, beta = beta, V = V)
}

.rcsResolveXWindow <- function(x_obs,
                               x_range_mode = "p25_975",
                               x_min_custom = NA_real_,
                               x_max_custom = NA_real_) {
    x_fin <- x_obs[is.finite(x_obs)]
    if (length(x_fin) < 2L) {
        return(list(ok = FALSE))
    }
    full_rng <- range(x_fin, na.rm = TRUE)
    if (full_rng[1L] >= full_rng[2L]) {
        return(list(ok = FALSE))
    }

    q25_975 <- as.numeric(stats::quantile(x_fin, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE))
    q01_99 <- as.numeric(stats::quantile(x_fin, probs = c(0.01, 0.99), na.rm = TRUE, names = FALSE))

    used_mode <- x_range_mode
    bounds <- switch(x_range_mode,
        "p01_99" = q01_99,
        "full" = full_rng,
        "custom" = c(
            if (is.finite(x_min_custom)) x_min_custom else q25_975[1L],
            if (is.finite(x_max_custom)) x_max_custom else q25_975[2L]
        ),
        q25_975
    )

    if (!is.finite(bounds[1L]) || !is.finite(bounds[2L]) || bounds[1L] >= bounds[2L]) {
        bounds <- full_rng
        used_mode <- "full"
    }
    list(ok = TRUE, xmin = as.numeric(bounds[1L]), xmax = as.numeric(bounds[2L]), mode = used_mode)
}

.rcsComputeVariableSummary <- function(x_obs,
                                       knots,
                                       var_name,
                                       col_names,
                                       coef_vec,
                                       vcov_mat,
                                       ref_mode = "median",
                                       ref_custom = NA_real_,
                                       x_range_mode = "p25_975",
                                       x_min_custom = NA_real_,
                                       x_max_custom = NA_real_,
                                       ratio_label = "OR",
                                       model_label = "",
                                       y_limit = FALSE,
                                       y_min = 0.2,
                                       y_max = 5.0,
                                       log_y = FALSE,
                                       show_rug = TRUE,
                                       n_grid = 200L) {
    sub_cov <- .rcsExtractCovSubmatrix(coef_vec, vcov_mat, col_names)
    if (!isTRUE(sub_cov$ok)) {
        return(list(ok = FALSE, var = var_name))
    }
    beta_rcs <- sub_cov$beta
    V_rcs <- sub_cov$V
    k_eff <- length(knots)

    overall_test <- .rcsWaldTest(beta_rcs, V_rcs)
    nl_test <- if (length(beta_rcs) >= 2L) {
        .rcsWaldTest(beta_rcs[-1L], V_rcs[-1L, -1L, drop = FALSE])
    } else {
        list(stat = NA_real_, df = 0L, p = NA_real_)
    }

    ref_info <- .rcsResolveRefValue(x_obs, ref_mode = ref_mode, custom_val = ref_custom)
    x_ref <- ref_info$value
    win <- .rcsResolveXWindow(x_obs, x_range_mode = x_range_mode, x_min_custom = x_min_custom, x_max_custom = x_max_custom)
    if (!isTRUE(win$ok) || !is.finite(x_ref)) {
        return(list(
            ok = FALSE,
            var = var_name,
            k_eff = k_eff,
            knots = knots,
            x_ref = x_ref,
            overall = overall_test,
            nonlinear = nl_test
        ))
    }

    x_grid <- seq(win$xmin, win$xmax, length.out = as.integer(n_grid))
    if (x_ref >= win$xmin && x_ref <= win$xmax) {
        x_grid <- sort(unique(c(x_grid, x_ref)))
    }

    B_grid <- .rcsEvalBasis(x_grid, knots)
    b_ref <- as.numeric(.rcsEvalBasis(x_ref, knots))
    D <- sweep(B_grid, 2L, b_ref, "-")

    eta <- as.numeric(D %*% beta_rcs)
    se <- sqrt(pmax(0, rowSums((D %*% V_rcs) * D)))
    z <- stats::qnorm(0.975)

    ratio <- exp(eta)
    lower <- exp(eta - z * se)
    upper <- exp(eta + z * se)

    x_fin <- sort(x_obs[is.finite(x_obs) & x_obs >= win$xmin & x_obs <= win$xmax])
    if (length(x_fin) > 5000L) {
        idx_sub <- unique(as.integer(round(seq(1, length(x_fin), length.out = 5000L))))
        x_rug <- x_fin[idx_sub]
    } else {
        x_rug <- x_fin
    }

    knot_pos_str <- paste(vapply(knots, function(kv) sprintf("%.3g", kv), character(1)), collapse = ", ")

    list(
        ok = TRUE,
        var = var_name,
        k_eff = k_eff,
        knots = as.numeric(knots),
        knot_pos_str = knot_pos_str,
        x_ref = x_ref,
        ref_mode = ref_info$mode,
        ref_out_of_range = isTRUE(ref_info$out_of_range),
        x_min = win$xmin,
        x_max = win$xmax,
        x_range_mode = win$mode,
        ratio_label = ratio_label,
        model_label = model_label,
        y_limit = isTRUE(y_limit),
        y_min = as.numeric(y_min),
        y_max = as.numeric(y_max),
        log_y = isTRUE(log_y),
        show_rug = isTRUE(show_rug),
        overall = overall_test,
        nonlinear = nl_test,
        curve = data.frame(x = x_grid, ratio = ratio, lower = lower, upper = upper),
        x_rug = as.numeric(x_rug)
    )
}

.renderRcsPlot <- function(image, ggtheme, theme, options) {
    state <- image$state
    if (is.null(state) && !is.null(image$parent) && !is.null(image$parent$state) && !is.null(image$key)) {
        state <- image$parent$state[[image$key]]
    }
    if (is.null(state) || !isTRUE(state$ok) || is.null(state$curve)) {
        return(FALSE)
    }

    tr <- function(txt, n = 1) {
        if (!is.null(options) && is.function(options$translate)) {
            return(options$translate(txt, n))
        }
        txt
    }

    curve_df <- as.data.frame(state$curve)
    if (nrow(curve_df) < 2L) return(FALSE)

    # Guard against extreme separation exponent overflow so geom_ribbon stays finite
    curve_df$ratio_plot <- pmin(pmax(curve_df$ratio, 1e-12), 1e12)
    curve_df$lower_plot <- pmin(pmax(curve_df$lower, 1e-12), 1e12)
    curve_df$upper_plot <- pmin(pmax(curve_df$upper, 1e-12), 1e12)

    fg <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L) theme$color[1] else "#333333"
    pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
    pal_brewer <- if (!is.null(options) && !is.null(options$palBrewer)) options$palBrewer else "none"
    main_col <- if (!identical(pal_brewer, "none") && requireNamespace("RColorBrewer", quietly = TRUE) &&
                    pal_brewer %in% rownames(RColorBrewer::brewer.pal.info)) {
        RColorBrewer::brewer.pal(n = 3L, name = pal_brewer)[1L]
    } else {
        jmvcore::colorPalette(n = 1L, pal = pal_theme, type = "fill")[1L]
    }

    ggtheme_obj <- if (is.null(ggtheme)) {
        ggplot2::theme_bw()
    } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
        ggtheme[[1L]]
    } else {
        ggtheme
    }

    fmt_p <- function(pv) {
        if (is.null(pv) || is.na(pv)) return("NA")
        if (pv < 0.001) return("< 0.001")
        sprintf("%.3f", pv)
    }

    y_lab <- switch(state$ratio_label,
        "HR"  = tr("Hazard Ratio (95% CI)"),
        "sHR" = tr("Subdistribution Hazard Ratio (95% CI)"),
        tr("Odds Ratio (95% CI)")
    )

    x_win_desc <- switch(state$x_range_mode,
        "p25_975" = tr("2.5th\u201397.5th percentile"),
        "p01_99"  = tr("1st\u201399th percentile"),
        "custom"  = tr("Custom X range"),
        tr("Full range")
    )

    title_str <- jmvcore::format(tr("Dose-Response Curve \u2013 {var}"), var = state$var)
    subtitle_parts <- c()
    if (!is.null(state$model_label) && nzchar(state$model_label)) {
        subtitle_parts <- c(subtitle_parts, state$model_label)
    }
    subtitle_parts <- c(
        subtitle_parts,
        paste0(tr("Knots"), ": ", state$k_eff),
        paste0(tr("Ref"), " = ", sprintf("%.3g", state$x_ref)),
        paste0(tr("Overall p"), " = ", fmt_p(state$overall$p)),
        paste0(tr("Non-linearity p"), " = ", fmt_p(state$nonlinear$p))
    )
    subtitle_str <- paste(subtitle_parts, collapse = " | ")
    caption_str <- paste0(
        tr("Knot positions"), ": ", state$knot_pos_str,
        " | ", tr("X-axis"), ": ", x_win_desc
    )

    p <- ggplot2::ggplot(curve_df, ggplot2::aes(x = x)) +
        ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = ggplot2::alpha(fg, 0.55), linewidth = 0.6) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lower_plot, ymax = upper_plot), fill = main_col, alpha = 0.22) +
        ggplot2::geom_line(ggplot2::aes(y = ratio_plot), color = main_col, linewidth = 1.1)

    if (is.finite(state$x_ref) && state$x_ref >= state$x_min && state$x_ref <= state$x_max) {
        ref_df <- data.frame(x = state$x_ref, y = 1)
        p <- p +
            ggplot2::geom_vline(xintercept = state$x_ref, linetype = "dotted", color = ggplot2::alpha(fg, 0.55), linewidth = 0.6) +
            ggplot2::geom_point(data = ref_df, ggplot2::aes(x = x, y = y), color = main_col, fill = "white", shape = 21, size = 2.6, stroke = 1.0, inherit.aes = FALSE)
    }

    if (isTRUE(state$show_rug) && length(state$x_rug) > 0L) {
        rug_df <- data.frame(x = state$x_rug)
        p <- p + ggplot2::geom_rug(
            data = rug_df,
            ggplot2::aes(x = x),
            sides = "b",
            alpha = 0.35,
            linewidth = 0.4,
            color = fg,
            inherit.aes = FALSE
        )
    }

    if (isTRUE(state$log_y)) {
        p <- p + ggplot2::scale_y_log10()
    }

    if (isTRUE(state$y_limit) && is.finite(state$y_min) && is.finite(state$y_max) && state$y_min < state$y_max) {
        ymin_use <- if (isTRUE(state$log_y)) max(1e-4, state$y_min) else max(0, state$y_min)
        if (ymin_use < state$y_max) {
            p <- p + ggplot2::coord_cartesian(ylim = c(ymin_use, state$y_max))
        }
    }

    p <- p +
        ggplot2::labs(
            title = title_str,
            subtitle = subtitle_str,
            x = state$var,
            y = y_lab,
            caption = caption_str
        ) +
        ggtheme_obj +
        ggplot2::theme(
            plot.subtitle = ggplot2::element_text(size = 9.5),
            plot.caption = ggplot2::element_text(size = 8.5, hjust = 0)
        )

    print(p)
    TRUE
}
