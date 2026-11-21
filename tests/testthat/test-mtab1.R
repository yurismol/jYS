test_that("mTAB1 works", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    i18n_env <- getFromNamespace(".i18n", "jmvcore")
    json_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "en.json$", full.names = TRUE)
    if (length(json_path) > 0) {
        if (!"jYS" %in% names(i18n_env)) i18n_env[["jYS"]] <- new.env()
        i18n_env[["jYS"]][["en"]] <- jsonlite::read_json(json_path[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mtab1\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mTAB1_fn <- mTAB1

    set.seed(42)
    n <- 100
    df <- data.frame(
        group2 = factor(sample(c("Control", "Treated"), n, replace = TRUE)),
        group3 = factor(sample(c("Group A", "Group B", "Group C"), n, replace = TRUE)),
        age = rnorm(n, mean = 55, sd = 10),
        sbp = rlnorm(n, meanlog = 4.8, sdlog = 0.2), # Skewed/non-normal
        sex = factor(sample(c("Male", "Female"), n, replace = TRUE, prob = c(0.4, 0.6))),
        stage = factor(sample(c("I", "II", "III"), n, replace = TRUE)),
        smoker = sample(c(0, 1), n, replace = TRUE) # Binary integer
    )
    # Inject missing values
    df$age[c(5, 12)] <- NA
    df$sex[c(8, 20, 25)] <- NA

    # 1. Overall cohort summary without grouping
    res_overall <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp", "sex", "stage", "smoker"),
        group = NULL,
        showTotal = TRUE,
        method = "auto",
        missing = "ifany"
    )

    expect_s3_class(res_overall, "mTAB1Results")
    expect_s3_class(res_overall$tab1, "Table")
    expect_true(res_overall$tab1$rowCount > 0)
    expect_true(grepl("N = 100", res_overall$tab1$getColumn("total")$title))
    expect_false(grepl("N = 0", res_overall$tab1$getColumn("total")$title))

    # 2. Stratified 2-group comparison with SMD, stats, p-values, normality audit, and flag
    res_grp2 <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp", "sex", "smoker"),
        group = "group2",
        showTotal = TRUE,
        method = "auto",
        showPval = TRUE,
        flag = TRUE,
        showTestName = TRUE,
        showStat = TRUE,
        showSmd = TRUE,
        showNormAudit = TRUE,
        showPostHoc = TRUE, # Should remain hidden for 2-level group!
        padjust = "BH"
    )

    expect_s3_class(res_grp2, "mTAB1Results")
    expect_s3_class(res_grp2$tab1, "Table")
    expect_s3_class(res_grp2$normAudit, "Table")
    expect_true(res_grp2$tab1$rowCount >= 4)
    expect_true(res_grp2$normAudit$rowCount >= 2)
    expect_false(grepl("N = 0", res_grp2$tab1$getColumn("grp_1")$title))
    expect_true(grepl("N = ", res_grp2$tab1$getColumn("grp_1")$title))
    # Post-hoc table MUST be hidden when group < 3 levels and Notice shown instead
    expect_false(res_grp2$postHoc$visible)
    if ("postHocNotice" %in% names(res_grp2)) expect_false(res_grp2$postHocNotice$visible)
    ph_notice2 <- res_grp2$get(".postHoc")
    expect_s3_class(ph_notice2, "Notice")
    expect_true(isTRUE(ph_notice2$visible))
    expect_true(grepl("2", ph_notice2$asString()))
    # Flag note present
    expect_true("flag_note" %in% names(res_grp2$tab1$notes))
    # df column presence and validity
    df_tab1_res <- as.data.frame(res_grp2$tab1)
    expect_true("df" %in% names(df_tab1_res))
    expect_true(any(nzchar(na.omit(df_tab1_res$df))))

    # 3. Stratified 3-group comparison with post-hoc comparisons (Holm, DSCF, Tukey/Dunn)
    res_grp3 <- mTAB1_fn(
        data = df,
        vars = c("age", "stage"),
        group = "group3",
        showTotal = TRUE,
        method = "auto",
        showPostHoc = TRUE,
        postHocMethod = "holm",
        flag = TRUE
    )

    expect_s3_class(res_grp3, "mTAB1Results")
    expect_s3_class(res_grp3$tab1, "Table")
    expect_s3_class(res_grp3$postHoc, "Table")
    expect_true(res_grp3$tab1$rowCount > 0)
    expect_true(res_grp3$postHoc$rowCount > 0)
    # Post-hoc table MUST be visible when group >= 3 levels and Notice hidden
    expect_true(res_grp3$postHoc$visible)
    if ("postHocNotice" %in% names(res_grp3)) expect_false(res_grp3$postHocNotice$visible)
    ph_notice3 <- res_grp3$get(".postHoc")
    expect_true(is.null(ph_notice3) || !isTRUE(ph_notice3$visible))

    # 3b. Post-hoc with Dwass-Steel-Critchlow-Fligner / Games-Howell
    res_dscf <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp", "stage"),
        group = "group3",
        showPostHoc = TRUE,
        postHocMethod = "dscf",
        flag = TRUE
    )
    expect_s3_class(res_dscf$postHoc, "Table")
    expect_true(res_dscf$postHoc$rowCount >= 6)

    # 3c. Post-hoc with Tukey HSD / Dunn
    res_tukey <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group3",
        showPostHoc = TRUE,
        postHocMethod = "tukey_dunn"
    )
    expect_s3_class(res_tukey$postHoc, "Table")
    expect_true(res_tukey$postHoc$rowCount >= 3)

    # 4. Parametric and non-parametric forced modes
    res_param <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        method = "param",
        statFormatCont = "mean_sd"
    )
    expect_s3_class(res_param, "mTAB1Results")
    expect_true(res_param$tab1$rowCount >= 2)

    res_nonparam <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        method = "nonparam",
        statFormatCont = "median_iqr"
    )
    expect_s3_class(res_nonparam, "mTAB1Results")
    expect_true(res_nonparam$tab1$rowCount >= 2)
    # Verify semicolon format in quartiles [Q1; Q3]
    df_np <- as.data.frame(res_nonparam$tab1)
    expect_true(any(grepl("\\[.+;.+\\]", df_np$total)))

    # 4b. Decimal separator tests (OutDec comma vs dot)
    old_outdec <- getOption("OutDec")
    options(OutDec = ",")
    res_comma <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        method = "nonparam",
        statFormatCont = "median_iqr"
    )
    df_comma <- as.data.frame(res_comma$tab1)
    expect_true(any(grepl(",", df_comma$total)))
    expect_false(any(grepl("\\d+\\.\\d+", df_comma$total)))
    expect_true(any(grepl("\\[.+;.+\\]", df_comma$total)))

    options(OutDec = ".")
    res_dot <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        method = "nonparam",
        statFormatCont = "median_iqr"
    )
    df_dot <- as.data.frame(res_dot$tab1)
    expect_true(any(grepl("\\.", df_dot$total)))
    expect_true(any(grepl("\\[.+;.+\\]", df_dot$total)))
    options(OutDec = old_outdec)

    # 4c. Raw numeric columns test
    res_auto <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        method = "param",
        showStat = TRUE,
        showPval = TRUE,
        showSmd = TRUE,
        showNormAudit = TRUE
    )
    df_auto <- as.data.frame(res_auto$tab1)
    expect_s3_class(res_auto, "mTAB1Results")
    expect_true(nrow(df_auto) >= 2)
    expect_true(is.numeric(df_auto$p))
    expect_true(is.numeric(df_auto$stat))
    expect_true(is.numeric(df_auto$smd))

    df_na <- as.data.frame(res_auto$normAudit)
    expect_true(is.numeric(df_na$mean))
    expect_true(is.numeric(df_na$sd))
    expect_true(is.numeric(df_na$median))
    expect_true(is.numeric(df_na$iqr))
    expect_true(is.numeric(df_na$sw_w))
    expect_true(is.numeric(df_na$sw_p))

    # 4d. Test statistic and df column conditional visibility
    res_nodf <- mTAB1_fn(
        data = df,
        vars = c("sbp", "sex"),
        group = "group2",
        method = "nonparam",
        catTest = "fisher",
        showStat = TRUE
    )
    expect_false(res_nodf$tab1$getColumn("df")$visible)

    res_stat_off <- mTAB1_fn(
        data = df,
        vars = c("age"),
        group = "group2",
        showStat = FALSE
    )
    expect_false("stat" %in% names(as.data.frame(res_stat_off$tab1)))
    expect_false("df" %in% names(as.data.frame(res_stat_off$tab1)))

    # 5. Multi-variable Plot rendering test
    res_plot_single <- mTAB1_fn(
        data = df,
        vars = c("age", "sex"),
        group = "group2",
        showPlot = TRUE,
        plotVars = "age",
        plotType = "violin"
    )
    expect_s3_class(res_plot_single, "mTAB1Results")
    expect_s3_class(res_plot_single$plots, "Array")
    expect_true("age" %in% res_plot_single$plots$itemKeys)

    # 6. Default plots all variables when plotVars is empty and plotScope is "all"
    res_plot_all <- mTAB1_fn(
        data = df,
        vars = c("age", "sex"),
        group = "group2",
        showPlot = TRUE,
        plotType = "auto"
    )
    expect_s3_class(res_plot_all, "mTAB1Results")
    expect_s3_class(res_plot_all$plots, "Array")
    expect_equal(length(res_plot_all$plots$itemKeys), 2)
    expect_true(all(c("age", "sex") %in% res_plot_all$plots$itemKeys))

    # 7. plotScope filtering: continuous only, categorical only, and custom variable list
    res_scope_cont <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp", "sex", "stage"),
        group = "group2",
        showPlot = TRUE,
        plotScope = "cont"
    )
    expect_equal(sort(as.character(res_scope_cont$plots$itemKeys)), c("age", "sbp"))

    res_scope_cat <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp", "sex", "stage"),
        group = "group2",
        showPlot = TRUE,
        plotScope = "cat"
    )
    expect_equal(sort(as.character(res_scope_cat$plots$itemKeys)), c("sex", "stage"))

    res_scope_all <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp", "sex", "stage"),
        group = "group2",
        showPlot = TRUE,
        plotScope = "all"
    )
    expect_equal(sort(as.character(res_scope_all$plots$itemKeys)), c("age", "sbp", "sex", "stage"))

    # Test plotScope on 0-row schema data (reproducing jamovi init phase)
    res_scope_cat_empty <- mTAB1Class$new(
        options = mTAB1Options$new(
            vars = c("age", "sbp", "sex", "stage"),
            group = "group2",
            showPlot = TRUE,
            plotScope = "cat"
        ),
        data = df[0, ]
    )
    res_scope_cat_empty$init()
    expect_equal(sort(as.character(res_scope_cat_empty$results$plots$itemKeys)), c("sex", "stage"))
    expect_false(any(c("age", "sbp") %in% res_scope_cat_empty$results$plots$itemKeys))

    res_scope_cont_empty <- mTAB1Class$new(
        options = mTAB1Options$new(
            vars = c("age", "sbp", "sex", "stage"),
            group = "group2",
            showPlot = TRUE,
            plotScope = "cont"
        ),
        data = df[0, ]
    )
    res_scope_cont_empty$init()
    expect_equal(sort(as.character(res_scope_cont_empty$results$plots$itemKeys)), c("age", "sbp"))
    expect_false(any(c("sex", "stage") %in% res_scope_cont_empty$results$plots$itemKeys))

    # Outlier removal test on continuous variable with injected extreme outlier
    tmp_outlier_clean <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_outlier_clean), add = TRUE)
    df_outlier <- df
    df_outlier$sbp[1] <- 999
    res_outlier <- mTAB1_fn(
        data = df_outlier,
        vars = c("sbp"),
        group = "group2",
        showPlot = TRUE,
        plotType = "box_clean",
        plotRemoveOutliers = TRUE
    )
    expect_no_error(res_outlier$plots$get("sbp")$saveAs(tmp_outlier_clean))
    expect_true(file.exists(tmp_outlier_clean))

    # 8. Render verification for all plot types (box_clean, mean_ci, density, bar_pct, etc.)
    tmp_box_clean <- tempfile(fileext = ".png")
    tmp_mean_ci <- tempfile(fileext = ".png")
    tmp_density <- tempfile(fileext = ".png")
    tmp_bar_pct <- tempfile(fileext = ".png")
    on.exit(unlink(c(tmp_box_clean, tmp_mean_ci, tmp_density, tmp_bar_pct)), add = TRUE)

    # 8a. Clean boxplot (box_clean) without jitter points
    res_box_clean <- mTAB1_fn(
        data = df,
        vars = c("age"),
        group = "group2",
        showPlot = TRUE,
        plotType = "box_clean"
    )
    expect_no_error(res_box_clean$plots$get("age")$saveAs(tmp_box_clean))
    expect_true(file.exists(tmp_box_clean))
    expect_gt(file.info(tmp_box_clean)$size, 500)

    # 8b. Mean with 95% CI (mean_ci)
    res_mean_ci <- mTAB1_fn(
        data = df,
        vars = c("sbp"),
        group = "group2",
        showPlot = TRUE,
        plotType = "mean_ci"
    )
    expect_no_error(res_mean_ci$plots$get("sbp")$saveAs(tmp_mean_ci))
    expect_true(file.exists(tmp_mean_ci))
    expect_gt(file.info(tmp_mean_ci)$size, 500)

    # 8c. Overlaid density curves (density)
    res_density <- mTAB1_fn(
        data = df,
        vars = c("age"),
        group = "group2",
        showPlot = TRUE,
        plotType = "density"
    )
    expect_no_error(res_density$plots$get("age")$saveAs(tmp_density))
    expect_true(file.exists(tmp_density))
    expect_gt(file.info(tmp_density)$size, 500)

    # 8d. Stacked 100% percentage bar chart (bar_pct)
    res_bar_pct <- mTAB1_fn(
        data = df,
        vars = c("stage"),
        group = "group2",
        showPlot = TRUE,
        plotType = "bar_pct"
    )
    expect_no_error(res_bar_pct$plots$get("stage")$saveAs(tmp_bar_pct))
    expect_true(file.exists(tmp_bar_pct))
    expect_gt(file.info(tmp_bar_pct)$size, 500)

    # 8e. Overall cohort density plot (without group)
    tmp_density_nogrp <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_density_nogrp), add = TRUE)
    res_density_nogrp <- mTAB1_fn(
        data = df,
        vars = c("age"),
        group = NULL,
        showPlot = TRUE,
        plotType = "density"
    )
    expect_no_error(res_density_nogrp$plots$get("age")$saveAs(tmp_density_nogrp))
    expect_true(file.exists(tmp_density_nogrp))
    expect_gt(file.info(tmp_density_nogrp)$size, 500)

    # 8f. Independent separate plot types for continuous and categorical variables
    tmp_combo_cont <- tempfile(fileext = ".png")
    tmp_combo_cat <- tempfile(fileext = ".png")
    on.exit(unlink(c(tmp_combo_cont, tmp_combo_cat)), add = TRUE)
    res_combo <- mTAB1_fn(
        data = df,
        vars = c("age", "stage"),
        group = "group2",
        showPlot = TRUE,
        plotTypeCont = "violin",
        plotTypeCat = "bar_pct"
    )
    expect_no_error(res_combo$plots$get("age")$saveAs(tmp_combo_cont))
    expect_true(file.exists(tmp_combo_cont))
    expect_gt(file.info(tmp_combo_cont)$size, 500)
    expect_no_error(res_combo$plots$get("stage")$saveAs(tmp_combo_cat))
    expect_true(file.exists(tmp_combo_cat))
    expect_gt(file.info(tmp_combo_cat)$size, 500)

    # 9. Dynamic summary footnote adapting to selected presentation
    # 9a. Parametric format note
    res_fn_param <- mTAB1_fn(
        data = df,
        vars = c("age", "sex"),
        group = "group2",
        method = "param"
    )
    note_p <- res_fn_param$tab1$notes[["summary_note"]]$note
    expect_true(grepl("Mean ± SD", note_p))
    expect_false(grepl("Median", note_p))
    expect_true(grepl("categorical variables", note_p))

    # 9b. Non-parametric format note
    res_fn_np <- mTAB1_fn(
        data = df,
        vars = c("age", "sex"),
        group = "group2",
        method = "nonparam"
    )
    note_np <- res_fn_np$tab1$notes[["summary_note"]]$note
    expect_true(grepl("Median", note_np) && grepl("\\[Q1; Q3\\]", note_np))
    expect_false(grepl("Mean ± SD", note_np))

    # 9c. Mean with 95% CI format note
    res_fn_ci <- mTAB1_fn(
        data = df,
        vars = c("age", "sex"),
        group = "group2",
        statFormatCont = "mean_ci"
    )
    note_ci <- res_fn_ci$tab1$notes[["summary_note"]]$note
    expect_true(grepl("Mean \\(95% CI\\)", note_ci))

    # 9d. Continuous variables only: note omits categorical variables
    res_fn_cont_only <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        method = "param"
    )
    note_co <- res_fn_cont_only$tab1$notes[["summary_note"]]$note
    expect_true(grepl("continuous variables", note_co))
    expect_false(grepl("categorical variables", note_co))

    # 9e. Categorical variables only: note omits continuous variables
    res_fn_cat_only <- mTAB1_fn(
        data = df,
        vars = c("sex", "stage"),
        group = "group2"
    )
    note_cat <- res_fn_cat_only$tab1$notes[["summary_note"]]$note
    expect_true(grepl("categorical variables", note_cat))
    expect_false(grepl("continuous variables", note_cat))

    # 10. Significance annotations on comparison plots (plotSignif)
    # 10a. 2 groups continuous
    tmp_sig2 <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_sig2), add = TRUE)
    res_sig2 <- mTAB1_fn(
        data = df,
        vars = "age",
        group = "group2",
        showPlot = TRUE,
        plotSignif = TRUE
    )
    expect_no_error(res_sig2$plots$get("age")$saveAs(tmp_sig2))
    expect_true(file.exists(tmp_sig2))
    expect_gt(file.info(tmp_sig2)$size, 500)

    # 10b. 3 groups continuous with post-hoc
    tmp_sig3_ph <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_sig3_ph), add = TRUE)
    res_sig3_ph <- mTAB1_fn(
        data = df,
        vars = "age",
        group = "group3",
        showPlot = TRUE,
        showPostHoc = TRUE,
        plotSignif = TRUE
    )
    expect_no_error(res_sig3_ph$plots$get("age")$saveAs(tmp_sig3_ph))
    expect_true(file.exists(tmp_sig3_ph))
    expect_gt(file.info(tmp_sig3_ph)$size, 500)

    # 10c. 3 groups continuous omnibus (showPostHoc = FALSE)
    tmp_sig3_omni <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_sig3_omni), add = TRUE)
    res_sig3_omni <- mTAB1_fn(
        data = df,
        vars = "age",
        group = "group3",
        showPlot = TRUE,
        showPostHoc = FALSE,
        plotSignif = TRUE
    )
    expect_no_error(res_sig3_omni$plots$get("age")$saveAs(tmp_sig3_omni))
    expect_true(file.exists(tmp_sig3_omni))
    expect_gt(file.info(tmp_sig3_omni)$size, 500)

    # 10d. Categorical bar_pct with plotSignif = TRUE (2 groups)
    tmp_sig_cat <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_sig_cat), add = TRUE)
    res_sig_cat <- mTAB1_fn(
        data = df,
        vars = "stage",
        group = "group2",
        showPlot = TRUE,
        plotTypeCat = "bar_pct",
        plotSignif = TRUE
    )
    expect_no_error(res_sig_cat$plots$get("stage")$saveAs(tmp_sig_cat))
    expect_true(file.exists(tmp_sig_cat))
    expect_gt(file.info(tmp_sig_cat)$size, 500)

    # 10e. Categorical bar (counts) with plotSignif = TRUE
    tmp_sig_bar <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_sig_bar), add = TRUE)
    res_sig_bar <- mTAB1_fn(
        data = df,
        vars = "stage",
        group = "group3",
        showPlot = TRUE,
        plotTypeCat = "bar",
        plotSignif = TRUE
    )
    expect_no_error(res_sig_bar$plots$get("stage")$saveAs(tmp_sig_bar))
    expect_true(file.exists(tmp_sig_bar))
    expect_gt(file.info(tmp_sig_bar)$size, 500)

    # 10f. Categorical bar_pct with plotSignif = TRUE and showPostHoc = TRUE (3 groups)
    tmp_sig_pct3 <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_sig_pct3), add = TRUE)
    res_sig_pct3 <- mTAB1_fn(
        data = df,
        vars = "stage",
        group = "group3",
        showPlot = TRUE,
        plotTypeCat = "bar_pct",
        plotSignif = TRUE,
        showPostHoc = TRUE
    )
    expect_no_error(res_sig_pct3$plots$get("stage")$saveAs(tmp_sig_pct3))
    expect_true(file.exists(tmp_sig_pct3))
    expect_gt(file.info(tmp_sig_pct3)$size, 500)

    # 11. Adjusted p footnotes for tab1 and postHoc
    # 11a. Table 1 padjust footnote (Holm)
    res_padj_holm <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        padjust = "holm"
    )
    expect_true(!is.null(res_padj_holm$tab1$notes[["padj_note"]]))
    expect_true(grepl("Holm", res_padj_holm$tab1$notes[["padj_note"]]$note))

    # 11b. Table 1 padjust = none omits footnote
    res_padj_none <- mTAB1_fn(
        data = df,
        vars = c("age", "sbp"),
        group = "group2",
        padjust = "none"
    )
    expect_null(res_padj_none$tab1$notes[["padj_note"]])

    # 11c. Post-hoc method footnote (Holm) with >= 3 groups
    res_ph_note <- mTAB1_fn(
        data = df,
        vars = "age",
        group = "group3",
        showPostHoc = TRUE,
        postHocMethod = "holm"
    )
    expect_true(!is.null(res_ph_note$postHoc$notes[["method_note"]]))
    expect_true(grepl("Holm", res_ph_note$postHoc$notes[["method_note"]]$note))

    # 11d. Post-hoc method footnote (Bonferroni)
    res_ph_bonf <- mTAB1_fn(
        data = df,
        vars = "age",
        group = "group3",
        showPostHoc = TRUE,
        postHocMethod = "bonferroni"
    )
    expect_true(!is.null(res_ph_bonf$postHoc$notes[["method_note"]]))
    expect_true(grepl("Bonferroni", res_ph_bonf$postHoc$notes[["method_note"]]$note))

    # 11e. Post-hoc with < 3 groups hides table and has no method note
    res_ph_2g <- mTAB1_fn(
        data = df,
        vars = "age",
        group = "group2",
        showPostHoc = TRUE
    )
    expect_false(res_ph_2g$postHoc$visible)
    expect_null(res_ph_2g$postHoc$notes[["method_note"]])

    # 12. Audit fixes: single-level categorical, Austin SMD, SMD footnote, Levene test
    # 12a. Single-level categorical variable: test suppressed
    df_1lvl <- df
    df_1lvl$const_cat <- factor(rep("AllSame", nrow(df_1lvl)))
    res_1lvl <- mTAB1_fn(
        data = df_1lvl,
        vars = c("const_cat"),
        group = "group2",
        showStat = TRUE,
        showPval = TRUE
    )
    df_1lvl_tab <- as.data.frame(res_1lvl$tab1)
    expect_true(is.na(df_1lvl_tab$p[1]) || is.nan(df_1lvl_tab$p[1]))
    expect_true(is.na(df_1lvl_tab$stat[1]) || is.nan(df_1lvl_tab$stat[1]))

    # 12b. Multiclass categorical SMD reference value (0.60), complete separation, and 3+ group maximum pairwise SMD
    df_smd_ref <- data.frame(
        grp = factor(c(rep("G1", 20), rep("G2", 20))),
        cat3 = factor(c(rep("A", 10), rep("B", 5), rep("C", 5),
                        rep("A", 5), rep("B", 10), rep("C", 5))),
        sep2 = factor(c(rep("No", 20), rep("Yes", 20)), levels = c("No", "Yes")),
        sep3 = factor(c(rep("I", 12), rep("II", 8), rep("III", 20)), levels = c("I", "II", "III"))
    )
    res_cat_smd <- mTAB1_fn(
        data = df_smd_ref,
        vars = c("cat3", "sep2", "sep3"),
        group = "grp",
        showSmd = TRUE
    )
    df_cat_smd <- as.data.frame(res_cat_smd$tab1)
    cat3_smd <- df_cat_smd$smd[df_cat_smd$var == "cat3"][1]
    expect_equal(cat3_smd, sqrt(0.36363636), tolerance = 1e-3)
    expect_equal(round(cat3_smd, 2), 0.60)
    expect_true(is.na(df_cat_smd$smd[df_cat_smd$var == "sep2"][1]))
    expect_true(is.na(df_cat_smd$smd[df_cat_smd$var == "sep3"][1]))
    expect_true(any(grepl("complete separation", res_cat_smd$tab1$getCell(rowKey = "var_sep2", col = "smd")$footnotes)))
    expect_true(any(grepl("complete separation", res_cat_smd$tab1$getCell(rowKey = "var_sep3", col = "smd")$footnotes)))

    # 12c. 3+ groups SMD footnote
    res_smd_3g <- mTAB1_fn(
        data = df,
        vars = c("stage"),
        group = "group3",
        showSmd = TRUE
    )
    expect_true(!is.null(res_smd_3g$tab1$notes[["smd_max_note"]]))
    expect_true(grepl("maximum pairwise SMD", res_smd_3g$tab1$notes[["smd_max_note"]]$note))

    # 12d. Levene test selection for 3+ groups (unequal vs equal variances + footnote)
    set.seed(303)
    df_lev_uneq <- data.frame(
        g = factor(rep(c("A", "B", "C"), each = 25)),
        y = c(rnorm(25, 10, 0.4), rnorm(25, 10, 0.5), rnorm(25, 10, 8.0))
    )
    res_levene_welch <- mTAB1_fn(
        data = df_lev_uneq,
        vars = "y",
        group = "g",
        method = "param",
        varEqual = "levene",
        showTestName = TRUE
    )
    df_lev <- as.data.frame(res_levene_welch$tab1)
    expect_equal(df_lev$test[1], "Welch's ANOVA")
    expect_true(!is.null(res_levene_welch$tab1$notes[["levene_note"]]))
    expect_match(res_levene_welch$tab1$notes[["levene_note"]]$note, "0\\.05|\\.05")

    df_lev_eq <- data.frame(
        g = factor(rep(c("A", "B", "C"), each = 25)),
        y = c(rnorm(25, 10, 1.0), rnorm(25, 11, 1.0), rnorm(25, 12, 1.0))
    )
    res_levene_eq <- mTAB1_fn(
        data = df_lev_eq,
        vars = "y",
        group = "g",
        method = "param",
        varEqual = "levene",
        showTestName = TRUE
    )
    expect_equal(as.data.frame(res_levene_eq$tab1)$test[1], "One-way ANOVA")

    # 13. Jamovi header-only .init() lifecycle (0-row header data in .init(), full data in .run())
    df_hdr <- data.frame(
        age = c(10, 11, 12, 90, 91, 92),
        sex = factor(c("M", "M", "F", "F", "F", "M")),
        grp = factor(c("A", "A", "A", "B", "B", "B"), levels = c("A", "B", "Empty"))
    )
    opts_hdr <- mTAB1Options$new(
        vars = c("age", "sex"),
        group = "grp",
        flag = TRUE,
        padjust = "holm",
        showStat = TRUE,
        showSmd = TRUE
    )
    an_hdr <- mTAB1Class$new(options = opts_hdr, data = NULL)
    an_hdr$.setReadDatasetHeaderSource(function(v) df_hdr[0, unlist(v), drop = FALSE])
    an_hdr$.setReadDatasetSource(function(v) df_hdr[, unlist(v), drop = FALSE])
    expect_no_error({
        an_hdr$init()
        an_hdr$postInit()
        an_hdr$run(noThrow = FALSE)
    })
    expect_true("grp_1" %in% names(an_hdr$results$tab1$asDF))
    expect_true("grp_2" %in% names(an_hdr$results$tab1$asDF))
    expect_true("p" %in% names(an_hdr$results$tab1$asDF))
    expect_false(an_hdr$results$tab1$getColumn("grp_3")$visible)

    # 13b. Header has 2 levels, filtered data leaves only 1 observed level
    df_1lvl <- df_hdr[1:3, , drop = FALSE]
    opts_1lvl <- mTAB1Options$new(vars = "age", group = "grp", flag = TRUE, padjust = "holm")
    an_1lvl <- mTAB1Class$new(options = opts_1lvl, data = NULL)
    an_1lvl$.setReadDatasetHeaderSource(function(v) df_1lvl[0, unlist(v), drop = FALSE])
    an_1lvl$.setReadDatasetSource(function(v) df_1lvl[, unlist(v), drop = FALSE])
    expect_no_error({
        an_1lvl$init()
        an_1lvl$postInit()
        an_1lvl$run(noThrow = FALSE)
    })
    expect_false("grp_1" %in% names(an_1lvl$results$tab1$asDF))
    expect_false("p" %in% names(an_1lvl$results$tab1$asDF))
    one_grp_notice <- an_1lvl$results$get(".oneGroup")
    expect_s3_class(one_grp_notice, "Notice")
    expect_true(isTRUE(one_grp_notice$visible))
    expect_true(grepl("grp", one_grp_notice$asString()))
    expect_true(is.null(an_hdr$results$get(".oneGroup")) || !isTRUE(an_hdr$results$get(".oneGroup")$visible))

    # 14. Step 2 audit fixes: missing group row-%, all-NA vars, DSCF guards, UI & notes
    # 14a. Categorical row-% denominator excludes missing group values + grp_na_note
    df_grp_na <- data.frame(
        cat = factor(c("Yes", "Yes", "Yes", "No", "No", "No")),
        grp = factor(c("A", "B", NA, "A", "B", "B"))
    )
    res_row_na <- mTAB1_fn(
        data = df_grp_na,
        vars = "cat",
        group = "grp",
        pctType = "row",
        showTotal = TRUE
    )
    df_rna_tab <- as.data.frame(res_row_na$tab1)
    yes_row <- df_rna_tab[df_rna_tab$level == "Yes", ]
    expect_true(grepl("^3 \\(50\\.0%\\)$", yes_row$total))
    expect_true(grepl("^1 \\(50\\.0%\\)$", yes_row$grp_1))
    expect_true(grepl("^1 \\(50\\.0%\\)$", yes_row$grp_2))
    expect_true(!is.null(res_row_na$tab1$notes[["grp_na_note"]]))
    expect_true(grepl("n = 1", res_row_na$tab1$notes[["grp_na_note"]]$note))

    # 14b. All-missing continuous variable stays in Table 1 and normAudit
    df_allna <- data.frame(
        empty_num = rep(NA_real_, 10),
        ok_num = c(1:5, 6:10),
        grp = factor(rep(c("A", "B"), each = 5))
    )
    res_allna <- mTAB1_fn(
        data = df_allna,
        vars = c("empty_num", "ok_num"),
        group = "grp",
        missing = "always",
        showNormAudit = TRUE
    )
    df_allna_tab <- as.data.frame(res_allna$tab1)
    expect_true("empty_num" %in% df_allna_tab$var)
    empty_main <- df_allna_tab[df_allna_tab$var == "empty_num" & df_allna_tab$level != "Missing", ]
    expect_equal(empty_main$total[1], "–")
    empty_miss <- df_allna_tab[df_allna_tab$var == "empty_num" & df_allna_tab$level == "Missing", ]
    expect_true(nrow(empty_miss) == 1)
    expect_true(grepl("^10 \\(100\\.0%\\)$", empty_miss$total))
    df_allna_audit <- as.data.frame(res_allna$normAudit)
    empty_audit <- df_allna_audit[df_allna_audit$var == "empty_num", ]
    expect_equal(empty_audit$n[1], 0)
    expect_equal(empty_audit$decision[1], "Insufficient data")

    # 14c. 3-group DSCF / Games-Howell / Tukey / Dunn with 1-obs pair, empty subset, and all-ties
    df_ph_edge <- data.frame(
        sparse_x = c(10, 12, 11, 9, NA, NA, NA, NA, NA),
        ties_x = rep(5, 9),
        grp = factor(c("A", "A", "A", "B", "B", "B", "C", "C", "C"))
    )
    for (phm in c("dscf", "tukey_dunn")) {
        for (mth in c("nonparam", "param")) {
            res_edge <- mTAB1_fn(
                data = df_ph_edge,
                vars = c("sparse_x", "ties_x"),
                group = "grp",
                method = mth,
                showPostHoc = TRUE,
                postHocMethod = phm
            )
            expect_s3_class(res_edge$postHoc, "Table")
            expect_true(res_edge$postHoc$rowCount == 6)
        }
    }

    # 14d. instructions visibility (empty vs non-empty vars) & no inline #2c3e50 color
    opts_empty <- mTAB1Options$new(vars = character(0))
    an_empty <- mTAB1Class$new(options = opts_empty, data = NULL)
    an_empty$.setReadDatasetHeaderSource(function(v) df[0, unlist(v), drop = FALSE])
    an_empty$init()
    expect_true(isTRUE(an_empty$results$instructions$visible))
    expect_false(grepl("#2c3e50", an_empty$results$instructions$content, fixed = TRUE))
    expect_true(grepl("Median", an_empty$results$instructions$content) && grepl("\\[Q1; Q3\\]", an_empty$results$instructions$content))

    opts_filled <- mTAB1Options$new(vars = "age")
    an_filled <- mTAB1Class$new(options = opts_filled, data = df)
    an_filled$init()
    an_filled$postInit()
    expect_false(isTRUE(an_filled$results$instructions$visible))
    an_filled$run(noThrow = FALSE)
    expect_false(isTRUE(an_filled$results$instructions$visible))

    # 14e. method != "auto" ignores statFormatCont
    res_param_ign <- mTAB1_fn(
        data = df,
        vars = "sbp",
        group = "group2",
        method = "param",
        statFormatCont = "median_iqr"
    )
    expect_equal(as.data.frame(res_param_ign$tab1)$level[1], "Mean ± SD")
    expect_true(grepl("Mean ± SD", res_param_ign$tab1$notes[["summary_note"]]$note))
    expect_false(grepl("Median", res_param_ign$tab1$notes[["summary_note"]]$note))

    res_np_ign <- mTAB1_fn(
        data = df,
        vars = "age",
        group = "group2",
        method = "nonparam",
        statFormatCont = "mean_ci"
    )
    expect_equal(as.data.frame(res_np_ign$tab1)$level[1], "Median [Q1; Q3]")
    expect_true(grepl("Median", res_np_ign$tab1$notes[["summary_note"]]$note) && grepl("\\[Q1; Q3\\]", res_np_ign$tab1$notes[["summary_note"]]$note))
    expect_false(grepl("95% CI", res_np_ign$tab1$notes[["summary_note"]]$note))

    # 14f. Dynamic postHoc adjustment note & per-row cell footnotes for bundled methods
    res_dunn_only <- mTAB1_fn(
        data = df,
        vars = "sbp",
        group = "group3",
        method = "nonparam",
        showPostHoc = TRUE,
        postHocMethod = "tukey_dunn"
    )
    dunn_note <- res_dunn_only$postHoc$notes[["method_note"]]$note
    expect_true(grepl("Holm \\(Dunn's test\\)", dunn_note))
    expect_false(grepl("Tukey HSD", dunn_note))
    dunn_cell <- res_dunn_only$postHoc$getCell(rowKey = "ph_sbp_1", col = "test")
    expect_true(any(grepl("Dunn's test with Holm correction", dunn_cell$footnotes)))

    df_mix <- data.frame(
        norm_v = c(10, 11, 12, 13, 14, 20, 21, 22, 23, 24, 30, 31, 32, 33, 34),
        skew_v = c(1, 1, 1, 1, 100, 2, 2, 2, 2, 200, 3, 3, 3, 3, 300),
        cat_v = factor(c("X", "X", "Y", "Y", "X", "X", "Y", "Y", "Y", "X", "Y", "Y", "Y", "X", "Y")),
        grp = factor(rep(c("A", "B", "C"), each = 5))
    )
    res_mixed_td <- mTAB1_fn(
        data = df_mix,
        vars = c("norm_v", "skew_v", "cat_v"),
        group = "grp",
        method = "auto",
        showPostHoc = TRUE,
        postHocMethod = "tukey_dunn"
    )
    mixed_note <- res_mixed_td$postHoc$notes[["method_note"]]$note
    expect_true(grepl("Tukey HSD \\(parametric\\)", mixed_note))
    expect_true(grepl("Holm \\(Dunn's test and categorical comparisons\\)", mixed_note))
    df_mix_ph <- as.data.frame(res_mixed_td$postHoc)
    expect_false(is.na(df_mix_ph$p_adj[df_mix_ph$var == "norm_v"][1]))
    expect_true(any(grepl("Tukey HSD adjustment", res_mixed_td$postHoc$getCell(rowKey = "ph_norm_v_1", col = "test")$footnotes)))
    expect_true(any(grepl("Dunn's test with Holm", res_mixed_td$postHoc$getCell(rowKey = "ph_skew_v_1", col = "test")$footnotes)))
    expect_true(any(grepl("Pairwise categorical test with Holm", res_mixed_td$postHoc$getCell(rowKey = "ph_cat_v_1", col = "test")$footnotes)))

    res_cat_dscf <- mTAB1_fn(
        data = df,
        vars = "stage",
        group = "group3",
        showPostHoc = TRUE,
        postHocMethod = "dscf"
    )
    cat_dscf_note <- res_cat_dscf$postHoc$notes[["method_note"]]$note
    expect_true(grepl("Holm \\(categorical comparisons\\)", cat_dscf_note))
    expect_false(grepl("Games", cat_dscf_note))
    expect_false(grepl("DSCF", cat_dscf_note))
    expect_true(any(grepl("Pairwise categorical test with Holm", res_cat_dscf$postHoc$getCell(rowKey = "ph_stage_1", col = "test")$footnotes)))
})

test_that("mTAB1 Direction 4.4 i18n format templates translate cleanly in EN and RU", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mtab1\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    en_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "^en\\.json$", full.names = TRUE)
    ru_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "^ru\\.json$", full.names = TRUE)
    expect_true(length(en_path) >= 1 && length(ru_path) >= 1)

    en_def <- jsonlite::read_json(en_path[1])
    ru_def <- jsonlite::read_json(ru_path[1])
    tr_en <- jmvcore:::Translator$new(en_def)
    tr_ru <- jmvcore:::Translator$new(ru_def)

    keys_44 <- c(
        "<b>Continuous variables</b>: automatic normality audit (Shapiro-Wilk) selects Mean ± SD (parametric) or Median\u00A0[Q1; Q3] (non-parametric).",
        "<b>Categorical variables</b>: summarized as n (%) with automatic Chi-square or Fisher's exact test when expected cell counts < 5.",
        "<b>Group comparisons</b>: Two-sample Student/Welch t, Mann-Whitney U, One-way/Welch ANOVA, Kruskal-Wallis, and Standardized Mean Difference (SMD).",
        "Overall (N = {n})",
        "{group} (N = {n})",
        "N = {n}",
        "{group1} vs {group2}"
    )
    for (k in keys_44) {
        expect_true(nzchar(tr_en$translate(k)), info = k)
        expect_false(identical(tr_ru$translate(k), k) && grepl("[A-Za-z]{4,}", gsub("\\{[^}]+\\}|</?b>|Mean|SD|SMD|ANOVA|Median", "", k)), info = k)
    }
    expect_identical(jmvcore::format(tr_ru$translate("Overall (N = {n})"), n = 42), "Всего (N = 42)")
    expect_identical(jmvcore::format(tr_ru$translate("{group1} vs {group2}"), group1 = "A", group2 = "B"), "A против B")

    df_t <- data.frame(
        g = factor(rep(c("A", "B", "C"), each = 6)),
        x = c(1:6, 11:16, 21:26),
        c = factor(c("Yes", "No", "Yes", "Yes", "No", "No", "Yes", "No", "Yes", "No", "Yes", "No", "No", "Yes", "Yes", "No", "No", "Yes"))
    )
    res_t <- mTAB1(data = df_t, vars = c("x", "c"), group = "g", showPostHoc = TRUE)
    expect_identical(res_t$tab1$getColumn("total")$title, "Overall (N = 18)")
    expect_identical(res_t$tab1$getColumn("grp_1")$title, "A (N = 6)")
    ph_df <- as.data.frame(res_t$postHoc)
    expect_true("A vs B" %in% ph_df$comp)
    tab_df <- as.data.frame(res_t$tab1)
    expect_true("N = 18" %in% tab_df$total[tab_df$var == "c"])
})

test_that("mTAB1 postHoc table and plot brackets match exactly (including DSCF with ties and stacked bars)", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mtab1\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(101)
    # Skewed data with many tied values across 3 groups to exercise DSCF tie correction
    df_ph <- data.frame(
        g = factor(rep(c("G1", "G2", "G3"), each = 10), levels = c("G1", "G2", "G3")),
        x_tied = c(
            c(1, 1, 2, 2, 2, 3, 3, 4, 4, 5),
            c(2, 2, 3, 3, 4, 4, 5, 5, 6, 7),
            c(6, 6, 7, 7, 8, 8, 9, 9, 10, 12)
        ),
        cat_var = factor(c(
            rep("Low", 8), rep("High", 2),
            rep("Low", 5), rep("High", 5),
            rep("Low", 1), rep("High", 9)
        ), levels = c("Low", "High"))
    )

    res_dscf <- mTAB1(
        data = df_ph,
        vars = "x_tied",
        group = "g",
        method = "nonparam",
        showPostHoc = TRUE,
        postHocMethod = "dscf",
        showPlot = TRUE,
        plotSignif = TRUE
    )
    ph_tbl <- as.data.frame(res_dscf$postHoc)
    st_cont <- res_dscf$plots$get("x_tied")$state
    expect_true(!is.null(st_cont$stat$post_hoc))
    expect_equal(
        sapply(st_cont$stat$post_hoc, function(item) item$p_adj),
        ph_tbl$p_adj,
        tolerance = 1e-12
    )
    expect_true(all(is.finite(ph_tbl$p_adj) & ph_tbl$p_adj >= 0 & ph_tbl$p_adj <= 1))

    tmp_cont <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_cont), add = TRUE)
    expect_no_error(res_dscf$plots$get("x_tied")$saveAs(tmp_cont))
    expect_true(file.exists(tmp_cont) && file.info(tmp_cont)$size > 500)

    # Stacked percentage bar plot with 3 groups and pairwise significance brackets
    res_cat <- mTAB1(
        data = df_ph,
        vars = "cat_var",
        group = "g",
        showPostHoc = TRUE,
        postHocMethod = "holm",
        showPlot = TRUE,
        plotTypeCat = "bar_pct",
        plotSignif = TRUE
    )
    ph_cat <- as.data.frame(res_cat$postHoc)
    st_cat <- res_cat$plots$get("cat_var")$state
    expect_true(!is.null(st_cat$stat$post_hoc))
    expect_equal(
        sapply(st_cat$stat$post_hoc, function(item) item$p_adj),
        ph_cat$p_adj,
        tolerance = 1e-12
    )

    tmp_cat <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_cat), add = TRUE)
    expect_no_error(res_cat$plots$get("cat_var")$saveAs(tmp_cat))
    expect_true(file.exists(tmp_cat) && file.info(tmp_cat)$size > 500)
})

test_that("mTAB1 Direction 4.6: ordered factors (nominal disclosure + trend tests) and conditional citations", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mtab1\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    # 1. Ordinal disclosure footnote under ordTest = "nominal" (default)
    set.seed(101)
    df_ord <- data.frame(
        grp2 = factor(rep(c("Ctrl", "Trt"), each = 20)),
        grp3 = factor(rep(c("G1", "G2", "G3"), each = 14))[1:40],
        grp_ord = ordered(c(rep("Low", 13), rep("Med", 13), rep("High", 14)), levels = c("Low", "Med", "High")),
        sev = ordered(c(rep("Mild", 14), rep("Mod", 12), rep("Severe", 14)), levels = c("Mild", "Mod", "Severe")),
        nom3 = factor(rep(c("A", "B", "C"), length.out = 40)),
        x_skew = c(rexp(20, 0.2), rexp(20, 0.05) + 5)
    )

    res_nom <- mTAB1(
        data = df_ord, vars = "sev", group = "grp2",
        ordTest = "nominal", showSmd = FALSE, showPostHoc = FALSE,
        showStat = TRUE, showTestName = TRUE
    )
    expect_true("ord_note" %in% names(res_nom$tab1$notes))
    expect_match(res_nom$tab1$notes[["ord_note"]]$note, "nominal tests")
    expect_false("austin2009" %in% res_nom$getRefs(recurse = TRUE))

    # 2. ordTest = "trend": ordered x binary -> Linear-by-Linear trend M^2 = (N-1)*cor(r,c)^2, df = 1
    res_trend_bin <- mTAB1(
        data = df_ord, vars = "sev", group = "grp2",
        ordTest = "trend", showSmd = TRUE, showPostHoc = FALSE,
        showStat = TRUE, showTestName = TRUE
    )
    tab_bin <- res_trend_bin$tab1$asDF
    r_sc <- as.numeric(df_ord$sev)
    c_sc <- as.numeric(df_ord$grp2)
    exp_m2 <- (nrow(df_ord) - 1) * (stats::cor(r_sc, c_sc)^2)
    exp_p  <- stats::pchisq(exp_m2, df = 1, lower.tail = FALSE)
    expect_identical(tab_bin$test[1], "Linear-by-linear trend")
    expect_equal(tab_bin$df[1], 1)
    expect_equal(tab_bin$stat[1], exp_m2, tolerance = 1e-10)
    expect_equal(tab_bin$p[1], exp_p, tolerance = 1e-10)
    expect_match(res_trend_bin$tab1$notes[["ord_note"]]$note, "Linear-by-Linear")
    expect_true("austin2009" %in% res_trend_bin$getRefs(recurse = TRUE))

    # 3. ordTest = "trend": ordered x ordered >=3 -> Linear-by-Linear trend df = 1
    res_trend_oo <- mTAB1(
        data = df_ord, vars = "sev", group = "grp_ord",
        ordTest = "trend", showStat = TRUE, showTestName = TRUE
    )
    tab_oo <- res_trend_oo$tab1$asDF
    exp_m2_oo <- (nrow(df_ord) - 1) * (stats::cor(as.numeric(df_ord$sev), as.numeric(df_ord$grp_ord))^2)
    expect_identical(tab_oo$test[1], "Linear-by-linear trend")
    expect_equal(tab_oo$df[1], 1)
    expect_equal(tab_oo$stat[1], exp_m2_oo, tolerance = 1e-10)

    # 4. ordTest = "trend": ordered row x unordered >=3 groups -> Kruskal-Wallis (ordinal)
    res_trend_kw <- mTAB1(
        data = df_ord, vars = "sev", group = "grp3",
        ordTest = "trend", showStat = TRUE, showTestName = TRUE
    )
    tab_kw <- res_trend_kw$tab1$asDF
    exp_kw <- stats::kruskal.test(as.numeric(df_ord$sev) ~ factor(df_ord$grp3))
    expect_identical(tab_kw$test[1], "Kruskal-Wallis (ordinal)")
    expect_equal(tab_kw$stat[1], as.numeric(exp_kw$statistic), tolerance = 1e-10)
    expect_equal(tab_kw$p[1], exp_kw$p.value, tolerance = 1e-10)
    expect_match(res_trend_kw$tab1$notes[["ord_note"]]$note, "Kruskal-Wallis test on integer level scores")

    # 5. ordTest = "trend": nominal >=3 row x ordered group -> unordered contingency fallback + note
    res_trend_fb <- mTAB1(
        data = df_ord, vars = "nom3", group = "grp_ord",
        ordTest = "trend", showStat = TRUE, showTestName = TRUE
    )
    expect_match(res_trend_fb$tab1$notes[["ord_note"]]$note, "fell back to unordered contingency tests")

    # 6. Conditional post-hoc citations (Games-Howell, DSCF, Dunn)
    df_ph <- data.frame(
        g3 = factor(rep(c("G1", "G2", "G3"), each = 15)),
        y_norm = c(rnorm(15, 10, 1), rnorm(15, 12, 1), rnorm(15, 15, 1)),
        y_skew = c(rexp(15, 1), rexp(15, 0.3) + 2, rexp(15, 0.1) + 5)
    )
    res_holm <- mTAB1(data = df_ph, vars = c("y_norm", "y_skew"), group = "g3",
                      showPostHoc = TRUE, postHocMethod = "holm", method = "nonparam")
    expect_false(any(c("games1976", "dwass1960", "steel1960", "critchlow1991", "dunn1964") %in% res_holm$getRefs(recurse = TRUE)))

    res_dscf_np <- mTAB1(data = df_ph, vars = "y_skew", group = "g3",
                         showPostHoc = TRUE, postHocMethod = "dscf", method = "nonparam")
    refs_dscf_np <- res_dscf_np$getRefs(recurse = TRUE)
    expect_true(all(c("dwass1960", "steel1960", "critchlow1991") %in% refs_dscf_np))
    expect_false("games1976" %in% refs_dscf_np)
    expect_false("dunn1964" %in% refs_dscf_np)

    res_gh_p <- mTAB1(data = df_ph, vars = "y_norm", group = "g3",
                      showPostHoc = TRUE, postHocMethod = "dscf", method = "param")
    refs_gh_p <- res_gh_p$getRefs(recurse = TRUE)
    expect_true("games1976" %in% refs_gh_p)
    expect_false("dwass1960" %in% refs_gh_p)

    res_dunn <- mTAB1(data = df_ph, vars = "y_skew", group = "g3",
                      showPostHoc = TRUE, postHocMethod = "tukey_dunn", method = "nonparam")
    refs_dunn <- res_dunn$getRefs(recurse = TRUE)
    expect_true("dunn1964" %in% refs_dunn)
    expect_false("games1976" %in% refs_dunn)
})

test_that("mTAB1 extended categorical plot types render cleanly, honor pctType/labels, and preserve stats", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    i18n_env <- getFromNamespace(".i18n", "jmvcore")
    json_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "en.json$", full.names = TRUE)
    if (length(json_path) > 0) {
        if (!"jYS" %in% names(i18n_env)) i18n_env[["jYS"]] <- new.env()
        i18n_env[["jYS"]][["en"]] <- jsonlite::read_json(json_path[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mtab1\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(2026)
    n <- 120
    df_cat <- data.frame(
        grp2 = factor(sample(c("Control", "Treatment"), n, replace = TRUE, prob = c(0.4, 0.6))),
        grp3 = factor(sample(c("Arm A", "Arm B", "Arm C"), n, replace = TRUE, prob = c(0.3, 0.4, 0.3))),
        sev = ordered(sample(c("Mild", "Moderate", "Severe"), n, replace = TRUE, prob = c(0.25, 0.45, 0.30)),
                      levels = c("Mild", "Moderate", "Severe")),
        smoker = sample(c(0, 1), n, replace = TRUE, prob = c(0.65, 0.35)),
        stringsAsFactors = FALSE
    )

    cat_types <- c("bar", "bar_grouped_pct", "bar_stacked", "bar_pct",
                   "lollipop", "mosaic", "donut", "balloon")

    # 1. Verify PNG rendering across ungrouped, 2-group, and 3-group + signif + post-hoc
    for (pt in cat_types) {
        tmp1 <- tempfile(fileext = ".png")
        tmp2 <- tempfile(fileext = ".png")
        tmp3 <- tempfile(fileext = ".png")
        on.exit(unlink(c(tmp1, tmp2, tmp3)), add = TRUE)

        res_nogrp <- mTAB1(data = df_cat, vars = "sev", group = NULL,
                           showPlot = TRUE, plotTypeCat = pt, plotCatLabels = TRUE)
        expect_no_error(res_nogrp$plots$get("sev")$saveAs(tmp1))
        expect_true(file.exists(tmp1) && file.info(tmp1)$size > 1000)

        res_grp2 <- mTAB1(data = df_cat, vars = "smoker", group = "grp2",
                          showPlot = TRUE, plotTypeCat = pt, pctType = "row",
                          plotCatLabels = TRUE, plotSignif = TRUE)
        expect_no_error(res_grp2$plots$get("smoker")$saveAs(tmp2))
        expect_true(file.exists(tmp2) && file.info(tmp2)$size > 1000)

        res_grp3 <- mTAB1(data = df_cat, vars = "sev", group = "grp3",
                          showPlot = TRUE, plotTypeCat = pt, pctType = "col",
                          plotCatLabels = FALSE, plotSignif = TRUE, showPostHoc = TRUE)
        expect_no_error(res_grp3$plots$get("sev")$saveAs(tmp3))
        expect_true(file.exists(tmp3) && file.info(tmp3)$size > 1000)
    }

    # 2. Verify mathematical invariants of .buildCatPlotData (pct_col, pct_row, std_res, ordered levels)
    opts_col <- mTAB1Options$new(vars = "sev", group = "grp3", showPlot = TRUE,
                                 plotTypeCat = "balloon", pctType = "col", plotCatLabels = TRUE)
    an_col <- mTAB1Class$new(options = opts_col, data = df_cat)
    an_col$run()
    priv <- an_col$.__enclos_env__$private
    df_pair <- data.frame(Category = df_cat$sev, Group = df_cat$grp3)

    d_col <- priv$.buildCatPlotData(df_pair, TRUE, "col")
    d_row <- priv$.buildCatPlotData(df_pair, TRUE, "row")

    expect_true(is.ordered(d_col$Category))
    expect_identical(levels(d_col$Category), c("Mild", "Moderate", "Severe"))
    expect_equal(as.numeric(tapply(d_col$pct, d_col$Group, sum)), rep(100, 3), tolerance = 1e-10)
    expect_equal(as.numeric(tapply(d_row$pct, d_row$Category, sum)), rep(100, 3), tolerance = 1e-10)

    tab_ref <- table(df_cat$sev, df_cat$grp3)
    chi_ref <- suppressWarnings(stats::chisq.test(tab_ref))
    mat_got <- matrix(d_col$std_res, nrow = 3, ncol = 3)
    expect_equal(as.numeric(mat_got), as.numeric(chi_ref$stdres), tolerance = 1e-12)

    # 3. Verify plotCatLabels toggle adds/removes value label layers & pctType changes values
    has_text_layer <- function(p) {
        any(vapply(p$layers, function(ly) {
            inherits(ly$geom, "GeomText") || inherits(ly$geom, "GeomTextRepel")
        }, logical(1)))
    }
    opts_nolbl <- mTAB1Options$new(vars = "sev", group = "grp3", showPlot = TRUE,
                                   plotTypeCat = "mosaic", pctType = "row", plotCatLabels = FALSE)
    an_nolbl <- mTAB1Class$new(options = opts_nolbl, data = df_cat)
    an_nolbl$run()
    priv_nolbl <- an_nolbl$.__enclos_env__$private

    for (pt_chk in c("bar_grouped_pct", "bar_stacked", "bar_pct", "lollipop", "mosaic")) {
        p_yes <- priv$.plotCategoricalVar(df_cat$sev, pt_chk, "sev", "grp3", TRUE,
                                          priv$plot_stats_map[["sev"]], ".", NULL, NULL)
        p_no  <- priv_nolbl$.plotCategoricalVar(df_cat$sev, pt_chk, "sev", "grp3", TRUE,
                                                priv_nolbl$plot_stats_map[["sev"]], ".", NULL, NULL)
        expect_true(has_text_layer(p_yes))
        expect_false(has_text_layer(p_no))
    }

    # Donut keeps center "N = ..." annotation even when value slice labels are off (so layer count drops)
    gg_jmv_chk <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "jmv"))[[1]]
    p_donut_yes <- priv$.plotCategoricalVar(df_cat$sev, "donut", "sev", "grp3", TRUE,
                                            priv$plot_stats_map[["sev"]], ".", gg_jmv_chk, NULL)
    p_donut_no  <- priv_nolbl$.plotCategoricalVar(df_cat$sev, "donut", "sev", "grp3", TRUE,
                                                  priv_nolbl$plot_stats_map[["sev"]], ".", gg_jmv_chk, NULL)
    expect_gt(length(p_donut_yes$layers), length(p_donut_no$layers))
    # Verify polar axis leaf elements are explicitly blanked even after jamovi ggtheme override
    for (el_nm in c("axis.text.x", "axis.text.y", "axis.text.theta", "axis.text.r",
                    "axis.title.x", "axis.title.y", "axis.ticks.theta", "axis.ticks.r")) {
        expect_true(inherits(p_donut_yes$theme[[el_nm]], "element_blank"), info = el_nm)
    }
    expect_true(inherits(p_donut_yes$theme[["strip.text.x"]], "element_text"))

    # Narrow 5% slice uses GeomLabel pill cleanly while wide slices use GeomText
    df_narrow <- data.frame(
        g = factor(rep(c("G1", "G2"), each = 100)),
        c = factor(c(rep("A", 50), rep("B", 45), rep("C", 5), rep("A", 40), rep("B", 54), rep("C", 6)))
    )
    an_nr <- mTAB1Class$new(options = mTAB1Options$new(vars = "c", group = "g", showPlot = TRUE, plotTypeCat = "donut", plotCatLabels = TRUE), data = df_narrow)
    an_nr$run()
    p_nr <- an_nr$.__enclos_env__$private$.plotCategoricalVar(df_narrow$c, "donut", "c", "g", TRUE, an_nr$.__enclos_env__$private$plot_stats_map[["c"]], ".", gg_jmv_chk, NULL)
    expect_true(any(vapply(p_nr$layers, function(ly) inherits(ly$geom, "GeomLabel"), logical(1))))

    # Balloon scales circle sizes up for compact grids and uses well-proportioned colorbar typography
    p_bal <- priv$.plotCategoricalVar(df_cat$sev, "balloon", "sev", "grp3", TRUE,
                                     priv$plot_stats_map[["sev"]], ".", gg_jmv_chk, NULL)
    sz_sc <- p_bal$scales$get_scales("size")
    expect_gte(sz_sc$palette(1), 20)
    expect_lte(p_bal$theme$legend.text$size, 10)
    fill_sc <- p_bal$scales$get_scales("fill")
    expect_s3_class(fill_sc$guide, "GuideColourbar")

    # Lollipop keeps readable label sizes (>= 3.5) and offsets text cleanly past circle centers
    p_lol_3 <- priv$.plotCategoricalVar(df_cat$sev, "lollipop", "sev", "grp3", TRUE,
                                       priv$plot_stats_map[["sev"]], ".", gg_jmv_chk, NULL)
    lol_txt_idx <- which(vapply(p_lol_3$layers, function(ly) inherits(ly$geom, "GeomText"), logical(1)))[1]
    pt_idx <- which(vapply(p_lol_3$layers, function(ly) inherits(ly$geom, "GeomPoint"), logical(1)))[1]
    lol_txt_3 <- p_lol_3$layers[[lol_txt_idx]]
    expect_gte(lol_txt_3$aes_params$size, 3.5)
    expect_equal(lol_txt_3$aes_params$hjust, 0)
    built_lol <- ggplot2::ggplot_build(p_lol_3)
    expect_true(all(built_lol$data[[lol_txt_idx]]$x > built_lol$data[[pt_idx]]$x + 0.03))

    an_lol2 <- mTAB1Class$new(options = mTAB1Options$new(vars = "smoker", group = "grp2", showPlot = TRUE, plotTypeCat = "lollipop", plotCatLabels = TRUE), data = df_cat)
    an_lol2$run()
    priv_lol2 <- an_lol2$.__enclos_env__$private
    p_lol_2 <- priv_lol2$.plotCategoricalVar(df_cat$smoker, "lollipop", "smoker", "grp2", TRUE,
                                             priv_lol2$plot_stats_map[["smoker"]], ".", gg_jmv_chk, NULL)
    lol_rep <- Filter(function(ly) inherits(ly$geom, "GeomTextRepel"), p_lol_2$layers)[[1]]
    expect_gte(lol_rep$aes_params$size, 3.5)

    # 4. Sparse 0-cell & comma OutDec formatting + legacy plotType compatibility
    df_sparse <- df_cat
    df_sparse$sev[df_sparse$grp3 == "Arm A" & df_sparse$sev == "Severe"] <- "Mild"
    old_dec <- getOption("OutDec")
    options(OutDec = ",")
    on.exit(options(OutDec = old_dec), add = TRUE)

    for (pt_edge in c("mosaic", "donut", "balloon", "lollipop")) {
        tmp_sp <- tempfile(fileext = ".png")
        on.exit(unlink(tmp_sp), add = TRUE)
        res_sp <- mTAB1(data = df_sparse, vars = "sev", group = "grp3",
                        showPlot = TRUE, plotType = pt_edge, plotCatLabels = TRUE,
                        plotSignif = TRUE, pctType = "row")
        expect_no_error(res_sp$plots$get("sev")$saveAs(tmp_sp))
        expect_true(file.exists(tmp_sp) && file.info(tmp_sp)$size > 1000)
    }
})

test_that("mTAB1 pre-populates rows in 0-row .init(), reconciles empty levels, and handles 3-group SMD edge cases", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mtab1\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    # 1. Jamovi 0-row .init() pre-populates tab1, normAudit, and postHoc before .run()
    df_full <- data.frame(
        age = c(20, 22, 24, 30, 32, 34, 40, 42, 44),
        sex = factor(c("M", "F", "M", "F", "M", "F", "M", "F", "M"), levels = c("M", "F")),
        grp = factor(rep(c("A", "B", "C"), each = 3), levels = c("A", "B", "C"))
    )
    opts_init <- mTAB1Options$new(
        vars = c("age", "sex"),
        group = "grp",
        showNormAudit = TRUE,
        showPostHoc = TRUE,
        showSmd = TRUE
    )
    an_0 <- mTAB1Class$new(options = opts_init, data = NULL)
    an_0$.setReadDatasetHeaderSource(function(v) df_full[0, unlist(v), drop = FALSE])
    an_0$.setReadDatasetSource(function(v) df_full[, unlist(v), drop = FALSE])
    an_0$init()
    an_0$postInit()

    expect_equal(an_0$results$tab1$rowCount, 4L)
    expect_equal(an_0$results$normAudit$rowCount, 4L)
    expect_equal(an_0$results$postHoc$rowCount, 6L)
    expect_identical(as.character(unlist(an_0$results$tab1$rowKeys)), c("var_age", "var_sex", "var_sex_lvl_M", "var_sex_lvl_F"))

    init_keys_before <- an_0$results$tab1$rowKeys
    an_0$run(noThrow = FALSE)
    expect_identical(an_0$results$tab1$rowKeys, init_keys_before)
    expect_equal(an_0$results$tab1$rowCount, 4L)

    # 2. Unused metadata factor level is pre-populated in .init() and removed in .run() when empty
    df_empty_lvl <- data.frame(
        age = c(20, 22, 24, 30, 32, 34),
        sex = factor(c("M", "F", "M", "F", "M", "F"), levels = c("M", "F", "Ghost")),
        grp = factor(rep(c("A", "B"), each = 3), levels = c("A", "B"))
    )
    opts_ghost <- mTAB1Options$new(vars = c("age", "sex"), group = "grp")
    an_ghost <- mTAB1Class$new(options = opts_ghost, data = NULL)
    an_ghost$.setReadDatasetHeaderSource(function(v) df_empty_lvl[0, unlist(v), drop = FALSE])
    an_ghost$.setReadDatasetSource(function(v) df_empty_lvl[, unlist(v), drop = FALSE])
    an_ghost$init()
    an_ghost$postInit()
    expect_equal(an_ghost$results$tab1$rowCount, 5L)
    expect_true("var_sex_lvl_Ghost" %in% as.character(unlist(an_ghost$results$tab1$rowKeys)))

    an_ghost$run(noThrow = FALSE)
    expect_equal(an_ghost$results$tab1$rowCount, 4L)
    expect_false("var_sex_lvl_Ghost" %in% as.character(unlist(an_ghost$results$tab1$rowKeys)))

    # 3. 3-group categorical SMD: one separated pair yields NA + footnote, while shared-zero-level pair stays finite
    df_3g <- data.frame(
        grp = factor(c(rep("A", 10), rep("B", 10), rep("C", 10))),
        sep_one_pair = factor(c(rep("No", 10), rep("No", 10), rep("Yes", 10))),
        shared_zero = factor(c(rep("I", 5), rep("II", 5),
                               rep("I", 2), rep("II", 8),
                               rep("I", 3), rep("II", 3), rep("III", 4)))
    )
    res_3g <- mTAB1(data = df_3g, vars = c("sep_one_pair", "shared_zero"), group = "grp", showSmd = TRUE)
    tab_3g <- as.data.frame(res_3g$tab1)
    expect_true(is.na(tab_3g$smd[tab_3g$var == "sep_one_pair"][1]))
    expect_true(any(grepl("complete separation", res_3g$tab1$getCell(rowKey = "var_sep_one_pair", col = "smd")$footnotes)))
    sz_smd <- tab_3g$smd[tab_3g$var == "shared_zero"][1]
    expect_true(is.numeric(sz_smd) && is.finite(sz_smd) && sz_smd > 0)
})

test_that("mTAB1 Step 2: numeric postHoc stat, normAudit decisions, scale digits, decSymbol, .with_seed, plot droplevels, and YAML", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mtab1\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    # 1. normAudit: Overall blank with groups, forced method wording, small-group footnote, numeric postHoc stat
    set.seed(12)
    df_aud <- data.frame(
        g = factor(c(rep("G1", 10), rep("G2", 10), rep("Tiny", 2)), levels = c("G1", "G2", "Tiny")),
        x = c(rnorm(10, 0, 1), rnorm(10, 5, 1), 2.1, 2.2)
    )
    res_param <- mTAB1(data = df_aud, vars = "x", group = "g", method = "param", showNormAudit = TRUE, showPostHoc = TRUE)
    aud_df <- as.data.frame(res_param$normAudit)
    dec_overall <- aud_df$decision[aud_df$grp == "Overall"]
    expect_true(is.na(dec_overall) || identical(dec_overall, ""))
    expect_true(all(aud_df$decision[aud_df$grp != "Overall"] %in% c("Normal", "Non-normal")))
    expect_true("small_groups_note" %in% names(res_param$normAudit$notes))
    expect_match(res_param$normAudit$notes[["small_groups_note"]]$note, "Tiny: n = 2")

    ph_df <- as.data.frame(res_param$postHoc)
    expect_true("stat_name" %in% names(ph_df))
    expect_true(is.numeric(ph_df$stat))
    expect_true(all(ph_df$stat_name %in% c("t", "W", "q", "z", "χ²", "")))

    # 2. Small-scale precision (troponin-like values) and decSymbol comma handling
    df_trop <- data.frame(
        grp = factor(c(rep("Ctrl", 6), rep("Case", 6))),
        trop = c(0.004, 0.008, 0.010, 0.012, 0.016, 0.020,
                 0.012, 0.014, 0.018, 0.022, 0.026, 0.030)
    )
    res_trop <- mTAB1(data = df_trop, vars = "trop", group = "grp", method = "nonparam")
    tab_trop <- as.data.frame(res_trop$tab1)
    expect_match(tab_trop$total[1], "0\\.013|0\\.015")
    expect_true(all(nchar(sub(".*\\.", "", unlist(regmatches(tab_trop$total[1], gregexpr("[0-9]+\\.[0-9]+", tab_trop$total[1]))))) >= 3L))

    old_outdec <- getOption("OutDec")
    on.exit(options(OutDec = old_outdec), add = TRUE)
    options(OutDec = ",")
    res_comma <- mTAB1(data = df_trop, vars = "trop", group = "grp", method = "nonparam")
    expect_match(as.data.frame(res_comma$tab1)$total[1], ",")
    options(OutDec = old_outdec)

    # Also verify self$options$decSymbol / get("decSymbol") takes precedence over OutDec = "."
    opts_dec <- mTAB1Options$new(vars = "trop", group = "grp", method = "nonparam")
    opts_dec$.addOption(jmvcore::OptionList$new("decSymbol", ",", options = list(".", ",")))
    an_dec <- mTAB1Class$new(options = opts_dec, data = df_trop)
    an_dec$init()
    an_dec$run(noThrow = FALSE)
    expect_equal(an_dec$.__enclos_env__$private$.getDecSymbol(), ",")
    expect_match(as.data.frame(an_dec$results$tab1)$total[1], ",")

    # 3. Large sample (>5000) Shapiro in .run preserves caller .Random.seed
    set.seed(505)
    df_big <- data.frame(x = rnorm(5200))
    invisible(runif(1))
    seed_before <- .Random.seed
    res_big <- mTAB1(data = df_big, vars = "x", group = NULL, showNormAudit = TRUE)
    expect_identical(.Random.seed, seed_before)

    # 4. Continuous plot drops empty group levels so bracket spans active levels (1..2, not 1..3)
    df_plot_empty <- data.frame(
        g = factor(c(rep("A", 8), rep("B", 8)), levels = c("A", "B", "Ghost")),
        y = c(rnorm(8, 10, 1), rnorm(8, 14, 1))
    )
    an_pl <- mTAB1Class$new(
        options = mTAB1Options$new(vars = "y", group = "g", showPlot = TRUE, plotSignif = TRUE),
        data = df_plot_empty
    )
    an_pl$init()
    an_pl$run(noThrow = FALSE)
    priv_pl <- an_pl$.__enclos_env__$private
    p_cont <- priv_pl$.plotContinuousVar(
        vec = df_plot_empty$y, plot_type = "box_clean", plotVar = "y",
        group_name = "g", has_group = TRUE,
        stat_info = an_pl$results$plots$get("y")$state$stat,
        dec_sym = ".", ggtheme = NULL, theme = NULL
    )
    expect_equal(levels(p_cont$data$x), c("A", "B"))
    path_layers <- Filter(function(l) inherits(l$geom, "GeomPath"), p_cont$layers)
    expect_true(length(path_layers) >= 1L)
    expect_equal(max(path_layers[[1]]$data$x), 2)

    # 5. Panel & results YAML checks for flag, varEqual, postHoc stat numeric, and normAudit clearWith
    uyaml_path <- if (file.exists("jamovi/mtab1.u.yaml")) "jamovi/mtab1.u.yaml" else "../../jamovi/mtab1.u.yaml"
    ryaml_path <- if (file.exists("jamovi/mtab1.r.yaml")) "jamovi/mtab1.r.yaml" else "../../jamovi/mtab1.r.yaml"
    uyaml_txt <- paste(readLines(uyaml_path, encoding = "UTF-8"), collapse = "\n")
    expect_match(uyaml_txt, "name:\\s*flag[\\s\\S]*?enable:\\s*\\(showPval \\|\\| !padjust:none \\|\\| \\(group && showPostHoc\\)\\)", perl = TRUE)
    expect_match(uyaml_txt, "name:\\s*varEqual\\s*\\n\\s*enable:\\s*\\(!method:nonparam\\)", perl = TRUE)

    ryaml_obj <- yaml::yaml.load_file(ryaml_path)
    items_by_name <- setNames(ryaml_obj$items, vapply(ryaml_obj$items, `[[`, "", "name"))
    expect_true("method" %in% items_by_name$normAudit$clearWith)
    ph_cols <- setNames(items_by_name$postHoc$columns, vapply(items_by_name$postHoc$columns, `[[`, "", "name"))
    expect_equal(ph_cols$stat_name$type, "text")
    expect_equal(ph_cols$stat$type, "number")
})



