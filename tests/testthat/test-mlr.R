test_that("mLR works and supports refLevel, deterministic seed, and filtered row predictions", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mlr\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mLR_fn <- mLR

    set.seed(42)
    df <- data.frame(
        y = as.factor(sample(c("A", "B"), 100, replace = TRUE)),
        x1 = rnorm(100),
        x2 = rnorm(100),
        x3 = rnorm(100)
    )
    
    # 1. Test basic mLR (Logistic Regression)
    res <- mLR_fn(
        data = df,
        dep = "y",
        refLevel = "A",
        covs = c("x1", "x2", "x3"),
        factors = NULL,
        group = NULL,
        selgroup = NULL,
        method = "manual",
        partition = "kfold",
        cv_folds = 3,
        show_formula = TRUE
    )
    
    expect_s3_class(res, "mLRResults")
    expect_s3_class(res$infoTable, "Table")
    expect_s3_class(res$coeffTable, "Table")
    expect_s3_class(res$formulaHtml, "Html")
    expect_false("post_selection_note" %in% names(res$coeffTable$notes))
    
    # 2. Test ElasticNet and holdout validation with seed reproducibility (Item 6)
    res_elastic1 <- mLR_fn(
        data = df,
        dep = "y",
        refLevel = "A",
        covs = c("x1", "x2", "x3"),
        factors = NULL,
        group = NULL,
        selgroup = NULL,
        method = "elastic",
        elastic_alpha = 0.5,
        partition = "holdout",
        val_split = 30,
        seed = 123
    )
    
    res_elastic2 <- mLR_fn(
        data = df,
        dep = "y",
        refLevel = "A",
        covs = c("x1", "x2", "x3"),
        factors = NULL,
        group = NULL,
        selgroup = NULL,
        method = "elastic",
        elastic_alpha = 0.5,
        partition = "holdout",
        val_split = 30,
        seed = 123
    )
    
    expect_s3_class(res_elastic1, "mLRResults")
    expect_s3_class(res_elastic2, "mLRResults")
    df_coef1 <- res_elastic1$coeffTable$asDF
    df_coef2 <- res_elastic2$coeffTable$asDF
    expect_equal(df_coef1$estimate, df_coef2$estimate)
    expect_true("post_selection_note" %in% names(res_elastic1$coeffTable$notes))
    expect_match(res_elastic1$coeffTable$notes[["post_selection_note"]]$note, "Post-selection inference")

    # 3. Test saving predictions with missing/filtered rows (Item 3)
    df_filtered <- df
    df_filtered$x1[1:10] <- NA # First 10 rows excluded as incomplete cases
    opts <- mLROptions$new(
        dep = "y",
        refLevel = "A",
        covs = c("x1", "x2")
    )
    opt_pc <- opts$option("predClass")
    opt_pc$value <- list(value = TRUE)
    opt_pp <- opts$option("predProb")
    opt_pp$value <- list(value = TRUE)

    analysis <- mLRClass$new(options = opts, data = df_filtered)
    analysis$run()
    
    expect_true(analysis$results$predClass$isFilled())
    expect_true(analysis$results$predProb$isFilled())
})

test_that("mLR supports Firth's penalized likelihood", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mlr\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mLR_fn <- mLR

    df_sep <- data.frame(
        y = factor(c(rep("0", 15), rep("1", 15))),
        x = c(seq(-15, -1), seq(1, 15))
    )

    if (requireNamespace("logistf", quietly = TRUE)) {
        res <- mLR_fn(
            data = df_sep,
            dep = "y",
            refLevel = "0",
            covs = "x",
            factors = NULL,
            group = NULL,
            selgroup = NULL,
            firth = TRUE,
            method = "manual",
            partition = "kfold",
            showForest = TRUE
        )
        expect_s3_class(res, "mLRResults")
        coef_df <- res$coeffTable$asDF
        expect_true(all(is.finite(coef_df$est)))
        info_df <- res$infoTable$asDF
        expect_true(grepl("Firth", info_df$selection[1]))
        expect_true(is.numeric(info_df$trainAcc) && is.numeric(info_df$cvAcc) && is.numeric(info_df$trainAuc))
        expect_true("firth_note" %in% names(res$coeffTable$notes))
        expect_match(res$coeffTable$notes[["firth_note"]]$note, "penalized maximum likelihood")
        expect_match(res$coeffTable$notes[["firth_note"]]$note, "signed z-statistics")
        valid_idx <- which(!is.na(coef_df$p) & coef_df$p > 0 & coef_df$p <= 1)
        expect_true(length(valid_idx) > 0)
        expected_z <- sign(coef_df$est[valid_idx]) * sqrt(stats::qchisq(coef_df$p[valid_idx], df = 1, lower.tail = FALSE))
        expect_equal(coef_df$z[valid_idx], expected_z, tolerance = 1e-4)

        # Stepwise with Firth includes firth_step_note
        res_step <- mLR_fn(
            data = infert,
            dep = "case",
            refLevel = "0",
            covs = c("spontaneous", "induced"),
            factors = NULL,
            group = NULL,
            selgroup = NULL,
            firth = TRUE,
            method = "forward",
            partition = "kfold"
        )
        expect_true("firth_step_note" %in% names(res_step$coeffTable$notes))
        expect_true("post_selection_note" %in% names(res_step$coeffTable$notes))

        # Multinomial outcome excludes Firth from infoTable
        df_multi <- data.frame(
            y = factor(c(rep("A", 10), rep("B", 10), rep("C", 10))),
            x = rnorm(30)
        )
        res_multi <- mLR_fn(
            data = df_multi,
            dep = "y",
            refLevel = "A",
            covs = "x",
            factors = NULL,
            group = NULL,
            selgroup = NULL,
            firth = TRUE,
            method = "manual",
            partition = "kfold"
        )
        info_multi <- res_multi$infoTable$asDF
        expect_false(grepl("Firth", info_multi$selection[1]))
    } else {
        expect_error(
            mLR_fn(
                data = df_sep,
                dep = "y",
                refLevel = "0",
                covs = "x",
                factors = NULL,
                group = NULL,
                selgroup = NULL,
                firth = TRUE,
                method = "manual",
                partition = "kfold"
            ),
            "logistf"
        )
    }
})

test_that("mLR and classifier_roc Direction 4.4 i18n AUC templates format cleanly in EN and RU", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
    expect_true(length(r_roc) >= 1)
    source(r_roc[1])

    ru_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "^ru\\.json$", full.names = TRUE)
    en_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "^en\\.json$", full.names = TRUE)
    expect_true(length(en_path) >= 1 && length(ru_path) >= 1)

    tr_en <- jmvcore:::Translator$new(jsonlite::read_json(en_path[1]))
    tr_ru <- jmvcore:::Translator$new(jsonlite::read_json(ru_path[1]))

    templates <- c(
        "{method} + Firth's penalized likelihood",
        "Training (AUC = {auc})",
        "Hold-out Validation (AUC = {auc})",
        "K-Fold CV (AUC = {auc})",
        "K-Fold Cross-Validation (AUC = {auc})",
        "Repeated Stratified CV (AUC = {auc})",
        "Out-of-Bag (AUC = {auc})",
        "{class} (AUC = {auc})"
    )
    ru_translated_expected <- setdiff(templates, c("Out-of-Bag (AUC = {auc})", "{class} (AUC = {auc})"))
    for (tpl in templates) {
        ru_str <- tr_ru$translate(tpl)
        expect_true(nzchar(ru_str), info = tpl)
        if (tpl %in% ru_translated_expected) {
            expect_false(identical(ru_str, tpl), info = tpl)
        }
        formatted <- jmvcore::format(tr_en$translate(tpl), method = "Manual", auc = "0.850", class = "Case")
        expect_false(grepl("\\{", formatted), info = tpl)
    }

    set.seed(11)
    y_bin <- factor(rep(c("Neg", "Pos"), each = 20))
    p_tr <- c(runif(20, 0.1, 0.45), runif(20, 0.55, 0.9))
    p_va <- c(runif(20, 0.15, 0.5), runif(20, 0.5, 0.85))
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    thm <- list(color = c("#333333", "#6B9DE8"), fill = c("#FFFFFF", "#A6C4F1"), palette = "jmv", bw = FALSE)

    for (part in c("holdout", "kfold", "repeated_kfold", "oob")) {
        img <- list(
            state = list(
                type = "binary",
                y = y_bin,
                train_prob = p_tr,
                val_prob = p_va,
                val_y = y_bin,
                cv_prob = p_va,
                cv_y = y_bin,
                oob_prob = p_va,
                oob_y = as.numeric(y_bin == "Pos"),
                y_levels = c("Neg", "Pos"),
                partition = part,
                roc_x = "1spec",
                roc_unit = "ratio",
                show_roc_cut = FALSE
            )
        )
        opts_mock <- list(translate = function(txt, n = 1) tr_ru$translate(txt, n))
        tmp_png <- tempfile(fileext = ".png")
        grDevices::png(tmp_png, width = 500, height = 400)
        ok <- tryCatch(
            .renderClassifierRocPlot(
                image = img, ggtheme = gg_def, theme = thm, options = opts_mock,
                kfoldLabel = opts_mock$translate("K-Fold Cross-Validation (AUC = {auc})")
            ),
            finally = {
                if (grDevices::dev.cur() > 1L) grDevices::dev.off()
                unlink(tmp_png)
            }
        )
        expect_true(isTRUE(ok), info = part)
    }
})

test_that("mLR Direction 4.6: Firth citations are strictly conditional on firth usage", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mlr\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(123)
    df_bin <- data.frame(
        y = factor(c(rep("A", 12), rep("B", 12))),
        x1 = c(rnorm(12, -1), rnorm(12, 1)),
        x2 = rnorm(24)
    )
    res_std <- mLR(data = df_bin, dep = "y", refLevel = "A", covs = c("x1", "x2"),
                   factors = NULL, group = NULL, selgroup = NULL,
                   method = "manual", firth = FALSE)
    refs_std <- res_std$getRefs(recurse = TRUE)
    expect_false("firth1993" %in% refs_std)
    expect_false("logistf" %in% refs_std)

    res_firth <- mLR(data = df_bin, dep = "y", refLevel = "A", covs = c("x1", "x2"),
                     factors = NULL, group = NULL, selgroup = NULL,
                     method = "manual", firth = TRUE)
    refs_firth <- res_firth$getRefs(recurse = TRUE)
    expect_true("firth1993" %in% refs_firth)
    expect_true("logistf" %in% refs_firth)

    df_mult <- data.frame(
        y = factor(rep(c("A", "B", "C"), each = 10)),
        x1 = rnorm(30),
        x2 = rnorm(30)
    )
    res_mult <- mLR(data = df_mult, dep = "y", refLevel = "A", covs = c("x1", "x2"),
                    factors = NULL, group = NULL, selgroup = NULL,
                    method = "manual", firth = TRUE)
    refs_mult <- res_mult$getRefs(recurse = TRUE)
    expect_false("firth1993" %in% refs_mult)
    expect_false("logistf" %in% refs_mult)
})
