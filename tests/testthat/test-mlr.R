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

test_that("mLR Step 4: out-of-sample risk/misclassified, repeated CV AUC consistency, predProb naming, and dark forestPlot", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mlr\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(2026)
    n <- 80
    x1 <- c(rnorm(n / 2, -0.8, 1), rnorm(n / 2, 0.8, 1))
    x2 <- rnorm(n)
    df_bin <- data.frame(
        y = factor(c(rep("Neg", n / 2), rep("Pos", n / 2)), levels = c("Neg", "Pos")),
        x1 = x1,
        x2 = x2
    )

    # 1. Hold-out riskTable & misclassifiedTable evaluate strictly on validation subset
    opts_ho <- mLROptions$new(
        dep = "y", refLevel = "Neg", covs = c("x1", "x2"),
        factors = NULL, group = NULL, selgroup = NULL,
        partition = "holdout", val_split = 30, seed = 42,
        show_risk_strat = TRUE, show_misclassified = TRUE
    )
    opt_pc <- opts_ho$option("predClass"); opt_pc$value <- list(value = TRUE)
    opt_pp <- opts_ho$option("predProb"); opt_pp$value <- list(value = TRUE)
    an_ho <- mLRClass$new(options = opts_ho, data = df_bin)
    an_ho$run()
    res_ho <- an_ho$results
    expect_true(res_ho$predProb$isFilled())

    risk_ho <- res_ho$riskTable$asDF
    tot_ho <- risk_ho$total[risk_ho$category == "Total"]
    expect_equal(tot_ho, 24L)
    expect_true("eval_scope_note" %in% names(res_ho$riskTable$notes))
    expect_match(res_ho$riskTable$notes[["eval_scope_note"]]$note, "hold-out")
    expect_true("eval_scope_note" %in% names(res_ho$misclassifiedTable$notes))
    expect_true("save_scope_note" %in% names(res_ho$infoTable$notes))

    # 2. Binary predProb naming vs multinomial predProb naming
    pp_bin_priv <- res_ho$predProb$.__enclos_env__$private
    expect_identical(pp_bin_priv$.titles, "Predicted Positive-Class Probability")
    expect_match(pp_bin_priv$.descriptions, "Positive Class \\(Pos\\)")

    # 3. Repeated K-fold CV AUC in infoTable == ROC table AUC (and has scope/AUC notes)
    res_rkf <- mLR(
        data = df_bin, dep = "y", refLevel = "Neg", covs = c("x1", "x2"),
        factors = NULL, group = NULL, selgroup = NULL,
        partition = "repeated_kfold", cv_folds = 4, cv_repeats = 3, seed = 42,
        roc_unit = "decimal", show_roc = TRUE, show_roc_table = TRUE,
        show_risk_strat = TRUE, show_misclassified = TRUE, showForest = TRUE
    )
    info_rkf <- res_rkf$infoTable$asDF
    roc_rkf <- res_rkf$rocTable$asDF
    cv_row_auc <- roc_rkf$auc[roc_rkf$part == "Repeated Stratified CV"]
    expect_equal(length(cv_row_auc), 1L)
    expect_equal(info_rkf$valAuc[1], cv_row_auc[1], tolerance = 1e-6)
    expect_true("cv_auc_note" %in% names(res_rkf$infoTable$notes))
    expect_match(res_rkf$riskTable$notes[["eval_scope_note"]]$note, "repeated stratified K-fold")

    # 4. Multinomial repeated_kfold AUC & max-class predProb naming
    df_multi <- data.frame(
        y = factor(rep(c("C1", "C2", "C3"), each = 20), levels = c("C1", "C2", "C3")),
        x1 = c(rnorm(20, -1), rnorm(20, 0), rnorm(20, 1)),
        x2 = rnorm(60)
    )
    opts_multi <- mLROptions$new(
        dep = "y", refLevel = "C1", covs = c("x1", "x2"),
        factors = NULL, group = NULL, selgroup = NULL,
        partition = "repeated_kfold", cv_folds = 3, cv_repeats = 2, seed = 42,
        show_misclassified = TRUE
    )
    opt_m_pp <- opts_multi$option("predProb"); opt_m_pp$value <- list(value = TRUE)
    an_multi <- mLRClass$new(options = opts_multi, data = df_multi)
    an_multi$run()
    res_multi <- an_multi$results
    expect_true(res_multi$predProb$isFilled())
    pp_multi_priv <- res_multi$predProb$.__enclos_env__$private
    expect_identical(pp_multi_priv$.titles, "Predicted Class Probability")
    expect_match(pp_multi_priv$.descriptions, "Max-Class")
    expect_true("eval_scope_note" %in% names(res_multi$misclassifiedTable$notes))

    # 5. Dark theme forest plot renders cleanly without warning and adapts reference line color
    an_f <- mLROptions$new(
        dep = "y", refLevel = "Neg", covs = c("x1", "x2"),
        showForest = TRUE
    )
    an <- mLRClass$new(options = an_f, data = df_bin)
    an$run()
    priv <- an$.__enclos_env__$private
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    tmp_pdf <- tempfile(fileext = ".pdf")
    grDevices::pdf(tmp_pdf, width = 6, height = 4)
    msgs <- character()
    ok <- tryCatch(
        withCallingHandlers(
            priv$.forestPlot(an$results$forestPlot, gg_def, dark_theme),
            warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") }
        ),
        finally = {
            if (grDevices::dev.cur() > 1L) grDevices::dev.off()
            unlink(tmp_pdf)
        }
    )
    expect_true(isTRUE(ok))
    expect_false(any(grepl("Scale for|already present|Replacing|deprecated|legend\\.position", msgs, ignore.case = TRUE)))
})

test_that("RCS engine matches rms::rcs, tests non-linearity, handles Firth/selection/CV and renders dose-response plots", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    if (!exists(".rcsEvalBasis", mode = "function")) {
        r_rcs <- list.files(c("R", "../../R", "../R"), pattern = "^rcs_helpers\\.R$", full.names = TRUE)
        expect_true(length(r_rcs) >= 1)
        source(r_rcs[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mlr\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    # 1. YAML metadata declarations check (pre-jmvtools compilation verification)
    yml_a <- yaml::yaml.load_file(list.files(c("jamovi", "../../jamovi", "../jamovi"), pattern = "^mlr\\.a\\.yaml$", full.names = TRUE)[1])
    yml_u <- yaml::yaml.load_file(list.files(c("jamovi", "../../jamovi", "../jamovi"), pattern = "^mlr\\.u\\.yaml$", full.names = TRUE)[1])
    yml_r <- yaml::yaml.load_file(list.files(c("jamovi", "../../jamovi", "../jamovi"), pattern = "^mlr\\.r\\.yaml$", full.names = TRUE)[1])
    opt_names <- vapply(yml_a$options, function(x) x$name, character(1))
    expect_true(all(c("rcsVars", "rcsKnots", "rcsRef", "rcsRefValue", "showRcsPlot", "rcsXRange", "rcsXMin", "rcsXMax", "rcsYLimit", "rcsYMin", "rcsYMax", "rcsLogY", "rcsShowRug") %in% opt_names))
    res_names <- vapply(yml_r$items, function(x) x$name, character(1))
    expect_true(all(c("rcsTable", "rcsPlots") %in% res_names))
    expect_false(is.null(yml_u))

    # 2. Exact numerical equivalence of Harrell RCS basis against rms::rcs for k = 3, 4, 5
    set.seed(2026)
    x_num <- rnorm(250, mean = 50, sd = 12)
    for (k in c(3L, 4L, 5L)) {
        ki <- .rcsHarrellKnots(x_num, k)
        expect_true(isTRUE(ki$ok))
        expect_equal(ki$k_eff, k)
        B_ours <- .rcsEvalBasis(x_num, ki$knots)
        expect_equal(ncol(B_ours), k - 1L)
        if (requireNamespace("rms", quietly = TRUE)) {
            B_rms <- unclass(rms::rcs(x_num, parms = ki$knots))
            expect_equal(
                matrix(as.numeric(B_ours), nrow = nrow(B_ours)),
                matrix(as.numeric(B_rms), nrow = nrow(B_rms)),
                tolerance = 1e-11
            )
        }
    }

    # Tied / <3 distinct values edge-case handling
    x_bin <- rep(c(0, 1), each = 50)
    ki_bin <- .rcsHarrellKnots(x_bin, 4L)
    expect_false(isTRUE(ki_bin$ok))
    expect_equal(ki_bin$reason, "insufficient_unique")

    x_zero <- c(rep(0, 80), seq(1, 20))
    ki_zero <- .rcsHarrellKnots(x_zero, 5L)
    expect_true(isTRUE(ki_zero$ok))
    expect_true(all(diff(ki_zero$knots) > 0))

    # Local test harness R6 classes binding new RCS options & results without modifying generated mlr.h.R
    make_rcs_mlr_opts <- function(dep, refLevel, covs = NULL, rcsVars = NULL, factors = NULL,
                                  method = "manual", firth = FALSE, partition = "kfold",
                                  cv_folds = 3, val_split = 30, showForest = FALSE,
                                  rcsKnots = "k4", rcsRef = "median", rcsRefValue = "",
                                  showRcsPlot = TRUE, rcsXRange = "p25_975", rcsXMin = "", rcsXMax = "",
                                  rcsYLimit = FALSE, rcsYMin = 0.2, rcsYMax = 5, rcsLogY = FALSE, rcsShowRug = TRUE) {
        cls <- R6::R6Class("TestMlrRcsOptions", inherit = mLROptions,
            public = list(
                initialize = function(...) {
                    super$initialize(...)
                    private$..rcsVars <- jmvcore::OptionVariables$new("rcsVars", rcsVars, suggested = list("continuous"), permitted = list("numeric"))
                    private$..rcsKnots <- jmvcore::OptionList$new("rcsKnots", rcsKnots, options = list("k3", "k4", "k5"), default = "k4")
                    private$..rcsRef <- jmvcore::OptionList$new("rcsRef", rcsRef, options = list("median", "mean", "custom"), default = "median")
                    private$..rcsRefValue <- jmvcore::OptionString$new("rcsRefValue", rcsRefValue, default = "")
                    private$..showRcsPlot <- jmvcore::OptionBool$new("showRcsPlot", showRcsPlot, default = TRUE)
                    private$..rcsXRange <- jmvcore::OptionList$new("rcsXRange", rcsXRange, options = list("p25_975", "p01_99", "full", "custom"), default = "p25_975")
                    private$..rcsXMin <- jmvcore::OptionString$new("rcsXMin", rcsXMin, default = "")
                    private$..rcsXMax <- jmvcore::OptionString$new("rcsXMax", rcsXMax, default = "")
                    private$..rcsYLimit <- jmvcore::OptionBool$new("rcsYLimit", rcsYLimit, default = FALSE)
                    private$..rcsYMin <- jmvcore::OptionNumber$new("rcsYMin", rcsYMin, default = 0.2, min = 0.001)
                    private$..rcsYMax <- jmvcore::OptionNumber$new("rcsYMax", rcsYMax, default = 5, min = 0.05)
                    private$..rcsLogY <- jmvcore::OptionBool$new("rcsLogY", rcsLogY, default = FALSE)
                    private$..rcsShowRug <- jmvcore::OptionBool$new("rcsShowRug", rcsShowRug, default = TRUE)
                    self$.addOption(private$..rcsVars)
                    self$.addOption(private$..rcsKnots)
                    self$.addOption(private$..rcsRef)
                    self$.addOption(private$..rcsRefValue)
                    self$.addOption(private$..showRcsPlot)
                    self$.addOption(private$..rcsXRange)
                    self$.addOption(private$..rcsXMin)
                    self$.addOption(private$..rcsXMax)
                    self$.addOption(private$..rcsYLimit)
                    self$.addOption(private$..rcsYMin)
                    self$.addOption(private$..rcsYMax)
                    self$.addOption(private$..rcsLogY)
                    self$.addOption(private$..rcsShowRug)
                }
            ),
            active = list(
                rcsVars = function() private$..rcsVars$value,
                rcsKnots = function() private$..rcsKnots$value,
                rcsRef = function() private$..rcsRef$value,
                rcsRefValue = function() private$..rcsRefValue$value,
                showRcsPlot = function() private$..showRcsPlot$value,
                rcsXRange = function() private$..rcsXRange$value,
                rcsXMin = function() private$..rcsXMin$value,
                rcsXMax = function() private$..rcsXMax$value,
                rcsYLimit = function() private$..rcsYLimit$value,
                rcsYMin = function() private$..rcsYMin$value,
                rcsYMax = function() private$..rcsYMax$value,
                rcsLogY = function() private$..rcsLogY$value,
                rcsShowRug = function() private$..rcsShowRug$value
            ),
            private = list(
                ..rcsVars = NA, ..rcsKnots = NA, ..rcsRef = NA, ..rcsRefValue = NA,
                ..showRcsPlot = NA, ..rcsXRange = NA, ..rcsXMin = NA, ..rcsXMax = NA,
                ..rcsYLimit = NA, ..rcsYMin = NA, ..rcsYMax = NA, ..rcsLogY = NA, ..rcsShowRug = NA
            )
        )
        cls$new(
            dep = dep, refLevel = refLevel, covs = covs, factors = factors,
            group = NULL, selgroup = NULL, method = method, firth = firth,
            partition = partition, cv_folds = cv_folds, val_split = val_split,
            showForest = showForest
        )
    }

    attach_rcs_lr_results <- function(analysis) {
        opts <- analysis$options
        tbl <- jmvcore::Table$new(
            options = opts, name = "rcsTable", title = "Restricted Cubic Splines \u2013 Non-linearity Test",
            columns = list(
                list(name = "var", title = "Predictor", type = "text"),
                list(name = "knots", title = "Knots (k)", type = "integer"),
                list(name = "knotPos", title = "Knot Positions", type = "text"),
                list(name = "refVal", title = "Reference", type = "number"),
                list(name = "overallChi2", title = "Overall \u03c7\u00b2", type = "number"),
                list(name = "overallDf", title = "Overall df", type = "integer"),
                list(name = "overallP", title = "Overall p", type = "number", format = "zto,pvalue"),
                list(name = "nlChi2", title = "Non-linear \u03c7\u00b2", type = "number"),
                list(name = "nlDf", title = "Non-linear df", type = "integer"),
                list(name = "nlP", title = "Non-linearity p", type = "number", format = "zto,pvalue")
            )
        )
        arr <- jmvcore::Array$new(
            options = opts, name = "rcsPlots", title = "Dose-Response Curves (Odds Ratio)",
            template = jmvcore::Image$new(options = opts, name = "$key", width = 600, height = 450, renderFun = ".rcsPlot")
        )
        analysis$results$add(tbl)
        analysis$results$add(arr)
        analysis
    }

    # 3. Simulated strong U-shaped binary dataset: log-odds increases away from x = 0
    set.seed(77)
    n <- 350
    x_nl <- rnorm(n, mean = 25, sd = 5)
    age <- rnorm(n, mean = 55, sd = 10)
    lin_pred <- -2.2 + 0.14 * ((x_nl - 25)^2) + 0.03 * (age - 55)
    y_prob <- plogis(lin_pred)
    y_fac <- factor(ifelse(rbinom(n, 1, y_prob) == 1, "Event", "None"), levels = c("None", "Event"))
    df_nl <- data.frame(outcome = y_fac, bmi = x_nl, age = age)

    # Standard logistic regression with RCS (k = 4, custom ref = 25, p25_975 x-range, forest enabled)
    opts_std <- make_rcs_mlr_opts(
        dep = "outcome", refLevel = "None", covs = "age", rcsVars = "bmi",
        method = "manual", firth = FALSE, partition = "kfold", showForest = TRUE,
        rcsKnots = "k4", rcsRef = "custom", rcsRefValue = "25",
        rcsXRange = "p25_975", rcsYLimit = TRUE, rcsYMin = 0.2, rcsYMax = 10, rcsShowRug = TRUE
    )
    an_std <- attach_rcs_lr_results(mLRClass$new(options = opts_std, data = df_nl))
    an_std$run()

    coef_df <- an_std$results$coeffTable$asDF
    expect_true(any(grepl("^bmi \\(RCS linear\\)$", coef_df$term)))
    expect_true(any(grepl("^bmi \\(RCS spline 1\\)$", coef_df$term)))
    expect_true(any(grepl("^bmi \\(RCS spline 2\\)$", coef_df$term)))
    rcs_rows_idx <- grep("RCS", coef_df$term)
    expect_true(all(is.na(coef_df$stdBeta[rcs_rows_idx])))
    expect_true("harrell2015" %in% an_std$results$coeffTable$getRefs())
    expect_true("rcs_forest_note" %in% names(an_std$results$coeffTable$notes))
    # Forest plot excludes RCS terms, leaving only "age"
    f_state <- an_std$results$forestPlot$state
    expect_equal(length(f_state), 1L)
    expect_equal(f_state[[1]]$term, "age")

    rcs_tbl_res <- an_std$results$get("rcsTable")
    rcs_df <- rcs_tbl_res$asDF
    expect_equal(nrow(rcs_df), 1L)
    expect_equal(rcs_df$var, "bmi")
    expect_equal(rcs_df$knots, 4L)
    expect_equal(rcs_df$refVal, 25, tolerance = 1e-6)
    expect_equal(rcs_df$overallDf, 3L)
    expect_equal(rcs_df$nlDf, 2L)
    expect_lt(rcs_df$overallP, 0.001)
    expect_lt(rcs_df$nlP, 0.001)

    # Check exact OR = 1.0 and CI = [1.0, 1.0] at x = x_ref = 25, plus x-limits within 2.5th-97.5th percentile
    priv_std <- an_std$.__enclos_env__$private
    sum_bmi <- priv_std$.last_rcs_summaries[["bmi"]]
    expect_true(isTRUE(sum_bmi$ok))
    q_bounds <- as.numeric(stats::quantile(df_nl$bmi, probs = c(0.025, 0.975), names = FALSE))
    expect_equal(sum_bmi$x_min, q_bounds[1], tolerance = 1e-6)
    expect_equal(sum_bmi$x_max, q_bounds[2], tolerance = 1e-6)
    ref_pt <- sum_bmi$curve[which.min(abs(sum_bmi$curve$x - 25)), ]
    expect_equal(ref_pt$ratio, 1.0, tolerance = 1e-10)
    expect_equal(ref_pt$lower, 1.0, tolerance = 1e-10)
    expect_equal(ref_pt$upper, 1.0, tolerance = 1e-10)
    expect_true(all(sum_bmi$x_rug >= sum_bmi$x_min & sum_bmi$x_rug <= sum_bmi$x_max))

    # Verify non-linearity Wald test against rms::lrm anova if available
    if (requireNamespace("rms", quietly = TRUE)) {
        fit_rms <- rms::lrm(as.numeric(outcome == "Event") ~ rms::rcs(bmi, sum_bmi$knots) + age, data = df_nl)
        aov_rms <- anova(fit_rms)
        expect_equal(rcs_df$nlChi2, as.numeric(aov_rms[" Nonlinear", "Chi-Square"]), tolerance = 1e-2)
    }

    # Render PNG dose-response OR plot cleanly
    img_item <- an_std$results$get("rcsPlots")$get(key = "bmi")
    expect_true(!is.null(img_item))
    tmp_png <- tempfile(fileext = ".png")
    grDevices::png(tmp_png, width = 600, height = 450)
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    thm <- list(color = c("#333333", "#6B9DE8"), fill = c("#FFFFFF", "#A6C4F1"), palette = "jmv", bw = FALSE)
    ok_plot <- tryCatch(
        priv_std$.rcsPlot(img_item, gg_def, thm),
        finally = { if (grDevices::dev.cur() > 1L) grDevices::dev.off() }
    )
    expect_true(isTRUE(ok_plot))
    expect_true(file.exists(tmp_png) && file.info(tmp_png)$size > 1000)
    unlink(tmp_png)

    # 4. Firth penalized logistic regression with RCS (5 knots, median ref, log Y)
    if (requireNamespace("logistf", quietly = TRUE)) {
        opts_firth <- make_rcs_mlr_opts(
            dep = "outcome", refLevel = "None", covs = NULL, rcsVars = "bmi",
            method = "manual", firth = TRUE, partition = "holdout", val_split = 25,
            rcsKnots = "k5", rcsRef = "median", rcsXRange = "full", rcsLogY = TRUE
        )
        an_firth <- attach_rcs_lr_results(mLRClass$new(options = opts_firth, data = df_nl))
        an_firth$run()
        rcs_f_df <- an_firth$results$get("rcsTable")$asDF
        expect_equal(nrow(rcs_f_df), 1L)
        expect_equal(rcs_f_df$knots, 5L)
        expect_equal(rcs_f_df$overallDf, 4L)
        expect_equal(rcs_f_df$nlDf, 3L)
        expect_equal(rcs_f_df$refVal, median(df_nl$bmi), tolerance = 1e-6)
        expect_lt(rcs_f_df$nlP, 0.01)
        expect_true(all(c("firth1993", "logistf", "harrell2015") %in% an_firth$results$coeffTable$getRefs()))
    }

    # 5. Grouped stepwise (forward) selection keeps all RCS basis columns together + LASSO preserves spline hierarchy
    opts_step <- make_rcs_mlr_opts(
        dep = "outcome", refLevel = "None", covs = "age", rcsVars = "bmi",
        method = "forward", firth = FALSE, partition = "kfold", rcsKnots = "k3"
    )
    an_step <- attach_rcs_lr_results(mLRClass$new(options = opts_step, data = df_nl))
    an_step$run()
    step_terms <- an_step$results$coeffTable$asDF$term
    expect_true(all(c("bmi (RCS linear)", "bmi (RCS spline 1)") %in% step_terms))

    opts_lasso <- make_rcs_mlr_opts(
        dep = "outcome", refLevel = "None", covs = "age", rcsVars = "bmi",
        method = "lasso", firth = FALSE, partition = "kfold", rcsKnots = "k4"
    )
    an_lasso <- attach_rcs_lr_results(mLRClass$new(options = opts_lasso, data = df_nl))
    an_lasso$run()
    lasso_terms <- an_lasso$results$coeffTable$asDF$term
    if (any(grepl("^bmi \\(RCS", lasso_terms))) {
        expect_true(all(c("bmi (RCS linear)", "bmi (RCS spline 1)", "bmi (RCS spline 2)") %in% lasso_terms))
    }

    # 6. Regression test: rcsTable visible expression evaluates to logical via jmvcore Options$eval
    rcs_tbl_yml <- yml_r$items[[which(vapply(yml_r$items, function(x) identical(x$name, "rcsTable"), logical(1)))]]
    opts_no_rcs <- make_rcs_mlr_opts(dep = "outcome", refLevel = "None", covs = "age", rcsVars = NULL)
    expect_identical(opts_no_rcs$eval(rcs_tbl_yml$visible), FALSE)
    expect_identical(opts_std$eval(rcs_tbl_yml$visible), TRUE)
})
