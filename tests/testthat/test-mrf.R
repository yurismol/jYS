test_that("mRF works, differentiates Training and OOB metrics, and supports filtered row predictions", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mrf\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mRF_fn <- mRF

    set.seed(42)
    n <- 100
    df <- data.frame(
        y = factor(sample(c("ClassA", "ClassB"), n, replace = TRUE)),
        f1 = factor(sample(c("Low", "High"), n, replace = TRUE)),
        x1 = rnorm(n),
        x2 = rnorm(n),
        x3 = rnorm(n)
    )
    
    # 1. Test basic classification with k-fold cross-validation and importance
    res_kfold <- mRF_fn(
        data = df,
        dep = "y",
        covs = c("x1", "x2", "x3"),
        factors = "f1",
        ntree = 50,
        partition = "kfold",
        cv_folds = 3,
        show_imp = TRUE,
        show_matrix = TRUE,
        seed = 42
    )
    
    expect_s3_class(res_kfold, "mRFResults")
    expect_s3_class(res_kfold$infoTable, "Table")
    expect_s3_class(res_kfold$importanceTable, "Table")
    expect_s3_class(res_kfold$matrixTable, "Table")
    expect_equal(res_kfold$importanceTable$rowCount, 4)
    
    # 2. Test holdout partition
    res_holdout <- mRF_fn(
        data = df,
        dep = "y",
        covs = c("x1", "x2"),
        factors = NULL,
        ntree = 50,
        partition = "holdout",
        val_split = 30,
        show_matrix = TRUE,
        seed = 42
    )
    
    expect_s3_class(res_holdout, "mRFResults")
    expect_s3_class(res_holdout$infoTable, "Table")
    expect_s3_class(res_holdout$matrixTable, "Table")

    # 3. Test OOB error curve with distinct Training and OOB performance metrics (Item 4)
    res_oob_curve <- mRF_fn(
        data = df,
        dep = "y",
        covs = c("x1", "x2"),
        factors = NULL,
        ntree = 50,
        partition = "oob",
        show_matrix = TRUE,
        show_oob_curve = TRUE,
        seed = 123
    )

    expect_s3_class(res_oob_curve, "mRFResults")
    expect_s3_class(res_oob_curve$infoTable, "Table")
    expect_s3_class(res_oob_curve$matrixTable, "Table")
    expect_s3_class(res_oob_curve$statsTable, "Table")
    
    # Assert Item 4: Training and OOB metrics in statsTable are distinct
    stats_df <- res_oob_curve$statsTable$asDF
    expect_true(nrow(stats_df) > 0)
    expect_true("trainVal" %in% colnames(stats_df) && "cvVal" %in% colnames(stats_df))
    expect_false(identical(stats_df$trainVal, stats_df$cvVal))

    curve_state <- res_oob_curve$oobCurvePlot$state
    expect_true(is.data.frame(curve_state))
    expect_true(nrow(curve_state) > 0)
    expect_true(all(c("Trees", "OOB_Error") %in% colnames(curve_state)))

    # 4. Test low tree count (e.g. ntree = 10)
    res_small_tree <- mRF_fn(
        data = df,
        dep = "y",
        covs = "x1",
        factors = NULL,
        ntree = 10,
        partition = "oob",
        show_matrix = TRUE,
        show_oob_curve = TRUE,
        seed = 123
    )
    expect_s3_class(res_small_tree, "mRFResults")

    # 5. Test saving predictions with missing/filtered rows (Item 3)
    df_filtered <- df
    df_filtered$x1[1:10] <- NA
    opts <- mRFOptions$new(
        dep = "y",
        covs = c("x1", "x2"),
        ntree = 50,
        partition = "oob",
        seed = 42
    )
    opt_pc <- opts$option("predClass")
    opt_pc$value <- list(value = TRUE)
    opt_pp <- opts$option("predProb")
    opt_pp$value <- list(value = TRUE)

    analysis <- mRFClass$new(options = opts, data = df_filtered)
    analysis$run()

    expect_true(analysis$results$predClass$isFilled())
    expect_true(analysis$results$predProb$isFilled())
})

test_that("mRF default OOB partition produces an OOB row in the ROC table and distinct ROC curves", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mrf\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mRF_fn <- mRF

    set.seed(42)
    n <- 100
    df <- data.frame(
        y = factor(sample(c("ClassA", "ClassB"), n, replace = TRUE)),
        x1 = rnorm(n),
        x2 = rnorm(n)
    )

    res_oob_roc <- mRF_fn(
        data = df,
        dep = "y",
        covs = c("x1", "x2"),
        factors = NULL,
        partition = "oob",
        show_roc = TRUE,
        show_roc_table = TRUE,
        seed = 42
    )

    roc_df <- res_oob_roc$rocTable$asDF
    expect_true(nrow(roc_df) >= 2)
    expect_true(any(grepl("Out-of-Bag|OOB", roc_df$part, ignore.case = TRUE)))

    # Verify ROC state has oob_prob
    roc_item <- res_oob_roc$rocPlot$get(key = "binary")
    expect_false(is.null(roc_item$state$oob_prob))
    expect_equal(roc_item$state$partition, "oob")
})


test_that("mRF Step 6: OOB does not mix in-sample values when cases are never OOB", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mrf\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mRF_fn <- mRF

    set.seed(42)
    df_small <- data.frame(
        y = factor(c(rep("0", 150), rep("1", 150))),
        x1 = rnorm(300),
        x2 = rnorm(300)
    )

    res <- mRF_fn(
        data = df_small,
        dep = "y",
        covs = c("x1", "x2"),
        factors = NULL,
        partition = "oob",
        ntree = 10,
        show_misclassified = TRUE,
        show_risk = TRUE,
        seed = 42
    )

    expect_s3_class(res, "mRFResults")
    # Verify oob_na_note is attached to riskTable and misclassifiedTable
    risk_tbl <- res$riskTable
    expect_true("oob_na_note" %in% names(risk_tbl$notes))
    expect_match(risk_tbl$notes[["oob_na_note"]]$note, "never out-of-bag")
    risk_df <- risk_tbl$asDF
    # Total events must equal sum of risk category events (excluding never-OOB rows)
    expect_equal(sum(risk_df$events[1:3]), risk_df$events[4])
    misc_tbl <- res$misclassifiedTable
    expect_true("oob_na_note" %in% names(misc_tbl$notes))
    expect_match(misc_tbl$notes[["oob_na_note"]]$note, "never out-of-bag")
})


test_that("mRF holdout and kfold downstream tables evaluate out-of-sample probabilities", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mrf\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mRF_fn <- mRF

    set.seed(123)
    n <- 80
    x1 <- rnorm(n)
    x2 <- rnorm(n)
    y <- factor(ifelse(x1 + x2 > 0, "Case", "Control"), levels = c("Control", "Case"))
    df <- data.frame(y = y, x1 = x1, x2 = x2)

    res_ho <- mRF_fn(
        data = df, dep = "y", covs = c("x1", "x2"), factors = NULL,
        partition = "holdout", val_split = 25, ntree = 50,
        show_misclassified = TRUE, show_risk = TRUE, seed = 42
    )
    risk_ho <- res_ho$riskTable$asDF
    # Total N in riskTable must match the 25% holdout test subset (~20), not all 80 training rows
    expect_equal(risk_ho$total[4], round(n * 0.25))
    expect_true("eval_scope_note" %in% names(res_ho$riskTable$notes))
    expect_true("eval_scope_note" %in% names(res_ho$misclassifiedTable$notes))

    res_kf <- mRF_fn(
        data = df, dep = "y", covs = c("x1", "x2"), factors = NULL,
        partition = "kfold", cv_folds = 4, ntree = 50,
        show_misclassified = TRUE, show_risk = TRUE, seed = 42
    )
    risk_kf <- res_kf$riskTable$asDF
    expect_equal(risk_kf$total[4], n)
    expect_true("eval_scope_note" %in% names(res_kf$riskTable$notes))
})

test_that("mRF infoTable stores typed integer and numeric columns in one row", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mrf\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mRF_fn <- mRF

    set.seed(42)
    n <- 80
    x1 <- rnorm(n)
    x2 <- rnorm(n)
    df <- data.frame(
        y = factor(ifelse(x1 + x2 > 0, "Case", "Control"), levels = c("Control", "Case")),
        x1 = x1,
        x2 = x2
    )

    res_ho <- mRF_fn(
        data = df, dep = "y", covs = c("x1", "x2"), factors = NULL,
        partition = "holdout", val_split = 25, ntree = 30,
        mtry_method = "manual", mtry_val = 2, nodesize = 3, seed = 42
    )
    info_ho <- res_ho$infoTable$asDF
    expect_equal(nrow(info_ho), 1L)
    expect_true(is.integer(info_ho$ntree) && info_ho$ntree[1] == 30L)
    expect_true(is.integer(info_ho$mtry) && info_ho$mtry[1] == 2L)
    expect_true(is.integer(info_ho$nodesize) && info_ho$nodesize[1] == 3L)
    expect_true(is.numeric(info_ho$trainAcc) && is.finite(info_ho$trainAcc[1]))
    expect_true(is.numeric(info_ho$oobAcc) && is.finite(info_ho$oobAcc[1]))
    expect_true(is.numeric(info_ho$valAcc) && is.finite(info_ho$valAcc[1]))
    expect_false("cvAcc" %in% names(info_ho))
    expect_identical(res_ho$infoTable$getColumn("cvAcc")$type, "number")

    res_kf <- mRF_fn(
        data = df, dep = "y", covs = c("x1", "x2"), factors = NULL,
        partition = "kfold", cv_folds = 3, ntree = 30,
        mtry_method = "auto", nodesize = 1, seed = 42
    )
    info_kf <- res_kf$infoTable$asDF
    expect_equal(nrow(info_kf), 1L)
    expect_true(is.numeric(info_kf$cvAcc) && is.finite(info_kf$cvAcc[1]))
    expect_false("valAcc" %in% names(info_kf))
    expect_identical(res_kf$infoTable$getColumn("valAcc")$type, "number")
})

test_that("mRF drops unused dependent levels and guards 1-case strata across partitions", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mrf\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mRF_fn <- mRF

    set.seed(101)
    n <- 60
    x1 <- c(rnorm(n / 2, -2, 0.5), rnorm(n / 2, 2, 0.5))
    x2 <- rnorm(n)
    # Level "B" sits in the middle of levels c("A", "B", "C") but all "B" rows have NA in x1
    df_unused <- data.frame(
        y = factor(c(rep("A", n / 2), rep("C", n / 2), rep("B", 5)), levels = c("A", "B", "C")),
        x1 = c(x1, rep(NA_real_, 5)),
        x2 = c(x2, rnorm(5))
    )

    for (part in c("oob", "holdout", "kfold")) {
        res <- mRF_fn(
            data = df_unused, dep = "y", covs = c("x1", "x2"), factors = NULL,
            partition = part, val_split = 25, cv_folds = 3, ntree = 30,
            show_matrix = TRUE, show_misclassified = TRUE, show_risk_strat = TRUE,
            show_roc = TRUE, show_roc_table = TRUE, seed = 42
        )
        expect_s3_class(res, "mRFResults")
        cm <- res$matrixTable$asDF
        expect_equal(nrow(cm), 4L)
        expect_false(any(cm$actual == "B" | cm$predicted == "B"))
        expect_equal(nrow(res$riskTable$asDF), 4L)
        expect_true("binary" %in% names(res$rocPlot$state))
        info <- res$infoTable$asDF
        if (part == "oob") expect_gt(info$oobAcc[1], 80)
        if (part == "holdout") expect_gt(info$valAcc[1], 80)
        if (part == "kfold") expect_gt(info$cvAcc[1], 80)
    }

    # Rare class with exactly 1 complete observation under holdout and kfold
    df_singleton <- data.frame(
        y = factor(c(rep("A", 20), rep("C", 20), "Rare"), levels = c("A", "C", "Rare")),
        x1 = c(rnorm(20, -1), rnorm(20, 1), 0),
        x2 = rnorm(41)
    )
    for (part in c("holdout", "kfold")) {
        res_s <- mRF_fn(
            data = df_singleton, dep = "y", covs = c("x1", "x2"), factors = NULL,
            partition = part, val_split = 20, cv_folds = 3, ntree = 20,
            show_matrix = TRUE, show_roc = TRUE, show_roc_table = TRUE, seed = 42
        )
        expect_s3_class(res_s, "mRFResults")
        expect_equal(nrow(res_s$matrixTable$asDF), 9L)
    }
})

test_that("mRF Step 4: predProb uses distinct Predicted Class Probability (Max-Class) title and description", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mrf\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(42)
    df <- data.frame(
        y = factor(c(rep("A", 20), rep("B", 20)), levels = c("A", "B")),
        x1 = c(rnorm(20, -1), rnorm(20, 1)),
        x2 = rnorm(40)
    )
    opts <- mRFOptions$new(dep = "y", covs = c("x1", "x2"), factors = NULL, ntree = 20, seed = 42)
    opt_pp <- opts$option("predProb"); opt_pp$value <- list(value = TRUE)
    an <- mRFClass$new(options = opts, data = df)
    an$run()
    res <- an$results
    expect_true(res$predProb$isFilled())
    pp_priv <- res$predProb$.__enclos_env__$private
    expect_identical(pp_priv$.titles, "Predicted Class Probability")
    expect_match(pp_priv$.descriptions, "Max-Class")
})

