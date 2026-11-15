test_that("mMLP works and binary CV accuracy matches encoding", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mmlp\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mMLP_fn <- mMLP

    set.seed(42)
    x1 <- rnorm(100)
    x2 <- rnorm(100)
    y_prob <- 1 / (1 + exp(-(2 * x1 + 2 * x2)))
    y <- factor(ifelse(y_prob > 0.5, "B", "A"), levels = c("A", "B"))
    df <- data.frame(y = y, x1 = x1, x2 = x2)
    
    # Test mMLP classifier
    res <- mMLP_fn(
        data = df,
        dep = "y",
        covs = c("x1", "x2"),
        factors = NULL,
        hidden_structure = "5,3",
        activation = "relu",
        partition = "kfold",
        cv_folds = 3,
        maxit = 100,
        seed = 42,
        show_imp = TRUE
    )
    
    expect_s3_class(res, "mMLPResults")
    expect_s3_class(res$statsTable, "Table")
    expect_s3_class(res$infoTable, "Table")
    
    info_df <- res$infoTable$asDF
    train_acc <- info_df$trainAcc[1]
    cv_acc <- info_df$cvAcc[1]
    expect_true(is.numeric(train_acc) && is.numeric(cv_acc))
    expect_true(is.integer(info_df$maxit))
    
    expect_true(!is.na(cv_acc) && cv_acc > 50)
    expect_true(abs(train_acc - cv_acc) < 25)
    expect_false("mlpCvErrorNotice" %in% res$itemNames)
})

test_that("mMLP emits WARNING Notice when K-fold CV fold fails", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mmlp\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    fit_calls <- 0L
    FailCvMLPClass <- R6::R6Class(
        "FailCvMLPClass",
        inherit = mMLPClass,
        private = list(
            .fit_mlp = function(...) {
                fit_calls <<- fit_calls + 1L
                if (fit_calls > 1L) stop("simulated fold fitting failure")
                super$.fit_mlp(...)
            }
        )
    )

    set.seed(42)
    df <- data.frame(
        y = factor(rep(c("A", "B"), each = 15)),
        x1 = rnorm(30),
        x2 = rnorm(30)
    )
    opts <- mMLPOptions$new(
        dep = "y",
        covs = c("x1", "x2"),
        partition = "kfold",
        cv_folds = 3,
        maxit = 20,
        seed = 42
    )
    analysis <- FailCvMLPClass$new(options = opts, data = df)
    analysis$run()

    expect_true("mlpCvErrorNotice" %in% analysis$results$itemNames)
})

test_that("mMLP saves predictions with missing/filtered rows (Item 3)", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mmlp\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(42)
    x1 <- rnorm(100)
    x2 <- rnorm(100)
    x1[1:10] <- NA # 10 missing rows
    y <- factor(sample(c("A", "B"), 100, replace = TRUE), levels = c("A", "B"))
    df_missing <- data.frame(y = y, x1 = x1, x2 = x2)

    opts <- mMLPOptions$new(
        dep = "y",
        covs = c("x1", "x2"),
        partition = "holdout",
        val_split = 20,
        maxit = 50,
        seed = 42
    )
    opt_pc <- opts$option("predClass")
    opt_pc$value <- list(value = TRUE)
    opt_pp <- opts$option("predProb")
    opt_pp$value <- list(value = TRUE)

    analysis <- mMLPClass$new(options = opts, data = df_missing)
    analysis$run()

    expect_true(analysis$results$predClass$isFilled())
    expect_true(analysis$results$predProb$isFilled())
})

test_that("mMLP preserves caller RNG state and handles constant train-fold covariates without leakage", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mmlp\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mMLP_fn <- mMLP

    set.seed(123)
    x1 <- rnorm(60)
    x_const_fold <- c(rep(5, 59), 10)
    y <- factor(ifelse(x1 > 0, "B", "A"), levels = c("A", "B"))
    df_const <- data.frame(y = y, x1 = x1, x_const = x_const_fold)

    invisible(runif(1))
    seed_before <- .Random.seed

    res_cv <- mMLP_fn(
        data = df_const,
        dep = "y",
        covs = c("x1", "x_const"),
        factors = NULL,
        hidden_structure = "3",
        activation = "relu",
        partition = "kfold",
        cv_folds = 3,
        maxit = 50,
        seed = 42
    )
    expect_identical(.Random.seed, seed_before)
    expect_s3_class(res_cv, "mMLPResults")
    expect_false("mlpCvErrorNotice" %in% res_cv$itemNames)
    info_cv <- res_cv$infoTable$asDF
    cv_val <- info_cv$cvAcc[1]
    expect_true(is.numeric(cv_val) && is.finite(cv_val))

    res_ho <- mMLP_fn(
        data = df_const,
        dep = "y",
        covs = c("x1", "x_const"),
        factors = NULL,
        hidden_structure = "3",
        activation = "relu",
        partition = "holdout",
        val_split = 20,
        maxit = 50,
        seed = 42,
        show_matrix = TRUE,
        show_curve = TRUE
    )
    expect_identical(.Random.seed, seed_before)
    expect_s3_class(res_ho, "mMLPResults")
    expect_true(res_ho$statsTable$rowCount >= 2)
    expect_true(all(is.finite(res_ho$statsTable$asDF$cvVal)))
})
