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

test_that("mMLP drops unused dependent levels and guards 1-case strata", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mmlp\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mMLP_fn <- mMLP

    set.seed(101)
    n <- 60
    x1 <- c(rnorm(n / 2, -2, 0.5), rnorm(n / 2, 2, 0.5))
    x2 <- rnorm(n)
    df_unused <- data.frame(
        y = factor(c(rep("A", n / 2), rep("C", n / 2), rep("B", 5)), levels = c("A", "B", "C")),
        x1 = c(x1, rep(NA_real_, 5)),
        x2 = c(x2, rnorm(5))
    )

    for (part in c("holdout", "kfold")) {
        res <- mMLP_fn(
            data = df_unused, dep = "y", covs = c("x1", "x2"), factors = NULL,
            hidden_structure = "4", activation = "relu",
            partition = part, val_split = 25, cv_folds = 3, maxit = 40, seed = 42,
            show_matrix = TRUE, show_risk_strat = TRUE, show_misclassified = TRUE,
            show_roc = TRUE, show_roc_table = TRUE
        )
        expect_s3_class(res, "mMLPResults")
        cm <- res$matrixTable$asDF
        expect_equal(nrow(cm), 4L)
        expect_false(any(cm$actual == "B" | cm$predicted == "B"))
        expect_equal(nrow(res$riskTable$asDF), 4L)
        info <- res$infoTable$asDF
        if (part == "holdout") expect_gt(info$valAcc[1], 70)
        if (part == "kfold") expect_gt(info$cvAcc[1], 70)
    }

    df_singleton <- data.frame(
        y = factor(c(rep("A", 20), rep("C", 20), "Rare"), levels = c("A", "C", "Rare")),
        x1 = c(rnorm(20, -1), rnorm(20, 1), 0),
        x2 = rnorm(41)
    )
    for (part in c("holdout", "kfold")) {
        res_s <- mMLP_fn(
            data = df_singleton, dep = "y", covs = c("x1", "x2"), factors = NULL,
            hidden_structure = "4", activation = "relu",
            partition = part, val_split = 20, cv_folds = 3, maxit = 30, seed = 42,
            show_matrix = TRUE
        )
        expect_s3_class(res_s, "mMLPResults")
        expect_equal(nrow(res_s$matrixTable$asDF), 9L)
    }
})

test_that("mMLP Step 4: full softmax Jacobian passes finite-difference gradient check, out-of-sample tables, and predProb naming", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".renderClassifierRocPlot", mode = "function")) {
        r_roc <- list.files(c("R", "../../R", "../R"), pattern = "^classifier_roc\\.R$", full.names = TRUE)
        if (length(r_roc) > 0) source(r_roc[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mmlp\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    # 1. Exact centered finite-difference check of .mlpComputeGradients with hidden softmax layer(s)
    set.seed(123)
    df_tmp <- data.frame(
        y = factor(c("A", "B", "C", "A", "B", "C", "A", "B", "C", "A", "B", "C")),
        x1 = rnorm(12), x2 = rnorm(12)
    )
    an <- mMLPClass$new(options = mMLPOptions$new(dep = "y", covs = c("x1", "x2")), data = df_tmp)
    priv <- an$.__enclos_env__$private

    X_chk <- matrix(rnorm(6 * 4), nrow = 6, ncol = 4)
    y_mult <- matrix(c(1,0,0, 0,1,0, 0,0,1, 1,0,0, 0,1,0, 0,0,1), nrow = 6, byrow = TRUE)
    W_chk <- list(
        matrix(rnorm(4 * 5, sd = 0.5), nrow = 4, ncol = 5),
        matrix(rnorm(5 * 4, sd = 0.5), nrow = 5, ncol = 4),
        matrix(rnorm(4 * 3, sd = 0.5), nrow = 4, ncol = 3)
    )
    b_chk <- list(matrix(rnorm(5, sd = 0.2), 1, 5), matrix(rnorm(4, sd = 0.2), 1, 4), matrix(rnorm(3, sd = 0.2), 1, 3))
    acts <- c("softmax", "softmax", "softmax")
    grad <- priv$.mlpComputeGradients(X_chk, y_mult, W_chk, b_chk, acts, decay = 0.05)

    eps <- 1e-6
    for (l in seq_along(W_chk)) {
        for (r in seq_len(nrow(W_chk[[l]]))) {
            for (c_col in seq_len(ncol(W_chk[[l]]))) {
                Wp <- W_chk; Wm <- W_chk
                Wp[[l]][r, c_col] <- Wp[[l]][r, c_col] + eps
                Wm[[l]][r, c_col] <- Wm[[l]][r, c_col] - eps
                num_g <- (priv$.mlpComputeGradients(X_chk, y_mult, Wp, b_chk, acts, 0.05)$loss -
                          priv$.mlpComputeGradients(X_chk, y_mult, Wm, b_chk, acts, 0.05)$loss) / (2 * eps)
                expect_equal(grad$dW[[l]][r, c_col], num_g, tolerance = 1e-6, info = paste("W layer", l, r, c_col))
            }
        }
        for (c_col in seq_len(ncol(b_chk[[l]]))) {
            bp <- b_chk; bm <- b_chk
            bp[[l]][1, c_col] <- bp[[l]][1, c_col] + eps
            bm[[l]][1, c_col] <- bm[[l]][1, c_col] - eps
            num_g <- (priv$.mlpComputeGradients(X_chk, y_mult, W_chk, bp, acts, 0.05)$loss -
                      priv$.mlpComputeGradients(X_chk, y_mult, W_chk, bm, acts, 0.05)$loss) / (2 * eps)
            expect_equal(grad$db[[l]][1, c_col], num_g, tolerance = 1e-6, info = paste("b layer", l, c_col))
        }
    }

    # Check binary hidden softmax + sigmoid output too
    y_bin <- c(1, 0, 1, 0, 1, 0)
    W_bin <- list(matrix(rnorm(4 * 3, sd = 0.5), 4, 3), matrix(rnorm(3 * 1, sd = 0.5), 3, 1))
    b_bin <- list(matrix(rnorm(3, sd = 0.2), 1, 3), matrix(rnorm(1, sd = 0.2), 1, 1))
    g_bin <- priv$.mlpComputeGradients(X_chk, y_bin, W_bin, b_bin, c("softmax", "sigmoid"), decay = 0.02)
    Wp <- W_bin; Wm <- W_bin
    Wp[[1]][2, 3] <- Wp[[1]][2, 3] + eps; Wm[[1]][2, 3] <- Wm[[1]][2, 3] - eps
    num_bin <- (priv$.mlpComputeGradients(X_chk, y_bin, Wp, b_bin, c("softmax", "sigmoid"), 0.02)$loss -
                priv$.mlpComputeGradients(X_chk, y_bin, Wm, b_bin, c("softmax", "sigmoid"), 0.02)$loss) / (2 * eps)
    expect_equal(g_bin$dW[[1]][2, 3], num_bin, tolerance = 1e-6)

    # End-to-end training with hidden softmax decreases loss on separable data
    X_sep <- rbind(matrix(rnorm(30, -2), 15, 2), matrix(rnorm(30, 0), 15, 2), matrix(rnorm(30, 2), 15, 2))
    y_sep <- rbind(matrix(rep(c(1,0,0), each = 15), 15, 3), matrix(rep(c(0,1,0), each = 15), 15, 3), matrix(rep(c(0,0,1), each = 15), 15, 3))
    fit_sm <- priv$.fit_mlp(X_sep, y_sep, hidden_sizes = c(6), hidden_activation = "softmax",
                             out_activation = "softmax", decay = 0.01, maxit = 120, rang = 0.5, lr = 0.05)
    expect_lt(tail(fit_sm$loss_history, 1), fit_sm$loss_history[1])

    # 2. Holdout / Kfold out-of-sample riskTable & misclassifiedTable + predProb naming
    set.seed(42)
    n <- 80
    df_ho <- data.frame(
        y = factor(c(rep("A", n / 2), rep("B", n / 2)), levels = c("A", "B")),
        x1 = c(rnorm(n / 2, -1), rnorm(n / 2, 1)),
        x2 = rnorm(n)
    )
    opts_ho <- mMLPOptions$new(
        dep = "y", covs = c("x1", "x2"), factors = NULL,
        hidden_structure = "4", activation = "softmax",
        partition = "holdout", val_split = 30, maxit = 60, seed = 42,
        show_risk_strat = TRUE, show_misclassified = TRUE
    )
    opt_pp <- opts_ho$option("predProb"); opt_pp$value <- list(value = TRUE)
    an_ho <- mMLPClass$new(options = opts_ho, data = df_ho)
    an_ho$run()
    res_ho <- an_ho$results
    expect_true(res_ho$predProb$isFilled())
    risk_ho <- res_ho$riskTable$asDF
    expect_equal(risk_ho$total[risk_ho$category == "Total"], 24L)
    expect_match(res_ho$riskTable$notes[["eval_scope_note"]]$note, "hold-out")
    expect_match(res_ho$misclassifiedTable$notes[["eval_scope_note"]]$note, "hold-out")
    expect_true("save_scope_note" %in% names(res_ho$infoTable$notes))

    pp_priv <- res_ho$predProb$.__enclos_env__$private
    expect_identical(pp_priv$.titles, "Predicted Class Probability")
    expect_match(pp_priv$.descriptions, "Max-Class")
})
