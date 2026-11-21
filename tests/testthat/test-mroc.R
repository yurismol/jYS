test_that("mROC works", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mroc\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mROC_fn <- mROC

    set.seed(42)
    class_val <- sample(c("A", "B"), 100, replace = TRUE)
    df <- data.frame(
        class = as.factor(class_val),
        x1 = rnorm(100) + ifelse(class_val == "B", 1, 0),
        x2 = rnorm(100) + ifelse(class_val == "B", 1.5, 0)
    )
    
    # Test mROC (ROC classification)
    res <- mROC_fn(
        data = df,
        vars = c("x1", "x2"),
        class = "class",
        groups = NULL,
        selgroup = NULL,
        theBest = "bssY",
        cmpDeLong = "succ",
        showTable = TRUE
    )
    
    expect_s3_class(res, "mROCResults")
    expect_s3_class(res$rocTable, "Table")
    expect_equal(res$rocTable$rowCount, 2)

    # Test perfect separation with zero DeLong variance
    df_perf <- data.frame(
        class = factor(c("A", "A", "B", "B")),
        x1 = c(1, 2, 10, 20)
    )
    res_perf <- mROC_fn(
        data = df_perf,
        vars = "x1",
        class = "class",
        groups = NULL,
        selgroup = NULL,
        cmpDeLong = "w05",
        showTable = TRUE
    )
    expect_s3_class(res_perf, "mROCResults")
    row_vals <- res_perf$rocTable$getRow(rowKey = "x1")
    expect_true(is.nan(res_perf$rocTable$asDF$pval[1]))
    expect_true(length(row_vals$pval$footnotes) > 0)
})

test_that("mROC CI bounds are typed numeric columns and bracket AUC", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mroc\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(123)
    df_ci <- data.frame(
        cls = factor(c(rep("Neg", 25), rep("Pos", 25))),
        x1 = c(rnorm(25, 0, 1), rnorm(25, 2, 1))
    )

    res_pct <- mROC(data = df_ci, vars = "x1", class = "cls", groups = NULL, selgroup = NULL, showTable = TRUE, ciAUC = TRUE, perc = TRUE)
    df_pct <- res_pct$rocTable$asDF
    expect_true(all(c("ciLower", "ciUpper") %in% names(df_pct)))
    expect_true(is.numeric(df_pct$ciLower) && is.numeric(df_pct$ciUpper))
    expect_true(is.finite(df_pct$ciLower[1]) && is.finite(df_pct$ciUpper[1]))
    expect_true(df_pct$ciLower[1] < df_pct$auc[1] && df_pct$auc[1] < df_pct$ciUpper[1])

    res_prop <- mROC(data = df_ci, vars = "x1", class = "cls", groups = NULL, selgroup = NULL, showTable = TRUE, ciAUC = TRUE, perc = FALSE)
    df_prop <- res_prop$rocTable$asDF
    expect_true(is.numeric(df_prop$ciLower) && is.numeric(df_prop$ciUpper))
    expect_true(df_prop$ciLower[1] > 0 && df_prop$ciUpper[1] <= 1)
    expect_true(df_prop$ciLower[1] < df_prop$auc[1] && df_prop$auc[1] < df_prop$ciUpper[1])
})

test_that("mROC leaves cutoff, Se and Sp blank when theBest is 'none'", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mroc\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(123)
    df_roc <- data.frame(
        cls = factor(c(rep("Neg", 20), rep("Pos", 20))),
        x1 = c(rnorm(20, 0, 1), rnorm(20, 2, 1))
    )

    res_none <- mROC(data = df_roc, vars = "x1", class = "cls", groups = NULL, selgroup = NULL, showTable = TRUE, theBest = "none")
    df_none <- res_none$rocTable$asDF
    expect_true(is.finite(df_none$auc[1]))
    expect_true(is.na(df_none$cutoff[1]))
    expect_true(is.na(df_none$se[1]))
    expect_true(is.na(df_none$sp[1]))
})

test_that("mROC Step 4: plots render cleanly under dark theme without hardcoded black/white/red strings", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mroc\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(123)
    df_roc <- data.frame(
        cls = factor(c(rep("Neg", 25), rep("Pos", 25))),
        x1 = c(rnorm(25, 0, 1), rnorm(25, 2, 1)),
        x2 = c(rnorm(25, 0, 1), rnorm(25, 1, 1))
    )
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))

    an <- mROCClass$new(
        options = mROCOptions$new(
            vars = c("x1", "x2"), class = "cls", groups = NULL, selgroup = NULL,
            legBox = TRUE, cmpDeLong = "w05", BW = FALSE
        ),
        data = df_roc
    )
    an$run()
    plot_item <- an$results$plot
    expect_null(plot_item$state$curves[[1]]$tc)
    expect_true(is.logical(plot_item$state$curves[[1]]$is_sig))

    priv <- an$.__enclos_env__$private
    tmp_png <- tempfile(fileext = ".png")
    grDevices::png(tmp_png, width = 500, height = 500)
    ok <- tryCatch(
        priv$.plot(plot_item, gg_def, dark_theme),
        finally = {
            if (grDevices::dev.cur() > 1L) grDevices::dev.off()
            unlink(tmp_png)
        }
    )
    expect_true(isTRUE(ok))

    # BW + dotline mode also renders cleanly under dark theme
    an_bw <- mROCClass$new(
        options = mROCOptions$new(
            vars = c("x1", "x2"), class = "cls", groups = NULL, selgroup = NULL,
            BW = TRUE, dotline = TRUE, polygon = TRUE
        ),
        data = df_roc
    )
    an_bw$run()
    priv_bw <- an_bw$.__enclos_env__$private
    tmp_png2 <- tempfile(fileext = ".png")
    grDevices::png(tmp_png2, width = 500, height = 500)
    ok_bw <- tryCatch(
        priv_bw$.plot(an_bw$results$plot, gg_def, dark_theme),
        finally = {
            if (grDevices::dev.cur() > 1L) grDevices::dev.off()
            unlink(tmp_png2)
        }
    )
    expect_true(isTRUE(ok_bw))
})


