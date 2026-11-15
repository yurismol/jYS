test_that("mCOR works", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mcor\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mCOR_fn <- mCOR

    set.seed(42)
    df <- data.frame(
        x1 = rnorm(50),
        x2 = rnorm(50),
        x3 = rnorm(50),
        x4 = rnorm(50)
    )
    
    # Run basic mCOR
    res <- mCOR_fn(
        data = df,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL
    )
    
    expect_s3_class(res, "mCORResults")
    expect_s3_class(res$matrix, "Table")
    expect_equal(res$matrix$rowCount, 4)
    
    # Test GLASSO and Hub table
    res_glasso <- mCOR_fn(
        data = df,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        glasso = TRUE,
        glassoTable = TRUE,
        glassoHub = TRUE
    )
    
    expect_s3_class(res_glasso$glassoGroup$glassoTable, "Table")
    expect_s3_class(res_glasso$glassoGroup$glassoHubTable, "Table")
    expect_equal(res_glasso$glassoGroup$glassoTable$rowCount, 4)

    # Test hierarchical clustering (hclust = TRUE)
    res_hc <- mCOR_fn(
        data = df,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        hclust = TRUE,
        numClust = 2,
        plots = TRUE,
        clustMat = TRUE
    )
    expect_s3_class(res_hc, "mCORResults")
    expect_s3_class(res_hc$matrix, "Table")

    # Test manual cluster validation rejects invalid boundaries when manual clustering is active
    expect_error(
        mCOR_fn(data = df, vars = c("x1", "x2", "x3", "x4"), group = NULL, selgroup = NULL, plots = TRUE, clustMan = "3,2"),
        "strictly increasing"
    )
    expect_error(
        mCOR_fn(data = df, vars = c("x1", "x2", "x3", "x4"), group = NULL, selgroup = NULL, plots = TRUE, clustMan = "2,a"),
        "strictly increasing"
    )
    expect_error(
        mCOR_fn(data = df, vars = c("x1", "x2", "x3", "x4"), group = NULL, selgroup = NULL, plots = TRUE, clustMan = "2.5"),
        "strictly increasing"
    )

    # Stale invalid clustMan does not reject when plots = FALSE or hclust = TRUE
    res_inactive_man1 <- mCOR_fn(data = df, vars = c("x1", "x2", "x3", "x4"), group = NULL, selgroup = NULL, plots = FALSE, clustMan = "3,2")
    expect_s3_class(res_inactive_man1, "mCORResults")
    res_inactive_man2 <- mCOR_fn(data = df, vars = c("x1", "x2", "x3", "x4"), group = NULL, selgroup = NULL, plots = TRUE, hclust = TRUE, clustMan = "3,2")
    expect_s3_class(res_inactive_man2, "mCORResults")

    # Test manual clusters with plotOrder reordering
    res_ord <- mCOR_fn(
        data = df,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        plotOrder = "AOE",
        clustMan = "3",
        plots = TRUE,
        clustMat = TRUE
    )
    expect_s3_class(res_ord, "mCORResults")
    expect_true(length(res_ord$rplots$itemKeys) >= 1)

    # Constant variable with plotOrder = "AOE" does not crash when plots = FALSE or plots = TRUE
    df_const <- df
    df_const$x4 <- 1
    res_const_noplot <- mCOR_fn(
        data = df_const,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        plotOrder = "AOE",
        plots = FALSE
    )
    expect_s3_class(res_const_noplot, "mCORResults")
    expect_false("corOrderNaWarn" %in% res_const_noplot$itemNames)

    res_const_plot <- mCOR_fn(
        data = df_const,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        plotOrder = "AOE",
        plots = TRUE
    )
    expect_s3_class(res_const_plot, "mCORResults")
    expect_true("corOrderNaWarn" %in% res_const_plot$itemNames)
})
