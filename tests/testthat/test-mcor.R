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

test_that("mCOR omits p-values and stars for GLASSO while keeping them for unpenalised partial/semi-partial", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mcor\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mCOR_fn <- mCOR

    set.seed(123)
    n <- 80
    z <- rnorm(n)
    df_net <- data.frame(
        a = z + rnorm(n, 0, 0.4),
        b = z + rnorm(n, 0, 0.4),
        c = 0.7 * z + rnorm(n, 0, 0.6),
        d = rnorm(n)
    )

    vars_net <- c("a", "b", "c", "d")
    res_gl <- mCOR_fn(
        data = df_net, vars = c("a", "b", "c", "d"), group = NULL, selgroup = NULL,
        glasso = TRUE, netMethod = "glasso", glassoType = "manual", glassoRho = 0.15,
        glassoTable = TRUE, pval = TRUE, flag = TRUE, adjust = "BH"
    )
    gl_tbl <- res_gl$glassoGroup$glassoTable
    gl_df <- gl_tbl$asDF
    p_cols <- paste0(vars_net, "[p]")
    expect_true(all(p_cols %in% names(gl_df)))
    for (idx in seq_along(vars_net)) {
        pc <- p_cols[idx]
        expect_identical(as.character(gl_df[[pc]][idx]), "\u2013")
        expect_true(all(is.na(gl_df[[pc]][-idx])))
    }
    # No stars on off-diagonal r cells under GLASSO
    for (i in 2:4) {
        for (j in seq_len(i - 1)) {
            cell_r <- gl_tbl$getCell(rowKey = vars_net[i], col = paste0(vars_net[j], "[r]"))
            expect_length(cell_r$symbols, 0L)
        }
    }
    expect_true("glasso_p_note" %in% names(gl_tbl$notes))
    expect_null(gl_tbl$notes[["flag"]])
    expect_null(gl_tbl$notes[["adjust"]])

    # Classic partial and semi-partial still report p-values and stars
    if (requireNamespace("ppcor", quietly = TRUE)) {
        for (nm in c("classic", "semiclassic")) {
            res_cl <- mCOR_fn(
                data = df_net, vars = c("a", "b", "c", "d"), group = NULL, selgroup = NULL,
                glasso = TRUE, netMethod = nm, glassoTable = TRUE,
                pval = TRUE, flag = TRUE, adjust = "BH"
            )
            cl_tbl <- res_cl$glassoGroup$glassoTable
            cl_df <- cl_tbl$asDF
            has_valid_p <- any(vapply(seq_along(vars_net), function(idx) any(!is.na(cl_df[[p_cols[idx]]][-idx])), logical(1)))
            expect_true(has_valid_p)
            expect_null(cl_tbl$notes[["glasso_p_note"]])
            expect_true("flag" %in% names(cl_tbl$notes))
            expect_true("adjust" %in% names(cl_tbl$notes))
        }
    } else {
        for (nm in c("classic", "semiclassic")) {
            opts_cl <- mCOROptions$new(
                vars = vars_net, glasso = TRUE, netMethod = nm, glassoTable = TRUE,
                pval = TRUE, flag = TRUE, adjust = "BH"
            )
            an_cl <- mCORClass$new(options = opts_cl, data = df_net)
            an_cl$init()
            fake_pcor <- matrix(c(0, 0.4, 0.1, 0,
                                  0.4, 0, 0.2, 0,
                                  0.1, 0.2, 0, 0,
                                  0, 0, 0, 0), 4, 4, dimnames = list(vars_net, vars_net))
            fake_corp <- matrix(c(0, 0.002, 0.3, 0.9,
                                  0.002, 0, 0.04, 0.8,
                                  0.3, 0.04, 0, 0.7,
                                  0.9, 0.8, 0.7, 0), 4, 4, dimnames = list(vars_net, vars_net))
            an_cl$.__enclos_env__$private$.populateGlassoTableAndNotes(
                list(pcor = fake_pcor, corp = fake_corp, df = 76L, pd_adjusted = FALSE, corr = diag(4), n = 80L),
                vars_net, nm
            )
            cl_tbl <- an_cl$results$glassoGroup$glassoTable
            cl_df <- cl_tbl$asDF
            expect_true(any(!is.na(cl_df[["a[p]"]][-1])))
            expect_length(cl_tbl$getCell(rowKey = "b", col = "a[r]")$symbols, 1L)
            expect_null(cl_tbl$notes[["glasso_p_note"]])
            expect_true("flag" %in% names(cl_tbl$notes))
            expect_true("adjust" %in% names(cl_tbl$notes))
        }
    }
})
