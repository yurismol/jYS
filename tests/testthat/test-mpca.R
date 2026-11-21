test_that("mPCA works", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mpca\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mPCA_fn <- if (exists("mPCA", mode = "function")) mPCA else jYS::mPCA

    set.seed(42)
    df <- data.frame(
        g = as.factor(sample(c("A", "B"), 100, replace = TRUE)),
        x1 = rnorm(100),
        x2 = rnorm(100),
        x3 = rnorm(100),
        x4 = rnorm(100)
    )
    
    # Test PCA without classVar
    res <- mPCA_fn(
        data = df,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        classVar = NULL,
        npc = 2,
        screePlot = TRUE,
        loadingsTable = TRUE
    )
    
    expect_s3_class(res, "mPCAResults")
    expect_s3_class(res$loadingsTable, "Table")
    expect_equal(res$loadingsTable$rowCount, 4)
    
    # Test PCA with classVar (K-means comparison, CV regression, and ROC table)
    res_group <- mPCA_fn(
        data = df,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2,
        kmeansTable = TRUE,
        regTable = TRUE,
        regKFold = 3,
        show_roc_table = TRUE
    )
    
    expect_s3_class(res_group, "mPCAResults")
    expect_s3_class(res_group$kmeansTable, "Table")
    expect_s3_class(res_group$regTable, "Table")
    expect_s3_class(res_group$rocTable, "Table")
    expect_true(res_group$rocTable$rowCount >= 2)
})

test_that("mPCA handles single-level group gracefully without false p = 1.000", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mpca\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mPCA_fn <- if (exists("mPCA", mode = "function")) mPCA else jYS::mPCA

    set.seed(42)
    df <- data.frame(
        g = factor(rep("A", 20)),
        x1 = rnorm(20),
        x2 = rnorm(20),
        x3 = rnorm(20)
    )

    res_single <- mPCA_fn(
        data = df,
        vars = c("x1", "x2", "x3"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2
    )
    expect_s3_class(res_single, "mPCAResults")
    expect_true(is.na(res_single$scorePlot$state$p_val))
    expect_true("pcaPermutationWarn" %in% res_single$itemNames)

    # With scorePlot = FALSE, permutation test and its warning are skipped
    res_no_score <- mPCA_fn(
        data = df,
        vars = c("x1", "x2", "x3"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        scorePlot = FALSE,
        npc = 2
    )
    expect_s3_class(res_no_score, "mPCAResults")
    expect_null(res_no_score$scorePlot$state$p_val)
    expect_false("pcaPermutationWarn" %in% res_no_score$itemNames)

    # Identical group centroids produce zero between-group variance and emit pcaPermZeroWarn
    df_ident <- data.frame(
        g = factor(rep(c("A", "B"), each = 6)),
        x1 = rep(c(1, 2, 3, -1, -2, -3), 2),
        x2 = rep(c(2, -1, 0, 1, -2, 0), 2),
        x3 = rep(c(-1, 3, 1, 0, -2, -1), 2)
    )
    res_ident <- mPCA_fn(
        data = df_ident,
        vars = c("x1", "x2", "x3"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        scorePlot = TRUE,
        npc = 2
    )
    expect_s3_class(res_ident, "mPCAResults")
    expect_true(is.na(res_ident$scorePlot$state$p_val))
    expect_true("pcaPermZeroWarn" %in% res_ident$itemNames)
})

test_that("mPCA uses deterministic seed without polluting RNG and warns on >2 classVar levels", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mpca\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mPCA_fn <- if (exists("mPCA", mode = "function")) mPCA else jYS::mPCA

    set.seed(2026)
    df2 <- data.frame(
        g = factor(rep(c("A", "B"), each = 25)),
        x1 = c(rnorm(25, 0), rnorm(25, 1.5)),
        x2 = rnorm(50),
        x3 = rnorm(50),
        x4 = rnorm(50)
    )

    invisible(runif(1))
    seed_before <- .Random.seed

    res1 <- mPCA_fn(
        data = df2,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2,
        scorePlot = TRUE,
        kmeansTable = TRUE,
        regTable = TRUE,
        regKFold = 3,
        seed = 77
    )
    expect_identical(.Random.seed, seed_before)
    expect_false("pcaRegDroppedLevelsWarn" %in% res1$itemNames)
    expect_false("dropped_levels_note" %in% names(res1$regTable$notes))

    set.seed(9999)
    invisible(runif(10))
    res2 <- mPCA_fn(
        data = df2,
        vars = c("x1", "x2", "x3", "x4"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2,
        scorePlot = TRUE,
        kmeansTable = TRUE,
        regTable = TRUE,
        regKFold = 3,
        seed = 77
    )
    expect_equal(res1$scorePlot$state$p_val, res2$scorePlot$state$p_val)
    expect_equal(res1$kmeansTable$asDF, res2$kmeansTable$asDF)
    expect_equal(res1$regTable$asDF, res2$regTable$asDF)

    # >= 3 non-empty levels in classVar emit Notice and regTable footnote
    df3 <- data.frame(
        g = factor(rep(c("A", "B", "C"), each = 15)),
        x1 = c(rnorm(15, 0), rnorm(15, 2), rnorm(15, -2)),
        x2 = rnorm(45),
        x3 = rnorm(45)
    )
    res3 <- mPCA_fn(
        data = df3,
        vars = c("x1", "x2", "x3"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2,
        regTable = TRUE,
        regKFold = 3,
        show_roc_table = TRUE,
        seed = 77
    )
    expect_true("pcaRegDroppedLevelsWarn" %in% res3$itemNames)
    expect_true("dropped_levels_note" %in% names(res3$regTable$notes))
    expect_match(res3$regTable$notes[["dropped_levels_note"]]$note, "excluded C")
})

test_that("mPCA Direction 4.3: palBrewer defaults to 'none' and all plots render cleanly under dark theme", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^(classifier_roc|mpca\\.[hb])\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    expect_identical(mPCAOptions$new()$palBrewer, "none")

    set.seed(123)
    df_pca <- data.frame(
        g = factor(rep(c("G1", "G2"), each = 25)),
        x1 = c(rnorm(25, 0), rnorm(25, 1.5)),
        x2 = rnorm(50),
        x3 = rnorm(50),
        x4 = rnorm(50)
    )
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    bad_pat <- "Scale for|already present|Replacing|deprecated|legend\\.position"

    for (pal in c("none", "Set1")) {
        an <- mPCAClass$new(
            options = mPCAOptions$new(
                vars = c("x1", "x2", "x3", "x4"), group = "g", classVar = "g", npc = 2,
                screePlot = TRUE, loadingsHeatmap = TRUE, cos2Heatmap = TRUE,
                scorePlot = TRUE, biplot = TRUE, regTable = TRUE, rocPlot = TRUE, palBrewer = pal
            ),
            data = df_pca
        )
        an$run()
        priv <- an$.__enclos_env__$private
        plot_map <- c(
            screePlot = ".screePlot",
            loadingsHeatmap = ".loadingsHeatmap",
            cos2Heatmap = ".cos2Heatmap",
            scorePlot = ".scorePlot",
            biplot = ".biplot",
            rocPlot = ".rocPlot"
        )
        for (res_name in names(plot_map)) {
            fn_name <- plot_map[[res_name]]
            tmp_pdf <- tempfile(fileext = ".pdf")
            grDevices::pdf(tmp_pdf, width = 6, height = 4)
            msgs <- character()
            ok <- tryCatch(
                withCallingHandlers(
                    priv[[fn_name]](an$results[[res_name]], gg_def, dark_theme),
                    warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") },
                    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
                ),
                finally = {
                    if (grDevices::dev.cur() > 1L) grDevices::dev.off()
                    unlink(tmp_pdf)
                }
            )
            expect_true(isTRUE(ok))
            expect_false(any(grepl(bad_pat, msgs, ignore.case = TRUE)), info = paste(pal, res_name, paste(msgs, collapse = " | ")))
        }
    }
})

test_that("mPCA gates regression/ROC, preserves skipped CV fold rows with note, and uses typed kmeans columns", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^(classifier_roc|mpca\\.[hb])\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mPCA_fn <- if (exists("mPCA", mode = "function")) mPCA else jYS::mPCA

    set.seed(11)
    df_1lvl <- data.frame(
        g = factor(rep("Only", 16)),
        x1 = rnorm(16),
        x2 = rnorm(16),
        x3 = rnorm(16)
    )
    res_off <- mPCA_fn(
        data = df_1lvl,
        vars = c("x1", "x2", "x3"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2,
        kmeansTable = TRUE,
        kMeansK = 2,
        regTable = FALSE,
        rocPlot = FALSE,
        show_roc_table = TRUE
    )
    expect_false("regTableWarn" %in% res_off$itemNames)
    expect_equal(res_off$regTable$rowCount, 0)
    expect_equal(res_off$rocTable$rowCount, 0)
    expect_null(res_off$rocPlot$state)

    df_km <- res_off$kmeansTable$asDF
    expect_equal(nrow(df_km), 2)
    expect_true("cluster" %in% names(df_km))
    expect_true("grp_1" %in% names(df_km))
    expect_true(is.integer(df_km$grp_1))
    expect_equal(sum(df_km$grp_1), 16L)

    # Multi-class (>2 levels) with regTable/rocPlot off emits no dropped-level warning
    df_3lvl <- data.frame(
        g = factor(rep(c("A", "B", "C"), each = 8)),
        x1 = rnorm(24),
        x2 = rnorm(24),
        x3 = rnorm(24)
    )
    res_3_off <- mPCA_fn(
        data = df_3lvl,
        vars = c("x1", "x2", "x3"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2,
        regTable = FALSE,
        rocPlot = FALSE
    )
    expect_false("pcaRegDroppedLevelsWarn" %in% res_3_off$itemNames)

    # Skipped CV fold keeps row with NA metrics and adds notes to regTable & rocTable
    set.seed(55)
    df_skip <- data.frame(
        g = factor(c(rep("A", 20), rep("B", 2))),
        x1 = rnorm(22),
        x2 = rnorm(22),
        x3 = rnorm(22)
    )
    res_skip <- suppressWarnings(mPCA_fn(
        data = df_skip,
        vars = c("x1", "x2", "x3"),
        group = NULL,
        selgroup = NULL,
        classVar = "g",
        npc = 2,
        regTable = TRUE,
        regKFold = 5,
        rocPlot = TRUE,
        show_roc_table = TRUE,
        seed = 1
    ))
    reg_df <- res_skip$regTable$asDF
    expect_equal(nrow(reg_df), 6) # 5 folds + Average (Mean)
    expect_true(any(is.na(reg_df$accuracy[1:5])))
    expect_true("skipped_folds_note" %in% names(res_skip$regTable$notes))
    expect_true("skipped_folds_note" %in% names(res_skip$rocTable$notes))

    # Verify YAML structure defines numeric kmeansAriTable and typed kmeansTable
    ryaml_path <- if (file.exists("jamovi/mpca.r.yaml")) "jamovi/mpca.r.yaml" else "../../jamovi/mpca.r.yaml"
    ryaml_obj <- yaml::yaml.load_file(ryaml_path)
    items_by_name <- setNames(ryaml_obj$items, vapply(ryaml_obj$items, `[[`, "", "name"))
    expect_true("kmeansAriTable" %in% names(items_by_name))
    expect_equal(items_by_name$kmeansTable$columns[[1]]$name, "cluster")
    expect_equal(items_by_name$kmeansTable$columns[[1]]$type, "text")
    expect_true("npc" %in% items_by_name$kmeansTable$clearWith)
    expect_equal(items_by_name$kmeansAriTable$columns[[2]]$name, "value")
    expect_equal(items_by_name$kmeansAriTable$columns[[2]]$type, "number")
})

