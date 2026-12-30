test_that("mSRV works and supports kmMaxTime", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists("mSRV", mode = "function")) {
        r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
        for (rf in sort(r_files)) source(rf)
    }
    mSRV_fn <- if (exists("mSRV", mode = "function")) mSRV else jYS::mSRV

    set.seed(42)
    n <- 100
    df <- data.frame(
        time = rexp(n, rate = 0.05),
        status = sample(c(0, 1), n, replace = TRUE, prob = c(0.3, 0.7)),
        grp = sample(c("Control", "Treatment"), n, replace = TRUE)
    )

    # 1. Test basic mSRV execution
    res <- mSRV_fn(
        data = df,
        elapsed = "time",
        status = "status",
        group = "grp",
        showKm = TRUE,
        kmTable = TRUE
    )

    expect_s3_class(res, "mSRVResults")
    expect_s3_class(res$kmSection$kmSummaryTable, "Table")
    expect_true(res$kmSection$kmSummaryTable$rowCount > 0)
    expect_s3_class(res$kmSection$kmRiskTable, "Table")
    expect_true(res$kmSection$kmRiskTable$rowCount > 0)

    # 2. Test mSRV with kmMaxTime
    limit_val <- 30
    res_limited <- mSRV_fn(
        data = df,
        elapsed = "time",
        status = "status",
        group = "grp",
        showKm = TRUE,
        kmTable = TRUE,
        kmMaxTime = limit_val
    )

    expect_s3_class(res_limited, "mSRVResults")
    risk_df <- res_limited$kmSection$kmRiskTable$asDF
    expect_true(all(risk_df$time <= limit_val))

    # 3. Test mSRV with adjusted survival curves (Direct / G-computation)
    df$age <- rnorm(n, mean = 50, sd = 10)
    res_adj <- mSRV_fn(
        data = df,
        elapsed = "time",
        status = "status",
        group = "grp",
        covariates = "age",
        showCox = TRUE,
        showAdjCurves = TRUE
    )

    expect_s3_class(res_adj, "mSRVResults")
    expect_s3_class(res_adj$adjSection$adjSummaryTable, "Table")
    expect_equal(res_adj$adjSection$adjSummaryTable$rowCount, 2)

    # 3b. Test adjusted survival curves when showCox is FALSE (fully decoupled)
    res_adj_nocox <- mSRV_fn(
        data = df,
        elapsed = "time",
        status = "status",
        group = "grp",
        covariates = "age",
        showCox = FALSE,
        showAdjCurves = TRUE
    )
    expect_s3_class(res_adj_nocox, "mSRVResults")
    expect_s3_class(res_adj_nocox$adjSection$adjSummaryTable, "Table")
    expect_equal(res_adj_nocox$adjSection$adjSummaryTable$rowCount, 2)
    expect_equal(res_adj_nocox$coxSection$coxFitTable$rowCount, 0)

    # 3c. Test with all GUI options turned off (no empty tables displayed)
    res_off <- mSRV_fn(
        data = df,
        elapsed = "time",
        status = "status",
        group = "grp",
        showKm = FALSE,
        kmPlot = FALSE,
        showLogRank = FALSE,
        showCox = FALSE,
        showAdjCurves = FALSE,
        showCompRisks = FALSE,
        showRoc = FALSE
    )
    expect_s3_class(res_off, "mSRVResults")
    expect_equal(res_off$kmSection$kmSummaryTable$rowCount, 0)
    expect_equal(res_off$logRankTable$rowCount, 0)
    expect_equal(res_off$coxSection$coxFitTable$rowCount, 0)
    expect_equal(res_off$adjSection$adjSummaryTable$rowCount, 0)
    expect_equal(res_off$compRisksSection$cifSummaryTable$rowCount, 0)
    expect_equal(res_off$rocSection$rocTable$rowCount, 0)

    # 4. Test Competing Risks Analysis (Aalen-Johansen CIF, Gray's test, Fine-Gray)
    etime <- with(survival::mgus2, ifelse(pstat == 1, ptime, futime))
    event <- with(survival::mgus2, ifelse(pstat == 1, 1, 2 * death))
    df_cr <- data.frame(
        time = etime,
        status = factor(event, levels = 0:2, labels = c("censor", "pcm", "death")),
        sex = survival::mgus2$sex,
        age = survival::mgus2$age
    )

    res_cr <- mSRV_fn(
        data = df_cr,
        elapsed = "time",
        status = "status",
        group = "sex",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showCompRisks = TRUE,
        compEvent = "pcm",
        compCensor = "censor",
        showCifTable = TRUE,
        showCifPlot = TRUE,
        showGrayTest = TRUE,
        showFineGray = TRUE
    )

    expect_s3_class(res_cr, "mSRVResults")
    expect_s3_class(res_cr$compRisksSection$cifSummaryTable, "Table")
    expect_true(res_cr$compRisksSection$cifSummaryTable$rowCount >= 2)

    cif_df <- res_cr$compRisksSection$cifSummaryTable$asDF
    expect_true(all(cif_df$cif >= 0 & cif_df$cif <= 1))

    expect_s3_class(res_cr$compRisksSection$grayTestTable, "Table")
    expect_true(res_cr$compRisksSection$grayTestTable$rowCount >= 2)

    gray_df <- res_cr$compRisksSection$grayTestTable$asDF
    expect_true(all(!is.na(gray_df$stat) & gray_df$stat >= 0))
    expect_true(all(!is.na(gray_df$p) & gray_df$p >= 0 & gray_df$p <= 1))

    expect_s3_class(res_cr$compRisksSection$fineGrayTable, "Table")
    expect_true(res_cr$compRisksSection$fineGrayTable$rowCount >= 2)

    fg_df <- res_cr$compRisksSection$fineGrayTable$asDF
    expect_true(all(!is.na(fg_df$shr) & fg_df$shr > 0))
    expect_true(all(!is.na(fg_df$p) & fg_df$p >= 0 & fg_df$p <= 1))

    # 4b. Test Gray's test is bypassed and tstart_note is set when tstart is specified (Item 10)
    df_cr_tstart <- df_cr
    df_cr_tstart$t0 <- 0
    res_cr_tstart <- mSRV_fn(
        data = df_cr_tstart,
        tstart = "t0",
        elapsed = "time",
        status = "status",
        group = "sex",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showCompRisks = TRUE,
        compEvent = "pcm",
        compCensor = "censor",
        showGrayTest = TRUE
    )
    expect_s3_class(res_cr_tstart, "mSRVResults")
    gray_tbl <- res_cr_tstart$compRisksSection$grayTestTable
    expect_equal(gray_tbl$rowCount, 0)
    expect_true("tstart_note" %in% names(gray_tbl$notes))

    # 4c. Test Competing Risks auto-resolves identical initial default levels
    df_cr_default <- data.frame(
        time = etime,
        status = factor(event, levels = 0:2, labels = c("Alive", "pcm", "death")),
        sex = survival::mgus2$sex,
        age = survival::mgus2$age
    )

    res_cr_default <- mSRV_fn(
        data = df_cr_default,
        elapsed = "time",
        status = "status",
        group = "sex",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showCompRisks = TRUE,
        compEvent = "Alive",
        compCensor = "Alive",
        statusEvent = "Alive",
        showCifTable = TRUE,
        showCifPlot = TRUE
    )
    expect_s3_class(res_cr_default, "mSRVResults")
    expect_s3_class(res_cr_default$compRisksSection$cifSummaryTable, "Table")
    expect_true(res_cr_default$compRisksSection$cifSummaryTable$rowCount > 0)

    # 4c. Test Competing Risks with single status level handles gracefully without error
    df_single <- data.frame(
        time = 1:10,
        status = factor(rep("Alive", 10)),
        sex = factor(rep(c("M", "F"), 5)),
        age = 50
    )
    res_single <- mSRV_fn(
        data = df_single,
        elapsed = "time",
        status = "status",
        group = "sex",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showCompRisks = TRUE,
        compEvent = "Alive",
        compCensor = "Alive",
        statusEvent = "Alive",
        showCifTable = TRUE
    )
    expect_s3_class(res_single, "mSRVResults")
    expect_equal(res_single$compRisksSection$cifSummaryTable$rowCount, 0)

    # 5. Test Counting Process Data (Start-Stop format, cluster)
    res_cp <- mSRV_fn(
        data = survival::heart,
        tstart = "start",
        elapsed = "stop",
        status = "event",
        group = "transplant",
        covariates = c("age", "surgery"),
        subjectId = "id",
        showKm = TRUE,
        showLogRank = TRUE,
        showCox = TRUE
    )

    expect_s3_class(res_cp, "mSRVResults")
    expect_s3_class(res_cp$kmSection$kmSummaryTable, "Table")
    expect_true(res_cp$kmSection$kmSummaryTable$rowCount >= 2)
    expect_s3_class(res_cp$logRankTable, "Table")
    expect_true(res_cp$logRankTable$rowCount >= 1)
    expect_s3_class(res_cp$coxSection$coxCoefTable, "Table")
    expect_true(res_cp$coxSection$coxCoefTable$rowCount >= 3)

    # 6. Test Time-dependent Covariates / Effects (timeDepVars, showTimeDepEffects)
    res_td <- mSRV_fn(
        data = survival::heart,
        tstart = "start",
        elapsed = "stop",
        status = "event",
        group = "transplant",
        covariates = c("age", "surgery"),
        subjectId = "id",
        timeDepVars = "age",
        showTimeDepEffects = TRUE,
        timeDepFunc = "log",
        showCox = TRUE
    )

    expect_s3_class(res_td, "mSRVResults")
    expect_s3_class(res_td$coxSection$timeDepTable, "Table")
    expect_true(res_td$coxSection$timeDepTable$rowCount >= 4)
    td_df <- res_td$coxSection$timeDepTable$asDF
    expect_true(any(grepl("log\\(t\\)", td_df$var)))
    expect_true(all(!is.na(td_df$hr) & td_df$hr > 0))
    expect_true(all(!is.na(td_df$p) & td_df$p >= 0 & td_df$p <= 1))

    # Also test with linear time transform
    res_td_lin <- mSRV_fn(
        data = survival::heart,
        tstart = "start",
        elapsed = "stop",
        status = "event",
        group = "transplant",
        covariates = c("age", "surgery"),
        subjectId = "id",
        timeDepVars = "age",
        showTimeDepEffects = TRUE,
        timeDepFunc = "linear",
        showCox = TRUE
    )
    expect_s3_class(res_td_lin, "mSRVResults")
    td_lin_df <- res_td_lin$coxSection$timeDepTable$asDF
    expect_true(any(grepl("× t", td_lin_df$var)))

    # Test with only timeDepVars (no group, no covariates)
    res_td_only <- mSRV_fn(
        data = survival::heart,
        tstart = "start",
        elapsed = "stop",
        status = "event",
        subjectId = "id",
        timeDepVars = "age",
        showTimeDepEffects = TRUE,
        timeDepFunc = "log",
        showCox = TRUE
    )
    expect_s3_class(res_td_only, "mSRVResults")
    expect_s3_class(res_td_only$coxSection$timeDepTable, "Table")
    expect_true(res_td_only$coxSection$timeDepTable$rowCount >= 2)
})

test_that("mSRV Schoenfeld residuals plots persist state and export properly", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists("mSRV", mode = "function") || !exists("mSRVClass")) {
        r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
        for (rf in sort(r_files)) source(rf, encoding = "UTF-8")
    }
    mSRV_fn <- if (exists("mSRV", mode = "function")) mSRV else jYS::mSRV

    set.seed(42)
    n <- 80
    df <- data.frame(
        time = rexp(n, rate = 0.05),
        status = sample(c(0, 1), n, replace = TRUE, prob = c(0.3, 0.7)),
        grp = sample(c("Control", "Treatment"), n, replace = TRUE),
        cov1 = rnorm(n)
    )

    opts <- mSRVOptions$new(
        elapsed = "time",
        status = "status",
        group = "grp",
        covariates = "cov1",
        showCox = TRUE,
        coxAssump = TRUE,
        showSchoenfeldPlot = TRUE
    )

    an <- mSRVClass$new(options = opts, data = df)
    an$init()

    # Pre-population check in .init()
    sp_init <- an$results$coxSection$schoenfeldPlots
    expect_s3_class(sp_init, "Array")
    expect_true(length(sp_init$itemKeys) >= 2)

    an$run()

    sp <- an$results$coxSection$schoenfeldPlots
    expect_true(length(sp$items) >= 2)

    # Verify item state contains pts and smooth data frames
    grp_item <- sp$get(key = "..group")
    expect_false(is.null(grp_item$state))
    expect_true(is.data.frame(grp_item$state$pts))
    expect_true(is.data.frame(grp_item$state$smooth))

    # Verify PDF export via saveAs
    tmp_pdf1 <- tempfile(fileext = ".pdf")
    on.exit(unlink(c(tmp_pdf1)), add = TRUE)
    grp_item$saveAs(tmp_pdf1)
    expect_true(file.exists(tmp_pdf1))
    expect_gt(file.info(tmp_pdf1)$size, 1000)
})

test_that("mSRV supports Firth's penalized Cox regression", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mSRV_fn <- mSRV

    set.seed(42)
    df_surv <- data.frame(
        time = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
        status = c(1, 1, 1, 1, 1, 1, 1, 0, 0, 0),
        x = c(1, 0, 0, 1, 0, 1, 1, 1, 0, 0)
    )

    if (requireNamespace("coxphf", quietly = TRUE)) {
        res <- mSRV_fn(
            data = df_surv,
            elapsed = "time",
            status = "status",
            covariates = "x",
            showCox = TRUE,
            coxFirth = TRUE,
            coxForest = TRUE,
            coxAssump = TRUE
        )
        expect_s3_class(res, "mSRVResults")
        coef_df <- res$coxSection$coxCoefTable$asDF
        expect_true(nrow(coef_df) > 0)
        expect_true(all(is.finite(coef_df$coef)))

        # Verify Schoenfeld residuals test shows note instead of failing
        assump_table <- res$coxSection$coxAssumpTable
        expect_equal(assump_table$rowCount, 0)

        # Verify firth_note explains penalized ML vs profile LR and Wald z
        coef_tbl <- res$coxSection$coxCoefTable
        expect_true("firth_note" %in% names(coef_tbl$notes))
        expect_match(coef_tbl$notes[["firth_note"]]$note, "penalized maximum likelihood")
        expect_match(coef_tbl$notes[["firth_note"]]$note, "signed z-statistics")
        coef_firth_df <- coef_tbl$asDF
        valid_idx <- which(!is.na(coef_firth_df$p) & coef_firth_df$p > 0 & coef_firth_df$p <= 1)
        expect_true(length(valid_idx) > 0)
        expected_z <- sign(coef_firth_df$coef[valid_idx]) * sqrt(stats::qchisq(coef_firth_df$p[valid_idx], df = 1, lower.tail = FALSE))
        expect_equal(coef_firth_df$z[valid_idx], expected_z, tolerance = 1e-4)

        # Verify droplevels handles empty unused factor level without NaN
        df_surv$unused_fac <- factor(rep(c("A", "B"), length.out = nrow(df_surv)), levels = c("A", "B", "Unused"))
        res_fac <- mSRV_fn(
            data = df_surv,
            elapsed = "time",
            status = "status",
            covariates = c("x", "unused_fac"),
            showCox = TRUE,
            coxFirth = TRUE
        )
        expect_s3_class(res_fac, "mSRVResults")
        coef_fac_df <- res_fac$coxSection$coxCoefTable$asDF
        expect_true(nrow(coef_fac_df) > 0)
        expect_false(any(is.nan(coef_fac_df$coef)))

        # Verify tables where Firth does not apply receive firth_na_note
        df_surv$grp <- factor(rep(c("A", "B"), length.out = nrow(df_surv)))
        res_na_notes <- mSRV_fn(
            data = df_surv,
            elapsed = "time",
            status = "status",
            group = "grp",
            covariates = "x",
            showCox = TRUE,
            coxFirth = TRUE,
            showTimeDepEffects = TRUE,
            timeDepVars = "x",
            showAdjCurves = TRUE,
            adjExposure = "grp"
        )
        expect_true("firth_na_note" %in% names(res_na_notes$coxSection$timeDepTable$notes))
        expect_true("firth_na_note" %in% names(res_na_notes$adjSection$adjSummaryTable$notes))

        # Verify ROC note contains IPCW censoring caveat
        res_roc <- mSRV_fn(
            data = df_surv,
            elapsed = "time",
            status = "status",
            showRoc = TRUE,
            rocPredictors = "x"
        )
        expect_true("roc_note" %in% names(res_roc$rocSection$rocTable$notes))
        expect_match(res_roc$rocSection$rocTable$notes[["roc_note"]]$note, "IPCW")
    } else {
        # Without coxphf, fitting fails with informative notice, without crashing
        res <- mSRV_fn(
            data = df_surv,
            elapsed = "time",
            status = "status",
            covariates = "x",
            showCox = TRUE,
            coxFirth = TRUE
        )
        expect_s3_class(res, "mSRVResults")
        expect_equal(res$coxSection$coxCoefTable$rowCount, 0)
    }
})

test_that("mSRV compact plot states and clustered competing risks work correctly", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mSRV_fn <- mSRV

    set.seed(123)
    etime <- with(survival::mgus2, ifelse(pstat == 1, ptime, futime))
    event <- with(survival::mgus2, ifelse(pstat == 1, 1, 2 * death))
    df_cr <- data.frame(
        time = etime,
        status = factor(event, levels = 0:2, labels = c("censor", "pcm", "death")),
        sex = survival::mgus2$sex,
        age = survival::mgus2$age,
        id = survival::mgus2$id
    )

    res <- mSRV_fn(
        data = df_cr,
        elapsed = "time",
        status = "status",
        group = "sex",
        covariates = "age",
        subjectId = "id",
        showKm = TRUE,
        kmPlot = TRUE,
        showCox = TRUE,
        coxForest = TRUE,
        showCompRisks = TRUE,
        compEvent = "pcm",
        compCensor = "censor",
        showCifTable = TRUE,
        showCifPlot = TRUE,
        showFineGray = TRUE
    )

    expect_s3_class(res, "mSRVResults")

    # 1. Verify KM plot state and render
    km_state <- res$kmSection$kmPlot$state
    expect_false(is.null(km_state))
    expect_true(is.data.frame(km_state$df))
    expect_true("surv" %in% names(km_state$df))
    expect_equal(km_state$group_var, "sex")
    tmp_km <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_km), add = TRUE)
    res$kmSection$kmPlot$saveAs(tmp_km)
    expect_true(file.exists(tmp_km))
    expect_gt(file.info(tmp_km)$size, 500)

    # 2. Verify Cox Forest plot state and render
    forest_state <- res$coxSection$coxForestPlot$state
    expect_false(is.null(forest_state))
    expect_true(is.data.frame(forest_state$coef_df))
    expect_true(all(c("var", "coef", "hr", "lower", "upper") %in% names(forest_state$coef_df)))
    tmp_forest <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_forest), add = TRUE)
    res$coxSection$coxForestPlot$saveAs(tmp_forest)
    expect_true(file.exists(tmp_forest))
    expect_gt(file.info(tmp_forest)$size, 500)

    # 3. Verify CIF plot state and render
    cif_state <- res$compRisksSection$cifPlot$state
    expect_false(is.null(cif_state))
    expect_true(is.data.frame(cif_state$plot_data))
    expect_true(all(c("time", "cif", "cause", "group") %in% names(cif_state$plot_data)))
    tmp_cif <- tempfile(fileext = ".png")
    on.exit(unlink(tmp_cif), add = TRUE)
    res$compRisksSection$cifPlot$saveAs(tmp_cif)
    expect_true(file.exists(tmp_cif))
    expect_gt(file.info(tmp_cif)$size, 500)

    # 4. Verify Fine-Gray table with subjectId includes cluster note
    fg_table <- res$compRisksSection$fineGrayTable
    expect_true(fg_table$rowCount >= 2)
    expect_true("cluster_note" %in% names(fg_table$notes))
    expect_match(fg_table$notes[["cluster_note"]]$note, "Huber-White")
})




test_that("mSRV Step 4: Fine-Gray intervals without ID and G-computation earliest interval", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mSRV_fn <- mSRV

    # 1. Fine-Gray with tstart and NO subjectId
    set.seed(42)
    df_fg_cp <- data.frame(
        tstart = c(0, 5, 0, 3, 0, 4, 0, 6),
        time   = c(5, 10, 3, 8, 4, 9, 6, 12),
        status = factor(c("0", "1", "0", "2", "0", "1", "0", "2"), levels = c("0", "1", "2")),
        x      = rnorm(8),
        grp    = factor(rep(c("A", "B"), 4))
    )

    res_fg <- mSRV_fn(
        data = df_fg_cp,
        elapsed = "time",
        tstart = "tstart",
        status = "status",
        statusEvent = "1",
        compEvent = "1",
        compCensor = "0",
        group = "grp",
        covariates = "x",
        showCompRisks = TRUE,
        showFineGray = TRUE
    )
    fg_tbl <- res_fg$compRisksSection$fineGrayTable
    expect_true("cluster_note" %in% names(fg_tbl$notes))
    expect_match(fg_tbl$notes[["cluster_note"]]$note, "per interval")
    expect_true("fgEntryNoIdWarn" %in% res_fg$itemNames)

    # Confirm no fgEntryNoIdWarn when subjectId IS provided with tstart
    df_fg_cp_id <- df_fg_cp
    df_fg_cp_id$pid <- c(1, 1, 2, 2, 3, 3, 4, 4)
    res_fg_id <- mSRV_fn(
        data = df_fg_cp_id,
        elapsed = "time",
        tstart = "tstart",
        subjectId = "pid",
        status = "status",
        statusEvent = "1",
        compEvent = "1",
        compCensor = "0",
        group = "grp",
        covariates = "x",
        showCompRisks = TRUE,
        showFineGray = TRUE
    )
    expect_false("fgEntryNoIdWarn" %in% res_fg_id$itemNames)

    # 2. G-computation with tstart and NO subjectId: weight_note added
    df_gcomp <- data.frame(
        tstart = c(0, 5, 0, 4, 0, 3, 0, 6, 0, 5, 0, 4),
        time   = c(5, 12, 4, 10, 3, 8, 6, 14, 5, 11, 4, 9),
        event  = c(0, 1, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1),
        grp    = factor(rep(c("Control", "Treated"), each = 6)),
        age    = c(50, 55, 60, 64, 45, 48, 52, 58, 61, 66, 47, 51)
    )

    res_gcomp <- mSRV_fn(
        data = df_gcomp,
        elapsed = "time",
        tstart = "tstart",
        status = "event",
        statusEvent = "1",
        covariates = "age",
        showAdjCurves = TRUE,
        adjExposure = "grp"
    )
    adj_tbl <- res_gcomp$adjSection$adjSummaryTable
    expect_true("weight_note" %in% names(adj_tbl$notes))
    expect_match(adj_tbl$notes[["weight_note"]]$note, "weighted as independent observations")
})

test_that("mSRV Direction 4.6: Cox Firth citations are strictly conditional on coxFirth", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists("mSRV", mode = "function")) {
        r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
        for (rf in sort(r_files)) source(rf)
    }
    mSRV_fn <- if (exists("mSRV", mode = "function")) mSRV else jYS::mSRV

    set.seed(123)
    n <- 40
    df <- data.frame(
        time = rexp(n, rate = 0.1),
        status = sample(c(0, 1), n, replace = TRUE, prob = c(0.4, 0.6)),
        grp = factor(rep(c("Ctrl", "Trt"), each = n / 2)),
        x1 = rnorm(n)
    )

    res_std <- mSRV_fn(data = df, elapsed = "time", status = "status", statusEvent = "1",
                       group = "grp", covariates = "x1", showCox = TRUE, coxFirth = FALSE, showKm = FALSE)
    refs_std <- res_std$getRefs(recurse = TRUE)
    expect_false("firth1993" %in% refs_std)
    expect_false("coxphf" %in% refs_std)

    res_firth <- mSRV_fn(data = df, elapsed = "time", status = "status", statusEvent = "1",
                         group = "grp", covariates = "x1", showCox = TRUE, coxFirth = TRUE, showKm = FALSE)
    refs_firth <- res_firth$getRefs(recurse = TRUE)
    expect_true("firth1993" %in% refs_firth)
    expect_true("coxphf" %in% refs_firth)
})

test_that("mSRV drops unused exposure and factor levels in adjusted survival and time-dependent Cox", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists("mSRV", mode = "function")) {
        r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
        for (rf in sort(r_files)) source(rf)
    }
    mSRV_fn <- if (exists("mSRV", mode = "function")) mSRV else jYS::mSRV

    set.seed(2026)
    n_ab <- 30
    df_unused <- data.frame(
        time = c(rexp(n_ab, 0.08), rexp(5, 0.08)),
        status = c(sample(c(0, 1), n_ab, replace = TRUE, prob = c(0.3, 0.7)), rep(1, 5)),
        exp_grp = factor(c(rep(c("A", "B"), each = n_ab / 2), rep("C", 5)), levels = c("C", "A", "B")),
        fac_cov = factor(c(rep(c("Low", "High"), length.out = n_ab), rep("Low", 5)), levels = c("EmptyFirst", "Low", "High")),
        age = c(rnorm(n_ab, 55, 8), rep(NA_real_, 5))
    )

    res_adj <- mSRV_fn(
        data = df_unused,
        elapsed = "time",
        status = "status",
        statusEvent = "1",
        group = "exp_grp",
        covariates = c("age", "fac_cov"),
        showKm = FALSE,
        showCox = TRUE,
        showTimeDepEffects = TRUE,
        timeDepVars = "fac_cov",
        showAdjCurves = TRUE,
        adjExposure = "exp_grp",
        adjCI = TRUE
    )
    expect_s3_class(res_adj, "mSRVResults")
    adj_df <- res_adj$adjSection$adjSummaryTable$asDF
    expect_equal(nrow(adj_df), 2L)
    expect_equal(sort(adj_df$group), c("A", "B"))
    expect_true(all(is.finite(adj_df$rmst) & adj_df$rmst > 0))
    adj_state <- res_adj$adjSection$adjPlot$state
    expect_false(is.null(adj_state))
    expect_equal(sort(adj_state$levels), c("A", "B"))
    for (lvl in c("A", "B")) {
        expect_true(all(is.finite(adj_state$curves[[lvl]]$surv)))
        expect_true(all(is.finite(adj_state$curves[[lvl]]$lower)))
        expect_true(all(is.finite(adj_state$curves[[lvl]]$upper)))
    }
    td_df <- res_adj$coxSection$timeDepTable$asDF
    expect_true(nrow(td_df) >= 2L)
    expect_true(all(is.finite(td_df$coef)))
})

test_that("mSRV Step 4: Cox forestPlot and Schoenfeld plots honor dark theme and theme palette", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(123)
    n <- 60
    df_cox <- data.frame(
        time = rexp(n, 0.1),
        status = sample(c(0, 1), n, replace = TRUE, prob = c(0.3, 0.7)),
        age = rnorm(n, 55, 8),
        biomarker = rnorm(n, 0, 1)
    )
    an <- mSRVClass$new(
        options = mSRVOptions$new(
            elapsed = "time", status = "status", statusEvent = "1",
            covariates = c("age", "biomarker"),
            showKm = FALSE, showCox = TRUE, coxForest = TRUE,
            coxAssump = TRUE, showSchoenfeldPlot = TRUE
        ),
        data = df_cox
    )
    an$run()
    priv <- an$.__enclos_env__$private
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    bad_pat <- "Scale for|already present|Replacing|deprecated|legend\\.position"

    render_one <- function(fn_name, img) {
        tmp_pdf <- tempfile(fileext = ".pdf")
        grDevices::pdf(tmp_pdf, width = 6, height = 4)
        msgs <- character()
        ok <- tryCatch(
            withCallingHandlers(
                priv[[fn_name]](img, gg_def, dark_theme),
                warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") }
            ),
            finally = {
                if (grDevices::dev.cur() > 1L) grDevices::dev.off()
                unlink(tmp_pdf)
            }
        )
        expect_true(isTRUE(ok), info = fn_name)
        expect_false(any(grepl(bad_pat, msgs, ignore.case = TRUE)), info = paste(fn_name, paste(msgs, collapse = " | ")))
    }

    render_one(".coxForestPlot", an$results$coxSection$coxForestPlot)
    first_sch_item <- an$results$coxSection$schoenfeldPlots$items[[1]]
    render_one(".schoenfeldPlot", first_sch_item)
})

test_that("mSRV adjusted curves auto-switch Survival <-> Competing Risks CIF and compute adjRiskTable & fgRiskTable", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mSRV_fn <- if (exists("mSRV", mode = "function")) mSRV else jYS::mSRV

    # 1. Verify YAML declarations for adjTable, showFgRiskTable, adjRiskTable, fgRiskTable, adjSummaryTable$cif
    a_path <- list.files(c("jamovi", "../../jamovi", "../jamovi", "jYS/jamovi"), pattern = "^msrv\\.a\\.yaml$", full.names = TRUE)[1]
    u_path <- list.files(c("jamovi", "../../jamovi", "../jamovi", "jYS/jamovi"), pattern = "^msrv\\.u\\.yaml$", full.names = TRUE)[1]
    r_path <- list.files(c("jamovi", "../../jamovi", "../jamovi", "jYS/jamovi"), pattern = "^msrv\\.r\\.yaml$", full.names = TRUE)[1]
    ay <- yaml::yaml.load_file(a_path)
    uy <- yaml::yaml.load_file(u_path)
    ry <- yaml::yaml.load_file(r_path)

    opt_names <- vapply(ay$options, `[[`, "", "name")
    expect_true(all(c("adjTable", "showFgRiskTable") %in% opt_names))
    expect_identical(ay$options[[which(opt_names == "adjTable")]]$default, TRUE)
    expect_identical(ay$options[[which(opt_names == "showFgRiskTable")]]$default, TRUE)

    ry_items <- setNames(ry$items, vapply(ry$items, `[[`, "", "name"))
    adj_items <- setNames(ry_items$adjSection$items, vapply(ry_items$adjSection$items, `[[`, "", "name"))
    cr_items <- setNames(ry_items$compRisksSection$items, vapply(ry_items$compRisksSection$items, `[[`, "", "name"))
    expect_true("adjRiskTable" %in% names(adj_items))
    expect_true("fgRiskTable" %in% names(cr_items))
    adj_sum_cols <- setNames(adj_items$adjSummaryTable$columns, vapply(adj_items$adjSummaryTable$columns, function(x) as.character(x$name), ""))
    expect_true("cif" %in% names(adj_sum_cols))
    expect_identical(adj_sum_cols$cif$visible, "(showCompRisks || adjCompRisks)")
    expect_identical(adj_sum_cols$median$visible, "(showCompRisks == FALSE && adjCompRisks == FALSE)")
    adj_risk_cols <- setNames(adj_items$adjRiskTable$columns, vapply(adj_items$adjRiskTable$columns, function(x) as.character(x$name), ""))
    expect_identical(adj_risk_cols$nCompEvent$visible, "(showCompRisks || adjCompRisks)")
    expect_true(all(c("compEvent", "compCensor", "showCompRisks", "adjCompRisks") %in% adj_items$adjSummaryTable$clearWith))
    expect_true(all(c("compEvent", "compCensor", "showCompRisks", "adjCompRisks") %in% adj_items$adjPlot$clearWith))

    u_txt <- paste(readLines(u_path, warn = FALSE), collapse = "\n")
    expect_match(u_txt, "name:\\s*adjTable")
    expect_match(u_txt, "name:\\s*adjCompRisks")
    expect_match(u_txt, "name:\\s*showFgRiskTable")
    expect_match(u_txt, "name:\\s*showCompRisks")
    expect_match(u_txt, "Event and censored levels can be customized under 'Competing Risks Analysis' below")
    expect_match(u_txt, "Also switches Adjusted Survival Curves to Adjusted CIF / RMTL")

    # 2a. Three-valued status with showCompRisks = FALSE stays on survival scale (treats other values as censored)
    etime <- with(survival::mgus2, ifelse(pstat == 0, futime, ptime))
    ev_num <- with(survival::mgus2, ifelse(pstat == 0, 2 * death, 1))
    df_cr <- data.frame(
        time = etime,
        status = factor(ev_num, levels = 0:2, labels = c("censor", "pcm", "death")),
        sex = survival::mgus2$sex,
        age = survival::mgus2$age
    )
    df_bin <- data.frame(
        time = etime,
        bin_ev = ifelse(ev_num == 1, 1L, 0L),
        sex = survival::mgus2$sex,
        age = survival::mgus2$age
    )

    res_adj_surv_3val <- mSRV_fn(
        data = df_cr,
        elapsed = "time",
        status = "status",
        statusEvent = "pcm",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "sex",
        adjCI = TRUE,
        showCompRisks = FALSE
    )
    res_bin <- mSRV_fn(
        data = df_bin,
        elapsed = "time",
        status = "bin_ev",
        statusEvent = "1",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "sex",
        adjCI = TRUE,
        showCompRisks = FALSE
    )
    expect_s3_class(res_adj_surv_3val, "mSRVResults")
    adj_tbl_3val <- res_adj_surv_3val$adjSection$adjSummaryTable
    expect_false("comp_switch_note" %in% names(adj_tbl_3val$notes))
    expect_equal(adj_tbl_3val$getColumn("rmst")$title, "Adjusted RMST")
    expect_false(adj_tbl_3val$getColumn("cif")$visible)
    expect_true(adj_tbl_3val$getColumn("median")$visible)
    expect_identical(res_adj_surv_3val$adjSection$adjPlot$state$mode, "survival")
    expect_equal(adj_tbl_3val$asDF$n, res_bin$adjSection$adjSummaryTable$asDF$n)
    expect_equal(adj_tbl_3val$asDF$events, res_bin$adjSection$adjSummaryTable$asDF$events)
    expect_equal(adj_tbl_3val$asDF$median, res_bin$adjSection$adjSummaryTable$asDF$median, tolerance = 1e-8)
    expect_equal(adj_tbl_3val$asDF$rmst, res_bin$adjSection$adjSummaryTable$asDF$rmst, tolerance = 1e-8)
    for (z in c("F", "M")) {
        expect_equal(
            res_adj_surv_3val$adjSection$adjPlot$state$curves[[z]]$surv,
            res_bin$adjSection$adjPlot$state$curves[[z]]$surv,
            tolerance = 1e-8
        )
    }

    # Numeric 3-valued status (0, 1, 2) with showCompRisks = FALSE also stays on survival scale
    df_cr_num <- df_cr
    df_cr_num$status <- ev_num
    res_adj_num_3val <- mSRV_fn(
        data = df_cr_num,
        elapsed = "time",
        status = "status",
        statusEvent = "1",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "sex",
        showCompRisks = FALSE
    )
    expect_identical(res_adj_num_3val$adjSection$adjPlot$state$mode, "survival")
    expect_equal(res_adj_num_3val$adjSection$adjSummaryTable$asDF$rmst, res_bin$adjSection$adjSummaryTable$asDF$rmst, tolerance = 1e-8)

    # 2b. Competing risks CIF mode in adjSection (mgus2) when showCompRisks = TRUE
    res_adj_pcm <- mSRV_fn(
        data = df_cr,
        elapsed = "time",
        status = "status",
        statusEvent = "pcm",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "sex",
        adjCI = TRUE,
        showCompRisks = TRUE,
        compEvent = "pcm",
        compCensor = "censor"
    )
    expect_s3_class(res_adj_pcm, "mSRVResults")
    adj_tbl_pcm <- res_adj_pcm$adjSection$adjSummaryTable
    expect_true("comp_switch_note" %in% names(adj_tbl_pcm$notes))
    expect_true(adj_tbl_pcm$getColumn("cif")$visible)
    expect_false(adj_tbl_pcm$getColumn("median")$visible)
    df_pcm <- adj_tbl_pcm$asDF
    expect_equal(nrow(df_pcm), 2L)
    expect_true(all(is.finite(df_pcm$cif) & df_pcm$cif > 0 & df_pcm$cif < 1))
    expect_true(all(is.finite(df_pcm$rmst) & df_pcm$rmst > 0))
    expect_equal(adj_tbl_pcm$getColumn("rmst")$title, "Adjusted RMTL")

    st_pcm <- res_adj_pcm$adjSection$adjPlot$state
    expect_identical(st_pcm$mode, "cif")
    expect_identical(st_pcm$event_val, "pcm")
    for (z in st_pcm$levels) {
        c_z <- st_pcm$curves[[z]]
        expect_true(all(diff(c_z$cif) >= -1e-12))
        expect_true(all(c_z$lower <= c_z$cif + 1e-12 & c_z$cif <= c_z$upper + 1e-12))
    }

    # Switching target event to "death" in compRisks switches adjSection CIF to "death",
    # and sum of cause-specific adjusted CIFs <= 1
    res_adj_death <- mSRV_fn(
        data = df_cr,
        elapsed = "time",
        status = "status",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "sex",
        adjCI = FALSE,
        showCompRisks = TRUE,
        compEvent = "death",
        compCensor = "censor"
    )
    df_death <- res_adj_death$adjSection$adjSummaryTable$asDF
    expect_identical(res_adj_death$adjSection$adjPlot$state$event_val, "death")
    expect_true(all(df_pcm$cif + df_death$cif <= 1 + 1e-8))

    # Render CIF adjPlot cleanly under dark theme with zero warnings
    an_cif <- mSRVClass$new(
        options = mSRVOptions$new(
            elapsed = "time", status = "status", statusEvent = "pcm",
            covariates = "age", showKm = FALSE, showCox = FALSE,
            showAdjCurves = TRUE, adjExposure = "sex", adjCI = TRUE,
            showCompRisks = TRUE, compEvent = "pcm", compCensor = "censor"
        ),
        data = df_cr
    )
    an_cif$run()
    priv <- an_cif$.__enclos_env__$private
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    tmp_pdf <- tempfile(fileext = ".pdf")
    grDevices::pdf(tmp_pdf, width = 6, height = 4)
    msgs <- character()
    ok_cif_plot <- tryCatch(
        withCallingHandlers(
            priv$.adjPlot(an_cif$results$adjSection$adjPlot, gg_def, dark_theme),
            warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") }
        ),
        finally = {
            if (grDevices::dev.cur() > 1L) grDevices::dev.off()
            unlink(tmp_pdf)
        }
    )
    expect_true(isTRUE(ok_cif_plot))
    expect_false(any(grepl("Scale for|already present|Replacing|deprecated|legend\\.position", msgs, ignore.case = TRUE)))

    # 3. Single-event binary data keeps mode == "survival" even when showCompRisks = TRUE
    res_bin_cr <- mSRV_fn(
        data = df_bin,
        elapsed = "time",
        status = "bin_ev",
        statusEvent = "1",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "sex",
        showCompRisks = TRUE
    )
    expect_identical(res_bin_cr$adjSection$adjPlot$state$mode, "survival")
    expect_false("comp_switch_note" %in% names(res_bin_cr$adjSection$adjSummaryTable$notes))
    expect_equal(res_bin_cr$adjSection$adjSummaryTable$getColumn("rmst")$title, "Adjusted RMST")
    expect_false(res_bin_cr$adjSection$adjSummaryTable$getColumn("cif")$visible)
    expect_true(res_bin_cr$adjSection$adjSummaryTable$getColumn("median")$visible)

    # 4. Counting-process (tstart + subjectId) works in Adjusted CIF mode
    df_cp <- na.omit(df_cr)
    df_cp$t0 <- 0
    df_cp$id <- seq_len(nrow(df_cp))
    res_cp <- mSRV_fn(
        data = df_cp,
        tstart = "t0",
        elapsed = "time",
        status = "status",
        statusEvent = "pcm",
        subjectId = "id",
        covariates = "age",
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "sex",
        showCompRisks = TRUE,
        compEvent = "pcm",
        compCensor = "censor"
    )
    expect_identical(res_cp$adjSection$adjPlot$state$mode, "cif")
    expect_equal(res_cp$adjSection$adjSummaryTable$asDF$cif, df_pcm$cif, tolerance = 1e-6)

    # 5. Direct tests of .computeRiskTableRows & .fillRiskTable for adjRiskTable (survival & CIF) and fgRiskTable
    dat_fg <- na.omit(df_cr)
    dat_fg$..time <- dat_fg$time
    dat_fg$..comp_event <- priv$.recodeCompRisksStatus(dat_fg$status, "censor", "pcm", "death")
    tp <- priv$.getRiskTimePoints(max(dat_fg$..time))

    # Grouped competing risks (Fine-Gray & adjRiskTable CIF mode)
    rt_comp <- priv$.computeRiskTableRows(
        dat_sub = dat_fg,
        time_points = tp,
        group_col = dat_fg$sex,
        has_tstart = FALSE,
        has_cluster = FALSE,
        comp_mode = TRUE,
        event_val = "pcm",
        comp_vals = "death"
    )
    expect_true(all(c("F", "M") %in% rt_comp$group))
    f_rows <- rt_comp[rt_comp$group == "F", ]
    expect_equal(f_rows$nAtRisk[1], sum(dat_fg$sex == "F"))
    expect_true(all(diff(f_rows$nAtRisk) <= 0))
    expect_true(all(diff(f_rows$nEvent) >= 0))
    expect_true(all(diff(f_rows$nCompEvent) >= 0))
    expect_equal(tail(f_rows$nEvent, 1), sum(dat_fg$sex == "F" & dat_fg$status == "pcm" & dat_fg$time <= tail(tp, 1)))
    expect_equal(tail(f_rows$nCompEvent, 1), sum(dat_fg$sex == "F" & dat_fg$status == "death" & dat_fg$time <= tail(tp, 1)))

    # Ungrouped competing risks (Fine-Gray with continuous covariates only)
    rt_all <- priv$.computeRiskTableRows(
        dat_sub = dat_fg,
        time_points = tp,
        group_col = NULL,
        has_tstart = FALSE,
        has_cluster = FALSE,
        comp_mode = TRUE,
        event_val = "pcm",
        comp_vals = "death"
    )
    expect_true(all(rt_all$group == "All"))
    expect_equal(rt_all$nAtRisk[1], nrow(dat_fg))
    expect_equal(tail(rt_all$nEvent, 1), sum(dat_fg$status == "pcm" & dat_fg$time <= tail(tp, 1)))
    expect_equal(tail(rt_all$nCompEvent, 1), sum(dat_fg$status == "death" & dat_fg$time <= tail(tp, 1)))

    # Populate a native jmvcore::Table matching fgRiskTable/adjRiskTable schema
    tbl_mock <- jmvcore::Table$new(
        options = an_cif$options,
        name = "fgRiskTable",
        title = "Fine-Gray Risk Table (Observed)",
        columns = list(
            list(name = "group", title = "Group", type = "text"),
            list(name = "time", title = "Time", type = "number"),
            list(name = "nAtRisk", title = "N at Risk", type = "integer"),
            list(name = "nEvent", title = "Target Events", type = "integer"),
            list(name = "nCompEvent", title = "Competing Events", type = "integer")
        )
    )
    priv$.fillRiskTable(tbl_mock, rt_comp, comp_mode = TRUE, event_col_title = "Target Events")
    expect_equal(tbl_mock$rowCount, nrow(rt_comp))
    expect_identical(tbl_mock$asDF$nAtRisk, rt_comp$nAtRisk)
    expect_identical(tbl_mock$asDF$nCompEvent, rt_comp$nCompEvent)

    # Survival-mode table hides nCompEvent cleanly and matches kmRiskTable on single-event data
    df_km_sub <- na.omit(df_bin)
    df_km_sub$..time <- df_km_sub$time
    df_km_sub$..event <- df_km_sub$bin_ev
    rt_surv <- priv$.computeRiskTableRows(
        dat_sub = df_km_sub,
        time_points = tp,
        group_col = df_km_sub$sex,
        has_tstart = FALSE,
        has_cluster = FALSE,
        comp_mode = FALSE
    )
    priv$.fillRiskTable(tbl_mock, rt_surv, comp_mode = FALSE, event_col_title = "N Events")
    expect_equal(tbl_mock$getColumn("nEvent")$title, "N Events")
    expect_equal(tbl_mock$rowCount, nrow(rt_surv))
})

test_that("mSRV flags aliased exposure levels and blanks their adjusted summary rows", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mSRV_fn <- if (exists("mSRV", mode = "function")) mSRV else jYS::mSRV

    set.seed(77)
    n <- 80
    # 1. Survival mode: Site nested in Treatment (A -> S1,S2; B -> S3,S4), age non-collinear
    df_nested <- data.frame(
        time = rexp(n, rate = 0.08),
        status = sample(c(0, 1), n, replace = TRUE, prob = c(0.3, 0.7)),
        treatment = factor(rep(c("A", "B"), each = n / 2)),
        site = factor(c(rep(c("S1", "S2"), each = n / 4), rep(c("S3", "S4"), each = n / 4))),
        age = rnorm(n, mean = 60, sd = 10)
    )

    res_nested <- mSRV_fn(
        data = df_nested,
        elapsed = "time",
        status = "status",
        statusEvent = "1",
        covariates = c("age", "site"),
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "treatment",
        adjCI = TRUE
    )
    expect_true("adjAliasedExposure" %in% res_nested$itemNames)
    notice_obj <- res_nested$get("adjAliasedExposure")
    expect_identical(notice_obj$.__enclos_env__$private$.type, jmvcore::NoticeType$WARNING)
    expect_match(notice_obj$content, "site")
    expect_false(grepl("\\bage\\b", notice_obj$content))

    df_sum <- res_nested$adjSection$adjSummaryTable$asDF
    expect_equal(nrow(df_sum), 2L)
    expect_true(is.finite(df_sum$rmst[df_sum$group == "A"]))
    expect_true(is.na(df_sum$median[df_sum$group == "B"]))
    expect_true(is.na(df_sum$rmst[df_sum$group == "B"]))
    expect_false("B" %in% res_nested$adjSection$adjPlot$state$levels)
    expect_false("B" %in% names(res_nested$adjSection$adjPlot$state$curves))

    # 2. Three-level partial aliasing: S1 has T1 & T2, S2 has T3 only
    n3 <- 90
    df_partial <- data.frame(
        time = rexp(n3, rate = 0.07),
        status = sample(c(0, 1), n3, replace = TRUE, prob = c(0.25, 0.75)),
        treatment = factor(rep(c("T1", "T2", "T3"), each = n3 / 3)),
        site = factor(c(rep("S1", 2 * (n3 / 3)), rep("S2", n3 / 3))),
        age = rnorm(n3, mean = 55, sd = 8)
    )
    res_partial <- mSRV_fn(
        data = df_partial,
        elapsed = "time",
        status = "status",
        statusEvent = "1",
        covariates = c("age", "site"),
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "treatment",
        adjCI = TRUE
    )
    expect_true("adjAliasedExposure" %in% res_partial$itemNames)
    expect_match(res_partial$get("adjAliasedExposure")$content, "site")
    df_part_sum <- res_partial$adjSection$adjSummaryTable$asDF
    expect_true(is.finite(df_part_sum$rmst[df_part_sum$group == "T1"]))
    expect_true(is.finite(df_part_sum$rmst[df_part_sum$group == "T2"]))
    expect_true(is.na(df_part_sum$median[df_part_sum$group == "T3"]))
    expect_true(is.na(df_part_sum$rmst[df_part_sum$group == "T3"]))
    expect_equal(res_partial$adjSection$adjPlot$state$levels, c("T1", "T2"))

    # 3. Competing risks CIF mode: collinear covariate blanks aliased exposure row and warns
    df_nested_cr <- df_nested
    df_nested_cr$status <- factor(
        sample(c("censor", "event1", "event2"), n, replace = TRUE, prob = c(0.3, 0.4, 0.3)),
        levels = c("censor", "event1", "event2")
    )
    res_cr_alias <- mSRV_fn(
        data = df_nested_cr,
        elapsed = "time",
        status = "status",
        statusEvent = "event1",
        covariates = c("age", "site"),
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "treatment",
        showCompRisks = TRUE,
        compEvent = "event1",
        compCensor = "censor"
    )
    expect_true("adjAliasedExposure" %in% res_cr_alias$itemNames)
    expect_match(res_cr_alias$get("adjAliasedExposure")$content, "site")
    df_cr_sum <- res_cr_alias$adjSection$adjSummaryTable$asDF
    expect_true(is.finite(df_cr_sum$cif[df_cr_sum$group == "A"]))
    expect_true(is.na(df_cr_sum$cif[df_cr_sum$group == "B"]))
    expect_true(is.na(df_cr_sum$rmst[df_cr_sum$group == "B"]))
    expect_false("B" %in% res_cr_alias$adjSection$adjPlot$state$levels)

    # 4. Collinear covariates only (not collinear with exposure) produce no aliasing warning
    df_cov_only <- df_nested
    df_cov_only$age_months <- df_cov_only$age * 12
    res_cov_only <- mSRV_fn(
        data = df_cov_only,
        elapsed = "time",
        status = "status",
        statusEvent = "1",
        covariates = c("age", "age_months"),
        showKm = FALSE,
        showCox = FALSE,
        showAdjCurves = TRUE,
        adjExposure = "treatment"
    )
    expect_false("adjAliasedExposure" %in% res_cov_only$itemNames)
    df_cov_sum <- res_cov_only$adjSection$adjSummaryTable$asDF
    expect_true(all(is.finite(df_cov_sum$rmst)))
    expect_equal(res_cov_only$adjSection$adjPlot$state$levels, c("A", "B"))
})

test_that("mSRV supports RCS (3-5 knots, non-linearity tests, dose-response HR/sHR plots) across Cox, Firth Cox, and Fine-Gray", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists(".rcsEvalBasis", mode = "function")) {
        r_rcs <- list.files(c("R", "../../R", "../R"), pattern = "^rcs_helpers\\.R$", full.names = TRUE)
        expect_true(length(r_rcs) >= 1)
        source(r_rcs[1])
    }
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^msrv\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    # 1. YAML configuration verification
    yml_a <- yaml::yaml.load_file(list.files(c("jamovi", "../../jamovi", "../jamovi"), pattern = "^msrv\\.a\\.yaml$", full.names = TRUE)[1])
    yml_r <- yaml::yaml.load_file(list.files(c("jamovi", "../../jamovi", "../jamovi"), pattern = "^msrv\\.r\\.yaml$", full.names = TRUE)[1])
    opt_names <- vapply(yml_a$options, function(x) x$name, character(1))
    expect_true(all(c("rcsVars", "rcsKnots", "rcsRef", "rcsRefValue", "showRcsPlot", "rcsXRange", "rcsXMin", "rcsXMax", "rcsYLimit", "rcsYMin", "rcsYMax", "rcsLogY", "rcsShowRug", "adjCompRisks") %in% opt_names))
    cox_sec <- yml_r$items[[which(vapply(yml_r$items, function(x) x$name == "coxSection", logical(1)))]]
    expect_true(grepl("rcsVars", cox_sec$visible, fixed = TRUE))
    cox_items <- cox_sec$items
    expect_true(all(c("coxRcsTable", "coxRcsPlots") %in% vapply(cox_items, function(x) x$name, character(1))))
    cr_items <- yml_r$items[[which(vapply(yml_r$items, function(x) x$name == "compRisksSection", logical(1)))]]$items
    expect_true(all(c("fgRcsTable", "fgRcsPlots") %in% vapply(cr_items, function(x) x$name, character(1))))

    make_rcs_srv_opts <- function(elapsed, status, statusEvent, covariates = NULL, rcsVars = NULL, group = NULL,
                                  subjectId = NULL, showCox = TRUE, coxFirth = FALSE, coxForest = FALSE,
                                  coxAssump = FALSE, showCompRisks = FALSE, showFineGray = FALSE,
                                  compEvent = NULL, compCensor = NULL, showAdjCurves = FALSE, adjExposure = NULL,
                                  adjCompRisks = FALSE,
                                  rcsKnots = "k4", rcsRef = "median", rcsRefValue = "",
                                  showRcsPlot = TRUE, rcsXRange = "p25_975", rcsXMin = "", rcsXMax = "",
                                  rcsYLimit = FALSE, rcsYMin = 0.2, rcsYMax = 5, rcsLogY = FALSE, rcsShowRug = TRUE) {
        cls <- R6::R6Class("TestSrvRcsOptions", inherit = mSRVOptions,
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
                    private$..adjCompRisks <- jmvcore::OptionBool$new("adjCompRisks", adjCompRisks, default = FALSE)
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
                    self$.addOption(private$..adjCompRisks)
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
                rcsShowRug = function() private$..rcsShowRug$value,
                adjCompRisks = function() private$..adjCompRisks$value
            ),
            private = list(
                ..rcsVars = NA, ..rcsKnots = NA, ..rcsRef = NA, ..rcsRefValue = NA,
                ..showRcsPlot = NA, ..rcsXRange = NA, ..rcsXMin = NA, ..rcsXMax = NA,
                ..rcsYLimit = NA, ..rcsYMin = NA, ..rcsYMax = NA, ..rcsLogY = NA, ..rcsShowRug = NA,
                ..adjCompRisks = NA
            )
        )
        cls$new(
            elapsed = elapsed, status = status, statusEvent = statusEvent,
            covariates = covariates, group = group, subjectId = subjectId,
            showKm = FALSE, showLogRank = FALSE,
            showCox = showCox, coxFirth = coxFirth, coxForest = coxForest, coxAssump = coxAssump,
            showCompRisks = showCompRisks, showFineGray = showFineGray,
            compEvent = compEvent, compCensor = compCensor,
            showCifTable = FALSE, showCifPlot = FALSE, showGrayTest = FALSE,
            showAdjCurves = showAdjCurves, adjExposure = adjExposure
        )
    }

    attach_rcs_srv_results <- function(analysis) {
        opts <- analysis$options
        make_rcs_tbl <- function(name, title) {
            jmvcore::Table$new(
                options = opts, name = name, title = title,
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
        }
        analysis$results$coxSection$add(make_rcs_tbl("coxRcsTable", "Restricted Cubic Splines \u2013 Non-linearity Test (Cox)"))
        analysis$results$coxSection$add(jmvcore::Array$new(
            options = opts, name = "coxRcsPlots", title = "Dose-Response Curves \u2013 Hazard Ratio",
            template = jmvcore::Image$new(options = opts, name = "$key", width = 600, height = 450, renderFun = ".coxRcsPlot")
        ))
        analysis$results$compRisksSection$add(make_rcs_tbl("fgRcsTable", "Restricted Cubic Splines \u2013 Non-linearity Test (Fine-Gray)"))
        analysis$results$compRisksSection$add(jmvcore::Array$new(
            options = opts, name = "fgRcsPlots", title = "Dose-Response Curves \u2013 Subdistribution Hazard Ratio",
            template = jmvcore::Image$new(options = opts, name = "$key", width = 600, height = 450, renderFun = ".fgRcsPlot")
        ))
        analysis
    }

    # Simulated survival cohort with strongly J/U-shaped non-linear hazard on biomarker
    set.seed(88)
    n <- 320
    biomarker <- rnorm(n, mean = 30, sd = 6)
    sex <- factor(sample(c("F", "M"), n, replace = TRUE))
    arm <- factor(sample(c("Ctrl", "Trt"), n, replace = TRUE))
    eta_h <- 0.05 * ((biomarker - 30)^2) + ifelse(sex == "M", 0.3, 0) + ifelse(arm == "Trt", -0.35, 0)
    t_event <- 0.1 + rexp(n, rate = 0.015 * exp(pmin(eta_h, 5)))
    t_cens <- runif(n, 2, 35)
    t_obs <- pmin(t_event, t_cens)
    ev_bin <- factor(ifelse(t_event <= t_cens, "Dead", "Alive"), levels = c("Alive", "Dead"))

    # Competing risks event (cause1 driven nonlinearly by biomarker)
    t_comp <- 0.1 + rexp(n, rate = 0.025)
    t_fg <- pmin(t_event, t_comp, t_cens)
    ev_cr <- factor(ifelse(t_event <= pmin(t_comp, t_cens), "Relapse",
                    ifelse(t_comp <= pmin(t_event, t_cens), "DeathOther", "Censor")),
                    levels = c("Censor", "Relapse", "DeathOther"))

    df_srv <- data.frame(id = seq_len(n), time = t_obs, status = ev_bin, time_cr = t_fg, status_cr = ev_cr,
                         biomarker = biomarker, sex = sex, arm = arm)

    # 2. Standard Cox regression with RCS (k = 4, custom ref = 30, PH test, forest plot)
    opts_cox <- make_rcs_srv_opts(
        elapsed = "time", status = "status", statusEvent = "Dead",
        covariates = "sex", rcsVars = "biomarker", group = "arm",
        showCox = TRUE, coxFirth = FALSE, coxForest = TRUE, coxAssump = TRUE,
        rcsKnots = "k4", rcsRef = "custom", rcsRefValue = "30",
        rcsXRange = "p25_975", rcsYLimit = TRUE, rcsYMin = 0.3, rcsYMax = 8, rcsShowRug = TRUE
    )
    an_cox <- attach_rcs_srv_results(mSRVClass$new(options = opts_cox, data = df_srv))
    an_cox$run()

    cox_coef_df <- an_cox$results$coxSection$coxCoefTable$asDF
    expect_true(all(c("biomarker (RCS linear)", "biomarker (RCS spline 1)", "biomarker (RCS spline 2)") %in% cox_coef_df$var))
    expect_true("rcs_forest_note" %in% names(an_cox$results$coxSection$coxCoefTable$notes))
    expect_true("harrell2015" %in% an_cox$results$coxSection$coxCoefTable$getRefs())
    # Linear forest plot should only have non-RCS terms (arm, sex)
    cox_f_vars <- an_cox$results$coxSection$coxForestPlot$state$coef_df$var
    expect_false(any(grepl("RCS", cox_f_vars)))

    # PH test table cleans RCS labels
    expect_true(any(grepl("biomarker \\(RCS linear\\)", an_cox$results$coxSection$coxAssumpTable$asDF$var)))

    cox_rcs_df <- an_cox$results$coxSection$get("coxRcsTable")$asDF
    expect_equal(nrow(cox_rcs_df), 1L)
    expect_equal(cox_rcs_df$var, "biomarker")
    expect_equal(cox_rcs_df$knots, 4L)
    expect_equal(cox_rcs_df$refVal, 30, tolerance = 1e-6)
    expect_lt(cox_rcs_df$overallP, 0.001)
    expect_lt(cox_rcs_df$nlP, 0.001)

    priv_cox <- an_cox$.__enclos_env__$private
    sum_cox <- priv_cox$.last_cox_rcs_summaries[["biomarker"]]
    expect_true(isTRUE(sum_cox$ok))
    ref_row_cox <- sum_cox$curve[which.min(abs(sum_cox$curve$x - 30)), ]
    expect_equal(ref_row_cox$ratio, 1.0, tolerance = 1e-10)
    expect_equal(ref_row_cox$lower, 1.0, tolerance = 1e-10)
    expect_equal(ref_row_cox$upper, 1.0, tolerance = 1e-10)

    # Render Cox HR dose-response curve PNG cleanly
    cox_img <- an_cox$results$coxSection$get("coxRcsPlots")$get(key = "biomarker")
    expect_true(!is.null(cox_img))
    tmp_cox_png <- tempfile(fileext = ".png")
    grDevices::png(tmp_cox_png, width = 600, height = 450)
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    thm <- list(color = c("#333333", "#6B9DE8"), fill = c("#FFFFFF", "#A6C4F1"), palette = "jmv", bw = FALSE)
    ok_cox_plot <- tryCatch(
        priv_cox$.coxRcsPlot(cox_img, gg_def, thm),
        finally = { if (grDevices::dev.cur() > 1L) grDevices::dev.off() }
    )
    expect_true(isTRUE(ok_cox_plot))
    expect_true(file.exists(tmp_cox_png) && file.info(tmp_cox_png)$size > 1000)
    unlink(tmp_cox_png)

    # 3. Firth penalized Cox regression with RCS (3 knots, median ref)
    if (requireNamespace("coxphf", quietly = TRUE)) {
        opts_cf <- make_rcs_srv_opts(
            elapsed = "time", status = "status", statusEvent = "Dead",
            covariates = "sex", rcsVars = "biomarker",
            showCox = TRUE, coxFirth = TRUE, rcsKnots = "k3", rcsRef = "median"
        )
        an_cf <- attach_rcs_srv_results(mSRVClass$new(options = opts_cf, data = df_srv))
        an_cf$run()
        cf_rcs_df <- an_cf$results$coxSection$get("coxRcsTable")$asDF
        expect_equal(nrow(cf_rcs_df), 1L)
        expect_equal(cf_rcs_df$knots, 3L)
        expect_equal(cf_rcs_df$overallDf, 2L)
        expect_equal(cf_rcs_df$nlDf, 1L)
        expect_equal(cf_rcs_df$refVal, median(df_srv$biomarker), tolerance = 1e-6)
        expect_lt(cf_rcs_df$nlP, 0.01)
        expect_true(all(c("firth1993", "coxphf", "harrell2015") %in% an_cf$results$coxSection$coxCoefTable$getRefs()))
    }

    # 4. Fine-Gray Competing Risks regression with RCS (5 knots, robust sandwich SE & sHR dose-response plot)
    opts_fg <- make_rcs_srv_opts(
        elapsed = "time_cr", status = "status_cr", statusEvent = "Relapse",
        covariates = "sex", rcsVars = "biomarker", subjectId = "id",
        showCox = FALSE, showCompRisks = TRUE, showFineGray = TRUE,
        compEvent = "Relapse", compCensor = "Censor",
        rcsKnots = "k5", rcsRef = "mean", rcsXRange = "p01_99", rcsLogY = TRUE
    )
    an_fg <- attach_rcs_srv_results(mSRVClass$new(options = opts_fg, data = df_srv))
    an_fg$run()

    fg_coef_df <- an_fg$results$compRisksSection$fineGrayTable$asDF
    expect_true(all(c("biomarker (RCS linear)", "biomarker (RCS spline 1)", "biomarker (RCS spline 2)", "biomarker (RCS spline 3)") %in% fg_coef_df$var))
    expect_true("harrell2015" %in% an_fg$results$compRisksSection$fineGrayTable$getRefs())

    fg_rcs_df <- an_fg$results$compRisksSection$get("fgRcsTable")$asDF
    expect_equal(nrow(fg_rcs_df), 1L)
    expect_equal(fg_rcs_df$var, "biomarker")
    expect_equal(fg_rcs_df$knots, 5L)
    expect_equal(fg_rcs_df$overallDf, 4L)
    expect_equal(fg_rcs_df$nlDf, 3L)
    expect_equal(fg_rcs_df$refVal, mean(df_srv$biomarker), tolerance = 1e-6)
    expect_lt(fg_rcs_df$nlP, 0.01)

    priv_fg <- an_fg$.__enclos_env__$private
    fg_img <- an_fg$results$compRisksSection$get("fgRcsPlots")$get(key = "biomarker")
    expect_true(!is.null(fg_img))
    expect_equal(fg_img$state$ratio_label, "sHR")
    tmp_fg_png <- tempfile(fileext = ".png")
    grDevices::png(tmp_fg_png, width = 600, height = 450)
    ok_fg_plot <- tryCatch(
        priv_fg$.fgRcsPlot(fg_img, gg_def, thm),
        finally = { if (grDevices::dev.cur() > 1L) grDevices::dev.off() }
    )
    expect_true(isTRUE(ok_fg_plot))
    expect_true(file.exists(tmp_fg_png) && file.info(tmp_fg_png)$size > 1000)
    unlink(tmp_fg_png)

    # 5. Adjusted Survival Curves cleanly include non-linear RCS confounders alongside exposure
    opts_adj <- make_rcs_srv_opts(
        elapsed = "time", status = "status", statusEvent = "Dead",
        covariates = "sex", rcsVars = "biomarker",
        showCox = FALSE, showAdjCurves = TRUE, adjExposure = "arm",
        rcsKnots = "k4"
    )
    an_adj <- attach_rcs_srv_results(mSRVClass$new(options = opts_adj, data = df_srv))
    an_adj$run()
    adj_sum <- an_adj$results$adjSection$adjSummaryTable$asDF
    expect_true(all(is.finite(adj_sum$rmst)))

    # 6. Cox section populated when ONLY rcsVars is provided (no covariates, no group)
    opts_rcs_only <- make_rcs_srv_opts(
        elapsed = "time", status = "status", statusEvent = "Dead",
        covariates = NULL, group = NULL, rcsVars = "biomarker",
        showCox = TRUE, rcsKnots = "k4"
    )
    an_rcs_only <- attach_rcs_srv_results(mSRVClass$new(options = opts_rcs_only, data = df_srv))
    an_rcs_only$run()
    expect_true(an_rcs_only$results$coxSection$coxFitTable$rowCount > 0)
    expect_equal(an_rcs_only$results$coxSection$coxCoefTable$rowCount, 3L)
    expect_equal(an_rcs_only$results$coxSection$get("coxRcsTable")$rowCount, 1L)
    expect_true(!is.null(an_rcs_only$results$coxSection$get("coxRcsPlots")$get(key = "biomarker")))

    # 7. adjCompRisks = TRUE with showCompRisks = FALSE switches Adjusted Curves to CIF/RMTL on 3-level data
    df_cr3 <- df_srv
    df_cr3$status_cr <- factor(
        ifelse(df_srv$status == "Alive", "Censor",
               ifelse(seq_len(n) %% 3L == 0L, "Other", "Dead")),
        levels = c("Censor", "Dead", "Other")
    )
    opts_adj_cr <- make_rcs_srv_opts(
        elapsed = "time", status = "status_cr", statusEvent = "Dead",
        covariates = "sex", showCox = FALSE,
        showAdjCurves = TRUE, adjExposure = "arm",
        showCompRisks = FALSE, adjCompRisks = TRUE,
        compEvent = "Dead", compCensor = "Censor"
    )
    an_adj_cr <- attach_rcs_srv_results(mSRVClass$new(options = opts_adj_cr, data = df_cr3))
    an_adj_cr$run()
    expect_identical(an_adj_cr$results$adjSection$adjPlot$state$mode, "cif")
    expect_false("adj_cr_binary_note" %in% names(an_adj_cr$results$adjSection$adjSummaryTable$notes))
    expect_true(isTRUE(opts_adj_cr$eval("(showCompRisks || adjCompRisks)")))
    expect_false(isTRUE(opts_adj_cr$eval("(showCompRisks == FALSE && adjCompRisks == FALSE)")))
    expect_identical(opts_adj_cr$eval("(showCompRisks == FALSE && adjCompRisks == FALSE)"), FALSE)
    expect_identical(opts_adj$eval("(showCompRisks || adjCompRisks)"), FALSE)
    expect_identical(opts_adj$eval("(showCompRisks == FALSE && adjCompRisks == FALSE)"), TRUE)

    opts_show_cr <- make_rcs_srv_opts(
        elapsed = "time", status = "status_cr", statusEvent = "Dead",
        covariates = "sex", showCox = FALSE,
        showAdjCurves = TRUE, adjExposure = "arm",
        showCompRisks = TRUE, adjCompRisks = FALSE,
        compEvent = "Dead", compCensor = "Censor"
    )
    an_show_cr <- attach_rcs_srv_results(mSRVClass$new(options = opts_show_cr, data = df_cr3))
    an_show_cr$run()
    df_a1 <- an_adj_cr$results$adjSection$adjSummaryTable$asDF
    df_a2 <- an_show_cr$results$adjSection$adjSummaryTable$asDF
    expect_equal(df_a1$cif, df_a2$cif, tolerance = 1e-6)
    expect_equal(df_a1$rmst, df_a2$rmst, tolerance = 1e-6)

    # 8. adjCompRisks = TRUE on binary status keeps survival mode and sets explanatory note
    opts_adj_cr_bin <- make_rcs_srv_opts(
        elapsed = "time", status = "status", statusEvent = "Dead",
        covariates = "sex", showCox = FALSE,
        showAdjCurves = TRUE, adjExposure = "arm",
        showCompRisks = FALSE, adjCompRisks = TRUE
    )
    an_adj_cr_bin <- attach_rcs_srv_results(mSRVClass$new(options = opts_adj_cr_bin, data = df_srv))
    an_adj_cr_bin$run()
    expect_identical(an_adj_cr_bin$results$adjSection$adjPlot$state$mode, "survival")
    expect_false(an_adj_cr_bin$results$adjSection$adjSummaryTable$getColumn("cif")$visible)
    expect_true(an_adj_cr_bin$results$adjSection$adjSummaryTable$getColumn("median")$visible)
    expect_true("adj_cr_binary_note" %in% names(an_adj_cr_bin$results$adjSection$adjSummaryTable$notes))

    # 9. DESCRIPTION no longer lists unused adjustedCurves
    desc_path <- list.files(c(".", "..", "../.."), pattern = "^DESCRIPTION$", full.names = TRUE)[1]
    desc_txt <- paste(readLines(desc_path, warn = FALSE), collapse = "\n")
    expect_false(grepl("adjustedCurves", desc_txt, fixed = TRUE))
})
