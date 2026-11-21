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
    adj_sum_cols <- vapply(adj_items$adjSummaryTable$columns, function(x) as.character(x$name), "")
    expect_true("cif" %in% adj_sum_cols)
    expect_true(all(c("compEvent", "compCensor", "showCompRisks") %in% adj_items$adjSummaryTable$clearWith))
    expect_true(all(c("compEvent", "compCensor", "showCompRisks") %in% adj_items$adjPlot$clearWith))

    u_txt <- paste(readLines(u_path, warn = FALSE), collapse = "\n")
    expect_match(u_txt, "name:\\s*adjTable")
    expect_match(u_txt, "name:\\s*showFgRiskTable")

    # 2. Competing risks auto-detection in adjSection (mgus2) even with showCompRisks = FALSE
    etime <- with(survival::mgus2, ifelse(pstat == 0, futime, ptime))
    ev_num <- with(survival::mgus2, ifelse(pstat == 0, 2 * death, 1))
    df_cr <- data.frame(
        time = etime,
        status = factor(ev_num, levels = 0:2, labels = c("censor", "pcm", "death")),
        sex = survival::mgus2$sex,
        age = survival::mgus2$age
    )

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
        showCompRisks = FALSE
    )
    expect_s3_class(res_adj_pcm, "mSRVResults")
    adj_tbl_pcm <- res_adj_pcm$adjSection$adjSummaryTable
    expect_true("comp_switch_note" %in% names(adj_tbl_pcm$notes))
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
            showAdjCurves = TRUE, adjExposure = "sex", adjCI = TRUE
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

    # 3. Single-event binary data keeps mode == "survival"
    df_bin <- data.frame(
        time = etime,
        bin_ev = ifelse(ev_num == 1, 1L, 0L),
        sex = survival::mgus2$sex,
        age = survival::mgus2$age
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
        adjExposure = "sex"
    )
    expect_identical(res_bin$adjSection$adjPlot$state$mode, "survival")
    expect_false("comp_switch_note" %in% names(res_bin$adjSection$adjSummaryTable$notes))
    expect_equal(res_bin$adjSection$adjSummaryTable$getColumn("rmst")$title, "Adjusted RMST")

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
        adjExposure = "sex"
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
