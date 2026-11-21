test_that("mSTAB works", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    try(jmvcore:::initProtoBuf(), silent = TRUE)
    r_files <- list.files(c("R", "jYS/R", "../../R", "../R"), pattern = "^mstab\\.[hb]\\.R$", full.names = TRUE)
    for (rf in rev(sort(r_files))) source(rf)
    mSTAB_fn <- mSTAB

    # Load test stability dataset
    csv_paths <- c(
        "../../../SAMPLE/STAB/STAB_ICH.csv",
        "../../SAMPLE/STAB/STAB_ICH.csv",
        "SAMPLE/STAB/STAB_ICH.csv",
        "../SAMPLE/STAB/STAB_ICH.csv"
    )
    csv_file <- csv_paths[file.exists(csv_paths)][1]
    
    if (is.na(csv_file)) {
        # Fallback synthetic dataset
        set.seed(42)
        batches <- rep(c("1", "2", "3"), each = 16)
        months <- rep(rep(c(0, 3, 6, 9, 12, 18, 24, 36), each = 2), 3)
        assay <- 100.5 - 0.16 * months + rnorm(48, 0, 0.35)
        impurity <- 0.12 + 0.016 * months + rnorm(48, 0, 0.02)
        dissolution <- 97.0 - 0.14 * months + rnorm(48, 0, 0.5)
        df <- data.frame(
            Batch = factor(batches),
            Month = months,
            Temp = rep(c(25, 30, 40), length.out = 48),
            Condition = factor(rep(c("25°C / 60% RH", "30°C / 65% RH", "40°C / 75% RH"), length.out = 48)),
            Assay = assay,
            Impurity = impurity,
            Dissolution = dissolution
        )
    } else {
        df <- read.csv(csv_file)
        df$Batch <- as.factor(df$Batch)
    }

    # 1. Basic Stability Analysis with Assay and Lower Specification Limit (LSL = 90)
    res_assay <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        alphaPool = 0.25,
        confLevel = 0.95,
        modelChoice = "auto",
        accelCondition = "no_change",
        showPoolTable = TRUE,
        showShelfTable = TRUE,
        showCoefTable = TRUE,
        showStabPlot = TRUE,
        showShelfPlot = TRUE,
        showFacetPlot = TRUE,
        showBatchPlots = TRUE,
        showRatePlot = TRUE,
        showPredPlot = TRUE,
        showDiagPlot = TRUE
    )

    expect_s3_class(res_assay, "mSTABResults")
    expect_s3_class(res_assay$regTable, "Table")
    expect_s3_class(res_assay$poolTable, "Table")
    expect_s3_class(res_assay$shelfTable, "Table")
    expect_s3_class(res_assay$coefTable, "Table")
    expect_s3_class(res_assay$diagTable, "Table")
    expect_true(res_assay$regTable$rowCount >= 8)
    expect_true(res_assay$poolTable$rowCount >= 3)
    expect_true(res_assay$shelfTable$rowCount >= 4)
    expect_true(res_assay$coefTable$rowCount >= 2)
    expect_true(res_assay$diagTable$rowCount >= 4)

    # Verify table notes
    expect_true(length(res_assay$poolTable$notes) >= 1)
    expect_true(length(res_assay$shelfTable$notes) >= 1)
    expect_true(length(res_assay$coefTable$notes) >= 1)
    expect_true(length(res_assay$diagTable$notes) >= 1)

    # Verify plot rendering without graphics/grid errors for all 6 plots
    pdf_tmp1 <- tempfile(fileext = ".pdf")
    pdf_tmp2 <- tempfile(fileext = ".pdf")
    pdf_tmp3 <- tempfile(fileext = ".pdf")
    pdf_tmp4 <- tempfile(fileext = ".pdf")
    pdf_tmp5 <- tempfile(fileext = ".pdf")
    pdf_tmp6 <- tempfile(fileext = ".pdf")
    pdf_tmp7 <- tempfile(fileext = ".pdf")

    expect_no_error(res_assay$stabPlot$saveAs(pdf_tmp1))
    expect_no_error(res_assay$shelfPlot$saveAs(pdf_tmp2))
    expect_no_error(res_assay$facetPlot$saveAs(pdf_tmp3))
    expect_no_error(res_assay$ratePlot$saveAs(pdf_tmp4))
    expect_no_error(res_assay$predPlot$saveAs(pdf_tmp5))
    expect_no_error(res_assay$diagPlot$saveAs(pdf_tmp6))
    expect_true(length(res_assay$batchPlots$itemKeys) >= 1)
    expect_no_error(res_assay$batchPlots$get(key = res_assay$batchPlots$itemKeys[[1]])$saveAs(pdf_tmp7))

    # Verify PDF export for individual batch plots via saveAs (following other jYS modules like mSRV)
    pdf_bp_items <- list()
    for (b_key in res_assay$batchPlots$itemKeys) {
        pdf_f <- tempfile(fileext = ".pdf")
        pdf_bp_items[[length(pdf_bp_items) + 1]] <- pdf_f
        b_item <- res_assay$batchPlots$get(key = b_key)
        expect_no_error(b_item$saveAs(pdf_f))
        expect_true(file.exists(pdf_f) && file.info(pdf_f)$size > 1000)
    }
    # Verify native Jamovi .savePart for individual batch plot (part = 'batchPlots/"key"')
    first_b <- as.character(res_assay$batchPlots$itemKeys[[1]])
    pdf_bp_native <- tempfile(fileext = ".pdf")
    expect_no_error(res_assay$analysis$.savePart(pdf_bp_native, paste0('batchPlots/"', first_b, '"')))
    expect_true(file.exists(pdf_bp_native) && file.info(pdf_bp_native)$size > 1000)
    unlink(c(unlist(pdf_bp_items), pdf_bp_native))

    # Verify that running a new analysis instance produces matching batchPlots items and states
    res_restored <- mSTABClass$new(options = res_assay$options, data = df)
    res_restored$init()
    res_restored$run()
    expect_equal(length(res_restored$results$batchPlots$itemKeys), length(res_assay$batchPlots$itemKeys))
    for (bk in res_restored$results$batchPlots$itemKeys) {
        it_restored <- res_restored$results$batchPlots$get(key = bk)
        expect_false(is.null(it_restored$state))
    }

    expect_true(file.exists(pdf_tmp1) && file.info(pdf_tmp1)$size > 1000)
    expect_true(file.exists(pdf_tmp2) && file.info(pdf_tmp2)$size > 1000)
    expect_true(file.exists(pdf_tmp3) && file.info(pdf_tmp3)$size > 1000)
    expect_true(file.exists(pdf_tmp4) && file.info(pdf_tmp4)$size > 1000)
    expect_true(file.exists(pdf_tmp5) && file.info(pdf_tmp5)$size > 1000)
    expect_true(file.exists(pdf_tmp6) && file.info(pdf_tmp6)$size > 1000)
    expect_true(file.exists(pdf_tmp7) && file.info(pdf_tmp7)$size > 1000)
    unlink(c(pdf_tmp1, pdf_tmp2, pdf_tmp3, pdf_tmp4, pdf_tmp5, pdf_tmp6, pdf_tmp7))

    # 2. Stability Analysis with Impurity and Upper Specification Limit (USL = 1.0)
    res_imp <- mSTAB_fn(
        data = df,
        dep = "Impurity",
        time = "Month",
        batch = "Batch",
        specType = "upper",
        usl = 1.0,
        alphaPool = 0.25,
        confLevel = 0.95,
        modelChoice = "auto",
        accelCondition = "no_change",
        showPoolTable = TRUE,
        showShelfTable = TRUE,
        showStabPlot = TRUE,
        showShelfPlot = TRUE,
        showFacetPlot = TRUE,
        showBatchPlots = TRUE,
        showRatePlot = TRUE,
        showPredPlot = TRUE,
        showDiagPlot = TRUE
    )

    expect_s3_class(res_imp, "mSTABResults")
    expect_true(res_imp$shelfTable$rowCount >= 4)

    # Test plot rendering for upper specification limit
    pdf_imp1 <- tempfile(fileext = ".pdf")
    pdf_imp2 <- tempfile(fileext = ".pdf")
    expect_no_error(res_imp$predPlot$saveAs(pdf_imp1))
    expect_no_error(res_imp$facetPlot$saveAs(pdf_imp2))
    expect_true(file.exists(pdf_imp1) && file.info(pdf_imp1)$size > 1000)
    expect_true(file.exists(pdf_imp2) && file.info(pdf_imp2)$size > 1000)
    unlink(c(pdf_imp1, pdf_imp2))

    # 3. Forced Model 2 (Common slope, separate intercepts)
    res_m2 <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        modelChoice = "common_slope_sep_int",
        showPoolTable = TRUE,
        showShelfTable = TRUE
    )

    expect_s3_class(res_m2, "mSTABResults")
    expect_true(res_m2$shelfTable$rowCount >= 4)

    # 4. Check that factor levels with 'Batch' prefix do not duplicate to 'BatchBatch'
    df_batch_prefixed <- df
    levels(df_batch_prefixed$Batch) <- paste("Batch", levels(df_batch_prefixed$Batch))
    res_m1_prefixed <- mSTAB_fn(
        data = df_batch_prefixed,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        modelChoice = "sep_slopes_sep_int",
        showCoefTable = TRUE,
        showShelfTable = TRUE
    )
    coef_df <- res_m1_prefixed$coefTable$asDF
    expect_false(any(grepl("BatchBatch", coef_df$term)))
    expect_true(any(grepl("^Batch 2", coef_df$term)))

    shelf_df <- res_m1_prefixed$shelfTable$asDF
    expect_true(any(grepl("Batch 1", shelf_df$batch)))

    # 5. Multi-Attribute Worst-Case Analysis
    res_multi <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        dep2 = "Impurity",
        specType2 = "upper",
        usl2 = 1.0,
        dep3 = "Dissolution",
        specType3 = "lower",
        lsl3 = 80.0,
        showMultiShelfTable = TRUE,
        showMultiBatchTable = TRUE,
        showMultiShelfPlot = TRUE
    )

    expect_s3_class(res_multi, "mSTABResults")
    expect_true(res_multi$multiShelfTable$rowCount >= 4)
    expect_true(res_multi$multiBatchTable$rowCount >= 3)
    pdf_multi <- tempfile(fileext = ".pdf")
    expect_no_error(res_multi$multiShelfPlot$saveAs(pdf_multi))
    expect_true(file.exists(pdf_multi) && file.info(pdf_multi)$size > 1000)
    unlink(pdf_multi)

    # 6. Arrhenius Degradation Kinetics with Temperature Variable
    if ("Temp" %in% names(df)) {
        res_arrh <- mSTAB_fn(
            data = df,
            dep = "Assay",
            time = "Month",
            batch = "Batch",
            specType = "lower",
            lsl = 90.0,
            showArrh = TRUE,
            tempVar = "Temp",
            arrhEa = 83.14,
            showArrhSens = TRUE,
            showArrhPlot = TRUE,
            showArrhTrajPlot = TRUE
        )

        expect_s3_class(res_arrh, "mSTABResults")
        expect_true(res_arrh$arrhTable$rowCount >= 5)
        expect_true(res_arrh$arrhRegTable$rowCount >= 2)
        expect_true(res_arrh$arrhSensTable$rowCount >= 9)

        pdf_arrh1 <- tempfile(fileext = ".pdf")
        pdf_arrh2 <- tempfile(fileext = ".pdf")
        expect_no_error(res_arrh$arrhPlot$saveAs(pdf_arrh1))
        expect_no_error(res_arrh$arrhTrajPlot$saveAs(pdf_arrh2))
        expect_true(file.exists(pdf_arrh1) && file.info(pdf_arrh1)$size > 1000)
        expect_true(file.exists(pdf_arrh2) && file.info(pdf_arrh2)$size > 1000)
        unlink(c(pdf_arrh1, pdf_arrh2))
    }

    # 7. Single Batch Stability Analysis (poolTable NAs and single regression)
    df_single <- df[df$Batch == levels(df$Batch)[1], ]
    res_single <- mSTAB_fn(
        data = df_single,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        showPoolTable = TRUE,
        showShelfTable = TRUE,
        showStabPlot = TRUE,
        showShelfPlot = TRUE
    )
    expect_s3_class(res_single, "mSTABResults")
    expect_true(res_single$poolTable$rowCount >= 3)
    p_df <- res_single$poolTable$asDF
    expect_true(all(is.na(p_df$p)))
    st_df <- res_single$shelfTable$asDF
    expect_true(nrow(st_df) >= 2)
    expect_false(any(st_df == 999, na.rm = TRUE))

    # 8. Two-Sided Specification Bounds (specType = "both")
    res_both <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "both",
        lsl = 90.0,
        usl = 105.0,
        showPoolTable = TRUE,
        showShelfTable = TRUE,
        showStabPlot = TRUE,
        showShelfPlot = TRUE
    )
    expect_s3_class(res_both, "mSTABResults")
    st_both <- res_both$shelfTable$asDF
    expect_true(nrow(st_both) >= 4)
    ov_both <- st_both[grepl("Overall", st_both$batch), ]
    expect_true(nrow(ov_both) == 1 && !is.na(ov_both$ichShelf))

    # 9. Infinite Shelf Life / Flat Degradation (no crossing within 240 months, no 999 sentinel)
    set.seed(123)
    df_flat <- df
    df_flat$AssayFlat <- 100 + rnorm(nrow(df), 0, 0.05)
    res_flat <- mSTAB_fn(
        data = df_flat,
        dep = "AssayFlat",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        showPoolTable = TRUE,
        showShelfTable = TRUE,
        showStabPlot = TRUE,
        showShelfPlot = TRUE
    )
    expect_s3_class(res_flat, "mSTABResults")
    st_flat <- res_flat$shelfTable$asDF
    ov_flat <- st_flat[grepl("Overall", st_flat$batch), ]
    expect_true(nrow(ov_flat) == 1)
    expect_true(is.na(ov_flat$statShelf))
    expect_false(any(st_flat == 999, na.rm = TRUE))
    expect_true(ov_flat$ichShelf == 36)

    # 10. Single time point batch test (ensures mse_cs is passed and handled without error)
    df_single_tp <- data.frame(
        Batch = factor(c("A", "A", "B")),
        Month = c(0, 6, 0),
        Assay = c(100.0, 98.0, 100.0)
    )
    res_single_tp <- mSTAB_fn(
        data = df_single_tp,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        showPoolTable = TRUE,
        showShelfTable = TRUE
    )
    expect_s3_class(res_single_tp, "mSTABResults")
    pt_df <- res_single_tp$poolTable$asDF
    expect_true(nrow(pt_df) >= 3)
    step2_row <- pt_df[grepl("Step 2", pt_df$step), ]
    expect_true(is.na(step2_row$df))
    expect_true(grepl("Not tested", step2_row$decision))

    # 11. Multi-attribute with missing batch data for an attribute
    df_multi_miss <- data.frame(
        Batch = factor(c("B1", "B1", "B2", "B2", "B3", "B3")),
        Month = c(0, 12, 0, 12, 0, 12),
        Assay = c(100, 96, 100, 95, 100, 97),
        Dissolution = c(95, 90, 95, 91, NA, NA)
    )
    res_multi_miss <- mSTAB_fn(
        data = df_multi_miss,
        dep = "Assay",
        dep2 = "Dissolution",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        specType2 = "lower",
        lsl2 = 80.0
    )
    expect_s3_class(res_multi_miss, "mSTABResults")
    mb_df <- res_multi_miss$multiBatchTable$asDF
    expect_true(nrow(mb_df) >= 4)
    b3_row <- mb_df[grepl("B3", mb_df$batch), ]
    expect_true(is.na(b3_row$attr2))

    # 12. Arrhenius kinetics default long-term behavior and extrapolation cap
    res_arrh_def <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        showArrh = TRUE,
        arrhDataCondition = "long_term",
        accelCondition = "no_change",
        studyDuration = 36
    )
    expect_s3_class(res_arrh_def, "mSTABResults")
    arrh_df <- res_arrh_def$arrhTable$asDF
    long_row <- arrh_df[grepl("Long-term", arrh_df$zone), ]
    expect_true(nrow(long_row) == 1)
    expect_true(!is.na(long_row$predShelf))
    expect_true(long_row$predShelf <= 48)

    # 13. Secondary attribute invalid data triggers warning and undetermined overall shelf life
    df_log_neg <- df
    df_log_neg$NegImpurity <- df_log_neg$Impurity
    df_log_neg$NegImpurity[1] <- -1.0
    res_sec_inv <- mSTAB_fn(
        data = df_log_neg,
        dep = "Assay",
        dep2 = "NegImpurity",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        specType2 = "upper",
        usl2 = 1.0,
        trans2 = "log"
    )
    expect_s3_class(res_sec_inv, "mSTABResults")
    ms_df <- res_sec_inv$multiShelfTable$asDF
    ov_row <- ms_df[grepl("Overall", ms_df$attr), ]
    expect_true(nrow(ov_row) == 1 && is.na(ov_row$statShelf))

    # 14. Multi-attribute slot-based column mapping (dep and dep3 without dep2)
    res_slot <- mSTAB_fn(
        data = df,
        dep = "Assay",
        dep3 = "Dissolution",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        specType3 = "lower",
        lsl3 = 80.0,
        showMultiShelfTable = TRUE,
        showMultiBatchTable = TRUE
    )
    expect_s3_class(res_slot, "mSTABResults")
    mb_slot_df <- res_slot$multiBatchTable$asDF
    # attr1 should have Assay values, attr2 should be all NA, attr3 should have Dissolution values
    expect_true(!all(is.na(mb_slot_df$attr1)))
    expect_true(all(is.na(mb_slot_df$attr2)))
    expect_true(!all(is.na(mb_slot_df$attr3)))

    ms_slot_df <- res_slot$multiShelfTable$asDF
    # LSL formatted as >= 90 (LSL)
    expect_true(any(grepl("\\(LSL\\)", ms_slot_df$spec)))

    # 15. Forced Model 3 does not assign a single batch as limiting
    res_m3 <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        modelChoice = "common_slope_common_int",
        showShelfTable = TRUE
    )
    expect_s3_class(res_m3, "mSTABResults")
    st_m3 <- res_m3$shelfTable$asDF
    expect_true(all(st_m3$limiting[st_m3$batch != "<b>Overall / Proposed</b>"] == "Common line"))
    ov_m3 <- st_m3[grepl("Overall", st_m3$batch), ]
    expect_true(grepl("Common line", ov_m3$limiting) || grepl("extrapolation limit", ov_m3$limiting))

    # 16. Step 3: Data integrity checks & input mistake prevention notices
    df_step3_base <- data.frame(
        Time = c(0, 6, 12, 0, 6, 12),
        Batch = c("B1", "B1", "B1", "B2", "B2", "B2"),
        Assay = c(100, 98, 96, 99.5, 97.5, 95.5)
    )

    # 16.1 Duplicate records detection (exact duplicate rows) vs legitimate replicates
    df_dups <- rbind(df_step3_base, data.frame(Time = 12, Batch = "B1", Assay = 96))
    res_dups <- mSTAB_fn(data = df_dups, dep = "Assay", time = "Time", batch = "Batch", lsl = 90)
    expect_true("duplicate_records_warn" %in% names(res_dups))

    df_repl <- rbind(df_step3_base, data.frame(Time = 12, Batch = "B1", Assay = 96.4))
    res_repl <- mSTAB_fn(data = df_repl, dep = "Assay", time = "Time", batch = "Batch", lsl = 90)
    expect_false("duplicate_records_warn" %in% names(res_repl))

    # 16.2 Time units advisory (> 120 months)
    df_days <- data.frame(
        Time = c(0, 90, 180, 0, 90, 180),
        Batch = c("B1", "B1", "B1", "B2", "B2", "B2"),
        Assay = c(100, 98, 96, 99.5, 97.5, 95.5)
    )
    res_days <- mSTAB_fn(data = df_days, dep = "Assay", time = "Time", batch = "Batch", lsl = 90)
    expect_true("time_units_info" %in% names(res_days))

    # 16.3 Study duration mismatch
    res_dur_mis <- mSTAB_fn(data = df_step3_base, dep = "Assay", time = "Time", batch = "Batch", lsl = 90, studyDuration = 6)
    expect_true("study_duration_mismatch_warn" %in% names(res_dur_mis))

    # 16.4 Specification limit sanity check (LSL >= USL)
    expect_error(
        mSTAB_fn(data = df_step3_base, dep = "Assay", time = "Time", batch = "Batch", specType = "both", lsl = 100, usl = 95),
        "strictly less than"
    )

    # 16.5 Baseline out-of-specification (Time = 0)
    df_oos <- df_step3_base
    df_oos$Assay[df_oos$Time == 0 & df_oos$Batch == "B1"] <- 89
    res_oos <- mSTAB_fn(data = df_oos, dep = "Assay", time = "Time", batch = "Batch", lsl = 90)
    expect_true("init_oos_warn_dep" %in% names(res_oos))

    # 16.6 Regulatory intermediate testing requirement notice
    res_inter_req <- mSTAB_fn(
        data = df_step3_base, dep = "Assay", time = "Time", batch = "Batch", lsl = 90,
        storageCond = "room", accelResult = "change_observed", intermedResult = "not_applicable"
    )
    expect_true("intermed_missing_warn" %in% names(res_inter_req))

    # 16.7 Refrigerated 3-month accelerated change notice
    res_refrig <- mSTAB_fn(
        data = df_step3_base, dep = "Assay", time = "Time", batch = "Batch", lsl = 90,
        storageCond = "refrigerated", accelResult = "change_refrig_early"
    )
    expect_true("refrig_3m_warn" %in% names(res_refrig))

    # 16.8 Frozen product accelerated failure notice
    res_frozen <- mSTAB_fn(
        data = df_step3_base, dep = "Assay", time = "Time", batch = "Batch", lsl = 90,
        storageCond = "frozen", accelResult = "change_observed"
    )
    expect_true("frozen_accel_warn" %in% names(res_frozen))

    # 16.9 Claimed 'little change' vs statistically significant trend notice
    df_steep <- data.frame(
        Time = c(0, 6, 12, 18, 24, 0, 6, 12, 18, 24),
        Batch = c(rep("B1", 5), rep("B2", 5)),
        Assay = c(100, 95, 90, 85, 80, 100, 99, 98, 97, 96)
    )
    res_steep <- mSTAB_fn(
        data = df_steep, dep = "Assay", time = "Time", batch = "Batch", lsl = 70,
        littleChange = TRUE
    )
    expect_true("little_change_discrepancy_info" %in% names(res_steep))

    # 16.10 Proposed shelf life exceeds allowable ICH Q1E shelf life notice
    res_prop_exc <- mSTAB_fn(
        data = df_step3_base, dep = "Assay", time = "Time", batch = "Batch", lsl = 90,
        storageCond = "room", accelResult = "not_tested", proposedShelfLife = 24
    )
    expect_true("proposed_shelf_exceeds_warn" %in% names(res_prop_exc))

    # 16.11 Model diagnostic residual normality violation notice
    df_outlier <- data.frame(
        Time = rep(c(0, 3, 6, 9, 12), 4),
        Batch = rep(paste0("B", 1:4), each = 5),
        Assay = 100 - rep(c(0, 3, 6, 9, 12), 4) * 0.2
    )
    df_outlier$Assay[1] <- 50
    res_outlier <- mSTAB_fn(data = df_outlier, dep = "Assay", time = "Time", batch = "Batch", lsl = 40)
    expect_true("normality_violation_warn" %in% names(res_outlier))

    # 17. Step 4: Multifactor ANCOVA stability studies (ICH Q1E Section B.3.2.2.1)
    set.seed(42)
    strengths <- c("100 mg", "200 mg")
    bottles   <- c("30 count", "60 count")
    times     <- c(0, 6, 12, 18, 24)
    rows_s4 <- list()
    for (s in strengths) {
        batches <- if (s == "100 mg") c("B1", "B2", "B3") else c("B4", "B5", "B6")
        for (b in batches) {
            for (bt in bottles) {
                slope_s <- if (s == "100 mg") -0.22 else -0.25
                slope_bt <- if (s == "200 mg" && bt == "60 count") -0.15 else 0.0
                slope_b <- rnorm(1, 0, 0.005)
                slope_tot <- slope_s + slope_bt + slope_b
                int_b <- 100 + rnorm(1, 0, 0.1)
                for (tm in times) {
                    y_val <- int_b + slope_tot * tm + rnorm(1, 0, 0.08)
                    rows_s4[[length(rows_s4) + 1]] <- data.frame(
                        Strength = s,
                        Bottle = bt,
                        Batch = b,
                        Time = tm,
                        Assay = y_val,
                        stringsAsFactors = FALSE
                    )
                }
            }
        }
    }
    df_sec2 <- do.call(rbind, rows_s4)

    # 17.1 Multifactor mSTAB execution and results structure
    res_mf <- mSTAB_fn(
        data = df_sec2,
        dep = "Assay",
        time = "Time",
        batch = "Batch",
        factors = c("Strength", "Bottle"),
        lsl = 90.0,
        storageCond = "room",
        accelResult = "no_change",
        showComboShelfTable = TRUE,
        showPoolTable = TRUE
    )
    expect_s3_class(res_mf, "mSTABResults")
    expect_true("comboShelfTable" %in% names(res_mf))
    expect_true("regTable" %in% names(res_mf))
    expect_equal(res_mf$regTable$rowCount, 10)
    reg_df <- res_mf$regTable$asDF
    expect_true(any(grepl("Intended Storage Condition", reg_df$param)))
    expect_true(any(grepl("Extrapolation Ceiling", reg_df$param)))

    # 17.2 comboShelfTable factor combinations and limiting governing combination
    combo_df <- res_mf$comboShelfTable$asDF
    expect_equal(nrow(combo_df), 5)
    expect_true(any(grepl("100 mg | 30 count", combo_df$combo, fixed = TRUE)))
    expect_true(any(grepl("100 mg | 60 count", combo_df$combo, fixed = TRUE)))
    expect_true(any(grepl("200 mg | 30 count", combo_df$combo, fixed = TRUE)))
    expect_true(any(grepl("200 mg | 60 count", combo_df$combo, fixed = TRUE)))
    expect_true(any(grepl("Overall Product", combo_df$combo, fixed = TRUE)))

    lim_row <- combo_df[grepl("200 mg | 60 count", combo_df$combo, fixed = TRUE), ]
    expect_true(grepl("Limiting combination", lim_row$limiting))
    expect_true(lim_row$ichShelf < 30)

    overall_row <- combo_df[grepl("Overall Product", combo_df$combo, fixed = TRUE), ]
    expect_true(grepl("Governing Minimum", overall_row$limiting))
    expect_equal(overall_row$ichShelf, lim_row$ichShelf)

    # 17.3 Multifactor poolTable 4-step hierarchy
    pool_df <- res_mf$poolTable$asDF
    expect_true(any(grepl("Step 1", pool_df$step)))
    expect_true(any(grepl("Step 2", pool_df$step)))
    expect_true(any(grepl("Residual Error", pool_df$step)))

    # 17.4 Single-factor backward compatibility
    res_single <- mSTAB_fn(
        data = df_sec2[df_sec2$Strength == "100 mg" & df_sec2$Bottle == "30 count", ],
        dep = "Assay",
        time = "Time",
        batch = "Batch",
        lsl = 90.0
    )
    expect_s3_class(res_single, "mSTABResults")
    expect_true(nrow(res_single$shelfTable$asDF) >= 4)

    # 17.5 Storage conditions (refrigerated, frozen)
    res_refrig <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        storageCond = "refrigerated",
        accelResult = "no_change",
        showRegTable = TRUE
    )
    expect_s3_class(res_refrig, "mSTABResults")
    reg_ref <- res_refrig$regTable$asDF
    expect_true(any(grepl("Refrigerated", reg_ref$value)))

    res_froz <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        storageCond = "frozen",
        accelResult = "not_tested",
        showRegTable = TRUE
    )
    expect_s3_class(res_froz, "mSTABResults")
    reg_frz <- res_froz$regTable$asDF
    expect_true(any(grepl("Frozen", reg_frz$value)))
    expect_true(any(grepl("no extrapolation", reg_frz$value, ignore.case = TRUE)))

    # 17.6 Significant degradation slope with littleChange = TRUE triggers notice
    res_lc_notice <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        littleChange = TRUE
    )
    expect_s3_class(res_lc_notice, "mSTABResults")
    expect_true("little_change_discrepancy_info" %in% names(res_lc_notice))
    expect_match(res_lc_notice$get("little_change_discrepancy_info")$content, "2\\.4\\.1\\.1")

    # 17.7 Little change interaction with accelResult at room temperature
    res_lc_accel_change <- mSTAB_fn(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "lower",
        lsl = 90.0,
        storageCond = "room",
        accelResult = "change_observed",
        intermedResult = "change_observed",
        littleChange = TRUE,
        showRegTable = TRUE
    )
    expect_s3_class(res_lc_accel_change, "mSTABResults")
    reg_df <- as.data.frame(res_lc_accel_change$regTable)
    shelf_ceiling_row <- reg_df[grepl("Extrapolation Ceiling", reg_df$param), ]
    expect_true(any(grepl("Y \\(no extrapolation\\)", shelf_ceiling_row$value)))

    # 17.8 Single batch with factors raises informative error
    df_single_batch <- df[df$Batch == "1", ]
    df_single_batch$Package <- rep(c("Bottle", "Blister"), length.out = nrow(df_single_batch))
    expect_error(
        mSTAB_fn(
            data = df_single_batch,
            dep = "Assay",
            time = "Month",
            batch = "Batch",
            factors = "Package",
            specType = "lower",
            lsl = 90.0
        ),
        "Multifactor stability analysis requires at least two batches"
    )
})

test_that("mSTAB Direction 4.3: dark theme compatibility, non-gray jmv accents, and zero scale warnings across plots", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mstab\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(42)
    t_pts <- c(0, 3, 6, 9, 12, 18, 24)
    df_s <- do.call(rbind, lapply(c("B1", "B2", "B3"), function(b) {
        sh <- ifelse(b == "B1", 0, ifelse(b == "B2", -0.5, 0.3))
        data.frame(
            Time = t_pts,
            Batch = factor(b),
            Assay = 100 + sh - 0.35 * t_pts + rnorm(length(t_pts), 0, 0.25),
            Impurity = 0.2 + 0.04 * t_pts + rnorm(length(t_pts), 0, 0.02)
        )
    }))

    an <- mSTABClass$new(
        options = mSTABOptions$new(
            dep = "Assay", dep2 = "Impurity", time = "Time", batch = "Batch",
            specType = "lower", lsl = 90, specType2 = "upper", usl2 = 2.0,
            showStabPlot = TRUE, showShelfPlot = TRUE, showFacetPlot = TRUE, showBatchPlots = TRUE,
            showRatePlot = TRUE, showPredPlot = TRUE, showDiagPlot = TRUE,
            showMultiShelfPlot = TRUE, showArrh = TRUE, showArrhPlot = TRUE, showArrhTrajPlot = TRUE,
            arrhTempAcc = 40, arrhTempLong = 25, arrhRhAcc = 75, arrhRhLong = 60, arrhEa = 83
        ),
        data = df_s
    )
    an$run()
    priv <- an$.__enclos_env__$private

    jmv_theme <- list(color = c("#333333", "#6B9DE8"), fill = c("#FFFFFF", "#A6C4F1"), palette = "jmv", bw = FALSE)
    vivid_cols <- priv$.getPaletteColors(4L, jmv_theme, skip_neutral = TRUE)
    raw_cols <- priv$.getPaletteColors(4L, jmv_theme, skip_neutral = FALSE)
    expect_equal(length(vivid_cols), 4L)
    expect_false("#C5C5C5" %in% toupper(vivid_cols))
    expect_identical(toupper(raw_cols[2]), "#C5C5C5")

    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    bad_pat <- "Scale for|already present|Replacing|deprecated|legend\\.position"

    render_specs <- list(
        list(fn = ".stabPlot", img = an$results$stabPlot),
        list(fn = ".shelfPlot", img = an$results$shelfPlot),
        list(fn = ".facetPlot", img = an$results$facetPlot),
        list(fn = ".batchPlot", img = an$results$batchPlots$items[[1]]),
        list(fn = ".ratePlot", img = an$results$ratePlot),
        list(fn = ".predPlot", img = an$results$predPlot),
        list(fn = ".diagPlot", img = an$results$diagPlot),
        list(fn = ".multiShelfPlot", img = an$results$multiShelfPlot),
        list(fn = ".arrhPlot", img = an$results$arrhPlot),
        list(fn = ".arrhTrajPlot", img = an$results$arrhTrajPlot)
    )
    for (sp in render_specs) {
        tmp_pdf <- tempfile(fileext = ".pdf")
        grDevices::pdf(tmp_pdf, width = 6, height = 4)
        msgs <- character()
        ok <- tryCatch(
            withCallingHandlers(
                priv[[sp$fn]](sp$img, gg_def, dark_theme),
                warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") },
                message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
            ),
            finally = {
                if (grDevices::dev.cur() > 1L) grDevices::dev.off()
                unlink(tmp_pdf)
            }
        )
        expect_true(isTRUE(ok), info = sp$fn)
        expect_false(any(grepl(bad_pat, msgs, ignore.case = TRUE)), info = paste(sp$fn, paste(msgs, collapse = " | ")))
    }
})

test_that("mSTAB Direction 4.4 i18n format templates translate cleanly in EN and RU", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mstab\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    en_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "^en\\.json$", full.names = TRUE)
    ru_path <- list.files(c("inst/i18n", "../inst/i18n", "../../inst/i18n", "jYS/inst/i18n"), pattern = "^ru\\.json$", full.names = TRUE)
    expect_true(length(en_path) >= 1 && length(ru_path) >= 1)

    tr_en <- jmvcore:::Translator$new(jsonlite::read_json(en_path[1]))
    tr_ru <- jmvcore:::Translator$new(jsonlite::read_json(ru_path[1]))

    keys_44 <- c(
        "{var} (months)",
        "{val} months",
        "{val} months ({rule})",
        "> 240 months (no degradation)",
        "{val} months – {verdict}",
        "<b>Proposed Shelf Life Assessment:</b> {verdict}",
        "LS = Lower Specification",
        "US = Upper Specification",
        "Adopted: {model}  |  Permitted Shelf Life: {val} months",
        "Adopted: {model}",
        "Stability Profile & Shelf Life Estimation (ICH Q1E)",
        "> {val} months",
        "[Undetermined]",
        "Permitted Shelf Life: {val} months  |  {lim}",
        "Shelf Life Comparison & Extrapolation Horizon (ICH Q1E)",
        "Individual Batch Stability Trajectories (ICH Q1E)",
        "Equation for fitted line: {eq}",
        "Slopes ANCOVA Test: F = {f}, p {p} ({status})",
        "Degradation Rates / Slopes Comparison ({pct}% CI)",
        "Rate of Change ({dep} / {time})",
        "Prediction Intervals & Shelf-Life Release Limits (SRL) (ICH Q1E)",
        "\u221a|Standardized Residuals|",
        "Batch {batch}",
        "{attr} (Batch {batch})",
        "Limiting CQA: {attr} (Batch {batch})",
        "Limiting CQA: {attr}",
        "{assessment} [In use]",
        "Activation Energy (Ea): {ea} kJ/mol",
        "Baseline rate ({temp}°C): {rate} / month",
        "1000 / T (1/K)  [Inverse Absolute Temperature]",
        "ln(k)  [Log Degradation Rate]",
        "Predicted via Arrhenius kinetics for attribute: '{attr}'  |  Ea = {ea} kJ/mol"
    )
    for (k in keys_44) {
        ru_val <- tr_ru$translate(k)
        expect_false(identical(ru_val, k), info = k)
        expect_false(grepl("\u2014", ru_val, fixed = TRUE), info = k)
        expect_identical(tr_en$translate(k), k)
    }

    set.seed(123)
    t_pts <- c(0, 3, 6, 9, 12, 18, 24)
    df_s <- do.call(rbind, lapply(c("B1", "B2", "B3"), function(b) {
        data.frame(
            Time = t_pts,
            Batch = factor(b),
            Assay = 100 - 0.30 * t_pts + rnorm(length(t_pts), 0, 0.2),
            Impurity = 0.2 + 0.03 * t_pts + rnorm(length(t_pts), 0, 0.015)
        )
    }))
    an <- mSTABClass$new(
        options = mSTABOptions$new(
            dep = "Assay", dep2 = "Impurity", time = "Time", batch = "Batch",
            specType = "lower", lsl = 90, specType2 = "upper", usl2 = 2.0,
            proposedShelfLife = 24,
            showRegTable = TRUE, showArrh = TRUE
        ),
        data = df_s
    )
    an$run()
    expect_identical(an$results$multiBatchTable$getColumn("attr1")$title, "Assay (months)")
    reg_df <- an$results$regTable$asDF
    expect_true(any(grepl("24 months", reg_df$value)))
    expect_true(any(grepl("24 months – ", reg_df$value)))
    expect_true(grepl("^<b>Proposed Shelf Life Assessment:</b>", an$results$shelfTable$notes[["proposed_eval_note"]]$note))
})

test_that("mSTAB Direction 4.5: typed diagTable df/df2, p < 0.0001 formatting, and 1-decimal shelf-life labels", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mstab\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(2026)
    t_pts <- c(0, 3, 6, 9, 12, 18, 24)
    slopes <- c(B1 = -0.50, B2 = -0.25, B3 = -0.80)
    # Non-normal/heteroscedastic tiny noise + divergent slopes so ANCOVA & diagnostic p < 0.0001
    df_ext <- do.call(rbind, lapply(names(slopes), function(b) {
        err <- c(0.01, -0.01, 0.01, -0.01, 0.01, -0.01, 0.01) * ifelse(t_pts > 12, 8, 1)
        data.frame(
            Time = t_pts,
            Batch = factor(b),
            Assay = 100 + slopes[[b]] * t_pts + err
        )
    }))

    an <- mSTABClass$new(
        options = mSTABOptions$new(
            dep = "Assay", time = "Time", batch = "Batch",
            specType = "lower", lsl = 90,
            showStabPlot = TRUE, showBatchPlots = TRUE, showRatePlot = TRUE
        ),
        data = df_ext
    )
    an$run()
    priv <- an$.__enclos_env__$private

    # 1. Typed integer columns df and df2 in diagTable
    diag_df <- an$results$diagTable$asDF
    expect_true(all(c("df", "df2") %in% names(diag_df)))
    expect_true(is.integer(diag_df$df))
    expect_true(is.integer(diag_df$df2))
    expect_true(any(!is.na(diag_df$df)))
    expect_true(any(!is.na(diag_df$df2)))

    # 2. .formatPText contract: < 0.0001 vs = 4dp
    expect_identical(priv$.formatPText(0), "< 0.0001")
    expect_identical(priv$.formatPText(1e-7), "< 0.0001")
    expect_identical(priv$.formatPText(0.0234), "= 0.0234")

    # 3. Render .ratePlot, .stabPlot, .batchPlot and verify ggplot labels cleanly
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    light_theme <- list(color = c("#333333", "#6B9DE8"), fill = c("#FFFFFF", "#A6C4F1"), palette = "spss", bw = FALSE)
    extract_labels <- function(p) {
        unlist(lapply(p$layers, function(ly) {
            lbls <- character()
            if (!is.null(ly$aes_params$label)) lbls <- c(lbls, as.character(ly$aes_params$label))
            if (!is.null(ly$data) && "label" %in% names(ly$data)) lbls <- c(lbls, as.character(ly$data$label))
            lbls
        }))
    }

    tmp_pdf <- tempfile(fileext = ".pdf")
    on.exit(unlink(tmp_pdf), add = TRUE)

    grDevices::pdf(tmp_pdf, width = 6, height = 4)
    ok_rate <- tryCatch(
        priv$.ratePlot(an$results$ratePlot, gg_def, light_theme),
        finally = if (grDevices::dev.cur() > 1L) grDevices::dev.off()
    )
    expect_true(isTRUE(ok_rate))
    sub_txt <- ggplot2::last_plot()$labels$subtitle
    expect_true(grepl("p < 0\\.0001", sub_txt))
    expect_false(grepl("p = 0([^1-9.]|$)", sub_txt))

    grDevices::pdf(tmp_pdf, width = 6, height = 4)
    ok_stab <- tryCatch(
        priv$.stabPlot(an$results$stabPlot, gg_def, light_theme),
        finally = if (grDevices::dev.cur() > 1L) grDevices::dev.off()
    )
    expect_true(isTRUE(ok_stab))
    stab_lbls <- extract_labels(ggplot2::last_plot())
    expect_true(any(grepl("^Shelf Life = [0-9]+\\.[0-9]$", stab_lbls)))

    # Pick first batch plot and verify 1-decimal Statistical SL label
    b1_item <- an$results$batchPlots$get(key = an$results$batchPlots$itemKeys[[1]])
    grDevices::pdf(tmp_pdf, width = 6, height = 4)
    ok_batch <- tryCatch(
        priv$.batchPlot(b1_item, gg_def, light_theme),
        finally = if (grDevices::dev.cur() > 1L) grDevices::dev.off()
    )
    expect_true(isTRUE(ok_batch))
    batch_lbls <- extract_labels(ggplot2::last_plot())
    expect_true(any(grepl("^Statistical SL = [0-9]+\\.[0-9]$", batch_lbls)))
})

test_that("mSTAB Direction 4.6: conditional Arrhenius citations, updated titles, and harmonized labels", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "jYS/R", "../../R", "../R"), pattern = "^mstab\\.[hb]\\.R$", full.names = TRUE)
    for (rf in rev(sort(r_files))) source(rf)

    set.seed(42)
    df <- data.frame(
        Batch = factor(rep(c("B1", "B2", "B3"), each = 12)),
        Month = rep(c(0, 3, 6, 9, 12, 18), 6),
        Temp  = rep(c(25, 25, 25, 40, 40, 40), each = 6)
    )
    df$Assay <- 100 - (0.08 * exp(0.05 * (df$Temp - 25))) * df$Month + rnorm(nrow(df), 0, 0.15)
    df_lt <- df[df$Temp == 25, ]

    res_no_arrh <- mSTAB(
        data = df_lt,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        specType = "both",
        lsl = 90,
        usl = 110,
        showArrh = FALSE,
        showShelfTable = TRUE,
        showRegTable = TRUE
    )
    refs_no_arrh <- res_no_arrh$getRefs(recurse = TRUE)
    expect_false("waterman2005" %in% refs_no_arrh)
    expect_false("waterman2007" %in% refs_no_arrh)

    # Verify shortened regTable column titles and title-cased OVERALL row labels
    col_titles <- vapply(res_no_arrh$regTable$columns, function(cl) cl$title, character(1))
    expect_true(all(c("Parameter", "Source", "Result", "ICH Q1E Basis") %in% col_titles))
    shelf_df <- res_no_arrh$shelfTable$asDF
    expect_true("<b>Overall / Proposed</b>" %in% shelf_df$batch)

    res_arrh <- mSTAB(
        data = df,
        dep = "Assay",
        time = "Month",
        batch = "Batch",
        tempVar = "Temp",
        specType = "both",
        lsl = 90,
        usl = 110,
        showArrh = TRUE
    )
    refs_arrh <- res_arrh$getRefs(recurse = TRUE)
    expect_true("waterman2005" %in% refs_arrh)
    expect_true("waterman2007" %in% refs_arrh)
})

test_that("mSTAB main plot and table clearWith lists include regulatory and factor options", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "jYS/R", "../../R", "../R"), pattern = "^mstab\\.[hb]\\.R$", full.names = TRUE)
    for (rf in rev(sort(r_files))) source(rf)

    r_yaml_paths <- list.files(c("jamovi", "jYS/jamovi", "../../jamovi", "../jamovi"), pattern = "^mstab\\.r\\.yaml$", full.names = TRUE)
    expect_true(length(r_yaml_paths) >= 1)
    if (requireNamespace("yaml", quietly = TRUE)) {
        ry <- yaml::read_yaml(r_yaml_paths[1])
        cw_map <- setNames(lapply(ry$items, function(it) unlist(it$clearWith)), vapply(ry$items, `[[`, character(1), "name"))
        req_reg <- c("storageCond", "accelResult", "intermedResult", "supportingData", "littleChange", "proposedShelfLife", "factors", "alphaFactor")
        for (nm in c("stabPlot", "shelfPlot", "batchPlots", "predPlot", "multiShelfPlot")) {
            expect_true(all(req_reg %in% cw_map[[nm]]), info = paste(nm, "missing:", paste(setdiff(req_reg, cw_map[[nm]]), collapse = ", ")))
        }
        expect_true(all(c("factors", "alphaFactor", "confLevel") %in% cw_map[["ratePlot"]]))
        for (nm in c("diagPlot", "facetPlot", "poolTable", "regTable", "coefTable", "diagTable")) {
            expect_true(all(c("factors", "alphaFactor") %in% cw_map[[nm]]), info = nm)
        }
    }

    # Verify supportingData toggle updates stabPlot and shelfPlot state
    df_sd <- data.frame(
        Batch = factor(rep(c("B1", "B2", "B3"), each = 4)),
        Month = rep(c(0, 3, 6, 12), 3),
        Assay = c(100.1, 99.7, 99.65, 99.15, 100.0, 99.95, 99.6, 99.35, 99.85, 99.75, 99.4, 99.15)
    )
    res_with_sd <- mSTAB(
        data = df_sd, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 90, storageCond = "room",
        accelResult = "no_change", supportingData = TRUE,
        showStabPlot = TRUE, showShelfPlot = TRUE
    )
    res_no_sd <- mSTAB(
        data = df_sd, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 90, storageCond = "room",
        accelResult = "no_change", supportingData = FALSE,
        showStabPlot = TRUE, showShelfPlot = TRUE
    )
    expect_equal(res_with_sd$stabPlot$state$ov_ich, 24)
    expect_equal(res_no_sd$stabPlot$state$ov_ich, 12)
    expect_equal(res_with_sd$shelfPlot$state$ov_ich, 24)
    expect_equal(res_no_sd$shelfPlot$state$ov_ich, 12)
})

test_that("mSTAB Step 3: ICH Q1E sections, verdicts, littleChange branches, multifactor Step 1 p=NA / Step 4, .init() regTable, and YAMLs", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mstab\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    df_12 <- data.frame(
        Batch = factor(rep(c("B1", "B2", "B3"), each = 4)),
        Month = rep(c(0, 3, 6, 12), 3),
        Assay = c(100.1, 99.8, 99.6, 99.2, 100.0, 99.9, 99.7, 99.3, 99.9, 99.7, 99.5, 99.1)
    )

    # 1. Frozen storage uses Section 2.5.2 (not 2.6) everywhere
    res_frz <- mSTAB(
        data = df_12, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 90, storageCond = "frozen",
        accelResult = "not_tested", supportingData = FALSE, showRegTable = TRUE
    )
    reg_frz <- res_frz$regTable$asDF
    expect_false(any(grepl("2\\.6", reg_frz$guideline)))
    expect_true(all(grepl("2\\.5\\.2", reg_frz$guideline[reg_frz$param %in% c("Intended Storage Condition", "Intermediate Testing Outcome", "Relevant Supporting Data", "Long-term Data Variability")])))

    # 2. Refrigerated littleChange notice cites Section 2.5.1.1
    df_steep_ref <- data.frame(
        Batch = factor(rep(c("B1", "B2"), each = 4)),
        Month = rep(c(0, 3, 6, 12), 2),
        Assay = c(100, 98, 96, 94, 100.2, 98.1, 96.2, 94.1)
    )
    res_ref_lc <- mSTAB(
        data = df_steep_ref, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 80, storageCond = "refrigerated",
        accelResult = "no_change", littleChange = TRUE
    )
    expect_true("little_change_discrepancy_info" %in% names(res_ref_lc))
    expect_match(res_ref_lc$get("little_change_discrepancy_info")$content, "2\\.5\\.1\\.1")

    # 3. Supporting-data verdict: shown only when supporting data closes target gap, with branch section ref
    res_gap_too_far <- mSTAB(
        data = df_12, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 80, storageCond = "room",
        accelResult = "no_change", supportingData = FALSE, proposedShelfLife = 30, showRegTable = TRUE
    )
    verdict_30 <- res_gap_too_far$regTable$asDF$value[res_gap_too_far$regTable$asDF$param == "Proposed / Target Shelf Life"]
    expect_false(grepl("Supporting data required", verdict_30))
    expect_match(verdict_30, "exceeds regulatory ceiling")

    res_gap_close_room <- mSTAB(
        data = df_12, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 80, storageCond = "room",
        accelResult = "no_change", supportingData = FALSE, proposedShelfLife = 20, showRegTable = TRUE
    )
    verdict_20 <- res_gap_close_room$regTable$asDF$value[res_gap_close_room$regTable$asDF$param == "Proposed / Target Shelf Life"]
    expect_match(verdict_20, "Supporting data required")
    expect_match(verdict_20, "Section 2\\.4\\.1\\.2")

    res_gap_close_ref <- mSTAB(
        data = df_12, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 80, storageCond = "refrigerated",
        accelResult = "no_change", supportingData = FALSE, proposedShelfLife = 16, showRegTable = TRUE
    )
    verdict_16 <- res_gap_close_ref$regTable$asDF$value[res_gap_close_ref$regTable$asDF$param == "Proposed / Target Shelf Life"]
    expect_match(verdict_16, "Supporting data required")
    expect_match(verdict_16, "Section 2\\.5\\.1\\.1")

    # 4. littleChange with accel = not_tested (room) and accel = change_observed + intermed = no_change
    res_lc_nt <- mSTAB(
        data = df_12, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 80, storageCond = "room",
        accelResult = "not_tested", supportingData = FALSE, littleChange = TRUE, showRegTable = TRUE
    )
    ceil_nt <- res_lc_nt$regTable$asDF$value[res_lc_nt$regTable$asDF$param == "Extrapolation Ceiling"]
    expect_match(ceil_nt, "^12 months")

    res_lc_int <- mSTAB(
        data = df_12, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 80, storageCond = "room",
        accelResult = "change_observed", intermedResult = "no_change",
        supportingData = TRUE, littleChange = TRUE, showRegTable = TRUE
    )
    ceil_int <- res_lc_int$regTable$asDF$value[res_lc_int$regTable$asDF$param == "Extrapolation Ceiling"]
    expect_match(ceil_int, "^18 months \\(min\\(1\\.5Y, Y \\+ 6 mo\\)\\)")

    # 5. Room temp + change_refrig_early handles intermediate check and clear display without 'not conducted'
    res_rm_3m <- mSTAB(
        data = df_12, dep = "Assay", time = "Month", batch = "Batch",
        specType = "lower", lsl = 80, storageCond = "room",
        accelResult = "change_refrig_early", intermedResult = "not_applicable", showRegTable = TRUE
    )
    expect_true("room_refrig_3m_info" %in% names(res_rm_3m))
    expect_true("intermed_missing_warn" %in% names(res_rm_3m))
    acc_val_3m <- res_rm_3m$regTable$asDF$value[res_rm_3m$regTable$asDF$param == "Accelerated Testing Outcome"]
    expect_false(grepl("not conducted", acc_val_3m, ignore.case = TRUE))

    # 6. Multifactor automatic mode where only Step 4 (Factor Intercepts) is significant -> Model 2 + adopted_model note
    set.seed(707)
    df_s4 <- expand.grid(
        Pkg = c("Blister", "Bottle"),
        Batch = c("B1", "B2", "B3"),
        Month = c(0, 6, 12, 18, 24)
    )
    df_s4$Assay <- 100 - 0.15 * df_s4$Month - ifelse(df_s4$Pkg == "Bottle", 4.0, 0.0) + rnorm(nrow(df_s4), 0, 0.25)
    res_s4 <- mSTAB(
        data = df_s4, dep = "Assay", time = "Month", batch = "Batch", factors = "Pkg",
        specType = "lower", lsl = 85, showPoolTable = TRUE
    )
    pool_s4 <- res_s4$poolTable$asDF
    expect_match(pool_s4$decision[grepl("Step 1", pool_s4$step)], "Proceed to Step 2")
    expect_match(pool_s4$decision[grepl("Step 2", pool_s4$step)], "Proceed to Step 3")
    expect_match(pool_s4$decision[grepl("Step 3", pool_s4$step)], "Proceed to Step 4")
    expect_match(pool_s4$decision[grepl("Step 4", pool_s4$step)], "Adopt Model 2")
    expect_true("adopted_model" %in% names(res_s4$poolTable$notes))
    expect_match(res_s4$poolTable$notes[["adopted_model"]]$note, "Model 2")

    # 7. Multifactor with Step 1 p = NA (df_full = 0): Steps 2-4 must say Not tested (never Adopt Model 3) + adopted_model note
    set.seed(808)
    df_s1na <- expand.grid(
        Pkg = c("Blister", "Bottle"),
        Batch = c("B1", "B2", "B3"),
        Month = c(0, 12)
    )
    df_s1na$Assay <- 100 - 0.2 * df_s1na$Month + rnorm(nrow(df_s1na), 0, 0.2)
    res_s1na <- mSTAB(
        data = df_s1na, dep = "Assay", time = "Month", batch = "Batch", factors = "Pkg",
        specType = "lower", lsl = 85, showPoolTable = TRUE
    )
    pool_na <- res_s1na$poolTable$asDF
    expect_match(pool_na$decision[grepl("Step 1", pool_na$step)], "Cannot evaluate slopes")
    for (st_pat in c("Step 2", "Step 3", "Step 4")) {
        dec_st <- pool_na$decision[grepl(st_pat, pool_na$step)]
        expect_match(dec_st, "Not tested \\(Step 1 could not be evaluated\\)")
        expect_false(grepl("Adopt", dec_st))
        expect_true(is.na(pool_na$p[grepl(st_pat, pool_na$step)]))
    }
    expect_true("adopted_model" %in% names(res_s1na$poolTable$notes))
    expect_match(res_s1na$poolTable$notes[["adopted_model"]]$note, "Model 1")

    # 8. .init() pre-populates regTable fixed rows and .run() updates them in-place
    an_init <- mSTABClass$new(
        options = mSTABOptions$new(dep = "Assay", time = "Month", batch = "Batch", lsl = 90, showRegTable = TRUE),
        data = df_12
    )
    an_init$init()
    expect_equal(an_init$results$regTable$rowCount, 10L)
    keys_before <- an_init$results$regTable$rowKeys
    an_init$run(noThrow = FALSE)
    expect_identical(an_init$results$regTable$rowKeys, keys_before)
    expect_match(an_init$results$regTable$asDF$value[1], "Room Temperature")

    # 9. Verify YAMLs for supportingData default=false, intermedResult enable, regTable clearWith
    a_yaml <- yaml::yaml.load_file(if (file.exists("jamovi/mstab.a.yaml")) "jamovi/mstab.a.yaml" else "../../jamovi/mstab.a.yaml")
    opts_by_name <- setNames(a_yaml$options, vapply(a_yaml$options, `[[`, "", "name"))
    expect_identical(opts_by_name$supportingData$default, FALSE)

    u_yaml_txt <- paste(readLines(if (file.exists("jamovi/mstab.u.yaml")) "jamovi/mstab.u.yaml" else "../../jamovi/mstab.u.yaml", encoding = "UTF-8"), collapse = "\n")
    expect_match(u_yaml_txt, "name:\\s*intermedResult\\s*\\n\\s*enable:\\s*\\(storageCond:room && \\(accelResult:change_observed \\|\\| accelResult:change_refrig_early\\)\\)", perl = TRUE)

    r_yaml <- yaml::yaml.load_file(if (file.exists("jamovi/mstab.r.yaml")) "jamovi/mstab.r.yaml" else "../../jamovi/mstab.r.yaml")
    items_by_name <- setNames(r_yaml$items, vapply(r_yaml$items, `[[`, "", "name"))
    expect_true("accelCondition" %in% unlist(items_by_name$regTable$clearWith))
})



