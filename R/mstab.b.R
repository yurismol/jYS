# This file is a generated template, your changes will not be overwritten

mSTABClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mSTABClass",
    inherit = mSTABBase,
    private = list(

        .formatNum = function(x, digits = 1) {
            if (is.null(x) || length(x) == 0) return("")
            format_one <- function(v) {
                if (is.na(v)) return("")
                if (is.infinite(v)) return(if (v > 0) "> 240" else "< -240")
                as.character(round(v, digits))
            }
            if (length(x) == 1) {
                format_one(x)
            } else {
                vapply(x, format_one, character(1), USE.NAMES = FALSE)
            }
        },

        .formatPText = function(p) {
            if (is.null(p) || length(p) == 0 || is.na(p)) return("")
            if (p < 0.0001) return("< 0.0001")
            paste0("= ", private$.formatNum(p, 4))
        },

        .noticeList = list(),

        .addNotice = function(name, type, content) {
            private$.noticeList[[name]] <- list(name = name, type = type, content = content)
            if (name %in% names(self$results)) {
                n_obj <- self$results$get(name)
                n_obj$set(type = type, content = content)
                n_obj$setVisible(TRUE)
            } else {
                n_obj <- jmvcore::Notice$new(self$options, name = name, type = type, content = content)
                self$results$insert(1, n_obj)
            }
        },

        .renderNotices = function() {
            active_names <- names(private$.noticeList)

            # Ensure all triggered notices are visible and updated
            for (nm in active_names) {
                if (nm %in% names(self$results)) {
                    n_obj <- self$results$get(nm)
                    n_obj$set(type = private$.noticeList[[nm]]$type, content = private$.noticeList[[nm]]$content)
                    n_obj$setVisible(TRUE)
                }
            }
        },

        .init = function() {
            # Initial instruction content
            isConfigured <- !is.null(self$options$dep) && !is.null(self$options$time) && !is.null(self$options$batch)
            self$results$instructions$setVisible(!isConfigured)
            self$results$instructions$setContent(
                paste0(
                    "<h3>", .("Stability Analysis (ICH Q1E)"), "</h3>",
                    "<p>",
                    .("Evaluates drug substance or drug product stability data and estimates shelf life / retest period according to the ICH Q1E guideline."),
                    "</p><p><b>",
                    .("Getting started:"),
                    "</b> ",
                    .("Select a quantitative attribute (e.g. Assay % or Impurities %), a continuous time variable (e.g. Months), and a batch/lot factor variable. Specify your acceptance criteria (LSL and/or USL)."),
                    "</p>",
                    "<ul>",
                    "<li><b>", .("ANCOVA Poolability:"), "</b> ",
                    .("Tests equality of slopes across batches (Step 1; default α = 0.25). If equal, tests equality of intercepts (Step 2; default α = 0.25) to adopt Model 1, Model 2, or Model 3."),
                    "</li>",
                    "<li><b>", .("Shelf Life Estimation:"), "</b> ",
                    .("Determined by the earliest time point where the confidence bound for the mean intersects the specification limit, governed by the worst-case batch."),
                    "</li>",
                    "<li><b>", .("ICH Q1E Extrapolation:"), "</b> ",
                    .("Permits extending shelf life beyond observed duration according to ICH Q1E Appendix A decision tree when supported by accelerated stability data."),
                    "</li>",
                    "</ul>"
                )
            )

            # Table footnotes
            private$.initNotes()

            # Pre-populate fixed regulatory table rows in .init()
            regTable <- self$results$regTable
            regTable$deleteRows()
            if (isTRUE(self$options$showRegTable)) {
                stubs <- private$.getRegTableStubs(self$options$proposedShelfLife)
                for (idx in seq_along(stubs)) {
                    regTable$addRow(
                        rowKey = paste0("reg_row_", idx),
                        values = list(param = stubs[[idx]]$param, source = stubs[[idx]]$source, value = "", guideline = "")
                    )
                }
            }

            # Dynamic column titles and visibility for multiBatchTable
            deps <- list(
                attr1 = self$options$dep,
                attr2 = self$options$dep2,
                attr3 = self$options$dep3,
                attr4 = self$options$dep4,
                attr5 = self$options$dep5
            )
            for (colName in names(deps)) {
                varName <- deps[[colName]]
                hasVar <- !is.null(varName) && length(varName) > 0 && nzchar(varName)
                col <- self$results$multiBatchTable$getColumn(colName)
                if (!is.null(col)) {
                    if (hasVar) {
                        col$setTitle(jmvcore::format(.("{var} (months)"), var = varName))
                        col$setVisible(TRUE)
                    } else {
                        col$setVisible(FALSE)
                    }
                }
            }
        },

        .initNotes = function() {
            # 1. poolTable notes
            poolTable <- self$results$poolTable
            poolTable$setNote(
                "pool_note",
                .("ANCOVA poolability tests evaluate whether stability batches can share common slopes and intercepts according to ICH Q1E.")
            )

            # 2. shelfTable notes
            shelfTable <- self$results$shelfTable
            shelfTable$setNote(
                "shelf_note",
                .("Statistical shelf life is the earliest time point where the confidence bound for the mean intersects specification limits (ICH Q1E).")
            )

            # 3. coefTable notes
            coefTable <- self$results$coefTable
            coefTable$setNote(
                "coef_note",
                .("Model parameters, standard errors, and confidence intervals for the adopted regression model.")
            )

            # 4. diagTable notes
            diagTable <- self$results$diagTable
            diagTable$setNote(
                "diag_note",
                .("Evaluates regression assumptions: goodness of fit, residual normality (Shapiro-Wilk), homoscedasticity, and autocorrelation (Durbin-Watson).")
            )

            # 5. multiShelfTable notes
            multiShelfTable <- self$results$multiShelfTable
            multiShelfTable$setNote(
                "multi_note",
                .("Overall shelf life across multiple attributes is governed by the earliest failure time among all evaluated parameters.")
            )

            # 6. multiBatchTable notes
            multiBatchTable <- self$results$multiBatchTable
            multiBatchTable$setNote(
                "batch_note",
                .("Evaluates individual batch shelf lives across all quality attributes simultaneously.")
            )

            # 7. arrhTable notes
            arrhTable <- self$results$arrhTable
            arrhTable$setNote(
                "arrh_note",
                .("Arrhenius kinetics and humidity acceleration factor model for accelerated stability projections.")
            )

            # 8. arrhSensTable notes
            arrhSensTable <- self$results$arrhSensTable
            arrhSensTable$setNote(
                "sens_note",
                .("Sensitivity of projected shelf life to temperature and activation energy variations.")
            )

            # 9. arrhRegTable notes
            arrhRegTable <- self$results$arrhRegTable
            arrhRegTable$setNote(
                "reg_note",
                .("Empirical estimation of activation energy (Ea) and pre-exponential factor from multi-temperature regression. Confidence intervals are based on two-stage OLS regression across temperature groups (Student's t distribution with M – 2 degrees of freedom).")
            )
        },

        .run = function() {
            private$.noticeList <- list()

            if (is.null(self$options$dep) || is.null(self$options$time) || is.null(self$options$batch)) {
                return()
            }

            depName   <- self$options$dep
            timeName  <- self$options$time
            batchName <- self$options$batch

            data <- self$data
            if (is.null(data) || nrow(data) == 0) {
                return()
            }

            attrDefs <- private$.collectAttrDefs()
            prep <- private$.prepareEvalData(data)
            if (is.null(prep)) return()
            evalData   <- prep$evalData
            evalIsLong <- prep$evalIsLong

            private$.checkDataIntegrity(evalData, depName, timeName, batchName)

            evalRes <- private$.evaluateAllAttributes(attrDefs, evalData, timeName, batchName)
            if (is.null(evalRes)) return()
            evaluatedAttrs <- evalRes$evaluatedAttrs
            failedAttrs    <- evalRes$failedAttrs

            synth <- private$.summarizeMultiAttributeResults(
                attrDefs, evaluatedAttrs, failedAttrs, data, evalData, evalIsLong, timeName, batchName
            )
            governingAttrName <- synth$governingAttrName
            governingRes      <- synth$governingRes
            minIchShelf       <- synth$minIchShelf
            isMulti           <- synth$isMulti

            selRes <- private$.selectDetailAttribute(evaluatedAttrs, governingAttrName, depName)
            private$.populateDetailedAttributeResults(selRes, isMulti)
            private$.runRegulatoryConsistencyChecks(selRes, governingRes, minIchShelf)
            private$.populateDetailedPlotsAndDiagnostics(selRes, timeName, batchName)
            private$.renderNotices()
        },

        .collectAttrDefs = function() {
            attrDefs <- list(
                list(name = self$options$dep, specType = self$options$specType, lsl = self$options$lsl, usl = self$options$usl, trans = self$options$trans, id = "dep", title = .("Attribute 1 (Assay / Primary)"))
            )
            extraSpecs <- list(
                list(id = "dep2", name = self$options$dep2, specType = self$options$specType2, lsl = self$options$lsl2, usl = self$options$usl2, trans = self$options$trans2, title = .("Attribute 2 (Impurities / Degradants)")),
                list(id = "dep3", name = self$options$dep3, specType = self$options$specType3, lsl = self$options$lsl3, usl = self$options$usl3, trans = self$options$trans3, title = .("Attribute 3 (Dissolution / Physical)")),
                list(id = "dep4", name = self$options$dep4, specType = self$options$specType4, lsl = self$options$lsl4, usl = self$options$usl4, trans = self$options$trans4, title = .("Attribute 4 (Optional)")),
                list(id = "dep5", name = self$options$dep5, specType = self$options$specType5, lsl = self$options$lsl5, usl = self$options$usl5, trans = self$options$trans5, title = .("Attribute 5 (Optional)"))
            )
            for (sp in extraSpecs) {
                if (length(sp$name) > 0 && nzchar(sp$name)) {
                    attrDefs[[length(attrDefs) + 1]] <- sp
                }
            }
            attrDefs
        },

        .prepareEvalData = function(data) {
            evalData <- data
            evalIsLong <- FALSE
            if (self$options$showArrh && length(self$options$tempVar) > 0 && nzchar(self$options$tempVar)) {
                tempCol <- self$options$tempVar
                if (tempCol %in% names(data)) {
                    tVals <- as.numeric(data[[tempCol]])
                    uTemps <- sort(unique(tVals[!is.na(tVals)]))
                    targetLongTemp <- as.numeric(self$options$arrhTempLong)
                    if (length(uTemps) > 1) {
                        if (any(!is.na(tVals) & tVals == targetLongTemp)) {
                            evalData <- data[!is.na(tVals) & tVals == targetLongTemp, , drop = FALSE]
                            evalIsLong <- TRUE
                            private$.addNotice(
                                name = "temp_subset_info",
                                type = jmvcore::NoticeType$INFO,
                                content = paste0(
                                    "<b>", .("Study configuration notice"), ":</b> ",
                                    jmvcore::format(.("Shelf life evaluated on the {t} °C subset."), t = targetLongTemp)
                                )
                            )
                        } else {
                            jmvcore::reject(jmvcore::format(
                                .("The specified Long-Term Storage Temperature ({temp} °C) was not found in the Temperature variable '{var}'. Available temperatures: {avail}."),
                                temp = targetLongTemp,
                                var = tempCol,
                                avail = paste(uTemps, collapse = ", ")
                            ))
                            return(NULL)
                        }
                    }
                }
            }

            if (self$options$showArrh && !evalIsLong) {
                arrhDataCond <- if (!is.null(self$options$arrhDataCondition)) self$options$arrhDataCondition else "long_term"
                evalIsLong <- (arrhDataCond == "long_term")
                cond_str <- if (evalIsLong) .("long-term storage condition") else .("accelerated study condition")
                private$.addNotice(
                    name = "arrh_condition_info",
                    type = jmvcore::NoticeType$INFO,
                    content = paste0(
                        "<b>", .("Study configuration notice"), ":</b> ",
                        jmvcore::format(
                            .("Arrhenius stability kinetics: Analysed data assumed to be collected at {condition} ({temp} °C / {rh}% RH)."),
                            condition = cond_str,
                            temp = if (evalIsLong) self$options$arrhTempLong else self$options$arrhTempAcc,
                            rh = if (evalIsLong) self$options$arrhRhLong else self$options$arrhRhAcc
                        )
                    )
                )
            }
            list(evalData = evalData, evalIsLong = evalIsLong)
        },

        .checkDataIntegrity = function(evalData, depName, timeName, batchName) {
            if (nrow(evalData) > 0) {
                chkCols <- c(timeName, batchName, depName)
                if (!is.null(self$options$factors) && length(self$options$factors) > 0) {
                    chkCols <- c(chkCols, self$options$factors[self$options$factors %in% colnames(evalData)])
                }
                if (!is.null(self$options$tempVar) && nzchar(self$options$tempVar) && self$options$tempVar %in% colnames(evalData)) {
                    chkCols <- c(chkCols, self$options$tempVar)
                }
                validChkData <- jmvcore::naOmit(evalData[, chkCols, drop = FALSE])
                if (nrow(validChkData) > 0) {
                    numDups <- sum(duplicated(validChkData))
                    if (numDups > 0) {
                        private$.addNotice(
                            name = "duplicate_records_warn",
                            type = jmvcore::NoticeType$WARNING,
                            content = paste0(
                                "<b>", .("Potential data entry error"), ":</b> ",
                                jmvcore::format(
                                    .("{n} identical duplicate record(s) detected (matching Time, Batch, and Response values). Please verify whether these represent intended analytical replicates or inadvertent duplicate entries."),
                                    n = numDups
                                )
                            )
                        )
                    }
                }
            }

            tRaw <- as.numeric(evalData[[timeName]])
            tFinite <- tRaw[is.finite(tRaw)]
            if (length(tFinite) == 0) return()

            maxT <- max(tFinite)
            if (maxT > 120) {
                private$.addNotice(
                    name = "time_units_info",
                    type = jmvcore::NoticeType$INFO,
                    content = paste0(
                        "<b>", .("Time unit advisory"), ":</b> ",
                        jmvcore::format(
                            .("Maximum observed Time is {max_t}. Please verify that Time is entered in months, as ICH Q1E extrapolation rules (such as +12 months or multipliers) assume time in months."),
                            max_t = maxT
                        )
                    )
                )
            }

            sDur <- self$options$studyDuration
            if (is.null(sDur) || is.na(sDur) || sDur <= 0) return()

            if (sDur > maxT) {
                private$.addNotice(
                    name = "study_duration_mismatch_warn",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Input inconsistency"), ":</b> ",
                        jmvcore::format(
                            .("Specified Long-Term Study Duration ({dur} months) exceeds the maximum observed time in the data ({max_t} months). The maximum observed time ({max_t} months) was used as the study duration."),
                            dur = sDur,
                            max_t = maxT
                        )
                    )
                )
            } else if (sDur < maxT) {
                private$.addNotice(
                    name = "study_duration_mismatch_warn",
                    type = jmvcore::NoticeType$INFO,
                    content = paste0(
                        "<b>", .("Study duration cutoff"), ":</b> ",
                        jmvcore::format(
                            .("Specified Long-Term Study Duration ({dur} months) is shorter than the maximum observed time in the data ({max_t} months). The specified duration of {dur} months was used as the study duration."),
                            dur = sDur,
                            max_t = maxT
                        )
                    )
                )
            }
        },

        .evaluateAllAttributes = function(attrDefs, evalData, timeName, batchName) {
            evaluatedAttrs <- list()
            failedAttrs <- list()
            for (idx in seq_along(attrDefs)) {
                aDef <- attrDefs[[idx]]
                res <- private$.evaluateSingleAttribute(
                    attrDef = aDef,
                    data = evalData,
                    timeName = timeName,
                    batchName = batchName,
                    factorsList = self$options$factors,
                    alphaPool = self$options$alphaPool,
                    alphaFactor = self$options$alphaFactor,
                    confLevel = self$options$confLevel,
                    modelChoice = self$options$modelChoice,
                    accelCondition = self$options$accelCondition,
                    studyDuration = self$options$studyDuration
                )
                if (isTRUE(res$success)) {
                    evaluatedAttrs[[aDef$name]] <- res
                } else if (idx == 1) {
                    jmvcore::reject(res$reason)
                    return(NULL)
                } else {
                    failedAttrs[[length(failedAttrs) + 1]] <- list(name = aDef$name, reason = res$reason)
                    private$.addNotice(
                        name = paste0("attr_warn_", idx),
                        type = jmvcore::NoticeType$WARNING,
                        content = paste0(
                            "<b>", .("Model diagnostic warning"), ":</b> ",
                            jmvcore::format(
                                .("Attribute '{attr}' was excluded from analysis: {reason}"),
                                attr = aDef$name,
                                reason = res$reason
                            )
                        )
                    )
                }
            }

            list(evaluatedAttrs = evaluatedAttrs, failedAttrs = failedAttrs)
        },

        .summarizeMultiAttributeResults = function(attrDefs, evaluatedAttrs, failedAttrs, data, evalData, evalIsLong, timeName, batchName) {
            hasFailedSecondary <- (length(failedAttrs) > 0)

            # Multi-Attribute Worst-Case Synthesis: Shelf-Life_overall = min(Shelf-Life_1, ..., Shelf-Life_m)
            allStatShelves <- sapply(evaluatedAttrs, function(x) x$shelfResults$overallStatShelf)
            allIchShelves  <- sapply(evaluatedAttrs, function(x) x$shelfResults$overallIchShelf)

            if (hasFailedSecondary || any(is.na(allStatShelves))) {
                minStatShelf <- NA_real_
                minIchShelf  <- NA_real_
                limAttrIdx   <- if (any(is.na(allStatShelves))) which(is.na(allStatShelves))[1] else 1
                if (hasFailedSecondary) {
                    private$.addNotice(
                        name = "undetermined_product_shelf_notice",
                        type = jmvcore::NoticeType$WARNING,
                        content = paste0(
                            "<b>", .("Model diagnostic warning"), ":</b> ",
                            .("Overall product shelf life cannot be determined because one or more quality attributes failed validation.")
                        )
                    )
                }
            } else {
                minStatShelf <- min(allStatShelves)
                minIchShelf  <- min(allIchShelves)
                limAttrIdx   <- which(allStatShelves == minStatShelf)[1]
            }
            governingAttrName <- names(evaluatedAttrs)[limAttrIdx]
            governingRes <- evaluatedAttrs[[governingAttrName]]
            governingBatch <- governingRes$shelfResults$limitingBatch
            isMulti <- (length(attrDefs) > 1)

            if (isMulti) {
                private$.populateMultiShelfTable(evaluatedAttrs, governingAttrName, minStatShelf, minIchShelf, governingBatch, failedAttrs)

                plotBatchLevels <- if (isTRUE(evaluatedAttrs[[1]]$isMultifactor) && "Cohort" %in% names(evaluatedAttrs[[1]]$dat)) {
                    levels(evaluatedAttrs[[1]]$dat$Cohort)
                } else {
                    governingRes$batchLevels
                }
                private$.populateMultiBatchTable(evaluatedAttrs, plotBatchLevels, minStatShelf)

                firstSr <- governingRes$shelfResults
                compactAttrs <- lapply(evaluatedAttrs, function(res_a) {
                    list(
                        shelfResults = list(
                            overallIchShelf  = res_a$shelfResults$overallIchShelf,
                            overallStatShelf = res_a$shelfResults$overallStatShelf,
                            limitingBatch    = res_a$shelfResults$limitingBatch
                        )
                    )
                })
                self$results$multiShelfPlot$setState(list(
                    evaluatedAttrs    = compactAttrs,
                    governingAttrName = governingAttrName,
                    minStatShelf      = minStatShelf,
                    minIchShelf       = minIchShelf,
                    governingBatch    = governingBatch,
                    t_dur             = firstSr$t_dur,
                    extrapCap         = firstSr$extrapCap,
                    extrapActive      = isTRUE(firstSr$extrapActive)
                ))
            }

            if (self$options$showArrh) {
                private$.runArrhenius(
                    governingRes = governingRes,
                    data = data,
                    timeName = timeName,
                    batchName = batchName,
                    tempVarName = self$options$tempVar,
                    arrhEa = self$options$arrhEa,
                    arrhTempAcc = self$options$arrhTempAcc,
                    arrhRhAcc = self$options$arrhRhAcc,
                    arrhTempLong = self$options$arrhTempLong,
                    arrhRhLong = self$options$arrhRhLong,
                    arrhB = self$options$arrhB,
                    showArrhSens = self$options$showArrhSens,
                    evalIsLong = evalIsLong,
                    extrapCap = governingRes$shelfResults$extrapCap
                )
            }

            list(
                governingAttrName = governingAttrName,
                governingRes = governingRes,
                minStatShelf = minStatShelf,
                minIchShelf = minIchShelf,
                isMulti = isMulti
            )
        },

        .selectDetailAttribute = function(evaluatedAttrs, governingAttrName, depName) {
            detailOpt <- self$options$detailAttr
            optMap <- list(
                dep = depName,
                dep2 = self$options$dep2,
                dep3 = self$options$dep3,
                dep4 = self$options$dep4,
                dep5 = self$options$dep5
            )
            selAttrName <- governingAttrName
            if (!is.null(detailOpt) && detailOpt %in% names(optMap)) {
                cand <- optMap[[detailOpt]]
                if (length(cand) > 0 && nzchar(cand) && cand %in% names(evaluatedAttrs)) {
                    selAttrName <- cand
                }
            }
            evaluatedAttrs[[selAttrName]]
        },

        .populateDetailedAttributeResults = function(selRes, isMulti) {
            if (selRes$k >= 2 && is.na(selRes$p_slopes) && self$options$modelChoice == "auto") {
                private$.addNotice(
                    name = "slopes_not_evaluated_notice",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Model diagnostic warning"), ":</b> ",
                        .("Slopes poolability could not be evaluated due to insufficient residual degrees of freedom. Model 1 (separate slopes and intercepts) adopted as conservative fallback.")
                    )
                )
            }

            private$.populatePoolTable(
                selRes$k, selRes$df_slopes, selRes$ss_slopes, selRes$ms_slopes, selRes$f_slopes, selRes$p_slopes,
                selRes$df_ints, selRes$ss_ints, selRes$ms_ints, selRes$f_ints, selRes$p_ints,
                selRes$df_full, selRes$rss_full, selRes$mse_full, self$options$alphaPool, selRes$selectedModelCode,
                selRes$mse_cs,
                isMultifactor = isTRUE(selRes$isMultifactor),
                multifactorPool = selRes$multifactorPool,
                alphaFactor = self$options$alphaFactor
            )
            if (selRes$k < 2) {
                self$results$poolTable$setNote(
                    "single_batch",
                    .("Only a single batch provided; ANCOVA poolability is not evaluated. Single linear regression is fitted.")
                )
            }
            if (isMulti) {
                attrNote <- jmvcore::format(.("Detailed results shown for attribute: '{name}'"), name = selRes$attrDef$name)
                self$results$poolTable$setNote("attr_focus_note", attrNote)
                self$results$shelfTable$setNote("attr_focus_note", attrNote)
            }

            if (isTRUE(self$options$showRegTable)) {
                private$.populateRegTable(selRes$shelfResults, selRes$attrDef$name, selRes$shelfResults$t_dur)
            } else {
                self$results$regTable$deleteRows()
            }
            private$.populateShelfTable(selRes$shelfResults, selRes$adoptedModelName, selRes$dat, selRes$selectedModelCode, selRes$trans)

            if (isTRUE(selRes$isMultifactor) && !is.null(selRes$shelfResults$comboResults) && length(selRes$shelfResults$comboResults) > 1) {
                private$.populateComboShelfTable(
                    comboResults = selRes$shelfResults$comboResults,
                    overallIchShelf = selRes$shelfResults$overallIchShelf,
                    limitingCombo = selRes$shelfResults$limitingCombo,
                    limitingBatch = selRes$shelfResults$limitingBatch,
                    proposedShelfLife = self$options$proposedShelfLife
                )
            } else {
                self$results$comboShelfTable$setVisible(FALSE)
            }

            if (length(selRes$shelfResults$naBatches) > 0) {
                private$.addNotice(
                    name = "undeterminedBatchesNotice",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Model diagnostic warning"), ":</b> ",
                        jmvcore::format(
                            .("Overall shelf life cannot be determined because the shelf life for batch(es) {batches} could not be estimated."),
                            batches = paste0("'", selRes$shelfResults$naBatches, "'", collapse = ", ")
                        )
                    )
                )
            }
        },

        .runRegulatoryConsistencyChecks = function(selRes, governingRes, minIchShelf) {
            storageCond    <- if (!is.null(self$options$storageCond)) self$options$storageCond else "room"
            accelResult    <- if (!is.null(self$options$accelResult)) self$options$accelResult else "not_tested"
            intermedResult <- if (!is.null(self$options$intermedResult)) self$options$intermedResult else "not_applicable"

            if (storageCond == "room" && accelResult == "change_refrig_early") {
                private$.addNotice(
                    name = "room_refrig_3m_info",
                    type = jmvcore::NoticeType$INFO,
                    content = paste0(
                        "<b>", .("Regulatory guidance notice"), ":</b> ",
                        .("Significant change within first 3 months (refrigerated option) was selected under Room Temperature storage; evaluated per accelerated significant change rules (ICH Q1E Section 2.4.2.1).")
                    )
                )
            }

            if (storageCond == "room" && accelResult %in% c("change_observed", "change_refrig_early") && intermedResult %in% c("not_applicable", "not_tested")) {
                private$.addNotice(
                    name = "intermed_missing_warn",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Regulatory guidance notice"), ":</b> ",
                        .("Under ICH Q1E (Section 2.4.2.1), when significant change occurs at the accelerated storage condition for a room-temperature product, testing at an intermediate condition (e.g., 30 °C / 65% RH) is required. Please specify the intermediate testing outcome.")
                    )
                )
            }

            if (storageCond == "refrigerated" && accelResult == "change_refrig_early") {
                private$.addNotice(
                    name = "refrig_3m_warn",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Regulatory guidance notice"), ":</b> ",
                        .("Significant change occurred within the first 3 months at accelerated condition (ICH Q1E Section 2.5.1.2). No extrapolation is permitted, and a shelf life shorter than real-time data may be required if degradation during shipping is a concern.")
                    )
                )
            }

            if (storageCond == "frozen" && accelResult %in% c("change_observed", "change_refrig_early")) {
                private$.addNotice(
                    name = "frozen_accel_warn",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Regulatory guidance notice"), ":</b> ",
                        .("Significant change occurred at accelerated testing for a frozen product (ICH Q1E Section 2.5.2). No extrapolation beyond real-time long-term data is permitted.")
                    )
                )
            }

            if (isTRUE(self$options$littleChange)) {
                time_p_val <- tryCatch({
                    s_cl <- summary(selRes$fit_cl)
                    if ("Time" %in% rownames(s_cl$coefficients)) s_cl$coefficients["Time", "Pr(>|t|)"] else NA_real_
                }, error = function(e) NA_real_)
                if ((!is.na(time_p_val) && time_p_val <= 0.05) || (!is.na(selRes$p_slopes) && selRes$p_slopes <= 0.05)) {
                    discrepancy_detail <- if (!is.na(time_p_val) && time_p_val <= 0.05) {
                        jmvcore::format(
                            .("the regression slope over time is statistically significantly different from zero (p {p})"),
                            p = private$.formatPText(time_p_val)
                        )
                    } else {
                        jmvcore::format(
                            .("degradation rates differ significantly across batches (batch * time interaction p {p})"),
                            p = private$.formatPText(selRes$p_slopes)
                        )
                    }
                    lc_sec <- if (storageCond == "refrigerated") {
                        "ICH Q1E Section 2.5.1.1"
                    } else if (storageCond == "frozen") {
                        "ICH Q1E Section 2.5.2"
                    } else {
                        "ICH Q1E Section 2.4.1.1"
                    }
                    private$.addNotice(
                        name = "little_change_discrepancy_info",
                        type = jmvcore::NoticeType$INFO,
                        content = paste0(
                            "<b>", .("Decision tree verification"), ":</b> ",
                            jmvcore::format(
                                .("'Little or no change' was selected in the questionnaire, but {detail}. Please verify whether the 'little or no change' criterion of {section} is met."),
                                detail = discrepancy_detail,
                                section = lc_sec
                            )
                        )
                    )
                }
            }

            propShelf <- self$options$proposedShelfLife
            if (!is.null(propShelf) && !is.na(propShelf) && propShelf > 0 && !is.na(minIchShelf) && propShelf > minIchShelf) {
                r_text <- if (!is.null(governingRes$shelfResults$branchTitle) && nzchar(governingRes$shelfResults$branchTitle)) {
                    governingRes$shelfResults$branchTitle
                } else if (!is.null(governingRes$shelfResults$decisionTree$branchTitle) && nzchar(governingRes$shelfResults$decisionTree$branchTitle)) {
                    governingRes$shelfResults$decisionTree$branchTitle
                } else {
                    governingRes$shelfResults$guidelineRef
                }
                private$.addNotice(
                    name = "proposed_shelf_exceeds_warn",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Proposed shelf life warning"), ":</b> ",
                        jmvcore::format(
                            .("The proposed shelf life of {prop} months exceeds the maximum allowable ICH Q1E shelf life of {limit} months ({reason})."),
                            prop = private$.formatNum(propShelf, 1),
                            limit = private$.formatNum(minIchShelf, 1),
                            reason = r_text
                        )
                    )
                )
            }
        },

        .populateDetailedPlotsAndDiagnostics = function(selRes, timeName, batchName) {
            plotLevels <- if (isTRUE(selRes$isMultifactor) && "Cohort" %in% names(selRes$dat)) {
                levels(selRes$dat$Cohort)
            } else {
                selRes$batchLevels
            }

            private$.preparePlotStates(
                dat = selRes$dat,
                batchLevels = plotLevels,
                selectedModelCode = selRes$selectedModelCode,
                fit_full = selRes$fit_full,
                fit_cs = selRes$fit_cs,
                fit_cl = selRes$fit_cl,
                chosenFit = selRes$chosenFit,
                mse_full = selRes$mse_full,
                df_full = selRes$df_full,
                mse_cs = selRes$mse_cs,
                df_cs = selRes$df_cs,
                mse_cl = selRes$mse_cl,
                df_cl = selRes$df_cl,
                shelfResults = selRes$shelfResults,
                specType = selRes$specType,
                lsl_val = selRes$lsl_val,
                usl_val = selRes$usl_val,
                lsl_trans = selRes$lsl_trans,
                usl_trans = selRes$usl_trans,
                trans = selRes$trans,
                depName = selRes$attrDef$name,
                timeName = timeName,
                batchName = batchName,
                alphaPool = self$options$alphaPool,
                confLevel = self$options$confLevel,
                p_slopes = selRes$p_slopes,
                f_slopes = selRes$f_slopes
            )

            private$.populateCoefTable(selRes$chosenFit)
            private$.populateDiagTable(selRes$chosenFit, selRes$dat)
        },

        .prepareSingleAttrData = function(attrDef, data, timeName, batchName, factorsList) {
            attrName <- attrDef$name
            if (is.null(attrName) || !attrName %in% colnames(data)) {
                return(list(success = FALSE, reason = jmvcore::format(.("Attribute '{name}' not found in dataset."), name = as.character(attrName))))
            }

            validFactors <- if (!is.null(factorsList) && length(factorsList) > 0) factorsList[factorsList %in% colnames(data)] else character(0)
            isMultifactor <- (length(validFactors) > 0)

            dat <- jmvcore::naOmit(data[, c(attrName, timeName, batchName, validFactors)])
            if (nrow(dat) < 3) {
                return(list(success = FALSE, reason = .("At least 3 valid observations are required for stability analysis.")))
            }

            colnames(dat) <- c("Y", "Time", "Batch", validFactors)
            parse_numeric_col <- function(col_val, err_msg) {
                if (is.factor(col_val) || is.character(col_val)) {
                    converted <- suppressWarnings(as.numeric(as.character(col_val)))
                    if (any(!is.finite(converted[!is.na(col_val)]))) {
                        return(list(ok = FALSE, reason = err_msg))
                    }
                    return(list(ok = TRUE, val = converted))
                }
                list(ok = TRUE, val = as.numeric(col_val))
            }

            y_parsed <- parse_numeric_col(dat$Y, .("Response variable must be a continuous numeric variable, not categorical labels."))
            if (!isTRUE(y_parsed$ok)) return(list(success = FALSE, reason = y_parsed$reason))
            dat$Y <- y_parsed$val

            t_parsed <- parse_numeric_col(dat$Time, .("Time variable must be a continuous numeric variable, not categorical labels."))
            if (!isTRUE(t_parsed$ok)) return(list(success = FALSE, reason = t_parsed$reason))
            dat$Time <- t_parsed$val

            dat$Batch <- as.factor(dat$Batch)
            if (isMultifactor) {
                for (vf in validFactors) dat[[vf]] <- as.factor(dat[[vf]])
                dat$Combo <- if (length(validFactors) == 1) {
                    as.factor(dat[[validFactors[1]]])
                } else {
                    as.factor(apply(dat[, validFactors, drop = FALSE], 1, function(r) paste(r, collapse = " | ")))
                }
                dat$Cohort <- as.factor(paste(as.character(dat$Batch), as.character(dat$Combo), sep = " @ "))
                if (length(levels(dat$Combo)) < 2) {
                    isMultifactor <- FALSE
                } else if (length(unique(dat$Batch)) < 2) {
                    return(list(success = FALSE, reason = .("Multifactor stability analysis requires at least two batches across factor combinations (ICH Q1E Appendix B).")))
                }
            }

            if (any(!is.finite(dat$Y)) || any(!is.finite(dat$Time))) {
                return(list(success = FALSE, reason = .("Response and Time variables must contain only finite numeric values.")))
            }
            if (any(dat$Time < 0)) {
                return(list(success = FALSE, reason = .("Time variable cannot contain negative values.")))
            }

            dat$Batch <- droplevels(dat$Batch)
            batchLevels <- levels(dat$Batch)
            t_per_batch <- tapply(dat$Time, dat$Batch, function(tt) length(unique(tt)))
            if (all(t_per_batch < 2)) {
                return(list(success = FALSE, reason = .("At least one batch must have observations at two or more distinct time points.")))
            }

            list(success = TRUE, dat = dat, batchLevels = batchLevels, k = length(batchLevels), isMultifactor = isMultifactor)
        },

        .resolveAttrSpecLimits = function(attrDef, dat) {
            trans <- attrDef$trans
            if (trans == "log") {
                if (any(dat$Y <= 0)) {
                    return(list(success = FALSE, reason = .("Log transformation requires strictly positive values of the response variable.")))
                }
                dat$Y_trans <- log(dat$Y)
            } else {
                dat$Y_trans <- dat$Y
            }

            specType <- attrDef$specType
            lsl_val  <- attrDef$lsl
            usl_val  <- attrDef$usl

            if (specType %in% c("lower", "both") && (is.null(lsl_val) || is.na(lsl_val))) {
                return(list(success = FALSE, reason = .("Lower specification limit (LSL) must be specified when Specification Type includes lower limit.")))
            }
            if (specType %in% c("upper", "both") && (is.null(usl_val) || is.na(usl_val))) {
                return(list(success = FALSE, reason = .("Upper specification limit (USL) must be specified when Specification Type includes upper limit.")))
            }
            if (specType == "both" && !is.null(lsl_val) && !is.null(usl_val) && !is.na(lsl_val) && !is.na(usl_val) && lsl_val >= usl_val) {
                return(list(success = FALSE, reason = .("Lower specification limit (LSL) must be strictly less than Upper specification limit (USL).")))
            }

            if (trans == "log") {
                lsl_trans <- if (!is.null(lsl_val) && !is.na(lsl_val) && lsl_val > 0) log(lsl_val) else -Inf
                usl_trans <- if (!is.null(usl_val) && !is.na(usl_val)) (if (usl_val > 0) log(usl_val) else -Inf) else Inf
            } else {
                lsl_trans <- if (!is.null(lsl_val) && !is.na(lsl_val)) lsl_val else -Inf
                usl_trans <- if (!is.null(usl_val) && !is.na(usl_val)) usl_val else Inf
            }

            t_min <- min(dat$Time)
            initRows <- which(dat$Time == t_min)
            is_init_oos <- FALSE
            if (length(initRows) > 0) {
                initY <- dat$Y_trans[initRows]
                if ((specType %in% c("lower", "both") && any(initY < lsl_trans)) ||
                    (specType %in% c("upper", "both") && any(initY > usl_trans))) {
                    is_init_oos <- TRUE
                }
            }
            if (is_init_oos) {
                private$.addNotice(
                    name = paste0("init_oos_warn_", attrDef$id),
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Out-of-specification at baseline"), ":</b> ",
                        jmvcore::format(
                            .("Initial observation(s) at time {t0} for attribute '{attr}' already fall outside specification limits. Establishing a valid shelf life is questionable."),
                            t0 = t_min,
                            attr = attrDef$name
                        )
                    )
                )
            }

            list(
                success = TRUE, dat = dat, trans = trans, specType = specType,
                lsl_val = lsl_val, usl_val = usl_val, lsl_trans = lsl_trans, usl_trans = usl_trans
            )
        },

        .extractAnovaComparison = function(m_reduced, m_full) {
            an <- stats::anova(m_reduced, m_full)
            df <- an[2, "Df"]
            ss <- max(0, an[2, "Sum of Sq"])
            list(
                df = df, ss = ss,
                ms = if (!is.na(df) && df > 0) ss / df else 0,
                f  = an[2, "F"],
                p  = an[2, "Pr(>F)"]
            )
        },

        .stabilityModelFromCode = function(code) {
            namesMap <- c(
                "1" = .("Separate slopes & separate intercepts (Model 1)"),
                "2" = .("Common slope & separate intercepts (Model 2)"),
                "3" = .("Common slope & common intercept (Model 3)")
            )
            list(code = code, name = namesMap[[as.character(code)]])
        },

        .resolveExplicitModelChoice = function(modelChoice) {
            codeMap <- c(
                "sep_slopes_sep_int" = 1L,
                "common_slope_sep_int" = 2L,
                "common_slope_common_int" = 3L
            )
            if (modelChoice %in% names(codeMap)) {
                return(private$.stabilityModelFromCode(codeMap[[modelChoice]]))
            }
            NULL
        },

        .fitMultifactorModels = function(dat, modelChoice, alphaPool, alphaFactor) {
            fit_full       <- stats::lm(Y_trans ~ Cohort * Time, data = dat)
            fit_cs         <- stats::lm(Y_trans ~ Cohort + Time, data = dat)
            fit_combo_t    <- stats::lm(Y_trans ~ Combo * Time + Batch, data = dat)
            fit_no_combo_t <- stats::lm(Y_trans ~ Combo + Time + Batch, data = dat)
            fit_no_b       <- stats::lm(Y_trans ~ Combo + Time, data = dat)
            fit_cl         <- stats::lm(Y_trans ~ Time, data = dat)

            df_full <- stats::df.residual(fit_full); rss_full <- sum(stats::residuals(fit_full)^2)
            mse_full <- if (df_full > 0) rss_full / df_full else NA_real_
            df_cs <- stats::df.residual(fit_cs); rss_cs <- sum(stats::residuals(fit_cs)^2)
            mse_cs <- if (df_cs > 0) rss_cs / df_cs else NA_real_
            df_cl <- stats::df.residual(fit_cl); rss_cl <- sum(stats::residuals(fit_cl)^2)
            mse_cl <- if (df_cl > 0) rss_cl / df_cl else NA_real_

            s1 <- private$.extractAnovaComparison(fit_cs, fit_full)
            s2 <- private$.extractAnovaComparison(fit_no_combo_t, fit_combo_t)
            s3 <- private$.extractAnovaComparison(fit_no_b, fit_no_combo_t)
            s4 <- private$.extractAnovaComparison(fit_cl, fit_no_b)

            sel <- private$.resolveExplicitModelChoice(modelChoice)
            if (is.null(sel)) {
                code <- if (is.na(s1$p) || s1$p <= alphaPool || (!is.na(s2$p) && s2$p <= alphaFactor)) {
                    1L
                } else if (is.na(s3$p) || s3$p <= alphaPool || (!is.na(s4$p) && s4$p <= alphaFactor)) {
                    2L
                } else {
                    3L
                }
                sel <- private$.stabilityModelFromCode(code)
            }

            multifactorPool <- list(
                step1 = list(name = .("Step 1: Batch * Factor * Time (Cohort Slopes)"), df = s1$df, ss = s1$ss, ms = s1$ms, f = s1$f, p = s1$p, alpha = alphaPool),
                step2 = list(name = .("Step 2: Factor * Time (Factor Slopes)"), df = s2$df, ss = s2$ss, ms = s2$ms, f = s2$f, p = s2$p, alpha = alphaFactor),
                step3 = list(name = .("Step 3: Batch Intercepts"), df = s3$df, ss = s3$ss, ms = s3$ms, f = s3$f, p = s3$p, alpha = alphaPool),
                step4 = list(name = .("Step 4: Factor Intercepts"), df = s4$df, ss = s4$ss, ms = s4$ms, f = s4$f, p = s4$p, alpha = alphaFactor),
                resid = list(name = .("Residual Error (Full Model)"), df = df_full, ss = rss_full, ms = mse_full)
            )

            list(
                fit_full = fit_full, fit_cs = fit_cs, fit_cl = fit_cl,
                chosenFit = if (sel$code == 1) fit_full else if (sel$code == 2) fit_cs else fit_cl,
                selectedModelCode = sel$code, adoptedModelName = sel$name,
                rss_full = rss_full, df_full = df_full, mse_full = mse_full,
                rss_cs = rss_cs, df_cs = df_cs, mse_cs = mse_cs,
                rss_cl = rss_cl, df_cl = df_cl, mse_cl = mse_cl,
                df_slopes = s1$df, ss_slopes = s1$ss, ms_slopes = s1$ms, f_slopes = s1$f, p_slopes = s1$p,
                df_ints = s3$df, ss_ints = s3$ss, ms_ints = s3$ms, f_ints = s3$f, p_ints = s3$p,
                multifactorPool = multifactorPool
            )
        },

        .fitStandardModels = function(dat, k, modelChoice, alphaPool) {
            if (k < 2) {
                fit_cl <- stats::lm(Y_trans ~ Time, data = dat)
                rss_cl <- sum(stats::residuals(fit_cl)^2)
                df_cl  <- stats::df.residual(fit_cl)
                mse_cl <- if (df_cl > 0) rss_cl / df_cl else NA_real_
                return(list(
                    fit_full = fit_cl, fit_cs = fit_cl, fit_cl = fit_cl, chosenFit = fit_cl,
                    selectedModelCode = 3, adoptedModelName = .("Single batch linear regression"),
                    rss_full = rss_cl, df_full = df_cl, mse_full = mse_cl,
                    rss_cs = rss_cl, df_cs = df_cl, mse_cs = mse_cl,
                    rss_cl = rss_cl, df_cl = df_cl, mse_cl = mse_cl,
                    df_slopes = NA_integer_, ss_slopes = NA_real_, ms_slopes = NA_real_, f_slopes = NA_real_, p_slopes = NA_real_,
                    df_ints = NA_integer_, ss_ints = NA_real_, ms_ints = NA_real_, f_ints = NA_real_, p_ints = NA_real_,
                    multifactorPool = NULL
                ))
            }

            fit_full <- stats::lm(Y_trans ~ Batch * Time, data = dat)
            fit_cs   <- stats::lm(Y_trans ~ Batch + Time, data = dat)
            fit_cl   <- stats::lm(Y_trans ~ Time, data = dat)

            rss_full <- sum(stats::residuals(fit_full)^2); df_full <- stats::df.residual(fit_full)
            mse_full <- if (df_full > 0) rss_full / df_full else NA_real_
            rss_cs   <- sum(stats::residuals(fit_cs)^2); df_cs <- stats::df.residual(fit_cs)
            mse_cs   <- if (df_cs > 0) rss_cs / df_cs else NA_real_
            rss_cl   <- sum(stats::residuals(fit_cl)^2); df_cl <- stats::df.residual(fit_cl)
            mse_cl   <- if (df_cl > 0) rss_cl / df_cl else NA_real_

            sl <- if (df_full > 0 && !is.na(mse_full) && mse_full > 0) {
                private$.extractAnovaComparison(fit_cs, fit_full)
            } else {
                list(df = 0, ss = 0, ms = 0, f = NA_real_, p = NA_real_)
            }
            it <- if (df_cs > 0 && !is.na(mse_cs) && mse_cs > 0) {
                private$.extractAnovaComparison(fit_cl, fit_cs)
            } else {
                list(df = 0, ss = 0, ms = 0, f = NA_real_, p = NA_real_)
            }

            sel <- private$.resolveExplicitModelChoice(modelChoice)
            if (is.null(sel)) {
                code <- if (is.na(sl$p) || sl$p <= alphaPool) {
                    1L
                } else if (!is.na(it$p) && it$p <= alphaPool) {
                    2L
                } else {
                    3L
                }
                sel <- private$.stabilityModelFromCode(code)
            }

            list(
                fit_full = fit_full, fit_cs = fit_cs, fit_cl = fit_cl,
                chosenFit = if (sel$code == 1) fit_full else if (sel$code == 2) fit_cs else fit_cl,
                selectedModelCode = sel$code, adoptedModelName = sel$name,
                rss_full = rss_full, df_full = df_full, mse_full = mse_full,
                rss_cs = rss_cs, df_cs = df_cs, mse_cs = mse_cs,
                rss_cl = rss_cl, df_cl = df_cl, mse_cl = mse_cl,
                df_slopes = sl$df, ss_slopes = sl$ss, ms_slopes = sl$ms, f_slopes = sl$f, p_slopes = sl$p,
                df_ints = it$df, ss_ints = it$ss, ms_ints = it$ms, f_ints = it$f, p_ints = it$p,
                multifactorPool = NULL
            )
        },

        .evaluateSingleAttribute = function(
            attrDef, data, timeName, batchName, factorsList = NULL, alphaPool = 0.25, alphaFactor = 0.05,
            confLevel = 0.95, modelChoice = "auto", accelCondition = "none", studyDuration = 0
        ) {
            prep <- private$.prepareSingleAttrData(attrDef, data, timeName, batchName, factorsList)
            if (!isTRUE(prep$success)) return(prep)

            lims <- private$.resolveAttrSpecLimits(attrDef, prep$dat)
            if (!isTRUE(lims$success)) return(lims)
            dat <- lims$dat

            mod <- if (prep$isMultifactor) {
                private$.fitMultifactorModels(dat, modelChoice, alphaPool, alphaFactor)
            } else {
                private$.fitStandardModels(dat, prep$k, modelChoice, alphaPool)
            }

            shelfResults <- if (prep$isMultifactor) {
                private$.computeMultifactorShelfLife(
                    dat = dat, selectedModelCode = mod$selectedModelCode,
                    fit_full = mod$fit_full, fit_cs = mod$fit_cs, fit_cl = mod$fit_cl,
                    mse_full = mod$mse_full, df_full = mod$df_full,
                    specType = lims$specType, lsl_trans = lims$lsl_trans, usl_trans = lims$usl_trans,
                    confLevel = confLevel, trans = lims$trans,
                    adoptedModelName = mod$adoptedModelName, studyDuration = studyDuration,
                    accelCondition = accelCondition
                )
            } else {
                private$.computeShelfLife(
                    dat = dat, batchLevels = prep$batchLevels, selectedModelCode = mod$selectedModelCode,
                    fit_full = mod$fit_full, fit_cs = mod$fit_cs, fit_cl = mod$fit_cl,
                    mse_full = mod$mse_full, df_full = mod$df_full,
                    specType = lims$specType, lsl_trans = lims$lsl_trans, usl_trans = lims$usl_trans,
                    confLevel = confLevel, trans = lims$trans
                )
            }

            list(
                attrDef = attrDef, dat = dat, batchLevels = prep$batchLevels, k = prep$k,
                selectedModelCode = mod$selectedModelCode, adoptedModelName = mod$adoptedModelName,
                fit_full = mod$fit_full, fit_cs = mod$fit_cs, fit_cl = mod$fit_cl, chosenFit = mod$chosenFit,
                rss_full = mod$rss_full, df_full = mod$df_full, mse_full = mod$mse_full,
                rss_cs = mod$rss_cs, df_cs = mod$df_cs, mse_cs = mod$mse_cs,
                rss_cl = mod$rss_cl, df_cl = mod$df_cl, mse_cl = mod$mse_cl,
                df_slopes = mod$df_slopes, ss_slopes = mod$ss_slopes, ms_slopes = mod$ms_slopes,
                f_slopes = mod$f_slopes, p_slopes = mod$p_slopes,
                df_ints = mod$df_ints, ss_ints = mod$ss_ints, ms_ints = mod$ms_ints,
                f_ints = mod$f_ints, p_ints = mod$p_ints,
                shelfResults = shelfResults,
                specType = lims$specType, lsl_val = lims$lsl_val, usl_val = lims$usl_val,
                lsl_trans = lims$lsl_trans, usl_trans = lims$usl_trans, trans = lims$trans,
                isMultifactor = prep$isMultifactor, multifactorPool = mod$multifactorPool,
                success = TRUE
            )
        },

        .populatePoolTable = function(
            k, df_slopes, ss_slopes, ms_slopes, f_slopes, p_slopes,
            df_ints, ss_ints, ms_ints, f_ints, p_ints,
            df_full, rss_full, mse_full, alphaPool, selectedModelCode,
            mse_cs = NA_real_,
            isMultifactor = FALSE,
            multifactorPool = NULL,
            alphaFactor = 0.05
        ) {
            table <- self$results$poolTable
            table$deleteRows()

            if (isMultifactor && !is.null(multifactorPool)) {
                mp <- multifactorPool
                # Step 1: Cohort Slopes
                s1_f <- if (is.nan(mp$step1$f) || is.infinite(mp$step1$f)) NA_real_ else mp$step1$f
                s1_p <- if (is.nan(mp$step1$p)) NA_real_ else mp$step1$p
                s1_untested <- is.na(s1_p)
                s1_diff <- !s1_untested && s1_p <= alphaPool
                table$addRow(rowKey = "step1", values = list(
                    step = mp$step1$name,
                    df = mp$step1$df,
                    ss = mp$step1$ss,
                    ms = mp$step1$ms,
                    f = s1_f,
                    p = s1_p,
                    decision = if (s1_untested) {
                        .("Cannot evaluate slopes")
                    } else if (s1_diff) {
                        jmvcore::format(.("Cohort slopes differ (p <= {alpha}) -> Adopt Model 1"), alpha = alphaPool)
                    } else {
                        jmvcore::format(.("Equal cohort slopes (p > {alpha}) -> Proceed to Step 2"), alpha = alphaPool)
                    }
                ))

                # Step 2: Factor Slopes
                s2_f <- if (is.nan(mp$step2$f) || is.infinite(mp$step2$f)) NA_real_ else mp$step2$f
                s2_p <- if (is.nan(mp$step2$p)) NA_real_ else mp$step2$p
                step2_tested <- !s1_untested && !s1_diff
                s2_untested <- !step2_tested || is.na(s2_p)
                s2_diff <- step2_tested && !is.na(s2_p) && s2_p <= alphaFactor
                table$addRow(rowKey = "step2", values = list(
                    step = mp$step2$name,
                    df = if (!step2_tested) NA_integer_ else mp$step2$df,
                    ss = if (!step2_tested) NA_real_ else mp$step2$ss,
                    ms = if (!step2_tested) NA_real_ else mp$step2$ms,
                    f = if (!step2_tested) NA_real_ else s2_f,
                    p = if (!step2_tested) NA_real_ else s2_p,
                    decision = if (s1_untested) {
                        .("Not tested (Step 1 could not be evaluated)")
                    } else if (s1_diff) {
                        .("Not tested (cohort slopes differ)")
                    } else if (is.na(s2_p)) {
                        .("Not tested")
                    } else if (s2_diff) {
                        jmvcore::format(.("Factor slopes differ (p <= {alpha}) -> Adopt Model 1"), alpha = alphaFactor)
                    } else {
                        jmvcore::format(.("Equal factor slopes (p > {alpha}) -> Proceed to Step 3"), alpha = alphaFactor)
                    }
                ))

                # Step 3: Batch Intercepts
                s3_f <- if (is.nan(mp$step3$f) || is.infinite(mp$step3$f)) NA_real_ else mp$step3$f
                s3_p <- if (is.nan(mp$step3$p)) NA_real_ else mp$step3$p
                step3_tested <- step2_tested && !is.na(s2_p) && !s2_diff
                s3_diff <- step3_tested && !is.na(s3_p) && s3_p <= alphaPool
                table$addRow(rowKey = "step3", values = list(
                    step = mp$step3$name,
                    df = if (!step3_tested) NA_integer_ else mp$step3$df,
                    ss = if (!step3_tested) NA_real_ else mp$step3$ss,
                    ms = if (!step3_tested) NA_real_ else mp$step3$ms,
                    f = if (!step3_tested) NA_real_ else s3_f,
                    p = if (!step3_tested) NA_real_ else s3_p,
                    decision = if (s1_untested) {
                        .("Not tested (Step 1 could not be evaluated)")
                    } else if (s1_diff || s2_diff) {
                        .("Not tested (slopes are unequal)")
                    } else if (!step3_tested || is.na(s3_p)) {
                        .("Not tested")
                    } else if (s3_diff) {
                        jmvcore::format(.("Batch intercepts differ (p <= {alpha}) -> Adopt Model 2"), alpha = alphaPool)
                    } else {
                        jmvcore::format(.("Equal batch intercepts (p > {alpha}) -> Proceed to Step 4"), alpha = alphaPool)
                    }
                ))

                # Step 4: Factor Intercepts
                s4_f <- if (is.nan(mp$step4$f) || is.infinite(mp$step4$f)) NA_real_ else mp$step4$f
                s4_p <- if (is.nan(mp$step4$p)) NA_real_ else mp$step4$p
                step4_tested <- step3_tested && !is.na(s3_p) && !s3_diff
                table$addRow(rowKey = "step4", values = list(
                    step = mp$step4$name,
                    df = if (!step4_tested) NA_integer_ else mp$step4$df,
                    ss = if (!step4_tested) NA_real_ else mp$step4$ss,
                    ms = if (!step4_tested) NA_real_ else mp$step4$ms,
                    f = if (!step4_tested) NA_real_ else s4_f,
                    p = if (!step4_tested) NA_real_ else s4_p,
                    decision = if (s1_untested) {
                        .("Not tested (Step 1 could not be evaluated)")
                    } else if (!step3_tested || s3_diff) {
                        .("Not tested (model already selected)")
                    } else if (is.na(s4_p)) {
                        .("Not tested")
                    } else if (s4_p <= alphaFactor) {
                        jmvcore::format(.("Factor intercepts differ (p <= {alpha}) -> Adopt Model 2"), alpha = alphaFactor)
                    } else {
                        jmvcore::format(.("Equal factor intercepts (p > {alpha}) -> Adopt Model 3"), alpha = alphaFactor)
                    }
                ))

                # Residual Error
                table$addRow(rowKey = "resid", values = list(
                    step = mp$resid$name,
                    df = mp$resid$df,
                    ss = mp$resid$ss,
                    ms = mp$resid$ms,
                    f = NA_real_,
                    p = NA_real_,
                    decision = .("Pooled residual variance across cohorts")
                ))

                table$setNote(
                    "multifactor_ancova_note",
                    jmvcore::format(
                        .("Multifactor ANCOVA poolability tests evaluate whether stability batches and packaging/strength factor levels can share common slopes and intercepts according to ICH Q1E Section B.3.2.2.1 (alpha = {alphaPool} for batch terms, alpha = {alphaFactor} for factor terms)."),
                        alphaPool = alphaPool,
                        alphaFactor = alphaFactor
                    )
                )
            } else {
                table$setNote("multifactor_ancova_note", NULL)
                f_slopes_val <- if (is.nan(f_slopes) || is.infinite(f_slopes)) NA_real_ else f_slopes
                p_slopes_val <- if (is.nan(p_slopes)) NA_real_ else p_slopes
                f_ints_val   <- if (is.nan(f_ints) || is.infinite(f_ints)) NA_real_ else f_ints
                p_ints_val   <- if (is.nan(p_ints)) NA_real_ else p_ints

                table$addRow(rowKey = "step1", values = list(
                    step = .("Step 1: Slopes (Batch * Time)"),
                    df = if (k < 2) NA_integer_ else df_slopes,
                    ss = if (k < 2) NA_real_ else ss_slopes,
                    ms = if (k < 2) NA_real_ else ms_slopes,
                    f = if (k < 2) NA_real_ else f_slopes_val,
                    p = if (k < 2) NA_real_ else p_slopes_val,
                    decision = if (k < 2) {
                        .("Single batch – poolability test not applicable")
                    } else if (is.na(p_slopes_val)) {
                        if (!is.na(mse_full) && mse_full == 0) .("Zero residual variance (perfect fit)") else .("Insufficient degrees of freedom for slopes test")
                    } else if (p_slopes_val <= alphaPool) {
                        jmvcore::format(.("Slopes differ (p <= {alpha}) -> Adopt Model 1"), alpha = alphaPool)
                    } else {
                        jmvcore::format(.("Equal slopes (p > {alpha}) -> Proceed to Step 2"), alpha = alphaPool)
                    }
                ))

                table$addRow(rowKey = "step2", values = list(
                    step = .("Step 2: Intercepts (Batch)"),
                    df = if (k < 2 || is.na(p_slopes_val) || (!is.na(p_slopes_val) && p_slopes_val <= alphaPool)) NA_integer_ else df_ints,
                    ss = if (k < 2 || is.na(p_slopes_val) || (!is.na(p_slopes_val) && p_slopes_val <= alphaPool)) NA_real_ else ss_ints,
                    ms = if (k < 2 || is.na(p_slopes_val) || (!is.na(p_slopes_val) && p_slopes_val <= alphaPool)) NA_real_ else ms_ints,
                    f = if (k < 2 || is.na(p_slopes_val) || (!is.na(p_slopes_val) && p_slopes_val <= alphaPool)) NA_real_ else f_ints_val,
                    p = if (k < 2 || is.na(p_slopes_val) || (!is.na(p_slopes_val) && p_slopes_val <= alphaPool)) NA_real_ else p_ints_val,
                    decision = if (k < 2) {
                        .("Single batch – poolability test not applicable")
                    } else if (is.na(p_slopes_val)) {
                        .("Not tested (slopes poolability test could not be evaluated)")
                    } else if (!is.na(p_slopes_val) && p_slopes_val <= alphaPool) {
                        .("Not tested (slopes are unequal)")
                    } else if (is.na(p_ints_val)) {
                        if (!is.na(mse_cs) && mse_cs == 0) .("Zero residual variance (perfect fit)") else .("Insufficient degrees of freedom for intercepts test")
                    } else if (p_ints_val <= alphaPool) {
                        jmvcore::format(.("Intercepts differ (p <= {alpha}) -> Adopt Model 2"), alpha = alphaPool)
                    } else {
                        jmvcore::format(.("Equal intercepts (p > {alpha}) -> Adopt Model 3"), alpha = alphaPool)
                    }
                ))

                table$addRow(rowKey = "resid", values = list(
                    step = .("Residual Error (Full Model)"),
                    df = df_full,
                    ss = rss_full,
                    ms = mse_full,
                    f = NA_real_,
                    p = NA_real_,
                    decision = .("Pooled residual variance across batches")
                ))
            }

            # Dynamic adopted model note (single-factor and multifactor)
            model_summary <- if (k < 2 && !isMultifactor) {
                .("<b>Adopted Structure</b>: Single batch linear regression. No poolability testing.")
            } else if (selectedModelCode == 1) {
                .("<b>Adopted Structure</b>: Model 1 (Separate slopes and separate intercepts). Batches degrade at different rates.")
            } else if (selectedModelCode == 2) {
                .("<b>Adopted Structure</b>: Model 2 (Common slope, separate intercepts). Batches degrade at a parallel rate but start at different initial levels.")
            } else {
                .("<b>Adopted Structure</b>: Model 3 (Common slope, common intercept). All batches are fully pooled into a single regression line.")
            }
            table$setNote("adopted_model", model_summary)
        },

        .calcBound = function(
            batch_i, t_eval, modelCode, dat, batchLevels,
            fit_cs, fit_cl, mse_full, df_full, specType, confLevel,
            batchStats = NULL
        ) {
            if (modelCode == 1) {
                b_stat <- if (!is.null(batchStats)) batchStats[[batch_i]] else NULL
                if (is.null(b_stat)) {
                    sub_d <- if ("Cohort" %in% names(dat) && batch_i %in% dat$Cohort) {
                        dat[dat$Cohort == batch_i, , drop = FALSE]
                    } else {
                        dat[dat$Batch == batch_i, , drop = FALSE]
                    }
                    n_i <- nrow(sub_d)
                    t_bar_i <- mean(sub_d$Time)
                    S_tt_i <- sum((sub_d$Time - t_bar_i)^2)
                    coef_i <- if (n_i >= 2 && S_tt_i > 0) {
                        stats::coef(stats::lm(Y_trans ~ Time, data = sub_d))
                    } else {
                        c(`(Intercept)` = mean(sub_d$Y_trans), Time = NA_real_)
                    }
                    b_stat <- list(n = n_i, t_bar = t_bar_i, S_tt = S_tt_i, coef = coef_i)
                }
                if (is.na(mse_full) || mse_full <= 0 || df_full <= 0 || b_stat$S_tt <= 0 || is.na(b_stat$coef[2])) {
                    y_hat <- rep(b_stat$coef[1], length(t_eval))
                    se_pred <- rep(NA_real_, length(t_eval))
                } else {
                    y_hat <- b_stat$coef[1] + b_stat$coef[2] * t_eval
                    se_pred <- sqrt(mse_full * (1 / b_stat$n + (t_eval - b_stat$t_bar)^2 / b_stat$S_tt))
                }
                df_val <- df_full
            } else if (modelCode == 2) {
                if ("Cohort" %in% names(stats::model.frame(fit_cs))) {
                    cohort_levels <- levels(dat$Cohort)
                    if (batch_i %in% cohort_levels) {
                        nd <- data.frame(Cohort = factor(batch_i, levels = cohort_levels), Time = t_eval)
                        pred_res <- stats::predict(fit_cs, newdata = nd, se.fit = TRUE)
                    } else {
                        match_cohorts <- cohort_levels[startsWith(cohort_levels, paste0(batch_i, " @ "))]
                        if (length(match_cohorts) == 0) match_cohorts <- cohort_levels[1]
                        preds_list <- lapply(match_cohorts, function(c_name) {
                            nd <- data.frame(Cohort = factor(c_name, levels = cohort_levels), Time = t_eval)
                            stats::predict(fit_cs, newdata = nd, se.fit = TRUE)
                        })
                        pred_res <- preds_list[[1]]
                        if (length(preds_list) > 1) {
                            for (p_idx in 2:length(preds_list)) {
                                if (specType %in% c("lower", "both")) {
                                    if (mean(preds_list[[p_idx]]$fit) < mean(pred_res$fit)) pred_res <- preds_list[[p_idx]]
                                } else {
                                    if (mean(preds_list[[p_idx]]$fit) > mean(pred_res$fit)) pred_res <- preds_list[[p_idx]]
                                }
                            }
                        }
                    }
                    y_hat <- pred_res$fit
                    se_pred <- pred_res$se.fit
                    df_val <- stats::df.residual(fit_cs)
                } else {
                    new_df <- data.frame(Batch = factor(batch_i, levels = batchLevels), Time = t_eval)
                    pred_res <- stats::predict(fit_cs, newdata = new_df, se.fit = TRUE)
                    y_hat <- pred_res$fit
                    se_pred <- pred_res$se.fit
                    df_val <- stats::df.residual(fit_cs)
                }
            } else {
                new_df <- data.frame(Time = t_eval)
                pred_res <- stats::predict(fit_cl, newdata = new_df, se.fit = TRUE)
                y_hat <- pred_res$fit
                se_pred <- pred_res$se.fit
                df_val <- stats::df.residual(fit_cl)
            }

            alpha <- 1 - confLevel
            is_two_sided <- (specType == "both")
            t_crit <- if (df_val > 0) {
                if (is_two_sided) stats::qt(1 - alpha / 2, df = df_val) else stats::qt(1 - alpha, df = df_val)
            } else {
                if (is_two_sided) stats::qnorm(1 - alpha / 2) else stats::qnorm(1 - alpha)
            }

            return(list(
                fit = y_hat,
                se.fit = se_pred,
                lower = y_hat - t_crit * se_pred,
                upper = y_hat + t_crit * se_pred,
                df = df_val
            ))
        },

        .getRegTableStubs = function(proposedShelfLife = 0) {
            stubs <- list(
                list(param = .("Intended Storage Condition"), source = .("User Protocol Input")),
                list(param = .("Long-term Study Duration (Y)"), source = .("Study Data Coverage")),
                list(param = .("Accelerated Testing Outcome"), source = .("User Protocol Input")),
                list(param = .("Intermediate Testing Outcome"), source = .("User Protocol Input")),
                list(param = .("Relevant Supporting Data"), source = .("User Declaration")),
                list(param = .("Long-term Data Variability"), source = .("User Assessment")),
                list(param = .("Selected Decision Tree Branch"), source = .("ICH Q1E Logic Engine")),
                list(param = .("Extrapolation Ceiling"), source = .("Regulatory Ceiling")),
                list(param = .("Governing Statistical Shelf Life"), source = .("ANCOVA Regression Fit")),
                list(param = .("ICH Q1E Permitted Shelf Life"), source = .("Regulatory Verdict"))
            )
            if (!is.null(proposedShelfLife) && !is.na(proposedShelfLife) && proposedShelfLife > 0) {
                stubs[[length(stubs) + 1]] <- list(param = .("Proposed / Target Shelf Life"), source = .("User Target Specification"))
            }
            stubs
        },

        .evaluateDecisionTree = function(
            t_dur, storageCond, accelResult, intermedResult,
            supportingData, littleChange, proposedShelfLife,
            accelConditionLegacy = "none", overallStatShelf = NA_real_
        ) {
            # Normalize inputs
            if (is.null(storageCond) || is.na(storageCond)) storageCond <- "room"
            if (is.null(accelResult) || is.na(accelResult)) accelResult <- "no_change"
            if (is.null(intermedResult) || is.na(intermedResult)) intermedResult <- "not_applicable"
            if (is.null(supportingData) || is.na(supportingData)) supportingData <- FALSE
            if (is.null(littleChange) || is.na(littleChange)) littleChange <- FALSE
            if (is.null(proposedShelfLife) || is.na(proposedShelfLife)) proposedShelfLife <- 0

            # Legacy accelCondition fallback only if accelResult was not configured (not_tested)
            if (accelResult == "not_tested" && !is.null(accelConditionLegacy) && accelConditionLegacy != "none") {
                if (accelConditionLegacy == "no_change") {
                    accelResult <- "no_change"
                } else if (accelConditionLegacy == "intermediate_ok") {
                    accelResult <- "change_observed"
                    intermedResult <- "no_change"
                } else if (accelConditionLegacy == "change_observed") {
                    accelResult <- "change_observed"
                    intermedResult <- "change_observed"
                }
            }

            extrapCap <- t_dur
            potentialCapWithSupport <- NA_real_
            supportSectionRef <- NULL
            branchTitle <- ""
            guidelineRef <- "ICH Q1E Appendix A"
            capFormula <- "Y"
            storageDisplay <- .("Room Temperature (25°C / 60% RH or 30°C / 65% RH)")
            accelDisplay <- .("No significant change at accelerated condition (6 mo)")
            intermedDisplay <- .("Not performed / Not applicable")

            if (storageCond == "room") {
                storageDisplay <- .("Room Temperature (25°C / 60% RH or 30°C / 65% RH)")
                if (accelResult == "no_change") {
                    accelDisplay <- .("No significant change at accelerated condition (6 mo)")
                    if (littleChange) {
                        extrapCap <- min(2 * t_dur, t_dur + 12)
                        capFormula <- "min(2Y, Y + 12 mo)"
                        branchTitle <- .("Room Temp: Little or no change / variability (ICH Q1E Section 2.4.1.1)")
                        guidelineRef <- "ICH Q1E Appendix A.1, Section 2.4.1.1"
                    } else if (supportingData) {
                        extrapCap <- min(2 * t_dur, t_dur + 12)
                        capFormula <- "min(2Y, Y + 12 mo)"
                        branchTitle <- .("Room Temp: No significant change at accelerated condition (ICH Q1E App. A.1)")
                        guidelineRef <- "ICH Q1E Appendix A.1, Section 2.4.1.2"
                    } else {
                        extrapCap <- t_dur
                        potentialCapWithSupport <- min(2 * t_dur, t_dur + 12)
                        supportSectionRef <- "ICH Q1E Section 2.4.1.2"
                        capFormula <- "Y (no extrapolation without supporting data)"
                        branchTitle <- .("Room Temp: No accel change, without supporting data (ICH Q1E App. A.1)")
                        guidelineRef <- "ICH Q1E Appendix A.1, Section 2.4.1.2"
                    }
                } else if (accelResult %in% c("change_observed", "change_refrig_early")) {
                    accelDisplay <- if (accelResult == "change_refrig_early") {
                        .("Significant change within first 3 months (evaluated as accelerated change)")
                    } else {
                        .("Significant change observed within 6 months")
                    }
                    if (intermedResult == "no_change") {
                        intermedDisplay <- .("No significant change at intermediate condition")
                        if (supportingData) {
                            extrapCap <- min(1.5 * t_dur, t_dur + 6)
                            capFormula <- "min(1.5Y, Y + 6 mo)"
                            branchTitle <- .("Room Temp: Accelerated change, intermediate confirmed stable (ICH Q1E App. A.1)")
                            guidelineRef <- "ICH Q1E Appendix A.1, Section 2.4.2.1"
                        } else {
                            extrapCap <- t_dur
                            potentialCapWithSupport <- min(1.5 * t_dur, t_dur + 6)
                            supportSectionRef <- "ICH Q1E Section 2.4.2.1"
                            capFormula <- "Y (no extrapolation without supporting data)"
                            branchTitle <- .("Room Temp: Intermediate stable, no supporting data (ICH Q1E App. A.1)")
                            guidelineRef <- "ICH Q1E Appendix A.1, Section 2.4.2.1"
                        }
                    } else if (intermedResult == "change_observed") {
                        intermedDisplay <- .("Significant change observed at intermediate condition")
                        extrapCap <- t_dur
                        capFormula <- "Y (no extrapolation)"
                        branchTitle <- .("Room Temp: Significant change at accelerated and intermediate conditions")
                        guidelineRef <- "ICH Q1E Section 2.4.2.2"
                    } else {
                        intermedDisplay <- .("Not performed / Study missing")
                        extrapCap <- t_dur
                        capFormula <- "Y (no extrapolation without intermediate data)"
                        branchTitle <- .("Room Temp: Accelerated change, intermediate study missing (ICH Q1E Section 2.4.2.1)")
                        guidelineRef <- "ICH Q1E Section 2.4.2.1"
                    }
                } else {
                    accelDisplay <- .("Accelerated study not conducted / Unknown")
                    extrapCap <- t_dur
                    capFormula <- "Y (no extrapolation without accelerated data)"
                    branchTitle <- .("Room Temp: Accelerated testing not evaluated (ICH Q1E Section 2.4.1)")
                    guidelineRef <- "ICH Q1E Section 2.4.1"
                }
            } else if (storageCond == "refrigerated") {
                storageDisplay <- .("Refrigerated (5°C ± 3°C)")
                if (accelResult == "no_change") {
                    accelDisplay <- .("No significant change at 25°C / 60% RH (6 mo)")
                    if (littleChange || supportingData) {
                        extrapCap <- min(1.5 * t_dur, t_dur + 6)
                        capFormula <- "min(1.5Y, Y + 6 mo)"
                        branchTitle <- if (littleChange) .("Refrigerated: Little or no change / variability (ICH Q1E Section 2.5.1.1)") else .("Refrigerated: No significant change at 25°C / 60% RH (ICH Q1E App. A.2)")
                        guidelineRef <- "ICH Q1E Appendix A.2, Section 2.5.1.1"
                    } else {
                        extrapCap <- t_dur
                        potentialCapWithSupport <- min(1.5 * t_dur, t_dur + 6)
                        supportSectionRef <- "ICH Q1E Section 2.5.1.1"
                        capFormula <- "Y (no extrapolation without supporting data)"
                        branchTitle <- .("Refrigerated: No accel change, without supporting data (ICH Q1E App. A.2)")
                        guidelineRef <- "ICH Q1E Appendix A.2, Section 2.5.1.1"
                    }
                } else if (accelResult == "change_observed") {
                    accelDisplay <- .("Significant change between 3 and 6 months at 25°C")
                    extrapCap <- t_dur
                    capFormula <- "Y (no extrapolation permitted)"
                    branchTitle <- .("Refrigerated: Significant change between 3 and 6 months (ICH Q1E App. A.2)")
                    guidelineRef <- "ICH Q1E Appendix A.2, Section 2.5.1.2"
                } else if (accelResult == "change_refrig_early") {
                    accelDisplay <- .("Significant change within first 3 months at 25°C")
                    extrapCap <- t_dur
                    capFormula <- "Y (no extrapolation permitted)"
                    branchTitle <- .("Refrigerated: Significant change within first 3 months at 25°C (ICH Q1E App. A.2)")
                    guidelineRef <- "ICH Q1E Appendix A.2, Section 2.5.1.2"
                } else {
                    accelDisplay <- .("Accelerated study not conducted / Unknown")
                    extrapCap <- t_dur
                    capFormula <- "Y (no extrapolation)"
                    branchTitle <- .("Refrigerated: Accelerated data unavailable")
                    guidelineRef <- "ICH Q1E Section 2.5.1"
                }
            } else {
                storageDisplay <- .("Frozen (-20°C ± 5°C)")
                accelDisplay <- .("Elevated temperature testing (ICH Q1E Section 2.5.2)")
                extrapCap <- t_dur
                capFormula <- "Y (no extrapolation permitted)"
                branchTitle <- .("Frozen: Limited to long-term data duration (ICH Q1E Section 2.5.2)")
                guidelineRef <- "ICH Q1E Section 2.5.2"
            }

            # Proposed shelf life verdict
            proposedVerdict <- ""
            proposedSupported <- FALSE
            if (proposedShelfLife > 0) {
                if (is.na(overallStatShelf)) {
                    proposedVerdict <- .("Undetermined (statistical evaluation not completed)")
                } else if (is.infinite(overallStatShelf) || overallStatShelf >= proposedShelfLife) {
                    if (proposedShelfLife <= extrapCap) {
                        proposedSupported <- TRUE
                        proposedVerdict <- jmvcore::format(
                            .("Fully Supported: Conforms to {prop} months within regulatory ceiling ({cap} months)"),
                            prop = private$.formatNum(proposedShelfLife, 1),
                            cap = private$.formatNum(extrapCap, 1)
                        )
                    } else if (!is.na(potentialCapWithSupport) && proposedShelfLife <= potentialCapWithSupport) {
                        proposedVerdict <- jmvcore::format(
                            .("Not Supported: Supporting data required for extrapolation beyond {dur} months ({section})"),
                            dur = private$.formatNum(t_dur, 1),
                            section = supportSectionRef
                        )
                    } else {
                        proposedVerdict <- jmvcore::format(
                            .("Not Supported: Proposed shelf life ({prop} months) exceeds regulatory ceiling ({cap} months)"),
                            prop = private$.formatNum(proposedShelfLife, 1),
                            cap = private$.formatNum(extrapCap, 1)
                        )
                    }
                } else {
                    proposedVerdict <- jmvcore::format(
                        .("Not Supported: Limiting statistical estimate ({stat} months) is less than proposed ({prop} months)"),
                        stat = private$.formatNum(overallStatShelf, 1),
                        prop = private$.formatNum(proposedShelfLife, 1)
                    )
                }
            }

            # Return complete decision tree structure
            return(list(
                t_dur = t_dur,
                storageCond = storageCond,
                storageCondDisplay = storageDisplay,
                accelResult = accelResult,
                accelDisplay = accelDisplay,
                intermedResult = intermedResult,
                intermedDisplay = intermedDisplay,
                supportingData = supportingData,
                littleChange = littleChange,
                proposedShelfLife = proposedShelfLife,
                extrapCap = extrapCap,
                capFormula = capFormula,
                branchTitle = branchTitle,
                guidelineRef = guidelineRef,
                proposedVerdict = proposedVerdict,
                proposedSupported = proposedSupported,
                statShelf = overallStatShelf,
                ichShelf = if (is.na(overallStatShelf)) NA_real_ else if (is.infinite(overallStatShelf)) extrapCap else min(overallStatShelf, extrapCap)
            ))
        },

        .populateRegTable = function(shelfRes, attrName = NULL, t_dur = NULL) {
            table <- self$results$regTable

            dt <- shelfRes$decisionTree
            if (is.null(dt)) {
                table$deleteRows()
                return()
            }

            storage_gl <- if (identical(dt$storageCond, "refrigerated")) {
                "ICH Q1A (R2) / ICH Q1E Section 2.5.1"
            } else if (identical(dt$storageCond, "frozen")) {
                "ICH Q1A (R2) / ICH Q1E Section 2.5.2"
            } else {
                "ICH Q1A (R2) / ICH Q1E Section 2.4"
            }
            accel_gl <- if (!is.null(dt$guidelineRef) && nzchar(dt$guidelineRef)) dt$guidelineRef else "ICH Q1E Appendix A"
            intermed_gl <- if (identical(dt$storageCond, "refrigerated")) {
                "ICH Q1E Section 2.5.1 (N/A for refrigerated storage)"
            } else if (identical(dt$storageCond, "frozen")) {
                "ICH Q1E Section 2.5.2 (N/A for frozen storage)"
            } else if (dt$accelResult %in% c("change_observed", "change_refrig_early")) {
                if (identical(dt$intermedResult, "change_observed")) "ICH Q1E Section 2.4.2.2" else "ICH Q1E Section 2.4.2.1"
            } else {
                "ICH Q1E Section 2.4.1 (N/A unless accelerated change occurs)"
            }
            support_gl <- if (identical(dt$storageCond, "frozen")) {
                "ICH Q1E Section 2.5.2"
            } else if (identical(dt$storageCond, "refrigerated")) {
                if (identical(dt$accelResult, "no_change")) "ICH Q1E Section 2.5.1.1" else "ICH Q1E Section 2.5.1.2"
            } else if (identical(dt$accelResult, "no_change")) {
                "ICH Q1E Section 2.4.1.2"
            } else if (dt$accelResult %in% c("change_observed", "change_refrig_early")) {
                "ICH Q1E Section 2.4.2.1"
            } else {
                "ICH Q1E Section 2.4.1"
            }
            variability_gl <- if (identical(dt$storageCond, "frozen")) {
                "ICH Q1E Section 2.5.2"
            } else if (identical(dt$storageCond, "refrigerated")) {
                "ICH Q1E Section 2.5.1.1 / Appendix A.2"
            } else {
                "ICH Q1E Section 2.4.1.1 / Appendix A.1"
            }

            rows_data <- list(
                list(
                    param = .("Intended Storage Condition"),
                    source = .("User Protocol Input"),
                    value = dt$storageCondDisplay,
                    guideline = storage_gl
                ),
                list(
                    param = .("Long-term Study Duration (Y)"),
                    source = .("Study Data Coverage"),
                    value = jmvcore::format(.("{val} months"), val = private$.formatNum(dt$t_dur, 1)),
                    guideline = .("Baseline observation duration Y")
                ),
                list(
                    param = .("Accelerated Testing Outcome"),
                    source = .("User Protocol Input"),
                    value = dt$accelDisplay,
                    guideline = accel_gl
                ),
                list(
                    param = .("Intermediate Testing Outcome"),
                    source = .("User Protocol Input"),
                    value = dt$intermedDisplay,
                    guideline = intermed_gl
                ),
                list(
                    param = .("Relevant Supporting Data"),
                    source = .("User Declaration"),
                    value = if (isTRUE(dt$supportingData)) .("Available (pilot batches / packaging)") else .("Not available / unverified"),
                    guideline = support_gl
                ),
                list(
                    param = .("Long-term Data Variability"),
                    source = .("User Assessment"),
                    value = if (isTRUE(dt$littleChange)) .("Little or no change / low variability") else .("Change and variability observed over time"),
                    guideline = variability_gl
                ),
                list(
                    param = .("Selected Decision Tree Branch"),
                    source = .("ICH Q1E Logic Engine"),
                    value = dt$branchTitle,
                    guideline = dt$guidelineRef
                ),
                list(
                    param = .("Extrapolation Ceiling"),
                    source = .("Regulatory Ceiling"),
                    value = jmvcore::format(.("{val} months ({rule})"), val = private$.formatNum(dt$extrapCap, 1), rule = dt$capFormula),
                    guideline = .("Maximum conditional extension limit")
                ),
                list(
                    param = .("Governing Statistical Shelf Life"),
                    source = .("ANCOVA Regression Fit"),
                    value = if (is.na(dt$statShelf)) .("Undetermined") else if (is.infinite(dt$statShelf)) .("> 240 months (no degradation)") else jmvcore::format(.("{val} months"), val = private$.formatNum(dt$statShelf, 1)),
                    guideline = jmvcore::format(.("ICH Q1E Appendix B / {conf}% Confidence Bound"), conf = round(self$options$confLevel * 100))
                ),
                list(
                    param = .("ICH Q1E Permitted Shelf Life"),
                    source = .("Regulatory Verdict"),
                    value = if (is.na(dt$ichShelf)) .("Undetermined") else jmvcore::format(.("{val} months"), val = private$.formatNum(dt$ichShelf, 1)),
                    guideline = .("min(Statistical Shelf Life, Extrapolation Ceiling)")
                )
            )

            if (!is.null(dt$proposedShelfLife) && !is.na(dt$proposedShelfLife) && dt$proposedShelfLife > 0) {
                rows_data[[length(rows_data) + 1]] <- list(
                    param = .("Proposed / Target Shelf Life"),
                    source = .("User Target Specification"),
                    value = jmvcore::format(.("{val} months – {verdict}"), val = private$.formatNum(dt$proposedShelfLife, 1), verdict = dt$proposedVerdict),
                    guideline = "ICH Q1E Section B.2.1 / Section B.3.1"
                )
            }

            expected_keys <- paste0("reg_row_", seq_along(rows_data))
            cur_keys <- as.character(unlist(table$rowKeys))
            if (identical(cur_keys, expected_keys)) {
                for (idx in seq_along(rows_data)) {
                    table$setRow(rowKey = expected_keys[idx], values = rows_data[[idx]])
                }
            } else {
                table$deleteRows()
                for (idx in seq_along(rows_data)) {
                    table$addRow(rowKey = expected_keys[idx], values = rows_data[[idx]])
                }
            }
        },

        .findCrossing = function(unit_i, modelCode, calcBoundFn, specType, lsl_trans, usl_trans, max_t = 240) {
            cross_lower <- NA_real_
            cross_upper <- NA_real_

            if (specType %in% c("lower", "both")) {
                b_0   <- calcBoundFn(unit_i, 0, modelCode, "lower")
                b_far <- calcBoundFn(unit_i, max_t, modelCode, "lower")
                if (is.na(b_0) || is.na(b_far)) {
                    cross_lower <- NA_real_
                } else if (b_0 < lsl_trans) {
                    cross_lower <- 0.0 # Out of specification at time zero
                } else if (b_far <= lsl_trans) {
                    cross_lower <- tryCatch({
                        f_root_lower <- function(t) calcBoundFn(unit_i, t, modelCode, "lower") - lsl_trans
                        stats::uniroot(f_root_lower, interval = c(0, max_t), tol = 1e-4)$root
                    }, error = function(e) NA_real_)
                } else {
                    cross_lower <- Inf # No crossing within max_t months
                }
            }

            if (specType %in% c("upper", "both")) {
                b_0   <- calcBoundFn(unit_i, 0, modelCode, "upper")
                b_far <- calcBoundFn(unit_i, max_t, modelCode, "upper")
                if (is.na(b_0) || is.na(b_far)) {
                    cross_upper <- NA_real_
                } else if (b_0 > usl_trans) {
                    cross_upper <- 0.0
                } else if (b_far >= usl_trans) {
                    cross_upper <- tryCatch({
                        f_root_upper <- function(t) calcBoundFn(unit_i, t, modelCode, "upper") - usl_trans
                        stats::uniroot(f_root_upper, interval = c(0, max_t), tol = 1e-4)$root
                    }, error = function(e) NA_real_)
                } else {
                    cross_upper <- Inf
                }
            }

            if (specType == "lower") {
                cross_lower
            } else if (specType == "upper") {
                cross_upper
            } else {
                if (is.na(cross_lower) || is.na(cross_upper)) NA_real_ else min(cross_lower, cross_upper)
            }
        },

        .computeShelfLife = function(
            dat, batchLevels, selectedModelCode, fit_full, fit_cs, fit_cl,
            mse_full, df_full, specType, lsl_trans, usl_trans, confLevel, trans
        ) {
            t_max_obs <- max(dat$Time, na.rm = TRUE)

            batchStats <- list()
            for (b in batchLevels) {
                sub_d <- dat[dat$Batch == b, , drop = FALSE]
                n_i <- nrow(sub_d)
                t_bar_i <- mean(sub_d$Time)
                S_tt_i <- sum((sub_d$Time - t_bar_i)^2)
                coef_i <- if (n_i >= 2 && S_tt_i > 0) {
                    fit_b <- stats::lm(Y_trans ~ Time, data = sub_d)
                    stats::coef(fit_b)
                } else {
                    c(`(Intercept)` = mean(sub_d$Y_trans), Time = NA_real_)
                }
                batchStats[[b]] <- list(n = n_i, t_bar = t_bar_i, S_tt = S_tt_i, coef = coef_i)
            }

            calcBound = function(batch_i, t_eval, modelCode, boundType) {
                b_res <- private$.calcBound(
                    batch_i = batch_i,
                    t_eval = t_eval,
                    modelCode = modelCode,
                    dat = dat,
                    batchLevels = batchLevels,
                    fit_cs = fit_cs,
                    fit_cl = fit_cl,
                    mse_full = mse_full,
                    df_full = df_full,
                    specType = specType,
                    confLevel = confLevel,
                    batchStats = batchStats
                )
                if (boundType == "lower") {
                    return(b_res$lower)
                } else if (boundType == "upper") {
                    return(b_res$upper)
                } else {
                    return(list(
                        fit = b_res$fit,
                        se.fit = b_res$se.fit,
                        lower = b_res$lower,
                        upper = b_res$upper
                    ))
                }
            }

            max_search_t <- max(240, ceiling(t_max_obs * 2))

            # Calculate for each batch
            batchRows <- list()
            for (b in batchLevels) {
                if (selectedModelCode == 1) {
                    b_stat <- batchStats[[b]]
                    int_val <- if (trans == "log") exp(b_stat$coef[1]) else b_stat$coef[1]
                    slp_val <- b_stat$coef[2]
                } else if (selectedModelCode == 2) {
                    cf_cs <- stats::coef(fit_cs)
                    batch_term <- paste0("Batch", b)
                    offset <- if (batch_term %in% names(cf_cs)) cf_cs[[batch_term]] else 0
                    int_raw <- cf_cs[1] + offset
                    int_val <- if (trans == "log") exp(int_raw) else int_raw
                    slp_val <- cf_cs["Time"]
                } else {
                    cf_cl <- stats::coef(fit_cl)
                    int_val <- if (trans == "log") exp(cf_cl[1]) else cf_cl[1]
                    slp_val <- cf_cl["Time"]
                }

                stat_shelf <- private$.findCrossing(b, selectedModelCode, calcBound, specType, lsl_trans, usl_trans, max_t = max_search_t)
                batchRows[[b]] <- list(
                    batch = b,
                    intercept = int_val,
                    slope = slp_val,
                    statShelf = stat_shelf
                )
            }

            # Long-term data duration Y
            studyDur <- self$options$studyDuration
            t_dur <- if (!is.null(studyDur) && !is.na(studyDur) && studyDur > 0) min(studyDur, t_max_obs) else t_max_obs

            # Identify limiting batch and overall shelf life
            all_stat_shelves <- sapply(batchRows, function(x) x$statShelf)
            na_batches <- names(batchRows)[is.na(all_stat_shelves)]

            if (length(na_batches) > 0 || length(all_stat_shelves) == 0) {
                overall_stat_shelf <- NA_real_
                limiting_batch_name <- NA_character_
            } else if (selectedModelCode == 3) {
                overall_stat_shelf <- min(all_stat_shelves)
                limiting_batch_name <- NA_character_
            } else {
                overall_stat_shelf <- min(all_stat_shelves)
                min_batch_idx <- which(all_stat_shelves == overall_stat_shelf)
                limiting_batch_name <- names(batchRows)[min_batch_idx[1]]
            }

            # Evaluate full ICH Q1E Appendix A Decision Tree
            dtRes <- private$.evaluateDecisionTree(
                t_dur = t_dur,
                storageCond = self$options$storageCond,
                accelResult = self$options$accelResult,
                intermedResult = self$options$intermedResult,
                supportingData = self$options$supportingData,
                littleChange = self$options$littleChange,
                proposedShelfLife = self$options$proposedShelfLife,
                accelConditionLegacy = self$options$accelCondition,
                overallStatShelf = overall_stat_shelf
            )
            extrapCap <- dtRes$extrapCap
            overall_ich_shelf <- dtRes$ichShelf

            for (b in names(batchRows)) {
                s_stat <- batchRows[[b]]$statShelf
                batchRows[[b]]$ichShelf <- if (is.na(s_stat)) NA_real_ else min(s_stat, extrapCap)
            }

            return(list(
                batchRows = batchRows,
                selectedModelCode = selectedModelCode,
                overallStatShelf = overall_stat_shelf,
                overallIchShelf = overall_ich_shelf,
                limitingBatch = limiting_batch_name,
                naBatches = na_batches,
                extrapCap = extrapCap,
                extrapActive = isTRUE(!is.na(overall_stat_shelf) && overall_stat_shelf > extrapCap),
                t_dur = t_dur,
                decisionTree = dtRes
            ))
        },

        .populateShelfTable = function(shelfRes, adoptedModelName, dat, selectedModelCode = NULL, trans = "none") {
            table <- self$results$shelfTable
            table$deleteRows()
            bRows <- shelfRes$batchRows
            limitingBatch <- shelfRes$limitingBatch
            extrapCap <- shelfRes$extrapCap
            if (is.null(selectedModelCode))
                selectedModelCode <- shelfRes$selectedModelCode

            for (b in names(bRows)) {
                item <- bRows[[b]]
                s_stat <- item$statShelf

                if (is.na(s_stat)) {
                    stat_display <- NA_real_
                    ich_display  <- NA_real_
                    lim_text     <- .("Undetermined")
                    table$setNote(
                        paste0("na_batch_", b),
                        jmvcore::format(
                            .("Shelf life for batch '{batch}' could not be evaluated."),
                            batch = b
                        )
                    )
                } else {
                    stat_display <- if (is.infinite(s_stat)) NA_real_ else s_stat
                    s_ich        <- if (is.infinite(s_stat)) extrapCap else min(s_stat, extrapCap)
                    ich_display  <- if (is.infinite(s_ich)) extrapCap else s_ich
                    is_limit     <- (!is.na(limitingBatch) && b == limitingBatch && length(bRows) > 1 && selectedModelCode != 3)
                    lim_text     <- if (length(bRows) == 1) {
                        .("Single batch")
                    } else if (selectedModelCode == 3) {
                        .("Common line")
                    } else if (is_limit) {
                        .("Limiting batch")
                    } else {
                        .("Conforming")
                    }
                }

                propShelfVal <- self$options$proposedShelfLife
                b_prop_status <- ""
                if (!is.null(propShelfVal) && !is.na(propShelfVal) && propShelfVal > 0) {
                    if (is.na(s_stat)) {
                        b_prop_status <- .("Undetermined")
                    } else if (is.infinite(s_stat) || s_stat >= propShelfVal) {
                        if (propShelfVal <= extrapCap) {
                            b_prop_status <- jmvcore::format(.("Supported (>= {val} mo)"), val = private$.formatNum(propShelfVal, 1))
                        } else {
                            b_prop_status <- jmvcore::format(.("Exceeds ceiling ({val} mo)"), val = private$.formatNum(extrapCap, 1))
                        }
                    } else {
                        b_prop_status <- jmvcore::format(.("Not supported ({stat} < {prop} mo)"), stat = private$.formatNum(s_stat, 1), prop = private$.formatNum(propShelfVal, 1))
                    }
                }

                table$addRow(rowKey = b, values = list(
                    batch = as.character(b),
                    model = adoptedModelName,
                    intercept = item$intercept,
                    slope = item$slope,
                    statShelf = stat_display,
                    ichShelf = ich_display,
                    proposedStatus = b_prop_status,
                    limiting = lim_text
                ))
                if (isTRUE(is.infinite(s_stat))) {
                    table$addSymbol(rowKey = b, col = "statShelf", symbol = "> 240")
                }
            }

            # Overall row
            ov_stat <- shelfRes$overallStatShelf
            ov_ich  <- shelfRes$overallIchShelf

            if (is.na(ov_stat)) {
                stat_disp <- NA_real_
                ich_disp  <- NA_real_
                lim_reason <- .("Undetermined")
            } else {
                stat_disp <- if (is.infinite(ov_stat)) NA_real_ else ov_stat
                ich_disp  <- if (is.infinite(ov_ich)) extrapCap else ov_ich
                lim_batch_val <- if (!is.na(limitingBatch)) as.character(limitingBatch) else ""

                lim_reason <- if (is.infinite(ov_stat) || ov_stat > extrapCap) {
                    jmvcore::format(.("Capped by ICH Q1E extrapolation limit ({cap} months)"), cap = private$.formatNum(extrapCap, 1))
                } else if (length(bRows) == 1) {
                    .("Single batch regression")
                } else if (selectedModelCode == 3) {
                    .("Common line across all batches")
                } else if (length(bRows) > 1) {
                    jmvcore::format(.("Shortest batch: {batch}"), batch = lim_batch_val)
                } else {
                    .("Statistical intersection")
                }
            }

            propShelfVal <- self$options$proposedShelfLife
            ov_prop_status <- ""
            if (!is.null(propShelfVal) && !is.na(propShelfVal) && propShelfVal > 0) {
                if (is.na(ov_stat)) {
                    ov_prop_status <- .("Undetermined")
                } else if (is.infinite(ov_stat) || ov_stat >= propShelfVal) {
                    if (propShelfVal <= extrapCap) {
                        ov_prop_status <- paste0("<b>", jmvcore::format(.("Supported ({val} mo)"), val = private$.formatNum(propShelfVal, 1)), "</b>")
                    } else {
                        ov_prop_status <- paste0("<b>", jmvcore::format(.("Exceeds ceiling ({val} mo)"), val = private$.formatNum(extrapCap, 1)), "</b>")
                    }
                } else {
                    ov_prop_status <- paste0("<b>", jmvcore::format(.("Not supported ({stat} < {prop} mo)"), stat = private$.formatNum(ov_stat, 1), prop = private$.formatNum(propShelfVal, 1)), "</b>")
                }
            }

            table$addRow(rowKey = "overall", values = list(
                batch = paste0("<b>", .("Overall / Proposed"), "</b>"),
                model = adoptedModelName,
                intercept = NA_real_,
                slope = NA_real_,
                statShelf = stat_disp,
                ichShelf = ich_disp,
                proposedStatus = ov_prop_status,
                limiting = lim_reason
            ))
            if (isTRUE(is.infinite(ov_stat))) {
                table$addSymbol(rowKey = "overall", col = "statShelf", symbol = "> 240")
            }

            # Dynamic notes for shelfTable
            propShelfVal <- self$options$proposedShelfLife
            if (!is.null(propShelfVal) && !is.na(propShelfVal) && propShelfVal > 0 && !is.null(shelfRes$decisionTree)) {
                table$setNote(
                    "proposed_eval_note",
                    jmvcore::format(.("<b>Proposed Shelf Life Assessment:</b> {verdict}"), verdict = shelfRes$decisionTree$proposedVerdict)
                )
            } else {
                table$setNote("proposed_eval_note", NULL)
            }

            if (!is.na(ov_stat) && is.finite(ov_stat) && ov_stat > extrapCap) {
                table$setNote("extrap_active", jmvcore::format(.("<b>Extrapolation Cap Active</b>: Statistical intersection ({stat} months) exceeds the allowable ICH Q1E extrapolation limit ({cap} months). Permitted shelf life is capped at {cap} months."), stat = private$.formatNum(ov_stat, 1), cap = private$.formatNum(extrapCap, 1)))
            } else if (!is.na(ov_stat) && is.infinite(ov_stat)) {
                table$setNote("extrap_active", jmvcore::format(.("<b>Extrapolation Cap Active</b>: Degradation bound does not intersect specification limits within 240 months. Permitted shelf life is governed by the allowable ICH Q1E extrapolation limit ({cap} months)."), cap = private$.formatNum(extrapCap, 1)))
            } else {
                table$setNote("extrap_active", NULL)
            }

            if (selectedModelCode != 3 && length(bRows) > 1 && !is.na(limitingBatch) && !is.na(shelfRes$batchRows[[limitingBatch]]$statShelf)) {
                b_stat <- shelfRes$batchRows[[limitingBatch]]$statShelf
                stat_str <- if (is.infinite(b_stat)) "> 240" else private$.formatNum(b_stat, 1)
                table$setNote("limiting_batch_note", jmvcore::format(.("<b>Limiting Batch</b>: Overall shelf life is determined by {batch} ({months} months), which represents the earliest intersection among all batches."), batch = limitingBatch, months = stat_str))
            } else {
                table$setNote("limiting_batch_note", NULL)
            }

            # Log scale note if applicable
            if (!is.null(trans) && trans == "log") {
                table$setNote("log_scale_note", .("Log transformation: Intercepts are back-transformed (original units); slopes represent relative change per month on log scale."))
            } else {
                table$setNote("log_scale_note", NULL)
            }

            if (!is.null(shelfRes$naBatches) && length(shelfRes$naBatches) > 0) {
                table$setNote("overall_na_batches", jmvcore::format(
                    .("<b>Overall Shelf Life Undetermined</b>: Cannot be proposed because shelf life for batch(es) {batches} could not be estimated."),
                    batches = paste0("'", shelfRes$naBatches, "'", collapse = ", ")
                ))
            } else {
                table$setNote("overall_na_batches", NULL)
            }
        },

        .buildPredGridDf = function(
            dat, batchLevels, selectedModelCode, fit_cs, fit_cl, mse_full, df_full,
            specType, confLevel, trans, t_grid
        ) {
            pred_list <- list()
            for (b in batchLevels) {
                b_res <- private$.calcBound(
                    batch_i = b, t_eval = t_grid, modelCode = selectedModelCode,
                    dat = dat, batchLevels = batchLevels, fit_cs = fit_cs, fit_cl = fit_cl,
                    mse_full = mse_full, df_full = df_full, specType = specType, confLevel = confLevel
                )
                y_mean <- b_res$fit
                b_lower <- if (specType == "upper") y_mean else b_res$lower
                b_upper <- if (specType == "lower") y_mean else b_res$upper

                if (trans == "log") {
                    y_disp <- exp(y_mean); l_disp <- exp(b_lower); u_disp <- exp(b_upper)
                } else {
                    y_disp <- y_mean; l_disp <- b_lower; u_disp <- b_upper
                }

                pred_list[[b]] <- data.frame(
                    Time = t_grid,
                    Batch = factor(b, levels = batchLevels),
                    Fit = y_disp,
                    Lower = l_disp,
                    Upper = u_disp
                )
            }
            do.call(rbind, pred_list)
        },

        .populateShelfAndStabStates = function(
            obs_df, pred_df, shelfResults, specType, lsl_val, usl_val, confLevel,
            selectedModelCode, batchLevels, timeName, depName, batchName, t_max_plot
        ) {
            ov_ich       <- shelfResults$overallIchShelf
            ov_stat      <- shelfResults$overallStatShelf
            t_dur        <- shelfResults$t_dur
            extrapCap    <- shelfResults$extrapCap
            extrapActive <- shelfResults$extrapActive
            b_lim        <- shelfResults$limitingBatch
            lim_stat     <- if (!is.na(b_lim)) shelfResults$batchRows[[b_lim]]$statShelf else NA_real_
            propShelfVal <- self$options$proposedShelfLife

            self$results$stabPlot$setState(list(
                obs_df = obs_df, pred_df = pred_df, proposedShelfLife = propShelfVal,
                specType = specType, lsl = lsl_val, usl = usl_val,
                ov_ich = ov_ich, ov_stat = ov_stat, limitingBatch = b_lim,
                limiting_stat_shelf = lim_stat, extrapCap = extrapCap, extrapActive = extrapActive,
                modelCode = selectedModelCode, timeName = timeName, depName = depName,
                batchName = batchName, batchLevels = batchLevels
            ))

            shelf_batch_list <- list()
            for (b in names(shelfResults$batchRows)) {
                it <- shelfResults$batchRows[[b]]
                is_inf <- is.infinite(it$statShelf)
                s_stat_val <- if (is.na(it$statShelf) || is_inf) NA_real_ else it$statShelf
                s_ich_val  <- if (is.na(it$statShelf)) NA_real_ else if (is_inf) extrapCap else min(it$statShelf, extrapCap)
                is_lim_b   <- (!is.na(b_lim) && b == b_lim && length(shelfResults$batchRows) > 1 && selectedModelCode != 3)

                shelf_batch_list[[b]] <- data.frame(
                    Batch = b, StatShelf = s_stat_val, IchShelf = s_ich_val,
                    Limiting = is_lim_b, IsInfinite = is_inf, stringsAsFactors = FALSE
                )
            }
            shelf_batch_df <- do.call(rbind, shelf_batch_list)

            self$results$shelfPlot$setState(list(
                shelf_batch_df = shelf_batch_df, proposedShelfLife = propShelfVal,
                ov_stat = ov_stat, ov_ich = ov_ich, limitingBatch = b_lim,
                extrapCap = extrapCap, extrapActive = extrapActive, t_dur = t_dur,
                batchLevels = batchLevels, batchName = batchName, timeName = timeName
            ))

            self$results$facetPlot$setState(list(
                obs_df = obs_df, pred_df = pred_df, shelf_batch_df = shelf_batch_df,
                specType = specType, lsl = lsl_val, usl = usl_val, confLevel = confLevel,
                batchLevels = batchLevels, depName = depName, timeName = timeName,
                batchName = batchName, t_max_plot = t_max_plot
            ))
        },

        .populateBatchPlotStates = function(
            obs_df, pred_df, shelfResults, batchLevels, selectedModelCode,
            specType, lsl_val, usl_val, confLevel, trans, t_max_plot, timeName, depName
        ) {
            if (!isTRUE(self$options$showBatchPlots)) return()

            batchPlotsGroup <- self$results$batchPlots
            extrapCap <- shelfResults$extrapCap
            propShelfVal <- self$options$proposedShelfLife

            for (idx in seq_along(batchLevels)) {
                b <- batchLevels[idx]
                if (!(b %in% batchPlotsGroup$itemKeys)) {
                    batchPlotsGroup$addItem(key = b)
                }
                if (b %in% batchPlotsGroup$itemKeys) {
                    b_row <- shelfResults$batchRows[[b]]
                    b_stat_shelf <- if (!is.null(b_row$statShelf)) b_row$statShelf else NA_real_
                    b_ich_shelf  <- if (!is.null(b_row$ichShelf)) b_row$ichShelf else NA_real_
                    b_intercept  <- if (!is.null(b_row$intercept)) b_row$intercept else NA_real_
                    b_slope      <- if (!is.null(b_row$slope)) b_row$slope else NA_real_

                    b_item <- batchPlotsGroup$get(key = b)
                    b_item$setTitle(jmvcore::format(.("Shelf Life Plot for Batch {batch}"), batch = b))
                    b_item$setState(list(
                        batch = b, batchIndex = idx, nBatches = length(batchLevels),
                        obs_df = obs_df[obs_df$Batch == b, , drop = FALSE],
                        pred_df = pred_df[pred_df$Batch == b, , drop = FALSE],
                        specType = specType, lsl = lsl_val, usl = usl_val,
                        statShelf = b_stat_shelf, ichShelf = b_ich_shelf,
                        intercept = b_intercept, slope = b_slope, extrapCap = extrapCap,
                        extrapActive = isTRUE(!is.na(b_stat_shelf) && b_stat_shelf > extrapCap),
                        modelCode = selectedModelCode, timeName = timeName, depName = depName,
                        confLevel = confLevel, t_max_plot = t_max_plot, trans = trans,
                        proposedShelfLife = propShelfVal
                    ))
                }
            }
        },

        .extractTimeSlopeCi = function(fit_obj, alpha_rate) {
            sm <- summary(fit_obj)$coefficients
            if (!("Time" %in% rownames(sm))) {
                return(list(slope = NA_real_, low = NA_real_, upp = NA_real_))
            }
            slope <- sm["Time", "Estimate"]
            se    <- sm["Time", "Std. Error"]
            df_r  <- fit_obj$df.residual
            tcrit <- if (df_r > 0) stats::qt(1 - alpha_rate / 2, df = df_r) else stats::qnorm(1 - alpha_rate / 2)
            list(slope = slope, low = slope - tcrit * se, upp = slope + tcrit * se)
        },

        .populateRatePlotState = function(
            dat, batchLevels, fit_cs, fit_cl, p_slopes, f_slopes, alphaPool, confLevel,
            depName, timeName, batchName
        ) {
            k <- length(batchLevels)
            alpha_rate <- 1 - confLevel
            unit_col <- if ("Cohort" %in% names(dat) && all(levels(dat$Cohort) %in% batchLevels)) dat$Cohort else dat$Batch

            batch_rate_list <- list()
            for (b in batchLevels) {
                sub_d <- dat[unit_col == b, , drop = FALSE]
                ci_b <- if (length(unique(sub_d$Time)) >= 2) {
                    private$.extractTimeSlopeCi(stats::lm(Y_trans ~ Time, data = sub_d), alpha_rate)
                } else {
                    list(slope = NA_real_, low = NA_real_, upp = NA_real_)
                }
                batch_rate_list[[b]] <- data.frame(
                    Batch = b, Slope = ci_b$slope, Lower = ci_b$low, Upper = ci_b$upp,
                    Type = .("Individual Batch"), stringsAsFactors = FALSE
                )
            }
            df_rates <- do.call(rbind, batch_rate_list)

            ci_cs <- if (k >= 2 && "Time" %in% names(stats::coef(fit_cs))) {
                private$.extractTimeSlopeCi(fit_cs, alpha_rate)
            } else if (k == 1 && "Time" %in% names(stats::coef(fit_cl))) {
                private$.extractTimeSlopeCi(fit_cl, alpha_rate)
            } else {
                list(slope = NA_real_, low = NA_real_, upp = NA_real_)
            }

            self$results$ratePlot$setState(list(
                df_rates = df_rates, cs_slope = ci_cs$slope, cs_low = ci_cs$low, cs_upp = ci_cs$upp,
                p_slopes = p_slopes, f_slopes = f_slopes, alphaPool = alphaPool, confLevel = confLevel,
                k = k, depName = depName, timeName = timeName, batchName = batchName, batchLevels = batchLevels
            ))
        },

        .populatePredPlotState = function(
            dat, obs_df, batchLevels, selectedModelCode, fit_cs, fit_cl,
            mse_full, df_full, mse_cs, mse_cl, shelfResults,
            specType, lsl_val, usl_val, lsl_trans, usl_trans, confLevel, trans,
            t_grid, depName, timeName, batchName
        ) {
            ov_ich   <- shelfResults$overallIchShelf
            t_dur    <- shelfResults$t_dur
            b_lim    <- shelfResults$limitingBatch
            b_target <- if (!is.na(b_lim) && nzchar(b_lim)) b_lim else batchLevels[1]
            t_star   <- if (!is.na(ov_ich) && !is.infinite(ov_ich) && ov_ich > 0) ov_ich else t_dur

            res_grid <- private$.calcBound(
                batch_i = b_target, t_eval = t_grid, modelCode = selectedModelCode,
                dat = dat, batchLevels = batchLevels, fit_cs = fit_cs, fit_cl = fit_cl,
                mse_full = mse_full, df_full = df_full, specType = specType, confLevel = confLevel
            )
            res_star <- private$.calcBound(
                batch_i = b_target, t_eval = t_star, modelCode = selectedModelCode,
                dat = dat, batchLevels = batchLevels, fit_cs = fit_cs, fit_cl = fit_cl,
                mse_full = mse_full, df_full = df_full, specType = specType, confLevel = confLevel
            )

            slope_lim <- if (selectedModelCode == 1) {
                sub_lim <- if ("Cohort" %in% names(dat) && b_target %in% dat$Cohort) {
                    dat[dat$Cohort == b_target, , drop = FALSE]
                } else {
                    dat[dat$Batch == b_target, , drop = FALSE]
                }
                if (nrow(sub_lim) >= 2) stats::coef(stats::lm(Y_trans ~ Time, data = sub_lim))["Time"] else NA_real_
            } else if (selectedModelCode == 2) {
                stats::coef(fit_cs)["Time"]
            } else {
                stats::coef(fit_cl)["Time"]
            }

            mse_pi <- if (selectedModelCode == 1) mse_full else if (selectedModelCode == 2) mse_cs else mse_cl
            df_pi  <- res_grid$df
            tcrit_pi <- if (specType == "both") {
                if (df_pi > 0) stats::qt(1 - (1 - confLevel) / 2, df = df_pi) else 1.96
            } else {
                if (df_pi > 0) stats::qt(confLevel, df = df_pi) else 1.645
            }

            y_fit_pi   <- res_grid$fit
            se_mean_pi <- res_grid$se.fit
            se_pred_pi <- if (!is.na(mse_pi) && mse_pi > 0) sqrt(mse_pi + se_mean_pi^2) else se_mean_pi

            ci_low_pi <- y_fit_pi - tcrit_pi * se_mean_pi
            ci_upp_pi <- y_fit_pi + tcrit_pi * se_mean_pi
            pi_low_pi <- y_fit_pi - tcrit_pi * se_pred_pi
            pi_upp_pi <- y_fit_pi + tcrit_pi * se_pred_pi

            if (trans == "log") {
                y_fit_pi  <- exp(y_fit_pi)
                ci_low_pi <- exp(ci_low_pi); ci_upp_pi <- exp(ci_upp_pi)
                pi_low_pi <- exp(pi_low_pi); pi_upp_pi <- exp(pi_upp_pi)
            }

            df_env <- data.frame(
                Time = t_grid, Fit = y_fit_pi,
                CI_Low = ci_low_pi, CI_Upp = ci_upp_pi,
                PI_Low = pi_low_pi, PI_Upp = pi_upp_pi
            )

            se_star_pi <- if (!is.na(mse_pi) && mse_pi > 0) sqrt(mse_pi + res_star$se.fit^2) else res_star$se.fit
            margin_srl <- tcrit_pi * se_star_pi
            srl_lower <- NULL
            srl_upper <- NULL
            if (specType %in% c("lower", "both") && !is.null(lsl_val) && is.finite(lsl_trans)) {
                srl_l_t <- lsl_trans - slope_lim * t_star + margin_srl
                srl_lower <- if (trans == "log") exp(srl_l_t) else srl_l_t
            }
            if (specType %in% c("upper", "both") && !is.null(usl_val) && is.finite(usl_trans)) {
                srl_u_t <- usl_trans - slope_lim * t_star - margin_srl
                srl_upper <- if (trans == "log") exp(srl_u_t) else srl_u_t
            }

            self$results$predPlot$setState(list(
                obs_df = obs_df, df_env = df_env, srl_lower = srl_lower, srl_upper = srl_upper,
                specType = specType, lsl = lsl_val, usl = usl_val, ov_ich = ov_ich,
                t_star = t_star, b_lim = b_lim, b_target = b_target,
                selectedModelCode = selectedModelCode, depName = depName,
                timeName = timeName, batchName = batchName, k = length(batchLevels)
            ))
        },

        .populateDiagPlotState = function(chosenFit, dat, timeName, depName, batchName) {
            diag_fitted <- stats::fitted(chosenFit)
            diag_resid  <- stats::residuals(chosenFit)
            diag_rstandard <- tryCatch(stats::rstandard(chosenFit), error = function(e) diag_resid / stats::sd(diag_resid))
            df_diag <- data.frame(
                Fitted = diag_fitted,
                Residuals = diag_resid,
                StdResiduals = diag_rstandard,
                SqrtAbsStdRes = sqrt(abs(diag_rstandard)),
                Time = dat$Time,
                Batch = dat$Batch
            )
            self$results$diagPlot$setState(list(
                df_diag = df_diag, timeName = timeName, depName = depName, batchName = batchName
            ))
        },

        .preparePlotStates = function(
            dat, batchLevels, selectedModelCode, fit_full, fit_cs, fit_cl, chosenFit,
            mse_full, df_full, mse_cs, df_cs, mse_cl, df_cl,
            shelfResults, specType, lsl_val, usl_val, lsl_trans, usl_trans, trans,
            depName, timeName, batchName, alphaPool, confLevel, p_slopes, f_slopes
        ) {
            ov_ich <- shelfResults$overallIchShelf
            t_dur  <- shelfResults$t_dur
            all_batch_shelves <- vapply(shelfResults$batchRows, function(r) {
                if (!is.null(r$statShelf) && is.finite(r$statShelf) && !is.na(r$statShelf)) r$statShelf else NA_real_
            }, numeric(1))
            valid_shelves <- all_batch_shelves[!is.na(all_batch_shelves)]
            max_stat_shelf <- if (length(valid_shelves) > 0) max(valid_shelves) else t_dur

            t_max_plot <- max(
                t_dur * 1.25,
                max_stat_shelf * 1.15,
                if (!is.na(ov_ich) && !is.infinite(ov_ich)) ov_ich * 1.25 else 36,
                36
            )
            t_grid <- seq(0, t_max_plot, length.out = 200)

            pred_df <- private$.buildPredGridDf(
                dat, batchLevels, selectedModelCode, fit_cs, fit_cl, mse_full, df_full,
                specType, confLevel, trans, t_grid
            )
            obs_df <- data.frame(
                Time = dat$Time, Y = dat$Y,
                Batch = if ("Cohort" %in% names(dat) && all(levels(dat$Cohort) %in% batchLevels)) dat$Cohort else dat$Batch
            )

            private$.populateShelfAndStabStates(
                obs_df, pred_df, shelfResults, specType, lsl_val, usl_val, confLevel,
                selectedModelCode, batchLevels, timeName, depName, batchName, t_max_plot
            )
            private$.populateBatchPlotStates(
                obs_df, pred_df, shelfResults, batchLevels, selectedModelCode,
                specType, lsl_val, usl_val, confLevel, trans, t_max_plot, timeName, depName
            )
            private$.populateRatePlotState(
                dat, batchLevels, fit_cs, fit_cl, p_slopes, f_slopes, alphaPool, confLevel,
                depName, timeName, batchName
            )
            private$.populatePredPlotState(
                dat, obs_df, batchLevels, selectedModelCode, fit_cs, fit_cl,
                mse_full, df_full, mse_cs, mse_cl, shelfResults,
                specType, lsl_val, usl_val, lsl_trans, usl_trans, confLevel, trans,
                t_grid, depName, timeName, batchName
            )
            private$.populateDiagPlotState(chosenFit, dat, timeName, depName, batchName)
        },
        .populateCoefTable = function(fit) {
            table <- self$results$coefTable
            table$deleteRows()
            sm <- summary(fit)
            cf <- sm$coefficients
            ci <- tryCatch(stats::confint(fit), error = function(e) matrix(NA_real_, nrow = nrow(cf), ncol = 2))

            terms <- rownames(cf)
            for (i in seq_along(terms)) {
                t_name <- terms[i]
                clean_name <- gsub("Batch(?=(batch|lot))", "", t_name, ignore.case = TRUE, perl = TRUE)
                clean_name <- gsub("Batch([0-9]+)", "Batch \\1", clean_name)
                
                est_val <- if (is.nan(cf[i, 1])) NA_real_ else cf[i, 1]
                se_val  <- if (is.nan(cf[i, 2])) NA_real_ else cf[i, 2]
                t_val   <- if (is.nan(cf[i, 3])) NA_real_ else cf[i, 3]
                p_val   <- if (is.nan(cf[i, 4])) NA_real_ else cf[i, 4]
                ci_low  <- if (!is.null(ci) && t_name %in% rownames(ci) && !is.nan(ci[t_name, 1])) ci[t_name, 1] else NA_real_
                ci_upp  <- if (!is.null(ci) && t_name %in% rownames(ci) && !is.nan(ci[t_name, 2])) ci[t_name, 2] else NA_real_

                table$addRow(rowKey = t_name, values = list(
                    term = clean_name,
                    est = est_val,
                    se = se_val,
                    t = t_val,
                    p = p_val,
                    lower = ci_low,
                    upper = ci_upp
                ))
            }

            aliased <- any(is.na(stats::coef(fit)))
            if (aliased) {
                table$setNote("rank_def_note", .("One or more model parameters are aliased due to rank deficiency or sparse factor combinations."))
            } else {
                table$setNote("rank_def_note", NULL)
            }
        },

        .computeMultifactorShelfLife = function(
            dat, selectedModelCode, fit_full, fit_cs, fit_cl, mse_full, df_full,
            specType, lsl_trans, usl_trans, confLevel, trans, adoptedModelName,
            studyDuration, accelCondition
        ) {
            t_max_data <- max(dat$Time)
            t_dur <- if (!is.null(studyDuration) && !is.na(studyDuration) && studyDuration > 0) min(studyDuration, t_max_data) else t_max_data

            calcBound <- function(cohort_i, t_val, modelCode, boundType) {
                res <- private$.calcBound(
                    batch_i = cohort_i,
                    t_eval = t_val,
                    modelCode = modelCode,
                    dat = dat,
                    batchLevels = levels(dat$Cohort),
                    fit_cs = fit_cs,
                    fit_cl = fit_cl,
                    mse_full = mse_full,
                    df_full = df_full,
                    specType = specType,
                    confLevel = confLevel
                )
                if (boundType == "lower") res$lower else res$upper
            }

            max_search_t <- max(240, ceiling(t_max_data * 2))

            batchRows <- list()
            for (c_name in levels(dat$Cohort)) {
                if (selectedModelCode == 1) {
                    sub_c <- dat[dat$Cohort == c_name, , drop = FALSE]
                    if (nrow(sub_c) >= 2 && length(unique(sub_c$Time)) >= 2) {
                        cf_c <- stats::coef(stats::lm(Y_trans ~ Time, data = sub_c))
                        int_raw <- cf_c[1]
                        slp_val <- cf_c["Time"]
                    } else {
                        int_raw <- mean(sub_c$Y_trans)
                        slp_val <- NA_real_
                    }
                    int_val <- if (trans == "log") exp(int_raw) else int_raw
                } else if (selectedModelCode == 2) {
                    cf_cs <- stats::coef(fit_cs)
                    c_term <- paste0("Cohort", c_name)
                    offset <- if (c_term %in% names(cf_cs)) cf_cs[[c_term]] else 0
                    int_raw <- cf_cs[1] + offset
                    int_val <- if (trans == "log") exp(int_raw) else int_raw
                    slp_val <- cf_cs["Time"]
                } else {
                    cf_cl <- stats::coef(fit_cl)
                    int_val <- if (trans == "log") exp(cf_cl[1]) else cf_cl[1]
                    slp_val <- cf_cl["Time"]
                }

                stat_shelf <- private$.findCrossing(c_name, selectedModelCode, calcBound, specType, lsl_trans, usl_trans, max_t = max_search_t)
                batchRows[[c_name]] <- list(
                    batch = c_name,
                    intercept = int_val,
                    slope = slp_val,
                    statShelf = stat_shelf
                )
            }

            all_stat_shelves <- sapply(batchRows, function(x) x$statShelf)
            na_cohorts <- names(batchRows)[is.na(all_stat_shelves)]

            if (length(na_cohorts) > 0 || length(all_stat_shelves) == 0) {
                overallStatShelf <- NA_real_
                limitingBatch <- NA_character_
            } else if (selectedModelCode == 3) {
                overallStatShelf <- min(all_stat_shelves)
                limitingBatch <- NA_character_
            } else {
                overallStatShelf <- min(all_stat_shelves)
                min_c_idx <- which(all_stat_shelves == overallStatShelf)
                limitingBatch <- names(batchRows)[min_c_idx[1]]
            }

            dt <- private$.evaluateDecisionTree(
                t_dur = t_dur,
                storageCond = self$options$storageCond,
                accelResult = self$options$accelResult,
                intermedResult = self$options$intermedResult,
                supportingData = self$options$supportingData,
                littleChange = self$options$littleChange,
                proposedShelfLife = self$options$proposedShelfLife,
                accelConditionLegacy = accelCondition,
                overallStatShelf = overallStatShelf
            )
            extrapCap <- dt$extrapCap
            overallIchShelf <- dt$ichShelf

            for (c_name in names(batchRows)) {
                s_stat <- batchRows[[c_name]]$statShelf
                batchRows[[c_name]]$ichShelf <- if (is.na(s_stat)) NA_real_ else min(s_stat, extrapCap)
            }

            combo_levels <- levels(dat$Combo)
            combo_results <- list()
            for (cmb in combo_levels) {
                sub_d <- dat[dat$Combo == cmb, , drop = FALSE]
                sub_batches <- unique(as.character(sub_d$Batch))
                sub_cohorts <- paste(sub_batches, cmb, sep = " @ ")
                sub_shelves <- sapply(sub_cohorts, function(cn) batchRows[[cn]]$statShelf)
                names(sub_shelves) <- sub_batches
                min_idx <- which.min(sub_shelves)
                min_b <- if (length(min_idx) > 0) names(sub_shelves)[min_idx] else NA_character_
                stat_s <- if (length(sub_shelves) > 0 && !any(is.na(sub_shelves))) min(sub_shelves) else NA_real_
                ich_s <- if (is.na(stat_s)) NA_real_ else min(stat_s, extrapCap)

                combo_results[[cmb]] <- list(
                    combo = cmb,
                    nBatches = length(sub_batches),
                    model = adoptedModelName,
                    limitingBatch = min_b,
                    statShelf = stat_s,
                    ichShelf = ich_s
                )
            }

            limitingCombo <- if (!is.null(limitingBatch) && !is.na(limitingBatch) && grepl(" @ ", limitingBatch)) {
                strsplit(limitingBatch, " @ ")[[1]][2]
            } else if (length(combo_results) > 0) {
                ich_vals <- sapply(combo_results, function(x) x$ichShelf)
                min_c_idx <- which.min(ich_vals)
                if (length(min_c_idx) > 0) names(combo_results)[min_c_idx] else NA_character_
            } else {
                NA_character_
            }

            list(
                batchRows = batchRows,
                batchShelves = sapply(batchRows, function(x) x$statShelf),
                batchIchShelves = sapply(batchRows, function(x) x$ichShelf),
                overallStatShelf = overallStatShelf,
                overallIchShelf = overallIchShelf,
                limitingBatch = limitingBatch,
                limitingCombo = limitingCombo,
                comboResults = combo_results,
                t_dur = t_dur,
                extrapCap = extrapCap,
                capFormula = dt$capFormula,
                branchTitle = dt$branchTitle,
                guidelineRef = dt$guidelineRef,
                extrapActive = isTRUE(!is.na(overallStatShelf) && overallStatShelf > extrapCap),
                naBatches = na_cohorts,
                decisionTree = dt
            )
        },

        .populateComboShelfTable = function(comboResults, overallIchShelf, limitingCombo, limitingBatch, proposedShelfLife = 0) {
            table <- self$results$comboShelfTable
            table$deleteRows()
            if (is.null(comboResults) || length(comboResults) <= 1) {
                table$setVisible(FALSE)
                return()
            }

            for (idx in seq_along(comboResults)) {
                cr <- comboResults[[idx]]
                isLim <- (!is.null(limitingCombo) && !is.na(limitingCombo) && cr$combo == limitingCombo)
                limText <- if (isLim) .("Limiting combination") else .("Conforming")
                propStatus <- ""
                if (proposedShelfLife > 0) {
                    if (is.na(cr$ichShelf)) {
                        propStatus <- .("Undetermined")
                    } else if (cr$ichShelf >= proposedShelfLife) {
                        propStatus <- .("Supported")
                    } else {
                        propStatus <- jmvcore::format(.("Exceeds by {diff} mo"), diff = private$.formatNum(proposedShelfLife - cr$ichShelf, 1))
                    }
                }
                table$addRow(rowKey = paste0("cmb_", idx), values = list(
                    combo = cr$combo,
                    nBatches = cr$nBatches,
                    model = cr$model,
                    limitingBatch = if (is.null(cr$limitingBatch) || is.na(cr$limitingBatch)) .("Pooled / Common") else cr$limitingBatch,
                    statShelf = if (is.na(cr$statShelf) || is.infinite(cr$statShelf)) NA_real_ else cr$statShelf,
                    ichShelf = if (is.na(cr$ichShelf) || is.infinite(cr$ichShelf)) NA_real_ else cr$ichShelf,
                    proposedStatus = propStatus,
                    limiting = limText
                ))
                if (isTRUE(is.infinite(cr$statShelf))) {
                    table$addSymbol(rowKey = paste0("cmb_", idx), col = "statShelf", symbol = "> 240")
                }
            }

            ovPropStatus <- ""
            if (proposedShelfLife > 0) {
                if (is.na(overallIchShelf)) {
                    ovPropStatus <- .("Undetermined")
                } else if (overallIchShelf >= proposedShelfLife) {
                    ovPropStatus <- .("Supported")
                } else {
                    ovPropStatus <- jmvcore::format(.("Exceeds by {diff} mo"), diff = private$.formatNum(proposedShelfLife - overallIchShelf, 1))
                }
            }

            stat_shelves_vec <- sapply(comboResults, function(x) x$statShelf)
            ov_stat_val <- if (length(stat_shelves_vec) > 0 && !any(is.na(stat_shelves_vec))) min(stat_shelves_vec) else NA_real_

            table$addRow(rowKey = "overall_combo", values = list(
                combo = paste0("<b>", .("Overall Product"), "</b>"),
                nBatches = sum(sapply(comboResults, function(x) x$nBatches)),
                model = comboResults[[1]]$model,
                limitingBatch = if (is.null(limitingBatch) || is.na(limitingBatch)) "" else limitingBatch,
                statShelf = if (is.infinite(ov_stat_val)) NA_real_ else ov_stat_val,
                ichShelf = if (is.infinite(overallIchShelf)) NA_real_ else overallIchShelf,
                proposedStatus = ovPropStatus,
                limiting = paste0("<b>", .("Governing Minimum"), "</b>")
            ))
            if (isTRUE(is.infinite(ov_stat_val))) {
                table$addSymbol(rowKey = "overall_combo", col = "statShelf", symbol = "> 240")
            }
            if (isTRUE(is.infinite(overallIchShelf))) {
                table$addSymbol(rowKey = "overall_combo", col = "ichShelf", symbol = "> 240")
            }

            bound_side_text <- if (self$options$specType == "both") .("two-sided") else .("one-sided")
            table$setNote(
                "multifactor_note",
                jmvcore::format(
                    .("Combination shelf life represents the earliest intersection of {side} {conf}% confidence bounds across all batches within each factor combination (ICH Q1E Section B.3.2.2.1)."),
                    side = bound_side_text,
                    conf = round(self$options$confLevel * 100)
                )
            )
        },

        .populateDiagTable = function(fit, dat) {
            table <- self$results$diagTable
            table$deleteRows()
            sm <- summary(fit)
            res <- stats::residuals(fit)

            # R2 and Adj R2
            r2 <- if (is.nan(sm$r.squared)) NA_real_ else sm$r.squared
            adj_r2 <- if (is.nan(sm$adj.r.squared)) NA_real_ else sm$adj.r.squared
            sigma_val <- if (is.nan(sm$sigma)) NA_real_ else sm$sigma
            df_res <- sm$df[2]

            # F statistic for R2
            f_stat <- sm$fstatistic
            r2_p <- if (!is.null(f_stat) && length(f_stat) == 3 && !is.na(f_stat[1]) && !is.nan(f_stat[1]) && f_stat[1] >= 0 && f_stat[2] > 0 && f_stat[3] > 0) {
                p_calc <- stats::pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)
                if (is.nan(p_calc)) NA_real_ else p_calc
            } else {
                NA_real_
            }

            # Shapiro-Wilk test for normality
            sw_val <- NA_real_
            sw_p   <- NA_real_
            if (length(res) >= 3 && length(res) <= 5000 && stats::sd(res) > 0) {
                tryCatch({
                    sw <- stats::shapiro.test(res)
                    sw_val <- if (is.nan(sw$statistic)) NA_real_ else sw$statistic
                    sw_p   <- if (is.nan(sw$p.value)) NA_real_ else sw$p.value
                }, error = function(e) {})
            }

            # Breusch-Pagan / Homoscedasticity check (rank correlation between |e| and Time)
            abs_res <- abs(res)
            cor_val <- NA_real_
            cor_p   <- NA_real_
            if (length(res) >= 3 && stats::sd(abs_res) > 0 && stats::sd(dat$Time) > 0) {
                tryCatch({
                    cor_res <- stats::cor.test(abs_res, dat$Time, method = "spearman", exact = FALSE)
                    cor_val <- if (is.nan(cor_res$estimate)) NA_real_ else cor_res$estimate
                    cor_p   <- if (is.nan(cor_res$p.value)) NA_real_ else cor_res$p.value
                }, error = function(e) {})
            }

            # Durbin-Watson autocorrelation approximation within batches ordered by time
            diff_sq_sum <- 0
            for (b_lvl in unique(dat$Batch)) {
                b_idx <- which(dat$Batch == b_lvl)
                if (length(b_idx) > 1) {
                    b_ord <- b_idx[order(dat$Time[b_idx])]
                    diff_sq_sum <- diff_sq_sum + sum(diff(res[b_ord])^2)
                }
            }
            ss_res  <- sum(res^2)
            dw_stat <- if (ss_res > 0) diff_sq_sum / ss_res else NA_real_
            if (is.nan(dw_stat)) dw_stat <- NA_real_

            table$addRow(rowKey = "r2", values = list(
                metric = .("Coefficient of Determination (R²)"),
                value = r2,
                df = if (!is.null(f_stat) && length(f_stat) == 3 && !is.na(f_stat[2])) as.integer(f_stat[2]) else NA_integer_,
                df2 = if (!is.null(f_stat) && length(f_stat) == 3 && !is.na(f_stat[3])) as.integer(f_stat[3]) else NA_integer_,
                p = r2_p,
                note = .("Model explained variance")
            ))

            table$addRow(rowKey = "adj_r2", values = list(
                metric = .("Adjusted R²"),
                value = adj_r2,
                df = NA_integer_,
                df2 = NA_integer_,
                p = NA_real_,
                note = .("Penalized for parameter count")
            ))

            table$addRow(rowKey = "sigma", values = list(
                metric = .("Residual Standard Error (s)"),
                value = sigma_val,
                df = if (!is.null(df_res) && length(df_res) == 1 && !is.na(df_res)) as.integer(df_res) else NA_integer_,
                df2 = NA_integer_,
                p = NA_real_,
                note = .("Residual variability estimate")
            ))

            table$addRow(rowKey = "sw", values = list(
                metric = .("Normality of Residuals (Shapiro-Wilk)"),
                value = sw_val,
                df = as.integer(length(res)),
                df2 = NA_integer_,
                p = sw_p,
                note = if (!is.na(sw_p) && sw_p >= 0.05) {
                    .("Normality assumption met (p >= 0.05)")
                } else if (!is.na(sw_p)) {
                    .("Possible non-normality (p < 0.05)")
                } else if (length(res) > 5000) {
                    .("Sample size exceeds Shapiro-Wilk limit (N > 5000)")
                } else {
                    .("Cannot evaluate normality (insufficient variance)")
                }
            ))

            table$addRow(rowKey = "cor", values = list(
                metric = .("Homoscedasticity (|e| vs Time correlation)"),
                value = cor_val,
                df = if (length(res) > 2) as.integer(length(res) - 2L) else NA_integer_,
                df2 = NA_integer_,
                p = cor_p,
                note = if (!is.na(cor_p) && cor_p >= 0.05) {
                    .("Constant variance met (p >= 0.05)")
                } else if (!is.na(cor_p)) {
                    .("Variance may change over time")
                } else {
                    .("Cannot evaluate homoscedasticity")
                }
            ))

            table$addRow(rowKey = "dw", values = list(
                metric = .("Autocorrelation (Durbin-Watson d)"),
                value = dw_stat,
                df = NA_integer_,
                df2 = NA_integer_,
                p = NA_real_,
                note = if (!is.na(dw_stat) && dw_stat >= 1.5 && dw_stat <= 2.5) {
                    .("No significant autocorrelation")
                } else if (!is.na(dw_stat)) {
                    .("Possible residual autocorrelation")
                } else {
                    .("Undefined (zero residual variance)")
                }
            ))

            # Model Diagnostic Warnings
            if (!is.na(sw_p) && sw_p < 0.01) {
                private$.addNotice(
                    name = "normality_violation_warn",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Model diagnostic warning"), ":</b> ",
                        jmvcore::format(
                            .("Residual normality assumption is violated (Shapiro-Wilk p {p} < 0.01). Confidence intervals and shelf-life estimates based on standard normal error assumptions may be inaccurate. Consider response transformation or examining for outliers."),
                            p = private$.formatPText(sw_p)
                        )
                    )
                )
            }

            if (!is.na(cor_p) && cor_p < 0.01) {
                private$.addNotice(
                    name = "heteroscedasticity_warn",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Model diagnostic warning"), ":</b> ",
                        jmvcore::format(
                            .("Residual heteroscedasticity detected (variance significantly changes with time, Spearman |e| vs Time p {p} < 0.01). Standard ANCOVA assumes constant residual variance across time."),
                            p = private$.formatPText(cor_p)
                        )
                    )
                )
            }

            if (!is.na(dw_stat) && (dw_stat < 0.8 || dw_stat > 3.2)) {
                private$.addNotice(
                    name = "autocorrelation_warn",
                    type = jmvcore::NoticeType$INFO,
                    content = paste0(
                        "<b>", .("Model diagnostic note"), ":</b> ",
                        jmvcore::format(
                            .("Substantial residual autocorrelation detected (Durbin-Watson d = {dw}). Autocorrelated errors can cause standard confidence intervals to be overly narrow."),
                            dw = private$.formatNum(dw_stat, 2)
                        )
                    )
                )
            }
        },

        .themeColors = function(theme = NULL) {
            fg <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L) theme$color[1] else "#333333"
            bg <- if (!is.null(theme) && !is.null(theme$fill) && length(theme$fill) >= 1L) theme$fill[1] else "#FFFFFF"
            pal <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
            list(fg = fg, bg = bg, pal = pal)
        },

        .getPaletteColors = function(n, theme = NULL, skip_neutral = FALSE) {
            pal <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
            n <- max(1L, as.integer(n))
            if (isTRUE(skip_neutral) && pal == "jmv" && n >= 2L && n <= 4L) {
                cols <- jmvcore::colorPalette(n = 5L, pal = pal, type = "fill")
                return(cols[c(1L, 3L, 4L, 5L)][seq_len(n)])
            }
            jmvcore::colorPalette(n = n, pal = pal, type = "fill")
        },

        .applyStabTheme = function(p, ggtheme = NULL, has_manual_scales = FALSE, base_size = 11, extra = NULL) {
            if (!is.null(ggtheme)) {
                gg_base <- if (has_manual_scales && is.list(ggtheme) && !inherits(ggtheme, "theme")) ggtheme[[1]] else ggtheme
                p <- p + gg_base
            } else {
                p <- p + ggplot2::theme_bw(base_size = base_size)
            }
            if (!is.null(extra)) {
                p <- p + extra
            }
            p
        },

        .stabPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(4L, theme, skip_neutral = TRUE)
            ref_line_col <- ggplot2::alpha(tc$fg, 0.55)
            extrap_col <- pal_cols[3]
            target_col <- pal_cols[2]

            pred_df <- state$pred_df
            obs_df  <- state$obs_df
            specType <- state$specType
            lsl <- state$lsl
            usl <- state$usl
            ov_ich <- state$ov_ich
            modelCode <- state$modelCode
            timeName <- state$timeName
            depName <- state$depName
            batchName <- state$batchName

            p <- ggplot2::ggplot(obs_df, ggplot2::aes(x = Time, y = Y, color = Batch)) +
                ggplot2::geom_point(size = 2.5, alpha = 0.85) +
                ggplot2::geom_line(data = pred_df, ggplot2::aes(x = Time, y = Fit, color = Batch), linewidth = 1.0)

            # Confidence ribbon (subtle) and clear dashed lines
            if (specType == "lower") {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Lower, ymax = Fit, fill = Batch),
                        alpha = 0.08, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Lower, color = Batch),
                        linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    )
            } else if (specType == "upper") {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Fit, ymax = Upper, fill = Batch),
                        alpha = 0.08, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Upper, color = Batch),
                        linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    )
            } else {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Lower, ymax = Upper, fill = Batch),
                        alpha = 0.08, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Lower, color = Batch),
                        linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Upper, color = Batch),
                        linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    )
            }

            # Specification horizontal lines with right margin labels
            x_max_plot <- max(pred_df$Time, na.rm = TRUE)
            if (specType %in% c("lower", "both") && !is.null(lsl)) {
                p <- p +
                    ggplot2::geom_hline(yintercept = lsl, linetype = "dashed", color = ref_line_col, linewidth = 0.8) +
                    ggplot2::annotate(
                        "text", x = x_max_plot, y = lsl, label = paste0(" LS = ", lsl),
                        hjust = 0, vjust = -0.4, size = 3.5, color = tc$fg, fontface = "bold"
                    )
            }
            if (specType %in% c("upper", "both") && !is.null(usl)) {
                p <- p +
                    ggplot2::geom_hline(yintercept = usl, linetype = "dashed", color = ref_line_col, linewidth = 0.8) +
                    ggplot2::annotate(
                        "text", x = x_max_plot, y = usl, label = paste0(" US = ", usl),
                        hjust = 0, vjust = 1.3, size = 3.5, color = tc$fg, fontface = "bold"
                    )
            }

            # Reference vertical lines: Permitted Shelf Life and Extrapolation Limit
            has_shelf <- !is.na(ov_ich) && !is.infinite(ov_ich) && ov_ich > 0
            is_extrap_active <- isTRUE(state$extrapActive) && !is.na(state$extrapCap) && !is.infinite(state$extrapCap)

            if (has_shelf && is_extrap_active) {
                p <- p + ggplot2::geom_vline(
                    xintercept = ov_ich, linetype = "dotdash", color = extrap_col, linewidth = 0.85
                ) + ggplot2::annotate(
                    "label", x = ov_ich, y = Inf,
                    label = jmvcore::format(.("Extrapolation Limit: {cap} mo"), cap = private$.formatNum(state$extrapCap, 1)),
                    vjust = 1.3, hjust = 1.06, fill = tc$bg, color = extrap_col, size = 3.2,
                    label.padding = ggplot2::unit(0.18, "lines"), label.r = ggplot2::unit(0.15, "lines")
                ) + ggplot2::annotate(
                    "text", x = ov_ich, y = Inf,
                    label = jmvcore::format(.("Shelf Life = {val}"), val = private$.formatNum(ov_ich, 1)),
                    vjust = 1.4, hjust = -0.06, size = 3.5, color = tc$fg, fontface = "bold"
                )
            } else if (has_shelf) {
                p <- p + ggplot2::geom_vline(
                    xintercept = ov_ich, linetype = "dashed", color = ref_line_col, linewidth = 0.8
                ) + ggplot2::annotate(
                    "text", x = ov_ich, y = Inf,
                    label = jmvcore::format(.("Shelf Life = {val}"), val = private$.formatNum(ov_ich, 1)),
                    vjust = 1.4, hjust = 0.5, size = 3.5, color = tc$fg
                )
            } else if (is_extrap_active) {
                p <- p + ggplot2::geom_vline(
                    xintercept = state$extrapCap, linetype = "dotdash", color = extrap_col, linewidth = 0.85
                ) + ggplot2::annotate(
                    "label", x = state$extrapCap, y = Inf,
                    label = jmvcore::format(.("Extrapolation Limit: {cap} mo"), cap = private$.formatNum(state$extrapCap, 1)),
                    vjust = 1.3, hjust = 1.05, fill = tc$bg, color = extrap_col, size = 3.2,
                    label.padding = ggplot2::unit(0.18, "lines"), label.r = ggplot2::unit(0.15, "lines")
                )
            }

            # Proposed / target shelf life vertical line
            propVal <- state$proposedShelfLife
            if (!is.null(propVal) && !is.na(propVal) && propVal > 0) {
                p <- p + ggplot2::geom_vline(
                    xintercept = propVal, linetype = "dotted", color = target_col, linewidth = 0.95
                ) + ggplot2::annotate(
                    "label", x = propVal, y = Inf,
                    label = jmvcore::format(.("Target: {val} mo"), val = private$.formatNum(propVal, 1)),
                    vjust = 2.7, hjust = -0.06, fill = tc$bg, color = target_col, size = 3.2,
                    label.padding = ggplot2::unit(0.18, "lines")
                )
            }

            # Spec description caption
            spec_desc_items <- c()
            if (specType %in% c("lower", "both")) spec_desc_items <- c(spec_desc_items, .("LS = Lower Specification"))
            if (specType %in% c("upper", "both")) spec_desc_items <- c(spec_desc_items, .("US = Upper Specification"))
            spec_caption <- paste(spec_desc_items, collapse = ", ")

            adopted_desc <- if (modelCode == 1) {
                .("Separate slopes & intercepts")
            } else if (modelCode == 2) {
                .("Common slope & separate intercepts")
            } else {
                .("Common slope & intercept (Pooled)")
            }
            sub_text <- if (!is.na(ov_ich)) {
                jmvcore::format(
                    .("Adopted: {model}  |  Permitted Shelf Life: {val} months"),
                    model = adopted_desc,
                    val = private$.formatNum(ov_ich, 1)
                )
            } else {
                jmvcore::format(.("Adopted: {model}"), model = adopted_desc)
            }

            p <- p + ggplot2::labs(
                title = .("Stability Profile & Shelf Life Estimation (ICH Q1E)"),
                subtitle = sub_text,
                x = timeName,
                y = depName,
                color = batchName,
                fill = batchName,
                caption = spec_caption
            ) +
            ggplot2::coord_cartesian(clip = "off", xlim = c(0, x_max_plot * 1.08))

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = FALSE,
                base_size = 11,
                extra = ggplot2::theme(
                    legend.position = "right",
                    plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5),
                    plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5, margin = ggplot2::margin(b = 10)),
                    plot.caption = ggplot2::element_text(hjust = 0, size = 9.5, face = "italic", margin = ggplot2::margin(t = 8)),
                    panel.grid.minor = ggplot2::element_blank()
                )
            )

            print(p)
            TRUE
        },

        .shelfPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(4L, theme, skip_neutral = TRUE)
            muted_col <- ggplot2::alpha(tc$fg, 0.65)
            lim_col <- pal_cols[2]
            other_col <- pal_cols[1]
            cap_col <- pal_cols[3]
            perm_col <- pal_cols[4]

            batch_df    <- state$shelf_batch_df
            ov_ich      <- state$ov_ich
            t_dur       <- state$t_dur
            extrapCap   <- state$extrapCap
            extrapActive <- isTRUE(state$extrapActive)
            b_lim       <- state$limitingBatch
            batchName   <- state$batchName
            batchLevels <- state$batchLevels

            if (is.null(batch_df) || nrow(batch_df) == 0) return(FALSE)

            batch_df$Batch <- factor(batch_df$Batch, levels = rev(batchLevels))

            lim_label   <- .("Limiting batch")
            other_label <- .("Other batches")
            batch_df$Status <- factor(
                ifelse(batch_df$Limiting, lim_label, other_label),
                levels = c(lim_label, other_label)
            )

            is_inf_vec <- if ("IsInfinite" %in% names(batch_df)) (!is.na(batch_df$IsInfinite) & batch_df$IsInfinite) else rep(FALSE, nrow(batch_df))
            valid_df <- batch_df[!is.na(batch_df$StatShelf) | is_inf_vec, , drop = FALSE]
            na_df    <- batch_df[is.na(batch_df$StatShelf) & !is_inf_vec, , drop = FALSE]

            val_shelf <- valid_df$StatShelf[!is.na(valid_df$StatShelf)]
            max_stat  <- if (length(val_shelf) > 0) max(val_shelf, na.rm = TRUE) else t_dur
            max_ref   <- max(c(max_stat, t_dur, if (!is.na(extrapCap) && !is.infinite(extrapCap)) extrapCap else 0, if (!is.na(ov_ich) && !is.infinite(ov_ich)) ov_ich else 0), na.rm = TRUE)
            max_x     <- max_ref * 1.30

            p <- ggplot2::ggplot(batch_df, ggplot2::aes(y = Batch))

            if (nrow(valid_df) > 0) {
                plot_valid <- valid_df
                has_inf <- if ("IsInfinite" %in% names(plot_valid)) (!is.na(plot_valid$IsInfinite) & plot_valid$IsInfinite) else rep(FALSE, nrow(plot_valid))
                plot_valid$PlotShelf <- ifelse(has_inf, max_x * 0.92, plot_valid$StatShelf)
                plot_valid$LabelText <- ifelse(
                    has_inf,
                    jmvcore::format(.("> {val} months"), val = private$.formatNum(240, 0)),
                    jmvcore::format(.("{val} months"), val = private$.formatNum(plot_valid$StatShelf, 1))
                )

                p <- p + ggplot2::geom_segment(
                    data = plot_valid,
                    ggplot2::aes(x = 0, xend = PlotShelf, y = Batch, yend = Batch),
                    linewidth = 1.2, color = tc$fg
                ) +
                ggplot2::geom_point(
                    data = plot_valid,
                    ggplot2::aes(x = PlotShelf, color = Status),
                    size = 4.5
                ) +
                ggplot2::geom_text(
                    data = plot_valid,
                    ggplot2::aes(x = PlotShelf, label = LabelText),
                    hjust = -0.2, size = 3.5, fontface = "bold", color = tc$fg
                )
            }

            if (nrow(na_df) > 0) {
                p <- p + ggplot2::geom_point(
                    data = na_df,
                    ggplot2::aes(x = 0),
                    color = muted_col, size = 4.0, shape = 4, stroke = 1.5
                ) +
                ggplot2::geom_text(
                    data = na_df,
                    ggplot2::aes(x = 0, label = paste0("  ", .("[Undetermined]"))),
                    hjust = 0, size = 3.3, fontface = "italic", color = muted_col
                )
            }

            # Reference line 1: Observed duration
            p <- p + ggplot2::geom_vline(xintercept = t_dur, linetype = "dotted", color = muted_col, linewidth = 0.9) +
                ggplot2::annotate(
                    "text", x = t_dur, y = Inf,
                    label = jmvcore::format(.("Observed: {val} months"), val = private$.formatNum(t_dur, 1)),
                    vjust = 1.5, hjust = 1.05, color = muted_col, size = 3.2
                )

            # Proposed shelf life marker
            propVal <- state$proposedShelfLife
            if (!is.null(propVal) && !is.na(propVal) && propVal > 0) {
                p <- p + ggplot2::geom_vline(xintercept = propVal, linetype = "dotted", color = lim_col, linewidth = 0.95) +
                    ggplot2::annotate(
                        "text", x = propVal, y = Inf,
                        label = jmvcore::format(.("Target: {val} mo"), val = private$.formatNum(propVal, 1)),
                        vjust = 3.2, hjust = -0.05, color = lim_col, size = 3.2, fontface = "bold"
                    )
            }

            # Reference line 2: Extrapolation Cap (when extrapCap > t_dur and finite)
            if (!is.na(extrapCap) && !is.infinite(extrapCap) && extrapCap > t_dur) {
                p <- p + ggplot2::geom_vline(xintercept = extrapCap, linetype = "dashed", color = cap_col, linewidth = 0.9) +
                    ggplot2::annotate(
                        "text", x = extrapCap, y = Inf,
                        label = jmvcore::format(.("Extrapolation Cap: {cap} months"), cap = private$.formatNum(extrapCap, 1)),
                        vjust = 1.5, hjust = -0.05, color = cap_col, size = 3.2
                    )
            }

            # Reference line 3: Permitted Shelf Life
            if (!is.na(ov_ich) && !is.infinite(ov_ich) && ov_ich > 0) {
                p <- p + ggplot2::geom_vline(xintercept = ov_ich, linetype = "solid", color = perm_col, linewidth = 1.1) +
                    ggplot2::annotate(
                        "text", x = ov_ich, y = -Inf,
                        label = jmvcore::format(.("Permitted Shelf Life: {val} months"), val = private$.formatNum(ov_ich, 1)),
                        vjust = -0.8, hjust = -0.05, color = perm_col, fontface = "bold", size = 3.5
                    )
            }

            p <- p + ggplot2::coord_cartesian(xlim = c(0, max_x), clip = "off")

            lim_info <- if (extrapActive) {
                .("Capped by extrapolation rule")
            } else if (!is.null(b_lim) && !is.na(b_lim)) {
                jmvcore::format(.("Limiting Batch: {batch}"), batch = b_lim)
            } else ""

            sub_text <- if (!is.na(ov_ich)) {
                if (length(batchLevels) > 1 && nzchar(lim_info)) {
                    jmvcore::format(
                        .("Permitted Shelf Life: {val} months  |  {lim}"),
                        val = private$.formatNum(ov_ich, 1),
                        lim = lim_info
                    )
                } else {
                    jmvcore::format(
                        .("Permitted Shelf Life: {val} months"),
                        val = private$.formatNum(ov_ich, 1)
                    )
                }
            } else ""

            p <- p + ggplot2::labs(
                title = .("Shelf Life Comparison & Extrapolation Horizon (ICH Q1E)"),
                subtitle = sub_text,
                x = .("Shelf Life (months)"),
                y = batchName,
                color = ""
            ) +
            ggplot2::scale_color_manual(
                name = "",
                values = stats::setNames(c(lim_col, other_col), c(lim_label, other_label)),
                drop = FALSE
            )

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = TRUE,
                base_size = 12,
                extra = ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 13),
                    plot.subtitle = ggplot2::element_text(size = 10.5, margin = ggplot2::margin(b = 10)),
                    legend.position = "bottom",
                    legend.direction = "horizontal",
                    legend.box = "horizontal",
                    legend.justification = "center",
                    panel.grid.minor = ggplot2::element_blank(),
                    plot.margin = ggplot2::margin(t = 8, r = 25, b = 8, l = 8)
                )
            )

            print(p)
            TRUE
        },

        .facetPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tc <- private$.themeColors(theme)
            fit_col <- private$.getPaletteColors(1L, theme)[1]
            ref_line_col <- ggplot2::alpha(tc$fg, 0.55)

            obs_df   <- state$obs_df
            pred_df  <- state$pred_df
            specType <- state$specType
            lsl      <- state$lsl
            usl      <- state$usl
            depName  <- state$depName
            timeName <- state$timeName
            shelf_df <- state$shelf_batch_df
            confLevel <- if (!is.null(state$confLevel)) state$confLevel else 0.95

            p <- ggplot2::ggplot(obs_df, ggplot2::aes(x = Time, y = Y)) +
                ggplot2::geom_point(color = tc$fg, size = 2.2, alpha = 0.8) +
                ggplot2::geom_line(data = pred_df, ggplot2::aes(x = Time, y = Fit), color = fit_col, linewidth = 0.95)

            # Subtle ribbon + clear dashed lines for confidence bounds
            if (specType == "lower") {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Lower, ymax = Fit),
                        fill = fit_col, alpha = 0.12, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Lower),
                        color = fit_col, linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    )
            } else if (specType == "upper") {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Fit, ymax = Upper),
                        fill = fit_col, alpha = 0.12, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Upper),
                        color = fit_col, linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    )
            } else {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Lower, ymax = Upper),
                        fill = fit_col, alpha = 0.12, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Lower),
                        color = fit_col, linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Upper),
                        color = fit_col, linetype = "dashed", linewidth = 0.75, inherit.aes = FALSE
                    )
            }

            # Specification lines
            if (specType %in% c("lower", "both") && !is.null(lsl)) {
                p <- p + ggplot2::geom_hline(yintercept = lsl, linetype = "dashed", color = ref_line_col, linewidth = 0.75)
            }
            if (specType %in% c("upper", "both") && !is.null(usl)) {
                p <- p + ggplot2::geom_hline(yintercept = usl, linetype = "dashed", color = ref_line_col, linewidth = 0.75)
            }

            # Individual batch shelf life vertical lines in each facet
            if (!is.null(shelf_df) && nrow(shelf_df) > 0) {
                valid_sl <- shelf_df[!is.na(shelf_df$StatShelf) & is.finite(shelf_df$StatShelf) & shelf_df$StatShelf > 0, , drop = FALSE]
                if (nrow(valid_sl) > 0) {
                    p <- p +
                        ggplot2::geom_vline(
                            data = valid_sl, ggplot2::aes(xintercept = StatShelf),
                            linetype = "dashed", color = ref_line_col, linewidth = 0.75, inherit.aes = FALSE
                        ) +
                        ggplot2::geom_text(
                            data = valid_sl,
                            ggplot2::aes(x = StatShelf, y = Inf, label = paste0("SL = ", private$.formatNum(StatShelf, 1))),
                            vjust = 1.4, hjust = 0.5, size = 3.2, color = tc$fg, inherit.aes = FALSE
                        )
                }
            }

            p <- p + ggplot2::facet_wrap(~ Batch, scales = "fixed") +
                ggplot2::labs(
                    title = .("Individual Batch Stability Trajectories (ICH Q1E)"),
                    subtitle = jmvcore::format(.("Observed data, regression fits, and {pct}% confidence bands per batch"), pct = round(confLevel * 100)),
                    x = timeName,
                    y = depName
                )

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = FALSE,
                base_size = 11,
                extra = ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 12.5),
                    plot.subtitle = ggplot2::element_text(size = 10, margin = ggplot2::margin(b = 8)),
                    strip.text = ggplot2::element_text(face = "bold", size = 10),
                    panel.grid.minor = ggplot2::element_blank()
                )
            )

            print(p)
            TRUE
        },

        .batchPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_n <- if (!is.null(state$nBatches) && state$nBatches >= 4L) state$nBatches else 4L
            pal_cols <- private$.getPaletteColors(pal_n, theme)
            ref_line_col <- ggplot2::alpha(tc$fg, 0.55)
            extrap_col <- pal_cols[3]
            inf_col <- pal_cols[2]

            batch <- state$batch
            batchColor <- if (!is.null(state$batchIndex) && !is.null(state$nBatches)) {
                pal_cols[state$batchIndex]
            } else if (!is.null(state$batchColor)) {
                state$batchColor
            } else {
                pal_cols[1]
            }
            obs_df       <- state$obs_df
            pred_df      <- state$pred_df
            specType     <- state$specType
            lsl          <- state$lsl
            usl          <- state$usl
            statShelf    <- state$statShelf
            ichShelf     <- state$ichShelf
            intercept    <- state$intercept
            slope        <- state$slope
            extrapActive <- isTRUE(state$extrapActive)
            timeName     <- state$timeName
            depName      <- state$depName
            confLevel    <- if (!is.null(state$confLevel)) state$confLevel else 0.95
            t_max_plot   <- if (!is.null(state$t_max_plot)) state$t_max_plot else max(pred_df$Time, na.rm = TRUE)

            pct_conf <- round(confLevel * 100)

            p <- ggplot2::ggplot() +
                ggplot2::geom_point(
                    data = obs_df,
                    ggplot2::aes(x = Time, y = Y),
                    color = batchColor, size = 2.8, alpha = 0.9
                ) +
                ggplot2::geom_line(
                    data = pred_df,
                    ggplot2::aes(x = Time, y = Fit, linetype = "fitted"),
                    color = batchColor, linewidth = 1.05
                )

            bound_lbl <- if (specType == "lower") {
                paste0(pct_conf, "% LB")
            } else if (specType == "upper") {
                paste0(pct_conf, "% UB")
            } else {
                paste0(pct_conf, "% CB")
            }

            if (specType == "lower") {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Lower, ymax = Fit),
                        fill = batchColor, alpha = 0.08, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Lower, linetype = "bound"),
                        color = batchColor, linewidth = 0.85
                    )
            } else if (specType == "upper") {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Fit, ymax = Upper),
                        fill = batchColor, alpha = 0.08, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Upper, linetype = "bound"),
                        color = batchColor, linewidth = 0.85
                    )
            } else {
                p <- p +
                    ggplot2::geom_ribbon(
                        data = pred_df, ggplot2::aes(x = Time, ymin = Lower, ymax = Upper),
                        fill = batchColor, alpha = 0.08, inherit.aes = FALSE
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Lower, linetype = "bound"),
                        color = batchColor, linewidth = 0.85
                    ) +
                    ggplot2::geom_line(
                        data = pred_df, ggplot2::aes(x = Time, y = Upper, linetype = "bound"),
                        color = batchColor, linewidth = 0.85
                    )
            }

            lt_values <- c("fitted" = "solid", "bound" = "dashed")
            lt_labels <- c("fitted" = .("Fitted Line"), "bound" = bound_lbl)
            p <- p + ggplot2::scale_linetype_manual(
                name = NULL,
                values = lt_values,
                labels = lt_labels,
                guide = ggplot2::guide_legend(override.aes = list(color = batchColor, linewidth = c(1.0, 0.85)))
            )

            x_max_val <- t_max_plot
            if (specType %in% c("lower", "both") && !is.null(lsl)) {
                p <- p +
                    ggplot2::geom_hline(yintercept = lsl, linetype = "dashed", color = ref_line_col, linewidth = 0.8) +
                    ggplot2::annotate(
                        "text", x = x_max_val, y = lsl, label = paste0(" LS = ", lsl),
                        hjust = 0, vjust = -0.4, size = 3.5, color = tc$fg, fontface = "bold"
                    )
            }
            if (specType %in% c("upper", "both") && !is.null(usl)) {
                p <- p +
                    ggplot2::geom_hline(yintercept = usl, linetype = "dashed", color = ref_line_col, linewidth = 0.8) +
                    ggplot2::annotate(
                        "text", x = x_max_val, y = usl, label = paste0(" US = ", usl),
                        hjust = 0, vjust = 1.3, size = 3.5, color = tc$fg, fontface = "bold"
                    )
            }

            has_shelf <- !is.null(statShelf) && !is.na(statShelf) && is.finite(statShelf) && statShelf > 0
            if (has_shelf) {
                p <- p +
                    ggplot2::geom_vline(xintercept = statShelf, linetype = "dashed", color = ref_line_col, linewidth = 0.8) +
                    ggplot2::annotate(
                        "text", x = statShelf, y = Inf,
                        label = jmvcore::format(.("Statistical SL = {val}"), val = private$.formatNum(statShelf, 1)),
                        vjust = 1.5, hjust = 0.5, size = 3.5, color = tc$fg
                    )

                if (extrapActive && !is.na(ichShelf) && is.finite(ichShelf) && ichShelf < statShelf) {
                    p <- p +
                        ggplot2::geom_vline(xintercept = ichShelf, linetype = "dotdash", color = extrap_col, linewidth = 0.85) +
                        ggplot2::annotate(
                            "text", x = ichShelf, y = -Inf,
                            label = jmvcore::format(.("ICH Permitted: {val} mo"), val = private$.formatNum(ichShelf, 1)),
                            vjust = -0.5, hjust = 1.05, size = 3.3, color = extrap_col, fontface = "bold"
                        )
                }
            } else if (!is.null(statShelf) && is.infinite(statShelf)) {
                p <- p + ggplot2::annotate(
                    "label", x = x_max_val * 0.5, y = Inf,
                    label = .("Shelf Life > 240 months"),
                    vjust = 1.8, size = 3.6, color = inf_col, fill = tc$bg
                )
            }

            spec_desc_items <- c()
            if (specType %in% c("lower", "both")) spec_desc_items <- c(spec_desc_items, .("LS = Lower Specification"))
            if (specType %in% c("upper", "both")) spec_desc_items <- c(spec_desc_items, .("US = Upper Specification"))
            spec_caption <- paste(spec_desc_items, collapse = ", ")

            trans_type <- if (!is.null(state$trans)) state$trans else "none"
            eq_str <- ""
            if (!is.na(intercept) && !is.na(slope)) {
                eq_body <- if (trans_type == "log") {
                    paste0(
                        depName, " = ",
                        private$.formatNum(intercept, 3), " \u00D7 exp(",
                        private$.formatNum(slope, 4), " ", timeName, ")"
                    )
                } else {
                    slope_sign <- if (slope >= 0) " + " else " - "
                    slope_val  <- abs(slope)
                    paste0(
                        depName, " = ",
                        private$.formatNum(intercept, 3), slope_sign,
                        private$.formatNum(slope_val, 4), " ", timeName
                    )
                }
                eq_str <- jmvcore::format(.("Equation for fitted line: {eq}"), eq = eq_body)
            }
            full_caption <- paste(c(spec_caption, eq_str)[c(spec_caption, eq_str) != ""], collapse = "\n")

            p <- p +
                ggplot2::labs(
                    title = jmvcore::format(.("Shelf Life Plot for Batch {batch}"), batch = batch),
                    x = timeName,
                    y = depName,
                    caption = full_caption
                ) +
                ggplot2::coord_cartesian(clip = "off", xlim = c(0, x_max_val * 1.08))

            leg_pos <- if (utils::packageVersion("ggplot2") >= "3.5.0") {
                list(legend.position = "inside", legend.position.inside = c(0.90, 0.88))
            } else {
                list(legend.position = c(0.90, 0.88))
            }
            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = FALSE,
                base_size = 11,
                extra = do.call(ggplot2::theme, c(leg_pos, list(
                    plot.title = ggplot2::element_text(face = "bold", size = 13, hjust = 0.5, margin = ggplot2::margin(b = 10)),
                    plot.caption = ggplot2::element_text(hjust = 0, size = 9.5, face = "italic", margin = ggplot2::margin(t = 10)),
                    legend.background = ggplot2::element_rect(fill = ggplot2::alpha(tc$bg, 0.85), color = NA),
                    legend.key = ggplot2::element_rect(fill = ggplot2::alpha(tc$bg, 0.85), color = NA),
                    legend.text = ggplot2::element_text(size = 9.5),
                    panel.grid.minor = ggplot2::element_blank()
                )))
            )

            print(p)
            TRUE
        },

        .ratePlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(2L, theme)
            zero_col <- ggplot2::alpha(tc$fg, 0.55)
            pooled_col <- pal_cols[2]

            df_rates  <- state$df_rates
            cs_slope  <- state$cs_slope
            cs_low    <- state$cs_low
            cs_upp    <- state$cs_upp
            p_slopes  <- state$p_slopes
            f_slopes  <- state$f_slopes
            alphaPool <- state$alphaPool
            confLevel <- if (!is.null(state$confLevel)) state$confLevel else 0.95
            k         <- state$k
            depName   <- state$depName
            timeName  <- state$timeName
            batchName <- state$batchName

            # Combine individual rates with pooled slope if k >= 2
            if (k >= 2 && !is.na(cs_slope)) {
                row_cs <- data.frame(
                    Batch = .("Pooled Slope"),
                    Slope = cs_slope,
                    Lower = cs_low,
                    Upper = cs_upp,
                    Type = .("Pooled slope"),
                    stringsAsFactors = FALSE
                )
                plot_data <- rbind(df_rates, row_cs)
                plot_data$Batch <- factor(plot_data$Batch, levels = rev(c(state$batchLevels, .("Pooled Slope"))))
            } else {
                plot_data <- df_rates
                plot_data$Batch <- factor(plot_data$Batch, levels = rev(state$batchLevels))
            }

            p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Slope, y = Batch, color = Type)) +
                ggplot2::geom_point(size = 3.5) +
                ggplot2::geom_errorbar(ggplot2::aes(xmin = Lower, xmax = Upper), orientation = "y", width = 0.25, linewidth = 0.8) +
                ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = zero_col)

            if (k >= 2 && !is.na(cs_slope)) {
                p <- p + ggplot2::geom_vline(xintercept = cs_slope, linetype = "dotted", color = pooled_col, linewidth = 0.7)
            }

            conf_pct <- if (!is.null(confLevel)) round(confLevel * 100) else 95
            subtitle_text <- if (k < 2) {
                jmvcore::format(.("Single batch degradation rate with {pct}% confidence interval"), pct = conf_pct)
            } else if (!is.na(p_slopes)) {
                pool_status <- if (p_slopes >= alphaPool) .("Slopes are poolable") else .("Slopes differ significantly")
                jmvcore::format(
                    .("Slopes ANCOVA Test: F = {f}, p {p} ({status})"),
                    f = private$.formatNum(f_slopes, 2),
                    p = private$.formatPText(p_slopes),
                    status = pool_status
                )
            } else {
                .("Degradation rates across evaluated batches")
            }

            p <- p + ggplot2::labs(
                title = jmvcore::format(.("Degradation Rates / Slopes Comparison ({pct}% CI)"), pct = conf_pct),
                subtitle = subtitle_text,
                x = jmvcore::format(.("Rate of Change ({dep} / {time})"), dep = depName, time = timeName),
                y = batchName,
                color = .("Type")
            )

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = FALSE,
                base_size = 12,
                extra = ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 13),
                    plot.subtitle = ggplot2::element_text(size = 10, margin = ggplot2::margin(b = 10)),
                    legend.position = "bottom",
                    legend.direction = "horizontal",
                    legend.box = "horizontal",
                    legend.justification = "center"
                )
            )

            print(p)
            TRUE
        },

        .predPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(4L, theme, skip_neutral = TRUE)
            fit_col  <- pal_cols[1]
            spec_col <- pal_cols[2]
            srl_col  <- pal_cols[3]
            sl_col   <- pal_cols[4]

            obs_df    <- state$obs_df
            df_env    <- state$df_env
            srl_lower <- state$srl_lower
            srl_upper <- state$srl_upper
            specType  <- state$specType
            lsl       <- state$lsl
            usl       <- state$usl
            ov_ich    <- state$ov_ich
            b_lim     <- state$b_lim
            b_target  <- state$b_target
            selectedModelCode <- state$selectedModelCode
            depName   <- state$depName
            timeName  <- state$timeName
            batchName <- state$batchName
            k         <- if (!is.null(state$k)) state$k else length(unique(obs_df$Batch))

            p <- ggplot2::ggplot(obs_df, ggplot2::aes(x = Time, y = Y)) +
                ggplot2::geom_point(ggplot2::aes(color = Batch), size = 2.2, alpha = 0.7)

            # Prediction interval ribbon (wider)
            if (specType == "lower") {
                p <- p + ggplot2::geom_ribbon(
                    data = df_env, ggplot2::aes(x = Time, ymin = PI_Low, ymax = Fit),
                    fill = fit_col, alpha = 0.16, inherit.aes = FALSE
                ) + ggplot2::geom_ribbon(
                    data = df_env, ggplot2::aes(x = Time, ymin = CI_Low, ymax = Fit),
                    fill = fit_col, alpha = 0.30, inherit.aes = FALSE
                )
            } else if (specType == "upper") {
                p <- p + ggplot2::geom_ribbon(
                    data = df_env, ggplot2::aes(x = Time, ymin = Fit, ymax = PI_Upp),
                    fill = fit_col, alpha = 0.16, inherit.aes = FALSE
                ) + ggplot2::geom_ribbon(
                    data = df_env, ggplot2::aes(x = Time, ymin = Fit, ymax = CI_Upp),
                    fill = fit_col, alpha = 0.30, inherit.aes = FALSE
                )
            } else {
                p <- p + ggplot2::geom_ribbon(
                    data = df_env, ggplot2::aes(x = Time, ymin = PI_Low, ymax = PI_Upp),
                    fill = fit_col, alpha = 0.16, inherit.aes = FALSE
                ) + ggplot2::geom_ribbon(
                    data = df_env, ggplot2::aes(x = Time, ymin = CI_Low, ymax = CI_Upp),
                    fill = fit_col, alpha = 0.30, inherit.aes = FALSE
                )
            }

            p <- p + ggplot2::geom_line(data = df_env, ggplot2::aes(x = Time, y = Fit), color = fit_col, linewidth = 1.0)

            # Specification limit lines
            if (specType %in% c("lower", "both") && !is.null(lsl)) {
                p <- p + ggplot2::geom_hline(yintercept = lsl, linetype = "solid", color = spec_col, linewidth = 0.85)
            }
            if (specType %in% c("upper", "both") && !is.null(usl)) {
                p <- p + ggplot2::geom_hline(yintercept = usl, linetype = "solid", color = spec_col, linewidth = 0.85)
            }

            # Draw SRL lines
            if (!is.null(srl_lower) && is.finite(srl_lower)) {
                p <- p + ggplot2::geom_hline(
                    yintercept = srl_lower, linetype = "dashed", color = srl_col, linewidth = 0.85
                ) + ggplot2::annotate(
                    "text", x = 0, y = srl_lower,
                    label = jmvcore::format(.("Lower SRL: {val}"), val = private$.formatNum(srl_lower, 2)),
                    hjust = -0.05, vjust = -0.5, size = 3.2, color = srl_col
                )
            }
            if (!is.null(srl_upper) && is.finite(srl_upper)) {
                p <- p + ggplot2::geom_hline(
                    yintercept = srl_upper, linetype = "dashed", color = srl_col, linewidth = 0.85
                ) + ggplot2::annotate(
                    "text", x = 0, y = srl_upper,
                    label = jmvcore::format(.("Upper SRL: {val}"), val = private$.formatNum(srl_upper, 2)),
                    hjust = -0.05, vjust = 1.3, size = 3.2, color = srl_col
                )
            }

            # Mark Permitted Shelf Life
            if (!is.na(ov_ich) && !is.infinite(ov_ich) && ov_ich > 0) {
                p <- p + ggplot2::geom_vline(
                    xintercept = ov_ich, linetype = "longdash", color = sl_col, linewidth = 1.0
                ) + ggplot2::annotate(
                    "label", x = ov_ich, y = -Inf,
                    label = jmvcore::format(.("Shelf Life: {val} months"), val = private$.formatNum(ov_ich, 1)),
                    vjust = -0.4, hjust = 1.05, fill = tc$bg, color = sl_col, fontface = "bold", size = 3.6,
                    label.padding = ggplot2::unit(0.2, "lines"), label.r = ggplot2::unit(0.15, "lines")
                )
            }

            srl_sub <- c()
            if (!is.null(srl_lower) && is.finite(srl_lower)) srl_sub <- c(srl_sub, jmvcore::format(.("Lower SRL: {val}"), val = private$.formatNum(srl_lower, 1)))
            if (!is.null(srl_upper) && is.finite(srl_upper)) srl_sub <- c(srl_sub, jmvcore::format(.("Upper SRL: {val}"), val = private$.formatNum(srl_upper, 1)))

            batch_desc <- if (k < 2) {
                .("Single batch linear regression")
            } else if (selectedModelCode == 3) {
                .("Common line across batches")
            } else if (!is.null(b_lim) && !is.na(b_lim) && nzchar(b_lim)) {
                jmvcore::format(.("Limiting Batch: {batch}"), batch = b_lim)
            } else if (!is.null(b_target) && !is.na(b_target) && nzchar(b_target)) {
                jmvcore::format(.("Evaluated Batch: {batch}"), batch = b_target)
            } else {
                ""
            }

            sub_parts <- c(
                batch_desc,
                if (!is.na(ov_ich) && is.finite(ov_ich)) jmvcore::format(.("Permitted Shelf Life: {val} months"), val = private$.formatNum(ov_ich, 1)) else "",
                if (length(srl_sub) > 0) paste(srl_sub, collapse = ", ") else ""
            )

            p <- p + ggplot2::labs(
                title = .("Prediction Intervals & Shelf-Life Release Limits (SRL) (ICH Q1E)"),
                subtitle = paste(sub_parts[nzchar(sub_parts)], collapse = "  |  "),
                x = timeName,
                y = depName,
                color = batchName
            )

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = FALSE,
                base_size = 12,
                extra = ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 13),
                    plot.subtitle = ggplot2::element_text(size = 10.5, margin = ggplot2::margin(b = 10)),
                    legend.position = "bottom",
                    legend.direction = "horizontal",
                    legend.box = "horizontal",
                    legend.justification = "center",
                    panel.grid.minor = ggplot2::element_blank()
                )
            )

            print(p)
            TRUE
        },

        .diagPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$df_diag)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(4L, theme, skip_neutral = TRUE)

            df_diag  <- state$df_diag
            timeName <- if (!is.null(state$timeName)) state$timeName else "Time"
            depName  <- if (!is.null(state$depName)) state$depName else "Residuals"

            p1 <- ggplot2::ggplot(df_diag, ggplot2::aes(x = Fitted, y = Residuals)) +
                ggplot2::geom_point(color = tc$fg, alpha = 0.75, size = 2) +
                ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = pal_cols[2]) +
                ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = pal_cols[1], linewidth = 0.8) +
                ggplot2::labs(title = .("Residuals vs Fitted"), x = .("Fitted values"), y = .("Residuals"))

            p2 <- ggplot2::ggplot(df_diag, ggplot2::aes(sample = StdResiduals)) +
                ggplot2::stat_qq(color = tc$fg, alpha = 0.75, size = 2) +
                ggplot2::stat_qq_line(color = pal_cols[2], linewidth = 0.8) +
                ggplot2::labs(title = .("Normal Q-Q"), x = .("Theoretical Quantiles"), y = .("Standardized Residuals"))

            p3 <- ggplot2::ggplot(df_diag, ggplot2::aes(x = Time, y = Residuals)) +
                ggplot2::geom_point(color = tc$fg, alpha = 0.75, size = 2) +
                ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = pal_cols[2]) +
                ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = pal_cols[3], linewidth = 0.8) +
                ggplot2::labs(title = .("Residuals vs Time"), x = timeName, y = .("Residuals"))

            p4 <- ggplot2::ggplot(df_diag, ggplot2::aes(x = Fitted, y = SqrtAbsStdRes)) +
                ggplot2::geom_point(color = tc$fg, alpha = 0.75, size = 2) +
                ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = pal_cols[4], linewidth = 0.8) +
                ggplot2::labs(title = .("Scale-Location"), x = .("Fitted values"), y = .("\u221a|Standardized Residuals|"))

            diag_extra <- ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 11, hjust = 0.5))
            p1 <- private$.applyStabTheme(p1, ggtheme, has_manual_scales = FALSE, base_size = 10, extra = diag_extra)
            p2 <- private$.applyStabTheme(p2, ggtheme, has_manual_scales = FALSE, base_size = 10, extra = diag_extra)
            p3 <- private$.applyStabTheme(p3, ggtheme, has_manual_scales = FALSE, base_size = 10, extra = diag_extra)
            p4 <- private$.applyStabTheme(p4, ggtheme, has_manual_scales = FALSE, base_size = 10, extra = diag_extra)

            grid::grid.newpage()
            grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 2)))
            print(p1, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
            print(p2, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
            print(p3, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
            print(p4, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 2))
            TRUE
        },

        .populateMultiShelfTable = function(evaluatedAttrs, governingAttrName, minStatShelf, minIchShelf, governingBatch, failedAttrs = list()) {
            table <- self$results$multiShelfTable
            table$deleteRows()

            for (attrName in names(evaluatedAttrs)) {
                res <- evaluatedAttrs[[attrName]]
                aDef <- res$attrDef
                specText <- if (aDef$specType == "lower") {
                    paste0("\u2265 ", private$.formatNum(aDef$lsl, 2), " (LSL)")
                } else if (aDef$specType == "upper") {
                    paste0("\u2264 ", private$.formatNum(aDef$usl, 2), " (USL)")
                } else {
                    paste0(private$.formatNum(aDef$lsl, 2), " \u2013 ", private$.formatNum(aDef$usl, 2))
                }

                stat_s <- if (is.infinite(res$shelfResults$overallStatShelf)) NA_real_ else res$shelfResults$overallStatShelf
                ich_s  <- if (is.infinite(res$shelfResults$overallIchShelf)) res$shelfResults$extrapCap else res$shelfResults$overallIchShelf
                b_lim  <- res$shelfResults$limitingBatch

                is_gov <- (attrName == governingAttrName)
                statusText <- if (is.na(res$shelfResults$overallStatShelf)) {
                    .("Undetermined")
                } else if (is.infinite(res$shelfResults$overallStatShelf)) {
                    .("Compliant (> 240 months)")
                } else if (is_gov) {
                    paste0("\u2605 ", .("Worst-Case Driver (Governing)"))
                } else {
                    .("Compliant")
                }

                table$addRow(rowKey = attrName, values = list(
                    attr = aDef$name,
                    spec = specText,
                    model = res$adoptedModelName,
                    limitingBatch = if (!is.null(b_lim) && !is.na(b_lim) && nzchar(b_lim)) jmvcore::format(.("Batch {batch}"), batch = b_lim) else "",
                    statShelf = stat_s,
                    ichShelf = ich_s,
                    status = statusText
                ))
                if (is.infinite(res$shelfResults$overallStatShelf)) {
                    table$addSymbol(rowKey = attrName, "statShelf", "> 240")
                }
            }

            for (fAttr in failedAttrs) {
                table$addRow(rowKey = paste0("_fail_", fAttr$name), values = list(
                    attr = fAttr$name,
                    spec = "",
                    model = .("Excluded"),
                    limitingBatch = "",
                    statShelf = NA_real_,
                    ichShelf = NA_real_,
                    status = paste0("<b>", .("Validation Failed"), "</b>")
                ))
            }

            allStatShelves <- sapply(evaluatedAttrs, function(x) x$shelfResults$overallStatShelf)
            ov_spec <- if (length(failedAttrs) > 0) .("Validation Incomplete") else if (any(is.na(allStatShelves))) .("Evaluation Incomplete") else .("All CQAs Met")
            ov_status <- if (length(failedAttrs) > 0) paste0("<b>", .("Undetermined (Validation Failed)"), "</b>") else if (any(is.na(allStatShelves))) paste0("<b>", .("Undetermined"), "</b>") else paste0("<b>", .("Governing Expiry Date"), "</b>")
            ov_model <- if (is.na(minStatShelf)) .("Undetermined") else .("Worst-Case Min")

            table$addRow(rowKey = "_overall_", values = list(
                attr = paste0("<b>", .("Overall Product Shelf Life"), "</b>"),
                spec = ov_spec,
                model = ov_model,
                limitingBatch = if (!is.null(governingBatch) && !is.na(governingBatch) && nzchar(governingBatch)) jmvcore::format(.("Batch {batch}"), batch = governingBatch) else "",
                statShelf = if (is.infinite(minStatShelf)) NA_real_ else minStatShelf,
                ichShelf = if (is.infinite(minIchShelf)) NA_real_ else minIchShelf,
                status = ov_status
            ))
            if (is.infinite(minStatShelf)) {
                table$addSymbol(rowKey = "_overall_", "statShelf", "> 240")
            }
        },

        .populateMultiBatchTable = function(evaluatedAttrs, batchLevels, minStatShelf) {
            table <- self$results$multiBatchTable
            table$deleteRows()

            attrNames <- names(evaluatedAttrs)
            allBatches <- if (isTRUE(evaluatedAttrs[[1]]$isMultifactor)) {
                unique(unlist(lapply(evaluatedAttrs, function(x) names(x$shelfResults$batchRows))))
            } else {
                unique(c(batchLevels, unlist(lapply(evaluatedAttrs, function(x) names(x$shelfResults$batchRows)))))
            }
            hasMissingBatch <- FALSE

            slot_map <- c(dep = "attr1", dep2 = "attr2", dep3 = "attr3", dep4 = "attr4", dep5 = "attr5")

            for (b in allBatches) {
                batch_label <- if (grepl(" @ ", b)) b else jmvcore::format(.("Batch {batch}"), batch = b)
                vals <- list(
                    batch = batch_label,
                    attr1 = NA_real_,
                    attr2 = NA_real_,
                    attr3 = NA_real_,
                    attr4 = NA_real_,
                    attr5 = NA_real_,
                    worstShelf = NA_real_,
                    limitingAttr = ""
                )
                bShelves <- c()
                bAttrNames <- c()

                for (aName in attrNames) {
                    res_a <- evaluatedAttrs[[aName]]
                    colKey <- slot_map[[res_a$attrDef$id]]
                    bRow <- res_a$shelfResults$batchRows[[b]]
                    b_raw <- if (!is.null(bRow) && !is.null(bRow$statShelf)) bRow$statShelf else NA_real_
                    if (is.infinite(b_raw)) {
                        b_val <- NA_real_
                        bShelves <- c(bShelves, 240)
                        bAttrNames <- c(bAttrNames, aName)
                    } else if (is.na(b_raw)) {
                        b_val <- NA_real_
                        hasMissingBatch <- TRUE
                    } else {
                        b_val <- b_raw
                        bShelves <- c(bShelves, b_val)
                        bAttrNames <- c(bAttrNames, aName)
                    }
                    if (!is.null(colKey)) vals[[colKey]] <- b_val
                }

                worst_b <- if (length(bShelves) > 0) min(bShelves) else NA_real_
                lim_attr_name <- if (!is.na(worst_b)) {
                    idx <- which(bShelves == worst_b)[1]
                    bAttrNames[idx]
                } else {
                    ""
                }
                vals$worstShelf <- if (!is.na(worst_b) && worst_b >= 240 && all(bShelves >= 240)) NA_real_ else worst_b
                vals$limitingAttr <- lim_attr_name

                table$addRow(rowKey = b, values = vals)

                for (aName in attrNames) {
                    res_a <- evaluatedAttrs[[aName]]
                    colKey <- slot_map[[res_a$attrDef$id]]
                    bRow <- res_a$shelfResults$batchRows[[b]]
                    b_raw <- if (!is.null(bRow) && !is.null(bRow$statShelf)) bRow$statShelf else NA_real_
                    if (is.infinite(b_raw) && !is.null(colKey)) {
                        table$addSymbol(rowKey = b, colKey, "> 240")
                    }
                }
                if (!is.na(worst_b) && worst_b >= 240 && all(bShelves >= 240)) {
                    table$addSymbol(rowKey = b, "worstShelf", "> 240")
                }
            }

            if (hasMissingBatch) {
                table$setNote("missing_batch_attr", .("Some batches were not tested or have incomplete data for certain attributes (shown blank)."))
            }

            globalAttrShelves <- sapply(evaluatedAttrs, function(x) x$shelfResults$overallStatShelf)
            validGlobal <- globalAttrShelves[!is.na(globalAttrShelves) & !is.infinite(globalAttrShelves)]
            lim_global_attr <- if (length(validGlobal) > 0 && !is.na(minStatShelf)) {
                idx <- which(globalAttrShelves == minStatShelf)[1]
                if (!is.na(idx)) attrNames[idx] else ""
            } else {
                ""
            }

            vals_min <- list(
                batch = paste0("<b>", .("Product Minimum"), "</b>"),
                attr1 = NA_real_,
                attr2 = NA_real_,
                attr3 = NA_real_,
                attr4 = NA_real_,
                attr5 = NA_real_,
                worstShelf = if (is.infinite(minStatShelf)) NA_real_ else minStatShelf,
                limitingAttr = paste0("<b>", lim_global_attr, "</b>")
            )
            for (aName in attrNames) {
                res_a <- evaluatedAttrs[[aName]]
                colKey <- slot_map[[res_a$attrDef$id]]
                val <- res_a$shelfResults$overallStatShelf
                if (is.infinite(val)) val <- NA_real_
                if (!is.null(colKey)) vals_min[[colKey]] <- val
            }
            table$addRow(rowKey = "_product_min_", values = vals_min)
        },

        .multiShelfPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$evaluatedAttrs)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(4L, theme, skip_neutral = TRUE)
            muted_col <- ggplot2::alpha(tc$fg, 0.65)
            lim_col <- pal_cols[2]
            other_col <- pal_cols[1]
            cap_col <- pal_cols[3]
            perm_col <- pal_cols[4]

            evaluatedAttrs    <- state$evaluatedAttrs
            governingAttrName <- state$governingAttrName
            minIchShelf       <- state$minIchShelf
            minStatShelf      <- state$minStatShelf
            governingBatch    <- state$governingBatch
            t_dur             <- state$t_dur
            extrapCap         <- state$extrapCap
            extrapActive      <- isTRUE(state$extrapActive)

            lim_label   <- .("Governing worst-case")
            other_label <- .("Other quality attributes")

            plotRows <- list()
            for (attrName in names(evaluatedAttrs)) {
                res_a  <- evaluatedAttrs[[attrName]]
                s_ich  <- res_a$shelfResults$overallIchShelf
                s_stat <- res_a$shelfResults$overallStatShelf
                b_lim  <- res_a$shelfResults$limitingBatch
                is_gov <- (attrName == governingAttrName)

                val <- if (!is.na(s_stat) && !is.infinite(s_stat)) s_stat else if (!is.na(s_ich) && !is.infinite(s_ich)) s_ich else NA

                attr_display <- if (!is.null(b_lim) && !is.na(b_lim) && nzchar(b_lim)) {
                    jmvcore::format(.("{attr} (Batch {batch})"), attr = attrName, batch = b_lim)
                } else {
                    attrName
                }

                plotRows[[length(plotRows) + 1]] <- data.frame(
                    Attribute   = attrName,
                    AttrDisplay = attr_display,
                    StatShelf   = val,
                    IchShelf    = s_ich,
                    IsGoverning = is_gov,
                    Status      = factor(ifelse(is_gov, lim_label, other_label), levels = c(lim_label, other_label)),
                    stringsAsFactors = FALSE
                )
            }
            df_plot <- do.call(rbind, plotRows)
            df_plot$AttrDisplay <- factor(df_plot$AttrDisplay, levels = rev(df_plot$AttrDisplay))

            valid_df <- df_plot[!is.na(df_plot$StatShelf), , drop = FALSE]
            na_df    <- df_plot[is.na(df_plot$StatShelf), , drop = FALSE]

            val_shelf <- valid_df$StatShelf
            max_stat  <- if (length(val_shelf) > 0) max(val_shelf, na.rm = TRUE) else t_dur
            max_ref   <- max(c(max_stat, t_dur, if (!is.null(extrapCap) && !is.na(extrapCap) && !is.infinite(extrapCap)) extrapCap else 0, if (!is.null(minIchShelf) && !is.na(minIchShelf) && !is.infinite(minIchShelf)) minIchShelf else 0), na.rm = TRUE)
            max_x     <- max_ref * 1.32

            p <- ggplot2::ggplot(df_plot, ggplot2::aes(y = AttrDisplay))

            if (nrow(valid_df) > 0) {
                plot_valid <- valid_df
                plot_valid$PlotShelf <- plot_valid$StatShelf
                plot_valid$LabelText <- jmvcore::format(.("{val} months"), val = private$.formatNum(plot_valid$StatShelf, 1))

                p <- p + ggplot2::geom_segment(
                    data = plot_valid,
                    ggplot2::aes(x = 0, xend = PlotShelf, y = AttrDisplay, yend = AttrDisplay),
                    linewidth = 1.2, color = tc$fg
                ) +
                ggplot2::geom_point(
                    data = plot_valid,
                    ggplot2::aes(x = PlotShelf, color = Status),
                    size = 4.5
                ) +
                ggplot2::geom_text(
                    data = plot_valid,
                    ggplot2::aes(x = PlotShelf, label = LabelText),
                    hjust = -0.2, size = 3.5, fontface = "bold", color = tc$fg
                )
            }

            if (nrow(na_df) > 0) {
                p <- p + ggplot2::geom_point(
                    data = na_df,
                    ggplot2::aes(x = 0),
                    color = muted_col, size = 4.0, shape = 4, stroke = 1.5
                ) +
                ggplot2::geom_text(
                    data = na_df,
                    ggplot2::aes(x = 0, label = paste0("  ", .("[Undetermined]"))),
                    hjust = 0, size = 3.3, fontface = "italic", color = muted_col
                )
            }

            # Reference line 1: Observed duration
            if (!is.null(t_dur) && !is.na(t_dur) && t_dur > 0) {
                p <- p + ggplot2::geom_vline(xintercept = t_dur, linetype = "dotted", color = muted_col, linewidth = 0.9) +
                    ggplot2::annotate(
                        "text", x = t_dur, y = Inf,
                        label = jmvcore::format(.("Observed: {val} months"), val = private$.formatNum(t_dur, 1)),
                        vjust = 1.5, hjust = 1.05, color = muted_col, size = 3.2
                    )
            }

            # Reference line 2: Extrapolation Cap (when extrapCap > t_dur and finite)
            if (!is.null(extrapCap) && !is.na(extrapCap) && !is.infinite(extrapCap) && extrapCap > t_dur) {
                p <- p + ggplot2::geom_vline(xintercept = extrapCap, linetype = "dashed", color = cap_col, linewidth = 0.9) +
                    ggplot2::annotate(
                        "text", x = extrapCap, y = Inf,
                        label = jmvcore::format(.("Extrapolation Cap: {cap} months"), cap = private$.formatNum(extrapCap, 1)),
                        vjust = 1.5, hjust = -0.05, color = cap_col, size = 3.2
                    )
            }

            # Reference line 3: Overall Permitted Shelf Life
            ov_shelf <- if (!is.null(minIchShelf) && !is.na(minIchShelf) && !is.infinite(minIchShelf)) minIchShelf else minStatShelf
            if (!is.null(ov_shelf) && !is.na(ov_shelf) && !is.infinite(ov_shelf) && ov_shelf > 0) {
                p <- p + ggplot2::geom_vline(xintercept = ov_shelf, linetype = "solid", color = perm_col, linewidth = 1.1) +
                    ggplot2::annotate(
                        "text", x = ov_shelf, y = -Inf,
                        label = jmvcore::format(.("Overall Permitted Shelf Life: {val} months"), val = private$.formatNum(ov_shelf, 1)),
                        vjust = -0.8, hjust = -0.05, color = perm_col, fontface = "bold", size = 3.5
                    )
            }

            p <- p + ggplot2::coord_cartesian(xlim = c(0, max_x), clip = "off")

            lim_cqa_text <- if (!is.null(governingBatch) && !is.na(governingBatch) && nzchar(governingBatch)) {
                jmvcore::format(.("Limiting CQA: {attr} (Batch {batch})"), attr = governingAttrName, batch = governingBatch)
            } else {
                jmvcore::format(.("Limiting CQA: {attr}"), attr = governingAttrName)
            }

            sub_text <- if (!is.null(ov_shelf) && !is.na(ov_shelf)) {
                paste0(
                    jmvcore::format(.("Overall Permitted Shelf Life: {val} months"), val = private$.formatNum(ov_shelf, 1)),
                    "  |  ",
                    lim_cqa_text
                )
            } else ""

            p <- p + ggplot2::labs(
                title = .("Multi-Attribute Shelf Life Comparison & Horizon Plot"),
                subtitle = sub_text,
                x = .("Shelf Life (months)"),
                y = .("Quality Attribute"),
                color = ""
            ) +
            ggplot2::scale_color_manual(
                name = "",
                values = stats::setNames(c(lim_col, other_col), c(lim_label, other_label)),
                drop = FALSE
            )

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = TRUE,
                base_size = 12,
                extra = ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 13),
                    plot.subtitle = ggplot2::element_text(size = 10.5, margin = ggplot2::margin(b = 10)),
                    legend.position = "bottom",
                    legend.direction = "horizontal",
                    legend.box = "horizontal",
                    legend.justification = "center",
                    panel.grid.minor = ggplot2::element_blank(),
                    plot.margin = ggplot2::margin(t = 8, r = 40, b = 8, l = 8)
                )
            )

            print(p)
            TRUE
        },

        .extractBaselineDegRate = function(governingRes, specType) {
            cf <- stats::coef(governingRes$chosenFit)
            raw_slp <- cf["Time"]
            if (governingRes$selectedModelCode == 1) {
                b_lim <- governingRes$shelfResults$limitingBatch
                sub_b <- if ("Cohort" %in% names(governingRes$dat) && b_lim %in% governingRes$dat$Cohort) {
                    governingRes$dat[governingRes$dat$Cohort == b_lim, , drop = FALSE]
                } else {
                    governingRes$dat[governingRes$dat$Batch == b_lim, , drop = FALSE]
                }
                if (nrow(sub_b) >= 2 && length(unique(sub_b$Time)) >= 2) {
                    raw_slp <- stats::coef(stats::lm(Y_trans ~ Time, data = sub_b))["Time"]
                }
            }
            if (specType %in% c("lower", "both")) -raw_slp else raw_slp
        },

        .fitTempDegradSlope = function(d_ti, governingRes, has_batch, b_lim) {
            if (governingRes$selectedModelCode == 1 && has_batch && !is.null(b_lim) && !is.na(b_lim) && b_lim %in% d_ti$Batch) {
                d_blim <- d_ti[d_ti$Batch == b_lim, ]
                if (nrow(d_blim) >= 2 && length(unique(d_blim$Time)) >= 2) {
                    return(stats::coef(stats::lm(Y_fit ~ Time, data = d_blim))["Time"])
                }
            }
            form_ti <- if (has_batch && length(unique(d_ti$Batch)) > 1) Y_fit ~ Batch + Time else Y_fit ~ Time
            stats::coef(stats::lm(form_ti, data = d_ti))["Time"]
        },

        .fitEmpiricalArrhenius = function(data, governingRes, timeName, batchName, tempVarName, arrhEa, specType, R_gas) {
            if (length(tempVarName) == 0 || !nzchar(tempVarName) || !(tempVarName %in% colnames(data))) {
                return(list(ok = TRUE, ea_use = arrhEa, ea_source_fitted = FALSE, emp_pts = NULL))
            }

            has_batch <- (length(batchName) > 0 && nzchar(batchName) && batchName %in% colnames(data))
            cols_to_extract <- if (has_batch) c(governingRes$attrDef$name, timeName, tempVarName, batchName) else c(governingRes$attrDef$name, timeName, tempVarName)
            sub_t <- jmvcore::naOmit(data[, cols_to_extract])
            if (has_batch) {
                colnames(sub_t) <- c("Y", "Time", "Temp", "Batch")
                sub_t$Batch <- as.factor(sub_t$Batch)
            } else {
                colnames(sub_t) <- c("Y", "Time", "Temp")
            }
            sub_t$Y <- as.numeric(sub_t$Y)
            sub_t$Time <- as.numeric(sub_t$Time)
            sub_t$Temp <- as.numeric(sub_t$Temp)

            if (any(!is.finite(sub_t$Temp)) || any(sub_t$Temp <= -273.15)) {
                private$.addNotice(
                    name = "arrh_temp_invalid_notice",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Model diagnostic warning"), ":</b> ",
                        .("Temperature variable must contain only finite numeric values above absolute zero (-273.15 °C).")
                    )
                )
                regTable <- self$results$arrhRegTable
                regTable$deleteRows()
                regTable$setNote("temp_invalid", .("Temperature variable contains non-finite or physically invalid values."))
                return(list(ok = FALSE))
            }

            trans_resp <- governingRes$attrDef$trans
            if (!is.null(trans_resp) && trans_resp == "log") {
                sub_t <- sub_t[sub_t$Y > 0, , drop = FALSE]
                sub_t$Y_fit <- log(sub_t$Y)
            } else {
                sub_t$Y_fit <- sub_t$Y
            }

            u_temps <- sort(unique(sub_t$Temp))
            valid_temps <- numeric()
            k_vals <- numeric()
            b_lim <- governingRes$shelfResults$limitingBatch

            for (u_t in u_temps) {
                d_ti <- sub_t[sub_t$Temp == u_t, ]
                if (nrow(d_ti) >= 2 && length(unique(d_ti$Time)) >= 2) {
                    s_ti <- private$.fitTempDegradSlope(d_ti, governingRes, has_batch, b_lim)
                    ki <- if (specType %in% c("lower", "both")) -s_ti else s_ti
                    if (!is.na(ki) && ki > 0) {
                        valid_temps <- c(valid_temps, u_t)
                        k_vals <- c(k_vals, ki)
                    }
                }
            }

            regTable <- self$results$arrhRegTable
            regTable$deleteRows()
            if (length(valid_temps) < 2) {
                regTable$setNote("insufficient_temps", .("At least 2 temperature groups with observed degradation are required to fit Arrhenius kinetics."))
                return(list(ok = TRUE, ea_use = arrhEa, ea_source_fitted = FALSE, emp_pts = NULL))
            }

            df_reg <- data.frame(ln_k = log(k_vals), inv_T = 1 / (valid_temps + 273.15))
            fit_reg <- stats::lm(ln_k ~ inv_T, data = df_reg)
            cf_reg <- stats::coef(fit_reg)
            se_reg <- summary(fit_reg)$coefficients
            df_res <- stats::df.residual(fit_reg)

            ea_fitted_kJ <- -cf_reg["inv_T"] * R_gas / 1000
            beta_0 <- cf_reg["(Intercept)"]

            calc_ci <- function(est, se) {
                if (df_res >= 1 && !is.na(se)) {
                    t_crit <- stats::qt(0.975, df = df_res)
                    c(est - t_crit * se, est + t_crit * se)
                } else {
                    c(NA_real_, NA_real_)
                }
            }

            se_ea <- if (nrow(se_reg) >= 2 && !is.nan(se_reg[2, 2])) se_reg[2, 2] * R_gas / 1000 else NA_real_
            t_ea  <- if (nrow(se_reg) >= 2 && !is.nan(se_reg[2, 3])) -se_reg[2, 3] else NA_real_
            p_ea  <- if (nrow(se_reg) >= 2 && !is.nan(se_reg[2, 4])) se_reg[2, 4] else NA_real_
            ea_ci <- calc_ci(ea_fitted_kJ, se_ea)

            se_b0 <- if (nrow(se_reg) >= 1 && !is.nan(se_reg[1, 2])) se_reg[1, 2] else NA_real_
            t_b0  <- if (nrow(se_reg) >= 1 && !is.nan(se_reg[1, 3])) se_reg[1, 3] else NA_real_
            p_b0  <- if (nrow(se_reg) >= 1 && !is.nan(se_reg[1, 4])) se_reg[1, 4] else NA_real_
            b0_ci <- calc_ci(beta_0, se_b0)

            regTable$addRow(rowKey = "Ea", values = list(
                param = .("Activation Energy (Ea, kJ/mol)"),
                est = ea_fitted_kJ, se = se_ea, t = t_ea, p = p_ea,
                ciLower = ea_ci[1], ciUpper = ea_ci[2]
            ))
            regTable$addRow(rowKey = "lnA", values = list(
                param = .("Pre-exponential factor (ln A)"),
                est = beta_0, se = se_b0, t = t_b0, p = p_b0,
                ciLower = b0_ci[1], ciUpper = b0_ci[2]
            ))
            regTable$setNote("r2_note", jmvcore::format(.("Coefficient of determination: R² = {r2}."), r2 = private$.formatNum(summary(fit_reg)$r.squared, 4)))

            dropped_temps <- setdiff(u_temps, valid_temps)
            regTable$setNote("dropped_temps_note", if (length(dropped_temps) > 0) {
                jmvcore::format(.("Temperature group(s) ({temps} °C) excluded from Arrhenius regression due to non-positive degradation rate."), temps = paste(dropped_temps, collapse = ", "))
            } else NULL)
            regTable$setNote("df0_note", if (df_res == 0) {
                .("Residual degrees of freedom is 0; statistical inference and confidence intervals cannot be evaluated.")
            } else NULL)

            ea_use <- arrhEa
            ea_source_fitted <- FALSE
            if (ea_fitted_kJ > 10 && ea_fitted_kJ < 300) {
                ea_use <- ea_fitted_kJ
                ea_source_fitted <- TRUE
                regTable$setNote("ea_out_of_range", NULL)
            } else {
                regTable$setNote("ea_out_of_range", jmvcore::format(
                    .("Fitted activation energy ({ea} kJ/mol) falls outside the plausible range (10–300 kJ/mol); falling back to specified Ea ({ea_spec} kJ/mol)."),
                    ea = private$.formatNum(ea_fitted_kJ, 1),
                    ea_spec = arrhEa
                ))
            }

            list(
                ok = TRUE, ea_use = ea_use, ea_source_fitted = ea_source_fitted,
                emp_pts = list(InvT = 1000 / (valid_temps + 273.15), ln_k = log(k_vals), TempC = valid_temps)
            )
        },

        .populateArrhZoneTable = function(
            arrhTempLong, arrhRhLong, arrhTempAcc, arrhRhAcc, arrhB,
            ea_use, ea_source_fitted, is_k_valid, is_shelf_valid,
            k_acc, shelf_acc, evalIsLong, extrapCap, R_gas
        ) {
            zones <- list(
                list(
                    name = jmvcore::format(.("Long-term Storage ({temp}°C / {rh}% RH)"), temp = arrhTempLong, rh = arrhRhLong),
                    temp = arrhTempLong, rh = arrhRhLong,
                    note = if (evalIsLong) .("Empirical Baseline (Study Condition)") else .("Target Registration Condition")
                ),
                list(name = .("Intermediate Condition (Zone IVa)"), temp = 30.0, rh = 65.0, note = .("Tropical Climates")),
                list(name = .("Hot & Humid Condition (Zone IVb)"), temp = 30.0, rh = 75.0, note = .("Extreme Climates")),
                list(name = .("Refrigerated Storage (Cold Chain)"), temp = 5.0, rh = 0.0, note = .("2°C – 8°C Protected")),
                list(
                    name = jmvcore::format(.("Accelerated Condition ({temp}°C / {rh}% RH)"), temp = arrhTempAcc, rh = arrhRhAcc),
                    temp = arrhTempAcc, rh = arrhRhAcc,
                    note = if (evalIsLong) .("Accelerated Stress Condition") else .("Empirical Baseline (Study Condition)")
                )
            )

            arrhTable <- self$results$arrhTable
            arrhTable$deleteRows()
            arrhTable$setNote("ea_source", if (ea_source_fitted) {
                jmvcore::format(.("Projections use empirically fitted activation energy Ea = {ea} kJ/mol from multi-temperature regression."), ea = private$.formatNum(ea_use, 1))
            } else {
                jmvcore::format(.("Projections use user-specified activation energy Ea = {ea} kJ/mol."), ea = private$.formatNum(ea_use, 1))
            })

            for (idx in seq_along(zones)) {
                zn <- zones[[idx]]
                if (is_k_valid) {
                    inv_diff <- (1 / (zn$temp + 273.15)) - (1 / (arrhTempAcc + 273.15))
                    af_i <- exp((ea_use * 1000 / R_gas) * inv_diff + arrhB * (arrhRhAcc - zn$rh))
                    rate_i <- k_acc / af_i
                    if (is_shelf_valid) {
                        raw_pred_sl_i <- if (is.infinite(shelf_acc)) Inf else shelf_acc * af_i
                        if (!is.na(extrapCap) && is.finite(extrapCap) && (is.infinite(raw_pred_sl_i) || raw_pred_sl_i > extrapCap)) {
                            pred_sl_i <- extrapCap
                            note_i <- paste0(zn$note, " \u2013 ", jmvcore::format(.("Capped by ICH Q1E extrapolation limit ({cap} months)"), cap = private$.formatNum(extrapCap, 1)))
                        } else {
                            pred_sl_i <- raw_pred_sl_i
                            note_i <- zn$note
                        }
                    } else {
                        pred_sl_i <- NA_real_
                        note_i <- .("Undetermined")
                    }
                } else {
                    af_i <- NA_real_; rate_i <- NA_real_; pred_sl_i <- NA_real_; note_i <- .("Undetermined")
                }

                arrhTable$addRow(rowKey = paste0("z_", idx), values = list(
                    zone = zn$name, temp = zn$temp, rh = zn$rh,
                    af = af_i, rate = rate_i, predShelf = pred_sl_i, extrapNote = note_i
                ))
            }
        },

        .populateArrhSensTable = function(
            arrhTempLong, arrhRhLong, arrhTempAcc, arrhRhAcc, arrhB,
            ea_use, is_k_valid, is_shelf_valid, base_shelf, evalIsLong, extrapCap, R_gas
        ) {
            sensTable <- self$results$arrhSensTable
            sensTable$deleteRows()

            tgt_temp <- if (evalIsLong) arrhTempAcc else arrhTempLong
            if (is.function(sensTable$getColumn)) {
                col_pred <- sensTable$getColumn("predShelf")
                if (!is.null(col_pred) && is.function(col_pred$setTitle)) {
                    col_pred$setTitle(jmvcore::format(.("Predicted Shelf Life at {temp}°C (months)"), temp = tgt_temp))
                }
                col_af <- sensTable$getColumn("af")
                if (!is.null(col_af) && is.function(col_af$setTitle)) {
                    col_af$setTitle(jmvcore::format(.("Acceleration Factor ({t1}°C vs {t2}°C)"), t1 = arrhTempAcc, t2 = arrhTempLong))
                }
            }

            ea_values <- sort(unique(c(50.0, 60.0, 70.0, 80.0, 83.14, 90.0, 100.0, 110.0, 120.0, round(ea_use, 2))))
            inv_diff_25 <- (1 / (arrhTempLong + 273.15)) - (1 / (arrhTempAcc + 273.15))
            rh_diff_25  <- arrhRhAcc - arrhRhLong

            for (idx in seq_along(ea_values)) {
                ea_val <- ea_values[idx]
                if (is_k_valid && is_shelf_valid) {
                    af_val <- exp((ea_val * 1000 / R_gas) * inv_diff_25 + arrhB * rh_diff_25)
                    raw_pred <- if (is.infinite(base_shelf)) Inf else if (evalIsLong) base_shelf / af_val else base_shelf * af_val
                    pred_val <- if (!is.na(extrapCap) && is.finite(extrapCap) && (is.infinite(raw_pred) || raw_pred > extrapCap)) extrapCap else raw_pred
                } else {
                    af_val <- NA_real_; pred_val <- NA_real_
                }

                risk_text <- if (ea_val <= 60) {
                    .("Highly Conservative (Low thermal sensitivity)")
                } else if (ea_val < 80) {
                    .("Moderately Conservative")
                } else if (abs(ea_val - 83.14) < 1.0) {
                    .("Consensus Benchmark (20 kcal/mol)")
                } else if (ea_val <= 100) {
                    .("Standard Activation Energy")
                } else {
                    .("Optimistic (High thermal sensitivity)")
                }
                if (abs(ea_val - ea_use) < 0.05) {
                    risk_text <- jmvcore::format(.("{assessment} [In use]"), assessment = risk_text)
                }

                sensTable$addRow(rowKey = paste0("ea_", idx), values = list(
                    ea = ea_val, af = af_val, predShelf = pred_val, assessment = risk_text
                ))
            }
        },

        .runArrhenius = function(
            governingRes, data, timeName, batchName, tempVarName,
            arrhEa, arrhTempAcc, arrhRhAcc, arrhTempLong, arrhRhLong, arrhB, showArrhSens,
            evalIsLong = FALSE, extrapCap = Inf
        ) {
            if (!is.finite(arrhTempAcc) || arrhTempAcc <= -273.15 || !is.finite(arrhTempLong) || arrhTempLong <= -273.15) {
                private$.addNotice(
                    name = "arrh_manual_temp_invalid",
                    type = jmvcore::NoticeType$ERROR,
                    content = paste0(
                        "<b>", .("Input error"), ":</b> ",
                        .("Specified storage temperatures must be finite numbers above absolute zero (-273.15 °C).")
                    )
                )
                self$results$arrhTable$deleteRows()
                self$results$arrhRegTable$deleteRows()
                self$results$arrhSensTable$deleteRows()
                return()
            }

            specType <- governingRes$attrDef$specType
            k_eval <- private$.extractBaselineDegRate(governingRes, specType)
            is_k_valid <- (!is.na(k_eval) && k_eval > 0)
            if (!is_k_valid) {
                private$.addNotice(
                    name = "arrh_k_invalid_notice",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Model diagnostic warning"), ":</b> ",
                        .("Arrhenius kinetics cannot be calculated because the estimated degradation rate is non-positive or undefined.")
                    )
                )
            }

            base_shelf <- governingRes$shelfResults$overallStatShelf
            is_shelf_valid <- (!is.na(base_shelf) && base_shelf > 0)
            if (is.na(base_shelf)) {
                private$.addNotice(
                    name = "arrh_shelf_invalid_notice",
                    type = jmvcore::NoticeType$WARNING,
                    content = paste0(
                        "<b>", .("Model diagnostic warning"), ":</b> ",
                        .("Arrhenius projected shelf life cannot be calculated because the baseline shelf life is undetermined.")
                    )
                )
            }

            R_gas <- 8.314462618
            emp <- private$.fitEmpiricalArrhenius(data, governingRes, timeName, batchName, tempVarName, arrhEa, specType, R_gas)
            if (!isTRUE(emp$ok)) return()

            ea_use <- emp$ea_use
            inv_diff_nom <- (1 / (arrhTempLong + 273.15)) - (1 / (arrhTempAcc + 273.15))
            af_long_nominal <- exp((ea_use * 1000 / R_gas) * inv_diff_nom + arrhB * (arrhRhAcc - arrhRhLong))

            k_acc <- if (is_k_valid) (if (evalIsLong) k_eval * af_long_nominal else k_eval) else NA_real_
            shelf_acc <- if (is_shelf_valid && is_k_valid) {
                if (evalIsLong) (if (is.infinite(base_shelf)) Inf else base_shelf / af_long_nominal) else base_shelf
            } else {
                NA_real_
            }

            private$.populateArrhZoneTable(
                arrhTempLong, arrhRhLong, arrhTempAcc, arrhRhAcc, arrhB,
                ea_use, emp$ea_source_fitted, is_k_valid, is_shelf_valid,
                k_acc, shelf_acc, evalIsLong, extrapCap, R_gas
            )

            if (showArrhSens) {
                private$.populateArrhSensTable(
                    arrhTempLong, arrhRhLong, arrhTempAcc, arrhRhAcc, arrhB,
                    ea_use, is_k_valid, is_shelf_valid, base_shelf, evalIsLong, extrapCap, R_gas
                )
            }

            y0_val <- if (!is.null(governingRes$dat) && !is.null(governingRes$dat$Y)) {
                mean(governingRes$dat$Y[governingRes$dat$Time == min(governingRes$dat$Time)], na.rm = TRUE)
            } else if (specType %in% c("lower", "both")) 100.0 else 0.0

            arrhState <- list(
                k_acc = k_acc, base_shelf = base_shelf, shelf_acc = shelf_acc, y0_val = y0_val,
                arrhEa = ea_use, arrhTempAcc = arrhTempAcc, arrhRhAcc = arrhRhAcc,
                arrhTempLong = arrhTempLong, arrhRhLong = arrhRhLong, arrhB = arrhB,
                governingAttrName = governingRes$attrDef$name, specType = specType,
                trans = governingRes$attrDef$trans, lsl_val = governingRes$attrDef$lsl,
                usl_val = governingRes$attrDef$usl, emp_pts = emp$emp_pts
            )
            self$results$arrhPlot$setState(arrhState)
            self$results$arrhTrajPlot$setState(arrhState)
        },

        .arrhPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$arrhEa)) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(4L, theme, skip_neutral = TRUE)

            Ea <- state$arrhEa
            k_acc <- state$k_acc
            T_acc <- state$arrhTempAcc
            R_gas <- 8.314462618

            T_long <- if (!is.null(state$arrhTempLong)) state$arrhTempLong else 25
            emp_temps <- if (!is.null(state$emp_pts) && length(state$emp_pts$TempC) > 0) state$emp_pts$TempC else numeric(0)
            all_temps <- c(0, 50, T_acc, T_long, 30, 5, emp_temps)
            t_min_c <- floor(min(all_temps, na.rm = TRUE) / 5) * 5
            t_max_c <- ceiling(max(all_temps, na.rm = TRUE) / 5) * 5
            t_c_seq <- seq(t_min_c, t_max_c, by = 1)
            t_k_seq <- t_c_seq + 273.15
            inv_T   <- 1000 / t_k_seq

            ln_k_seq  <- log(k_acc) - (Ea * 1000 / R_gas) * (1 / t_k_seq - 1 / (T_acc + 273.15))

            df_line <- data.frame(InvT = inv_T, ln_k = ln_k_seq, TempC = t_c_seq)

            key_pts <- data.frame(
                TempC = c(T_acc, 30, T_long, 5),
                Condition = c(
                    jmvcore::format(.("{temp}°C Accelerated"), temp = T_acc),
                    .("30°C Intermediate"),
                    jmvcore::format(.("{temp}°C Long-term"), temp = T_long),
                    .("5°C Refrigerated")
                ),
                Color = pal_cols[seq_len(4)],
                stringsAsFactors = FALSE
            )
            key_pts$InvT <- 1000 / (key_pts$TempC + 273.15)
            key_pts$ln_k <- log(k_acc) - (Ea * 1000 / R_gas) * (1 / (key_pts$TempC + 273.15) - 1 / (T_acc + 273.15))

            p <- ggplot2::ggplot(df_line, ggplot2::aes(x = InvT, y = ln_k)) +
                ggplot2::geom_line(color = tc$fg, linewidth = 1.1)

            if (!is.null(state$emp_pts) && length(state$emp_pts$InvT) > 0) {
                emp_df <- data.frame(
                    InvT = state$emp_pts$InvT,
                    ln_k = state$emp_pts$ln_k,
                    TempC = state$emp_pts$TempC
                )
                p <- p + ggplot2::geom_point(
                    data = emp_df,
                    ggplot2::aes(x = InvT, y = ln_k),
                    shape = 1, size = 6, stroke = 1.3, color = tc$fg
                )
            }

            p <- p +
                ggplot2::geom_point(data = key_pts, ggplot2::aes(x = InvT, y = ln_k, color = Condition), size = 4) +
                ggplot2::geom_text(
                    data = key_pts,
                    ggplot2::aes(x = InvT, y = ln_k, label = paste0(TempC, "°C")),
                    vjust = -0.9, fontface = "bold", size = 3.5, color = tc$fg
                ) +
                ggplot2::scale_color_manual(values = stats::setNames(key_pts$Color, key_pts$Condition)) +
                ggplot2::labs(
                    title = .("Arrhenius Degradation Kinetics Plot"),
                    subtitle = paste0(
                        jmvcore::format(.("Activation Energy (Ea): {ea} kJ/mol"), ea = private$.formatNum(Ea, 2)),
                        "  |  ",
                        jmvcore::format(.("Baseline rate ({temp}°C): {rate} / month"), temp = T_acc, rate = private$.formatNum(k_acc, 4))
                    ),
                    x = .("1000 / T (1/K)  [Inverse Absolute Temperature]"),
                    y = .("ln(k)  [Log Degradation Rate]"),
                    color = ""
                )

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = TRUE,
                base_size = 12,
                extra = ggplot2::theme(
                    plot.title = ggplot2::element_text(size = 13, hjust = 0.5),
                    plot.subtitle = ggplot2::element_text(size = 10.5, hjust = 0.5, margin = ggplot2::margin(b = 10)),
                    legend.position = "bottom",
                    panel.grid.minor = ggplot2::element_blank()
                )
            )

            print(p)
            TRUE
        },

        .arrhTrajPlot = function(image, ggtheme = NULL, theme = NULL, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$arrhEa) || is.null(state$k_acc) || is.na(state$k_acc) || state$k_acc <= 0) return(FALSE)

            tc <- private$.themeColors(theme)
            pal_cols <- private$.getPaletteColors(4L, theme, skip_neutral = TRUE)

            Ea <- state$arrhEa
            k_acc <- state$k_acc
            T_acc <- state$arrhTempAcc
            RH_acc <- state$arrhRhAcc
            B_rh <- state$arrhB
            base_shelf <- state$base_shelf
            shelf_acc <- if (!is.null(state$shelf_acc)) state$shelf_acc else base_shelf
            specType <- state$specType
            lsl_val <- state$lsl_val
            usl_val <- state$usl_val
            attrName <- state$governingAttrName
            R_gas <- 8.314462618

            T_long <- if (!is.null(state$arrhTempLong)) state$arrhTempLong else 25
            RH_long <- if (!is.null(state$arrhRhLong)) state$arrhRhLong else 60
            conds <- list(
                list(label = jmvcore::format(.("{temp}°C / {rh}% RH (Accelerated)"), temp = T_acc, rh = RH_acc), temp = T_acc, rh = RH_acc, color = pal_cols[1]),
                list(label = .("30°C / 65% RH (Intermediate)"), temp = 30, rh = 65, color = pal_cols[2]),
                list(label = jmvcore::format(.("{temp}°C / {rh}% RH (Long-term)"), temp = T_long, rh = RH_long), temp = T_long, rh = RH_long, color = pal_cols[3]),
                list(label = .("5°C Refrigerated"), temp = 5, rh = 0, color = pal_cols[4])
            )

            is_lower <- specType %in% c("lower", "both")
            trans_type <- if (!is.null(state$trans)) state$trans else "none"

            y0 <- if (!is.null(state$y0_val) && !is.na(state$y0_val) && is.finite(state$y0_val)) {
                state$y0_val
            } else if (is_lower) {
                if (!is.null(lsl_val) && !is.na(lsl_val)) lsl_val + k_acc * shelf_acc else 100
            } else {
                if (!is.null(usl_val) && !is.na(usl_val)) max(0, usl_val - k_acc * shelf_acc) else 0
            }

            max_time <- max(if (!is.na(shelf_acc) && is.finite(shelf_acc)) shelf_acc * 6 else 48, if (!is.na(base_shelf) && is.finite(base_shelf)) base_shelf * 1.5 else 48, 48)
            time_grid <- seq(0, max_time, length.out = 100)

            traj_list <- list()
            for (c_item in conds) {
                inv_diff <- (1 / (c_item$temp + 273.15)) - (1 / (T_acc + 273.15))
                rh_diff  <- RH_acc - c_item$rh
                af <- exp((Ea * 1000 / R_gas) * inv_diff + B_rh * rh_diff)
                k_i <- if (!is.na(k_acc)) k_acc / af else 0
                if (trans_type == "log") {
                    y_traj <- if (is_lower) y0 * exp(-k_i * time_grid) else y0 * exp(k_i * time_grid)
                } else {
                    y_traj <- if (is_lower) y0 - k_i * time_grid else y0 + k_i * time_grid
                }

                traj_list[[length(traj_list) + 1]] <- data.frame(
                    Time = time_grid,
                    Concentration = y_traj,
                    Condition = c_item$label,
                    stringsAsFactors = FALSE
                )
            }
            df_traj <- do.call(rbind, traj_list)

            cond_labels <- sapply(conds, function(c) c$label)
            cond_colors <- stats::setNames(sapply(conds, function(c) c$color), cond_labels)
            df_traj$Condition <- factor(df_traj$Condition, levels = cond_labels)

            spec_line_col <- ggplot2::alpha(tc$fg, 0.7)
            p <- ggplot2::ggplot(df_traj, ggplot2::aes(x = Time, y = Concentration, color = Condition)) +
                ggplot2::geom_line(linewidth = 1.1)

            if (is_lower && !is.null(lsl_val) && !is.na(lsl_val)) {
                p <- p + ggplot2::geom_hline(yintercept = lsl_val, linetype = "dashed", color = spec_line_col, linewidth = 1)
            }
            if (!is_lower && !is.null(usl_val) && !is.na(usl_val)) {
                p <- p + ggplot2::geom_hline(yintercept = usl_val, linetype = "dashed", color = spec_line_col, linewidth = 1)
            }

            p <- p + ggplot2::labs(
                title = .("Projected Degradation Trajectories Across Storage Temperatures"),
                subtitle = jmvcore::format(
                    .("Predicted via Arrhenius kinetics for attribute: '{attr}'  |  Ea = {ea} kJ/mol"),
                    attr = attrName,
                    ea = private$.formatNum(Ea, 1)
                ),
                x = .("Storage Time (months)"),
                y = jmvcore::format(.("{attr} (Response Level)"), attr = attrName),
                color = ""
            ) +
            ggplot2::scale_color_manual(
                name = "",
                values = cond_colors
            ) +
            ggplot2::guides(color = ggplot2::guide_legend(nrow = 2, byrow = TRUE))

            p <- private$.applyStabTheme(
                p, ggtheme,
                has_manual_scales = TRUE,
                base_size = 12,
                extra = ggplot2::theme(
                    plot.title = ggplot2::element_text(size = 13, hjust = 0.5),
                    plot.subtitle = ggplot2::element_text(size = 10.5, hjust = 0.5, margin = ggplot2::margin(b = 10)),
                    legend.position = "bottom",
                    legend.direction = "horizontal",
                    panel.grid.minor = ggplot2::element_blank()
                )
            )

            print(p)
            TRUE
        }
    )
)
