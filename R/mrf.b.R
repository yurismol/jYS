# This file is a generated template, your changes will not be overwritten

mRFClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mRFClass",
    inherit = mRFBase,
    private = list(

        .init = function() {
            private$.initOutputs()
        },
        
        .initOutputs = function() {
            keys <- "predClass"
            titles <- .("Predicted Class")
            descriptions <- .("Random Forest Predicted Class")
            measureTypes <- "factor"
            self$results$predClass$set(keys, titles, descriptions, measureTypes)
            
            keys <- "predProb"
            titles <- .("Predicted Class Probability")
            descriptions <- .("Random Forest Predicted Class Probability (Max-Class)")
            measureTypes <- "continuous"
            self$results$predProb$set(keys, titles, descriptions, measureTypes)
        },
        
        .run = function() {
            ctx <- private$.prepareRfContext()
            if (is.null(ctx)) return()

            full_res <- private$.fitFullRf(ctx)
            val_res <- private$.runRfValidation(ctx)
            private$.populateRfInfoTable(ctx, full_res, val_res)
            private$.populateRfImportance(ctx, full_res$fit_full)
            private$.populateRfOobCurve(ctx, full_res$oob_error)
            private$.populateRfConfusionAndStats(ctx, full_res, val_res)

            eval_ctx <- private$.buildRfEvalContext(ctx, full_res, val_res)
            private$.populateRfMisclassified(ctx, eval_ctx)
            private$.populateRfRiskStrat(ctx, eval_ctx)
            private$.populateRfRoc(ctx, full_res, val_res)
            private$.populateRfPdp(ctx, full_res$fit_full)
            private$.saveRfPredictions(ctx, full_res, val_res)
        },

        .prepareRfContext = function() {
            dep <- self$options$dep
            covs <- self$options$covs
            factors <- self$options$factors

            if (is.null(dep) || (length(covs) == 0 && length(factors) == 0)) {
                return(NULL)
            }

            if (!requireNamespace("ranger", quietly = TRUE)) {
                jmvcore::reject(.("The 'ranger' package is required. Please install it."))
            }

            data_vars <- c(dep, covs, factors)
            clean_data <- na.omit(self$data[, data_vars, drop=FALSE])

            if (nrow(clean_data) < 10) {
                jmvcore::reject(.("The dataset has too few complete cases to train the model."))
            }

            clean_data[[dep]] <- droplevels(as.factor(clean_data[[dep]]))
            y <- clean_data[[dep]]
            y_levels <- levels(y)

            if (length(y_levels) < 2) {
                jmvcore::reject(.("The dependent variable must have at least 2 levels."))
            }

            pred_vars <- c(covs, factors)
            formula_str <- jmvcore::composeFormula(dep, pred_vars)
            rf_formula <- as.formula(formula_str)

            mtry_val <- if (self$options$mtry_method == "manual") as.integer(self$options$mtry_val) else NULL
            imp_type <- self$options$imp_type

            list(
                clean_data = clean_data,
                y = y,
                y_levels = y_levels,
                C = length(y_levels),
                rf_formula = rf_formula,
                ntree = as.integer(self$options$ntree),
                nodesize = as.integer(self$options$nodesize),
                maxdepth = as.integer(self$options$maxdepth),
                sample_fraction = as.numeric(self$options$sample_fraction),
                imp_type = imp_type,
                ranger_imp = if (imp_type == "permutation") "permutation" else "impurity",
                partition = self$options$partition,
                val_split = as.numeric(self$options$val_split) / 100,
                cv_folds = as.integer(self$options$cv_folds),
                seed_val = as.integer(self$options$seed),
                mtry_val = mtry_val
            )
        },

        .alignRfProbMatrix = function(prob_mat, y_levels) {
            if (is.null(prob_mat) || !is.matrix(prob_mat)) return(prob_mat)
            aligned <- matrix(0, nrow = nrow(prob_mat), ncol = length(y_levels),
                              dimnames = list(NULL, y_levels))
            na_rows <- apply(prob_mat, 1, function(r) any(is.na(r)))
            valid_rows <- !na_rows
            if (any(na_rows)) {
                aligned[na_rows, ] <- NA_real_
            }
            p_cols <- colnames(prob_mat)
            if (any(valid_rows)) {
                if (!is.null(p_cols)) {
                    common_cols <- intersect(p_cols, y_levels)
                    if (length(common_cols) > 0) {
                        aligned[valid_rows, common_cols] <- prob_mat[valid_rows, common_cols, drop = FALSE]
                    }
                } else if (ncol(prob_mat) == length(y_levels)) {
                    aligned[valid_rows, ] <- prob_mat[valid_rows, , drop = FALSE]
                }
            }
            aligned
        },

        .fitRangerModel = function(ctx, data_sub, importance = "none", quiet_unused = FALSE) {
            call_fit <- function() {
                ranger::ranger(
                    formula = ctx$rf_formula,
                    data = data_sub,
                    num.trees = ctx$ntree,
                    mtry = ctx$mtry_val,
                    min.node.size = ctx$nodesize,
                    max.depth = if (ctx$maxdepth == 0) NULL else ctx$maxdepth,
                    sample.fraction = ctx$sample_fraction,
                    importance = importance,
                    probability = TRUE,
                    seed = ctx$seed_val
                )
            }
            if (!quiet_unused) {
                return(try(call_fit(), silent = TRUE))
            }
            try(withCallingHandlers(
                call_fit(),
                warning = function(w) {
                    if (grepl("Dropped unused factor level", conditionMessage(w), fixed = TRUE)) {
                        invokeRestart("muffleWarning")
                    }
                }
            ), silent = TRUE)
        },

        .fitFullRf = function(ctx) {
            set.seed(ctx$seed_val)
            fit_full <- private$.fitRangerModel(ctx, ctx$clean_data, importance = ctx$ranger_imp, quiet_unused = FALSE)

            if (inherits(fit_full, "try-error")) {
                jmvcore::reject(jmvcore::format(.("Error during Random Forest fitting: {err}"), err = as.character(fit_full)))
            }

            oob_prob_mat <- private$.alignRfProbMatrix(fit_full$predictions, ctx$y_levels)
            oob_pred_idx <- max.col(oob_prob_mat, ties.method = "first")
            oob_pred_labels <- ctx$y_levels[oob_pred_idx]
            valid_oob <- !is.na(oob_pred_labels)
            oob_acc <- if (any(valid_oob)) mean(oob_pred_labels[valid_oob] == as.character(ctx$y)[valid_oob]) * 100 else NA
            oob_error <- if (!is.na(oob_acc)) 100 - oob_acc else NA

            train_pred_obj <- predict(fit_full, data = ctx$clean_data)
            train_prob_mat <- private$.alignRfProbMatrix(train_pred_obj$predictions, ctx$y_levels)
            train_pred_idx <- max.col(train_prob_mat, ties.method = "first")
            train_pred_labels <- ctx$y_levels[train_pred_idx]
            train_acc <- mean(train_pred_labels == as.character(ctx$y)) * 100

            list(
                fit_full = fit_full,
                oob_prob_mat = oob_prob_mat,
                oob_pred_labels = oob_pred_labels,
                valid_oob = valid_oob,
                oob_acc = oob_acc,
                oob_error = oob_error,
                train_prob_mat = train_prob_mat,
                train_pred_labels = train_pred_labels,
                train_acc = train_acc,
                mtry_used = fit_full$mtry
            )
        },

        .runRfHoldout = function(ctx) {
            y_levels <- ctx$y_levels
            test_idx_list <- list()
            for (c_idx in seq_along(y_levels)) {
                idx_c <- which(as.integer(ctx$y) == c_idx)
                if (length(idx_c) == 0) next
                if (length(idx_c) > 1L) {
                    n_test_c <- min(length(idx_c) - 1L, max(1L, as.integer(round(length(idx_c) * ctx$val_split))))
                    test_idx_list[[c_idx]] <- sample(idx_c, n_test_c)
                } else {
                    test_idx_list[[c_idx]] <- idx_c
                }
            }
            test_idx <- unlist(test_idx_list)
            train_idx <- setdiff(seq_len(nrow(ctx$clean_data)), test_idx)

            fit_val <- if (length(train_idx) > 0 && length(test_idx) > 0) {
                private$.fitRangerModel(ctx, ctx$clean_data[train_idx, , drop = FALSE], quiet_unused = TRUE)
            } else {
                try(stop("Insufficient training observations for hold-out split."), silent = TRUE)
            }

            val_acc <- NA
            val_prob <- NULL
            val_pred <- NULL
            if (!inherits(fit_val, "try-error")) {
                val_pred_obj <- predict(fit_val, data = ctx$clean_data[test_idx, , drop = FALSE])
                val_prob <- private$.alignRfProbMatrix(val_pred_obj$predictions, y_levels)
                val_pred_idx <- max.col(val_prob, ties.method = "first")
                val_pred <- y_levels[val_pred_idx]
                val_acc <- mean(val_pred == as.character(ctx$y[test_idx])) * 100
            }

            list(val_acc = val_acc, val_prob = val_prob, val_pred = val_pred, test_idx = test_idx)
        },

        .runRfKfold = function(ctx) {
            y <- ctx$y
            y_levels <- ctx$y_levels
            create_stratified_folds <- function(y_vec, k) {
                idx_by_class <- split(1:length(y_vec), y_vec)
                folds <- vector("list", k)
                for (class_idx in idx_by_class) {
                    shuffled <- if (length(class_idx) > 1L) sample(class_idx) else class_idx
                    groups <- cut(seq_along(shuffled), breaks = k, labels = FALSE)
                    for (i in 1:k) {
                        folds[[i]] <- c(folds[[i]], shuffled[groups == i])
                    }
                }
                return(folds)
            }

            folds <- create_stratified_folds(y, ctx$cv_folds)
            cv_pred_probs <- matrix(0, nrow = nrow(ctx$clean_data), ncol = ctx$C)
            colnames(cv_pred_probs) <- y_levels
            cv_preds <- character(nrow(ctx$clean_data))
            cv_errors <- 0

            for (i in 1:ctx$cv_folds) {
                private$.checkpoint()
                t_idx <- folds[[i]]
                tr_idx <- setdiff(1:nrow(ctx$clean_data), t_idx)

                fit_cv <- private$.fitRangerModel(ctx, ctx$clean_data[tr_idx, , drop = FALSE], quiet_unused = TRUE)

                if (!inherits(fit_cv, "try-error")) {
                    p_obj <- predict(fit_cv, data = ctx$clean_data[t_idx, , drop = FALSE])
                    p_aligned <- private$.alignRfProbMatrix(p_obj$predictions, y_levels)
                    cv_pred_probs[t_idx, ] <- p_aligned
                    pred_idx <- max.col(p_aligned, ties.method = "first")
                    cv_preds[t_idx] <- y_levels[pred_idx]
                } else {
                    cv_errors <- cv_errors + 1
                }
            }

            cv_acc <- NA
            if (cv_errors == 0) {
                cv_acc <- mean(cv_preds == as.character(y)) * 100
            } else {
                self$results$insert(1, jmvcore::Notice$new(self$options,
                    name = "mrfCvErrorNotice",
                    type = jmvcore::NoticeType$WARNING,
                    content = jmvcore::format(.("Cross-validation encountered model fitting errors in {n} fold(s). Validation performance metrics could not be computed."), n = cv_errors)
                ))
            }

            list(cv_acc = cv_acc, cv_pred_probs = cv_pred_probs, cv_preds = cv_preds, cv_errors = cv_errors)
        },

        .runRfValidation = function(ctx) {
            val_res <- list(
                val_acc = NA, val_prob = NULL, val_pred = NULL, test_idx = NULL,
                cv_acc = NA, cv_pred_probs = NULL, cv_preds = NULL, cv_errors = 0
            )
            set.seed(ctx$seed_val)
            if (ctx$partition == "holdout") {
                ho <- private$.runRfHoldout(ctx)
                val_res$val_acc <- ho$val_acc
                val_res$val_prob <- ho$val_prob
                val_res$val_pred <- ho$val_pred
                val_res$test_idx <- ho$test_idx
            } else if (ctx$partition == "kfold") {
                kf <- private$.runRfKfold(ctx)
                val_res$cv_acc <- kf$cv_acc
                val_res$cv_pred_probs <- kf$cv_pred_probs
                val_res$cv_preds <- kf$cv_preds
                val_res$cv_errors <- kf$cv_errors
            }
            val_res
        },

        .populateRfInfoTable = function(ctx, full_res, val_res) {
            info_table <- self$results$infoTable
            to_num <- function(val) {
                if (is.null(val) || length(val) == 0 || is.na(val)) return(NA_real_)
                as.numeric(val)
            }

            info_table$setRow(rowNo = 1, values = list(
                ntree = as.integer(ctx$ntree),
                mtry = as.integer(full_res$mtry_used),
                nodesize = as.integer(ctx$nodesize),
                trainAcc = to_num(full_res$train_acc),
                oobAcc = to_num(full_res$oob_acc),
                valAcc = if (ctx$partition == "holdout") to_num(val_res$val_acc) else NA_real_,
                cvAcc = if (ctx$partition == "kfold") to_num(val_res$cv_acc) else NA_real_
            ))

            info_table$setNote("n1", .("<b>Number of Trees</b>: total number of decision trees grown in the ensemble."))
            info_table$setNote("n2", .("<b>mtry</b>: number of candidate variables randomly sampled at each split."))
            info_table$setNote("n3", .("<b>OOB Accuracy</b>: out-of-bag accuracy estimated from bootstrap samples not used for training each tree."))
            if (ctx$partition == "holdout") {
                info_table$setNote("n4", .("<b>Hold-out Accuracy</b>: classification accuracy on the hold-out validation dataset."))
            } else {
                info_table$setNote("n4", NULL)
            }
            if (ctx$partition == "kfold") {
                info_table$setNote("n5", .("<b>K-Fold CV Accuracy</b>: average classification accuracy across cross-validation folds."))
            } else {
                info_table$setNote("n5", NULL)
            }
        },

        .populateRfImportance = function(ctx, fit_full) {
            if (!self$options$show_imp) return()

            imp_vals <- fit_full$variable.importance
            imp_df <- data.frame(
                var = names(imp_vals),
                imp = as.numeric(imp_vals),
                stringsAsFactors = FALSE
            )

            # Convert importance values to percentage (%)
            if (ctx$imp_type == "permutation") {
                imp_df$imp <- imp_df$imp * 100
            } else {
                sum_imp <- sum(imp_df$imp)
                if (sum_imp > 0) {
                    imp_df$imp <- (imp_df$imp / sum_imp) * 100
                }
            }

            imp_df$rank <- rank(-imp_df$imp, ties.method = "first")
            imp_df <- imp_df[order(imp_df$rank), ]

            imp_table <- self$results$importanceTable
            if (ctx$imp_type == "permutation") {
                imp_table$getColumn("imp")$setTitle(paste0(.("Permutation Importance"), " (%)"))
            } else {
                imp_table$getColumn("imp")$setTitle(paste0(.("Impurity (Gini) Importance"), " (%)"))
            }

            for (row_idx in 1:nrow(imp_df)) {
                imp_table$addRow(rowKey = row_idx, values = list(
                    var = imp_df$var[row_idx],
                    imp = imp_df$imp[row_idx],
                    rank = imp_df$rank[row_idx]
                ))
            }

            imp_type_label <- if (ctx$imp_type == "permutation") .("Permutation Importance") else .("Impurity (Gini) Importance")
            imp_table$setNote("imp_note", paste0(.("Importance type:"), " ", imp_type_label))

            self$results$importancePlot$setState(list(imp_df = imp_df, imp_type = ctx$imp_type))
        },

        .populateRfOobCurve = function(ctx, oob_error) {
            if (!self$options$show_oob_curve) return()

            ntree <- ctx$ntree
            tree_seq <- c()
            if (ntree >= 10) tree_seq <- c(tree_seq, seq(10, min(100, ntree), by = 10))
            if (ntree >= 100) tree_seq <- c(tree_seq, seq(100, min(500, ntree), by = 50))
            if (ntree >= 500) tree_seq <- c(tree_seq, seq(500, ntree, by = 100))
            tree_seq <- sort(unique(c(tree_seq, ntree)))
            tree_seq <- tree_seq[tree_seq >= 10 & tree_seq <= ntree]
            if (length(tree_seq) == 0) tree_seq <- c(ntree)
            if (length(tree_seq) > 30) {
                tree_seq <- unique(c(round(seq(min(tree_seq), ntree, length.out = 30)), ntree))
            }

            oob_errors <- numeric(length(tree_seq))
            for (t_idx in seq_along(tree_seq)) {
                private$.checkpoint()
                curr_ntree <- tree_seq[t_idx]
                if (curr_ntree == ntree && !is.na(oob_error)) {
                    oob_errors[t_idx] <- oob_error
                    next
                }
                fit_tmp <- try(ranger::ranger(
                    formula = ctx$rf_formula,
                    data = ctx$clean_data,
                    num.trees = curr_ntree,
                    mtry = ctx$mtry_val,
                    min.node.size = ctx$nodesize,
                    max.depth = if (ctx$maxdepth == 0) NULL else ctx$maxdepth,
                    sample.fraction = ctx$sample_fraction,
                    probability = TRUE,
                    seed = ctx$seed_val
                ), silent = TRUE)
                if (!inherits(fit_tmp, "try-error")) {
                    tmp_preds <- private$.alignRfProbMatrix(fit_tmp$predictions, ctx$y_levels)
                    if (is.matrix(tmp_preds) && nrow(tmp_preds) > 0) {
                        tmp_pred_idx <- max.col(tmp_preds, ties.method = "first")
                        tmp_pred_labels <- ctx$y_levels[tmp_pred_idx]
                        valid_oob <- !is.na(tmp_pred_labels)
                        if (any(valid_oob)) {
                            oob_errors[t_idx] <- mean(tmp_pred_labels[valid_oob] != as.character(ctx$y)[valid_oob]) * 100
                        } else {
                            oob_errors[t_idx] <- NA
                        }
                    } else {
                        oob_errors[t_idx] <- NA
                    }
                } else {
                    oob_errors[t_idx] <- NA
                }
            }

            curve_data <- data.frame(Trees = tree_seq, OOB_Error = oob_errors)
            self$results$oobCurvePlot$setState(curve_data)
        },

        .calcRfMulticlassMetrics = function(actual, predicted, class_levels) {
            valid_idx <- !is.na(actual) & !is.na(predicted)
            if (!any(valid_idx)) {
                return(list(acc = NA, sen = NA, spe = NA, prec = NA, f1 = NA, npv = NA))
            }
            actual <- actual[valid_idx]
            predicted <- predicted[valid_idx]

            num_classes <- length(class_levels)
            acc <- mean(actual == predicted)

            se_list <- numeric(num_classes)
            sp_list <- numeric(num_classes)
            pr_list <- numeric(num_classes)
            f1_list <- numeric(num_classes)
            npv_list <- numeric(num_classes)

            for (c in seq_along(class_levels)) {
                lev <- class_levels[c]
                tp <- sum(actual == lev & predicted == lev)
                fp <- sum(actual != lev & predicted == lev)
                fn <- sum(actual == lev & predicted != lev)
                tn <- sum(actual != lev & predicted != lev)

                se_list[c] <- if ((tp + fn) > 0) tp / (tp + fn) else 0
                sp_list[c] <- if ((tn + fp) > 0) tn / (tn + fp) else 0
                pr_list[c] <- if ((tp + fp) > 0) tp / (tp + fp) else 0
                f1_list[c] <- if ((se_list[c] + pr_list[c]) > 0) 2 * (se_list[c] * pr_list[c]) / (se_list[c] + pr_list[c]) else 0
                npv_list[c] <- if ((tn + fn) > 0) tn / (tn + fn) else 0
            }

            list(
                acc = acc,
                sen = mean(se_list),
                spe = mean(sp_list),
                prec = mean(pr_list),
                f1 = mean(f1_list),
                npv = mean(npv_list)
            )
        },

        .populateRfConfusionAndStats = function(ctx, full_res, val_res) {
            if (!self$options$show_matrix) return()

            partition <- ctx$partition
            y <- ctx$y
            y_levels <- ctx$y_levels
            can_run_matrix <- FALSE
            if (partition == "oob") {
                actual_labels <- as.character(y)
                pred_labels <- full_res$oob_pred_labels
                can_run_matrix <- TRUE
            } else if (partition == "kfold" && val_res$cv_errors == 0) {
                actual_labels <- as.character(y)
                pred_labels <- val_res$cv_preds
                can_run_matrix <- TRUE
            } else if (partition == "holdout" && !is.null(val_res$val_pred)) {
                actual_labels <- as.character(y[val_res$test_idx])
                pred_labels <- val_res$val_pred
                can_run_matrix <- TRUE
            }
            if (!can_run_matrix) return()

            cm_table <- table(
                Actual = factor(actual_labels, levels = y_levels),
                Predicted = factor(pred_labels, levels = y_levels)
            )

            matrix_table <- self$results$matrixTable
            row_idx <- 1
            for (act_lev in y_levels) {
                for (pred_lev in y_levels) {
                    matrix_table$addRow(rowKey = row_idx, values = list(
                        actual = act_lev,
                        predicted = pred_lev,
                        count = cm_table[act_lev, pred_lev]
                    ))
                    row_idx <- row_idx + 1
                }
            }

            tr_metrics <- private$.calcRfMulticlassMetrics(as.character(y), full_res$train_pred_labels, y_levels)
            val_metrics <- private$.calcRfMulticlassMetrics(actual_labels, pred_labels, y_levels)

            stats_table <- self$results$statsTable
            if (partition == "kfold") {
                stats_table$getColumn("cvVal")$setTitle(.("Cross-Validation"))
            } else if (partition == "oob") {
                stats_table$getColumn("cvVal")$setTitle(.("OOB"))
            } else {
                stats_table$getColumn("cvVal")$setTitle(.("Validation"))
            }

            is_pct <- self$options$roc_unit == "percent"
            mult <- ifelse(is_pct, 100, 1)

            metrics_names <- c(
                .("Classification Accuracy"),
                .("Sensitivity / Recall"),
                .("Specificity"),
                .("Precision"),
                .("F1-Score"),
                .("Negative Predictive Value (NPV)")
            )
            metrics_keys <- c("acc", "sen", "spe", "prec", "f1", "npv")

            for (m_idx in seq_along(metrics_names)) {
                k <- metrics_keys[m_idx]
                stats_table$addRow(rowKey = m_idx, values = list(
                    metric = metrics_names[m_idx],
                    trainVal = tr_metrics[[k]] * mult,
                    cvVal = val_metrics[[k]] * mult
                ))
            }
        },

        .buildRfEvalContext = function(ctx, full_res, val_res) {
            eval_prob_mat <- full_res$train_prob_mat
            eval_y <- ctx$y
            eval_row_ids <- as.integer(rownames(ctx$clean_data))
            eval_scope <- "insample"
            partition <- ctx$partition

            if (partition == "oob") {
                eval_prob_mat <- full_res$oob_prob_mat
                eval_scope <- "oob"
            } else if (partition == "kfold" && val_res$cv_errors == 0) {
                eval_prob_mat <- val_res$cv_pred_probs
                eval_scope <- "kfold"
            } else if (partition == "holdout" && !is.null(val_res$val_prob)) {
                eval_prob_mat <- val_res$val_prob
                eval_y <- ctx$y[val_res$test_idx]
                eval_row_ids <- as.integer(rownames(ctx$clean_data))[val_res$test_idx]
                eval_scope <- "holdout"
            }
            has_unseen_oob <- (partition == "oob" && any(is.na(eval_prob_mat)))
            eval_pred_idx <- max.col(eval_prob_mat, ties.method = "first")
            eval_pred_labels <- ctx$y_levels[eval_pred_idx]
            eval_scope_note <- switch(eval_scope,
                holdout = .("Evaluated on the hold-out validation set (out-of-sample)."),
                kfold = .("Evaluated using K-fold cross-validation predictions (out-of-sample)."),
                insample = .("Validation predictions unavailable; evaluated in-sample using the full-dataset model."),
                NULL
            )

            list(
                eval_prob_mat = eval_prob_mat,
                eval_y = eval_y,
                eval_row_ids = eval_row_ids,
                eval_pred_idx = eval_pred_idx,
                eval_pred_labels = eval_pred_labels,
                has_unseen_oob = has_unseen_oob,
                eval_scope_note = eval_scope_note
            )
        },

        .populateRfMisclassified = function(ctx, eval_ctx) {
            if (!self$options$show_misclassified) return()

            misc_table <- self$results$misclassifiedTable
            misc_table$deleteRows()

            orig_row_nums <- eval_ctx$eval_row_ids
            actual_chars <- as.character(eval_ctx$eval_y)
            y_levels <- ctx$y_levels
            misc_count <- 0
            max_misc_rows <- 100

            for (i in seq_along(actual_chars)) {
                act_val <- actual_chars[i]
                pred_val <- eval_ctx$eval_pred_labels[i]

                if (!is.na(act_val) && !is.na(pred_val) && act_val != pred_val) {
                    misc_count <- misc_count + 1
                    if (misc_count <= max_misc_rows) {
                        max_p <- eval_ctx$eval_prob_mat[i, eval_ctx$eval_pred_idx[i]]

                        err_str <- if (ctx$C == 2) {
                            if (act_val == y_levels[1] && pred_val == y_levels[2]) {
                                .("False Positive (FP)")
                            } else {
                                .("False Negative (FN)")
                            }
                        } else {
                            .("Misclassified")
                        }

                        misc_table$addRow(rowKey = i, values = list(
                            row_id = unname(as.integer(orig_row_nums[i]))[[1]],
                            actual = unname(as.character(act_val))[[1]],
                            predicted = unname(as.character(pred_val))[[1]],
                            prob = unname(as.numeric(max_p))[[1]],
                            error_type = unname(as.character(err_str))[[1]]
                        ))
                    }
                }
            }

            if (misc_count > max_misc_rows) {
                misc_table$setNote("n_misc", jmvcore::format(.("Showing first {max_rows} of {total} misclassified cases."), max_rows = max_misc_rows, total = misc_count))
            } else if (misc_count == 0) {
                misc_table$setNote("n_misc", .("No misclassified cases found."))
            } else {
                misc_table$setNote("n_misc", NULL)
            }
            if (eval_ctx$has_unseen_oob) {
                misc_table$setNote('oob_na_note', jmvcore::.("Cases that were never out-of-bag (OOB) across bootstrap trees are excluded from OOB evaluation."))
            } else {
                misc_table$setNote('oob_na_note', NULL)
            }
            misc_table$setNote('eval_scope_note', eval_ctx$eval_scope_note)
        },

        .populateRfRiskStrat = function(ctx, eval_ctx) {
            if (!self$options$show_risk_strat) return()

            risk_table <- self$results$riskTable
            risk_table$deleteRows()
            low_cut <- self$options$risk_cut_low
            high_cut <- self$options$risk_cut_high

            low <- max(0, min(100, low_cut)) / 100
            high <- max(0, min(100, high_cut)) / 100
            if (low > high) {
                tmp <- low; low <- high; high <- tmp
            }

            if (length(ctx$y_levels) == 2) {
                pos_level <- ctx$y_levels[2]
                pos_probs <- eval_ctx$eval_prob_mat[, pos_level]
                valid_mask <- !is.na(pos_probs)
                y_pos <- (eval_ctx$eval_y == pos_level)
                N_clean <- sum(valid_mask)

                idx_low <- valid_mask & (pos_probs < low)
                idx_mod <- valid_mask & (pos_probs >= low & pos_probs < high)
                idx_high <- valid_mask & (pos_probs >= high)

                cats <- list(
                    list(name_key = .("Low Risk"), range = paste0("< ", round(low * 100, 1), "%"), idx = idx_low),
                    list(name_key = .("Moderate Risk"), range = paste0(round(low * 100, 1), "% – ", round(high * 100, 1), "%"), idx = idx_mod),
                    list(name_key = .("High Risk"), range = paste0("≥ ", round(high * 100, 1), "%"), idx = idx_high)
                )

                tot_events <- sum(y_pos[valid_mask], na.rm = TRUE)
                for (c_item in cats) {
                    cnt <- sum(c_item$idx, na.rm = TRUE)
                    ev <- sum(y_pos[c_item$idx], na.rm = TRUE)
                    pct <- if (N_clean > 0) (cnt / N_clean) * 100 else 0
                    rate <- if (cnt > 0) (ev / cnt) * 100 else 0

                    risk_table$addRow(rowKey = c_item$name_key, values = list(
                        category = c_item$name_key,
                        range = c_item$range,
                        total = cnt,
                        total_pct = pct,
                        events = ev,
                        event_rate = rate
                    ))
                }

                tot_pct <- if (N_clean > 0) 100 else 0
                tot_rate <- if (N_clean > 0) (tot_events / N_clean) * 100 else 0
                risk_table$addRow(rowKey = "Total", values = list(
                    category = .("Total"),
                    range = "0% – 100%",
                    total = N_clean,
                    total_pct = tot_pct,
                    events = tot_events,
                    event_rate = tot_rate
                ))
                if (eval_ctx$has_unseen_oob) {
                    risk_table$setNote('oob_na_note', jmvcore::.("Cases that were never out-of-bag (OOB) across bootstrap trees are excluded from OOB evaluation."))
                } else {
                    risk_table$setNote('oob_na_note', NULL)
                }
                risk_table$setNote('eval_scope_note', eval_ctx$eval_scope_note)
            }
        },

        .setRfRocItem = function(image_roc, parent_state, key, title, state_obj) {
            image_roc$addItem(key = key)
            image_item <- image_roc$get(key = key)
            image_item$setTitle(title)
            image_item$setState(state_obj)
            parent_state[[key]] <- state_obj
            parent_state
        },

        .populateRfRocStates = function(ctx, full_res, val_res, image_roc) {
            C <- ctx$C
            y <- ctx$y
            y_levels <- ctx$y_levels
            partition <- ctx$partition
            multiclass_roc_type <- self$options$multiclass_roc_type
            parent_state <- list()

            roc_opts <- list(
                roc_x = self$options$roc_x,
                roc_unit = self$options$roc_unit,
                show_roc_cut = self$options$show_roc_cut
            )

            if (C == 2) {
                y_bin <- as.numeric(y == y_levels[2])
                train_prob_bin <- full_res$train_prob_mat[, 2]
                roc_data <- c(list(
                    type = "binary", C = C, y_levels = y_levels, y = y_bin, train_prob = train_prob_bin,
                    oob_prob = if (partition == "oob" && any(full_res$valid_oob)) full_res$oob_prob_mat[full_res$valid_oob, 2] else NULL,
                    oob_y = if (partition == "oob" && any(full_res$valid_oob)) y_bin[full_res$valid_oob] else NULL,
                    val_prob = if (partition == "holdout" && !is.null(val_res$val_prob)) val_res$val_prob[, 2] else NULL,
                    val_y = if (partition == "holdout" && !is.null(val_res$val_prob)) as.numeric(y[val_res$test_idx] == y_levels[2]) else NULL,
                    cv_prob = if (partition == "kfold") val_res$cv_pred_probs[, 2] else NULL,
                    partition = partition
                ), roc_opts)
                parent_state <- private$.setRfRocItem(image_roc, parent_state, "binary", .("ROC Analysis Comparison"), roc_data)
            } else if (multiclass_roc_type == "combined") {
                roc_data_tr <- c(list(
                    type = "combined_training", C = C, y_levels = y_levels,
                    y = as.integer(y), train_prob = full_res$train_prob_mat, partition = partition
                ), roc_opts)
                parent_state <- private$.setRfRocItem(image_roc, parent_state, "combined_training", .("Combined ROC - Training"), roc_data_tr)

                if (partition == "oob" && any(full_res$valid_oob)) {
                    roc_data_va <- c(list(
                        type = "combined_validation", C = C, y_levels = y_levels,
                        val_prob = NULL, val_y = NULL,
                        cv_prob = full_res$oob_prob_mat[full_res$valid_oob, , drop = FALSE],
                        cv_y = as.integer(y)[full_res$valid_oob], partition = "oob"
                    ), roc_opts)
                    parent_state <- private$.setRfRocItem(image_roc, parent_state, "combined_validation", .("Combined ROC - Out-of-Bag (OOB)"), roc_data_va)
                } else if (partition == "holdout" && !is.null(val_res$val_prob)) {
                    roc_data_va <- c(list(
                        type = "combined_validation", C = C, y_levels = y_levels,
                        val_prob = val_res$val_prob, val_y = as.integer(y)[val_res$test_idx],
                        cv_prob = NULL, cv_y = NULL, partition = partition
                    ), roc_opts)
                    parent_state <- private$.setRfRocItem(image_roc, parent_state, "combined_validation", .("Combined ROC - Validation"), roc_data_va)
                } else if (partition == "kfold" && !is.null(val_res$cv_pred_probs)) {
                    roc_data_va <- c(list(
                        type = "combined_validation", C = C, y_levels = y_levels,
                        val_prob = NULL, val_y = NULL,
                        cv_prob = val_res$cv_pred_probs, cv_y = as.integer(y), partition = partition
                    ), roc_opts)
                    parent_state <- private$.setRfRocItem(image_roc, parent_state, "combined_validation", .("Combined ROC - Cross-Validation"), roc_data_va)
                }
            } else {
                for (c in 1:C) {
                    lev <- y_levels[c]
                    roc_data_c <- c(list(
                        type = "separate", C = C, class_name = lev,
                        train_y = as.numeric(as.integer(y) == c),
                        train_prob = full_res$train_prob_mat[, c],
                        oob_y = if (partition == "oob" && any(full_res$valid_oob)) as.numeric(as.integer(y)[full_res$valid_oob] == c) else NULL,
                        oob_prob = if (partition == "oob" && any(full_res$valid_oob)) full_res$oob_prob_mat[full_res$valid_oob, c] else NULL,
                        val_y = if (!is.null(val_res$val_prob)) as.numeric(as.integer(y)[val_res$test_idx] == c) else NULL,
                        val_prob = if (!is.null(val_res$val_prob)) val_res$val_prob[, c] else NULL,
                        cv_y = if (!is.null(val_res$cv_pred_probs)) as.numeric(as.integer(y) == c) else NULL,
                        cv_prob = if (!is.null(val_res$cv_pred_probs)) val_res$cv_pred_probs[, c] else NULL,
                        partition = partition
                    ), roc_opts)
                    parent_state <- private$.setRfRocItem(image_roc, parent_state, lev, jmvcore::format(.("ROC Analysis for {class}"), class = lev), roc_data_c)
                }
            }

            image_roc$setState(parent_state)
        },

        .populateRfRoc = function(ctx, full_res, val_res) {
            if (!self$options$show_roc) {
                self$results$rocPlot$clear()
                self$results$rocTable$deleteRows()
                return()
            }

            partition <- ctx$partition
            can_run_roc <- (partition == "oob") ||
                (partition == "kfold" && val_res$cv_errors == 0) ||
                (partition == "holdout" && !is.null(val_res$val_prob))

            image_roc <- self$results$rocPlot
            image_roc$clear()

            if (can_run_roc && requireNamespace("pROC", quietly = TRUE)) {
                private$.populateRfRocStates(ctx, full_res, val_res, image_roc)

                if (self$options$show_roc_table) {
                    rocTable <- self$results$rocTable
                    rocTable$deleteRows()
                    private$.fillRocTable(rocTable, ctx$C, ctx$y, ctx$y_levels, full_res$train_prob_mat,
                                          val_res$val_prob, val_res$test_idx, val_res$cv_pred_probs,
                                          partition, val_res$cv_errors,
                                          full_res$oob_prob_mat, full_res$valid_oob)
                }
            } else {
                self$results$rocTable$deleteRows()
            }
        },

        .populateRfPdp = function(ctx, fit_full) {
            if (!self$options$show_pdp) return()

            pdp_array <- self$results$pdpPlot
            pdp_array$clear()

            imp_vals <- fit_full$variable.importance
            if (!is.null(imp_vals) && length(imp_vals) > 0) {
                imp_sorted <- sort(imp_vals, decreasing = TRUE)
                n_pdp <- min(self$options$pdp_n_vars, length(imp_sorted))
                top_vars <- names(imp_sorted)[1:n_pdp]

                for (v_idx in seq_along(top_vars)) {
                    private$.checkpoint()
                    v_name <- top_vars[v_idx]
                    pdp_array$addItem(key = v_name)
                    pdp_item <- pdp_array$get(key = v_name)
                    pdp_item$setTitle(jmvcore::format(.("Partial Dependence: {var}"), var = v_name))

                    pdp_data <- private$.computePDP(fit_full, ctx$clean_data, v_name, ctx$y_levels)
                    pdp_item$setState(list(pdp_data = pdp_data, var_name = v_name, y_levels = ctx$y_levels, C = ctx$C))
                }
            }
        },

        .saveRfPredictions = function(ctx, full_res, val_res) {
            if (!((self$options$predClass && self$results$predClass$isNotFilled()) ||
                  (self$options$predProb && self$results$predProb$isNotFilled()))) {
                return()
            }

            partition <- ctx$partition
            pred_save_mat <- if (partition == "oob") {
                full_res$oob_prob_mat
            } else if (partition == "kfold" && val_res$cv_errors == 0) {
                val_res$cv_pred_probs
            } else {
                full_res$train_prob_mat
            }
            full_pred_idx <- max.col(pred_save_mat, ties.method = "first")
            full_classes <- ctx$y_levels[full_pred_idx]
            full_prob_val <- apply(pred_save_mat, 1, function(r) if (all(is.na(r))) NA_real_ else max(r, na.rm = TRUE))

            info_table <- self$results$infoTable
            if (!(partition == "oob" || (partition == "kfold" && val_res$cv_errors == 0))) {
                info_table$setNote("n6", .("Saved predictions (predClass / predProb) use the full-dataset model (in-sample)."))
            } else {
                info_table$setNote("n6", NULL)
            }

            if (self$options$predClass && self$results$predClass$isNotFilled()) {
                self$results$predClass$setRowNums(rownames(ctx$clean_data))
                self$results$predClass$setValues(index = 1, factor(full_classes, levels = ctx$y_levels))
            }

            if (self$options$predProb && self$results$predProb$isNotFilled()) {
                self$results$predProb$setRowNums(rownames(ctx$clean_data))
                self$results$predProb$setValues(index = 1, as.numeric(full_prob_val))
            }
        },

        .getRfThemeInfo = function(theme, ggtheme) {
            fg <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L) theme$color[1] else "#333333"
            ggtheme_obj <- if (is.null(ggtheme)) {
                ggplot2::theme_bw()
            } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                ggtheme[[1]]
            } else {
                ggtheme
            }
            list(fg = fg, ggtheme_obj = ggtheme_obj, ggtheme_full = if (is.null(ggtheme)) ggtheme_obj else ggtheme)
        },

        .importancePlot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)
            imp_df <- state$imp_df
            imp_type <- state$imp_type

            tinfo <- private$.getRfThemeInfo(theme, ggtheme)
            primary_col <- private$.getColors(1L, theme)[1]

            y_label <- if (imp_type == "permutation") {
                paste0(.("Permutation Importance"), " (%)")
            } else {
                paste0(.("Impurity (Gini) Importance"), " (%)")
            }

            p <- ggplot2::ggplot(imp_df, ggplot2::aes(x = reorder(var, imp), y = imp)) +
                ggplot2::geom_col(fill = primary_col, width = 0.6) +
                ggplot2::geom_text(
                    ggplot2::aes(label = sprintf("%.2f%%", imp)),
                    hjust = -0.15,
                    size = 3.5,
                    fontface = "bold",
                    color = tinfo$fg
                ) +
                ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.20))) +
                ggplot2::coord_flip() +
                ggplot2::labs(
                    title = .("Variable Importance"),
                    x = .("Predictor"),
                    y = y_label
                ) +
                tinfo$ggtheme_full

            print(p)
            return(TRUE)
        },

        .oobCurvePlot = function(image, ggtheme, theme, ...) {
            curve_data <- image$state
            if (is.null(curve_data) || nrow(curve_data) == 0) return(FALSE)
            curve_data <- curve_data[!is.na(curve_data$OOB_Error), , drop = FALSE]

            tinfo <- private$.getRfThemeInfo(theme, ggtheme)
            primary_col <- private$.getColors(1L, theme)[1]

            p <- ggplot2::ggplot(curve_data, ggplot2::aes(x = Trees, y = OOB_Error)) +
                ggplot2::geom_line(linewidth = 1.2, color = primary_col) +
                ggplot2::geom_point(size = 2, color = primary_col) +
                ggplot2::labs(
                    title = .("OOB Error Convergence"),
                    x = .("Number of Trees"),
                    y = .("OOB Error (%)")
                ) +
                tinfo$ggtheme_full

            print(p)
            return(TRUE)
        },

        .rocPlot = function(image, ggtheme, theme, ...) {
            .renderClassifierRocPlot(
                image = image,
                ggtheme = ggtheme,
                theme = theme,
                options = self$options,
                mainTitle = .("ROC Analysis Comparison"),
                kfoldLabel = .("K-Fold Cross-Validation (AUC = {auc})")
            )
        },

        .pdpPlot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)
            pdp_data <- state$pdp_data
            var_name <- state$var_name
            y_levels <- state$y_levels
            C <- state$C

            if (is.null(pdp_data)) return(FALSE)

            tinfo <- private$.getRfThemeInfo(theme, ggtheme)
            pal_brewer <- self$options$palBrewer
            use_brewer <- !is.null(pal_brewer) && pal_brewer != "none"

            if (is.numeric(pdp_data$x_val)) {
                if (C == 2) {
                    primary_col <- private$.getColors(1L, theme)[1]
                    p <- ggplot2::ggplot(pdp_data, ggplot2::aes(x = x_val, y = prob)) +
                        ggplot2::geom_line(linewidth = 1.2, color = primary_col) +
                        ggplot2::labs(
                            title = jmvcore::format(.("Partial Dependence: {var}"), var = var_name),
                            x = var_name,
                            y = paste0(.("Predicted Probability"), " (", y_levels[2], ")")
                        ) +
                        tinfo$ggtheme_full
                } else {
                    p <- ggplot2::ggplot(pdp_data, ggplot2::aes(x = x_val, y = prob, color = class)) +
                        ggplot2::geom_line(linewidth = 1.2) +
                        ggplot2::labs(
                            title = jmvcore::format(.("Partial Dependence: {var}"), var = var_name),
                            x = var_name,
                            y = .("Predicted Probability")
                        )
                    if (use_brewer) {
                        p <- p + tinfo$ggtheme_obj +
                            ggplot2::scale_color_manual(values = private$.getColors(C, theme))
                    } else {
                        p <- p + tinfo$ggtheme_full
                    }
                    p <- p + ggplot2::theme(legend.position = "bottom")
                }
            } else {
                if (C == 2) {
                    primary_col <- private$.getColors(1L, theme)[1]
                    p <- ggplot2::ggplot(pdp_data, ggplot2::aes(x = x_val, y = prob)) +
                        ggplot2::geom_col(fill = primary_col, width = 0.6) +
                        ggplot2::labs(
                            title = jmvcore::format(.("Partial Dependence: {var}"), var = var_name),
                            x = var_name,
                            y = paste0(.("Predicted Probability"), " (", y_levels[2], ")")
                        ) +
                        tinfo$ggtheme_full
                } else {
                    p <- ggplot2::ggplot(pdp_data, ggplot2::aes(x = x_val, y = prob, fill = class)) +
                        ggplot2::geom_col(position = "dodge", width = 0.6) +
                        ggplot2::labs(
                            title = jmvcore::format(.("Partial Dependence: {var}"), var = var_name),
                            x = var_name,
                            y = .("Predicted Probability")
                        )
                    if (use_brewer) {
                        p <- p + tinfo$ggtheme_obj +
                            ggplot2::scale_fill_manual(values = private$.getColors(C, theme))
                    } else {
                        p <- p + tinfo$ggtheme_full
                    }
                    p <- p + ggplot2::theme(legend.position = "bottom")
                }
            }

            print(p)
            return(TRUE)
        },

        .computePDP = function(model, data, var_name, y_levels) {
            C <- length(y_levels)
            col_data <- data[[var_name]]

            if (is.numeric(col_data)) {
                grid_vals <- seq(min(col_data, na.rm=TRUE), max(col_data, na.rm=TRUE), length.out = 50)
            } else {
                grid_vals <- levels(as.factor(col_data))
            }

            results <- list()
            for (g_idx in seq_along(grid_vals)) {
                tmp_data <- data
                if (is.numeric(col_data)) {
                    tmp_data[[var_name]] <- grid_vals[g_idx]
                } else {
                    tmp_data[[var_name]] <- factor(grid_vals[g_idx], levels = levels(as.factor(col_data)))
                }
                pred_obj <- predict(model, data = tmp_data)
                mean_probs <- colMeans(private$.alignRfProbMatrix(pred_obj$predictions, y_levels))

                if (C == 2) {
                    results[[g_idx]] <- data.frame(
                        x_val = grid_vals[g_idx],
                        prob = mean_probs[2],
                        stringsAsFactors = FALSE
                    )
                } else {
                    for (c in 1:C) {
                        results[[length(results) + 1]] <- data.frame(
                            x_val = grid_vals[g_idx],
                            prob = mean_probs[c],
                            class = y_levels[c],
                            stringsAsFactors = FALSE
                        )
                    }
                }
            }

            do.call(rbind, results)
        },

        .getColors = function(n, theme = NULL) {
            n_req <- max(1L, as.integer(n))
            pal_brewer <- self$options$palBrewer
            if (!is.null(pal_brewer) && pal_brewer != "none") {
                max_n <- switch(pal_brewer,
                    "Accent" = 8, "Dark2" = 8, "Paired" = 12, "Pastel1" = 9,
                    "Set1" = 9, "Set2" = 8, "Set3" = 12, 8)
                req_n <- max(3, min(n_req, max_n))
                base_colors <- RColorBrewer::brewer.pal(n = req_n, name = pal_brewer)
                if (n_req > max_n) {
                    return(grDevices::colorRampPalette(base_colors)(n_req))
                }
                return(base_colors[seq_len(n_req)])
            }
            pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
            jmvcore::colorPalette(n = n_req, pal = pal_theme, type = "fill")
        },

        .fillRocTable = function(rocTable, C, y, y_levels, train_prob_mat,
                                  val_prob, test_idx, cv_pred_probs,
                                  partition, cv_errors,
                                  oob_prob_mat = NULL, valid_oob = NULL) {
            is_pct <- self$options$roc_unit == "percent"
            mult <- if (is_pct) 100 else 1

            add_roc_row <- function(row_name, y_true, y_prob) {
                tryCatch({
                    if (is.null(y_true) || is.null(y_prob)) {
                        self$results$insert(1, jmvcore::Notice$new(self$options,
                            name = paste0("rocWarn_null_", gsub("[^a-zA-Z0-9]", "_", row_name)),
                            type = jmvcore::NoticeType$WARNING,
                            content = jmvcore::format(.("ROC evaluation for '{part}' skipped: predicted probabilities or true labels are missing."), part = row_name)
                        ))
                        return()
                    }
                    y_true <- as.double(as.vector(drop(unlist(y_true))))
                    y_prob <- as.double(as.vector(drop(unlist(y_prob))))
                    complete_idx <- !is.na(y_true) & !is.na(y_prob)
                    if (length(y_true) != length(y_prob) || sum(complete_idx) < 2) {
                        self$results$insert(1, jmvcore::Notice$new(self$options,
                            name = paste0("rocWarn_dim_", gsub("[^a-zA-Z0-9]", "_", row_name)),
                            type = jmvcore::NoticeType$WARNING,
                            content = jmvcore::format(.("ROC evaluation for '{part}' skipped: insufficient valid observations."), part = row_name)
                        ))
                        return()
                    }
                    y_t <- y_true[complete_idx]
                    y_p <- y_prob[complete_idx]
                    r <- try(pROC::roc(y_t, y_p, quiet = TRUE), silent = TRUE)
                    if (inherits(r, "try-error")) {
                        self$results$insert(1, jmvcore::Notice$new(self$options,
                            name = paste0("rocWarn_", gsub("[^a-zA-Z0-9]", "_", row_name)),
                            type = jmvcore::NoticeType$WARNING,
                            content = jmvcore::format(.("ROC analysis for '{part}' could not be computed: {err}"), part = row_name, err = as.character(r))
                        ))
                        return()
                    }
                    auc_val <- as.numeric(pROC::auc(r)) * mult
                    coords <- try(pROC::coords(r, x="best", best.method="youden",
                        ret=c("threshold", "specificity", "sensitivity")), silent=TRUE)
                    if (inherits(coords, "try-error")) {
                        self$results$insert(1, jmvcore::Notice$new(self$options,
                            name = paste0("rocCoordWarn_", gsub("[^a-zA-Z0-9]", "_", row_name)),
                            type = jmvcore::NoticeType$WARNING,
                            content = jmvcore::format(.("Optimal cutoff for '{part}' could not be computed: {err}"), part = row_name, err = as.character(coords))
                        ))
                        return()
                    }
                    if (is.data.frame(coords)) {
                        cutoff <- as.numeric(coords[1, "threshold"])
                        sp <- as.numeric(coords[1, "specificity"]) * mult
                        se <- as.numeric(coords[1, "sensitivity"]) * mult
                    } else {
                        if (is.matrix(coords)) coords <- coords[1, ]
                        cutoff <- as.numeric(coords["threshold"])
                        sp <- as.numeric(coords["specificity"]) * mult
                        se <- as.numeric(coords["sensitivity"]) * mult
                    }
                    direction <- as.character(r$direction)
                    rocTable$addRow(rowKey = row_name, values = list(
                        part = as.character(row_name),
                        auc = as.numeric(auc_val),
                        cutoff = cutoff,
                        se = se,
                        sp = sp,
                        direction = direction
                    ))
                }, error = function(e) {
                    self$results$insert(1, jmvcore::Notice$new(self$options,
                        name = paste0("rocWarn_", gsub("[^a-zA-Z0-9]", "_", row_name)),
                        type = jmvcore::NoticeType$WARNING,
                        content = jmvcore::format(.("ROC table calculation for '{part}' failed: {err}"), part = row_name, err = conditionMessage(e))
                    ))
                })
            }

            if (C == 2) {
                y_bin <- as.numeric(y == y_levels[2])
                add_roc_row(.("Training"), y_bin, train_prob_mat[, 2])
                if (partition == "oob" && !is.null(oob_prob_mat) && !is.null(valid_oob) && any(valid_oob)) {
                    add_roc_row(.("Out-of-Bag (OOB)"), as.numeric(y[valid_oob] == y_levels[2]), oob_prob_mat[valid_oob, 2])
                } else if (partition == "holdout" && !is.null(val_prob)) {
                    add_roc_row(.("Hold-out Validation"), as.numeric(y[test_idx] == y_levels[2]), val_prob[, 2])
                } else if (partition == "kfold" && cv_errors == 0 && !is.null(cv_pred_probs)) {
                    add_roc_row(.("K-Fold Cross-Validation"), y_bin, cv_pred_probs[, 2])
                }
            } else {
                for (c in 1:C) {
                    lev <- y_levels[c]
                    add_roc_row(paste0(lev, " - ", .("Train")), as.numeric(as.integer(y) == c), train_prob_mat[, c])
                }
                if (partition == "oob" && !is.null(oob_prob_mat) && !is.null(valid_oob) && any(valid_oob)) {
                    for (c in 1:C) {
                        lev <- y_levels[c]
                        add_roc_row(paste0(lev, " - ", .("OOB")), as.numeric(as.integer(y)[valid_oob] == c), oob_prob_mat[valid_oob, c])
                    }
                } else if (partition == "holdout" && !is.null(val_prob)) {
                    for (c in 1:C) {
                        lev <- y_levels[c]
                        add_roc_row(paste0(lev, " - ", .("Val")), as.numeric(as.integer(y)[test_idx] == c), val_prob[, c])
                    }
                } else if (partition == "kfold" && cv_errors == 0 && !is.null(cv_pred_probs)) {
                    for (c in 1:C) {
                        lev <- y_levels[c]
                        add_roc_row(paste0(lev, " - ", .("CV")), as.numeric(as.integer(y) == c), cv_pred_probs[, c])
                    }
                }
            }
        }
    )
)
