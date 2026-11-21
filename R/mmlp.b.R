# This file is a generated template, your changes will not be overwritten

mMLPClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mMLPClass",
    inherit = mMLPBase,
    private = list(

        .standardize_split = function(df_train, df_test = NULL, covs) {
            tr <- df_train
            te <- df_test
            if (length(covs) > 0) {
                for (cov in covs) {
                    x_tr <- as.numeric(tr[[cov]])
                    mu <- mean(x_tr, na.rm = TRUE)
                    sigma <- stats::sd(x_tr, na.rm = TRUE)
                    if (is.na(sigma) || sigma == 0) sigma <- 1
                    tr[[cov]] <- (x_tr - mu) / sigma
                    if (!is.null(te)) {
                        te[[cov]] <- (as.numeric(te[[cov]]) - mu) / sigma
                    }
                }
            }
            list(train = tr, test = te)
        },

        .build_design_matrix = function(df, formula_str) {
            X <- model.matrix(as.formula(formula_str), data = df)
            X <- X[, -1, drop = FALSE]
            colnames(X) <- gsub("^`|`$", "", colnames(X))
            colnames(X) <- gsub("`|\\\\", "", colnames(X))
            colnames(X) <- gsub('["\']', "", colnames(X))
            X
        },

        .init = function() {
            private$.initOutputs()
        },
        
        .initOutputs = function() {
            # Predict Class
            keys <- "predClass"
            titles <- .("Predicted Class")
            descriptions <- .("MLP Classifier Predicted Class")
            measureTypes <- "factor"
            self$results$predClass$set(keys, titles, descriptions, measureTypes)
            
            # Predict Prob
            keys <- "predProb"
            titles <- .("Predicted Class Probability")
            descriptions <- .("MLP Classifier Predicted Class Probability (Max-Class)")
            measureTypes <- "continuous"
            self$results$predProb$set(keys, titles, descriptions, measureTypes)
        },
        
        .run = function() {
            old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
            has_old_seed <- !is.null(old_seed)
            on.exit({
                if (has_old_seed) {
                    assign(".Random.seed", old_seed, envir = .GlobalEnv)
                } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                    rm(".Random.seed", envir = .GlobalEnv)
                }
            }, add = TRUE)

            ctx <- private$.prepareMlpContext()
            if (is.null(ctx)) return()

            full_res <- private$.fitFullMlp(ctx)
            ho_res <- private$.runMlpHoldout(ctx)
            cv_res <- private$.runMlpKfold(ctx)

            private$.populateMlpInfoTable(ctx, full_res$train_acc, ho_res$val_acc, cv_res$cv_acc)
            eval_ctx <- private$.buildMlpEvalContext(ctx, full_res, ho_res, cv_res)
            private$.populateMlpMisclassified(ctx, eval_ctx)
            private$.populateMlpRiskStrat(ctx, eval_ctx)
            private$.populateMlpImportance(ctx, full_res)
            private$.populateMlpTopology(ctx, full_res$fit_full)
            private$.populateMlpLearningCurve(ctx, ho_res)
            private$.populateMlpConfusionAndStats(ctx, full_res, ho_res, cv_res)
            private$.populateMlpRoc(ctx, full_res, ho_res, cv_res)
            private$.saveMlpPredictions(ctx, full_res$fit_full)
        },

        .mlpProbMat = function(prob, num_classes) {
            if (num_classes == 2) {
                p_vec <- as.vector(prob)
                cbind(1 - p_vec, p_vec)
            } else {
                prob
            }
        },

        .mlpPredictClasses = function(prob, num_classes) {
            pm <- private$.mlpProbMat(prob, num_classes)
            apply(pm, 1, which.max)
        },

        .mlpAccuracy = function(pred, y_target) {
            mean(pred == as.integer(y_target)) * 100
        },

        .mlpSubsetTarget = function(y_target, idx) {
            if (is.matrix(y_target)) {
                y_target[idx, , drop = FALSE]
            } else {
                y_target[idx]
            }
        },

        .prepareMlpContext = function() {
            dep <- self$options$dep
            covs <- self$options$covs
            factors <- self$options$factors

            if (is.null(dep) || (length(covs) == 0 && length(factors) == 0)) {
                return(NULL)
            }

            data_vars <- c(dep, covs, factors)
            clean_data_raw <- na.omit(self$data[, data_vars, drop=FALSE])

            if (nrow(clean_data_raw) < 10) {
                jmvcore::reject(.("The dataset has too few complete cases to train the neural network."))
            }

            clean_data_raw[[dep]] <- droplevels(as.factor(clean_data_raw[[dep]]))
            y <- clean_data_raw[[dep]]
            y_levels <- levels(y)
            if (length(y_levels) < 2) {
                jmvcore::reject(.("The dependent variable must have at least 2 levels."))
            }
            C <- length(y_levels)

            encode_target <- function(y_factor, num_classes) {
                if (num_classes == 2) {
                    ifelse(y_factor == levels(y_factor)[2], 1, 0)
                } else {
                    y_int <- as.integer(y_factor)
                    one_hot <- matrix(0, nrow = length(y_int), ncol = num_classes)
                    for (i in seq_along(y_int)) {
                        one_hot[i, y_int[i]] <- 1
                    }
                    colnames(one_hot) <- levels(y_factor)
                    one_hot
                }
            }
            y_num <- encode_target(y, C)

            formula_str <- jmvcore::composeFormula(NULL, c(covs, factors))
            clean_data <- private$.standardize_split(clean_data_raw, NULL, covs)$train
            X_matrix <- private$.build_design_matrix(clean_data, formula_str)

            hidden_str <- self$options$hidden_structure
            hidden_sizes <- try(as.integer(trimws(unlist(strsplit(hidden_str, ",")))), silent = TRUE)
            if (inherits(hidden_sizes, "try-error") || any(is.na(hidden_sizes)) || length(hidden_sizes) == 0 || any(hidden_sizes <= 0)) {
                jmvcore::reject(.("Invalid Hidden Layer Structure. Please enter comma-separated positive integers (e.g., 8 or 10,5)."))
            }

            list(
                covs = covs,
                factors = factors,
                clean_data_raw = clean_data_raw,
                clean_data = clean_data,
                y = y,
                y_levels = y_levels,
                C = C,
                y_num = y_num,
                formula_str = formula_str,
                X_matrix = X_matrix,
                hidden_str = hidden_str,
                hidden_sizes = hidden_sizes,
                hidden_activation = self$options$activation,
                out_activation = self$options$out_activation,
                decay = as.numeric(self$options$decay),
                maxit = as.integer(self$options$maxit),
                rang = as.numeric(self$options$rang),
                val_split = as.numeric(self$options$val_split) / 100,
                cv_folds = as.integer(self$options$cv_folds),
                partition = self$options$partition
            )
        },

        .fitFullMlp = function(ctx) {
            fit_full <- try(private$.fit_mlp(
                X = ctx$X_matrix,
                y = ctx$y_num,
                hidden_sizes = ctx$hidden_sizes,
                hidden_activation = ctx$hidden_activation,
                out_activation = ctx$out_activation,
                decay = ctx$decay,
                maxit = ctx$maxit,
                rang = ctx$rang
            ), silent = TRUE)

            if (inherits(fit_full, "try-error")) {
                jmvcore::reject(jmvcore::format(.("Error during neural network fitting: {err}"), err = as.character(fit_full)))
            }

            train_prob <- private$.predict_mlp(fit_full, ctx$X_matrix)
            train_prob_mat <- private$.mlpProbMat(train_prob, ctx$C)
            train_pred <- private$.mlpPredictClasses(train_prob, ctx$C)
            train_acc <- private$.mlpAccuracy(train_pred, ctx$y)

            list(
                fit_full = fit_full,
                train_prob = train_prob,
                train_prob_mat = train_prob_mat,
                train_pred = train_pred,
                train_acc = train_acc
            )
        },

        .runMlpHoldout = function(ctx) {
            set.seed(self$options$seed)
            test_idx_list <- list()
            for (c_idx in seq_along(ctx$y_levels)) {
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
            train_idx <- setdiff(1:nrow(ctx$clean_data_raw), test_idx)

            ho_scaled <- private$.standardize_split(
                ctx$clean_data_raw[train_idx, , drop = FALSE],
                ctx$clean_data_raw[test_idx, , drop = FALSE],
                ctx$covs
            )
            X_ho_train <- private$.build_design_matrix(ho_scaled$train, ctx$formula_str)
            X_ho_test  <- private$.build_design_matrix(ho_scaled$test, ctx$formula_str)

            fit_val <- try(private$.fit_mlp(
                X = X_ho_train,
                y = private$.mlpSubsetTarget(ctx$y_num, train_idx),
                hidden_sizes = ctx$hidden_sizes,
                hidden_activation = ctx$hidden_activation,
                out_activation = ctx$out_activation,
                decay = ctx$decay,
                maxit = ctx$maxit,
                rang = ctx$rang
            ), silent = TRUE)

            val_acc <- NA
            val_prob <- NULL
            val_pred <- NULL
            if (!inherits(fit_val, "try-error")) {
                val_prob <- private$.predict_mlp(fit_val, X_ho_test)
                val_pred <- private$.mlpPredictClasses(val_prob, ctx$C)
                if (ctx$partition == "holdout") {
                    val_acc <- private$.mlpAccuracy(val_pred, ctx$y[test_idx])
                }
            }

            list(
                fit_val = fit_val,
                val_acc = val_acc,
                val_prob = val_prob,
                val_pred = val_pred,
                train_idx = train_idx,
                test_idx = test_idx,
                X_ho_train = X_ho_train,
                X_ho_test = X_ho_test
            )
        },

        .runMlpKfold = function(ctx) {
            if (ctx$partition != "kfold") {
                return(list(cv_acc = NA, cv_pred_probs = NULL, cv_preds = NULL, cv_errors = 1))
            }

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
                folds
            }

            set.seed(self$options$seed)
            folds <- create_stratified_folds(ctx$y, ctx$cv_folds)
            cv_pred_probs <- if (ctx$C == 2) numeric(nrow(ctx$clean_data_raw)) else matrix(0, nrow = nrow(ctx$clean_data_raw), ncol = ctx$C)
            cv_preds <- numeric(nrow(ctx$clean_data_raw))
            cv_errors <- 0

            for (i in 1:ctx$cv_folds) {
                private$.checkpoint()
                t_idx <- folds[[i]]
                tr_idx <- setdiff(1:nrow(ctx$clean_data_raw), t_idx)
                cv_scaled <- private$.standardize_split(
                    ctx$clean_data_raw[tr_idx, , drop = FALSE],
                    ctx$clean_data_raw[t_idx, , drop = FALSE],
                    ctx$covs
                )
                X_cv_train <- private$.build_design_matrix(cv_scaled$train, ctx$formula_str)
                X_cv_test  <- private$.build_design_matrix(cv_scaled$test, ctx$formula_str)

                fit_cv <- try(private$.fit_mlp(
                    X = X_cv_train,
                    y = private$.mlpSubsetTarget(ctx$y_num, tr_idx),
                    hidden_sizes = ctx$hidden_sizes,
                    hidden_activation = ctx$hidden_activation,
                    out_activation = ctx$out_activation,
                    decay = ctx$decay,
                    maxit = ctx$maxit,
                    rang = ctx$rang
                ), silent = TRUE)

                if (!inherits(fit_cv, "try-error")) {
                    p_prob <- private$.predict_mlp(fit_cv, X_cv_test)
                    if (ctx$C == 2) {
                        cv_pred_probs[t_idx] <- p_prob
                    } else {
                        cv_pred_probs[t_idx, ] <- p_prob
                    }
                    cv_preds[t_idx] <- private$.mlpPredictClasses(p_prob, ctx$C)
                } else {
                    cv_errors <- cv_errors + 1
                }
            }

            cv_acc <- NA
            if (cv_errors == 0) {
                cv_acc <- private$.mlpAccuracy(cv_preds, ctx$y)
            } else {
                cv_err_msg <- jmvcore::format(.("Cross-validation encountered model fitting errors in {n} fold(s). Validation performance metrics could not be computed."), n = cv_errors)
                if (!("mlpCvErrorNotice" %in% names(self$results))) {
                    self$results$insert(1, jmvcore::Notice$new(self$options,
                        name = "mlpCvErrorNotice",
                        type = jmvcore::NoticeType$WARNING,
                        content = cv_err_msg
                    ))
                } else {
                    self$results$get("mlpCvErrorNotice")$setContent(cv_err_msg)
                }
            }

            list(cv_acc = cv_acc, cv_pred_probs = cv_pred_probs, cv_preds = cv_preds, cv_errors = cv_errors)
        },

        .populateMlpInfoTable = function(ctx, train_acc, val_acc, cv_acc) {
            info_table <- self$results$infoTable
            to_num <- function(val) {
                if (is.null(val) || length(val) == 0 || is.na(val)) return(NA_real_)
                as.numeric(val)
            }

            info_table$setRow(rowNo = 1, values = list(
                arch = paste0(ctx$hidden_str, " (", ctx$hidden_activation, " / ", if (ctx$C > 2) "softmax" else ctx$out_activation, ")"),
                decay = to_num(ctx$decay),
                maxit = as.integer(ctx$maxit),
                trainAcc = to_num(train_acc),
                valAcc = if (ctx$partition == "holdout") to_num(val_acc) else NA_real_,
                cvAcc = if (ctx$partition == "kfold") to_num(cv_acc) else NA_real_
            ))

            info_table$setNote("n1", .("<b>Hidden Layers</b>: network architecture (hidden layer sizes, hidden / output activation functions)"))
            info_table$setNote("n2", .("<b>Weight Decay</b>: L2 regularization penalty parameter."))
            info_table$setNote("n3", .("<b>Max Iterations</b>: maximum number of training epochs."))
            info_table$setNote("n4", .("<b>Training Accuracy</b>: classification accuracy on the training dataset."))
            if (ctx$partition == "holdout") {
                info_table$setNote("n5", .("<b>Hold-out Accuracy</b>: classification accuracy on the hold-out validation dataset."))
            } else {
                info_table$setNote("n5", NULL)
            }
            if (ctx$partition == "kfold") {
                info_table$setNote("n6", .("<b>K-Fold CV Accuracy</b>: average classification accuracy across cross-validation folds."))
            } else {
                info_table$setNote("n6", NULL)
            }
        },

        .buildMlpEvalContext = function(ctx, full_res, ho_res, cv_res) {
            eval_prob_mat <- full_res$train_prob_mat
            eval_y <- ctx$y
            eval_row_ids <- as.integer(rownames(ctx$clean_data))
            eval_scope <- "insample"
            partition <- ctx$partition

            if (partition == "kfold" && cv_res$cv_errors == 0 && !is.null(cv_res$cv_pred_probs)) {
                eval_prob_mat <- private$.mlpProbMat(cv_res$cv_pred_probs, ctx$C)
                eval_scope <- "kfold"
            } else if (partition == "holdout" && !inherits(ho_res$fit_val, "try-error") && !is.null(ho_res$val_prob) && !is.null(ho_res$test_idx)) {
                eval_prob_mat <- private$.mlpProbMat(ho_res$val_prob, ctx$C)
                eval_y <- ctx$y[ho_res$test_idx]
                eval_row_ids <- eval_row_ids[ho_res$test_idx]
                eval_scope <- "holdout"
            }
            colnames(eval_prob_mat) <- ctx$y_levels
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
                eval_scope_note = eval_scope_note
            )
        },

        .populateMlpMisclassified = function(ctx, eval_ctx) {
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
            misc_table$setNote("eval_scope_note", eval_ctx$eval_scope_note)
        },

        .populateMlpRiskStrat = function(ctx, eval_ctx) {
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

            if (ctx$C == 2 && length(ctx$y_levels) == 2) {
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
                risk_table$setNote("eval_scope_note", eval_ctx$eval_scope_note)
            }
        },

        .populateMlpImportance = function(ctx, full_res) {
            if (!self$options$show_imp) return()

            pred_vars <- c(ctx$covs, ctx$factors)
            imp_values <- numeric(length(pred_vars))

            for (v_idx in seq_along(pred_vars)) {
                private$.checkpoint()
                v_name <- pred_vars[v_idx]
                shuffled_data <- ctx$clean_data
                shuffled_data[[v_name]] <- sample(shuffled_data[[v_name]])

                X_shuffled <- private$.build_design_matrix(shuffled_data, ctx$formula_str)
                shuf_prob <- private$.predict_mlp(full_res$fit_full, X_shuffled)
                shuf_pred <- private$.mlpPredictClasses(shuf_prob, ctx$C)
                shuf_acc <- private$.mlpAccuracy(shuf_pred, ctx$y)

                imp_values[v_idx] <- max(0, full_res$train_acc - shuf_acc)
            }

            imp_df <- data.frame(
                var = pred_vars,
                imp = imp_values,
                rank = rank(-imp_values, ties.method = "first")
            )
            imp_df <- imp_df[order(imp_df$rank), ]

            imp_table <- self$results$importanceTable
            for (row_idx in 1:nrow(imp_df)) {
                imp_table$addRow(rowKey = row_idx, values = list(
                    var = imp_df$var[row_idx],
                    imp = imp_df$imp[row_idx],
                    rank = imp_df$rank[row_idx]
                ))
            }

            self$results$importancePlot$setState(imp_df)
        },

        .populateMlpTopology = function(ctx, fit_full) {
            if (!self$options$show_topo) return()

            topo_data <- list(
                W = fit_full$W,
                b = fit_full$b,
                layer_sizes = fit_full$layer_sizes,
                input_names = colnames(ctx$X_matrix),
                output_names = if (ctx$C == 2) ctx$y_levels[2] else ctx$y_levels,
                activations = fit_full$activations
            )
            self$results$topoPlot$setState(topo_data)
        },

        .populateMlpLearningCurve = function(ctx, ho_res) {
            if (!self$options$show_curve || inherits(ho_res$fit_val, "try-error")) return()

            iter_seq <- seq(10, ctx$maxit, length.out = min(10, max(2, ctx$maxit / 10)))
            iter_seq <- unique(round(iter_seq))

            compute_cross_entropy <- function(y_target, p_pred) {
                p_pred <- pmin(pmax(p_pred, 1e-15), 1 - 1e-15)
                if (is.matrix(y_target) && ncol(y_target) > 1) {
                    mean(-rowSums(y_target * log(p_pred)))
                } else {
                    mean(-(y_target * log(p_pred) + (1 - y_target) * log(1 - p_pred)))
                }
            }

            train_losses <- numeric(length(iter_seq))
            val_losses <- numeric(length(iter_seq))

            for (it_idx in seq_along(iter_seq)) {
                fit_temp <- try(private$.fit_mlp(
                    X = ho_res$X_ho_train,
                    y = private$.mlpSubsetTarget(ctx$y_num, ho_res$train_idx),
                    hidden_sizes = ctx$hidden_sizes,
                    hidden_activation = ctx$hidden_activation,
                    out_activation = ctx$out_activation,
                    decay = ctx$decay,
                    maxit = iter_seq[it_idx],
                    rang = ctx$rang
                ), silent = TRUE)

                if (!inherits(fit_temp, "try-error")) {
                    p_tr <- private$.predict_mlp(fit_temp, ho_res$X_ho_train)
                    p_va <- private$.predict_mlp(fit_temp, ho_res$X_ho_test)
                    train_losses[it_idx] <- compute_cross_entropy(private$.mlpSubsetTarget(ctx$y_num, ho_res$train_idx), p_tr)
                    val_losses[it_idx] <- compute_cross_entropy(private$.mlpSubsetTarget(ctx$y_num, ho_res$test_idx), p_va)
                } else {
                    train_losses[it_idx] <- NA
                    val_losses[it_idx] <- NA
                }
            }

            curve_data <- data.frame(
                Iteration = rep(iter_seq, 2),
                Loss = c(train_losses, val_losses),
                Dataset = rep(c("Training", "Validation"), each = length(iter_seq))
            )

            self$results$curvePlot$setState(curve_data)
        },

        .calcMlpPerformanceStats = function(ctx, cm_table, train_pred, actual_val, pred_val) {
            C <- ctx$C
            y_levels <- ctx$y_levels

            if (C == 2) {
                neg_neg <- cm_table[y_levels[1], y_levels[1]]
                neg_pos <- cm_table[y_levels[1], y_levels[2]]
                pos_neg <- cm_table[y_levels[2], y_levels[1]]
                pos_pos <- cm_table[y_levels[2], y_levels[2]]

                cm_tr <- table(Actual = as.integer(ctx$y), Predicted = train_pred)
                t_neg_neg <- if ("1" %in% rownames(cm_tr) && "1" %in% colnames(cm_tr)) cm_tr["1", "1"] else 0
                t_neg_pos <- if ("1" %in% rownames(cm_tr) && "2" %in% colnames(cm_tr)) cm_tr["1", "2"] else 0
                t_pos_neg <- if ("2" %in% rownames(cm_tr) && "1" %in% colnames(cm_tr)) cm_tr["2", "1"] else 0
                t_pos_pos <- if ("2" %in% rownames(cm_tr) && "2" %in% colnames(cm_tr)) cm_tr["2", "2"] else 0

                calc_metrics <- function(tn, fp, fn, tp) {
                    acc <- (tn + tp) / (tn + fp + fn + tp)
                    sen <- tp / (tp + fn)
                    spe <- tn / (tn + fp)
                    prec <- tp / (tp + fp)
                    f1 <- 2 * (prec * sen) / (prec + sen)
                    npv <- tn / (tn + fn)
                    list(
                        acc = if (is.nan(acc)) 0 else acc,
                        sen = if (is.nan(sen)) 0 else sen,
                        spe = if (is.nan(spe)) 0 else spe,
                        prec = if (is.nan(prec)) 0 else prec,
                        f1 = if (is.nan(f1)) 0 else f1,
                        npv = if (is.nan(npv)) 0 else npv
                    )
                }

                return(list(
                    tr_metrics = calc_metrics(t_neg_neg, t_neg_pos, t_pos_neg, t_pos_pos),
                    val_metrics = calc_metrics(neg_neg, neg_pos, pos_neg, pos_pos)
                ))
            }

            calc_metrics_multiclass <- function(actual, predicted, num_classes) {
                acc <- mean(actual == predicted)
                se_list <- numeric(num_classes)
                sp_list <- numeric(num_classes)
                pr_list <- numeric(num_classes)
                f1_list <- numeric(num_classes)
                npv_list <- numeric(num_classes)

                for (c in 1:num_classes) {
                    tp <- sum(actual == c & predicted == c)
                    fp <- sum(actual != c & predicted == c)
                    fn <- sum(actual == c & predicted != c)
                    tn <- sum(actual != c & predicted != c)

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
            }

            list(
                tr_metrics = calc_metrics_multiclass(as.integer(ctx$y), train_pred, C),
                val_metrics = calc_metrics_multiclass(actual_val, pred_val, C)
            )
        },

        .populateMlpConfusionAndStats = function(ctx, full_res, ho_res, cv_res) {
            if (!self$options$show_matrix) return()

            partition <- ctx$partition
            y_levels <- ctx$y_levels
            can_run_matrix <- FALSE
            if (partition == "kfold" && cv_res$cv_errors == 0) {
                actual_val <- as.integer(ctx$y)
                pred_val <- cv_res$cv_preds
                can_run_matrix <- TRUE
            } else if (partition == "holdout" && !is.null(ho_res$val_pred)) {
                actual_val <- as.integer(ctx$y)[ho_res$test_idx]
                pred_val <- ho_res$val_pred
                can_run_matrix <- TRUE
            }
            if (!can_run_matrix) return()

            cm_table <- table(
                Actual = factor(y_levels[actual_val], levels = y_levels),
                Predicted = factor(y_levels[pred_val], levels = y_levels)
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

            stats <- private$.calcMlpPerformanceStats(ctx, cm_table, full_res$train_pred, actual_val, pred_val)

            stats_table <- self$results$statsTable
            if (partition == "kfold") {
                stats_table$getColumn("cvVal")$setTitle(.("Cross-Validation"))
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
                    trainVal = stats$tr_metrics[[k]] * mult,
                    cvVal = stats$val_metrics[[k]] * mult
                ))
            }
        },

        .setMlpRocItem = function(image_roc, parent_state, key, title, state_obj) {
            image_roc$addItem(key = key)
            image_item <- image_roc$get(key = key)
            image_item$setTitle(title)
            image_item$setState(state_obj)
            parent_state[[key]] <- state_obj
            parent_state
        },

        .addMlpRocRow = function(rocTable, row_name, y_true, y_prob, mult) {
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
                coords <- try(pROC::coords(r, x="best", best.method="youden", ret=c("threshold", "specificity", "sensitivity")), silent=TRUE)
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
                    sp     <- as.numeric(coords[1, "specificity"]) * mult
                    se     <- as.numeric(coords[1, "sensitivity"]) * mult
                } else {
                    if (is.matrix(coords)) {
                        coords <- coords[1, ]
                    }
                    cutoff <- as.numeric(coords["threshold"])
                    sp     <- as.numeric(coords["specificity"]) * mult
                    se     <- as.numeric(coords["sensitivity"]) * mult
                }

                direction <- as.character(r$direction)
                auc_val <- as.numeric(auc_val)

                rocTable$addRow(rowKey = row_name, values = list(
                    part = as.character(row_name),
                    auc = auc_val,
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
        },

        .populateMlpRocTable = function(ctx, full_res, ho_res, cv_res) {
            if (!(self$options$show_roc_table && requireNamespace("pROC", quietly = TRUE))) {
                self$results$rocTable$deleteRows()
                return()
            }

            rocTable <- self$results$rocTable
            rocTable$deleteRows()

            is_pct <- self$options$roc_unit == "percent"
            mult <- if (is_pct) 100 else 1
            C <- ctx$C
            y <- ctx$y
            y_levels <- ctx$y_levels
            partition <- ctx$partition
            val_prob <- ho_res$val_prob
            test_idx <- ho_res$test_idx
            cv_pred_probs <- cv_res$cv_pred_probs
            train_prob <- full_res$train_prob

            if (C == 2) {
                private$.addMlpRocRow(rocTable, .("Training"), ctx$y_num, train_prob, mult)
                if (partition == "holdout" && !is.null(val_prob)) {
                    private$.addMlpRocRow(rocTable, .("Hold-out Validation"), ctx$y_num[test_idx], val_prob, mult)
                } else if (partition == "kfold" && !is.null(cv_pred_probs)) {
                    private$.addMlpRocRow(rocTable, .("K-Fold Cross-Validation"), ctx$y_num, cv_pred_probs, mult)
                }
            } else if (self$options$multiclass_roc_type == "combined") {
                for (c in 1:C) {
                    lev <- y_levels[c]
                    private$.addMlpRocRow(rocTable, paste0(lev, " - ", .("Train")), as.numeric(as.integer(y) == c), train_prob[, c], mult)
                }
                if (partition == "holdout" && !is.null(val_prob)) {
                    for (c in 1:C) {
                        lev <- y_levels[c]
                        private$.addMlpRocRow(rocTable, paste0(lev, " - ", .("Val")), as.numeric(as.integer(y)[test_idx] == c), val_prob[, c], mult)
                    }
                } else if (partition == "kfold" && !is.null(cv_pred_probs)) {
                    for (c in 1:C) {
                        lev <- y_levels[c]
                        private$.addMlpRocRow(rocTable, paste0(lev, " - ", .("CV")), as.numeric(as.integer(y) == c), cv_pred_probs[, c], mult)
                    }
                }
            } else {
                for (c in 1:C) {
                    lev <- y_levels[c]
                    private$.addMlpRocRow(rocTable, paste0(lev, " - ", .("Train")), as.numeric(as.integer(y) == c), train_prob[, c], mult)
                    if (partition == "holdout" && !is.null(val_prob)) {
                        private$.addMlpRocRow(rocTable, paste0(lev, " - ", .("Val")), as.numeric(as.integer(y)[test_idx] == c), val_prob[, c], mult)
                    } else if (partition == "kfold" && !is.null(cv_pred_probs)) {
                        private$.addMlpRocRow(rocTable, paste0(lev, " - ", .("CV")), as.numeric(as.integer(y) == c), cv_pred_probs[, c], mult)
                    }
                }
            }
        },

        .populateMlpRoc = function(ctx, full_res, ho_res, cv_res) {
            if (!self$options$show_roc) {
                self$results$rocPlot$clear()
                self$results$rocTable$deleteRows()
                return()
            }

            partition <- ctx$partition
            can_run_roc <- (partition == "kfold" && cv_res$cv_errors == 0) ||
                (partition == "holdout" && !inherits(ho_res$fit_val, "try-error"))

            image_roc <- self$results$rocPlot
            image_roc$clear()
            if (!can_run_roc) return()

            parent_state <- list()
            C <- ctx$C
            y <- ctx$y
            y_levels <- ctx$y_levels
            val_prob <- ho_res$val_prob
            test_idx <- ho_res$test_idx
            cv_pred_probs <- cv_res$cv_pred_probs

            roc_opts <- list(
                roc_x = self$options$roc_x,
                roc_unit = self$options$roc_unit,
                show_roc_cut = self$options$show_roc_cut
            )

            if (C == 2) {
                roc_data <- c(list(
                    type = "binary", C = C, y_levels = y_levels, y = ctx$y_num,
                    train_prob = full_res$train_prob, val_prob = val_prob,
                    val_y = if (is.null(val_prob)) NULL else ctx$y_num[test_idx],
                    cv_prob = cv_pred_probs, partition = partition
                ), roc_opts)
                parent_state <- private$.setMlpRocItem(image_roc, parent_state, "binary", .("ROC Analysis Comparison"), roc_data)
            } else if (self$options$multiclass_roc_type == "combined") {
                roc_data_tr <- c(list(
                    type = "combined_training", C = C, y_levels = y_levels,
                    y = as.integer(y), train_prob = full_res$train_prob, partition = partition
                ), roc_opts)
                parent_state <- private$.setMlpRocItem(image_roc, parent_state, "combined_training", .("Combined ROC - Training"), roc_data_tr)

                roc_data_va <- c(list(
                    type = "combined_validation", C = C, y_levels = y_levels,
                    val_prob = val_prob,
                    val_y = if (is.null(val_prob)) NULL else as.integer(y)[test_idx],
                    cv_prob = cv_pred_probs, cv_y = as.integer(y), partition = partition
                ), roc_opts)
                val_title <- if (partition == "kfold") .("Combined ROC - Cross-Validation") else .("Combined ROC - Validation")
                parent_state <- private$.setMlpRocItem(image_roc, parent_state, "combined_validation", val_title, roc_data_va)
            } else {
                for (c in 1:C) {
                    lev <- y_levels[c]
                    roc_data_c <- c(list(
                        type = "separate", C = C, class_name = lev,
                        train_y = as.numeric(as.integer(y) == c),
                        train_prob = full_res$train_prob[, c],
                        val_y = if (is.null(val_prob)) NULL else as.numeric(as.integer(y)[test_idx] == c),
                        val_prob = if (is.null(val_prob)) NULL else val_prob[, c],
                        cv_y = if (is.null(cv_pred_probs)) NULL else as.numeric(as.integer(y) == c),
                        cv_prob = if (is.null(cv_pred_probs)) NULL else cv_pred_probs[, c],
                        partition = partition
                    ), roc_opts)
                    parent_state <- private$.setMlpRocItem(image_roc, parent_state, lev, jmvcore::format(.("ROC Analysis for {class}"), class = lev), roc_data_c)
                }
            }
            image_roc$setState(parent_state)

            private$.populateMlpRocTable(ctx, full_res, ho_res, cv_res)
        },

        .saveMlpPredictions = function(ctx, fit_full) {
            info_table <- self$results$infoTable
            if (isTRUE(self$options$predClass) || isTRUE(self$options$predProb)) {
                info_table$setNote("save_scope_note", .("Saved predictions (predClass / predProb) use the full-dataset model (in-sample)."))
            } else {
                info_table$setNote("save_scope_note", NULL)
            }

            if (!((self$options$predClass && self$results$predClass$isNotFilled()) ||
                  (self$options$predProb && self$results$predProb$isNotFilled()))) {
                return()
            }

            full_probs <- private$.predict_mlp(fit_full, ctx$X_matrix)
            full_prob_mat <- private$.mlpProbMat(full_probs, ctx$C)
            full_preds_idx <- private$.mlpPredictClasses(full_probs, ctx$C)

            full_classes <- ctx$y_levels[full_preds_idx]
            full_prob_val <- full_prob_mat[cbind(seq_along(full_preds_idx), full_preds_idx)]

            if (self$options$predClass && self$results$predClass$isNotFilled()) {
                self$results$predClass$setRowNums(rownames(ctx$clean_data))
                self$results$predClass$setValues(index = 1, factor(full_classes, levels = ctx$y_levels))
            }

            if (self$options$predProb && self$results$predProb$isNotFilled()) {
                self$results$predProb$setRowNums(rownames(ctx$clean_data))
                self$results$predProb$setValues(index = 1, as.numeric(full_prob_val))
            }
        },

        .getMlpTheme = function(theme, ggtheme) {
            fg <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L) theme$color[1] else "#333333"
            bg <- if (!is.null(theme) && !is.null(theme$fill) && length(theme$fill) >= 1L) theme$fill[1] else "#FFFFFF"
            pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
            ggtheme_obj <- if (is.null(ggtheme)) {
                ggplot2::theme_bw()
            } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                ggtheme[[1]]
            } else {
                ggtheme
            }
            list(fg = fg, bg = bg, pal_theme = pal_theme, ggtheme_obj = ggtheme_obj)
        },

        .getMlpColors = function(n, theme = NULL) {
            pal_brewer <- self$options$palBrewer
            pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
            if (!is.null(pal_brewer) && pal_brewer != "none") {
                max_c <- RColorBrewer::brewer.pal.info[pal_brewer, "maxcolors"]
                if (!is.na(max_c)) {
                    base_cols <- RColorBrewer::brewer.pal(max(3L, min(n, max_c)), pal_brewer)
                    if (n <= length(base_cols)) return(base_cols[seq_len(n)])
                    return(grDevices::colorRampPalette(base_cols)(n))
                }
            }
            jmvcore::colorPalette(n = max(1L, as.integer(n)), pal = pal_theme, type = "fill")
        },

        .importancePlot = function(image, ggtheme, theme, ...) {
            imp_df <- image$state
            if (is.null(imp_df)) return(FALSE)

            tinfo <- private$.getMlpTheme(theme, ggtheme)
            bar_col <- private$.getMlpColors(1L, theme)[1]

            p <- ggplot2::ggplot(imp_df, ggplot2::aes(x = reorder(var, imp), y = imp)) +
                ggplot2::geom_col(fill = bar_col, width = 0.6) +
                ggplot2::geom_text(
                    ggplot2::aes(label = sprintf("%.2f%%", imp)),
                    hjust = -0.15,
                    size = 3.5,
                    fontface = "bold",
                    color = tinfo$fg
                ) +
                ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
                ggplot2::coord_flip() +
                ggplot2::labs(
                    title = .("Predictor Importance"),
                    x = .("Predictor"),
                    y = .("Mean Decrease in Accuracy (%)")
                ) +
                (if (is.null(ggtheme)) tinfo$ggtheme_obj else ggtheme)

            print(p)
            return(TRUE)
        },

        .topoPlot = function(image, ggtheme, theme, ...) {
            topo <- image$state
            if (is.null(topo)) return(FALSE)

            tinfo <- private$.getMlpTheme(theme, ggtheme)
            cols <- private$.getMlpColors(2L, theme)
            col_neg <- cols[1]
            col_pos <- if (length(cols) >= 2L) cols[2] else cols[1]
            op <- graphics::par(col = tinfo$fg, col.main = tinfo$fg, fg = tinfo$fg)
            on.exit(graphics::par(op), add = TRUE)

            W <- topo$W
            layer_sizes <- topo$layer_sizes
            L <- length(layer_sizes) - 1
            
            activations <- topo$activations
            if (is.null(activations)) {
                activations <- c(rep("relu", L - 1), "sigmoid")
            }
            
            # Map X coordinates of layers
            x_coords <- 1:(L + 1)
            
            # Calculate coordinates for each node
            node_coords <- list()
            for (l in 1:(L+1)) {
                size_l <- layer_sizes[l]
                y_l <- seq(0.9, 0.1, length.out = size_l)
                if (size_l == 1) y_l <- 0.5
                node_coords[[l]] <- data.frame(
                    x = x_coords[l],
                    y = y_l,
                    label = if (l == 1) {
                        topo$input_names
                    } else if (l == L + 1) {
                        topo$output_names
                    } else {
                        paste0("H", l - 1, "_", 1:size_l)
                    }
                )
            }
            
            # Draw boundaries
            plot(1, type = "n", xlim = c(0.5, L + 2.0), ylim = c(-0.1, 1.1), axes = FALSE, xlab = "", ylab = "", main = .("Neural Network Architecture"), col.main = tinfo$fg)
            
            # Draw connection lines layer by layer
            for (l in 1:L) {
                w_l <- W[[l]]
                max_w_l <- max(abs(w_l), na.rm = TRUE)
                if (max_w_l == 0) max_w_l <- 1
                
                nodes_in <- node_coords[[l]]
                nodes_out <- node_coords[[l+1]]
                
                for (i in 1:nrow(nodes_in)) {
                    for (j in 1:nrow(nodes_out)) {
                        w <- w_l[i, j]
                        lwd_val <- abs(w) / max_w_l * 4 + 0.5
                        color_val <- if (w > 0) grDevices::adjustcolor(col_pos, alpha.f = 0.7) else grDevices::adjustcolor(col_neg, alpha.f = 0.7)
                        lines(c(nodes_in$x[i], nodes_out$x[j]), c(nodes_in$y[i], nodes_out$y[j]), col = color_val, lwd = lwd_val)
                    }
                }
            }
            
            # Label layers and activation functions
            sub_col <- grDevices::adjustcolor(tinfo$fg, alpha.f = 0.75)
            text(1, 1.06, .("Input Layer"), font = 2, cex = 1.0, col = tinfo$fg)
            
            if (L > 1) {
                for (h_idx in 1:(L-1)) {
                    act_name <- activations[h_idx]
                    act_label <- if (act_name == "relu") "ReLU"
                                 else if (act_name == "sigmoid") .("Sigmoid")
                                 else if (act_name == "tanh") "tanh"
                                 else if (act_name == "softmax") "Softmax"
                                 else act_name
                    
                    text(h_idx + 1, 1.06, paste0(.("Hidden Layer"), " ", h_idx), font = 2, cex = 1.0, col = tinfo$fg)
                    text(h_idx + 1, 1.00, paste0("(", act_label, ")"), font = 1, cex = 0.85, col = sub_col)
                }
            }
            
            out_act_name <- activations[L]
            out_act_label <- if (out_act_name == "sigmoid") .("Sigmoid")
                             else if (out_act_name == "softmax") "Softmax"
                             else out_act_name
            
            text(L + 1, 1.06, .("Output Layer"), font = 2, cex = 1.0, col = tinfo$fg)
            text(L + 1, 1.00, paste0("(", out_act_label, ")"), font = 1, cex = 0.85, col = sub_col)
            
            # Draw connection weights legend at the bottom center
            legend(
                "bottom", 
                legend = c(.("Positive Weight"), .("Negative Weight")), 
                col = c(col_pos, col_neg), 
                text.col = tinfo$fg,
                lwd = 2, 
                horiz = TRUE, 
                bty = "n", 
                cex = 0.9,
                inset = 0.05
            )
            
            # Draw nodes circles and text labels
            for (l in 1:(L+1)) {
                nodes <- node_coords[[l]]
                bg_col <- tinfo$bg
                border_col <- if (l == L + 1) col_pos else col_neg
                cex_val <- if (l == L+1) 7 else 6
                
                points(nodes$x, nodes$y, pch = 21, bg = bg_col, col = border_col, cex = cex_val, lwd = 2)
                
                if (l == 1) {
                    text(nodes$x - 0.10, nodes$y, nodes$label, pos = 2, cex = 0.85, font = 2, col = tinfo$fg)
                } else if (l == L + 1) {
                    text(nodes$x + 0.10, nodes$y, nodes$label, pos = 4, cex = 0.95, font = 2, col = tinfo$fg)
                } else {
                    text(nodes$x, nodes$y, paste0("H", l - 1, ".", 1:nrow(nodes)), cex = 0.75, font = 2, col = tinfo$fg)
                }
            }
            
            return(TRUE)
        },

        .curvePlot = function(image, ggtheme, theme, ...) {
            curve_data <- image$state
            if (is.null(curve_data)) return(FALSE)

            tinfo <- private$.getMlpTheme(theme, ggtheme)
            pal_brewer <- self$options$palBrewer

            # Localize the Dataset column values and swap the order in the legend (Validation first, then Training)
            curve_data$Dataset <- factor(
                ifelse(curve_data$Dataset == "Training", .("Training"), .("Validation")),
                levels = c(.("Validation"), .("Training"))
            )

            p <- ggplot2::ggplot(curve_data, ggplot2::aes(x = Iteration, y = Loss, color = Dataset)) +
                ggplot2::geom_line(linewidth = 1.2) +
                ggplot2::geom_point(size = 2) +
                ggplot2::labs(
                    title = .("MLP Classifier Learning Curve"),
                    x = .("Max Iterations (Epochs)"),
                    y = .("Cross-Entropy Loss")
                )

            if (!is.null(pal_brewer) && pal_brewer != "none") {
                color_vals <- stats::setNames(
                    private$.getMlpColors(2L, theme),
                    c(.("Validation"), .("Training"))
                )
                p <- p + tinfo$ggtheme_obj + ggplot2::scale_color_manual(values = color_vals)
            } else {
                p <- p + (if (is.null(ggtheme)) tinfo$ggtheme_obj else ggtheme)
            }

            p <- p + ggplot2::theme(legend.position = "bottom")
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

        .mlpActivate = function(x, name) {
            if (name == "sigmoid") {
                return(1 / (1 + exp(-pmin(pmax(x, -50), 50))))
            }
            if (name == "tanh") {
                return(tanh(x))
            }
            if (name == "softmax") {
                if (ncol(x) == 1) {
                    return(1 / (1 + exp(-pmin(pmax(x, -50), 50))))
                }
                max_x <- apply(x, 1, max)
                exps <- exp(x - max_x)
                return(exps / rowSums(exps))
            }
            x[x < 0] <- 0
            x
        },

        .mlpBackpropActivation = function(da, a, z, name) {
            if (name == "sigmoid") {
                return(da * a * (1 - a))
            }
            if (name == "tanh") {
                return(da * (1 - a^2))
            }
            if (name == "softmax") {
                # Full vector-Jacobian product for softmax: dL/dz = a * (dL/da - rowSums(dL/da * a))
                dot_da <- matrix(rowSums(da * a), nrow = nrow(da), ncol = ncol(da))
                return(a * (da - dot_da))
            }
            res <- z
            res[z > 0] <- 1
            res[z <= 0] <- 0
            da * res
        },

        .mlpComputeGradients = function(X, y, W, b, activations, decay) {
            N <- nrow(X)
            L <- length(W)
            C_out <- if (is.matrix(y)) ncol(y) else 1

            A <- vector("list", L + 1)
            Z <- vector("list", L)
            A[[1]] <- X
            for (l in seq_len(L)) {
                Z[[l]] <- A[[l]] %*% W[[l]] + matrix(1, nrow = N, ncol = 1) %*% b[[l]]
                A[[l + 1]] <- private$.mlpActivate(Z[[l]], activations[l])
            }

            p_out <- pmin(pmax(A[[L + 1]], 1e-15), 1 - 1e-15)
            bce_loss <- if (C_out > 1) {
                mean(-rowSums(y * log(p_out)))
            } else {
                mean(-(y * log(p_out) + (1 - y) * log(1 - p_out)))
            }
            reg_loss <- if (decay > 0) {
                (decay / (2 * N)) * sum(vapply(W, function(w) sum(w^2), numeric(1)))
            } else {
                0
            }

            dW <- vector("list", L)
            db <- vector("list", L)
            dZ <- vector("list", L)

            dZ[[L]] <- A[[L + 1]] - y
            dW[[L]] <- (t(A[[L]]) %*% dZ[[L]]) / N
            db_vec <- colMeans(dZ[[L]], na.rm = TRUE)
            dim(db_vec) <- c(1, length(db_vec))
            db[[L]] <- db_vec

            if (L > 1) {
                for (l in (L - 1):1) {
                    da <- dZ[[l + 1]] %*% t(W[[l + 1]])
                    dZ[[l]] <- private$.mlpBackpropActivation(da, A[[l + 1]], Z[[l]], activations[l])
                    dW[[l]] <- (t(A[[l]]) %*% dZ[[l]]) / N
                    db_vec <- colMeans(dZ[[l]], na.rm = TRUE)
                    dim(db_vec) <- c(1, length(db_vec))
                    db[[l]] <- db_vec
                }
            }

            if (decay > 0) {
                for (l in seq_len(L)) {
                    dW[[l]] <- dW[[l]] + (decay / N) * W[[l]]
                }
            }

            list(loss = bce_loss + reg_loss, dW = dW, db = db)
        },

        .fit_mlp = function(X, y, hidden_sizes, hidden_activation, out_activation, decay, maxit, rang, lr = 0.01) {
            N <- nrow(X)
            D <- ncol(X)
            
            C_out <- if (is.matrix(y)) ncol(y) else 1
            layer_sizes <- c(D, hidden_sizes, C_out)
            L <- length(layer_sizes) - 1
            
            activations <- c(rep(hidden_activation, L-1), out_activation)
            if (C_out > 1) {
                activations[L] <- "softmax"
            }
            
            set.seed(self$options$seed)
            W <- list()
            b <- list()
            
            for (l in 1:L) {
                n_in <- layer_sizes[l]
                n_out <- layer_sizes[l+1]
                
                act_l <- activations[l]
                
                if (act_l == "relu") {
                    W[[l]] <- matrix(rnorm(n_in * n_out, mean = 0, sd = sqrt(2 / n_in)), nrow = n_in, ncol = n_out)
                } else {
                    W[[l]] <- matrix(runif(n_in * n_out, min = -rang, max = rang), nrow = n_in, ncol = n_out)
                }
                b[[l]] <- matrix(0, nrow = 1, ncol = n_out)
            }
            
            beta1 <- 0.9
            beta2 <- 0.999
            eps <- 1e-8
            
            mW <- lapply(W, function(w) matrix(0, nrow = nrow(w), ncol = ncol(w)))
            mb <- lapply(b, function(bi) matrix(0, nrow = nrow(bi), ncol = ncol(bi)))
            vW <- mW
            vb <- mb
            
            loss_history <- numeric(maxit)
            
            for (epoch in 1:maxit) {
                if (epoch %% 50 == 0) private$.checkpoint()
                grad <- private$.mlpComputeGradients(X, y, W, b, activations, decay)
                loss_history[epoch] <- grad$loss
                
                for (l in 1:L) {
                    mW[[l]] <- beta1 * mW[[l]] + (1 - beta1) * grad$dW[[l]]
                    vW[[l]] <- beta2 * vW[[l]] + (1 - beta2) * (grad$dW[[l]]^2)
                    mW_hat <- mW[[l]] / (1 - beta1^epoch)
                    vW_hat <- vW[[l]] / (1 - beta2^epoch)
                    W[[l]] <- W[[l]] - lr * mW_hat / (sqrt(vW_hat) + eps)
                    
                    mb[[l]] <- beta1 * mb[[l]] + (1 - beta1) * grad$db[[l]]
                    vb[[l]] <- beta2 * vb[[l]] + (1 - beta2) * (grad$db[[l]]^2)
                    mb_hat <- mb[[l]] / (1 - beta1^epoch)
                    vb_hat <- vb[[l]] / (1 - beta2^epoch)
                    b[[l]] <- b[[l]] - lr * mb_hat / (sqrt(vb_hat) + eps)
                }
            }
            
            list(
                W = W,
                b = b,
                hidden_sizes = hidden_sizes,
                hidden_activation = hidden_activation,
                out_activation = out_activation,
                activations = activations,
                loss_history = loss_history,
                layer_sizes = layer_sizes,
                L = L
            )
        },

        .predict_mlp = function(model, X) {
            N <- nrow(X)
            L <- model$L
            W <- model$W
            b <- model$b
            activations <- model$activations
            
            A <- X
            for (l in 1:L) {
                Z <- A %*% W[[l]] + matrix(1, nrow = N, ncol = 1) %*% b[[l]]
                A <- private$.mlpActivate(Z, activations[l])
            }
            return(A)
        }
    )
)
