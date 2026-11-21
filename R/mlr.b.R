# This file is a generated template, your changes will not be overwritten

mLRClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mLRClass",
    inherit = mLRBase,
    private = list(
        
        .step_fallback = FALSE,

        .init = function() {
            private$.initOutputs()
        },
        
        .run = function() {
            private$.step_fallback <- FALSE
            old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
            has_old_seed <- !is.null(old_seed)
            on.exit({
                if (has_old_seed) {
                    assign(".Random.seed", old_seed, envir = .GlobalEnv)
                } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                    rm(".Random.seed", envir = .GlobalEnv)
                }
            }, add = TRUE)

            ctx <- private$.prepareLmrContext()
            if (is.null(ctx)) return()

            full_res <- private$.fitFullLmrModel(ctx)
            val_res <- private$.runLmrValidation(ctx)

            private$.populate_info_table(
                method = ctx$method,
                alpha = ctx$alpha,
                lasso_choice = ctx$lasso_choice,
                partition = ctx$partition,
                val_split = ctx$val_split * 100,
                cv_folds = ctx$cv_folds,
                cv_repeats = ctx$cv_repeats,
                train_acc = full_res$train_acc,
                train_auc = full_res$train_auc,
                val_acc = val_res$val_acc,
                val_auc = val_res$val_auc,
                cv_acc = val_res$cv_acc,
                cv_auc = val_res$cv_auc,
                X_selected = full_res$X_selected,
                covs = ctx$covs,
                factors = ctx$factors,
                ref_level = ctx$y_levels[1],
                is_multinomial = ctx$is_multinomial
            )

            private$.saveLmrPredictions(ctx, full_res)
            eval_ctx <- private$.buildLmrEvalContext(ctx, full_res, val_res)
            private$.populateLmrRiskStrat(ctx, eval_ctx)
            private$.populateLmrMisclassified(ctx, eval_ctx)
            private$.populateLmrRoc(ctx, full_res, val_res)
        },

        .lmrPredictions = function(prob) {
            ifelse(prob >= 0.5, 1, 0)
        },

        .lmrAccuracy = function(pred, target) {
            mean(pred == target) * 100
        },

        .prepareLmrContext = function() {
            dep <- self$options$dep
            covs <- self$options$covs
            factors <- self$options$factors

            if (is.null(dep) || (length(covs) == 0 && length(factors) == 0)) {
                return(NULL)
            }

            data_vars <- c(dep, covs, factors)
            dat <- self$data
            if (!is.null(self$options$group) && !is.null(self$options$selgroup) && self$options$selgroup != "") {
                subs <- paste(self$options$group, " == \"", self$options$selgroup, "\"", sep="")
                notice <- jmvcore::Notice$new(self$options, name='.filter',
                    type=jmvcore::NoticeType$INFO,
                    content=jmvcore::format(.("Dataset restricted to group: {g}"), g=subs))
                self$results$insert(1, notice)
                dat <- dat[dat[[self$options$group]] == self$options$selgroup, , drop=FALSE]
            }

            clean_data <- na.omit(dat[, data_vars, drop=FALSE])
            if (nrow(clean_data) < 15) {
                jmvcore::reject(.("The dataset has too few complete cases to perform logistic regression (minimum 15 cases required)."))
            }

            y <- droplevels(as.factor(clean_data[[dep]]))
            y_levels <- levels(y)
            refLevel <- self$options$refLevel
            if (!is.null(refLevel) && refLevel != "" && refLevel %in% y_levels) {
                y <- relevel(y, ref = refLevel)
                y_levels <- levels(y)
            }

            num_levels <- length(y_levels)
            if (num_levels < 2) {
                jmvcore::reject(.("Dependent variable must have at least two levels."))
            }

            is_multinomial <- num_levels > 2
            if (!is_multinomial) {
                pos_class_label <- y_levels[2]
                neg_class_label <- y_levels[1]
                y_num <- ifelse(y == pos_class_label, 1, 0)
                y_target <- y_num
            } else {
                pos_class_label <- NULL
                neg_class_label <- y_levels[1]
                y_num <- NULL
                y_target <- y
            }

            formula_str <- jmvcore::composeFormula(NULL, c(covs, factors))
            X_all <- model.matrix(as.formula(formula_str), data = clean_data)
            assign_attr <- attr(X_all, 'assign')[-1]
            X_all <- X_all[, -1, drop = FALSE]
            attr(X_all, 'assign') <- assign_attr
            colnames(X_all) <- gsub("^`|`$", "", colnames(X_all))

            method <- self$options$method
            list(
                dep = dep,
                covs = covs,
                factors = factors,
                clean_data = clean_data,
                y = y,
                y_levels = y_levels,
                num_levels = num_levels,
                is_multinomial = is_multinomial,
                pos_class_label = pos_class_label,
                neg_class_label = neg_class_label,
                y_num = y_num,
                y_target = y_target,
                X_all = X_all,
                method = method,
                alpha = ifelse(method == "elastic", as.numeric(self$options$elastic_alpha), 1.0),
                lasso_choice = self$options$lasso_penalty,
                partition = self$options$partition,
                val_split = as.numeric(self$options$val_split) / 100,
                cv_folds = as.integer(self$options$cv_folds),
                cv_repeats = as.integer(self$options$cv_repeats)
            )
        },

        .fitFullLmrModel = function(ctx) {
            set.seed(self$options$seed)
            selected_features <- private$.select_active_features(
                X = ctx$X_all,
                y = ctx$y_target,
                clean_data = ctx$clean_data,
                dep = ctx$dep,
                covs = ctx$covs,
                factors = ctx$factors,
                method = ctx$method,
                alpha = ctx$alpha,
                lasso_choice = ctx$lasso_choice
            )

            X_selected <- ctx$X_all[, selected_features, drop = FALSE]
            if (ctx$is_multinomial) {
                if (isTRUE(self$options$firth)) {
                    self$results$insert(1, jmvcore::Notice$new(self$options, name="firthMultiNotice",
                        type=jmvcore::NoticeType$WARNING,
                        content=jmvcore::.("Firth's penalized likelihood is currently only supported for binary logistic regression. Falling back to standard multinomial model.")))
                }
                fit_full <- private$.fit_multinom(X_selected, ctx$y_target)
            } else {
                fit_full <- private$.fit_standard_glm(X_selected, ctx$y_num, pl = TRUE)
            }

            private$.populate_coefficients_table(fit_full, X_selected, ctx$is_multinomial, ctx$y_levels)

            if (self$options$showForest) {
                forest_data <- private$.prepare_forest_data(fit_full, X_selected, ctx$is_multinomial, ctx$y_levels)
                self$results$forestPlot$setState(forest_data)
            }

            if (self$options$show_formula) {
                formula_html <- private$.generate_formula_html(fit_full, ctx$is_multinomial, ctx$y_levels)
                self$results$formulaHtml$setContent(formula_html)
                self$results$formulaHtml$setVisible(TRUE)
            } else {
                self$results$formulaHtml$setVisible(FALSE)
            }

            if (ctx$is_multinomial) {
                train_prob <- predict(fit_full, type = "probs")
                train_pred <- predict(fit_full, type = "class")
                train_acc <- mean(train_pred == ctx$y_target) * 100
                r_train_roc <- try(pROC::multiclass.roc(ctx$y_target, train_prob, quiet = TRUE), silent = TRUE)
                train_auc <- if (inherits(r_train_roc, "try-error")) NA else as.numeric(pROC::auc(r_train_roc))
            } else {
                train_prob <- predict(fit_full, type = "response")
                train_pred <- private$.lmrPredictions(train_prob)
                train_acc <- private$.lmrAccuracy(train_pred, ctx$y_num)
                r_train_roc <- try(pROC::roc(ctx$y_num, train_prob, quiet = TRUE), silent = TRUE)
                train_auc <- if (inherits(r_train_roc, "try-error")) NA else as.numeric(pROC::auc(r_train_roc))
            }

            list(
                fit_full = fit_full,
                X_selected = X_selected,
                train_prob = train_prob,
                train_acc = train_acc,
                train_auc = train_auc
            )
        },

        .runLmrHoldout = function(ctx) {
            if (ctx$is_multinomial) {
                test_idx <- c()
                for (lvl in ctx$y_levels) {
                    idx_lvl <- which(ctx$y_target == lvl)
                    n_lvl_test <- max(1, round(length(idx_lvl) * ctx$val_split))
                    if (length(idx_lvl) > 1) {
                        test_idx <- c(test_idx, sample(idx_lvl, n_lvl_test))
                    } else {
                        test_idx <- c(test_idx, idx_lvl)
                    }
                }
            } else {
                idx_pos <- which(ctx$y_num == 1)
                idx_neg <- which(ctx$y_num == 0)
                n_pos_test <- max(1, round(length(idx_pos) * ctx$val_split))
                n_neg_test <- max(1, round(length(idx_neg) * ctx$val_split))
                test_idx <- c(sample(idx_pos, n_pos_test), sample(idx_neg, n_neg_test))
            }

            train_idx <- setdiff(1:nrow(ctx$X_all), test_idx)
            X_train_full <- ctx$X_all[train_idx, , drop = FALSE]
            attr(X_train_full, 'assign') <- attr(ctx$X_all, 'assign')
            y_train <- ctx$y_target[train_idx]
            clean_data_train <- ctx$clean_data[train_idx, , drop = FALSE]

            train_selected <- private$.select_active_features(
                X = X_train_full,
                y = y_train,
                clean_data = clean_data_train,
                dep = ctx$dep,
                covs = ctx$covs,
                factors = ctx$factors,
                method = ctx$method,
                alpha = ctx$alpha,
                lasso_choice = ctx$lasso_choice
            )

            X_train_selected <- X_train_full[, train_selected, drop = FALSE]
            X_test_selected <- ctx$X_all[test_idx, train_selected, drop = FALSE]

            if (ctx$is_multinomial) {
                fit_train <- private$.fit_multinom(X_train_selected, y_train)
                val_prob <- predict(fit_train, newdata = as.data.frame(X_test_selected), type = "probs")
                if (is.null(dim(val_prob))) {
                    val_prob <- matrix(val_prob, nrow = 1L, dimnames = list(NULL, names(val_prob)))
                }
                val_y <- ctx$y_target[test_idx]
                val_pred <- predict(fit_train, newdata = as.data.frame(X_test_selected), type = "class")
                val_acc <- mean(val_pred == val_y) * 100
                r_val_roc <- try(pROC::multiclass.roc(val_y, val_prob, quiet = TRUE), silent = TRUE)
                val_auc <- if (inherits(r_val_roc, "try-error")) NA else as.numeric(pROC::auc(r_val_roc))
            } else {
                fit_train <- private$.fit_standard_glm(X_train_selected, y_train, pl = FALSE)
                val_prob <- predict(fit_train, newdata = as.data.frame(X_test_selected), type = "response")
                val_y <- ctx$y_num[test_idx]
                val_pred <- private$.lmrPredictions(val_prob)
                val_acc <- private$.lmrAccuracy(val_pred, val_y)
                r_val_roc <- try(pROC::roc(val_y, val_prob, quiet = TRUE), silent = TRUE)
                val_auc <- if (inherits(r_val_roc, "try-error")) NA else as.numeric(pROC::auc(r_val_roc))
            }

            list(val_acc = val_acc, val_auc = val_auc, val_prob = val_prob, val_y = val_y, test_idx = test_idx)
        },

        .runSingleLmrCvFold = function(ctx, tr_idx, t_idx, y_source) {
            private$.checkpoint()
            X_tr_full <- ctx$X_all[tr_idx, , drop = FALSE]
            attr(X_tr_full, 'assign') <- attr(ctx$X_all, 'assign')
            y_tr <- y_source[tr_idx]
            clean_data_tr <- ctx$clean_data[tr_idx, , drop = FALSE]

            tr_selected <- private$.select_active_features(
                X = X_tr_full,
                y = y_tr,
                clean_data = clean_data_tr,
                dep = ctx$dep,
                covs = ctx$covs,
                factors = ctx$factors,
                method = ctx$method,
                alpha = ctx$alpha,
                lasso_choice = ctx$lasso_choice
            )

            X_tr_selected <- X_tr_full[, tr_selected, drop = FALSE]
            X_te_selected <- ctx$X_all[t_idx, tr_selected, drop = FALSE]

            if (ctx$is_multinomial) {
                fit_cv_fold <- try(private$.fit_multinom(X_tr_selected, y_tr), silent = TRUE)
                if (inherits(fit_cv_fold, "try-error")) return(list(ok = FALSE))
                list(
                    ok = TRUE,
                    probs = predict(fit_cv_fold, newdata = as.data.frame(X_te_selected), type = "probs"),
                    classes = predict(fit_cv_fold, newdata = as.data.frame(X_te_selected), type = "class")
                )
            } else {
                fit_cv_fold <- try(private$.fit_standard_glm(X_tr_selected, y_tr, pl = FALSE), silent = TRUE)
                if (inherits(fit_cv_fold, "try-error")) return(list(ok = FALSE))
                list(
                    ok = TRUE,
                    probs = predict(fit_cv_fold, newdata = as.data.frame(X_te_selected), type = "response")
                )
            }
        },

        .runLmrKfold = function(ctx) {
            folds <- private$.create_stratified_folds(ctx$y_target, ctx$cv_folds)
            n_obs <- nrow(ctx$X_all)
            cv_errors <- 0
            cv_acc <- NA
            cv_auc <- NA
            cv_prob <- NULL
            cv_y <- NULL

            if (ctx$is_multinomial) {
                cv_pred_probs <- matrix(NA, nrow = n_obs, ncol = ctx$num_levels)
                colnames(cv_pred_probs) <- ctx$y_levels
                cv_pred_classes <- factor(rep(NA, n_obs), levels = ctx$y_levels)

                for (k in 1:ctx$cv_folds) {
                    t_idx <- folds[[k]]
                    tr_idx <- setdiff(1:n_obs, t_idx)
                    fold_res <- private$.runSingleLmrCvFold(ctx, tr_idx, t_idx, ctx$y_target)
                    if (fold_res$ok) {
                        cv_pred_probs[t_idx, ] <- fold_res$probs
                        cv_pred_classes[t_idx] <- fold_res$classes
                    } else {
                        cv_errors <- cv_errors + 1
                    }
                }

                if (cv_errors == 0) {
                    cv_prob <- cv_pred_probs
                    cv_y <- ctx$y_target
                    cv_acc <- mean(cv_pred_classes == cv_y) * 100
                    r_cv_roc <- try(pROC::multiclass.roc(cv_y, cv_prob, quiet = TRUE), silent = TRUE)
                    cv_auc <- if (inherits(r_cv_roc, "try-error")) NA else as.numeric(pROC::auc(r_cv_roc))
                }
            } else {
                cv_pred_probs <- numeric(n_obs)
                for (k in 1:ctx$cv_folds) {
                    t_idx <- folds[[k]]
                    tr_idx <- setdiff(1:n_obs, t_idx)
                    fold_res <- private$.runSingleLmrCvFold(ctx, tr_idx, t_idx, ctx$y_num)
                    if (fold_res$ok) {
                        cv_pred_probs[t_idx] <- fold_res$probs
                    } else {
                        cv_errors <- cv_errors + 1
                    }
                }

                if (cv_errors == 0) {
                    cv_prob <- cv_pred_probs
                    cv_y <- ctx$y_num
                    cv_pred <- private$.lmrPredictions(cv_prob)
                    cv_acc <- private$.lmrAccuracy(cv_pred, cv_y)
                    r_cv_roc <- try(pROC::roc(cv_y, cv_prob, quiet = TRUE), silent = TRUE)
                    cv_auc <- if (inherits(r_cv_roc, "try-error")) NA else as.numeric(pROC::auc(r_cv_roc))
                }
            }

            if (cv_errors > 0) {
                self$results$insert(1, jmvcore::Notice$new(self$options,
                    name = "mlrCvErrorNotice",
                    type = jmvcore::NoticeType$WARNING,
                    content = jmvcore::format(.("Cross-validation encountered model fitting errors in {n} fold(s). Validation performance metrics could not be computed."), n = cv_errors)
                ))
            }

            list(cv_acc = cv_acc, cv_auc = cv_auc, cv_prob = cv_prob, cv_y = cv_y)
        },

        .runLmrRepeatedKfold = function(ctx) {
            n_obs <- nrow(ctx$X_all)
            cv_repeats <- ctx$cv_repeats
            rep_accs <- numeric(cv_repeats)
            cv_errors <- 0
            cv_acc <- NA
            cv_auc <- NA
            cv_prob <- NULL
            cv_y <- NULL

            if (ctx$is_multinomial) {
                subject_probs <- matrix(0, nrow = n_obs, ncol = ctx$num_levels)
                colnames(subject_probs) <- ctx$y_levels

                for (r in 1:cv_repeats) {
                    folds <- private$.create_stratified_folds(ctx$y_target, ctx$cv_folds)
                    fold_classes <- factor(rep(NA, n_obs), levels = ctx$y_levels)
                    fold_probs <- matrix(0, nrow = n_obs, ncol = ctx$num_levels)
                    colnames(fold_probs) <- ctx$y_levels

                    for (k in 1:ctx$cv_folds) {
                        t_idx <- folds[[k]]
                        tr_idx <- setdiff(1:n_obs, t_idx)
                        fold_res <- private$.runSingleLmrCvFold(ctx, tr_idx, t_idx, ctx$y_target)
                        if (fold_res$ok) {
                            fold_probs[t_idx, ] <- fold_res$probs
                            fold_classes[t_idx] <- fold_res$classes
                            subject_probs[t_idx, ] <- subject_probs[t_idx, ] + fold_res$probs
                        } else {
                            cv_errors <- cv_errors + 1
                        }
                    }
                    rep_accs[r] <- mean(fold_classes == ctx$y_target) * 100
                }

                if (cv_errors == 0) {
                    cv_acc <- mean(rep_accs, na.rm = TRUE)
                    cv_prob <- subject_probs / cv_repeats
                    cv_y <- ctx$y_target
                    r_cv_roc <- try(pROC::multiclass.roc(cv_y, cv_prob, quiet = TRUE), silent = TRUE)
                    cv_auc <- if (inherits(r_cv_roc, "try-error")) NA else as.numeric(pROC::auc(r_cv_roc))
                }
            } else {
                subject_probs <- numeric(n_obs)
                for (r in 1:cv_repeats) {
                    folds <- private$.create_stratified_folds(ctx$y_num, ctx$cv_folds)
                    fold_probs <- numeric(n_obs)

                    for (k in 1:ctx$cv_folds) {
                        t_idx <- folds[[k]]
                        tr_idx <- setdiff(1:n_obs, t_idx)
                        fold_res <- private$.runSingleLmrCvFold(ctx, tr_idx, t_idx, ctx$y_num)
                        if (fold_res$ok) {
                            fold_probs[t_idx] <- fold_res$probs
                            subject_probs[t_idx] <- subject_probs[t_idx] + fold_res$probs
                        } else {
                            cv_errors <- cv_errors + 1
                        }
                    }
                    r_pred <- private$.lmrPredictions(fold_probs)
                    rep_accs[r] <- private$.lmrAccuracy(r_pred, ctx$y_num)
                }

                if (cv_errors == 0) {
                    cv_acc <- mean(rep_accs, na.rm = TRUE)
                    cv_prob <- subject_probs / cv_repeats
                    cv_y <- ctx$y_num
                    r_cv_roc <- try(pROC::roc(cv_y, cv_prob, quiet = TRUE), silent = TRUE)
                    cv_auc <- if (inherits(r_cv_roc, "try-error")) NA else as.numeric(pROC::auc(r_cv_roc))
                }
            }

            if (cv_errors > 0) {
                self$results$insert(1, jmvcore::Notice$new(self$options,
                    name = "mlrCvErrorNotice",
                    type = jmvcore::NoticeType$WARNING,
                    content = jmvcore::format(.("Cross-validation encountered model fitting errors in {n} fold(s). Validation performance metrics could not be computed."), n = cv_errors)
                ))
            }

            list(cv_acc = cv_acc, cv_auc = cv_auc, cv_prob = cv_prob, cv_y = cv_y)
        },

        .runLmrValidation = function(ctx) {
            val_res <- list(
                val_acc = NA, val_auc = NA, val_prob = NULL, val_y = NULL, test_idx = NULL,
                cv_acc = NA, cv_auc = NA, cv_prob = NULL, cv_y = NULL
            )
            set.seed(self$options$seed)
            private$.checkpoint()

            if (ctx$partition == "holdout") {
                ho <- private$.runLmrHoldout(ctx)
                val_res$val_acc <- ho$val_acc
                val_res$val_auc <- ho$val_auc
                val_res$val_prob <- ho$val_prob
                val_res$val_y <- ho$val_y
                val_res$test_idx <- ho$test_idx
            } else if (ctx$partition == "kfold") {
                kf <- private$.runLmrKfold(ctx)
                val_res$cv_acc <- kf$cv_acc
                val_res$cv_auc <- kf$cv_auc
                val_res$cv_prob <- kf$cv_prob
                val_res$cv_y <- kf$cv_y
            } else if (ctx$partition == "repeated_kfold") {
                rkf <- private$.runLmrRepeatedKfold(ctx)
                val_res$cv_acc <- rkf$cv_acc
                val_res$cv_auc <- rkf$cv_auc
                val_res$cv_prob <- rkf$cv_prob
                val_res$cv_y <- rkf$cv_y
            }
            val_res
        },

        .getLmrPredProbMeta = function(is_multinomial, pos_label = NULL) {
            if (is_multinomial) {
                list(
                    title = .("Predicted Class Probability"),
                    description = .("Logistic Regression Predicted Class Probability (Max-Class)")
                )
            } else {
                list(
                    title = .("Predicted Positive-Class Probability"),
                    description = if (!is.null(pos_label)) {
                        jmvcore::format(.("Logistic Regression Predicted Probability of Positive Class ({level})"), level = pos_label)
                    } else {
                        .("Logistic Regression Predicted Probability of Positive Class")
                    }
                )
            }
        },

        .saveLmrPredictions = function(ctx, full_res) {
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

            prob_meta <- private$.getLmrPredProbMeta(ctx$is_multinomial, ctx$pos_class_label)
            self$results$predProb$setTitle(prob_meta$title)
            self$results$predProb$setDescription(prob_meta$description)

            X_df <- as.data.frame(full_res$X_selected)
            if (ctx$is_multinomial) {
                full_probs <- predict(full_res$fit_full, newdata = X_df, type = "probs")
                if (is.null(dim(full_probs))) {
                    full_probs <- matrix(full_probs, nrow = 1L, dimnames = list(NULL, names(full_probs)))
                }
                full_classes <- predict(full_res$fit_full, newdata = X_df, type = "class")
                pred_prob_vals <- apply(full_probs, 1, max)
                pred_class_vals <- as.character(full_classes)
            } else {
                full_probs <- predict(full_res$fit_full, newdata = X_df, type = "response")
                pred_class_vals <- ifelse(full_probs >= 0.5, ctx$pos_class_label, ctx$neg_class_label)
                pred_prob_vals <- full_probs
            }

            if (self$options$predClass && self$results$predClass$isNotFilled()) {
                self$results$predClass$setRowNums(rownames(ctx$clean_data))
                self$results$predClass$setValues(index = 1, factor(pred_class_vals, levels = ctx$y_levels))
            }

            if (self$options$predProb && self$results$predProb$isNotFilled()) {
                self$results$predProb$setRowNums(rownames(ctx$clean_data))
                self$results$predProb$setValues(index = 1, as.numeric(pred_prob_vals))
            }
        },

        .buildLmrEvalContext = function(ctx, full_res, val_res) {
            eval_y <- ctx$y
            eval_y_num <- ctx$y_num
            eval_row_ids <- as.integer(rownames(ctx$clean_data))
            eval_scope <- "insample"
            partition <- ctx$partition

            if (partition == "holdout" && !is.null(val_res$val_prob) && !is.null(val_res$test_idx)) {
                eval_probs <- val_res$val_prob
                eval_y <- ctx$y[val_res$test_idx]
                if (!ctx$is_multinomial) {
                    eval_y_num <- ctx$y_num[val_res$test_idx]
                }
                eval_row_ids <- eval_row_ids[val_res$test_idx]
                eval_scope <- "holdout"
            } else if (partition %in% c("kfold", "repeated_kfold") && !is.null(val_res$cv_prob)) {
                eval_probs <- val_res$cv_prob
                eval_scope <- partition
            } else {
                eval_probs <- full_res$train_prob
            }

            if (ctx$is_multinomial) {
                if (is.null(dim(eval_probs))) {
                    eval_probs <- matrix(eval_probs, nrow = 1L, dimnames = list(NULL, names(eval_probs)))
                }
                if (all(ctx$y_levels %in% colnames(eval_probs))) {
                    eval_probs <- eval_probs[, ctx$y_levels, drop = FALSE]
                }
                pred_idx <- max.col(eval_probs, ties.method = "first")
                pred_labels <- ctx$y_levels[pred_idx]
                conf_vals <- eval_probs[cbind(seq_len(nrow(eval_probs)), pred_idx)]
                pos_probs <- NULL
            } else {
                pos_probs <- as.numeric(eval_probs)
                pred_labels <- ifelse(pos_probs >= 0.5, ctx$pos_class_label, ctx$neg_class_label)
                conf_vals <- ifelse(pos_probs >= 0.5, pos_probs, 1 - pos_probs)
            }

            eval_scope_note <- switch(eval_scope,
                holdout = .("Evaluated on the hold-out validation set (out-of-sample)."),
                kfold = .("Evaluated using K-fold cross-validation predictions (out-of-sample)."),
                repeated_kfold = .("Evaluated using repeated stratified K-fold cross-validation probabilities averaged across repeats (out-of-sample)."),
                insample = .("Validation predictions unavailable; evaluated in-sample using the full-dataset model."),
                NULL
            )

            list(
                eval_y = eval_y,
                eval_y_num = eval_y_num,
                eval_row_ids = eval_row_ids,
                pos_probs = pos_probs,
                pred_labels = pred_labels,
                conf_vals = conf_vals,
                eval_scope_note = eval_scope_note
            )
        },

        .populateLmrRiskStrat = function(ctx, eval_ctx) {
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

            if (!ctx$is_multinomial) {
                pos_probs <- eval_ctx$pos_probs
                valid_mask <- !is.na(pos_probs)
                y_pos <- (eval_ctx$eval_y_num == 1)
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

        .populateLmrMisclassified = function(ctx, eval_ctx) {
            if (!self$options$show_misclassified) return()

            misc_table <- self$results$misclassifiedTable
            misc_table$deleteRows()

            orig_row_nums <- eval_ctx$eval_row_ids
            actual_chars <- as.character(eval_ctx$eval_y)
            pred_chars <- eval_ctx$pred_labels
            conf_vals <- eval_ctx$conf_vals

            misc_count <- 0
            max_misc_rows <- 100
            for (i in seq_along(actual_chars)) {
                act_val <- actual_chars[i]
                pred_val <- pred_chars[i]

                if (!is.na(act_val) && !is.na(pred_val) && act_val != pred_val) {
                    misc_count <- misc_count + 1
                    if (misc_count <= max_misc_rows) {
                        max_p <- conf_vals[i]
                        err_str <- if (!ctx$is_multinomial) {
                            if (act_val == ctx$neg_class_label && pred_val == ctx$pos_class_label) {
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

        .setLmrRocItem = function(image_roc, parent_state, key, title, state_obj) {
            image_roc$addItem(key = key)
            image_item <- image_roc$get(key = key)
            image_item$setTitle(title)
            image_item$setState(state_obj)
            parent_state[[key]] <- state_obj
            parent_state
        },

        .addLmrRocRow = function(rocTable, row_name, y_true, y_prob, mult) {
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

        .populateLmrRoc = function(ctx, full_res, val_res) {
            if (!self$options$show_roc) return()

            image_roc <- self$results$rocPlot
            image_roc$clear()
            parent_state <- list()
            multiclass_roc_type <- self$options$multiclass_roc_type
            y_levels <- ctx$y_levels
            partition <- ctx$partition

            roc_opts <- list(
                roc_x = self$options$roc_x,
                roc_unit = self$options$roc_unit,
                show_roc_cut = self$options$show_roc_cut
            )

            if (!ctx$is_multinomial) {
                roc_data <- c(list(
                    type = "binary", y_levels = y_levels, y = ctx$y_target,
                    train_prob = full_res$train_prob,
                    val_prob = val_res$val_prob, val_y = val_res$val_y,
                    cv_prob = val_res$cv_prob, cv_y = val_res$cv_y,
                    partition = partition
                ), roc_opts)
                parent_state <- private$.setLmrRocItem(image_roc, parent_state, "binary", .("ROC Analysis Comparison"), roc_data)
            } else if (multiclass_roc_type == "combined") {
                roc_data_tr <- c(list(
                    type = "combined_training", y_levels = y_levels, y = ctx$y_target,
                    train_prob = full_res$train_prob, partition = partition
                ), roc_opts)
                parent_state <- private$.setLmrRocItem(image_roc, parent_state, "combined_training", .("Combined ROC - Training"), roc_data_tr)

                roc_data_va <- c(list(
                    type = "combined_validation", y_levels = y_levels,
                    val_prob = val_res$val_prob, val_y = val_res$val_y,
                    cv_prob = val_res$cv_prob, cv_y = val_res$cv_y,
                    partition = partition
                ), roc_opts)
                val_title <- if (partition %in% c("kfold", "repeated_kfold")) .("Combined ROC - Cross-Validation") else .("Combined ROC - Validation")
                parent_state <- private$.setLmrRocItem(image_roc, parent_state, "combined_validation", val_title, roc_data_va)
            } else {
                for (i in seq_along(y_levels)) {
                    lev <- y_levels[i]
                    roc_data_c <- c(list(
                        type = "separate", class_name = lev,
                        train_y = as.numeric(ctx$y_target == lev),
                        train_prob = full_res$train_prob[, lev],
                        val_y = if (is.null(val_res$val_prob)) NULL else as.numeric(val_res$val_y == lev),
                        val_prob = if (is.null(val_res$val_prob)) NULL else val_res$val_prob[, lev],
                        cv_y = if (is.null(val_res$cv_prob)) NULL else as.numeric(val_res$cv_y == lev),
                        cv_prob = if (is.null(val_res$cv_prob)) NULL else val_res$cv_prob[, lev],
                        partition = partition
                    ), roc_opts)
                    parent_state <- private$.setLmrRocItem(image_roc, parent_state, lev, jmvcore::format(.("ROC Analysis for {class}"), class = lev), roc_data_c)
                }
            }
            image_roc$setState(parent_state)

            if (self$options$show_roc_table && requireNamespace("pROC", quietly = TRUE)) {
                rocTable <- self$results$rocTable
                rocTable$deleteRows()
                mult <- if (self$options$roc_unit == "percent") 100 else 1

                if (!ctx$is_multinomial) {
                    private$.addLmrRocRow(rocTable, .("Training"), ctx$y_target, full_res$train_prob, mult)
                    if (partition == "holdout" && !is.null(val_res$val_prob)) {
                        private$.addLmrRocRow(rocTable, .("Hold-out Validation"), val_res$val_y, val_res$val_prob, mult)
                    } else if (partition %in% c("kfold", "repeated_kfold") && !is.null(val_res$cv_prob)) {
                        lbl <- if (partition == "kfold") .("K-Fold CV") else .("Repeated Stratified CV")
                        private$.addLmrRocRow(rocTable, lbl, val_res$cv_y, val_res$cv_prob, mult)
                    }
                } else {
                    for (i in seq_along(y_levels)) {
                        class_label <- y_levels[i]
                        y_bin <- ifelse(ctx$y_target == class_label, 1, 0)
                        prob_bin <- full_res$train_prob[, class_label]
                        private$.addLmrRocRow(rocTable, jmvcore::format(.("{class} vs Rest – {subset}"), class = class_label, subset = .("Train")), y_bin, prob_bin, mult)

                        if (partition == "holdout" && !is.null(val_res$val_prob) && !is.null(val_res$val_y)) {
                            if ((is.matrix(val_res$val_prob) || is.data.frame(val_res$val_prob)) && class_label %in% colnames(val_res$val_prob)) {
                                val_y_bin <- ifelse(val_res$val_y == class_label, 1, 0)
                                val_prob_bin <- val_res$val_prob[, class_label]
                                private$.addLmrRocRow(rocTable, jmvcore::format(.("{class} vs Rest – {subset}"), class = class_label, subset = .("Val")), val_y_bin, val_prob_bin, mult)
                            }
                        } else if (partition %in% c("kfold", "repeated_kfold") && !is.null(val_res$cv_prob) && !is.null(val_res$cv_y)) {
                            if ((is.matrix(val_res$cv_prob) || is.data.frame(val_res$cv_prob)) && class_label %in% colnames(val_res$cv_prob)) {
                                cv_y_bin <- ifelse(val_res$cv_y == class_label, 1, 0)
                                cv_prob_bin <- val_res$cv_prob[, class_label]
                                lbl <- if (partition == "kfold") .("CV") else .("Repeated CV")
                                private$.addLmrRocRow(rocTable, jmvcore::format(.("{class} vs Rest – {subset}"), class = class_label, subset = lbl), cv_y_bin, cv_prob_bin, mult)
                            }
                        }
                    }
                }
            } else {
                self$results$rocTable$deleteRows()
            }
        },
        
        # ----------------------------------------------------
        # Helper: Feature Selection Algorithms
        # ----------------------------------------------------
        .select_active_features = function(X, y, clean_data, dep, covs, factors, method, alpha = 1.0, lasso_choice = "min") {
            all_features <- colnames(X)
            
            if (length(all_features) == 0) return(character(0))
            
            if (method == "manual") {
                return(all_features)
            }
            
            is_multi <- is.factor(y) && length(levels(y)) > 2
            
            if (method %in% c("forward", "backward")) {
                # Formula-based Stepwise Selection
                pred_terms <- c(covs, factors)
                null_formula <- as.formula(paste(jmvcore::composeFormula(dep, character(0)), "1"))
                full_formula <- as.formula(jmvcore::composeFormula(dep, pred_terms))
                
                # Fit temporary models
                if (is_multi) {
                    null_model <- try(nnet::multinom(null_formula, data = clean_data, trace = FALSE), silent = TRUE)
                    full_model <- try(nnet::multinom(full_formula, data = clean_data, trace = FALSE), silent = TRUE)
                } else {
                    null_model <- try(glm(null_formula, data = clean_data, family = binomial), silent = TRUE)
                    full_model <- try(glm(full_formula, data = clean_data, family = binomial), silent = TRUE)
                }
                
                if (inherits(null_model, "try-error") || inherits(full_model, "try-error")) {
                    return(all_features) # Fallback to all
                }
                
                # Perform stepwise selection
                step_direction <- if (method == "forward") "forward" else "backward"
                fit_step <- try(stats::step(
                    object = if (method == 'forward') null_model else full_model,
                    scope = list(lower = null_model, upper = full_model),
                    direction = step_direction,
                    trace = 0
                ), silent = TRUE)

                if (inherits(fit_step, 'try-error')) {
                    private$.step_fallback <- TRUE
                    return(all_features) # Fallback to all
                }

                # Extract selected terms and reconstruct active columns in model matrix
                selected_terms <- attr(terms(fit_step), 'term.labels')
                full_term_labels <- attr(terms(full_model), 'term.labels')

                # Structural matching using model-matrix 'assign' attribute
                assign_vec <- attr(X, 'assign')
                if (is.null(assign_vec)) {
                    assign_vec <- attr(model.matrix(full_model), 'assign')[-1]
                }

                selected_term_indices <- match(selected_terms, full_term_labels)
                selected_term_indices <- selected_term_indices[!is.na(selected_term_indices)]

                if (length(selected_term_indices) > 0 && !is.null(assign_vec)) {
                    active_cols <- colnames(X)[assign_vec %in% selected_term_indices]
                } else {
                    active_cols <- character(0)
                }

                if (length(active_cols) == 0) {
                    private$.step_fallback <- TRUE
                    return(all_features) # Fallback to all if empty
                }
                return(active_cols)
            }

            if (method %in% c("lasso", "elastic")) {
                # Regularized Selection using glmnet
                # Alpha = 1 is Lasso, Alpha = [0, 1] is ElasticNet
                # Minimum 3 folds for cross-validation
                n_folds <- max(3, min(10, floor(length(y) / 5)))
                
                fit_cv <- try(glmnet::cv.glmnet(
                    x = X,
                    y = y,
                    family = if (is_multi) "multinomial" else "binomial",
                    alpha = alpha,
                    nfolds = n_folds
                ), silent = TRUE)
                
                if (inherits(fit_cv, "try-error")) {
                    return(all_features) # Fallback to all
                }
                
                # Choose optimal lambda
                lambda_opt <- if (lasso_choice == "min") fit_cv$lambda.min else fit_cv$lambda.1se
                
                # Extract active coefficients
                if (is_multi) {
                    coef_list <- coef(fit_cv, s = lambda_opt)
                    active_coef_names <- c()
                    for (class_coef in coef_list) {
                        coefs_matrix <- as.matrix(class_coef)
                        active <- rownames(coefs_matrix)[coefs_matrix[, 1] != 0]
                        active_coef_names <- union(active_coef_names, active)
                    }
                    active_coef_names <- setdiff(active_coef_names, "(Intercept)")
                } else {
                    coefs <- as.matrix(coef(fit_cv, s = lambda_opt))
                    active_coef_names <- rownames(coefs)[coefs[, 1] != 0]
                    active_coef_names <- setdiff(active_coef_names, "(Intercept)")
                }
                
                if (length(active_coef_names) == 0) {
                    if (is_multi) {
                        coef_list <- coef(fit_cv, s = fit_cv$lambda.min)
                        for (class_coef in coef_list) {
                            raw_coefs <- as.matrix(class_coef)
                            mag_coefs <- abs(raw_coefs[-1, 1, drop = FALSE])
                            largest_var <- rownames(mag_coefs)[which.max(mag_coefs)]
                            if (length(largest_var) > 0) active_coef_names <- union(active_coef_names, largest_var)
                        }
                        active_coef_names <- setdiff(active_coef_names, "(Intercept)")
                        if (length(active_coef_names) == 0) return(all_features)
                    } else {
                        raw_coefs <- as.matrix(coef(fit_cv, s = fit_cv$lambda.min))
                        mag_coefs <- abs(raw_coefs[-1, 1, drop = FALSE])
                        largest_var <- rownames(mag_coefs)[which.max(mag_coefs)]
                        if (length(largest_var) > 0) active_coef_names <- largest_var
                        else return(all_features)
                    }
                }
                
                return(active_coef_names)
            }
            
            return(all_features)
        },
        
        # ----------------------------------------------------
        # Helper: Fit Standard Binomial GLM
        # ----------------------------------------------------
        .fit_standard_glm = function(X_selected, y_num, pl = TRUE) {
            df_fit <- as.data.frame(X_selected)
            df_fit$y_num <- y_num
            
            if (ncol(X_selected) == 0) {
                # Intercept-only null model formula using composeFormula
                formula_str <- paste(jmvcore::composeFormula("y_num", character(0)), "1")
            } else {
                # Standard refitted model formula using composeFormula
                formula_str <- jmvcore::composeFormula("y_num", colnames(X_selected))
            }
            
            if (isTRUE(self$options$firth)) {
                if (!requireNamespace("logistf", quietly = TRUE)) {
                    stop(jmvcore::.("The 'logistf' package is required for Firth's penalized likelihood. Please install it with install.packages('logistf')."))
                }
                warn_msgs <- character(0)
                fit <- withCallingHandlers(
                    expr = logistf::logistf(as.formula(formula_str), data = df_fit, pl = pl),
                    warning = function(w) {
                        warn_msgs <<- c(warn_msgs, conditionMessage(w))
                        invokeRestart("muffleWarning")
                    }
                )
                if (isTRUE(pl) && (length(warn_msgs) > 0 || any(is.na(fit$ci.lower)) || any(is.na(fit$prob)))) {
                    wmsg <- if (length(warn_msgs) > 0) paste(unique(warn_msgs), collapse = "; ") else jmvcore::.("Profile likelihood confidence intervals or p-values could not be evaluated.")
                    self$results$insert(1, jmvcore::Notice$new(
                        self$options,
                        name = "firthConvNotice",
                        type = jmvcore::NoticeType$WARNING,
                        content = jmvcore::format(jmvcore::.("Firth's penalized likelihood estimation warning: {msg}"), msg = wmsg)
                    ))
                }
            } else {
                fit <- glm(as.formula(formula_str), data = df_fit, family = binomial)
            }
            return(fit)
        },
        
        # ----------------------------------------------------
        # Helper: Fit Multinomial Model
        # ----------------------------------------------------
        .fit_multinom = function(X_selected, y) {
            df_fit <- as.data.frame(X_selected)
            df_fit$y <- y
            
            if (ncol(X_selected) == 0) {
                formula_str <- "y ~ 1"
            } else {
                formula_str <- jmvcore::composeFormula("y", colnames(X_selected))
            }
            
            fit <- nnet::multinom(as.formula(formula_str), data = df_fit, trace = FALSE)
            return(fit)
        },
        
        # ----------------------------------------------------
        # Helper: Create Stratified K-Folds (multiclass)
        # ----------------------------------------------------
        .create_stratified_folds = function(y_vec, k) {
            if (is.factor(y_vec) && length(levels(y_vec)) > 2) {
                shuf_by_lvl <- list()
                for (lvl in levels(y_vec)) {
                    shuf_by_lvl[[lvl]] <- sample(which(y_vec == lvl))
                }
                
                groups_by_lvl <- list()
                for (lvl in levels(y_vec)) {
                    groups_by_lvl[[lvl]] <- cut(seq_along(shuf_by_lvl[[lvl]]), breaks = k, labels = FALSE)
                }
                
                folds <- vector("list", k)
                for (i in 1:k) {
                    fold_i <- c()
                    for (lvl in levels(y_vec)) {
                        fold_i <- c(fold_i, shuf_by_lvl[[lvl]][groups_by_lvl[[lvl]] == i])
                    }
                    folds[[i]] <- fold_i
                }
                return(folds)
            } else {
                idx_pos <- which(y_vec == 1)
                idx_neg <- which(y_vec == 0)
                
                shuf_pos <- sample(idx_pos)
                shuf_neg <- sample(idx_neg)
                
                groups_pos <- cut(seq_along(shuf_pos), breaks = k, labels = FALSE)
                groups_neg <- cut(seq_along(shuf_neg), breaks = k, labels = FALSE)
                
                folds <- vector("list", k)
                for (i in 1:k) {
                    folds[[i]] <- c(shuf_pos[groups_pos == i], shuf_neg[groups_neg == i])
                }
                return(folds)
            }
        },
        
        # ----------------------------------------------------
        # Helper: Populate Coefficient Table (multiclass)
        # ----------------------------------------------------
        .populate_coefficients_table = function(fit, X_selected, is_multinomial, y_levels) {
            coeff_table <- self$results$coeffTable
            ref_level <- y_levels[1]
            ref_msg <- jmvcore::format(.("Reference level: {ref}"), ref = ref_level)
            
            if (is_multinomial) {
                sum_fit <- summary(fit)
                coef_matrix <- sum_fit$coefficients      # (K-1) x P matrix
                se_matrix <- sum_fit$standard.errors     # (K-1) x P matrix
                
                comparison_levels <- rownames(coef_matrix)
                terms <- colnames(coef_matrix)
                
                for (level in comparison_levels) {
                    for (term in terms) {
                        est <- coef_matrix[level, term]
                        se <- se_matrix[level, term]
                        z <- est / se
                        p <- 2 * (1 - pnorm(abs(z)))
                        
                        odds_ratio <- exp(est)
                        ci_lower <- exp(est - 1.96 * se)
                        ci_upper <- exp(est + 1.96 * se)
                        
                        if (term == "(Intercept)") {
                            std_beta <- NA
                            disp_name <- .("(Intercept)")
                        } else {
                            clean_col_name <- gsub("^`|`$", "", term)
                            if (clean_col_name %in% colnames(X_selected)) {
                                std_beta <- est * sd(X_selected[, clean_col_name], na.rm = TRUE)
                                disp_name <- clean_col_name
                            } else {
                                disp_name <- term
                                std_beta <- NA
                                for (col in colnames(X_selected)) {
                                    if (grepl(col, term, fixed = TRUE)) {
                                        std_beta <- est * sd(X_selected[, col], na.rm = TRUE)
                                        break
                                    }
                                }
                            }
                        }
                        
                        row_key <- paste0(level, "_", term)
                        coeff_table$addRow(rowKey = row_key, values = list(
                            level = level,
                            term = disp_name,
                            est = est,
                            se = se,
                            z = z,
                            p = p,
                            or = odds_ratio,
                            ciLower = ci_lower,
                            ciUpper = ci_upper,
                            stdBeta = std_beta
                        ))
                    }
                }
            } else if (inherits(fit, "logistf")) {
                terms <- names(fit$coefficients)
                se_vec <- sqrt(diag(as.matrix(fit$var)))
                
                for (i in seq_along(terms)) {
                    term_name <- terms[i]
                    est <- as.numeric(fit$coefficients[i])
                    se <- as.numeric(se_vec[i])
                    p <- as.numeric(fit$prob[i])
                    z <- if (!is.na(p) && p > 0 && p <= 1) {
                        chisq_val <- stats::qchisq(p, df = 1, lower.tail = FALSE)
                        sign(est) * sqrt(chisq_val)
                    } else if (!is.na(se) && se > 0) {
                        est / se
                    } else {
                        NA_real_
                    }
                    
                    odds_ratio <- exp(est)
                    ci_lower <- exp(as.numeric(fit$ci.lower[i]))
                    ci_upper <- exp(as.numeric(fit$ci.upper[i]))
                    
                    if (term_name == "(Intercept)") {
                        std_beta <- NA
                        disp_name <- .("(Intercept)")
                    } else {
                        clean_col_name <- gsub("^`|`$", "", term_name)
                        if (clean_col_name %in% colnames(X_selected)) {
                            std_beta <- est * sd(X_selected[, clean_col_name], na.rm = TRUE)
                            disp_name <- clean_col_name
                        } else {
                            disp_name <- term_name
                            std_beta <- NA
                            for (col in colnames(X_selected)) {
                                if (grepl(col, term_name, fixed = TRUE)) {
                                    std_beta <- est * sd(X_selected[, col], na.rm = TRUE)
                                    break
                                }
                            }
                        }
                    }
                    
                    coeff_table$addRow(rowKey = term_name, values = list(
                        level = y_levels[2],
                        term = disp_name,
                        est = est,
                        se = se,
                        z = z,
                        p = p,
                        or = odds_ratio,
                        ciLower = ci_lower,
                        ciUpper = ci_upper,
                        stdBeta = std_beta
                    ))
                }
            } else {
                sum_fit <- summary(fit)
                coef_matrix <- sum_fit$coefficients
                terms <- rownames(coef_matrix)
                
                for (i in seq_along(terms)) {
                    term_name <- terms[i]
                    est <- coef_matrix[term_name, "Estimate"]
                    se <- coef_matrix[term_name, "Std. Error"]
                    z <- coef_matrix[term_name, "z value"]
                    p <- coef_matrix[term_name, "Pr(>|z|)"]
                    
                    odds_ratio <- exp(est)
                    ci_lower <- exp(est - 1.96 * se)
                    ci_upper <- exp(est + 1.96 * se)
                    
                    if (term_name == "(Intercept)") {
                        std_beta <- NA
                        disp_name <- .("(Intercept)")
                    } else {
                        clean_col_name <- gsub("^`|`$", "", term_name)
                        if (clean_col_name %in% colnames(X_selected)) {
                            std_beta <- est * sd(X_selected[, clean_col_name], na.rm = TRUE)
                            disp_name <- clean_col_name
                        } else {
                            disp_name <- term_name
                            std_beta <- NA
                            for (col in colnames(X_selected)) {
                                if (grepl(col, term_name, fixed = TRUE)) {
                                    std_beta <- est * sd(X_selected[, col], na.rm = TRUE)
                                    break
                                }
                            }
                        }
                    }
                    
                    coeff_table$addRow(rowKey = term_name, values = list(
                        level = y_levels[2],
                        term = disp_name,
                        est = est,
                        se = se,
                        z = z,
                        p = p,
                        or = odds_ratio,
                        ciLower = ci_lower,
                        ciUpper = ci_upper,
                        stdBeta = std_beta
                    ))
                }
            }
            
            try(coeff_table$addFootnote(col = "level", note = ref_msg, rowNo = 1), silent = TRUE)
            if (isTRUE(self$options$firth) && !is_multinomial) {
                firth_note <- .("<b>Firth's penalized likelihood</b> (Firth, 1993) reduces small-sample bias and addresses separation. Parameters are estimated by penalized maximum likelihood; confidence intervals, p-values, and signed z-statistics (sign(coef) * sqrt(chisq)) are based on profile penalized likelihood ratio tests.")
                try(coeff_table$setRefs(c("firth1993", "logistf")), silent = TRUE)
                try(coeff_table$setNote('firth_note', firth_note), silent = TRUE)
                if (self$options$method %in% c("forward", "backward")) {
                    firth_step_note <- .("Stepwise feature selection is performed using standard maximum likelihood (AIC) before refitting the final model with Firth's penalized likelihood.")
                    try(coeff_table$setNote('firth_step_note', firth_step_note), silent = TRUE)
                } else {
                    try(coeff_table$setNote('firth_step_note', NULL), silent = TRUE)
                }
            } else {
                try(coeff_table$setRefs(character(0)), silent = TRUE)
                try(coeff_table$setNote('firth_note', NULL), silent = TRUE)
                try(coeff_table$setNote('firth_step_note', NULL), silent = TRUE)
            }
            if (isTRUE(private$.step_fallback)) {
                fallback_note <- .("Stepwise selection failed to retain any predictors or encountered an error; falling back to all predictors.")
                try(coeff_table$setNote('fallback_note', fallback_note), silent = TRUE)
            } else {
                try(coeff_table$setNote('fallback_note', NULL), silent = TRUE)
            }
            if (self$options$method != "manual" && !isTRUE(private$.step_fallback)) {
                post_sel_note <- .("Post-selection inference: standard errors, p-values, and confidence intervals are conditional on data-driven feature selection from the same dataset and may be optimistic.")
                try(coeff_table$setNote('post_selection_note', post_sel_note), silent = TRUE)
            } else {
                try(coeff_table$setNote('post_selection_note', NULL), silent = TRUE)
            }
        },
        
        # ----------------------------------------------------
        # Helper: Generate Model Info Table
        # ----------------------------------------------------
        .populate_info_table = function(method, alpha, lasso_choice, partition, val_split, cv_folds, cv_repeats,
                                        train_acc, train_auc, val_acc, val_auc, cv_acc, cv_auc,
                                        X_selected, covs, factors, ref_level, is_multinomial = FALSE) {
            method_lbl <- switch(
                method,
                "manual" = .("Manual"),
                "forward" = .("Forward (AIC)"),
                "backward" = .("Backward (AIC)"),
                "lasso" = jmvcore::format(.("LASSO ({penalty})"), penalty = toupper(lasso_choice)),
                "elastic" = jmvcore::format(.("ElasticNet (α={alpha}, {penalty})"), alpha = alpha, penalty = toupper(lasso_choice))
            )
            if (isTRUE(self$options$firth) && !is_multinomial) {
                method_lbl <- jmvcore::format(.("{method} + Firth's penalized likelihood"), method = method_lbl)
            }
            
            val_lbl <- switch(
                partition,
                "holdout" = jmvcore::format(.("Hold-out ({split}%)"), split = val_split),
                "kfold" = jmvcore::format(.("{k}-Fold CV"), k = cv_folds),
                "repeated_kfold" = jmvcore::format(.("Rep {k}-Fold CV (x{r})"), k = cv_folds, r = cv_repeats)
            )
            
            info_table <- self$results$infoTable
            
            # Show holdout or cross-validation correctly with native numeric columns
            to_num <- function(x) {
                if (is.null(x) || length(x) == 0 || is.na(x)) return(NA_real_)
                as.numeric(x)
            }
            if (partition == "holdout") {
                v_acc <- to_num(val_acc)
                c_acc <- NA_real_
                v_auc <- to_num(val_auc)
            } else {
                v_acc <- NA_real_
                c_acc <- to_num(cv_acc)
                v_auc <- to_num(cv_auc)
            }

            info_table$setRow(rowNo = 1, values = list(
                selection = method_lbl,
                validation = val_lbl,
                trainAcc = to_num(train_acc),
                valAcc = v_acc,
                cvAcc = c_acc,
                trainAuc = to_num(train_auc),
                valAuc = v_auc
            ))
            
            # Find selected factors and covariates
            selected_covs <- c()
            for (cov in covs) {
                if (cov %in% colnames(X_selected)) {
                    selected_covs <- c(selected_covs, cov)
                }
            }
            
            selected_factors <- c()
            for (fac in factors) {
                if (any(startsWith(colnames(X_selected), fac))) {
                    selected_factors <- c(selected_factors, fac)
                }
            }
            
            factors_str <- if (length(selected_factors) > 0) paste(selected_factors, collapse = ", ") else .("None")
            covs_str <- if (length(selected_covs) > 0) paste(selected_covs, collapse = ", ") else .("None")
            
            msg <- jmvcore::format(.("Selected Factors: {factors}; Selected Covariates: {covs}"), factors = factors_str, covs = covs_str)
            info_table$addFootnote(col = "selection", note = msg, rowNo = 1)
            
            if (isTRUE(self$options$firth) && !is_multinomial) {
                firth_info_note <- .("<b>Firth's penalized likelihood</b>: Applies a penalty (Jeffreys prior) to eliminate small-sample bias and prevent infinite odds ratios when events are rare or data are separated.")
                info_table$setNote('firth_note', firth_info_note)
            } else {
                info_table$setNote('firth_note', NULL)
            }
            if (partition == "repeated_kfold") {
                info_table$setNote('cv_auc_note', .("Repeated K-Fold CV AUC is computed from subject-level out-of-fold probabilities averaged across repeats (matching the ROC table and plot); CV Accuracy is averaged across repeats."))
            } else {
                info_table$setNote('cv_auc_note', NULL)
            }
        },
        
        # ----------------------------------------------------
        # Helper: Dynamic HTML Formula Construction
        # ----------------------------------------------------
        .generate_formula_html = function(fit, is_multinomial, y_levels) {
            if (is_multinomial) {
                coef_matrix <- coef(fit)
                comparison_levels <- rownames(coef_matrix)
                ref_level <- y_levels[1]
                
                html_blocks <- c()
                for (level in comparison_levels) {
                    coefs <- coef_matrix[level, ]
                    terms <- c()
                    for (i in seq_along(coefs)) {
                        name <- names(coefs)[i]
                        val <- coefs[i]
                        if (is.na(val)) next
                        
                        sign_str <- if (val >= 0) " + " else " - "
                        val_abs <- abs(val)
                        val_fmt <- sprintf("%.4f", val_abs)
                        
                        if (name == "(Intercept)") {
                            terms <- c(terms, paste0(
                                ifelse(val >= 0, "", "-"), 
                                "<span style='font-weight: 600;'>", val_fmt, "</span>"
                            ))
                        } else {
                            # Clean variable name (strip backticks and backslashes)
                            clean_name <- name
                            clean_name <- gsub("`|\\\\", "", clean_name)
                            
                            terms <- c(terms, paste0(
                                sign_str, 
                                "<span style='font-weight: 600;'>", val_fmt, "</span>",
                                " · <span style='font-style: italic; font-weight: 500;'>", clean_name, "</span>"
                            ))
                        }
                    }
                    logit_formula <- paste(terms, collapse = "")
                    
                    # Clean up starting double signs
                    if (startsWith(logit_formula, " + ")) {
                        logit_formula <- substring(logit_formula, 4)
                    }
                    
                    html_blocks <- c(html_blocks, paste0(
                        "  <div style='font-family: monospace; font-size: 13px; padding: 8px 12px; border: 1px solid currentColor; border-radius: 4px; line-height: 1.4; word-wrap: break-word; white-space: pre-wrap; margin-bottom: 6px; opacity: 0.9;'>",
                        "    <span style='font-weight: 600;'>ln( P(Y = '<span>", level, "</span>') / P(Y = '<span>", ref_level, "</span>') )</span> = ", logit_formula, "",
                        "  </div>"
                    ))
                }
                
                probs_formula_blocks <- c()
                denom_terms <- c("1")
                for (level in comparison_levels) {
                    denom_terms <- c(denom_terms, paste0("exp( Logit_", level, " )"))
                }
                denom_str <- paste(denom_terms, collapse = " + ")
                
                for (level in comparison_levels) {
                    probs_formula_blocks <- c(probs_formula_blocks, paste0(
                        "  <div style='font-family: monospace; font-size: 13px; padding: 8px 12px; border: 1px solid currentColor; border-radius: 4px; line-height: 1.4; word-wrap: break-word; white-space: pre-wrap; margin-bottom: 6px; opacity: 0.9;'>",
                        "    <span style='font-weight: 600;'>P( Y = '<span>", level, "</span>' )</span> = exp( Logit_", level, " ) / [ ", denom_str, " ]",
                        "  </div>"
                    ))
                }
                probs_formula_blocks <- c(probs_formula_blocks, paste0(
                    "  <div style='font-family: monospace; font-size: 13px; padding: 8px 12px; border: 1px solid currentColor; border-radius: 4px; line-height: 1.4; word-wrap: break-word; white-space: pre-wrap; margin-bottom: 6px; opacity: 0.9;'>",
                    "    <span style='font-weight: 600;'>P( Y = '<span>", ref_level, "</span>' )</span> = 1 / [ ", denom_str, " ]",
                    "  </div>"
                ))
                
                html <- paste0(
                    "<div style='font-family: system-ui, -apple-system, sans-serif; padding: 12px; border-left: 4px solid currentColor; margin-top: 15px;'>",
                    "  <div style='font-weight: bold; font-size: 14px; margin-bottom: 8px;'>",
                    "    <b style='border: 1px solid currentColor; padding: 1px 6px; border-radius: 3px; font-size: 10px; margin-right: 6px; text-transform: uppercase;'>Logits</b>",
                    "    ", .("Multinomial Log-odds Equations"),
                    "  </div>",
                    paste(html_blocks, collapse = ""),
                    "  <div style='font-weight: bold; font-size: 14px; margin-top: 14px; margin-bottom: 8px;'>",
                    "    <b style='border: 1px solid currentColor; padding: 1px 6px; border-radius: 3px; font-size: 10px; margin-right: 6px; text-transform: uppercase;'>Probabilities</b>",
                    "    ", .("Probability Models"),
                    "  </div>",
                    paste(probs_formula_blocks, collapse = ""),
                    "</div>"
                )
                return(html)
            } else {
                coefs <- coef(fit)
                pos_class_label <- y_levels[2]
                terms <- c()
                for (i in seq_along(coefs)) {
                    name <- names(coefs)[i]
                    val <- coefs[i]
                    if (is.na(val)) next
                    
                    sign_str <- if (val >= 0) " + " else " - "
                    val_abs <- abs(val)
                    val_fmt <- sprintf("%.4f", val_abs)
                    
                    if (name == "(Intercept)") {
                        terms <- c(terms, paste0(
                            ifelse(val >= 0, "", "-"), 
                            "<span style='font-weight: 600;'>", val_fmt, "</span>"
                        ))
                    } else {
                        # Clean variable name (strip backticks and backslashes)
                        clean_name <- name
                        clean_name <- gsub("`|\\\\", "", clean_name)
                        
                        terms <- c(terms, paste0(
                            sign_str, 
                            "<span style='font-weight: 600;'>", val_fmt, "</span>",
                            " · <span style='font-style: italic; font-weight: 500;'>", clean_name, "</span>"
                        ))
                    }
                }
                logit_formula <- paste(terms, collapse = "")
                
                # Clean up starting double signs
                if (startsWith(logit_formula, " + ")) {
                    logit_formula <- substring(logit_formula, 4)
                }
                
                html <- paste0(
                    "<div style='font-family: system-ui, -apple-system, sans-serif; padding: 12px; border-left: 4px solid currentColor; margin-top: 15px;'>",
                    "  <div style='font-weight: bold; font-size: 14px; margin-bottom: 8px;'>",
                    "    <b style='border: 1px solid currentColor; padding: 1px 6px; border-radius: 3px; font-size: 10px; margin-right: 6px; text-transform: uppercase;'>Logit</b>",
                    "    ", .("Logistic Regression Model (Log-odds)"),
                    "  </div>",
                    "  <div style='font-family: monospace; font-size: 13px; padding: 8px 12px; border: 1px solid currentColor; border-radius: 4px; line-height: 1.4; word-wrap: break-word; white-space: pre-wrap; opacity: 0.9;'>",
                    "    <span style='font-weight: 600;'>ln( P / (1 - P) )</span> = ", logit_formula, "",
                    "  </div>",
                    "  <div style='font-weight: bold; font-size: 14px; margin-top: 14px; margin-bottom: 8px;'>",
                    "    <b style='border: 1px solid currentColor; padding: 1px 6px; border-radius: 3px; font-size: 10px; margin-right: 6px; text-transform: uppercase;'>Probability</b>",
                    "    ", .("Probability Model"),
                    "  </div>",
                    "  <div style='font-family: monospace; font-size: 13px; padding: 8px 12px; border: 1px solid currentColor; border-radius: 4px; line-height: 1.4; word-wrap: break-word; white-space: pre-wrap; opacity: 0.9;'>",
                    "    <span style='font-weight: 600;'>P( Y = '<span>", pos_class_label, "</span>' )</span> = 1 / ( 1 + exp[ -( ", logit_formula, " ) ] )",
                    "  </div>",
                    "</div>"
                )
                return(html)
            }
        },
        
        # ----------------------------------------------------
        # Save Predicted Class / Prob Initializer
        # ----------------------------------------------------
        .initOutputs = function() {
            # Predict Class
            keys <- "predClass"
            titles <- .("Predicted Class")
            descriptions <- .("Logistic Regression Predicted Class")
            measureTypes <- "factor"
            self$results$predClass$set(keys, titles, descriptions, measureTypes)
            
            # Predict Prob (P(positive) for binary, max-class probability for multinomial)
            is_multi <- FALSE
            pos_label <- NULL
            dep <- self$options$dep
            if (!is.null(dep) && !is.null(self$data) && dep %in% names(self$data)) {
                dep_col <- self$data[[dep]]
                dep_lvls <- if (nrow(self$data) > 0) {
                    levels(droplevels(as.factor(dep_col)))
                } else if (is.factor(dep_col)) {
                    levels(dep_col)
                } else {
                    character(0)
                }
                if (length(dep_lvls) > 2L) {
                    is_multi <- TRUE
                } else if (length(dep_lvls) == 2L) {
                    ref_level <- self$options$refLevel
                    if (!is.null(ref_level) && nzchar(ref_level) && ref_level %in% dep_lvls) {
                        dep_lvls <- levels(stats::relevel(factor(dep_lvls, levels = dep_lvls), ref = ref_level))
                    }
                    pos_label <- dep_lvls[2]
                }
            }
            prob_meta <- private$.getLmrPredProbMeta(is_multi, pos_label)
            keys <- "predProb"
            titles <- prob_meta$title
            descriptions <- prob_meta$description
            measureTypes <- "continuous"
            self$results$predProb$set(keys, titles, descriptions, measureTypes)
        },
        
        # ----------------------------------------------------
        # Plot: ROC Curves
        # ----------------------------------------------------
        .rocPlot = function(image, ggtheme, theme, ...) {
            .renderClassifierRocPlot(
                image = image,
                ggtheme = ggtheme,
                theme = theme,
                options = self$options,
                mainTitle = .("ROC curves"),
                kfoldLabel = .("K-Fold CV (AUC = {auc})")
            )
        },
        
        .forestPlot = function(image, ggtheme, theme, ...) {
            forest_list <- image$state
            if (is.null(forest_list) || length(forest_list) == 0) return(FALSE)
            
            df <- do.call(rbind, lapply(forest_list, as.data.frame))
            if (nrow(df) == 0) return(FALSE)
            
            if ("level" %in% colnames(df) && !all(is.na(df$level))) {
                df$term_label <- paste0(df$level, ": ", df$term)
                df$Group <- as.factor(df$level)
            } else {
                df$term_label <- df$term
                df$Group <- "Predictor"
            }
            
            df$term_label <- factor(df$term_label, levels = rev(df$term_label))
            
            # Setup plot coordinates/clipping
            df$lower_plot <- df$lower
            df$upper_plot <- df$upper
            df$or_plot <- df$or
            df$clip_upper <- FALSE
            df$clip_lower <- FALSE
            
            show_forest_log <- isTRUE(self$options$forestLog)
            show_forest_clip <- FALSE
            if ("forestClip" %in% names(self$options)) {
                show_forest_clip <- isTRUE(self$options$forestClip)
            }
            
            clip_threshold <- 10
            if ("forestClipThreshold" %in% names(self$options)) {
                clip_threshold <- self$options$forestClipThreshold
                if (is.null(clip_threshold) || is.na(clip_threshold)) {
                    clip_threshold <- 10
                }
            }
            
            if (show_forest_clip && !show_forest_log) {
                lower_threshold <- 1 / clip_threshold
                
                df$clip_upper <- df$upper > clip_threshold
                df$clip_lower <- df$lower < lower_threshold
                
                df$upper_plot <- ifelse(df$clip_upper, clip_threshold, df$upper)
                df$lower_plot <- ifelse(df$clip_lower, lower_threshold, df$lower)
                
                # Make sure the point estimate itself is clipped if it goes outside the bounds
                df$or_plot <- ifelse(df$or_plot > clip_threshold, clip_threshold, df$or_plot)
                df$or_plot <- ifelse(df$or_plot < lower_threshold, lower_threshold, df$or_plot)
            }
            
            fg_col <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L) theme$color[1] else "#333333"
            bg_col <- if (!is.null(theme) && !is.null(theme$fill) && length(theme$fill) >= 1L) theme$fill[1] else "#FFFFFF"
            pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"

            p <- ggplot2::ggplot(df, ggplot2::aes(x = term_label, y = or_plot)) +
                ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = ggplot2::alpha(fg_col, 0.65), linewidth = 0.8)
                
            df_unclipped <- df[!df$clip_lower & !df$clip_upper, ]
            df_clip_up <- df[!df$clip_lower & df$clip_upper, ]
            df_clip_low <- df[df$clip_lower & !df$clip_upper, ]
            df_clip_both <- df[df$clip_lower & df$clip_upper, ]
            
            # 1. Unclipped
            if (nrow(df_unclipped) > 0) {
                p <- p + ggplot2::geom_errorbar(
                    data = df_unclipped,
                    ggplot2::aes(ymin = lower_plot, ymax = upper_plot, color = Group),
                    width = 0.2,
                    linewidth = 0.8
                )
            }
            
            # 2. Clipped at upper end only (arrow on the right, cap on the left)
            if (nrow(df_clip_up) > 0) {
                p <- p + ggplot2::geom_segment(
                    data = df_clip_up,
                    ggplot2::aes(x = term_label, xend = term_label, y = lower_plot, yend = upper_plot, color = Group),
                    arrow = ggplot2::arrow(length = ggplot2::unit(0.12, "inches"), ends = "last", type = "closed"),
                    linewidth = 0.8
                )
                p <- p + ggplot2::geom_segment(
                    data = df_clip_up,
                    ggplot2::aes(
                        x = as.numeric(term_label) - 0.1,
                        xend = as.numeric(term_label) + 0.1,
                        y = lower_plot,
                        yend = lower_plot,
                        color = Group
                    ),
                    linewidth = 0.8
                )
            }
            
            # 3. Clipped at lower end only (arrow on the left, cap on the right)
            if (nrow(df_clip_low) > 0) {
                p <- p + ggplot2::geom_segment(
                    data = df_clip_low,
                    ggplot2::aes(x = term_label, xend = term_label, y = lower_plot, yend = upper_plot, color = Group),
                    arrow = ggplot2::arrow(length = ggplot2::unit(0.12, "inches"), ends = "first", type = "closed"),
                    linewidth = 0.8
                )
                p <- p + ggplot2::geom_segment(
                    data = df_clip_low,
                    ggplot2::aes(
                        x = as.numeric(term_label) - 0.1,
                        xend = as.numeric(term_label) + 0.1,
                        y = upper_plot,
                        yend = upper_plot,
                        color = Group
                    ),
                    linewidth = 0.8
                )
            }
            
            # 4. Clipped at both ends (arrows on both sides)
            if (nrow(df_clip_both) > 0) {
                p <- p + ggplot2::geom_segment(
                    data = df_clip_both,
                    ggplot2::aes(x = term_label, xend = term_label, y = lower_plot, yend = upper_plot, color = Group),
                    arrow = ggplot2::arrow(length = ggplot2::unit(0.12, "inches"), ends = "both", type = "closed"),
                    linewidth = 0.8
                )
            }
            
            ggtheme_obj <- if (is.null(ggtheme)) {
                ggplot2::theme_bw()
            } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                ggtheme[[1]]
            } else {
                ggtheme
            }

            p <- p + ggplot2::geom_point(ggplot2::aes(fill = Group), color = bg_col, shape = 21, size = 4, stroke = 0.5) +
                ggplot2::coord_flip()
                
            # Set axis labels and title with logarithmic indicator if applicable
            y_label <- if (show_forest_log) {
                .("Log(OR)")
            } else {
                .("Odds Ratio (OR)")
            }
            
            p <- p + ggplot2::labs(
                    x = "",
                    y = y_label,
                    title = .("Forest Plot of Odds Ratios")
                ) +
                ggtheme_obj +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5),
                    axis.title = ggplot2::element_text(size = 14),
                    axis.text = ggplot2::element_text(size = 12),
                    legend.text = ggplot2::element_text(size = 12)
                )
            
            if (show_forest_log) {
                p <- p + ggplot2::scale_y_log10(labels = function(x) sapply(x, function(val) if (is.na(val)) "" else format(val, scientific = FALSE, trim = TRUE)))
            } else {
                p <- p + ggplot2::scale_y_continuous(labels = function(x) sapply(x, function(val) if (is.na(val)) "" else format(val, scientific = FALSE, trim = TRUE)))
            }
            
            n_groups <- length(unique(df$Group))
            pal <- self$options$palBrewer
            if (n_groups > 1) {
                if (!is.null(pal) && pal != "none") {
                    max_c <- RColorBrewer::brewer.pal.info[pal, "maxcolors"]
                    if (!is.na(max_c)) {
                        base_cols <- RColorBrewer::brewer.pal(n = max(3L, min(n_groups, max_c)), name = pal)
                        cols <- if (n_groups <= length(base_cols)) base_cols[seq_len(n_groups)] else grDevices::colorRampPalette(base_cols)(n_groups)
                    } else {
                        cols <- jmvcore::colorPalette(n = n_groups, pal = pal_theme, type = "fill")
                    }
                } else {
                    cols <- jmvcore::colorPalette(n = n_groups, pal = pal_theme, type = "fill")
                }
                p <- p + ggplot2::scale_color_manual(values = cols) + ggplot2::scale_fill_manual(values = cols) +
                    ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
            } else {
                single_col <- if (!is.null(pal) && pal != "none") {
                    RColorBrewer::brewer.pal(n = 3L, name = pal)[1]
                } else {
                    jmvcore::colorPalette(n = 1L, pal = pal_theme, type = "fill")[1]
                }
                p <- p + ggplot2::scale_color_manual(values = single_col) + ggplot2::scale_fill_manual(values = single_col) +
                    ggplot2::theme(legend.position = "none")
            }
            
            print(p)
            return(TRUE)
        },
        
        .prepare_forest_data = function(fit, X_selected, is_multinomial, y_levels) {
            forest_list <- list()
            
            if (is_multinomial) {
                sum_fit <- summary(fit)
                coef_matrix <- sum_fit$coefficients
                se_matrix <- sum_fit$standard.errors
                
                comparison_levels <- rownames(coef_matrix)
                terms <- colnames(coef_matrix)
                
                for (level in comparison_levels) {
                    for (term in terms) {
                        if (term == "(Intercept)") next
                        
                        est <- coef_matrix[level, term]
                        se <- se_matrix[level, term]
                        
                        odds_ratio <- exp(est)
                        ci_lower <- exp(est - 1.96 * se)
                        ci_upper <- exp(est + 1.96 * se)
                        
                        clean_col_name <- gsub("^`|`$", "", term)
                        if (clean_col_name %in% colnames(X_selected)) {
                            disp_name <- clean_col_name
                        } else {
                            disp_name <- term
                        }
                        
                        forest_list[[length(forest_list) + 1]] <- list(
                            level = level,
                            term = disp_name,
                            or = odds_ratio,
                            lower = ci_lower,
                            upper = ci_upper
                        )
                    }
                }
            } else if (inherits(fit, "logistf")) {
                terms <- names(fit$coefficients)
                for (i in seq_along(terms)) {
                    term_name <- terms[i]
                    if (term_name == "(Intercept)") next
                    
                    est <- as.numeric(fit$coefficients[i])
                    odds_ratio <- exp(est)
                    ci_lower <- exp(as.numeric(fit$ci.lower[i]))
                    ci_upper <- exp(as.numeric(fit$ci.upper[i]))
                    
                    clean_col_name <- gsub("^`|`$", "", term_name)
                    if (clean_col_name %in% colnames(X_selected)) {
                        disp_name <- clean_col_name
                    } else {
                        disp_name <- term_name
                    }
                    
                    forest_list[[length(forest_list) + 1]] <- list(
                        level = NA,
                        term = disp_name,
                        or = odds_ratio,
                        lower = ci_lower,
                        upper = ci_upper
                    )
                }
            } else {
                sum_fit <- summary(fit)
                coef_matrix <- sum_fit$coefficients
                terms <- rownames(coef_matrix)
                
                for (i in seq_along(terms)) {
                    term_name <- terms[i]
                    if (term_name == "(Intercept)") next
                    
                    est <- coef_matrix[term_name, "Estimate"]
                    se <- coef_matrix[term_name, "Std. Error"]
                    
                    odds_ratio <- exp(est)
                    ci_lower <- exp(est - 1.96 * se)
                    ci_upper <- exp(est + 1.96 * se)
                    
                    clean_col_name <- gsub("^`|`$", "", term_name)
                    if (clean_col_name %in% colnames(X_selected)) {
                        disp_name <- clean_col_name
                    } else {
                        disp_name <- term_name
                    }
                    
                    forest_list[[length(forest_list) + 1]] <- list(
                        level = NA,
                        term = disp_name,
                        or = odds_ratio,
                        lower = ci_lower,
                        upper = ci_upper
                    )
                }
            }
            return(forest_list)
        }
    )
)
