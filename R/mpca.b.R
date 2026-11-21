
# This file is a generated template, your changes will not be overwritten

mPCAClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mPCAClass",
    inherit = mPCABase,
    private = list(

        .with_seed = function(seed, fn) {
            old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
            } else {
                NULL
            }
            on.exit({
                if (!is.null(old_seed)) {
                    assign(".Random.seed", old_seed, envir = .GlobalEnv)
                } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                    rm(".Random.seed", envir = .GlobalEnv)
                }
            }, add = TRUE)
            set.seed(seed)
            fn()
        },

        .set_notice = function(name, type, content) {
            if (!(name %in% names(self$results))) {
                self$results$insert(1, jmvcore::Notice$new(self$options,
                    name = name,
                    type = type,
                    content = content
                ))
            } else {
                self$results$get(name)$setContent(content)
            }
        },

        .get_n_comp = function() {
            vars <- self$options$vars
            if (is.null(vars) || length(vars) < 2) return(1)
            return(min(length(vars), self$options$npc))
        },

        .init = function() {
            vars <- self$options$vars
            if (is.null(vars) || length(vars) == 0) return()
            
            loadingsTable <- self$results$loadingsTable
            cos2Table <- self$results$cos2Table
            
            for (i in 1:length(vars)) {
                loadingsTable$addColumn(name=paste0("pc", i), title=paste0(.("PC"), i), type="number")
                cos2Table$addColumn(name=paste0("pc", i), title=paste0(.("PC"), i), type="number")
            }
        },

        .run = function() {
            vars <- self$options$vars
            if (is.null(vars) || length(vars) == 0)
                return()
            if (length(vars) < 2) {
                jmvcore::reject(.("Please select at least 2 variables for PCA."))
                return()
            }

            prep <- private$.preparePcaData(vars)
            if (is.null(prep))
                return()

            pca_ctx <- private$.fitAndPopulatePca(prep$pca_data, vars)
            if (is.null(pca_ctx))
                return()

            proj <- private$.populateProjectionStates(pca_ctx, prep)
            private$.populateScorePlotState(proj, prep)
            private$.runKmeansComparison(pca_ctx$pca_res, pca_ctx$n_comp, prep$class_groups)
            private$.runPcaRegressionAndRoc(pca_ctx$pca_res, pca_ctx$n_comp, prep)
        },

        .preparePcaData = function(vars) {
            dat <- self$data

            # 1. Restrict dataset by group as in mcor
            subs <- ""
            if (!is.null(self$options$group) && !is.null(self$options$selgroup) && self$options$selgroup != "") {
                subs <- paste(self$options$group, " == \"", self$options$selgroup, "\"", sep="")
                notice <- jmvcore::Notice$new(self$options, name='.filter',
                    type=jmvcore::NoticeType$INFO,
                    content=jmvcore::format(.("Dataset restricted to group: {g}"), g=subs))
                self$results$insert(1, notice)
                dat <- dat[dat[[self$options$group]] == self$options$selgroup, , drop=FALSE]
            }

            # Extract variables and grouping class
            classVar <- self$options$classVar
            select_cols <- vars
            if (!is.null(classVar) && classVar != "") {
                select_cols <- c(select_cols, classVar)
            }

            # Omit rows with missing values
            dat_clean <- na.omit(dat[, select_cols, drop=FALSE])
            if (nrow(dat_clean) < 5) {
                jmvcore::reject(.("Too few observations after removing missing values (minimum 5 required)."))
                return(NULL)
            }

            pca_data <- dat_clean[, vars, drop=FALSE]
            # Convert variables to numeric
            for (v in vars) {
                pca_data[[v]] <- jmvcore::toNumeric(pca_data[[v]])
            }

            class_groups <- if (!is.null(classVar) && classVar != "") droplevels(as.factor(dat_clean[[classVar]])) else NULL

            list(pca_data = pca_data, dat_clean = dat_clean, classVar = classVar, class_groups = class_groups)
        },

        .populatePcMatrixTable = function(table, mat, vars, n_comp) {
            table$deleteRows()
            existing_cols <- names(table$columns)
            for (i in 1:length(vars)) {
                var_name <- vars[i]
                row_vals <- list(variable = var_name)
                for (j in 1:n_comp) {
                    col_name <- paste0("pc", j)
                    if (col_name %in% existing_cols) {
                        row_vals[[col_name]] <- mat[i, j]
                    }
                }
                table$addRow(rowKey=var_name, values=row_vals)
            }
        },

        .fitAndPopulatePca = function(pca_data, vars) {
            # 2. Perform PCA
            pca_res <- try(prcomp(pca_data, scale. = TRUE, center = TRUE), silent = TRUE)
            if (inherits(pca_res, "try-error")) {
                jmvcore::reject(.("Error occurred while calculating PCA. Please check your variables."))
                return(NULL)
            }

            eigenvalues <- pca_res$sdev^2
            total_variance <- sum(eigenvalues)
            explained_var <- (eigenvalues / total_variance) * 100
            cum_var <- cumsum(explained_var)

            # Parallel Analysis (run upfront to determine optimal_k)
            n <- nrow(pca_data)
            p <- ncol(pca_data)
            n_sim <- 100
            mean_sim_eigen <- private$.with_seed(self$options$seed, function() {
                sim_eigenvalues <- matrix(0, nrow=n_sim, ncol=p)
                for (s in 1:n_sim) {
                    if (s %% 20 == 0) private$.checkpoint()
                    sim_data <- matrix(rnorm(n * p), nrow=n, ncol=p)
                    sim_pca <- prcomp(sim_data, scale. = TRUE, center = TRUE)
                    sim_eigenvalues[s, ] <- sim_pca$sdev^2
                }
                colMeans(sim_eigenvalues)
            })

            optimal_k <- sum(eigenvalues > mean_sim_eigen)
            if (optimal_k == 0) optimal_k <- 1

            n_comp <- min(length(vars), self$options$npc)

            # Show/hide columns in loadingsTable and cos2Table based on n_comp
            loadTable <- self$results$loadingsTable
            cosTable <- self$results$cos2Table
            for (i in 1:length(vars)) {
                col_name <- paste0("pc", i)
                visible <- (i <= n_comp)
                loadTable$getColumn(col_name)$setVisible(visible)
                cosTable$getColumn(col_name)$setVisible(visible)
            }

            # Populate Variance Table
            varTable <- self$results$varianceTable
            varTable$deleteRows()
            for (i in 1:length(eigenvalues)) {
                varTable$addRow(rowKey=i, values=list(
                    comp = paste0(.("PC"), i),
                    eigenvalue = eigenvalues[i],
                    variance = explained_var[i],
                    cumulative = cum_var[i]
                ))
            }

            # Loadings: rotation * sdev
            # Factor Loading = Correlation between variable and PC
            loadings_matrix <- pca_res$rotation %*% diag(pca_res$sdev)
            rownames(loadings_matrix) <- vars
            colnames(loadings_matrix) <- paste0(.("PC"), 1:length(eigenvalues))

            private$.populatePcMatrixTable(loadTable, loadings_matrix, vars, n_comp)

            # 3. Quality of representation (Cos2) = loadings^2
            cos2_matrix <- loadings_matrix^2
            private$.populatePcMatrixTable(cosTable, cos2_matrix, vars, n_comp)

            list(
                pca_res = pca_res,
                eigenvalues = eigenvalues,
                mean_sim_eigen = mean_sim_eigen,
                optimal_k = optimal_k,
                n_comp = n_comp,
                loadings_matrix = loadings_matrix,
                cos2_matrix = cos2_matrix
            )
        },

        .populateProjectionStates = function(pca_ctx, prep) {
            # 4. Scree Plot / Parallel Analysis (already calculated upfront)
            eigenvalues <- pca_ctx$eigenvalues
            n_comp <- pca_ctx$n_comp
            pca_res <- pca_ctx$pca_res

            scree_state <- list(
                eigenvalues = eigenvalues,
                sim_eigenvalues = pca_ctx$mean_sim_eigen,
                optimal = pca_ctx$optimal_k
            )
            self$results$screePlot$setState(scree_state)

            # Heatmaps states
            self$results$loadingsHeatmap$setState(list(loadings = pca_ctx$loadings_matrix[, 1:n_comp, drop=FALSE]))
            self$results$cos2Heatmap$setState(list(cos2 = pca_ctx$cos2_matrix[, 1:n_comp, drop=FALSE]))

            # Precompute lightweight 2D projection states for biplot & scorePlot
            pcX <- min(self$options$pcX, length(eigenvalues))
            pcY <- min(self$options$pcY, length(eigenvalues))
            scores_2d <- pca_res$x[, c(pcX, pcY), drop=FALSE]
            rotation_2d <- pca_res$rotation[, c(pcX, pcY), drop=FALSE]
            total_var <- sum(pca_res$sdev^2)
            var_pct_x <- if (total_var > 0) (pca_res$sdev[pcX]^2 / total_var) * 100 else 0
            var_pct_y <- if (total_var > 0) (pca_res$sdev[pcY]^2 / total_var) * 100 else 0

            # Biplot state
            self$results$biplot$setState(list(
                scores = scores_2d,
                rotation = rotation_2d,
                pcX = pcX,
                pcY = pcY,
                varPctX = var_pct_x,
                varPctY = var_pct_y,
                groups = prep$class_groups
            ))

            list(
                scores_2d = scores_2d,
                pcX = pcX,
                pcY = pcY,
                var_pct_x = var_pct_x,
                var_pct_y = var_pct_y
            )
        },

        .populateScorePlotState = function(proj, prep) {
            # Score plot state & Permutation Test
            scores_2d <- proj$scores_2d
            p_val <- NULL
            group_vec <- prep$class_groups
            if (!is.null(group_vec)) {
                if (isTRUE(self$options$scorePlot)) {
                    # Permutation test of separation (only when score plot is enabled)
                    obs_ratio <- 0
                    p_val <- NA_real_
                    if (length(levels(group_vec)) > 1 && nrow(scores_2d) > 5) {
                        overall_mean <- colMeans(scores_2d)
                        ss_total <- sum((scores_2d[,1] - overall_mean[1])^2 + (scores_2d[,2] - overall_mean[2])^2)

                        calc_ratio <- function(g_vec) {
                            g_sums <- rowsum(scores_2d, g_vec)
                            n_g <- as.numeric(table(g_vec))
                            n_g_safe <- ifelse(n_g == 0, 1, n_g)
                            g_means <- g_sums / n_g_safe
                            ssb <- sum(n_g * ((g_means[,1] - overall_mean[1])^2 + (g_means[,2] - overall_mean[2])^2))
                            ssw <- ss_total - ssb
                            if (ssw <= 1e-10) return(0)
                            ssb / ssw
                        }

                        perm_failed <- FALSE
                        obs_ratio <- tryCatch(calc_ratio(group_vec), error = function(e) {
                            perm_failed <<- TRUE
                            msg <- jmvcore::format(.("Permutation separation test calculation failed: {err}"), err = conditionMessage(e))
                            private$.set_notice("permRatioWarn", jmvcore::NoticeType$WARNING, msg)
                            0
                        })
                        if (obs_ratio > 1e-10) {
                            perm_ratios <- private$.with_seed(self$options$seed, function() {
                                replicate(999, {
                                    calc_ratio(sample(group_vec))
                                })
                            })
                            p_val <- (sum(perm_ratios >= obs_ratio) + 1) / (length(perm_ratios) + 1)
                        } else if (!perm_failed) {
                            msg <- .("Permutation test for group separation could not compute a p-value because between-group or within-group variance in the selected PCs is zero (e.g., identical group centroids).")
                            private$.set_notice("pcaPermZeroWarn", jmvcore::NoticeType$WARNING, msg)
                        }
                    } else {
                        p_val <- NA_real_
                        msg <- .("Permutation test for group separation was not conducted: at least 2 non-empty group levels and more than 5 observations are required.")
                        private$.set_notice("pcaPermutationWarn", jmvcore::NoticeType$WARNING, msg)
                    }
                }
            }

            score_state <- list(
                scores = scores_2d,
                pcX = proj$pcX,
                pcY = proj$pcY,
                varPctX = proj$var_pct_x,
                varPctY = proj$var_pct_y,
                groups = group_vec,
                groupName = if (is.null(group_vec)) "" else prep$classVar,
                p_val = p_val
            )
            self$results$scorePlot$setState(score_state)
        },

        .runKmeansComparison = function(pca_res, n_comp, class_groups) {
            kmTable <- self$results$kmeansTable
            ariTable <- if ("kmeansAriTable" %in% names(self$results)) self$results$get("kmeansAriTable") else NULL
            # 5. K-Means clustering comparison
            if (self$options$kmeansTable && !is.null(class_groups)) {
                km_try <- try({
                    k_val <- self$options$kMeansK
                    km_res <- private$.with_seed(self$options$seed, function() {
                        kmeans(pca_res$x[, 1:n_comp, drop=FALSE], centers=k_val, nstart=25)
                    })

                    tbl <- table(Cluster = km_res$cluster, RealGroup = class_groups)
                    kmTable$deleteRows()

                    # Ensure Cluster text column and hide legacy pre-rebuild columns if present
                    if (!("cluster" %in% names(kmTable$columns))) {
                        kmTable$addColumn(name = "cluster", title = .("Cluster"), type = "text")
                    }
                    for (legacy_col in c("metric", "value")) {
                        if (legacy_col %in% names(kmTable$columns)) {
                            kmTable$getColumn(legacy_col)$setVisible(FALSE)
                        }
                    }

                    grp_levels <- colnames(tbl)
                    for (i in seq_along(grp_levels)) {
                        cname <- paste0("grp_", i)
                        if (!(cname %in% names(kmTable$columns))) {
                            kmTable$addColumn(
                                name = cname,
                                title = grp_levels[i],
                                type = "integer",
                                superTitle = .("Real Group")
                            )
                        } else {
                            col_obj <- kmTable$getColumn(cname)
                            col_obj$setTitle(grp_levels[i])
                            col_obj$setVisible(TRUE)
                        }
                    }
                    extra_cols <- grep("^grp_[0-9]+$", names(kmTable$columns), value = TRUE)
                    for (ec in extra_cols) {
                        idx <- suppressWarnings(as.integer(sub("^grp_", "", ec)))
                        if (is.na(idx) || idx > length(grp_levels)) {
                            kmTable$getColumn(ec)$setVisible(FALSE)
                        }
                    }

                    for (cl in seq_len(nrow(tbl))) {
                        row_vals <- list(cluster = paste0(.("Cluster"), " ", rownames(tbl)[cl]))
                        for (i in seq_along(grp_levels)) {
                            row_vals[[paste0("grp_", i)]] <- as.integer(tbl[cl, i])
                        }
                        kmTable$addRow(rowKey = paste0("cl_", cl), values = row_vals)
                    }

                    # Adjusted Rand Index (ARI) calculation
                    calc_ari <- function(t) {
                        sum_n_ij_c2 <- sum(choose(t, 2))
                        sum_a_i_c2 <- sum(choose(rowSums(t), 2))
                        sum_b_j_c2 <- sum(choose(colSums(t), 2))
                        n_c2 <- choose(sum(t), 2)
                        if (n_c2 == 0) return(0)
                        expected <- (sum_a_i_c2 * sum_b_j_c2) / n_c2
                        if (( (sum_a_i_c2 + sum_b_j_c2)/2 - expected ) == 0) return(1)
                        (sum_n_ij_c2 - expected) / ( (sum_a_i_c2 + sum_b_j_c2)/2 - expected )
                    }
                    ari_val <- as.numeric(calc_ari(tbl))
                    if (!is.null(ariTable)) {
                        ariTable$deleteRows()
                        ariTable$addRow(rowKey = "ari", values = list(
                            metric = .("Adjusted Rand Index (ARI)"),
                            value = ari_val
                        ))
                        kmTable$setNote("ari_note", NULL)
                    } else {
                        kmTable$setNote("ari_note", jmvcore::format(
                            .("Adjusted Rand Index (ARI) = {ari}"),
                            ari = formatC(ari_val, digits = 4, format = "f")
                        ))
                    }
                }, silent = TRUE)
                if (inherits(km_try, "try-error")) {
                    self$results$insert(1, jmvcore::Notice$new(self$options, name="kmeansError",
                        type=jmvcore::NoticeType$WARNING,
                        content=paste0(jmvcore::.("K-Means clustering failed:"), " ", jmvcore::extractErrorMessage(km_try))))
                }
            }
        },

        .runPcaKfoldCv = function(scores_df, regTable, k_folds, rocTable = NULL) {
            folds <- private$.with_seed(self$options$seed, function() {
                sample(cut(seq(1, nrow(scores_df)), breaks=k_folds, labels=FALSE))
            })

            cv_acc <- rep(NA_real_, k_folds)
            cv_sens <- rep(NA_real_, k_folds)
            cv_spec <- rep(NA_real_, k_folds)
            cv_auc <- rep(NA_real_, k_folds)

            # Collect out-of-fold cross-validation predictions
            cv_prob <- rep(NA_real_, nrow(scores_df))
            skipped_folds <- integer(0)

            if (!is.null(regTable)) {
                regTable$deleteRows()
            }

            for (fold_idx in 1:k_folds) {
                private$.checkpoint()
                test_indices <- which(folds == fold_idx)
                train_data <- scores_df[-test_indices, , drop=FALSE]
                test_data <- scores_df[test_indices, , drop=FALSE]

                if (length(unique(train_data$target)) < 2 || length(unique(test_data$target)) < 2) {
                    skipped_folds <- c(skipped_folds, fold_idx)
                    if (!is.null(regTable)) {
                        regTable$addRow(rowKey=fold_idx, values=list(
                            fold = paste0(.("Fold"), " ", fold_idx),
                            accuracy = NA_real_,
                            sensitivity = NA_real_,
                            specificity = NA_real_,
                            auc = NA_real_
                        ))
                    }
                    next
                }

                model <- glm(target ~ ., data=train_data, family=binomial)
                preds <- predict(model, newdata=test_data, type="response")

                # Store predictions in cv_prob
                cv_prob[test_indices] <- preds

                class_preds <- ifelse(preds >= 0.5, 1, 0)
                actuals <- test_data$target

                cv_acc[fold_idx] <- sum(class_preds == actuals) / length(actuals)

                tp <- sum(class_preds == 1 & actuals == 1)
                tn <- sum(class_preds == 0 & actuals == 0)
                fp <- sum(class_preds == 1 & actuals == 0)
                fn <- sum(class_preds == 0 & actuals == 1)

                cv_sens[fold_idx] <- if ((tp + fn) > 0) tp / (tp + fn) else NA
                cv_spec[fold_idx] <- if ((tn + fp) > 0) tn / (tn + fp) else NA

                roc_fold <- try(pROC::roc(actuals, preds, quiet=TRUE), silent=TRUE)
                cv_auc[fold_idx] <- if (inherits(roc_fold, "try-error")) NA else as.numeric(roc_fold$auc)

                if (!is.null(regTable)) {
                    regTable$addRow(rowKey=fold_idx, values=list(
                        fold = paste0(.("Fold"), " ", fold_idx),
                        accuracy = cv_acc[fold_idx],
                        sensitivity = cv_sens[fold_idx],
                        specificity = cv_spec[fold_idx],
                        auc = cv_auc[fold_idx]
                    ))
                }
            }

            mean_or_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)

            # Add Mean row
            if (!is.null(regTable)) {
                regTable$addRow(rowKey="mean", values=list(
                    fold = .("Average (Mean)"),
                    accuracy = mean_or_na(cv_acc),
                    sensitivity = mean_or_na(cv_sens),
                    specificity = mean_or_na(cv_spec),
                    auc = mean_or_na(cv_auc)
                ))
            }

            skip_note <- if (length(skipped_folds) > 0) {
                jmvcore::format(
                    .("CV fold(s) {folds} skipped due to a single class in the training or test split and excluded from K-Fold CV ROC."),
                    folds = paste(skipped_folds, collapse = ", ")
                )
            } else {
                NULL
            }
            if (!is.null(regTable)) {
                regTable$setNote("skipped_folds_note", skip_note)
            }
            if (!is.null(rocTable)) {
                rocTable$setNote("skipped_folds_note", skip_note)
            }

            cv_prob
        },

        .addPcaRocRow = function(rocTable, row_name, y_true, y_prob, mult) {
            tryCatch({
                if (is.null(y_true) || is.null(y_prob)) {
                    self$results$insert(1, jmvcore::Notice$new(self$options,
                        name = paste0("rocWarn_null_", gsub("[^a-zA-Z0-9]", "_", row_name)),
                        type = jmvcore::NoticeType$WARNING,
                        content = jmvcore::format(.("ROC evaluation for '{part}' skipped: predicted probabilities or true labels are missing."), part = row_name)
                    ))
                    return()
                }

                # Aggressively coerce to plain numeric vector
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

                # pROC::coords returns data.frame in newer versions, matrix in older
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

        .runPcaRegressionAndRoc = function(pca_res, n_comp, prep) {
            want_reg <- isTRUE(self$options$regTable)
            want_roc <- isTRUE(self$options$rocPlot)
            want_roc_tbl <- want_roc && isTRUE(self$options$show_roc_table)

            regTable <- self$results$regTable
            rocTable <- self$results$rocTable

            if (!(want_reg || want_roc || want_roc_tbl)) {
                regTable$deleteRows()
                regTable$setNote("dropped_levels_note", NULL)
                regTable$setNote("skipped_folds_note", NULL)
                rocTable$deleteRows()
                rocTable$setNote("skipped_folds_note", NULL)
                self$results$rocPlot$setState(NULL)
                return()
            }

            # 6. Regression Model & ROC & K-fold Validation
            reg_try <- try({
                class_groups <- prep$class_groups
                if (!is.null(class_groups)) {
                    levels_present <- levels(class_groups)

                    if (length(levels_present) >= 2) {
                        lvl1 <- levels_present[1]
                        lvl2 <- levels_present[2]

                        if (length(levels_present) > 2) {
                            dropped_lvls <- paste(levels_present[-(1:2)], collapse = ", ")
                            drop_msg <- jmvcore::format(
                                .("Binary logistic regression and ROC analysis require 2 class levels: kept '{l1}' and '{l2}', excluded {dropped}."),
                                l1 = lvl1, l2 = lvl2, dropped = dropped_lvls
                            )
                            private$.set_notice("pcaRegDroppedLevelsWarn", jmvcore::NoticeType$WARNING, drop_msg)
                            if (want_reg) {
                                regTable$setNote("dropped_levels_note", drop_msg)
                            } else {
                                regTable$setNote("dropped_levels_note", NULL)
                            }
                        } else {
                            regTable$setNote("dropped_levels_note", NULL)
                        }

                        # Filter dat_clean to only these two levels for binary classification
                        dat_reg <- prep$dat_clean[prep$dat_clean[[prep$classVar]] %in% c(lvl1, lvl2), , drop=FALSE]
                        group_vec_reg <- factor(as.character(dat_reg[[prep$classVar]]), levels = c(lvl1, lvl2))
                        target_numeric <- as.numeric(group_vec_reg) - 1

                        scores_df <- as.data.frame(pca_res$x[rownames(dat_reg), 1:n_comp, drop=FALSE])
                        scores_df$target <- target_numeric

                        # K-fold Cross-Validation
                        cv_prob <- private$.runPcaKfoldCv(
                            scores_df,
                            regTable = if (want_reg) regTable else NULL,
                            self$options$regKFold,
                            rocTable = if (want_roc_tbl) rocTable else NULL
                        )
                        if (!want_reg) {
                            regTable$deleteRows()
                            regTable$setNote("skipped_folds_note", NULL)
                        }

                        # Full model ROC curve state
                        full_model <- glm(target ~ ., data=scores_df, family=binomial)
                        full_preds <- predict(full_model, type="response")

                        if (want_roc) {
                            self$results$rocPlot$setState(list(
                                y_num = target_numeric,
                                train_prob = full_preds,
                                val_y = NULL,
                                val_prob = NULL,
                                cv_y = target_numeric,
                                cv_prob = cv_prob,
                                partition = "kfold",
                                roc_x = self$options$roc_x,
                                roc_unit = self$options$roc_unit,
                                show_roc_cut = self$options$show_roc_cut
                            ))
                        } else {
                            self$results$rocPlot$setState(NULL)
                        }

                        # Populate ROC Table
                        if (want_roc_tbl && requireNamespace("pROC", quietly = TRUE)) {
                            rocTable$deleteRows()

                            is_pct <- self$options$roc_unit == "percent"
                            mult <- if (is_pct) 100 else 1

                            private$.addPcaRocRow(rocTable, .("Training"), target_numeric, full_preds, mult)
                            private$.addPcaRocRow(rocTable, .("K-Fold CV"), target_numeric, cv_prob, mult)
                        } else {
                            rocTable$deleteRows()
                            rocTable$setNote("skipped_folds_note", NULL)
                        }
                    } else {
                        regTable$deleteRows()
                        regTable$setNote("dropped_levels_note", NULL)
                        regTable$setNote("skipped_folds_note", NULL)
                        rocTable$deleteRows()
                        rocTable$setNote("skipped_folds_note", NULL)
                        self$results$rocPlot$setState(NULL)
                        self$results$insert(1, jmvcore::Notice$new(self$options, name="regTableWarn",
                            type=jmvcore::NoticeType$WARNING,
                            content=jmvcore::.("Grouping variable must have at least 2 levels for regression and ROC analysis.")))
                    }
                }
            }, silent = TRUE)
            if (inherits(reg_try, "try-error")) {
                self$results$insert(1, jmvcore::Notice$new(self$options, name="regError",
                    type=jmvcore::NoticeType$WARNING,
                    content=paste0(jmvcore::.("Regression and ROC validation failed:"), " ", jmvcore::extractErrorMessage(reg_try))))
            }
        },

        .getPcaThemeInfo = function(theme, ggtheme) {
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
            ggtheme_full <- if (is.null(ggtheme)) ggtheme_obj else ggtheme
            list(fg = fg, bg = bg, pal_theme = pal_theme, ggtheme_obj = ggtheme_obj, ggtheme_full = ggtheme_full)
        },

        .getPcaColors = function(n, theme = NULL) {
            n_req <- max(1L, as.integer(n))
            pal_brewer <- self$options$palBrewer
            if (!is.null(pal_brewer) && pal_brewer != "none") {
                max_c <- RColorBrewer::brewer.pal.info[pal_brewer, "maxcolors"]
                if (!is.na(max_c)) {
                    base_cols <- RColorBrewer::brewer.pal(max(3L, min(n_req, max_c)), pal_brewer)
                    if (n_req <= length(base_cols)) return(base_cols[seq_len(n_req)])
                    return(grDevices::colorRampPalette(base_cols)(n_req))
                }
            }
            pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
            jmvcore::colorPalette(n = n_req, pal = pal_theme, type = "fill")
        },

        .screePlot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tinfo <- private$.getPcaThemeInfo(theme, ggtheme)
            cols <- private$.getPcaColors(2L, theme)
            col_obs <- cols[1]
            col_noise <- if (length(cols) >= 2L) cols[2] else cols[1]

            eigenvalues <- state$eigenvalues
            sim_eigenvalues <- state$sim_eigenvalues
            optimal <- state$optimal

            df <- data.frame(
                Component = 1:length(eigenvalues),
                Eigenvalue = eigenvalues,
                Noise = sim_eigenvalues
            )

            lbl_obs <- .("Observed Data")
            lbl_noise <- .("Noise (95th percentile)")

            p <- ggplot2::ggplot(df, ggplot2::aes(x = Component)) +
                ggplot2::geom_col(ggplot2::aes(y = Eigenvalue), fill = col_obs, alpha = 0.45) +
                ggplot2::geom_line(ggplot2::aes(y = Eigenvalue, color = lbl_obs), linewidth = 1.2) +
                ggplot2::geom_point(ggplot2::aes(y = Eigenvalue, color = lbl_obs), size = 3) +
                ggplot2::geom_line(ggplot2::aes(y = Noise, color = lbl_noise), linetype = "dashed", linewidth = 1) +
                ggplot2::geom_point(ggplot2::aes(y = Noise, color = lbl_noise), size = 2) +
                ggplot2::geom_vline(xintercept = optimal, color = col_noise, linetype = "dotted", linewidth = 1.2) +
                ggplot2::annotate("text", x = optimal + 0.15, y = max(df$Eigenvalue) * 0.9,
                         label = jmvcore::format(.("Threshold (K = {optimal} comp.)"), optimal = optimal), color = col_noise, fontface = "bold", hjust = 0) +
                ggplot2::scale_color_manual(values = stats::setNames(c(col_obs, col_noise), c(lbl_obs, lbl_noise))) +
                ggplot2::labs(
                    title = .("Eigenvalues and Parallel Analysis"),
                    x = .("Component Number"),
                    y = .("Eigenvalue"),
                    color = .("Source")
                ) +
                tinfo$ggtheme_obj +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 11, hjust = 0.5),
                    axis.title = ggplot2::element_text(size = 9),
                    axis.text = ggplot2::element_text(size = 8),
                    legend.position = "bottom"
                )

            print(p)
            TRUE
        },

        .loadingsHeatmap = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tinfo <- private$.getPcaThemeInfo(theme, ggtheme)
            pal_cols <- private$.getPcaColors(2L, theme)

            loadings <- state$loadings
            df <- as.data.frame(loadings)
            df$Variable <- rownames(df)

            df_melt <- reshape2::melt(df, id.vars = "Variable")
            colnames(df_melt) <- c("Variable", "Component", "Loading")

            p <- ggplot2::ggplot(df_melt, ggplot2::aes(x = Component, y = Variable, fill = Loading)) +
                ggplot2::geom_tile(color = tinfo$bg, linewidth = 0.5) +
                ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", Loading)), color = tinfo$fg, fontface = "bold", size = 5) +
                ggplot2::scale_fill_gradient2(low = pal_cols[1], mid = tinfo$bg, high = pal_cols[2], midpoint = 0, limit = c(-1, 1)) +
                ggplot2::labs(
                    title = .("Factor Loadings Matrix"),
                    x = .("Principal Component"),
                    y = .("Variable"),
                    fill = .("Loading")
                ) +
                tinfo$ggtheme_obj +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 11, hjust = 0.5),
                    axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                    axis.title = ggplot2::element_text(size = 9),
                    axis.text = ggplot2::element_text(size = 8),
                    panel.grid.major = ggplot2::element_blank(),
                    panel.grid.minor = ggplot2::element_blank()
                )

            print(p)
            TRUE
        },

        .cos2Heatmap = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tinfo <- private$.getPcaThemeInfo(theme, ggtheme)
            high_col <- private$.getPcaColors(1L, theme)[1]

            cos2 <- state$cos2
            df <- as.data.frame(cos2)
            df$Variable <- rownames(df)

            df_melt <- reshape2::melt(df, id.vars = "Variable")
            colnames(df_melt) <- c("Variable", "Component", "Cos2")

            p <- ggplot2::ggplot(df_melt, ggplot2::aes(x = Component, y = Variable, fill = Cos2)) +
                ggplot2::geom_tile(color = tinfo$bg, linewidth = 0.5) +
                ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", Cos2)), color = tinfo$fg, fontface = "bold", size = 5) +
                ggplot2::scale_fill_gradient(low = tinfo$bg, high = high_col, limit = c(0, 1)) +
                ggplot2::labs(
                    title = .("Representation Quality (Cos\u00B2)"),
                    x = .("Principal Component"),
                    y = .("Variable"),
                    fill = .("Cos\u00B2")
                ) +
                tinfo$ggtheme_obj +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(face = "bold", size = 11, hjust = 0.5),
                    axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                    axis.title = ggplot2::element_text(size = 9),
                    axis.text = ggplot2::element_text(size = 8),
                    panel.grid.major = ggplot2::element_blank(),
                    panel.grid.minor = ggplot2::element_blank()
                )

            print(p)
            TRUE
        },

        .scorePlot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tinfo <- private$.getPcaThemeInfo(theme, ggtheme)
            pal_brewer <- self$options$palBrewer
            use_brewer <- !is.null(pal_brewer) && pal_brewer != "none"

            pcX <- state$pcX
            pcY <- state$pcY
            groups <- state$groups
            groupName <- state$groupName
            p_val <- state$p_val

            df <- data.frame(
                X = state$scores[, 1],
                Y = state$scores[, 2]
            )

            if (!is.null(groups)) {
                df$Group <- groups
                p <- ggplot2::ggplot(df, ggplot2::aes(x = X, y = Y, color = Group)) +
                    ggplot2::geom_point(ggplot2::aes(fill = Group), size = 3, alpha = 0.8, color = tinfo$bg, shape = 21, stroke = 0.5)

                # Dynamic selective drawing of ellipses
                groups_with_enough_points <- names(which(table(df$Group) >= 3))
                if (length(groups_with_enough_points) > 0) {
                    p <- p + ggplot2::stat_ellipse(
                        data = droplevels(subset(df, Group %in% groups_with_enough_points)),
                        ggplot2::aes(x = X, y = Y, color = Group),
                        type = "t", level = 0.95, linetype = "dashed", linewidth = 0.8, alpha = 0.8
                    )
                }
            } else {
                single_fill <- private$.getPcaColors(1L, theme)[1]
                p <- ggplot2::ggplot(df, ggplot2::aes(x = X, y = Y)) +
                    ggplot2::geom_point(fill = single_fill, color = tinfo$bg, size = 3, alpha = 0.8, shape = 21, stroke = 0.5)
            }

            p <- p +
                ggplot2::labs(
                    title = .("Group Projection in PCA Space"),
                    subtitle = if (!is.null(p_val) && !is.na(p_val)) {
                        p_text <- if (p_val < 0.001) "p < 0.001" else paste0("p = ", sprintf("%.3f", p_val))
                        jmvcore::format(.("Group: {group} (Permutation {p})"), group = groupName, p = p_text)
                    } else if (!is.null(groupName) && groupName != "") {
                        jmvcore::format(.("Group: {group}"), group = groupName)
                    } else "",
                    x = jmvcore::format(.("Principal Component {i} (PC{i}) – {pct}% of variance"), i = pcX, pct = sprintf("%.1f", state$varPctX)),
                    y = jmvcore::format(.("Principal Component {i} (PC{i}) – {pct}% of variance"), i = pcY, pct = sprintf("%.1f", state$varPctY)),
                    color = NULL,
                    fill = NULL
                )

            if (!is.null(groups)) {
                num_levels <- length(levels(df$Group))
                if (use_brewer || is.null(ggtheme)) {
                    cols <- private$.getPcaColors(num_levels, theme)
                    p <- p + tinfo$ggtheme_obj +
                        ggplot2::scale_color_manual(values = cols) +
                        ggplot2::scale_fill_manual(values = cols)
                } else {
                    p <- p + tinfo$ggtheme_full
                }
                if (utils::packageVersion("ggplot2") >= "3.5.0") {
                    p <- p + ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.02, 0.98))
                } else {
                    p <- p + ggplot2::theme(legend.position = c(0.02, 0.98))
                }
                p <- p + ggplot2::theme(
                    legend.justification = c(0, 1),
                    legend.background = ggplot2::element_rect(
                        fill = ggplot2::alpha(tinfo$bg, 0.85),
                        color = ggplot2::alpha(tinfo$fg, 0.3),
                        linewidth = 0.3
                    ),
                    legend.title = ggplot2::element_blank(),
                    legend.text = ggplot2::element_text(size = 8)
                )
            } else {
                p <- p + tinfo$ggtheme_full + ggplot2::theme(legend.position = "none")
            }

            p <- p + ggplot2::theme(
                plot.title = ggplot2::element_text(face = "bold", size = 11, hjust = 0.5),
                plot.subtitle = ggplot2::element_text(face = "bold", size = 10, hjust = 0.5),
                axis.title = ggplot2::element_text(size = 9),
                axis.text = ggplot2::element_text(size = 8)
            )

            print(p)
            TRUE
        },

        .biplot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)

            tinfo <- private$.getPcaThemeInfo(theme, ggtheme)
            pal_brewer <- self$options$palBrewer
            use_brewer <- !is.null(pal_brewer) && pal_brewer != "none"

            pcX <- state$pcX
            pcY <- state$pcY
            groups <- state$groups

            scores <- as.data.frame(state$scores)
            colnames(scores) <- c("X", "Y")
            if (!is.null(groups)) {
                scores$Group <- groups
            }

            rotation <- as.data.frame(state$rotation)
            colnames(rotation) <- c("X", "Y")
            rotation$Variable <- rownames(rotation)

            # Auto-scaling vectors to scores
            mult <- min(
                (max(scores$X) - min(scores$X)) / (max(rotation$X) - min(rotation$X)),
                (max(scores$Y) - min(scores$Y)) / (max(rotation$Y) - min(rotation$Y))
            ) * 0.75

            rotation$X_scaled <- rotation$X * mult
            rotation$Y_scaled <- rotation$Y * mult

            zero_col <- ggplot2::alpha(tinfo$fg, 0.45)
            p <- ggplot2::ggplot() +
                ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = zero_col, linewidth = 0.5) +
                ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = zero_col, linewidth = 0.5)

            if (!is.null(groups)) {
                p <- p + ggplot2::geom_point(
                    data = scores,
                    ggplot2::aes(x = X, y = Y, fill = Group),
                    color = tinfo$bg, shape = 21, stroke = 0.5, alpha = 0.55, size = 2
                )
            } else {
                pt_col <- private$.getPcaColors(1L, theme)[1]
                p <- p + ggplot2::geom_point(
                    data = scores,
                    ggplot2::aes(x = X, y = Y),
                    color = pt_col, alpha = 0.5, size = 2
                )
            }

            p <- p +
                ggplot2::geom_segment(
                    data = rotation,
                    ggplot2::aes(x = 0, y = 0, xend = X_scaled, yend = Y_scaled),
                    arrow = ggplot2::arrow(length = ggplot2::unit(0.2, "cm")),
                    color = tinfo$fg, linewidth = 1.1, alpha = 0.9
                ) +
                ggrepel::geom_text_repel(
                    data = rotation,
                    ggplot2::aes(x = X_scaled, y = Y_scaled, label = Variable),
                    color = tinfo$fg, fontface = "bold", box.padding = 0.3,
                    bg.color = tinfo$bg, bg.r = 0.15
                ) +
                ggplot2::labs(
                    title = .("Two-dimensional Variable Projection (Biplot)"),
                    x = jmvcore::format(.("Principal Component {i} (PC{i}) – {pct}% of variance"), i = pcX, pct = sprintf("%.1f", state$varPctX)),
                    y = jmvcore::format(.("Principal Component {i} (PC{i}) – {pct}% of variance"), i = pcY, pct = sprintf("%.1f", state$varPctY))
                )

            if (!is.null(groups) && (use_brewer || is.null(ggtheme))) {
                num_levels <- length(levels(scores$Group))
                p <- p + tinfo$ggtheme_obj + ggplot2::scale_fill_manual(values = private$.getPcaColors(num_levels, theme))
            } else {
                p <- p + tinfo$ggtheme_full
            }

            p <- p + ggplot2::theme(
                plot.title = ggplot2::element_text(face = "bold", size = 11, hjust = 0.5),
                axis.title = ggplot2::element_text(size = 9),
                axis.text = ggplot2::element_text(size = 8),
                legend.position = "bottom"
            )

            print(p)
            TRUE
        },

        .rocPlot = function(image, ggtheme, theme, ...) {
            roc_data <- image$state
            if (is.null(roc_data)) return(FALSE)

            tinfo <- private$.getPcaThemeInfo(theme, ggtheme)
            op <- graphics::par(
                col = tinfo$fg,
                col.axis = tinfo$fg,
                col.lab = tinfo$fg,
                col.main = tinfo$fg,
                fg = tinfo$fg
            )
            on.exit(graphics::par(op), add = TRUE)

            result <- tryCatch({
                roc_x <- roc_data$roc_x
                roc_unit <- roc_data$roc_unit
                partition <- roc_data$partition
                is_pct <- roc_unit == "percent"
                legacy_axes <- (roc_x == "1spec")
                show_roc_cut <- isTRUE(roc_data$show_roc_cut)

                # Fetch raw prediction data from state
                y_num <- roc_data$y_num
                train_prob <- roc_data$train_prob
                val_y <- roc_data$val_y
                val_prob <- roc_data$val_prob
                cv_y <- roc_data$cv_y
                cv_prob <- roc_data$cv_prob

                # 1. Training curve
                r_tr <- pROC::roc(y_num, train_prob, percent = is_pct, quiet = TRUE)

                cols <- private$.getPcaColors(2L, theme)
                active_cols <- c(cols[1])
                ltys <- c(1)         # Training is solid
                auc_tr_val <- as.numeric(pROC::auc(r_tr))
                auc_tr_str <- if (is_pct) paste0(round(auc_tr_val, 1), "%") else round(auc_tr_val, 3)
                leg_labels <- c(jmvcore::format(.("Training (AUC = {auc})"), auc = auc_tr_str))

                # Format threshold pattern
                thres_pattern <- ifelse(is_pct, "%.2f (%.1f%%, %.1f%%)", "%.2f (%.3f, %.3f)")

                # Plot Training Curve
                p <- pROC::plot.roc(r_tr, col = cols[1],
                    main = .("ROC curves"), cex.main = 1.3,
                    col.main = tinfo$fg, col.lab = tinfo$fg, col.axis = tinfo$fg,
                    percent = is_pct,
                    cex.lab = 1.5, cex.axis = 1.3, lwd = 3, lty = 1,
                    legacy.axes = legacy_axes,
                    xlab = ifelse(is_pct, ifelse(legacy_axes, .("100 - Specificity (%)"), .("Specificity (%)")), ifelse(legacy_axes, .("1 - Specificity"), .("Specificity"))),
                    ylab = ifelse(is_pct, .("Sensitivity (%)"), .("Sensitivity")),
                    print.thres = show_roc_cut,
                    print.thres.col = cols[1],
                    print.thres.pch = 19, print.thres.cex = 1.3,
                    print.thres.best.method = "youden",
                    print.thres.pattern = thres_pattern,
                    grid = TRUE, add = FALSE
                )

                # Plot Validation/CV Curve if present
                if (partition == "holdout" && !is.null(val_prob) && !is.null(val_y)) {
                    r_va <- pROC::roc(val_y, val_prob, percent = is_pct, quiet = TRUE)
                    active_cols <- c(active_cols, cols[2])
                    ltys <- c(ltys, 1)         # Holdout is solid
                    auc_va_val <- as.numeric(pROC::auc(r_va))
                    auc_va_str <- if (is_pct) paste0(round(auc_va_val, 1), "%") else round(auc_va_val, 3)
                    leg_labels <- c(leg_labels, jmvcore::format(.("Hold-out Validation (AUC = {auc})"), auc = auc_va_str))

                    pROC::plot.roc(r_va, col = cols[2],
                        percent = is_pct,
                        lwd = 3, lty = 1,
                        legacy.axes = legacy_axes,
                        print.thres = show_roc_cut,
                        print.thres.col = cols[2],
                        print.thres.pch = 19, print.thres.cex = 1.3,
                        print.thres.best.method = "youden",
                        print.thres.pattern = thres_pattern,
                        add = TRUE
                    )
                } else if (partition %in% c("kfold", "repeated_kfold") && !is.null(cv_prob) && !is.null(cv_y)) {
                    r_cv <- pROC::roc(cv_y, cv_prob, percent = is_pct, quiet = TRUE)
                    active_cols <- c(active_cols, cols[2])
                    ltys <- c(ltys, 2)         # CV is dashed
                    auc_cv_val <- as.numeric(pROC::auc(r_cv))
                    auc_cv_str <- if (is_pct) paste0(round(auc_cv_val, 1), "%") else round(auc_cv_val, 3)
                    lbl <- if (partition == "kfold") .("K-Fold CV (AUC = {auc})") else .("Repeated Stratified CV (AUC = {auc})")
                    leg_labels <- c(leg_labels, jmvcore::format(lbl, auc = auc_cv_str))

                    pROC::plot.roc(r_cv, col = cols[2],
                        percent = is_pct,
                        lwd = 3, lty = 2,
                        legacy.axes = legacy_axes,
                        print.thres = show_roc_cut,
                        print.thres.col = cols[2],
                        print.thres.pch = 19, print.thres.cex = 1.3,
                        print.thres.best.method = "youden",
                        print.thres.pattern = thres_pattern,
                        add = TRUE
                    )
                }

                # Draw legend
                legend("bottomright",
                    cex = 1.1, lwd = 3, col = active_cols,
                    lty = ltys,
                    bg = tinfo$bg, box.col = tinfo$fg, text.col = tinfo$fg, box.lwd = 1,
                    legend = leg_labels
                )

                print(p)
                return(TRUE)
            }, error = function(e) {
                return(FALSE)
            })
            return(result)
        }
    )
)
