
# This file is a generated template, your changes will not be overwritten

mSRVClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mSRVClass",
    inherit = mSRVBase,
    private = list(

      .last_cox_rcs_summaries = list(),
      .last_fg_rcs_summaries = list(),

      .getSrvOpt = function(name, default = NULL) {
          if (!is.null(self$options) && name %in% names(self$options)) {
              val <- self$options[[name]]
              if (!is.null(val)) return(val)
          }
          default
      },

      .init = function() {
          # Add concise comments to tables
          kmTable <- self$results$kmSection$kmSummaryTable
          kmTable$setNote('km_note', .('Median survival is the time at which survival probability drops to 50%. CI indicates 95% confidence limits.'))

          lrTable <- self$results$logRankTable
          lrTable$setNote('lr_note', .('Compares survival distributions between groups. Significant p-value (p < 0.05) indicates difference in survival.'))

          fitTable <- self$results$coxSection$coxFitTable
          fitTable$setNote('fit_note', .('Global tests assess whether predictors collectively improve model fit (p < 0.05 indicates significant improvement).'))

          coefTable <- self$results$coxSection$coxCoefTable
          coefTable$setNote('coef_note', .('HR > 1 indicates increased risk of event, HR < 1 indicates lower risk (protective effect).'))

          assumpTable <- self$results$coxSection$coxAssumpTable
          assumpTable$setNote('assump_note', .('Tests proportional hazards assumption. Significant p-value (p < 0.05) indicates non-proportional hazards over time.'))

          adjSummaryTable <- self$results$adjSection$adjSummaryTable
          adjSummaryTable$setNote('adj_note', .('Direct adjustment (G-computation) averages predicted survival over sample covariates. RMST is restricted mean survival time up to \u03c4.'))
          adjRiskTable <- private$.getOptionalChild(self$results$adjSection, "adjRiskTable")
          if (!is.null(adjRiskTable)) {
              adjRiskTable$setNote('adj_risk_note', .('Observed (unweighted) event-free numbers at risk and cumulative events by actual exposure group; adjusted curves reflect covariate-standardized predictions across the analytic sample.'))
          }

          cifSummaryTable <- self$results$compRisksSection$cifSummaryTable
          cifSummaryTable$setNote('cif_note', .('Cumulative incidence function (Aalen-Johansen) estimates event probability accounting for competing risks.'))

          grayTestTable <- self$results$compRisksSection$grayTestTable
          grayTestTable$setNote('gray_note', .("Compares cumulative incidence functions between groups in the presence of competing risks."))

          fineGrayTable <- self$results$compRisksSection$fineGrayTable
          fineGrayTable$setNote('fg_note', .('Subdistribution hazard ratio (sHR) models covariate effects directly on cumulative incidence with robust SE.'))
          fgRiskTable <- private$.getOptionalChild(self$results$compRisksSection, "fgRiskTable")
          if (!is.null(fgRiskTable)) {
              fgRiskTable$setNote('fg_risk_note', .('Observed event-free numbers at risk and cumulative events on the Fine-Gray analytic sample (subjects experiencing a competing event leave the observable event-free risk set, whereas subdistribution modeling retains IPCW-weighted competing-event subjects).'))
          }

          rocTable <- self$results$rocSection$rocTable
          rocTable$setNote('roc_note', .('Evaluates marker discriminative accuracy (AUC) at time t. Cut-off is determined by the Youden index. Subjects censored before time t are excluded without IPCW weighting.'))

          timeDepTable <- self$results$coxSection$timeDepTable
          timeDepTable$setNote('timedep_note', .('Models time-varying effects via time interactions. Significant p-value indicates hazard ratio changes over time.'))

          if (self$options$showCox && self$options$coxAssump && self$options$showSchoenfeldPlot) {
              schoenfeldPlots <- self$results$coxSection$schoenfeldPlots
              group_var <- self$options$group
              rcs_vars <- private$.getSrvOpt("rcsVars", character(0))
              if (is.null(rcs_vars)) rcs_vars <- character(0)
              covs <- setdiff(as.character(self$options$covariates), as.character(rcs_vars))
              plot_keys <- character()
              if (!is.null(group_var) && nzchar(group_var)) {
                  plot_keys <- c(plot_keys, "..group")
              }
              if (!is.null(covs) && length(covs) > 0) {
                  for (i in seq_along(covs)) {
                      plot_keys <- c(plot_keys, paste0("..cov_", i, "_"))
                  }
              }
              existing_keys <- unlist(schoenfeldPlots$itemKeys, use.names = FALSE)
              for (pk in plot_keys) {
                  if (!pk %in% existing_keys) {
                      item <- schoenfeldPlots$addItem(key = pk)
                      clean_pk <- pk
                      if (pk == "..group") {
                          clean_pk <- group_var
                      } else if (grepl("^\\.\\.cov_([0-9]+)_", pk)) {
                          m_idx <- as.integer(gsub("^\\.\\.cov_([0-9]+)_", "\\1", pk))
                          clean_pk <- if (m_idx >= 1 && m_idx <= length(covs)) covs[m_idx] else paste0("cov_", m_idx)
                      }
                      item$setTitle(jmvcore::format(.("Schoenfeld residuals \u2013 {var}"), var = clean_pk))
                  }
              }
          }
      },

      .run = function() {
          private$.last_cox_rcs_summaries <- list()
          private$.last_fg_rcs_summaries <- list()
          if (is.null(self$options$elapsed) || is.null(self$options$status)) {
              return()
          }

          dat <- data.frame(self$data, check.names=FALSE)
          private$.errorCheck(dat)

          srv <- private$.prepareSrvData(dat)
          km_ctx <- private$.buildKmContext(srv$dat, srv)
          private$.runKmSection(km_ctx, srv)
          private$.runLogRankSection(km_ctx$dat_km, srv)
          dat <- km_ctx$dat
          time_var <- srv$time_var
          tstart_var <- srv$tstart_var
          status_var <- srv$status_var
          subject_id_var <- srv$subject_id_var
          group_var <- srv$group_var
          covs <- srv$covs
          has_tstart <- srv$has_tstart
          has_cluster <- srv$has_cluster

          private$.runCoxSection(dat, srv)

          private$.runAdjustedSurvivalSection(dat, srv)
          private$.runTimeDepRocSection(dat, srv)

          if (self$options$showCompRisks) {
              private$.runCompetingRisks(dat, srv$time_var, srv$tstart_var, srv$status_var, srv$subject_id_var, srv$group_var, srv$covs, srv$has_tstart, srv$has_cluster, rcs_vars = srv$rcs_vars, rcs_k = srv$rcs_k)
          } else {
              private$.clearCompRisksResults()
          }
      },

      .prepareSrvData = function(dat) {
          time_var <- self$options$elapsed
          tstart_var <- self$options$tstart
          status_var <- self$options$status
          subject_id_var <- self$options$subjectId
          group_var <- self$options$group
          raw_covs <- self$options$covariates
          rcs_vars <- private$.getSrvOpt("rcsVars", character(0))
          if (is.null(rcs_vars)) rcs_vars <- character(0)
          rcs_vars <- unique(as.character(rcs_vars))
          rcs_k <- .rcsParseKnotCount(private$.getSrvOpt("rcsKnots", "k4"), default = 4L)
          covs <- unique(c(as.character(raw_covs), rcs_vars))

          has_tstart <- !is.null(tstart_var) && tstart_var != "" && tstart_var %in% names(dat)
          has_cluster <- !is.null(subject_id_var) && subject_id_var != "" && subject_id_var %in% names(dat)

          status_col <- dat[[status_var]]
          if (is.character(status_col)) {
              status_col <- as.factor(status_col)
          }

          event_level <- self$options$statusEvent
          if (is.factor(status_col)) {
              if (is.null(event_level) || event_level == "") {
                  levels_status <- levels(status_col)
                  event_level <- if (length(levels_status) >= 2) levels_status[2] else levels_status[1]
              }
              event_indicator <- as.numeric(status_col == event_level)
          } else if (!is.null(event_level) && event_level != "") {
              event_indicator <- as.numeric(as.character(status_col) == event_level)
          } else {
              # For numeric status without explicit event level: treat 2nd value in binary 0/1 or 1/2 as event
              vals <- unique(stats::na.omit(status_col))
              event_val <- if (length(vals) == 2) max(vals) else 1
              event_indicator <- as.numeric(status_col == event_val)
          }

          dat$..time <- as.numeric(dat[[time_var]])
          dat$..event <- event_indicator
          if (has_tstart) dat$..tstart <- as.numeric(dat[[tstart_var]])
          if (has_cluster) dat$..cluster <- as.factor(dat[[subject_id_var]])

          list(
              dat = dat,
              time_var = time_var,
              tstart_var = tstart_var,
              status_var = status_var,
              subject_id_var = subject_id_var,
              group_var = group_var,
              covs = covs,
              raw_covs = raw_covs,
              rcs_vars = rcs_vars,
              rcs_k = rcs_k,
              has_tstart = has_tstart,
              has_cluster = has_cluster
          )
      },

      .buildKmContext = function(dat, srv) {
          surv_km_str <- if (srv$has_tstart) "survival::Surv(..tstart, ..time, ..event)" else "survival::Surv(..time, ..event)"
          km_filter <- !is.na(dat$..time) & !is.na(dat$..event)
          if (srv$has_tstart) km_filter <- km_filter & !is.na(dat$..tstart)

          if (!is.null(srv$group_var)) {
              dat$..group <- as.factor(dat[[srv$group_var]])
              dat_km <- dat[km_filter & !is.na(dat$..group), ]
              formula_km <- stats::as.formula(paste(surv_km_str, "~ ..group"))
          } else {
              dat_km <- dat[km_filter, ]
              formula_km <- stats::as.formula(paste(surv_km_str, "~ 1"))
          }
          list(dat = dat, dat_km = dat_km, formula_km = formula_km)
      },

      .clearKmResults = function() {
          self$results$kmSection$kmSummaryTable$deleteRows()
          self$results$kmSection$kmRiskTable$deleteRows()
          self$results$kmSection$kmPlot$setState(NULL)
      },

      .populateKmSummary = function(km_fit, group_var, has_tstart) {
          kmTable <- self$results$kmSection$kmSummaryTable
          kmTable$deleteRows()
          sum_km <- summary(km_fit)$table

          get_val <- function(vec, names_to_try) {
              for (name in names_to_try) {
                  if (name %in% names(vec)) return(as.numeric(vec[name]))
              }
              NA_real_
          }
          add_km_row <- function(row_key, group_label, vec) {
              kmTable$addRow(rowKey = row_key, values = list(
                  group  = group_label,
                  n      = as.integer(get_val(vec, c("records", "n"))),
                  events = as.integer(get_val(vec, c("events"))),
                  median = get_val(vec, c("median")),
                  lower  = get_val(vec, c("0.95LCL", "lower")),
                  upper  = get_val(vec, c("0.95UCL", "upper"))
              ))
          }

          if (!is.null(group_var)) {
              if (is.matrix(sum_km)) {
                  for (i in seq_len(nrow(sum_km))) {
                      row_name <- rownames(sum_km)[i]
                      add_km_row(row_name, gsub("^\\.\\.group=", "", row_name), sum_km[i, ])
                  }
              } else {
                  add_km_row("All", "All", sum_km)
              }
          } else {
              add_km_row("All", jmvcore::.("All"), sum_km)
          }

          if (has_tstart) {
              kmTable$setNote('cp_note', .('<b>Counting process / Delayed entry</b>: Kaplan-Meier curves estimated with left truncation Surv(tstart, time, event).'))
          } else {
              kmTable$setNote('cp_note', NULL)
          }
      },

      .getRiskTimePoints = function(max_obs_time) {
          max_time <- max_obs_time
          limit_time <- self$options$kmMaxTime
          if (!is.null(limit_time) && length(limit_time) > 0) {
              limit_val <- suppressWarnings(as.numeric(limit_time))
              if (!is.na(limit_val) && limit_val > 0) {
                  max_time <- limit_val
              }
          }
          if (!is.finite(max_time) || max_time < 0) max_time <- 0
          time_points <- pretty(c(0, max_time))
          time_points <- time_points[time_points >= 0 & time_points <= max_time]
          if (length(time_points) == 0) time_points <- c(0)
          unique(time_points)
      },

      .computeRiskTableRows = function(dat_sub, time_points, group_col = NULL, has_tstart = FALSE, has_cluster = FALSE, comp_mode = FALSE, event_val = NULL, comp_vals = character(0)) {
          empty_df <- data.frame(
              group = character(0), time = numeric(0),
              nAtRisk = integer(0), nEvent = integer(0), nCompEvent = integer(0),
              stringsAsFactors = FALSE
          )
          if (is.null(dat_sub) || nrow(dat_sub) == 0 || length(time_points) == 0) {
              return(empty_df)
          }

          dat_tmp <- data.frame(..time = as.numeric(dat_sub$..time), stringsAsFactors = FALSE)
          if (has_tstart) dat_tmp$..tstart <- as.numeric(dat_sub$..tstart)
          use_cluster <- isTRUE(has_cluster) && ("..cluster" %in% names(dat_sub)) && !anyNA(dat_sub$..cluster)
          if (use_cluster) dat_tmp$..cluster <- as.factor(dat_sub$..cluster)
          has_group <- !is.null(group_col)
          if (has_group) dat_tmp$..risk_grp <- as.factor(group_col)

          dat_tmp$..risk_ev <- if (comp_mode) dat_sub$..comp_event else dat_sub$..event
          lhs <- if (has_tstart) "survival::Surv(..tstart, ..time, ..risk_ev)" else "survival::Surv(..time, ..risk_ev)"
          rhs <- if (has_group) "~ ..risk_grp" else "~ 1"
          form <- stats::as.formula(paste(lhs, rhs))

          sf <- if (use_cluster) {
              try(survival::survfit(form, data = dat_tmp, id = ..cluster), silent = TRUE)
          } else {
              try(survival::survfit(form, data = dat_tmp), silent = TRUE)
          }
          if (inherits(sf, "try-error")) return(empty_df)

          sm <- try(summary(sf, times = time_points, extend = TRUE), silent = TRUE)
          if (inherits(sm, "try-error") || length(sm$time) == 0) return(empty_df)

          grp_vec <- if (has_group && !is.null(sm$strata)) {
              gsub("^\\.\\.risk_grp=", "", as.character(sm$strata))
          } else if (has_group) {
              rep(as.character(levels(dat_tmp$..risk_grp)[1]), length(sm$time))
          } else {
              rep("All", length(sm$time))
          }

          if (comp_mode) {
              nr_mat <- if (is.matrix(sm$n.risk)) sm$n.risk else matrix(sm$n.risk, nrow = length(sm$time))
              ne_mat <- if (is.matrix(sm$n.event)) sm$n.event else matrix(sm$n.event, nrow = length(sm$time))
              states <- sm$states
              if (is.null(colnames(nr_mat)) && !is.null(states)) colnames(nr_mat) <- states
              if (is.null(colnames(ne_mat)) && !is.null(states)) colnames(ne_mat) <- states
              s0_col <- if ("(s0)" %in% colnames(nr_mat)) "(s0)" else 1L
              risk_vec <- as.integer(nr_mat[, s0_col])

              ev_target_raw <- if (!is.null(event_val) && as.character(event_val) %in% colnames(ne_mat)) {
                  as.numeric(ne_mat[, as.character(event_val)])
              } else {
                  numeric(length(sm$time))
              }
              comp_present <- intersect(as.character(comp_vals), colnames(ne_mat))
              ev_comp_raw <- if (length(comp_present) > 0) {
                  rowSums(ne_mat[, comp_present, drop = FALSE])
              } else {
                  numeric(length(sm$time))
              }
          } else {
              risk_vec <- as.integer(sm$n.risk)
              ev_target_raw <- as.numeric(sm$n.event)
              ev_comp_raw <- rep(NA_real_, length(sm$time))
          }

          cum_target <- numeric(length(sm$time))
          cum_comp <- if (comp_mode) integer(length(sm$time)) else rep(NA_integer_, length(sm$time))
          if (has_group && !is.null(sm$strata)) {
              for (st in unique(grp_vec)) {
                  idx <- which(grp_vec == st)
                  cum_target[idx] <- cumsum(ev_target_raw[idx])
                  if (comp_mode) cum_comp[idx] <- as.integer(cumsum(ev_comp_raw[idx]))
              }
          } else {
              cum_target <- cumsum(ev_target_raw)
              if (comp_mode) cum_comp <- as.integer(cumsum(ev_comp_raw))
          }

          data.frame(
              group = grp_vec,
              time = as.numeric(sm$time),
              nAtRisk = risk_vec,
              nEvent = as.integer(cum_target),
              nCompEvent = cum_comp,
              stringsAsFactors = FALSE
          )
      },

      .fillRiskTable = function(tbl, rows_df, comp_mode = FALSE, event_col_title = NULL) {
          if (is.null(tbl)) return()
          tbl$deleteRows()
          if (!is.null(event_col_title) && "nEvent" %in% names(tbl$columns)) {
              tbl$getColumn("nEvent")$setTitle(event_col_title)
          }
          if ("nCompEvent" %in% names(tbl$columns)) {
              if (identical(tbl$name, "adjRiskTable")) {
                  tbl$getColumn("nCompEvent")$setVisible(
                      if (!isTRUE(comp_mode) && private$.isAdjCompRisksRequested()) FALSE else private$.adjCompVisExpr(FALSE)
                  )
              } else {
                  tbl$getColumn("nCompEvent")$setVisible(isTRUE(comp_mode))
              }
          }
          if (is.null(rows_df) || nrow(rows_df) == 0) return()

          has_comp_col <- "nCompEvent" %in% names(tbl$columns)
          for (i in seq_len(nrow(rows_df))) {
              vals <- list(
                  group   = as.character(rows_df$group[i]),
                  time    = as.numeric(rows_df$time[i]),
                  nAtRisk = as.integer(rows_df$nAtRisk[i]),
                  nEvent  = as.integer(rows_df$nEvent[i])
              )
              if (has_comp_col) {
                  vals$nCompEvent <- if (comp_mode) as.integer(rows_df$nCompEvent[i]) else NA_integer_
              }
              tbl$addRow(rowKey = as.character(i), values = vals)
          }
      },

      .populateKmRiskTable = function(km_fit, dat_km, group_var) {
          kmRiskTable <- self$results$kmSection$kmRiskTable
          kmRiskTable$deleteRows()
          if (!self$options$kmTable) return()

          max_time <- max(dat_km$..time, na.rm = TRUE)
          time_points <- private$.getRiskTimePoints(max_time)
          group_col <- if (!is.null(group_var) && "..group" %in% names(dat_km)) dat_km$..group else NULL
          has_tstart <- "..tstart" %in% names(dat_km)

          rows_df <- private$.computeRiskTableRows(
              dat_sub = dat_km,
              time_points = time_points,
              group_col = group_col,
              has_tstart = has_tstart,
              has_cluster = FALSE,
              comp_mode = FALSE
          )
          private$.fillRiskTable(kmRiskTable, rows_df, comp_mode = FALSE)
      },

      .buildKmPlotState = function(km_fit, group_var, time_var) {
          if (!self$options$kmPlot) {
              self$results$kmSection$kmPlot$setState(NULL)
              return()
          }
          strata_names <- if (!is.null(km_fit$strata)) {
              rep(names(km_fit$strata), km_fit$strata)
          } else {
              rep("All", length(km_fit$time))
          }
          strata_clean <- sub("^\\.\\.group=", "", strata_names)
          df_km <- data.frame(
              time = km_fit$time,
              surv = km_fit$surv,
              cumhaz = if (!is.null(km_fit$cumhaz)) km_fit$cumhaz else -log(pmax(km_fit$surv, 1e-10)),
              lower = km_fit$lower,
              upper = km_fit$upper,
              n.censor = km_fit$n.censor,
              strata = strata_clean,
              stringsAsFactors = FALSE
          )
          u_strata <- unique(df_km$strata)
          t0_list <- lapply(u_strata, function(st) {
              data.frame(time = 0, surv = 1, cumhaz = 0, lower = 1, upper = 1, n.censor = 0, strata = st, stringsAsFactors = FALSE)
          })
          df_km <- rbind(do.call(rbind, t0_list), df_km)
          df_km <- df_km[order(df_km$strata, df_km$time), ]
          df_km$strata <- factor(df_km$strata, levels = u_strata)

          self$results$kmSection$kmPlot$setState(list(
              df = df_km,
              group_var = group_var,
              time_var = time_var
          ))
      },

      .runKmSection = function(km_ctx, srv) {
          dat_km <- km_ctx$dat_km
          if (!self$options$showKm || nrow(dat_km) == 0) {
              private$.clearKmResults()
              return()
          }
          km_fit <- try(survival::survfit(km_ctx$formula_km, data = dat_km), silent = TRUE)
          if (inherits(km_fit, "try-error")) {
              private$.clearKmResults()
              self$results$insert(1, jmvcore::Notice$new(self$options, name="kmFitError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Kaplan-Meier estimation failed: {reason}"), reason = jmvcore::extractErrorMessage(km_fit))))
              return()
          }
          private$.populateKmSummary(km_fit, srv$group_var, srv$has_tstart)
          private$.populateKmRiskTable(km_fit, dat_km, srv$group_var)
          private$.buildKmPlotState(km_fit, srv$group_var, srv$time_var)
      },

      .runLogRankSection = function(dat_km, srv) {
          logRankTable <- self$results$logRankTable
          if (!self$options$showLogRank || is.null(srv$group_var) || nrow(dat_km) == 0 || length(unique(dat_km$..group)) < 2) {
              logRankTable$deleteRows()
              return()
          }
          logRankTable$deleteRows()
          if (srv$has_tstart) {
              fit_lr <- try(survival::coxph(survival::Surv(..tstart, ..time, ..event) ~ ..group, data = dat_km), silent = TRUE)
              if (!inherits(fit_lr, "try-error")) {
                  s_lr <- summary(fit_lr)
                  logRankTable$addRow(rowKey="test", values=list(
                      chisq = as.numeric(s_lr$sctest["test"]),
                      df    = as.integer(s_lr$sctest["df"]),
                      p     = as.numeric(s_lr$sctest["pvalue"])
                  ))
                  logRankTable$setNote('cp_lr_note', .('Score (log-rank) test from Cox model is reported, as standard Mantel-Cox log-rank is not defined for counting process data.'))
              } else {
                  err_msg <- if (!is.null(attr(fit_lr, "condition"))) conditionMessage(attr(fit_lr, "condition")) else as.character(fit_lr)
                  self$results$insert(1, jmvcore::Notice$new(self$options,
                      name = "logRankWarn",
                      type = jmvcore::NoticeType$WARNING,
                      content = jmvcore::format(.("Log-rank test could not be computed: {err}"), err = trimws(err_msg))
                  ))
              }
              return()
          }

          sdiff <- try(survival::survdiff(survival::Surv(..time, ..event) ~ ..group, data = dat_km), silent = TRUE)
          if (!inherits(sdiff, "try-error")) {
              df <- length(sdiff$n) - 1
              chisq <- sdiff$chisq
              pval <- 1 - stats::pchisq(chisq, df)
              logRankTable$addRow(rowKey="test", values=list(
                  chisq = chisq,
                  df    = df,
                  p     = pval
              ))
              logRankTable$setNote('cp_lr_note', NULL)
          } else {
              err_msg <- if (!is.null(attr(sdiff, "condition"))) conditionMessage(attr(sdiff, "condition")) else as.character(sdiff)
              self$results$insert(1, jmvcore::Notice$new(self$options,
                  name = "logRankWarn",
                  type = jmvcore::NoticeType$WARNING,
                  content = jmvcore::format(.("Log-rank test could not be computed: {err}"), err = trimws(err_msg))
              ))
          }
      },

      .cleanModelVarName = function(raw_name, group_var, covs, rcs_spec = NULL) {
          if (raw_name == "GLOBAL") {
              return("GLOBAL")
          }
          clean_raw <- gsub("^`|`$", "", raw_name)
          if (!is.null(rcs_spec) && !is.null(rcs_spec$col_to_label) && clean_raw %in% names(rcs_spec$col_to_label)) {
              return(unname(rcs_spec$col_to_label[[clean_raw]]))
          }
          if (grepl("^\\.\\.group", raw_name)) {
              lvl <- gsub("^\\.\\.group_?", "", raw_name)
              return(if (nzchar(lvl)) paste0(group_var, " (", lvl, ")") else group_var)
          }
          if (grepl("^\\.\\.cov_([0-9]+)", raw_name)) {
              match_idx <- as.integer(gsub("^\\.\\.cov_([0-9]+).*", "\\1", raw_name))
              rem_suffix <- gsub(paste0("^\\.\\.cov_", match_idx, "_?"), "", raw_name)
              cov_name <- if (match_idx >= 1 && match_idx <= length(covs)) covs[match_idx] else paste0("cov_", match_idx)
              return(if (nzchar(rem_suffix)) paste0(cov_name, " (", rem_suffix, ")") else cov_name)
          }
          raw_name
      },

      .buildPredictorVars = function(df, group_var, covs, rcs_vars = character(0), rcs_k = 4L, knot_df = NULL) {
          terms <- c()
          if (!is.null(group_var)) {
              df$..group <- as.factor(df[[group_var]])
              terms <- c(terms, "..group")
          }

          knot_src <- if (!is.null(knot_df)) knot_df else df
          existing_knots <- NULL
          rcs_vars <- unique(as.character(rcs_vars))
          if (length(rcs_vars) > 0L && !is.null(knot_df)) {
              pre_spec <- .rcsBuildSpec(
                  dat = knot_src,
                  rcs_vars = rcs_vars,
                  n_knots = rcs_k,
                  translate_fn = function(txt) jmvcore::.(txt)
              )
              existing_knots <- lapply(pre_spec$items, function(it) it$knots)
          }

          rcs_spec <- .rcsBuildSpec(
              dat = df,
              rcs_vars = rcs_vars,
              n_knots = rcs_k,
              existing_knots_map = existing_knots,
              translate_fn = function(txt) jmvcore::.(txt)
          )
          active_rcs_vars <- names(rcs_spec$items)
          lin_covs <- unique(c(setdiff(as.character(covs), active_rcs_vars), rcs_spec$fallback_linear))

          if (length(lin_covs) > 0L) {
              for (i in seq_along(lin_covs)) {
                  col_val <- df[[lin_covs[i]]]
                  term_name <- paste0("..cov_", i, "_")
                  df[[term_name]] <- if (is.factor(col_val) || is.character(col_val)) as.factor(col_val) else as.numeric(col_val)
                  terms <- c(terms, term_name)
              }
          }

          if (length(active_rcs_vars) > 0L) {
              for (v in active_rcs_vars) {
                  it <- rcs_spec$items[[v]]
                  b_mat <- it$basis
                  for (j in seq_len(ncol(b_mat))) {
                      c_name <- it$col_names[j]
                      df[[c_name]] <- as.numeric(b_mat[, j])
                  }
                  terms <- c(terms, it$col_names)
              }
          }

          list(dat = df, terms = terms, lin_covs = lin_covs, rcs_spec = rcs_spec)
      },

      .clearCoxResults = function(include_timedep = FALSE) {
          self$results$coxSection$coxFitTable$deleteRows()
          self$results$coxSection$coxCoefTable$deleteRows()
          self$results$coxSection$coxCoefTable$setRefs(character(0))
          self$results$coxSection$coxCoefTable$setNote("rcs_coef_note", NULL)
          self$results$coxSection$coxCoefTable$setNote("rcs_forest_note", NULL)
          self$results$coxSection$coxForestPlot$setState(NULL)
          self$results$coxSection$coxAssumpTable$deleteRows()
          self$results$coxSection$schoenfeldPlots$clear()
          coxRcsTable <- private$.getOptionalChild(self$results$coxSection, "coxRcsTable")
          if (!is.null(coxRcsTable)) coxRcsTable$deleteRows()
          coxRcsPlots <- private$.getOptionalChild(self$results$coxSection, "coxRcsPlots")
          if (!is.null(coxRcsPlots)) coxRcsPlots$clear()
          if (include_timedep) {
              self$results$coxSection$timeDepTable$deleteRows()
          }
      },

      .fitCoxModel = function(formula_cox, dat_cox, has_cluster) {
          if (isTRUE(self$options$coxFirth)) {
              if (!requireNamespace("coxphf", quietly = TRUE)) {
                  return(try(stop(jmvcore::.("The 'coxphf' package is required for Firth's penalized likelihood Cox regression. Please install it with install.packages('coxphf').")), silent = TRUE))
              }
              warn_coxfirth <- character(0)
              cox_fit <- try(withCallingHandlers(
                  coxphf::coxphf(as.formula(formula_cox), data = dat_cox, pl = TRUE),
                  warning = function(w) {
                      warn_coxfirth <<- c(warn_coxfirth, conditionMessage(w))
                      invokeRestart("muffleWarning")
                  }
              ), silent = TRUE)
              if (!inherits(cox_fit, "try-error") && (length(warn_coxfirth) > 0 || any(is.na(cox_fit$ci.lower)) || any(is.na(cox_fit$prob)))) {
                  wmsg <- if (length(warn_coxfirth) > 0) paste(unique(warn_coxfirth), collapse = "; ") else jmvcore::.("Profile likelihood confidence limits or p-values could not be evaluated.")
                  self$results$insert(1, jmvcore::Notice$new(
                      self$options,
                      name = "coxFirthConvNotice",
                      type = jmvcore::NoticeType$WARNING,
                      content = jmvcore::format(jmvcore::.("Firth's Cox regression warning: {msg}"), msg = wmsg)
                  ))
              }
              return(cox_fit)
          }
          cluster_arg <- if (has_cluster) dat_cox$..cluster else NULL
          try(survival::coxph(as.formula(formula_cox), data = dat_cox, cluster = cluster_arg, x = TRUE), silent = TRUE)
      },

      .populateCoxFirth = function(cox_fit, srv, pred_info = NULL) {
          fitTable <- self$results$coxSection$coxFitTable
          coefTable <- self$results$coxSection$coxCoefTable
          coef_df_rows <- list()
          lin_covs <- if (!is.null(pred_info)) pred_info$lin_covs else srv$covs
          rcs_spec <- if (!is.null(pred_info)) pred_info$rcs_spec else NULL
          rcs_all_cols <- if (!is.null(rcs_spec)) rcs_spec$all_cols else character(0)

          stat_lr <- 2 * (cox_fit$loglik[2] - cox_fit$loglik[1])
          df_lr <- as.integer(cox_fit$df)
          fitTable$addRow(rowKey="lr", values=list(
              test = jmvcore::.("Likelihood Ratio Test"),
              stat = as.numeric(stat_lr),
              df   = df_lr,
              p    = as.numeric(1 - stats::pchisq(stat_lr, df_lr))
          ))

          stat_wald <- try(as.numeric(t(cox_fit$coefficients) %*% solve(cox_fit$var) %*% cox_fit$coefficients), silent = TRUE)
          if (!inherits(stat_wald, "try-error") && !is.na(stat_wald)) {
              fitTable$addRow(rowKey="wald", values=list(
                  test = jmvcore::.("Wald Test"),
                  stat = as.numeric(stat_wald),
                  df   = df_lr,
                  p    = as.numeric(1 - stats::pchisq(stat_wald, df_lr))
              ))
          }
          fitTable$setNote("firth_fit_note", jmvcore::.("<b>Firth's penalized likelihood</b>: Likelihood Ratio and Wald tests assess the overall significance of the model (joint effect of all predictors) using penalized likelihood."))

          coef_names <- names(cox_fit$coefficients)
          se_vec <- sqrt(diag(cox_fit$var))
          for (i in seq_along(coef_names)) {
              raw_name <- coef_names[i]
              clean_name <- private$.cleanModelVarName(raw_name, srv$group_var, lin_covs, rcs_spec = rcs_spec)
              coef_val <- as.numeric(cox_fit$coefficients[i])
              se_val <- as.numeric(se_vec[i])
              p_val <- as.numeric(cox_fit$prob[i])
              z_val <- if (!is.na(p_val) && p_val > 0 && p_val <= 1) {
                  sign(coef_val) * sqrt(stats::qchisq(p_val, df = 1, lower.tail = FALSE))
              } else if (!is.na(se_val) && se_val > 0) {
                  coef_val / se_val
              } else {
                  NA_real_
              }

              coefTable$addRow(rowKey=raw_name, values=list(
                  var     = clean_name,
                  coef    = coef_val,
                  se      = se_val,
                  z       = z_val,
                  p       = p_val,
                  hr      = as.numeric(exp(coef_val)),
                  hrLower = as.numeric(cox_fit$ci.lower[i]),
                  hrUpper = as.numeric(cox_fit$ci.upper[i])
              ))
              if (!(gsub("^`|`$", "", raw_name) %in% rcs_all_cols)) {
                  coef_df_rows[[length(coef_df_rows) + 1L]] <- data.frame(
                      var = clean_name, coef = coef_val, hr = as.numeric(exp(coef_val)),
                      lower = as.numeric(cox_fit$ci.lower[i]), upper = as.numeric(cox_fit$ci.upper[i]),
                      stringsAsFactors = FALSE
                  )
              }
          }

          refs_c <- c("firth1993", "coxphf")
          if (length(rcs_all_cols) > 0L) refs_c <- c(refs_c, "harrell2015")
          coefTable$setRefs(unique(refs_c))
          coefTable$setNote("firth_note", jmvcore::.("<b>Firth's penalized likelihood</b> (Firth, 1993) reduces small-sample bias and addresses monotone likelihood (separation) in Cox regression. Parameters are estimated by penalized maximum likelihood; hazard ratio confidence intervals, p-values, and signed z-statistics (sign(coef) * sqrt(chisq)) are based on profile penalized likelihood ratio tests."))
          coefTable$setNote("cluster_note", if (srv$has_cluster) jmvcore::.("Clustering is not supported with Firth's penalized Cox regression; cluster adjustment was omitted.") else NULL)
          coefTable$setNote("cp_note", if (srv$has_tstart) jmvcore::.("Counting process formulation with left-truncation (tstart, elapsed).") else NULL)
          coefTable$setNote("rcs_coef_note", if (length(rcs_all_cols) > 0L) jmvcore::.("Restricted cubic spline basis coefficients represent truncated cubic power transformations (Harrell, 2015). Evaluate overall significance, non-linearity, and hazard ratios via the Restricted Cubic Splines table and Dose-Response Curve(s).") else NULL)
          coefTable$setNote("rcs_forest_note", if (isTRUE(self$options$coxForest) && length(rcs_all_cols) > 0L) jmvcore::.("Restricted cubic spline basis terms are excluded from the Forest Plot; refer to the Dose-Response Curve(s) for spline hazard ratios.") else NULL)
          coef_df_rows
      },

      .populateCoxStandard = function(cox_fit, srv, pred_info = NULL) {
          fitTable <- self$results$coxSection$coxFitTable
          coefTable <- self$results$coxSection$coxCoefTable
          lin_covs <- if (!is.null(pred_info)) pred_info$lin_covs else srv$covs
          rcs_spec <- if (!is.null(pred_info)) pred_info$rcs_spec else NULL
          rcs_all_cols <- if (!is.null(rcs_spec)) rcs_spec$all_cols else character(0)
          coefTable$setRefs(if (length(rcs_all_cols) > 0L) c("harrell2015") else character(0))
          fitTable$setNote("firth_fit_note", NULL)
          coefTable$setNote("firth_note", NULL)

          sum_cox <- summary(cox_fit)
          fit_tests <- list(
              lr    = list(entry = sum_cox$logtest,  label = jmvcore::.("Likelihood Ratio Test")),
              wald  = list(entry = sum_cox$waldtest, label = jmvcore::.("Wald Test")),
              score = list(entry = sum_cox$sctest,   label = jmvcore::.("Score (Log-rank) Test"))
          )
          for (rk in names(fit_tests)) {
              ft <- fit_tests[[rk]]$entry
              if (!is.null(ft)) {
                  fitTable$addRow(rowKey = rk, values = list(
                      test = fit_tests[[rk]]$label,
                      stat = as.numeric(ft["test"]),
                      df   = as.integer(ft["df"]),
                      p    = as.numeric(ft["pvalue"])
                  ))
              }
          }

          coefs <- sum_cox$coefficients
          conf_int <- sum_cox$conf.int
          coef_df_rows <- list()
          if (!is.null(coefs)) {
              row_names <- rownames(coefs)
              se_col <- if ("robust se" %in% colnames(coefs)) "robust se" else "se(coef)"
              for (i in seq_along(row_names)) {
                  raw_name <- row_names[i]
                  clean_name <- private$.cleanModelVarName(raw_name, srv$group_var, lin_covs, rcs_spec = rcs_spec)
                  coefTable$addRow(rowKey=raw_name, values=list(
                      var     = clean_name,
                      coef    = as.numeric(coefs[i, "coef"]),
                      se      = as.numeric(coefs[i, se_col]),
                      z       = as.numeric(coefs[i, "z"]),
                      p       = as.numeric(coefs[i, "Pr(>|z|)"]),
                      hr      = as.numeric(conf_int[i, "exp(coef)"]),
                      hrLower = as.numeric(conf_int[i, "lower .95"]),
                      hrUpper = as.numeric(conf_int[i, "upper .95"])
                  ))
                  if (!(gsub("^`|`$", "", raw_name) %in% rcs_all_cols)) {
                      coef_df_rows[[length(coef_df_rows) + 1L]] <- data.frame(
                          var = clean_name, coef = as.numeric(coefs[i, "coef"]),
                          hr = as.numeric(conf_int[i, "exp(coef)"]),
                          lower = as.numeric(conf_int[i, "lower .95"]),
                          upper = as.numeric(conf_int[i, "upper .95"]),
                          stringsAsFactors = FALSE
                      )
                  }
              }
              coefTable$setNote("cluster_note", if (srv$has_cluster) jmvcore::format(.("Standard errors and confidence intervals are adjusted for clustering by {var} (Huber-White robust sandwich estimator)."), var = srv$subject_id_var) else NULL)
              coefTable$setNote("cp_note", if (srv$has_tstart) jmvcore::.("Counting process formulation with left-truncation (tstart, elapsed).") else NULL)
              coefTable$setNote("rcs_coef_note", if (length(rcs_all_cols) > 0L) jmvcore::.("Restricted cubic spline basis coefficients represent truncated cubic power transformations (Harrell, 2015). Evaluate overall significance, non-linearity, and hazard ratios via the Restricted Cubic Splines table and Dose-Response Curve(s).") else NULL)
              coefTable$setNote("rcs_forest_note", if (isTRUE(self$options$coxForest) && length(rcs_all_cols) > 0L) jmvcore::.("Restricted cubic spline basis terms are excluded from the Forest Plot; refer to the Dose-Response Curve(s) for spline hazard ratios.") else NULL)
          }
          coef_df_rows
      },

      .computeSchoenfeldSpline = function(zph, pv, clean_pv) {
          var_idx <- which(rownames(zph$table) == pv)
          if (length(var_idx) == 0 || is.na(var_idx) || var_idx < 1 || var_idx > nrow(zph$table)) {
              return(NULL)
          }
          xx <- zph$x
          yy <- zph$y
          y <- if (is.matrix(yy)) yy[, var_idx] else yy
          keep <- !is.na(y)

          nsmo <- 40
          df_sp <- 4
          pred_x <- seq(from = min(xx), to = max(xx), length.out = nsmo)
          lmat <- try(splines::ns(c(pred_x, xx), df = df_sp, intercept = TRUE), silent = TRUE)
          if (inherits(lmat, "try-error") || sum(keep) < df_sp) return(NULL)

          pmat <- lmat[1:nsmo, , drop = FALSE]
          xmat <- lmat[-(1:nsmo), , drop = FALSE]
          qmat <- qr(xmat[keep, , drop = FALSE])
          if (qmat$rank < df_sp) return(NULL)

          yhat <- as.numeric(pmat %*% qr.coef(qmat, y[keep]))
          bk <- backsolve(qmat$qr[1:df_sp, 1:df_sp], diag(df_sp))
          xtx <- bk %*% t(bk)
          seval <- as.numeric(((pmat %*% xtx) * pmat) %*% rep(1, df_sp))
          var_val <- if (is.matrix(zph$var)) zph$var[var_idx, var_idx] else zph$var[var_idx]
          se_band <- 2 * sqrt(var_val * seval)

          tt <- if (!is.null(zph$time)) zph$time else xx
          if (is.null(zph$transform) || zph$transform == "identity") {
              pred_time <- pred_x
              pts_time <- xx
          } else if (zph$transform == "log") {
              pred_time <- exp(pred_x)
              pts_time <- exp(xx)
          } else {
              ord <- order(xx)
              xx_ord <- xx[ord]
              tt_ord <- tt[ord]
              nodup <- !duplicated(xx_ord)
              pred_time <- stats::approx(xx_ord[nodup], tt_ord[nodup], xout = pred_x, rule = 2)$y
              pts_time <- tt
          }

          list(
              pts = data.frame(time = pts_time[keep], resid = as.numeric(y[keep])),
              smooth = data.frame(time = pred_time, yhat = yhat, yup = as.numeric(yhat + se_band), ylow = as.numeric(yhat - se_band)),
              var_name = clean_pv
          )
      },

      .populateCoxPhAssumption = function(cox_fit, srv, pred_info = NULL) {
          assumpTable <- self$results$coxSection$coxAssumpTable
          schoenfeldPlots <- self$results$coxSection$schoenfeldPlots
          lin_covs <- if (!is.null(pred_info)) pred_info$lin_covs else srv$covs
          rcs_spec <- if (!is.null(pred_info)) pred_info$rcs_spec else NULL
          if (!self$options$coxAssump) {
              assumpTable$deleteRows()
              assumpTable$setNote("firth_assump_note", NULL)
              schoenfeldPlots$clear()
              return()
          }
          if (inherits(cox_fit, "coxphf")) {
              assumpTable$deleteRows()
              assumpTable$setNote("firth_assump_note", jmvcore::.("Proportional hazards assumption test via Schoenfeld residuals is not available for Firth's penalized Cox regression models."))
              schoenfeldPlots$clear()
              return()
          }
          assumpTable$setNote("firth_assump_note", NULL)

          zph <- try(survival::cox.zph(cox_fit), silent = TRUE)
          if (inherits(zph, "try-error")) {
              err_msg <- conditionMessage(attr(zph, "condition"))
              self$results$insert(1, jmvcore::Notice$new(self$options, name="coxZphError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Proportional hazards test (cox.zph) could not be computed: {reason}"), reason = trimws(err_msg))))
              assumpTable$deleteRows()
              schoenfeldPlots$clear()
              return()
          }

          assumpTable$deleteRows()
          zph_table <- zph$table
          zph_rows <- rownames(zph_table)
          for (i in seq_along(zph_rows)) {
              row_name <- zph_rows[i]
              assumpTable$addRow(rowKey=row_name, values=list(
                  var   = private$.cleanModelVarName(row_name, srv$group_var, lin_covs, rcs_spec = rcs_spec),
                  chisq = as.numeric(zph_table[i, "chisq"]),
                  df    = as.integer(zph_table[i, "df"]),
                  p     = as.numeric(zph_table[i, "p"])
              ))
          }

          if (!self$options$showSchoenfeldPlot) {
              if (length(schoenfeldPlots$items) > 0) schoenfeldPlots$clear()
              return()
          }
          plot_vars <- zph_rows[zph_rows != "GLOBAL"]
          existing_keys <- unlist(schoenfeldPlots$itemKeys, use.names = FALSE)
          if (!identical(existing_keys, plot_vars)) {
              schoenfeldPlots$clear()
              for (pv in plot_vars) schoenfeldPlots$addItem(key = pv)
          }
          for (pv in plot_vars) {
              clean_pv <- private$.cleanModelVarName(pv, srv$group_var, lin_covs, rcs_spec = rcs_spec)
              item <- schoenfeldPlots$get(key = pv)
              item$setTitle(jmvcore::format(.("Schoenfeld residuals \u2013 {var}"), var = clean_pv))
              item$setState(private$.computeSchoenfeldSpline(zph, pv, clean_pv))
          }
      },

      .populateSrvRcsSection = function(rcs_table,
                                        rcs_plots,
                                        rcs_spec,
                                        rcs_vars,
                                        coef_vec,
                                        vcov_mat,
                                        ratio_label = "HR",
                                        model_label = "",
                                        subject_obs_map = NULL) {
          if (!is.null(rcs_table)) rcs_table$deleteRows()
          if (!is.null(rcs_plots)) rcs_plots$clear()

          if (is.null(rcs_spec) || length(rcs_spec$items) == 0L) {
              return(list())
          }

          ref_mode <- as.character(private$.getSrvOpt("rcsRef", "median"))
          n_req <- length(rcs_vars)
          ref_customs <- .rcsParseNumericList(private$.getSrvOpt("rcsRefValue", ""), n_req)
          x_range_mode <- as.character(private$.getSrvOpt("rcsXRange", "p25_975"))
          x_mins <- .rcsParseNumericList(private$.getSrvOpt("rcsXMin", ""), n_req)
          x_maxs <- .rcsParseNumericList(private$.getSrvOpt("rcsXMax", ""), n_req)
          y_limit <- isTRUE(private$.getSrvOpt("rcsYLimit", FALSE))
          y_min <- as.numeric(private$.getSrvOpt("rcsYMin", 0.2))
          y_max <- as.numeric(private$.getSrvOpt("rcsYMax", 5.0))
          log_y <- isTRUE(private$.getSrvOpt("rcsLogY", FALSE))
          show_rug <- isTRUE(private$.getSrvOpt("rcsShowRug", TRUE))
          show_plot <- isTRUE(private$.getSrvOpt("showRcsPlot", TRUE))

          summaries <- list()
          any_out_of_range <- FALSE
          plot_state_map <- list()

          for (v in names(rcs_spec$items)) {
              it <- rcs_spec$items[[v]]
              pos_idx <- match(v, rcs_vars)
              ref_c <- if (!is.na(pos_idx)) ref_customs[pos_idx] else NA_real_
              xmin_c <- if (!is.na(pos_idx)) x_mins[pos_idx] else NA_real_
              xmax_c <- if (!is.na(pos_idx)) x_maxs[pos_idx] else NA_real_
              x_obs_use <- if (!is.null(subject_obs_map) && !is.null(subject_obs_map[[v]])) {
                  subject_obs_map[[v]]
              } else {
                  it$x_obs
              }

              s <- .rcsComputeVariableSummary(
                  x_obs = x_obs_use,
                  knots = it$knots,
                  var_name = v,
                  col_names = it$col_names,
                  coef_vec = coef_vec,
                  vcov_mat = vcov_mat,
                  ref_mode = ref_mode,
                  ref_custom = ref_c,
                  x_range_mode = x_range_mode,
                  x_min_custom = xmin_c,
                  x_max_custom = xmax_c,
                  ratio_label = ratio_label,
                  model_label = model_label,
                  y_limit = y_limit,
                  y_min = y_min,
                  y_max = y_max,
                  log_y = log_y,
                  show_rug = show_rug
              )
              summaries[[v]] <- s
              if (isTRUE(s$ref_out_of_range)) any_out_of_range <- TRUE

              if (!is.null(rcs_table)) {
                  rcs_table$addRow(rowKey = v, values = list(
                      var = v,
                      knots = as.integer(it$k_eff),
                      knotPos = if (isTRUE(s$ok)) s$knot_pos_str else paste(vapply(it$knots, function(kv) sprintf("%.3g", kv), character(1)), collapse = ", "),
                      refVal = if (!is.null(s$x_ref)) as.numeric(s$x_ref) else NA_real_,
                      overallChi2 = if (!is.null(s$overall$stat)) as.numeric(s$overall$stat) else NA_real_,
                      overallDf = if (!is.null(s$overall$df)) as.integer(s$overall$df) else NA_integer_,
                      overallP = if (!is.null(s$overall$p)) as.numeric(s$overall$p) else NA_real_,
                      nlChi2 = if (!is.null(s$nonlinear$stat)) as.numeric(s$nonlinear$stat) else NA_real_,
                      nlDf = if (!is.null(s$nonlinear$df)) as.integer(s$nonlinear$df) else NA_integer_,
                      nlP = if (!is.null(s$nonlinear$p)) as.numeric(s$nonlinear$p) else NA_real_
                  ))
              }

              if (show_plot && isTRUE(s$ok) && !is.null(rcs_plots)) {
                  rcs_plots$addItem(key = v)
                  p_item <- rcs_plots$get(key = v)
                  p_item$setTitle(jmvcore::format(.("Dose-Response Curve \u2013 {var}"), var = v))
                  p_item$setState(s)
                  plot_state_map[[v]] <- s
              }
          }

          if (show_plot && !is.null(rcs_plots) && length(plot_state_map) > 0L) {
              rcs_plots$setState(plot_state_map)
          }

          if (!is.null(rcs_table)) {
              rcs_table$setRefs("harrell2015")
              rcs_table$setNote("wald_note", .("Overall association (df = k \u2212 1) and non-linearity (df = k \u2212 2) are tested via joint Wald \u03c7\u00b2 tests on the Harrell restricted cubic spline basis (Harrell, 2015)."))
              rcs_table$setNote("range_note", if (any_out_of_range) .("Custom reference value lies outside the observed predictor range; dose-response curve reflects spline extrapolation.") else NULL)
          }

          summaries
      },

      .runCoxSection = function(dat, srv) {
          if (!self$options$showCox) {
              private$.clearCoxResults(include_timedep = TRUE)
              return()
          }

          raw_needed <- c("..time", "..event")
          if (!is.null(srv$group_var)) raw_needed <- c(raw_needed, srv$group_var)
          if (length(srv$covs) > 0L) raw_needed <- c(raw_needed, srv$covs)
          if (srv$has_tstart) raw_needed <- c(raw_needed, "..tstart")
          if (srv$has_cluster) raw_needed <- c(raw_needed, "..cluster")

          if (length(srv$covs) == 0L && is.null(srv$group_var)) {
              private$.clearCoxResults()
          } else {
              dat_cox_raw <- dat[stats::complete.cases(dat[, unique(raw_needed), drop = FALSE]), ]
              if (nrow(dat_cox_raw) == 0L) {
                  private$.clearCoxResults()
              } else {
                  dat_cox_raw <- droplevels(dat_cox_raw)
                  knot_df <- if (srv$has_cluster && anyDuplicated(dat_cox_raw$..cluster) > 0L) {
                      dat_cox_raw[!duplicated(dat_cox_raw$..cluster), , drop = FALSE]
                  } else {
                      dat_cox_raw
                  }
                  pred_info <- private$.buildPredictorVars(
                      dat_cox_raw,
                      srv$group_var,
                      srv$covs,
                      rcs_vars = srv$rcs_vars,
                      rcs_k = srv$rcs_k,
                      knot_df = knot_df
                  )
                  dat_cox <- pred_info$dat
                  terms <- pred_info$terms

                  if (length(pred_info$rcs_spec$warnings) > 0L) {
                      for (w_i in seq_along(pred_info$rcs_spec$warnings)) {
                          self$results$insert(1, jmvcore::Notice$new(
                              self$options,
                              name = paste0("coxRcsWarn_", w_i),
                              type = jmvcore::NoticeType$WARNING,
                              content = pred_info$rcs_spec$warnings[w_i]
                          ))
                      }
                  }

                  if (length(terms) == 0L) {
                      private$.clearCoxResults()
                  } else {
                      surv_cox_str <- if (srv$has_tstart) "survival::Surv(..tstart, ..time, ..event)" else "survival::Surv(..time, ..event)"
                      formula_cox <- paste(surv_cox_str, "~", paste(terms, collapse = " + "))
                      cox_fit <- private$.fitCoxModel(formula_cox, dat_cox, srv$has_cluster)

                      if (inherits(cox_fit, "try-error")) {
                          private$.clearCoxResults()
                          self$results$insert(1, jmvcore::Notice$new(self$options, name="coxFitError",
                              type=jmvcore::NoticeType$WARNING,
                              content=jmvcore::format(.("Cox proportional hazards model fitting failed: {reason}"), reason = jmvcore::extractErrorMessage(cox_fit))))
                      } else {
                          self$results$coxSection$coxFitTable$deleteRows()
                          self$results$coxSection$coxCoefTable$deleteRows()
                          coef_df_rows <- if (inherits(cox_fit, "coxphf")) {
                              private$.populateCoxFirth(cox_fit, srv, pred_info)
                          } else {
                              private$.populateCoxStandard(cox_fit, srv, pred_info)
                          }

                          if (self$options$coxForest && length(coef_df_rows) > 0) {
                              self$results$coxSection$coxForestPlot$setState(list(coef_df = do.call(rbind, coef_df_rows)))
                          } else {
                              self$results$coxSection$coxForestPlot$setState(NULL)
                          }
                          private$.populateCoxPhAssumption(cox_fit, srv, pred_info)

                          subj_obs <- list()
                          for (v in names(pred_info$rcs_spec$items)) {
                              subj_obs[[v]] <- as.numeric(knot_df[[v]][is.finite(knot_df[[v]])])
                          }
                          coxRcsTable <- private$.getOptionalChild(self$results$coxSection, "coxRcsTable")
                          coxRcsPlots <- private$.getOptionalChild(self$results$coxSection, "coxRcsPlots")
                          if (inherits(cox_fit, "coxphf")) {
                              c_vec <- cox_fit$coefficients
                              v_mat <- cox_fit$var
                              m_lbl <- .("Cox Regression (Firth)")
                          } else {
                              c_vec <- stats::coef(cox_fit)
                              v_mat <- stats::vcov(cox_fit)
                              m_lbl <- .("Cox Regression")
                          }
                          private$.last_cox_rcs_summaries <- private$.populateSrvRcsSection(
                              rcs_table = coxRcsTable,
                              rcs_plots = coxRcsPlots,
                              rcs_spec = pred_info$rcs_spec,
                              rcs_vars = srv$rcs_vars,
                              coef_vec = c_vec,
                              vcov_mat = v_mat,
                              ratio_label = "HR",
                              model_label = m_lbl,
                              subject_obs_map = subj_obs
                          )
                      }
                  }
              }
          }

          if (self$options$showTimeDepEffects) {
              private$.runTimeDepCox(dat, srv$time_var, srv$tstart_var, srv$subject_id_var, srv$group_var, srv$covs, srv$has_tstart, srv$has_cluster)
          } else {
              self$results$coxSection$timeDepTable$deleteRows()
          }
      },

      .getCounterfactualBase = function(dat_sub, has_cluster, has_tstart) {
          if (!has_cluster) return(dat_sub)
          ord <- if (has_tstart) order(dat_sub$..cluster, dat_sub$..tstart) else seq_len(nrow(dat_sub))
          dat_sorted <- dat_sub[ord, , drop = FALSE]
          dat_sorted[!duplicated(dat_sorted$..cluster), , drop = FALSE]
      },

      .calcCounterfactualExpEta = function(df_cf_base, z, factor_levels, tt, coef_fit) {
          df_cf <- df_cf_base
          df_cf$..adj_exp <- factor(z, levels = factor_levels)
          mm_cf <- stats::model.matrix(tt, data = df_cf)
          if ("(Intercept)" %in% colnames(mm_cf)) {
              mm_cf <- mm_cf[, -which(colnames(mm_cf) == "(Intercept)"), drop = FALSE]
          }
          common_cols <- intersect(names(coef_fit[!is.na(coef_fit)]), colnames(mm_cf))
          eta <- if (length(common_cols) > 0) {
              as.vector(mm_cf[, common_cols, drop = FALSE] %*% coef_fit[common_cols])
          } else {
              rep(0, nrow(mm_cf))
          }
          exp(eta)
      },

      .computeAdjBootCi = function(dat_adj, formula_adj, tt, eval_times, eval_levels, has_cluster, has_tstart, aliased_exp_cols = character(0)) {
          B <- 100
          boot_arr <- array(NA_real_, dim = c(B, length(eval_times), length(eval_levels)),
                            dimnames = list(NULL, NULL, eval_levels))

          old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) get(".Random.seed", envir = .GlobalEnv) else NULL
          on.exit({
              if (!is.null(old_seed)) {
                  assign(".Random.seed", old_seed, envir = .GlobalEnv)
              } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                  rm(".Random.seed", envir = .GlobalEnv)
              }
          }, add = TRUE)
          set.seed(42)

          if (has_cluster) {
              cluster_ids <- unique(dat_adj$..cluster)
              n_clusters <- length(cluster_ids)
              split_indices <- split(seq_len(nrow(dat_adj)), dat_adj$..cluster)
          } else {
              N_adj <- nrow(dat_adj)
          }

          factor_levels <- levels(dat_adj$..adj_exp)
          for (b in seq_len(B)) {
              if (b %% 10 == 0) private$.checkpoint()
              idx_b <- if (has_cluster) {
                  sampled_clusters <- sample(cluster_ids, size = n_clusters, replace = TRUE)
                  unlist(split_indices[as.character(sampled_clusters)], use.names = FALSE)
              } else {
                  sample(N_adj, replace = TRUE)
              }
              dat_b <- dat_adj[idx_b, ]
              fit_b <- try(survival::coxph(as.formula(formula_adj), data = dat_b, x = TRUE), silent = TRUE)
              if (inherits(fit_b, "try-error")) next
              bh_b <- try(survival::basehaz(fit_b, centered = FALSE), silent = TRUE)
              if (inherits(bh_b, "try-error") || nrow(bh_b) == 0) next

              h0_eval_b <- stats::stepfun(bh_b$time, c(0, bh_b$hazard))(eval_times)
              coef_b <- stats::coef(fit_b)
              exp_cols_b <- setdiff(grep("^\\.\\.adj_exp", names(coef_b), value = TRUE), aliased_exp_cols)
              if (length(exp_cols_b) > 0 && any(is.na(coef_b[exp_cols_b]))) next
              df_b_base <- private$.getCounterfactualBase(dat_b, has_cluster, has_tstart)

              for (z in eval_levels) {
                  exp_eta_b <- private$.calcCounterfactualExpEta(df_b_base, z, factor_levels, tt, coef_b)
                  boot_arr[b, , z] <- rowMeans(exp(-outer(h0_eval_b, exp_eta_b, "*")))
              }
          }

          ci_out <- list()
          for (z in eval_levels) {
              mat_z <- matrix(boot_arr[, , z], nrow = B)
              ci_out[[z]] <- list(
                  lower = apply(mat_z, 2, stats::quantile, probs = 0.025, na.rm = TRUE),
                  upper = apply(mat_z, 2, stats::quantile, probs = 0.975, na.rm = TRUE)
              )
          }
          ci_out
      },

      .getOptionalChild = function(grp, child_name) {
          tryCatch(grp$get(child_name), error = function(e) NULL)
      },

      .isAdjCompRisksRequested = function() {
          isTRUE(self$options$showCompRisks) || isTRUE(private$.getSrvOpt("adjCompRisks", FALSE))
      },

      .adjCompVisExpr = function(invert = FALSE) {
          if (!is.null(self$options) && ("adjCompRisks" %in% names(self$options))) {
              if (isTRUE(invert)) "(showCompRisks == FALSE && adjCompRisks == FALSE)" else "(showCompRisks || adjCompRisks)"
          } else {
              if (isTRUE(invert)) "(showCompRisks == FALSE)" else "(showCompRisks)"
          }
      },

      .ensureAdjSummaryColumns = function() {
          adjSummaryTable <- self$results$adjSection$adjSummaryTable
          if (!("cif" %in% names(adjSummaryTable$columns))) {
              adjSummaryTable$addColumn(
                  name = "cif",
                  index = 4L,
                  title = .("Adjusted CIF (\u03c4)"),
                  visible = private$.adjCompVisExpr(FALSE),
                  type = "number"
              )
          }
          adjSummaryTable
      },

      .clearAdjResults = function() {
          adjSummaryTable <- private$.ensureAdjSummaryColumns()
          adjSummaryTable$deleteRows()
          adjSummaryTable$getColumn("cif")$setVisible(private$.adjCompVisExpr(FALSE))
          adjSummaryTable$getColumn("median")$setVisible(private$.adjCompVisExpr(TRUE))
          adjRiskTable <- private$.getOptionalChild(self$results$adjSection, "adjRiskTable")
          if (!is.null(adjRiskTable)) {
              adjRiskTable$deleteRows()
              if ("nCompEvent" %in% names(adjRiskTable$columns)) {
                  adjRiskTable$getColumn("nCompEvent")$setVisible(private$.adjCompVisExpr(FALSE))
              }
          }
          self$results$adjSection$adjPlot$setState(NULL)
      },

      .detectAdjCompetingRisks = function(dat_adj) {
          if (!private$.isAdjCompRisksRequested()) {
              return(list(is_competing = FALSE))
          }
          raw_status <- dat_adj$..raw_status
          if (is.character(raw_status)) raw_status <- as.factor(raw_status)
          status_present <- if (is.factor(raw_status)) droplevels(raw_status) else raw_status
          unique_vals <- if (is.factor(status_present)) levels(status_present) else sort(unique(stats::na.omit(status_present)))
          unique_vals_chr <- as.character(unique_vals)
          if (length(unique_vals_chr) < 3L) {
              return(list(is_competing = FALSE))
          }

          comp_event_opt <- self$options$compEvent
          comp_censor_opt <- self$options$compCensor
          ev_opt <- if (!is.null(comp_event_opt) && nzchar(comp_event_opt)) as.character(comp_event_opt) else NULL
          ce_opt <- if (!is.null(comp_censor_opt) && nzchar(comp_censor_opt)) as.character(comp_censor_opt) else NULL

          if (!is.null(ev_opt) && !is.null(ce_opt) &&
              ev_opt != ce_opt && (ev_opt %in% unique_vals_chr) && (ce_opt %in% unique_vals_chr)) {
              event_val <- ev_opt
              censor_val <- ce_opt
          } else {
              status_ev_opt <- self$options$statusEvent
              if (!is.null(status_ev_opt) && nzchar(status_ev_opt) && as.character(status_ev_opt) %in% unique_vals_chr) {
                  event_val <- as.character(status_ev_opt)
              } else if (!is.null(ev_opt) && (ev_opt %in% unique_vals_chr)) {
                  event_val <- ev_opt
              } else {
                  event_val <- unique_vals_chr[2L]
              }
              rem_vals <- setdiff(unique_vals_chr, event_val)
              if (!is.null(ce_opt) && (ce_opt %in% rem_vals)) {
                  censor_val <- ce_opt
              } else {
                  cens_match <- rem_vals[tolower(rem_vals) %in% c("0", "censor", "censored", "alive", "none", "no")]
                  censor_val <- if (length(cens_match) > 0L) cens_match[1L] else rem_vals[1L]
              }
          }

          comp_vals <- setdiff(unique_vals_chr, c(censor_val, event_val))
          status_chr <- as.character(raw_status)
          n_target <- sum(status_chr == event_val, na.rm = TRUE)
          n_comp <- sum(status_chr %in% comp_vals, na.rm = TRUE)
          if (length(comp_vals) == 0L || n_target == 0L || n_comp == 0L) {
              return(list(is_competing = FALSE))
          }

          list(
              is_competing = TRUE,
              censor_val = censor_val,
              event_val = event_val,
              comp_vals = comp_vals
          )
      },

      .detectAliasedExposure = function(dat_adj, keep_cov_terms, cov_name_map, coef_list, levels_z) {
          mm <- stats::model.matrix(
              stats::as.formula(paste("~", paste(c(keep_cov_terms, "..adj_exp"), collapse = " + "))),
              data = dat_adj
          )
          assign_vec <- attr(mm, "assign")
          exp_assign_id <- length(keep_cov_terms) + 1L
          exp_idx <- which(assign_vec == exp_assign_id)
          exp_colnames <- colnames(mm)[exp_idx]
          non_ref <- levels_z[-1L]
          col_to_lvl <- stats::setNames(non_ref, paste0("..adj_exp", non_ref))

          aliased_cols <- character(0)
          for (col_e in exp_colnames) {
              is_na_fit <- any(vapply(coef_list, function(cf) (col_e %in% names(cf)) && is.na(cf[col_e]), logical(1)))
              is_collinear <- FALSE
              if (length(keep_cov_terms) > 0L) {
                  other_idx <- which(colnames(mm) != col_e)
                  qr_other <- qr(mm[, other_idx, drop = FALSE])
                  rn <- sqrt(sum(qr.resid(qr_other, mm[, col_e])^2))
                  cn <- sqrt(sum(mm[, col_e]^2))
                  if (rn <= 1e-7 * max(1, cn)) is_collinear <- TRUE
              }
              if (is_na_fit || is_collinear) aliased_cols <- c(aliased_cols, col_e)
          }
          aliased_levels <- unique(unname(col_to_lvl[intersect(aliased_cols, names(col_to_lvl))]))

          aliased_covs <- character(0)
          if (length(aliased_cols) > 0L && length(keep_cov_terms) > 0L) {
              find_covs <- function(mm_sub) {
                  av <- attr(mm_sub, "assign")
                  ex_i <- which(av == exp_assign_id)
                  found <- character(0)
                  for (col_e in aliased_cols) {
                      if (!(col_e %in% colnames(mm_sub))) next
                      other_i <- which(colnames(mm_sub) != col_e)
                      qr_other <- qr(mm_sub[, other_i, drop = FALSE])
                      coefs_dep <- suppressWarnings(qr.coef(qr_other, mm_sub[, col_e]))
                      names(coefs_dep) <- colnames(mm_sub)[other_i]
                      for (k in seq_along(keep_cov_terms)) {
                          tn <- keep_cov_terms[k]
                          cov_cols <- colnames(mm_sub)[av == k]
                          hit_joint <- any(!is.na(coefs_dep[cov_cols]) & abs(coefs_dep[cov_cols]) > 1e-7)
                          sub_cols <- c(which(av == 0L), which(av == k), setdiff(ex_i, which(colnames(mm_sub) == col_e)))
                          qr_sub <- qr(mm_sub[, sub_cols, drop = FALSE])
                          rn_sub <- sqrt(sum(qr.resid(qr_sub, mm_sub[, col_e])^2))
                          cn_sub <- sqrt(sum(mm_sub[, col_e]^2))
                          hit_marg <- rn_sub <= 1e-7 * max(1, cn_sub)
                          if (hit_joint || hit_marg) found <- c(found, cov_name_map[[tn]])
                      }
                  }
                  unique(found)
              }

              aliased_covs <- find_covs(mm)
              if (length(aliased_covs) == 0L && any(dat_adj$..event == 1, na.rm = TRUE)) {
                  mm_ev <- mm[dat_adj$..event == 1, , drop = FALSE]
                  attr(mm_ev, "assign") <- assign_vec
                  aliased_covs <- find_covs(mm_ev)
              }
              if (length(aliased_covs) == 0L) {
                  aliased_covs <- unique(unname(cov_name_map[keep_cov_terms]))
              }
          }

          list(
              aliased_levels = aliased_levels,
              aliased_covs = aliased_covs,
              aliased_cols = aliased_cols
          )
      },

      .reportAliasedExposureNotice = function(alias_info) {
          if (length(alias_info$aliased_levels) == 0L) return()
          lvls_txt <- paste(alias_info$aliased_levels, collapse = ", ")
          msg <- if (length(alias_info$aliased_covs) > 0L) {
              jmvcore::format(
                  .("Adjusted estimates for exposure level(s) '{levels}' are not estimable because of collinearity with covariate(s): {covs}. Corresponding summary rows are left blank."),
                  levels = lvls_txt,
                  covs = paste(alias_info$aliased_covs, collapse = ", ")
              )
          } else {
              jmvcore::format(
                  .("Adjusted estimates for exposure level(s) '{levels}' could not be estimated in the adjusted model. Corresponding summary rows are left blank."),
                  levels = lvls_txt
              )
          }
          if (!("adjAliasedExposure" %in% names(self$results))) {
              self$results$insert(1, jmvcore::Notice$new(
                  self$options,
                  name = "adjAliasedExposure",
                  type = jmvcore::NoticeType$WARNING,
                  content = msg
              ))
          } else {
              self$results$get("adjAliasedExposure")$setContent(msg)
          }
      },

      .fitCauseSpecificCifModels = function(dat_adj, rhs_terms, comp_info, has_tstart, reject_aliased = TRUE, aliased_exp_cols = character(0)) {
          surv_lhs <- if (has_tstart) "survival::Surv(..tstart, ..time, ..cs_event)" else "survival::Surv(..time, ..cs_event)"
          formula_cs <- stats::as.formula(paste(surv_lhs, "~", paste(rhs_terms, collapse = " + ")))
          status_chr <- as.character(dat_adj$..comp_event)

          fit_single_cause <- function(ev_mask) {
              dat_cs <- dat_adj
              dat_cs$..cs_event <- as.numeric(ev_mask)
              if (sum(dat_cs$..cs_event, na.rm = TRUE) == 0L) return(NULL)
              fit_c <- try(survival::coxph(formula_cs, data = dat_cs, x = TRUE), silent = TRUE)
              if (inherits(fit_c, "try-error")) return(try(stop(jmvcore::extractErrorMessage(fit_c)), silent = TRUE))
              bh_c <- try(survival::basehaz(fit_c, centered = FALSE), silent = TRUE)
              if (inherits(bh_c, "try-error") || nrow(bh_c) == 0L) {
                  return(try(stop(if (inherits(bh_c, "try-error")) jmvcore::extractErrorMessage(bh_c) else "empty baseline hazard"), silent = TRUE))
              }
              coef_c <- stats::coef(fit_c)
              exp_cols <- setdiff(grep("^\\.\\.adj_exp", names(coef_c), value = TRUE), aliased_exp_cols)
              if (isTRUE(reject_aliased) && length(exp_cols) > 0L && any(is.na(coef_c[exp_cols]))) {
                  return(try(stop("collinear exposure coefficient"), silent = TRUE))
              }
              list(fit = fit_c, bh = bh_c, coef = coef_c, terms = stats::delete.response(stats::terms(fit_c)))
          }

          target_res <- fit_single_cause(status_chr == comp_info$event_val)
          if (is.null(target_res) || inherits(target_res, "try-error")) {
              return(list(ok = FALSE, error = if (inherits(target_res, "try-error")) jmvcore::extractErrorMessage(target_res) else .("Target cause model failed.")))
          }

          comp_models <- list()
          active_comp_vals <- comp_info$comp_vals[vapply(comp_info$comp_vals, function(cv) sum(status_chr == cv, na.rm = TRUE) > 0L, logical(1))]
          pool_fallback <- FALSE
          for (cv in active_comp_vals) {
              cm <- fit_single_cause(status_chr == cv)
              if (is.null(cm) || inherits(cm, "try-error")) {
                  pool_fallback <- TRUE
                  break
              }
              comp_models[[cv]] <- cm
          }
          if (pool_fallback && length(active_comp_vals) >= 1L) {
              cm_pool <- fit_single_cause(status_chr %in% comp_info$comp_vals)
              if (is.null(cm_pool) || inherits(cm_pool, "try-error")) {
                  return(list(ok = FALSE, error = if (inherits(cm_pool, "try-error")) jmvcore::extractErrorMessage(cm_pool) else .("Competing cause model failed.")))
              }
              comp_models <- list(..comp_pooled = cm_pool)
          }

          models <- c(list(..target = target_res), comp_models)
          t_jumps_list <- lapply(models, function(m) {
              inc <- diff(c(0, m$bh$hazard))
              m$bh$time[inc > 0]
          })
          tgrid <- sort(unique(unlist(t_jumps_list, use.names = FALSE)))
          if (length(tgrid) == 0L) {
              return(list(ok = TRUE, models = models, t_jumps_1 = numeric(0), M1 = 0L))
          }

          K <- length(models)
          M <- length(tgrid)
          H0_mat <- matrix(0, nrow = M, ncol = K)
          for (k in seq_len(K)) {
              bh_k <- models[[k]]$bh
              H0_mat[, k] <- stats::stepfun(bh_k$time, c(0, bh_k$hazard))(tgrid)
          }
          H0_prev <- if (M > 1L) rbind(0, H0_mat[-M, , drop = FALSE]) else matrix(0, nrow = 1L, ncol = K)
          dH0 <- H0_mat - H0_prev
          idx1 <- which(dH0[, 1] > 0)

          list(
              ok = TRUE,
              models = models,
              t_jumps_1 = tgrid[idx1],
              M1 = length(idx1),
              H0_prev_1 = H0_prev[idx1, , drop = FALSE],
              dH0_all_1 = dH0[idx1, , drop = FALSE],
              dH0_target_1 = dH0[idx1, 1]
          )
      },

      .evalCauseSpecificGcompCif = function(cs_res, df_cf_base, factor_levels, z, eval_times, tau = NULL) {
          if (cs_res$M1 == 0L || length(cs_res$t_jumps_1) == 0L) {
              return(list(
                  cif_eval = rep(0, length(eval_times)),
                  cif_tau = 0,
                  rmtl = 0
              ))
          }

          K <- length(cs_res$models)
          N_cf <- nrow(df_cf_base)
          exp_eta_mat <- matrix(0, nrow = N_cf, ncol = K)
          for (k in seq_len(K)) {
              mk <- cs_res$models[[k]]
              exp_eta_mat[, k] <- private$.calcCounterfactualExpEta(df_cf_base, z, factor_levels, mk$terms, mk$coef)
          }

          t_exp_eta <- t(exp_eta_mat)
          H_prev_1 <- cs_res$H0_prev_1 %*% t_exp_eta
          dH_all_1 <- cs_res$dH0_all_1 %*% t_exp_eta
          dH_1 <- outer(cs_res$dH0_target_1, exp_eta_mat[, 1], "*")
          S_prev <- exp(-H_prev_1)
          ratio <- ifelse(dH_all_1 < 1e-8, 1 - 0.5 * dH_all_1, -expm1(-dH_all_1) / dH_all_1)
          dF1_mean <- rowMeans(S_prev * ratio * dH_1)
          f1_jumps <- cumsum(dF1_mean)
          cif_step <- stats::stepfun(cs_res$t_jumps_1, c(0, f1_jumps))
          cif_eval <- cif_step(eval_times)

          cif_tau <- NA_real_
          rmtl_val <- NA_real_
          if (!is.null(tau) && is.finite(tau) && tau >= 0) {
              t_full <- c(0, cs_res$t_jumps_1)
              f_full <- c(0, f1_jumps)
              t_sub <- t_full[t_full <= tau]
              f_sub <- f_full[t_full <= tau]
              if (tail(t_sub, 1) < tau) {
                  f_sub <- c(f_sub, tail(f_sub, 1))
                  t_sub <- c(t_sub, tau)
              }
              cif_tau <- as.numeric(tail(f_sub, 1))
              rmtl_val <- sum(f_sub[-length(f_sub)] * diff(t_sub))
          }

          list(cif_eval = cif_eval, cif_tau = cif_tau, rmtl = rmtl_val)
      },

      .computeAdjCifBootCi = function(dat_adj, rhs_terms, eval_times, eval_levels, comp_info, has_cluster, has_tstart, aliased_exp_cols = character(0)) {
          B <- 100
          boot_arr <- array(NA_real_, dim = c(B, length(eval_times), length(eval_levels)),
                            dimnames = list(NULL, NULL, eval_levels))

          old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) get(".Random.seed", envir = .GlobalEnv) else NULL
          on.exit({
              if (!is.null(old_seed)) {
                  assign(".Random.seed", old_seed, envir = .GlobalEnv)
              } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                  rm(".Random.seed", envir = .GlobalEnv)
              }
          }, add = TRUE)
          set.seed(42)

          if (has_cluster) {
              cluster_ids <- unique(dat_adj$..cluster)
              n_clusters <- length(cluster_ids)
              split_indices <- split(seq_len(nrow(dat_adj)), dat_adj$..cluster)
          } else {
              N_adj <- nrow(dat_adj)
          }

          factor_levels <- levels(dat_adj$..adj_exp)
          for (b in seq_len(B)) {
              if (b %% 10 == 0) private$.checkpoint()
              idx_b <- if (has_cluster) {
                  sampled_clusters <- sample(cluster_ids, size = n_clusters, replace = TRUE)
                  unlist(split_indices[as.character(sampled_clusters)], use.names = FALSE)
              } else {
                  sample(N_adj, replace = TRUE)
              }
              dat_b <- dat_adj[idx_b, , drop = FALSE]
              cs_b <- private$.fitCauseSpecificCifModels(
                  dat_b, rhs_terms, comp_info, has_tstart,
                  reject_aliased = TRUE, aliased_exp_cols = aliased_exp_cols
              )
              if (!isTRUE(cs_b$ok)) next
              df_b_base <- private$.getCounterfactualBase(dat_b, has_cluster, has_tstart)
              for (z in eval_levels) {
                  eval_b <- private$.evalCauseSpecificGcompCif(cs_b, df_b_base, factor_levels, z, eval_times, tau = NULL)
                  boot_arr[b, , z] <- eval_b$cif_eval
              }
          }

          ci_out <- list()
          for (z in eval_levels) {
              mat_z <- matrix(boot_arr[, , z], nrow = B)
              ci_out[[z]] <- list(
                  lower = apply(mat_z, 2, stats::quantile, probs = 0.025, na.rm = TRUE),
                  upper = apply(mat_z, 2, stats::quantile, probs = 0.975, na.rm = TRUE)
              )
          }
          ci_out
      },

      .populateAdjRiskTable = function(dat_adj, comp_info, srv) {
          adjRiskTable <- private$.getOptionalChild(self$results$adjSection, "adjRiskTable")
          show_adj_table <- if ("adjTable" %in% names(self$options)) isTRUE(self$options$adjTable) else TRUE
          if (is.null(adjRiskTable)) return()
          if (!show_adj_table) {
              adjRiskTable$deleteRows()
              return()
          }

          max_time <- max(dat_adj$..time, na.rm = TRUE)
          time_points <- private$.getRiskTimePoints(max_time)
          is_comp <- isTRUE(comp_info$is_competing)

          if (is_comp) {
              adjRiskTable$setTitle(jmvcore::format(.("Adjusted CIF Risk Table (Observed \u2013 {cause})"), cause = comp_info$event_val))
              ev_title <- .("Target Events")
          } else {
              adjRiskTable$setTitle(.("Adjusted Curves Risk Table (Observed)"))
              ev_title <- .("N Events")
          }

          rows_df <- private$.computeRiskTableRows(
              dat_sub = dat_adj,
              time_points = time_points,
              group_col = dat_adj$..adj_exp,
              has_tstart = srv$has_tstart,
              has_cluster = srv$has_cluster,
              comp_mode = is_comp,
              event_val = if (is_comp) comp_info$event_val else NULL,
              comp_vals = if (is_comp) comp_info$comp_vals else character(0)
          )
          private$.fillRiskTable(adjRiskTable, rows_df, comp_mode = is_comp, event_col_title = ev_title)
      },

      .countAdjGroupObs = function(dat_adj, z, srv, is_comp = FALSE, event_val = NULL) {
          in_grp <- dat_adj$..adj_exp == z
          is_ev <- if (is_comp) dat_adj$..comp_event == event_val else dat_adj$..event == 1
          if (srv$has_cluster) {
              list(
                  n = length(unique(dat_adj$..cluster[in_grp])),
                  events = length(unique(dat_adj$..cluster[in_grp & is_ev]))
              )
          } else {
              list(
                  n = sum(in_grp),
                  events = sum(is_ev[in_grp])
              )
          }
      },

      .populateAdjustedSummary = function(adj_fit, bh, dat_adj, formula_adj, exp_var, levels_z, srv, aliased_levels = character(0), aliased_cols = character(0)) {
          adjSummaryTable <- private$.ensureAdjSummaryColumns()
          adjSummaryTable$setTitle(.("Adjusted Survival Summary"))
          self$results$adjSection$adjPlot$setTitle(.("Adjusted Survival Curves (Direct / G-computation)"))
          adjSummaryTable$getColumn("events")$setTitle(.("Events"))
          if (private$.isAdjCompRisksRequested()) {
              adjSummaryTable$getColumn("cif")$setVisible(FALSE)
              adjSummaryTable$getColumn("median")$setVisible(TRUE)
          } else {
              adjSummaryTable$getColumn("cif")$setVisible(private$.adjCompVisExpr(FALSE))
              adjSummaryTable$getColumn("median")$setVisible(private$.adjCompVisExpr(TRUE))
          }
          adjSummaryTable$getColumn("rmst")$setTitle(.("Adjusted RMST"))

          tau <- max(dat_adj$..time, na.rm = TRUE)
          limit_time <- self$options$kmMaxTime
          if (!is.null(limit_time) && limit_time > 0) {
              tau <- min(tau, limit_time)
          }
          adjSummaryTable$setNote("adj_note", .("Direct adjustment (G-computation) averages predicted survival over sample covariates. RMST is restricted mean survival time up to \u03c4."))
          adjSummaryTable$setNote("tau_note", jmvcore::format(.("Restricted mean survival time evaluated up to \u03c4 = {tau}."), tau = round(tau, 2)))
          adjSummaryTable$setNote("comp_switch_note", NULL)
          adjSummaryTable$setNote("adj_cr_binary_note", if (isTRUE(private$.getSrvOpt("adjCompRisks", FALSE))) {
              .("Competing risks adjustment requires at least 3 observed status levels (censored, target event, and competing event); standard adjusted survival curves are reported instead.")
          } else NULL)
          adjSummaryTable$setNote("weight_note", if (srv$has_tstart && !srv$has_cluster) {
              jmvcore::.("Subject ID was not specified; all interval rows are weighted as independent observations in standardization.")
          } else NULL)

          tt <- stats::delete.response(stats::terms(adj_fit))
          time_range <- max(dat_adj$..time, na.rm = TRUE)
          eval_times <- sort(unique(c(0, pretty(c(0, time_range), n = 100), time_range)))
          h0_eval <- stats::stepfun(bh$time, c(0, bh$hazard))(eval_times)
          t_full <- c(0, bh$time)
          h0_full <- c(0, bh$hazard)

          coef_fit <- stats::coef(adj_fit)
          df_cf_base <- private$.getCounterfactualBase(dat_adj, srv$has_cluster, srv$has_tstart)
          factor_levels <- levels(dat_adj$..adj_exp)
          adj_curves <- list()
          plot_levels <- setdiff(levels_z, aliased_levels)

          for (z in levels_z) {
              cnts <- private$.countAdjGroupObs(dat_adj, z, srv, is_comp = FALSE)
              if (z %in% aliased_levels) {
                  adjSummaryTable$addRow(rowKey = as.character(z), values = list(
                      group  = as.character(z),
                      n      = as.integer(cnts$n),
                      events = as.integer(cnts$events),
                      cif    = NA_real_,
                      median = NA_real_,
                      rmst   = NA_real_
                  ))
                  next
              }

              exp_eta <- private$.calcCounterfactualExpEta(df_cf_base, z, factor_levels, tt, coef_fit)
              s_eval <- rowMeans(exp(-outer(h0_eval, exp_eta, "*")))
              s_full <- rowMeans(exp(-outer(h0_full, exp_eta, "*")))

              med_idx <- which(s_full <= 0.5)[1]
              med_val <- if (!is.na(med_idx)) t_full[med_idx] else NA_real_

              t_sub <- t_full[t_full <= tau]
              s_sub <- s_full[t_full <= tau]
              if (tail(t_sub, 1) < tau) {
                  s_sub <- c(s_sub, tail(s_sub, 1))
                  t_sub <- c(t_sub, tau)
              }
              rmst_val <- sum(s_sub[-length(s_sub)] * diff(t_sub))

              adjSummaryTable$addRow(rowKey = as.character(z), values = list(
                  group  = as.character(z),
                  n      = as.integer(cnts$n),
                  events = as.integer(cnts$events),
                  cif    = NA_real_,
                  median = med_val,
                  rmst   = rmst_val
              ))
              adj_curves[[z]] <- list(times = eval_times, surv = s_eval, lower = NULL, upper = NULL)
          }

          adjSummaryTable$setNote("cluster_note", if (srv$has_cluster) jmvcore::.("Sample size (n) and events count unique subjects.") else NULL)

          if (self$options$adjCI && length(plot_levels) > 0L) {
              ci_list <- private$.computeAdjBootCi(
                  dat_adj, formula_adj, tt, eval_times, plot_levels,
                  srv$has_cluster, srv$has_tstart, aliased_exp_cols = aliased_cols
              )
              for (z in plot_levels) {
                  adj_curves[[z]]$lower <- ci_list[[z]]$lower
                  adj_curves[[z]]$upper <- ci_list[[z]]$upper
              }
          }

          if (length(plot_levels) > 0L) {
              self$results$adjSection$adjPlot$setState(list(
                  mode     = "survival",
                  curves   = adj_curves,
                  levels   = plot_levels,
                  exp_var  = exp_var,
                  time_var = srv$time_var,
                  has_ci   = self$options$adjCI
              ))
          } else {
              self$results$adjSection$adjPlot$setState(NULL)
          }
      },

      .populateAdjustedCifSummary = function(cs_res, dat_adj, adj_terms, exp_var, levels_z, comp_info, srv, aliased_levels = character(0), aliased_cols = character(0)) {
          adjSummaryTable <- private$.ensureAdjSummaryColumns()
          adjSummaryTable$setTitle(jmvcore::format(.("Adjusted Cumulative Incidence Summary ({cause})"), cause = comp_info$event_val))
          self$results$adjSection$adjPlot$setTitle(jmvcore::format(.("Adjusted Cumulative Incidence Curves ({cause})"), cause = comp_info$event_val))
          adjSummaryTable$getColumn("events")$setTitle(jmvcore::format(.("Events ({cause})"), cause = comp_info$event_val))
          adjSummaryTable$getColumn("cif")$setVisible(private$.adjCompVisExpr(FALSE))
          adjSummaryTable$getColumn("median")$setVisible(private$.adjCompVisExpr(TRUE))
          adjSummaryTable$getColumn("rmst")$setTitle(.("Adjusted RMTL"))
          adjSummaryTable$setNote("adj_cr_binary_note", NULL)

          tau <- max(dat_adj$..time, na.rm = TRUE)
          limit_time <- self$options$kmMaxTime
          if (!is.null(limit_time) && limit_time > 0) {
              tau <- min(tau, limit_time)
          }
          adjSummaryTable$setNote("adj_note", .("Direct adjustment (G-computation) via cause-specific Cox models averages predicted cumulative incidence over sample covariates accounting for competing risks. RMTL is restricted mean time lost up to \u03c4."))
          adjSummaryTable$setNote("tau_note", jmvcore::format(.("Cumulative incidence and RMTL evaluated up to \u03c4 = {tau}."), tau = round(tau, 2)))
          adjSummaryTable$setNote("comp_switch_note", jmvcore::format(
              .("Competing risks detected (target event: '{event}', competing: '{comp}', censored: '{censor}'). Adjusted Cumulative Incidence (CIF) is reported via cause-specific Cox G-computation."),
              event = comp_info$event_val,
              comp = paste(comp_info$comp_vals, collapse = ", "),
              censor = comp_info$censor_val
          ))
          adjSummaryTable$setNote("weight_note", if (srv$has_tstart && !srv$has_cluster) {
              jmvcore::.("Subject ID was not specified; all interval rows are weighted as independent observations in standardization.")
          } else NULL)

          time_range <- max(dat_adj$..time, na.rm = TRUE)
          eval_times <- sort(unique(c(0, pretty(c(0, time_range), n = 100), tau, time_range)))
          df_cf_base <- private$.getCounterfactualBase(dat_adj, srv$has_cluster, srv$has_tstart)
          factor_levels <- levels(dat_adj$..adj_exp)
          adj_curves <- list()
          plot_levels <- setdiff(levels_z, aliased_levels)

          for (z in levels_z) {
              cnts <- private$.countAdjGroupObs(dat_adj, z, srv, is_comp = TRUE, event_val = comp_info$event_val)
              if (z %in% aliased_levels) {
                  adjSummaryTable$addRow(rowKey = as.character(z), values = list(
                      group  = as.character(z),
                      n      = as.integer(cnts$n),
                      events = as.integer(cnts$events),
                      cif    = NA_real_,
                      median = NA_real_,
                      rmst   = NA_real_
                  ))
                  next
              }

              eval_z <- private$.evalCauseSpecificGcompCif(cs_res, df_cf_base, factor_levels, z, eval_times, tau = tau)

              adjSummaryTable$addRow(rowKey = as.character(z), values = list(
                  group  = as.character(z),
                  n      = as.integer(cnts$n),
                  events = as.integer(cnts$events),
                  cif    = eval_z$cif_tau,
                  median = NA_real_,
                  rmst   = eval_z$rmtl
              ))
              adj_curves[[z]] <- list(times = eval_times, cif = eval_z$cif_eval, lower = NULL, upper = NULL)
          }

          adjSummaryTable$setNote("cluster_note", if (srv$has_cluster) jmvcore::.("Sample size (n) and events count unique subjects.") else NULL)

          if (self$options$adjCI && length(plot_levels) > 0L) {
              ci_list <- private$.computeAdjCifBootCi(
                  dat_adj, adj_terms, eval_times, plot_levels, comp_info,
                  srv$has_cluster, srv$has_tstart, aliased_exp_cols = aliased_cols
              )
              for (z in plot_levels) {
                  adj_curves[[z]]$lower <- ci_list[[z]]$lower
                  adj_curves[[z]]$upper <- ci_list[[z]]$upper
              }
          }

          if (length(plot_levels) > 0L) {
              self$results$adjSection$adjPlot$setState(list(
                  mode       = "cif",
                  event_val  = comp_info$event_val,
                  comp_vals  = comp_info$comp_vals,
                  curves     = adj_curves,
                  levels     = plot_levels,
                  exp_var    = exp_var,
                  time_var   = srv$time_var,
                  has_ci     = self$options$adjCI
              ))
          } else {
              self$results$adjSection$adjPlot$setState(NULL)
          }
      },

      .runAdjustedSurvivalSection = function(dat, srv) {
          adjSummaryTable <- private$.ensureAdjSummaryColumns()
          if (!self$options$showAdjCurves) {
              private$.clearAdjResults()
              return()
          }

          exp_var <- self$options$adjExposure
          if (is.null(exp_var) || exp_var == "") exp_var <- srv$group_var

          private$.clearAdjResults()
          adjSummaryTable$setNote("firth_na_note", if (isTRUE(self$options$coxFirth)) {
              jmvcore::.("Firth's penalized likelihood is not applicable to adjusted curves; standard Cox regression was used.")
          } else NULL)

          if (is.null(exp_var) || exp_var == "" || !(exp_var %in% names(dat))) {
              adjSummaryTable$setNote("exp_warn", .("Please select a Grouping Variable or Exposure Variable to compute adjusted survival curves."))
              return()
          }

          exp_col <- dat[[exp_var]]
          if (!is.factor(exp_col) && length(unique(stats::na.omit(exp_col))) > 10) {
              adjSummaryTable$setNote("exp_warn", .("The selected exposure variable must be categorical or have 10 or fewer distinct values."))
              return()
          }

          adjSummaryTable$setNote("exp_warn", NULL)
          dat$..adj_exp <- factor(exp_col, ordered = FALSE)
          dat$..raw_status <- dat[[srv$status_var]]

          adj_covs <- srv$covs[srv$covs != exp_var]
          rcs_adj_vars <- intersect(adj_covs, srv$rcs_vars)
          lin_adj_covs <- setdiff(adj_covs, rcs_adj_vars)
          adj_cov_terms <- character(0)
          cov_name_map <- character(0)
          if (length(lin_adj_covs) > 0) {
              for (i in seq_along(lin_adj_covs)) {
                  c_val <- dat[[lin_adj_covs[i]]]
                  term_name <- paste0("..adj_cov_", i, "_")
                  dat[[term_name]] <- if (is.factor(c_val) || is.character(c_val)) as.factor(c_val) else as.numeric(c_val)
                  adj_cov_terms <- c(adj_cov_terms, term_name)
                  cov_name_map[term_name] <- lin_adj_covs[i]
              }
          }

          cols_pre_rcs <- c("..time", "..event", "..raw_status", "..adj_exp", adj_cov_terms, rcs_adj_vars)
          if (srv$has_tstart) cols_pre_rcs <- c(cols_pre_rcs, "..tstart")
          if (srv$has_cluster) cols_pre_rcs <- c(cols_pre_rcs, "..cluster")
          dat_adj <- dat[stats::complete.cases(dat[, unique(cols_pre_rcs), drop = FALSE]), ]
          if (nrow(dat_adj) == 0) {
              private$.clearAdjResults()
              return()
          }

          if (length(rcs_adj_vars) > 0L) {
              adj_rcs_spec <- .rcsBuildSpec(dat_adj, rcs_adj_vars, n_knots = srv$rcs_k, translate_fn = function(txt) jmvcore::.(txt))
              for (v in names(adj_rcs_spec$items)) {
                  it <- adj_rcs_spec$items[[v]]
                  b_mat <- it$basis
                  for (j in seq_len(ncol(b_mat))) {
                      adj_col <- paste0("..adj_rcs_", it$idx, "_", j)
                      dat_adj[[adj_col]] <- as.numeric(b_mat[, j])
                      adj_cov_terms <- c(adj_cov_terms, adj_col)
                      cov_name_map[adj_col] <- v
                  }
              }
              if (length(adj_rcs_spec$fallback_linear) > 0L) {
                  for (fl_i in seq_along(adj_rcs_spec$fallback_linear)) {
                      fl_v <- adj_rcs_spec$fallback_linear[fl_i]
                      tn <- paste0("..adj_rcs_lin_", fl_i, "_")
                      dat_adj[[tn]] <- as.numeric(dat_adj[[fl_v]])
                      adj_cov_terms <- c(adj_cov_terms, tn)
                      cov_name_map[tn] <- fl_v
                  }
              }
          }

          dat_adj <- droplevels(dat_adj)
          levels_z <- levels(dat_adj$..adj_exp)
          if (length(levels_z) < 2) {
              adjSummaryTable$setNote("exp_warn", .("The exposure variable must have at least two distinct levels."))
              private$.clearAdjResults()
              return()
          }

          keep_cov_terms <- adj_cov_terms[vapply(adj_cov_terms, function(tn) {
              col_v <- dat_adj[[tn]]
              if (is.factor(col_v)) nlevels(col_v) >= 2 else length(unique(col_v)) >= 2
          }, logical(1))]
          adj_terms <- c(keep_cov_terms, "..adj_exp")

          comp_info <- private$.detectAdjCompetingRisks(dat_adj)
          if (isTRUE(comp_info$is_competing)) {
              dat_adj$..comp_event <- private$.recodeCompRisksStatus(
                  dat_adj$..raw_status, comp_info$censor_val, comp_info$event_val, comp_info$comp_vals
              )
              cs_res <- private$.fitCauseSpecificCifModels(
                  dat_adj, adj_terms, comp_info, srv$has_tstart, reject_aliased = FALSE
              )
              if (!isTRUE(cs_res$ok)) {
                  private$.clearAdjResults()
                  self$results$insert(1, jmvcore::Notice$new(self$options, name = "adjCifError",
                      type = jmvcore::NoticeType$WARNING,
                      content = jmvcore::format(.("Adjusted cumulative incidence model fitting failed: {reason}"), reason = cs_res$error)))
                  return()
              }
              alias_info <- private$.detectAliasedExposure(
                  dat_adj, keep_cov_terms, cov_name_map,
                  lapply(cs_res$models, function(m) m$coef), levels_z
              )
              private$.reportAliasedExposureNotice(alias_info)
              private$.populateAdjustedCifSummary(
                  cs_res, dat_adj, adj_terms, exp_var, levels_z, comp_info, srv,
                  aliased_levels = alias_info$aliased_levels, aliased_cols = alias_info$aliased_cols
              )
              private$.populateAdjRiskTable(dat_adj, comp_info, srv)
              return()
          }

          surv_adj_str <- if (srv$has_tstart) "survival::Surv(..tstart, ..time, ..event)" else "survival::Surv(..time, ..event)"
          formula_adj <- paste(surv_adj_str, "~", paste(adj_terms, collapse = " + "))
          adj_fit <- try(survival::coxph(as.formula(formula_adj), data = dat_adj, x = TRUE), silent = TRUE)
          if (inherits(adj_fit, "try-error")) {
              private$.clearAdjResults()
              self$results$insert(1, jmvcore::Notice$new(self$options, name="adjFitError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Adjusted survival curve model fitting failed: {reason}"), reason = jmvcore::extractErrorMessage(adj_fit))))
              return()
          }

          bh <- try(survival::basehaz(adj_fit, centered = FALSE), silent = TRUE)
          if (inherits(bh, "try-error") || nrow(bh) == 0) {
              private$.clearAdjResults()
              self$results$insert(1, jmvcore::Notice$new(self$options, name="adjBhError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Adjusted survival baseline hazard estimation failed: {reason}"), reason = jmvcore::extractErrorMessage(bh))))
              return()
          }

          alias_info <- private$.detectAliasedExposure(
              dat_adj, keep_cov_terms, cov_name_map, list(stats::coef(adj_fit)), levels_z
          )
          private$.reportAliasedExposureNotice(alias_info)
          private$.populateAdjustedSummary(
              adj_fit, bh, dat_adj, formula_adj, exp_var, levels_z, srv,
              aliased_levels = alias_info$aliased_levels, aliased_cols = alias_info$aliased_cols
          )
          private$.populateAdjRiskTable(dat_adj, list(is_competing = FALSE), srv)
      },

      .computeRocThreshCi = function(roc_obj, cutoff, ci_width) {
          if (!self$options$rocCI || is.null(cutoff) || is.na(cutoff)) return(NULL)
          old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) get(".Random.seed", envir = .GlobalEnv) else NULL
          on.exit({
              if (!is.null(old_seed)) {
                  assign(".Random.seed", old_seed, envir = .GlobalEnv)
              } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                  rm(".Random.seed", envir = .GlobalEnv)
              }
          }, add = TRUE)
          set.seed(42)
          roc_ci <- try(pROC::ci.thresholds(roc_obj, thresholds = cutoff, conf.level = ci_width, boot.n = 500), silent = TRUE)
          if (inherits(roc_ci, "try-error")) NULL else roc_ci
      },

      .slimRocStateEntry = function(roc_obj, roc_ci, pred, roc_time, cutoff) {
          roc_slim <- roc_obj
          for (k in c("cases", "controls", "predictor", "response", "original.predictor", "original.response", "call", "fun.sesp")) {
              roc_slim[[k]] <- NULL
          }
          roc_slim$ci <- NULL
          if (!is.null(roc_slim$auc)) {
              attr(roc_slim$auc, "roc") <- NULL
          }
          roc_ci_slim <- roc_ci
          if (!is.null(roc_ci_slim)) {
              attr(roc_ci_slim, "roc") <- roc_slim
          }
          list(roc = roc_slim, pred = pred, time = roc_time, cutoff = cutoff, ci = roc_ci_slim)
      },

      .runTimeDepRocSection = function(dat, srv) {
          roc_preds <- self$options$rocPredictors
          rocTable <- self$results$rocSection$rocTable
          if (!self$options$showRoc || length(roc_preds) == 0) {
              rocTable$deleteRows()
              self$results$rocSection$rocPlot$setState(NULL)
              return()
          }

          roc_time <- as.numeric(self$options$rocTime)
          rocTable$deleteRows()
          roc_plot_list <- list()

          cols_to_check_roc <- c("..time", "..event", roc_preds)
          if (srv$has_cluster) cols_to_check_roc <- c(cols_to_check_roc, "..cluster")
          if (srv$has_tstart) cols_to_check_roc <- c(cols_to_check_roc, "..tstart")
          dat_roc <- dat[stats::complete.cases(dat[, cols_to_check_roc, drop = FALSE]), ]

          if (nrow(dat_roc) > 0) {
              if (srv$has_cluster) {
                  ord_idx <- if (srv$has_tstart) order(dat_roc$..tstart) else seq_len(nrow(dat_roc))
                  dat_roc_ord <- dat_roc[ord_idx, ]
                  split_subj <- split(dat_roc_ord, dat_roc_ord$..cluster)
                  subj_status <- vapply(split_subj, function(df_s) {
                      if (any(df_s$..event == 1 & df_s$..time <= roc_time)) 1L
                      else if (max(df_s$..time) > roc_time) 0L
                      else NA_integer_
                  }, integer(1))
                  rocTable$setNote("cluster_note", jmvcore::format(
                      .("Multi-row data collapsed to unique subjects based on '{subjectId}' with baseline marker values."),
                      subjectId = srv$subject_id_var
                  ))
              } else {
                  rocTable$setNote("cluster_note", NULL)
              }

              ci_width <- self$options$rocWidth / 100
              for (pred in roc_preds) {
                  private$.checkpoint()
                  if (srv$has_cluster) {
                      sub_pred_all <- vapply(split_subj, function(df_s) as.numeric(df_s[[pred]][1]), numeric(1))
                      valid_idx <- !is.na(subj_status) & !is.na(sub_pred_all)
                      sub_class <- subj_status[valid_idx]
                      sub_pred <- sub_pred_all[valid_idx]
                  } else {
                      pred_col <- dat_roc[[pred]]
                      class_val <- rep(NA_integer_, nrow(dat_roc))
                      class_val[dat_roc$..time <= roc_time & dat_roc$..event == 1] <- 1L
                      class_val[dat_roc$..time > roc_time] <- 0L
                      valid_idx <- !is.na(class_val) & !is.na(pred_col)
                      sub_class <- class_val[valid_idx]
                      sub_pred <- pred_col[valid_idx]
                  }

                  if (sum(sub_class == 1) < 1 || sum(sub_class == 0) < 1) next
                  roc_obj <- try(pROC::roc(response = sub_class, predictor = sub_pred, levels = c(0, 1), direction = "<", quiet = TRUE), silent = TRUE)
                  if (inherits(roc_obj, "try-error")) next

                  auc_ci <- try(pROC::ci.auc(roc_obj, conf.level = ci_width), silent = TRUE)
                  auc_lower <- if (inherits(auc_ci, "try-error")) NA else auc_ci[1]
                  auc_upper <- if (inherits(auc_ci, "try-error")) NA else auc_ci[3]

                  coords <- try(pROC::coords(roc_obj, "best", best.method = "youden",
                                             ret = c("threshold", "sensitivity", "specificity")), silent = TRUE)
                  cutoff <- NA; se <- NA; sp <- NA
                  if (!is.null(coords) && !inherits(coords, "try-error")) {
                      if (is.data.frame(coords) || is.matrix(coords)) {
                          cutoff <- as.numeric(coords[1, "threshold"])
                          se     <- as.numeric(coords[1, "sensitivity"])
                          sp     <- as.numeric(coords[1, "specificity"])
                      } else {
                          cutoff <- as.numeric(coords["threshold"])
                          se     <- as.numeric(coords["sensitivity"])
                          sp     <- as.numeric(coords["specificity"])
                      }
                  }

                  roc_ci <- private$.computeRocThreshCi(roc_obj, cutoff, ci_width)
                  roc_obj$ci <- roc_ci

                  rocTable$addRow(rowKey = pred, values = list(
                      predictor = pred,
                      time      = roc_time,
                      auc       = as.numeric(roc_obj$auc),
                      aucLower  = auc_lower,
                      aucUpper  = auc_upper,
                      cutoff    = cutoff,
                      se        = se,
                      sp        = sp
                  ))
                  roc_plot_list[[pred]] <- private$.slimRocStateEntry(roc_obj, roc_ci, pred, roc_time, cutoff)
              }

              self$results$rocSection$rocPlot$setState(if (self$options$rocPlot) roc_plot_list else NULL)
          } else {
              self$results$rocSection$rocPlot$setState(NULL)
          }

          rocTable$setNote("empty_warning", if (rocTable$rowCount == 0) {
              .("Not enough events or survivors at the selected analysis time point t to perform ROC analysis.")
          } else NULL)
      },

      .clearCompRisksResults = function() {
          self$results$compRisksSection$cifSummaryTable$deleteRows()
          self$results$compRisksSection$cifPlot$setState(NULL)
          self$results$compRisksSection$grayTestTable$deleteRows()
          self$results$compRisksSection$fineGrayTable$deleteRows()
          self$results$compRisksSection$fineGrayTable$setRefs(c("survival", "finegray1999"))
          self$results$compRisksSection$fineGrayTable$setNote("rcs_coef_note", NULL)
          fgRiskTable <- private$.getOptionalChild(self$results$compRisksSection, "fgRiskTable")
          if (!is.null(fgRiskTable)) {
              fgRiskTable$deleteRows()
          }
          fgRcsTable <- private$.getOptionalChild(self$results$compRisksSection, "fgRcsTable")
          if (!is.null(fgRcsTable)) fgRcsTable$deleteRows()
          fgRcsPlots <- private$.getOptionalChild(self$results$compRisksSection, "fgRcsPlots")
          if (!is.null(fgRcsPlots)) fgRcsPlots$clear()
      },

      .kmPlot = function(image, ggtheme, theme, ...) {
          state <- image$state
          if (is.null(state) || is.null(state$df)) return(FALSE)

          df <- state$df
          group_var <- state$group_var
          time_var <- state$time_var

          km_type <- self$options$kmType
          if (km_type == "hazard") km_type <- "cumhaz"

          y_var <- if (km_type == "cumhaz") "cumhaz" else "surv"
          y_label <- if (km_type == "cumhaz") .("Cumulative hazard") else .("Survival probability")

          if (!is.null(group_var)) {
              p <- ggplot2::ggplot(df, ggplot2::aes_string(x = "time", y = y_var, color = "strata"))
          } else {
              p <- ggplot2::ggplot(df, ggplot2::aes_string(x = "time", y = y_var))
          }

          if (self$options$kmCI) {
              make_step_ribbon <- function(d) {
                  do.call(rbind, lapply(split(d, d$strata), function(subd) {
                      n <- nrow(subd)
                      if (n <= 1) return(subd)
                      idx <- rep(1:n, each = 2)
                      res <- subd[idx, ]
                      res$time <- c(subd$time[1], rep(subd$time[2:n], each = 2), subd$time[n])[1:nrow(res)]
                      res
                  }))
              }
              ribbon_df <- make_step_ribbon(df)
              if (!is.null(group_var)) {
                  p <- p + ggplot2::geom_ribbon(data = ribbon_df, ggplot2::aes_string(ymin = "lower", ymax = "upper", fill = "strata"), alpha = 0.2, linetype = 0)
              } else {
                  p <- p + ggplot2::geom_ribbon(data = ribbon_df, ggplot2::aes_string(ymin = "lower", ymax = "upper"), alpha = 0.2, linetype = 0, fill = "grey50")
              }
          }

          p <- p + ggplot2::geom_step(linewidth = 0.8)

          cens_df <- df[df$n.censor > 0, ]
          if (nrow(cens_df) > 0) {
              if (!is.null(group_var)) {
                  p <- p + ggplot2::geom_point(data = cens_df, ggplot2::aes_string(x = "time", y = y_var, color = "strata"), shape = 3, size = 2)
              } else {
                  p <- p + ggplot2::geom_point(data = cens_df, ggplot2::aes_string(x = "time", y = y_var), shape = 3, size = 2)
              }
          }

          p <- p + ggplot2::labs(
              x = if (!is.null(time_var)) time_var else self$options$elapsed,
              y = y_label,
              color = group_var,
              fill = group_var
          )

          limit_time <- self$options$kmMaxTime
          if (!is.null(limit_time) && length(limit_time) > 0) {
              limit_val <- suppressWarnings(as.numeric(limit_time))
              if (!is.na(limit_val) && limit_val > 0) {
                  p <- p + ggplot2::coord_cartesian(xlim = c(0, limit_val))
              }
          }

          p <- p + ggtheme + ggplot2::theme(legend.position = "bottom")
          print(p)
          return(TRUE)
      },

      .getSrvThemeInfo = function(theme, ggtheme) {
          fg <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L) theme$color[1] else "#333333"
          pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
          ggtheme_obj <- if (is.null(ggtheme)) {
              ggplot2::theme_bw()
          } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
              ggtheme[[1]]
          } else {
              ggtheme
          }
          main_col <- jmvcore::colorPalette(n = 1L, pal = pal_theme, type = "fill")[1]
          ref_col <- ggplot2::alpha(fg, 0.65)
          list(fg = fg, main_col = main_col, ref_col = ref_col, ggtheme_obj = ggtheme_obj)
      },

      .coxForestPlot = function(image, ggtheme, theme, ...) {
          state <- image$state
          if (is.null(state) || is.null(state$coef_df)) return(FALSE)
          coef_df <- state$coef_df
          if (nrow(coef_df) == 0) return(FALSE)

          tinfo <- private$.getSrvThemeInfo(theme, ggtheme)

          p <- ggplot2::ggplot(coef_df, ggplot2::aes(x = stats::reorder(var, coef), y = hr)) +
              ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = tinfo$ref_col, linewidth = 0.8) +
              ggplot2::geom_errorbar(ggplot2::aes(ymin = lower, ymax = upper), width = 0.2, color = tinfo$main_col, linewidth = 0.8) +
              ggplot2::geom_point(color = tinfo$main_col, size = 3) +
              ggplot2::coord_flip() +
              ggplot2::labs(
                  title = .("Hazard Ratios (95% CI)"),
                  x = .("Covariates"),
                  y = .("Hazard Ratio")
              ) +
              tinfo$ggtheme_obj

          print(p)
          return(TRUE)
      },

      .schoenfeldPlot = function(image, ggtheme, theme, ...) {
          state <- image$state
          if (is.null(state) || is.null(state$pts) || is.null(state$smooth)) return(FALSE)

          pts_df <- state$pts
          smooth_df <- state$smooth
          var_name <- if (!is.null(state$var_name)) state$var_name else image$key
          tinfo <- private$.getSrvThemeInfo(theme, ggtheme)

          p <- ggplot2::ggplot(pts_df, ggplot2::aes(x = time, y = resid)) +
              ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = tinfo$ref_col, linewidth = 0.8) +
              ggplot2::geom_ribbon(data = smooth_df, ggplot2::aes(x = time, y = yhat, ymin = ylow, ymax = yup), fill = tinfo$main_col, alpha = 0.2) +
              ggplot2::geom_line(data = smooth_df, ggplot2::aes(x = time, y = yhat), color = tinfo$main_col, linewidth = 1.2) +
              ggplot2::geom_point(color = tinfo$main_col, alpha = 0.45, size = 1.8) +
              ggplot2::labs(
                  x = self$options$elapsed,
                  y = jmvcore::format(.("Beta(t) for {var}"), var = var_name),
                  title = jmvcore::format(.("Schoenfeld residuals – {var}"), var = var_name)
              ) +
              tinfo$ggtheme_obj +
              ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 12))

          print(p)
          return(TRUE)
      },

      .coxRcsPlot = function(image, ggtheme, theme, ...) {
          .renderRcsPlot(
              image = image,
              ggtheme = ggtheme,
              theme = theme,
              options = self$options
          )
      },

      .fgRcsPlot = function(image, ggtheme, theme, ...) {
          .renderRcsPlot(
              image = image,
              ggtheme = ggtheme,
              theme = theme,
              options = self$options
          )
      },

      .rocPlot = function(image, ggtheme, theme, ...) {
          roc_list <- image$state
          if (is.null(roc_list) || length(roc_list) == 0) return(FALSE)

          # Set explicit margins to ensure proper spacing and prevent title overlap
          op <- par(mar = c(5, 5, 4.5, 2))
          on.exit(par(op))

          n_preds <- length(roc_list)
          pal <- self$options$palBrewer
          cols <- jmvcore::colorPalette(n = n_preds, theme$palette, type = "fill")
          if (pal != "none") {
              cols <- RColorBrewer::brewer.pal(n = max(3, n_preds), name = pal)[1:n_preds]
          }

          add <- FALSE
          for (i in seq_along(roc_list)) {
              item <- roc_list[[i]]
              roc_obj <- item$roc
              cutoff <- item$cutoff
              has_cutoff <- !is.null(cutoff) && !is.na(cutoff)

              if (self$options$rocCI && has_cutoff) {
                  if (is.null(roc_obj$ci) && !is.null(item$ci)) {
                      roc_obj$ci <- item$ci
                  }
              } else {
                  roc_obj$ci <- NULL
              }

              pROC::plot.roc(
                  roc_obj,
                  col = cols[i],
                  add = add,
                  main = if (!add) jmvcore::format(.("Time-dependent ROC Curves (t = {time})"), time = roc_list[[1]]$time) else NULL,
                  cex.main = 1.3,
                  cex.lab = 1.4,
                  cex.axis = 1.4,
                  lwd = 3,
                  legacy.axes = TRUE,
                  xlab = .("1 – Specificity"),
                  ylab = .("Sensitivity"),
                  grid = !add,
                  print.thres = has_cutoff,
                  print.thres.col = cols[i],
                  print.thres.pch = 19,
                  print.thres.cex = 1.3,
                  print.thres.pattern = "%.2f (%.3f, %.3f)",
                  print.thres.best.method = "youden",
                  ci = (self$options$rocCI && has_cutoff && !is.null(roc_obj$ci)),
                  ci.col = cols[i],
                  ci.type = "bars"
              )
              add <- TRUE
          }

          leg_labels <- sapply(roc_list, function(x) jmvcore::format(.("{pred} (AUC = {auc})"), pred = x$pred, auc = sprintf("%.3f", as.numeric(x$roc$auc))))
          legend(
              "bottomright",
              legend = leg_labels,
              col = cols,
              lwd = 3,
              cex = 1.0,
              bty = "o",
              bg = "white"
          )

          return(TRUE)
      },

      .adjPlot = function(image, ggtheme, theme, ...) {
          state <- image$state
          if (is.null(state)) return(FALSE)

          curves <- state$curves
          levels_z <- state$levels
          exp_var <- state$exp_var
          time_var <- state$time_var
          has_ci <- state$has_ci
          is_cif <- identical(state$mode, "cif")

          if (is.null(curves) || length(curves) == 0) return(FALSE)

          df_list <- list()
          for (z in levels_z) {
              c_info <- curves[[z]]
              if (is.null(c_info)) next
              y_vals <- if (is_cif && !is.null(c_info$cif)) c_info$cif else c_info$surv
              if (is.null(y_vals)) next
              df_z <- data.frame(
                  time  = c_info$times,
                  y_val = y_vals,
                  group = factor(z, levels = levels_z)
              )
              if (has_ci && !is.null(c_info$lower) && !is.null(c_info$upper)) {
                  df_z$lower <- c_info$lower
                  df_z$upper <- c_info$upper
              }
              df_list[[z]] <- df_z
          }
          if (length(df_list) == 0L) return(FALSE)
          plot_df <- do.call(rbind, df_list)

          p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = time, y = y_val, color = group, group = group))

          if (has_ci && "lower" %in% names(plot_df)) {
              p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, fill = group),
                                            alpha = 0.2, linetype = 0)
          }

          y_label <- if (is_cif) {
              jmvcore::format(.("Adjusted Cumulative Incidence ({cause})"), cause = state$event_val)
          } else {
              .("Adjusted Survival Probability")
          }

          p <- p + ggplot2::geom_step(linewidth = 0.8) +
              ggplot2::scale_y_continuous(
                  labels = scales::percent_format(),
                  expand = c(0.01, 0.01)
              ) +
              ggplot2::labs(
                  x = time_var,
                  y = y_label,
                  color = exp_var,
                  fill = exp_var
              )

          limit_time <- self$options$kmMaxTime
          xlim_use <- NULL
          if (!is.null(limit_time) && length(limit_time) > 0) {
              limit_val <- suppressWarnings(as.numeric(limit_time))
              if (!is.na(limit_val) && limit_val > 0) {
                  xlim_use <- c(0, limit_val)
              }
          }
          if (is_cif) {
              upper_vals <- if ("upper" %in% names(plot_df)) c(plot_df$y_val, plot_df$upper) else plot_df$y_val
              max_y <- suppressWarnings(max(upper_vals, na.rm = TRUE))
              ylim_use <- if (is.finite(max_y) && max_y > 0) c(0, min(1, max(0.05, max_y * 1.08))) else c(0, 1)
          } else {
              ylim_use <- c(0, 1)
          }
          if (!is.null(xlim_use)) {
              p <- p + ggplot2::coord_cartesian(xlim = xlim_use, ylim = ylim_use)
          } else {
              p <- p + ggplot2::coord_cartesian(ylim = ylim_use)
          }

          tinfo <- private$.getSrvThemeInfo(theme, ggtheme)
          p <- p + tinfo$ggtheme_obj + ggplot2::theme(legend.position = "bottom")
          print(p)
          return(TRUE)
      },

      .errorCheck = function(dat) {
          # Verification helper
          time_var <- self$options$elapsed
          status_var <- self$options$status

          if (!is.numeric(dat[[time_var]])) {
              jmvcore::reject(.("Time variable must be numeric."))
          }

          status_col <- dat[[status_var]]
          if (!is.numeric(status_col) && !is.factor(status_col) && !is.character(status_col)) {
              jmvcore::reject(.("Status variable must be factor, character, or numeric."))
          }

          tstart_var <- self$options$tstart
          if (!is.null(tstart_var) && tstart_var != "" && tstart_var %in% names(dat)) {
              if (!is.numeric(dat[[tstart_var]])) {
                  jmvcore::reject(.("Entry / Start time variable must be numeric."))
              }
              valid_times <- !is.na(dat[[tstart_var]]) & !is.na(dat[[time_var]])
              if (any(dat[[tstart_var]][valid_times] < 0)) {
                  jmvcore::reject(.("Entry / Start time must be non-negative (>= 0)."))
              }
              if (any(dat[[tstart_var]][valid_times] >= dat[[time_var]][valid_times])) {
                  jmvcore::reject(.("Entry / Start time must be strictly less than elapsed time (start < stop)."))
              }
          }
      },

      .resolveCompRisksLevels = function(status_col) {
          if (is.character(status_col)) {
              status_col <- as.factor(status_col)
          }
          status_present <- if (is.factor(status_col)) droplevels(status_col) else status_col
          unique_vals <- if (is.factor(status_present)) levels(status_present) else sort(unique(stats::na.omit(status_present)))
          unique_vals_chr <- as.character(unique_vals)

          if (length(unique_vals_chr) < 2) {
              private$.clearCompRisksResults()
              self$results$insert(1, jmvcore::Notice$new(self$options, name="compRisksStatusLevels",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::.("Status variable must have at least two distinct values for Competing Risks analysis.")))
              return(list(ok = FALSE))
          }

          comp_censor_opt <- self$options$compCensor
          comp_event_opt <- self$options$compEvent
          censor_val <- if (!is.null(comp_censor_opt) && comp_censor_opt != "") as.character(comp_censor_opt) else NULL
          event_val <- if (!is.null(comp_event_opt) && comp_event_opt != "") as.character(comp_event_opt) else NULL

          if (is.null(censor_val) || is.null(event_val) || censor_val == event_val ||
              !(censor_val %in% unique_vals_chr) || !(event_val %in% unique_vals_chr)) {
              auto_event <- if (!is.null(self$options$statusEvent) && self$options$statusEvent != "" && as.character(self$options$statusEvent) %in% unique_vals_chr) {
                  as.character(self$options$statusEvent)
              } else if (length(unique_vals_chr) >= 2) {
                  unique_vals_chr[2]
              } else {
                  unique_vals_chr[1]
              }
              auto_censor <- setdiff(unique_vals_chr, auto_event)[1]

              if (!is.na(auto_censor) && auto_event != auto_censor) {
                  event_val <- auto_event
                  censor_val <- auto_censor
                  self$results$insert(1, jmvcore::Notice$new(self$options, name="compRisksAutoLevels",
                      type=jmvcore::NoticeType$INFO,
                      content=jmvcore::format(.("Competing risks levels were automatically assigned: Event of interest = '{event}', Censored level = '{censor}'."),
                                              event = event_val, censor = censor_val)))
              } else {
                  private$.clearCompRisksResults()
                  self$results$insert(1, jmvcore::Notice$new(self$options, name="compRisksLevelNotice",
                      type=jmvcore::NoticeType$WARNING,
                      content=jmvcore::.("Choose different levels for the censoring code and the event of interest.")))
                  return(list(ok = FALSE))
              }
          }

          list(
              ok = TRUE,
              status_col = status_col,
              censor_val = censor_val,
              event_val = event_val,
              comp_vals = setdiff(unique_vals_chr, c(as.character(censor_val), as.character(event_val)))
          )
      },

      .recodeCompRisksStatus = function(status_col, censor_val, event_val, comp_vals) {
          status_chr <- as.character(status_col)
          event_coded <- character(length(status_chr))
          is_censor <- status_chr == as.character(censor_val)
          is_event <- status_chr == as.character(event_val)

          event_coded[is_censor] <- "censor"
          event_coded[is_event] <- as.character(event_val)
          for (cv in comp_vals) {
              event_coded[status_chr == cv] <- cv
          }
          event_coded[!is_censor & !is_event & !(status_chr %in% comp_vals)] <- NA_character_

          factor(event_coded, levels = c("censor", as.character(event_val), comp_vals))
      },

      .populateCifTable = function(cif_fit, dat_comp, causes, comp_vals) {
          cifTable <- self$results$compRisksSection$cifSummaryTable
          cifTable$deleteRows()
          if (!self$options$showCifTable || inherits(cif_fit, "try-error")) return()

          limit_time <- self$options$kmMaxTime
          has_limit <- !is.null(limit_time) && length(limit_time) > 0 && as.numeric(limit_time) > 0
          t_eval <- if (has_limit) as.numeric(limit_time) else max(dat_comp$..time, na.rm = TRUE)

          cifTable$setNote("single_cause", if (length(comp_vals) == 0) {
              .("Status variable has only one event type; cumulative incidence is equal to 1 – KM survival.")
          } else NULL)

          extract_at_eval <- function(abs_indices, st_times, col_idx) {
              idx_match <- which(st_times <= t_eval)
              if (length(idx_match) == 0) {
                  return(list(cif = 0, se = 0, lower = 0, upper = 0))
              }
              best_idx <- abs_indices[max(idx_match)]
              list(
                  cif   = cif_fit$pstate[best_idx, col_idx],
                  se    = cif_fit$std.err[best_idx, col_idx],
                  lower = if (!is.null(cif_fit$lower)) cif_fit$lower[best_idx, col_idx] else NA_real_,
                  upper = if (!is.null(cif_fit$upper)) cif_fit$upper[best_idx, col_idx] else NA_real_
              )
          }

          for (cause in causes) {
              col_idx <- which(cif_fit$states == cause)
              if (length(col_idx) == 0) next

              if (!is.null(cif_fit$strata)) {
                  strata_names <- names(cif_fit$strata)
                  strata_ends <- cumsum(cif_fit$strata)
                  strata_starts <- c(1, strata_ends[-length(strata_ends)] + 1)

                  for (si in seq_along(strata_names)) {
                      grp_name <- gsub("^.*=", "", strata_names[si])
                      st_range <- strata_starts[si]:strata_ends[si]
                      vals <- extract_at_eval(st_range, cif_fit$time[st_range], col_idx)
                      n_ev <- sum(dat_comp$..comp_event == cause & dat_comp$..group == grp_name, na.rm = TRUE)
                      cifTable$addRow(rowKey = paste0(cause, "_", grp_name), values = list(
                          group = grp_name, cause = cause,
                          n = as.integer(cif_fit$n[si]), events = as.integer(n_ev),
                          cif = vals$cif, se = vals$se, lower = vals$lower, upper = vals$upper
                      ))
                  }
              } else {
                  abs_indices <- seq_along(cif_fit$time)
                  vals <- extract_at_eval(abs_indices, cif_fit$time, col_idx)
                  n_ev <- sum(dat_comp$..comp_event == cause, na.rm = TRUE)
                  cifTable$addRow(rowKey = paste0(cause, "_All"), values = list(
                      group = jmvcore::.("All"), cause = cause,
                      n = as.integer(sum(cif_fit$n)), events = as.integer(n_ev),
                      cif = vals$cif, se = vals$se, lower = vals$lower, upper = vals$upper
                  ))
              }
          }
      },

      .populateCifPlot = function(cif_fit, causes, group_var, time_var) {
          if (!self$options$showCifPlot || inherits(cif_fit, "try-error")) {
              self$results$compRisksSection$cifPlot$setState(NULL)
              return()
          }

          states <- cif_fit$states
          clean_strata <- if (!is.null(cif_fit$strata)) {
              gsub("^.*=", "", rep(names(cif_fit$strata), cif_fit$strata))
          } else {
              rep("All", length(cif_fit$time))
          }

          plot_rows <- list()
          for (st in causes) {
              col_idx <- which(states == st)
              if (length(col_idx) == 0) next
              plot_rows[[st]] <- data.frame(
                  time  = cif_fit$time,
                  cif   = cif_fit$pstate[, col_idx],
                  lower = if (!is.null(cif_fit$lower)) cif_fit$lower[, col_idx] else NA_real_,
                  upper = if (!is.null(cif_fit$upper)) cif_fit$upper[, col_idx] else NA_real_,
                  cause = st,
                  group = clean_strata,
                  stringsAsFactors = FALSE
              )
          }

          if (length(plot_rows) == 0) {
              self$results$compRisksSection$cifPlot$setState(NULL)
              return()
          }

          plot_data <- do.call(rbind, plot_rows)
          zero_rows <- expand.grid(time = 0, cause = causes, group = unique(clean_strata), stringsAsFactors = FALSE)
          zero_rows$cif <- 0
          zero_rows$lower <- 0
          zero_rows$upper <- 0

          full_plot_data <- rbind(zero_rows, plot_data)
          full_plot_data <- full_plot_data[order(full_plot_data$cause, full_plot_data$group, full_plot_data$time), ]
          self$results$compRisksSection$cifPlot$setState(list(
              plot_data = full_plot_data, causes = causes, group_var = group_var, time_var = time_var
          ))
      },

      .populateGraysTestTable = function(dat_comp, causes, group_var, has_tstart) {
          grayTable <- self$results$compRisksSection$grayTestTable
          grayTable$deleteRows()
          if (!self$options$showGrayTest) return()

          if (has_tstart) {
              grayTable$setNote("tstart_note", .("Gray's test is not supported for counting-process / delayed entry data (start time specified)."))
              return()
          }
          grayTable$setNote("tstart_note", NULL)

          if (is.null(group_var)) {
              grayTable$setNote("no_grp", .("A grouping variable with at least 2 levels is required for Gray's test."))
              return()
          }
          if (length(unique(stats::na.omit(dat_comp$..group))) < 2) {
              grayTable$setNote("few_grp", .("Grouping variable must have at least 2 levels for Gray's test."))
              return()
          }
          grayTable$setNote("no_grp", NULL)
          grayTable$setNote("few_grp", NULL)

          for (cause in causes) {
              status_012 <- ifelse(dat_comp$..comp_event == cause, 1L,
                            ifelse(dat_comp$..comp_event == "censor", 0L, 2L))
              gt <- private$.graysTest(dat_comp$..time, status_012, dat_comp$..group)
              grayTable$addRow(rowKey = as.character(cause), values = list(
                  cause = as.character(cause), stat = gt$statistic, df = gt$df, p = gt$p.value
              ))
          }
      },

      .populateFgRiskTable = function(dat_fg, group_var, target_etype, comp_vals, has_tstart, has_cluster) {
          fgRiskTable <- private$.getOptionalChild(self$results$compRisksSection, "fgRiskTable")
          if (is.null(fgRiskTable)) return()
          show_fg_risk <- if ("showFgRiskTable" %in% names(self$options)) isTRUE(self$options$showFgRiskTable) else TRUE
          if (!show_fg_risk) {
              fgRiskTable$deleteRows()
              return()
          }
          max_time <- max(dat_fg$..time, na.rm = TRUE)
          time_points <- private$.getRiskTimePoints(max_time)
          group_col <- if (!is.null(group_var) && "..group" %in% names(dat_fg)) dat_fg$..group else NULL
          rows_df <- private$.computeRiskTableRows(
              dat_sub = dat_fg,
              time_points = time_points,
              group_col = group_col,
              has_tstart = has_tstart,
              has_cluster = has_cluster,
              comp_mode = TRUE,
              event_val = target_etype,
              comp_vals = comp_vals
          )
          private$.fillRiskTable(fgRiskTable, rows_df, comp_mode = TRUE, event_col_title = .("Target Events"))
      },

      .populateFineGrayTable = function(dat_comp, event_val, comp_vals, group_var, covs, has_tstart, has_cluster, subject_id_var, rcs_vars = character(0), rcs_k = 4L) {
          fgTable <- self$results$compRisksSection$fineGrayTable
          fgTable$deleteRows()
          fgTable$setNote("rcs_coef_note", NULL)
          fgRiskTable <- private$.getOptionalChild(self$results$compRisksSection, "fgRiskTable")
          if (!is.null(fgRiskTable)) {
              fgRiskTable$deleteRows()
          }
          fgRcsTable <- private$.getOptionalChild(self$results$compRisksSection, "fgRcsTable")
          if (!is.null(fgRcsTable)) fgRcsTable$deleteRows()
          fgRcsPlots <- private$.getOptionalChild(self$results$compRisksSection, "fgRcsPlots")
          if (!is.null(fgRcsPlots)) fgRcsPlots$clear()
          if (!self$options$showFineGray) return()

          if (length(covs) == 0L && is.null(group_var)) {
              fgTable$setNote("no_preds", .("At least one predictor (group or covariate) is required for Fine-Gray regression."))
              return()
          }
          fgTable$setNote("no_preds", NULL)

          target_etype <- as.character(event_val)
          if (sum(dat_comp$..comp_event == target_etype, na.rm = TRUE) == 0) {
              fgTable$setNote("no_events", .("No events of the target cause observed for Fine-Gray regression."))
              return()
          }
          fgTable$setNote("no_events", NULL)

          if (has_tstart && !has_cluster) {
              fg_warn_msg <- .("Fine-Gray regression with Entry time (left-truncation) was run without Subject ID. Each interval row is treated as an independent subject in the censoring distribution; specify Subject ID for longitudinal multi-row subjects.")
              if (!("fgEntryNoIdWarn" %in% names(self$results))) {
                  self$results$insert(1, jmvcore::Notice$new(self$options,
                      name = "fgEntryNoIdWarn", type = jmvcore::NoticeType$WARNING, content = fg_warn_msg))
              } else {
                  self$results$get("fgEntryNoIdWarn")$setContent(fg_warn_msg)
              }
          }

          fg_raw_vars <- c("..time", "..comp_event")
          if (!is.null(group_var)) fg_raw_vars <- c(fg_raw_vars, group_var)
          if (length(covs) > 0L) fg_raw_vars <- c(fg_raw_vars, covs)
          if (has_tstart) fg_raw_vars <- c(fg_raw_vars, "..tstart")
          if (has_cluster) fg_raw_vars <- c(fg_raw_vars, "..cluster")
          dat_fg_clean <- stats::na.omit(dat_comp[, unique(fg_raw_vars), drop = FALSE])
          if (nrow(dat_fg_clean) == 0L) return()

          fg_knot_df <- if (has_cluster && anyDuplicated(dat_fg_clean$..cluster) > 0L) {
              dat_fg_clean[!duplicated(dat_fg_clean$..cluster), , drop = FALSE]
          } else {
              dat_fg_clean
          }

          pred_info <- private$.buildPredictorVars(
              dat_fg_clean,
              group_var,
              covs,
              rcs_vars = rcs_vars,
              rcs_k = rcs_k,
              knot_df = fg_knot_df
          )
          dat_fg <- pred_info$dat
          terms <- pred_info$terms
          lin_covs <- pred_info$lin_covs
          rcs_spec <- pred_info$rcs_spec
          rcs_all_cols <- rcs_spec$all_cols

          if (length(rcs_spec$warnings) > 0L) {
              for (w_i in seq_along(rcs_spec$warnings)) {
                  self$results$insert(1, jmvcore::Notice$new(
                      self$options,
                      name = paste0("fgRcsWarn_", w_i),
                      type = jmvcore::NoticeType$WARNING,
                      content = rcs_spec$warnings[w_i]
                  ))
              }
          }

          if (length(terms) == 0L) {
              fgTable$setNote("no_preds", .("At least one predictor (group or covariate) is required for Fine-Gray regression."))
              return()
          }

          fg_vars <- c("..time", "..comp_event", terms)
          if (has_tstart) fg_vars <- c(fg_vars, "..tstart")
          if (has_cluster) fg_vars <- c(fg_vars, "..cluster")
          dat_fg <- stats::na.omit(dat_fg[, fg_vars, drop = FALSE])
          dat_fg$..subjid <- if (has_cluster) dat_fg$..cluster else seq_len(nrow(dat_fg))

          surv_fg_str <- if (has_tstart) "survival::Surv(..tstart, ..time, ..comp_event)" else "survival::Surv(..time, ..comp_event)"
          fg_formula <- stats::as.formula(paste(surv_fg_str, "~", paste(c(terms, "..subjid"), collapse = " + ")))
          pdata <- try(survival::finegray(fg_formula, data = dat_fg, etype = target_etype, id = ..subjid), silent = TRUE)
          if (inherits(pdata, "try-error")) {
              self$results$insert(1, jmvcore::Notice$new(self$options, name="finegrayError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Data weighting for Fine-Gray model failed: {reason}"), reason = jmvcore::extractErrorMessage(pdata))))
              return()
          }

          cox_formula <- stats::as.formula(paste("survival::Surv(fgstart, fgstop, fgstatus) ~", paste(terms, collapse = " + ")))
          fg_fit <- try(survival::coxph(cox_formula, weight = fgwt, data = pdata, id = ..subjid), silent = TRUE)
          if (inherits(fg_fit, "try-error")) {
              self$results$insert(1, jmvcore::Notice$new(self$options, name="fgFitError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Fine-Gray model fitting failed to converge: {reason}"), reason = jmvcore::extractErrorMessage(fg_fit))))
              return()
          }

          s_fg <- summary(fg_fit)
          coef_mat <- s_fg$coefficients
          conf_mat <- s_fg$conf.int
          se_col <- if ("robust se" %in% colnames(coef_mat)) "robust se" else if ("se(coef)" %in% colnames(coef_mat)) "se(coef)" else 2
          z_col <- if ("z" %in% colnames(coef_mat)) "z" else if ("t" %in% colnames(coef_mat)) "t" else 3
          p_col <- if ("Pr(>|z|)" %in% colnames(coef_mat)) "Pr(>|z|)" else if ("Pr(>|t|)" %in% colnames(coef_mat)) "Pr(>|t|)" else ncol(coef_mat)

          for (i in seq_len(nrow(coef_mat))) {
              row_v <- rownames(coef_mat)[i]
              shr_lower <- if ("lower .95" %in% colnames(conf_mat)) conf_mat[i, "lower .95"] else conf_mat[i, 3]
              shr_upper <- if ("upper .95" %in% colnames(conf_mat)) conf_mat[i, "upper .95"] else conf_mat[i, 4]
              fgTable$addRow(rowKey = row_v, values = list(
                  var      = private$.cleanModelVarName(row_v, group_var, lin_covs, rcs_spec = rcs_spec),
                  coef     = as.numeric(coef_mat[i, "coef"]),
                  se       = as.numeric(coef_mat[i, se_col]),
                  z        = as.numeric(coef_mat[i, z_col]),
                  p        = as.numeric(coef_mat[i, p_col]),
                  shr      = as.numeric(conf_mat[i, "exp(coef)"]),
                  shrLower = as.numeric(shr_lower),
                  shrUpper = as.numeric(shr_upper)
              ))
          }

          fgTable$setRefs(if (length(rcs_all_cols) > 0L) c("survival", "finegray1999", "harrell2015") else c("survival", "finegray1999"))
          fgTable$setNote("cluster_note", if (has_cluster) {
              jmvcore::format(.("Standard errors and confidence intervals are adjusted for clustering by {var} (Huber-White robust sandwich estimator)."), var = subject_id_var)
          } else if (has_tstart) {
              jmvcore::.("Standard errors and confidence intervals are computed using the Huber-White robust sandwich estimator per interval (Subject ID was not specified).")
          } else {
              jmvcore::.("Standard errors and confidence intervals are computed using the Huber-White robust sandwich estimator grouped by subject.")
          })
          fgTable$setNote("firth_na_note", if (isTRUE(self$options$coxFirth)) {
              jmvcore::.("Firth's penalized likelihood is not applicable to Fine-Gray competing risks models; standard subdistribution hazard regression was used.")
          } else NULL)
          fgTable$setNote("cp_note", if (has_tstart) jmvcore::.("Counting process formulation with left-truncation (tstart, elapsed).") else NULL)
          fgTable$setNote("rcs_coef_note", if (length(rcs_all_cols) > 0L) jmvcore::.("Restricted cubic spline basis coefficients represent truncated cubic power transformations (Harrell, 2015). Evaluate overall significance, non-linearity, and subdistribution hazard ratios via the Fine-Gray Restricted Cubic Splines table and Dose-Response Curve(s).") else NULL)

          if (!is.null(s_fg$waldtest)) {
              fgTable$setNote("wald_note", jmvcore::format(
                  .("Model fit (Wald test): \u03c7\u00b2 = {stat}, df = {df}, p = {p}; Events of interest = {nev}"),
                  stat = sprintf("%.2f", s_fg$waldtest["test"]),
                  df = as.integer(s_fg$waldtest["df"]),
                  p = format.pval(s_fg$waldtest["pvalue"], eps = 0.001),
                  nev = s_fg$nevent
              ))
          }

          subj_obs_fg <- list()
          for (v in names(rcs_spec$items)) {
              subj_obs_fg[[v]] <- as.numeric(fg_knot_df[[v]][is.finite(fg_knot_df[[v]])])
          }
          private$.last_fg_rcs_summaries <- private$.populateSrvRcsSection(
              rcs_table = fgRcsTable,
              rcs_plots = fgRcsPlots,
              rcs_spec = rcs_spec,
              rcs_vars = rcs_vars,
              coef_vec = stats::coef(fg_fit),
              vcov_mat = stats::vcov(fg_fit),
              ratio_label = "sHR",
              model_label = .("Fine-Gray Competing Risks"),
              subject_obs_map = subj_obs_fg
          )

          private$.populateFgRiskTable(dat_fg, group_var, target_etype, comp_vals, has_tstart, has_cluster)
      },

      .runCompetingRisks = function(dat, time_var, tstart_var, status_var, subject_id_var, group_var, covs, has_tstart, has_cluster, rcs_vars = character(0), rcs_k = 4L) {
          lvls <- private$.resolveCompRisksLevels(dat[[status_var]])
          if (!isTRUE(lvls$ok)) return()

          dat$..comp_event <- private$.recodeCompRisksStatus(lvls$status_col, lvls$censor_val, lvls$event_val, lvls$comp_vals)
          if (!is.null(group_var)) {
              dat$..group <- as.factor(dat[[group_var]])
          }

          valid_comp <- !is.na(dat$..time) & !is.na(dat$..comp_event)
          if (has_tstart) valid_comp <- valid_comp & !is.na(dat$..tstart)
          if (has_cluster) valid_comp <- valid_comp & !is.na(dat$..cluster)
          if (!is.null(group_var)) valid_comp <- valid_comp & !is.na(dat$..group)
          dat_comp <- dat[valid_comp, ]
          if (nrow(dat_comp) == 0) return()

          surv_comp_str <- if (has_tstart) "survival::Surv(..tstart, ..time, ..comp_event)" else "survival::Surv(..time, ..comp_event)"
          cif_rhs <- if (!is.null(group_var)) "~ ..group" else "~ 1"
          cif_form <- stats::as.formula(paste(surv_comp_str, cif_rhs))
          cif_fit <- if (has_cluster) {
              try(survival::survfit(cif_form, data = dat_comp, id = ..cluster), silent = TRUE)
          } else {
              try(survival::survfit(cif_form, data = dat_comp), silent = TRUE)
          }
          if (inherits(cif_fit, "try-error")) {
              self$results$insert(1, jmvcore::Notice$new(self$options, name="cifFitError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Cumulative incidence (Aalen-Johansen) model fitting failed: {reason}"), reason = jmvcore::extractErrorMessage(cif_fit))))
          }

          causes <- if (!inherits(cif_fit, "try-error") && !is.null(cif_fit$states)) {
              cif_fit$states[cif_fit$states != "(s0)"]
          } else {
              c(as.character(lvls$event_val), lvls$comp_vals)
          }

          private$.populateCifTable(cif_fit, dat_comp, causes, lvls$comp_vals)
          private$.populateCifPlot(cif_fit, causes, group_var, time_var)
          private$.populateGraysTestTable(dat_comp, causes, group_var, has_tstart)
          private$.populateFineGrayTable(dat_comp, lvls$event_val, lvls$comp_vals, group_var, covs, has_tstart, has_cluster, subject_id_var, rcs_vars = rcs_vars, rcs_k = rcs_k)
      },

      .cifPlot = function(image, ggtheme, theme, ...) {
          state <- image$state
          if (is.null(state) || is.null(state$plot_data)) return(FALSE)

          full_plot_data <- state$plot_data
          causes <- state$causes
          group_var <- state$group_var
          time_var <- state$time_var
          has_ci <- self$options$cifCI

          if (nrow(full_plot_data) == 0) return(FALSE)

          limit_time <- self$options$kmMaxTime
          limit_val <- NULL
          if (!is.null(limit_time) && length(limit_time) > 0) {
              lv <- suppressWarnings(as.numeric(limit_time))
              if (!is.na(lv) && lv > 0) limit_val <- lv
          }
          if (!is.null(limit_val)) {
              full_plot_data <- full_plot_data[full_plot_data$time <= limit_val, ]
          }

          if (is.null(group_var)) {
              p <- ggplot2::ggplot(full_plot_data, ggplot2::aes(x = time, y = cif, color = cause, group = cause))
              if (has_ci) {
                  p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, fill = cause),
                                                alpha = 0.2, linetype = 0)
              }
              p <- p + ggplot2::geom_step(linewidth = 0.8) +
                  ggplot2::labs(
                      x = time_var,
                      y = .("Cumulative Incidence"),
                      color = .("Cause"),
                      fill = .("Cause")
                  )
          } else {
              p <- ggplot2::ggplot(full_plot_data, ggplot2::aes(x = time, y = cif, color = group, group = group))
              if (has_ci) {
                  p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, fill = group),
                                                alpha = 0.2, linetype = 0)
              }
              p <- p + ggplot2::geom_step(linewidth = 0.8) +
                  ggplot2::facet_wrap(~ cause) +
                  ggplot2::labs(
                      x = time_var,
                      y = .("Cumulative Incidence"),
                      color = group_var,
                      fill = group_var
                  )
          }

          p <- p + ggplot2::scale_y_continuous(
              labels = scales::percent_format(),
              expand = c(0.01, 0.01)
          )

          if (!is.null(limit_val)) {
              p <- p + ggplot2::coord_cartesian(xlim = c(0, limit_val))
          }

          p <- p + ggtheme + ggplot2::theme(legend.position = "bottom")
          print(p)
          return(TRUE)
      },

      .graysTest = function(time, status, group, rho = 0) {
          valid <- !is.na(time) & !is.na(status) & !is.na(group)
          time <- as.numeric(time[valid])
          status <- as.integer(status[valid])
          group <- droplevels(as.factor(group[valid]))

          groups <- levels(group)
          ng <- length(groups)
          if (ng < 2) {
              return(list(statistic = NA_real_, df = NA_integer_, p.value = NA_real_))
          }

          if (requireNamespace('cmprsk', quietly = TRUE)) {
              fit_c <- try(cmprsk::cuminc(ftime = time, fstatus = status, group = group, rho = rho), silent = TRUE)
              if (!inherits(fit_c, 'try-error') && !is.null(fit_c$Tests)) {
                  tests <- fit_c$Tests
                  idx <- which(rownames(tests) %in% c('1', 1))
                  if (length(idx) > 0) {
                      return(list(
                          statistic = as.numeric(tests[idx[1], 'stat']),
                          df = as.integer(tests[idx[1], 'df']),
                          p.value = as.numeric(tests[idx[1], 'pv'])
                      ))
                  }
              }
          }
          ig <- as.integer(group)
          no <- length(time)

          ord <- order(time)
          y <- time[ord]
          m <- status[ord]
          ig <- ig[ord]

          ng1 <- ng - 1
          s <- numeric(ng1)

          rs <- as.numeric(table(factor(ig, levels = 1:ng)))

          f1m <- numeric(ng)
          f1 <- numeric(ng)
          skmm <- rep(1.0, ng)
          skm <- rep(1.0, ng)
          v3 <- numeric(ng)
          v2 <- matrix(0.0, nrow = ng1, ncol = ng)
          c_mat <- matrix(0.0, nrow = ng, ncol = ng)
          a_mat <- matrix(0.0, nrow = ng, ncol = ng)
          v_packed <- numeric(ng * ng1 / 2)

          fm <- 0.0
          f <- 0.0

          ll <- 1
          while (ll <= no) {
              lu <- ll
              while (lu + 1 <= no && y[lu + 1] == y[ll]) {
                  lu <- lu + 1
              }

              d <- matrix(0L, nrow = 3, ncol = ng)
              for (i in ll:lu) {
                  j <- ig[i]
                  k <- m[i]
                  if (k >= 0 && k <= 2) {
                      d[k + 1, j] <- d[k + 1, j] + 1L
                  }
              }

              nd1 <- sum(d[2, ])
              nd2 <- sum(d[3, ])

              if (nd1 > 0 || nd2 > 0) {
                  tr <- 0.0
                  tq <- 0.0
                  for (i in 1:ng) {
                      if (rs[i] > 0) {
                          td <- d[2, i] + d[3, i]
                          skm[i] <- skmm[i] * (rs[i] - td) / rs[i]
                          f1[i] <- f1m[i] + (skmm[i] * d[2, i]) / rs[i]
                          tr <- tr + rs[i] / skmm[i]
                          tq <- tq + rs[i] * (1.0 - f1m[i]) / skmm[i]
                      }
                  }

                  f <- fm + nd1 / tr
                  fb <- (1.0 - fm)^rho

                  a_mat[,] <- 0.0
                  for (i in 1:ng) {
                      if (rs[i] > 0) {
                          t1 <- rs[i] / skmm[i]
                          a_mat[i, i] <- fb * t1 * (1.0 - t1 / tr)
                          if (a_mat[i, i] != 0.0 && (1.0 - fm) > 0) {
                              c_mat[i, i] <- c_mat[i, i] + a_mat[i, i] * nd1 / (tr * (1.0 - fm))
                          }
                          if (i + 1 <= ng) {
                              for (j in (i + 1):ng) {
                                  if (rs[j] > 0) {
                                      a_mat[i, j] <- -fb * t1 * rs[j] / (skmm[j] * tr)
                                      if (a_mat[i, j] != 0.0 && (1.0 - fm) > 0) {
                                          c_mat[i, j] <- c_mat[i, j] + a_mat[i, j] * nd1 / (tr * (1.0 - fm))
                                      }
                                  }
                              }
                          }
                      }
                  }

                  for (i in 2:ng) {
                      for (j in 1:(i - 1)) {
                          a_mat[i, j] <- a_mat[j, i]
                          c_mat[i, j] <- c_mat[j, i]
                      }
                  }

                  for (i in 1:ng1) {
                      if (rs[i] > 0 && tq > 0) {
                          s[i] <- s[i] + fb * (d[2, i] - nd1 * rs[i] * (1.0 - f1m[i]) / (skmm[i] * tq))
                      }
                  }

                  if (nd1 > 0) {
                      for (k in 1:ng) {
                          if (rs[k] > 0) {
                              t4 <- 1.0
                              if (skm[k] > 0) t4 <- 1.0 - (1.0 - f) / skm[k]
                              t5 <- 1.0
                              if (nd1 > 1) {
                                  denom <- tr * skmm[k] - 1.0
                                  if (denom > 0) t5 <- 1.0 - (nd1 - 1.0) / denom
                              }
                              t3 <- t5 * skmm[k] * nd1 / (tr * rs[k])
                              v3[k] <- v3[k] + t4 * t4 * t3
                              for (i in 1:ng1) {
                                  t1 <- a_mat[i, k] - t4 * c_mat[i, k]
                                  v2[i, k] <- v2[i, k] + t1 * t4 * t3
                                  for (j in 1:i) {
                                      l <- i * (i - 1) / 2 + j
                                      t2 <- a_mat[j, k] - t4 * c_mat[j, k]
                                      v_packed[l] <- v_packed[l] + t1 * t2 * t3
                                  }
                              }
                          }
                      }
                  }

                  if (nd2 > 0) {
                      for (k in 1:ng) {
                          if (skm[k] > 0 && d[3, k] > 0) {
                              t4 <- (1.0 - f) / skm[k]
                              t5 <- 1.0
                              if (d[3, k] > 1 && rs[k] > 1) {
                                  t5 <- 1.0 - (d[3, k] - 1.0) / (rs[k] - 1.0)
                              }
                              t6 <- rs[k]
                              t3 <- t5 * (skmm[k]^2 * d[3, k]) / (t6^2)
                              v3[k] <- v3[k] + t4 * t4 * t3
                              for (i in 1:ng1) {
                                  t1 <- t4 * c_mat[i, k]
                                  v2[i, k] <- v2[i, k] - t1 * t4 * t3
                                  for (j in 1:i) {
                                      l <- i * (i - 1) / 2 + j
                                      t2 <- t4 * c_mat[j, k]
                                      v_packed[l] <- v_packed[l] + t1 * t2 * t3
                                  }
                              }
                          }
                      }
                  }
              }

              for (i in ll:lu) {
                  j <- ig[i]
                  rs[j] <- rs[j] - 1
              }
              fm <- f
              for (i in 1:ng) {
                  f1m[i] <- f1[i]
                  skmm[i] <- skm[i]
              }

              ll <- lu + 1
          }

          for (i in 1:ng1) {
              for (j in 1:i) {
                  l <- i * (i - 1) / 2 + j
                  for (k in 1:ng) {
                      v_packed[l] <- v_packed[l] + c_mat[i, k] * c_mat[j, k] * v3[k] +
                                                   c_mat[i, k] * v2[j, k] +
                                                   c_mat[j, k] * v2[i, k]
                  }
              }
          }

          vs <- matrix(0.0, nrow = ng1, ncol = ng1)
          for (i in 1:ng1) {
              for (j in 1:i) {
                  l <- i * (i - 1) / 2 + j
                  vs[i, j] <- v_packed[l]
                  vs[j, i] <- v_packed[l]
              }
          }

          stat <- tryCatch({
              as.numeric(t(s) %*% solve(vs, s))
          }, error = function(e) {
              NA_real_
          })

          df <- ng1
          pval <- if (!is.na(stat) && stat >= 0) stats::pchisq(stat, df = df, lower.tail = FALSE) else NA_real_

          list(
              statistic = stat,
              df = df,
              p.value = pval
          )
      },

      .runTimeDepCox = function(dat, time_var, tstart_var, subject_id_var, group_var, covs, has_tstart, has_cluster) {
          timeDepTable <- self$results$coxSection$timeDepTable
          timeDepTable$deleteRows()

          if (isTRUE(self$options$coxFirth)) {
              timeDepTable$setNote('firth_na_note', jmvcore::.("Firth's penalized likelihood is not applicable to time-varying Cox models; standard Cox regression was used."))
          } else {
              timeDepTable$setNote('firth_na_note', NULL)
          }

          td_vars <- self$options$timeDepVars
          if (length(td_vars) == 0) {
              timeDepTable$setNote('no_vars', jmvcore::.("Please specify one or more covariates with time-varying effects."))
              return()
          }
          timeDepTable$setNote('no_vars', NULL)

          all_preds <- unique(c(if (!is.null(group_var)) group_var else character(0), covs, td_vars))
          all_preds <- intersect(all_preds, names(dat))

          if (length(all_preds) == 0) {
              timeDepTable$setNote('no_preds', jmvcore::.("No valid predictors found for time-varying Cox model."))
              return()
          }
          timeDepTable$setNote('no_preds', NULL)

          cols_needed <- c("..time", "..event", all_preds)
          if (has_tstart) cols_needed <- c(cols_needed, "..tstart")
          if (has_cluster) cols_needed <- c(cols_needed, "..cluster")

          dat_sub <- dat[stats::complete.cases(dat[, cols_needed, drop = FALSE]), ]
          if (nrow(dat_sub) == 0) {
              timeDepTable$setNote('no_data', jmvcore::.("No complete cases available for time-varying Cox model."))
              return()
          }
          timeDepTable$setNote('no_data', NULL)
          dat_sub <- droplevels(dat_sub)

          time_func_opt <- self$options$timeDepFunc
          if (time_func_opt == "linear") {
              tt_fun <- function(x, t, ...) x * t
              fn_suffix <- " \u00d7 t"
          } else {
              tt_fun <- function(x, t, ...) x * log(pmax(t, 1e-5))
              fn_suffix <- " \u00d7 log(t)"
          }

          terms <- c()
          clean_names_map <- list()
          var_idx <- 0

          for (pv in all_preds) {
              var_idx <- var_idx + 1
              col_data <- dat_sub[[pv]]
              is_td <- pv %in% td_vars

              if (is.factor(col_data) || is.character(col_data)) {
                  f_data <- droplevels(as.factor(col_data))
                  lvls <- levels(f_data)
                  if (length(lvls) < 2) next
                  ref_lvl <- lvls[1]

                  if (is_td) {
                      for (k in 2:length(lvls)) {
                          cur_lvl <- lvls[k]
                          dummy_col <- paste0("..td_d_", var_idx, "_", k)
                          dat_sub[[dummy_col]] <- as.numeric(f_data == cur_lvl)
                          terms <- c(terms, dummy_col, paste0("tt(", dummy_col, ")"))
                          clean_names_map[[dummy_col]] <- jmvcore::format(jmvcore::.("{var} ({cur} vs {ref})"), var = pv, cur = cur_lvl, ref = ref_lvl)
                          clean_names_map[[paste0("tt(", dummy_col, ")")]] <- paste0(jmvcore::format(jmvcore::.("{var} ({cur} vs {ref})"), var = pv, cur = cur_lvl, ref = ref_lvl), fn_suffix)
                      }
                  } else {
                      fact_col <- paste0("..td_f_", var_idx)
                      dat_sub[[fact_col]] <- f_data
                      terms <- c(terms, fact_col)
                      for (k in 2:length(lvls)) {
                          cur_lvl <- lvls[k]
                          clean_names_map[[paste0(fact_col, cur_lvl)]] <- jmvcore::format(jmvcore::.("{var} ({cur} vs {ref})"), var = pv, cur = cur_lvl, ref = ref_lvl)
                      }
                  }
              } else {
                  num_col <- paste0("..td_n_", var_idx)
                  dat_sub[[num_col]] <- as.numeric(col_data)
                  if (is_td) {
                      terms <- c(terms, num_col, paste0("tt(", num_col, ")"))
                      clean_names_map[[num_col]] <- jmvcore::format(jmvcore::.("{var} (baseline)"), var = pv)
                      clean_names_map[[paste0("tt(", num_col, ")")]] <- paste0(pv, fn_suffix)
                  } else {
                      terms <- c(terms, num_col)
                      clean_names_map[[num_col]] <- pv
                  }
              }
          }

          if (length(terms) == 0) {
              timeDepTable$setNote('no_preds', jmvcore::.("No valid predictors found for time-varying Cox model."))
              return()
          }

          surv_str <- if (has_tstart) {
              "survival::Surv(..tstart, ..time, ..event)"
          } else {
              "survival::Surv(..time, ..event)"
          }
          formula_str <- paste(surv_str, "~", paste(terms, collapse = " + "))
          cluster_arg <- if (has_cluster) dat_sub$..cluster else NULL

          td_fit <- try(survival::coxph(as.formula(formula_str), data = dat_sub, tt = tt_fun, cluster = cluster_arg, x = TRUE), silent = TRUE)

          if (inherits(td_fit, "try-error")) {
              err_msg <- as.character(attr(td_fit, "condition")$message)
              self$results$insert(1, jmvcore::Notice$new(self$options, name="tdFitError",
                  type=jmvcore::NoticeType$WARNING,
                  content=jmvcore::format(.("Time-varying effects model fitting failed to converge: {reason}"), reason = err_msg)))
              return()
          }

          s_td <- summary(td_fit)
          coef_mat <- s_td$coefficients
          conf_mat <- s_td$conf.int
          se_col <- if ("robust se" %in% colnames(coef_mat)) "robust se" else "se(coef)"

          for (i in seq_along(rownames(coef_mat))) {
              raw_name <- rownames(coef_mat)[i]
              display_name <- if (!is.null(clean_names_map[[raw_name]])) clean_names_map[[raw_name]] else raw_name
              timeDepTable$addRow(rowKey = raw_name, values = list(
                  var     = display_name,
                  coef    = as.numeric(coef_mat[i, "coef"]),
                  se      = as.numeric(coef_mat[i, se_col]),
                  z       = as.numeric(coef_mat[i, "z"]),
                  p       = as.numeric(coef_mat[i, "Pr(>|z|)"]),
                  hr      = as.numeric(conf_mat[i, "exp(coef)"]),
                  hrLower = as.numeric(conf_mat[i, "lower .95"]),
                  hrUpper = as.numeric(conf_mat[i, "upper .95"])
              ))
          }

          if (has_cluster) {
              timeDepTable$setNote('cluster_note', jmvcore::format(.("Standard errors and confidence intervals are adjusted for clustering by {var} (Huber-White robust sandwich estimator)."), var = subject_id_var))
          } else {
              timeDepTable$setNote('cluster_note', NULL)
          }

          if (has_tstart) {
              timeDepTable$setNote('cp_note', jmvcore::.("Counting process formulation with left-truncation (tstart, elapsed)."))
          } else {
              timeDepTable$setNote('cp_note', NULL)
          }
      }
    )
)
