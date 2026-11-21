
# This file is a generated template, your changes will not be overwritten

mROCClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mROCClass",
    inherit = mROCBase,
    private = list(
      .init=function() {
          private$.errorCheck()
      },

      .run = function() {
          vars  <- self$options$vars
          dat   <- data.frame(self$data, check.names=FALSE)
          private$.errorCheck()
          if (self$options$sepROC) {
            for (var in vars) {
              if (var %in% self$results$plots$itemKeys) {
                image <- self$results$plots$get(key=var)
                image$setState(private$.buildPlotState(dat, mode="sep", key=var))
              }
            }
          }
          if (self$options$splitROC) {
            for (var in vars) {
              if (var %in% self$results$splots$itemKeys) {
                image <- self$results$splots$get(key=var)
                image$setState(private$.buildPlotState(dat, mode="split", key=var))
              }
            }
          }
          image <- self$results$plot
          image$setState(private$.buildPlotState(dat, mode="combined", key=NULL))

          # Populate the ROC results table
          show_tab <- tryCatch(isTRUE(self$options$showTable), error = function(e) FALSE)
          if (show_tab)
            private$.populateTable(dat)
      },

      .populateTable = function(dat) {
          rocTable <- self$results$rocTable
          rocTable$deleteRows()

          vars  <- self$options$vars
          perc  <- self$options$perc
          dL    <- self$options$cmpDeLong

          # data subset for non-sep mode
          if (!is.null(self$options$groups) && !self$options$sepROC) {
            dat <- dat[dat[[self$options$groups]] == self$options$selgroup, , drop=FALSE]
          }

          cls  <- jmvcore::select(dat, self$options$class)
          lev  <- base::levels(cls[!is.na(cls[[self$options$class]]), self$options$class])

          # Determine iteration mode
          if (self$options$sepROC && !is.null(self$options$groups)) {
            # sepROC: for each var, iterate over group levels
            for (var in vars) {
              private$.checkpoint()
              grp   <- self$options$groups
              grps  <- jmvcore::select(dat, grp)
              glevs <- base::levels(grps[!is.na(grps[[grp]]), grp])

              oROC <- NULL
              for (gl in glevs) {
                dd  <- dat[dat[[grp]] == gl, , drop=FALSE]
                frm <- stats::as.formula(jmvcore::composeFormula(self$options$class, var))
                roc <- tryCatch(pROC::roc(frm, data=dd, percent=perc, quiet=TRUE),
                                error=function(e) NULL)
                if (is.null(roc)) next

                row_name <- paste0(var, " : ", gl)
                private$.addTableRow(rocTable, roc, row_name, lev, dL, oROC, paired=FALSE)
                if (dL != "wcontr" || is.null(oROC)) oROC <- roc
              }
            }
          } else {
            # Main mode: iterate over vars
            oROC <- NULL
            for (var in vars) {
              private$.checkpoint()
              frm <- stats::as.formula(jmvcore::composeFormula(self$options$class, var))
              roc <- tryCatch(pROC::roc(frm, data=dat, percent=perc, quiet=TRUE),
                              error=function(e) NULL)
              if (is.null(roc)) next

              private$.addTableRow(rocTable, roc, var, lev, dL, oROC, paired=TRUE)
              if (dL != "wcontr" || is.null(oROC)) oROC <- roc
            }
          }
      },

      .addTableRow = function(rocTable, roc, label, lev, dL, oROC, paired) {
          perc <- self$options$perc

          # AUC + CI
          rci      <- pROC::ci(roc, conf.level=self$options$ciWidth/100)
          ci_lower <- as.numeric(rci[1])
          auc_val  <- as.numeric(rci[2])
          ci_upper <- as.numeric(rci[3])

          # Best point (cutoff, Se, Sp)
          cutoff <- NA_real_; se <- NA_real_; sp <- NA_real_
          if (self$options$theBest != "none") {
            bss    <- ifelse(self$options$theBest %in% c("bestY","bssY"), "youden", "closest.topleft")
            coords <- tryCatch(
              pROC::coords(roc, "best", best.method=bss,
                           ret=c("threshold","sensitivity","specificity")),
              error=function(e) NULL)

            if (!is.null(coords)) {
              if (is.data.frame(coords)) {
                cutoff <- as.numeric(coords[1, "threshold"])
                se     <- as.numeric(coords[1, "sensitivity"])
                sp     <- as.numeric(coords[1, "specificity"])
              } else if (is.matrix(coords)) {
                cutoff <- as.numeric(coords[1, "threshold"])
                se     <- as.numeric(coords[1, "sensitivity"])
                sp     <- as.numeric(coords[1, "specificity"])
              } else {
                cutoff <- as.numeric(coords["threshold"])
                se     <- as.numeric(coords["sensitivity"])
                sp     <- as.numeric(coords["specificity"])
              }
            }
          }

          # Direction
          l1 <- substr(lev[1],1,1); l2 <- substr(lev[2],1,1)
          if (l1 == l2) { l1 <- substr(lev[1],1,2); l2 <- substr(lev[2],1,2) }
          dir_str <- paste0(l1, roc$direction, l2)

          # DeLong p-value
          pval_val <- ''
          zero_var <- FALSE
          if (dL != "none") {
            if (dL == "w05") {
              null_auc <- ifelse(perc, 50, 0.5)
              variance <- pROC::var(roc, method="delong")
              if (variance <= 0) {
                if (roc$auc == null_auc) {
                  pval_val <- 1.0
                } else {
                  pval_val <- NaN
                  zero_var <- TRUE
                }
              } else {
                z    <- (roc$auc - null_auc) / sqrt(variance)
                pval_val <- 2 * stats::pnorm(-abs(z))
              }
            } else if (!is.null(oROC)) {
              rt <- tryCatch(
                pROC::roc.test(roc, oROC, paired=paired,
                               parallel=TRUE, method="d", alternative="two.sided"),
                error=function(e) NULL)
              if (!is.null(rt)) {
                pval_val <- rt$p.value
              }
            }
          }

          rocTable$addRow(rowKey=label, values=list(
            var       = label,
            auc       = auc_val,
            ciLower   = ci_lower,
            ciUpper   = ci_upper,
            cutoff    = cutoff,
            se        = se,
            sp        = sp,
            direction = dir_str,
            pval      = pval_val
          ))
          if (zero_var) {
            rocTable$addFootnote(rowKey=label, 'pval', .("DeLong variance is zero; p-value cannot be calculated."))
          }
      },

      .stripRocRaw = function(roc_obj, ci_obj = NULL) {
          if (is.null(roc_obj)) return(NULL)
          roc_slim <- roc_obj
          for (k in c("cases", "controls", "predictor", "response", "original.predictor", "original.response", "call", "fun.sesp")) {
              roc_slim[[k]] <- NULL
          }
          roc_slim$ci <- NULL
          if (!is.null(roc_slim$auc)) {
              attr(roc_slim$auc, "roc") <- NULL
          }
          if (!is.null(ci_obj)) {
              ci_slim <- ci_obj
              if (!is.null(attr(ci_slim, "auc"))) {
                  attr(attr(ci_slim, "auc"), "roc") <- NULL
              }
              if (!is.null(attr(ci_slim, "roc"))) {
                  attr(ci_slim, "roc") <- roc_slim
              }
              roc_slim$ci <- ci_slim
          }
          roc_slim
      },

      .buildPlotState = function(dat, mode = "combined", key = NULL) {
          if (is.null(dat) || nrow(dat) == 0 || is.null(self$options$class)) return(NULL)
          vars_opt <- self$options$vars
          if (length(vars_opt) == 0) return(NULL)

          if (mode != "sep" && !is.null(self$options$groups) && !self$options$sepROC) {
              if (is.null(self$options$selgroup)) return(NULL)
              dat <- dat[dat[[self$options$groups]] == self$options$selgroup, , drop=FALSE]
          }
          if (nrow(dat) == 0) return(NULL)

          cls <- jmvcore::select(dat, self$options$class)
          lev <- base::levels(cls[!is.na(cls[[self$options$class]]), self$options$class])
          dL  <- self$options$cmpDeLong
          bss <- ifelse(self$options$theBest %in% c("bestY", "bssY"), "youden", "closest.topleft")

          specs <- list()
          kk <- ""
          pair <- TRUE
          style_n <- length(vars_opt)

          if (mode == "sep") {
              if (is.null(self$options$groups) || is.null(key)) return(NULL)
              grp <- self$options$groups
              kk <- grp
              pair <- FALSE
              grps <- jmvcore::select(dat, grp)
              levels_g <- base::levels(grps[!is.na(grps[[grp]]), grp])
              if (length(levels_g) == 0) return(NULL)
              style_n <- length(levels_g)
              for (idx in seq_along(levels_g)) {
                  gl <- levels_g[idx]
                  dd <- dat[dat[[grp]] == gl, , drop=FALSE]
                  frm <- stats::as.formula(jmvcore::composeFormula(self$options$class, key))
                  specs[[length(specs) + 1L]] <- list(dd=dd, frm=frm, label=gl, title_var=key, color_idx=idx, lty_idx=idx)
              }
          } else if (mode == "split") {
              if (is.null(key)) return(NULL)
              d_idx <- match(key, vars_opt)
              if (is.na(d_idx)) d_idx <- 1L
              frm <- stats::as.formula(jmvcore::composeFormula(self$options$class, key))
              specs[[1L]] <- list(dd=dat, frm=frm, label=key, title_var=key, color_idx=d_idx, lty_idx=d_idx)
          } else {
              for (idx in seq_along(vars_opt)) {
                  v <- vars_opt[idx]
                  frm <- stats::as.formula(jmvcore::composeFormula(self$options$class, v))
                  specs[[length(specs) + 1L]] <- list(dd=dat, frm=frm, label=v, title_var=v, color_idx=idx, lty_idx=idx)
              }
          }

          nPlanned <- length(specs)
          curves <- list()
          oROC <- NULL
          add <- FALSE

          for (sp in specs) {
              roc <- tryCatch(pROC::roc(sp$frm, data=sp$dd, percent=self$options$perc, quiet=TRUE), error=function(e) NULL)
              if (is.null(roc)) next

              rci <- tryCatch(pROC::ci(roc, conf.level=self$options$ciWidth/100), error=function(e) NULL)
              if (is.null(rci)) next

              l1 <- substr(lev[1], 1, 1); l2 <- substr(lev[2], 1, 1)
              if (l1 == l2) {
                  l1 <- substr(lev[1], 1, 2); l2 <- substr(lev[2], 1, 2)
              }
              dir_str <- ifelse(self$options$direction, paste(", ", l1, roc$direction, l2, sep=""), "")

              tr_str <- ""
              is_sig <- FALSE
              if (dL != "none") {
                  if (dL == "w05") {
                      null_auc <- ifelse(self$options$perc, 50, 0.5)
                      variance <- pROC::var(roc, method="delong")
                      if (variance <= 0) {
                          if (roc$auc == null_auc) {
                              pval <- 1.0
                              pv <- gsub(" ", "0", private$.formatElement(pval))
                              tr_str <- if (self$options$mAst) paste(" ", private$.asterisk(pval)) else paste0(", p=", pv)
                          }
                      } else {
                          z <- (roc$auc - null_auc) / sqrt(variance)
                          pval <- 2 * stats::pnorm(-abs(z))
                          pv <- gsub(" ", "0", private$.formatElement(pval))
                          tr_str <- if (self$options$mAst) paste(" ", private$.asterisk(pval)) else paste(", p", ifelse(pval > 0.001, "=", ""), pv, sep="")
                          if (pval < 0.05 && !self$options$BW) is_sig <- TRUE
                      }
                  } else if (add && !is.null(oROC)) {
                      rt <- tryCatch(
                          pROC::roc.test(roc, oROC, paired=pair, parallel=TRUE, method="d", alternative="two.sided"),
                          error=function(e) NULL
                      )
                      if (!is.null(rt) && !is.na(rt$p.value)) {
                          pv <- gsub(" ", "0", private$.formatElement(rt$p.value))
                          tr_str <- if (self$options$mAst) paste(" ", private$.asterisk(rt$p.value)) else paste(", p", ifelse(rt$p.value > 0.001, "=", ""), pv, sep="")
                          if (rt$p.value < 0.05 && !self$options$BW) is_sig <- TRUE
                      }
                  }
                  if (dL != "wcontr" || is.null(oROC)) oROC <- roc
              }

              fmt <- ifelse(self$options$perc, '%#.1f%%', '%#.3f')
              fauc <- paste(.("AUC"), fmt)
              if (self$options$ciAUC) {
                  fauc <- paste(fauc, " [", sprintf(gsub("%%", "", fmt), rci[1]), "-", sprintf(gsub("%%", "", fmt), rci[3]), "]", sep="")
              }
              if (self$options$perc) fauc <- paste(gsub("%%", "", fauc), "%%", sep="")
              if (dL == "w05" && nPlanned < 2) {
                  fauc <- paste(fauc, tr_str, sep="")
              }

              main <- ifelse(nPlanned < 2, sp$label, "")
              main <- ifelse(
                  self$options$direction,
                  ifelse(nPlanned < 2, paste(main, " (", lev[1], roc$direction, lev[2], ")", sep=""), paste(lev, collapse=' / ')),
                  main
              )
              if (mode == "sep") {
                  main <- paste0(key, ifelse(main > "", paste0(" {", main, "}"), ""))
              }

              best <- tryCatch(as.numeric(pROC::coords(roc, "best", best.method=bss, transpose=TRUE)[1]), error=function(e) NA_real_)
              ci_th <- NULL
              if (isTRUE(self$options$ciAUC) && isTRUE(self$options$ciMark) && self$options$theBest != "none" && !is.na(best) && is.finite(best)) {
                  old_seed <- if (exists(".Random.seed", envir=.GlobalEnv, inherits=FALSE)) get(".Random.seed", envir=.GlobalEnv) else NULL
                  set.seed(42)
                  ci_th <- tryCatch(
                      pROC::ci.thresholds(roc, thresholds=best, conf.level=self$options$ciWidth/100, progress="none"),
                      error=function(e) NULL
                  )
                  if (is.null(old_seed)) {
                      if (exists(".Random.seed", envir=.GlobalEnv, inherits=FALSE)) rm(".Random.seed", envir=.GlobalEnv)
                  } else {
                      assign(".Random.seed", old_seed, envir=.GlobalEnv)
                  }
              }

              curves[[length(curves) + 1L]] <- list(
                  roc       = private$.stripRocRaw(roc, ci_th),
                  main      = main,
                  fauc      = fauc,
                  best      = best,
                  dir       = dir_str,
                  tr        = tr_str,
                  is_sig    = is_sig,
                  rci       = as.numeric(rci[1:3]),
                  label     = sp$label,
                  color_idx = sp$color_idx,
                  lty_idx   = sp$lty_idx
              )
              if (!add) add <- TRUE
          }

          if (length(curves) == 0) return(NULL)
          list(
              curves  = curves,
              nCurves = length(curves),
              style_n = style_n,
              kk      = kk,
              perc    = self$options$perc,
              bss     = bss
          )
      },

      .plot=function(image, ggtheme, theme, ...) {
          state <- image$state
          if (is.null(state) || is.null(state$curves) || length(state$curves) == 0) return(FALSE)

          result <- tryCatch({
              nVars   <- state$nCurves
              style_n <- max(1L, state$style_n)
              perc    <- isTRUE(state$perc)

              fg_col <- if (!is.null(theme) && !is.null(theme$color) && length(theme$color) >= 1L) theme$color[1] else "#333333"
              bg_col <- if (!is.null(theme) && !is.null(theme$fill) && length(theme$fill) >= 1L) theme$fill[1] else "#FFFFFF"
              pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"

              old_par <- par(
                  bg = bg_col,
                  fg = fg_col,
                  col = fg_col,
                  col.axis = fg_col,
                  col.lab = fg_col,
                  col.main = fg_col
              )
              on.exit(par(old_par), add = TRUE)

              cols <- jmvcore::colorPalette(n=style_n, pal_theme, type="fill")
              if (self$options$palBrewer != "none") {
                  cols <- RColorBrewer::brewer.pal(n=max(3L, style_n), name=self$options$palBrewer)[1:style_n]
              }
              if (self$options$BW && self$options$dotline) cols <- rep(fg_col, style_n)

              grid_col <- grDevices::adjustcolor(fg_col, alpha.f=0.25)
              id_col   <- grDevices::adjustcolor(fg_col, alpha.f=0.55)

              fmt <- ifelse(perc, '%#.1f%%', '%#.3f')
              add <- FALSE
              p   <- NULL
              for (cv in state$curves) {
                  col_i <- cols[cv$color_idx]
                  roc_i <- cv$roc
                  has_ci <- isTRUE(self$options$ciAUC) && isTRUE(self$options$ciMark) && self$options$theBest != "none" && !is.null(roc_i$ci)
                  p <- pROC::plot.roc(
                      roc_i,
                      col=col_i,
                      main=cv$main, cex.main=1.3,
                      percent=perc,
                      lty=ifelse(self$options$dotline, cv$lty_idx, 1),
                      cex.lab=1.5, cex.axis=1.3, lwd=self$options$lwd,
                      auc.polygon=self$options$polygon, auc.polygon.col=col_i, auc.polygon.density=15,
                      print.auc=nVars < 2, print.auc.cex=1.3,
                      print.auc.pattern=cv$fauc,
                      print.thres=ifelse(self$options$theBest == "none", FALSE, TRUE),
                      print.thres.col=col_i,
                      print.thres.pch=19, print.thres.cex=1.3,
                      print.thres.pattern=ifelse(self$options$theBest %in% c("bssC", "bssY"), paste("%.2f", " (", fmt, ", ", fmt, ")", sep=""), "%.2f"),
                      print.thres.best.method=state$bss,
                      legacy.axes=self$options$legacy,
                      xlab=ifelse(perc, ifelse(self$options$legacy, .("100 - Specificity (%)"), .("Specificity (%)")), ifelse(self$options$legacy, .("1 - Specificity"), .("Specificity"))),
                      ylab=ifelse(perc, .("Sensitivity (%)"), .("Sensitivity")),
                      identity.col=id_col,
                      grid.col=grid_col,
                      ci=has_ci,
                      ci.col=col_i,
                      ci.type=c("bars", "shape", "no")[2],
                      grid=!add, add=add
                  )
                  if (!add) add <- TRUE
              }

              if (nVars > 1) {
                  AUC <- do.call(rbind, lapply(state$curves, function(x) x$rci))
                  DIR <- vapply(state$curves, function(x) x$dir, character(1))
                  TR  <- vapply(state$curves, function(x) x$tr, character(1))
                  is_sig_vec <- vapply(state$curves, function(x) isTRUE(x$is_sig), logical(1))
                  sig_col <- jmvcore::colorPalette(n=2L, pal=pal_theme, type="fill")[2]
                  TC  <- ifelse(is_sig_vec, sig_col, fg_col)
                  lbls <- vapply(state$curves, function(x) x$label, character(1))
                  curve_cols <- vapply(state$curves, function(x) cols[x$color_idx], cols[1])
                  curve_ltys <- if (self$options$dotline) vapply(state$curves, function(x) as.integer(x$lty_idx), integer(1)) else 1

                  fmt_leg <- ifelse(perc, '%#.1f', '%#.3f')
                  au <- sprintf(AUC[, 2], fmt=fmt_leg)
                  ci <- paste(sprintf(AUC[, 1], fmt=fmt_leg), "-", sprintf(AUC[, 3], fmt=fmt_leg), sep="")
                  if (self$options$ciAUC) au <- paste(au, " [", ci, "]", sep="")
                  tit <- paste(
                      state$kk, " (", .("AUC"),
                      ifelse(self$options$ciAUC, paste0(" ", jmvcore::format(.("[{prc}% CI]"), prc=self$options$ciWidth)), ""),
                      ifelse(perc, "%", ""), ")", sep=""
                  )
                  if (perc) au <- paste(au, "%", sep="")

                  legend(
                      title=tit, "bottomright",
                      cex=1.2, lwd=self$options$lwd, col=curve_cols,
                      bg=ifelse(self$options$polygon || self$options$legBox, bg_col, "transparent"),
                      box.col=fg_col,
                      box.lwd=ifelse(self$options$polygon || self$options$legBox, 1, 0),
                      lty=curve_ltys,
                      text.col=TC,
                      legend=paste(lbls, " (", au, ")", DIR, TR, sep="")
                  )
              }

              return(TRUE)
          }, error = function(e) {
              stop(paste0("ROC plot rendering failed: ", e$message))
          })
          return(result)
      },

      .errorCheck = function() {
          if (is.null(self$options$class)) return(FALSE)
          class  <- self$options$class
          column <- self$data[[class]]

          if (length(levels(column)) != 2) {
            jmvcore::reject(
              jmvcore::format(
                .("The classifying variable '{}' does not have exactly two levels; ROC classification can only be performed on classifying variables with two levels."),
                  class
                 ),
              code=''
            )
          }
      },

      .asterisk=function(pval) {
	if (pval < .001)     return("***")
	else if (pval < .01) return("**")
	else if (pval < .05) return("*")
      },

      .formatElement = function(val) {
          if (is.na(val)) return("")
          if (val < 0.001) return("< .001")
          return(sprintf("%.3f", val))
      }
    )
)
