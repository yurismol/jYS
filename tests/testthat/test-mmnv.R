test_that("mMNV works for Repeated Measures MANOVA", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_dir <- if (dir.exists("jYS/R")) "jYS/R" else if (dir.exists("R")) "R" else if (dir.exists("../../R")) "../../R" else "../R"
    source(file.path(r_dir, "mmnv.h.R"))
    source(file.path(r_dir, "mmnv.b.R"))
    mMNV_fn <- mMNV

    set.seed(42)
    n <- 40
    df <- data.frame(
        Group = as.factor(rep(c("A", "B"), each = 20)),
        Age = round(rnorm(n, 45, 10)),
        T1 = rnorm(n, 20, 4),
        T2 = rnorm(n, 18, 4),
        T3 = rnorm(n, 15, 4),
        T4 = rnorm(n, 12, 4),
        Y1 = rnorm(n, 50, 10),
        Y2 = rnorm(n, 100, 15)
    )

    # 1. Repeated Measures MANOVA (Mixed Design: within + between + covariate)
    res_rm <- mMNV_fn(
        data = df,
        rmCells = c("T1", "T2", "T3", "T4"),
        rmFactorName = "Time",
        between = c("Group"),
        covs = c("Age"),
        contrastType = "polynomial",
        testPillai = TRUE,
        testWilks = TRUE,
        testHotelling = TRUE,
        testRoy = TRUE,
        showUnivariate = TRUE,
        showSphericity = TRUE,
        showProfileAnalysis = TRUE,
        showContrastsTable = TRUE,
        showAssumptionChecks = TRUE,
        showMeansTable = TRUE,
        showProfilePlot = TRUE,
        showOutlierPlot = TRUE,
        showHePlot = TRUE
    )

    expect_true(inherits(res_rm, "mMNVResults"))
    expect_true(inherits(res_rm$multivariateTable, "Table"))
    expect_true(res_rm$multivariateTable$rowCount > 0)
    expect_true(inherits(res_rm$univariateTable, "Table"))
    expect_true(res_rm$univariateTable$rowCount > 0)
    univ_df <- res_rm$univariateTable$asDF
    expect_true("df1" %in% names(univ_df) && !is.na(univ_df$df1[1]))
    expect_true("df2" %in% names(univ_df) && !is.na(univ_df$df2[1]))
    expect_true(inherits(res_rm$sphericityTable, "Table"))
    expect_true(res_rm$sphericityTable$rowCount > 0)

    # Check sphericity approx chi-square is numeric and not NA
    sph_df <- res_rm$sphericityTable$asDF
    expect_true(!is.null(sph_df$chisq) && !is.na(sph_df$chisq[1]))

    # Check profile analysis contains Parallelism row
    expect_true(inherits(res_rm$profileTable, "Table"))
    expect_true(res_rm$profileTable$rowCount >= 2)
    prof_df <- res_rm$profileTable$asDF
    expect_true(any(grepl("Parallelism", prof_df$hypothesis)))

    # Check within-subjects contrasts table is populated with non-NA values
    expect_true(inherits(res_rm$contrastsTable, "Table"))
    expect_true(res_rm$contrastsTable$rowCount > 0)
    cnt_df <- res_rm$contrastsTable$asDF
    expect_true(!is.na(cnt_df$f[1]))
    expect_true(!is.na(cnt_df$p[1]))
    expect_true(!is.na(cnt_df$ss[1]))

    # Check plot states are populated for export
    expect_true(!is.null(res_rm$profilePlot$state))
    expect_true(!is.null(res_rm$profilePlot$state$summary))
    expect_true(!is.null(res_rm$outlierPlot$state))
    expect_true(!is.null(res_rm$outlierPlot$state$d2))
    expect_true(!is.null(res_rm$hePlot$state))
    expect_true(!is.null(res_rm$hePlot$state$vars))

    # Check means table has valid t-based CIs and note
    means_df <- res_rm$meansTable$asDF
    expect_true(means_df$ciLower[1] < means_df$mean[1] && means_df$mean[1] < means_df$ciUpper[1])

    # Check assumptions table has Box's M
    assump_df <- res_rm$assumptionsTable$asDF
    expect_true(any(grepl("Box's M", assump_df$test)))

    # Check repeated contrasts mode
    res_rep <- mMNV_fn(
        data = df,
        rmCells = c("T1", "T2", "T3"),
        contrastType = "repeated",
        showContrastsTable = TRUE
    )
    expect_true(res_rep$contrastsTable$rowCount >= 2)
    rep_df <- res_rep$contrastsTable$asDF
    expect_true(!is.na(rep_df$f[1]))
    expect_true(grepl("\u2013", rep_df$contrast[1]))

    # 2. Pure Within-Subjects Design (No between factors, no covariates)
    res_pure <- mMNV_fn(
        data = df,
        rmCells = c("T1", "T2", "T3"),
        showAssumptionChecks = TRUE,
        showMeansTable = TRUE,
        showOutlierPlot = TRUE
    )

    expect_true(inherits(res_pure, "mMNVResults"))
    expect_true(inherits(res_pure$multivariateTable, "Table"))
    expect_true(res_pure$multivariateTable$rowCount > 0)
    expect_true(inherits(res_pure$assumptionsTable, "Table"))
    expect_true(res_pure$assumptionsTable$rowCount > 0)
    expect_true(!is.null(res_pure$outlierPlot$state))

    # 3. Small sample Box's M messaging (n <= p)
    df_small <- df[c(1:3, 21:23), ]
    res_small <- mMNV_fn(data = df_small, rmCells = c("T1", "T2", "T3", "T4"), between = "Group")
    assump_small <- res_small$assumptionsTable$asDF
    expect_true(any(grepl("Box's M", assump_small$test)))
    box_row <- assump_small[grepl("Box's M", assump_small$test), ]
    expect_true(grepl("n <= p", box_row$assessment))

    # 4. Instructions visibility: shown when empty, hidden when configured
    res_empty <- mMNV_fn(data = data.frame())
    expect_true(res_empty$instructions$visible)
    expect_false(res_pure$instructions$visible)

    df_unused <- df
    df_unused$Group <- factor(df_unused$Group, levels = c("A", "B", "UnusedGroup"))
    res_unused <- mMNV_fn(
        data = df_unused,
        rmCells = c("T1", "T2", "T3"),
        rmFactorName = "Time Point",
        between = "Group"
    )
    expect_true(inherits(res_unused, "mMNVResults"))
    expect_true(res_unused$multivariateTable$rowCount > 0)

    # 5. Spaced between factor and covariate names (formula parsing test)
    df_spaces <- df
    names(df_spaces)[names(df_spaces) == "Group"] <- "Treatment Group"
    names(df_spaces)[names(df_spaces) == "Age"] <- "Age at baseline"
    res_spaces <- mMNV_fn(
        data = df_spaces,
        rmCells = c("T1", "T2", "T3"),
        rmFactorName = "Time Point",
        between = "Treatment Group",
        covs = "Age at baseline"
    )
    expect_true(inherits(res_spaces, "mMNVResults"))
    expect_true(res_spaces$multivariateTable$rowCount > 0)
    expect_true(res_spaces$profileTable$rowCount > 0)

    # 6. Singular error matrix in profile analysis (small sample N < k)
    set.seed(42)
    df_sing <- data.frame(
        ID = 1:4,
        Group = factor(c("G1", "G1", "G2", "G2")),
        Y1 = rnorm(4, 10, 1),
        Y2 = rnorm(4, 11, 1),
        Y3 = rnorm(4, 12, 1),
        Y4 = rnorm(4, 13, 1),
        Y5 = rnorm(4, 14, 1)
    )
    res_sing <- mMNV_fn(
        data = df_sing,
        rmCells = c("Y1", "Y2", "Y3", "Y4", "Y5"),
        rmFactorName = "Measure",
        between = "Group"
    )
    expect_true(inherits(res_sing, "mMNVResults"))
    expect_true(inherits(res_sing$profileTable, "Table"))

    # 7. Verification of Stage 3 fixes:
    # 7a. Tests of Within-Subjects Effects excludes purely between-subjects terms
    expect_false(any(univ_df$term %in% c("(Intercept)", "Group", "Age")))
    expect_true(all(grepl("Time", univ_df$term)))

    # 7b. Neutral profile conclusions without capitalized "NOT"
    expect_false(any(grepl("\\bNOT\\b", prof_df$conclusion)))

    # 7c. Display name with spaces preserved across tables and plots
    spaces_m_df <- res_spaces$multivariateTable$asDF
    spaces_u_df <- res_spaces$univariateTable$asDF
    spaces_s_df <- res_spaces$sphericityTable$asDF
    spaces_p_df <- res_spaces$profileTable$asDF
    spaces_c_df <- res_spaces$contrastsTable$asDF
    expect_true(any(grepl("Time Point", spaces_m_df$term)))
    expect_false(any(grepl("Time\\.Point", spaces_m_df$term)))
    expect_true(any(grepl("Time Point", spaces_u_df$term)))
    expect_false(any(grepl("Time\\.Point", spaces_u_df$term)))
    expect_true(any(grepl("Time Point", spaces_s_df$term)))
    expect_false(any(grepl("Time\\.Point", spaces_s_df$term)))
    expect_true(any(grepl("Time Point", spaces_p_df$hypothesis)))
    expect_false(any(grepl("Time\\.Point", spaces_p_df$hypothesis)))
    expect_true(any(grepl("Time Point", spaces_c_df$contrast)))
    expect_false(any(grepl("Time\\.Point", spaces_c_df$contrast)))
    expect_equal(res_spaces$profilePlot$state$rmFactorName, "Time Point")

    # 7d. Ungated covariate x trend rows when between-factors are absent
    res_cov_only <- mMNV_fn(
        data = df,
        rmCells = c("T1", "T2", "T3"),
        covs = "Age",
        showContrastsTable = TRUE
    )
    expect_true(inherits(res_cov_only$contrastsTable, "Table"))
    cov_cnt_df <- res_cov_only$contrastsTable$asDF
    expect_true(any(grepl("Age", cov_cnt_df$contrast)))

    # 7e. Duplicate multiBetweenNotice prevention
    df_multi_b <- df
    df_multi_b$Center <- factor(rep(c("C1", "C2"), 20))
    res_multi_b <- mMNV_fn(
        data = df_multi_b,
        rmCells = c("T1", "T2", "T3"),
        between = c("Group", "Center"),
        showMeansTable = TRUE
    )
    notice_names <- vapply(res_multi_b$items, function(it) it$name, character(1))
    expect_equal(sum(notice_names == "multiBetweenNotice"), 1)

    # 8. Verification of [LOW] audit fixes:
    # 8a. Objective interpretations in profileTable without fixed-alpha verdicts
    expect_true(any(grepl("Evaluates parallelism", prof_df$conclusion)))
    expect_false(any(grepl("supported|deviate", prof_df$conclusion, ignore.case = TRUE)))

    # 8b. Objective assessments in assumptionsTable
    expect_true(any(grepl("Evaluates equality of covariance matrices", assump_df$assessment)))
    expect_true(any(grepl("Evaluates multivariate skewness", assump_df$assessment)))

    # 8c. Short hyphen in compound names in univariate note
    uni_notes <- res_rm$univariateTable$notes
    expect_true(any(grepl("Greenhouse-Geisser", unlist(lapply(uni_notes, function(n) n$note)))))
    expect_true(any(grepl("Huynh-Feldt", unlist(lapply(uni_notes, function(n) n$note)))))

    # 8d. Descriptives note wording
    means_notes <- res_multi_b$meansTable$notes
    expect_true(any(grepl("Descriptive statistics are evaluated", unlist(lapply(means_notes, function(n) n$note)))))
})


test_that("MMRM YAML schemas and references are valid and consistent", {
    j_dir <- if (dir.exists("jYS/jamovi")) "jYS/jamovi" else if (dir.exists("jamovi")) "jamovi" else if (dir.exists("../../jamovi")) "../../jamovi" else "../jamovi"
    refs_yml <- yaml::yaml.load_file(file.path(j_dir, "00refs.yaml"))$refs
    expect_true(all(c("mallinckrodt2008", "kenward1997", "fai1996") %in% names(refs_yml)))

    for (mod in c("mmnv", "msrv")) {
        ya <- yaml::yaml.load_file(file.path(j_dir, paste0(mod, ".a.yaml")))
        yr <- yaml::yaml.load_file(file.path(j_dir, paste0(mod, ".r.yaml")))
        yu <- yaml::yaml.load_file(file.path(j_dir, paste0(mod, ".u.yaml")))

        opt_names <- vapply(ya$options, function(x) as.character(x$name), character(1))
        check_item <- function(it) {
            if (!is.null(it$refs)) {
                expect_true(all(as.character(it$refs) %in% names(refs_yml)), info = paste(mod, it$name, "refs"))
            }
            if (!is.null(it$clearWith)) {
                expect_true(all(as.character(it$clearWith) %in% opt_names), info = paste(mod, it$name, "clearWith"))
            }
            if (!is.null(it$items)) {
                for (sub in it$items) check_item(sub)
            }
        }
        if (!is.null(yr$refs)) {
            expect_true(all(as.character(yr$refs) %in% names(refs_yml)))
        }
        for (it in yr$items) check_item(it)

        ui_names <- character(0)
        walk_ui <- function(node) {
            if (is.list(node)) {
                if (!is.null(node$name) && !is.null(node$type) && node$type %in% c("CheckBox", "ComboBox", "TextBox", "VariablesListBox", "LevelSelector", "Output", "RadioButton")) {
                    ui_names <<- c(ui_names, as.character(node$name))
                }
                for (el in node) walk_ui(el)
            }
        }
        walk_ui(yu$children)
        expect_true(all(ui_names %in% opt_names), info = paste(mod, "missing ui opts:", paste(setdiff(ui_names, opt_names), collapse = ", ")))
    }
})


test_that("MMRM engine matches nlme::gls, pbkrtest KR, emmeans Satterthwaite, and MANOVA", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_dir <- if (dir.exists("jYS/R")) "jYS/R" else if (dir.exists("R")) "R" else if (dir.exists("../../R")) "../../R" else "../R"
    source(file.path(r_dir, "mmrm_helpers.R"))
    source(file.path(r_dir, "mmnv.h.R"))
    source(file.path(r_dir, "mmnv.b.R"))

    set.seed(2026)
    n_subj <- 40
    K <- 4
    subj <- factor(rep(seq_len(n_subj), each = K))
    visit_lvls <- c("W1", "W2", "W4", "W8")
    visit <- factor(rep(visit_lvls, times = n_subj), levels = visit_lvls)
    visit_idx <- rep(seq_len(K), times = n_subj)
    trt <- factor(rep(rep(c("Placebo", "Drug"), each = n_subj / 2), each = K), levels = c("Placebo", "Drug"))
    base <- rep(rnorm(n_subj, 20, 4), each = K)

    S_true <- matrix(c(
        16.0, 10.0,  7.0,  4.0,
        10.0, 20.0, 13.0,  8.0,
         7.0, 13.0, 25.0, 16.0,
         4.0,  8.0, 16.0, 30.0
    ), nrow = 4, byrow = TRUE)
    err <- as.vector(t(matrix(rnorm(n_subj * K), nrow = n_subj) %*% chol(S_true)))
    mu <- 10 + 0.5 * base + ifelse(trt == "Drug", -3.0, 0) * (visit_idx - 1) / 3 - 1.0 * visit_idx
    df_long_full <- data.frame(subj = subj, visit = visit, visit_idx = visit_idx, trt = trt, base = base, y = mu + err)

    # Unbalanced dropout (MAR-like)
    keep <- rep(TRUE, nrow(df_long_full))
    drop_w4 <- sample(seq_len(n_subj), 6)
    drop_w8 <- sample(seq_len(n_subj), 9)
    keep[df_long_full$subj %in% drop_w4 & df_long_full$visit_idx >= 3] <- FALSE
    keep[df_long_full$subj %in% drop_w8 & df_long_full$visit_idx >= 4] <- FALSE
    df_unbal <- df_long_full[keep, ]

    # Build design (sum contrasts, centered covariate, cov * time)
    design <- .mmrmBuildDesign(df_unbal, "visit", between = "trt", covs = "base", cov_by_time = TRUE)
    subj_ids <- unique(df_unbal$subj)
    blocks <- lapply(subj_ids, function(s) {
        rows <- which(df_unbal$subj == s)
        rows <- rows[order(df_unbal$visit_idx[rows])]
        list(X = design$X[rows, , drop = FALSE], y = df_unbal$y[rows], idx = df_unbal$visit_idx[rows])
    })

    # 1. Cross-check REML logLik, beta, Sigma vs nlme::gls across UN, CS, CSH, AR1, ARH1
    df_gls <- df_unbal
    df_gls$base <- df_gls$base - design$cov_means["base"]
    contr_gls <- list(trt = stats::contr.sum(2), visit = stats::contr.sum(4))
    stats::contrasts(df_gls$trt) <- contr_gls$trt
    stats::contrasts(df_gls$visit) <- contr_gls$visit

    extract_gls_sigma <- function(fit_g, K, het = FALSE) {
        sig2 <- fit_g$sigma^2
        if (het) {
            vf <- fit_g$modelStruct$varStruct
            w <- c(1, stats::coef(vf, unconstrained = FALSE))
            names(w)[1] <- visit_lvls[1]
            w <- as.numeric(w[visit_lvls])
        } else {
            w <- rep(1, K)
        }
        cm <- nlme::corMatrix(fit_g$modelStruct$corStruct)
        comp_s <- names(which(table(df_gls$subj) == K))[1]
        R <- cm[[comp_s]]
        # Order R according to visit_idx of comp_s
        ord_s <- df_gls$visit_idx[df_gls$subj == comp_s]
        R <- R[order(ord_s), order(ord_s), drop = FALSE]
        (diag(w) %*% R %*% diag(w)) * sig2
    }

    gls_specs <- list(
        un   = list(cor = nlme::corSymm(form = ~ visit_idx | subj),     wt = nlme::varIdent(form = ~ 1 | visit), het = TRUE),
        cs   = list(cor = nlme::corCompSymm(form = ~ visit_idx | subj), wt = NULL,                               het = FALSE),
        csh  = list(cor = nlme::corCompSymm(form = ~ visit_idx | subj), wt = nlme::varIdent(form = ~ 1 | visit), het = TRUE),
        ar1  = list(cor = nlme::corAR1(form = ~ visit_idx | subj),      wt = NULL,                               het = FALSE),
        arh1 = list(cor = nlme::corAR1(form = ~ visit_idx | subj),      wt = nlme::varIdent(form = ~ 1 | visit), het = TRUE)
    )

    fits_reml <- list()
    for (cs in names(gls_specs)) {
        sp <- gls_specs[[cs]]
        fg <- nlme::gls(y ~ trt * visit + base * visit, data = df_gls, correlation = sp$cor, weights = sp$wt, method = "REML")
        fr <- .mmrmFitReml(blocks, design$X, df_unbal$y, K, cov_struct = cs)
        fits_reml[[cs]] <- fr
        expect_true(fr$ok && fr$converged, info = cs)
        expect_equal(fr$logLik, as.numeric(stats::logLik(fg)), tolerance = 1e-5, info = paste(cs, "logLik"))
        expect_equal(unname(fr$beta), unname(stats::coef(fg)[colnames(design$X)]), tolerance = 1e-4, info = paste(cs, "beta"))
        S_gls <- extract_gls_sigma(fg, K, het = sp$het)
        expect_equal(fr$Sigma, S_gls, tolerance = 1e-2, info = paste(cs, "Sigma"))
    }

    # 2. TOEP & TOEPH: PD, symmetry, lag constancy, nested REML logLik ordering
    for (cs in c("toep", "toeph")) {
        fr <- .mmrmFitReml(blocks, design$X, df_unbal$y, K, cov_struct = cs)
        fits_reml[[cs]] <- fr
        expect_true(fr$ok && fr$converged, info = cs)
        expect_equal(fr$Sigma, t(fr$Sigma), tolerance = 1e-10, info = cs)
        expect_true(min(eigen(fr$Sigma, symmetric = TRUE, only.values = TRUE)$values) > 0, info = cs)
        if (cs == "toep") {
            expect_equal(length(unique(round(diag(fr$Sigma), 8))), 1L)
            expect_equal(fr$Sigma[1, 2], fr$Sigma[2, 3], tolerance = 1e-8)
            expect_equal(fr$Sigma[1, 3], fr$Sigma[2, 4], tolerance = 1e-8)
        } else {
            sds <- sqrt(diag(fr$Sigma))
            R <- fr$Sigma / outer(sds, sds)
            expect_equal(R[1, 2], R[2, 3], tolerance = 1e-8)
            expect_equal(R[1, 3], R[2, 4], tolerance = 1e-8)
        }
    }
    expect_gte(fits_reml$un$logLik + 1e-6, fits_reml$toeph$logLik)
    expect_gte(fits_reml$toeph$logLik + 1e-6, fits_reml$toep$logLik)
    expect_gte(fits_reml$toep$logLik + 1e-6, fits_reml$cs$logLik)
    expect_gte(fits_reml$toep$logLik + 1e-6, fits_reml$ar1$logLik)
    expect_gte(fits_reml$csh$logLik + 1e-6, fits_reml$cs$logLik)
    expect_gte(fits_reml$arh1$logLik + 1e-6, fits_reml$ar1$logLik)

    # 3. Exact Kenward-Roger match vs lme4::lmer + pbkrtest on CS
    if (requireNamespace("lme4", quietly = TRUE) && requireNamespace("pbkrtest", quietly = TRUE)) {
        fit_lmer <- lme4::lmer(y ~ trt * visit + base * visit + (1 | subj), data = df_gls, REML = TRUE)
        inf_cs <- .mmrmComputeInference(fits_reml$cs, df_method = "kr")
        phi_a_pbkr <- as.matrix(pbkrtest::vcovAdj(fit_lmer))[colnames(design$X), colnames(design$X)]
        expect_equal(unname(inf_cs$Phi_A), unname(phi_a_pbkr), tolerance = 1e-6)

        # 1-df test (trt effect)
        L_trt <- matrix(0, nrow = 1L, ncol = ncol(design$X))
        L_trt[1L, which(colnames(design$X) == "trt1")] <- 1
        kr1_ours <- .mmrmTestContrast(L_trt, inf_cs, df_method = "kr")
        kr1_pb <- pbkrtest::KRmodcomp(fit_lmer, L_trt)
        expect_equal(kr1_ours$f, kr1_pb$stats$Fstat, tolerance = 1e-6)
        expect_equal(kr1_ours$df2, kr1_pb$stats$ddf, tolerance = 1e-5)
        expect_equal(kr1_ours$p, kr1_pb$stats$p.value, tolerance = 1e-6)

        # 3-df interaction test (trt x visit)
        int_cols <- grep("^trt1:visit", colnames(design$X))
        L_int <- matrix(0, nrow = length(int_cols), ncol = ncol(design$X))
        for (ri in seq_along(int_cols)) L_int[ri, int_cols[ri]] <- 1
        kr3_ours <- .mmrmTestContrast(L_int, inf_cs, df_method = "kr")
        kr3_pb <- pbkrtest::KRmodcomp(fit_lmer, L_int)
        expect_equal(kr3_ours$f, kr3_pb$stats$Fstat, tolerance = 1e-5)
        expect_equal(kr3_ours$df2, kr3_pb$stats$ddf, tolerance = 1e-4)
        expect_equal(kr3_ours$p, kr3_pb$stats$p.value, tolerance = 1e-5)
    }

    # 4. Satterthwaite LS-means, SE, and df cross-check vs emmeans on CS
    if (requireNamespace("emmeans", quietly = TRUE)) {
        fit_gls_cs <- nlme::gls(y ~ trt * visit + base * visit, data = df_gls,
                                correlation = nlme::corCompSymm(form = ~ visit_idx | subj), method = "REML")
        em_ref <- as.data.frame(emmeans::emmeans(fit_gls_cs, ~ trt | visit, mode = "satterthwaite", data = df_gls))
        inf_satt <- .mmrmComputeInference(fits_reml$cs, df_method = "satterthwaite")
        ec <- .mmrmComputeEmmAndContrasts(fits_reml$cs, inf_satt, design, df_unbal, visit_lvls, "trt", "satterthwaite", "holm")
        emm_df <- do.call(rbind, lapply(ec$emm, as.data.frame))
        # Match rows by (trt, visit)
        for (ri in seq_len(nrow(em_ref))) {
            hit <- emm_df[emm_df$group == as.character(em_ref$trt[ri]) & emm_df$time == as.character(em_ref$visit[ri]), ]
            expect_equal(hit$mean, em_ref$emmean[ri], tolerance = 1e-4)
            expect_equal(hit$se, em_ref$SE[ri], tolerance = 1e-3)
            expect_equal(hit$df, em_ref$df[ri], tolerance = 0.5)
        }
    }

    # 5. Complete balanced data + UN + cov_by_time matches OLS/MANOVA cell means
    design_full <- .mmrmBuildDesign(df_long_full, "visit", between = "trt", covs = "base", cov_by_time = TRUE)
    blocks_full <- lapply(unique(df_long_full$subj), function(s) {
        rows <- which(df_long_full$subj == s)
        rows <- rows[order(df_long_full$visit_idx[rows])]
        list(X = design_full$X[rows, , drop = FALSE], y = df_long_full$y[rows], idx = df_long_full$visit_idx[rows])
    })
    fit_full_un <- .mmrmFitReml(blocks_full, design_full$X, df_long_full$y, K, cov_struct = "un")
    ols_full <- stats::lm.fit(design_full$X, df_long_full$y)
    expect_equal(unname(fit_full_un$beta), unname(ols_full$coefficients), tolerance = 1e-4)

    # 6. Test mMNVClass end-to-end in Wide and Long formats via local R6 test harness
    make_mmrm_opts <- function(dataFormat = "wide", rmCells = NULL, rmFactorName = "Time",
                               mmrmDep = NULL, mmrmVisit = NULL, mmrmSubjectId = NULL,
                               between = NULL, covs = NULL, showMmrm = FALSE,
                               mmrmCovStruct = "un", mmrmDfMethod = "kr", mmrmCovByTime = TRUE,
                               mmrmPAdjust = "holm", showMmrmFit = TRUE, showMmrmAnova = TRUE,
                               showMmrmParams = TRUE, showMmrmEmm = TRUE, showMmrmContrasts = TRUE,
                               showMmrmCovMat = TRUE, showMmrmPlot = TRUE, plotError = "ci") {
        cls <- R6::R6Class("TestMnvMmrmOptions", inherit = mMNVOptions,
            public = list(
                initialize = function(...) {
                    super$initialize(...)
                    private$..dataFormat <- jmvcore::OptionList$new("dataFormat", dataFormat, options = list("wide", "long"), default = "wide")
                    private$..mmrmDep <- jmvcore::OptionVariable$new("mmrmDep", mmrmDep, suggested = list("continuous"), permitted = list("numeric"))
                    private$..mmrmVisit <- jmvcore::OptionVariable$new("mmrmVisit", mmrmVisit, suggested = list("nominal", "ordinal"), permitted = list("factor", "numeric"))
                    private$..mmrmSubjectId <- jmvcore::OptionVariable$new("mmrmSubjectId", mmrmSubjectId, suggested = list("nominal", "ordinal", "id"), permitted = list("factor", "numeric", "id"))
                    private$..showMmrm <- jmvcore::OptionBool$new("showMmrm", showMmrm, default = FALSE)
                    private$..mmrmCovStruct <- jmvcore::OptionList$new("mmrmCovStruct", mmrmCovStruct, options = list("un", "toep", "toeph", "ar1", "arh1", "cs", "csh"), default = "un")
                    private$..mmrmDfMethod <- jmvcore::OptionList$new("mmrmDfMethod", mmrmDfMethod, options = list("kr", "satterthwaite"), default = "kr")
                    private$..mmrmCovByTime <- jmvcore::OptionBool$new("mmrmCovByTime", mmrmCovByTime, default = TRUE)
                    private$..mmrmPAdjust <- jmvcore::OptionList$new("mmrmPAdjust", mmrmPAdjust, options = list("none", "holm", "bonferroni", "bh"), default = "holm")
                    private$..showMmrmFit <- jmvcore::OptionBool$new("showMmrmFit", showMmrmFit, default = TRUE)
                    private$..showMmrmAnova <- jmvcore::OptionBool$new("showMmrmAnova", showMmrmAnova, default = TRUE)
                    private$..showMmrmParams <- jmvcore::OptionBool$new("showMmrmParams", showMmrmParams, default = FALSE)
                    private$..showMmrmEmm <- jmvcore::OptionBool$new("showMmrmEmm", showMmrmEmm, default = TRUE)
                    private$..showMmrmContrasts <- jmvcore::OptionBool$new("showMmrmContrasts", showMmrmContrasts, default = TRUE)
                    private$..showMmrmCovMat <- jmvcore::OptionBool$new("showMmrmCovMat", showMmrmCovMat, default = FALSE)
                    private$..showMmrmPlot <- jmvcore::OptionBool$new("showMmrmPlot", showMmrmPlot, default = TRUE)
                    for (nm in c("dataFormat", "mmrmDep", "mmrmVisit", "mmrmSubjectId", "showMmrm", "mmrmCovStruct",
                                 "mmrmDfMethod", "mmrmCovByTime", "mmrmPAdjust", "showMmrmFit", "showMmrmAnova",
                                 "showMmrmParams", "showMmrmEmm", "showMmrmContrasts", "showMmrmCovMat", "showMmrmPlot")) {
                        self$.addOption(private[[paste0("..", nm)]])
                    }
                }
            ),
            active = list(
                dataFormat = function() private$..dataFormat$value,
                mmrmDep = function() private$..mmrmDep$value,
                mmrmVisit = function() private$..mmrmVisit$value,
                mmrmSubjectId = function() private$..mmrmSubjectId$value,
                showMmrm = function() private$..showMmrm$value,
                mmrmCovStruct = function() private$..mmrmCovStruct$value,
                mmrmDfMethod = function() private$..mmrmDfMethod$value,
                mmrmCovByTime = function() private$..mmrmCovByTime$value,
                mmrmPAdjust = function() private$..mmrmPAdjust$value,
                showMmrmFit = function() private$..showMmrmFit$value,
                showMmrmAnova = function() private$..showMmrmAnova$value,
                showMmrmParams = function() private$..showMmrmParams$value,
                showMmrmEmm = function() private$..showMmrmEmm$value,
                showMmrmContrasts = function() private$..showMmrmContrasts$value,
                showMmrmCovMat = function() private$..showMmrmCovMat$value,
                showMmrmPlot = function() private$..showMmrmPlot$value
            ),
            private = list(
                ..dataFormat = NA, ..mmrmDep = NA, ..mmrmVisit = NA, ..mmrmSubjectId = NA,
                ..showMmrm = NA, ..mmrmCovStruct = NA, ..mmrmDfMethod = NA, ..mmrmCovByTime = NA,
                ..mmrmPAdjust = NA, ..showMmrmFit = NA, ..showMmrmAnova = NA, ..showMmrmParams = NA,
                ..showMmrmEmm = NA, ..showMmrmContrasts = NA, ..showMmrmCovMat = NA, ..showMmrmPlot = NA
            )
        )
        cls$new(rmCells = rmCells, rmFactorName = rmFactorName, between = between, covs = covs, plotError = plotError)
    }

    attach_mmrm_results <- function(an) {
        opts <- an$options
        sec <- jmvcore::Group$new(options = opts, name = "mmrmSection", title = "Mixed Model for Repeated Measures (MMRM)")
        sec$add(jmvcore::Table$new(options = opts, name = "mmrmFitTable", title = "Fit", columns = list(
            list(name = "metric", title = "Metric", type = "text"),
            list(name = "value", title = "Value", type = "text")
        )))
        sec$add(jmvcore::Table$new(options = opts, name = "mmrmAnovaTable", title = "ANOVA", columns = list(
            list(name = "term", title = "Effect", type = "text"),
            list(name = "f", title = "F", type = "number"),
            list(name = "df1", title = "df1", type = "integer"),
            list(name = "df2", title = "df2", type = "number"),
            list(name = "p", title = "p", type = "number", format = "zto,pvalue")
        )))
        sec$add(jmvcore::Table$new(options = opts, name = "mmrmParamsTable", title = "Params", columns = list(
            list(name = "term", title = "Term", type = "text"),
            list(name = "est", title = "Estimate", type = "number"),
            list(name = "se", title = "SE", type = "number"),
            list(name = "df", title = "df", type = "number"),
            list(name = "t", title = "t", type = "number"),
            list(name = "p", title = "p", type = "number", format = "zto,pvalue"),
            list(name = "ciLower", title = "Lower", type = "number"),
            list(name = "ciUpper", title = "Upper", type = "number")
        )))
        sec$add(jmvcore::Table$new(options = opts, name = "mmrmEmmTable", title = "EMM", columns = list(
            list(name = "group", title = "Group", type = "text"),
            list(name = "time", title = "Time", type = "text"),
            list(name = "n", title = "N", type = "integer"),
            list(name = "mean", title = "LS-Mean", type = "number"),
            list(name = "se", title = "SE", type = "number"),
            list(name = "df", title = "df", type = "number"),
            list(name = "ciLower", title = "Lower", type = "number"),
            list(name = "ciUpper", title = "Upper", type = "number")
        )))
        sec$add(jmvcore::Table$new(options = opts, name = "mmrmContrastsTable", title = "Contrasts", columns = list(
            list(name = "time", title = "Time", type = "text"),
            list(name = "contrast", title = "Contrast", type = "text"),
            list(name = "est", title = "Estimate", type = "number"),
            list(name = "se", title = "SE", type = "number"),
            list(name = "df", title = "df", type = "number"),
            list(name = "t", title = "t", type = "number"),
            list(name = "p", title = "p", type = "number", format = "zto,pvalue"),
            list(name = "pAdj", title = "p adj.", type = "number", format = "zto,pvalue"),
            list(name = "ciLower", title = "Lower", type = "number"),
            list(name = "ciUpper", title = "Upper", type = "number")
        )))
        sec$add(jmvcore::Table$new(options = opts, name = "mmrmCovTable", title = "CovMat", columns = list(
            list(name = "visit", title = "Visit", type = "text")
        )))
        sec$add(jmvcore::Image$new(options = opts, name = "mmrmPlot", title = "Plot", width = 650, height = 450, renderFun = ".plotMmrm"))
        an$results$add(sec)
        an
    }

    # Build wide dataframe with heavy dropout leaving < 3 complete cases (every subject except 2 misses >= 1 visit)
    df_wide <- reshape(df_long_full[, c("subj", "trt", "base", "visit", "y")], idvar = c("subj", "trt", "base"), timevar = "visit", direction = "wide")
    names(df_wide) <- c("subj", "trt", "base", "W1", "W2", "W4", "W8")
    df_wide_heavy <- df_wide
    for (r in 3:nrow(df_wide_heavy)) {
        miss_col <- c("W2", "W4", "W8")[((r - 3L) %% 3L) + 1L]
        df_wide_heavy[[miss_col]][r] <- NA_real_
    }
    expect_equal(sum(stats::complete.cases(df_wide_heavy[, c("W1", "W2", "W4", "W8")])), 2L)

    an_heavy <- attach_mmrm_results(mMNVClass$new(
        options = make_mmrm_opts(dataFormat = "wide", rmCells = visit_lvls, rmFactorName = "Visit",
                                 between = "trt", covs = "base", showMmrm = TRUE, mmrmCovStruct = "un", mmrmDfMethod = "kr"),
        data = df_wide_heavy
    ))
    an_heavy$run()
    notice_names <- vapply(an_heavy$results$items, function(it) it$name, character(1))
    expect_true("manovaLowCompleteNotice" %in% notice_names)
    sec_h <- an_heavy$results$get("mmrmSection")
    expect_equal(sec_h$get("mmrmAnovaTable")$rowCount, 5L)
    expect_equal(sec_h$get("mmrmEmmTable")$rowCount, 8L)
    expect_equal(sec_h$get("mmrmContrastsTable")$rowCount, 4L)
    fit_df_h <- sec_h$get("mmrmFitTable")$asDF
    expect_equal(fit_df_h$value[fit_df_h$metric == "Subjects analyzed (N)"], as.character(n_subj))
    expect_equal(fit_df_h$value[fit_df_h$metric == "Complete-case subjects"], "2")

    # CovMat upper = correlation in [-1, 1], diagonal = variance > 0, lower = covariance
    cov_df <- sec_h$get("mmrmCovTable")$asDF
    expect_equal(nrow(cov_df), 4L)
    expect_true(all(c(cov_df$v_1[1], cov_df$v_2[2], cov_df$v_3[3], cov_df$v_4[4]) > 0))
    expect_true(abs(cov_df$v_2[1]) <= 1 && abs(cov_df$v_3[1]) <= 1 && abs(cov_df$v_4[1]) <= 1)

    # Long format end-to-end: 0 between, 2 between, cov_by_time = FALSE, pAdjust modes
    an_long_0 <- attach_mmrm_results(mMNVClass$new(
        options = make_mmrm_opts(dataFormat = "long", mmrmDep = "y", mmrmVisit = "visit", mmrmSubjectId = "subj",
                                 between = NULL, covs = "base", mmrmCovStruct = "toep", mmrmDfMethod = "satterthwaite",
                                 mmrmCovByTime = FALSE, mmrmPAdjust = "bh"),
        data = df_unbal
    ))
    an_long_0$run()
    sec_0 <- an_long_0$results$get("mmrmSection")
    expect_equal(sec_0$get("mmrmEmmTable")$rowCount, 4L)
    expect_equal(sec_0$get("mmrmContrastsTable")$rowCount, 6L) # choose(4, 2)
    expect_equal(sec_0$get("mmrmAnovaTable")$rowCount, 2L) # visit + base (no base:visit)

    df_2b <- df_unbal
    df_2b$Site <- factor(ifelse(as.integer(df_2b$subj) %% 2L == 0L, "S1", "S2"))
    an_long_2 <- attach_mmrm_results(mMNVClass$new(
        options = make_mmrm_opts(dataFormat = "long", mmrmDep = "y", mmrmVisit = "visit", mmrmSubjectId = "subj",
                                 between = c("trt", "Site"), covs = NULL, mmrmCovStruct = "ar1", mmrmPAdjust = "bonferroni"),
        data = df_2b
    ))
    an_long_2$run()
    sec_2 <- an_long_2$results$get("mmrmSection")
    expect_equal(sec_2$get("mmrmEmmTable")$rowCount, 8L)
    cnt2 <- sec_2$get("mmrmContrastsTable")$asDF
    expect_equal(cnt2$pAdj, pmin(1, cnt2$p * nrow(cnt2)), tolerance = 1e-10)
    expect_equal(sum(vapply(an_long_2$results$items, function(it) it$name == "multiBetweenNotice", logical(1))), 1L)

    # Duplicate (Subject, Visit) cleanly rejected
    df_dup <- rbind(df_unbal, df_unbal[1, ])
    an_dup <- attach_mmrm_results(mMNVClass$new(
        options = make_mmrm_opts(dataFormat = "long", mmrmDep = "y", mmrmVisit = "visit", mmrmSubjectId = "subj"),
        data = df_dup
    ))
    expect_error(an_dup$run(), "Duplicate")

    # Rank-deficient empty cell drops redundant terms cleanly with Notice
    df_rank <- df_unbal
    df_rank$EmptyCell <- factor(ifelse(df_rank$trt == "Drug" & df_rank$visit == "W8", "B", "A"))
    df_rank_sub <- df_unbal[!(df_unbal$trt == "Drug" & df_unbal$visit == "W8"), ]
    an_rank <- attach_mmrm_results(mMNVClass$new(
        options = make_mmrm_opts(dataFormat = "long", mmrmDep = "y", mmrmVisit = "visit", mmrmSubjectId = "subj",
                                 between = "trt", mmrmCovStruct = "cs"),
        data = df_rank_sub
    ))
    an_rank$run()
    expect_true("mmrmAliasNotice" %in% vapply(an_rank$results$items, function(it) it$name, character(1)))

    # 7. Render .plotMmrm in light and dark themes across all plotError modes
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    bad_pat <- "Scale for|already present|Replacing|deprecated|legend\\.position"
    for (pe in c("ci", "se", "none")) {
        an_p <- attach_mmrm_results(mMNVClass$new(
            options = make_mmrm_opts(dataFormat = "long", mmrmDep = "y", mmrmVisit = "visit", mmrmSubjectId = "subj",
                                     between = "trt", mmrmCovStruct = "un", plotError = pe),
            data = df_unbal
        ))
        an_p$run()
        img <- an_p$results$get("mmrmSection")$get("mmrmPlot")
        priv_p <- an_p$.__enclos_env__$private
        tmp_png <- tempfile(fileext = ".png")
        grDevices::png(tmp_png, width = 650, height = 450)
        msgs <- character(0)
        ok <- tryCatch(
            withCallingHandlers(
                priv_p$.plotMmrm(img, gg_def, dark_theme),
                warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") },
                message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
            ),
            finally = { if (grDevices::dev.cur() > 1L) grDevices::dev.off() }
        )
        expect_true(isTRUE(ok))
        expect_true(file.exists(tmp_png) && file.info(tmp_png)$size > 1000)
        expect_false(any(grepl(bad_pat, msgs, ignore.case = TRUE)), info = paste(pe, paste(msgs, collapse = " | ")))
        unlink(tmp_png)
    }

    # 8. Regression test: mmrmSection and all children stay hidden when dataFormat == "wide" and showMmrm == FALSE
    # Also verifies jmvcore::Options$eval actually evaluates each visible expression to logical (not a literal string)
    j_dir <- if (dir.exists("jYS/jamovi")) "jYS/jamovi" else if (dir.exists("jamovi")) "jamovi" else if (dir.exists("../../jamovi")) "../../jamovi" else "../jamovi"
    yr_mmnv <- yaml::yaml.load_file(file.path(j_dir, "mmnv.r.yaml"))
    mmrm_yml <- yr_mmnv$items[[which(vapply(yr_mmnv$items, function(x) identical(x$name, "mmrmSection"), logical(1)))]]
    build_vis_group <- function(opts) {
        g <- jmvcore::Group$new(options = opts, name = "mmrmSection", title = "MMRM", visible = mmrm_yml$visible)
        for (it in mmrm_yml$items) {
            if (identical(it$type, "Image")) {
                el <- jmvcore::Image$new(options = opts, name = it$name, title = it$title, width = 650, height = 450, renderFun = it$renderFun, visible = it$visible)
            } else {
                el <- jmvcore::Table$new(options = opts, name = it$name, title = it$title, visible = it$visible, columns = list(list(name = "x", title = "X", type = "text")))
            }
            ev <- opts$eval(it$visible)
            expect_true(is.logical(ev) && length(ev) == 1L, info = paste("non-logical visible eval for", it$name, ":", deparse(ev)))
            el$setVisible(ev)
            g$add(el)
        }
        g
    }

    g_wide_off <- build_vis_group(make_mmrm_opts(
        dataFormat = "wide", showMmrm = FALSE,
        showMmrmFit = TRUE, showMmrmAnova = TRUE, showMmrmParams = TRUE,
        showMmrmEmm = TRUE, showMmrmContrasts = TRUE, showMmrmCovMat = TRUE, showMmrmPlot = TRUE
    ))
    expect_false(g_wide_off$visible)
    for (it in mmrm_yml$items) {
        expect_false(g_wide_off$get(it$name)$visible, info = paste("wide/off:", it$name))
    }

    g_wide_on <- build_vis_group(make_mmrm_opts(
        dataFormat = "wide", showMmrm = TRUE,
        showMmrmFit = TRUE, showMmrmAnova = FALSE, showMmrmParams = TRUE,
        showMmrmEmm = TRUE, showMmrmContrasts = FALSE, showMmrmCovMat = FALSE, showMmrmPlot = TRUE
    ))
    expect_true(g_wide_on$visible)
    expect_true(g_wide_on$get("mmrmFitTable")$visible)
    expect_false(g_wide_on$get("mmrmAnovaTable")$visible)
    expect_true(g_wide_on$get("mmrmParamsTable")$visible)
    expect_true(g_wide_on$get("mmrmEmmTable")$visible)
    expect_false(g_wide_on$get("mmrmContrastsTable")$visible)
    expect_false(g_wide_on$get("mmrmCovTable")$visible)
    expect_true(g_wide_on$get("mmrmPlot")$visible)

    g_long <- build_vis_group(make_mmrm_opts(
        dataFormat = "long", showMmrm = FALSE,
        showMmrmFit = TRUE, showMmrmAnova = TRUE, showMmrmParams = FALSE,
        showMmrmEmm = TRUE, showMmrmContrasts = TRUE, showMmrmCovMat = TRUE, showMmrmPlot = FALSE
    ))
    expect_true(g_long$visible)
    expect_true(g_long$get("mmrmFitTable")$visible)
    expect_true(g_long$get("mmrmAnovaTable")$visible)
    expect_false(g_long$get("mmrmParamsTable")$visible)
    expect_true(g_long$get("mmrmEmmTable")$visible)
    expect_true(g_long$get("mmrmContrastsTable")$visible)
    expect_true(g_long$get("mmrmCovTable")$visible)
    expect_false(g_long$get("mmrmPlot")$visible)
})
