
# ==============================================================================
# Helper: Shared REML MMRM Engine & LS-Means Trajectory Plotter
# Used by mMNV (Repeated Measures & Profile Analysis)
# Implements profiled REML with visit-pattern grouping, 12 PD-guaranteed
# covariance structures, exact analytical Fisher information, Fai & Cornelius
# (1996) Satterthwaite df, and Kenward & Roger (1997) adjusted inference.
# ==============================================================================

.mmrmAllCovStructs <- function() {
    c("un", "adh", "ad", "toeph", "toep", "arh1", "ar1", "sp_exph", "sp_exp", "csh", "cs", "diag")
}

.mmrmCovStructLabel <- function(cov_struct, translate_fn = NULL) {
    tr <- function(txt) if (is.function(translate_fn)) translate_fn(txt) else txt
    switch(as.character(cov_struct)[1L],
        "un"      = tr("Unstructured (UN)"),
        "ad"      = tr("Ante-Dependence (AD)"),
        "adh"     = tr("Heterogeneous Ante-Dependence (ADH)"),
        "toep"    = tr("Toeplitz (TOEP)"),
        "toeph"   = tr("Heterogeneous Toeplitz (TOEPH)"),
        "ar1"     = tr("Autoregressive AR(1)"),
        "arh1"    = tr("Heterogeneous AR(1) (ARH(1))"),
        "sp_exp"  = tr("Spatial Exponential (SP_EXP)"),
        "sp_exph" = tr("Heterogeneous Spatial Exp (SP_EXPH)"),
        "cs"      = tr("Compound Symmetry (CS)"),
        "csh"     = tr("Heterogeneous CS (CSH)"),
        "diag"    = tr("Diagonal / Independent Het. (DIAG)"),
        tr("Unstructured (UN)")
    )
}

.mmrmDfMethodLabel <- function(df_method, translate_fn = NULL) {
    tr <- function(txt) if (is.function(translate_fn)) translate_fn(txt) else txt
    switch(as.character(df_method)[1L],
        "kr"            = tr("Kenward-Roger"),
        "satterthwaite" = tr("Satterthwaite"),
        tr("Kenward-Roger")
    )
}

.mmrmCovParamCount <- function(K, cov_struct) {
    K <- as.integer(K)
    switch(as.character(cov_struct)[1L],
        "un"      = as.integer(K * (K + 1L) / 2L),
        "ad"      = as.integer(K),
        "adh"     = as.integer(2L * K - 1L),
        "cs"      = 2L,
        "csh"     = as.integer(K + 1L),
        "ar1"     = 2L,
        "arh1"    = as.integer(K + 1L),
        "sp_exp"  = 2L,
        "sp_exph" = as.integer(K + 1L),
        "toep"    = as.integer(K),
        "toeph"   = as.integer(2L * K - 1L),
        "diag"    = as.integer(K),
        as.integer(K * (K + 1L) / 2L)
    )
}

.mmrmExtractVisitTimes <- function(visit_levels) {
    K <- length(visit_levels)
    v_chr <- trimws(as.character(visit_levels))
    # Try direct numeric conversion first
    t_num <- suppressWarnings(as.numeric(v_chr))
    fallback <- FALSE
    if (any(!is.finite(t_num))) {
        # Extract last numeric token from each label (e.g. "W0", "Day_14", "Visit 2.5")
        t_ext <- unname(vapply(v_chr, function(lbl) {
            m <- gregexpr("[-+]?[0-9]*\\.?[0-9]+", lbl, perl = TRUE)
            vals <- regmatches(lbl, m)[[1L]]
            if (length(vals) == 0L) return(NA_real_)
            suppressWarnings(as.numeric(vals[length(vals)]))
        }, numeric(1)))
        if (all(is.finite(t_ext)) && length(unique(t_ext)) == K) {
            diffs <- diff(t_ext)
            if (all(diffs > 0)) {
                t_num <- t_ext
            } else if (all(diffs < 0)) {
                t_num <- -t_ext
            } else {
                t_num <- as.numeric(seq_len(K))
                fallback <- TRUE
            }
        } else {
            t_num <- as.numeric(seq_len(K))
            fallback <- TRUE
        }
    } else if (length(unique(t_num)) != K) {
        t_num <- as.numeric(seq_len(K))
        fallback <- TRUE
    } else {
        diffs <- diff(t_num)
        if (all(diffs < 0)) {
            t_num <- -t_num
        } else if (!all(diffs > 0)) {
            t_num <- as.numeric(seq_len(K))
            fallback <- TRUE
        }
    }
    step_scale <- if (K >= 2L) stats::median(diff(sort(t_num))) else 1
    if (!is.finite(step_scale) || step_scale <= 0) step_scale <- 1
    D_mat <- abs(outer(t_num, t_num, "-")) / step_scale
    list(times = t_num, D_mat = D_mat, step_scale = step_scale, fallback = fallback)
}

.mmrmAdCor <- function(rhos) {
    m <- length(rhos)
    K <- m + 1L
    R <- diag(1, K)
    if (m == 0L) return(R)
    for (a in seq_len(K - 1L)) {
        prod_r <- 1
        for (b in (a + 1L):K) {
            prod_r <- prod_r * rhos[b - 1L]
            R[a, b] <- prod_r
            R[b, a] <- prod_r
        }
    }
    R
}

.mmrmPacfToCor <- function(pacf_vec) {
    m <- length(pacf_vec)
    K <- m + 1L
    if (m == 0L) {
        return(matrix(1, 1L, 1L))
    }
    phi <- matrix(0, m, m)
    r <- numeric(m)
    r[1L] <- pacf_vec[1L]
    phi[1L, 1L] <- pacf_vec[1L]
    if (m >= 2L) {
        for (k in 2L:m) {
            phi[k, k] <- pacf_vec[k]
            for (j in seq_len(k - 1L)) {
                phi[k, j] <- phi[k - 1L, j] - phi[k, k] * phi[k - 1L, k - j]
            }
            r[k] <- sum(phi[k, seq_len(k)] * c(rev(r[seq_len(k - 1L)]), 1))
        }
    }
    r_full <- c(1, r)
    lag_mat <- abs(outer(seq_len(K), seq_len(K), "-")) + 1L
    matrix(r_full[lag_mat], K, K)
}

.mmrmUnpackCov <- function(par, K, cov_struct, D_mat = NULL) {
    K <- as.integer(K)
    eps <- 1e-5
    if (cov_struct == "un") {
        L <- matrix(0, K, K)
        diag(L) <- exp(pmin(pmax(par[seq_len(K)], -15), 15))
        if (K >= 2L) {
            L[lower.tri(L)] <- par[(K + 1L):length(par)]
        }
        S <- tcrossprod(L)
        return(0.5 * (S + t(S)))
    }
    if (cov_struct == "ad") {
        s2 <- exp(pmin(pmax(par[1L], -30), 30))
        rhos <- (1 - eps) * tanh(par[2L:K])
        R <- .mmrmAdCor(rhos)
        return(s2 * R)
    }
    if (cov_struct == "adh") {
        sds <- exp(pmin(pmax(par[seq_len(K)], -15), 15))
        rhos <- (1 - eps) * tanh(par[(K + 1L):(2L * K - 1L)])
        R <- .mmrmAdCor(rhos)
        S <- outer(sds, sds) * R
        return(0.5 * (S + t(S)))
    }
    if (cov_struct == "cs") {
        s2 <- exp(pmin(pmax(par[1L], -30), 30))
        rho_min <- -1 / (K - 1) + eps
        rho_max <- 1 - eps
        rho <- rho_min + (rho_max - rho_min) * stats::plogis(par[2L])
        S <- matrix(s2 * rho, K, K)
        diag(S) <- s2
        return(S)
    }
    if (cov_struct == "csh") {
        sds <- exp(pmin(pmax(par[seq_len(K)], -15), 15))
        rho_min <- -1 / (K - 1) + eps
        rho_max <- 1 - eps
        rho <- rho_min + (rho_max - rho_min) * stats::plogis(par[K + 1L])
        R <- matrix(rho, K, K)
        diag(R) <- 1
        S <- outer(sds, sds) * R
        return(0.5 * (S + t(S)))
    }
    if (cov_struct == "ar1") {
        s2 <- exp(pmin(pmax(par[1L], -30), 30))
        rho <- (1 - eps) * tanh(par[2L])
        lag_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        return(s2 * (rho^lag_mat))
    }
    if (cov_struct == "arh1") {
        sds <- exp(pmin(pmax(par[seq_len(K)], -15), 15))
        rho <- (1 - eps) * tanh(par[K + 1L])
        lag_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        S <- outer(sds, sds) * (rho^lag_mat)
        return(0.5 * (S + t(S)))
    }
    if (cov_struct == "sp_exp") {
        if (is.null(D_mat)) D_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        s2 <- exp(pmin(pmax(par[1L], -30), 30))
        phi <- exp(pmin(pmax(par[2L], -13), 4))
        return(s2 * exp(-phi * D_mat))
    }
    if (cov_struct == "sp_exph") {
        if (is.null(D_mat)) D_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        sds <- exp(pmin(pmax(par[seq_len(K)], -15), 15))
        phi <- exp(pmin(pmax(par[K + 1L], -13), 4))
        S <- outer(sds, sds) * exp(-phi * D_mat)
        return(0.5 * (S + t(S)))
    }
    if (cov_struct == "toep") {
        s2 <- exp(pmin(pmax(par[1L], -30), 30))
        pacf <- (1 - eps) * tanh(par[2L:K])
        R <- .mmrmPacfToCor(pacf)
        S <- s2 * R
        return(0.5 * (S + t(S)))
    }
    if (cov_struct == "toeph") {
        sds <- exp(pmin(pmax(par[seq_len(K)], -15), 15))
        pacf <- (1 - eps) * tanh(par[(K + 1L):(2L * K - 1L)])
        R <- .mmrmPacfToCor(pacf)
        S <- outer(sds, sds) * R
        return(0.5 * (S + t(S)))
    }
    if (cov_struct == "diag") {
        s2_vec <- exp(pmin(pmax(par[seq_len(K)], -30), 30))
        return(diag(s2_vec, K))
    }
    stop("Unsupported MMRM covariance structure: ", cov_struct)
}

.mmrmInitPar <- function(blocks, X_all, y_all, K, cov_struct) {
    K <- as.integer(K)
    N <- length(blocks)
    ols_fit <- stats::lm.fit(X_all, y_all)
    res_all <- ols_fit$residuals
    res_all[!is.finite(res_all)] <- 0
    df_ols <- max(1, nrow(X_all) - ncol(X_all))
    s2_global <- sum(res_all^2) / df_ols
    if (!is.finite(s2_global) || s2_global <= 1e-12) {
        s2_global <- max(stats::var(y_all, na.rm = TRUE), 1)
    }

    # Gather residuals into N x K matrix
    R_mat <- matrix(NA_real_, nrow = N, ncol = K)
    pos <- 0L
    for (i in seq_len(N)) {
        m_i <- length(blocks[[i]]$idx)
        R_mat[i, blocks[[i]]$idx] <- res_all[(pos + 1L):(pos + m_i)]
        pos <- pos + m_i
    }

    # Empirical covariance with robust PD regularization
    S_emp <- matrix(0, K, K)
    diag_vars <- numeric(K)
    for (a in seq_len(K)) {
        va <- R_mat[, a]
        va <- va[is.finite(va)]
        diag_vars[a] <- if (length(va) >= 2L && stats::var(va) > 1e-10) stats::var(va) else s2_global
    }
    diag(S_emp) <- diag_vars
    if (K >= 2L) {
        for (a in seq_len(K - 1L)) {
            for (b in (a + 1L):K) {
                ok <- is.finite(R_mat[, a]) & is.finite(R_mat[, b])
                if (sum(ok) >= 3L) {
                    cov_ab <- stats::cov(R_mat[ok, a], R_mat[ok, b])
                    if (is.finite(cov_ab)) {
                        max_ab <- 0.85 * sqrt(diag_vars[a] * diag_vars[b])
                        cov_ab <- max(-max_ab, min(max_ab, cov_ab))
                        S_emp[a, b] <- cov_ab
                        S_emp[b, a] <- cov_ab
                    }
                }
            }
        }
    }
    eig <- eigen(0.5 * (S_emp + t(S_emp)), symmetric = TRUE)
    eig_floor <- max(0.05 * mean(diag_vars), 1e-8)
    eig_vals <- pmax(eig$values, eig_floor)
    S_pd <- eig$vectors %*% diag(eig_vals, K) %*% t(eig$vectors)
    S_pd <- 0.5 * (S_pd + t(S_pd))
    sds_emp <- sqrt(diag(S_pd))

    # Estimate average lag-1 correlation safely
    R_pd <- S_pd / outer(sds_emp, sds_emp)
    lag1_cors <- diag(R_pd[-K, -1L, drop = FALSE])
    rho1_init <- if (length(lag1_cors) > 0L && any(is.finite(lag1_cors))) {
        max(-0.6, min(0.85, mean(lag1_cors, na.rm = TRUE)))
    } else {
        0.3
    }
    eps <- 1e-5
    rho_min <- -1 / (K - 1) + eps
    rho_max <- 1 - eps

    if (cov_struct == "un") {
        L <- t(chol(S_pd))
        return(c(log(diag(L)), if (K >= 2L) L[lower.tri(L)] else numeric(0)))
    }
    if (cov_struct == "ad") {
        r_adj <- pmax(-0.85, pmin(0.85, lag1_cors))
        return(c(log(mean(diag(S_pd))), atanh(r_adj)))
    }
    if (cov_struct == "adh") {
        r_adj <- pmax(-0.85, pmin(0.85, lag1_cors))
        return(c(log(sds_emp), atanh(r_adj)))
    }
    if (cov_struct == "cs") {
        all_cors <- R_pd[upper.tri(R_pd)]
        rho_cs <- if (length(all_cors) > 0L && any(is.finite(all_cors))) mean(all_cors, na.rm = TRUE) else 0.2
        rho_cs <- max(rho_min + 0.05, min(rho_max - 0.05, rho_cs))
        u <- (rho_cs - rho_min) / (rho_max - rho_min)
        return(c(log(mean(diag(S_pd))), stats::qlogis(u)))
    }
    if (cov_struct == "csh") {
        all_cors <- R_pd[upper.tri(R_pd)]
        rho_cs <- if (length(all_cors) > 0L && any(is.finite(all_cors))) mean(all_cors, na.rm = TRUE) else 0.2
        rho_cs <- max(rho_min + 0.05, min(rho_max - 0.05, rho_cs))
        u <- (rho_cs - rho_min) / (rho_max - rho_min)
        return(c(log(sds_emp), stats::qlogis(u)))
    }
    if (cov_struct == "ar1") {
        return(c(log(mean(diag(S_pd))), atanh(max(-0.9, min(0.9, rho1_init)))))
    }
    if (cov_struct == "arh1") {
        return(c(log(sds_emp), atanh(max(-0.9, min(0.9, rho1_init)))))
    }
    if (cov_struct == "sp_exp") {
        phi0 <- if (is.finite(rho1_init) && rho1_init > 0.05 && rho1_init < 0.99) -log(rho1_init) else 0.5
        return(c(log(mean(diag(S_pd))), log(max(0.05, min(5.0, phi0)))))
    }
    if (cov_struct == "sp_exph") {
        phi0 <- if (is.finite(rho1_init) && rho1_init > 0.05 && rho1_init < 0.99) -log(rho1_init) else 0.5
        return(c(log(sds_emp), log(max(0.05, min(5.0, phi0)))))
    }
    if (cov_struct == "toep") {
        return(c(log(mean(diag(S_pd))), rep(0, K - 1L)))
    }
    if (cov_struct == "toeph") {
        return(c(log(sds_emp), rep(0, K - 1L)))
    }
    if (cov_struct == "diag") {
        return(log(pmax(diag(S_pd), 1e-8)))
    }
    stop("Unsupported MMRM covariance structure: ", cov_struct)
}

.mmrmGroupPatterns <- function(blocks) {
    pat_keys <- vapply(blocks, function(b) paste(b$idx, collapse = ","), character(1))
    u_pats <- unique(pat_keys)
    lapply(u_pats, function(pk) {
        members <- blocks[pat_keys == pk]
        list(
            idx = members[[1L]]$idx,
            blocks = members,
            m = length(members)
        )
    })
}

.mmrmFitReml <- function(blocks, X_all, y_all, K, cov_struct = "un", D_mat = NULL) {
    K <- as.integer(K)
    if (is.null(D_mat)) {
        D_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
    }
    n_obs <- nrow(X_all)
    p_fix <- ncol(X_all)
    q <- .mmrmCovParamCount(K, cov_struct)

    # Reorder X_all / y_all to match block order so residual indexing is exact
    X_ord <- do.call(rbind, lapply(blocks, `[[`, "X"))
    y_ord <- unlist(lapply(blocks, `[[`, "y"), use.names = FALSE)

    pat_groups <- .mmrmGroupPatterns(blocks)
    par0 <- .mmrmInitPar(blocks, X_ord, y_ord, K, cov_struct)

    # Tiny cache to share Cholesky/GLS pieces between obj(par) and gr(par)
    cache <- new.env(parent = emptyenv())
    cache$par <- NULL
    cache$val <- NULL

    eval_state <- function(par) {
        if (!is.null(cache$par) && length(par) == length(cache$par) && isTRUE(all(par == cache$par))) {
            return(cache$val)
        }
        if (any(!is.finite(par))) {
            return(NULL)
        }
        Sigma <- tryCatch(.mmrmUnpackCov(par, K, cov_struct, D_mat = D_mat), error = function(e) NULL)
        if (is.null(Sigma) || any(!is.finite(Sigma))) return(NULL)
        chol_S <- tryCatch(chol(Sigma), error = function(e) NULL)
        if (is.null(chol_S)) return(NULL)

        XtVinvX <- matrix(0, p_fix, p_fix)
        XtVinvy <- numeric(p_fix)
        ytVinvy <- 0
        sum_logdet_V <- 0
        pat_cache <- vector("list", length(pat_groups))

        for (p_idx in seq_along(pat_groups)) {
            pg <- pat_groups[[p_idx]]
            idx <- pg$idx
            V_pat <- Sigma[idx, idx, drop = FALSE]
            cV <- tryCatch(chol(V_pat), error = function(e) NULL)
            if (is.null(cV)) return(NULL)
            logdet_V <- 2 * sum(log(diag(cV)))
            V_inv <- chol2inv(cV)
            sum_logdet_V <- sum_logdet_V + pg$m * logdet_V

            Vinv_X_list <- vector("list", pg$m)
            Vinv_y_list <- vector("list", pg$m)
            for (bi in seq_len(pg$m)) {
                b <- pg$blocks[[bi]]
                vx <- V_inv %*% b$X
                vy <- as.numeric(V_inv %*% b$y)
                XtVinvX <- XtVinvX + crossprod(b$X, vx)
                XtVinvy <- XtVinvy + as.numeric(crossprod(b$X, vy))
                ytVinvy <- ytVinvy + sum(b$y * vy)
                Vinv_X_list[[bi]] <- vx
                Vinv_y_list[[bi]] <- vy
            }
            pat_cache[[p_idx]] <- list(V_inv = V_inv, Vinv_X = Vinv_X_list, Vinv_y = Vinv_y_list)
        }

        cH <- tryCatch(chol(0.5 * (XtVinvX + t(XtVinvX))), error = function(e) NULL)
        if (is.null(cH)) return(NULL)
        logdet_H <- 2 * sum(log(diag(cH)))
        Phi <- chol2inv(cH)
        beta <- as.numeric(Phi %*% XtVinvy)
        rss <- ytVinvy - sum(beta * XtVinvy)
        if (!is.finite(rss) || rss <= 0) return(NULL)

        nll <- 0.5 * ((n_obs - p_fix) * log(2 * pi) + sum_logdet_V + logdet_H + rss)
        if (!is.finite(nll)) return(NULL)

        res <- list(
            nll = nll,
            Sigma = Sigma,
            beta = beta,
            Phi = 0.5 * (Phi + t(Phi)),
            pat_cache = pat_cache
        )
        cache$par <- par
        cache$val <- res
        res
    }

    obj_fn <- function(par) {
        st <- eval_state(par)
        if (is.null(st)) return(1e12)
        st$nll
    }

    gr_fn <- function(par) {
        st <- eval_state(par)
        if (is.null(st)) return(rep(0, q))
        Phi <- st$Phi
        beta <- st$beta
        eps_fd <- 1e-6

        # Precompute V_inv %*% r for every subject once
        Vinv_r_by_pat <- vector("list", length(pat_groups))
        for (p_idx in seq_along(pat_groups)) {
            pg <- pat_groups[[p_idx]]
            pc <- st$pat_cache[[p_idx]]
            vr_list <- vector("list", pg$m)
            for (bi in seq_len(pg$m)) {
                vr_list[[bi]] <- pc$Vinv_y[[bi]] - as.numeric(pc$Vinv_X[[bi]] %*% beta)
            }
            Vinv_r_by_pat[[p_idx]] <- vr_list
        }

        grad <- numeric(q)
        for (m in seq_len(q)) {
            p_plus <- par; p_plus[m] <- p_plus[m] + eps_fd
            p_minus <- par; p_minus[m] <- p_minus[m] - eps_fd
            S_p <- tryCatch(.mmrmUnpackCov(p_plus, K, cov_struct, D_mat = D_mat), error = function(e) NULL)
            S_m <- tryCatch(.mmrmUnpackCov(p_minus, K, cov_struct, D_mat = D_mat), error = function(e) NULL)
            if (is.null(S_p) || is.null(S_m)) {
                grad[m] <- 0
                next
            }
            dS <- (S_p - S_m) / (2 * eps_fd)

            tr_Vinv_dV <- 0
            tr_Phi_XtVinvdVVinvX <- 0
            quad_r <- 0
            for (p_idx in seq_along(pat_groups)) {
                pg <- pat_groups[[p_idx]]
                pc <- st$pat_cache[[p_idx]]
                dV <- dS[pg$idx, pg$idx, drop = FALSE]
                tr_Vinv_dV <- tr_Vinv_dV + pg$m * sum(pc$V_inv * t(dV))
                vr_list <- Vinv_r_by_pat[[p_idx]]
                for (bi in seq_len(pg$m)) {
                    vx <- pc$Vinv_X[[bi]]
                    vr <- vr_list[[bi]]
                    dV_vx <- dV %*% vx
                    tr_Phi_XtVinvdVVinvX <- tr_Phi_XtVinvdVVinvX + sum(Phi * crossprod(vx, dV_vx))
                    quad_r <- quad_r + sum(vr * as.numeric(dV %*% vr))
                }
            }
            grad[m] <- 0.5 * (tr_Vinv_dV - tr_Phi_XtVinvdVVinvX - quad_r)
        }
        grad[!is.finite(grad)] <- 0
        grad
    }

    opt1 <- tryCatch(
        stats::nlminb(
            start = par0,
            objective = obj_fn,
            gradient = gr_fn,
            control = list(eval.max = 2000L, iter.max = 800L, rel.tol = 1e-10, x.tol = 1e-10)
        ),
        error = function(e) list(par = par0, objective = obj_fn(par0), convergence = 1L, message = conditionMessage(e))
    )

    best_par <- opt1$par
    best_obj <- opt1$objective
    best_conv <- as.integer(opt1$convergence)
    best_msg <- if (!is.null(opt1$message)) as.character(opt1$message) else ""

    if (best_conv != 0L || !is.finite(best_obj) || best_obj >= 1e11) {
        opt2 <- tryCatch(
            stats::optim(
                par = best_par,
                fn = obj_fn,
                gr = gr_fn,
                method = "BFGS",
                control = list(maxit = 800L, reltol = 1e-10)
            ),
            error = function(e) NULL
        )
        if (!is.null(opt2) && is.finite(opt2$value) && opt2$value < best_obj) {
            best_par <- opt2$par
            best_obj <- opt2$value
            best_conv <- as.integer(opt2$convergence)
            best_msg <- if (!is.null(opt2$message)) as.character(opt2$message) else ""
        }
    }

    if (best_conv != 0L || !is.finite(best_obj) || best_obj >= 1e11) {
        opt3 <- tryCatch(
            stats::optim(
                par = best_par,
                fn = obj_fn,
                method = "Nelder-Mead",
                control = list(maxit = 3000L, reltol = 1e-9)
            ),
            error = function(e) NULL
        )
        if (!is.null(opt3) && is.finite(opt3$value) && opt3$value < best_obj) {
            best_par <- opt3$par
            best_obj <- opt3$value
            best_conv <- as.integer(opt3$convergence)
            best_msg <- if (!is.null(opt3$message)) as.character(opt3$message) else ""
        }
    }

    final_st <- eval_state(best_par)
    if (is.null(final_st)) {
        return(list(ok = FALSE, error = "Unable to obtain a positive-definite covariance matrix estimate."))
    }

    beta <- final_st$beta
    names(beta) <- colnames(X_all)
    Phi <- final_st$Phi
    dimnames(Phi) <- list(colnames(X_all), colnames(X_all))
    logLik <- -final_st$nll
    n_par_tot <- p_fix + q
    df_reml <- max(1, n_obs - p_fix)
    aic <- -2 * logLik + 2 * n_par_tot
    bic <- -2 * logLik + log(df_reml) * n_par_tot

    sp_phi <- if (cov_struct == "sp_exp") {
        exp(pmin(pmax(best_par[2L], -13), 4))
    } else if (cov_struct == "sp_exph") {
        exp(pmin(pmax(best_par[K + 1L], -13), 4))
    } else {
        NULL
    }

    list(
        ok = TRUE,
        par = best_par,
        Sigma = final_st$Sigma,
        beta = beta,
        Phi = Phi,
        logLik = logLik,
        aic = aic,
        bic = bic,
        n_obs = n_obs,
        n_subj = length(blocks),
        p = p_fix,
        q = q,
        K = K,
        cov_struct = cov_struct,
        D_mat = D_mat,
        sp_phi = sp_phi,
        converged = (best_conv == 0L),
        conv_code = best_conv,
        conv_msg = best_msg,
        blocks = blocks,
        pat_groups = pat_groups
    )
}

.mmrmNaturalDerivs <- function(Sigma, cov_struct, D_mat = NULL, sp_phi = NULL) {
    K <- nrow(Sigma)
    zero_mat <- matrix(0, K, K)
    make_d2 <- function(q) {
        dm <- vector("list", q * q)
        dim(dm) <- c(q, q)
        dm
    }

    if (cov_struct == "un") {
        q <- as.integer(K * (K + 1L) / 2L)
        dS <- vector("list", q)
        idx <- 0L
        for (a in seq_len(K)) {
            for (b in a:K) {
                idx <- idx + 1L
                M <- zero_mat
                M[a, b] <- 1
                M[b, a] <- 1
                dS[[idx]] <- M
            }
        }
        return(list(dSigma = dS, d2Sigma = NULL))
    }

    if (cov_struct == "cs") {
        dS <- list(diag(1, K), matrix(1, K, K))
        return(list(dSigma = dS, d2Sigma = NULL))
    }

    if (cov_struct == "toep") {
        lag_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        dS <- lapply(0L:(K - 1L), function(h) {
            M <- zero_mat
            M[lag_mat == h] <- 1
            M
        })
        return(list(dSigma = dS, d2Sigma = NULL))
    }

    if (cov_struct == "ar1") {
        s2 <- Sigma[1L, 1L]
        rho <- if (K >= 2L && s2 > 0) Sigma[1L, 2L] / s2 else 0
        lag_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        R <- rho^lag_mat
        dR <- zero_mat
        d2R <- zero_mat
        for (h in seq_len(K - 1L)) {
            mask <- (lag_mat == h)
            dR[mask] <- if (h == 1L) 1 else h * (rho^(h - 1L))
            if (h >= 2L) {
                d2R[mask] <- if (h == 2L) 2 else h * (h - 1L) * (rho^(h - 2L))
            }
        }
        dS <- list(R, s2 * dR)
        d2 <- make_d2(2L)
        d2[[1L, 2L]] <- dR
        d2[[2L, 1L]] <- dR
        d2[[2L, 2L]] <- s2 * d2R
        return(list(dSigma = dS, d2Sigma = d2))
    }

    if (cov_struct == "csh") {
        sds <- sqrt(pmax(diag(Sigma), 1e-12))
        rho <- if (K >= 2L) Sigma[1L, 2L] / (sds[1L] * sds[2L]) else 0
        R <- matrix(rho, K, K)
        diag(R) <- 1
        q <- as.integer(K + 1L)
        dS <- vector("list", q)
        d2 <- make_d2(q)

        for (a in seq_len(K)) {
            M <- zero_mat
            for (b in seq_len(K)) {
                if (b == a) {
                    M[a, a] <- 2 * sds[a]
                } else {
                    M[a, b] <- sds[b] * rho
                    M[b, a] <- sds[b] * rho
                }
            }
            dS[[a]] <- M

            M2 <- zero_mat
            M2[a, a] <- 2
            d2[[a, a]] <- M2
        }
        M_rho <- outer(sds, sds)
        diag(M_rho) <- 0
        dS[[q]] <- M_rho

        if (K >= 2L) {
            for (a in seq_len(K)) {
                for (b in seq_len(K)) {
                    if (b > a) {
                        M2 <- zero_mat
                        M2[a, b] <- rho
                        M2[b, a] <- rho
                        d2[[a, b]] <- M2
                        d2[[b, a]] <- M2
                    }
                }
                M2r <- zero_mat
                for (b in seq_len(K)) {
                    if (b != a) {
                        M2r[a, b] <- sds[b]
                        M2r[b, a] <- sds[b]
                    }
                }
                d2[[a, q]] <- M2r
                d2[[q, a]] <- M2r
            }
        }
        return(list(dSigma = dS, d2Sigma = d2))
    }

    if (cov_struct == "arh1") {
        sds <- sqrt(pmax(diag(Sigma), 1e-12))
        rho <- if (K >= 2L) Sigma[1L, 2L] / (sds[1L] * sds[2L]) else 0
        lag_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        R <- rho^lag_mat
        dR <- zero_mat
        d2R <- zero_mat
        for (h in seq_len(K - 1L)) {
            mask <- (lag_mat == h)
            dR[mask] <- if (h == 1L) 1 else h * (rho^(h - 1L))
            if (h >= 2L) {
                d2R[mask] <- if (h == 2L) 2 else h * (h - 1L) * (rho^(h - 2L))
            }
        }
        q <- as.integer(K + 1L)
        dS <- vector("list", q)
        d2 <- make_d2(q)
        sd_out <- outer(sds, sds)

        for (a in seq_len(K)) {
            M <- zero_mat
            for (b in seq_len(K)) {
                if (b == a) {
                    M[a, a] <- 2 * sds[a]
                } else {
                    M[a, b] <- sds[b] * R[a, b]
                    M[b, a] <- sds[b] * R[a, b]
                }
            }
            dS[[a]] <- M

            M2 <- zero_mat
            M2[a, a] <- 2
            d2[[a, a]] <- M2
        }
        dS[[q]] <- sd_out * dR
        d2[[q, q]] <- sd_out * d2R

        if (K >= 2L) {
            for (a in seq_len(K)) {
                for (b in seq_len(K)) {
                    if (b > a) {
                        M2 <- zero_mat
                        M2[a, b] <- R[a, b]
                        M2[b, a] <- R[a, b]
                        d2[[a, b]] <- M2
                        d2[[b, a]] <- M2
                    }
                }
                M2r <- zero_mat
                for (b in seq_len(K)) {
                    if (b != a) {
                        M2r[a, b] <- sds[b] * dR[a, b]
                        M2r[b, a] <- sds[b] * dR[a, b]
                    }
                }
                d2[[a, q]] <- M2r
                d2[[q, a]] <- M2r
            }
        }
        return(list(dSigma = dS, d2Sigma = d2))
    }

    if (cov_struct == "toeph") {
        sds <- sqrt(pmax(diag(Sigma), 1e-12))
        lag_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        r_lags <- numeric(K - 1L)
        for (h in seq_len(K - 1L)) {
            r_lags[h] <- Sigma[1L, 1L + h] / (sds[1L] * sds[1L + h])
        }
        r_full <- c(1, r_lags)
        R <- matrix(r_full[lag_mat + 1L], K, K)
        sd_out <- outer(sds, sds)
        q <- as.integer(2L * K - 1L)
        dS <- vector("list", q)
        d2 <- make_d2(q)

        for (a in seq_len(K)) {
            M <- zero_mat
            for (b in seq_len(K)) {
                if (b == a) {
                    M[a, a] <- 2 * sds[a]
                } else {
                    M[a, b] <- sds[b] * R[a, b]
                    M[b, a] <- sds[b] * R[a, b]
                }
            }
            dS[[a]] <- M

            M2 <- zero_mat
            M2[a, a] <- 2
            d2[[a, a]] <- M2
        }
        for (h in seq_len(K - 1L)) {
            Mh <- zero_mat
            mask <- (lag_mat == h)
            Mh[mask] <- sd_out[mask]
            dS[[K + h]] <- Mh
        }
        for (a in seq_len(K)) {
            for (b in seq_len(K)) {
                if (b > a) {
                    M2 <- zero_mat
                    M2[a, b] <- R[a, b]
                    M2[b, a] <- R[a, b]
                    d2[[a, b]] <- M2
                    d2[[b, a]] <- M2
                }
            }
            for (h in seq_len(K - 1L)) {
                M2h <- zero_mat
                for (b in seq_len(K)) {
                    if (abs(a - b) == h) {
                        M2h[a, b] <- sds[b]
                        M2h[b, a] <- sds[b]
                    }
                }
                d2[[a, K + h]] <- M2h
                d2[[K + h, a]] <- M2h
            }
        }
        return(list(dSigma = dS, d2Sigma = d2))
    }

    if (cov_struct == "diag") {
        dS <- lapply(seq_len(K), function(a) {
            M <- zero_mat
            M[a, a] <- 1
            M
        })
        return(list(dSigma = dS, d2Sigma = NULL))
    }

    if (cov_struct %in% c("ad", "adh")) {
        sds <- sqrt(pmax(diag(Sigma), 1e-12))
        s2 <- Sigma[1L, 1L]
        rhos <- numeric(K - 1L)
        for (m in seq_len(K - 1L)) {
            rhos[m] <- if (cov_struct == "ad") Sigma[m, m + 1L] / s2 else Sigma[m, m + 1L] / (sds[m] * sds[m + 1L])
        }
        R <- .mmrmAdCor(rhos)
        make_ad_dR <- function(m) {
            M <- zero_mat
            for (a in seq_len(m)) {
                for (b in (m + 1L):K) {
                    idx_l <- setdiff(a:(b - 1L), m)
                    val <- if (length(idx_l) == 0L) 1 else prod(rhos[idx_l])
                    M[a, b] <- val
                    M[b, a] <- val
                }
            }
            M
        }
        make_ad_d2R <- function(m, r) {
            m1 <- min(m, r); m2 <- max(m, r)
            M <- zero_mat
            for (a in seq_len(m1)) {
                for (b in (m2 + 1L):K) {
                    idx_l <- setdiff(a:(b - 1L), c(m1, m2))
                    val <- if (length(idx_l) == 0L) 1 else prod(rhos[idx_l])
                    M[a, b] <- val
                    M[b, a] <- val
                }
            }
            M
        }
        dR_list <- lapply(seq_len(K - 1L), make_ad_dR)

        if (cov_struct == "ad") {
            q <- as.integer(K)
            dS <- vector("list", q)
            d2 <- make_d2(q)
            dS[[1L]] <- R
            for (m in seq_len(K - 1L)) {
                dS[[1L + m]] <- s2 * dR_list[[m]]
                d2[[1L, 1L + m]] <- dR_list[[m]]
                d2[[1L + m, 1L]] <- dR_list[[m]]
            }
            if (K >= 3L) {
                for (m in seq_len(K - 2L)) {
                    for (r in (m + 1L):(K - 1L)) {
                        M2 <- s2 * make_ad_d2R(m, r)
                        d2[[1L + m, 1L + r]] <- M2
                        d2[[1L + r, 1L + m]] <- M2
                    }
                }
            }
            return(list(dSigma = dS, d2Sigma = d2))
        }

        # adh
        q <- as.integer(2L * K - 1L)
        dS <- vector("list", q)
        d2 <- make_d2(q)
        sd_out <- outer(sds, sds)
        for (a in seq_len(K)) {
            M <- zero_mat
            for (b in seq_len(K)) {
                if (b == a) {
                    M[a, a] <- 2 * sds[a]
                } else {
                    M[a, b] <- sds[b] * R[a, b]
                    M[b, a] <- sds[b] * R[a, b]
                }
            }
            dS[[a]] <- M
            M2 <- zero_mat
            M2[a, a] <- 2
            d2[[a, a]] <- M2
        }
        for (m in seq_len(K - 1L)) {
            dS[[K + m]] <- sd_out * dR_list[[m]]
        }
        for (a in seq_len(K)) {
            for (b in seq_len(K)) {
                if (b > a) {
                    M2 <- zero_mat
                    M2[a, b] <- R[a, b]
                    M2[b, a] <- R[a, b]
                    d2[[a, b]] <- M2
                    d2[[b, a]] <- M2
                }
            }
            for (m in seq_len(K - 1L)) {
                dRm <- dR_list[[m]]
                M2m <- zero_mat
                for (b in seq_len(K)) {
                    if (b != a) {
                        val <- sds[b] * dRm[a, b]
                        if (val != 0) {
                            M2m[a, b] <- val
                            M2m[b, a] <- val
                        }
                    }
                }
                d2[[a, K + m]] <- M2m
                d2[[K + m, a]] <- M2m
            }
        }
        if (K >= 3L) {
            for (m in seq_len(K - 2L)) {
                for (r in (m + 1L):(K - 1L)) {
                    M2 <- sd_out * make_ad_d2R(m, r)
                    d2[[K + m, K + r]] <- M2
                    d2[[K + r, K + m]] <- M2
                }
            }
        }
        return(list(dSigma = dS, d2Sigma = d2))
    }

    if (cov_struct %in% c("sp_exp", "sp_exph")) {
        if (is.null(D_mat)) D_mat <- abs(outer(seq_len(K), seq_len(K), "-"))
        sds <- sqrt(pmax(diag(Sigma), 1e-12))
        if (is.null(sp_phi) || !is.finite(sp_phi)) {
            rho12 <- Sigma[1L, 2L] / (sds[1L] * sds[2L])
            d12 <- D_mat[1L, 2L]
            sp_phi <- if (is.finite(rho12) && rho12 > 0 && d12 > 0) -log(rho12) / d12 else 0.5
        }
        R <- exp(-sp_phi * D_mat)
        dR <- -D_mat * R
        d2R <- (D_mat^2) * R

        if (cov_struct == "sp_exp") {
            s2 <- Sigma[1L, 1L]
            dS <- list(R, s2 * dR)
            d2 <- make_d2(2L)
            d2[[1L, 2L]] <- dR
            d2[[2L, 1L]] <- dR
            d2[[2L, 2L]] <- s2 * d2R
            return(list(dSigma = dS, d2Sigma = d2))
        }

        # sp_exph
        q <- as.integer(K + 1L)
        dS <- vector("list", q)
        d2 <- make_d2(q)
        sd_out <- outer(sds, sds)
        for (a in seq_len(K)) {
            M <- zero_mat
            for (b in seq_len(K)) {
                if (b == a) {
                    M[a, a] <- 2 * sds[a]
                } else {
                    M[a, b] <- sds[b] * R[a, b]
                    M[b, a] <- sds[b] * R[a, b]
                }
            }
            dS[[a]] <- M
            M2 <- zero_mat
            M2[a, a] <- 2
            d2[[a, a]] <- M2
        }
        dS[[q]] <- sd_out * dR
        d2[[q, q]] <- sd_out * d2R
        for (a in seq_len(K)) {
            for (b in seq_len(K)) {
                if (b > a) {
                    M2 <- zero_mat
                    M2[a, b] <- R[a, b]
                    M2[b, a] <- R[a, b]
                    d2[[a, b]] <- M2
                    d2[[b, a]] <- M2
                }
            }
            M2p <- zero_mat
            for (b in seq_len(K)) {
                if (b != a) {
                    val <- sds[b] * dR[a, b]
                    M2p[a, b] <- val
                    M2p[b, a] <- val
                }
            }
            d2[[a, q]] <- M2p
            d2[[q, a]] <- M2p
        }
        return(list(dSigma = dS, d2Sigma = d2))
    }

    stop("Unsupported MMRM covariance structure: ", cov_struct)
}

.mmrmSafeSymInv <- function(M) {
    M <- 0.5 * (M + t(M))
    inv <- tryCatch(solve(M), error = function(e) NULL)
    if (!is.null(inv) && all(is.finite(inv))) {
        return(list(mat = 0.5 * (inv + t(inv)), singular = FALSE))
    }
    eig <- eigen(M, symmetric = TRUE)
    max_ev <- max(eig$values, na.rm = TRUE)
    if (!is.finite(max_ev) || max_ev <= 0) {
        return(list(mat = matrix(0, nrow(M), ncol(M)), singular = TRUE))
    }
    tol <- 1e-10 * max_ev
    inv_vals <- ifelse(eig$values > tol, 1 / eig$values, 0)
    pinv <- eig$vectors %*% diag(inv_vals, length(inv_vals)) %*% t(eig$vectors)
    list(mat = 0.5 * (pinv + t(pinv)), singular = TRUE)
}

.mmrmComputeInference <- function(fit, df_method = "kr") {
    derivs <- .mmrmNaturalDerivs(fit$Sigma, fit$cov_struct, D_mat = fit$D_mat, sp_phi = fit$sp_phi)
    dSigma <- derivs$dSigma
    d2Sigma <- derivs$d2Sigma
    q <- length(dSigma)
    p <- fit$p
    Phi <- fit$Phi
    pat_groups <- fit$pat_groups

    P_list <- lapply(seq_len(q), function(j) matrix(0, p, p))
    Q_mat <- vector("list", q * q); dim(Q_mat) <- c(q, q)
    R_mat <- vector("list", q * q); dim(R_mat) <- c(q, q)
    for (j in seq_len(q)) {
        for (k in seq_len(q)) {
            Q_mat[[j, k]] <- matrix(0, p, p)
            R_mat[[j, k]] <- matrix(0, p, p)
        }
    }
    tr_AA <- matrix(0, q, q)

    for (pg in pat_groups) {
        idx <- pg$idx
        V_pat <- fit$Sigma[idx, idx, drop = FALSE]
        cV <- chol(V_pat)
        V_inv <- chol2inv(cV)

        A_pat <- vector("list", q)
        dV_Vinv_pat <- vector("list", q)
        for (j in seq_len(q)) {
            dVj <- dSigma[[j]][idx, idx, drop = FALSE]
            A_pat[[j]] <- V_inv %*% dVj
            dV_Vinv_pat[[j]] <- dVj %*% V_inv
        }
        for (j in seq_len(q)) {
            for (k in j:q) {
                tr_val <- pg$m * sum(A_pat[[j]] * t(A_pat[[k]]))
                tr_AA[j, k] <- tr_AA[j, k] + tr_val
                if (k != j) tr_AA[k, j] <- tr_AA[k, j] + tr_val
            }
        }

        for (b in pg$blocks) {
            Xi <- b$X
            Vinv_Xi <- V_inv %*% Xi
            dV_Vinv_Xi <- vector("list", q)
            for (j in seq_len(q)) {
                dVj <- dSigma[[j]][idx, idx, drop = FALSE]
                dvx <- dVj %*% Vinv_Xi
                dV_Vinv_Xi[[j]] <- dvx
                P_list[[j]] <- P_list[[j]] - crossprod(Vinv_Xi, dvx)
            }
            for (j in seq_len(q)) {
                Vinv_dvx_j <- V_inv %*% dV_Vinv_Xi[[j]]
                for (k in j:q) {
                    Q_inc <- crossprod(dV_Vinv_Xi[[k]], Vinv_dvx_j)
                    Q_mat[[j, k]] <- Q_mat[[j, k]] + Q_inc
                    if (k != j) Q_mat[[k, j]] <- Q_mat[[k, j]] + t(Q_inc)

                    if (!is.null(d2Sigma) && !is.null(d2Sigma[[j, k]])) {
                        d2Vjk <- d2Sigma[[j, k]][idx, idx, drop = FALSE]
                        R_inc <- crossprod(Vinv_Xi, d2Vjk %*% Vinv_Xi)
                        R_mat[[j, k]] <- R_mat[[j, k]] + R_inc
                        if (k != j) R_mat[[k, j]] <- R_mat[[k, j]] + R_inc
                    }
                }
            }
        }
    }

    I_reml <- matrix(0, q, q)
    for (j in seq_len(q)) {
        Phi_Pj <- Phi %*% P_list[[j]]
        for (k in j:q) {
            Phi_Pk <- Phi %*% P_list[[k]]
            val <- 0.5 * (tr_AA[j, k] - 2 * sum(Phi * t(Q_mat[[j, k]])) + sum(Phi_Pj * t(Phi_Pk)))
            I_reml[j, k] <- val
            I_reml[k, j] <- val
        }
    }
    w_res <- .mmrmSafeSymInv(I_reml)
    W <- w_res$mat

    eff_df_method <- df_method
    kr_fallback <- NULL
    Phi_A <- Phi

    if (identical(df_method, "kr")) {
        build_phi_a <- function(use_r) {
            inner <- matrix(0, p, p)
            for (j in seq_len(q)) {
                for (k in seq_len(q)) {
                    term_jk <- Q_mat[[j, k]] - P_list[[j]] %*% Phi %*% P_list[[k]]
                    if (isTRUE(use_r)) {
                        term_jk <- term_jk - 0.25 * R_mat[[j, k]]
                    }
                    inner <- inner + W[j, k] * term_jk
                }
            }
            pa <- Phi + 2 * (Phi %*% inner %*% Phi)
            0.5 * (pa + t(pa))
        }
        is_pd <- function(M) {
            if (any(!is.finite(M))) return(FALSE)
            evs <- tryCatch(eigen(M, symmetric = TRUE, only.values = TRUE)$values, error = function(e) NA_real_)
            all(is.finite(evs)) && min(evs) > 1e-12
        }

        pa_full <- build_phi_a(use_r = !is.null(d2Sigma))
        if (is_pd(pa_full)) {
            Phi_A <- pa_full
        } else {
            pa_lin <- build_phi_a(use_r = FALSE)
            if (is_pd(pa_lin)) {
                Phi_A <- pa_lin
                kr_fallback <- "kr_linear"
            } else {
                Phi_A <- Phi
                eff_df_method <- "satterthwaite"
                kr_fallback <- "satterthwaite"
            }
        }
    }
    dimnames(Phi_A) <- dimnames(Phi)

    list(
        beta = fit$beta,
        Phi = Phi,
        Phi_A = Phi_A,
        I_reml = I_reml,
        W = W,
        P_list = P_list,
        n_obs = fit$n_obs,
        p = fit$p,
        q = q,
        info_singular = isTRUE(w_res$singular),
        df_method_req = df_method,
        df_method_eff = eff_df_method,
        kr_fallback = kr_fallback
    )
}

.mmrmSatt1Df <- function(c_vec, Phi, P_list, W, df_cap) {
    v_c <- as.numeric(crossprod(c_vec, Phi %*% c_vec))
    if (!is.finite(v_c) || v_c <= 0) return(NA_real_)
    Phi_c <- as.numeric(Phi %*% c_vec)
    g_c <- vapply(P_list, function(Pj) -as.numeric(crossprod(Phi_c, Pj %*% Phi_c)), numeric(1))
    denom <- as.numeric(crossprod(g_c, W %*% g_c))
    if (!is.finite(denom) || denom <= 1e-14 * v_c^2) {
        return(df_cap)
    }
    ddf <- 2 * v_c^2 / denom
    if (!is.finite(ddf) || ddf <= 0) return(df_cap)
    min(max(ddf, 1), df_cap)
}

.mmrmSattMultiDf <- function(L, Phi, P_list, W, df_cap) {
    m <- nrow(L)
    if (m == 1L) {
        return(.mmrmSatt1Df(as.numeric(L[1L, ]), Phi, P_list, W, df_cap))
    }
    C <- 0.5 * ((L %*% Phi %*% t(L)) + t(L %*% Phi %*% t(L)))
    eig <- eigen(C, symmetric = TRUE)
    if (any(!is.finite(eig$values)) || min(eig$values) <= 1e-12) {
        return(df_cap)
    }
    L_tilde <- diag(1 / sqrt(eig$values), m) %*% t(eig$vectors) %*% L
    nus <- vapply(seq_len(m), function(r) .mmrmSatt1Df(as.numeric(L_tilde[r, ]), Phi, P_list, W, df_cap), numeric(1))
    if (any(!is.finite(nus))) return(df_cap)
    if (any(nus <= 2)) {
        return(min(max(min(nus), 1), df_cap))
    }
    E_val <- sum(nus / (nus - 2))
    if (!is.finite(E_val) || E_val <= m) return(df_cap)
    ddf <- 2 * E_val / (E_val - m)
    if (!is.finite(ddf)) return(df_cap)
    min(max(ddf, 1), df_cap)
}

.mmrmTestContrast <- function(L, inf, df_method = NULL) {
    if (is.null(dim(L))) {
        L <- matrix(as.numeric(L), nrow = 1L)
    } else {
        L <- as.matrix(L)
    }
    if (is.null(df_method)) df_method <- inf$df_method_eff
    if (identical(df_method, "kr") && !identical(inf$df_method_eff, "kr")) {
        df_method <- inf$df_method_eff
    }

    # Ensure full row rank
    if (nrow(L) > 1L) {
        qr_Lt <- qr(t(L))
        if (qr_Lt$rank < nrow(L)) {
            L <- L[qr_Lt$pivot[seq_len(qr_Lt$rank)], , drop = FALSE]
        }
    }
    m <- nrow(L)
    df_cap <- max(1, inf$n_obs - inf$p)
    beta <- inf$beta
    Phi <- inf$Phi
    Phi_A <- inf$Phi_A
    W <- inf$W
    P_list <- inf$P_list
    q <- length(P_list)

    Lb <- as.numeric(L %*% beta)
    if (identical(df_method, "kr")) {
        C_naive <- 0.5 * ((L %*% Phi %*% t(L)) + t(L %*% Phi %*% t(L)))
        C_adj <- 0.5 * ((L %*% Phi_A %*% t(L)) + t(L %*% Phi_A %*% t(L)))
        C_naive_inv <- tryCatch(solve(C_naive), error = function(e) NULL)
        C_adj_inv <- tryCatch(solve(C_adj), error = function(e) NULL)
        if (is.null(C_naive_inv) || is.null(C_adj_inv)) {
            return(list(est = NA_real_, se = NA_real_, t = NA_real_, f = NA_real_, df1 = m, df2 = NA_real_, p = NA_real_, ciLower = NA_real_, ciUpper = NA_real_))
        }
        Theta <- crossprod(L, C_naive_inv %*% L)
        M_list <- lapply(seq_len(q), function(j) Theta %*% Phi %*% P_list[[j]] %*% Phi)
        A1 <- 0; A2 <- 0
        tr_M <- vapply(M_list, function(Mj) sum(diag(Mj)), numeric(1))
        for (j in seq_len(q)) {
            for (k in seq_len(q)) {
                A1 <- A1 + W[j, k] * tr_M[j] * tr_M[k]
                A2 <- A2 + W[j, k] * sum(M_list[[j]] * t(M_list[[k]]))
            }
        }

        if (m == 1L) {
            v_adj <- as.numeric(C_adj[1L, 1L])
            se <- sqrt(max(0, v_adj))
            est <- Lb[1L]
            ddf <- if (is.finite(A2) && A2 > 1e-14) min(max(2 / A2, 1), df_cap) else df_cap
            t_val <- if (se > 0) est / se else NA_real_
            f_val <- if (is.finite(t_val)) t_val^2 else NA_real_
            p_val <- if (is.finite(t_val)) 2 * stats::pt(-abs(t_val), df = ddf) else NA_real_
            t_crit <- stats::qt(0.975, df = ddf)
            return(list(
                est = est, se = se, t = t_val, f = f_val, df1 = 1L, df2 = ddf, p = p_val,
                ciLower = est - t_crit * se, ciUpper = est + t_crit * se
            ))
        }

        # Multi-df Kenward-Roger (1997) scaled F-test
        F_raw <- as.numeric(crossprod(Lb, C_adj_inv %*% Lb)) / m
        kr_ok <- is.finite(A1) && is.finite(A2) && A2 > 1e-12 && (1 - A2 / m) > 1e-6
        if (kr_ok) {
            B <- (A1 + 6 * A2) / (2 * m)
            g <- ((m + 1) * A1 - (m + 4) * A2) / ((m + 2) * A2)
            denom_c <- 3 * m + 2 * (1 - g)
            if (is.finite(denom_c) && abs(denom_c) > 1e-10) {
                c1 <- g / denom_c
                c2 <- (m - g) / denom_c
                c3 <- (m + 2 - g) / denom_c
                if ((1 - c2 * B) > 1e-6 && (1 - c3 * B) > 1e-6) {
                    E_star <- 1 / (1 - A2 / m)
                    V_star <- (2 / m) * (1 + c1 * B) / (((1 - c2 * B)^2) * (1 - c3 * B))
                    rho <- V_star / (2 * E_star^2)
                    if (is.finite(rho) && (m * rho - 1) > 1e-8) {
                        ddf <- 4 + (m + 2) / (m * rho - 1)
                        if (is.finite(ddf) && ddf > 2) {
                            lam <- ddf / (E_star * (ddf - 2))
                            ddf <- min(max(ddf, 1), df_cap)
                            F_star <- lam * F_raw
                            p_val <- stats::pf(F_star, m, ddf, lower.tail = FALSE)
                            return(list(est = NA_real_, se = NA_real_, t = NA_real_, f = F_star, df1 = as.integer(m), df2 = ddf, p = p_val, ciLower = NA_real_, ciUpper = NA_real_))
                        }
                    }
                }
            }
        }
        # Clean fallback to Satterthwaite df with scale 1 on extreme edge cases
        ddf_fb <- .mmrmSattMultiDf(L, Phi, P_list, W, df_cap)
        p_fb <- stats::pf(F_raw, m, ddf_fb, lower.tail = FALSE)
        return(list(est = NA_real_, se = NA_real_, t = NA_real_, f = F_raw, df1 = as.integer(m), df2 = ddf_fb, p = p_fb, ciLower = NA_real_, ciUpper = NA_real_))
    }

    # Satterthwaite (Fai & Cornelius, 1996)
    if (m == 1L) {
        c_vec <- as.numeric(L[1L, ])
        v_c <- as.numeric(crossprod(c_vec, Phi %*% c_vec))
        se <- sqrt(max(0, v_c))
        est <- Lb[1L]
        ddf <- .mmrmSatt1Df(c_vec, Phi, P_list, W, df_cap)
        if (!is.finite(ddf)) ddf <- df_cap
        t_val <- if (se > 0) est / se else NA_real_
        f_val <- if (is.finite(t_val)) t_val^2 else NA_real_
        p_val <- if (is.finite(t_val)) 2 * stats::pt(-abs(t_val), df = ddf) else NA_real_
        t_crit <- stats::qt(0.975, df = ddf)
        return(list(
            est = est, se = se, t = t_val, f = f_val, df1 = 1L, df2 = ddf, p = p_val,
            ciLower = est - t_crit * se, ciUpper = est + t_crit * se
        ))
    }

    C_naive <- 0.5 * ((L %*% Phi %*% t(L)) + t(L %*% Phi %*% t(L)))
    C_inv <- tryCatch(solve(C_naive), error = function(e) NULL)
    if (is.null(C_inv)) {
        return(list(est = NA_real_, se = NA_real_, t = NA_real_, f = NA_real_, df1 = m, df2 = NA_real_, p = NA_real_, ciLower = NA_real_, ciUpper = NA_real_))
    }
    F_val <- as.numeric(crossprod(Lb, C_inv %*% Lb)) / m
    ddf <- .mmrmSattMultiDf(L, Phi, P_list, W, df_cap)
    p_val <- stats::pf(F_val, m, ddf, lower.tail = FALSE)
    list(est = NA_real_, se = NA_real_, t = NA_real_, f = F_val, df1 = as.integer(m), df2 = ddf, p = p_val, ciLower = NA_real_, ciUpper = NA_real_)
}

.mmrmBuildDesign <- function(df_long, visit_col, between = character(0), covs = character(0), cov_by_time = TRUE) {
    df_d <- df_long
    if (is.null(between)) between <- character(0)
    if (is.null(covs)) covs <- character(0)

    contr_list <- list()
    df_d[[visit_col]] <- as.factor(df_d[[visit_col]])
    contr_list[[visit_col]] <- stats::contr.sum(nlevels(df_d[[visit_col]]))
    stats::contrasts(df_d[[visit_col]]) <- contr_list[[visit_col]]

    between_levels <- list()
    for (bf in between) {
        df_d[[bf]] <- droplevels(as.factor(df_d[[bf]]))
        between_levels[[bf]] <- levels(df_d[[bf]])
        cm <- stats::contr.sum(nlevels(df_d[[bf]]))
        contr_list[[bf]] <- cm
        stats::contrasts(df_d[[bf]]) <- cm
    }

    cov_means <- numeric(0)
    for (cv in covs) {
        vals <- as.numeric(df_d[[cv]])
        mu <- mean(vals, na.rm = TRUE)
        cov_means[cv] <- mu
        df_d[[cv]] <- vals - mu
    }

    v_term <- paste0("`", visit_col, "`")
    if (length(between) > 0L) {
        b_expr <- paste(paste0("`", between, "`"), collapse = " * ")
        rhs_parts <- paste0("(", b_expr, ") * ", v_term)
    } else {
        rhs_parts <- v_term
    }
    if (length(covs) > 0L) {
        for (cv in covs) {
            c_term <- paste0("`", cv, "`")
            rhs_parts <- c(rhs_parts, if (isTRUE(cov_by_time)) paste0(c_term, " * ", v_term) else c_term)
        }
    }

    fml <- stats::as.formula(paste("~", paste(rhs_parts, collapse = " + ")))
    tt <- stats::terms(fml, data = df_d)
    term_labels <- attr(tt, "term.labels")
    X_raw <- stats::model.matrix(tt, data = df_d, contrasts.arg = contr_list)
    assign_raw <- attr(X_raw, "assign")
    colnames(X_raw) <- gsub("^`|`$", "", colnames(X_raw))

    # Pivoted QR check for collinearity / empty cells
    qr_x <- qr(X_raw, tol = 1e-7)
    dropped_cols <- character(0)
    if (qr_x$rank < ncol(X_raw)) {
        keep_idx <- sort(qr_x$pivot[seq_len(qr_x$rank)])
        drop_idx <- setdiff(seq_len(ncol(X_raw)), keep_idx)
        dropped_cols <- colnames(X_raw)[drop_idx]
        X_kept <- X_raw[, keep_idx, drop = FALSE]
        assign_kept <- assign_raw[keep_idx]
    } else {
        keep_idx <- seq_len(ncol(X_raw))
        X_kept <- X_raw
        assign_kept <- assign_raw
    }

    list(
        X = X_kept,
        keep_idx = keep_idx,
        kept_cols = colnames(X_kept),
        dropped_cols = dropped_cols,
        assign = assign_kept,
        terms = stats::delete.response(tt),
        term_labels = term_labels,
        contrasts = contr_list,
        between_levels = between_levels,
        cov_means = cov_means,
        visit_col = visit_col
    )
}

.mmrmFormatTermLabel <- function(raw_label, visit_col, visit_display, term_cols = NULL, translate_fn = NULL) {
    tr <- function(txt) if (is.function(translate_fn)) translate_fn(txt) else txt
    lbl <- gsub("`", "", as.character(raw_label))
    if (identical(lbl, "(Intercept)")) {
        return(tr("(Intercept)"))
    }
    parts <- unlist(strsplit(lbl, ":", fixed = TRUE))
    parts <- vapply(parts, function(pt) {
        if (identical(pt, visit_col)) {
            visit_display
        } else if (startsWith(pt, visit_col)) {
            paste0(visit_display, substr(pt, nchar(visit_col) + 1L, nchar(pt)))
        } else {
            pt
        }
    }, character(1))
    paste(parts, collapse = " \u00d7 ")
}

.mmrmTypeIIITests <- function(fit, inf, design, df_method, visit_display, translate_fn = NULL) {
    rows <- list()
    p <- fit$p
    for (ti in seq_along(design$term_labels)) {
        col_idx <- which(design$assign == ti)
        if (length(col_idx) == 0L) next
        L <- matrix(0, nrow = length(col_idx), ncol = p)
        for (ri in seq_along(col_idx)) {
            L[ri, col_idx[ri]] <- 1
        }
        tst <- .mmrmTestContrast(L, inf, df_method = df_method)
        rows[[length(rows) + 1L]] <- list(
            term = .mmrmFormatTermLabel(design$term_labels[ti], design$visit_col, visit_display, translate_fn = translate_fn),
            f = tst$f,
            df1 = tst$df1,
            df2 = tst$df2,
            p = tst$p
        )
    }
    rows
}

.mmrmComputeEmmAndContrasts <- function(fit, inf, design, df_long, visit_levels, between, df_method, p_adjust = "holm", translate_fn = NULL) {
    tr <- function(txt) if (is.function(translate_fn)) translate_fn(txt) else txt
    if (is.null(between)) between <- character(0)
    visit_col <- design$visit_col

    grid_args <- list()
    grid_args[[visit_col]] <- factor(visit_levels, levels = visit_levels)
    for (bf in between) {
        lvls_b <- design$between_levels[[bf]]
        grid_args[[bf]] <- factor(lvls_b, levels = lvls_b)
    }
    ref_grid <- do.call(expand.grid, c(grid_args, list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)))
    for (cv in names(design$cov_means)) {
        ref_grid[[cv]] <- 0 # evaluated at sample mean of centered covariate
    }
    # Apply saved contrasts to factor columns
    stats::contrasts(ref_grid[[visit_col]]) <- design$contrasts[[visit_col]]
    for (bf in between) {
        stats::contrasts(ref_grid[[bf]]) <- design$contrasts[[bf]]
    }

    mm_grid_full <- stats::model.matrix(design$terms, data = ref_grid, contrasts.arg = design$contrasts)
    colnames(mm_grid_full) <- gsub("^`|`$", "", colnames(mm_grid_full))
    mm_grid <- mm_grid_full[, design$kept_cols, drop = FALSE]

    has_between <- length(between) > 0L
    primary_b <- if (has_between) between[1L] else NULL
    groups <- if (has_between) design$between_levels[[primary_b]] else "Total"

    emm_rows <- list()
    emm_L_map <- list()
    for (g in groups) {
        for (v in visit_levels) {
            if (has_between) {
                idx_g <- which(as.character(ref_grid[[primary_b]]) == g & as.character(ref_grid[[visit_col]]) == v)
                n_obs_cell <- sum(as.character(df_long[[primary_b]]) == g & as.character(df_long[[visit_col]]) == v)
            } else {
                idx_g <- which(as.character(ref_grid[[visit_col]]) == v)
                n_obs_cell <- sum(as.character(df_long[[visit_col]]) == v)
            }
            c_vec <- colMeans(mm_grid[idx_g, , drop = FALSE])
            tst <- .mmrmTestContrast(c_vec, inf, df_method = df_method)
            key <- paste(g, v, sep = "\r")
            emm_L_map[[key]] <- c_vec
            emm_rows[[length(emm_rows) + 1L]] <- list(
                group = if (has_between) as.character(g) else tr("Total"),
                time = as.character(v),
                n = as.integer(n_obs_cell),
                mean = tst$est,
                se = tst$se,
                df = tst$df2,
                ciLower = tst$ciLower,
                ciUpper = tst$ciUpper
            )
        }
    }

    # Pairwise comparisons
    cnt_rows <- list()
    if (has_between && length(groups) >= 2L) {
        for (v in visit_levels) {
            for (i in seq_len(length(groups) - 1L)) {
                for (j in (i + 1L):length(groups)) {
                    g1 <- groups[i]
                    g2 <- groups[j]
                    c1 <- emm_L_map[[paste(g1, v, sep = "\r")]]
                    c2 <- emm_L_map[[paste(g2, v, sep = "\r")]]
                    tst <- .mmrmTestContrast(c1 - c2, inf, df_method = df_method)
                    cnt_rows[[length(cnt_rows) + 1L]] <- list(
                        time = as.character(v),
                        contrast = paste(g1, "\u2013", g2),
                        est = tst$est,
                        se = tst$se,
                        df = tst$df2,
                        t = tst$t,
                        p = tst$p,
                        pAdj = NA_real_,
                        ciLower = tst$ciLower,
                        ciUpper = tst$ciUpper
                    )
                }
            }
        }
    } else if (!has_between && length(visit_levels) >= 2L) {
        K <- length(visit_levels)
        if (K <= 6L) {
            for (i in seq_len(K - 1L)) {
                for (j in (i + 1L):K) {
                    v1 <- visit_levels[i]
                    v2 <- visit_levels[j]
                    c1 <- emm_L_map[[paste("Total", v1, sep = "\r")]]
                    c2 <- emm_L_map[[paste("Total", v2, sep = "\r")]]
                    tst <- .mmrmTestContrast(c2 - c1, inf, df_method = df_method)
                    cnt_rows[[length(cnt_rows) + 1L]] <- list(
                        time = paste(v2, "\u2013", v1),
                        contrast = paste(v2, "\u2013", v1),
                        est = tst$est,
                        se = tst$se,
                        df = tst$df2,
                        t = tst$t,
                        p = tst$p,
                        pAdj = NA_real_,
                        ciLower = tst$ciLower,
                        ciUpper = tst$ciUpper
                    )
                }
            }
        } else {
            v1 <- visit_levels[1L]
            c1 <- emm_L_map[[paste("Total", v1, sep = "\r")]]
            for (j in 2L:K) {
                v2 <- visit_levels[j]
                c2 <- emm_L_map[[paste("Total", v2, sep = "\r")]]
                tst <- .mmrmTestContrast(c2 - c1, inf, df_method = df_method)
                cnt_rows[[length(cnt_rows) + 1L]] <- list(
                    time = paste(v2, "\u2013", v1),
                    contrast = paste(v2, "\u2013", v1),
                    est = tst$est,
                    se = tst$se,
                    df = tst$df2,
                    t = tst$t,
                    p = tst$p,
                    pAdj = NA_real_,
                    ciLower = tst$ciLower,
                    ciUpper = tst$ciUpper
                )
            }
        }
    }

    if (length(cnt_rows) > 0L) {
        adj_method <- switch(as.character(p_adjust)[1L],
            "none"       = "none",
            "bonferroni" = "bonferroni",
            "bh"         = "BH",
            "holm"
        )
        p_raw <- vapply(cnt_rows, function(r) as.numeric(r$p), numeric(1))
        p_adj <- stats::p.adjust(p_raw, method = adj_method)
        for (ri in seq_along(cnt_rows)) {
            cnt_rows[[ri]]$pAdj <- p_adj[ri]
        }
    }

    list(emm = emm_rows, contrasts = cnt_rows)
}

.renderMmrmPlot <- function(image, ggtheme = NULL, theme = NULL, options = NULL) {
    state <- image$state
    if (is.null(state) || is.null(state$summary) || nrow(state$summary) == 0L) {
        return(FALSE)
    }

    tr <- function(txt, n = 1) {
        if (!is.null(options) && is.function(options$translate)) {
            return(options$translate(txt, n))
        }
        txt
    }

    sum_df <- as.data.frame(state$summary)
    visit_levels <- state$visit_levels
    has_between <- isTRUE(state$has_between)
    between_name <- if (!is.null(state$betweenName)) state$betweenName else ""
    visit_name <- if (!is.null(state$visitName)) state$visitName else "Time"
    plot_error <- if (!is.null(options) && !is.null(options$plotError)) options$plotError else "ci"
    cov_label <- if (!is.null(state$covLabel)) state$covLabel else ""
    df_label <- if (!is.null(state$dfLabel)) state$dfLabel else ""

    sum_df$time <- factor(sum_df$time, levels = visit_levels)
    sum_df$group <- factor(sum_df$group, levels = unique(sum_df$group))
    n_grp <- nlevels(sum_df$group)

    pal_theme <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
    pal_cols <- jmvcore::colorPalette(n = max(1L, n_grp), pal = pal_theme, type = "fill")[seq_len(n_grp)]

    ggtheme_obj <- if (is.null(ggtheme)) {
        ggplot2::theme_bw(base_size = 12)
    } else if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
        ggtheme[[1L]]
    } else {
        ggtheme
    }

    sub_parts <- character(0)
    if (nzchar(cov_label)) sub_parts <- c(sub_parts, cov_label)
    if (nzchar(df_label)) sub_parts <- c(sub_parts, jmvcore::format(tr("DF: {df}"), df = df_label))
    sub_str <- if (length(sub_parts) > 0L) paste(sub_parts, collapse = " | ") else NULL

    pd <- ggplot2::position_dodge(width = if (n_grp > 1L) 0.15 else 0)
    p <- ggplot2::ggplot(sum_df, ggplot2::aes(x = time, y = mean, group = group, color = group))

    if (identical(plot_error, "ci")) {
        p <- p + ggplot2::geom_errorbar(
            ggplot2::aes(ymin = ci_lower, ymax = ci_upper),
            width = 0.15, alpha = 0.85, position = pd
        )
    } else if (identical(plot_error, "se")) {
        p <- p + ggplot2::geom_errorbar(
            ggplot2::aes(ymin = mean - se, ymax = mean + se),
            width = 0.15, alpha = 0.85, position = pd
        )
    }

    p <- p +
        ggplot2::geom_line(linewidth = 1.1, position = pd) +
        ggplot2::geom_point(size = 3, position = pd) +
        ggplot2::scale_color_manual(values = pal_cols) +
        ggplot2::labs(
            title = tr("MMRM Trajectory Profile (LS-Means)"),
            subtitle = sub_str,
            x = visit_name,
            y = tr("Estimated Marginal Mean"),
            color = if (has_between) between_name else NULL
        ) +
        ggtheme_obj +
        ggplot2::theme(
            panel.grid.minor = ggplot2::element_blank(),
            legend.position = if (has_between) "top" else "none",
            plot.title = ggplot2::element_text(hjust = 0.5),
            plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 9.5)
        )

    print(p)
    TRUE
}


.mmrmCompareCovStructures <- function(blocks,
                                      X_all,
                                      y_all,
                                      K,
                                      D_mat = NULL,
                                      selected_struct = "un",
                                      selected_fit = NULL,
                                      translate_fn = NULL,
                                      checkpoint_fn = NULL) {
    tr <- function(txt) if (is.function(translate_fn)) translate_fn(txt) else txt
    structs <- .mmrmAllCovStructs()
    rows <- list()

    for (cs in structs) {
        if (is.function(checkpoint_fn)) checkpoint_fn()
        fit_cs <- if (identical(cs, selected_struct) && !is.null(selected_fit) && isTRUE(selected_fit$ok)) {
            selected_fit
        } else {
            tryCatch(
                .mmrmFitReml(blocks, X_all, y_all, K, cov_struct = cs, D_mat = D_mat),
                error = function(e) list(ok = FALSE, error = conditionMessage(e))
            )
        }
        lbl <- .mmrmCovStructLabel(cs, translate_fn = translate_fn)
        if (isTRUE(fit_cs$ok)) {
            rows[[length(rows) + 1L]] <- list(
                code = cs,
                structure = lbl,
                q = as.integer(fit_cs$q),
                logLik = as.numeric(fit_cs$logLik),
                aic = as.numeric(fit_cs$aic),
                deltaAic = NA_real_,
                bic = as.numeric(fit_cs$bic),
                deltaBic = NA_real_,
                converged = isTRUE(fit_cs$converged),
                ok = TRUE
            )
        } else {
            rows[[length(rows) + 1L]] <- list(
                code = cs,
                structure = lbl,
                q = as.integer(.mmrmCovParamCount(K, cs)),
                logLik = NA_real_,
                aic = NA_real_,
                deltaAic = NA_real_,
                bic = NA_real_,
                deltaBic = NA_real_,
                converged = FALSE,
                ok = FALSE
            )
        }
    }

    aic_vals <- vapply(rows, function(r) if (isTRUE(r$ok) && is.finite(r$aic)) r$aic else Inf, numeric(1))
    bic_vals <- vapply(rows, function(r) if (isTRUE(r$ok) && is.finite(r$bic)) r$bic else Inf, numeric(1))
    min_aic <- min(aic_vals)
    min_bic <- min(bic_vals)

    for (i in seq_along(rows)) {
        r <- rows[[i]]
        if (!isTRUE(r$ok)) {
            r$conv <- tr("Failed")
        } else {
            if (is.finite(min_aic)) r$deltaAic <- r$aic - min_aic
            if (is.finite(min_bic)) r$deltaBic <- r$bic - min_bic
            best_a <- is.finite(min_aic) && (abs(r$deltaAic) < 1e-6)
            best_b <- is.finite(min_bic) && (abs(r$deltaBic) < 1e-6)
            base_st <- if (isTRUE(r$converged)) tr("Converged") else tr("Not converged")
            tag <- if (best_a && best_b) {
                tr("Best AIC & BIC")
            } else if (best_a) {
                tr("Best AIC")
            } else if (best_b) {
                tr("Best BIC")
            } else {
                ""
            }
            r$conv <- if (nzchar(tag)) paste0(base_st, " (", tag, ")") else base_st
        }
        rows[[i]] <- r
    }
    rows
}
