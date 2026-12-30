test_that("mDCA works", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mdca\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mDCA_fn <- mDCA

    set.seed(42)
    n <- 120
    x <- rnorm(n)
    pr <- 1 / (1 + exp(-x))
    y <- factor(ifelse(pr > runif(n), "1", "0"), levels = c("0", "1"))
    
    df <- data.frame(
        outcome = y,
        prob = pr,
        score = x
    )
    
    # 1. Basic DCA with probability and score predictors
    res <- mDCA_fn(
        data = df,
        dep = "outcome",
        targetLevel = "1",
        probs = "prob",
        scores = "score",
        threshMin = 0.05,
        threshMax = 0.50,
        threshStep = 0.05,
        showDcaTable = TRUE,
        showWindowTable = TRUE,
        showCalTable = TRUE
    )
    
    expect_s3_class(res, "mDCAResults")
    expect_s3_class(res$dcaTable, "Table")
    expect_s3_class(res$windowTable, "Table")
    expect_s3_class(res$calTable, "Table")
    expect_true(res$dcaTable$rowCount > 0)
    expect_true(res$windowTable$rowCount > 0)
    expect_true(res$calTable$rowCount > 0)
    
    # 2. DCA with recalibration and non-zero harm
    res_harm <- mDCA_fn(
        data = df,
        dep = "outcome",
        targetLevel = "1",
        probs = "prob",
        scores = character(0),
        harm = 0.02,
        recalibrate = TRUE,
        showDcaTable = TRUE,
        showCalTable = TRUE
    )
    
    expect_s3_class(res_harm, "mDCAResults")
    expect_s3_class(res_harm$dcaTable, "Table")
    expect_s3_class(res_harm$calTable, "Table")
})


test_that("mDCA Direction 4.3: palBrewer defaults to 'none' and plots honor dark theme and overrides cleanly", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mdca\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    expect_identical(mDCAOptions$new()$palBrewer, "none")

    set.seed(42)
    n <- 80
    x <- rnorm(n)
    pr <- 1 / (1 + exp(-x))
    df_dca <- data.frame(
        outcome = factor(ifelse(pr > runif(n), "1", "0"), levels = c("0", "1")),
        prob = pr,
        score = x
    )

    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    bad_pat <- "Scale for|already present|Replacing|deprecated|legend\\.position"

    for (pal in c("none", "Set1")) {
        an <- mDCAClass$new(
            options = mDCAOptions$new(
                dep = "outcome", targetLevel = "1", probs = "prob", scores = "score",
                showDcaPlot = TRUE, showAvoidedPlot = TRUE, showCalPlot = TRUE, palBrewer = pal
            ),
            data = df_dca
        )
        an$run()
        priv <- an$.__enclos_env__$private
        for (nm in c("dcaPlot", "avoidedPlot", "calPlot")) {
            rname <- paste0(".", nm)
            tmp_pdf <- tempfile(fileext = ".pdf")
            grDevices::pdf(tmp_pdf, width = 6, height = 4)
            msgs <- character()
            ok <- tryCatch(
                withCallingHandlers(
                    priv[[rname]](an$results[[nm]], gg_def, dark_theme),
                    warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") },
                    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
                ),
                finally = {
                    if (grDevices::dev.cur() > 1L) grDevices::dev.off()
                    unlink(tmp_pdf)
                }
            )
            expect_true(isTRUE(ok))
            expect_false(any(grepl(bad_pat, msgs, ignore.case = TRUE)), info = paste(pal, nm, paste(msgs, collapse = " | ")))
        }
    }
})

test_that("mDCA Step 4: Treat All and calibration reference line derive from theme foreground instead of #7F8C8D", {
    r_dca <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mdca\\.b\\.R$", full.names = TRUE)
    txt <- paste(readLines(r_dca[1], warn = FALSE), collapse = "\n")
    expect_false(grepl("#7F8C8D", txt, fixed = TRUE))
})

test_that("mDCA computes Continuous Net Benefit and Clinical Impact Curve", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mdca\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mDCA_fn <- if (exists("mDCA", mode = "function")) mDCA else jYS::mDCA

    # 1. Verify YAML and reference declarations
    a_path <- list.files(c("jamovi", "../../jamovi", "../jamovi", "jYS/jamovi"), pattern = "^mdca\\.a\\.yaml$", full.names = TRUE)[1]
    u_path <- list.files(c("jamovi", "../../jamovi", "../jamovi", "jYS/jamovi"), pattern = "^mdca\\.u\\.yaml$", full.names = TRUE)[1]
    r_path <- list.files(c("jamovi", "../../jamovi", "../jamovi", "jYS/jamovi"), pattern = "^mdca\\.r\\.yaml$", full.names = TRUE)[1]
    refs_path <- list.files(c("jamovi", "../../jamovi", "../jamovi", "jYS/jamovi"), pattern = "^00refs\\.yaml$", full.names = TRUE)[1]

    ay <- yaml::yaml.load_file(a_path)
    uy <- yaml::yaml.load_file(u_path)
    ry <- yaml::yaml.load_file(r_path)
    refs_y <- yaml::yaml.load_file(refs_path)

    opt_names <- vapply(ay$options, `[[`, "", "name")
    expect_true("showImpactPlot" %in% opt_names)
    expect_identical(ay$options[[which(opt_names == "showImpactPlot")]]$default, FALSE)

    ry_items <- setNames(ry$items, vapply(ry$items, `[[`, "", "name"))
    dca_cols <- vapply(ry_items$dcaTable$columns, `[[`, "", "name")
    expect_true("cnb" %in% dca_cols)

    expect_true("impactPlot" %in% names(ry_items))
    imp <- ry_items$impactPlot
    expect_identical(imp$visible, "(showImpactPlot)")
    expect_identical(imp$renderFun, ".impactPlot")
    expect_identical(imp$requiresData, FALSE)
    expect_true("kerr2016" %in% unlist(imp$refs))
    expect_true(all(c("dep", "targetLevel", "probs", "scores", "threshMin", "threshMax", "threshStep", "recalibrate", "palBrewer") %in% unlist(imp$clearWith)))

    u_txt <- paste(readLines(u_path, warn = FALSE), collapse = "\n")
    expect_match(u_txt, "name:\\s*showImpactPlot")
    expect_true("kerr2016" %in% names(refs_y$refs))

    # 2. Verify Continuous Net Benefit mathematical accuracy
    set.seed(101)
    n <- 150
    x <- rnorm(n)
    pr <- 1 / (1 + exp(-0.9 * x))
    y_bin <- ifelse(pr > runif(n), 1L, 0L)
    df_dca <- data.frame(
        outcome = factor(y_bin, levels = c(0, 1), labels = c("0", "1")),
        prob = pr,
        score = x
    )

    t_lo <- 0.05
    t_hi <- 0.50
    res0 <- mDCA_fn(
        data = df_dca,
        dep = "outcome",
        targetLevel = "1",
        probs = "prob",
        scores = character(0),
        threshMin = t_lo,
        threshMax = t_hi,
        threshStep = 0.01,
        harm = 0,
        showDcaTable = TRUE
    )
    dca_df <- res0$dcaTable$asDF
    expect_true("cnb" %in% names(dca_df))
    expect_true("cnb_def" %in% names(res0$dcaTable$notes))

    # Treat None CNB is 0
    cnb_none <- dca_df$cnb[dca_df$model == "Treat None"]
    expect_equal(cnb_none, 0, tolerance = 1e-12)

    # Treat All CNB matches trapezoidal and analytical integral
    st0 <- res0$dcaPlot$state
    th <- st0$thresholds
    trapz <- function(xv, yv) sum(diff(xv) * (yv[-length(yv)] + yv[-1L]) / 2)
    cnb_all <- dca_df$cnb[dca_df$model == "Treat All"]
    expect_equal(cnb_all, trapz(th, st0$nb_treat_all), tolerance = 1e-10)
    prev <- mean(y_bin)
    cnb_all_exact <- prev * (t_hi - t_lo) + (1 - prev) * ((t_hi - t_lo) + log((1 - t_hi) / (1 - t_lo)))
    expect_equal(cnb_all, cnb_all_exact, tolerance = 1e-3)

    # Model CNB matches trapezoidal rule
    cnb_prob <- dca_df$cnb[dca_df$model == "prob"]
    expect_equal(cnb_prob, trapz(th, st0$models[["prob"]]$nb), tolerance = 1e-10)

    # Harm linearity: CNB(harm = h) = CNB(harm = 0) - h * (t_hi - t_lo)
    harm_val <- 0.02
    res_h <- mDCA_fn(
        data = df_dca,
        dep = "outcome",
        targetLevel = "1",
        probs = "prob",
        scores = character(0),
        threshMin = t_lo,
        threshMax = t_hi,
        threshStep = 0.01,
        harm = harm_val,
        showDcaTable = TRUE
    )
    dca_h_df <- res_h$dcaTable$asDF
    expect_equal(dca_h_df$cnb[dca_h_df$model == "Treat All"], cnb_all - harm_val * (t_hi - t_lo), tolerance = 1e-10)
    expect_equal(dca_h_df$cnb[dca_h_df$model == "prob"], cnb_prob - harm_val * (t_hi - t_lo), tolerance = 1e-10)

    # 3. Verify Clinical Impact Curve counts and rendering (single-model and multi-model faceted)
    m_prob <- st0$models[["prob"]]
    expect_true(!is.null(m_prob$high_risk) && !is.null(m_prob$high_risk_event))
    expect_true(all(m_prob$high_risk_event >= 0 & m_prob$high_risk_event <= m_prob$high_risk & m_prob$high_risk <= 1000))
    expect_true(all(diff(m_prob$high_risk) <= 1e-12))
    expect_true(all(diff(m_prob$high_risk_event) <= 1e-12))

    expected_hr <- vapply(th, function(pt) sum(pr >= pt) / n * 1000, numeric(1))
    expected_ev <- vapply(th, function(pt) sum(pr >= pt & y_bin == 1L) / n * 1000, numeric(1))
    expect_equal(m_prob$high_risk, expected_hr, tolerance = 1e-10)
    expect_equal(m_prob$high_risk_event, expected_ev, tolerance = 1e-10)

    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))
    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    bad_pat <- "Scale for|already present|Replacing|deprecated|legend\\.position"

    for (sc in list(character(0), "score")) {
        for (pal in c("none", "Set1")) {
            an <- mDCAClass$new(
                options = mDCAOptions$new(
                    dep = "outcome", targetLevel = "1", probs = "prob", scores = sc,
                    threshMin = t_lo, threshMax = t_hi, threshStep = 0.01, palBrewer = pal
                ),
                data = df_dca
            )
            an$run()
            priv <- an$.__enclos_env__$private
            tmp_pdf <- tempfile(fileext = ".pdf")
            grDevices::pdf(tmp_pdf, width = 6, height = 4)
            msgs <- character()
            ok <- tryCatch(
                withCallingHandlers(
                    priv$.impactPlot(an$results$dcaPlot, gg_def, dark_theme),
                    warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") },
                    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
                ),
                finally = {
                    if (grDevices::dev.cur() > 1L) grDevices::dev.off()
                    unlink(tmp_pdf)
                }
            )
            expect_true(isTRUE(ok))
            expect_false(any(grepl(bad_pat, msgs, ignore.case = TRUE)), info = paste(length(sc), pal, paste(msgs, collapse = " | ")))
        }
    }

    # 4. Invalid threshold range rejects cleanly
    expect_error(
        mDCA_fn(
            data = df_dca, dep = "outcome", targetLevel = "1", probs = "prob",
            threshMin = 0.50, threshMax = 0.20
        ),
        "Minimum threshold"
    )
})
