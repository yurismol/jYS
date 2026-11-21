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
