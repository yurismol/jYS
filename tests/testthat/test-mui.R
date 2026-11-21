test_that("mUI works", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mui\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mUI_fn <- mUI

    set.seed(42)
    ref_val <- sample(c("A", "B"), 100, replace = TRUE)
    test_val <- rnorm(100) + ifelse(ref_val == "B", 2, 0)
    
    df <- data.frame(
        ref = as.factor(ref_val),
        test = test_val
    )
    
    # Test mUI (Uncertain Interval)
    res <- mUI_fn(
        data = df,
        test = "test",
        ref = "ref",
        refval = "B",
        UImethod = "TGR",
        isMCI = TRUE,
        isProp = TRUE
    )
    
    expect_s3_class(res, "mUIResults")
    expect_s3_class(res$stat$uistat, "Table")
    expect_s3_class(res$stat$mcistat, "Table")
    expect_s3_class(res$stat$intstat, "Table")
    expect_equal(res$stat$intstat$rowCount, 3)
})

test_that("mUI handles NaN in normality test without error or false asterisk symbol (Item 8)", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mui\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mUI_fn <- mUI

    # Constant values in reference group "A" so shapiro.test errors out and produces NaN
    df_const <- data.frame(
        ref = factor(c(rep("A", 20), rep("B", 20)), levels = c("A", "B")),
        test = c(rep(5.0, 20), rnorm(20, mean = 10, sd = 1))
    )

    res_const <- mUI_fn(
        data = df_const,
        test = "test",
        ref = "ref",
        refval = "B",
        UImethod = "TGR",
        isMCI = TRUE,
        isProp = TRUE
    )

    expect_s3_class(res_const, "mUIResults")
    int_tbl <- res_const$stat$intstat
    expect_s3_class(int_tbl, "Table")
    int_df <- int_tbl$asDF
    expect_equal(nrow(int_df), 3)
    # The second row (group A with constant values) should have NaN for norm
    expect_true(is.nan(int_df$norm[2]))
})

test_that("mUI column titling respects UImethod and youden", {
    r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mui\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)
    mUI_fn <- mUI

    set.seed(42)
    ref_val <- sample(c("A", "B"), 60, replace = TRUE)
    test_val <- rnorm(60) + ifelse(ref_val == "B", 2, 0)
    df <- data.frame(ref = as.factor(ref_val), test = test_val)

    # 1. UImethod = "noUI" with youden = TRUE -> title is "Threshold on Youden"
    res_youden <- mUI_fn(
        data = df,
        test = "test",
        ref = "ref",
        refval = "B",
        UImethod = "noUI",
        youden = TRUE
    )
    expect_equal(res_youden$stat$uistat$getColumn("int")$title, "Threshold on Youden")

    # 2. UImethod = "TGR" with youden = TRUE -> title must remain "Intersection"
    res_tgr <- mUI_fn(
        data = df,
        test = "test",
        ref = "ref",
        refval = "B",
        UImethod = "TGR",
        youden = TRUE
    )
    expect_equal(res_tgr$stat$uistat$getColumn("int")$title, "Intersection")

    # 3. UImethod = "noUI" with youden = FALSE -> title must be "Intersection"
    res_noyouden <- mUI_fn(
        data = df,
        test = "test",
        ref = "ref",
        refval = "B",
        UImethod = "noUI",
        youden = FALSE
    )
    expect_equal(res_noyouden$stat$uistat$getColumn("int")$title, "Intersection")
})

test_that("mUI Step 4: plotTGR, plotROC, and plotMD render cleanly under dark theme with palette colors", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    r_files <- list.files(c("R", "../../R", "../R", "jYS/R"), pattern = "^mui\\.[hb]\\.R$", full.names = TRUE)
    for (rf in sort(r_files)) source(rf)

    set.seed(42)
    ref_val <- sample(c("A", "B"), 80, replace = TRUE)
    test_val <- rnorm(80) + ifelse(ref_val == "B", 1.8, 0)
    df_ui <- data.frame(ref = factor(ref_val, levels = c("A", "B")), test = test_val)

    dark_theme <- list(color = c("#FFFFFF", "#79A6EA"), fill = c("#1E1E1E", "#A6C4F1"), palette = "spss", bw = FALSE)
    gg_def <- suppressWarnings(jmvcore:::getGGTheme("default", 1, "spss"))

    an <- mUIClass$new(
        options = mUIOptions$new(
            test = "test", ref = "ref", refval = "B",
            UImethod = "TGR", isTGR = TRUE, isROC = TRUE, isMD = TRUE, polygon = TRUE
        ),
        data = df_ui
    )
    an$run()
    priv <- an$.__enclos_env__$private

    for (spec in list(
        list(fn = ".plotTGR", img = an$results$plotsTGR$get(key = "test")),
        list(fn = ".plotROC", img = an$results$plotsROC$get(key = "test")),
        list(fn = ".plotMD", img = an$results$plotsMD$get(key = "test"))
    )) {
        tmp_png <- tempfile(fileext = ".png")
        grDevices::png(tmp_png, width = 500, height = 500)
        ok <- tryCatch(
            priv[[spec$fn]](spec$img, gg_def, dark_theme),
            finally = {
                if (grDevices::dev.cur() > 1L) grDevices::dev.off()
                unlink(tmp_png)
            }
        )
        expect_true(isTRUE(ok), info = spec$fn)
    }
})
