test_that("mPWR works", {
    # Test power calculation for independent samples
    res <- jYS::mPWR(
        calc = "n",
        design = "independent",
        es = 0.5,
        power = 0.8,
        alt = "two.sided",
        alpha = 0.05
    )
    
    expect_s3_class(res, "mPWRResults")
    expect_s3_class(res$powerTable, "Table")
    expect_equal(res$powerTable$rowCount, 1)
    
    # Test power calculation for Welch
    res_welch <- jYS::mPWR(
        calc = "power",
        design = "welch",
        es = 0.5,
        n = 40,
        var_ratio = 1.5,
        n_ratio = 1.2
    )
    
    expect_s3_class(res_welch, "mPWRResults")
    expect_s3_class(res_welch$powerTable, "Table")
})

test_that("mPWR CRT visibility expression evaluates cleanly across designs", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists("mPWR", mode = "function") || !exists("mPWRClass")) {
        r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mpwr\\.[hb]\\.R$", full.names = TRUE)
        for (rf in sort(r_files)) source(rf, encoding = "UTF-8")
    }

    # 1. Non-CRT designs like survival must not crash with FALSE.sample error
    an_surv <- mPWRClass$new(
        options = mPWROptions$new(design = "survival", crt = TRUE),
        data = data.frame()
    )
    an_surv$run()
    expect_false(an_surv$results$powerTable$getColumn("k1")$visible)
    expect_false(an_surv$results$powerTable$getColumn("k2")$visible)

    # 2. one_sample design with CRT enabled
    an_os <- mPWRClass$new(
        options = mPWROptions$new(design = "one_sample", crt = TRUE),
        data = data.frame()
    )
    an_os$run()
    expect_true(an_os$results$powerTable$getColumn("k1")$visible)
    expect_true(an_os$results$powerTable$getColumn("k2")$visible)

    # 3. Legacy one.sample design string compatibility
    an_legacy <- mPWRClass$new(
        options = mPWROptions$new(design = "one.sample", crt = TRUE),
        data = data.frame()
    )
    an_legacy$run()
    expect_true(an_legacy$results$powerTable$getColumn("k1")$visible)
    expect_true(an_legacy$results$powerTable$getColumn("k2")$visible)

    # 4. Calculation execution with one_sample
    mPWR_fn <- if (exists("mPWR", mode = "function")) mPWR else jYS::mPWR
    res_os <- mPWR_fn(
        calc = "power",
        design = "one_sample",
        es = 0.5,
        n = 30
    )
    expect_s3_class(res_os, "mPWRResults")
    expect_s3_class(res_os$powerTable, "Table")
    expect_equal(res_os$powerTable$rowCount, 1)
})

test_that("mPWR equivalence, non-inferiority, and superiority margin validations work", {
    if (!exists(".", envir = .GlobalEnv, mode = "function")) .GlobalEnv$. <- jmvcore::.
    if (!exists("mPWR", mode = "function") || !exists("mPWRClass")) {
        r_files <- list.files(c("R", "../../R", "../R"), pattern = "^mpwr\\.[hb]\\.R$", full.names = TRUE)
        for (rf in sort(r_files)) source(rf, encoding = "UTF-8")
    }
    mPWR_fn <- if (exists("mPWR", mode = "function")) mPWR else jYS::mPWR

    # 1. Margin <= 0 rejects with informative error
    expect_error(
        mPWR_fn(calc = "n", design = "independent", es = 0.1, power = 0.8, alt = "equivalent", margin = 0),
        "strictly greater than 0"
    )

    # 2. Equivalence with calc = 'es' rejects with informative error
    expect_error(
        mPWR_fn(calc = "es", design = "independent", n = 50, power = 0.8, alt = "equivalent", margin = 0.2),
        "not supported for equivalence"
    )

    # 3. Equivalence with es >= margin rejects with informative error
    expect_error(
        mPWR_fn(calc = "n", design = "independent", es = 0.5, power = 0.8, alt = "equivalent", margin = 0.2),
        "strictly less than the hypothesis margin"
    )

    # 4. Valid equivalence calculates successfully
    res_equiv <- mPWR_fn(calc = "n", design = "independent", es = 0.1, power = 0.8, alt = "equivalent", margin = 0.2)
    expect_s3_class(res_equiv, "mPWRResults")
    expect_equal(res_equiv$powerTable$rowCount, 1)

    # 5. Valid non-inferiority calculates successfully
    res_ni <- mPWR_fn(calc = "n", design = "independent", es = 0.2, power = 0.8, alt = "non-inferior", margin = 0.2)
    expect_s3_class(res_ni, "mPWRResults")
    expect_equal(res_ni$powerTable$rowCount, 1)

    # 6. Equivalence on non-supported designs rejects with informative error
    expect_error(
        mPWR_fn(calc = "n", design = "survival", es = 0.7, power = 0.8, alt = "equivalent", margin = 0.5),
        "only supported for t-test and Wilcoxon designs"
    )
    expect_error(
        mPWR_fn(calc = "power", design = "linear", es = 0.15, n = 100, alt = "non-inferior", margin = 0.2),
        "only supported for t-test and Wilcoxon designs"
    )
})

# ==============================================================================
# YAML Declarations, References, Explanations & Methodology Rationale Tests
# ==============================================================================

test_that("mPWR YAML files and 00refs.yaml declare interpretation and methodology items", {
    a_yaml <- yaml::yaml.load_file("../../jamovi/mpwr.a.yaml")
    u_yaml <- yaml::yaml.load_file("../../jamovi/mpwr.u.yaml")
    r_yaml <- yaml::yaml.load_file("../../jamovi/mpwr.r.yaml")
    refs_yaml <- yaml::yaml.load_file("../../jamovi/00refs.yaml")

    opt_names <- vapply(a_yaml$options, function(x) as.character(x$name), character(1))
    expect_true(all(c("show_interpretation", "show_methodology") %in% opt_names))

    res_names <- vapply(r_yaml$items, function(x) x$name, character(1))
    expect_true(all(c("powerTable", "interpretationHtml", "methodologyHtml") %in% res_names))

    interp_res <- Filter(function(x) identical(x$name, "interpretationHtml"), r_yaml$items)[[1]]
    meth_res <- Filter(function(x) identical(x$name, "methodologyHtml"), r_yaml$items)[[1]]
    expect_equal(interp_res$type, "Html")
    expect_equal(meth_res$type, "Html")
    expect_equal(interp_res$visible, "(show_interpretation)")
    expect_equal(meth_res$visible, "(show_methodology)")
    expect_true("show_interpretation" %in% interp_res$clearWith)
    expect_true("show_methodology" %in% meth_res$clearWith)

    u_text <- paste(readLines("../../jamovi/mpwr.u.yaml", warn = FALSE), collapse = "\n")
    expect_true(grepl("Explanations & Methodology", u_text, fixed = TRUE))
    expect_true(grepl("show_interpretation", u_text, fixed = TRUE))
    expect_true(grepl("show_methodology", u_text, fixed = TRUE))

    expected_refs <- c(
        "hodges_1956", "guenther_1981", "fieller_1957",
        "schoenfeld_1983", "demidenko_2007", "donner_2000"
    )
    expect_true(all(expected_refs %in% names(refs_yaml$refs)))
})

test_that("mPWR produces rich interpretations, methodological rationales, and notes across designs", {
    mPWROptionsExt <- R6::R6Class(
        "mPWROptionsExt",
        inherit = mPWROptions,
        public = list(
            initialize = function(..., show_interpretation = TRUE, show_methodology = TRUE) {
                super$initialize(...)
                private$..show_interpretation <- jmvcore::OptionBool$new(
                    "show_interpretation", show_interpretation, default = TRUE
                )
                private$..show_methodology <- jmvcore::OptionBool$new(
                    "show_methodology", show_methodology, default = TRUE
                )
                self$.addOption(private$..show_interpretation)
                self$.addOption(private$..show_methodology)
            }
        ),
        active = list(
            show_interpretation = function() private$..show_interpretation$value,
            show_methodology = function() private$..show_methodology$value
        ),
        private = list(
            ..show_interpretation = NA,
            ..show_methodology = NA
        )
    )

    run_ext <- function(..., show_interpretation = TRUE, show_methodology = TRUE) {
        opts <- mPWROptionsExt$new(
            ...,
            show_interpretation = show_interpretation,
            show_methodology = show_methodology
        )
        analysis <- mPWRClass$new(options = opts, data = data.frame())
        analysis$results$add(jmvcore::Html$new(
            options = opts,
            name = "interpretationHtml",
            title = "Result Interpretation & Option Guide"
        ))
        analysis$results$add(jmvcore::Html$new(
            options = opts,
            name = "methodologyHtml",
            title = "Methodological Rationale & Assumptions"
        ))
        analysis$run()
        priv <- analysis$.__enclos_env__$private
        list(
            analysis = analysis,
            results = analysis$results,
            interp_html = analysis$results$get("interpretationHtml"),
            meth_html = analysis$results$get("methodologyHtml"),
            priv = priv
        )
    }

    # 1. Nonparametric Wilcoxon (independent_np): Pitman ARE 3/pi = 0.955 (+4.7%), HL 0.864, refs
    res_wilcox <- run_ext(calc = "n", design = "independent_np", es = 0.5, power = 0.8)
    expect_true(nzchar(res_wilcox$priv$.last_interpretation_html))
    expect_true(nzchar(res_wilcox$priv$.last_methodology_html))
    expect_true(grepl("0.955", res_wilcox$meth_html$content, fixed = TRUE))
    expect_true(grepl("4.7%", res_wilcox$meth_html$content, fixed = TRUE))
    expect_true(grepl("0.864", res_wilcox$meth_html$content, fixed = TRUE))
    expect_true(grepl("Hodges", res_wilcox$meth_html$content, fixed = TRUE))
    expect_true(all(c("hodges_1956", "guenther_1981") %in% res_wilcox$meth_html$getRefs()))
    expect_true(nzchar(res_wilcox$results$powerTable$notes$wilcoxon_note$note))

    # 2. Paired & Paired nonparametric: matched pairs note and Pitman ARE
    res_paired_np <- run_ext(calc = "power", design = "paired_np", es = 0.5, n = 40)
    expect_true(grepl("0.955", res_paired_np$meth_html$content, fixed = TRUE))
    expect_true(nzchar(res_paired_np$results$powerTable$notes$wilcoxon_note$note))

    res_one_np <- run_ext(calc = "n", design = "one_sample_np", es = 0.5, power = 0.8)
    expect_true(grepl("0.955", res_one_np$meth_html$content, fixed = TRUE))

    # 3. Spearman rank correlation (onecor_np): double-ranking ARE = 0.912 (+9.6%) & fieller_1957
    res_spear <- run_ext(calc = "n", design = "onecor_np", es = 0.3, power = 0.8)
    expect_true(grepl("0.912", res_spear$meth_html$content, fixed = TRUE))
    expect_true(grepl("9.6%", res_spear$meth_html$content, fixed = TRUE))
    expect_true("fieller_1957" %in% res_spear$meth_html$getRefs())

    # 4. All 3 calc modes (n, power, es) + toggling show_interpretation / show_methodology FALSE
    res_power <- run_ext(calc = "power", design = "independent", es = 0.5, n = 64)
    res_es <- run_ext(calc = "es", design = "independent", n = 64, power = 0.8)
    expect_true(nzchar(res_power$interp_html$content))
    expect_true(nzchar(res_es$interp_html$content))

    res_hidden <- run_ext(
        calc = "n", design = "independent", es = 0.5, power = 0.8,
        show_interpretation = FALSE, show_methodology = FALSE
    )
    expect_equal(res_hidden$interp_html$content, "")
    expect_equal(res_hidden$meth_html$content, "")

    # 5. Welch t-test with unequal variance and allocation ratio (4r/(1+r)^2 = 88.9%)
    res_welch <- run_ext(
        calc = "n", design = "welch", es = 0.5, power = 0.8,
        var_ratio = 2, n_ratio = 2
    )
    expect_true(grepl("88.9%", res_welch$meth_html$content, fixed = TRUE))

    # 6. Linear regression: delta R^2 note and f^2 transformation
    res_lin <- run_ext(calc = "n", design = "linear", es = 0.15, power = 0.8, k_pred = 3, k_tested = 1)
    expect_true(grepl("\u0394R\u00B2", res_lin$results$powerTable$notes$es_measure_note$note, fixed = TRUE))
    expect_true(nzchar(res_lin$meth_html$content))

    # 7. ANOVA & Chi-square
    res_anova <- run_ext(calc = "n", design = "anova", es = 0.06, power = 0.8, n_levels = 3)
    res_chisq <- run_ext(calc = "n", design = "chisq", es = 0.3, power = 0.8, df_chisq = 2)
    expect_true(nzchar(res_anova$meth_html$content))
    expect_true(nzchar(res_chisq$meth_html$content))

    # 8. Logistic regression: VIF = 2.00 for R^2_X = 0.5 and demidenko_2007 ref
    res_log <- run_ext(
        calc = "n", design = "logistic", es = 1.8, power = 0.8,
        p0_log = 0.2, r2_predictor = 0.5
    )
    expect_true(grepl("2.00", res_log$meth_html$content, fixed = TRUE))
    expect_true("demidenko_2007" %in% res_log$meth_html$getRefs())

    # 9. Survival: Schoenfeld event count vs total enrollment + HR calc mode + schoenfeld_1983
    res_surv_n <- run_ext(
        calc = "n", design = "survival", es = 0.7, power = 0.8,
        prob_event = 0.5
    )
    expect_true("schoenfeld_1983" %in% res_surv_n$meth_html$getRefs())
    expect_true(nzchar(res_surv_n$interp_html$content))

    res_surv_es <- run_ext(
        calc = "es", design = "survival", n = 200, power = 0.8,
        prob_event = 0.5
    )
    expect_true(nzchar(res_surv_es$interp_html$content))

    # 10. Equivalence (TOST), Non-inferiority, Superiority, and CRT (DE = 1.45, +45%, donner_2000)
    res_tost <- run_ext(
        calc = "n", design = "independent", es = 0.05, power = 0.8,
        alt = "equivalent", margin = 0.4
    )
    expect_true("lakens_2017" %in% res_tost$meth_html$getRefs())

    res_ni <- run_ext(
        calc = "n", design = "independent", es = 0.1, power = 0.8,
        alt = "non-inferior", margin = 0.3
    )
    res_sup <- run_ext(
        calc = "n", design = "independent", es = 0.5, power = 0.8,
        alt = "superior", margin = 0.1
    )
    expect_true(nzchar(res_ni$meth_html$content))
    expect_true(nzchar(res_sup$meth_html$content))

    res_crt <- run_ext(
        calc = "n", design = "independent", es = 0.5, power = 0.8,
        crt = TRUE, cluster_size = 10, icc = 0.05
    )
    expect_true(grepl("1.45", res_crt$meth_html$content, fixed = TRUE))
    expect_true(grepl("+45.0%", res_crt$meth_html$content, fixed = TRUE))
    expect_true("donner_2000" %in% res_crt$meth_html$getRefs())
    expect_true(nzchar(res_crt$results$powerTable$notes$crt_note$note))
})

test_that("mPWR translation strings resolve cleanly via jmvcore Translator in en and ru", {
    en_json <- jsonlite::read_json("../../inst/i18n/en.json")
    ru_json <- jsonlite::read_json("../../inst/i18n/ru.json")

    key_samples <- c(
        "Result Interpretation & Option Guide",
        "Methodological Rationale & Assumptions",
        "Methodological Rationale: Nonparametric Penalty (Wilcoxon / Mann\u2013Whitney)",
        "Methodological Rationale: Nonparametric Penalty (Spearman Rank Correlation)",
        "Cluster / Multilevel Randomized Trial (CRT/MST)"
    )

    for (k in key_samples) {
        expect_true(k %in% names(en_json), info = paste("Missing EN key:", k))
        expect_true(k %in% names(ru_json), info = paste("Missing RU key:", k))
        expect_true(nzchar(en_json[[k]][[1]]), info = paste("Empty EN translation:", k))
        expect_true(nzchar(ru_json[[k]][[1]]), info = paste("Empty RU translation:", k))
    }
})


