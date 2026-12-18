test_that(
  "lag notation is applied when a fit or an existing summary is printed",
  {
    kardl_reset()
    on.exit(kardl_reset())
    data <- cbind(
      y = Seatbelts[, "DriversKilled"], x = Seatbelts[, "PetrolPrice"]
    )
    fit <- kardl(y ~ x, data, mode = c(1, 2))
    saved_summary <- summary(fit, correlation = TRUE)
    canonical <- c("L1.x", "L0.d.x", "L1.d.x", "L2.d.x")
    delta <- if (l10n_info()[["UTF-8"]]) "\u0394" else "D "
    labels <- list(
      kardl = canonical,
      dynlm = c("L(x, 1)", "d(x)", "L(d(x), 1)", "L(d(x), 2)"),
      eviews = c("x(-1)", "D(x)", "D(x(-1))", "D(x(-2))"),
      stata = c("L.x", "D.x", "LD.x", "L2D.x"),
      math = c("x[t-1]", paste0(delta, c("x[t]", "x[t-1]", "x[t-2]")))
    )
    default_fit <- capture.output(print(fit))
    default_summary <- capture.output(print(saved_summary))

    lm_fit <- fit
    class(lm_fit) <- "lm"
    lm_fit$call <- fit$est_info$original_call
    expect_identical(
      tail(default_fit, length(capture.output(print(lm_fit)))),
      capture.output(print(lm_fit))
    )
    expect_identical(
      default_summary,
      capture.output(print(summary(lm_fit, correlation = TRUE)))
    )

    results <- function() {
      list(
        coefficients = coef(fit), covariance = vcov(fit),
        model_matrix = model.matrix(fit), prediction = predict(fit),
        formula = formula(fit), call = fit$call,
        extracted_formula = kardl_extract(fit, "model_formula"),
        multipliers = mplier(fit, horizon = 4)$mpsi,
        bounds_f = pssf(fit)$statistic, bounds_t = psst(fit)$statistic,
        longrun = coef(suppressWarnings(kardl_longrun(fit)))
      )
    }
    original <- results()
    for (style in names(labels)) {
      expect_identical(kardl_set(lag_notation = style)$lag_notation, style)
      expect_identical(kardl_get("lag_notation"), style)
      outputs <- list(fit, saved_summary, summary(fit))
      for (output in outputs) {
        printed <- paste(capture.output(print(output)), collapse = "\n")
        for (label in labels[[style]]) {
          expect_match(printed, label, fixed = TRUE)
        }
        if (style != "kardl") {
          expect_false(grepl("L2.d.x", printed, fixed = TRUE))
        }
      }
      expect_identical(results(), original)
      expect_identical(rownames(saved_summary$coefficients), names(coef(fit)))
    }

    kardl_reset(exclude = "lag_notation")
    expect_identical(kardl_get("lag_notation"), "math")
    kardl_reset()
    expect_identical(kardl_get("lag_notation"), "kardl")
    expect_identical(capture.output(print(fit)), default_fit)
    expect_identical(capture.output(print(saved_summary)), default_summary)
  }
)

test_that("invalid lag notation values leave settings untouched", {
  kardl_reset()
  on.exit(kardl_reset())
  kardl_set(lag_notation = "stata")
  initial <- kardl_get()
  for (value in list(
    "DYNLM", "dyn", "", NA_character_, NULL, 1L,
    character(), c("math", "dynlm"), matrix("math")
  )) {
    expect_error(kardl_set(criterion = "BIC", lag_notation = value),
      "Invalid value for `lag_notation`",
      fixed = TRUE
    )
    expect_identical(kardl_get(), initial)
  }
})

test_that(
  "asymmetric and ECM displays preserve component identity and alignment",
  {
    kardl_reset()
    on.exit(kardl_reset())
    fit <- kardl(
      DriversKilled ~ asymmetric(PetrolPrice), Seatbelts,
      mode = c(1, 2, 2)
    )
    sym <- symmetrytest(fit)
    bounds <- summary(pssf(fit))
    longrun <- suppressWarnings(kardl_longrun(fit))
    longrun_summary <- summary(longrun)
    restricted <- ecm(DriversKilled ~ PetrolPrice, Seatbelts, mode = c(1, 2))
    stage <- restricted$ecm$ecm_l
    stage_summary <- summary(stage)
    stage_coef <- coef(stage)

    kardl_set(lag_notation = "dynlm", print_wrap = 45L)
    out <- capture.output(print(summary(fit)))
    pos <- out[startsWith(out, "L(d(PetrolPrice_POS), 2)")][1L]
    neg <- out[startsWith(out, "L(d(PetrolPrice_NEG), 2)")][1L]
    expect_match(pos, "^L.*\\) +[0-9]")
    expect_match(neg, "^L.*\\) +-[0-9]")
    expect_identical(
      regexpr(".", pos, fixed = TRUE), regexpr(".", neg, fixed = TRUE)
    )
    expect_output(
      print(summary(restricted)), "L(d(PetrolPrice), 2)",
      fixed = TRUE
    )
    expect_output(print(summary(restricted)), "EcmRes", fixed = TRUE)
    expect_output(print(stage), "L(PetrolPrice, 1)", fixed = TRUE)
    expect_output(print(stage_summary), "L(PetrolPrice, 1)", fixed = TRUE)
    expect_identical(coef(stage), stage_coef)
    expect_output(print(longrun), "L(PetrolPrice_POS, 1)", fixed = TRUE)
    expect_output(print(longrun_summary), "L(PetrolPrice_NEG, 1)", fixed = TRUE)

    kardl_set(lag_notation = "eviews", print_wrap = NULL)
    expect_output(
      print(summary(sym)), "Coef(D(PetrolPrice_POS(-2)))",
      fixed = TRUE
    )
    expect_output(print(bounds), "Coef(PetrolPrice_NEG(-1))", fixed = TRUE)
    hyp <- kardl_extract(
      sym, "short_hypotheses",
      variable = "PetrolPrice",
      component = "H0"
    )
    expect_output(print(hyp), "Coef(D(PetrolPrice_NEG(-2)))", fixed = TRUE)
    expect_match(
      hyp$H0$PetrolPrice, "Coef(L2.d.PetrolPrice_NEG)",
      fixed = TRUE
    )
    check <- symmetrytest(fit)
    expect_identical(check$long_wald_summary, sym$long_wald_summary)
    expect_identical(check$short_wald_summary, sym$short_wald_summary)
  }
)

test_that("legacy fits and generated-looking input names use fitted metadata", {
  kardl_reset()
  on.exit(kardl_reset())
  data <- cbind(
    DriversKilled = Seatbelts[, "DriversKilled"],
    L1.x_z.v = Seatbelts[, "drivers"],
    d.x_z.v = Seatbelts[, "front"], x_z.v = Seatbelts[, "PetrolPrice"],
    `2x` = Seatbelts[, "kms"]
  )
  fit <- kardl(DriversKilled ~ x_z.v + `2x` + deterministic(L1.x_z.v, d.x_z.v),
    data,
    mode = c(1, 2, 1)
  )

  # The prior object layout retained the variable roles, prepared data and
  # naming templates. Round-trip that layout through serialization.
  legacy <- fit
  legacy$extracted_info$lag_terms <- NULL
  legacy <- unserialize(serialize(legacy, NULL))

  kardl_set(lag_notation = "dynlm")
  formatted <- capture.output(print(summary(fit)))
  expect_identical(capture.output(print(summary(legacy))), formatted)
  expect_identical(capture.output(print(legacy)), capture.output(print(fit)))
  expect_true(any(startsWith(formatted, "L1.x_z.v ")))
  expect_true(any(startsWith(formatted, "d.x_z.v ")))
  expect_true(any(startsWith(formatted, "L(d(x_z.v), 2) ")))
  expect_true(any(startsWith(formatted, "L(`2x`, 1) ")))
  expect_false(any(startsWith(formatted, "L(x_z.v, 1) ")))

  legacy$settings <- NULL
  expect_output(print(summary(legacy)), "L2.d.x_z.v", fixed = TRUE)
})
