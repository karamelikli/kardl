test_that(
  "symmetry Wald statistics match independent QR and analytic gradients",
  {
    kardl_reset()
    on.exit(kardl_reset(), add = TRUE)
    set.seed(20261023)
    n <- 160L
    x <- cumsum(rnorm(n))
    z <- cumsum(rnorm(n))
    y <- .5 * x - .3 * z + as.numeric(arima.sim(list(ar = .45), n = n))
    d <- ts(cbind(y = y, x = x, z = z))
    specs <- list(
      list(f = y ~ asymmetric(x) + z, lags = c(2, 1, 2, 0), lr = "x", sr = "x"),
      list(
        f = y ~ lasymmetric(x) + z, lags = c(2, 1, 0),
        lr = "x", sr = character()
      ),
      list(
        f = y ~ sasymmetric(x) + z, lags = c(2, 1, 2, 0),
        lr = character(), sr = "x"
      ),
      list(
        f = y ~ lasymmetric(x) + sasymmetric(z), lags = c(2, 1, 2, 0),
        lr = "x", sr = "z"
      ),
      list(
        f = y ~ asymmetric(x + z), lags = c(2, 1, 2, 1, 0),
        lr = c("x", "z"), sr = c("x", "z")
      )
    )
    for (s in specs) {
      fit <- kardl(s$f, d, mode = s$lags)
      x_mat <- model.matrix(fit)
      y_vec <- model.response(model.frame(fit))
      q <- qr(x_mat)
      expect_equal(q$rank, ncol(x_mat))
      b <- qr.coef(q, y_vec)
      df <- nrow(x_mat) - ncol(x_mat)
      v_mat <- matrix(
        0, ncol(x_mat), ncol(x_mat),
        dimnames = list(colnames(x_mat), colnames(x_mat))
      )
      # Independent conventional covariance, without vcov(), car or nlWaldtest.
      v_mat[q$pivot, q$pivot] <- chol2inv(qr.R(q)) *
        sum(qr.resid(q, y_vec)^2) / df
      expect_equal(unname(b), unname(coef(fit)), tolerance = 1e-7)
      for (type in c("F", "Chisq")) {
        result <- symmetrytest(fit, type = type)
        for (component in c("long", "short")) {
          vars <- if (component == "long") s$lr else s$sr
          tab <- result[[paste0(component, "_wald_summary")]]
          if (!length(vars)) {
            expect_null(tab)
            next
          }
          expect_identical(rownames(tab), vars)
          for (v in vars) {
            gradient <- setNames(numeric(length(b)), names(b))
            if (component == "long") {
              pos <- paste0("L1.", v, "_POS")
              neg <- paste0("L1.", v, "_NEG")
              rho <- b[["L1.y"]]
              contrast <- (b[[neg]] - b[[pos]]) / rho
              gradient[pos] <- -1 / rho
              gradient[neg] <- 1 / rho
              gradient["L1.y"] <- (b[[pos]] - b[[neg]]) / rho^2
            } else {
              pos <- grep(paste0("^L[0-9]+[.]d[.]", v, "_POS$"), names(b))
              neg <- grep(paste0("^L[0-9]+[.]d[.]", v, "_NEG$"), names(b))
              expect_true(length(pos) > 0 && length(neg) > 0)
              gradient[pos] <- 1
              gradient[neg] <- -1
              contrast <- sum(gradient * b)
            }
            denom <- as.numeric(t(gradient) %*% v_mat %*% gradient)
            expected <- contrast^2 / denom
            probability <- if (type == "F") {
              pf(expected, 1, df, lower.tail = FALSE)
            } else {
              pchisq(expected, 1, lower.tail = FALSE)
            }
            stat_col <- if (type == "F") "F value" else "Chisq"
            expect_equal(
              as.numeric(tab[v, stat_col]),
              expected,
              tolerance = 1e-7
            )
            p_col <- if (type == "F") "Pr(>F)" else "Pr(>Chisq)"
            expect_equal(
              as.numeric(tab[v, p_col]),
              probability,
              tolerance = 1e-7
            )
            expect_equal(as.numeric(tab[v, "Df"]), 1)
            selected <- symmetrytest(
              fit,
              selected_vars = v, type = type,
              component = if (component == "long") "longrun" else "shortrun"
            )
            row <- selected[[paste0(component, "_wald_summary")]]
            expect_equal(
              as.numeric(row[v, ]), as.numeric(tab[v, ]),
              tolerance = 1e-7
            )
            other_comp <- if (component == "long") "short" else "long"
            expect_null(selected[[paste0(other_comp, "_wald_summary")]])
          }
        }
      }
    }
  }
)

test_that("long-run routes emit the specific diagnostic warning", {
  kardl_reset()
  on.exit(kardl_reset(), add = TRUE)
  for (estimate in list(kardl, ecm)) {
    fit <- estimate(
      DriversKilled ~ asymmetric(PetrolPrice) + drivers,
      Seatbelts,
      mode = c(1, 1, 2, 0)
    )
    expect_warning(
      lr <- kardl_longrun(fit),
      paste0(
        "NOT centered.*",
        "diagnostic plots and residual-based tests are invalid"
      )
    )
    expect_true(all(is.finite(coef(lr))))
  }
})
