# Convert every proxy to a categorical measurement while retaining whether its
# categories have a meaningful order. Numeric proxies use fixed quantile bins.
prepare_proxy_measurements <- function(z_df, n_bins = 5L) {
  measurements <- lapply(names(z_df), function(name) {
    z <- z_df[[name]]

    if (is.numeric(z)) {
      breaks <- unique(stats::quantile(
        z,
        probs = seq(0, 1, length.out = n_bins + 1L),
        na.rm = TRUE
      ))
      z <- cut(z, breaks, include.lowest = TRUE, ordered_result = TRUE)
    }

    z <- droplevels(factor(z))
    list(
      name = name,
      value = as.integer(z),
      levels = levels(z),
      type = if (is.numeric(z_df[[name]]) || nlevels(z) == 2L) {
        "ordered"
      } else {
        "nominal"
      }
    )
  })
  names(measurements) <- names(z_df)

  categorical_df <- data.frame(lapply(measurements, function(item) {
    factor(item$value, labels = item$levels)
  }), check.names = FALSE)

  list(
    measurements = measurements,
    categorical_df = categorical_df,
    design = model.matrix(~ . - 1, categorical_df)
  )
}


# Draw from a normal distribution truncated to patient-specific intervals.
proxy_rtruncnorm <- function(mean, lower, upper) {
  lower_probability <- pmax(pnorm(lower - mean), 1e-12)
  upper_probability <- pmin(pnorm(upper - mean), 1 - 1e-12)
  probability <- runif(length(mean), lower_probability, upper_probability)
  mean + qnorm(probability)
}


# Draw a multivariate normal vector conditional on its final element being
# positive. Sampling that element first avoids a potentially unbounded
# rejection loop when its unconstrained posterior is mostly negative.
proxy_rmvnorm_positive_last <- function(mean, covariance) {
  dimension <- length(mean)
  marginal_sd <- sqrt(covariance[dimension, dimension])
  lower <- -mean[dimension] / marginal_sd

  if (lower <= 0) {
    repeat {
      standard_draw <- rnorm(1)
      if (standard_draw > lower) break
    }
  } else {
    rate <- (lower + sqrt(lower^2 + 4)) / 2
    repeat {
      standard_draw <- lower + rexp(1, rate)
      if (runif(1) < exp(-(standard_draw - rate)^2 / 2)) break
    }
  }
  final_draw <- mean[dimension] + marginal_sd * standard_draw

  if (dimension == 1L) return(final_draw)

  remaining <- seq_len(dimension - 1L)
  cross_covariance <- covariance[remaining, dimension, drop = FALSE]
  conditional_mean <- mean[remaining] +
    drop(cross_covariance) / covariance[dimension, dimension] *
      (final_draw - mean[dimension])
  conditional_covariance <-
    covariance[remaining, remaining, drop = FALSE] -
    cross_covariance %*% t(cross_covariance) /
      covariance[dimension, dimension]

  c(
    drop(MASS::mvrnorm(1L, conditional_mean, conditional_covariance)),
    final_draw
  )
}


# Initialize the parameters of the conditionally independent proxy models.
initialize_proxy_measurement_model <- function(measurements, u_dim, anchors) {
  parameters <- lapply(measurements, function(item) {
    n_levels <- length(item$levels)

    if (item$type == "ordered") {
      cumulative <- cumsum(tabulate(item$value, n_levels)) / length(item$value)
      list(
        type = "ordered",
        loading = rep(0.1, u_dim),
        cutpoints = qnorm(cumulative[-n_levels])
      )
    } else {
      list(
        type = "nominal",
        coefficients = matrix(0, nrow = n_levels - 1L, ncol = u_dim + 1L)
      )
    }
  })

  # The anchor rows begin in lower-triangular form with positive diagonal.
  for (dimension in seq_along(anchors)) {
    parameters[[anchors[dimension]]]$loading <- rep(0, u_dim)
    parameters[[anchors[dimension]]]$loading[dimension] <- 0.25
  }
  parameters
}


# Return each patient's log likelihood under all proxy measurement models.
proxy_measurement_loglik <- function(u, measurements, parameters, rows = NULL) {
  u <- as.matrix(u)
  if (is.null(rows)) rows <- seq_along(measurements[[1]]$value)
  log_likelihood <- numeric(nrow(u))

  for (j in seq_along(measurements)) {
    item <- measurements[[j]]
    parameter <- parameters[[j]]
    category <- item$value[rows]

    if (item$type == "ordered") {
      cutpoints <- c(-Inf, parameter$cutpoints, Inf)
      mean <- drop(u %*% parameter$loading)
      probability <-
        pnorm(cutpoints[category + 1L] - mean) -
        pnorm(cutpoints[category] - mean)
    } else {
      eta <- cbind(0, cbind(1, u) %*% t(parameter$coefficients))
      eta <- eta - apply(eta, 1L, max)
      probability <- exp(eta[cbind(seq_len(nrow(u)), category)]) / rowSums(exp(eta))
    }

    log_likelihood <- log_likelihood + log(pmax(probability, 1e-12))
  }

  log_likelihood
}


# Update the ordered-probit and nominal-logit measurement parameters given U.
update_proxy_measurement_model <- function(
    u,
    measurements,
    parameters,
    anchors,
    nominal_step = 0.05,
    prior_sd = 2
) {
  u <- as.matrix(u)
  u_dim <- ncol(u)
  nominal_acceptance <- numeric(0)

  for (j in seq_along(measurements)) {
    item <- measurements[[j]]
    parameter <- parameters[[j]]

    if (item$type == "ordered") {
      category <- item$value
      bounds <- c(-Inf, parameter$cutpoints, Inf)
      latent_z <- proxy_rtruncnorm(
        drop(u %*% parameter$loading),
        bounds[category],
        bounds[category + 1L]
      )

      anchor_dimension <- match(j, anchors)
      active <- if (is.na(anchor_dimension)) seq_len(u_dim) else {
        seq_len(anchor_dimension)
      }
      active_u <- u[, active, drop = FALSE]
      posterior_covariance <- solve(
        crossprod(active_u) + diag(1 / prior_sd^2, length(active))
      )
      posterior_mean <- drop(
        posterior_covariance %*% crossprod(active_u, latent_z)
      )

      if (!is.na(anchor_dimension)) {
        loading <- proxy_rmvnorm_positive_last(
          posterior_mean,
          posterior_covariance
        )
        parameter$loading <- numeric(u_dim)
        parameter$loading[active] <- loading
      } else {
        parameter$loading <- drop(MASS::mvrnorm(
          1L,
          posterior_mean,
          posterior_covariance
        ))
      }

      # Each cutpoint is uniform over the interval that preserves every
      # patient's observed category. The finite bounds make the prior proper.
      for (k in seq_along(parameter$cutpoints)) {
        lower <- max(c(-6, latent_z[category == k]))
        upper <- min(c(6, latent_z[category == k + 1L]))
        parameter$cutpoints[k] <- runif(1, lower, upper)
      }
    } else {
      proposal <- parameter$coefficients + rnorm(
        length(parameter$coefficients),
        sd = nominal_step
      )
      dim(proposal) <- dim(parameter$coefficients)

      proposed_parameters <- parameters
      proposed_parameters[[j]]$coefficients <- proposal
      current_log_posterior <-
        sum(proxy_measurement_loglik(u, measurements[j], parameters[j])) -
        sum(parameter$coefficients^2) / (2 * prior_sd^2)
      proposed_log_posterior <-
        sum(proxy_measurement_loglik(
          u,
          measurements[j],
          proposed_parameters[j]
        )) -
        sum(proposal^2) / (2 * prior_sd^2)
      accepted <- log(runif(1)) < proposed_log_posterior - current_log_posterior
      if (accepted) parameter$coefficients <- proposal
      nominal_acceptance <- c(nominal_acceptance, accepted)
    }

    parameters[[j]] <- parameter
  }

  list(
    parameters = parameters,
    nominal_acceptance = if (length(nominal_acceptance)) {
      mean(nominal_acceptance)
    } else {
      NA_real_
    }
  )
}


# Return category probabilities for one proxy at supplied latent-U values.
proxy_category_probabilities <- function(u, measurement, parameters) {
  u <- as.matrix(u)
  n_levels <- length(measurement$levels)

  if (measurement$type == "ordered") {
    cutpoints <- c(-Inf, parameters$cutpoints, Inf)
    mean <- drop(u %*% parameters$loading)
    vapply(seq_len(n_levels), function(category) {
      pnorm(cutpoints[category + 1L] - mean) -
        pnorm(cutpoints[category] - mean)
    }, numeric(nrow(u)))
  } else {
    eta <- cbind(0, cbind(1, u) %*% t(parameters$coefficients))
    eta <- eta - apply(eta, 1L, max)
    probability <- exp(eta)
    probability / rowSums(probability)
  }
}


# Draw one replicated categorical proxy dataset under p(U) product p(Z_j | U).
simulate_proxy_measurements <- function(measurements, parameters, n) {
  u_dim <- if (measurements[[1]]$type == "ordered") {
    length(parameters[[1]]$loading)
  } else {
    ncol(parameters[[1]]$coefficients) - 1L
  }
  u <- matrix(rnorm(n * u_dim), nrow = n, ncol = u_dim)
  replicated <- lapply(seq_along(measurements), function(j) {
    probability <- proxy_category_probabilities(
      u,
      measurements[[j]],
      parameters[[j]]
    )
    draw <- rowSums(runif(n) > t(apply(probability, 1L, cumsum))) + 1L
    factor(draw, levels = seq_along(measurements[[j]]$levels))
  })
  names(replicated) <- names(measurements)
  data.frame(replicated, check.names = FALSE)
}


# Measure association between two categorical proxies on a common 0-to-1 scale.
proxy_cramers_v <- function(x, y) {
  table_xy <- table(x, y)
  chi_squared <- suppressWarnings(chisq.test(table_xy, correct = FALSE)$statistic)
  denominator <- sum(table_xy) * min(nrow(table_xy) - 1L, ncol(table_xy) - 1L)
  unname(sqrt(chi_squared / denominator))
}


# Compare observed proxy margins and pairwise associations with replicated data.
# The current fit stores the final measurement-model draw from every chain;
# repeated datasets from those draws provide a lightweight first adequacy check.
check_proxy_measurement_model <- function(
    analytic_df,
    fit,
    n_rep = 50L,
    seed = 20260322L
) {
  set.seed(seed)
  model_data <- prepare_binary_proxy_data(
    analytic_df,
    fit$settings$outcome,
    fit$settings$predictor,
    fit$settings$n_bins
  )
  observed <- model_data$categorical_z
  pairs <- combn(names(observed), 2L, simplify = FALSE)

  observed_margins <- do.call(rbind, lapply(names(observed), function(variable) {
    proportion <- prop.table(table(observed[[variable]]))
    data.frame(
      variable = variable,
      category = names(proportion),
      observed = as.numeric(proportion)
    )
  }))
  observed_associations <- data.frame(
    proxy_1 = vapply(pairs, `[[`, character(1), 1L),
    proxy_2 = vapply(pairs, `[[`, character(1), 2L),
    observed = vapply(pairs, function(pair) {
      proxy_cramers_v(observed[[pair[1]]], observed[[pair[2]]])
    }, numeric(1))
  )

  replicated_statistics <- lapply(seq_along(fit$chains), function(chain) {
    parameters <- fit$chains[[chain]]$measurement_parameters
    lapply(seq_len(n_rep), function(replication) {
      replicated <- simulate_proxy_measurements(
        model_data$measurements,
        parameters,
        nrow(observed)
      )
      margins <- do.call(rbind, lapply(names(replicated), function(variable) {
        proportion <- prop.table(table(replicated[[variable]]))
        data.frame(
          chain = chain,
          replication = replication,
          variable = variable,
          category = model_data$measurements[[variable]]$levels,
          value = as.numeric(proportion)
        )
      }))
      associations <- data.frame(
        chain = chain,
        replication = replication,
        proxy_1 = vapply(pairs, `[[`, character(1), 1L),
        proxy_2 = vapply(pairs, `[[`, character(1), 2L),
        value = vapply(pairs, function(pair) {
          proxy_cramers_v(replicated[[pair[1]]], replicated[[pair[2]]])
        }, numeric(1))
      )
      list(margins = margins, associations = associations)
    })
  })
  replicated_statistics <- unlist(replicated_statistics, recursive = FALSE)

  summarize_replications <- function(data, groups) {
    data |>
      dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
      dplyr::summarise(
        predicted_median = median(value),
        predicted_lower = quantile(value, 0.025),
        predicted_upper = quantile(value, 0.975),
        .groups = "drop"
      )
  }

  list(
    margins = observed_margins |>
      dplyr::left_join(
        summarize_replications(
          do.call(rbind, lapply(replicated_statistics, `[[`, "margins")),
          c("variable", "category")
        ),
        by = c("variable", "category")
      ),
    associations = observed_associations |>
      dplyr::left_join(
        summarize_replications(
          do.call(rbind, lapply(
            replicated_statistics,
            `[[`,
            "associations"
          )),
          c("proxy_1", "proxy_2")
        ),
        by = c("proxy_1", "proxy_2")
      )
  )
}
