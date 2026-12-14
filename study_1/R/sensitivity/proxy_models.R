# Prepare the binary exposure, outcome, and categorical proxy measurements.
#
# X is the focal exposure, Y is the outcome, and Z contains every remaining
# variable. The most common X level is the reference; the other level is the
# alternative and is encoded as 1 in the BART models.
prepare_binary_proxy_data <- function(
    analytic_df,
    outcome_var,
    x_var,
    n_bins = 5L
) {
  x <- analytic_df[[x_var]]
  x_levels <- if (is.factor(x)) levels(droplevels(x)) else sort(unique(x))

  if (length(x_levels) != 2L) {
    stop("The proxy analysis currently requires a genuinely binary X.")
  }

  x_ref <- names(sort(table(x), decreasing = TRUE))[1]
  x_alt <- setdiff(x_levels, x_ref)
  z_vars <- setdiff(names(analytic_df), c(outcome_var, x_var))
  proxy_data <- prepare_proxy_measurements(
    analytic_df[, z_vars, drop = FALSE],
    n_bins
  )

  list(
    x = as.integer(x == x_alt),
    y = analytic_df[[outcome_var]],
    z = proxy_data$design,
    measurements = proxy_data$measurements,
    categorical_z = proxy_data$categorical_df,
    z_vars = z_vars,
    x_ref = x_ref,
    x_alt = x_alt,
    contrast = paste(x_alt, "vs", x_ref)
  )
}


# Evaluate the observed binary outcome under a latent probit prediction.
proxy_log_probit_likelihood <- function(y, eta) {
  ifelse(
    y == 1,
    pnorm(eta, log.p = TRUE),
    pnorm(eta, lower.tail = FALSE, log.p = TRUE)
  )
}


# Update U under its complete full conditional using a symmetric random-walk
# proposal. The ratio combines the N(0,I) prior, proxy reconstruction, exposure
# likelihood, and outcome likelihood.
sample_proxy_u_measurement_mh <- function(
    u,
    model_data,
    measurement_parameters,
    x_sampler,
    y_sampler,
    eta_x_current,
    eta_y_current,
    step_size
) {
  proposed_u <- u + matrix(
    rnorm(length(u), sd = step_size),
    nrow = nrow(u),
    ncol = ncol(u)
  )
  x_proposed_data <- cbind(proposed_u, model_data$z)
  y_proposed_data <- cbind(x = model_data$x, proposed_u)
  eta_x_proposed <- drop(x_sampler$predict(x_proposed_data))
  eta_y_proposed <- drop(y_sampler$predict(y_proposed_data))

  log_ratio <-
    rowSums(dnorm(proposed_u, log = TRUE)) -
    rowSums(dnorm(u, log = TRUE)) +
    proxy_measurement_loglik(
      proposed_u,
      model_data$measurements,
      measurement_parameters
    ) -
    proxy_measurement_loglik(
      u,
      model_data$measurements,
      measurement_parameters
    ) +
    proxy_log_probit_likelihood(model_data$x, eta_x_proposed) -
    proxy_log_probit_likelihood(model_data$x, eta_x_current) +
    proxy_log_probit_likelihood(model_data$y, eta_y_proposed) -
    proxy_log_probit_likelihood(model_data$y, eta_y_current)

  accepted <- log(runif(nrow(u))) < pmin(0, log_ratio)
  u[accepted, ] <- proposed_u[accepted, , drop = FALSE]

  list(u = u, acceptance_rate = mean(accepted))
}


# Integrate over p(U | Z) and p(U | X,Z) with shared importance draws from the
# N(0,I) prior. The same draws are used for both exposure distributions and
# both outcome settings to reduce Monte Carlo noise.
integrate_categorical_proxy_model <- function(
    model_data,
    measurement_parameters,
    x_sampler,
    y_sampler,
    u_draws
) {
  n <- length(model_data$y)
  n_u_draws <- nrow(u_draws)
  u_dim <- ncol(u_draws)

  measurement_loglik <- vapply(seq_len(n_u_draws), function(draw) {
    proxy_measurement_loglik(
      matrix(
        rep(u_draws[draw, ], each = n),
        nrow = n,
        ncol = u_dim
      ),
      model_data$measurements,
      measurement_parameters
    )
  }, numeric(n))
  log_base_weight <- measurement_loglik
  log_base_weight <- sweep(log_base_weight, 1L, apply(log_base_weight, 1L, max))
  base_weight <- exp(log_base_weight)
  base_weight <- base_weight / rowSums(base_weight)

  rows <- rep(seq_len(n), each = n_u_draws)
  grid_u <- u_draws[rep(seq_len(n_u_draws), times = n), , drop = FALSE]
  grid_z <- model_data$z[rows, , drop = FALSE]
  x_probability <- matrix(
    pnorm(x_sampler$predict(cbind(grid_u, grid_z))),
    nrow = n,
    byrow = TRUE
  )

  # Bayes' rule turns p(U | Z) into the two conditional U distributions.
  alt_weight <- base_weight * x_probability
  ref_weight <- base_weight * (1 - x_probability)
  pi_alt <- rowSums(alt_weight)
  alt_weight <- alt_weight / rowSums(alt_weight)
  ref_weight <- ref_weight / rowSums(ref_weight)

  outcome_alt <- matrix(
    pnorm(y_sampler$predict(cbind(x = 1, grid_u))),
    nrow = n,
    byrow = TRUE
  )
  outcome_ref <- matrix(
    pnorm(y_sampler$predict(cbind(x = 0, grid_u))),
    nrow = n,
    byrow = TRUE
  )

  list(
    integrated_risks = cbind(
      alt_given_alt = rowSums(alt_weight * outcome_alt),
      alt_given_ref = rowSums(ref_weight * outcome_alt),
      ref_given_alt = rowSums(alt_weight * outcome_ref),
      ref_given_ref = rowSums(ref_weight * outcome_ref)
    ),
    pi_alt = pi_alt,
    importance_ess = c(
      mean = mean(c(
        1 / rowSums(base_weight^2),
        1 / rowSums(alt_weight^2),
        1 / rowSums(ref_weight^2)
      )),
      minimum = min(c(
        1 / rowSums(base_weight^2),
        1 / rowSums(alt_weight^2),
        1 / rowSums(ref_weight^2)
      ))
    )
  )
}


# Construct the profile-specific CRR and its population-weighted PRR.
#
# The four integrated M terms are mixed using the current model's pi(Z).
# As in the primary analysis, the conditional contrast is an odds ratio and
# the PRR is its weighted average under the reconstructed population.
compute_proxy_effects <- function(
    integrated_risks,
    pi_alt,
    y,
    population_priors,
    eps = 1e-6
) {
  risk_alt <-
    pi_alt * integrated_risks[, "alt_given_alt"] +
    (1 - pi_alt) * integrated_risks[, "alt_given_ref"]
  risk_ref <-
    pi_alt * integrated_risks[, "ref_given_alt"] +
    (1 - pi_alt) * integrated_risks[, "ref_given_ref"]

  risk_alt <- pmin(pmax(risk_alt, eps), 1 - eps)
  risk_ref <- pmin(pmax(risk_ref, eps), 1 - eps)
  crr <-
    (risk_alt / (1 - risk_alt)) /
    (risk_ref / (1 - risk_ref))

  # Reconstruct population weights from the reference-exposure risk. The
  # population and sample outcome prevalences correct for case-control
  # sampling in the same way as the primary analysis.
  sample_p1 <- mean(y == 1)
  numerator <- risk_ref * population_priors$pY1 / sample_p1
  weights <- numerator / (
    numerator +
      (1 - risk_ref) * population_priors$pY0 / (1 - sample_p1)
  )

  list(
    crr = crr,
    prr = sum(crr * weights) / sum(weights),
    risk_alt = risk_alt,
    risk_ref = risk_ref
  )
}


# Run one joint chain for the proxy measurement, exposure, and outcome models.
fit_one_binary_proxy_chain <- function(
    model_data,
    population_priors,
    burn,
    keep,
    u_dim,
    u_integration_draws,
    u_step,
    seed
) {
  set.seed(seed)
  n <- length(model_data$y)

  # Begin U1 with a noisy, centered version of X and all other dimensions with
  # independent standard-normal values. These are only starting values.
  u <- matrix(rnorm(n * u_dim), nrow = n, ncol = u_dim)
  u[, 1L] <- rnorm(n, mean = model_data$x - 0.5, sd = 1)
  colnames(u) <- paste0("u_", seq_len(u_dim))
  x_data <- cbind(u, model_data$z)
  y_data <- cbind(x = model_data$x, u)
  ordered_proxies <- which(vapply(
    model_data$measurements,
    function(item) item$type == "ordered",
    logical(1)
  ))
  anchors <- ordered_proxies[seq_len(u_dim)]
  measurement_parameters <- initialize_proxy_measurement_model(
    model_data$measurements,
    u_dim,
    anchors
  )

  # The exposure BART is part of the joint model because p(X | U,Z) changes
  # whenever the latent U values change.
  x_sampler <- dbarts::bart(
    x.train = x_data,
    y.train = model_data$x,
    nskip = 0L,
    ndpost = 1L,
    nchain = 1L,
    keeptrainfits = TRUE,
    keeptrees = FALSE,
    verbose = FALSE,
    sampleronly = TRUE
  )

  # Probit BART supplies p(Y | X,U). Only its U predictor changes during the
  # sampler. The initial U values define a fixed cutpoint grid for this chain.
  y_sampler <- dbarts::bart(
    x.train = y_data,
    y.train = model_data$y,
    nskip = 0L,
    ndpost = 1L,
    nchain = 1L,
    keeptrainfits = TRUE,
    keeptrees = FALSE,
    verbose = FALSE,
    sampleronly = TRUE
  )

  prr_draws <- numeric(keep)
  mean_crr_draws <- numeric(keep)
  mean_risk_alt_draws <- numeric(keep)
  mean_risk_ref_draws <- numeric(keep)

  # Retain patient-averaged quantities rather than a patient-by-iteration
  # array. These four series show which part of the integrated outcome model
  # is responsible if the PRR mixes poorly.
  mean_integrated_risks <- matrix(
    0,
    nrow = keep,
    ncol = 4L,
    dimnames = list(NULL, c(
      "alt_given_alt",
      "alt_given_ref",
      "ref_given_alt",
      "ref_given_ref"
    ))
  )
  acceptance_draws <- numeric(keep)
  nominal_acceptance_draws <- numeric(keep)
  mean_importance_ess_draws <- numeric(keep)
  minimum_importance_ess_draws <- numeric(keep)
  profile_crr_mean <- numeric(n)
  saved <- 0L

  for (iter in seq_len(burn + keep)) {
    # Update p(Z | U), including ordered-probit loadings and nominal logits.
    measurement_update <- update_proxy_measurement_model(
      u,
      model_data$measurements,
      measurement_parameters,
      anchors
    )
    measurement_parameters <- measurement_update$parameters

    # Update the exposure and outcome BART surfaces at the current U values.
    for (dimension in seq_len(u_dim)) {
      x_sampler$setPredictor(
        u[, dimension],
        colnames(u)[dimension],
        forceUpdate = TRUE
      )
    }
    x_update <- x_sampler$run(0L, 1L)
    eta_x_current <- drop(x_update$train)

    for (dimension in seq_len(u_dim)) {
      y_sampler$setPredictor(
        u[, dimension],
        colnames(u)[dimension],
        forceUpdate = TRUE
      )
    }
    y_update <- y_sampler$run(0L, 1L)
    eta_y_current <- drop(y_update$train)

    # The U update is now anchored by the observed proxy likelihood.
    u_update_mh <- sample_proxy_u_measurement_mh(
      u,
      model_data,
      measurement_parameters,
      x_sampler,
      y_sampler,
      eta_x_current,
      eta_y_current,
      u_step
    )
    u <- u_update_mh$u

    if (iter > burn) {
      saved <- saved + 1L

      integration <- integrate_categorical_proxy_model(
        model_data,
        measurement_parameters,
        x_sampler,
        y_sampler,
        u_integration_draws
      )
      effects <- compute_proxy_effects(
        integration$integrated_risks,
        integration$pi_alt,
        model_data$y,
        population_priors
      )

      prr_draws[saved] <- effects$prr
      mean_crr_draws[saved] <- mean(effects$crr)
      mean_risk_alt_draws[saved] <- mean(effects$risk_alt)
      mean_risk_ref_draws[saved] <- mean(effects$risk_ref)
      mean_integrated_risks[saved, ] <- colMeans(integration$integrated_risks)
      profile_crr_mean <- profile_crr_mean + effects$crr / keep
      acceptance_draws[saved] <- u_update_mh$acceptance_rate
      nominal_acceptance_draws[saved] <- measurement_update$nominal_acceptance
      mean_importance_ess_draws[saved] <- integration$importance_ess["mean"]
      minimum_importance_ess_draws[saved] <- integration$importance_ess["minimum"]
    }
  }

  list(
    prr = prr_draws,
    mean_crr = mean_crr_draws,
    mean_risk_alt = mean_risk_alt_draws,
    mean_risk_ref = mean_risk_ref_draws,
    mean_integrated_risks = mean_integrated_risks,
    profile_crr_mean = profile_crr_mean,
    acceptance_rate = acceptance_draws,
    nominal_acceptance_rate = nominal_acceptance_draws,
    mean_importance_ess = mean_importance_ess_draws,
    minimum_importance_ess = minimum_importance_ess_draws,
    measurement_parameters = measurement_parameters
  )
}


# Fit the complete binary proxy model and summarize its CRR and PRR draws.
fit_binary_proxy_model <- function(
    analytic_df,
    outcome_var,
    x_var,
    population_priors,
    nchain = 4L,
    burn = 150L,
    keep = 250L,
    n_bins = 5L,
    u_dim = 2L,
    n_u_draws = 100L,
    u_step = 0.6,
    seed = 20260322L
) {
  model_data <- prepare_binary_proxy_data(
    analytic_df,
    outcome_var,
    x_var,
    n_bins
  )
  set.seed(seed + 100000L)
  u_integration_draws <- matrix(
    rnorm(n_u_draws * u_dim),
    nrow = n_u_draws,
    ncol = u_dim
  )

  fit_proxy_chains <- function() {
    cl <- parallel::makePSOCKcluster(nchain)
    on.exit(parallel::stopCluster(cl), add = TRUE)

    parallel::clusterExport(
      cl,
      varlist = c(
        "fit_one_binary_proxy_chain",
        "initialize_proxy_measurement_model",
        "update_proxy_measurement_model",
        "proxy_rtruncnorm",
        "proxy_rmvnorm_positive_last",
        "proxy_measurement_loglik",
        "sample_proxy_u_measurement_mh",
        "proxy_log_probit_likelihood",
        "integrate_categorical_proxy_model",
        "compute_proxy_effects"
      ),
      envir = environment(fit_one_binary_proxy_chain)
    )

    parallel::parLapply(cl, seq_len(nchain), function(chain) {
      fit_one_binary_proxy_chain(
        model_data = model_data,
        population_priors = population_priors,
        burn = burn,
        keep = keep,
        u_dim = u_dim,
        u_integration_draws = u_integration_draws,
        u_step = u_step,
        seed = seed + chain - 1L
      )
    })
  }

  chains <- fit_proxy_chains()
  names(chains) <- paste0("chain_", seq_len(nchain))

  # Every diagnostic matrix is organized as retained iteration by chain, the
  # layout expected by posterior::rhat() and the ESS functions below.
  prr_by_chain <- do.call(cbind, lapply(chains, `[[`, "prr"))
  crr_by_chain <- do.call(cbind, lapply(chains, `[[`, "mean_crr"))
  risk_alt_by_chain <- do.call(cbind, lapply(chains, `[[`, "mean_risk_alt"))
  risk_ref_by_chain <- do.call(cbind, lapply(chains, `[[`, "mean_risk_ref"))
  integrated_by_chain <- lapply(
    colnames(chains[[1]]$mean_integrated_risks),
    function(quantity) do.call(cbind, lapply(
      chains,
      function(chain) chain$mean_integrated_risks[, quantity]
    ))
  )
  names(integrated_by_chain) <- colnames(chains[[1]]$mean_integrated_risks)

  # Keep one named collection so the numerical diagnostics and diagnostic
  # plots in the Quarto document always use exactly the same quantities.
  diagnostic_draws <- c(
    list(
      PRR = prr_by_chain,
      `Mean CRR` = crr_by_chain,
      `Mean alternative risk` = risk_alt_by_chain,
      `Mean reference risk` = risk_ref_by_chain
    ),
    setNames(
      integrated_by_chain,
      c(
        "Mean M(x | x)",
        "Mean M(x | x')",
        "Mean M(x' | x)",
        "Mean M(x' | x')"
      )
    )
  )
  acceptance_by_chain <- do.call(
    cbind,
    lapply(chains, `[[`, "acceptance_rate")
  )
  nominal_acceptance_by_chain <- do.call(
    cbind,
    lapply(chains, `[[`, "nominal_acceptance_rate")
  )
  mean_importance_ess_by_chain <- do.call(
    cbind,
    lapply(chains, `[[`, "mean_importance_ess")
  )
  minimum_importance_ess_by_chain <- do.call(
    cbind,
    lapply(chains, `[[`, "minimum_importance_ess")
  )
  profile_crr_mean <- rowMeans(do.call(
    cbind,
    lapply(chains, `[[`, "profile_crr_mean")
  ))

  # Flattening by chain is appropriate for posterior summaries only; the
  # chain-preserving matrix above remains available for convergence checks.
  prr_draws <- as.vector(prr_by_chain)

  list(
    summary = data.frame(
      predictor = x_var,
      contrast = model_data$contrast,
      posterior_mean = mean(prr_draws),
      posterior_median = median(prr_draws),
      ci_lower = unname(quantile(prr_draws, 0.025)),
      ci_upper = unname(quantile(prr_draws, 0.975))
    ),
    diagnostics = data.frame(
      quantity = names(diagnostic_draws),
      rhat = unname(vapply(diagnostic_draws, posterior::rhat, numeric(1))),
      bulk_ess = unname(vapply(
        diagnostic_draws,
        posterior::ess_bulk,
        numeric(1)
      )),
      tail_ess = unname(vapply(
        diagnostic_draws,
        posterior::ess_tail,
        numeric(1)
      ))
    ),
    posterior = list(
      diagnostic_draws = diagnostic_draws,
      prr = prr_by_chain,
      mean_crr = crr_by_chain,
      mean_risk_alt = risk_alt_by_chain,
      mean_risk_ref = risk_ref_by_chain,
      mean_integrated_risks = integrated_by_chain,
      profile_crr_mean = data.frame(
        id = seq_along(profile_crr_mean),
        posterior_mean_crr = profile_crr_mean
      ),
      acceptance_rate = acceptance_by_chain,
      nominal_acceptance_rate = nominal_acceptance_by_chain,
      mean_importance_ess = mean_importance_ess_by_chain,
      minimum_importance_ess = minimum_importance_ess_by_chain
    ),
    integration_diagnostics = data.frame(
      quantity = c("Mean importance ESS", "Minimum importance ESS"),
      posterior_mean = c(
        mean(mean_importance_ess_by_chain),
        mean(minimum_importance_ess_by_chain)
      ),
      posterior_minimum = c(
        min(mean_importance_ess_by_chain),
        min(minimum_importance_ess_by_chain)
      ),
      n_u_draws = n_u_draws
    ),
    chains = chains,
    settings = list(
      predictor = x_var,
      outcome = outcome_var,
      contrast = model_data$contrast,
      reference = model_data$x_ref,
      alternative = model_data$x_alt,
      z_vars = model_data$z_vars,
      anchor_proxies = names(model_data$measurements)[which(vapply(
        model_data$measurements,
        function(item) item$type == "ordered",
        logical(1)
      ))[seq_len(u_dim)]],
      nchain = nchain,
      burn = burn,
      keep = keep,
      n_bins = n_bins,
      u_dim = u_dim,
      n_u_draws = n_u_draws,
      u_step = u_step,
      seed = seed
    )
  )
}
