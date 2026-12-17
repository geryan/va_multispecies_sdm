# co_fit_model(): the multispecies point-process model of
# R/fit_model_multispecies_pp_count.R with switches for the count-model options
# compared in agent_notes/count_options.md. With the defaults it is that model
# (M0). The pipeline's function is not touched.
#
# Switches (each variant changes one):
#   inferred      "keep" (M0); "drop" (M1a: every inferred record dropped);
#                 "weight" (M1b: each inferred record's log-likelihood times
#                 `inferred_weight`; see below)
#   zeta_sd       "fixed" (M0: SD 0.1); "estimated" (M2: zeta_sd ~ N+(0, 1),
#                 zeta = zeta_raw * zeta_sd, non-centred as now)
#   count_family  "nb1" (M0); "nb2" (M3: NB2 counts and the matching PA link);
#                 "hurdle_nb1" (M4: occurrence by the PA link, positives by a
#                 zero-truncated NB1; log gamma ~ N(3, 2))
#
# M1b weights. Every inferred record is a zero (an inferred absence or an
# inferred zero count), and under both M0 likelihoods log P(0) is linear in the
# mean: cloglog PA, log P(0) = -lambda'; NB1, log P(0) = -(mu / gamma) log(1 +
# gamma) with gamma fixed per species. So w * log P(0 | mean) = log P(0 | w *
# mean), exactly: adding log(w) to an inferred record's log mean gives it
# weight w. No custom density is needed.
#
# M4 positives. greta has no truncated discrete distributions, so the
# zero-truncated NB1 log pmf, lp <= 0, enters by the "zeros trick": a zero
# observed from Poisson(-lp + eps) has log density lp - eps, eps a constant.
#
# Output: not the whole environment (as model_fit saves) but what the
# comparison needs: plain coda draws, the design, the records and the settings.
# `check_draws` > 0 also runs greta::calculate() on the expected values (and
# M4's truncated log pmf) at that many draws, to check the R reconstruction.
co_fit_model <- function(
    model_data_spatial,
    target_covariate_names,
    target_species,
    bioregion_names,
    output_file,
    inferred = c("keep", "drop", "weight"),
    inferred_weight = 0.1,
    zeta_sd = c("fixed", "estimated"),
    zeta_sd_prior_sd = 1,
    count_family = c("nb1", "nb2", "hurdle_nb1"),
    log_k_prior = c(-2, 2),
    hurdle_log_gamma_prior = c(3, 2),
    n_burnin = 50,
    n_samples = 100,
    n_chains = 4,
    n_cores = NULL,
    seed = NULL,
    Lmin = 5,
    Lmax = 60,
    check_draws = 0,
    initial_values = NULL
){

  inferred <- match.arg(inferred)
  zeta_sd <- match.arg(zeta_sd)
  count_family <- match.arg(count_family)
  # the M1b weighting is exact only where log P(0) is linear in the mean,
  # which NB2's is not
  if (inferred == "weight" && count_family == "nb2") {
    stop("inferred = \"weight\" is not valid with count_family = \"nb2\"")
  }

  timing <- list(start = Sys.time())

  if (!is.null(seed)) {
    set.seed(seed)
    tensorflow::set_random_seed(seed)
  }

  # a stable key for every input row, so fits on different data can be lined up
  model_data_spatial <- model_data_spatial |>
    mutate(row_id = row_number())

  if (inferred == "drop") {
    model_data_spatial <- model_data_spatial |>
      filter(
        data_type == "bg" | !inferred
      )
  }

  distinct_idx <- model_data_spatial |>
    mutate(rn = row_number(), .before = species) |>
    group_by(
      latitude,
      longitude,
      model_date
    ) |>
    mutate(rnsp = row_number(), .before = species) |>
    ungroup() |>
    filter(rnsp == 1) |>
    pull(rn)

  distinct_coords <- model_data_spatial[distinct_idx, c("latitude", "longitude", "model_date")]

  log_offset_vals <- log(model_data_spatial$offset[distinct_idx])
  log_offset <- as_data(as.matrix(log_offset_vals))

  x <- model_data_spatial[distinct_idx, ] |>
    as_tibble() |>
    select(all_of(target_covariate_names)) |>
    as.matrix()

  x_bioregion <- model_data_spatial[distinct_idx, ] |>
    as_tibble() |>
    select(all_of(bioregion_names)) |>
    as.matrix()

  z_vals <- model_data_spatial$travel_time[distinct_idx]
  z <- as_data(as.matrix(z_vals))

  n_pixel <- nrow(x)
  n_cov_abund <- ncol(x)
  n_cov_bias <- 1
  n_species <- length(target_species)

  sm_freq <- table(na.omit(model_data_spatial$sampling_method)) |>
    as.matrix()
  sm_prop <- sm_freq / sum(sm_freq)
  sampling_methods <- row.names(sm_prop)
  n_sampling_methods <- length(sampling_methods)

  model_data_spatial_bg <- model_data_spatial |>
    mutate(
      sampling_method_id = match(sampling_method, sampling_methods)
    )

  stopifnot(
    !anyNA(model_data_spatial_bg$sampling_method_id[model_data_spatial_bg$data_type != "bg"]),
    setequal(unique(na.omit(model_data_spatial$species)), target_species)
  )

  bg_data <- model_data_spatial_bg |>
    filter(data_type == "bg") |>
    select(-species) |>
    expand_grid(species = target_species) |>
    select(species, everything())

  unique_locatenate <- distinct_coords |>
    mutate(
      locatenate = paste(
        latitude,
        longitude,
        model_date
      )
    ) |>
    pull(locatenate)

  model_data <- bind_rows(
    model_data_spatial_bg |>
      filter(data_type != "bg"),
    bg_data
  ) |>
    mutate(
      locatenate = paste(
        latitude,
        longitude,
        model_date
      ),
      location_id = match(locatenate, unique_locatenate),
      species_id = match(species, target_species),
      sid = factor(source_id) |>
        as.numeric(),
      sid = ifelse(
        is.na(sid),
        max(sid, na.rm = TRUE) + 1,
        sid
      ),
      inferred = !is.na(inferred) & inferred
    ) |>
    select(-locatenate)

  ########### priors and linear predictor (as fit_model_multispecies_pp_count())
  intercept_sd <- sqrt(1 / 1e-2)
  beta_sd <- sqrt(1 / 0.1)

  alpha_mean <- normal(0, intercept_sd)
  alpha_sd <- normal(0, 1, truncation = c(0, Inf))
  alpha <- normal(alpha_mean, alpha_sd, dim = n_species)

  x_interactions <- make_designmat_interactions(x, x_bioregion)
  x_all <- cbind(x, x_interactions)
  n_cov_abund_all <- ncol(x_all)

  beta_regularised_sd <- 0.1
  beta_raw <- normal(0, 1, dim = c(n_cov_abund_all, n_species))
  n_cov_other <- n_cov_abund_all - n_cov_abund
  beta_scale <- c(rep(beta_sd, n_cov_abund),
                  rep(beta_regularised_sd, n_cov_other))
  beta <- sweep(beta_raw, 1, beta_scale, FUN = "*")
  x_beta_species <- x_all %*% beta

  log_lambda_larval_habitat <- sweep(x_beta_species, 2, alpha, FUN = "+")

  delta_sd <- 0.5
  gamma_mean <- normal(0, 10)
  gamma_sd <- normal(0, 1, truncation = c(0, Inf))
  gamma <- normal(gamma_mean, gamma_sd, dim = n_species)
  delta <- normal(1, delta_sd, dim = n_cov_bias, truncation = c(0, Inf))

  count_sids <- model_data |>
    filter(data_type == "count") |>
    pull(sid) |>
    unique() |>
    sort()
  n_zeta <- length(count_sids)

  zeta_raw <- normal(0, 1, dim = n_zeta)
  if (zeta_sd == "fixed") {
    zeta_regularised_sd <- 0.1
    zeta <- zeta_raw * zeta_regularised_sd
  } else {
    zeta_regularised_sd <- NA_real_
    zeta_sd_par <- normal(0, zeta_sd_prior_sd, truncation = c(0, Inf))
    zeta <- zeta_raw * zeta_sd_par
  }

  log_lambda <- sweep(log_lambda_larval_habitat, 1, log_offset, "+")

  log_bias_coef <- sweep(zeros(n_pixel, n_species), 1, log(z) %*% delta, FUN = "+")
  log_bias <- sweep(log_bias_coef, 2, gamma, FUN = "+")

  sampling_re_sd <- normal(0, 1, truncation = c(0, Inf))
  sampling_re <- normal(0, sampling_re_sd, dim = n_sampling_methods)

  ########## indices
  count_rows <- model_data |>
    filter(data_type == "count")
  pa_rows <- model_data |>
    filter(data_type == "pa")
  pobg_rows <- model_data |>
    filter(data_type %in% c("po", "bg"))

  count_loc_sp <- as.matrix(count_rows[, c("location_id", "species_id")])
  pa_loc_sp <- as.matrix(pa_rows[, c("location_id", "species_id")])
  pobg_loc_sp <- as.matrix(pobg_rows[, c("location_id", "species_id")])

  # M1b: log(w) on inferred rows' log mean, 0 elsewhere
  log_w_count <- if (inferred == "weight") log(inferred_weight) * count_rows$inferred else rep(0, nrow(count_rows))
  log_w_pa <- if (inferred == "weight") log(inferred_weight) * pa_rows$inferred else rep(0, nrow(pa_rows))

  ##### count likelihood
  zeta_idx_count <- match(count_rows$sid, count_sids)
  species_index <- count_rows$species_id

  # log lambda' = log lambda + method effect, as the PA records see it
  log_lambda_dash_count <- log_lambda[count_loc_sp] +
    sampling_re[count_rows$sampling_method_id]
  log_mu_count <- log_lambda_dash_count +
    zeta[zeta_idx_count] +
    log_w_count
  mu <- exp(log_mu_count)

  p_theta <- 0.05
  v_theta <- 1 + 1
  theta <- -log(p_theta) / (v_theta - 1)

  y_count <- count_rows$n
  pos <- which(y_count > 0)

  if (count_family == "nb1") {

    gamma_nb <- exponential(theta, dim = n_species)
    size_vec <- mu / gamma_nb[species_index]
    prob_vec <- size_vec / (size_vec + mu)
    count_data_response <- as_data(y_count)
    distribution(count_data_response) <- negative_binomial(size_vec, prob_vec)

  } else if (count_family == "nb2") {

    # NB2: var = mu + mu^2 / k, k per species. prob = k / (k + mu)
    log_k <- normal(log_k_prior[1], log_k_prior[2], dim = n_species)
    k <- exp(log_k)
    # The log pmf is written out in log space and enters by the zeros trick:
    # greta's negative_binomial() takes prob = k / (k + mu), and once mu / k
    # passes ~1e16 (NB2's level is e^10 or more above M0's) 1 - prob rounds to
    # 1 and the log density to -Inf.
    #   log p(y) = lgamma(y + k) - lgamma(k) - lgamma(y + 1)
    #              - k log(1 + mu / k) - y log(1 + k / mu)
    log_k_vec <- log_k[species_index]
    k_vec <- exp(log_k_vec)
    lp_nb2 <- lgamma(y_count + k_vec) - lgamma(k_vec) - lgamma(y_count + 1) -
      k_vec * log1pe(log_mu_count - log_k_vec) -
      y_count * log1pe(log_k_vec - log_mu_count)
    count_zeros <- as_data(rep(0, length(y_count)))
    distribution(count_zeros) <- poisson(1e-8 - lp_nb2)

  } else {

    # hurdle: every count record's occurrence (y > 0) by the PA link on
    # lambda' (no zeta), then the positives by a zero-truncated NB1 with mean
    # parameter mu = lambda' e^zeta
    # gamma free of the Exp(theta) prior, which the positives alone push
    # against (cheap check: gamma 38 to 7,590): log gamma ~ N(3, 2)
    log_gamma_nb <- normal(
      hurdle_log_gamma_prior[1],
      hurdle_log_gamma_prior[2],
      dim = n_species
    )
    gamma_nb <- exp(log_gamma_nb)
    occ_response <- as_data(as.integer(y_count > 0))
    log_lambda_dash_occ <- log_lambda_dash_count + log_w_count
    distribution(occ_response) <- bernoulli(ilogit(logit_icloglog(log_lambda_dash_occ)))

    g_pos <- gamma_nb[species_index[pos]]
    mu_pos <- mu[pos]
    y_pos <- y_count[pos]
    r_pos <- mu_pos / g_pos
    log_prob <- -log1p(g_pos)
    log_1mprob <- log(g_pos) + log_prob
    lp_nb1 <- lgamma(y_pos + r_pos) - lgamma(r_pos) - lgamma(y_pos + 1) +
      r_pos * log_prob + y_pos * log_1mprob
    # log(1 - P(0)), P(0) = exp(r log prob); clamped away from log(0)
    log_p0 <- r_pos * log_prob
    log_p0 <- clamp(log_p0, min = -700, max = -1e-12)
    lp_zt <- lp_nb1 - log(-expm1(log_p0))
    zt_zeros <- as_data(rep(0, length(pos)))
    distribution(zt_zeros) <- poisson(1e-8 - lp_zt)

  }

  ##### PA likelihood
  log_lambda_dash_pa <- log_lambda[pa_loc_sp] +
    sampling_re[pa_rows$sampling_method_id] +
    log_w_pa

  if (count_family == "nb2") {
    # P(present) = 1 - (1 + lambda'/k)^-k = 1 - exp(-u), u = k log(1 + lambda'/k),
    # so logit P = logit_icloglog(log u), as M0 with log lambda' -> log u
    z_pa <- clamp(log_lambda_dash_pa - log_k[pa_rows$species_id], min = -700, max = 700)
    log_u_pa <- log_k[pa_rows$species_id] + log(log1pe(z_pa))
    logit_prob_pa <- logit_icloglog(log_u_pa)
  } else {
    logit_prob_pa <- logit_icloglog(log_lambda_dash_pa)
  }
  pa_data_response <- as_data(pa_rows$n)
  distribution(pa_data_response) <- bernoulli(ilogit(logit_prob_pa))

  #### PO / bg likelihood (unchanged)
  area_pobg <- as_data(pobg_rows$weight)
  po_data_response <- as_data(pobg_rows$n)
  log_bias_obs_pobg <- log_bias[pobg_loc_sp]
  sampling_re_bg <- log(
    sum(
      as.numeric(sm_prop) * exp(sampling_re)
    )
  )
  pobg_is_bg <- pobg_rows$data_type == "bg"
  pobg_sampling_idx <- ifelse(
    pobg_is_bg,
    n_sampling_methods + 1,
    pobg_rows$sampling_method_id
  )
  log_lambda_obs_pobg <- log_lambda[pobg_loc_sp] +
    rbind(
      sampling_re,
      sampling_re_bg
    )[pobg_sampling_idx]
  po_expected <- exp(
    log_lambda_obs_pobg +
      log_bias_obs_pobg +
      log(area_pobg)
  )
  distribution(po_data_response) <- poisson(po_expected)

  ####### model
  traced_names <- c("alpha_mean", "alpha_sd", "alpha",
                    "gamma_mean", "gamma_sd", "gamma",
                    "delta",
                    "beta_raw",
                    "zeta_raw",
                    "sampling_re", "sampling_re_sd",
                    if (zeta_sd == "estimated") "zeta_sd_par",
                    switch(count_family,
                           nb1 = "gamma_nb",
                           nb2 = "log_k",
                           hurdle_nb1 = "log_gamma_nb"))
  # greta names traced arrays by their symbols in the call
  m <- eval(
    as.call(
      c(
        quote(model),
        lapply(traced_names, as.name)
      )
    )
  )

  timing$model_built <- Sys.time()

  draws <- greta::mcmc(
    m,
    warmup = n_burnin,
    sampler = hmc(Lmin = Lmin, Lmax = Lmax),
    n_samples = n_samples,
    chains = n_chains,
    n_cores = n_cores,
    initial_values = if (is.null(initial_values)) initials() else initial_values
  )

  timing$mcmc_end <- Sys.time()

  ####### save at once, so nothing after sampling can lose the fit
  plain_draws <- coda::as.mcmc.list(
    lapply(
      draws,
      function(ch) coda::mcmc(as.matrix(ch))
    )
  )

  out <- list(
    settings = list(
      inferred = inferred,
      inferred_weight = inferred_weight,
      zeta_sd = zeta_sd,
      zeta_sd_prior_sd = zeta_sd_prior_sd,
      count_family = count_family,
      log_k_prior = log_k_prior,
      hurdle_log_gamma_prior = hurdle_log_gamma_prior,
      n_burnin = n_burnin,
      n_samples = n_samples,
      n_chains = n_chains,
      n_cores = n_cores,
      seed = seed,
      Lmin = Lmin,
      Lmax = Lmax,
      theta = theta,
      initial_values = !is.null(initial_values)
    ),
    timing = timing,
    draws = plain_draws,
    target_species = target_species,
    target_covariate_names = target_covariate_names,
    bioregion_names = bioregion_names,
    sampling_methods = sampling_methods,
    sm_prop = stats::setNames(as.numeric(sm_prop), sampling_methods),
    count_sids = count_sids,
    sid_lookup = model_data |>
      distinct(source_id, sid),
    beta_scale = beta_scale,
    zeta_regularised_sd = zeta_regularised_sd,
    x_all = x_all,
    log_offset = log_offset_vals,
    log_z = log(z_vals),
    loc_key = unique_locatenate,
    records = model_data |>
      select(
        any_of(
          c("row_id", "data_type", "species", "species_id", "location_id",
            "sampling_method", "sampling_method_id", "source_id", "sid",
            "n", "inferred", "weight", "study_months")
        )
      ),
    check = NULL
  )

  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(out, output_file)
  message("draws saved ", format(Sys.time()))

  # optional check of the R reconstruction against greta: the parameters and
  # the expected values in one calculate() call, so they come from the same
  # draws. A failure here is reported, and the saved fit is kept
  if (check_draws > 0) {
    out$check <- tryCatch(
      do.call(
        calculate,
        c(
          # named, since calculate() names unnamed targets by deparsing them
          list(alpha = alpha, beta = beta, sampling_re = sampling_re,
               zeta = zeta, gamma = gamma, delta = delta,
               log_mu_count = log_mu_count, logit_prob_pa = logit_prob_pa,
               po_expected = po_expected),
          if (count_family == "nb2") list(log_k = log_k) else list(gamma_nb = gamma_nb),
          if (count_family == "hurdle_nb1") list(lp_zt = lp_zt) else list(),
          if (count_family == "nb2") list(lp_nb2 = lp_nb2) else list(),
          list(values = draws, nsim = check_draws)
        )
      ),
      error = function(e) {
        message("check failed: ", conditionMessage(e))
        list(error = conditionMessage(e))
      }
    )
    out$timing$saved <- Sys.time()
    saveRDS(out, output_file)
  }

  output_file

}

# Per-chain starting values (agent_notes/count_options.md, "Starting values").
# The same rule for every variant: alpha at `alpha0` (the full fit's posterior
# mean plus the variant's level shift from the cheap check) + N(0, 1) per
# chain, alpha_mean and alpha_sd from those; beta_raw at `beta_raw0` + N(0,
# 0.5); the dispersion at `disp0` (natural scale) times exp(N(0, 0.5)); the
# bias intercept gamma at `gamma0` (the full fit's, minus the same level
# shift, so presence-only means start where the full fit's are) + N(0, 0.5);
# delta at `delta0` times exp(N(0, 0.2)); sampling_re at `sampling_re0` +
# N(0, 0.2); where zeta's SD is estimated (M2), zeta_sd_par at `zeta_sd0`
# (M0's fixed 0.1) times exp(N(0, 0.2)), drawn last so the other values are
# the same as without it.
# Starting values change where the chains start, not the model.
co_initials <- function(
    alpha0,
    beta_raw0,
    disp0,
    gamma0,
    delta0,
    sampling_re0,
    count_family,
    n_chains,
    seed = 1,
    zeta_sd0 = NULL
){
  set.seed(seed)
  lapply(
    seq_len(n_chains),
    function(i){
      alpha <- alpha0 + rnorm(length(alpha0), 0, 1)
      log_disp <- log(disp0) + rnorm(length(disp0), 0, 0.5)
      gamma <- gamma0 + rnorm(length(gamma0), 0, 0.5)
      vals <- list(
        gamma = gamma,
        gamma_mean = mean(gamma),
        gamma_sd = sd(gamma),
        delta = delta0 * exp(rnorm(1, 0, 0.2)),
        sampling_re = sampling_re0 + rnorm(length(sampling_re0), 0, 0.2),
        alpha = alpha,
        alpha_mean = mean(alpha),
        alpha_sd = sd(alpha),
        beta_raw = beta_raw0 + matrix(
          rnorm(length(beta_raw0), 0, 0.5),
          nrow = nrow(beta_raw0)
        )
      )
      vals[[switch(count_family, nb1 = "gamma_nb", nb2 = "log_k", hurdle_nb1 = "log_gamma_nb")]] <-
        if (count_family == "nb1") exp(log_disp) else log_disp
      if (!is.null(zeta_sd0)) {
        vals$zeta_sd_par <- zeta_sd0 * exp(rnorm(1, 0, 0.2))
      }
      do.call(initials, vals)
    }
  )
}
