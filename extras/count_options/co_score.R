# Functions to score the count-model variants (agent_notes/count_options.md)
# from the compact fits co_fit_model() saves. Everything is computed in R from
# the parameter draws, with each variant's own likelihood; co_check_greta()
# checks that arithmetic against greta's calculate() on the same draws.
#
# Parameter draws are held in one layout for every variant:
#   alpha [D, S], beta [D, P, S], sampling_re [D, M], zeta [D, Z], gamma [D, S],
#   delta [D], disp [D, S] (gamma_nb for NB1 and the hurdle, k for NB2),
#   chain [D]

eps_log <- log(.Machine$double.eps)
xmax_log <- log(.Machine$double.xmax)

clamp_r <- function(
    x,
    lo,
    hi
){
  pmin(
    pmax(x, lo),
    hi
  )
}

# log(1 + exp(z)) without overflow
softplus <- function(z){
  ifelse(
    z > 30,
    z,
    log1p(exp(pmin(z, 30)))
  )
}

# columns name[1,1], name[2,1], ... of a draws matrix, in greta's column-major order
draws_cols <- function(
    m,
    name
){
  m[, grep(paste0("^", name, "\\["), colnames(m)), drop = FALSE]
}

# parameter draws from a saved fit, thinned evenly within chains to about n_draws
co_pars <- function(
    fit,
    n_draws = 1000
){
  n_iter <- nrow(fit$draws[[1]])
  n_chain <- length(fit$draws)
  per_chain <- max(1, min(n_iter, ceiling(n_draws / n_chain)))
  keep <- unique(round(seq(1, n_iter, length.out = per_chain)))
  m <- do.call(
    rbind,
    lapply(fit$draws, function(ch) as.matrix(ch)[keep, , drop = FALSE])
  )
  chain <- rep(seq_len(n_chain), each = length(keep))
  D <- nrow(m)
  S <- length(fit$target_species)
  P <- ncol(fit$x_all)

  beta_raw <- array(draws_cols(m, "beta_raw"), dim = c(D, P, S))
  beta <- sweep(beta_raw, 2, fit$beta_scale, FUN = "*")

  zeta_sd <- if (fit$settings$zeta_sd == "fixed") {
    rep(fit$zeta_regularised_sd, D)
  } else {
    m[, "zeta_sd_par"]
  }

  disp <- switch(
    fit$settings$count_family,
    nb1 = draws_cols(m, "gamma_nb"),
    nb2 = exp(draws_cols(m, "log_k")),
    hurdle_nb1 = exp(draws_cols(m, "log_gamma_nb"))
  )

  list(
    alpha = draws_cols(m, "alpha"),
    beta = beta,
    sampling_re = draws_cols(m, "sampling_re"),
    zeta = draws_cols(m, "zeta_raw") * zeta_sd,
    zeta_sd = zeta_sd,
    gamma = draws_cols(m, "gamma"),
    delta = m[, "delta"],
    disp = disp,
    chain = chain,
    iter = rep(keep, times = n_chain)
  )
}

# the same layout from the values greta's calculate() returned (co_fit_model's check)
co_pars_from_check <- function(
    fit,
    check
){
  d2 <- function(a) matrix(a, nrow = dim(a)[1])
  disp <- switch(
    fit$settings$count_family,
    nb1 = d2(check$gamma_nb),
    nb2 = exp(d2(check$log_k)),
    hurdle_nb1 = d2(check$gamma_nb)
  )
  list(
    alpha = d2(check$alpha),
    beta = check$beta,
    sampling_re = d2(check$sampling_re),
    zeta = d2(check$zeta),
    gamma = d2(check$gamma),
    delta = as.vector(check$delta),
    disp = disp,
    chain = rep(1, dim(check$alpha)[1])
  )
}

# log lambda (offset in, no method effect) for records, [records x D]
log_lambda_rec <- function(
    fit,
    pars,
    recs
){
  D <- nrow(pars$alpha)
  out <- matrix(NA_real_, nrow = nrow(recs), ncol = D)
  for (s in unique(recs$species_id)) {
    i <- which(recs$species_id == s)
    loc <- recs$location_id[i]
    eta <- fit$x_all[loc, , drop = FALSE] %*% t(matrix(pars$beta[, , s], nrow = D))
    out[i, ] <- sweep(eta, 2, pars$alpha[, s], FUN = "+") + fit$log_offset[loc]
  }
  out
}

# Expected values, per-record log-likelihood and (counts) the predictive pmf
# pieces, for records `recs` (rows of fit$records), [records x D] each.
#   count: log_mu (the fitted log mean, log w included), loglik, p0 (P(y = 0)),
#          cdf_y (P(Y <= y)), cdf_ym1 (P(Y <= y - 1)), mean (E[y]); and
#          lp_zt (hurdle: the zero-truncated log pmf of the positives)
#   pa:    logit_p, p (P(present)), loglik
#   pobg:  mu (Poisson mean), loglik
# `weighted`: include M1b's log w on inferred records (as fitted). Scoring
# uses only non-inferred records, where w = 1.
co_eval <- function(
    fit,
    pars,
    recs,
    weighted = TRUE
){
  fam <- fit$settings$count_family
  log_w <- if (weighted && fit$settings$inferred == "weight") {
    log(fit$settings$inferred_weight) * recs$inferred
  } else {
    rep(0, nrow(recs))
  }
  D <- nrow(pars$alpha)
  out <- list()

  ll <- log_lambda_rec(fit, pars, recs)

  is_count <- recs$data_type == "count"
  is_pa <- recs$data_type == "pa"
  is_pobg <- recs$data_type %in% c("po", "bg")

  sre <- function(r) t(pars$sampling_re[, r$sampling_method_id, drop = FALSE])

  # P(present) from log lambda', with the fit's clamp, as cloglog or NB2
  occ_logp <- function(log_ld, species_id){
    if (fam == "nb2") {
      log_k <- t(log(pars$disp[, species_id, drop = FALSE]))
      z <- clamp_r(log_ld - log_k, -700, 700)
      log_u <- log_k + log(softplus(z))
    } else {
      log_u <- log_ld
    }
    lam <- exp(clamp_r(log_u, eps_log, xmax_log))
    list(
      log_p1 = log(-expm1(-lam)),
      log_p0 = -lam,
      logit_p = log1p(-exp(-lam)) + lam
    )
  }

  if (any(is_count)) {
    r <- recs[is_count, ]
    y <- r$n
    w <- log_w[is_count]
    zcol <- match(r$sid, fit$count_sids)
    log_ld <- ll[is_count, , drop = FALSE] + sre(r)
    log_mu <- log_ld + t(pars$zeta[, zcol, drop = FALSE]) + w
    mu <- exp(log_mu)
    disp <- t(pars$disp[, r$species_id, drop = FALSE])
    Y <- matrix(y, nrow = length(y), ncol = D)

    if (fam == "nb1") {
      size <- mu / disp
      prob <- 1 / (1 + disp)
      loglik <- dnbinom(Y, size = size, prob = prob, log = TRUE)
      p0 <- dnbinom(0, size = size, prob = prob)
      cdf_y <- pnbinom(Y, size = size, prob = prob)
      cdf_ym1 <- pnbinom(Y - 1, size = size, prob = prob)
      e_y <- mu
    } else if (fam == "nb2") {
      loglik <- dnbinom(Y, size = disp, mu = mu, log = TRUE)
      p0 <- dnbinom(0, size = disp, mu = mu)
      cdf_y <- pnbinom(Y, size = disp, mu = mu)
      cdf_ym1 <- pnbinom(Y - 1, size = disp, mu = mu)
      e_y <- mu
    } else {
      # hurdle: occurrence on lambda' (log w in), positives ZT-NB1 with parent mean mu
      occ <- occ_logp(log_ld + w, r$species_id)
      size <- mu / disp
      prob <- 1 / (1 + disp)
      log_q0 <- clamp_r(size * log(prob), -700, -1e-12)
      lp_nb <- dnbinom(Y, size = size, prob = prob, log = TRUE)
      lp_zt <- lp_nb - log(-expm1(log_q0))
      pos <- y > 0
      loglik <- occ$log_p0
      loglik[pos, ] <- occ$log_p1[pos, , drop = FALSE] + lp_zt[pos, , drop = FALSE]
      p0 <- exp(occ$log_p0)
      q0 <- exp(log_q0)
      ztcdf <- function(F) pmax(0, (F - q0) / (1 - q0))
      cdf_y <- p0 + (1 - p0) * ztcdf(pnbinom(Y, size = size, prob = prob))
      cdf_ym1 <- ifelse(
        Y == 0,
        0,
        p0 + (1 - p0) * ztcdf(pnbinom(Y - 1, size = size, prob = prob))
      )
      e_y <- (1 - p0) * mu / (1 - q0)
      out$lp_zt <- lp_zt
    }
    out$count <- list(
      recs = r,
      log_mu = log_mu,
      loglik = loglik,
      p0 = p0,
      cdf_y = cdf_y,
      cdf_ym1 = cdf_ym1,
      mean = e_y
    )
  }

  if (any(is_pa)) {
    r <- recs[is_pa, ]
    log_ld <- ll[is_pa, , drop = FALSE] + sre(r) + log_w[is_pa]
    occ <- occ_logp(log_ld, r$species_id)
    loglik <- occ$log_p0
    pres <- r$n == 1
    loglik[pres, ] <- occ$log_p1[pres, , drop = FALSE]
    out$pa <- list(
      recs = r,
      logit_p = occ$logit_p,
      p = exp(occ$log_p1),
      loglik = loglik
    )
  }

  if (any(is_pobg)) {
    r <- recs[is_pobg, ]
    is_bg <- r$data_type == "bg"
    sre_bg <- log(exp(pars$sampling_re) %*% fit$sm_prop[fit$sampling_methods])[, 1]
    mt <- matrix(sre_bg, nrow = nrow(r), ncol = D, byrow = TRUE)
    if (any(!is_bg)) {
      mt[!is_bg, ] <- sre(r[!is_bg, ])
    }
    log_bias <- outer(fit$log_z[r$location_id], pars$delta) +
      t(pars$gamma[, r$species_id, drop = FALSE])
    mu <- exp(ll[is_pobg, , drop = FALSE] + mt + log_bias + log(r$weight))
    out$pobg <- list(
      recs = r,
      mu = mu,
      loglik = dpois(matrix(r$n, nrow = nrow(r), ncol = D), mu, log = TRUE)
    )
  }

  out
}

# Max abs and relative differences between greta's calculate() values (saved
# in fit$check) and the R reconstruction from the same draws
co_check_greta <- function(fit){
  ck <- fit$check
  if (is.null(ck) || !is.null(ck$error)) {
    stop("no greta check in this fit")
  }
  pars <- co_pars_from_check(fit, ck)
  ev <- co_eval(fit, pars, fit$records, weighted = TRUE)
  d2 <- function(a) t(matrix(a, nrow = dim(a)[1]))
  cmp <- function(a, b, what){
    tibble::tibble(
      what = what,
      n = length(a),
      max_abs = max(abs(a - b)),
      max_rel = max(abs(a - b) / pmax(abs(b), 1e-300)),
      n_nonfinite = sum(!is.finite(a))
    )
  }
  res <- list(
    cmp(ev$count$log_mu, d2(ck$log_mu_count), "log_mu_count"),
    cmp(ev$pa$logit_p, d2(ck$logit_prob_pa), "logit_prob_pa"),
    cmp(ev$pobg$mu, d2(ck$po_expected), "po_expected")
  )
  if (!is.null(ck$lp_zt)) {
    pos <- ev$count$recs$n > 0
    res <- c(res, list(cmp(ev$lp_zt[pos, , drop = FALSE], d2(ck$lp_zt), "lp_zt")))
  }
  if (!is.null(ck$lp_nb2)) {
    res <- c(res, list(cmp(ev$count$loglik, d2(ck$lp_nb2), "lp_nb2 (count loglik)")))
  }
  ll_all <- c(ev$count$loglik, ev$pa$loglik, ev$pobg$loglik)
  dplyr::bind_rows(
    res,
    tibble::tibble(
      what = "loglik (all records)",
      n = length(ll_all),
      max_abs = NA_real_,
      max_rel = NA_real_,
      n_nonfinite = sum(!is.finite(ll_all))
    )
  )
}
