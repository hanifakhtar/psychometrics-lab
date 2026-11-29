# ============================================================
# Data rujukan dari app.R (Psychometrics Learning Lab Shiny v2.0.0)
# untuk menguji versi JavaScript.
#   Rscript tests/ref/make_reference.R tests/ref/app_shiny_v2.0.0.R
# Memerlukan paket lavaan dan jsonlite.
# ============================================================
args <- commandArgs(trailingOnly = TRUE)
app_path <- if (length(args)) args[1] else "app.R"
src <- readLines(app_path, encoding = "UTF-8")
grab <- function(from_pat, to_pat, offset = -1) {
  a <- grep(from_pat, src)[1]; b <- grep(to_pat, src)[1] + offset
  src[a:b]
}
code <- c(src[grep("^`%\\|\\|%` <- function", src)], src[grep("^clamp <- function", src)],
          grab("^fmt_p <- function", "^SHARE_INPUTS <- c\\(", -5),
          grab("^  stepwise_review <- function", "^  sc_analysis <- reactive", -1))
eval(parse(text = code, encoding = "UTF-8"))
suppressMessages({ library(jsonlite); library(lavaan) })
out <- list()

# ---- A. reliability ----
rel_cfg <- list(
  list(n = 400, k = 12, loading = .65, reverse = 0, bad = 1, seed = 1234),
  list(n = 300, k = 8, loading = .50, reverse = 2, bad = 0, seed = 7),
  list(n = 1000, k = 25, loading = .80, reverse = 3, bad = 4, seed = 99),
  list(n = 150, k = 4, loading = .30, reverse = 0, bad = 2, seed = 5)
)
out$rel <- lapply(rel_cfg, function(cf) {
  s <- simulate_likert_scale(cf$n, cf$k, cf$loading, cf$reverse, cf$bad, cf$seed)
  dat <- s$data; a <- cronbach_alpha(dat); tot <- rowSums(dat)
  cv <- alpha_length_curve(dat, n_perm = 120, seed = cf$seed)
  list(cfg = cf, first = unname(as.list(dat[1:3, ])), colsum = unname(colSums(dat)), loadings = s$loadings,
       alpha = a, ci = unname(alpha_feldt_ci(a, nrow(dat), ncol(dat))), omega = omega_total(dat),
       sem = sd(tot) * sqrt(max(1 - a, 0)), mean_r = mean_interitem_correlation(dat),
       sb = spearman_brown(a, 2), items = item_analysis(dat), curve = cv)
})

# ---- B. factor analysis ----
fa_cfg <- list(
  list(n = 500, nf = 2, ipf = 5, loading = .70, cross = .10, fr = .30, seed = 444),
  list(n = 800, nf = 3, ipf = 4, loading = .60, cross = .25, fr = .50, seed = 12),
  list(n = 300, nf = 1, ipf = 6, loading = .50, cross = 0, fr = 0, seed = 3),
  list(n = 1000, nf = 4, ipf = 6, loading = .80, cross = .35, fr = .60, seed = 21),
  list(n = 400, nf = 2, ipf = 3, loading = .40, cross = .05, fr = .20, seed = 8)
)
out$fa <- lapply(fa_cfg, function(cf) {
  z <- factor_sim(cf$n, cf$nf, cf$ipf, cf$loading, cf$cross, cf$fr, cf$seed)
  d <- z$data
  obs <- eigen(cor(d), symmetric = TRUE, only.values = TRUE)$values
  rnd <- parallel_random_eigen(nrow(d), ncol(d), reps = 80, seed = cf$seed + 1)
  rot <- if (cf$nf > 1) "promax" else "none"
  fit <- factanal(d, factors = cf$nf, rotation = rot, scores = "none")
  list(cfg = cf, x11 = d[1, 1], colmeans = unname(colMeans(d)), communality = z$communality, rescaled = z$rescaled,
       obs = obs, rnd = rnd, retain = parallel_retain(obs, rnd),
       loadings = unname(unclass(fit$loadings)), uniq = unname(fit$uniquenesses))
})

# ---- C. DIF ----
dif_cfg <- list(
  list(n_per_group = 600, n_anchor = 19, a = 1.4, b = 0, delta_a = 0, delta_b = .5, focal_theta_mean = 0, seed = 606),
  list(n_per_group = 300, n_anchor = 9, a = 0.8, b = 1.2, delta_a = .6, delta_b = 0, focal_theta_mean = -.7, seed = 11),
  list(n_per_group = 1000, n_anchor = 29, a = 2.0, b = -1, delta_a = -.5, delta_b = -.8, focal_theta_mean = .4, seed = 77)
)
out$dif <- lapply(dif_cfg, function(cf) {
  z <- do.call(simulate_dif_test, cf)
  res <- lapply(c("theta", "total", "rest"), function(m) {
    mv <- dif_matching_variable(z$data, m)
    lg <- dif_logistic(z$data, m)
    st <- dif_strata(mv, m)
    mh <- mantel_haenszel(z$data$studied, z$data$group, st)
    st8 <- dif_strata(mv, m, n_bins = 8)
    list(method = m, coef = lg$table, mh = mh, levels8 = levels(st8),
         counts8 = as.integer(table(st8)))
  })
  list(cfg = cf, studied_sum = sum(z$data$studied), rest_sum = sum(z$data$rest), theta1 = z$data$theta[1:3], res = res)
})

# ---- D. validity ----
val_cfg <- list(
  list(n = 1200, rho_true = .50, rel_x = .80, rel_y = .70, select_top_pct = 100, seed = 2026),
  list(n = 3000, rho_true = .70, rel_x = .60, rel_y = .90, select_top_pct = 30, seed = 5),
  list(n = 500, rho_true = .20, rel_x = .95, rel_y = .40, select_top_pct = 10, seed = 91)
)
out$val <- lapply(val_cfg, function(cf) {
  z <- do.call(simulate_validity, cf)
  z$data <- NULL
  z
})

# ---- E. scale development ----
sc_cfg <- list(
  list(n = 400, k = 20, loading = .60, bad = 3, reverse = 2, cut = .30, seed = 777),
  list(n = 200, k = 10, loading = .45, bad = 4, reverse = 0, cut = .40, seed = 31),
  list(n = 800, k = 40, loading = .75, bad = 8, reverse = 6, cut = .20, seed = 2)
)
out$sc <- lapply(sc_cfg, function(cf) {
  s <- simulate_likert_scale(cf$n, cf$k, cf$loading, cf$reverse, cf$bad, cf$seed)
  st <- stepwise_review(s$data, cf$cut)
  list(cfg = cf, table = st$table, keep = st$keep)
})

# ---- F. IRT ----
items <- list(list(a = 1.2, b = -1, c = .15, d = .92, steps = c(-1.2, .1, 1.4)),
              list(a = 0.7, b = .5, c = 0, d = 1, steps = c(.8, -.3, -.5)),
              list(a = 2.1, b = 1.8, c = .25, d = .97, steps = c(-.4, .4, 1.1)))
thetas <- c(-3.2, -1, 0, .37, 2.5)
out$irt <- list()
for (m in c("Rasch", "2PL", "3PL", "4PL", "RSM", "PCM", "GRM")) for (i in seq_along(items)) for (th in thetas) {
  it <- items[[i]]
  if (m == "GRM") it$steps <- prepare_step_deviations(paste(it$steps, collapse = ","), 4, ordered = TRUE)$values
  if (m == "PCM") it$steps <- prepare_step_deviations(paste(it$steps, collapse = ","), 4, ordered = FALSE)$values
  cs <- if (m == "RSM") c(-1.5, .2, 1.3) - mean(c(-1.5, .2, 1.3)) else NULL
  out$irt[[length(out$irt) + 1]] <- list(model = m, item = i, theta = th,
    probs = unname(item_probability_matrix(th, it, m, cs)[1, ]),
    info = item_information_general(th, it, m, cs)[1], expected = item_expected_score(th, it, m, cs)[1])
}
out$steps <- lapply(c("-1, 0, 1", "1 2 3", "0.5; -1; 2", "1,2", "a,b,c", "-1.5, -0.5, 0.5, 1.5"), function(x)
  list(input = x, ncat = if (grepl("1.5", x)) 5 else 4,
       val = prepare_step_deviations(x, if (grepl("1.5", x)) 5 else 4, ordered = TRUE)$values,
       fmt = format_step_deviations(prepare_step_deviations(x, if (grepl("1.5", x)) 5 else 4, ordered = TRUE)$values)))
out$defsteps <- lapply(3:6, function(k) format_step_deviations(default_step_deviations(k)))

# ---- G. fungsi kecil ----
out$qf <- lapply(list(c(.975, 399, 4389), c(.025, 399, 4389), c(.975, 99, 297), c(.025, 1499, 43471), c(.975, 149, 447)),
                 function(v) list(p = v[1], d1 = v[2], d2 = v[3], q = qf(v[1], v[2], v[3])))
out$fmtg <- lapply(c(0.123456, -0.8412, 7, 12.5, 1234.5, 0.000123, -1e-5, 100), function(x)
  list(x = x, g3 = formatC(x, digits = 3, width = 1L), g4 = formatC(x, digits = 4, width = 1L)))

writeLines(toJSON(out, auto_unbox = TRUE, digits = NA, null = "null", na = "null"), "tests/ref/reference.json")
cat("reference.json ditulis\n")
