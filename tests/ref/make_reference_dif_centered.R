clamp <- function(x, lo, hi) pmin(pmax(x, lo), hi)
# Referensi tambahan: regresi logistik DIF dengan variabel matching dipusatkan (match_c).
# Jalankan dari folder utama: LANG=C.UTF-8 Rscript tests/ref/make_reference_dif_centered.R > tests/ref/reference_dif_centered.json
src <- readLines("tests/ref/app_shiny_v2.0.0.R")
a <- grep("^fmt_p <- function", src); b <- grep("^SHARE_INPUTS <- c\\(", src) - 5
eval(parse(text = src[a:b]))
out <- list()
for (cfg in list(list(600,19,1.4,0,0.5,0,0,606), list(400,9,1.0,0.5,-1,0.6,0.5,11))) {
  sim <- simulate_dif_test(n_per_group = cfg[[1]], n_anchor = cfg[[2]], a = cfg[[3]], b = cfg[[4]], delta_b = cfg[[5]], delta_a = cfg[[6]], focal_theta_mean = cfg[[7]], seed = cfg[[8]])
  d <- sim$data
  for (m in c("rest","total","theta")) {
    mv <- dif_matching_variable(d, m)
    match_c <- mv - mean(mv)
    co <- summary(glm(d$studied ~ match_c * d$group, family = binomial()))$coefficients
    out[[length(out)+1]] <- list(cfg = unlist(cfg), method = m, est = unname(co[,1]), se = unname(co[,2]), p = unname(co[,4]))
  }
}
cat(jsonlite::toJSON(out, digits = NA, auto_unbox = TRUE))
