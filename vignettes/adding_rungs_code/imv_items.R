# Item-by-item omega_c and omega_t, weighted by held-out responses: imv_by_item() as in poly_ladder_helpers.R
imv_by_item <- function(x, item, P0, P1, K) { its <- unique(item)
  one <- function(f, i) tryCatch(suppressWarnings(as.numeric(f(x[i], P0[i, , drop = FALSE], P1[i, , drop = FALSE], K = K))), error = function(e) NA_real_)
  m <- t(sapply(its, function(j) { i <- item == j; c(sum(i), one(imv::imv_c, i), one(imv::imv_t, i)) }))
  w <- function(v) { ok <- !is.na(v); sum(m[ok, 1] * v[ok]) / sum(m[ok, 1]) }; c(omega_c = w(m[, 2]), omega_t = w(m[, 3])) }
