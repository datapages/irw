# One author-labelled subscale (>= 6 items) vs an equal-size set of items spread evenly over the table's subscales. Same people and held-out cells.
a <- commandArgs(TRUE); tab <- a[1]; rep <- as.integer(a[2]); out <- sprintf("results/subscale/%s_%d.rds", tab, rep); if (file.exists(out)) quit()
source("code/omni_lib.R"); t0 <- proc.time()[3]; d <- prep(tab); set.seed(rep + sum(utf8ToInt(tab)))
if (nrow(d$train) > 1000) { p <- sample(nrow(d$train), 1000); s <- d$cells[, 1] %in% p; d$cells <- d$cells[s, ]; d$x <- d$x[s]; d$cells[, 1] <- match(d$cells[, 1], p); d$train <- d$train[p, ] }
full <- which(apply(d$train, 2, function(v) length(unique(na.omit(v))) == d$K)); st <- sub("[0-9]+[a-zA-Z]?(_?[rR]([eE][vV])?)?$", "", colnames(d$train)[full]); g <- split(full, st); g <- g[lengths(g) >= 6]; stopifnot(length(g) >= 2)
o <- sample(names(g)); one <- g[[o[(rep - 1) %% length(o) + 1]]]; if (length(one) > 12) one <- sample(one, 12)
q <- lapply(g[o], function(v) v[sample(length(v))]); m <- unlist(lapply(seq_len(max(lengths(q))), function(i) unlist(lapply(q, function(v) if (i <= length(v)) v[i])))); mix <- unname(m[seq_along(one)])
f <- function(it) { s <- d$cells[, 2] %in% it; ce <- d$cells[s, ]; ce[, 2] <- match(ce[, 2], it); fit4(d$train[, it], ce, d$x[s], d$K) }
r <- rbind(cbind(set = "one", f(one)), cbind(set = "mix", f(mix))); saveRDS(cbind(table = tab, rep, stem = o[(rep - 1) %% length(o) + 1], nsub = length(g), r, secs = proc.time()[3] - t0), out)
