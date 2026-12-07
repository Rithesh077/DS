# STA 402C OR Mini Project - Rithesh K R (2440233)
# Ticketless travel as a two-person game.
# Rows = railway (maximiser), columns = passenger (minimiser).

## @knitr build_payoff
# Payoff (Rs to railway per trip). A caught passenger pays fare + penalty.
build_payoff <- function(fare, penalty, short_fare, cost) {
  matrix(c(fare - cost, fare + penalty - cost, fare + penalty - cost,
           fare,        short_fare,            0),
         nrow = 2, byrow = TRUE,
         dimnames = list(Railway   = c("Check", "NoCheck"),
                         Passenger = c("Buy", "Short", "NoTicket")))
}

## @knitr saddle_point
# Saddle point exists when maximin equals minimax.
saddle_point <- function(A) {
  row_mins <- apply(A, 1, min)
  col_maxs <- apply(A, 2, max)
  maximin  <- max(row_mins)
  minimax  <- min(col_maxs)
  list(row_mins = row_mins, col_maxs = col_maxs,
       maximin = maximin, minimax = minimax,
       has_saddle = isTRUE(all.equal(maximin, minimax)),
       row = names(which.max(row_mins)), col = names(which.min(col_maxs)))
}

## @knitr dominance_reduce
# x is dominated by y if x <= y everywhere and x < y somewhere.
is_worse <- function(x, y) all(x <= y) && any(x < y)

# Index of the first dominated row of M, or NA.
find_dominated <- function(M) {
  if (nrow(M) < 2) return(NA)
  for (k in seq_len(nrow(M))) {
    for (i in seq_len(nrow(M))) {
      if (i != k && is_worse(M[k, ], M[i, ])) return(k)
    }
  }
  NA
}

# Remove dominated rows and columns until none are left.
# Columns are checked as rows of -t(A), since the passenger minimises.
dominance_reduce <- function(A) {
  removed <- character(0)
  repeat {
    k <- find_dominated(A)
    if (!is.na(k)) {
      removed <- c(removed, paste0("row:", rownames(A)[k]))
      A <- A[-k, , drop = FALSE]
      next
    }
    k <- find_dominated(-t(A))
    if (!is.na(k)) {
      removed <- c(removed, paste0("col:", colnames(A)[k]))
      A <- A[, -k, drop = FALSE]
      next
    }
    break
  }
  list(A = A, removed = removed)
}

## @knitr solve_2x2
# Closed-form solution of a 2 x 2 game without a saddle point.
solve_2x2 <- function(A) {
  stopifnot(all(dim(A) == 2))
  if (saddle_point(A)$has_saddle) {
    stop("game has a saddle point; use pure strategies")
  }
  D  <- A[1, 1] + A[2, 2] - A[1, 2] - A[2, 1]
  p1 <- (A[2, 2] - A[2, 1]) / D
  q1 <- (A[2, 2] - A[1, 2]) / D
  v  <- (A[1, 1] * A[2, 2] - A[1, 2] * A[2, 1]) / D
  list(p = setNames(c(p1, 1 - p1), rownames(A)),
       q = setNames(c(q1, 1 - q1), colnames(A)), v = v)
}

## @knitr graphical_2xn
# Graphical method for a 2 x n game: maximise the lower envelope of the
# passenger's payoff lines. The maximum is at p = 0, p = 1 or a crossing.
graphical_2xn <- function(A) {
  stopifnot(nrow(A) == 2)
  line_val <- function(p, j) p * A[1, j] + (1 - p) * A[2, j]
  envelope <- function(p) {
    min(sapply(seq_len(ncol(A)), function(j) line_val(p, j)))
  }
  cand <- c(0, 1)
  for (j in 1:(ncol(A) - 1)) for (k in (j + 1):ncol(A)) {
    slope_diff <- (A[1, j] - A[2, j]) - (A[1, k] - A[2, k])
    if (slope_diff != 0) {
      p <- (A[2, k] - A[2, j]) / slope_diff
      if (p >= 0 && p <= 1) cand <- c(cand, p)
    }
  }
  vals   <- sapply(cand, envelope)
  p_star <- cand[which.max(vals)]
  v_star <- max(vals)
  on_env <- sapply(seq_len(ncol(A)),
                   function(j) abs(line_val(p_star, j) - v_star) < 1e-9)
  active <- colnames(A)[on_env]
  list(p = p_star, v = v_star, active = active,
       q = if (length(active) == 2) solve_2x2(A[, active])$q else NULL)
}

## @knitr solve_lp
# LP (simplex) method. Add k so all entries are positive, then
# railway: min sum(x), t(A) x >= 1; passenger: max sum(y), A y <= 1.
solve_lp <- function(A) {
  library(lpSolve)
  k  <- if (min(A) <= 0) 1 - min(A) else 0
  Ak <- A + k
  m  <- nrow(A)
  n  <- ncol(A)
  rail <- lp("min", rep(1, m), t(Ak), rep(">=", n), rep(1, n))
  pass <- lp("max", rep(1, n), Ak,    rep("<=", m), rep(1, m))
  list(p = setNames(rail$solution / sum(rail$solution), rownames(A)),
       q = setNames(pass$solution / sum(pass$solution), colnames(A)),
       v = 1 / sum(rail$solution) - k,
       k = k, x = rail$solution, y = pass$solution,
       status = c(railway = rail$status, passenger = pass$status))
}
