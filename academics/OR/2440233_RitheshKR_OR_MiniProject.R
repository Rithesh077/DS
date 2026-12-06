# STA 402C OR Mini Project - Rithesh K R (2440233)
# Solves the ticketless-travel game and builds the report tables and plots.
source("game_solvers.R")
library(lpSolve)
library(knitr)
par_tab <- read.csv("data/parameters.csv")
drives  <- read.csv("data/ticket_checking_drives.csv")
val <- setNames(par_tab$value, par_tab$symbol)
F_    <- val[["F"]]
fs    <- val[["f_s"]]
c_    <- val[["c"]]
P_old <- val[["P_old"]]
P_new <- val[["P_new"]]
A_new <- build_payoff(F_, P_new, fs, c_)
A_old <- build_payoff(F_, P_old, fs, c_)
sol_new <- solve_2x2(dominance_reduce(A_new)$A)
sol_old <- solve_2x2(dominance_reduce(A_old)$A)
pct <- function(x, d = 2) formatC(100 * x, format = "f", digits = d)
rs  <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")

cap_graph <- paste(
  "Graphical method: expected payoff to the railway for each",
  "passenger strategy against the checking probability $p$. The",
  "railway maximises the lower envelope (thick line)."
)
cap_penalty <- paste(
  "Optimal checking probability and equilibrium ticketless",
  "share as the penalty changes (F = Rs 30, c = Rs 5). Dashed",
  "lines mark the old and new penalty."
)

d <- drives
d$avg <- d$fine_rs / d$cases
out <- data.frame(Period = d$period,
                  Scope = c("Whole division", "Special drive", "Special drive"),
                  Cases = format(d$cases, big.mark = ","),
                  `Fines (Rs lakh)` = rs(d$fine_rs / 1e5),
                  `Rs per case` = rs(d$avg, 0),
                  `Min. penalty` = d$penalty_regime, check.names = FALSE)
cap <- "\\label{tab:drives}Ticket checking results, SWR Bengaluru Division"
print(kable(out, format = "latex", booktabs = TRUE, align = "llrrrr",
            linesep = "", caption = cap))

p <- par_tab[, c("parameter", "symbol", "value")]
names(p) <- c("Parameter", "Symbol", "Value (Rs)")
p$Symbol <- c("$F$", "$f_s$", "$P_{old}$", "$P_{new}$", "$c$")
print(kable(p, format = "latex", booktabs = TRUE, escape = FALSE,
            caption = "\\label{tab:params}Model parameters"))


A <- build_payoff(fare = 30, penalty = 500, short_fare = 10, cost = 5)
A


sp <- saddle_point(A)
sp[c("maximin", "minimax", "has_saddle")]


red <- dominance_reduce(A)
red$removed
red$A


s <- solve_2x2(red$A)
s


g <- graphical_2xn(A)
g[c("p", "v", "active")]

pp <- seq(0, 0.25, length.out = 500)
lines_mat <- sapply(colnames(A), function(j) pp * A[1, j] + (1 - pp) * A[2, j])
env <- apply(lines_mat, 1, min)
par(mar = c(4.2, 4.2, 1, 1))
matplot(pp, lines_mat, type = "l", lty = c(1, 2, 1), lwd = 1.5,
        col = c("darkgreen", "orange3", "firebrick"),
        xlab = "p = probability that the railway checks",
        ylab = "Expected payoff to railway (Rs)", ylim = c(0, 80))
lines(pp, env, lwd = 4, col = rgb(0, 0, 0, 0.35))
points(g$p, g$v, pch = 19, cex = 1.3)
text(g$p, g$v, sprintf("  p* = %.4f, v = %.2f", g$p, g$v),
     adj = c(0, 1.6), cex = 0.85)
legend("topleft", bty = "n", lty = c(1, 2, 1), lwd = 1.5,
       col = c("darkgreen", "orange3", "firebrick"),
       legend = c("B1: Buy ticket", "B2: Short ticket", "B3: No ticket"))


l <- solve_lp(A)
l$status        # 0 = optimal solution found
round(l$p, 4)   # railway's optimal strategy
round(l$q, 4)   # passenger's optimal strategy
round(l$v, 4)   # value of the game

l <- solve_lp(A_new)
g <- graphical_2xn(A_new)
cc <- data.frame(Method = c("Algebraic 2x2 formula", "Graphical method",
                            "LP (simplex)"),
                 p = c(sol_new$p[1], g$p, l$p[1]),
                 q3 = c(sol_new$q[2], g$q[2], l$q[3]),
                 v = c(sol_new$v, g$v, l$v))
cc[, 2:4] <- lapply(cc[, 2:4], function(x) sprintf("%.4f", x))
names(cc) <- c("Method", "$p^*$ (check)", "$q_3^*$ (no ticket)",
               "Value $v$ (Rs)")
cap <- "\\label{tab:cross}All three methods give the same solution ($P$ = Rs 500)"
print(kable(cc, format = "latex", booktabs = TRUE, escape = FALSE,
            align = "lrrr", caption = cap))

summary_col <- function(sol) {
  c(paste0(pct(sol$p[1]), "\\%"), rs(1000 * sol$p[1], 1),
    paste0(pct(sol$q[2]), "\\%"), rs(1000 * sol$q[2], 1), rs(sol$v))
}
rt <- data.frame(Quantity = c("Optimal checking probability $p^*$",
                              "Passengers checked (per 1000)",
                              "Equilibrium ticketless share $q_3^*$",
                              "Ticketless passengers (per 1000)",
                              "Value of game $v$ (Rs per trip)"),
                 Old = summary_col(sol_old),
                 New = summary_col(sol_new))
names(rt) <- c("",
               paste0("$P$ = Rs ", P_old, " (before June 2026)"),
               paste0("$P$ = Rs ", P_new, " (from June 2026)"))
cap <- paste("\\label{tab:results}Solution of the game,",
             "KSR Bengaluru--Mysuru MEMU ($F$ = Rs 30, $c$ = Rs 5)")
print(kable(rt, format = "latex", booktabs = TRUE, escape = FALSE,
            align = "lrr", caption = cap))

P_seq <- seq(100, 1000, by = 10)
par(mar = c(4.2, 4.2, 1, 1))
plot(P_seq, 100 * F_ / (F_ + P_seq), type = "l", lwd = 2, col = "navy",
     xlab = "Minimum penalty P (Rs)", ylab = "Percent of passengers",
     ylim = c(0, 25))
lines(P_seq, 100 * c_ / (F_ + P_seq), lwd = 2, col = "firebrick")
abline(v = c(P_old, P_new), lty = 2, col = "grey40")
text(c(P_old, P_new), 15, c("old", "new"), pos = 4, cex = 0.85)
legend("topright", inset = 0.02, cex = 0.85, bty = "n", lwd = 2,
       col = c("navy", "firebrick"),
       legend = c("Optimal checking probability p*", "Ticketless share q3*"))

grid <- expand.grid(c = c(2, 5, 10), F = c(10, 30, 60))
grid$p_old <- grid$F / (grid$F + P_old)
grid$p_new <- grid$F / (grid$F + P_new)
grid$e_old <- grid$c / (grid$F + P_old)
grid$e_new <- grid$c / (grid$F + P_new)
st <- data.frame(`$F$ (Rs)` = grid$F, `$c$ (Rs)` = grid$c,
                 `$p^*$ old` = pct(grid$p_old),
                 `$p^*$ new` = pct(grid$p_new),
                 `$q_3^*$ old` = pct(grid$e_old),
                 `$q_3^*$ new` = pct(grid$e_new),
                 check.names = FALSE)
cap <- paste("\\label{tab:sens}Optimal checking rate and ticketless share (\\%)",
             "for different fares and checking costs")
print(kable(st, format = "latex", booktabs = TRUE, escape = FALSE,
            align = "rrrrrr", caption = cap))
