out_dir <- "C:/Derivatives"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
while (sink.number() > 0) sink()
sink(file.path(out_dir, "PS3_results.txt"), split = TRUE)

title <- function(x, q) cat("\n\n", strrep("=", 72), "\n", x, "\nQuestion: ", q, "\n", strrep("=", 72), "\n", sep = "")
sec   <- function(x) cat("\n>> ", x, "\n", sep = "")
say   <- function(...) cat(paste0(c(...), collapse = "\n"), "\n")
f     <- function(...) cat(sprintf(...), "\n", sep = "")
show  <- function(d) print(d, row.names = FALSE)
savefig <- function(name, draw, w = 1300, h = 750) {
  png(file.path(out_dir, name), width = w, height = h, res = 120)
  draw()
  invisible(dev.off())
  if (interactive()) { draw(); par(mfrow = c(1, 1)) }
}

title("Problem 20.1", "5-day 99% VaR, 100,000 in each of A and B, daily vol 1%, correlation 0.3")
w <- c(100000, 100000); vol <- c(0.01, 0.01); R <- matrix(c(1, 0.3, 0.3, 1), 2)
Sig <- diag(vol) %*% R %*% diag(vol)
sd1 <- sqrt(drop(t(w) %*% Sig %*% w)); z99 <- qnorm(0.99); var5 <- z99 * sd1 * sqrt(5)
sec("Method: portfolio variance w' Sigma w, returns normal with mean zero and independent over days")
f("One-day variance = 1000^2 + 1000^2 + 2 x 0.3 x 1000 x 1000 = %.0f", sd1^2)
f("One-day s.d. = %.2f, five-day s.d. = %.2f", sd1, sd1 * sqrt(5))
f("VaR = %.4f x %.2f = $%.2f", z99, sd1 * sqrt(5), var5)
sec("Diversification")
alone <- z99 * 1000 * sqrt(5)
f("Each position alone: $%.2f; sum: $%.2f", alone, 2 * alone)
f("Holding both together saves $%.2f because the correlation is below 1.", 2 * alone - var5)

title("Problem 20.8", "Value at Risk versus Expected Shortfall")
say("VaR answers: what loss is exceeded only 1% of the time (at 99%)?",
    "ES answers: when we are in that worst 1%, how much do we lose on average?")
sec("Example: two positions with equal VaR")
show(data.frame(Loss = c(0, 10, 100), Prob_A = c(0.98, 0.02, 0), Prob_B = c(0.98, 0.015, 0.005)))
say("99% VaR is 10 for both.",
    "99% ES of A = 10. For B the worst 1% holds 0.5% at 100 and 0.5% at 10, so ES = 55.",
    "VaR misses the difference; ES shows it. ES is also subadditive, VaR may not be.")
sec("Normal losses, using the portfolio of 20.1")
sd5 <- sd1 * sqrt(5); es <- sd5 * dnorm(z99) / 0.01
f("VaR = $%.2f, ES = s x phi(z)/0.01 = $%.2f", var5, es)
fig208 <- function() {
  x <- seq(-4 * sd5, 4 * sd5, length.out = 1000)
  par(mfrow = c(1, 1))
  plot(x, dnorm(x, 0, sd5), type = "l", lwd = 2, yaxt = "n", ylab = "", xlab = "5-day loss ($)",
       main = "Portfolio of 20.1: 99% VaR and ES")
  t <- x[x >= var5]
  polygon(c(var5, t, max(x)), c(0, dnorm(t, 0, sd5), 0), col = "steelblue")
  abline(v = c(var5, es), lty = 2, col = c("black", "red"))
  legend("topleft", c(sprintf("VaR %.0f", var5), sprintf("ES %.0f", es)), lty = 2, col = c("black", "red"), bty = "n")
}
savefig("PS3_Q20_8.png", fig208)

bsm <- function(S, K, r, sig, TT, call = TRUE) {
  d1 <- (log(S / K) + (r + sig^2 / 2) * TT) / (sig * sqrt(TT)); d2 <- d1 - sig * sqrt(TT)
  if (call) S * pnorm(d1) - K * exp(-r * TT) * pnorm(d2) else K * exp(-r * TT) * pnorm(-d2) - S * pnorm(-d1)
}

title("Problem 20.9", "Why is the linear model only approximate with options?")
say("The linear model writes dP = delta x dS, a straight line. An option price is a curve in S,",
    "so its slope (delta) changes as S moves; the rate of change is gamma.",
    "A normal stock move then gives a skewed, non-normal value change, mostly visible in the tail,",
    "which is exactly where VaR is measured.")
sec("Illustration: call with S = K = 50, r = 5%, sigma = 30%, T = 0.5")
c0 <- bsm(50, 50, 0.05, 0.3, 0.5); dlt <- pnorm((0.05 + 0.045) * 0.5 / (0.3 * sqrt(0.5)))
mv <- c(-10, -5, -1, 1, 5, 10)
ex <- bsm(50 + mv, 50, 0.05, 0.3, 0.5) - c0
show(data.frame(stock_move = mv, linear = round(dlt * mv, 4), full_reprice = round(ex, 4), error = round(ex - dlt * mv, 4)))
say("The error is tiny for small moves and large for big ones. It is positive for a long option",
    "(positive gamma) and would be a hidden extra loss for a written option.")

title("Problem 20.18", "delta = 12, S = 10, daily vol 2%, then gamma = -2.6")
sec("Delta only")
f("dP = 12 x 10 x dx = 120 dx, s.d. = 2.4, 95%% VaR = %.4f x 2.4 = $%.3f", qnorm(0.95), qnorm(0.95) * 2.4)
sec("Quadratic relationship")
say("dP = delta S dx + 0.5 gamma S^2 dx^2 = 120 dx - 130 dx^2,  dx = dS/S")
f("Mean of dP = -130 x 0.0004 = %.4f", -130 * 0.0004)
f("s.d. of dP = sqrt(120^2 x 0.0004 + 2 x 130^2 x 0.0004^2) = %.4f", sqrt(120^2 * 0.0004 + 2 * 130^2 * 0.0004^2))
sec("Monte Carlo")
say("1. draw dx from N(0, 0.02^2);  2. compute dP for each draw;",
    "3. sort;  4. VaR = minus the 5th percentile.")
set.seed(7005)
dx <- rnorm(1e6, 0, 0.02); dP <- 120 * dx - 130 * dx^2
f("Simulated 95%% VaR = $%.3f", -quantile(dP, 0.05))
exact <- 120 * qnorm(0.95) * 0.02 + 130 * (qnorm(0.95) * 0.02)^2
f("Exact check (dP rises with dx in this range, so use dx at its 5%% point): $%.3f", exact)
say("Negative gamma adds to losses in both directions, so VaR is above the delta-only figure.")

title("Problem 20.20", "Written call and written put: 10-day 99% VaR (submit the Python file)")
S0 <- c(50, 20); K <- c(51, 19); sig <- c(0.28, 0.25); TT <- c(0.75, 1); r <- 0.06; h <- 10 / 252
sec("Simulation and horizon conventions")
say("Short one call and one put (one share each). 252 trading days per year.",
    "The 10-day horizon is simulated directly in one step (no sqrt(10) scaling of option VaR).",
    "Log returns over 10 days: bivariate normal, mean 0, s.d. sigma sqrt(10/252), correlation 0.4.",
    "Full revaluation uses the maturity left after 10 days, so time decay is included.",
    "1,000,000 scenarios, seed 7005. VaR = minus the 1st percentile of the change in value.")
d1 <- (log(S0 / K) + (r + sig^2 / 2) * TT) / (sig * sqrt(TT))
dlt <- c(pnorm(d1[1]), pnorm(d1[2]) - 1); gm <- dnorm(d1) / (S0 * sig * sqrt(TT))
V0 <- c(bsm(S0[1], K[1], r, sig[1], TT[1]), bsm(S0[2], K[2], r, sig[2], TT[2], FALSE))
sec("Current position")
show(data.frame(option = c("short call", "short put"), value = round(-V0, 4), delta = round(-dlt, 4), gamma = round(-gm, 4)))
sh <- sig * sqrt(h); C <- outer(sh, sh) * matrix(c(1, 0.4, 0.4, 1), 2)
sec("(a) Delta only")
a <- -dlt * S0; sa <- sqrt(drop(t(a) %*% C %*% a)); var_a <- qnorm(0.99) * sa
f("dP = %.4f x1 + %.4f x2 (x = stock returns)", a[1], a[2])
f("s.d. = sqrt(a' C a) = %.4f, VaR = 2.3263 x s.d. = $%.2f", sa, var_a)
set.seed(7005)
N <- 1e6
x <- matrix(rnorm(2 * N), N, 2) %*% chol(C)
S1 <- S0[1] * exp(x[, 1]); S2 <- S0[2] * exp(x[, 2])
dS1 <- S1 - S0[1]; dS2 <- S2 - S0[2]
f("Sample correlation of simulated returns: %.4f", cor(x[, 1], x[, 2]))
sec("(b) Partial simulation")
say("Simulate the stock prices, then use dP = -[d1 dS1 + 0.5 g1 dS1^2 + d2 dS2 + 0.5 g2 dS2^2].")
pb <- -(dlt[1] * dS1 + 0.5 * gm[1] * dS1^2 + dlt[2] * dS2 + 0.5 * gm[2] * dS2^2)
sec("(c) Full simulation")
say("Reprice both options at the new stock prices: dP = -[c(S1, T1 - h) + p(S2, T2 - h)] + c0 + p0.")
pc <- -(bsm(S1, K[1], r, sig[1], TT[1] - h) + bsm(S2, K[2], r, sig[2], TT[2] - h, FALSE)) + sum(V0)
pn <- -(bsm(S1, K[1], r, sig[1], TT[1]) + bsm(S2, K[2], r, sig[2], TT[2], FALSE)) + sum(V0)
q <- function(z) unname(-quantile(z, 0.01))
es99 <- function(z) -mean(z[z <= quantile(z, 0.01)])
sec("Results")
res <- data.frame(method = c("delta only", "partial", "full"), VaR = round(c(var_a, q(pb), q(pc)), 4),
                  ES = round(c(sa * dnorm(qnorm(0.99)) / 0.01, es99(pb), es99(pc)), 4))
show(res)
write.csv(res, file.path(out_dir, "PS3_Q20_20_R.csv"), row.names = FALSE)
sec("Sensitivity to the conventions")
f("Full simulation without time decay: $%.4f", q(pn))
say("For the linear model, a direct 10-day calculation and 1-day VaR x sqrt(10) give the same number.")
say("Interpretation: both options are written, so position gamma is negative and large moves hurt",
    "more than delta predicts. Delta-only is therefore the lowest. Full revaluation is below",
    "partial mainly because time passing helps the option writer.")
fig2020 <- function() {
  par(mfrow = c(1, 1))
  hist(pc, breaks = 200, col = "gray80", border = NA, main = "Full simulation: 10-day change in value",
       xlab = "Change in portfolio value ($)")
  abline(v = -c(var_a, q(pb), q(pc)), col = c("blue", "darkorange", "red"), lwd = 2)
  legend("topleft", c("VaR delta", "VaR partial", "VaR full"), col = c("blue", "darkorange", "red"), lwd = 2, bty = "n")
}
savefig("PS3_Q20_20.png", fig2020)
rm(x, S1, S2, dS1, dS2)

title("Problem 21.1", "Explain the EWMA model")
say("New variance = lambda x old variance + (1 - lambda) x latest squared return.",
    "Unrolling the rule, a return k days old has weight (1 - lambda) lambda^{k-1}:",
    "old data fade away smoothly instead of dropping out of a window.")
sec("Illustration with five assumed returns, lambda = 0.94, starting volatility 1%")
ru <- c(0.005, -0.004, 0.030, -0.006, 0.002); v <- 0.01^2; path <- numeric(5)
for (i in 1:5) { v <- 0.94 * v + 0.06 * ru[i]^2; path[i] <- 100 * sqrt(v) }
show(data.frame(day = 1:5, return_pct = 100 * ru, new_vol_pct = round(path, 4)))
say("The 3% move on day 3 lifts volatility at once, then it decays. Only lambda, the previous",
    "variance and the latest return are needed.")

title("Problem 21.2", "EWMA versus GARCH(1,1)")
show(data.frame(Feature = c("Update", "Parameters", "Long-run level", "Forecast after a shock"),
                EWMA = c("l h + (1-l) u^2", "1", "none", "stays flat"),
                GARCH = c("omega + a u^2 + b h", "3", "omega/(1-a-b)", "reverts to V_L")))
say("EWMA is GARCH with omega = 0, a = 1 - l and b = l.")
sec("Illustration: current daily vol 2%, long-run vol 1%, a + b = 0.98")
hz <- c(1, 10, 50, 200)
show(data.frame(days_ahead = hz, EWMA_pct = 2, GARCH_pct = round(100 * sqrt(0.0001 + 0.98^(hz - 1) * 0.0003), 4)))

title("Problem 21.14", "Show GARCH(1,1) matches dV = a(V_L - V)dt + xi V dz")
sec("Step 1: write u^2 as V z^2 with z standard normal")
say("dV = sig_n^2 - V = omega + alpha V z^2 + (beta - 1) V")
sec("Step 2: mean")
say("E[z^2] = 1, so E[dV] = omega - (1 - alpha - beta) V = a (V_L - V),",
    "with a = 1 - alpha - beta and V_L = omega / a.")
sec("Step 3: variance")
say("Only alpha V z^2 is random and Var(z^2) = E[z^4] - 1 = 2,",
    "so Var(dV) = 2 alpha^2 V^2 = (xi V)^2 with xi = alpha sqrt(2).")
say("Matching both moments over one day gives the diffusion (an approximation in distribution).")
sec("Step 4: time in years, V still the daily variance")
say("dV = 252 a (V_L - V) dt + xi sqrt(252) V dz")
sec("Simulation check: omega = 0.000002, alpha = 0.04, beta = 0.94, V = 0.000225")
set.seed(7005)
V <- 0.015^2; dV <- 0.000002 + 0.04 * V * rnorm(1e6)^2 + (0.94 - 1) * V
show(data.frame(moment = c("mean", "variance"), theory = c(0.02 * (0.0001 - V), 2 * 0.04^2 * V^2),
                simulated = c(mean(dV), var(dV))))

title("Problem 21.15", "Gold: 600 to 596, previous daily vol 1.3%")
u <- (596 - 600) / 600; h0 <- 0.013^2; he <- 0.94 * h0 + 0.06 * u^2; hg <- 0.000002 + 0.04 * u^2 + 0.94 * h0
f("Return u = -4/600 = %.6f, u^2 = %.8f, old variance = %.6f", u, u^2, h0)
sec("(a) EWMA")
f("0.94 x %.6f + 0.06 x %.8f = %.8f", h0, u^2, he)
f("Volatility = %.4f%% per day", 100 * sqrt(he))
sec("(b) GARCH(1,1)")
f("0.000002 + 0.04 x %.8f + 0.94 x %.6f = %.8f", u^2, h0, hg)
f("Volatility = %.4f%% per day", 100 * sqrt(hg))
say("Both fall, since a 0.67% move is quieter than 1.3%. GARCH falls a little less because",
    "it also leans on the long-run variance 0.0001.")

title("Problem 21.18", "GARCH with alpha = 0.03, beta = 0.95, omega = 0.000002")
VL <- 0.000002 / 0.02; v0 <- 0.015^2; v1 <- 0.02^2; hz <- c(20, 40, 60)
m <- function(t, v) VL + 0.98^t * (v - VL)
ov <- function(t, v) { k <- -log(0.98); sqrt(252 * (VL + (1 - exp(-k * t)) / (k * t) * (v - VL))) }
sec("(a) Long-run volatility")
f("V_L = omega/(1 - alpha - beta) = %.4f, i.e. %.2f%% per day (%.2f%% per year)", VL, 100 * sqrt(VL), 100 * sqrt(252 * VL))
sec("(b) Forecasts: E[V_t] = V_L + 0.98^t (0.000225 - V_L)")
for (t in hz) f("%d days: variance %.8f, volatility %.4f%%", t, m(t, v0), 100 * sqrt(m(t, v0)))
sec("(c) Option volatility: average the variance over the whole life, then annualise")
say("sigma(T)^2 = 252 [V_L + (1 - e^{-kT}) / (kT) x (V0 - V_L)], k = ln(1/0.98)")
for (t in hz) f("%d-day option: %.2f%% per year", t, 100 * ov(t, v0))
sec("(d) Current volatility jumps to 2%: forecasts")
show(data.frame(days = hz, before_pct = round(100 * sqrt(m(hz, v0)), 4), after_pct = round(100 * sqrt(m(hz, v1)), 4),
                increase = round(100 * (sqrt(m(hz, v1)) - sqrt(m(hz, v0))), 4)))
sec("(e) Option volatilities")
e <- data.frame(days = hz, before_pct = round(100 * ov(hz, v0), 2), after_pct = round(100 * ov(hz, v1), 2),
                increase = round(100 * (ov(hz, v1) - ov(hz, v0)), 2))
show(e)
write.csv(e, file.path(out_dir, "PS3_Q21_18.csv"), row.names = FALSE)
say("The effect shrinks with maturity because of mean reversion.")
sec("Simulation check of (b): 200,000 GARCH paths")
set.seed(7005)
V <- rep(v0, 2e5); avg <- numeric(60)
for (t in 1:60) { V <- 0.000002 + 0.03 * V * rnorm(2e5)^2 + 0.95 * V; avg[t] <- mean(V) }
show(data.frame(days = hz, formula = m(hz, v0), simulated = avg[hz]))
fig2118 <- function() {
  t <- 0:60
  par(mfrow = c(1, 1))
  plot(t, 100 * sqrt(m(t, v1)), type = "l", col = "red", lwd = 2, ylim = c(0.9, 2.05),
       main = "Volatility forecasts", xlab = "Days ahead", ylab = "Daily volatility (%)")
  lines(t, 100 * sqrt(m(t, v0)), col = "blue", lwd = 2)
  points(1:60, 100 * sqrt(avg), pch = 1, cex = 0.5)
  abline(h = 1, lty = 2)
  legend("topright", c("start at 2%", "start at 1.5%", "simulation"), col = c("red", "blue", "black"),
         lty = c(1, 1, NA), pch = c(NA, NA, 1), bty = "n")
}
savefig("PS3_Q21_18.png", fig2118)

sink()
cat("Saved to", out_dir, "\n")
