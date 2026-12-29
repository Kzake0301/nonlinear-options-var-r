out_dir <- "C:/Derivatives"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
while (sink.number() > 0) sink()
sink(file.path(out_dir, "PS2_results.txt"), split = TRUE)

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

bs <- function(S, K, r, sig, TT) {
  d1 <- (log(S / K) + (r + sig^2 / 2) * TT) / (sig * sqrt(TT)); d2 <- d1 - sig * sqrt(TT)
  list(d1 = d1, d2 = d2, call = S * pnorm(d1) - K * exp(-r * TT) * pnorm(d2),
       put = K * exp(-r * TT) * pnorm(-d2) - S * pnorm(-d1))
}

title("Problem 12.7", "Is one share of A plus one share of B a geometric Brownian motion?")
sec("Idea: a GBM must have the same percentage volatility whatever the prices are")
say("V = S_A + S_B, so dV = dS_A + dS_B. With independent shocks,",
    "Var(dV/V) / dt = (sig_A S_A / V)^2 + (sig_B S_B / V)^2.")
sec("Counterexample: give both stocks sigma = 30%")
SA <- c(50, 70, 90); SB <- c(50, 30, 10)
show(data.frame(S_A = SA, S_B = SB, portfolio_vol_pct = round(100 * 0.3 * sqrt(SA^2 + SB^2) / (SA + SB), 2)))
sec("Conclusion")
say("All three portfolios are worth 100 but have different volatilities, and prices move from",
    "one state to another over time. Volatility is therefore not constant: V is NOT a GBM.",
    "This holds even with identical drifts and volatilities. A sum of lognormals is not lognormal.")

title("Problem 12.15", "Processes for 2S, S^2, e^S and e^{r(T-t)}/S")
sec("One rule covers (a), (b), (d): y = g(t) S^n")
say("Ito's lemma gives dy/y = [g'/g + n mu + 0.5 n(n-1) sig^2] dt + n sig dz.")
show(data.frame(Part = c("a", "b", "d"), g = c("2", "1", "e^{r(T-t)}"), n = c(1, 2, -1),
                drift_over_y = c("mu", "2 mu + sig^2", "-r - mu + sig^2"),
                diffusion_over_y = c("sig", "2 sig", "-sig")))
say("(a) dy = mu y dt + sig y dz",
    "(b) dy = (2 mu + sig^2) y dt + 2 sig y dz",
    "(d) dy = (sig^2 - mu - r) y dt - sig y dz")
sec("(c) y = e^S is not a power of S, so apply Ito directly")
say("dy/dS = y, d2y/dS2 = y, S = ln y:",
    "dy = [mu y ln y + 0.5 sig^2 y (ln y)^2] dt + sig y ln y dz")
say("Reading the results: (a), (b), (d) stay GBM (constant coefficients per unit of y); (c) does not.",
    "In (d) the minus sign means y falls when S is shocked upwards.")

title("Problem 12.16", "P(stock > 80 in two years), S = 50, mu = 12%, sigma = 30%")
S0 <- 50; mu <- 0.12; sig <- 0.3; TT <- 2
m <- log(S0) + (mu - sig^2 / 2) * TT; s <- sig * sqrt(TT); z <- (log(80) - m) / s
sec("Analytical solution (real-world drift mu, since this is a probability, not a price)")
f("ln S_T is normal with mean %.6f and s.d. %.6f", m, s)
f("z = (ln 80 - %.6f) / %.6f = %.6f", m, s, z)
f("P(S_T > 80) = 1 - N(z) = %.4f", 1 - pnorm(z))
sec("Simulation check")
set.seed(7005)
ST <- exp(rnorm(1e6, m, s))
f("Share of 1,000,000 simulated prices above 80: %.4f", mean(ST > 80))
f("Median price %.2f is below the mean price %.2f because the distribution is right-skewed.", exp(m), S0 * exp(mu * TT))

title("Problem 13.3", "Explain risk-neutral valuation")
sec("A one-step example")
say("S = 100 moves to 120 or 90, r = 0, call with K = 100 pays 20 or 0.",
    "Hold Delta = (20-0)/(120-90) = 2/3 share and borrow 60: the portfolio pays 20 or 0.",
    "So the call costs 100(2/3) - 60 = 6.67. The chance of an up move was never used.")
f("The same number: q = (100-90)/(120-90) = 1/3 and q x 20 = %.4f", 20 / 3)
sec("General principle")
say("Because the derivative can be hedged, its price does not depend on risk attitudes.",
    "So price it in an imaginary world where every asset earns r:",
    "  1. replace the stock drift mu by r;",
    "  2. take the expected payoff;",
    "  3. discount at r.",
    "In continuous time the hedge Delta = df/dS removes the random term and mu with it,",
    "leaving f_t + r S f_S + 0.5 sig^2 S^2 f_SS = r f.",
    "The probabilities are a pricing device. Investors need not be risk-neutral and real",
    "stocks need not earn r.")

title("Problem 13.18", "Show that Black-Scholes prices satisfy put-call parity")
sec("Algebra")
say("c - p = S N(d1) - K e^{-rT} N(d2) - K e^{-rT} N(-d2) + S N(-d1)",
    "      = S [N(d1) + N(-d1)] - K e^{-rT} [N(d2) + N(-d2)]",
    "      = S - K e^{-rT}, using N(x) + N(-x) = 1.")
sec("Why it must be so")
say("Call minus put pays S_T - K in every state, which is one share financed partly by a",
    "loan repaying K. Equal payoffs must have equal prices.")
sec("Numerical test on different inputs")
S <- c(30, 50, 100); K <- c(29, 60, 80); rr <- c(0.05, 0.02, 0.10); vv <- c(0.25, 0.4, 0.15); tt <- c(1/3, 1, 2)
o <- bs(S, K, rr, vv, tt)
show(data.frame(S, K, r = rr, sigma = vv, T = round(tt, 3), c_minus_p = round(o$call - o$put, 6),
                S_minus_PVK = round(S - K * exp(-rr * tt), 6)))

title("Problem 13.27", "Volatility and standard error from 15 weekly prices")
price <- c(30.2, 32.0, 31.1, 30.1, 30.2, 30.3, 30.6, 33.0, 32.9, 33.0, 33.5, 33.5, 33.7, 33.5, 33.2)
u <- diff(log(price)); n <- length(u)
tab <- data.frame(week = 2:15, price = price[-1], u = round(u, 6), squared_dev = round((u - mean(u))^2, 8))
sec("Weekly log returns and squared deviations from the mean")
show(tab)
write.csv(tab, file.path(out_dir, "PS2_Q13_27.csv"), row.names = FALSE)
f("n = %d returns, mean = %.6f, sum of squared deviations = %.8f", n, mean(u), sum((u - mean(u))^2))
sec("Estimate")
s_w <- sd(u); sh <- s_w * sqrt(52); se <- sh / sqrt(2 * n)
f("Weekly s.d. = sqrt(sum / 13) = %.6f", s_w)
f("Annual volatility = %.6f x sqrt(52) = %.2f%%", s_w, 100 * sh)
f("Standard error = %.4f / sqrt(28) = %.2f%%", sh, 100 * se)
f("Rough 95%% range: %.1f%% to %.1f%% (wide, because there are only 14 returns)", 100 * (sh - 1.96 * se), 100 * (sh + 1.96 * se))
say("Two large moves (weeks 2 and 8) account for much of the variation.")
fig1327 <- function() {
  par(mfrow = c(1, 2))
  plot(1:15, price, type = "b", pch = 19, main = "Weekly price", xlab = "Week", ylab = "$")
  plot(2:15, u, type = "h", lwd = 4, main = "Weekly log return", xlab = "Week", ylab = "u")
  abline(h = 0)
}
savefig("PS2_Q13_27.png", fig1327, 1400, 650)

title("Problem 13.28", "Price a security paying S_T^2 and check the BSM equation")
sec("(a) Use the distribution of ln(S_T^2)")
say("Under risk-neutral pricing ln S_T ~ N(ln S + (r - sig^2/2) tau, sig^2 tau).",
    "Hence ln S_T^2 = 2 ln S_T ~ N(2 ln S + (2r - sig^2) tau, 4 sig^2 tau).",
    "For a lognormal X, E[X] = exp(mean + variance/2), so E[S_T^2] = S^2 e^{(2r + sig^2) tau}.",
    "Price = e^{-r tau} E[S_T^2] = S^2 e^{(r + sig^2) tau}, tau = T - t.",
    "Same as the hint: Var(S_T) + E[S_T]^2 = E[S_T^2].")
sec("(b) Try f = S^2 h(t) in the BSM equation")
say("f_t = S^2 h', f_S = 2 S h, f_SS = 2 h:",
    "S^2 h' + 2 r S^2 h + sig^2 S^2 h = r S^2 h  =>  h' = -(r + sig^2) h.",
    "With h(T) = 1: h(t) = e^{(r + sig^2)(T - t)}, exactly the price in (a).")
sec("Simulation check (assumed S = 10, r = 5%, sigma = 30%, one year)")
set.seed(7005)
ST <- 10 * exp((0.05 - 0.045) + 0.3 * rnorm(1e6))
f("Formula: %.4f;  simulation: %.4f", 100 * exp(0.05 + 0.09), exp(-0.05) * mean(ST^2))

title("Problem 13.29", "S = 30, K = 29, r = 5%, sigma = 25%, T = 4 months")
S0 <- 30; K <- 29; r <- 0.05; sig <- 0.25; TT <- 4 / 12
o <- bs(S0, K, r, sig, TT)
sec("Inputs for the formula")
f("d1 = [ln(30/29) + (0.05 + 0.03125)/3] / (0.25 sqrt(1/3)) = %.4f", o$d1)
f("d2 = d1 - 0.25 sqrt(1/3) = %.4f", o$d2)
f("N(d1) = %.4f, N(d2) = %.4f, PV(K) = %.4f", pnorm(o$d1), pnorm(o$d2), K * exp(-r * TT))
sec("(a) European call")
f("c = 30 N(d1) - PV(K) N(d2) = %.4f", o$call)
sec("(b) American call")
f("Also %.4f. Exercising early gives S - K, but the live call is worth at least S - PV(K),", o$call)
say("which is larger; with no dividend there is nothing to gain from owning the share early.")
sec("(c) European put")
f("p = PV(K) N(-d2) - 30 N(-d1) = %.4f", o$put)
sec("(d) Parity")
f("c + PV(K) = %.4f and p + S = %.4f", o$call + K * exp(-r * TT), o$put + S0)
sec("Simulation check")
set.seed(7005)
ST <- S0 * exp((r - sig^2 / 2) * TT + sig * sqrt(TT) * rnorm(1e6))
f("Call %.4f, put %.4f from 1,000,000 paths.", exp(-r * TT) * mean(pmax(ST - K, 0)), exp(-r * TT) * mean(pmax(K - ST, 0)))
say("Keep full precision: rounding N(d) too early turns 2.53 into 2.52.")

sink()
cat("Saved to", out_dir, "\n")
