out_dir <- "C:/Derivatives"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
while (sink.number() > 0) sink()
sink(file.path(out_dir, "PS1_results.txt"), split = TRUE)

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

title("Problem 8.14", "Why is an American option worth at least its intrinsic value?")
sec("Idea")
say("An American option gives the right to exercise today. A right that can be turned into",
    "cash X immediately cannot sell for less than X, otherwise someone buys it and collects X.")
sec("Test with numbers: a call quoted too cheaply")
say("S = 60, K = 50, intrinsic value 10, suppose the call costs 7.")
show(data.frame(Step = c("Buy the call", "Exercise: pay K", "Sell the share", "Total"),
                Cash = c(-7, -50, 60, 3)))
sec("Test with numbers: a put quoted too cheaply")
say("S = 40, K = 50, intrinsic value 10, suppose the put costs 7.")
show(data.frame(Step = c("Buy the put", "Buy a share", "Exercise: receive K", "Total"),
                Cash = c(-7, -40, 50, 3)))
sec("Conclusion")
say("Both trades earn 3 at once with no risk, so such prices cannot survive:",
    "C >= max(S-K, 0) and P >= max(K-S, 0).",
    "The extra amount above intrinsic value is the value of being able to wait.",
    "A European holder cannot act today, so this proof does not work for European options.")

title("Problem 8.15", "Writing a put versus buying a call")
sec("Side by side")
show(data.frame(Feature = c("Cash today", "Right or obligation", "Who decides", "Best case", "Worst case", "Break-even"),
                Buy_call = c("pay c", "right to buy at K", "you", "unlimited", "lose c", "K + c"),
                Write_put = c("receive p", "must buy at K", "the other side", "keep p", "lose K - p", "K - p")))
sec("Illustration (assumed K = 50, both premiums 5, financing ignored)")
ST <- c(0, 30, 45, 50, 55, 70, 90)
show(data.frame(S_T = ST, Buy_call = pmax(ST - 50, 0) - 5, Write_put = 5 - pmax(50 - ST, 0)))
say("Both like a rising price, but the call buyer has a capped loss and an open gain,",
    "while the put writer has a capped gain and a large possible loss.",
    "A call buyer needs a big rise (above 55); a put writer only needs no big fall (above 45).")
fig815 <- function() {
  x <- seq(0, 100, 0.5)
  par(mfrow = c(1, 1))
  plot(x, pmax(x - 50, 0) - 5, type = "l", lwd = 2, col = "blue", ylim = c(-48, 48),
       main = "Buy call vs write put (K = 50, premium 5)", xlab = "S_T", ylab = "Profit")
  lines(x, 5 - pmax(50 - x, 0), lwd = 2, col = "red")
  abline(h = 0, lty = 2)
  legend("topleft", c("Buy call", "Write put"), col = c("blue", "red"), lwd = 2, bty = "n")
}
savefig("PS1_Q8_15.png", fig815)

title("Problem 8.23", "Profit of 100 shares with short calls (K=50) and long puts (K=30)")
profit <- function(S, n) 100 * (S - 40) + n * (5 - pmax(S - 50, 0)) + n * (pmax(30 - S, 0) - 7)
sec("Idea: one anchor point plus the slope of each region")
say("At S_T = 40 neither option pays and the shares are unchanged, so profit = n(5 - 7) = -2n.",
    "Slope = +100 (shares) - n if S_T > 50 (short calls) - n if S_T < 30 (long puts).",
    "Each option is on one share and financing is ignored.")
for (n in c(100, 200)) {
  sec(sprintf("Case n = %d", n))
  f("Anchor: profit(40) = %d", -2 * n)
  f("Slopes: below 30: %d, between 30 and 50: 100, above 50: %d", 100 - n, 100 - n)
  f("Value at the kinks: profit(30) = %d, profit(50) = %d", -2 * n - 1000, -2 * n + 1000)
}
say("", "n = 100: -1200 up to 30, then 100 S_T - 4200, then 800 from 50.",
    "  Break-even 40 + 200/100 = 42. Loss and gain are both bounded (a collar).",
    "n = 200: 1600 - 100 S_T, then 100 S_T - 4400, then 5600 - 100 S_T.",
    "  Break-evens: 16, 44 and 56. Profit is highest (1600) if the share goes to zero.",
    "  For large S_T the loss has no limit because 100 calls are not covered by shares.")
ST <- c(0, 16, 30, 40, 42, 44, 50, 56, 70)
tab <- data.frame(S_T = ST, n100 = profit(ST, 100), n200 = profit(ST, 200))
sec("Check by direct valuation of every position")
show(tab)
write.csv(tab, file.path(out_dir, "PS1_Q8_23.csv"), row.names = FALSE)
fig823 <- function() {
  x <- seq(0, 80, 0.5)
  par(mfrow = c(1, 1))
  plot(x, profit(x, 100), type = "l", lwd = 2, col = "blue", ylim = c(-2500, 1800),
       main = "Problem 8.23", xlab = "Stock price after one year", ylab = "Profit ($)")
  lines(x, profit(x, 200), lwd = 2, col = "darkorange")
  abline(h = 0, lty = 2)
  abline(v = c(30, 50), lty = 3)
  points(c(42, 16, 44, 56), rep(0, 4), pch = 19)
  text(c(42, 16, 44, 56), rep(0, 4), c("42", "16", "44", "56"), pos = c(1, 3, 3, 3), cex = 0.8)
  legend("bottomleft", c("100 calls and puts", "200 calls and puts"),
         col = c("blue", "darkorange"), lwd = 2, bty = "n")
}
savefig("PS1_Q8_23.png", fig823)

title("Problem 9.10", "Lower bound of a two-month European put (S=58, K=65, r=5%)")
S0 <- 58; K <- 65; r <- 0.05; TT <- 2 / 12
bound <- K * exp(-r * TT) - S0
sec("Idea: try a price that is too low and see what happens")
p_try <- 5
debt <- (S0 + p_try) * exp(r * TT)
f("Suppose p = %g. Borrow %g, buy one share and one put.", p_try, S0 + p_try)
f("In two months the debt is %.4f.", debt)
f("The share plus put is worth max(S_T, 65) >= 65, so profit is at least %.4f.", K - debt)
sec("Where does the free profit disappear?")
say("It vanishes when (S0 + p) e^{rT} >= K, that is p >= K e^{-rT} - S0.")
f("Lower bound = 65 e^{-0.05/6} - 58 = %.4f - 58 = %.4f, about $%.2f", K * exp(-r * TT), bound, bound)
say("It is below K - S0 = 7 because the holder receives K only in two months.")

title("Problem 9.22", "Find the arbitrage (c = p = 3, S = 19, K = 20, r = 10%, $1 dividend)")
S0 <- 19; K <- 20; r <- 0.10; TT <- 3 / 12; D <- 1; tD <- 1 / 12
PVD <- D * exp(-r * tD); PVK <- K * exp(-r * TT)
sec("Step 1: what should the put cost?")
f("p = c + PV(K) + PV(D) - S0 = 3 + %.4f + %.4f - 19 = %.4f", PVK, PVD, 3 + PVK + PVD - S0)
say("The market asks only 3, so the put is cheap: buy it and hedge it.")
sec("Step 2: trade")
say("Borrow 19, buy the share (19), buy the put (3), sell the call (3). Initial cash flow = 0.")
sec("Step 3: the dividend pays off part of the loan")
debt_T <- (S0 - PVD) * exp(r * TT)
f("The $1 received at month 1 is exactly the repayment of %.4f borrowed today.", PVD)
f("The other %.4f grows to %.4f at month 3.", S0 - PVD, debt_T)
sec("Step 4: outcomes at expiry")
ST <- c(10, 18, 20, 22, 35)
show(data.frame(S_T = ST, Share = ST, Put = pmax(K - ST, 0), Short_call = -pmax(ST - K, 0),
                Repay_loan = round(-debt_T, 4), Profit = round(K - debt_T, 4)))
f("The profit is %.4f in every state; its present value is %.4f.", K - debt_T, (K - debt_T) * exp(-r * TT))
say("This assumes the dividend is certain and there are no trading costs.")

S0 <- 50; K <- 51; u <- 1.06; d <- 0.95; r <- 0.05; dt <- 0.25
disc <- exp(-r * dt); p <- (exp(r * dt) - d) / (u - d)
S1 <- S0 * c(u, d); ST <- S0 * c(u^2, u * d, d^2)
step <- function(v) disc * (p * v[-length(v)] + (1 - p) * v[-1])
tree <- function(name, values, main, note = c("", "")) {
  draw <- function() {
    x <- c(0, 1, 1, 2, 2, 2); y <- c(0, 1, -1, 2, 0, -2)
    par(mfrow = c(1, 1))
    plot(x, y, type = "n", axes = FALSE, xlab = "", ylab = "", main = main,
         xlim = c(-0.3, 2.3), ylim = c(-2.6, 2.6))
    segments(x[c(1, 1, 2, 2, 3, 3)], y[c(1, 1, 2, 2, 3, 3)], x[c(2, 3, 4, 5, 5, 6)], y[c(2, 3, 4, 5, 5, 6)])
    lab <- paste0("S = ", c(S0, S1, ST), values)
    lab[2:3] <- paste0(lab[2:3], note)
    symbols(x, y, rectangles = matrix(rep(c(0.42, 0.9), 6), ncol = 2, byrow = TRUE),
            inches = FALSE, add = TRUE, bg = "lightyellow")
    text(x, y, lab, cex = 0.85)
  }
  savefig(name, draw, 1200, 800)
}

title("Problem 11.12", "Six-month European call, K = 51, two steps of +6% or -5%")
c_T <- pmax(ST - K, 0); c_1 <- step(c_T); c_0 <- step(c_1)
sec("Stock tree")
f("Start 50; after 3 months 53 or 47.5; after 6 months %.3f, %.3f or %.3f", ST[1], ST[2], ST[3])
f("Call payoffs: %.3f, %.3f, %.3f", c_T[1], c_T[2], c_T[3])
sec("Build the price by replication (shares Delta plus cash B), working backwards")
node <- function(label, S, vu, vd) {
  D <- (vu - vd) / (S * (u - d)); B <- disc * (vu - D * S * u)
  f("%-10s Delta = %.6f, B = %.6f, value = %.6f", label, D, B, D * S + B)
  D * S + B
}
cu <- node("Node 53:", S1[1], c_T[1], c_T[2])
cd <- node("Node 47.5:", S1[2], c_T[2], c_T[3])
c0 <- node("Today:", S0, cu, cd)
f("Call value = %.4f", c0)
sec("Cross-check with risk-neutral probability")
f("p = (e^{r dt} - d)/(u - d) = %.6f", p)
f("Only two up moves pay: e^{-0.025} p^2 (5.18) = %.6f", exp(-0.025) * p^2 * c_T[1])
say("No real-world probability is needed because the hedge removes the risk.")
tree("PS1_Q11_12.png", sprintf("\nc = %.4f", c(c_0, c_1, c_T)), "European call")

title("Problem 11.13", "European put, parity, and early exercise of the American put")
put_T <- pmax(K - ST, 0); put_1 <- step(put_T); put_0 <- step(put_1)
sec("European put by backward induction")
f("Payoffs: %.3f, %.3f, %.3f", put_T[1], put_T[2], put_T[3])
f("Node 53: %.6f;  node 47.5: %.6f;  today: %.6f", put_1[1], put_1[2], put_0)
sec("Parity at every non-final node: c - p = S - K e^{-r tau}")
show(data.frame(Node = c("today", "53", "47.5"), c_minus_p = round(c(c_0, c_1) - c(put_0, put_1), 6),
                S_minus_PVK = round(c(S0, S1) - K * exp(-r * c(0.5, 0.25, 0.25)), 6)))
sec("American put: compare exercising with waiting")
exer_1 <- pmax(K - S1, 0); am_1 <- pmax(put_1, exer_1); cont0 <- step(am_1); am_0 <- max(cont0, K - S0)
show(data.frame(Node = c("53", "47.5", "today"), Exercise = c(exer_1, K - S0),
                Wait = round(c(put_1, cont0), 6), Best = ifelse(c(exer_1, K - S0) > c(put_1, cont0), "exercise", "wait")))
f("American put = %.6f, early-exercise premium = %.6f", am_0, am_0 - put_0)
say("Yes, exercise at 47.5. From there the put ends in the money in both branches, so waiting",
    "adds no protection and only postpones receiving 51.")
f("Gain from exercising now = 51(1 - e^{-0.0125}) = %.6f", K * (1 - disc))
tree("PS1_Q11_13.png", sprintf("\nP = %.4f", c(am_0, am_1, put_T)), "American put", c("\nwait", "\nexercise"))

sink()
cat("Saved to", out_dir, "\n")
