<img width="1300" height="750" alt="PS3_Q20_20" src="https://github.com/user-attachments/assets/7fe7e70b-28ae-43f0-8869-52efe56af438" />
# nonlinear-options-var-r
Self-contained base R implementation of options pricing (binomial trees, BSM, Itô's lemma), 1M-path Cholesky Monte Carlo VaR &amp; Expected Shortfall (delta-normal vs. delta-gamma vs. full revaluation), and EWMA/GARCH(1,1) volatility modeling.
# Nonlinear Options VaR, Derivatives Pricing & Volatility Modeling in R

A self-contained **base R** quantitative finance repository covering **no-arbitrage option bounds, binomial trees, Itô's lemma, Black–Scholes–Merton (BSM) valuation, nonlinear Monte Carlo VaR / Expected Shortfall (ES), and EWMA / GARCH(1,1) volatility dynamics**.

All scripts run with **zero external packages** and automatically export charts and result logs. Developed as part of the MSc in Finance program at **National Taiwan University (NTU)**.

---

## Core Market-Risk Result: 10-Day 99% VaR & ES (1,000,000 Scenarios)
Evaluates a correlated short-option book (short 1 call on stock 1, short 1 put on stock 2; $\rho = 0.4$, $V_0 = -\$6.4268$, simulated directly over a 10-day horizon using Cholesky-correlated log returns, seed `7005`):

| Method | 10-Day 99% VaR | 10-Day 99% ES | Key Takeaway |
| :--- | :---: | :---: | :--- |
| **Delta-Only (Linear)** | **$3.61** | **$4.13** | Understates tail risk due to negative gamma |
| **Partial Simulation (Delta-Gamma)** | **$4.66** | **$5.55** | Captures second-order curvature across 1M paths |
| **Full BSM Repricing** *(with time decay)* | **$4.37** | **$5.21** | Exact revaluation at $T - 10/252$; theta helps the writer |

*(Without time decay, full BSM revaluation yields **$4.58** VaR.)*

## Additional Highlights
- **Binomial Trees & Early Exercise:** Two-step European call ($c_0 = \$1.6351$), European put ($p_0 = \$1.3759$), node-by-node put-call parity checks, and American put valuation ($P_0 = \$1.6456$, optimal early exercise at $S_d = \$47.50$).
- **Historical Volatility & Stochastic Calculus:** Itô's lemma transformations, BSM PDE verification, and annualized historical volatility estimation ($\hat{\sigma} = 20.79\%$, SE $= 3.93\%$).
- **Volatility Term Structure:** EWMA ($\lambda = 0.94$) vs. mean-reverting GARCH(1,1) updates, continuous-time diffusion equivalence, and shock-decay profiles over 20/40/60-day horizons.

---

## Visual Highlights
<img width="1200" height="800" alt="PS1_Q11_13" src="https://github.com/user-attachments/assets/36c4e4ea-c803-4bd6-989e-6c722fa3302e" />
<img width="1300" height="750" alt="PS1_Q8_23" src="https://github.com/user-attachments/assets/d5acfb31-ef46-4527-9c29-b6456b0e71a0" />


<img width="1300" height="750" alt="PS3_Q20_8" src="https://github.com/user-attachments/assets/c3f039c3-667f-43d3-86e2-875bd8885739" />
<img width="1400" height="650" alt="PS2_Q13_27" src="https://github.com/user-attachments/assets/48db36c4-a834-4cba-b2d8-f903d1664757" />

*(Optional: you can add the generated VaR histogram PNG from `03_options_var_es_and_garch.R` right below!)*

---

## Repository Structure
```text
├── src/
│   ├── 01_option_bounds_and_binomial_trees.R   # Payoffs, parity arbitrage, binomial trees
│   ├── 02_ito_lemma_and_bsm_valuation.R        # Itô's lemma, BSM pricing, historical vol
│   └── 03_options_var_es_and_garch.R           # 1M-path VaR/ES (Cholesky MC), EWMA/GARCH(1,1)
├── figures/                                    # Auto-generated PNG charts
└── outputs/                                    # Result logs (.txt) and summary tables (.csv)
