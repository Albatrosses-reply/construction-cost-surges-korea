# Full regression tables for the main text (run after finalize_tables.py).
#   tables/tab_f1_starts_avg.tex     Table 5: average-response projection of starts: c_t and the sum of lags 1-4 of every control
#   tables/tab_f2_starts_regime.tex  Table 6: regime projection of starts: c_t, c_t x D_t, D_t, total effect, sums of lags
#   tables/tab_f3_region.tex         Table 10: pooled projection with region-specific responses, sums of lags, test of equal responses
#   tables/tab_f4_price_avg.tex      Table 7: average-response projection of new-sale prices
#   tables/tab_f5_price_regime.tex   Table 8: regime projection of new-sale prices
#   tables/tab_t10_paths.tex, tab_t6_new.tex, tab_t7_robust_avg.tex (Tables 11, 12, 13): specification block completed (cells unchanged)
#   out/full_tables_coef.csv, out/full_tables_stats.csv, out/full_tables.json
# The estimates reproduce est_main.csv, est_region.csv, t5_price_new.csv and tA2_lagsums_new.csv; the script stops if they differ.
args <- commandArgs(trailingOnly = FALSE); f <- sub("--file=", "", args[grep("--file=", args)]); if (length(f)) setwd(dirname(normalizePath(f)))
suppressPackageStartupMessages({library(dplyr); library(fixest); library(jsonlite)})
src <- readLines("n1_estimate.R"); stop_at <- grep("^# -+ 1\\) OLS-LP", src)
eval(parse(text = src[1:(stop_at - 1)]))            # data, lags, fit_ols(), total(), ctrl(), dep(), dk(), pv()

VARS <- c("l_start_pri", "yoy_CCI", "l_permit_flow", "l_unsold_pri", "l_hh", "l_apt_trd", "l_apt_price_idx", MX)
LAB  <- c(l_start_pri = "Log housing starts", yoy_CCI = "Construction cost growth",
          l_permit_flow = "Housing permits (monthly, log)", l_unsold_pri = "Unsold housing units (log)",
          l_hh = "Registered households (log)", l_apt_trd = "Apartment transaction volume (log)",
          l_apt_price_idx = "Apartment sales price index (log)", rate_k3y = "Three-year Treasury yield",
          spread_corp3y = "Corporate--Treasury spread", l_ppi = "Producer price index (log)",
          l_fx_usdkrw = "KRW/USD exchange rate (log)", l_average_sale_price = "Log average new-sale price")
lagsum <- function(e, v, p = P_MAIN) { tt <- paste0(v, "_L", 1:p); b <- coef(e); V <- vcov(e); c(b = sum(b[tt]), se = sqrt(sum(V[tt, tt]))) }
one <- function(e, k) c(b = unname(coef(e)[k]), se = unname(se(e)[k]))
rowdf <- function(tab, model, h, term, x) data.frame(tab = tab, model = model, h = h, term = term, b = unname(x["b"]), se = unname(x["se"]))
collect <- function(tab, model, h, e, vars, nreg) {
  cf <- bind_rows(rowdf(tab, model, h, "c", one(e, "yoy_CCI")),
                  bind_rows(lapply(vars, function(v) rowdf(tab, model, h, paste0("sum:", v), lagsum(e, v)))))
  if (model == "reg") cf <- bind_rows(cf, rowdf(tab, model, h, "cxD", one(e, "yoy_CCI_regime")), rowdf(tab, model, h, "D", one(e, "regime_dummy")),
                                      rowdf(tab, model, h, "total", total(e, c("yoy_CCI", "yoy_CCI_regime"))))
  stopifnot(nobs(e) %% nreg == 0)
  list(cf = cf, st = data.frame(tab = tab, model = model, h = h, n = nobs(e), months = nobs(e) / nreg, regions = nreg, r2 = unname(r2(e, "r2"))))
}

# ---------------------------------------------------------------- starts: average and regime projections
HS <- c(0, 3, 6, 9, 12, 15, 18, 24)
S <- lapply(HS, function(h) list(collect("starts", "avg", h, fit_ols(d0, h, P_MAIN, "avg"), VARS, length(regs)),
                                 collect("starts", "reg", h, fit_ols(d0, h, P_MAIN, "reg"), VARS, length(regs))))
# ---------------------------------------------------------------- regions: pooled projection with region x c_t
HG <- c(0, 6, 12, 18, 24)
G <- lapply(HG, function(h) {
  e <- fit_ols(d0, h, P_MAIN, "region")
  tot <- bind_rows(lapply(regs, function(r) rowdf("region", "region", h, paste0("tot:", r), total(e, if (r == "seoul") "yoy_CCI" else c("yoy_CCI", paste0("c_x_", r))))))
  sm <- bind_rows(lapply(VARS, function(v) rowdf("region", "region", h, paste0("sum:", v), lagsum(e, v))))
  W <- wald(e, keep = "^c_x_", print = FALSE)
  list(cf = bind_rows(tot, sm), st = data.frame(tab = "region", model = "region", h = h, n = nobs(e), months = nobs(e) / length(regs), regions = length(regs),
                                               r2 = unname(r2(e, "r2")), eq_stat = unname(W$stat), eq_p = unname(W$p), eq_df = length(regs) - 1))
})
# ---------------------------------------------------------------- new-sale prices (same construction as n6)
sale <- read.csv("../data/panel_8_regions_newsale_price.csv", check.names = FALSE); sale$date <- as.Date(sale$Monthly2)
names(sale) <- gsub("\\.", "_", gsub(" ", "_", names(sale)))
sale <- sale %>% left_join(d0 %>% dplyr::select(date, region, l_permit_flow), by = c("date", "region")) %>% arrange(region, date)
sale <- sale %>% group_by(region) %>% mutate(tid = row_number()) %>% ungroup()
PV <- c("l_average_sale_price", "yoy_CCI", "l_permit_flow", "l_unsold_pri", "l_hh", "l_apt_trd", "l_apt_price_idx", MX)
for (v in c("l_average_sale_price", "yoy_CCI", HX, MX)) for (l in 1:P_MAIN) sale[[paste0(v, "_L", l)]] <- ave(sale[[v]], sale$region, FUN = function(x) dplyr::lag(x, l))
cp <- lag_terms(c("l_average_sale_price", "yoy_CCI", HX, MX), P_MAIN)
HP <- c(0, 5, 10, 15, 18, 24)
P <- lapply(HP, function(h) {
  dd <- sale %>% group_by(region) %>% mutate(y = dplyr::lead(l_average_sale_price, h) - l_average_sale_price_L1) %>% ungroup()
  ea <- feols(as.formula(paste("y ~ yoy_CCI +", paste(cp, collapse = " + "), "| region")), dd, panel.id = ~ region + tid, vcov = dk(h), notes = FALSE, warn = FALSE)
  er <- feols(as.formula(paste("y ~ yoy_CCI + regime_dummy + yoy_CCI_regime +", paste(cp, collapse = " + "), "| region")), dd, panel.id = ~ region + tid, vcov = dk(h), notes = FALSE, warn = FALSE)
  list(collect("price", "avg", h, ea, PV, length(regs)), collect("price", "reg", h, er, PV, length(regs)))
})
flat <- c(unlist(S, recursive = FALSE), G, unlist(P, recursive = FALSE))
CF <- bind_rows(lapply(flat, `[[`, "cf")); ST <- bind_rows(lapply(flat, `[[`, "st"))
CF$p <- pv(CF$b, CF$se)

# ---------------------------------------------------------------- reproduction gate against the saved estimates
g <- function(tab, model, h, term, col = "b") CF[CF$tab == tab & CF$model == model & CF$h == h & CF$term == term, col]
s <- function(tab, model, h, col) ST[ST$tab == tab & ST$model == model & ST$h == h, col]
tol <- 1e-8; chk <- function(a, b) stopifnot(length(a) == 1, abs(a - b) < tol)
m0 <- read.csv("out/est_main.csv")
for (h in HS) { x <- m0[m0$h == h, ]
  chk(g("starts", "avg", h, "c"), x$avg_b); chk(g("starts", "avg", h, "c", "se"), x$avg_se); chk(s("starts", "avg", h, "r2"), x$avg_r2); chk(s("starts", "avg", h, "n"), x$avg_n)
  chk(g("starts", "reg", h, "total"), x$reg_b); chk(g("starts", "reg", h, "total", "se"), x$reg_se); chk(g("starts", "reg", h, "c"), x$reg_beta)
  chk(g("starts", "reg", h, "c", "se"), x$reg_beta_se); chk(g("starts", "reg", h, "cxD"), x$reg_theta); chk(s("starts", "reg", h, "r2"), x$reg_r2) }
a0 <- read.csv("out/tA2_lagsums_new.csv")
for (h in intersect(HS, unique(a0$h))) for (v in VARS) { x <- a0[a0$h == h & a0$term == v, ]
  chk(g("starts", "avg", h, paste0("sum:", v)), x$b); chk(g("starts", "avg", h, paste0("sum:", v), "se"), x$se) }
r0 <- read.csv("out/est_region.csv")
for (h in HG) for (r in regs) { x <- r0[r0$h == h & r0$region == r, ]
  chk(g("region", "region", h, paste0("tot:", r)), x$b); chk(g("region", "region", h, paste0("tot:", r), "se"), x$se); chk(s("region", "region", h, "r2"), x$r2) }
p0 <- read.csv("out/t5_price_new.csv")
for (h in HP) { x <- p0[p0$h == h, ]
  chk(g("price", "avg", h, "c"), x$avg_b); chk(g("price", "avg", h, "c", "se"), x$avg_se); chk(s("price", "avg", h, "r2"), x$avg_r2); chk(s("price", "avg", h, "n"), x$avg_n)
  chk(g("price", "reg", h, "c"), x$beta); chk(g("price", "reg", h, "c", "se"), x$beta_se); chk(g("price", "reg", h, "total"), x$reg_b)
  chk(g("price", "reg", h, "total", "se"), x$reg_se); chk(s("price", "reg", h, "r2"), x$reg_r2) }
cat("reproduction gate passed: starts, lag sums, regions and prices match the saved estimates to 1e-8\n")

# Holm correction across the 40 region-horizon tests (as in n1)
RT <- CF[CF$tab == "region" & grepl("^tot:", CF$term), ]; RT$p_holm <- p.adjust(RT$p, "holm")
stopifnot(max(abs(RT$p_holm[order(RT$h, RT$term)] - {z <- r0; z$term <- paste0("tot:", z$region); z$p_holm[order(z$h, z$term)]})) < tol)

write.csv(CF, "out/full_tables_coef.csv", row.names = FALSE); write.csv(ST, "out/full_tables_stats.csv", row.names = FALSE)

# ---------------------------------------------------------------- LaTeX (tabular only)
stars <- function(p) ifelse(p < .01, "^{***}", ifelse(p < .05, "^{**}", ifelse(p < .1, "^{*}", "")))
num <- function(x, d = 3) { z <- formatC(x, format = "f", digits = d); ifelse(z == paste0("-", formatC(0, format = "f", digits = d)), formatC(0, format = "f", digits = d), z) }
comma <- function(n) formatC(n, format = "d", big.mark = "{,}")
pfmt <- function(p) ifelse(p < 0.001, "$<$0.001", num(p))
row <- function(l, v) paste0(l, " & ", paste(v, collapse = " & "), "\\\\")
coefrows <- function(tab, model, H, term, label, mark = NULL) {
  b <- sapply(H, function(h) g(tab, model, h, term)); se <- sapply(H, function(h) g(tab, model, h, term, "se"))
  bb <- paste0("$", num(b), stars(pv(b, se)), "$"); if (!is.null(mark)) bb <- paste0(sub("\\$$", "", bb), ifelse(mark, "\\,\\dagger$", "$"))
  c(row(label, bb), row("", paste0("$(", num(se), ")$")))
}
ctrlrows <- function(tab, model, H, vars) unlist(lapply(vars, function(v) coefrows(tab, model, H, paste0("sum:", v), paste0("\\quad ", LAB[v]))))
bottom <- function(tab, model, H, extra = NULL) c("\\midrule",
  row("\\quad Region fixed effects", rep("Yes", length(H))), extra,
  row("\\quad $R^2$", num(sapply(H, function(h) s(tab, model, h, "r2")))),
  row("\\quad Observations", comma(sapply(H, function(h) s(tab, model, h, "n")))),
  row("\\quad Months", sapply(H, function(h) s(tab, model, h, "months"))),
  row("\\quad Regions", sapply(H, function(h) s(tab, model, h, "regions"))),
  "\\bottomrule", "\\end{tabular}")
head <- function(H, dv, first) { n <- length(H); c(
  sprintf("\\begin{tabular}{@{}l %s@{}}", paste(rep("c", n), collapse = "")), "\\toprule",
  sprintf("& \\multicolumn{%d}{c}{%s}\\\\", n, dv), sprintf("\\cmidrule(l){2-%d}", n + 1),
  row(first, paste0("$", H, "$")), row("", paste0("(", seq_len(n), ")")), "\\midrule") }
blk <- function(n, t) sprintf("\\multicolumn{%d}{@{}l}{\\textit{%s}}\\\\[1pt]", n + 1, t)
DVS <- "OLS local projection. Dependent variable: $\\ln(1+\\mathrm{starts})_{i,t+h}-\\ln(1+\\mathrm{starts})_{i,t-1}$"
DVG <- "\\shortstack{OLS local projection. Dependent variable: cumulative\\\\change in log housing starts, $t-1$ to $t+h$}"
DVP <- "\\shortstack{OLS local projection. Dependent variable: cumulative change\\\\in the log average new-sale price, $t-1$ to $t+h$}"
avg_tab <- function(tab, H, dv, vars, file) writeLines(c(
  "% structure: rows = regressors (current cost growth, sums of lag coefficients), columns = horizons; one LP per column; generated by n21_full_tables.R",
  head(H, dv, "Horizon $h$ (months)"),
  coefrows(tab, "avg", H, "c", "Construction cost growth $c_t$ ($\\beta_h$)"), "\\addlinespace[3pt]",
  blk(length(H), "Sum of coefficients on lags 1--4"), ctrlrows(tab, "avg", H, vars), bottom(tab, "avg", H)), file)
reg_tab <- function(tab, H, dv, vars, file) writeLines(c(
  "% structure: rows = regressors (cost growth, regime terms, total effect, sums of lag coefficients), columns = horizons; one LP per column; generated by n21_full_tables.R",
  head(H, dv, "Horizon $h$ (months)"),
  coefrows(tab, "reg", H, "c", "Construction cost growth $c_t$ ($\\beta_h$)"),
  coefrows(tab, "reg", H, "cxD", "$c_t\\times D_t$ ($\\theta_h$)"),
  coefrows(tab, "reg", H, "D", "High-cost regime $D_t$"), "\\addlinespace[3pt]",
  sub("^ &", "\\\\quad ($\\\\beta_h{+}\\\\theta_h$) &", coefrows(tab, "reg", H, "total", "Total effect in the high-cost regime")), "\\addlinespace[3pt]",
  blk(length(H), "Sum of coefficients on lags 1--4"), ctrlrows(tab, "reg", H, vars), bottom(tab, "reg", H)), file)
avg_tab("starts", HS, DVS, VARS, "tables/tab_f1_starts_avg.tex"); reg_tab("starts", HS, DVS, VARS, "tables/tab_f2_starts_regime.tex")
avg_tab("price", HP, DVP, PV, "tables/tab_f4_price_avg.tex"); reg_tab("price", HP, DVP, PV, "tables/tab_f5_price_regime.tex")

RN <- c(seoul = "Seoul", busan = "Busan", daegu = "Daegu", incheon = "Incheon", gwangju = "Gwangju", daejeon = "Daejeon", ulsan = "Ulsan", gyeonggi = "Gyeonggi")
regrows <- unlist(lapply(regs, function(r) { mk <- sapply(HG, function(h) RT$p_holm[RT$h == h & RT$term == paste0("tot:", r)] < 0.10)
  coefrows("region", "region", HG, paste0("tot:", r), paste0("\\quad ", RN[r]), mark = mk) }))
writeLines(c(
  "% structure: rows = region-specific responses and sums of lag coefficients, columns = horizons; one pooled LP per column; generated by n21_full_tables.R",
  head(HG, DVG, "Horizon $h$ (months)"),
  blk(length(HG), "Response to construction cost growth $c_t$, by region"), regrows, "\\addlinespace[3pt]",
  blk(length(HG), "Sum of coefficients on lags 1--4 (common to all regions)"), ctrlrows("region", "region", HG, VARS),
  bottom("region", "region", HG, extra = row("\\quad Equal responses across regions, $p$-value", pfmt(sapply(HG, function(h) s("region", "region", h, "eq_p")))))),
  "tables/tab_f3_region.tex")

# ---------------------------------------------------------------- matrix tables: complete the specification block, cells unchanged
patch <- function(file, newbottom) { L <- readLines(file); i <- max(grep("^\\\\midrule", L)); writeLines(c(L[1:i], newbottom, "\\bottomrule", "\\end{tabular}"), file) }
gx <- function(res, sp, pn, h, col, key = "spec") sapply(sp, function(z) { x <- res[res$panel == pn & res[[key]] == z & res$h == h, col]; if (length(x)) x else NA })
fmt <- function(x, f) ifelse(is.na(x), "", f(x))
r10 <- read.csv("out/est_paths.csv"); sp10 <- c("baseline", "yield", "yield_spread", "price", "all", "pre2020")
yn <- function(v) ifelse(v, "Yes", "No")
patch("tables/tab_t10_paths.tex", c(
  row("\\quad Region fixed effects; lags 1--4 of all variables", rep("Yes", 6)),
  row("\\quad Realized change in the Treasury yield", yn(c(F, T, T, F, T, F))),
  row("\\quad Realized change in the corporate--Treasury spread", yn(c(F, F, T, F, T, F))),
  row("\\quad Realized change in the resale price index", yn(c(F, F, F, T, T, F))),
  row("\\quad Realized change in apartment transactions", yn(c(F, F, F, F, T, F))),
  row("\\quad Surprise dates", c(rep("All", 5), "To 2019:12")),
  row("\\quad Observations ($h=0$)", comma(gx(r10, sp10, "avg", 0, "n"))),
  row("\\quad Observations ($h=24$)", comma(gx(r10, sp10, "avg", 24, "n"))),
  row("\\quad $R^2$, Panel A ($h=0$)", num(gx(r10, sp10, "avg", 0, "r2"))),
  row("\\quad $R^2$, Panel A ($h=24$)", num(gx(r10, sp10, "avg", 24, "r2"))),
  row("\\quad $R^2$, Panel B ($h=0$)", fmt(gx(r10, sp10, "reg", 0, "r2"), num)),
  row("\\quad $R^2$, Panel B ($h=24$)", fmt(gx(r10, sp10, "reg", 24, "r2"), num))))
r7 <- read.csv("out/est_robust_avg.csv"); sp7 <- c("baseline", "no_daegu", "weighted", "contemp_macro")
patch("tables/tab_t7_robust_avg.tex", c(
  row("\\quad Region fixed effects; lags 1--4 of all variables", rep("Yes", 4)),
  row("\\quad Same-month PPI, Treasury yield and spread", c("No", "No", "No", "Yes")),
  row("\\quad Weighted by mean monthly starts", c("No", "No", "Yes", "No")),
  row("\\quad Regions", c("8", "7", "8", "8")),
  row("\\quad Observations ($h=0$)", comma(gx(r7, sp7, "avg", 0, "n"))),
  row("\\quad Observations ($h=24$)", comma(gx(r7, sp7, "avg", 24, "n"))),
  row("\\quad $R^2$, Panel A ($h=0$)", num(gx(r7, sp7, "avg", 0, "r2"))),
  row("\\quad $R^2$, Panel A ($h=24$)", num(gx(r7, sp7, "avg", 24, "r2"))),
  row("\\quad $R^2$, Panel B ($h=0$)", num(gx(r7, sp7, "reg", 0, "r2"))),
  row("\\quad $R^2$, Panel B ($h=24$)", num(gx(r7, sp7, "reg", 24, "r2")))))
r6 <- read.csv("out/est_robust.csv"); r6$panel <- "reg"; sp6 <- c("c01_base_p4", "c02_p2", "c03_p3", "c09_reglags", "c06_top10", "c07_ex_gg", "c08_ex_dg")
patch("tables/tab_t6_new.tex", c(
  row("\\quad Region fixed effects", rep("Yes", 7)),
  row("\\quad Lags of starts, cost growth and controls", c("4", "2", "3", "4", "4", "4", "4")),
  row("\\quad Lags 1--4 of $D_t$ and $c_t\\times D_t$", c("No", "No", "No", "Yes", "No", "No", "No")),
  row("\\quad Regions", c("8", "8", "8", "8", "8", "7", "7")),
  row("\\quad Observations ($h=0$)", comma(gx(r6, sp6, "reg", 0, "n", "col"))),
  row("\\quad Observations ($h=24$)", comma(gx(r6, sp6, "reg", 24, "n", "col"))),
  row("\\quad $R^2$ ($h=0$)", num(gx(r6, sp6, "reg", 0, "r2", "col"))),
  row("\\quad $R^2$ ($h=24$)", num(gx(r6, sp6, "reg", 24, "r2", "col")))))

# ---------------------------------------------------------------- ledger
jt <- read.csv("out/joint_tests.csv")
rng <- function(tab, model, H, term) { x <- sapply(H, function(h) g(tab, model, h, term)); c(min = min(x), max = max(x)) }
write_json(list(
  starts_avg_lagsum_starts_range = rng("starts", "avg", HS, "sum:l_start_pri"),
  starts_reg_lagsum_starts_range = rng("starts", "reg", HS, "sum:l_start_pri"),
  region_equal_p = setNames(as.list(sapply(HG, function(h) s("region", "region", h, "eq_p"))), paste0("h", HG)),
  joint_tests = jt,
  coef = CF, stats = ST), "out/full_tables.json", auto_unbox = TRUE, pretty = TRUE, digits = 10)
cat("full tables written\n")
print(ST[ST$tab == "region", c("h", "eq_stat", "eq_p")], digits = 4)
