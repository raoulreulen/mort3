#==============================================================================
# mort3-11e-rr-lel-period.R
# PERIOD (Brenner-type) estimate of remaining life expectancy and loss in
# expectation of life: excess mortality estimated from follow-up in the calendar
# window 1 Jan 2013 - 31 Dec 2022 only. Each survivor contributes the ages they
# passed through inside the window (left truncation at the window start or at
# 5-year survival, whichever is later). Same model form as mort3-11a (flexible
# parametric relative survival, attained-age timescale, rcs(log age, 5 df),
# bhazard = England & Wales all-cause rate), covariates cancer type + sex
# (decade of diagnosis omitted: in a period window it is confounded with age).
# Expected LE: 2022 E&W period table. LE by integration to age 100; 95% CI from
# NSIM multivariate-normal draws. Standardised to the cancer type x sex mix of
# survivors under follow-up (inside the window) at each index age.
# Inputs : $temp/x-mort3-prepforstset.dta, $rates/allcauses.dta
# Outputs: $output/table_lel_period.csv, $output/lel_period_checks.txt
# RCR (Claude-assisted), 29 Nov 2026
#==============================================================================
suppressPackageStartupMessages({ library(haven); library(data.table); library(rstpm2); library(MASS) })
set.seed(20261129)
od <- "/Users/raoulreulen/Library/CloudStorage/OneDrive-UniversityofBirmingham/mort3"
rates <- file.path(od, "rates"); output <- file.path(od, "output")
temp <- "/Users/raoulreulen/Documents/TEMPWORK"
checkfile <- file.path(output, "lel_period_checks.txt"); cat("", file = checkfile)
note <- function(...) { msg <- sprintf(...); cat(msg, "\n"); cat(msg, "\n", file = checkfile, append = TRUE) }

WSTART <- as.Date("2013-01-01"); WEND <- as.Date("2022-12-31")
NSIM <- 500; A0S <- c(20, 30, 40, 50); AMAX <- 100; STEP <- 0.1
DIAGLAB <- c("leukaemia","Hodgkin lymphoma","non-Hodgkin lymphoma","CNS","neuroblastoma",
             "heritable retinoblastoma","non-heritable retinoblastoma","Wilms","bone","soft tissue sarcoma","other")

d <- as.data.table(read_dta(file.path(temp, "x-mort3-prepforstset.dta")))
d <- d[, .(indexno, sex = as.integer(sex), diag = as.integer(diag), dob, doe, dox,
           event = as.integer(!is.na(allcauses) & allcauses == 1))]

# Cancer type coding guard: the analysis file is produced by either mort3-01b-rrhb-gencodcats.do
# (11 groups, AML within leukaemia: the coding used for all LEL/LYL tables) or by
# mort3-01b-rr-gencodcats.do (12 groups, AML separate as code 2, other = 12). Harmonise to 11 groups.
if (max(d$diag, na.rm = TRUE) == 12) {
  note("Analysis file has 12 cancer type codes (AML separate): merging AML into leukaemia and recoding to the 11-group scheme")
  d[, diag := ifelse(diag == 2L, 1L, ifelse(diag >= 3L, diag - 1L, diag))]
}
stopifnot(all(d$diag %in% 1:11))
d[, dox := pmin(dox, WEND)]
d[, event := as.integer(event == 1 & dox <= WEND)]
d[, entry := pmax(doe, WSTART)]
nall <- nrow(d)
d <- d[dox > entry]
d[, age0 := as.numeric(entry - dob) / 365.25]
d[, age1 := as.numeric(dox - dob) / 365.25]
note("Period window %s to %s: %d of %d survivors contribute; deaths in window = %d",
     WSTART, WEND, nrow(d), nall, sum(d$event))
yrfrac <- function(dt) { y <- as.integer(format(dt, "%Y")); y + as.numeric(dt - as.Date(paste0(y, "-01-01"))) / (365 + (y %% 4 == 0 & (y %% 100 != 0 | y %% 400 == 0))) }
d[, cal0 := yrfrac(entry)]
rt <- as.data.table(read_dta(file.path(rates, "allcauses.dta")))[, .(sex = as.integer(sex), ageband, yeargrp, newrate)]
setkey(rt, sex, ageband, yeargrp)

# split by age band x calendar year for the expected-deaths check and the exit-rate lookup
d[, pid := .I]
cuts <- d[, {
  bands <- seq(5, 85, 5)
  jans <- seq(ceiling(cal0), floor(cal0 + (age1 - age0)) + 1, by = 1)
  ages_jan <- age0 + (jans - cal0)
  cp <- sort(unique(c(age0, bands[bands > age0 & bands < age1], ages_jan[ages_jan > age0 & ages_jan < age1], age1)))
  .(age_start = cp[-length(cp)], age_end = cp[-1])
}, by = .(pid, sex, diag, age0, age1, cal0, event)]
cuts[, last := age_end == age1]
cuts[, event := as.integer(event == 1 & last)]
cuts[, ageband := pmin(85, 5 * floor(age_start / 5))]
cuts[, yeargrp := pmin(2024, pmax(1950, floor(cal0 + (age_start - age0) + 1e-9)))]
cuts <- merge(cuts, rt, by = c("sex", "ageband", "yeargrp"), all.x = TRUE)
stopifnot(!anyNA(cuts$newrate))
cuts[, py := age_end - age_start]
O <- sum(cuts$event); E <- sum(cuts$py * cuts$newrate); PY <- sum(cuts$py)
note("Window: observed deaths = %d, expected = %.1f, person-years = %.0f, SMR = %.2f", O, E, PY, O / E)
note("Attained age in window: min %.1f, median %.1f, max %.1f; person-years above 60 = %.0f, above 70 = %.0f",
     min(d$age0), median(cuts[, rep(age_start, 1)]), max(d$age1), cuts[age_start >= 60, sum(py)], cuts[age_start >= 70, sum(py)])
for (a0 in A0S) note("  survivors under follow-up in window at age %d: %d", a0, d[age0 <= a0 & age1 > a0, .N])

# person-level records with the expected rate at exit (likelihood-equivalent for stpm2 + bhazard)
p1 <- cuts[last == TRUE, .(pid, sex, diag, age_start = age0, age_end = age1, event, newrate)]
stopifnot(nrow(p1) == nrow(d))
p1[, `:=`(fdiag = factor(diag, levels = 1:11, labels = DIAGLAB), fsex = factor(sex, levels = 1:2, labels = c("male", "female")))]
fit <- stpm2(Surv(age_start, age_end, event) ~ fdiag + fsex, data = p1, bhazard = p1$newrate, df = 5)
cf <- coef(fit); V <- vcov(fit)
note("Model: rcs(log age, 5 df) + cancer type + sex; AIC %.1f; max SE %.2f", AIC(fit), max(sqrt(diag(V))))
hr <- exp(cf[!grepl("nsx", names(cf))])
for (nm in names(hr)) note("  %-45s %.2f", nm, hr[nm])

# ---- diagnostics: observed vs model-implied deaths by attained age inside the window
cuts[, mid := (age_start + age_end) / 2]
cuts[, midr := round(mid, 1)]
u <- unique(cuts[, .(midr, diag, sex)])
ndx <- data.frame(age_start = 5, age_end = u$midr, event = 0, newrate = 0,
                  fdiag = factor(u$diag, levels = 1:11, labels = DIAGLAB), fsex = factor(u$sex, levels = 1:2, labels = c("male", "female")))
ch <- function(t) as.numeric(exp(predict(fit, newdata = transform(ndx, age_end = t), type = "lpmatrix") %*% cf))
u[, hexc := (ch(midr + 0.05) - ch(midr - 0.05)) / 0.1]   # excess hazard = d/dt exp(eta), via the design matrix
if (anyNA(u$hexc)) note("  WARNING: %d of %d hazard predictions NA (ages %s)", sum(is.na(u$hexc)), nrow(u), paste(range(u[is.na(hexc)]$midr), collapse = "-"))
cuts <- merge(cuts, u, by = c("midr", "diag", "sex"), all.x = TRUE)
cuts[, Opred := (newrate + hexc) * py]
smr_age <- cuts[, .(O = sum(event), E = sum(py * newrate), Opred = sum(Opred), py = sum(py)), by = .(agegrp = cut(mid, c(0, 20, 30, 40, 50, 60, 70, 80, 110), right = FALSE))][order(agegrp)]
note("Observed vs model-implied deaths by attained age (window):")
for (i in seq_len(nrow(smr_age))) note("  %-9s py=%6.0f O=%4d  E=%6.1f  obs SMR %5.2f  model-implied deaths %6.1f (SMR %5.2f)",
     as.character(smr_age$agegrp[i]), smr_age$py[i], smr_age$O[i], smr_age$E[i], smr_age$O[i] / smr_age$E[i], smr_age$Opred[i], smr_age$Opred[i] / smr_age$E[i])
note("Model-implied total deaths %.0f vs observed %d", sum(cuts$Opred), O)
# sensitivity: spline df and window start
for (k in c(4)) { fk <- stpm2(Surv(age_start, age_end, event) ~ fdiag + fsex, data = p1, bhazard = p1$newrate, df = k); note("  df=%d AIC %.1f", k, AIC(fk)) }
note("  df=5 AIC %.1f (used)", AIC(fit))

# expected mortality 2022 (same construction as 11a)
pop22 <- rt[yeargrp == 2022]
pop_single <- function(sx) {
  r <- pop22[sex == sx][order(ageband)]
  mid <- ifelse(r$ageband == 85, 90, r$ageband + 2.5); lr <- log(r$newrate); ages <- seq(0, AMAX, STEP)
  slope_end <- (lr[length(lr)] - lr[length(lr) - 1]) / (mid[length(mid)] - mid[length(mid) - 1])
  lh <- approx(mid, lr, xout = ages, rule = 2)$y
  lh[ages > max(mid)] <- lr[length(lr)] + slope_end * (ages[ages > max(mid)] - max(mid))
  data.table(sex = sx, age = ages, hexp = exp(lh))
}
pop <- rbind(pop_single(1), pop_single(2)); setkey(pop, sex, age)
pop[, Hexp := c(0, cumsum((hexp[-1] + hexp[-.N]) / 2 * diff(age))), by = sex]
grid <- pop$age[pop$sex == 1]
S_exp_cond <- function(sx, a0) { H <- pop[sex == sx]$Hexp; H0 <- approx(grid, H, a0)$y; out <- exp(-(H - H0)); out[grid < a0] <- NA; out }
integ <- function(y, x = grid) { ok <- !is.na(y); x <- x[ok]; y <- y[ok]; sum((y[-1] + y[-length(y)]) / 2 * diff(x)) }
exp_le <- CJ(sex = 1:2, a0 = A0S)[, .(exp_le = integ(S_exp_cond(sex, a0))), by = .(sex, a0)]

# model relative survival per profile, LE by simulation
profiles <- CJ(diag = 1:11, sex = 1:2)
profiles[, `:=`(fdiag = factor(diag, levels = 1:11, labels = DIAGLAB), fsex = factor(sex, levels = 1:2, labels = c("male", "female")), prof = .I)]
gpos <- grid[grid >= 5]
B <- cbind(cf, t(mvrnorm(NSIM, cf, V)))
lel_profile <- function(pr) {
  nd <- data.frame(age_start = 5, age_end = gpos, event = 0, newrate = 0, fdiag = pr$fdiag, fsex = pr$fsex)
  X <- predict(fit, newdata = nd, type = "lpmatrix"); cumexc <- exp(X %*% B)
  res <- list()
  for (a0 in A0S) {
    i0 <- which.min(abs(gpos - a0))
    Rc <- exp(-(sweep(cumexc, 2, cumexc[i0, ], "-"))); Rc[gpos < a0, ] <- NA
    Se <- S_exp_cond(pr$sex, a0)[grid >= 5]
    y <- Rc * Se; ok <- gpos >= a0; w <- diff(gpos[ok]); yy <- y[ok, , drop = FALSE]
    surv_le <- colSums((yy[-1, , drop = FALSE] + yy[-nrow(yy), , drop = FALSE]) / 2 * w)
    res[[length(res) + 1]] <- data.table(prof = pr$prof, a0 = a0, draw = 0:NSIM, surv_le = surv_le)
  }
  rbindlist(res)
}
sim <- rbindlist(lapply(seq_len(nrow(profiles)), function(i) lel_profile(profiles[i])))
sim <- merge(sim, profiles[, .(prof, diag, sex)], by = "prof")
sim <- merge(sim, exp_le, by = c("sex", "a0"))

run_group <- function(a0v, expr_str) {
  at <- d[age0 <= a0v & age1 > a0v]
  gexpr <- parse(text = expr_str)[[1]]
  at[, grp := eval(gexpr)]
  w <- at[, .N, by = .(diag, sex, grp)]
  allg <- copy(d)[, grp := eval(gexpr)]
  missing <- setdiff(unique(allg$grp), unique(w$grp))
  if (length(missing)) {
    w <- rbind(w, allg[grp %in% missing, .N, by = .(diag, sex, grp)])
    note("  a0=%d, grouping %s: groups %s have nobody under follow-up at a0; whole-group mix used", a0v, expr_str, paste(missing, collapse = ","))
  }
  w[, wt := N / sum(N), by = grp]
  natrisk <- at[, .(n_atrisk = .N), by = grp]
  x <- merge(sim[a0 == a0v], w, by = c("diag", "sex"), allow.cartesian = TRUE)
  z <- x[, .(surv_le = sum(wt * surv_le), exp_le = sum(wt * exp_le)), by = .(grp, draw)]
  z[, `:=`(lel = exp_le - surv_le, plost = 100 * (exp_le - surv_le) / exp_le)]
  out <- z[, .(a0 = a0v, exp_le = exp_le[draw == 0], surv_le = surv_le[draw == 0],
               surv_le_lo = quantile(surv_le[draw > 0], .025), surv_le_hi = quantile(surv_le[draw > 0], .975),
               lel = lel[draw == 0], lel_lo = quantile(lel[draw > 0], .025), lel_hi = quantile(lel[draw > 0], .975),
               plost = plost[draw == 0], plost_lo = quantile(plost[draw > 0], .025), plost_hi = quantile(plost[draw > 0], .975)), by = grp]
  merge(out, natrisk, by = "grp", all.x = TRUE)
}
res <- rbind(rbindlist(lapply(A0S, run_group, expr_str = "0L"))[, `:=`(group = "overall", level = "overall")],
             rbindlist(lapply(A0S, run_group, expr_str = "sex"))[, `:=`(group = "sex", level = c("male", "female")[grp])],
             rbindlist(lapply(A0S, run_group, expr_str = "diag"))[, `:=`(group = "diag", level = DIAGLAB[grp])])
res[, grp := NULL]
res[, `:=`(exp_age_reached = a0 + exp_le, surv_age_reached = a0 + surv_le)]
setnames(res, c("exp_le", "surv_le", "surv_le_lo", "surv_le_hi"), c("exp_rem_le", "surv_rem_le", "surv_rem_le_lo", "surv_rem_le_hi"))
setcolorder(res, c("group", "level", "a0", "n_atrisk", "exp_rem_le", "exp_age_reached", "surv_rem_le", "surv_rem_le_lo", "surv_rem_le_hi", "surv_age_reached"))
num <- setdiff(names(res), c("group", "level", "a0", "n_atrisk"))
res[, (num) := lapply(.SD, round, 2), .SDcols = num]
res[, window := "2013-2022"]
fwrite(res, file.path(output, "table_lel_period.csv"))
note("Period LEL (2013-2022 window), overall: %s", paste(sprintf("age %d: %.1f (%.1f-%.1f)", res[group == "overall"]$a0, res[group == "overall"]$lel, res[group == "overall"]$lel_lo, res[group == "overall"]$lel_hi), collapse = "; "))
note("Done.")
