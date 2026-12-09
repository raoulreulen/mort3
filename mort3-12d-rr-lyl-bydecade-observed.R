#===============================================================================
# mort3-12d-rr-lyl-bydecade-observed.R
# Years of life lost by decade of diagnosis over an age window that every decade
# has actually been observed in (no projection). Survivors alive at age 20;
# years lost between age 20 and tau (30 and 35) = area under the cause-specific
# Aalen-Johansen cumulative incidence curves (Andersen decomposition, as 12a/12c),
# with delayed entry. Population years lost over the same window from the 2022
# E&W period life table, weighted to the sex mix of survivors alive at 20.
# 95% CI: percentile bootstrap (B = 500, resampling survivors within decade).
# Cancer type is not used, so the 11/12-code issue in prepforstset does not arise.
# Inputs : $temp/x-mort3-prepforstset.dta, $rates/allcauses.dta
# Outputs: $output/table_lyl_bydecade_observed.csv
#          $output/lyl_bydecade_observed_checks.txt
# RCR (Claude-assisted), 10 Dec 2026
#===============================================================================
suppressMessages({ library(haven); library(dplyr); library(tidyr); library(survival) })
temp <- "/Users/raoulreulen/Documents/TEMPWORK"
od <- "/Users/raoulreulen/Library/CloudStorage/OneDrive-UniversityofBirmingham/mort3"
rates <- file.path(od, "rates"); output <- file.path(od, "output")
A0 <- 20; TAUS <- c(30, 35); B <- 500; set.seed(20261210)
sink(file.path(output, "lyl_bydecade_observed_checks.txt"), split = TRUE)

d <- read_dta(file.path(temp, "x-mort3-prepforstset.dta"))
cl <- c("Alive", "Recurrence", "SPN", "Circulatory", "Other")
dec_lab <- c("1900" = "<1970", "1970" = "1970-79", "1980" = "1980-89", "1990" = "1990-99", "2000" = "2000-06")
d <- d %>%
  mutate(ageent = as.numeric(doe - dob) / 365.25, ageexit = as.numeric(dox - dob) / 365.25,
         dead = !is.na(allcauses) & allcauses == 1,
         cause = case_when(!dead ~ "Alive", recur == 1 ~ "Recurrence", spn == 1 ~ "SPN",
                           circulation == 1 ~ "Circulatory", TRUE ~ "Other"),
         cause = factor(cause, levels = cl),
         dec = factor(dec_lab[as.character(decdxcat)], levels = dec_lab),
         agedx = as.numeric(agedx)) %>%
  select(ageent, ageexit, cause, sex, dec, agedx)
stopifnot(all(d$ageexit > d$ageent), !any(is.na(d$dec)))
cat("Survivors:", nrow(d), " deaths:", sum(d$cause != "Alive"), "\n")

# ---- how much of the window has each decade been observed in?
cat("\nSurvivors under observation at exact ages, by decade of diagnosis:\n")
risk <- sapply(c(20, 25, 30, 33, 35), function(a) tapply(d$ageent <= a & d$ageexit > a, d$dec, sum))
colnames(risk) <- paste0("age", c(20, 25, 30, 33, 35)); print(risk)
cat("\nMaximum attained age observed, by decade:\n"); print(round(tapply(d$ageexit, d$dec, max), 1))
cat("\nMean age at diagnosis of survivors under observation at ages 20 / 30 / 35, by decade:\n")
print(round(sapply(c(20, 30, 35), function(a) tapply(ifelse(d$ageent <= a & d$ageexit > a, d$agedx, NA), d$dec, mean, na.rm = TRUE)), 1))
cat("\nDeaths between ages 20 and 35 by decade and cause:\n")
print(with(d[d$ageexit > 20 & d$ageexit <= 35 & d$cause != "Alive", ], table(dec, droplevels(cause))))

# ---- years lost by cause between a0 and tau
lyl <- function(dd, tau, a0 = A0) {
  dd <- dd[dd$ageexit > a0 & dd$ageent < tau, ]
  dd$start <- pmax(dd$ageent, a0); dd$id <- seq_len(nrow(dd))
  dd$stop <- pmin(dd$ageexit, tau); dd$ev <- dd$cause; dd$ev[dd$ageexit > tau] <- "Alive"
  fit <- survfit(Surv(start, stop, ev) ~ 1, data = dd, id = id)
  ps <- fit$pstate; colnames(ps) <- fit$states; tt <- c(a0, fit$time, tau)
  out <- setNames(numeric(length(cl) - 1), cl[-1])
  for (k in cl[-1]) if (k %in% colnames(ps)) { y <- c(0, ps[, k]); out[k] <- sum(y * diff(tt)) }
  c(out, Total = sum(out), CumMort = 100 * (1 - ps[nrow(ps), 1]))
}
# ---- population years lost over the window (2022 E&W), piecewise-constant hazard
r22 <- read_dta(file.path(rates, "allcauses.dta")) %>% filter(yeargrp == 2022) %>% select(sex, ageband, newrate)
pop_lyl <- function(sx, tau, a0 = A0) {
  r <- sapply(a0:(tau - 1), function(a) r22$newrate[r22$sex == sx & r22$ageband == pmin(5 * floor(a / 5), 85)])
  S <- cumprod(c(1, exp(-r)))[seq_along(r)]
  (tau - a0) - sum(S * (1 - exp(-r)) / r)
}

res <- list()
for (tau in TAUS) for (g in levels(d$dec)) {
  dd <- d[d$dec == g, ]
  est <- lyl(dd, tau)
  bs <- replicate(B, lyl(dd[sample.int(nrow(dd), replace = TRUE), ], tau))
  at <- dd[dd$ageent <= A0 & dd$ageexit > A0, ]; pm <- mean(at$sex == 1)
  pl <- pm * pop_lyl(1, tau) + (1 - pm) * pop_lyl(2, tau)
  ci <- apply(bs, 1, quantile, c(.025, .975))
  res[[length(res) + 1]] <- data.frame(decade = g, a0 = A0, tau = tau, n_at20 = nrow(at),
    n_at_tau = sum(dd$ageent <= tau - 0.01 & dd$ageexit > tau - 0.01), measure = names(est), est = est,
    lo = ci[1, ], hi = ci[2, ], pop_lyl = pl, row.names = NULL)
}
res <- bind_rows(res) %>% mutate(excess = ifelse(measure == "Total", est - pop_lyl, NA))
write.csv(res, file.path(output, "table_lyl_bydecade_observed.csv"), row.names = FALSE)
fmt <- function(e, l, h, k = 2) sprintf(paste0("%.", k, "f (%.", k, "f to %.", k, "f)"), e, l, h)
for (tau in TAUS) {
  cat("\n=== Years of life lost between ages", A0, "and", tau, "(max", tau - A0, "), by decade of diagnosis ===\n")
  w <- res %>% filter(tau == !!tau) %>% mutate(s = fmt(est, lo, hi)) %>% select(decade, n_at20, n_at_tau, pop_lyl, measure, s) %>%
    pivot_wider(names_from = measure, values_from = s) %>% mutate(pop_lyl = round(pop_lyl, 2))
  print(as.data.frame(w), row.names = FALSE)
}
sink()
