#===============================================================================
# mort3-12c-rr-lyl-cifplot.R
# Stacked cause-specific cumulative incidence plots in the style of Plana-Ripoll
# et al. (lillies, PLoS One 2020, Fig 2): for survivors alive at an index age,
# the all-cause survival curve with the area above it split by cause of death.
# The area of each band between the index age and tau is the number of life
# years lost to that cause (the Andersen decomposition used in Table 5), so the
# figure is the picture behind Tables 4 and 5. The general population survival
# curve (2022 E&W period life table) is overlaid as a dashed line; the area
# between it and the survivors' curve is the excess.
# Aalen-Johansen estimates with delayed entry (survival::survfit, multi-state).
# Inputs : $temp/x-mort3-prepforstset.dta, $rates/allcauses.dta
# Outputs: $output/fig_lyl_cif_age20.png      overall, men, women (index age 20, tau 80)
#          $output/fig_lyl_cif_bydiag.png     by cancer type (index age 20, tau 80)
#          $output/fig_lyl_cif_data.csv       curves behind the figures
# RCR (Claude-assisted), 30 Nov 2026
#===============================================================================
suppressMessages({ library(haven); library(dplyr); library(tidyr); library(ggplot2); library(survival) })
temp <- "/Users/raoulreulen/Documents/TEMPWORK"
od <- "/Users/raoulreulen/Library/CloudStorage/OneDrive-UniversityofBirmingham/mort3"
rates <- file.path(od, "rates"); output <- file.path(od, "output")
A0 <- 20; TAU <- 80; MINRISK <- 25

d <- read_dta(file.path(temp, "x-mort3-prepforstset.dta"))
# coding guard: 12-group file (AML separate, other = 12) -> 11-group scheme used by all LEL/LYL output
if (max(d$diag, na.rm = TRUE) == 12) {
  cat("12 cancer type codes found: merging AML into leukaemia (11-group scheme)\n")
  d$diag <- ifelse(d$diag == 2, 1, ifelse(d$diag >= 3, d$diag - 1, d$diag))
}
stopifnot(all(d$diag %in% 1:11))
diag_lab <- c("1"="Leukaemia", "2"="Hodgkin lymphoma", "3"="Non-Hodgkin lymphoma", "4"="CNS tumour",
              "5"="Neuroblastoma", "6"="Heritable retinoblastoma", "7"="Non-heritable retinoblastoma",
              "8"="Wilms tumour", "9"="Bone sarcoma", "10"="Soft tissue sarcoma", "11"="Other")
cause_levels <- c("Alive", "Recurrence or progression", "Subsequent primary neoplasm", "Circulatory",
                  "Respiratory", "External", "Infection", "Other causes")
d <- d %>%
  mutate(ageent = as.numeric(doe - dob) / 365.25, ageexit = as.numeric(dox - dob) / 365.25,
         dead = !is.na(allcauses) & allcauses == 1,
         cause = case_when(!dead ~ "Alive", recur == 1 ~ "Recurrence or progression", spn == 1 ~ "Subsequent primary neoplasm",
                           circulation == 1 ~ "Circulatory", respiratory == 1 ~ "Respiratory", external == 1 ~ "External",
                           infection == 1 ~ "Infection", TRUE ~ "Other causes"),
         cause = factor(cause, levels = cause_levels),
         sexlab = factor(sex, levels = 1:2, labels = c("Men", "Women")),
         diaglab = factor(diag_lab[as.character(diag)], levels = diag_lab)) %>%
  select(ageent, ageexit, cause, sex, sexlab, diaglab)
stopifnot(all(d$ageexit > d$ageent), !any(is.na(d$cause)))
cat("Survivors:", nrow(d), " deaths:", sum(d$cause != "Alive"), "\n")

# ---- Aalen-Johansen state probabilities from index age a0, carried flat to tau (as lillies does)
aj_curve <- function(dd, a0 = A0, tau = TAU, step = 0.1) {
  dd <- dd[dd$ageexit > a0, ]
  dd$start <- pmax(dd$ageent, a0)
  dd$id <- seq_len(nrow(dd))
  fit <- survfit(Surv(start, ageexit, cause) ~ 1, data = dd, id = id)
  grid <- seq(a0, tau, by = step)
  st <- colnames(fit$pstate); if (is.null(st)) st <- fit$states
  sm <- summary(fit, times = grid, extend = TRUE)
  ps <- sm$pstate; colnames(ps) <- fit$states
  nr <- if (is.matrix(sm$n.risk)) rowSums(sm$n.risk) else sm$n.risk
  out <- as.data.frame(ps); out$age <- grid
  out$n_atrisk <- nrow(dd); out$max_obs <- max(dd$ageexit)
  # curves are drawn only while at least MINRISK survivors remain at risk (beyond that the
  # Aalen-Johansen estimate is a flat carry-forward of the last few deaths); the areas in Tables 4-5
  # still use the full range to tau, as lillies does
  out$age_cut <- if (any(nr < MINRISK)) min(grid[nr < MINRISK]) else tau
  pivot_longer(out, -c(age, n_atrisk, max_obs, age_cut), names_to = "state", values_to = "p") %>%
    mutate(state = ifelse(state == "(s0)", "Alive", state), state = factor(state, levels = cause_levels))
}

# ---- general population survival from a0 (2022 E&W period rates), sex-weighted to the survivors alive at a0
r22 <- read_dta(file.path(rates, "allcauses.dta")) %>% filter(yeargrp == 2022) %>% select(sex, ageband, newrate)
lt <- expand.grid(sex = 1:2, age = 0:99) %>% mutate(ageband = pmin(5 * floor(age / 5), 85)) %>%
  left_join(r22, by = c("sex", "ageband")) %>% arrange(sex, age) %>% group_by(sex) %>%
  mutate(S = cumprod(c(1, exp(-newrate)))[-(n() + 1)]) %>% ungroup()
pop_curve <- function(pmale, a0 = A0, tau = TAU, step = 0.1) {
  grid <- seq(a0, tau, by = step)
  one <- function(sx) { x <- lt[lt$sex == sx, ]; S0 <- x$S[x$age == a0]
    sapply(grid, function(a) { i <- floor(a); x$S[x$age == i] * exp(-x$newrate[x$age == i] * (a - i)) / S0 }) }
  data.frame(age = grid, p = pmale * one(1) + (1 - pmale) * one(2))
}

# ---- curves: overall, men, women, by cancer type
groups <- list(Overall = d, Men = d[d$sex == 1, ], Women = d[d$sex == 2, ])
for (k in levels(d$diaglab)) groups[[k]] <- d[d$diaglab == k, ]
curves <- bind_rows(lapply(names(groups), function(g) aj_curve(groups[[g]]) %>% mutate(group = g)))
pops <- bind_rows(lapply(names(groups), function(g) {
  at <- groups[[g]]; at <- at[at$ageent <= A0 & at$ageexit > A0, ]
  pop_curve(mean(at$sex == 1)) %>% mutate(group = g) }))
write.csv(bind_rows(curves %>% mutate(type = "survivors"), pops %>% mutate(type = "population", state = "Alive")),
          file.path(output, "fig_lyl_cif_data.csv"), row.names = FALSE)

# years lost by cause = area of each band (check against Table 5)
areas <- curves %>% filter(state != "Alive") %>% group_by(group, state) %>%
  summarise(lyl = sum(p) * 0.1 - 0.05 * (first(p) + last(p)), .groups = "drop")
cat("\nLife years lost before 80 from age 20 (area under each band), overall:\n")
print(areas %>% filter(group == "Overall") %>% mutate(lyl = round(lyl, 2)))
cat("Population years lost before 80 from age 20 (overall mix):", round(TAU - A0 - (sum(pops$p[pops$group == "Overall"]) * 0.1 - 0.05 * 2), 2), "\n")

# ---- plotting
# Okabe-Ito palette, same cause-to-colour mapping as the bar chart (fig_lyl_bycause, mort3-12a)
cols <- c("Alive" = "white", "Recurrence or progression" = "#E69F00", "Subsequent primary neoplasm" = "#56B4E9",
          "Circulatory" = "#009E73", "Respiratory" = "#F0E442", "External" = "#0072B2", "Infection" = "#D55E00", "Other causes" = "#CC79A7")
cuts <- curves %>% distinct(group, age_cut, max_obs, n_atrisk)
cat("\nCurve drawn to age (fewer than", MINRISK, "at risk beyond):\n"); print(as.data.frame(cuts))
plot_cif <- function(cv, pp, ncol = 3, base = 11) {
  cv <- cv %>% filter(age <= age_cut)
  lv <- levels(cv$group)
  pp <- pp %>% mutate(group = as.character(group)) %>% inner_join(cuts %>% select(group, age_cut), by = "group") %>%
    filter(age <= age_cut) %>% mutate(group = factor(group, levels = lv))
  cv$group <- factor(as.character(cv$group), levels = lv)
  cv$state <- factor(cv$state, levels = rev(cause_levels))   # Alive drawn at the bottom
  ggplot() +
    geom_area(data = cv, aes(x = age, y = 100 * p, fill = state), colour = "grey25", linewidth = 0.15, position = position_stack(reverse = FALSE)) +
    geom_line(data = pp, aes(x = age, y = 100 * p, linetype = "General population (England and Wales 2022)"), colour = "black", linewidth = 0.6) +
    scale_fill_manual(values = cols, breaks = cause_levels, name = NULL) +
    scale_linetype_manual(values = "22", name = NULL) +
    scale_x_continuous(breaks = seq(A0, TAU, 10), expand = c(0, 0)) +
    scale_y_continuous(breaks = seq(0, 100, 25), expand = c(0, 0)) +
    labs(x = "Attained age (years)", y = "Percentage alive") +
    facet_wrap(~ group, ncol = ncol) +
    theme_minimal(base_size = base) +
    theme(panel.border = element_rect(fill = NA, colour = "grey40"), panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey92"), legend.position = "right",
          strip.text = element_text(face = "bold", hjust = 0), panel.spacing = unit(1, "lines")) +
    guides(fill = guide_legend(order = 1, override.aes = list(colour = "grey40")), linetype = guide_legend(order = 2))
}
g1 <- plot_cif(curves %>% filter(group %in% c("Overall", "Men", "Women")) %>% mutate(group = factor(group, levels = c("Overall", "Men", "Women"))),
               pops %>% filter(group %in% c("Overall", "Men", "Women")) %>% mutate(group = factor(group, levels = c("Overall", "Men", "Women"))))
ggsave(file.path(output, "fig_lyl_cif_age20.png"), g1, width = 11, height = 4.2, dpi = 300, bg = "white")
g2 <- plot_cif(curves %>% filter(group %in% diag_lab) %>% mutate(group = factor(group, levels = diag_lab)),
               pops %>% filter(group %in% diag_lab) %>% mutate(group = factor(group, levels = diag_lab)), ncol = 4, base = 10)
ggsave(file.path(output, "fig_lyl_cif_bydiag.png"), g2, width = 12, height = 7.5, dpi = 300, bg = "white")
cat("Done.\n")

# ---- stacking order for the flipped views: causes ranked by overall years lost, largest at the top
#      (position_stack(reverse = TRUE) draws the first level at the bottom, so levels run smallest -> largest)
stack_lv <- areas %>% filter(group == "Overall") %>% arrange(lyl) %>% pull(state) %>% as.character()
cat("Stack order, bottom to top:", paste(stack_lv, collapse = " < "), "\n")

# ---- alternative view for the by-type panel: cumulative mortality stacked from zero (bands grow
#      from the baseline, so the y axis need only run to the highest cumulative mortality), panels
#      ordered by total years lost, population cumulative mortality as the dashed line
tot <- areas %>% group_by(group) %>% summarise(lyl = sum(lyl), .groups = "drop") %>% filter(group %in% diag_lab) %>% arrange(desc(lyl))
ord <- tot$group
cv2 <- curves %>% filter(group %in% diag_lab, state != "Alive", age <= age_cut) %>%
  mutate(group = factor(group, levels = ord), state = factor(state, levels = stack_lv))
pp2 <- pops %>% filter(group %in% diag_lab) %>% mutate(group = as.character(group)) %>%
  inner_join(cuts %>% select(group, age_cut), by = "group") %>% filter(age <= age_cut) %>% mutate(group = factor(group, levels = ord))
lab2 <- tot %>% mutate(group = factor(group, levels = ord), txt = sprintf("%.1f years lost", lyl))
ymax <- 5 * ceiling(100 * max(cv2 %>% group_by(group, age) %>% summarise(s = sum(p), .groups = "drop") %>% pull(s)) / 5)
g3 <- ggplot() +
  geom_area(data = cv2, aes(x = age, y = 100 * p, fill = state), colour = "grey25", linewidth = 0.15, position = position_stack(reverse = TRUE)) +
  geom_line(data = pp2, aes(x = age, y = 100 * (1 - p), linetype = "General population (England and Wales 2022)"), colour = "black", linewidth = 0.6) +
  geom_text(data = lab2, aes(x = 21, y = ymax - 2, label = txt), hjust = 0, vjust = 1, size = 3) +
  scale_fill_manual(values = cols[-1], name = NULL) +
  scale_linetype_manual(values = "22", name = NULL) +
  scale_x_continuous(breaks = seq(A0, TAU, 10), limits = c(A0, TAU), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, ymax), expand = c(0, 0)) +
  labs(x = "Attained age (years)", y = "Cumulative mortality from age 20 (%)") +
  facet_wrap(~ group, ncol = 4) +
  theme_minimal(base_size = 10) +
  theme(panel.border = element_rect(fill = NA, colour = "grey40"), panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey92"), legend.position = "right",
        strip.text = element_text(face = "bold", hjust = 0), panel.spacing = unit(1, "lines")) +
  guides(fill = guide_legend(order = 1, reverse = TRUE), linetype = guide_legend(order = 2))
ggsave(file.path(output, "fig_lyl_cif_bydiag_v2.png"), g3, width = 12, height = 7.5, dpi = 300, bg = "white")
cat("Alternative by-type view saved (y axis to", ymax, "%).\n")

# ---- flipped view for overall / men / women (same construction as the by-type panel)
plot_cum <- function(cv, pp, lab, ncol, base, ymax) {
  ggplot() +
    geom_area(data = cv, aes(x = age, y = 100 * p, fill = state), colour = "grey25", linewidth = 0.15, position = position_stack(reverse = TRUE)) +
    geom_line(data = pp, aes(x = age, y = 100 * (1 - p), linetype = "General population (England and Wales 2022)"), colour = "black", linewidth = 0.6) +
    geom_text(data = lab, aes(x = 21, y = ymax - 2, label = txt), hjust = 0, vjust = 1, size = 3.2) +
    scale_fill_manual(values = cols[-1], name = NULL) +
    scale_linetype_manual(values = "22", name = NULL) +
    scale_x_continuous(breaks = seq(A0, TAU, 10), limits = c(A0, TAU), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, ymax), expand = c(0, 0)) +
    labs(x = "Attained age (years)", y = "Cumulative mortality from age 20 (%)") +
    facet_wrap(~ group, ncol = ncol) +
    theme_minimal(base_size = base) +
    theme(panel.border = element_rect(fill = NA, colour = "grey40"), panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey92"), legend.position = "right",
          strip.text = element_text(face = "bold", hjust = 0), panel.spacing = unit(1, "lines")) +
    guides(fill = guide_legend(order = 1, reverse = TRUE), linetype = guide_legend(order = 2))
}
gA <- c("Overall", "Men", "Women")
cvA <- curves %>% filter(group %in% gA, state != "Alive", age <= age_cut) %>%
  mutate(group = factor(group, levels = gA), state = factor(state, levels = stack_lv))
ppA <- pops %>% filter(group %in% gA) %>% mutate(group = as.character(group)) %>%
  inner_join(cuts %>% select(group, age_cut), by = "group") %>% filter(age <= age_cut) %>% mutate(group = factor(group, levels = gA))
popA <- pops %>% filter(group %in% gA) %>% group_by(group) %>% summarise(pop_lyl = TAU - A0 - (sum(p) * 0.1 - 0.05 * 2), .groups = "drop")
labA <- areas %>% filter(group %in% gA) %>% group_by(group) %>% summarise(lyl = sum(lyl), .groups = "drop") %>%
  left_join(popA, by = "group") %>%
  mutate(group = factor(group, levels = gA), txt = sprintf("%.1f years lost (general population %.1f)", lyl, pop_lyl))
ymaxA <- 5 * ceiling(100 * max(cvA %>% group_by(group, age) %>% summarise(s = sum(p), .groups = "drop") %>% pull(s)) / 5)
g4 <- plot_cum(cvA, ppA, labA, ncol = 3, base = 11, ymax = ymaxA)
ggsave(file.path(output, "fig_lyl_cif_age20_v2.png"), g4, width = 11, height = 4.2, dpi = 300, bg = "white")
cat("Flipped overall/sex view saved (y axis to", ymaxA, "%).\n")
