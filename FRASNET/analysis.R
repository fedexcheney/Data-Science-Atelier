# analysis.R: all analysis code for FRASNET Project 6
# Both the report and the slides read their chunks from this file.
# Each part starts with a line "## ---- name ----". Do not change these names.

## ---- setup ----
library(readxl)   # reads Excel files
library(dplyr)    # tools for data cleaning
library(tidyr)    # reshapes data from wide to long
library(ggplot2)  # plots
set.seed(2026)    # makes random steps reproducible
theme_set(theme_minimal(base_size = 14))     # same look for every plot

# Slow steps are saved in the folder "cache". After changing data or rules, set RECOMPUTE to TRUE once
RECOMPUTE <- FALSE
cached <- function(name, code) {
  file <- file.path("cache", paste0(name, ".rds"))
  if (file.exists(file) && !RECOMPUTE) return(readRDS(file))   # use the saved result
  dir.create("cache", showWarnings = FALSE)
  saveRDS(code, file)                                          # run the code once and save it
  code
}

# APA p-value: "p = .022" or "p < .001"
p_apa <- function(p) ifelse(p < .001, "p < .001", paste("p =", sub("^0", "", sprintf("%.3f", p))))

## ---- helpers ----
bar_plot <- function(d, x, title_x = NULL)             # share of frail people per group
  ggplot(d, aes({{ x }}, percent)) +
  geom_col(width = 0.6, fill = "#2a6f97") +
  geom_text(aes(label = paste0(round(percent), "%\n", frail, " of ", n)), vjust = -0.25, size = 4, lineheight = 0.95) +
  scale_y_continuous(limits = c(0, 43), breaks = seq(0, 40, 10)) +
  labs(x = title_x, y = "Frail people (%)") +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())

draw_tree <- function(d)                               # d: one row per box, with x, y, text, role, panel
  ggplot(d, aes(x, y)) +
  geom_segment(aes(x = 0, y = 1, xend = x, yend = y), data = \(b) b[b$y == 0, ], colour = "grey50", linewidth = 0.8) +
  geom_label(aes(label = text, fill = role), size = 4, label.padding = unit(2.5, "mm"), lineheight = 1.05) +
  geom_label(aes(x = x / 2, y = 0.5, label = answer), data = \(b) b[b$y == 0, ], label.size = 0, size = 3.8) +
  facet_wrap(~ panel) + scale_fill_manual(values = c(root = "grey92", risk = "#fdae6b", other = "#c6dbef"), guide = "none") +
  coord_cartesian(xlim = c(-1.65, 1.65), ylim = c(-0.25, 1.25)) + theme_void(base_size = 14) +
  theme(strip.text = element_text(face = "bold", margin = margin(t = 10, b = 4)))

## ---- p0-read ----
raw <- read_excel("Frasnet_2026_new.xlsx", sheet = "New_Data")  # the Excel file is never changed
dim(raw)                  # expected: 1250 rows, 70 columns
n_distinct(raw$ID)        # expected: 1250, one row per participant

## ---- p0-rules ----
drug_flags <- c("anticoagulants", "antidepressants", "antidiabetic_medications",
                "antiplatelet_agents", "antihypertensives", "statins",
                "insulin", "sleeping_medications")     # the 8 drug-class columns

uc  <- replace(raw$urinary_creatinine, which(raw$urinary_creatinine > 5), NA)  # Rule 2: > 5 g/L -> NA
acr <- raw$urinary_albumin / uc                        # Rule 1: mg/L divided by g/L = mg/g

r7 <- raw$number_of_medications == 0 &
      rowSums(is.na(raw[drug_flags])) >= 7             # R7: 0 drugs, but at least 7 of 8 classes missing

ratio <- raw$alb_crea / (raw$urinary_albumin / raw$urinary_creatinine)  # stored / recalculated
cleaning_log <- data.frame(
  Change = c("ACR corrected (x10 or x100 error)", "ACR 0 set to missing (albumin not measured)",
             "Urinary creatinine > 5 g/L set to missing", "Medications 0 set to missing (not recorded)",
             "ID 125 excluded (incomplete record)"),
  People = c(sum(abs(ratio - 1) > 0.01, na.rm = TRUE),
             sum(raw$alb_crea == 0 & is.na(acr), na.rm = TRUE),
             sum(raw$urinary_creatinine > 5, na.rm = TRUE),
             length(which(r7)), sum(raw$ID == 125)))

## ---- p0-clean ----
yes_no <- function(x) as.integer(tolower(trimws(x)) == "yes")  # Yes/NO/no -> 1/0, NA stays NA

clean <- raw |>
  mutate(
    ACR      = acr,                                    # Rule 1 and Rule 2
    log2_ACR = log2(acr),                              # each +1 means ACR doubles
    urinary_creatinine = uc,                           # Rule 2
    meds     = replace(number_of_medications, which(r7), NA),    # R7
    across(c(hypertension, heart_disease, stroke, diabetes, smoking), yes_no),  # recode to 0/1
    sex       = factor(sex, levels = c("Female", "Male")),       # reference = Female
    education = relevel(factor(education_category), ref = "3"),  # categorical, reference = 3
    income    = factor(income_category, levels = c(">10.000", "<10.000")),  # reference = higher income
    fried     = Fried_frailty_without_weight_final,              # frailty score, 0 to 4
    frail     = as.integer(fried >= 3),                          # frail = 3 or more
    egfr_g    = cut(GFR, c(-Inf, 45, 60, Inf), right = FALSE,    # right = FALSE: 45 goes into 45-59
                    labels = c("<45", "45-59", ">=60")),
    egfr_g    = factor(egfr_g, levels = c(">=60", "45-59", "<45")),  # first level = reference
    acr_g     = factor(ACR >= 30, c(FALSE, TRUE), c("<30", ">=30"))  # reference = normal ACR
  )
dat <- filter(clean, ID != 125)                        # R8: remove ID 125 (incomplete record)

## ---- p0-check ----
table(clean$egfr_g, useNA = "ifany")   # expected: 966 / 191 / 70, NA 23
table(clean$acr_g,  useNA = "ifany")   # expected: 1017 / 188, NA 45
table(clean$frail,  useNA = "ifany")   # expected: 1050 / 154, NA 46
sum(clean$MMSE_total < 23.8)           # expected: 81
sum(clean$GFR < 15, na.rm = TRUE)      # expected: 9

## ---- p0-hist ----
dat |>
  select(`Age (years)` = age, `BMI (kg/m2)` = BMI_calculated, `Medications` = meds,
         `eGFR` = GFR, `ACR (mg/g)` = ACR, `log2(ACR)` = log2_ACR, `Frailty score` = fried) |>
  pivot_longer(everything()) |>                        # one row per value, so all variables share one plot
  ggplot(aes(value)) +
  geom_histogram(bins = 30, na.rm = TRUE, fill = "#2a6f97") +    # distribution of each variable
  facet_wrap(~ name, scales = "free", ncol = 4) +      # one small panel per variable
  labs(x = NULL, y = "Number of people")

## ---- p0-missing ----
model_vars <- c("frail", "GFR", "ACR", "age", "sex", "education", "income", "smoking",
                "diabetes", "BMI_calculated", "hypertension", "heart_disease", "stroke", "meds")
gap_vars   <- c("dyslipidemia", "kidney_disease", "psychiatric_disorders")  # the large gap
n_missing  <- sort(colSums(is.na(dat[c(model_vars, gap_vars)])), decreasing = TRUE)  # NA per variable

## ---- p0-heatmap ----
dat |>
  select(all_of(c(model_vars, gap_vars))) |>
  mutate(across(everything(), is.na), person = row_number()) |>  # TRUE = missing
  pivot_longer(-person) |>
  ggplot(aes(person, factor(name, levels = rev(names(n_missing))), fill = value)) +
  geom_raster() +                                      # one thin tile per person
  scale_fill_manual(values = c("grey90", "firebrick"), labels = c("Observed", "Missing")) +
  labs(x = "Participant", y = NULL, fill = NULL)

## ---- p0-gap ----
dat$gap <- as.integer(rowSums(is.na(dat[gap_vars])) == 3)   # 1 = all three variables missing
gap_data <- dat[complete.cases(dat[model_vars]), ]          # same people in both models
gap_0 <- glm(gap ~ 1, data = gap_data, family = binomial)   # no predictors
gap_1 <- glm(gap ~ frail + egfr_g + acr_g + age + sex + education + income + smoking + diabetes +
               BMI_calculated + hypertension + heart_disease + stroke + meds,
             data = gap_data, family = binomial)            # all observed variables
gap_test <- anova(gap_0, gap_1, test = "LRT")               # do the variables predict the gap?
gap_coef <- summary(gap_1)$coefficients                     # estimate and p-value per variable

## ---- p0-flow ----
s1 <- filter(dat, !is.na(frail))                            # has a frailty score
s2 <- filter(s1, !is.na(GFR), !is.na(ACR))                  # has both kidney markers
s3 <- s2[complete.cases(s2[model_vars]), ]                  # has all Model 3 covariates
main <- s3                                                  # analysis sample for frailty

flow <- data.frame(
  step  = c("Enrolled", "Without ID 125", "Frailty score available",
            "eGFR and ACR available", "All covariates available"),
  n     = c(nrow(clean), nrow(dat), nrow(s1), nrow(s2), nrow(s3)),
  frail = c(sum(clean$frail, na.rm = TRUE), sum(dat$frail, na.rm = TRUE),
            sum(s1$frail), sum(s2$frail), sum(s3$frail)))

## ---- p0-flow-plot ----
flow |>
  mutate(y = 5:1, lost = c(NA, -diff(n)),                   # lost = people removed at this step
         text = paste0(step, "\nn = ", n, " (", frail, " frail)")) |>
  ggplot(aes(0, y)) +
  geom_segment(aes(xend = 0, yend = y - 0.65), data = \(d) d[1:4, ],
               arrow = arrow(length = unit(2, "mm"))) +     # arrows between the steps
  geom_label(aes(label = text), size = 3.9, label.padding = unit(2, "mm")) +
  geom_text(aes(0.12, y + 0.5, label = paste(lost, "removed")), data = \(d) d[-1, ],
            hjust = 0, size = 3.7, colour = "firebrick") +  # people lost at each step
  xlim(-0.6, 0.6) + ylim(0.6, 5.4) + theme_void()

## ---- p0-dag ----
node <- data.frame(                                         # position of each box
  name = c("Age, sex, education, income,\nsmoking, diabetes, BMI", "Kidney function\n(eGFR, ACR)", "Frailty",
           "Hypertension, heart\ndisease, stroke", "Number of\nmedications", "Muscle mass"),
  x = c(5, 1, 9, 5, 5, 5), y = c(6, 4, 4, 3, 1.6, 0.2),
  role = c("Confounder", "Exposure", "Outcome", "Direction uncertain", "Direction uncertain", "Not adjusted"))
edge <- data.frame(                                         # arrows from (x, y) to (xend, yend)
  x    = c(4.2, 5.8, 2.1, 2.1, 6.5, 5, 1.7, 5.9, 1.2, 5.9),
  y    = c(5.5, 5.5, 4.0, 3.7, 3.2, 2.5, 3.5, 1.8, 3.5, 0.3),
  xend = c(1.6, 8.4, 8.3, 3.5, 8.3, 5, 4.1, 8.7, 4.1, 9.1),
  yend = c(4.5, 4.4, 4.0, 3.2, 3.8, 2.1, 1.7, 3.6, 0.4, 3.6),
  two_way = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
ggplot() +
  geom_segment(aes(x, y, xend = xend, yend = yend), data = edge[!edge$two_way, ],
               arrow = arrow(length = unit(2.5, "mm"))) +   # assumed direction
  geom_segment(aes(x, y, xend = xend, yend = yend), data = edge[edge$two_way, ], linetype = "dashed",
               arrow = arrow(length = unit(2.5, "mm"), ends = "both")) +  # possibly both directions
  geom_label(aes(x, y, label = name, fill = role), data = node, size = 3.9,
             label.padding = unit(2, "mm"), key_glyph = "rect") +
  scale_fill_manual(values = c(Confounder = "grey90", Exposure = "#9ecae1", Outcome = "#fdae6b",
                               `Direction uncertain` = "#fff3c4", `Not adjusted` = "white")) +
  coord_cartesian(xlim = c(0, 10), ylim = c(-0.1, 6.4)) +
  labs(fill = NULL) + theme_void() + theme(legend.position = "bottom")

## ---- p0-adjust ----
adjust <- data.frame(
  Variable = c("Age, sex, education, income, smoking, diabetes, BMI", "Hypertension, heart disease, stroke",
               "Number of medications", "Muscle mass"),
  Role     = c("Confounders", "Possibly cause and consequence", "Possibly on the path", "Mediator; biases eGFR"),
  `Model 1` = c("yes", "no", "no", "no"),
  `Model 2` = c("yes", "yes", "no", "no"),
  `Model 3` = c("yes", "yes", "yes", "no"), check.names = FALSE)

## ---- p1-models ----
library(splines)  # ns(): natural splines, smooth curves (comes with R)

# Age enters as a curve: the risk does not rise by the same amount every year
m1 <- "ns(age, 3) + sex + education + income + smoking + diabetes + BMI_calculated"  # Model 1: confounders
m2 <- paste(m1, "+ hypertension + heart_disease + stroke")                    # Model 2: + comorbidities
m3 <- paste(m2, "+ meds")                                                     # Model 3: + medications
covs <- c("Model 1" = m1, "Model 2" = m2, "Model 3" = m3)

fit <- function(marker, cov)                           # logistic regression for frail (1) vs not frail (0)
  glm(as.formula(paste("frail ~", marker, "+", cov)), data = main, family = binomial)

fit_egfr <- lapply(covs, \(v) fit("egfr_g", v))          # eGFR alone, Models 1 to 3
fit_acr  <- lapply(covs, \(v) fit("acr_g", v))           # ACR alone, Models 1 to 3
fit_both <- lapply(covs, \(v) fit("egfr_g + acr_g", v))  # both markers together, Models 1 to 3

## ---- p1-table ----
get_or <- function(model, terms) {                     # OR, 95% CI and p-value for chosen terms
  est <- summary(model)$coefficients[terms, , drop = FALSE]
  data.frame(term = terms,
             OR   = exp(est[, 1]),                     # exp() turns a log-odds into an odds ratio
             low  = exp(est[, 1] - 1.96 * est[, 2]),   # lower end of the 95% CI
             high = exp(est[, 1] + 1.96 * est[, 2]),   # upper end of the 95% CI
             p    = est[, 4], row.names = NULL)
}
all_models <- function(fits, terms, set)               # the same terms from Models 1, 2 and 3
  bind_rows(lapply(fits, get_or, terms = terms), .id = "model") |> mutate(set = set)

egfr_terms <- c("egfr_g45-59", "egfr_g<45")
p1_or <- bind_rows(
  all_models(fit_egfr, egfr_terms, "One marker"),
  all_models(fit_acr, "acr_g>=30", "One marker"),
  all_models(fit_both, c(egfr_terms, "acr_g>=30"), "Both markers"))
p1_meds <- get_or(fit_both[["Model 3"]], "meds")       # medication coefficient: association only

## ---- p1-show ----
p1_or |> mutate(across(c(OR, low, high), \(x) round(x, 2)), p = round(p, 3))
p1_meds
table(main$egfr_g, main$frail)                         # number of frail people in each eGFR group
table(main$acr_g,  main$frail)                         # number of frail people in each ACR group

## ---- p1-compare ----
# Take one marker out of the joint model: how much worse does the fit become?
p1_drop <- lapply(fit_both, \(m) drop1(m, scope = ~ egfr_g + acr_g, test = "LRT"))
p1_drop
sapply(fit_egfr, AIC)                                  # AIC with eGFR only (lower = better)
sapply(fit_acr, AIC)                                   # AIC with ACR only

## ---- p1-assume ----
full <- fit_both[["Model 3"]]                          # the largest model
p1_epp <- sum(main$frail) / (length(coef(full)) - 1)   # events per parameter (about 10 is comfortable)
p1_vif <- car::vif(full)                               # close to 1 = little overlap between variables

# Is a straight line enough? Compare a line with a curve (3 df), everything else equal
curve_test <- function(v) {
  others <- sub(if (v == "age") "ns(age, 3)" else v, "1", paste("egfr_g + acr_g +", m3), fixed = TRUE)
  line   <- glm(as.formula(paste("frail ~", others, "+", v)), data = main, family = binomial)
  curve  <- glm(as.formula(paste("frail ~", others, "+ ns(", v, ", 3)")), data = main, family = binomial)
  anova(line, curve, test = "LRT")[["Pr(>Chi)"]][2]    # p < .05 = a straight line is not enough
}
p1_line <- sapply(c("age", "BMI_calculated", "meds"), curve_test)

## ---- p1-raw ----
p1_raw <- bind_rows(                                   # observed share of frail people, no adjustment
  main |> group_by(group = egfr_g) |> summarise(n = n(), frail = sum(frail)) |> mutate(marker = "eGFR"),
  main |> group_by(group = acr_g)  |> summarise(n = n(), frail = sum(frail)) |> mutate(marker = "ACR")) |>
  mutate(percent = 100 * frail / n)

## ---- p1-kdigo ----
main <- main |> mutate(
  kdigo = case_when(GFR >= 60 & ACR < 30 ~ "Both normal", GFR >= 60 ~ "Only ACR 30+",
                    ACR < 30 ~ "Only eGFR < 60", TRUE ~ "Both abnormal"),
  kdigo = factor(kdigo, c("Both normal", "Only ACR 30+", "Only eGFR < 60", "Both abnormal")),
  low_egfr = as.integer(GFR < 60), high_acr = as.integer(ACR >= 30))
p1_kdigo_n <- main |> group_by(kdigo) |> summarise(n = n(), frail = sum(frail)) |>
  mutate(percent = 100 * frail / n)

fit_kdigo <- lapply(covs[1:2], \(v) fit("kdigo", v))   # combined groups, Models 1 and 2
p1_kdigo  <- all_models(fit_kdigo, paste0("kdigo", levels(main$kdigo)[-1]), "Combined groups")
p1_inter  <- sapply(covs[1:2], \(v) anova(             # is the pair worse than the two parts together?
  fit("low_egfr + high_acr", v), fit("low_egfr * high_acr", v), test = "LRT")[["Pr(>Chi)"]][2])

## ---- p1-shape ----
shape_test <- function(x, outcome, cov, fam) {         # two tests for one continuous marker
  f <- function(term) glm(as.formula(paste(outcome, "~", term, "+", cov)), data = main, family = fam)
  none <- f("1"); line <- f(x); curve <- f(paste0("ns(", x, ", 3)"))
  test <- if (identical(fam, gaussian)) "F" else "LRT"
  p <- function(a, b) rev(as.data.frame(anova(a, b, test = test))[2, ])[[1]]
  data.frame(marker = x, p_overall = p(none, curve),   # (a) any association: curve vs nothing
             p_curve = p(line, curve))                 # (b) non-linearity: curve vs straight line
}
p1_shape <- bind_rows(lapply(covs[1:2], \(v) bind_rows(
  shape_test("GFR", "frail", v, binomial), shape_test("log2_ACR", "frail", v, binomial))), .id = "model")

typical <- data.frame(age = 73, sex = "Female", education = "3", income = ">10.000", smoking = 0,
                      diabetes = 0, BMI_calculated = 27)          # one typical person, only the marker changes

## ---- p1-raw-plot ----
p1_raw |>
  mutate(panel = factor(ifelse(marker == "eGFR", "eGFR (blood test)", "ACR (urine test)"),
                        c("eGFR (blood test)", "ACR (urine test)")),
         group = factor(group, c(">=60", "45-59", "<45", "<30", ">=30"),
                        c("60 or more", "45 to 59", "below 45", "below 30", "30 or more"))) |>
  bar_plot(group) + facet_wrap(~ panel, scales = "free_x")

## ---- p1-ladder ----
crude <- bind_rows(                                    # odds ratios without any adjustment
  get_or(glm(frail ~ egfr_g, binomial, main), "egfr_g<45"),
  get_or(glm(frail ~ acr_g,  binomial, main), "acr_g>=30")) |> mutate(model = "Unadjusted")
steps <- c("Unadjusted" = "No adjustment", "Model 1" = "Model 1: same age, sex,\nBMI, education ...",
           "Model 2" = "Model 2: also same\ndiseases", "Model 3" = "Model 3: also same number\nof medications")
p1_ladder <- bind_rows(crude, filter(p1_or, set == "One marker", term != "egfr_g45-59")) |>
  mutate(step  = factor(steps[model], rev(steps)),
         panel = factor(ifelse(term == "egfr_g<45", "eGFR below 45 vs 60 or more", "ACR 30 or more vs below 30"),
                        c("eGFR below 45 vs 60 or more", "ACR 30 or more vs below 30")))
ggplot(p1_ladder, aes(OR, step)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +   # OR = 1 means no difference
  geom_segment(aes(x = low, xend = high, yend = step), linewidth = 0.9, colour = "#2a6f97") +  # 95% CI
  geom_point(size = 3.5, colour = "#1f5673") +
  geom_label(aes(label = sprintf("%.1f", OR)), vjust = -0.35, size = 4, label.size = 0, label.padding = unit(0.6, "mm")) +
  facet_wrap(~ panel) +
  scale_x_log10(breaks = c(0.5, 1, 2, 4, 8)) +         # 0.5 and 2 are equally far from 1
  labs(x = "Odds ratio for frailty (95% CI); 1 = no difference", y = NULL) +
  theme(panel.grid.minor = element_blank())

## ---- p1-shape-plot ----
shape_curve <- function(x, label) {
  model <- fit(paste0("ns(", x, ", 3)"), m1)                      # Model 1 with a curve for the marker
  range <- quantile(main[[x]], c(0.01, 0.99))                     # leave out the extreme 1% on each side
  new   <- cbind(typical, setNames(data.frame(seq(range[1], range[2], length.out = 100)), x))
  pr    <- predict(model, new, se.fit = TRUE)                     # prediction on the log-odds scale
  data.frame(marker = label, x = new[[x]], fit = plogis(pr$fit),  # plogis(): log-odds to probability
             low = plogis(pr$fit - 1.96 * pr$se.fit), high = plogis(pr$fit + 1.96 * pr$se.fit))
}
bind_rows(shape_curve("GFR", "eGFR"), shape_curve("log2_ACR", "log2(ACR)")) |>
  ggplot(aes(x, 100 * fit)) +
  geom_ribbon(aes(ymin = 100 * low, ymax = 100 * high), fill = "#9ecae1", alpha = 0.6) +   # 95% CI
  geom_line(linewidth = 1, colour = "#1f5673") +
  facet_wrap(~ marker, scales = "free_x") +
  labs(x = NULL, y = "Predicted frailty (%)")

## ---- p1-kdigo-plot ----
bar_plot(p1_kdigo_n, kdigo)

## ---- p2-gate ----
# Frailty score 0 to 4: does a curve fit better than a straight line? (b) is the p-value we need
m_meds  <- paste(m2, "+ egfr_g + acr_g")               # for medications: Model 2 + both kidney markers
p2_gate <- bind_rows(
  shape_test("GFR",      "fried", m1, gaussian),       # eGFR, adjusted for Model 1
  shape_test("log2_ACR", "fried", m1, gaussian),       # ACR, adjusted for Model 1
  shape_test("meds",     "fried", m_meds, gaussian))   # medications
p2_gate_m2 <- bind_rows(shape_test("GFR", "fried", m2, gaussian),       # check with Model 2
                        shape_test("log2_ACR", "fried", m2, gaussian))

## ---- p2-gate-plot ----
line_curve <- function(x, cov, label) {                # predicted score for one typical person
  range <- quantile(main[[x]], c(0.01, 0.99))
  new <- cbind(mutate(typical, hypertension = 1, heart_disease = 0, stroke = 0, egfr_g = ">=60", acr_g = "<30"),
               setNames(data.frame(seq(range[1], range[2], length.out = 100)), x))
  f <- function(term) predict(lm(as.formula(paste("fried ~", term, "+", cov)), main), new)
  data.frame(marker = label, x = new[[x]], Line = f(x), Curve = f(paste0("ns(", x, ", 3)")))
}
lab <- sprintf(c("eGFR\ncurve vs line: %s", "log2(ACR)\ncurve vs line: %s", "Medications\ncurve vs line: %s"),
               p_apa(p2_gate$p_curve))
bind_rows(line_curve("GFR", m1, lab[1]), line_curve("log2_ACR", m1, lab[2]), line_curve("meds", m_meds, lab[3])) |>
  mutate(marker = factor(marker, lab)) |>
  pivot_longer(c(Line, Curve)) |>
  ggplot(aes(x, value, colour = name, linetype = name)) +
  geom_line(linewidth = 1.1) +
  facet_wrap(~ marker, scales = "free_x") +
  scale_colour_manual(values = c(Curve = "#d95f02", Line = "#1f5673")) +
  scale_linetype_manual(values = c(Curve = "solid", Line = "dashed")) +
  coord_cartesian(ylim = c(0, 4)) +                    # the full range of the score
  labs(x = NULL, y = "Predicted frailty score (0-4)", colour = NULL, linetype = NULL) +
  theme(legend.position = "bottom")

## ---- p2-two ----
# Two people with very low eGFR are not in the sample: ID 125 (R8, incomplete record) and
# ID 127 (number of medications not recorded, R7). Would they change the eGFR result?
two      <- filter(clean, ID %in% c(125, 127))
with_two <- bind_rows(main, two)
bend_p <- function(d) anova(lm(as.formula(paste("fried ~ GFR +", m1)), d),             # straight line
                            lm(as.formula(paste("fried ~ ns(GFR, 3) +", m1)), d))[["Pr(>F)"]][2]   # curve
p2_two <- c(without = bend_p(main), with = bend_p(with_two))

## ---- p2-two-plot ----
set_lab <- c(with    = paste("With two more people:", p_apa(p2_two[["with"]])),
             without = paste("Analysis sample:", p_apa(p2_two[["without"]])))
curve_of <- function(d, label) {                       # predicted score for one typical person
  g <- seq(min(d$GFR), quantile(main$GFR, .99), length.out = 200)
  data.frame(x = g, set = label, y = predict(lm(as.formula(paste("fried ~ ns(GFR, 3) +", m1)), d), cbind(typical, GFR = g)))
}
set.seed(2026)
ggplot(bind_rows(curve_of(main, set_lab[["without"]]), curve_of(with_two, set_lab[["with"]])), aes(x, y)) +
  geom_jitter(aes(GFR, fried), data = main, colour = "grey75", size = 0.9, alpha = 0.6, height = 0.12, width = 0) +
  geom_line(aes(colour = set), linewidth = 1.2) +
  geom_point(aes(GFR, fried), data = two, size = 4, colour = "#b2182b") +
  annotate("text", x = max(two$GFR) + 2, y = 4.4, label = "two people, both with the highest score",
           hjust = 0, size = 4.2, colour = "#b2182b") +
  scale_colour_manual(values = setNames(c("#d95f02", "#1f5673"), set_lab)) +
  coord_cartesian(xlim = c(0, 100), ylim = c(-0.1, 4.6)) +
  labs(x = "eGFR", y = "Frailty score (0-4)", colour = NULL) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

## ---- p2-tree ----
library(rpart)                                         # decision trees
tree_fit <- function(x, d, cp, depth = 30, xval = 0)   # regression tree: frailty score 0-4 split by ONE marker
  rpart(as.formula(paste("fried ~", x)), data = d, method = "anova",
        control = rpart.control(minbucket = 30,        # each group keeps at least 30 people
                                cp = cp, maxdepth = depth, xval = xval))
tree_one <- function(x) {
  set.seed(2026)
  ct   <- tree_fit(x, main, cp = 0, xval = 10)$cptable # 10-fold CV error for every tree size
  best <- which.min(ct[, "xerror"])                    # size with the lowest error
  pick <- which(ct[, "xerror"] <= ct[best, "xerror"] + ct[best, "xstd"])[1]  # 1-SE rule: smallest good tree
  cp   <- ct[pick, "CP"]                               # pruning strength chosen by the rule
  cut  <- tree_fit(x, main, cp = 0, depth = 1)$splits[1, "index"]            # the first cut, before pruning
  boot <- replicate(300, {                             # 300 trees on resampled people, same pruning strength
    s <- tree_fit(x, main[sample(nrow(main), replace = TRUE), ], cp = cp, depth = 1)$splits
    if (is.null(s)) NA else s[1, "index"]              # NA = this tree made no cut
  })
  list(cut = cut, splits_after_pruning = ct[pick, "nsplit"], boot = boot)
}
p2_tree <- cached("p2_tree", sapply(c("GFR", "log2_ACR", "meds"), tree_one, simplify = FALSE))

## ---- p2-tree-table ----
p2_sum <- bind_rows(lapply(names(p2_tree), \(x) {
  t <- p2_tree[[x]]; high_risk <- if (x == "GFR") main[[x]] < t$cut else main[[x]] >= t$cut
  q <- quantile(t$boot, c(.025, .975), na.rm = TRUE)   # range of cuts over the resampled trees
  data.frame(marker = x, cut = t$cut, low = q[[1]], high = q[[2]],
             kept_after_pruning = t$splits_after_pruning, share_with_cut = mean(!is.na(t$boot)),
             n_risk = sum(high_risk), score_risk = mean(main$fried[high_risk]), frail_risk = 100 * mean(main$frail[high_risk]),
             n_other = sum(!high_risk), score_other = mean(main$fried[!high_risk]), frail_other = 100 * mean(main$frail[!high_risk]))
}))

## ---- p2-tree-plot ----
boxes <- function(question, panel, n1, s1, f1, n0, s0, f0) data.frame(
  panel = panel, x = c(0, -0.85, 0.85), y = c(1, 0, 0), role = c("root", "risk", "other"), answer = c("", "yes", "no"),
  text = c(question, sprintf("%d people\nscore %.1f\n%.0f%% frail", n1, s1, f1), sprintf("%d people\nscore %.1f\n%.0f%% frail", n0, s0, f0)))
ask <- c(GFR = sprintf("eGFR below %.0f?", p2_sum$cut[1]), log2_ACR = sprintf("ACR %.0f or more?", 2^p2_sum$cut[2]),
         meds = sprintf("%d or more\nmedications?", ceiling(p2_sum$cut[3])))
bind_rows(lapply(1:3, \(i) with(p2_sum[i, ], boxes(ask[i], c("eGFR", "ACR", "Medications")[i],
  n_risk, score_risk, frail_risk, n_other, score_other, frail_other)))) |>
  mutate(panel = factor(panel, c("eGFR", "ACR", "Medications"))) |> draw_tree()

## ---- p2-how-plot ----
cut <- p2_sum$cut[1]                                   # each dot is one person; the tree compares the two means
means <- data.frame(x = c(min(main$GFR), cut), xend = c(cut, max(main$GFR)),
                    y = c(p2_sum$score_risk[1], p2_sum$score_other[1]), side = c("risk", "other"))
set.seed(2026)
ggplot(main, aes(GFR, fried)) +
  geom_jitter(aes(colour = ifelse(GFR < cut, "risk", "other")), height = 0.18, width = 0, size = 1, alpha = 0.45) +
  geom_vline(xintercept = cut, linewidth = 1, linetype = "dashed") +
  geom_segment(aes(x, y, xend = xend, yend = y), data = means, linewidth = 1.6, colour = "black") +
  geom_label(aes((x + xend) / 2, y + 0.42, label = sprintf("average %.1f", y)), data = means, size = 4.2) +
  annotate("text", x = cut + 1.5, y = 4.5, label = sprintf("cut at %.0f", cut), hjust = 0, size = 4.2) +
  scale_colour_manual(values = c(risk = "#d95f02", other = "#2a6f97"), guide = "none") +
  labs(x = "eGFR", y = "Frailty score (0-4)") + theme(panel.grid.minor = element_blank())

## ---- p2-boot-plot ----
bind_rows(data.frame(panel = "eGFR", cut = p2_tree$GFR$boot), data.frame(panel = "log2(ACR)", cut = p2_tree$log2_ACR$boot),
          data.frame(panel = "Medications", cut = p2_tree$meds$boot)) |>
  mutate(panel = factor(panel, c("eGFR", "log2(ACR)", "Medications"))) |> filter(!is.na(cut)) |>
  ggplot(aes(cut)) + geom_histogram(bins = 25, fill = "#9ecae1", colour = "white") +
  geom_vline(aes(xintercept = cut), data = data.frame(panel = factor(c("eGFR", "log2(ACR)", "Medications"),
             c("eGFR", "log2(ACR)", "Medications")), cut = p2_sum$cut), colour = "#d95f02", linewidth = 1) +
  facet_wrap(~ panel, scales = "free_x") + labs(x = "Where the tree cuts", y = "Number of resampled trees")

## ---- p3-folds ----
set.seed(2026)
# 10-fold cross-validation, repeated 10 times: the same folds for every model
folds <- sapply(1:10, \(r) {                           # one column per repeat
  f <- integer(nrow(main))
  for (g in 0:1) f[main$frail == g] <- sample(rep_len(1:10, sum(main$frail == g)))  # equal share of frail
  f
})

## ---- p3-auc ----
steps3 <- c("Age + sex"                = "ns(age, 3) + sex",
            "+ eGFR + ACR"             = "ns(age, 3) + sex + GFR + log2_ACR",
            "+ medications"            = "ns(age, 3) + sex + GFR + log2_ACR + meds",
            "+ education, BMI,\ndiseases ..." = paste(m3, "+ GFR + log2_ACR"))
cv_pred <- function(rhs) sapply(1:10, \(r) {           # predictions for people the model has never seen
  p <- numeric(nrow(main))
  for (k in 1:10) {
    test  <- folds[, r] == k
    model <- glm(as.formula(paste("frail ~", rhs)), data = main[!test, ], family = binomial)
    p[test] <- predict(model, main[test, ], type = "response")
  }
  p
})
p3_pred <- cached("p3_pred", lapply(steps3, cv_pred))                     # 10 columns of predictions per model
auc_one <- function(p, y) {                            # share of (frail, not frail) pairs ranked correctly
  r <- rank(p); n1 <- sum(y); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * (length(y) - n1))
}
auc_cv <- function(p, who = seq_len(nrow(main)))       # AUC inside each test fold, then the average of 100 folds
  mean(sapply(1:10, \(r) sapply(1:10, \(k) {
    i <- who[folds[who, r] == k]; y <- main$frail[i]
    if (length(unique(y)) < 2) NA else auc_one(p[i, r], y) })), na.rm = TRUE)
p3_boot <- cached("p3_boot", {                         # resample people 500 times for the 95% CI
  set.seed(2026)
  t(replicate(500, { w <- sample(nrow(main), replace = TRUE); sapply(p3_pred, auc_cv, who = w) }))
})
p3_auc <- data.frame(model = names(steps3), auc = sapply(p3_pred, auc_cv),
                     low = apply(p3_boot, 2, quantile, .025), high = apply(p3_boot, 2, quantile, .975), row.names = NULL)
gain    <- p3_boot[, -1] - p3_boot[, -4]               # gain of each step over the step before
p3_gain <- data.frame(step = names(steps3)[-1], gain = diff(p3_auc$auc),
                      low = apply(gain, 2, quantile, .025), high = apply(gain, 2, quantile, .975), row.names = NULL)

## ---- p3-tree ----
main$frail_f <- factor(main$frail, 0:1, c("Not frail", "Frail"))
# Equal priors: missing one frail person counts as much as about 7 false alarms
grow_tree <- function(d) {
  t  <- rpart(frail_f ~ GFR + ACR + age + sex, data = d, method = "class", parms = list(prior = c(.5, .5)),
              control = rpart.control(minbucket = 30, cp = 0, xval = 10))
  ct <- t$cptable
  best <- which.min(ct[, "xerror"])                    # tree size with the lowest CV error
  pick <- which(ct[, "xerror"] <= ct[best, "xerror"] + ct[best, "xstd"])[1]   # 1-SE rule: smallest good tree
  prune(t, cp = ct[pick, "CP"])
}
set.seed(2026)
screen_tree <- grow_tree(main)
screen_tree

## ---- p3-rules ----
measures <- function(flag, truth = main$frail) c(      # flag = TRUE: the rule says "check this person"
  flagged = mean(flag), sens = mean(flag[truth == 1]), spec = mean(!flag[truth == 0]),
  ppv = mean(truth[flag]), npv = mean(1 - truth[!flag]))
egfr_cut <- function(d, how) {                         # cut-off for "eGFR below c"
  c_all <- sort(unique(d$GFR)) + 0.005
  sens  <- sapply(c_all, \(c) mean(d$GFR[d$frail == 1] < c))
  spec  <- sapply(c_all, \(c) mean(d$GFR[d$frail == 0] >= c))
  if (how == "youden") c_all[which.max(sens + spec - 1)] else min(c_all[sens >= 0.8])
}
cut_youden <- egfr_cut(main, "youden")
cut_sens80 <- egfr_cut(main, "sens80")
boot_youden <- cached("boot_youden", {
  set.seed(2026)
  replicate(1000, egfr_cut(main[sample(nrow(main), replace = TRUE), ], "youden"))
})
youden_ci   <- quantile(boot_youden, c(.025, .975))

cv_rule <- function(make_flag) rowMeans(sapply(1:10, \(r) {  # rules learned from data are tested on new people
  flag <- logical(nrow(main))
  for (k in 1:10) { test <- folds[, r] == k; flag[test] <- make_flag(main[!test, ], main[test, ]) }
  measures(flag)
}))
p3_rules <- cached("p3_rules", {
  set.seed(2026)
  bind_rows(
  "eGFR < 45"                   = measures(main$GFR < 45),
  "eGFR < 60 and ACR 30+"       = measures(main$GFR < 60 & main$ACR >= 30),
  "eGFR, Youden cut-off"        = cv_rule(\(tr, te) te$GFR < egfr_cut(tr, "youden")),
  "eGFR, sensitivity 80%"       = cv_rule(\(tr, te) te$GFR < egfr_cut(tr, "sens80")),
  "Screening tree"              = cv_rule(\(tr, te) predict(grow_tree(tr), te, type = "class") == "Frail"),
  .id = "rule")
})

## ---- p3-auc-plot ----
p3_auc |> mutate(model = factor(model, rev(names(steps3)))) |>
  ggplot(aes(auc, model)) +
  geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey40") +  # 0.5 = no better than a coin
  geom_segment(aes(x = low, xend = high, yend = model), linewidth = 0.9, colour = "#2a6f97") +
  geom_point(size = 3.5, colour = "#1f5673") +
  geom_text(aes(label = sprintf("%.2f", auc)), vjust = -0.9, size = 4.2) +
  scale_x_continuous(limits = c(0.48, 1), breaks = seq(0.5, 1, 0.1)) +
  labs(x = "AUC (95% CI): 0.5 = coin flip, 1 = perfect", y = NULL) + theme(panel.grid.minor = element_blank())

## ---- p3-tree-plot ----
age_cut <- screen_tree$splits[1, "index"]              # the tree cuts at 81.5, so 82 years or older
older   <- main$age >= age_cut
box3    <- function(g) sprintf("%d people\n%d frail (%.0f%%)", sum(g), sum(main$frail[g]), 100 * mean(main$frail[g]))
data.frame(panel = "Offered to the tree: eGFR, ACR, age, sex", x = c(0, -0.85, 0.85), y = c(1, 0, 0),
           role = c("root", "risk", "other"), answer = c("", "yes", "no"),
           text = c(sprintf("Age %d or older?", ceiling(age_cut)), paste0("Check more closely\n", box3(older)),
                    paste0("Usual care\n", box3(!older)))) |> draw_tree()

## ---- p3-rules-plot ----
p3_rules |> filter(rule != "Screening tree") |> select(rule, `Frail people\nfound` = sens, `Not frail,\nleft alone` = spec,
                   `Flagged who\nare frail` = ppv, `Not flagged who\nare not frail` = npv) |>
  pivot_longer(-rule) |>
  mutate(rule = sub("eGFR, Youden cut-off", sprintf("eGFR, Youden cut-off (%.0f)", cut_youden), rule),
         rule = sub("eGFR, sensitivity 80%", sprintf("eGFR, finds 80%% (%.0f)", cut_sens80), rule),
         rule = factor(rule, rev(unique(rule))), name = factor(name, unique(name))) |>
  ggplot(aes(name, rule, fill = value)) + geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * value), colour = value > 0.6), size = 5) +
  scale_colour_manual(values = c("black", "white"), guide = "none") +
  scale_fill_gradient(low = "#eef5fa", high = "#1f5673", guide = "none") +
  scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) + theme(panel.grid = element_blank())

## ---- p3-three ----
# Extra check, not shown in the slides (needs the package partykit).
# The tree always asks about age first. What happens when age cannot compete?
grow_no_age <- function(d) {                           # same settings as the screening tree, but age is not offered
  t  <- rpart(frail_f ~ GFR + ACR + sex, data = d, method = "class", parms = list(prior = c(.5, .5)),
              control = rpart.control(minbucket = 30, cp = 0, xval = 10))
  ct <- t$cptable; best <- which.min(ct[, "xerror"])
  prune(t, cp = ct[which(ct[, "xerror"] <= ct[best, "xerror"] + ct[best, "xstd"])[1], "CP"])
}
set.seed(2026)
no_age_tree <- grow_no_age(main)
no_age_cv   <- cached("no_age_cv", { set.seed(2026)
  cv_rule(\(tr, te) predict(grow_no_age(tr), te, type = "class") == "Frail") })
# Model-based tree: a logistic model with the Model 1 variables sits in every box.
# It splits on eGFR or ACR only if people who are alike in age, sex, BMI ... still differ
adj_tree <- partykit::glmtree(as.formula(paste("frail ~", m1, "| GFR + log2_ACR")), data = main,
                              family = binomial, parm = 1, minsize = 30, alpha = 0.05)
adj_p <- partykit::info_node(partykit::node_party(adj_tree))$test["p.value", ]   # p-value for a split on each marker

## ---- p3-three-plot ----
gfr_cut <- no_age_tree$splits[1, "index"]; low <- main$GFR < gfr_cut; old <- main$age >= screen_tree$splits[1, "index"]
leaf <- \(g) sprintf("%d people\n%d frail (%.0f%%)", sum(g), sum(main$frail[g]), 100 * mean(main$frail[g]))
titles <- c("1. Age can compete", "2. Age is left out", "3. Same age, sex, BMI ...")
trees3 <- bind_rows(
  data.frame(panel = titles[1], x = c(0, -0.85, 0.85), y = c(1, 0, 0), role = c("root", "risk", "other"), answer = c("", "yes", "no"),
             text = c(sprintf("Age %d or older?", ceiling(screen_tree$splits[1, "index"])), leaf(old), leaf(!old))),
  data.frame(panel = titles[2], x = c(0, -0.85, 0.85), y = c(1, 0, 0), role = c("root", "risk", "other"), answer = c("", "yes", "no"),
             text = c(sprintf("eGFR below %.0f?", gfr_cut), leaf(low), leaf(!low))),
  data.frame(panel = titles[3], x = 0, y = 1, role = "root", answer = "", text = paste0("No cut on eGFR or ACR\n", leaf(rep(TRUE, nrow(main))))))
draw_tree(mutate(trees3, panel = factor(panel, titles)))
