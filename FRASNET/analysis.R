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
             "Urinary creatinine > 5 g/L set to missing", "Medications 0 set to missing (not recorded)"),
  People = c(sum(abs(ratio - 1) > 0.01, na.rm = TRUE),
             sum(raw$alb_crea == 0 & is.na(acr), na.rm = TRUE),
             sum(raw$urinary_creatinine > 5, na.rm = TRUE),
             length(which(r7))))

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
dat <- clean                                           # everyone; incomplete records leave at the flow step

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
  step  = c("Enrolled", "Frailty score available",
            "eGFR and ACR available", "All covariates available"),
  n     = c(nrow(dat), nrow(s1), nrow(s2), nrow(s3)),
  frail = c(sum(dat$frail, na.rm = TRUE), sum(s1$frail), sum(s2$frail), sum(s3$frail)))

## ---- p0-flow-plot ----
flow |>
  mutate(y = 4:1, lost = c(NA, -diff(n)),                   # lost = people removed at this step
         text = paste0(step, "\nn = ", n, " (", frail, " frail)")) |>
  ggplot(aes(0, y)) +
  geom_segment(aes(xend = 0, yend = y - 0.65), data = \(d) d[1:3, ],
               arrow = arrow(length = unit(2, "mm"))) +     # arrows between the steps
  geom_label(aes(label = text), size = 3.9, label.padding = unit(2, "mm")) +
  geom_text(aes(0.12, y + 0.5, label = paste(lost, "removed")), data = \(d) d[-1, ],
            hjust = 0, size = 3.7, colour = "firebrick") +  # people lost at each step
  xlim(-0.6, 0.6) + ylim(0.6, 4.4) + theme_void()

## ---- p0-random ----
# Are people with missing data different from the others? If yes, the data are not missing completely at random
look <- c(age = "Age", BMI_calculated = "BMI", meds = "Medications", hypertension = "Hypertension", heart_disease = "Heart disease",
          stroke = "Stroke", diabetes = "Diabetes", smoking = "Smoking", GFR = "eGFR", log2_ACR = "ACR (log2)",
          frail = "Frail", SPPB_total_score = "SPPB", PASE = "PASE", MMSE_total = "MMSE")
dat$removed <- as.integer(!dat$ID %in% main$ID)             # 1 = not in the main analysis
compare_missing <- function(g) bind_rows(lapply(names(look), \(v) {
  x <- dat[[v]]; a <- x[dat[[g]] == 1]; b <- x[dat[[g]] == 0]
  p <- if (length(unique(na.omit(x))) == 2) fisher.test(table(x, dat[[g]]))$p.value else wilcox.test(a, b)$p.value
  data.frame(group = g, variable = look[[v]], smd = (mean(a, na.rm = TRUE) - mean(b, na.rm = TRUE)) / sd(x, na.rm = TRUE), p = p,
             a = mean(a, na.rm = TRUE), b = mean(b, na.rm = TRUE)) }))
miss_cmp <- bind_rows(compare_missing("gap"), compare_missing("removed"))
miss_all <- anova(glm(removed ~ 1, binomial, dat), glm(removed ~ age + sex + BMI_calculated, binomial, dat), test = "LRT")[["Pr(>Chi)"]][2]
# One table for the slide: people in the analysis against people we removed
rem <- filter(miss_cmp, group == "removed"); row.names(rem) <- rem$variable
pc  <- \(v) c(sprintf("%.0f%%", 100 * rem[v, "b"]), sprintf("%.0f%%", 100 * rem[v, "a"]))
av  <- \(v, d = 1) c(sprintf("%.*f", d, rem[v, "b"]), sprintf("%.*f", d, rem[v, "a"]))
med <- tapply(dat$ACR, dat$removed, median, na.rm = TRUE)
miss_tab <- as.data.frame(rbind(c("Age (mean)", av("Age")), c("Medications (mean)", av("Medications")), c("Heart disease", pc("Heart disease")),
  c("Stroke", pc("Stroke")), c("Hypertension", pc("Hypertension")), c("eGFR (mean)", av("eGFR")), c("ACR (median)", sprintf("%.1f", med)),
  c("Frail", pc("Frail")), c("SPPB (mean)", av("SPPB"))))
miss_tab$p <- sub("p = ", "", p_apa(rem[c("Age", "Medications", "Heart disease", "Stroke", "Hypertension", "eGFR", "ACR (log2)", "Frail", "SPPB"), "p"]))
names(miss_tab) <- c("", sprintf("In the analysis (%s)", format(sum(dat$removed == 0), big.mark = ",")), sprintf("Removed (%d)", sum(dat$removed)), "p")

## ---- p0-dag ----
node <- data.frame(                                         # position of each box
  name = c("Age, sex, education, income,\nsmoking, diabetes, BMI", "Kidney function\n(eGFR, ACR)",
           "Frailty (main)\nPerformance (SPPB)\nActivity (PASE)\nCognition (MMSE)",
           "Hypertension, heart\ndisease, stroke", "Number of\nmedications"),
  x = c(5, 1, 9, 5, 5), y = c(6, 4, 4, 2.9, 1.2),
  role = c("Control variable", "Explanatory", "Response", "Direction uncertain", "Direction uncertain"))
edge <- data.frame(                                         # arrows from (x, y) to (xend, yend)
  x    = c(4.2, 5.8, 2.1, 2.1, 6.4, 5, 1.6, 6.0),
  y    = c(5.5, 5.5, 4.0, 3.6, 3.0, 2.4, 3.5, 1.4),
  xend = c(1.6, 8.2, 7.7, 3.5, 7.7, 5, 4.0, 8.3),
  yend = c(4.5, 4.9, 4.0, 3.1, 3.6, 1.7, 1.4, 3.1),
  two_way = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE))
ggplot() +
  geom_segment(aes(x, y, xend = xend, yend = yend), data = edge[!edge$two_way, ],
               arrow = arrow(length = unit(2.5, "mm"))) +   # assumed direction
  geom_segment(aes(x, y, xend = xend, yend = yend), data = edge[edge$two_way, ], linetype = "dashed",
               arrow = arrow(length = unit(2.5, "mm"), ends = "both")) +  # possibly both directions
  geom_label(aes(x, y, label = name, fill = role), data = node, size = 3.9,
             label.padding = unit(2, "mm"), key_glyph = "rect") +
  scale_fill_manual(values = c(`Control variable` = "grey90", Explanatory = "#9ecae1", Response = "#fdae6b",
                               `Direction uncertain` = "#fff3c4")) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.7, 6.4)) +
  labs(fill = NULL) + theme_void() + theme(legend.position = "bottom")

## ---- p0-adjust ----
adjust <- data.frame(
  Variable = c("Age, sex, education, income, smoking, diabetes, BMI", "Hypertension, heart disease, stroke",
               "Number of medications"),
  Role     = c("Linked to both sides", "Direction uncertain", "Direction uncertain"),
  `Model 1` = c("yes", "no", "no"),
  `Model 2` = c("yes", "yes", "no"),
  `Model 3` = c("yes", "yes", "yes"), check.names = FALSE)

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
steps <- c("Unadjusted" = "No control variables", "Model 1" = "Model 1: same age, sex,\nBMI, education ...",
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

## ---- p1-prob ----
# Probability of frailty if everybody had the same control variables (Model 3), and only the eGFR group differed
same_people <- function(d, v = "Model 3") {
  m <- suppressWarnings(glm(as.formula(paste("frail ~ egfr_g +", covs[v])), binomial, d))
  sapply(c(">=60", "<45"), \(g) mean(predict(m, mutate(d, egfr_g = factor(g, levels(main$egfr_g))), type = "response")))
}
p1_prob3 <- cached("p1_prob3", sapply(names(covs), \(v) { set.seed(2026)      # 95% CI from 1,000 resamples of people
  b <- replicate(1000, diff(same_people(main[sample(nrow(main), replace = TRUE), ], v)))
  e <- same_people(main, v); c(low = e[[2]], high = e[[1]], from = quantile(b, .025, names = FALSE), to = quantile(b, .975, names = FALSE)) }))
pct0 <- \(x) sprintf("%.1f%%", 100 * x)
prob_tab <- function(raw) {                            # raw: the row with the observed shares
  m <- as.data.frame(t(p1_prob3)); k <- filter(p1_or, set == "One marker", term == "egfr_g<45")
  data.frame(a = c("None (observed)", "Model 1: age, sex, BMI ...", "Model 2: + diseases", "Model 3: + medications"),
             b = pct0(c(raw$prob, m$low)), c = pct0(c(raw$ref, m$high)),
             d = sprintf("%.1f [%.1f, %.1f]", 100 * c(raw$diff, m$low - m$high), 100 * c(raw$d_low, m$from), 100 * c(raw$d_high, m$to)),
             e = sub("p = |p ", "", p_apa(c(raw$p, k$p[match(names(covs), k$model)]))))
}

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
# Two people with very low eGFR are not in the sample: ID 125 (ACR and medications missing) and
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

## ---- boot-one ----
boot_one <- function(x, label, unit = identity) {        # one variable per figure: how often does the tree cut here?
  b <- na.omit(p2_tree[[x]]$boot); k <- p2_sum$marker == x
  d <- data.frame(cut = unit(b)) ; lim <- unit(c(p2_sum$low[k], p2_sum$high[k]))
  ggplot(d, aes(cut)) + annotate("rect", xmin = lim[1], xmax = lim[2], ymin = -Inf, ymax = Inf, fill = "#fdd0a2", alpha = 0.5) +
    geom_histogram(bins = 30, fill = "#2a6f97", colour = "white") +
    geom_vline(xintercept = unit(p2_sum$cut[k]), colour = "#d95f02", linewidth = 1.2) +
    labs(x = label, y = "Number of resampled trees") + theme(panel.grid.minor = element_blank())
}
## ---- boot-egfr ----
boot_one("GFR", "Cut on eGFR")
## ---- boot-acr ----
boot_one("log2_ACR", "Cut on ACR (mg/g, log scale)", \(x) 2^x) + scale_x_log10(breaks = c(5, 10, 15, 30, 50))
## ---- boot-meds ----
m <- na.omit(p2_tree$meds$boot)
data.frame(cut = ceiling(m)) |> count(cut) |> ggplot(aes(factor(cut), n)) + geom_col(width = 0.7, fill = "#2a6f97") +
  geom_text(aes(label = n), vjust = -0.4, size = 4) + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Cut: this many medications or more", y = "Number of resampled trees") + theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())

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
p3_rules |> filter(rule != "Screening tree") |> select(rule, Sensitivity = sens, Specificity = spec, PPV = ppv, NPV = npv) |>
  pivot_longer(-rule) |>
  mutate(rule = sub("eGFR, Youden cut-off", sprintf("eGFR, Youden cut-off (%.0f)", cut_youden), rule),
         rule = sub("eGFR, sensitivity 80%", sprintf("eGFR, sensitivity 80%% (%.0f)", cut_sens80), rule),
         rule = factor(rule, rev(unique(rule))), name = factor(name, unique(name))) |>
  ggplot(aes(name, rule, fill = value)) + geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * value), colour = value > 0.6), size = 5) +
  scale_colour_manual(values = c("black", "white"), guide = "none") +
  scale_fill_gradient(low = "#eef5fa", high = "#1f5673", guide = "none") +
  scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) + theme(panel.grid = element_blank())

## ---- sec-data ----
dat <- dat |> mutate(sppb_rev = 12 - SPPB_total_score,    # reversed: higher = poorer performance
                     sppb     = SPPB_total_score, log_pase = log(PASE + 1), mmse = MMSE_total)
covariates <- setdiff(model_vars, "frail")
sec_data <- sapply(c("sppb", "log_pase", "mmse"), \(o)   # one sample per outcome, the same for Models 1 to 3
  dat[complete.cases(dat[c(covariates, o)]), ], simplify = FALSE)
sec_data$sppb$sppb_f <- factor(sec_data$sppb$sppb_rev, ordered = TRUE)

## ---- sec-models ----
sec_fit <- function(o, rhs) {                            # SPPB: ordinal logistic; PASE and MMSE: linear
  if (o == "sppb") MASS::polr(as.formula(paste("sppb_f ~", rhs)), sec_data[[o]], Hess = TRUE)
  else lm(as.formula(paste(o, "~", rhs)), sec_data[[o]])
}
sec_est <- function(m, terms) {                          # estimate, 95% CI and p-value
  V <- if (inherits(m, "polr")) vcov(m) else car::hccm(m, type = "hc3")   # robust standard errors for lm
  b <- coef(m)[terms]; se <- sqrt(diag(V))[match(terms, names(coef(m)))]
  data.frame(term = terms, b = b, low = b - 1.96 * se, high = b + 1.96 * se,
             p = 2 * pnorm(-abs(b / se)), row.names = NULL)
}
sec_or <- bind_rows(lapply(names(sec_data), \(o) bind_rows(lapply(names(covs), \(v) {
  bind_rows(sec_est(sec_fit(o, paste("egfr_g +", covs[v])), egfr_terms),
            sec_est(sec_fit(o, paste("acr_g +", covs[v])), "acr_g>=30")) |> mutate(outcome = o, model = v) }))))
sec_joint <- bind_rows(lapply(names(sec_data), \(o)      # both markers in one model (Model 1)
  sec_est(sec_fit(o, paste("egfr_g + acr_g +", m1)), c(egfr_terms, "acr_g>=30")) |> mutate(outcome = o)))

## ---- sec-no-zero ----
# The same activity model (Model 3) without the people who have PASE = 0
pase_nz  <- filter(sec_data$log_pase, PASE > 0)
pase_n0  <- sum(sec_data$log_pase$PASE == 0)
pase_nz_fit <- \(x, tm) sec_est(lm(as.formula(paste("log_pase ~", x, "+", covs["Model 3"])), pase_nz), tm)
pase_nz_acr <- pase_nz_fit("acr_g", "acr_g>=30"); pase_nz_egfr <- pase_nz_fit("egfr_g", "egfr_g<45")

## ---- sec-sppb-cuts ----
# Proportional odds: is the odds ratio the same wherever we divide the SPPB score?
sppb_cuts <- bind_rows(lapply(c(10, 9, 8, 7, 6), \(k) {
  d <- mutate(sec_data$sppb, poor = as.integer(sppb <= k))
  get_or(glm(as.formula(paste("poor ~ egfr_g +", m1)), binomial, d), "egfr_g<45") |> mutate(cut = k, events = sum(d$poor)) }))
mmse_low <- get_or(glm(as.formula(paste("I(mmse < 23.8) ~ egfr_g + acr_g +", m1)), binomial, sec_data$mmse),
                   c(egfr_terms, "acr_g>=30"))           # supplementary: cognitive impairment yes or no

## ---- sec-shape ----
bend <- function(o, x, cov) {                            # p-value: curve vs straight line (linear model of the score)
  f <- \(term) lm(as.formula(paste(o, "~", term, "+", cov)), sec_data[[o]])
  anova(f(x), f(paste0("ns(", x, ", 3)")))[["Pr(>F)"]][2]
}
sec_bend <- expand.grid(outcome = names(sec_data), marker = c("GFR", "log2_ACR"), stringsAsFactors = FALSE)
sec_bend$p_m1 <- mapply(bend, sec_bend$outcome, sec_bend$marker, m1)
sec_bend$p_m2 <- mapply(bend, sec_bend$outcome, sec_bend$marker, m2)

## ---- sec-break ----
# Segmented regression: two straight lines that meet at a breakpoint.
# Every possible breakpoint (steps of 0.5, at least 30 people on each side) is tried; the best fit wins.
break_point <- function(o, d, cov) {
  X    <- model.matrix(as.formula(paste("~ GFR +", cov)), d)             # straight line + covariates
  grid <- seq(sort(d$GFR)[30], sort(d$GFR, decreasing = TRUE)[30], by = 0.5)
  Z    <- sapply(grid, \(c) pmax(c - d$GFR, 0))                          # extra slope below the breakpoint
  q    <- qr(X); Zr <- qr.resid(q, Z); r <- qr.resid(q, d[[o]])
  grid[which.max(colSums(Zr * r)^2 / colSums(Zr^2))]                     # largest improvement in fit
}
sec_break <- cached("sec_break", sapply(names(sec_data), \(o) {
  set.seed(2026); d <- sec_data[[o]]
  s <- segmented::segmented(lm(as.formula(paste(o, "~ GFR +", m1)), d), seg.Z = ~GFR, psi = break_point(o, d, m1))
  list(m1 = break_point(o, d, m1), m2 = break_point(o, d, m2),           # adjusted for Model 1 and Model 2
       segmented = s$psi[1, "Est."], slopes = segmented::slope(s)$GFR[, "Est."],   # the same from the package
       boot = replicate(1000, break_point(o, d[sample(nrow(d), replace = TRUE), ], m1)))  # for the 95% CI
}, simplify = FALSE))

## ---- sec-tree ----
sec_tree <- cached("sec_tree", sapply(names(sec_data), \(o) {     # same steps as for the frailty score
  d <- sec_data[[o]]; grow <- \(dd, cp, depth = 30, xval = 0) rpart(as.formula(paste(o, "~ GFR")), dd, method = "anova",
    control = rpart.control(minbucket = 30, cp = cp, maxdepth = depth, xval = xval))
  set.seed(2026); ct <- grow(d, 0, xval = 10)$cptable; best <- which.min(ct[, "xerror"])
  pick <- which(ct[, "xerror"] <= ct[best, "xerror"] + ct[best, "xstd"])[1]
  list(cut = grow(d, 0, 1)$splits[1, "index"], kept = ct[pick, "nsplit"], boot = replicate(300, {
    s <- grow(d[sample(nrow(d), replace = TRUE), ], ct[pick, "CP"], 1)$splits; if (is.null(s)) NA else s[1, "index"] }))
}, simplify = FALSE))
q95 <- \(x) quantile(x, c(.025, .975), na.rm = TRUE)
sec_cut <- bind_rows(lapply(names(sec_data), \(o) data.frame(outcome = o, n = nrow(sec_data[[o]]),
  break_m1 = sec_break[[o]]$m1, segmented = sec_break[[o]]$segmented, break_low = q95(sec_break[[o]]$boot)[[1]], break_high = q95(sec_break[[o]]$boot)[[2]],
  break_m2 = sec_break[[o]]$m2, slope_below = sec_break[[o]]$slopes[1], slope_above = sec_break[[o]]$slopes[2],
  tree = sec_tree[[o]]$cut, tree_low = q95(sec_tree[[o]]$boot)[[1]], tree_high = q95(sec_tree[[o]]$boot)[[2]],
  tree_kept = sec_tree[[o]]$kept, tree_share = mean(!is.na(sec_tree[[o]]$boot)))))

## ---- sec-kdigo ----
sec_data <- lapply(sec_data, \(d) mutate(d, low_egfr = as.integer(GFR < 60), high_acr = as.integer(ACR >= 30),
  kdigo = factor(case_when(GFR >= 60 & ACR < 30 ~ "Both normal", GFR >= 60 ~ "Only ACR 30+",
                           ACR < 30 ~ "Only eGFR < 60", TRUE ~ "Both abnormal"), levels(main$kdigo))))
sec_kdigo <- bind_rows(lapply(names(sec_data), \(o) bind_rows(lapply(names(covs)[1:2], \(v) bind_rows(
  sec_est(sec_fit(o, paste("kdigo +", covs[v])), paste0("kdigo", levels(main$kdigo)[-1])),
  sec_est(sec_fit(o, paste("low_egfr * high_acr +", covs[v])), "low_egfr:high_acr")) |> mutate(outcome = o, model = v)))))

## ---- sec-forest-plot ----
name4 <- c(frail = "Frailty\n(odds ratio)", sppb = "Performance, SPPB\n(odds ratio, poorer)",
           log_pase = "Activity, PASE\n(% difference)", mmse = "Cognition, MMSE\n(points)")
forest4 <- bind_rows(
  filter(p1_or, set == "One marker") |> transmute(term, model, outcome = "frail", b = OR, low, high),
  sec_or |> filter(outcome == "sppb")     |> mutate(across(c(b, low, high), exp)),
  sec_or |> filter(outcome == "log_pase") |> mutate(across(c(b, low, high), \(x) 100 * (exp(x) - 1))),
  sec_or |> filter(outcome == "mmse")) |>
  filter(term != "egfr_g45-59") |>
  mutate(marker = factor(ifelse(term == "acr_g>=30", "ACR 30+", "eGFR < 45"), c("ACR 30+", "eGFR < 45")),
         none = ifelse(outcome %in% c("frail", "sppb"), 1, 0), outcome = factor(name4[outcome], name4))
ggplot(forest4, aes(b, marker, colour = model)) +
  geom_vline(aes(xintercept = none), linetype = "dashed", colour = "grey40") +     # dashed = no difference
  geom_linerange(aes(xmin = low, xmax = high), position = position_dodge(width = -0.6), linewidth = 0.9) +
  geom_point(size = 3, position = position_dodge(width = -0.6)) +
  facet_wrap(~ outcome, scales = "free_x", nrow = 1) +
  scale_colour_manual(values = c("Model 1" = "#1f5673", "Model 2" = "#8a8a8a", "Model 3" = "#d95f02")) +
  labs(x = NULL, y = NULL, colour = NULL) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), strip.text = element_text(size = 10.5),
        panel.spacing = unit(5, "mm"), axis.text.x = element_text(size = 10))

## ---- sec-sppb-plot ----
sppb_bar <- sec_data$sppb |> group_by(kdigo) |> summarise(n = n(), mean = mean(sppb))
ggplot(sppb_bar, aes(kdigo, mean)) + geom_col(width = 0.6, fill = "#2a6f97") +
  geom_text(aes(label = sprintf("%.1f\n%d people", mean, n)), vjust = -0.25, size = 4, lineheight = 0.95) +
  scale_y_continuous(limits = c(0, 13), breaks = seq(0, 12, 3)) +
  labs(x = NULL, y = "Mean SPPB (0-12, higher = better)") +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())

## ---- sec-break-plot ----
out3 <- c(sppb = "SPPB (0-12)", log_pase = "log(PASE + 1)", mmse = "MMSE")
seg_line <- bind_rows(lapply(names(out3), \(o) {         # fitted two-line model for one typical person
  d <- mutate(sec_data[[o]], z = pmax(sec_break[[o]]$m1 - GFR, 0)); g <- seq(15, 100, 0.5)
  new <- cbind(typical, GFR = g, z = pmax(sec_break[[o]]$m1 - g, 0))
  data.frame(outcome = out3[[o]], GFR = g,
             bent   = predict(lm(as.formula(paste(o, "~ GFR + z +", m1)), d), new),
             smooth = predict(lm(as.formula(paste(o, "~ ns(GFR, 3) +", m1)), d), new))
})) |> mutate(outcome = factor(outcome, out3))
band <- transmute(sec_cut, outcome = factor(out3[outcome], out3), low = break_low, high = break_high, cut = break_m1)
ggplot(seg_line) +
  geom_rect(aes(xmin = low, xmax = high, ymin = -Inf, ymax = Inf), data = band, fill = "#fdd0a2", alpha = 0.6) +
  geom_vline(aes(xintercept = cut), data = band, linetype = "dashed", colour = "#d95f02", linewidth = 0.8) +
  geom_line(aes(GFR, smooth, colour = "Smooth curve"), linewidth = 0.9) +
  geom_line(aes(GFR, bent, colour = "Two lines with a breakpoint"), linewidth = 1.2) +
  facet_wrap(~ outcome, scales = "free_y") +
  scale_colour_manual(values = c("Smooth curve" = "grey55", "Two lines with a breakpoint" = "#1f5673")) +
  labs(x = "eGFR", y = "Predicted score (higher = better)", colour = NULL) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

## ---- sec-tree-plot ----
sec_leaf <- function(g, d, o) switch(o,
  sppb     = sprintf("%d people\nmean\nSPPB %.1f", sum(g), mean(d$sppb[g])),
  log_pase = sprintf("%d people\nmedian\nPASE %.0f", sum(g), median(d$PASE[g])),
  mmse     = sprintf("%d people\nmean\nMMSE %.1f", sum(g), mean(d$mmse[g])))
bind_rows(lapply(names(out3), \(o) { d <- sec_data[[o]]; cut <- sec_tree[[o]]$cut; g <- d$GFR < cut
  data.frame(panel = c(sppb = "SPPB", log_pase = "PASE", mmse = "MMSE")[[o]], x = c(0, -0.85, 0.85), y = c(1, 0, 0),
             role = c("root", "risk", "other"), answer = c("", "yes", "no"),
             text = c(sprintf("eGFR below %.0f?", cut), sec_leaf(g, d, o), sec_leaf(!g, d, o))) })) |>
  mutate(panel = factor(panel, c("SPPB", "PASE", "MMSE"))) |> draw_tree()

## ---- mv-tree ----
# One tree for all four responses together. eGFR and ACR compete freely at every step.
# ctree(): a box is split only if eGFR or ACR is linked to the four responses (p < .05, permutation test)
resp <- c("fried", "sppb", "log_pase", "mmse")
mv <- as.data.frame(dat[complete.cases(dat[c(covariates, resp)]), ])
grow_mv <- function(y, d) partykit::ctree(as.formula(paste(paste(y, collapse = " + "), "~ GFR + log2_ACR")), data = d,
                                          control = partykit::ctree_control(minbucket = 30, alpha = 0.05))
mv_tree <- grow_mv(resp, mv)
mv_tree
mv$box  <- predict(mv_tree, type = "node")
mv_box  <- mv |> group_by(box) |> summarise(n = n(), age = mean(age), frail = 100 * mean(frail), sppb = mean(sppb),
                                            pase = median(PASE), mmse = mean(mmse))
inner   <- partykit::nodeapply(mv_tree, ids = c(1, 3, 4), FUN = \(b) partykit::split_node(b)$breaks)
mv_cut  <- c(egfr1 = inner[[1]], acr = 2^inner[[2]], egfr2 = inner[[3]])   # ACR back from log2 to mg/g
# The same tree after removing the part explained by Model 1 (age, sex, BMI ...)
for (y in resp) mv[[paste0(y, "_adj")]] <- resid(lm(as.formula(paste(y, "~", m1)), mv))
mv_adj     <- grow_mv(paste0(resp, "_adj"), mv)
mv_adj_acr <- 2^partykit::split_node(partykit::node_party(mv_adj))$breaks
mv_adj

## ---- mv-tree-plot ----
leaf4 <- with(mv_box, sprintf("%d people\n%.0f%% frail\nSPPB %.1f\nPASE %.0f\nMMSE %.1f", n, frail, sppb, pase, mmse))
box4 <- data.frame(
  x = c(3.0, 5.0, 3.6, 1.0, 2.4, 4.8, 7.4), y = c(4.2, 3.0, 1.8, 2.6, 0.2, 0.2, 1.4),
  text = c(sprintf("eGFR %.0f or lower?", mv_cut[1]), sprintf("ACR %.0f or lower?", mv_cut[2]),
           sprintf("eGFR %.0f or lower?", mv_cut[3]), leaf4),
  role = c("root", "root", "root", "risk", "other", "other", "mid"))
arm <- data.frame(a = c(1, 1, 2, 2, 3, 3), b = c(4, 2, 3, 7, 5, 6), word = c("yes", "no", "yes", "no", "yes", "no"))
arm <- cbind(arm, x = box4$x[arm$a], y = box4$y[arm$a], xend = box4$x[arm$b], yend = box4$y[arm$b])
ggplot() +
  geom_segment(aes(x, y, xend = xend, yend = yend), data = arm, colour = "grey50", linewidth = 0.8) +
  geom_label(aes(x * .62 + xend * .38, y * .62 + yend * .38, label = word), data = arm, label.size = 0, size = 3.6) +
  geom_label(aes(x, y, label = text, fill = role), data = box4, size = 3.7, lineheight = 1, label.padding = unit(2, "mm")) +
  scale_fill_manual(values = c(root = "grey92", risk = "#fdae6b", mid = "#fee6ce", other = "#c6dbef"), guide = "none") +
  coord_cartesian(xlim = c(0.2, 8.4), ylim = c(-0.45, 4.4)) + theme_void()

## ---- roadmap-plot ----
road <- data.frame(x = rep(1:3, each = 3), y = rep(3:1, 3), role = rep(c("part", "method", "response"), 3), text = c(
  "Part 1: Association\nIs there a link?", "Logistic, ordinal and linear\nregression, Models 1 to 3", "Frailty, SPPB, PASE, MMSE",
  "Part 2: Critical value\nWhere does risk start to rise?", "Curves, breakpoints\nand decision trees", "Frailty, SPPB, PASE, MMSE",
  "Part 3: Identification\nCan it help to find frail adults?", "AUC and simple cut-offs,\ncross-validated", "Frailty only"))
ggplot(road, aes(x, y)) +
  geom_segment(aes(x = 2, xend = x, y = 4.05, yend = 3.35), data = road[road$y == 3, ], arrow = arrow(length = unit(2, "mm")), colour = "grey45") +
  geom_segment(aes(xend = x, y = y - 0.3, yend = y - 0.7), data = road[road$y > 1, ], arrow = arrow(length = unit(2, "mm")), colour = "grey45") +
  geom_label(aes(label = text, fill = role), size = 3.6, label.padding = unit(2.5, "mm"), lineheight = 1.05) +
  annotate("label", x = 2, y = 4.25, label = "Kidney function (eGFR, ACR), 1,250 older adults", size = 4, fill = "grey92", label.padding = unit(2.5, "mm")) +
  scale_fill_manual(values = c(part = "#9ecae1", method = "white", response = "#fdd0a2"), guide = "none") +
  coord_cartesian(xlim = c(0.5, 3.5), ylim = c(0.75, 4.45)) + theme_void()

## ---- combo-tree ----
# Exploratory, declared before running: which COMBINATIONS of factors identify frail people?
# All variables of the largest model in Part 3; same settings and pruning as the screening tree
combo_vars <- c("GFR", "ACR", "age", "sex", "meds", "hypertension", "heart_disease", "stroke",
                "diabetes", "education", "income", "smoking", "BMI_calculated")
grow_combo <- function(d) {
  t  <- rpart(as.formula(paste("frail_f ~", paste(combo_vars, collapse = " + "))), data = d, method = "class",
              parms = list(prior = c(.5, .5)), control = rpart.control(minbucket = 30, cp = 0, xval = 10))
  ct <- t$cptable; best <- which.min(ct[, "xerror"])
  prune(t, cp = ct[which(ct[, "xerror"] <= ct[best, "xerror"] + ct[best, "xstd"])[1], "CP"])   # 1-SE rule
}
set.seed(2026)
combo_tree <- grow_combo(main)
combo_tree
combo_cv <- cached("combo_cv", { set.seed(2026)        # tested on people the tree has not seen
  cv_rule(\(tr, te) predict(grow_combo(tr), te, type = "class") == "Frail") })
combo_boot <- cached("combo_boot", { set.seed(2026)    # 300 resamples: which variables does the tree use?
  lapply(1:300, \(b) { f <- grow_combo(main[sample(nrow(main), replace = TRUE), ])$frame$var
                       list(first = as.character(f[1]), used = setdiff(unique(as.character(f)), "<leaf>")) }) })

## ---- combo-tree-plot ----
low_edu <- main$education == "1"                       # the only split left after pruning
data.frame(panel = "Tree after pruning (13 variables offered)", x = c(0, -0.85, 0.85), y = c(1, 0, 0),
           role = c("root", "risk", "other"), answer = c("", "yes", "no"),
           text = c("Primary school\nonly (5 years)?", sprintf("%d people\n%d frail (%.0f%%)", sum(low_edu), sum(main$frail[low_edu]), 100 * mean(main$frail[low_edu])),
                    sprintf("%d people\n%d frail (%.0f%%)", sum(!low_edu), sum(main$frail[!low_edu]), 100 * mean(main$frail[!low_edu])))) |> draw_tree()

## ---- combo-bar-plot ----
nice <- c(GFR = "eGFR", age = "Age", sex = "Sex", meds = "Medications", hypertension = "Hypertension", heart_disease = "Heart disease",
          stroke = "Stroke", diabetes = "Diabetes", education = "Education", income = "Income", smoking = "Smoking", BMI_calculated = "BMI", ACR = "ACR")
combo_use <- sapply(combo_vars, \(v) 100 * mean(sapply(combo_boot, \(b) v %in% b$used)))
data.frame(v = nice[combo_vars], use = combo_use) |> ggplot(aes(use, reorder(v, use))) + geom_col(width = 0.65, fill = "#2a6f97") +
  geom_text(aes(label = sprintf("%.0f%%", use)), hjust = -0.15, size = 4) + scale_x_continuous(limits = c(0, 110), breaks = seq(0, 100, 25)) +
  labs(x = "Trees that use it (%), 300 resamples", y = NULL) + theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())

## ---- resp-data ----
# Six yes/no responses, fixed before running. SPPB cut-offs come from EWGSOP2 (8) and AWGS 2019 (9)
rd <- as.data.frame(mv) |> mutate(
  `Fried 3+`           = fried >= 3, `SPPB 8 or lower` = sppb <= 8, `SPPB 9 or lower` = sppb <= 9,
  `MMSE below 23.8`    = mmse < 23.8,
  `Fried 3+ or SPPB 8` = fried >= 3 | sppb <= 8, `Fried 3+ and SPPB 8` = fried >= 3 & sppb <= 8)
resp6 <- c("Fried 3+", "SPPB 8 or lower", "SPPB 9 or lower", "MMSE below 23.8", "Fried 3+ or SPPB 8", "Fried 3+ and SPPB 8")
rd[resp6] <- lapply(rd[resp6], as.integer)
rd$group <- with(rd, factor(case_when(GFR >= 60 & ACR < 30 ~ "Both normal", GFR >= 60 ~ "Only ACR 30+",
                                      ACR < 30 ~ "Only eGFR < 60", TRUE ~ "Both abnormal"), levels(main$kdigo)))

## ---- resp-prob ----
# Conditional probability P(response | kidney group), exact 95% CI, and Fisher's exact test vs normal
prob_in <- function(y, g) c(x = sum(y[g]), n = sum(g), p = mean(y[g]), binom.test(sum(y[g]), sum(g))$conf.int)
versus  <- function(y, g, ref, label) {
  a <- prob_in(y, g); b <- prob_in(y, ref)
  d <- prop.test(c(a[["x"]], b[["x"]]), c(a[["n"]], b[["n"]]), correct = FALSE)$conf.int     # 95% CI of the difference
  data.frame(group = label, x = a[["x"]], n = a[["n"]], prob = a[["p"]], low = a[[4]], high = a[[5]], ref = b[["p"]],
             diff = a[["p"]] - b[["p"]], d_low = d[1], d_high = d[2],
             p = fisher.test(matrix(c(a[["x"]], a[["n"]] - a[["x"]], b[["x"]], b[["n"]] - b[["x"]]), 2))$p.value)
}
resp_prob <- bind_rows(lapply(resp6, \(r) { y <- rd[[r]]; bind_rows(
  versus(y, rd$GFR < 45, rd$GFR >= 60, "eGFR < 45"), versus(y, rd$GFR >= 45 & rd$GFR < 60, rd$GFR >= 60, "eGFR 45-59"),
  versus(y, rd$ACR >= 30, rd$ACR < 30, "ACR 30+"),
  versus(y, rd$group == "Both abnormal", rd$group == "Both normal", "Both abnormal")) |> mutate(response = r) }))

## ---- resp-tree ----
tree_for <- function(y, vars, d) {                       # same settings and pruning as before
  d$y <- factor(d[[y]], 0:1)
  t  <- rpart(reformulate(vars, "y"), data = d, method = "class", parms = list(prior = c(.5, .5)),
              control = rpart.control(minbucket = 30, cp = 0, xval = 10))
  ct <- t$cptable; best <- which.min(ct[, "xerror"])
  prune(t, cp = ct[which(ct[, "xerror"] <= ct[best, "xerror"] + ct[best, "xstd"])[1], "CP"])
}
kid <- c("GFR", "ACR")
resp_tree <- sapply(resp6, \(r) { set.seed(2026); a <- tree_for(r, kid, rd); set.seed(2026); b <- tree_for(r, combo_vars, rd)
  list(kidney = a, all = b) }, simplify = FALSE)
youden <- function(x, y, below) {                        # cut-off with the largest sensitivity + specificity - 1
  cs <- sort(unique(x)); n1 <- sum(y); n0 <- sum(!y)
  f1 <- cumsum(tabulate(match(x[y == 1], cs), length(cs))) / n1; f0 <- cumsum(tabulate(match(x[y == 0], cs), length(cs))) / n0
  i <- which.max(if (below) f1 - f0 else f0 - f1); cs[i]
}
resp_youden <- bind_rows(lapply(resp6, \(r) bind_rows(lapply(kid, \(v) { set.seed(2026)
  b <- replicate(1000, { i <- sample(nrow(rd), replace = TRUE); youden(rd[[v]][i], rd[[r]][i], v == "GFR") })
  data.frame(response = r, marker = v, cut = youden(rd[[v]], rd[[r]], v == "GFR"), low = q95(b)[[1]], high = q95(b)[[2]]) }))))

## ---- resp-auc ----
auc_sets <- c("Age + sex" = "ns(age, 3) + sex", "+ eGFR + ACR" = "ns(age, 3) + sex + GFR + log2_ACR",
              "All variables" = paste(m3, "+ GFR + log2_ACR"))
cv_auc <- function(y, d, sets = auc_sets) {              # 10 x 10 cross-validation; CI from 500 resamples of people
  set.seed(2026); yy <- d[[y]]; n <- nrow(d)
  fo <- sapply(1:10, \(r) { f <- integer(n); for (g in 0:1) f[yy == g] <- sample(rep_len(1:10, sum(yy == g))); f })
  pr <- lapply(sets, \(s) sapply(1:10, \(r) { p <- numeric(n); for (k in 1:10) { te <- fo[, r] == k
    p[te] <- predict(suppressWarnings(glm(as.formula(paste0("`", y, "` ~ ", s)), binomial, d[!te, ])), d[te, ]) }; p }))
  one <- \(p, w) mean(sapply(1:10, \(r) sapply(1:10, \(k) { i <- w[fo[w, r] == k]; z <- yy[i]
    if (length(unique(z)) < 2) NA else auc_one(p[i, r], z) })), na.rm = TRUE)
  b <- t(replicate(500, { w <- sample(n, replace = TRUE); sapply(pr, one, w = w) })); a <- sapply(pr, one, w = 1:n)
  g <- b[, 2] - b[, 1]
  data.frame(response = y, model = names(sets), auc = a, low = apply(b, 2, quantile, .025), high = apply(b, 2, quantile, .975),
             gain = a[2] - a[1], g_low = q95(g)[[1]], g_high = q95(g)[[2]], n = n, events = sum(yy), row.names = NULL)
}
resp_auc <- cached("resp_auc", bind_rows(lapply(resp6, cv_auc, d = rd)))

## ---- age-strata ----
rd$age_g <- factor(ifelse(rd$age >= 75, "75 or older", "65 to 74"))
strata <- expand.grid(age = levels(rd$age_g), response = resp6[c(1, 2)], stringsAsFactors = FALSE)
small <- c("Age + sex" = "age + sex", "+ eGFR + ACR" = "age + sex + GFR + log2_ACR")       # few events: small models only
age_auc <- cached("age_auc", bind_rows(Map(\(a, r) cv_auc(r, rd[rd$age_g == a, ], small) |> mutate(age = a), strata$age, strata$response)))
age_tree <- Map(\(a, r) { set.seed(2026); tree_for(r, kid, rd[rd$age_g == a, ]) }, strata$age, strata$response)
age_prob <- bind_rows(Map(\(a, r) { d <- rd[rd$age_g == a, ]; bind_rows(versus(d[[r]], d$GFR < 45, d$GFR >= 60, "eGFR < 45"),
  versus(d[[r]], d$GFR >= 45 & d$GFR < 60, d$GFR >= 60, "eGFR 45-59")) |> mutate(age = a, response = r) }, strata$age, strata$response))

## ---- mi ----
# Multiple imputation: 20 completed data sets, response included in the imputation model
mi_fit <- cached("mi_fit", {
  imp_data <- clean |> transmute(frail = factor(frail), sppb = SPPB_total_score, GFR, log2_ACR, age, sex, education, income,
    across(c(smoking, diabetes, hypertension, heart_disease, stroke), factor), BMI_calculated, meds, mmse = MMSE_total,
    log_pase = log(PASE + 1), dys = factor(yes_no(dyslipidemia)), psy = factor(yes_no(psychiatric_disorders))) |> as.data.frame()
  imp <- mice::mice(imp_data, m = 20, maxit = 10, seed = 2026, printFlag = FALSE)
  pool1 <- \(y, v) { f <- lapply(1:20, \(i) { d <- mice::complete(imp, i); d$low8 <- as.integer(d$sppb <= 8)
      d$egfr_g <- cut(d$GFR, c(-Inf, 45, 60, Inf), right = FALSE, labels = c("<45", "45-59", ">=60")) |> factor(c(">=60", "45-59", "<45"))
      d$acr_g <- factor(d$log2_ACR >= log2(30), c(FALSE, TRUE), c("<30", ">=30"))
      glm(as.formula(paste(y, "~ egfr_g + acr_g +", covs[v])), binomial, d) })
    s <- summary(mice::pool(f), conf.int = TRUE); s[as.character(s$term) %in% c(egfr_terms, "acr_g>=30"), ] |>
      transmute(term = as.character(term), OR = exp(estimate), low = exp(`2.5 %`), high = exp(`97.5 %`), p = p.value, response = y, model = v, data = "Imputed") }
  bind_rows(lapply(c("frail", "low8"), \(y) bind_rows(lapply(names(covs), \(v) pool1(y, v)))))
})
cc_fit <- bind_rows(lapply(c("frail", "low8"), \(y) bind_rows(lapply(names(covs), \(v) {
  d <- rd; d$low8 <- d[["SPPB 8 or lower"]]
  get_or(glm(as.formula(paste(y, "~ egfr_g + acr_g +", covs[v])), binomial, d), c(egfr_terms, "acr_g>=30")) |>
    mutate(response = y, model = v, data = "Complete cases") }))))

## ---- age-inter ----
# Does the eGFR slope differ between the two age groups? One test per response, adjusted for age and sex
age_int <- sapply(resp6[1:2], \(r) { rd$y_i <- rd[[r]]
  anova(glm(y_i ~ ns(age, 3) + sex + GFR + age_g, binomial, rd), glm(y_i ~ ns(age, 3) + sex + GFR * age_g, binomial, rd), test = "LRT")[["Pr(>Chi)"]][2] })

## ---- resp-roc ----
# ROC curves from predictions for people the model has not seen (mean of 10 repeats of 10-fold cross-validation)
resp_roc <- cached("resp_roc", bind_rows(lapply(resp6[c(1, 2, 6)], \(y) { set.seed(2026); yy <- rd[[y]]; n <- nrow(rd)
  fo <- sapply(1:10, \(r) { f <- integer(n); for (g in 0:1) f[yy == g] <- sample(rep_len(1:10, sum(yy == g))); f })
  bind_rows(lapply(names(auc_sets), \(m) { p <- rowMeans(sapply(1:10, \(r) { p <- numeric(n); for (k in 1:10) { te <- fo[, r] == k
      p[te] <- predict(glm(as.formula(paste0("`", y, "` ~ ", auc_sets[[m]])), binomial, rd[!te, ]), rd[te, ], type = "response") }; p }))
    cuts <- c(Inf, sort(unique(p), decreasing = TRUE))
    data.frame(response = y, model = m, sens = sapply(cuts, \(k) mean(p[yy == 1] >= k)), fpr = sapply(cuts, \(k) mean(p[yy == 0] >= k))) })) })))

## ---- resp-roc-plot ----
resp_roc |> mutate(response = factor(lab6[response], lab6), model = factor(model, names(auc_sets))) |>
  ggplot(aes(fpr, sens, colour = model, linetype = model)) + geom_abline(linetype = "dotted", colour = "grey40") + geom_step(linewidth = 0.9) +
  geom_text(aes(0.98, c(0.22, 0.13, 0.04)[as.integer(model)], label = sprintf("AUC %.2f", auc)), hjust = 1, size = 4.2, show.legend = FALSE,
            data = resp_auc |> filter(response %in% resp6[c(1, 2, 6)]) |> mutate(response = factor(lab6[response], lab6), model = factor(model, names(auc_sets)))) +
  facet_wrap(~ response) + scale_colour_manual(values = c("grey45", "#2a6f97", "#d95f02")) + scale_linetype_manual(values = c("22", "solid", "solid")) +
  coord_equal() + scale_x_continuous(breaks = c(0, .5, 1)) + scale_y_continuous(breaks = c(0, .5, 1)) +
  labs(x = "1 - specificity", y = "Sensitivity", colour = NULL, linetype = NULL) + theme(legend.position = "bottom", panel.grid.minor = element_blank(), panel.spacing = unit(6, "mm"))

## ---- sppb-scatter ----
# Every point is one person. Lines = KDIGO cut-offs. Labels = P(SPPB 8 or lower) in each quarter
quad <- rd |> group_by(group) |> summarise(x = sum(`SPPB 8 or lower`), n = n()) |>
  mutate(gx = c(106, 106, 22, 22), gy = c(0.16, 900, 0.16, 900), lab = sprintf("%d of %d = %.0f%%", x, n, 100 * x / n))
set.seed(2026)
rd |> arrange(`SPPB 8 or lower`) |> ggplot(aes(GFR, ACR)) +
  geom_point(aes(colour = factor(`SPPB 8 or lower`, 0:1, c("SPPB 9 to 12", "SPPB 8 or lower"))), size = 1.5, alpha = 0.7) +
  geom_vline(xintercept = 60, linetype = "dashed") + geom_hline(yintercept = 30, linetype = "dashed") +
  geom_label(aes(gx, gy, label = lab), data = quad, size = 4.3, fontface = "bold", fill = "white") +
  scale_y_log10(breaks = c(1, 10, 30, 100, 1000)) + scale_colour_manual(values = c("grey70", "#d95f02")) +
  labs(x = "eGFR", y = "ACR (mg/g, log scale)", colour = NULL) + theme(legend.position = "bottom", panel.grid.minor = element_blank())

## ---- resp-prob-plot ----
lab6 <- c("Fried 3+" = "Frail (Fried 3+)", "SPPB 8 or lower" = "SPPB 8 or lower", "SPPB 9 or lower" = "SPPB 9 or lower",
          "MMSE below 23.8" = "MMSE below 23.8", "Fried 3+ or SPPB 8" = "Frail OR SPPB 8 or lower", "Fried 3+ and SPPB 8" = "Frail AND SPPB 8 or lower")
grp_prob <- bind_rows(lapply(resp6, \(r) bind_rows(lapply(levels(main$egfr_g), \(g) {
  k <- cut(rd$GFR, c(-Inf, 45, 60, Inf), right = FALSE, labels = c("<45", "45-59", ">=60")) == g
  v <- prob_in(rd[[r]], k); data.frame(response = lab6[[r]], g = g, p = v[["p"]], low = v[[4]], high = v[[5]]) }))))
grp_prob |> mutate(g = factor(g, c(">=60", "45-59", "<45"), c("eGFR 60+", "eGFR 45-59", "eGFR < 45")), response = factor(response, lab6)) |>
  ggplot(aes(100 * p, g, colour = g)) + geom_linerange(aes(xmin = 100 * low, xmax = 100 * high), linewidth = 1) + geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * p)), vjust = -0.8, size = 3.6, show.legend = FALSE) +
  facet_wrap(~ response) + scale_colour_manual(values = c("grey50", "#2a6f97", "#d95f02"), guide = "none") +
  labs(x = "Estimated probability given the eGFR group (%), exact 95% CI", y = NULL) + theme(panel.grid.minor = element_blank())

## ---- resp-cut-plot ----
tree_cut <- bind_rows(lapply(resp6, \(r) { f <- resp_tree[[r]]$kidney
  if (nrow(f$frame) > 1) data.frame(response = r, marker = as.character(f$frame$var[1]), cut = f$splits[1, "index"]) }))
kd <- data.frame(marker = factor(c("GFR", "GFR", "ACR"), kid, c("eGFR", "ACR (mg/g)")), k = c(45, 60, 30))
fm <- \(d) mutate(d, marker = factor(marker, kid, c("eGFR", "ACR (mg/g)")), response = factor(lab6[response], rev(lab6)))
ggplot(fm(resp_youden), aes(cut, response)) +
  geom_vline(aes(xintercept = k), data = kd, colour = "#d95f02", linetype = "dashed", linewidth = 0.9) +
  geom_linerange(aes(xmin = low, xmax = high), linewidth = 1, colour = "#2a6f97") + geom_point(aes(shape = "Youden (95% interval)"), size = 3, colour = "#2a6f97") +
  geom_point(aes(shape = "Classification tree"), data = fm(tree_cut), size = 3.2, colour = "black") +
  facet_wrap(~ marker, scales = "free_x") + scale_shape_manual(values = c("Youden (95% interval)" = 16, "Classification tree" = 17)) +
  labs(x = "Cut-off; orange = KDIGO", y = NULL, shape = NULL) + theme(legend.position = "bottom", panel.grid.minor = element_blank())

## ---- resp-auc-plot ----
resp_auc |> mutate(response = factor(lab6[response], rev(lab6)), model = factor(model, names(auc_sets))) |>
  ggplot(aes(auc, response, colour = model)) + geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey40") +
  geom_linerange(aes(xmin = low, xmax = high), position = position_dodge(width = -0.65), linewidth = 0.9) +
  geom_point(size = 2.8, position = position_dodge(width = -0.65)) +
  scale_colour_manual(values = c("grey55", "#2a6f97", "#d95f02")) + scale_x_continuous(limits = c(0.42, 0.9), breaks = seq(0.5, 0.9, 0.1)) +
  labs(x = "Cross-validated AUC (95% CI); 0.5 = coin flip", y = NULL, colour = NULL) + theme(legend.position = "bottom", panel.grid.minor = element_blank())

## ---- resp-tree-plot ----
tf <- rd; a1 <- tf$age < 77.5; a2 <- a1 & tf$BMI_calculated < 31.4; a3 <- a1 & !a2; y6 <- tf[["Fried 3+ and SPPB 8"]]
lf <- \(g) sprintf("%d people\n%d with both (%.0f%%)", sum(g), sum(y6[g]), 100 * mean(y6[g]))
bx <- data.frame(x = c(1.6, 3.4, 0.4, 2.4, 4.6), y = c(2, 1, 1, 0, 0), role = c("q", "q", "risk", "risk", "other"),
                 text = c("Age 78 or older?", "BMI above 31?", lf(!a1), lf(a3), lf(a2)))
ar <- data.frame(x = c(1.6, 1.6, 3.4, 3.4), y = c(2, 2, 1, 1), xend = c(0.4, 3.4, 2.4, 4.6), yend = c(1, 1, 0, 0), w = c("yes", "no", "yes", "no"))
ggplot() + geom_segment(aes(x, y, xend = xend, yend = yend), data = ar, colour = "grey50", linewidth = 0.8) +
  geom_label(aes((x + xend) / 2, (y + yend) / 2, label = w), data = ar, label.size = 0, size = 3.8) +
  geom_label(aes(x, y, label = text, fill = role), data = bx, size = 4.2, label.padding = unit(2.5, "mm")) +
  scale_fill_manual(values = c(q = "grey92", risk = "#fdae6b", other = "#c6dbef"), guide = "none") +
  coord_cartesian(xlim = c(-0.4, 5.4), ylim = c(-0.25, 2.2)) + theme_void()

## ---- age-plot ----
age_grp <- bind_rows(Map(\(a, r) bind_rows(lapply(c(">=60", "45-59", "<45"), \(g) {
  k <- rd$age_g == a & cut(rd$GFR, c(-Inf, 45, 60, Inf), right = FALSE, labels = c("<45", "45-59", ">=60")) == g
  v <- prob_in(rd[[r]], k); data.frame(age = paste(a, "years"), response = lab6[[r]], g = g, x = v[["x"]], n = v[["n"]], p = v[["p"]], low = v[[4]], high = v[[5]]) })),
  strata$age, strata$response))
age_grp |> mutate(g = factor(g, c(">=60", "45-59", "<45"), c("eGFR 60+", "eGFR 45-59", "eGFR < 45"))) |>
  ggplot(aes(100 * p, g, colour = g)) + geom_linerange(aes(xmin = 100 * low, xmax = 100 * high), linewidth = 1) + geom_point(size = 3) +
  geom_text(aes(label = sprintf("%d/%d = %.0f%%", x, n, 100 * p)), vjust = -0.8, size = 3.7) + facet_grid(response ~ age) + scale_x_continuous(limits = c(-4, 84), breaks = seq(0, 80, 20)) +
  scale_colour_manual(values = c("grey50", "#2a6f97", "#d95f02"), guide = "none") +
  labs(x = "Estimated probability (%), exact 95% CI", y = NULL) + theme(panel.grid.minor = element_blank())

## ---- mi-plot ----
bind_rows(mi_fit, cc_fit) |> filter(term == "egfr_g<45") |>
  mutate(response = factor(response, c("frail", "low8"), c("Frail (Fried 3+)", "SPPB 8 or lower")), model = factor(model, rev(names(covs)))) |>
  ggplot(aes(OR, model, colour = data)) + geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_linerange(aes(xmin = low, xmax = high), position = position_dodge(width = -0.5), linewidth = 1) +
  geom_point(size = 3, position = position_dodge(width = -0.5)) + facet_wrap(~ response) + scale_x_log10(breaks = c(0.5, 1, 2, 4)) +
  scale_colour_manual(values = c("Complete cases" = "grey55", "Imputed" = "#d95f02"), labels = c("Complete cases (n = 1,089)", "Imputed, 20 data sets (n = 1,250)")) +
  labs(x = "Odds ratio, eGFR below 45 vs 60 or more (95% CI)", y = NULL, colour = NULL) + theme(legend.position = "bottom", panel.grid.minor = element_blank())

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
