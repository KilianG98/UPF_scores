#script to calc PAFS
#Work in progress
#first get overview of scores in age groups
################################################################################

rm(list=ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(survival)
library(haven)
library(stringr)
library(forestplot)
library(rms)

source("scripts/X_analysis_functions.R")

df <- readRDS("data/working_file_w_SG3.rds")

################################################################################
#define vars--------------------------------------------------------------------
################################################################################

covars <- c("energy_intake_overall", "alc_stat_0_0_touch",  "smoke_stat_0_0", "pa_total_mets", "education_cat2","score_diet", 
												"ever_hrt_0_0", "menopause_status_0_0" )
stratify <- c("assess_cen",  "age_cat_5yr", "sex")

#sweets
upf_sg_5_q <- c("UPF_s1_rs_q", "UPF_s2_rs_q", "UPF_s3_rs_q", "UPF_s4_rs_q", "UPF_s5_rs_q")

#set quartiles or binary classification
upf_q_or_bin <- upf_sg_5_q
#set max level accordingly
max_l <- ifelse(all(upf_q_or_bin == upf_sg_5_q), 3, 1)
min_l =0
#helper_vars indicating grouping
sweet_or_pba <- ifelse(startsWith(upf_q_or_bin[1], "UPF_s1"), "sweet", "pba")
q_or_bin<- ifelse(all(upf_q_or_bin == upf_sg_5_q), "q", "bin")

#calc unweighted score
df$UPF_sg_sum <- rowSums(
	data.frame(lapply(df[, upf_q_or_bin], function(x) {
		# 17.02 Convert factor → character → numeric, recoding "nC" as 0
		x <- as.character(x)
		x[x == "nC"] <- "0"
		as.numeric(x)
	}))
)
df$UPF_sg_sum_sd <- df$UPF_sg_sum / sd(df$UPF_sg_sum)

#define outcomes
outcome_s <- c("obesity_cancer", "allcvd_inc", "t2dm_inc" , "total_mortality" )
outcome_t <- c( "age_exit_first_cancer", "age_exit_first_CVD", "age_exit_first_T2DM", "age_exit_first_mortality")
outcome_labels <- c("ORC", "CVD","T2DM", "Death")
interactions <- list()

#19.02 gate adjustment
gate_adjust <- paste0(upf_q_or_bin, "nC")
covars_gate <- c(covars, gate_adjust)


################################################################################
#getz overview of score by age
################################################################################
age_var <- "age_cat_5yr"
#file written by 6_cv.R
run_tag <- "sweet_q_gateT_min0_k5_r5_s2026"
avg_weights <- read.csv(file.path("results", "cv", paste0(run_tag, "_weights.csv")))

### calculate scores ###

#unweighted score, non-consumers count as 0
df$UPF_sg_sum <- rowSums(
	data.frame(lapply(df[, upf_q_or_bin], function(x) {
		x <- as.character(x)
		x[x == "nC"] <- "0"
		as.numeric(x)
	}))
)
df$UPF_sg_sum_sd <- df$UPF_sg_sum / sd(df$UPF_sg_sum)

#level indicators (e.g. UPF_s1_rs_q2, UPF_s1_rs_qnC), the weights refer to these columns
df <- get_lvl_ids(vars = upf_q_or_bin, max_l = max_l, min_l = min_l, df = df)$df
stopifnot(all(avg_weights$Exposure %in% names(df)))

#weighted score = sum of mean weight * level indicator, then scaled by SD
for (oc in outcome_labels) {
	w <- avg_weights[avg_weights$Outcome == oc, ]
	score <- rep(0, nrow(df))
	for (r in seq_len(nrow(w))) {
		score <- score + as.numeric(df[[w$Exposure[r]]]) * w$mean_weight[r]
	}
	df[[paste0(oc, "_UPF_sg_weighted_sd")]] <- score / sd(score)
}

score_vars <- c("UPF_sg_sum_sd", paste0(outcome_labels, "_UPF_sg_weighted_sd"))

### overview by age group ###


df_long <- df %>%
	select(all_of(c(age_var, score_vars))) %>%
	pivot_longer(-all_of(age_var), names_to = "score", values_to = "value") %>%
	mutate(score = factor(score, levels = score_vars))

#summary table: n, mean (SD), median (IQR) per score and age group
score_by_age <- df_long %>%
	group_by(score, .data[[age_var]]) %>%
	summarise(
		n      = n(),
		mean   = mean(value, na.rm = TRUE),
		sd     = sd(value, na.rm = TRUE),
		median = median(value, na.rm = TRUE),
		q25    = quantile(value, 0.25, na.rm = TRUE),
		q75    = quantile(value, 0.75, na.rm = TRUE),
		.groups = "drop"
	)

print(score_by_age, n = Inf)

#wide table for the paper: mean (SD), one column per score
score_by_age_wide <- score_by_age %>%
	mutate(value = sprintf("%.2f (%.2f)", mean, sd)) %>%
	select(all_of(age_var), score, value) %>%
	pivot_wider(names_from = score, values_from = value)

print(score_by_age_wide)

#boxplots per age group
p_age <- ggplot(df_long, aes(x = factor(.data[[age_var]]), y = value)) +
	geom_boxplot(outlier.size = 0.3) +
	facet_wrap(~ score, nrow = 1) +
	labs(x = "Age group", y = "Score (SD units)") +
	theme_bw()

print(p_age)

### save ###

out_dir <- file.path("results", "age")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

write.csv(score_by_age,      file.path(out_dir, paste0(run_tag, "_scores_by_age.csv")),      row.names = FALSE)
write.csv(score_by_age_wide, file.path(out_dir, paste0(run_tag, "_scores_by_age_wide.csv")), row.names = FALSE)
ggsave(file.path(out_dir, paste0(run_tag, "_scores_by_age.png")), p_age, width = 14, height = 4)

################################################################################
#PAFS
################################################################################

#get random sample. with resampling
#for each outcome
#get weightes and unweigted scores
#use cross validated hazard ratios?
#get weighted nd unweighted scores in the counterfactul scnario
#estimate baseline Hazard
#use that to repdict cases in the counterfactual scnario
#check difference bettween actual and counterfactual
#repeat a bunch fo times

seed <- 2026

#make vars
tmp_res <- get_lvl_ids(vars=upf_q_or_bin,max_l= max_l,min_l =min_l, df=df)
df <- tmp_res$df
lvl_vars <- tmp_res$new_vars

#sample with replacement
idx <- sample.int(nrow(df), size = nrow(df), replace = TRUE)
df_temp <- df[idx, ]

#fit models with binary or quartiles of subgroups
cox_models1 <- fit_cox_models(outcome_t, outcome_s, upf_q_or_bin, covars, stratify, df_temp, outcome_labels, interactions)

# Extract hazard ratios and beta values from the results
hr_results <- extract_hr_results(cox_models = cox_models1)

#filter for beta values of subgroups and interactions
upf_pattern <- paste(upf_q_or_bin, collapse = "|")
filtered_hr_results<- lapply(hr_results, function(df) {
	df[grepl(upf_pattern, rownames(df)), ]
})

#19.02 filter gate variables, not needed for score calc
# filtered_hr_results1 <- lapply(filtered_hr_results, function(df) {
#   df[!grepl("nC", rownames(df)), ]
# })

#calculate the weighted sum of subgroups
#based on beta values from the earlier cox models
df_temp <- calculate_weighted_score(df_temp,outcome_labels, filtered_hr_results )

weighted_scores_sd <- paste0(outcome_labels, "_UPF_sg_weighted_sd")
weighted_scores <- paste0(outcome_labels, "_UPF_sg_weighted")

#scale by SD
for (j in seq_along(outcome_labels)){
	df_temp[[weighted_scores_sd[j]]] <- df_temp[[weighted_scores[j]]] / sd(df_temp[[weighted_scores[j]]])
}

#fit weighted vs unweighted models
cox_models_specific_scaled <- fit_models(outcome_t, outcome_s, scores=weighted_scores_sd , covars, stratify, df_temp, outcome_labels)
cox_models_nonspecific_scaled <- fit_models(outcome_t, outcome_s, scores=c("UPF_sg_sum_sd", "UPF_sg_sum_sd", "UPF_sg_sum_sd", "UPF_sg_sum_sd") , covars_gate, stratify, df_temp, outcome_labels)

df_counter <- df_temp

## ---- counterfactual: every consumer set to level cf_level -----------------
cf_level <- "0"   # see note 1 below: is "1" or the reference "0" what you want?

df_counter <- df_temp

for (exp in upf_q_or_bin) {
	is_consumer <- as.character(df_counter[[exp]]) != "nC"   # was "nc", which matched no one
	df_counter[[exp]][is_consumer] <- cf_level
}

# rebuild level indicator columns (UPF_s1_rs_q0, ..., UPF_s1_rs_qnC)
tmp_res    <- get_lvl_ids(vars = upf_q_or_bin, max_l = max_l, min_l = min_l, df = df_counter)
df_counter <- tmp_res$df

# weighted score (also rebuilds the interaction columns)
df_counter <- calculate_weighted_score(df_counter, outcome_labels, filtered_hr_results)

# unweighted score
df_counter$UPF_sg_sum <- rowSums(
	data.frame(lapply(df_counter[, upf_q_or_bin], function(x) {
		x <- as.character(x)
		x[x == "nC"] <- "0"
		as.numeric(x)
	}))
)

## ---- scale with the OBSERVED SD (the SD the model coefficients are per) ----
for (j in seq_along(outcome_labels)) {
	df_counter[[weighted_scores_sd[j]]] <-
		df_counter[[weighted_scores[j]]] / sd(df_temp[[weighted_scores[j]]], na.rm = TRUE)
}
df_counter$UPF_sg_sum_sd <- df_counter$UPF_sg_sum / sd(df_temp$UPF_sg_sum, na.rm = TRUE)

# check: this must NOT be TRUE
all.equal(df_counter[[weighted_scores_sd[1]]], df_temp[[weighted_scores_sd[1]]])

## ---- predictions: observed vs counterfactual, for every outcome -----------
zero_na_coef <- function(m) {
	m$coefficients[is.na(m$coefficients)] <- 0
	m
}

surv_pred <- function(model, newdata) {
	exp(-predict(zero_na_coef(model), newdata = newdata, type = "expected"))
}

res <- do.call(rbind, lapply(outcome_labels, function(o) {
	m_spec <- cox_models_specific_scaled[[o]]      # weighted score model
	m_omni <- cox_models_nonspecific_scaled[[o]]   # unweighted sum model
	
	risk <- function(m, d) mean(1 - surv_pred(m, d), na.rm = TRUE)
	
	r_obs_spec <- risk(m_spec, df_temp);  r_cf_spec <- risk(m_spec, df_counter)
	r_obs_omni <- risk(m_omni, df_temp);  r_cf_omni <- risk(m_omni, df_counter)
	
	data.frame(
		outcome       = o,
		risk_obs_spec = r_obs_spec, risk_cf_spec = r_cf_spec,
		PAF_spec      = (r_obs_spec - r_cf_spec) / r_obs_spec,
		risk_obs_omni = r_obs_omni, risk_cf_omni = r_cf_omni,
		PAF_omni      = (r_obs_omni - r_cf_omni) / r_obs_omni
	)
}))
res

