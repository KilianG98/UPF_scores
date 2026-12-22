################################################################################
#Cross validation of the weighted score
#Data is split into training and test set
#Weights derived in training set, score calculated in test set (out of fold -OOF)
#OOF scores are pooled, scaled by SD and tested in the whole dataset
################################################################################

rm(list=ls())

library(survival)
library(dplyr)
library(haven)
library(stringr)
library(forestplot)
library(rms)

source("scripts/revision/X_analysis_functions.R")

df<- readRDS("data/revision/data5_SG.rds")

################################################################################
#define vars--------------------------------------------------------------------
################################################################################

#modelling variables
covars <- c("energy_intake_overall", "alc_stat_0_0_touch",  "smoke_stat_0_0", "pa_total_mets", "education_cat2","score_diet", 
												"ever_hrt_0_0", "menopause_status_0_0" )
stratify <- c("assess_cen",  "age_cat_5yr", "sex")

#sweets
upf_sg_5_q <- c("UPF_s1_rs_q", "UPF_s2_rs_q", "UPF_s3_rs_q", "UPF_s4_rs_q", "UPF_s5_rs_q")

#set T to perform gate adjustment in the weighted score
#F to keep non-consumers inside the weighted score
nc_gate <- T

#set quartiles or binary classification
upf_q_or_bin <- upf_sg_5_q

#set max level accordingly
max_l <- ifelse(all(upf_q_or_bin == upf_sg_5_q), 3, 1)
#set min_level, can be 0 or -1
#look what is set in subgroups_main script
min_l =0

#helper_vars indicating grouping
sweet_or_pba <- ifelse(startsWith(upf_q_or_bin[1], "UPF_s1"), "sweet", "pba")
q_or_bin<- ifelse(all(upf_q_or_bin == upf_sg_5_q), "q", "bin")

#calc unweighted score
df$UPF_sg_sum <- rowSums(
	data.frame(lapply(df[, upf_q_or_bin], function(x) {
		# 17.02 Convert factor → character → numeric, recoding "nC" as 0
		#if nonconsumers are coded as -1, they are just converted to numeric
		x <- as.character(x)
		x[x == "nC"] <- "0"
		as.numeric(x)
	}))
)
#scale unweihgted score by SD
df$UPF_sg_sum_sd <- df$UPF_sg_sum / sd(df$UPF_sg_sum)

#define outcomes
outcome_s <- c("obesity_cancer", "allcvd_inc", "t2dm_inc" , "total_mortality" )
outcome_t <- c( "age_exit_first_cancer", "age_exit_first_CVD", "age_exit_first_T2DM", "age_exit_first_mortality")
outcome_labels <- c("ORC", "CVD","T2DM", "Death")
interactions <- list()

#19.02 gate adjustment for unweighted score
gate_adjust <- paste0(upf_q_or_bin, "nC")
covars_gate <- c(covars, gate_adjust)

#adjustent based on settings
#gate or no gate
if(nc_gate){
	covars_final <- covars_gate
}else{
	covars_final <- covars
}

#helper variables
upf_pattern     <- paste(upf_q_or_bin, collapse = "|")
weighted_scores_sd <- paste0(outcome_labels, "_UPF_sg_weighted_sd")
weighted_scores <- paste0(outcome_labels, "_UPF_sg_weighted")



################################################################################
#CV-----------------------------------------------------------------------------
################################################################################

### SETUP ###

#introduce lvl_ids to df. lvl_ids indicate if var == lvl
#one lvl id for each lvl of each var will be created.
#This will be used later for calculation of the score.
tmp_res <- get_lvl_ids(vars=upf_q_or_bin,max_l= max_l,min_l =min_l, df=df)
df <- tmp_res$df
lvl_vars <- tmp_res$new_vars

#function to apply random folds to the dataframe
make_folds <- function(df, k){
	df$folds <- sample(rep_len(1:k, nrow(df)))
	return(df)
}

#CV settings
k <-5          #number of folds
n_repeats <- 5   #number of repetitions of the k-fold split
seed <- 2026     #for reproducible fold assignment

#list to store results
cv_hr    <- vector("list", n_repeats)
cv_weights    <- vector("list", n_repeats)

#set seed
set.seed(seed)

### RUN CV ###

for (i in seq(n_repeats)){
	
	cat("starting repeat ", i, " of ", n_repeats, "\n" )
	#assign folds to the dataframe
	df1 <- make_folds(df, k)
	#make empty column for weighted scores
	df1[weighted_scores] <- NA_real_
	#list to store the the weights of each iteration
	cv_w <- vector("list", k)
	
	#loop over all folds
	for (f in seq(k)) {
		
		cat("fold ", f, " of ", k, "\n")
		
		#split into train and test set
		train_idx <- which(df1$folds != f)
		test_idx  <- which(df1$folds == f)
		df_train  <- df1[train_idx, ]
		df_test   <- df1[test_idx, ]
		
		#fit weight models on training folds
		cox_models1 <- fit_cox_models(outcome_t, outcome_s, upf_q_or_bin, covars, stratify, df_train, outcome_labels, interactions)
		
		#extract beta values/weights
		hr_results  <- extract_hr_results(cox_models = cox_models1)
		filtered_hr_results <- lapply(hr_results, function(x) {
			x[grepl(upf_pattern, rownames(x)), ]
		})
		
		#remove non-consumers from the weighted score
		#depending nc_gate boolean
		if (nc_gate){
			filtered_hr_results <- lapply(filtered_hr_results, function(r) {
				r[!grepl("_qnC$", rownames(r)), , drop = FALSE]
			})
		}
		
		#apply training weights to the test set
		df_test <- calculate_weighted_score(df_test, outcome_labels, filtered_hr_results)
		#save the weighted score in df1
		for (col in weighted_scores) {
			df1[[col]][test_idx] <- df_test[[col]]
		}
		
		#get dataframe with weights
		weights <- calc_weights(filtered_hr_results, df_test, outcome_labels)
		#tag with repeat and fold, then store
		weights$repeat_id <- i
		weights$fold      <- f
		cv_w[[f]] <- weights
	}
	
	#combine the k folds of this repeat into one dataframe, store in list
	cv_weights[[i]] <- do.call(rbind, cv_w)
	
	#scale the weighted OOF scores by their total sd, so that it has SD of 1
	for (j in seq_along(outcome_labels)){
		df1[[weighted_scores_sd[j]]] <- df1[[weighted_scores[j]]] / sd(df1[[weighted_scores[j]]])
	}
	
	#run the model on the whole dataset
	#each participant has a score that was calculated out of fold, and is scaled by SD
	#save the results in a list
	cv_hr[[i]]    <- fit_models(outcome_t, outcome_s, scores = weighted_scores_sd, covars_final, stratify, df1, outcome_labels)
}

#sanitiy check, shoulb be all 0
colSums(is.na(df1[weighted_scores_sd]))


################################################################################
#RESULTS------------------------------------------------------------------------
################################################################################

### SUMMARISE CV RESULTS ###

#loops over list of results, returns dataframe with mean HR,SE,CI-index.. per outcome
summarise_cv <- function(cv_list, outcome_labels, suffix){
	#for each outcome, summaris the reults over all iterations
	res <- lapply(outcome_labels, function(oc){
		
		#term = weighted score
		#is created form outcome and suffix
		term <- paste0(oc, suffix)
		#cox models are summarized, values extracted
		est <- sapply(cv_list, function(r) summary(r[[oc]])$coefficients[term, "coef"])
		se  <- sapply(cv_list, function(r) summary(r[[oc]])$coefficients[term, "se(coef)"])
		ci  <- sapply(cv_list, function(r) summary(r[[oc]])$concordance[1])
		cse  <- sapply(cv_list, function(r) summary(r[[oc]])$concordance[2])
		
		#get the mean of the estimates
		b   <- mean(est)
		s   <- sqrt(mean(se^2 + (est - b)^2))
		c			<- mean(ci)
		cs <- sqrt(mean(cse^2 + (ci - c)^2))
		#put into dataframe
		data.frame(outcome = oc,
													beta = b, se = s, se2 =s2,
													beta_lower = b - 1.96*s, beta_upper = b + 1.96*s,
													min_rep = min(est), max_rep = max(est), 
													HR = exp(b), HR_lower = exp(b - 1.96*s), HR_upper = exp(b + 1.96*s),
													C_Index = c, C_lower = c - 1.96*cs, C_upper = c + 1.96*cs)
	})
	#megre dataframes
	do.call(rbind, res)
}
#get summary of HRs and C-indices of the runs
cv_hr_summary <- summarise_cv(cv_hr, outcome_labels, "_UPF_sg_weighted_sd")
cv_hr_summary[, c("outcome", "HR", "HR_lower", "HR_upper", "C_Index")]


#summarise weights
cv_weights_df <- bind_rows(cv_weights)

avg_weights <- cv_weights_df %>%
	group_by(Outcome, Exposure) %>%
	summarise(
		mean_weight  = mean(Weight),
		sd_weight    = sd(Weight),               
		q025         = quantile(Weight, 0.025),  # empirical 95% interval
		q975         = quantile(Weight, 0.975),
		mean_l       = mean(weight_l),           # average of the model CIs
		mean_u       = mean(weight_u),
		n            = n(),                      # n_repeats * k
		.groups = "drop"
	)

#bring weights into the form of the table
exps <- sort(unique(avg_weights$Exposure))
weights_df <- data.frame(row.names = exps)

for (oc in outcome_labels){
	x <- avg_weights[avg_weights$Outcome == oc, ]
	weights_df[[oc]] <- x$mean_weight[match(exps, x$Exposure)]
}

#inster empty rows for ref cat
if(nc_gate==F){
	weights_df
	empty_r <- as.data.frame(matrix(NA, nrow = 1, ncol = ncol(weights_df)))
	colnames(empty_r) <- colnames(weights_df)
	weights_df <- rbind(empty_r, weights_df)
	weights_df <- rbind(weights_df[1:5, ], empty_r, weights_df[6:nrow(weights_df), ])
	weights_df <- rbind(weights_df[1:10, ], empty_r, weights_df[11:nrow(weights_df), ])
	weights_df <- rbind(weights_df[1:15, ], empty_r, weights_df[16:nrow(weights_df), ])
	weights_df <- rbind(weights_df[1:20, ], empty_r, weights_df[21:nrow(weights_df), ])
}else{
	empty_r <- as.data.frame(matrix(NA, nrow = 1, ncol = ncol(weights_df)))
	colnames(empty_r) <- colnames(weights_df)
	weights_df <- rbind(empty_r, weights_df)
	weights_df <- rbind(weights_df[1:4, ], empty_r, weights_df[5:nrow(weights_df), ])
	weights_df <- rbind(weights_df[1:8, ], empty_r, weights_df[9:nrow(weights_df), ])
	weights_df <- rbind(weights_df[1:12, ], empty_r, weights_df[13:nrow(weights_df), ])
	weights_df <- rbind(weights_df[1:16, ], empty_r, weights_df[17:nrow(weights_df), ])
}

### SAVE RESULTS ###

#settings tag, e.g. "sweet_q_gateF_min0_k5_r5_s2026"
prefix <- paste0(sweet_or_pba, "_", q_or_bin,
																		"_gate", ifelse(nc_gate, "T", "F"),
																		"_min", min_l, "_k", k, "_r", n_repeats, "_s", seed)

out_dir <- file.path("results", "revision", "cv")

write.csv(avg_weights, file.path(out_dir, paste0( prefix,"_weights", ".csv")),
										row.names = FALSE)
write.csv(weights_df,file.path(out_dir, paste0(prefix, "_weights_table.csv")),
										row.names=FALSE)

write.csv(cv_hr_summary, file.path(out_dir, paste0( prefix, "_hr", ".csv")),
										row.names = FALSE)




################################################################################
#PLOTTING-----------------------------------------------------------------------
################################################################################

#get hr for unweighted score
cox_models_nonspecific_scaled <- fit_models(outcome_t, outcome_s,
																																												scores = rep("UPF_sg_sum_sd", length(outcome_labels)),
																																												covars_gate, stratify, df, outcome_labels)
hr_results_uw <- extract_hr_for_plot(cox_models_nonspecific_scaled)

#get hr for weighted score
hr_results_w <- data.frame(
	variable     = paste0(cv_hr_summary$outcome, "_UPF_sg_weighted_sd"),
	hazard_ratio = cv_hr_summary$HR,
	lower_ci     = cv_hr_summary$HR_lower,
	upper_ci     = cv_hr_summary$HR_upper,
	model_label  = cv_hr_summary$outcome,
	stringsAsFactors = FALSE
)
hr_combined1 <- rbind(hr_results_w, hr_results_uw)
hr_combined  <- split(hr_combined1, hr_combined1$variable)

#puting weights into correct form for plotting
#first rename the columns to what is expected by weighted_score_for_plot()
weights_cv <- avg_weights %>%
	mutate(Outcome, Exposure, Weight = mean_weight, weight_l = mean_l, weight_u = mean_u,.keep = "none") %>%
	as.data.frame()
#split into one df per outcome, move exposure (score+quartile) to rownames
weights_split_oc <- lapply(split(weights_cv, weights_cv$Outcome), function(d) {
	d$Outcome <- NULL
	rownames(d) <- d$Exposure
	d$Exposure <- NULL
	d
})
#remove nonconsumer weights
weights_split_oc_plot <- lapply(weights_split_oc, function(d) d[!grepl("nC", rownames(d)), , drop = FALSE])

#make profiles as combinations of 0,3/ for q-, 0/1 for bin-analysis
consumption_profiles <- expand.grid(
	setNames(lapply(upf_q_or_bin, function(x) if (x %in% upf_sg_5_q) c(0, 3) else c(0, 1)), upf_q_or_bin),
	stringsAsFactors = FALSE)
consumption_profiles$UPF_sg_sum <- rowSums(consumption_profiles)
consumption_profiles <- consumption_profiles[order(consumption_profiles$UPF_sg_sum), ]

#set up plot_df with profiles and corresponding weighted and unweighted scores
plot_df <- weighted_score_for_plot(consumption_profiles, outcome_labels, weights_split_oc_plot)
plot_df$UPF_sg_sum_sd <- plot_df$UPF_sg_sum / sd(df$UPF_sg_sum)

#create the plots, returns a list of plot_dfs with HRs and CIs included per outcome
list_of_plot_dfs <- create_outcome_plot(plot_df, hr_combined, outcome_labels)

#save
write.csv(plot_df,      file.path(out_dir, paste0(prefix, "_plot_df.csv")),     row.names = FALSE)
write.csv(hr_combined1, file.path(out_dir, paste0(prefix, "_hr_combined.csv")), row.names = FALSE)
saveRDS(list_of_plot_dfs, file.path(out_dir, paste0(prefix, "_list_of_plot_dfs.rds")))


