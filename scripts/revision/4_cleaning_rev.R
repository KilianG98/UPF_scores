#script for cleaning the data
#dataset already contains UPF variables, with subgroups, healthy diet score and obesity related cancer variables.

rm(list=ls())

library(haven)
library(tidyr)
library(tidyverse)
library(haven)
library(dplyr)
library(table1)

df <- readRDS("data/revision/data2_wdiet.rds")
df1 <- readRDS("data/revision/data3_wORC.rds")

# ORC renames n_eid -> eid; harmonise the ID in df
if ("n_eid" %in% names(df) && !"eid" %in% names(df)) df <- df %>% rename(eid = n_eid)

# 1 = excluded by the ORC script (prevalent non-benign, non-NMSC cancer before baseline)
df$prev_ca_MS <- as.integer(!(df$eid %in% df1$eid))
table(df$prev_ca_MS, useNA = "ifany")
df <- df %>% left_join(df1 %>% select(eid, setdiff(names(df1), names(df))), by = "eid")
################################################################################
vars <- c("eid", "recruit_date0_0", "education_cat2", "pa_total_mets",
										"smoke_stat_0_0", "alc_stat_0_0_touch", "bmi_m_0_0",
										"energy_intake_overall", "diet_plausiblerecalls", "score_diet" ,
										"menopause_status_0_0", "ever_hrt_0_0", "UPF_g_day_noalc", "UPF_beverages_g_day_noalc", "UPF_sweets_g_day",
										"UPF_bc_g_day", "UPF_animalp_g_day", "UPF_other_g_day", "UPF_breads_g_day",
										"UPF_otherv2_g_day", "UPF_PBA_g_day", "sex", "age_recru", "assess_cen"
)

UPF_rev_vars <- c(
	"UPF_rev_breads", "UPF_rev_cereals", "UPF_rev_bc",
	"UPF_rev_SSB", "UPF_rev_ASB", "UPF_rev_beverages",
	"UPF_rev_meat_all", "UPF_rev_meat_red", "UPF_rev_meat_poultry", "UPF_rev_meat_fish",
	"UPF_rev_sweets_nod", "UPF_rev_sweets_d",
	"UPF_rev_ready", "UPF_rev_spreads",
	"UPF_rev_animalp", "UPF_rev_dairy", "UPF_rev_pba",
	"UPF_rev_others", "UPF_rev_others_5"
)


outcome_status <- c("obesity_cancer", "allcvd_inc", "t2dm_inc" , "total_mortality" )
outcome_time <- c( "age_exit_first_cancer", "age_exit_first_CVD", "age_exit_first_T2DM", "age_exit_first_mortality")

prevalence<- c("prev_ca_MS", "prevalent_ca", "sr_cancer_0", "sr_cvd_0", "cvd_prev", "t2dm_prev", "sr_t2dm_0" )
keep <- c(vars, UPF_rev_vars, prevalence, outcome_status, outcome_time)
#kepp only necesssary vars
df <- df %>% 
	select(any_of(keep))
#exclude all prevalences
	for (p in prevalence) {
		print(nrow(df))
		filtered_out <- nrow(df) - nrow(df <- df %>%
																																				filter(!!sym(p) == 0))
		print(paste("Filtered out: ",p, "  ", filtered_out)) # 0
	}

#filter missing covars
--------------------------------------------------------------------------------
	
#energy and diet score have no missings
sum(is.na(df$energy_intake_overall)) #0
sum(is.na(df$score_diet))#0
	
# education_cat2
# 1	Low 
# 2	Medium
# 3	High
# 9	Missing
sum(is.na(df$education_cat2))#0
print(nrow(df))
filtered_out <- nrow(df) - nrow(df <- df %>%
																															filter(education_cat2 != 9))
print(paste("Filtered out: Education ", filtered_out))


#physicl activiy is numeric
sum(is.na(df$pa_total_mets)) #2812
print(nrow(df))
filtered_out <- nrow(df) - nrow(df <- df %>%
																																		filter(!is.na(pa_total_mets)))
print(paste("Filtered out: PA ", filtered_out))

# smoke_stat_0_0	
# 0	Never
# 1	Previous
# 2	Current 
# 9	Missing 
sum(is.na(df$smoke_stat_0_0)) #0
print(nrow(df))
filtered_out <- nrow(df) - nrow(df <- df %>%
																																		filter(smoke_stat_0_0 != 9))
print(paste("Filtered out: Smoke ", filtered_out))

# Alc_stat_0_0_touch	
# 0	Never
# 1	Former
# 2	Current
# 9	Missing
sum(is.na(df$alc_stat_0_0_touch)) #0
print(nrow(df))
filtered_out <- nrow(df) - nrow(df <- df %>%
																																		filter(alc_stat_0_0_touch != 9))
print(paste("Filtered out: ALC ", filtered_out))

# 0	No
# 1	Yes
# 2	Not sure – had a hysterectomy 
# 3	Not sure – other reason
# 9	Missing
# 99	Men 
sum(is.na(df$menopause_status_0_0)) #0
print(nrow(df))
filtered_out <- nrow(df) - nrow(df <- df %>%
																																		filter(menopause_status_0_0 != 9))
print(paste("Filtered out: MENO ", filtered_out))

# ever_hrt_0_0	
# 0	No
# 1 Yes
sum(is.na(df$ever_hrt_0_0)) #0
sum(is.na(df$ever_hrt_0_0[df$sex == "F"])) #176
sum(!is.na(df$ever_hrt_0_0[df$sex == "M"])) #0
print(nrow(df))
filtered_out <- nrow(df) - nrow(df <- df %>%
																																		filter(!(is.na(ever_hrt_0_0) & sex == "F" )))
print(paste("Filtered out: HRT ", filtered_out))

df$ever_hrt_0_0[ df$sex == "M" & is.na(df$ever_hrt_0_0) ] <- 99

# sum(is.na(df$bmi_m_0_0)) #375
# print(nrow(df))
# filtered_out <- nrow(df) - nrow(df <- df %>%
# 																																		filter(!(is.na(bmi_m_0_0) )))
# print(paste("Filtered out: BMI ", filtered_out))



################################################################################


df$age_cat_5yr <- cut(
	df$age_recru,
	breaks = seq(floor(min(df$age_recru)), ceiling(max(df$age_recru)) + 5, by = 5),
	right = TRUE,
	include.lowest = TRUE
)

df$ever_hrt_0_0<- as.factor(df$ever_hrt_0_0)
df$menopause_status_0_0<- as.factor(df$menopause_status_0_0)
df$alc_stat_0_0_touch <- as.factor(df$alc_stat_0_0_touch)
df$smoke_stat_0_0 <- as.factor(df$smoke_stat_0_0)

saveRDS(df, "data/revision/data4_cleaned.rds")


################################################################################
#generate table 1, need to run script 5.0 prior.
################################################################################

# df <- readRDS("data/working_file_w_SG2.rds")
# 
# df$age_exit <-rowMeans(
# 	df[,c( "age_exit_first_cancer", "age_exit_first_CVD", "age_exit_first_T2DM", "age_exit_first_mortality")],
# 	na.rm=T)
# df$years_follow <- df$age_exit - df$age_recru
# summary(df$years_follow)
# sum(df$obesity_cancer)
# sum(df$allcvd_inc)
# sum(df$t2dm_inc)
# sum(df$total_mortality)
# 
# df$UPF_intake_q <- ntile(df$UPF_g_day_noalc,4)
# 
# df <- droplevels(df)
# df$education_cat2 <- as.factor(df$education_cat2)
# df$energy_intake_overall <- df$energy_intake_overall/4.184
# 
# upf_s_5 <- c( "UPF_beverages_g_day_noalc","UPF_animalp_g_day","UPF_sweets_g_day","UPF_bc_g_day",  "UPF_other_g_day" )
# 
# tbl_vars <- c("UPF_g_day_noalc",upf_s_5,"age_recru","sex","energy_intake_overall","score_diet",
# 														"bmi_m_0_0",  "alc_stat_0_0_touch","smoke_stat_0_0",  "pa_total_mets", "education_cat2" )
# formula <- as.formula(paste("~", paste(tbl_vars, collapse = " + "), "| as.factor(UPF_intake_q)"))
# 
# rndr <- function(x, ...) {
# 	if (is.logical(x)) {
# 		y <- render.default(x, ...)
# 		y[2]  # Keep the second element for logicals
# 	} else if (is.numeric(x)) {
# 		# Ensure Mean (SD) is calculated and rounded properly
# 		mean_x <- mean(x, na.rm = TRUE)
# 		sd_x <- sd(x, na.rm = TRUE)
# 		sprintf("%.1f (%.1f)", mean_x, sd_x)  # Round both mean and SD to 1 decimal
# 	} else {
# 		render.default(x, ...)
# 	}
# }
# 
# 
# 
# 
# tbl<-table1(formula, data=df, render=rndr)
# # Convert to data frame
# tbl_df <- as.data.frame(tbl)
# 
# write.csv(tbl_df, "results/table1_mf.csv", row.names = FALSE)
# 
# df_f <- df[df$sex == "F",]
# df_f <- droplevels((df_f))
# tbl_vars_f <-c("ever_hrt_0_0", "menopause_status_0_0")
# 
# formula_f <- as.formula(paste("~", paste(tbl_vars_f, collapse = " + "), "| as.factor(UPF_intake_q)"))
# 
# 
# tbl_f<-table1(formula_f, data=df_f, render=rndr)
# tbl_df_f <- as.data.frame(tbl_f)
# # Save as CSV
# write.csv(tbl_df_f, "results/table1_f.csv", row.names = FALSE)

