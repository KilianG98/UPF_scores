rm(list=ls())

library(haven)
library(dplyr)


df <- readRDS("data/revision/data4_cleaned.rds")


#generating energy adjusted UPF subgroups using the residual method-------------

upf_s_5 <- c( "UPF_rev_beverages","UPF_rev_animalp","UPF_rev_sweets_d","UPF_rev_bc",  "UPF_rev_others_5" )
upf_s_5_rs <- c("UPF_s1_rs", "UPF_s2_rs", "UPF_s3_rs", "UPF_s4_rs", "UPF_s5_rs" )


make_resid_vars <- function(vars, outnames, data) {
	
	for(i in seq_along(vars)) {
		
		# create formula
		f <- as.formula(paste0(vars[i], " ~ energy_intake_overall + assess_cen"))
		
		# subset rows where variable > 0
		idx <- which(data[[vars[i]]] > 0)
		data2 <- data[idx, ]
		
		# fit model
		m <- lm(f, data = data2)
		
		# create empty column in full dataset
		data[[outnames[i]]] <- NA
		
		# assign residuals back to correct rows
		data[idx, outnames[i]] <- rstandard(m)
	}
	
	return(data)
}

df <- make_resid_vars(upf_s_5, upf_s_5_rs, df)

#make quantiles and binary calssification

#subgroups are scored as -1 to 3, with non-consumer -1, Q1=0, ..., Q4=3
df <- df %>%
	mutate(across(
		all_of(upf_s_5_rs),
		~ relevel(factor(ifelse(is.na(.), "nC", as.numeric(ntile(., 4))-1)), ref= "0"),
		.names = "{.col}_q"
	))


df <- df %>%
	mutate(across(
		all_of(upf_s_5_rs),
		~ relevel(factor(ifelse(is.na(.), "nC", as.numeric(ntile(., 2))-1)), ref= "0"),
		.names = "{.col}_bin"
	))


saveRDS(df, file="data/revision/data5_SG.rds")

#How many people dont consume UPFs?
for ( var in upf_s_5){
	print(var)
	print(sum(df[[var]] == 0)/ nrow(df))
}


(df$UPF_s2_rs_q)
summary(df$UPF_s2_rs[df$UPF_animalp_g_day == 0])







