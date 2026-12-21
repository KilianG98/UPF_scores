rm(list=ls())

library(haven)
library(dplyr)


df     <- readRDS("data/working_fileR.rds")
df_old <- readRDS("data/working_file3.rds")
df_2 <- df[df$diet_plausiblerecalls>=2, ]

## subgroups (named: column name = label) ---------------------------------------

upf_s_5 <- c(
	"UPF_beverages_g_day_noalc" = "Beverages",
	"UPF_animalp_g_day"         = "Animal products",
	"UPF_sweets_g_day"          = "Sweets",
	"UPF_bc_g_day"              = "Breads and cereals",
	"UPF_other_g_day"           = "Other"
)

## summary function --------------------------------------------------------------

summ_one <- function(x) {
	x_nm  <- x[!is.na(x)]
	x_con <- x_nm[x_nm > 0]
	data.frame(
		n_total        = length(x_nm),
		n_missing      = sum(is.na(x)),
		n_consumers    = length(x_con),
		pct_consumers  = 100 * length(x_con) / length(x_nm),
		# whole population (non-consumers included as 0 g/d)
		mean_all       = mean(x_nm),
		sd_all         = sd(x_nm),
		median_all     = median(x_nm),
		q1_all         = unname(quantile(x_nm, 0.25)),
		q3_all         = unname(quantile(x_nm, 0.75)),
		# consumers only (> 0 g/d)
		mean_consumers = if (length(x_con)) mean(x_con) else NA,
		sd_consumers   = if (length(x_con) > 1) sd(x_con) else NA,
		median_cons    = if (length(x_con)) median(x_con) else NA,
		q1_cons        = if (length(x_con)) unname(quantile(x_con, 0.25)) else NA,
		q3_cons        = if (length(x_con)) unname(quantile(x_con, 0.75)) else NA
	)
}


make_table <- function(data, vars, dataset_name) {
	bind_rows(lapply(names(vars), function(v) {
		cbind( variable = v, subgroup = vars[[v]],
								summ_one(data[[v]]))
	}))
}

format_table <- function(tab) {
	tab %>%
		transmute(
			Subgroup                      = subgroup,
			N                             = n_total,
			`Consumers, n (%)`            = sprintf("%d (%.1f)", n_consumers, pct_consumers),
			`All, mean (SD) g/d`          = sprintf("%.1f (%.1f)", mean_all, sd_all),
			`All, median (IQR) g/d`       = sprintf("%.1f (%.1f-%.1f)", median_all, q1_all, q3_all),
			`Consumers, mean (SD) g/d`    = sprintf("%.1f (%.1f)", mean_consumers, sd_consumers),
			`Consumers, median (IQR) g/d` = sprintf("%.1f (%.1f-%.1f)", median_cons, q1_cons, q3_cons)
		)
}


## the two tables ----------------------------------------------------------------

tab_new <- make_table(df,     upf_s_5, "new (working_fileR)")
tab_old <- make_table(df_old, upf_s_5, "old (working_file3)")
tab2 <- make_table(df_2, upf_s_5, "old (working_file3)")


write.csv(format_table(tab_new),"results/new_consumption.csv", row.names = FALSE)
write.csv(format_table(tab_old),"results/old_consumption.csv", row.names = FALSE)
write.csv(format_table(tab2),"results/restricted_consumption.csv", row.names = FALSE)
