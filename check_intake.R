################################################################################
#R version of 1_Modifzierte_UPF_Subgroups_KR.do
#includes a filter to remove duplicate columns
###############################################################################
rm (list=ls())

library(haven)
df <- read_dta("data/UKB_alysha_v2.dta")

################################################################################
#Helper functions
################################################################################

# All columns that belong to the items:
# item ends with *  -> columns whose name starts with the item
# otherwise         -> the column with exactly that name
find_columns <- function(data, items) {
	columns <- c()
	for (item in items) {
		if (endsWith(item, "*")) {
			start    <- sub("*", "", item, fixed = TRUE)
			matching <- names(data)[startsWith(names(data), start)]
		} else {
			matching <- names(data)[names(data) == item]
		}
		if (length(matching) == 0) message("No column found for item: ", item)
		columns <- c(columns, matching)
	}
	# every column is counted only once, remove unique to replicate previous results
	return(unique(columns))   
	
}

find_columns0 <- function(data, items) {
	columns <- c()
	for (item in items) {
		if (endsWith(item, "*")) {
			start    <- sub("*", "", item, fixed = TRUE)
			rest     <- substring(names(data), nchar(start) + 1)
			# the star stands for digits only (e.g. the recall number 0-4)
			matching <- names(data)[startsWith(names(data), start) & grepl("^[0-9]*$", rest)]
		} else {
			matching <- names(data)[names(data) == item]
		}
		if (length(matching) == 0) message("No column found for item: ", item)
		columns <- c(columns, matching)
	}
	# remove items written twice in the lists (biscuit_choc*, drink_other*)
	return(unique(columns))
}

# Same as Stata:  egen X = rowtotal(items)
# Adds up all columns of the items per person. Missing values count as 0.
sum_items <- function(data, items) {
	total <- rep(0, nrow(data))
	for (column in find_columns(data, items)) {
		value <- as.numeric(data[[column]])
		value[is.na(value)] <- 0
		total <- total + value
	}
	return(total)
}
sum_items0 <- function(data, items) {
	total <- rep(0, nrow(data))
	for (column in find_columns0(data, items)) {
		value <- as.numeric(data[[column]])
		value[is.na(value)] <- 0
		total <- total + value
	}
	return(total)
}

# Same as the two Stata lines after each egen:
# replace X = X / diet_plausiblerecalls
# replace X = . if diet_plausiblerecalls == . & energy_intake_overall == .
per_day <- function(data, total) {
	result <- total / data$diet_plausiblerecalls
	result[is.na(data$diet_plausiblerecalls) & is.na(data$energy_intake_overall)] <- NA
	return(result)
}


################################################################################
# alysha 12 subgroups
################################################################################

# 1. Breads and baps
# Generic items to be included: Sliced bread, Bap, Bread roll, Naan bread, Garlic bread, Crispbread, Other bread
group01 <- c(
	"bread_crisp*", "bread_crisp_gf*", "bread_garlic*",
	"bread_large_bap_gf_nonwhite*", "bread_large_bap_gf_unanswered*", "bread_large_bap_gf_white*",
	"bread_large_bap_mixed*", "bread_large_bap_other*", "bread_large_bap_seeded*",
	"bread_large_bap_unanswered*", "bread_large_bap_white*", "bread_large_bap_wholemeal*",
	"bread_naan*", "bread_other*", "bread_other_gf*",
	"bread_roll_gf_nonwhite*", "bread_roll_gf_unanswered*", "bread_roll_gf_white*",
	"bread_roll_mixed*", "bread_roll_other*", "bread_roll_seeded*",
	"bread_roll_unanswered*", "bread_roll_white*", "bread_roll_wholemeal*",
	"bread_sliced_gf_nonwhite*", "bread_sliced_gf_unanswered*", "bread_sliced_gf_white*",
	"bread_sliced_mixed*", "bread_sliced_other*", "bread_sliced_seeded*",
	"bread_sliced_unanswered*", "bread_sliced_white*", "bread_sliced_wholemeal*"
)

# 2. Cereals
# Generic items to be included: Oat crunch, Sweetened cereal, Plain cereal, Bran cereal, Whole-wheat cereal, Other cereal
group02 <- c(
	"cereal_bran*", "cereal_bran_driedfruit*", "cereal_muesli*",
	"cereal_muesli_driedfruit*", "cereal_oatcrunch*", "cereal_oatcrunch_driedfruit*",
	"cereal_other*", "cereal_other_driedfruit*", "cereal_plain*",
	"cereal_plain_driedfruit*", "cereal_sweet*", "cereal_sweet_driedfruit*",
	"cereal_wwheat*", "cereal_wwheat_driedfruit*"
)

# 3. Cookies
# Generic items to be included: Chocolate-covered biscuits, Chocolate biscuits, Sweet biscuits, Savoury biscuits, Cheesy biscuits
group03 <- c(
	"biscuit_choc*", "biscuit_choc_gf*", "biscuit_choccov*",
	"biscuit_choccov_gf*", "biscuit_sweet*", "biscuit_sweet_gf*",
	"snack_cheesybis*", "snack_savourybis*"
)

# 4. Dairy products
# Generic items to be included: Flavored milk, Yorkshire pudding, Yogurt, Ice-cream intake, Milk-based pudding intake, Other milk-based pudding intake
group04 <- c(
	"drink_milkbased*", "yorkshirepud*", "icecream*",
	"dessert_milkbased*", "dessert_milkpuds*", "yogurt_fullfat*",
	"yogurt_lowfat*"
)

# 5. Drinks
# Generic items to be included: Low calorie drink, Fizzy drink, Squash, Dairy smoothie, Other coffee type, Low calorie hot chocolate, Hot chocolate, Other drink, Spirits, Other alcohol
group05 <- c(
	"drink_lowcal*", "drink_fizzy*", "drink_other*",
	"drink_squash*", "drink_hotchoc*", "drink_hotchoc_milk_chol*",
	"drink_hotchoc_milk_dontknow*", "drink_hotchoc_milk_goatsheep*", "drink_hotchoc_milk_other*",
	"drink_hotchoc_milk_powdered*", "drink_hotchoc_milk_riceoatveg*", "drink_hotchoc_milk_semi*",
	"drink_hotchoc_milk_skimmed*", "drink_hotchoc_milk_soya_ca*", "drink_hotchoc_milk_soya_noca*",
	"drink_hotchoc_milk_whole*", "smoothie_dairy*", "cof_other*",
	"cof_other_decaf*", "alcohol_spirits*", "alcohol_other*"
)

# 6. Margarine
# Generic items to be included: Margarine added to bread, Margarine added to potatoes
group06 <- c(
	"brdbag_s_hardmarg_med*", "brdbag_s_hardmarg_thick*", "brdbag_s_hardmarg_thin*",
	"brdcri_s_hardmarg_med*", "brdcri_s_hardmarg_thick*", "brdcri_s_hardmarg_thin*",
	"brdlbp_s_hardmarg_med*", "brdlbp_s_hardmarg_thick*", "brdlbp_s_hardmarg_thin*",
	"brdoth_s_hardmarg_med*", "brdoth_s_hardmarg_thick*", "brdoth_s_hardmarg_thin*",
	"brdrol_s_hardmarg_med*", "brdrol_s_hardmarg_thick*", "brdrol_s_hardmarg_thin*",
	"brdsli_s_hardmarg_med*", "brdsli_s_hardmarg_thick*", "brdsli_s_hardmarg_thin*",
	"oatcak_s_hardmarg_med*", "oatcak_s_hardmarg_thick*", "oatcak_s_hardmarg_thin*",
	"brdbag_s_poly_chol_med0", "brdbag_s_poly_chol_thick0", "brdbag_s_poly_chol_thin0",
	"brdbag_s_poly_dunno_med0", "brdbag_s_poly_dunno_thick0", "brdbag_s_poly_dunno_thin0",
	"brdbag_s_poly_fat_med0", "brdbag_s_poly_fat_thick0", "brdbag_s_poly_fat_thin0",
	"brdbag_s_poly_lowfat_med0", "brdbag_s_poly_lowfat_thick0", "brdbag_s_poly_lowfat_thin0",
	"brdbag_s_poly_vlowfat_med0", "brdbag_s_poly_vlowfat_thick0", "brdbag_s_poly_vlowfat_thin0",
	"brdcri_s_poly_chol_med0", "brdcri_s_poly_chol_thick0", "brdcri_s_poly_chol_thin0",
	"brdcri_s_poly_dunno_med0", "brdcri_s_poly_dunno_thick0", "brdcri_s_poly_dunno_thin0",
	"brdcri_s_poly_fat_med0", "brdcri_s_poly_fat_thick0", "brdcri_s_poly_fat_thin0",
	"brdcri_s_poly_lowfat_med0", "brdcri_s_poly_lowfat_thick0", "brdcri_s_poly_lowfat_thin0",
	"brdcri_s_poly_vlowfat_med0", "brdcri_s_poly_vlowfat_thick0", "brdcri_s_poly_vlowfat_thin0",
	"brdlbp_s_poly_chol_med0", "brdlbp_s_poly_chol_thick0", "brdlbp_s_poly_chol_thin0",
	"brdlbp_s_poly_dunno_med0", "brdlbp_s_poly_dunno_thick0", "brdlbp_s_poly_dunno_thin0",
	"brdlbp_s_poly_fat_med0", "brdlbp_s_poly_fat_thick0", "brdlbp_s_poly_fat_thin0",
	"brdlbp_s_poly_lowfat_med0", "brdlbp_s_poly_lowfat_thick0", "brdlbp_s_poly_lowfat_thin0",
	"brdlbp_s_poly_vlowfat_med0", "brdlbp_s_poly_vlowfat_thick0", "brdlbp_s_poly_vlowfat_thin0",
	"brdoth_s_poly_chol_med0", "brdoth_s_poly_chol_thick0", "brdoth_s_poly_chol_thin0",
	"brdoth_s_poly_dunno_med0", "brdoth_s_poly_dunno_thick0", "brdoth_s_poly_dunno_thin0",
	"brdoth_s_poly_fat_med0", "brdoth_s_poly_fat_thick0", "brdoth_s_poly_fat_thin0",
	"brdoth_s_poly_lowfat_med0", "brdoth_s_poly_lowfat_thick0", "brdoth_s_poly_lowfat_thin0",
	"brdoth_s_poly_vlowfat_med0", "brdoth_s_poly_vlowfat_thick0", "brdoth_s_poly_vlowfat_thin0",
	"brdrol_s_poly_chol_med0", "brdrol_s_poly_chol_thick0", "brdrol_s_poly_chol_thin0",
	"brdrol_s_poly_dunno_med0", "brdrol_s_poly_dunno_thick0", "brdrol_s_poly_dunno_thin0",
	"brdrol_s_poly_fat_med0", "brdrol_s_poly_fat_thick0", "brdrol_s_poly_fat_thin0",
	"brdrol_s_poly_lowfat_med0", "brdrol_s_poly_lowfat_thick0", "brdrol_s_poly_lowfat_thin0",
	"brdrol_s_poly_vlowfat_med0", "brdrol_s_poly_vlowfat_thick0", "brdrol_s_poly_vlowfat_thin0",
	"brdsli_s_poly_chol_med0", "brdsli_s_poly_chol_thick0", "brdsli_s_poly_chol_thin0",
	"brdsli_s_poly_dunno_med0", "brdsli_s_poly_dunno_thick0", "brdsli_s_poly_dunno_thin0",
	"brdsli_s_poly_fat_med0", "brdsli_s_poly_fat_thick0", "brdsli_s_poly_fat_thin0",
	"brdsli_s_poly_lowfat_med0", "brdsli_s_poly_lowfat_thick0", "brdsli_s_poly_lowfat_thin0",
	"brdsli_s_poly_vlowfat_med0", "brdsli_s_poly_vlowfat_thick0", "brdsli_s_poly_vlowfat_thin0",
	"oatcak_s_poly_chol_med0", "oatcak_s_poly_chol_thick0", "oatcak_s_poly_chol_thin0",
	"oatcak_s_poly_dunno_med0", "oatcak_s_poly_dunno_thick0", "oatcak_s_poly_dunno_thin0",
	"oatcak_s_poly_fat_med0", "oatcak_s_poly_fat_thick0", "oatcak_s_poly_fat_thin0",
	"oatcak_s_poly_lowfat_med0", "oatcak_s_poly_lowfat_thick0", "oatcak_s_poly_lowfat_thin0",
	"oatcak_s_poly_vlowfat_med0", "oatcak_s_poly_vlowfat_thick0", "oatcak_s_poly_vlowfat_thin0",
	"brdbag_s_soya_chol_med0", "brdbag_s_soya_chol_thick0", "brdbag_s_soya_chol_thin0",
	"brdbag_s_soya_dunno_med0", "brdbag_s_soya_dunno_thick0", "brdbag_s_soya_dunno_thin0",
	"brdbag_s_soya_fat_med0", "brdbag_s_soya_fat_thick0", "brdbag_s_soya_fat_thin0",
	"brdbag_s_soya_lowfat_med0", "brdbag_s_soya_lowfat_thick0", "brdbag_s_soya_lowfat_thin0",
	"brdbag_s_soya_vlowfat_med0", "brdbag_s_soya_vlowfat_thick0", "brdbag_s_soya_vlowfat_thin0",
	"brdcri_s_soya_chol_med0", "brdcri_s_soya_chol_thick0", "brdcri_s_soya_chol_thin0",
	"brdcri_s_soya_dunno_med0", "brdcri_s_soya_dunno_thick0", "brdcri_s_soya_dunno_thin0",
	"brdcri_s_soya_fat_med0", "brdcri_s_soya_fat_thick0", "brdcri_s_soya_fat_thin0",
	"brdcri_s_soya_lowfat_med0", "brdcri_s_soya_lowfat_thick0", "brdcri_s_soya_lowfat_thin0",
	"brdcri_s_soya_vlowfat_med0", "brdcri_s_soya_vlowfat_thick0", "brdcri_s_soya_vlowfat_thin0",
	"brdlbp_s_soya_chol_med0", "brdlbp_s_soya_chol_thick0", "brdlbp_s_soya_chol_thin0",
	"brdlbp_s_soya_dunno_med0", "brdlbp_s_soya_dunno_thick0", "brdlbp_s_soya_dunno_thin0",
	"brdlbp_s_soya_fat_med0", "brdlbp_s_soya_fat_thick0", "brdlbp_s_soya_fat_thin0",
	"brdlbp_s_soya_lowfat_med0", "brdlbp_s_soya_lowfat_thick0", "brdlbp_s_soya_lowfat_thin0",
	"brdlbp_s_soya_vlowfat_med0", "brdlbp_s_soya_vlowfat_thick0", "brdlbp_s_soya_vlowfat_thin0",
	"brdoth_s_soya_chol_med0", "brdoth_s_soya_chol_thick0", "brdoth_s_soya_chol_thin0",
	"brdoth_s_soya_dunno_med0", "brdoth_s_soya_dunno_thick0", "brdoth_s_soya_dunno_thin0",
	"brdoth_s_soya_fat_med0", "brdoth_s_soya_fat_thick0", "brdoth_s_soya_fat_thin0",
	"brdoth_s_soya_lowfat_med0", "brdoth_s_soya_lowfat_thick0", "brdoth_s_soya_lowfat_thin0",
	"brdoth_s_soya_vlowfat_med0", "brdoth_s_soya_vlowfat_thick0", "brdoth_s_soya_vlowfat_thin0",
	"brdrol_s_soya_chol_med0", "brdrol_s_soya_chol_thick0", "brdrol_s_soya_chol_thin0",
	"brdrol_s_soya_dunno_med0", "brdrol_s_soya_dunno_thick0", "brdrol_s_soya_dunno_thin0",
	"brdrol_s_soya_fat_med0", "brdrol_s_soya_fat_thick0", "brdrol_s_soya_fat_thin0",
	"brdrol_s_soya_lowfat_med0", "brdrol_s_soya_lowfat_thick0", "brdrol_s_soya_lowfat_thin0",
	"brdrol_s_soya_vlowfat_med0", "brdrol_s_soya_vlowfat_thick0", "brdrol_s_soya_vlowfat_thin0",
	"brdsli_s_soya_chol_med0", "brdsli_s_soya_chol_thick0", "brdsli_s_soya_chol_thin0",
	"brdsli_s_soya_dunno_med0", "brdsli_s_soya_dunno_thick0", "brdsli_s_soya_dunno_thin0",
	"brdsli_s_soya_fat_med0", "brdsli_s_soya_fat_thick0", "brdsli_s_soya_fat_thin0",
	"brdsli_s_soya_lowfat_med0", "brdsli_s_soya_lowfat_thick0", "brdsli_s_soya_lowfat_thin0",
	"brdsli_s_soya_vlowfat_med0", "brdsli_s_soya_vlowfat_thick0", "brdsli_s_soya_vlowfat_thin0",
	"oatcak_s_soya_chol_med0", "oatcak_s_soya_chol_thick0", "oatcak_s_soya_chol_thin0",
	"oatcak_s_soya_dunno_med0", "oatcak_s_soya_dunno_thick0", "oatcak_s_soya_dunno_thin0",
	"oatcak_s_soya_fat_med0", "oatcak_s_soya_fat_thick0", "oatcak_s_soya_fat_thin0",
	"oatcak_s_soya_lowfat_med0", "oatcak_s_soya_lowfat_thick0", "oatcak_s_soya_lowfat_thin0",
	"oatcak_s_soya_vlowfat_med0", "oatcak_s_soya_vlowfat_thick0", "oatcak_s_soya_vlowfat_thin0",
	"potato_boil_marg*"
)

# 7. Processed meat
# Generic items to be included: Sausage intake, Crumbed or deep-fried poultry, Ham, Liver, Breaded fish, Battered fish
group07 <- c(
	"meat_sausage*", "meat_ham_nofat*", "meat_liverpate*",
	"poultry_friedbcrumb_noskin*", "poultry_friedbcrumb_withskin*", "fish_battered*",
	"fish_breaded*"
)

# 8. Others
# Generic items to be included: One change I have made from what paper (1) included, is I've removed mashed potato, as this is not a UPF; Artificial sweetener added to coffee (only available in serves/d data), Intake of artificial sweetener added to tea (only available in serves/d data), Intake of artificial sweetener added to cereal (only available in serves/d data), Crisp, Other savoury snack, Vegetarian sausages/burgers, Tofu, Quorn, Other vegetarian alternative, Baked bean, Fried potatoes, Coleslaw
group08 <- c(
	"snack_crisps*", "veg_bakedbeans*", "vegalt_burger*",
	"vegalt_quorn*", "vegalt_tofu*", "veg_coleslaw*",
	"potato_fried*"
)

# 9. Pastry and cakes
# Generic items to be included:Double crust pastry, Single crust pastry, Crumble, Pancake, Scotch pancake, Croissant, Danish pastry, Scone, Doughnut
group09 <- c(
	"double_crust*", "doughnut*", "croissant*",
	"crumble*", "danish_pastry*", "scone*",
	"scone_gf*", "single_crust*", "pancake_blini_chol*",
	"pancake_blini_dontknow*", "pancake_blini_goatsheep*", "pancake_blini_other*",
	"pancake_blini_powdered*", "pancake_blini_riceoatveg*", "pancake_blini_semi*",
	"pancake_blini_skimmed*", "pancake_blini_soya_ca*", "pancake_blini_soya_noca*",
	"pancake_blini_whole*", "pancake_crepe_chol*", "pancake_crepe_dontknow*",
	"pancake_crepe_goatsheep*", "pancake_crepe_other*", "pancake_crepe_powdered*",
	"pancake_crepe_riceoatveg*", "pancake_crepe_semi*", "pancake_crepe_skimmed*",
	"pancake_crepe_soya_ca*", "pancake_crepe_soya_noca*", "pancake_crepe_whole*"
)

# 10. Pizza, soup and ready-to-eat meal
# Generic items to be included:Pizza, Indian snacks, Powdered/instant soup, Canned soup, Snackpot, Low fat cheese spread, Cheese spread
group10 <- c(
	"pizza*", "pizza_gf*", "snackpot*",
	"indian_snack*", "soup_canned_fish*", "soup_canned_meat*",
	"soup_canned_other*", "soup_canned_pasta*", "soup_canned_pulse*",
	"soup_canned_unanswered*", "soup_powder*", "cheese_spread*",
	"cheese_spread_lof*"
)

# 11. Sweets and chocolate
# Generic items to be included:Soya dessert, Fruitcake, Cake, Sponge pudding, Cheesecake, Other dessert, Chocolate bar, White chocolate, Milk chocolate, Dark chocolate, Chocolate-covered raisin, Chocolate sweet, Diet sweets, Sweets, Cereal bar, Other sweets
group11 <- c(
	"fruitcake*", "fruitcake_gf*", "dessert_other*",
	"dessert_soya*", "spongepuds*", "spongepuds_gf*",
	"sweets*", "sweets_diet*", "cake*",
	"cake_gf*", "cerealbar*", "cerealbar_gf*",
	"choc_bar*", "choc_dark*", "choc_milk*",
	"choc_sweets*", "choc_white*", "chocyog_raisin*",
	"cheesecake*", "cheesecake_gf*"
)

# 12. Spreads and sauces
# Generic items to be included: Peanut butter, chocolate/nut spread, Yeast extract, Tomato ketchup, Brown sauce/BBQ sauce, Low fat mayonnaise/low fat salad cream, Mayonnaise/salad cream, Salad dressing, Pesto, Tomato-based sauce, Cheese sauce, White sauce/cream sauce, Gravy, Other spread/sauce/dip
group12 <- c(
	"sauce_ketchup*", "yeast_extract*", "pnutbutter_nutella*",
	"sauce_brown*", "veg_saladmayo*", "mayo*",
	"mayo_lowfat*", "salad_dressing*", "pesto*",
	"sauce_tomato*", "sauce_cheese_chol*", "sauce_cheese_dontknow*",
	"sauce_cheese_goatsheep*", "sauce_cheese_other*", "sauce_cheese_powdered*",
	"sauce_cheese_riceoatveg*", "sauce_cheese_semi*", "sauce_cheese_skimmed*",
	"sauce_cheese_soya_ca*", "sauce_cheese_soya_noca*", "sauce_cheese_whole*",
	"sauce_white_chol*", "sauce_white_dontknow*", "sauce_white_goatsheep*",
	"sauce_white_other*", "sauce_white_powdered*", "sauce_white_riceoatveg*",
	"sauce_white_semi*", "sauce_white_skimmed*", "sauce_white_soya_ca*",
	"sauce_white_soya_noca*", "sauce_white_whole*", "sauce_gravy*",
	"spreadsauce_other*"
)


################################################################################
#5 subgroups + pba grouping
################################################################################

# Total UPFs (g/day) wihtout alc
items_UPF_g_day_noalc <- c(
	"bread_crisp*", "bread_crisp_gf*", "bread_garlic*",
	"bread_large_bap_gf_nonwhite*", "bread_large_bap_gf_unanswered*", "bread_large_bap_gf_white*",
	"bread_large_bap_mixed*", "bread_large_bap_other*", "bread_large_bap_seeded*",
	"bread_large_bap_unanswered*", "bread_large_bap_white*", "bread_large_bap_wholemeal*",
	"bread_naan*", "bread_other*", "bread_other_gf*",
	"bread_roll_gf_nonwhite*", "bread_roll_gf_unanswered*", "bread_roll_gf_white*",
	"bread_roll_mixed*", "bread_roll_other*", "bread_roll_seeded*",
	"bread_roll_unanswered*", "bread_roll_white*", "bread_roll_wholemeal*",
	"bread_sliced_gf_nonwhite*", "bread_sliced_gf_unanswered*", "bread_sliced_gf_white*",
	"bread_sliced_mixed*", "bread_sliced_other*", "bread_sliced_seeded*",
	"bread_sliced_unanswered*", "bread_sliced_white*", "bread_sliced_wholemeal*",
	"cereal_bran*", "cereal_bran_driedfruit*", "cereal_muesli*",
	"cereal_muesli_driedfruit*", "cereal_oatcrunch*", "cereal_oatcrunch_driedfruit*",
	"cereal_other*", "cereal_other_driedfruit*", "cereal_plain*",
	"cereal_plain_driedfruit*", "cereal_sweet*", "cereal_sweet_driedfruit*",
	"cereal_wwheat*", "cereal_wwheat_driedfruit*", "biscuit_choc*",
	"biscuit_choc_gf*", "biscuit_choccov*", "biscuit_choccov_gf*",
	"biscuit_sweet*", "biscuit_sweet_gf*", "snack_cheesybis*",
	"snack_savourybis*", "drink_milkbased*", "yorkshirepud*",
	"icecream*", "dessert_milkbased*", "dessert_milkpuds*",
	"yogurt_fullfat*", "yogurt_lowfat*", "drink_lowcal*",
	"drink_fizzy*", "drink_other*", "drink_squash*",
	"drink_hotchoc*", "drink_hotchoc_milk_chol*", "drink_hotchoc_milk_dontknow*",
	"drink_hotchoc_milk_goatsheep*", "drink_hotchoc_milk_other*", "drink_hotchoc_milk_powdered*",
	"drink_hotchoc_milk_riceoatveg*", "drink_hotchoc_milk_semi*", "drink_hotchoc_milk_skimmed*",
	"drink_hotchoc_milk_soya_ca*", "drink_hotchoc_milk_soya_noca*", "drink_hotchoc_milk_whole*",
	"smoothie_dairy*", "cof_other*", "cof_other_decaf*",
	"brdbag_s_hardmarg_med*", "brdbag_s_hardmarg_thick*", "brdbag_s_hardmarg_thin*",
	"brdcri_s_hardmarg_med*", "brdcri_s_hardmarg_thick*", "brdcri_s_hardmarg_thin*",
	"brdlbp_s_hardmarg_med*", "brdlbp_s_hardmarg_thick*", "brdlbp_s_hardmarg_thin*",
	"brdoth_s_hardmarg_med*", "brdoth_s_hardmarg_thick*", "brdoth_s_hardmarg_thin*",
	"brdrol_s_hardmarg_med*", "brdrol_s_hardmarg_thick*", "brdrol_s_hardmarg_thin*",
	"brdsli_s_hardmarg_med*", "brdsli_s_hardmarg_thick*", "brdsli_s_hardmarg_thin*",
	"oatcak_s_hardmarg_med*", "oatcak_s_hardmarg_thick*", "oatcak_s_hardmarg_thin*",
	"brdbag_s_poly_chol_med0", "brdbag_s_poly_chol_thick0", "brdbag_s_poly_chol_thin0",
	"brdbag_s_poly_dunno_med0", "brdbag_s_poly_dunno_thick0", "brdbag_s_poly_dunno_thin0",
	"brdbag_s_poly_fat_med0", "brdbag_s_poly_fat_thick0", "brdbag_s_poly_fat_thin0",
	"brdbag_s_poly_lowfat_med0", "brdbag_s_poly_lowfat_thick0", "brdbag_s_poly_lowfat_thin0",
	"brdbag_s_poly_vlowfat_med0", "brdbag_s_poly_vlowfat_thick0", "brdbag_s_poly_vlowfat_thin0",
	"brdcri_s_poly_chol_med0", "brdcri_s_poly_chol_thick0", "brdcri_s_poly_chol_thin0",
	"brdcri_s_poly_dunno_med0", "brdcri_s_poly_dunno_thick0", "brdcri_s_poly_dunno_thin0",
	"brdcri_s_poly_fat_med0", "brdcri_s_poly_fat_thick0", "brdcri_s_poly_fat_thin0",
	"brdcri_s_poly_lowfat_med0", "brdcri_s_poly_lowfat_thick0", "brdcri_s_poly_lowfat_thin0",
	"brdcri_s_poly_vlowfat_med0", "brdcri_s_poly_vlowfat_thick0", "brdcri_s_poly_vlowfat_thin0",
	"brdlbp_s_poly_chol_med0", "brdlbp_s_poly_chol_thick0", "brdlbp_s_poly_chol_thin0",
	"brdlbp_s_poly_dunno_med0", "brdlbp_s_poly_dunno_thick0", "brdlbp_s_poly_dunno_thin0",
	"brdlbp_s_poly_fat_med0", "brdlbp_s_poly_fat_thick0", "brdlbp_s_poly_fat_thin0",
	"brdlbp_s_poly_lowfat_med0", "brdlbp_s_poly_lowfat_thick0", "brdlbp_s_poly_lowfat_thin0",
	"brdlbp_s_poly_vlowfat_med0", "brdlbp_s_poly_vlowfat_thick0", "brdlbp_s_poly_vlowfat_thin0",
	"brdoth_s_poly_chol_med0", "brdoth_s_poly_chol_thick0", "brdoth_s_poly_chol_thin0",
	"brdoth_s_poly_dunno_med0", "brdoth_s_poly_dunno_thick0", "brdoth_s_poly_dunno_thin0",
	"brdoth_s_poly_fat_med0", "brdoth_s_poly_fat_thick0", "brdoth_s_poly_fat_thin0",
	"brdoth_s_poly_lowfat_med0", "brdoth_s_poly_lowfat_thick0", "brdoth_s_poly_lowfat_thin0",
	"brdoth_s_poly_vlowfat_med0", "brdoth_s_poly_vlowfat_thick0", "brdoth_s_poly_vlowfat_thin0",
	"brdrol_s_poly_chol_med0", "brdrol_s_poly_chol_thick0", "brdrol_s_poly_chol_thin0",
	"brdrol_s_poly_dunno_med0", "brdrol_s_poly_dunno_thick0", "brdrol_s_poly_dunno_thin0",
	"brdrol_s_poly_fat_med0", "brdrol_s_poly_fat_thick0", "brdrol_s_poly_fat_thin0",
	"brdrol_s_poly_lowfat_med0", "brdrol_s_poly_lowfat_thick0", "brdrol_s_poly_lowfat_thin0",
	"brdrol_s_poly_vlowfat_med0", "brdrol_s_poly_vlowfat_thick0", "brdrol_s_poly_vlowfat_thin0",
	"brdsli_s_poly_chol_med0", "brdsli_s_poly_chol_thick0", "brdsli_s_poly_chol_thin0",
	"brdsli_s_poly_dunno_med0", "brdsli_s_poly_dunno_thick0", "brdsli_s_poly_dunno_thin0",
	"brdsli_s_poly_fat_med0", "brdsli_s_poly_fat_thick0", "brdsli_s_poly_fat_thin0",
	"brdsli_s_poly_lowfat_med0", "brdsli_s_poly_lowfat_thick0", "brdsli_s_poly_lowfat_thin0",
	"brdsli_s_poly_vlowfat_med0", "brdsli_s_poly_vlowfat_thick0", "brdsli_s_poly_vlowfat_thin0",
	"oatcak_s_poly_chol_med0", "oatcak_s_poly_chol_thick0", "oatcak_s_poly_chol_thin0",
	"oatcak_s_poly_dunno_med0", "oatcak_s_poly_dunno_thick0", "oatcak_s_poly_dunno_thin0",
	"oatcak_s_poly_fat_med0", "oatcak_s_poly_fat_thick0", "oatcak_s_poly_fat_thin0",
	"oatcak_s_poly_lowfat_med0", "oatcak_s_poly_lowfat_thick0", "oatcak_s_poly_lowfat_thin0",
	"oatcak_s_poly_vlowfat_med0", "oatcak_s_poly_vlowfat_thick0", "oatcak_s_poly_vlowfat_thin0",
	"brdbag_s_soya_chol_med0", "brdbag_s_soya_chol_thick0", "brdbag_s_soya_chol_thin0",
	"brdbag_s_soya_dunno_med0", "brdbag_s_soya_dunno_thick0", "brdbag_s_soya_dunno_thin0",
	"brdbag_s_soya_fat_med0", "brdbag_s_soya_fat_thick0", "brdbag_s_soya_fat_thin0",
	"brdbag_s_soya_lowfat_med0", "brdbag_s_soya_lowfat_thick0", "brdbag_s_soya_lowfat_thin0",
	"brdbag_s_soya_vlowfat_med0", "brdbag_s_soya_vlowfat_thick0", "brdbag_s_soya_vlowfat_thin0",
	"brdcri_s_soya_chol_med0", "brdcri_s_soya_chol_thick0", "brdcri_s_soya_chol_thin0",
	"brdcri_s_soya_dunno_med0", "brdcri_s_soya_dunno_thick0", "brdcri_s_soya_dunno_thin0",
	"brdcri_s_soya_fat_med0", "brdcri_s_soya_fat_thick0", "brdcri_s_soya_fat_thin0",
	"brdcri_s_soya_lowfat_med0", "brdcri_s_soya_lowfat_thick0", "brdcri_s_soya_lowfat_thin0",
	"brdcri_s_soya_vlowfat_med0", "brdcri_s_soya_vlowfat_thick0", "brdcri_s_soya_vlowfat_thin0",
	"brdlbp_s_soya_chol_med0", "brdlbp_s_soya_chol_thick0", "brdlbp_s_soya_chol_thin0",
	"brdlbp_s_soya_dunno_med0", "brdlbp_s_soya_dunno_thick0", "brdlbp_s_soya_dunno_thin0",
	"brdlbp_s_soya_fat_med0", "brdlbp_s_soya_fat_thick0", "brdlbp_s_soya_fat_thin0",
	"brdlbp_s_soya_lowfat_med0", "brdlbp_s_soya_lowfat_thick0", "brdlbp_s_soya_lowfat_thin0",
	"brdlbp_s_soya_vlowfat_med0", "brdlbp_s_soya_vlowfat_thick0", "brdlbp_s_soya_vlowfat_thin0",
	"brdoth_s_soya_chol_med0", "brdoth_s_soya_chol_thick0", "brdoth_s_soya_chol_thin0",
	"brdoth_s_soya_dunno_med0", "brdoth_s_soya_dunno_thick0", "brdoth_s_soya_dunno_thin0",
	"brdoth_s_soya_fat_med0", "brdoth_s_soya_fat_thick0", "brdoth_s_soya_fat_thin0",
	"brdoth_s_soya_lowfat_med0", "brdoth_s_soya_lowfat_thick0", "brdoth_s_soya_lowfat_thin0",
	"brdoth_s_soya_vlowfat_med0", "brdoth_s_soya_vlowfat_thick0", "brdoth_s_soya_vlowfat_thin0",
	"brdrol_s_soya_chol_med0", "brdrol_s_soya_chol_thick0", "brdrol_s_soya_chol_thin0",
	"brdrol_s_soya_dunno_med0", "brdrol_s_soya_dunno_thick0", "brdrol_s_soya_dunno_thin0",
	"brdrol_s_soya_fat_med0", "brdrol_s_soya_fat_thick0", "brdrol_s_soya_fat_thin0",
	"brdrol_s_soya_lowfat_med0", "brdrol_s_soya_lowfat_thick0", "brdrol_s_soya_lowfat_thin0",
	"brdrol_s_soya_vlowfat_med0", "brdrol_s_soya_vlowfat_thick0", "brdrol_s_soya_vlowfat_thin0",
	"brdsli_s_soya_chol_med0", "brdsli_s_soya_chol_thick0", "brdsli_s_soya_chol_thin0",
	"brdsli_s_soya_dunno_med0", "brdsli_s_soya_dunno_thick0", "brdsli_s_soya_dunno_thin0",
	"brdsli_s_soya_fat_med0", "brdsli_s_soya_fat_thick0", "brdsli_s_soya_fat_thin0",
	"brdsli_s_soya_lowfat_med0", "brdsli_s_soya_lowfat_thick0", "brdsli_s_soya_lowfat_thin0",
	"brdsli_s_soya_vlowfat_med0", "brdsli_s_soya_vlowfat_thick0", "brdsli_s_soya_vlowfat_thin0",
	"oatcak_s_soya_chol_med0", "oatcak_s_soya_chol_thick0", "oatcak_s_soya_chol_thin0",
	"oatcak_s_soya_dunno_med0", "oatcak_s_soya_dunno_thick0", "oatcak_s_soya_dunno_thin0",
	"oatcak_s_soya_fat_med0", "oatcak_s_soya_fat_thick0", "oatcak_s_soya_fat_thin0",
	"oatcak_s_soya_lowfat_med0", "oatcak_s_soya_lowfat_thick0", "oatcak_s_soya_lowfat_thin0",
	"oatcak_s_soya_vlowfat_med0", "oatcak_s_soya_vlowfat_thick0", "oatcak_s_soya_vlowfat_thin0",
	"potato_boil_marg*", "meat_sausage*", "meat_ham_nofat*",
	"meat_liverpate*", "poultry_friedbcrumb_noskin*", "poultry_friedbcrumb_withskin*",
	"fish_battered*", "fish_breaded*", "snack_crisps*",
	"veg_bakedbeans*", "vegalt_burger*", "vegalt_quorn*",
	"vegalt_tofu*", "veg_coleslaw*", "potato_fried*",
	"double_crust*", "doughnut*", "croissant*",
	"crumble*", "danish_pastry*", "scone*",
	"scone_gf*", "single_crust*", "pancake_blini_chol*",
	"pancake_blini_dontknow*", "pancake_blini_goatsheep*", "pancake_blini_other*",
	"pancake_blini_powdered*", "pancake_blini_riceoatveg*", "pancake_blini_semi*",
	"pancake_blini_skimmed*", "pancake_blini_soya_ca*", "pancake_blini_soya_noca*",
	"pancake_blini_whole*", "pancake_crepe_chol*", "pancake_crepe_dontknow*",
	"pancake_crepe_goatsheep*", "pancake_crepe_other*", "pancake_crepe_powdered*",
	"pancake_crepe_riceoatveg*", "pancake_crepe_semi*", "pancake_crepe_skimmed*",
	"pancake_crepe_soya_ca*", "pancake_crepe_soya_noca*", "pancake_crepe_whole*",
	"pizza*", "pizza_gf*", "snackpot*",
	"indian_snack*", "soup_canned_fish*", "soup_canned_meat*",
	"soup_canned_other*", "soup_canned_pasta*", "soup_canned_pulse*",
	"soup_canned_unanswered*", "soup_powder*", "cheese_spread*",
	"cheese_spread_lof*", "fruitcake*", "fruitcake_gf*",
	"dessert_other*", "dessert_soya*", "spongepuds*",
	"spongepuds_gf*", "sweets*", "sweets_diet*",
	"cake*", "cake_gf*", "cerealbar*",
	"cerealbar_gf*", "choc_bar*", "choc_dark*",
	"choc_milk*", "choc_sweets*", "choc_white*",
	"chocyog_raisin*", "cheesecake*", "cheesecake_gf*",
	"sauce_ketchup*", "yeast_extract*", "pnutbutter_nutella*",
	"sauce_brown*", "veg_saladmayo*", "mayo*",
	"mayo_lowfat*", "salad_dressing*", "pesto*",
	"sauce_tomato*", "sauce_cheese_chol*", "sauce_cheese_dontknow*",
	"sauce_cheese_goatsheep*", "sauce_cheese_other*", "sauce_cheese_powdered*",
	"sauce_cheese_riceoatveg*", "sauce_cheese_semi*", "sauce_cheese_skimmed*",
	"sauce_cheese_soya_ca*", "sauce_cheese_soya_noca*", "sauce_cheese_whole*",
	"sauce_white_chol*", "sauce_white_dontknow*", "sauce_white_goatsheep*",
	"sauce_white_other*", "sauce_white_powdered*", "sauce_white_riceoatveg*",
	"sauce_white_semi*", "sauce_white_skimmed*", "sauce_white_soya_ca*",
	"sauce_white_soya_noca*", "sauce_white_whole*", "sauce_gravy*",
	"spreadsauce_other*"
)
df$UPF_g_day_noalc <- per_day(df, sum_items(df, items_UPF_g_day_noalc))

#Beverages without alc
items_UPF_beverages_g_day_noalc <- c(
	"drink_lowcal*", "drink_fizzy*", "drink_other*",
	"drink_squash*", "drink_hotchoc*", "drink_hotchoc_milk_chol*",
	"drink_hotchoc_milk_dontknow*", "drink_hotchoc_milk_goatsheep*", "drink_hotchoc_milk_other*",
	"drink_hotchoc_milk_powdered*", "drink_hotchoc_milk_riceoatveg*", "drink_hotchoc_milk_semi*",
	"drink_hotchoc_milk_skimmed*", "drink_hotchoc_milk_soya_ca*", "drink_hotchoc_milk_soya_noca*",
	"drink_hotchoc_milk_whole*", "smoothie_dairy*", "cof_other*",
	"cof_other_decaf*"
)
df$UPF_beverages_g_day_noalc <- per_day(df, sum_items(df, items_UPF_beverages_g_day_noalc))


#animal products with cheese products
items_UPF_animalp_g_day <- c(
	"cheese_spread*", "cheese_spread_lof*", "sauce_cheese_semi*",
	"sauce_cheese_whole*", "sauce_cheese_skimmed*", "sauce_cheese_chol*",
	"sauce_cheese_dontknow*", "sauce_cheese_goatsheep*", "sauce_cheese_other*",
	"sauce_cheese_powdered*", "meat_sausage*", "meat_ham_nofat*",
	"meat_liverpate*", "poultry_friedbcrumb_noskin*", "poultry_friedbcrumb_withskin*",
	"fish_battered*", "fish_breaded*"
)
df$UPF_animalp_g_day <- per_day(df, sum_items(df, items_UPF_animalp_g_day))

#alternative definiton of animal products , only include meats (initial group07)
items_UPF_animalp2_g_day <- c(
	"meat_sausage*", "meat_ham_nofat*", "meat_liverpate*",
	"poultry_friedbcrumb_noskin*", "poultry_friedbcrumb_withskin*", "fish_battered*",
	"fish_breaded*"
)
df$UPF_animalp2_g_day <- per_day(df, sum_items(df, items_UPF_animalp2_g_day))

#sweets
items_UPF_sweets_g_day <- c(
	"biscuit_choc*", "biscuit_choc_gf*", "biscuit_choccov*",
	"biscuit_choccov_gf*", "biscuit_sweet*", "biscuit_sweet_gf*",
	"snack_cheesybis*", "snack_savourybis*", "drink_milkbased*",
	"yorkshirepud*", "icecream*", "dessert_milkbased*",
	"dessert_milkpuds*", "yogurt_fullfat*", "yogurt_lowfat*",
	"double_crust*", "doughnut*", "croissant*",
	"crumble*", "danish_pastry*", "scone*",
	"scone_gf*", "single_crust*", "pancake_blini_chol*",
	"pancake_blini_dontknow*", "pancake_blini_goatsheep*", "pancake_blini_other*",
	"pancake_blini_powdered*", "pancake_blini_riceoatveg*", "pancake_blini_semi*",
	"pancake_blini_skimmed*", "pancake_blini_soya_ca*", "pancake_blini_soya_noca*",
	"pancake_blini_whole*", "pancake_crepe_chol*", "pancake_crepe_dontknow*",
	"pancake_crepe_goatsheep*", "pancake_crepe_other*", "pancake_crepe_powdered*",
	"pancake_crepe_riceoatveg*", "pancake_crepe_semi*", "pancake_crepe_skimmed*",
	"pancake_crepe_soya_ca*", "pancake_crepe_soya_noca*", "pancake_crepe_whole*",
	"fruitcake*", "fruitcake_gf*", "dessert_other*",
	"dessert_soya*", "spongepuds*", "spongepuds_gf*",
	"sweets*", "sweets_diet*", "cake*",
	"cake_gf*", "cerealbar*", "cerealbar_gf*",
	"choc_bar*", "choc_dark*", "choc_milk*",
	"choc_sweets*", "choc_white*", "chocyog_raisin*",
	"cheesecake*", "cheesecake_gf*"
)
df$UPF_sweets_g_day <- per_day(df, sum_items(df, items_UPF_sweets_g_day))

#Bread&Cereals
items_UPF_bc_g_day <- c(
	"bread_crisp*", "bread_crisp_gf*", "bread_garlic*",
	"bread_large_bap_gf_nonwhite*", "bread_large_bap_gf_unanswered*", "bread_large_bap_gf_white*",
	"bread_large_bap_mixed*", "bread_large_bap_other*", "bread_large_bap_seeded*",
	"bread_large_bap_unanswered*", "bread_large_bap_white*", "bread_large_bap_wholemeal*",
	"bread_naan*", "bread_other*", "bread_other_gf*",
	"bread_roll_gf_nonwhite*", "bread_roll_gf_unanswered*", "bread_roll_gf_white*",
	"bread_roll_mixed*", "bread_roll_other*", "bread_roll_seeded*",
	"bread_roll_unanswered*", "bread_roll_white*", "bread_roll_wholemeal*",
	"bread_sliced_gf_nonwhite*", "bread_sliced_gf_unanswered*", "bread_sliced_gf_white*",
	"bread_sliced_mixed*", "bread_sliced_other*", "bread_sliced_seeded*",
	"bread_sliced_unanswered*", "bread_sliced_white*", "bread_sliced_wholemeal*",
	"cereal_bran*", "cereal_bran_driedfruit*", "cereal_muesli*",
	"cereal_muesli_driedfruit*", "cereal_oatcrunch*", "cereal_oatcrunch_driedfruit*",
	"cereal_other*", "cereal_other_driedfruit*", "cereal_plain*",
	"cereal_plain_driedfruit*", "cereal_sweet*", "cereal_sweet_driedfruit*",
	"cereal_wwheat*", "cereal_wwheat_driedfruit*"
)
df$UPF_bc_g_day <- per_day(df, sum_items(df, items_UPF_bc_g_day))

#breads (same as Group01)
items_UPF_breads_g_day <- c(
	"bread_crisp*", "bread_crisp_gf*", "bread_garlic*",
	"bread_large_bap_gf_nonwhite*", "bread_large_bap_gf_unanswered*", "bread_large_bap_gf_white*",
	"bread_large_bap_mixed*", "bread_large_bap_other*", "bread_large_bap_seeded*",
	"bread_large_bap_unanswered*", "bread_large_bap_white*", "bread_large_bap_wholemeal*",
	"bread_naan*", "bread_other*", "bread_other_gf*",
	"bread_roll_gf_nonwhite*", "bread_roll_gf_unanswered*", "bread_roll_gf_white*",
	"bread_roll_mixed*", "bread_roll_other*", "bread_roll_seeded*",
	"bread_roll_unanswered*", "bread_roll_white*", "bread_roll_wholemeal*",
	"bread_sliced_gf_nonwhite*", "bread_sliced_gf_unanswered*", "bread_sliced_gf_white*",
	"bread_sliced_mixed*", "bread_sliced_other*", "bread_sliced_seeded*",
	"bread_sliced_unanswered*", "bread_sliced_white*", "bread_sliced_wholemeal*"
)
df$UPF_breads_g_day <- per_day(df, sum_items(df, items_UPF_breads_g_day))

#Others = PB+ Alysha others whitout PB + Margarine +Pizza, soup and ready-to-eat meal + spread and sauces
items_UPF_other_g_day <- c(
	"vegalt_burger*", "vegalt_quorn*", "vegalt_tofu*",
	"brdbag_s_hardmarg_med*", "brdbag_s_hardmarg_thick*", "brdbag_s_hardmarg_thin*",
	"brdcri_s_hardmarg_med*", "brdcri_s_hardmarg_thick*", "brdcri_s_hardmarg_thin*",
	"brdlbp_s_hardmarg_med*", "brdlbp_s_hardmarg_thick*", "brdlbp_s_hardmarg_thin*",
	"brdoth_s_hardmarg_med*", "brdoth_s_hardmarg_thick*", "brdoth_s_hardmarg_thin*",
	"brdrol_s_hardmarg_med*", "brdrol_s_hardmarg_thick*", "brdrol_s_hardmarg_thin*",
	"brdsli_s_hardmarg_med*", "brdsli_s_hardmarg_thick*", "brdsli_s_hardmarg_thin*",
	"oatcak_s_hardmarg_med*", "oatcak_s_hardmarg_thick*", "oatcak_s_hardmarg_thin*",
	"brdbag_s_poly_chol_med0", "brdbag_s_poly_chol_thick0", "brdbag_s_poly_chol_thin0",
	"brdbag_s_poly_dunno_med0", "brdbag_s_poly_dunno_thick0", "brdbag_s_poly_dunno_thin0",
	"brdbag_s_poly_fat_med0", "brdbag_s_poly_fat_thick0", "brdbag_s_poly_fat_thin0",
	"brdbag_s_poly_lowfat_med0", "brdbag_s_poly_lowfat_thick0", "brdbag_s_poly_lowfat_thin0",
	"brdbag_s_poly_vlowfat_med0", "brdbag_s_poly_vlowfat_thick0", "brdbag_s_poly_vlowfat_thin0",
	"brdcri_s_poly_chol_med0", "brdcri_s_poly_chol_thick0", "brdcri_s_poly_chol_thin0",
	"brdcri_s_poly_dunno_med0", "brdcri_s_poly_dunno_thick0", "brdcri_s_poly_dunno_thin0",
	"brdcri_s_poly_fat_med0", "brdcri_s_poly_fat_thick0", "brdcri_s_poly_fat_thin0",
	"brdcri_s_poly_lowfat_med0", "brdcri_s_poly_lowfat_thick0", "brdcri_s_poly_lowfat_thin0",
	"brdcri_s_poly_vlowfat_med0", "brdcri_s_poly_vlowfat_thick0", "brdcri_s_poly_vlowfat_thin0",
	"brdlbp_s_poly_chol_med0", "brdlbp_s_poly_chol_thick0", "brdlbp_s_poly_chol_thin0",
	"brdlbp_s_poly_dunno_med0", "brdlbp_s_poly_dunno_thick0", "brdlbp_s_poly_dunno_thin0",
	"brdlbp_s_poly_fat_med0", "brdlbp_s_poly_fat_thick0", "brdlbp_s_poly_fat_thin0",
	"brdlbp_s_poly_lowfat_med0", "brdlbp_s_poly_lowfat_thick0", "brdlbp_s_poly_lowfat_thin0",
	"brdlbp_s_poly_vlowfat_med0", "brdlbp_s_poly_vlowfat_thick0", "brdlbp_s_poly_vlowfat_thin0",
	"brdoth_s_poly_chol_med0", "brdoth_s_poly_chol_thick0", "brdoth_s_poly_chol_thin0",
	"brdoth_s_poly_dunno_med0", "brdoth_s_poly_dunno_thick0", "brdoth_s_poly_dunno_thin0",
	"brdoth_s_poly_fat_med0", "brdoth_s_poly_fat_thick0", "brdoth_s_poly_fat_thin0",
	"brdoth_s_poly_lowfat_med0", "brdoth_s_poly_lowfat_thick0", "brdoth_s_poly_lowfat_thin0",
	"brdoth_s_poly_vlowfat_med0", "brdoth_s_poly_vlowfat_thick0", "brdoth_s_poly_vlowfat_thin0",
	"brdrol_s_poly_chol_med0", "brdrol_s_poly_chol_thick0", "brdrol_s_poly_chol_thin0",
	"brdrol_s_poly_dunno_med0", "brdrol_s_poly_dunno_thick0", "brdrol_s_poly_dunno_thin0",
	"brdrol_s_poly_fat_med0", "brdrol_s_poly_fat_thick0", "brdrol_s_poly_fat_thin0",
	"brdrol_s_poly_lowfat_med0", "brdrol_s_poly_lowfat_thick0", "brdrol_s_poly_lowfat_thin0",
	"brdrol_s_poly_vlowfat_med0", "brdrol_s_poly_vlowfat_thick0", "brdrol_s_poly_vlowfat_thin0",
	"brdsli_s_poly_chol_med0", "brdsli_s_poly_chol_thick0", "brdsli_s_poly_chol_thin0",
	"brdsli_s_poly_dunno_med0", "brdsli_s_poly_dunno_thick0", "brdsli_s_poly_dunno_thin0",
	"brdsli_s_poly_fat_med0", "brdsli_s_poly_fat_thick0", "brdsli_s_poly_fat_thin0",
	"brdsli_s_poly_lowfat_med0", "brdsli_s_poly_lowfat_thick0", "brdsli_s_poly_lowfat_thin0",
	"brdsli_s_poly_vlowfat_med0", "brdsli_s_poly_vlowfat_thick0", "brdsli_s_poly_vlowfat_thin0",
	"oatcak_s_poly_chol_med0", "oatcak_s_poly_chol_thick0", "oatcak_s_poly_chol_thin0",
	"oatcak_s_poly_dunno_med0", "oatcak_s_poly_dunno_thick0", "oatcak_s_poly_dunno_thin0",
	"oatcak_s_poly_fat_med0", "oatcak_s_poly_fat_thick0", "oatcak_s_poly_fat_thin0",
	"oatcak_s_poly_lowfat_med0", "oatcak_s_poly_lowfat_thick0", "oatcak_s_poly_lowfat_thin0",
	"oatcak_s_poly_vlowfat_med0", "oatcak_s_poly_vlowfat_thick0", "oatcak_s_poly_vlowfat_thin0",
	"brdbag_s_soya_chol_med0", "brdbag_s_soya_chol_thick0", "brdbag_s_soya_chol_thin0",
	"brdbag_s_soya_dunno_med0", "brdbag_s_soya_dunno_thick0", "brdbag_s_soya_dunno_thin0",
	"brdbag_s_soya_fat_med0", "brdbag_s_soya_fat_thick0", "brdbag_s_soya_fat_thin0",
	"brdbag_s_soya_lowfat_med0", "brdbag_s_soya_lowfat_thick0", "brdbag_s_soya_lowfat_thin0",
	"brdbag_s_soya_vlowfat_med0", "brdbag_s_soya_vlowfat_thick0", "brdbag_s_soya_vlowfat_thin0",
	"brdcri_s_soya_chol_med0", "brdcri_s_soya_chol_thick0", "brdcri_s_soya_chol_thin0",
	"brdcri_s_soya_dunno_med0", "brdcri_s_soya_dunno_thick0", "brdcri_s_soya_dunno_thin0",
	"brdcri_s_soya_fat_med0", "brdcri_s_soya_fat_thick0", "brdcri_s_soya_fat_thin0",
	"brdcri_s_soya_lowfat_med0", "brdcri_s_soya_lowfat_thick0", "brdcri_s_soya_lowfat_thin0",
	"brdcri_s_soya_vlowfat_med0", "brdcri_s_soya_vlowfat_thick0", "brdcri_s_soya_vlowfat_thin0",
	"brdlbp_s_soya_chol_med0", "brdlbp_s_soya_chol_thick0", "brdlbp_s_soya_chol_thin0",
	"brdlbp_s_soya_dunno_med0", "brdlbp_s_soya_dunno_thick0", "brdlbp_s_soya_dunno_thin0",
	"brdlbp_s_soya_fat_med0", "brdlbp_s_soya_fat_thick0", "brdlbp_s_soya_fat_thin0",
	"brdlbp_s_soya_lowfat_med0", "brdlbp_s_soya_lowfat_thick0", "brdlbp_s_soya_lowfat_thin0",
	"brdlbp_s_soya_vlowfat_med0", "brdlbp_s_soya_vlowfat_thick0", "brdlbp_s_soya_vlowfat_thin0",
	"brdoth_s_soya_chol_med0", "brdoth_s_soya_chol_thick0", "brdoth_s_soya_chol_thin0",
	"brdoth_s_soya_dunno_med0", "brdoth_s_soya_dunno_thick0", "brdoth_s_soya_dunno_thin0",
	"brdoth_s_soya_fat_med0", "brdoth_s_soya_fat_thick0", "brdoth_s_soya_fat_thin0",
	"brdoth_s_soya_lowfat_med0", "brdoth_s_soya_lowfat_thick0", "brdoth_s_soya_lowfat_thin0",
	"brdoth_s_soya_vlowfat_med0", "brdoth_s_soya_vlowfat_thick0", "brdoth_s_soya_vlowfat_thin0",
	"brdrol_s_soya_chol_med0", "brdrol_s_soya_chol_thick0", "brdrol_s_soya_chol_thin0",
	"brdrol_s_soya_dunno_med0", "brdrol_s_soya_dunno_thick0", "brdrol_s_soya_dunno_thin0",
	"brdrol_s_soya_fat_med0", "brdrol_s_soya_fat_thick0", "brdrol_s_soya_fat_thin0",
	"brdrol_s_soya_lowfat_med0", "brdrol_s_soya_lowfat_thick0", "brdrol_s_soya_lowfat_thin0",
	"brdrol_s_soya_vlowfat_med0", "brdrol_s_soya_vlowfat_thick0", "brdrol_s_soya_vlowfat_thin0",
	"brdsli_s_soya_chol_med0", "brdsli_s_soya_chol_thick0", "brdsli_s_soya_chol_thin0",
	"brdsli_s_soya_dunno_med0", "brdsli_s_soya_dunno_thick0", "brdsli_s_soya_dunno_thin0",
	"brdsli_s_soya_fat_med0", "brdsli_s_soya_fat_thick0", "brdsli_s_soya_fat_thin0",
	"brdsli_s_soya_lowfat_med0", "brdsli_s_soya_lowfat_thick0", "brdsli_s_soya_lowfat_thin0",
	"brdsli_s_soya_vlowfat_med0", "brdsli_s_soya_vlowfat_thick0", "brdsli_s_soya_vlowfat_thin0",
	"oatcak_s_soya_chol_med0", "oatcak_s_soya_chol_thick0", "oatcak_s_soya_chol_thin0",
	"oatcak_s_soya_dunno_med0", "oatcak_s_soya_dunno_thick0", "oatcak_s_soya_dunno_thin0",
	"oatcak_s_soya_fat_med0", "oatcak_s_soya_fat_thick0", "oatcak_s_soya_fat_thin0",
	"oatcak_s_soya_lowfat_med0", "oatcak_s_soya_lowfat_thick0", "oatcak_s_soya_lowfat_thin0",
	"oatcak_s_soya_vlowfat_med0", "oatcak_s_soya_vlowfat_thick0", "oatcak_s_soya_vlowfat_thin0",
	"potato_boil_marg*", "snack_crisps*", "veg_bakedbeans*",
	"veg_coleslaw*", "potato_fried*", "pizza*",
	"pizza_gf*", "snackpot*", "indian_snack*",
	"soup_canned_fish*", "soup_canned_meat*", "soup_canned_other*",
	"soup_canned_pasta*", "soup_canned_pulse*", "soup_canned_unanswered*",
	"soup_powder*", "cheese_spread*", "cheese_spread_lof*",
	"sauce_ketchup*", "yeast_extract*", "pnutbutter_nutella*",
	"sauce_brown*", "veg_saladmayo*", "mayo*",
	"mayo_lowfat*", "salad_dressing*", "pesto*",
	"sauce_tomato*", "sauce_cheese_chol*", "sauce_cheese_dontknow*",
	"sauce_cheese_goatsheep*", "sauce_cheese_other*", "sauce_cheese_powdered*",
	"sauce_cheese_riceoatveg*", "sauce_cheese_semi*", "sauce_cheese_skimmed*",
	"sauce_cheese_soya_ca*", "sauce_cheese_soya_noca*", "sauce_cheese_whole*",
	"sauce_white_chol*", "sauce_white_dontknow*", "sauce_white_goatsheep*",
	"sauce_white_other*", "sauce_white_powdered*", "sauce_white_riceoatveg*",
	"sauce_white_semi*", "sauce_white_skimmed*", "sauce_white_soya_ca*",
	"sauce_white_soya_noca*", "sauce_white_whole*", "sauce_gravy*",
	"spreadsauce_other*"
)
df$UPF_other_g_day <- per_day(df, sum_items(df, items_UPF_other_g_day))

# PBA
items_UPF_PBA_g_day <- c(
	"vegalt_burger*", "vegalt_quorn*", "vegalt_tofu*",
	"sauce_cheese_riceoatveg*", "sauce_cheese_soya_ca*", "sauce_cheese_soya_noca*",
	"sauce_white_soya_ca*", "sauce_white_soya_noca*", "sauce_white_riceoatveg*"
)
df$UPF_PBA_g_day <- per_day(df, sum_items(df, items_UPF_PBA_g_day))

# others 2.0,contains sweets, not PBA
items_UPF_otherv2_g_day <- c(
	"biscuit_choc*", "biscuit_choc_gf*", "biscuit_choccov*",
	"biscuit_choccov_gf*", "biscuit_sweet*", "biscuit_sweet_gf*",
	"snack_cheesybis*", "snack_savourybis*", "drink_milkbased*",
	"yorkshirepud*", "icecream*", "dessert_milkbased*",
	"dessert_milkpuds*", "yogurt_fullfat*", "yogurt_lowfat*",
	"double_crust*", "doughnut*", "croissant*",
	"crumble*", "danish_pastry*", "scone*",
	"scone_gf*", "single_crust*", "pancake_blini_chol*",
	"pancake_blini_dontknow*", "pancake_blini_goatsheep*", "pancake_blini_other*",
	"pancake_blini_powdered*", "pancake_blini_riceoatveg*", "pancake_blini_semi*",
	"pancake_blini_skimmed*", "pancake_blini_soya_ca*", "pancake_blini_soya_noca*",
	"pancake_blini_whole*", "pancake_crepe_chol*", "pancake_crepe_dontknow*",
	"pancake_crepe_goatsheep*", "pancake_crepe_other*", "pancake_crepe_powdered*",
	"pancake_crepe_riceoatveg*", "pancake_crepe_semi*", "pancake_crepe_skimmed*",
	"pancake_crepe_soya_ca*", "pancake_crepe_soya_noca*", "pancake_crepe_whole*",
	"fruitcake*", "fruitcake_gf*", "dessert_other*",
	"dessert_soya*", "spongepuds*", "spongepuds_gf*",
	"sweets*", "sweets_diet*", "cake*",
	"cake_gf*", "cerealbar*", "cerealbar_gf*",
	"choc_bar*", "choc_dark*", "choc_milk*",
	"choc_sweets*", "choc_white*", "chocyog_raisin*",
	"cheesecake*", "cheesecake_gf*", "brdbag_s_hardmarg_med*",
	"brdbag_s_hardmarg_thick*", "brdbag_s_hardmarg_thin*", "brdcri_s_hardmarg_med*",
	"brdcri_s_hardmarg_thick*", "brdcri_s_hardmarg_thin*", "brdlbp_s_hardmarg_med*",
	"brdlbp_s_hardmarg_thick*", "brdlbp_s_hardmarg_thin*", "brdoth_s_hardmarg_med*",
	"brdoth_s_hardmarg_thick*", "brdoth_s_hardmarg_thin*", "brdrol_s_hardmarg_med*",
	"brdrol_s_hardmarg_thick*", "brdrol_s_hardmarg_thin*", "brdsli_s_hardmarg_med*",
	"brdsli_s_hardmarg_thick*", "brdsli_s_hardmarg_thin*", "oatcak_s_hardmarg_med*",
	"oatcak_s_hardmarg_thick*", "oatcak_s_hardmarg_thin*", "brdbag_s_poly_chol_med0",
	"brdbag_s_poly_chol_thick0", "brdbag_s_poly_chol_thin0", "brdbag_s_poly_dunno_med0",
	"brdbag_s_poly_dunno_thick0", "brdbag_s_poly_dunno_thin0", "brdbag_s_poly_fat_med0",
	"brdbag_s_poly_fat_thick0", "brdbag_s_poly_fat_thin0", "brdbag_s_poly_lowfat_med0",
	"brdbag_s_poly_lowfat_thick0", "brdbag_s_poly_lowfat_thin0", "brdbag_s_poly_vlowfat_med0",
	"brdbag_s_poly_vlowfat_thick0", "brdbag_s_poly_vlowfat_thin0", "brdcri_s_poly_chol_med0",
	"brdcri_s_poly_chol_thick0", "brdcri_s_poly_chol_thin0", "brdcri_s_poly_dunno_med0",
	"brdcri_s_poly_dunno_thick0", "brdcri_s_poly_dunno_thin0", "brdcri_s_poly_fat_med0",
	"brdcri_s_poly_fat_thick0", "brdcri_s_poly_fat_thin0", "brdcri_s_poly_lowfat_med0",
	"brdcri_s_poly_lowfat_thick0", "brdcri_s_poly_lowfat_thin0", "brdcri_s_poly_vlowfat_med0",
	"brdcri_s_poly_vlowfat_thick0", "brdcri_s_poly_vlowfat_thin0", "brdlbp_s_poly_chol_med0",
	"brdlbp_s_poly_chol_thick0", "brdlbp_s_poly_chol_thin0", "brdlbp_s_poly_dunno_med0",
	"brdlbp_s_poly_dunno_thick0", "brdlbp_s_poly_dunno_thin0", "brdlbp_s_poly_fat_med0",
	"brdlbp_s_poly_fat_thick0", "brdlbp_s_poly_fat_thin0", "brdlbp_s_poly_lowfat_med0",
	"brdlbp_s_poly_lowfat_thick0", "brdlbp_s_poly_lowfat_thin0", "brdlbp_s_poly_vlowfat_med0",
	"brdlbp_s_poly_vlowfat_thick0", "brdlbp_s_poly_vlowfat_thin0", "brdoth_s_poly_chol_med0",
	"brdoth_s_poly_chol_thick0", "brdoth_s_poly_chol_thin0", "brdoth_s_poly_dunno_med0",
	"brdoth_s_poly_dunno_thick0", "brdoth_s_poly_dunno_thin0", "brdoth_s_poly_fat_med0",
	"brdoth_s_poly_fat_thick0", "brdoth_s_poly_fat_thin0", "brdoth_s_poly_lowfat_med0",
	"brdoth_s_poly_lowfat_thick0", "brdoth_s_poly_lowfat_thin0", "brdoth_s_poly_vlowfat_med0",
	"brdoth_s_poly_vlowfat_thick0", "brdoth_s_poly_vlowfat_thin0", "brdrol_s_poly_chol_med0",
	"brdrol_s_poly_chol_thick0", "brdrol_s_poly_chol_thin0", "brdrol_s_poly_dunno_med0",
	"brdrol_s_poly_dunno_thick0", "brdrol_s_poly_dunno_thin0", "brdrol_s_poly_fat_med0",
	"brdrol_s_poly_fat_thick0", "brdrol_s_poly_fat_thin0", "brdrol_s_poly_lowfat_med0",
	"brdrol_s_poly_lowfat_thick0", "brdrol_s_poly_lowfat_thin0", "brdrol_s_poly_vlowfat_med0",
	"brdrol_s_poly_vlowfat_thick0", "brdrol_s_poly_vlowfat_thin0", "brdsli_s_poly_chol_med0",
	"brdsli_s_poly_chol_thick0", "brdsli_s_poly_chol_thin0", "brdsli_s_poly_dunno_med0",
	"brdsli_s_poly_dunno_thick0", "brdsli_s_poly_dunno_thin0", "brdsli_s_poly_fat_med0",
	"brdsli_s_poly_fat_thick0", "brdsli_s_poly_fat_thin0", "brdsli_s_poly_lowfat_med0",
	"brdsli_s_poly_lowfat_thick0", "brdsli_s_poly_lowfat_thin0", "brdsli_s_poly_vlowfat_med0",
	"brdsli_s_poly_vlowfat_thick0", "brdsli_s_poly_vlowfat_thin0", "oatcak_s_poly_chol_med0",
	"oatcak_s_poly_chol_thick0", "oatcak_s_poly_chol_thin0", "oatcak_s_poly_dunno_med0",
	"oatcak_s_poly_dunno_thick0", "oatcak_s_poly_dunno_thin0", "oatcak_s_poly_fat_med0",
	"oatcak_s_poly_fat_thick0", "oatcak_s_poly_fat_thin0", "oatcak_s_poly_lowfat_med0",
	"oatcak_s_poly_lowfat_thick0", "oatcak_s_poly_lowfat_thin0", "oatcak_s_poly_vlowfat_med0",
	"oatcak_s_poly_vlowfat_thick0", "oatcak_s_poly_vlowfat_thin0", "brdbag_s_soya_chol_med0",
	"brdbag_s_soya_chol_thick0", "brdbag_s_soya_chol_thin0", "brdbag_s_soya_dunno_med0",
	"brdbag_s_soya_dunno_thick0", "brdbag_s_soya_dunno_thin0", "brdbag_s_soya_fat_med0",
	"brdbag_s_soya_fat_thick0", "brdbag_s_soya_fat_thin0", "brdbag_s_soya_lowfat_med0",
	"brdbag_s_soya_lowfat_thick0", "brdbag_s_soya_lowfat_thin0", "brdbag_s_soya_vlowfat_med0",
	"brdbag_s_soya_vlowfat_thick0", "brdbag_s_soya_vlowfat_thin0", "brdcri_s_soya_chol_med0",
	"brdcri_s_soya_chol_thick0", "brdcri_s_soya_chol_thin0", "brdcri_s_soya_dunno_med0",
	"brdcri_s_soya_dunno_thick0", "brdcri_s_soya_dunno_thin0", "brdcri_s_soya_fat_med0",
	"brdcri_s_soya_fat_thick0", "brdcri_s_soya_fat_thin0", "brdcri_s_soya_lowfat_med0",
	"brdcri_s_soya_lowfat_thick0", "brdcri_s_soya_lowfat_thin0", "brdcri_s_soya_vlowfat_med0",
	"brdcri_s_soya_vlowfat_thick0", "brdcri_s_soya_vlowfat_thin0", "brdlbp_s_soya_chol_med0",
	"brdlbp_s_soya_chol_thick0", "brdlbp_s_soya_chol_thin0", "brdlbp_s_soya_dunno_med0",
	"brdlbp_s_soya_dunno_thick0", "brdlbp_s_soya_dunno_thin0", "brdlbp_s_soya_fat_med0",
	"brdlbp_s_soya_fat_thick0", "brdlbp_s_soya_fat_thin0", "brdlbp_s_soya_lowfat_med0",
	"brdlbp_s_soya_lowfat_thick0", "brdlbp_s_soya_lowfat_thin0", "brdlbp_s_soya_vlowfat_med0",
	"brdlbp_s_soya_vlowfat_thick0", "brdlbp_s_soya_vlowfat_thin0", "brdoth_s_soya_chol_med0",
	"brdoth_s_soya_chol_thick0", "brdoth_s_soya_chol_thin0", "brdoth_s_soya_dunno_med0",
	"brdoth_s_soya_dunno_thick0", "brdoth_s_soya_dunno_thin0", "brdoth_s_soya_fat_med0",
	"brdoth_s_soya_fat_thick0", "brdoth_s_soya_fat_thin0", "brdoth_s_soya_lowfat_med0",
	"brdoth_s_soya_lowfat_thick0", "brdoth_s_soya_lowfat_thin0", "brdoth_s_soya_vlowfat_med0",
	"brdoth_s_soya_vlowfat_thick0", "brdoth_s_soya_vlowfat_thin0", "brdrol_s_soya_chol_med0",
	"brdrol_s_soya_chol_thick0", "brdrol_s_soya_chol_thin0", "brdrol_s_soya_dunno_med0",
	"brdrol_s_soya_dunno_thick0", "brdrol_s_soya_dunno_thin0", "brdrol_s_soya_fat_med0",
	"brdrol_s_soya_fat_thick0", "brdrol_s_soya_fat_thin0", "brdrol_s_soya_lowfat_med0",
	"brdrol_s_soya_lowfat_thick0", "brdrol_s_soya_lowfat_thin0", "brdrol_s_soya_vlowfat_med0",
	"brdrol_s_soya_vlowfat_thick0", "brdrol_s_soya_vlowfat_thin0", "brdsli_s_soya_chol_med0",
	"brdsli_s_soya_chol_thick0", "brdsli_s_soya_chol_thin0", "brdsli_s_soya_dunno_med0",
	"brdsli_s_soya_dunno_thick0", "brdsli_s_soya_dunno_thin0", "brdsli_s_soya_fat_med0",
	"brdsli_s_soya_fat_thick0", "brdsli_s_soya_fat_thin0", "brdsli_s_soya_lowfat_med0",
	"brdsli_s_soya_lowfat_thick0", "brdsli_s_soya_lowfat_thin0", "brdsli_s_soya_vlowfat_med0",
	"brdsli_s_soya_vlowfat_thick0", "brdsli_s_soya_vlowfat_thin0", "oatcak_s_soya_chol_med0",
	"oatcak_s_soya_chol_thick0", "oatcak_s_soya_chol_thin0", "oatcak_s_soya_dunno_med0",
	"oatcak_s_soya_dunno_thick0", "oatcak_s_soya_dunno_thin0", "oatcak_s_soya_fat_med0",
	"oatcak_s_soya_fat_thick0", "oatcak_s_soya_fat_thin0", "oatcak_s_soya_lowfat_med0",
	"oatcak_s_soya_lowfat_thick0", "oatcak_s_soya_lowfat_thin0", "oatcak_s_soya_vlowfat_med0",
	"oatcak_s_soya_vlowfat_thick0", "oatcak_s_soya_vlowfat_thin0", "potato_boil_marg*",
	"snack_crisps*", "veg_bakedbeans*", "veg_coleslaw*",
	"potato_fried*", "pizza*", "pizza_gf*",
	"snackpot*", "indian_snack*", "soup_canned_fish*",
	"soup_canned_meat*", "soup_canned_other*", "soup_canned_pasta*",
	"soup_canned_pulse*", "soup_canned_unanswered*", "soup_powder*",
	"sauce_ketchup*", "yeast_extract*", "pnutbutter_nutella*",
	"sauce_brown*", "veg_saladmayo*", "mayo*",
	"mayo_lowfat*", "salad_dressing*", "pesto*",
	"sauce_tomato*", "sauce_white_chol*", "sauce_white_dontknow*",
	"sauce_white_goatsheep*", "sauce_white_other*", "sauce_white_powdered*",
	"sauce_white_semi*", "sauce_white_skimmed*", "sauce_white_whole*",
	"sauce_gravy*", "spreadsauce_other*"
)
df$UPF_otherv2_g_day <- per_day(df, sum_items(df, items_UPF_otherv2_g_day))

#Others v3 = PB+ Alysha others whitout PB + Margarine +Pizza, soup and ready-to-eat meal + spread and sauces (inlcuding cheese spreads)
items_UPF_other3_g_day <- c(
	"vegalt_burger*", "vegalt_quorn*", "vegalt_tofu*",
	"brdbag_s_hardmarg_med*", "brdbag_s_hardmarg_thick*", "brdbag_s_hardmarg_thin*",
	"brdcri_s_hardmarg_med*", "brdcri_s_hardmarg_thick*", "brdcri_s_hardmarg_thin*",
	"brdlbp_s_hardmarg_med*", "brdlbp_s_hardmarg_thick*", "brdlbp_s_hardmarg_thin*",
	"brdoth_s_hardmarg_med*", "brdoth_s_hardmarg_thick*", "brdoth_s_hardmarg_thin*",
	"brdrol_s_hardmarg_med*", "brdrol_s_hardmarg_thick*", "brdrol_s_hardmarg_thin*",
	"brdsli_s_hardmarg_med*", "brdsli_s_hardmarg_thick*", "brdsli_s_hardmarg_thin*",
	"oatcak_s_hardmarg_med*", "oatcak_s_hardmarg_thick*", "oatcak_s_hardmarg_thin*",
	"brdbag_s_poly_chol_med0", "brdbag_s_poly_chol_thick0", "brdbag_s_poly_chol_thin0",
	"brdbag_s_poly_dunno_med0", "brdbag_s_poly_dunno_thick0", "brdbag_s_poly_dunno_thin0",
	"brdbag_s_poly_fat_med0", "brdbag_s_poly_fat_thick0", "brdbag_s_poly_fat_thin0",
	"brdbag_s_poly_lowfat_med0", "brdbag_s_poly_lowfat_thick0", "brdbag_s_poly_lowfat_thin0",
	"brdbag_s_poly_vlowfat_med0", "brdbag_s_poly_vlowfat_thick0", "brdbag_s_poly_vlowfat_thin0",
	"brdcri_s_poly_chol_med0", "brdcri_s_poly_chol_thick0", "brdcri_s_poly_chol_thin0",
	"brdcri_s_poly_dunno_med0", "brdcri_s_poly_dunno_thick0", "brdcri_s_poly_dunno_thin0",
	"brdcri_s_poly_fat_med0", "brdcri_s_poly_fat_thick0", "brdcri_s_poly_fat_thin0",
	"brdcri_s_poly_lowfat_med0", "brdcri_s_poly_lowfat_thick0", "brdcri_s_poly_lowfat_thin0",
	"brdcri_s_poly_vlowfat_med0", "brdcri_s_poly_vlowfat_thick0", "brdcri_s_poly_vlowfat_thin0",
	"brdlbp_s_poly_chol_med0", "brdlbp_s_poly_chol_thick0", "brdlbp_s_poly_chol_thin0",
	"brdlbp_s_poly_dunno_med0", "brdlbp_s_poly_dunno_thick0", "brdlbp_s_poly_dunno_thin0",
	"brdlbp_s_poly_fat_med0", "brdlbp_s_poly_fat_thick0", "brdlbp_s_poly_fat_thin0",
	"brdlbp_s_poly_lowfat_med0", "brdlbp_s_poly_lowfat_thick0", "brdlbp_s_poly_lowfat_thin0",
	"brdlbp_s_poly_vlowfat_med0", "brdlbp_s_poly_vlowfat_thick0", "brdlbp_s_poly_vlowfat_thin0",
	"brdoth_s_poly_chol_med0", "brdoth_s_poly_chol_thick0", "brdoth_s_poly_chol_thin0",
	"brdoth_s_poly_dunno_med0", "brdoth_s_poly_dunno_thick0", "brdoth_s_poly_dunno_thin0",
	"brdoth_s_poly_fat_med0", "brdoth_s_poly_fat_thick0", "brdoth_s_poly_fat_thin0",
	"brdoth_s_poly_lowfat_med0", "brdoth_s_poly_lowfat_thick0", "brdoth_s_poly_lowfat_thin0",
	"brdoth_s_poly_vlowfat_med0", "brdoth_s_poly_vlowfat_thick0", "brdoth_s_poly_vlowfat_thin0",
	"brdrol_s_poly_chol_med0", "brdrol_s_poly_chol_thick0", "brdrol_s_poly_chol_thin0",
	"brdrol_s_poly_dunno_med0", "brdrol_s_poly_dunno_thick0", "brdrol_s_poly_dunno_thin0",
	"brdrol_s_poly_fat_med0", "brdrol_s_poly_fat_thick0", "brdrol_s_poly_fat_thin0",
	"brdrol_s_poly_lowfat_med0", "brdrol_s_poly_lowfat_thick0", "brdrol_s_poly_lowfat_thin0",
	"brdrol_s_poly_vlowfat_med0", "brdrol_s_poly_vlowfat_thick0", "brdrol_s_poly_vlowfat_thin0",
	"brdsli_s_poly_chol_med0", "brdsli_s_poly_chol_thick0", "brdsli_s_poly_chol_thin0",
	"brdsli_s_poly_dunno_med0", "brdsli_s_poly_dunno_thick0", "brdsli_s_poly_dunno_thin0",
	"brdsli_s_poly_fat_med0", "brdsli_s_poly_fat_thick0", "brdsli_s_poly_fat_thin0",
	"brdsli_s_poly_lowfat_med0", "brdsli_s_poly_lowfat_thick0", "brdsli_s_poly_lowfat_thin0",
	"brdsli_s_poly_vlowfat_med0", "brdsli_s_poly_vlowfat_thick0", "brdsli_s_poly_vlowfat_thin0",
	"oatcak_s_poly_chol_med0", "oatcak_s_poly_chol_thick0", "oatcak_s_poly_chol_thin0",
	"oatcak_s_poly_dunno_med0", "oatcak_s_poly_dunno_thick0", "oatcak_s_poly_dunno_thin0",
	"oatcak_s_poly_fat_med0", "oatcak_s_poly_fat_thick0", "oatcak_s_poly_fat_thin0",
	"oatcak_s_poly_lowfat_med0", "oatcak_s_poly_lowfat_thick0", "oatcak_s_poly_lowfat_thin0",
	"oatcak_s_poly_vlowfat_med0", "oatcak_s_poly_vlowfat_thick0", "oatcak_s_poly_vlowfat_thin0",
	"brdbag_s_soya_chol_med0", "brdbag_s_soya_chol_thick0", "brdbag_s_soya_chol_thin0",
	"brdbag_s_soya_dunno_med0", "brdbag_s_soya_dunno_thick0", "brdbag_s_soya_dunno_thin0",
	"brdbag_s_soya_fat_med0", "brdbag_s_soya_fat_thick0", "brdbag_s_soya_fat_thin0",
	"brdbag_s_soya_lowfat_med0", "brdbag_s_soya_lowfat_thick0", "brdbag_s_soya_lowfat_thin0",
	"brdbag_s_soya_vlowfat_med0", "brdbag_s_soya_vlowfat_thick0", "brdbag_s_soya_vlowfat_thin0",
	"brdcri_s_soya_chol_med0", "brdcri_s_soya_chol_thick0", "brdcri_s_soya_chol_thin0",
	"brdcri_s_soya_dunno_med0", "brdcri_s_soya_dunno_thick0", "brdcri_s_soya_dunno_thin0",
	"brdcri_s_soya_fat_med0", "brdcri_s_soya_fat_thick0", "brdcri_s_soya_fat_thin0",
	"brdcri_s_soya_lowfat_med0", "brdcri_s_soya_lowfat_thick0", "brdcri_s_soya_lowfat_thin0",
	"brdcri_s_soya_vlowfat_med0", "brdcri_s_soya_vlowfat_thick0", "brdcri_s_soya_vlowfat_thin0",
	"brdlbp_s_soya_chol_med0", "brdlbp_s_soya_chol_thick0", "brdlbp_s_soya_chol_thin0",
	"brdlbp_s_soya_dunno_med0", "brdlbp_s_soya_dunno_thick0", "brdlbp_s_soya_dunno_thin0",
	"brdlbp_s_soya_fat_med0", "brdlbp_s_soya_fat_thick0", "brdlbp_s_soya_fat_thin0",
	"brdlbp_s_soya_lowfat_med0", "brdlbp_s_soya_lowfat_thick0", "brdlbp_s_soya_lowfat_thin0",
	"brdlbp_s_soya_vlowfat_med0", "brdlbp_s_soya_vlowfat_thick0", "brdlbp_s_soya_vlowfat_thin0",
	"brdoth_s_soya_chol_med0", "brdoth_s_soya_chol_thick0", "brdoth_s_soya_chol_thin0",
	"brdoth_s_soya_dunno_med0", "brdoth_s_soya_dunno_thick0", "brdoth_s_soya_dunno_thin0",
	"brdoth_s_soya_fat_med0", "brdoth_s_soya_fat_thick0", "brdoth_s_soya_fat_thin0",
	"brdoth_s_soya_lowfat_med0", "brdoth_s_soya_lowfat_thick0", "brdoth_s_soya_lowfat_thin0",
	"brdoth_s_soya_vlowfat_med0", "brdoth_s_soya_vlowfat_thick0", "brdoth_s_soya_vlowfat_thin0",
	"brdrol_s_soya_chol_med0", "brdrol_s_soya_chol_thick0", "brdrol_s_soya_chol_thin0",
	"brdrol_s_soya_dunno_med0", "brdrol_s_soya_dunno_thick0", "brdrol_s_soya_dunno_thin0",
	"brdrol_s_soya_fat_med0", "brdrol_s_soya_fat_thick0", "brdrol_s_soya_fat_thin0",
	"brdrol_s_soya_lowfat_med0", "brdrol_s_soya_lowfat_thick0", "brdrol_s_soya_lowfat_thin0",
	"brdrol_s_soya_vlowfat_med0", "brdrol_s_soya_vlowfat_thick0", "brdrol_s_soya_vlowfat_thin0",
	"brdsli_s_soya_chol_med0", "brdsli_s_soya_chol_thick0", "brdsli_s_soya_chol_thin0",
	"brdsli_s_soya_dunno_med0", "brdsli_s_soya_dunno_thick0", "brdsli_s_soya_dunno_thin0",
	"brdsli_s_soya_fat_med0", "brdsli_s_soya_fat_thick0", "brdsli_s_soya_fat_thin0",
	"brdsli_s_soya_lowfat_med0", "brdsli_s_soya_lowfat_thick0", "brdsli_s_soya_lowfat_thin0",
	"brdsli_s_soya_vlowfat_med0", "brdsli_s_soya_vlowfat_thick0", "brdsli_s_soya_vlowfat_thin0",
	"oatcak_s_soya_chol_med0", "oatcak_s_soya_chol_thick0", "oatcak_s_soya_chol_thin0",
	"oatcak_s_soya_dunno_med0", "oatcak_s_soya_dunno_thick0", "oatcak_s_soya_dunno_thin0",
	"oatcak_s_soya_fat_med0", "oatcak_s_soya_fat_thick0", "oatcak_s_soya_fat_thin0",
	"oatcak_s_soya_lowfat_med0", "oatcak_s_soya_lowfat_thick0", "oatcak_s_soya_lowfat_thin0",
	"oatcak_s_soya_vlowfat_med0", "oatcak_s_soya_vlowfat_thick0", "oatcak_s_soya_vlowfat_thin0",
	"potato_boil_marg*", "snack_crisps*", "veg_bakedbeans*",
	"veg_coleslaw*", "potato_fried*", "pizza*",
	"pizza_gf*", "snackpot*", "indian_snack*",
	"soup_canned_fish*", "soup_canned_meat*", "soup_canned_other*",
	"soup_canned_pasta*", "soup_canned_pulse*", "soup_canned_unanswered*",
	"soup_powder*", "cheese_spread*", "cheese_spread_lof*",
	"sauce_ketchup*", "yeast_extract*", "pnutbutter_nutella*",
	"sauce_brown*", "veg_saladmayo*", "mayo*",
	"mayo_lowfat*", "salad_dressing*", "pesto*",
	"sauce_tomato*", "sauce_cheese_chol*", "sauce_cheese_dontknow*",
	"sauce_cheese_goatsheep*", "sauce_cheese_other*", "sauce_cheese_powdered*",
	"sauce_cheese_riceoatveg*", "sauce_cheese_semi*", "sauce_cheese_skimmed*",
	"sauce_cheese_soya_ca*", "sauce_cheese_soya_noca*", "sauce_cheese_whole*",
	"sauce_white_chol*", "sauce_white_dontknow*", "sauce_white_goatsheep*",
	"sauce_white_other*", "sauce_white_powdered*", "sauce_white_riceoatveg*",
	"sauce_white_semi*", "sauce_white_skimmed*", "sauce_white_soya_ca*",
	"sauce_white_soya_noca*", "sauce_white_whole*", "sauce_gravy*",
	"spreadsauce_other*"
)
df$UPF_other3_g_day <- per_day(df, sum_items(df, items_UPF_other3_g_day))
################################################################################
#new subgroups
################################################################################

# 1. Breads and baps
# Generic items to be included: Sliced bread, Bap, Bread roll, Naan bread, Garlic bread, Crispbread, Other bread
breads <- c(
	"bread_crisp*", "bread_crisp_gf*", "bread_garlic*",
	"bread_large_bap_gf_nonwhite*", "bread_large_bap_gf_unanswered*", "bread_large_bap_gf_white*",
	"bread_large_bap_mixed*", "bread_large_bap_other*", "bread_large_bap_seeded*",
	"bread_large_bap_unanswered*", "bread_large_bap_white*", "bread_large_bap_wholemeal*",
	"bread_naan*", "bread_other*", "bread_other_gf*",
	"bread_roll_gf_nonwhite*", "bread_roll_gf_unanswered*", "bread_roll_gf_white*",
	"bread_roll_mixed*", "bread_roll_other*", "bread_roll_seeded*",
	"bread_roll_unanswered*", "bread_roll_white*", "bread_roll_wholemeal*",
	"bread_sliced_gf_nonwhite*", "bread_sliced_gf_unanswered*", "bread_sliced_gf_white*",
	"bread_sliced_mixed*", "bread_sliced_other*", "bread_sliced_seeded*",
	"bread_sliced_unanswered*", "bread_sliced_white*", "bread_sliced_wholemeal*"
)
df$UPF_rev_breads <- per_day(df, sum_items(df, breads))

# 2. Cereals
# Generic items to be included: Oat crunch, Sweetened cereal, Plain cereal, Bran cereal, Whole-wheat cereal, Other cereal
cereals <- c(
	"cereal_bran*", "cereal_bran_driedfruit*", "cereal_muesli*",
	"cereal_muesli_driedfruit*", "cereal_oatcrunch*", "cereal_oatcrunch_driedfruit*",
	"cereal_other*", "cereal_other_driedfruit*", "cereal_plain*",
	"cereal_plain_driedfruit*", "cereal_sweet*", "cereal_sweet_driedfruit*",
	"cereal_wwheat*", "cereal_wwheat_driedfruit*"
)
df$UPF_rev_cereals <- per_day(df, sum_items(df, cereals))

#(should match breads and dereals before revision)
df$UPF_rev_bc <- per_day(df, sum_items(df, c(breads, cereals)))





# 5. Drinks
# Generic items to be included: Low calorie drink, Fizzy drink, Squash, Dairy smoothie, Other coffee type, Low calorie hot chocolate, Hot chocolate, Other drink, Spirits, Other alcohol
SSBs <- c(
	"drink_fizzy*", "drink_other*",
	"drink_squash*", "drink_hotchoc*", "drink_hotchoc_milk_chol*",
	"drink_hotchoc_milk_dontknow*", "drink_hotchoc_milk_goatsheep*", "drink_hotchoc_milk_other*",
	"drink_hotchoc_milk_powdered*", "drink_hotchoc_milk_riceoatveg*", "drink_hotchoc_milk_semi*",
	"drink_hotchoc_milk_skimmed*", "drink_hotchoc_milk_soya_ca*", "drink_hotchoc_milk_soya_noca*",
	"drink_hotchoc_milk_whole*", "smoothie_dairy*", "cof_other*",
	"cof_other_decaf*"
)
df$UPF_rev_SSB <- per_day(df, sum_items(df, SSBs))

ASBs <- c("drink_lowcal*")
df$UPF_rev_ASB <- per_day(df, sum_items(df, ASBs))

#(should match beverages before revision)
df$UPF_rev_beverages <- per_day(df, sum_items(df, c(SSBs, ASBs)))




# 7. Processed meat
# Generic items to be included: Sausage intake, Crumbed or deep-fried poultry, Ham, Liver, Breaded fish, Battered fish
meat_all <- c(
	"meat_sausage*", "meat_ham_nofat*", "meat_liverpate*",
	"poultry_friedbcrumb_noskin*", "poultry_friedbcrumb_withskin*", "fish_battered*",
	"fish_breaded*"
)
df$UPF_rev_meat_all <- per_day(df, sum_items(df, meat_all))

meatred <- c("meat_sausage*", "meat_ham_nofat*", "meat_liverpate*")
df$UPF_rev_meat_red <- per_day(df, sum_items(df, meatred))

meatpoultry <- c("poultry_friedbcrumb_noskin*", "poultry_friedbcrumb_withskin*")
df$UPF_rev_meat_poultry <- per_day(df, sum_items(df, meatpoultry))

meatfish<-  c("fish_battered*","fish_breaded*")
df$UPF_rev_meat_fish <- per_day(df, sum_items(df, meatfish))




### SWEETS START ###

# 3. Cookies
# Generic items to be included: Chocolate-covered biscuits, Chocolate biscuits, Sweet biscuits, Savoury biscuits, Cheesy biscuits
sweets1<- c(
	"biscuit_choc*", "biscuit_choc_gf*", "biscuit_choccov*",
	"biscuit_choccov_gf*", "biscuit_sweet*", "biscuit_sweet_gf*",
	"snack_cheesybis*", "snack_savourybis*"
)
# 9. Pastry and cakes
# Generic items to be included:Double crust pastry, Single crust pastry, Crumble, Pancake, Scotch pancake, Croissant, Danish pastry, Scone, Doughnut
sweets2 <- c(
	"double_crust*", "doughnut*", "croissant*",
	"crumble*", "danish_pastry*", "scone*",
	"scone_gf*", "single_crust*", "pancake_blini_chol*",
	"pancake_blini_dontknow*", "pancake_blini_goatsheep*", "pancake_blini_other*",
	"pancake_blini_powdered*", "pancake_blini_riceoatveg*", "pancake_blini_semi*",
	"pancake_blini_skimmed*", "pancake_blini_soya_ca*", "pancake_blini_soya_noca*",
	"pancake_blini_whole*", "pancake_crepe_chol*", "pancake_crepe_dontknow*",
	"pancake_crepe_goatsheep*", "pancake_crepe_other*", "pancake_crepe_powdered*",
	"pancake_crepe_riceoatveg*", "pancake_crepe_semi*", "pancake_crepe_skimmed*",
	"pancake_crepe_soya_ca*", "pancake_crepe_soya_noca*", "pancake_crepe_whole*"
)
# 11. Sweets and chocolate
# Generic items to be included:Soya dessert, Fruitcake, Cake, Sponge pudding, Cheesecake, Other dessert, Chocolate bar, White chocolate, Milk chocolate, Dark chocolate, Chocolate-covered raisin, Chocolate sweet, Diet sweets, Sweets, Cereal bar, Other sweets
sweets3 <- c(
	"fruitcake*", "fruitcake_gf*", "dessert_other*",
	"dessert_soya*", "spongepuds*", "spongepuds_gf*",
	"sweets*", "sweets_diet*", "cake*",
	"cake_gf*", "cerealbar*", "cerealbar_gf*",
	"choc_bar*", "choc_dark*", "choc_milk*",
	"choc_sweets*", "choc_white*", "chocyog_raisin*",
	"cheesecake*", "cheesecake_gf*"
)
# 4. Dairy products
# Generic items to be included: Flavored milk, Yorkshire pudding, Yogurt, Ice-cream intake, Milk-based pudding intake, Other milk-based pudding intake
sweets_ice <- c("icecream*")

#no dairy sweets
df$UPF_rev_sweets_nod <- per_day(df, sum_items(df, c(sweets1, sweets2, sweets3, sweets_ice)))

sweets_dairy <- c(
	"drink_milkbased*", "yorkshirepud*",
	"dessert_milkbased*", "dessert_milkpuds*", "yogurt_fullfat*",
	"yogurt_lowfat*"
)
# sweets including dairy (should match sweets before revision)
df$UPF_rev_sweets_d <- per_day(df, sum_items(df, c(sweets1, sweets2, sweets3, sweets_ice, sweets_dairy)))

### SWEETS STOP ###




# 10. Pizza, soup and ready-to-eat meal
# Generic items to be included:Pizza, Indian snacks, Powdered/instant soup, Canned soup, Snackpot, Low fat cheese spread, Cheese spread
#cheese spreads moved to spreads
ready <- c(
	"pizza*", "pizza_gf*", "snackpot*",
	"indian_snack*", "soup_canned_fish*", "soup_canned_meat*",
	"soup_canned_other*", "soup_canned_pasta*", "soup_canned_pulse*",
	"soup_canned_unanswered*", "soup_powder*")
df$UPF_rev_ready <- per_day(df, sum_items(df, ready))

# 12. Spreads and sauces
# Generic items to be included: Peanut butter, chocolate/nut spread, Yeast extract, Tomato ketchup, Brown sauce/BBQ sauce, Low fat mayonnaise/low fat salad cream, Mayonnaise/salad cream, Salad dressing, Pesto, Tomato-based sauce, Cheese sauce, White sauce/cream sauce, Gravy, Other spread/sauce/dip
spreads <- c(
	"sauce_ketchup*", "yeast_extract*", "pnutbutter_nutella*",
	"sauce_brown*", "veg_saladmayo*", "mayo*",
	"mayo_lowfat*", "salad_dressing*", "pesto*",
	"sauce_tomato*",
	"sauce_white_chol*", "sauce_white_dontknow*", "sauce_white_goatsheep*",
	"sauce_white_other*",
	"sauce_white_powdered*",
	"sauce_white_semi*", "sauce_white_skimmed*",
	"sauce_white_whole*", "sauce_gravy*",
	"spreadsauce_other*"
)
df$UPF_rev_spreads <- per_day(df, sum_items(df, spreads))


spreads_pba <- c("sauce_white_riceoatveg*","sauce_white_soya_noca*",
																	"sauce_cheese_riceoatveg*","sauce_cheese_soya_ca*", "sauce_cheese_soya_noca*",
																	"sauce_white_soya_ca*")

spreads_cheese <- c("sauce_cheese_chol*", "sauce_cheese_dontknow*",
																				"sauce_cheese_goatsheep*", "sauce_cheese_other*", "sauce_cheese_powdered*",
																				"sauce_cheese_semi*", "sauce_cheese_skimmed*",
																				"sauce_cheese_whole*", "cheese_spread*",	"cheese_spread_lof*"
)

### animal ps, dairy and pbas ###

#animal products, should bae same as inital
df$UPF_rev_animalp <- per_day(df, sum_items(df, c(meat_all, spreads_cheese)))

#dairy
df$UPF_rev_dairy <- per_day(df, sum_items(df, c( spreads_cheese, sweets_dairy)))

#pbas 
others_alysha_pba <- c("vegalt_burger*",
																							"vegalt_quorn*", "vegalt_tofu*")
#should be same as initial pba
df$UPF_rev_pba <- per_day(df, sum_items(df, c(others_alysha_pba, spreads_pba)))

### others ###

# 8. Others
# Generic items to be included: One change I have made from what paper (1) included, is I've removed mashed potato, as this is not a UPF; Artificial sweetener added to coffee (only available in serves/d data), Intake of artificial sweetener added to tea (only available in serves/d data), Intake of artificial sweetener added to cereal (only available in serves/d data), Crisp, Other savoury snack, Vegetarian sausages/burgers, Tofu, Quorn, Other vegetarian alternative, Baked bean, Fried potatoes, Coleslaw
others_alysha <- c(
	"snack_crisps*", "veg_bakedbeans*",  "veg_coleslaw*",
	"potato_fried*"
)
# 6. Margarine
# Generic items to be included: Margarine added to bread, Margarine added to potatoes
others_marg <- c(
	"brdbag_s_hardmarg_med*", "brdbag_s_hardmarg_thick*", "brdbag_s_hardmarg_thin*",
	"brdcri_s_hardmarg_med*", "brdcri_s_hardmarg_thick*", "brdcri_s_hardmarg_thin*",
	"brdlbp_s_hardmarg_med*", "brdlbp_s_hardmarg_thick*", "brdlbp_s_hardmarg_thin*",
	"brdoth_s_hardmarg_med*", "brdoth_s_hardmarg_thick*", "brdoth_s_hardmarg_thin*",
	"brdrol_s_hardmarg_med*", "brdrol_s_hardmarg_thick*", "brdrol_s_hardmarg_thin*",
	"brdsli_s_hardmarg_med*", "brdsli_s_hardmarg_thick*", "brdsli_s_hardmarg_thin*",
	"oatcak_s_hardmarg_med*", "oatcak_s_hardmarg_thick*", "oatcak_s_hardmarg_thin*",
	"brdbag_s_poly_chol_med0", "brdbag_s_poly_chol_thick0", "brdbag_s_poly_chol_thin0",
	"brdbag_s_poly_dunno_med0", "brdbag_s_poly_dunno_thick0", "brdbag_s_poly_dunno_thin0",
	"brdbag_s_poly_fat_med0", "brdbag_s_poly_fat_thick0", "brdbag_s_poly_fat_thin0",
	"brdbag_s_poly_lowfat_med0", "brdbag_s_poly_lowfat_thick0", "brdbag_s_poly_lowfat_thin0",
	"brdbag_s_poly_vlowfat_med0", "brdbag_s_poly_vlowfat_thick0", "brdbag_s_poly_vlowfat_thin0",
	"brdcri_s_poly_chol_med0", "brdcri_s_poly_chol_thick0", "brdcri_s_poly_chol_thin0",
	"brdcri_s_poly_dunno_med0", "brdcri_s_poly_dunno_thick0", "brdcri_s_poly_dunno_thin0",
	"brdcri_s_poly_fat_med0", "brdcri_s_poly_fat_thick0", "brdcri_s_poly_fat_thin0",
	"brdcri_s_poly_lowfat_med0", "brdcri_s_poly_lowfat_thick0", "brdcri_s_poly_lowfat_thin0",
	"brdcri_s_poly_vlowfat_med0", "brdcri_s_poly_vlowfat_thick0", "brdcri_s_poly_vlowfat_thin0",
	"brdlbp_s_poly_chol_med0", "brdlbp_s_poly_chol_thick0", "brdlbp_s_poly_chol_thin0",
	"brdlbp_s_poly_dunno_med0", "brdlbp_s_poly_dunno_thick0", "brdlbp_s_poly_dunno_thin0",
	"brdlbp_s_poly_fat_med0", "brdlbp_s_poly_fat_thick0", "brdlbp_s_poly_fat_thin0",
	"brdlbp_s_poly_lowfat_med0", "brdlbp_s_poly_lowfat_thick0", "brdlbp_s_poly_lowfat_thin0",
	"brdlbp_s_poly_vlowfat_med0", "brdlbp_s_poly_vlowfat_thick0", "brdlbp_s_poly_vlowfat_thin0",
	"brdoth_s_poly_chol_med0", "brdoth_s_poly_chol_thick0", "brdoth_s_poly_chol_thin0",
	"brdoth_s_poly_dunno_med0", "brdoth_s_poly_dunno_thick0", "brdoth_s_poly_dunno_thin0",
	"brdoth_s_poly_fat_med0", "brdoth_s_poly_fat_thick0", "brdoth_s_poly_fat_thin0",
	"brdoth_s_poly_lowfat_med0", "brdoth_s_poly_lowfat_thick0", "brdoth_s_poly_lowfat_thin0",
	"brdoth_s_poly_vlowfat_med0", "brdoth_s_poly_vlowfat_thick0", "brdoth_s_poly_vlowfat_thin0",
	"brdrol_s_poly_chol_med0", "brdrol_s_poly_chol_thick0", "brdrol_s_poly_chol_thin0",
	"brdrol_s_poly_dunno_med0", "brdrol_s_poly_dunno_thick0", "brdrol_s_poly_dunno_thin0",
	"brdrol_s_poly_fat_med0", "brdrol_s_poly_fat_thick0", "brdrol_s_poly_fat_thin0",
	"brdrol_s_poly_lowfat_med0", "brdrol_s_poly_lowfat_thick0", "brdrol_s_poly_lowfat_thin0",
	"brdrol_s_poly_vlowfat_med0", "brdrol_s_poly_vlowfat_thick0", "brdrol_s_poly_vlowfat_thin0",
	"brdsli_s_poly_chol_med0", "brdsli_s_poly_chol_thick0", "brdsli_s_poly_chol_thin0",
	"brdsli_s_poly_dunno_med0", "brdsli_s_poly_dunno_thick0", "brdsli_s_poly_dunno_thin0",
	"brdsli_s_poly_fat_med0", "brdsli_s_poly_fat_thick0", "brdsli_s_poly_fat_thin0",
	"brdsli_s_poly_lowfat_med0", "brdsli_s_poly_lowfat_thick0", "brdsli_s_poly_lowfat_thin0",
	"brdsli_s_poly_vlowfat_med0", "brdsli_s_poly_vlowfat_thick0", "brdsli_s_poly_vlowfat_thin0",
	"oatcak_s_poly_chol_med0", "oatcak_s_poly_chol_thick0", "oatcak_s_poly_chol_thin0",
	"oatcak_s_poly_dunno_med0", "oatcak_s_poly_dunno_thick0", "oatcak_s_poly_dunno_thin0",
	"oatcak_s_poly_fat_med0", "oatcak_s_poly_fat_thick0", "oatcak_s_poly_fat_thin0",
	"oatcak_s_poly_lowfat_med0", "oatcak_s_poly_lowfat_thick0", "oatcak_s_poly_lowfat_thin0",
	"oatcak_s_poly_vlowfat_med0", "oatcak_s_poly_vlowfat_thick0", "oatcak_s_poly_vlowfat_thin0",
	"brdbag_s_soya_chol_med0", "brdbag_s_soya_chol_thick0", "brdbag_s_soya_chol_thin0",
	"brdbag_s_soya_dunno_med0", "brdbag_s_soya_dunno_thick0", "brdbag_s_soya_dunno_thin0",
	"brdbag_s_soya_fat_med0", "brdbag_s_soya_fat_thick0", "brdbag_s_soya_fat_thin0",
	"brdbag_s_soya_lowfat_med0", "brdbag_s_soya_lowfat_thick0", "brdbag_s_soya_lowfat_thin0",
	"brdbag_s_soya_vlowfat_med0", "brdbag_s_soya_vlowfat_thick0", "brdbag_s_soya_vlowfat_thin0",
	"brdcri_s_soya_chol_med0", "brdcri_s_soya_chol_thick0", "brdcri_s_soya_chol_thin0",
	"brdcri_s_soya_dunno_med0", "brdcri_s_soya_dunno_thick0", "brdcri_s_soya_dunno_thin0",
	"brdcri_s_soya_fat_med0", "brdcri_s_soya_fat_thick0", "brdcri_s_soya_fat_thin0",
	"brdcri_s_soya_lowfat_med0", "brdcri_s_soya_lowfat_thick0", "brdcri_s_soya_lowfat_thin0",
	"brdcri_s_soya_vlowfat_med0", "brdcri_s_soya_vlowfat_thick0", "brdcri_s_soya_vlowfat_thin0",
	"brdlbp_s_soya_chol_med0", "brdlbp_s_soya_chol_thick0", "brdlbp_s_soya_chol_thin0",
	"brdlbp_s_soya_dunno_med0", "brdlbp_s_soya_dunno_thick0", "brdlbp_s_soya_dunno_thin0",
	"brdlbp_s_soya_fat_med0", "brdlbp_s_soya_fat_thick0", "brdlbp_s_soya_fat_thin0",
	"brdlbp_s_soya_lowfat_med0", "brdlbp_s_soya_lowfat_thick0", "brdlbp_s_soya_lowfat_thin0",
	"brdlbp_s_soya_vlowfat_med0", "brdlbp_s_soya_vlowfat_thick0", "brdlbp_s_soya_vlowfat_thin0",
	"brdoth_s_soya_chol_med0", "brdoth_s_soya_chol_thick0", "brdoth_s_soya_chol_thin0",
	"brdoth_s_soya_dunno_med0", "brdoth_s_soya_dunno_thick0", "brdoth_s_soya_dunno_thin0",
	"brdoth_s_soya_fat_med0", "brdoth_s_soya_fat_thick0", "brdoth_s_soya_fat_thin0",
	"brdoth_s_soya_lowfat_med0", "brdoth_s_soya_lowfat_thick0", "brdoth_s_soya_lowfat_thin0",
	"brdoth_s_soya_vlowfat_med0", "brdoth_s_soya_vlowfat_thick0", "brdoth_s_soya_vlowfat_thin0",
	"brdrol_s_soya_chol_med0", "brdrol_s_soya_chol_thick0", "brdrol_s_soya_chol_thin0",
	"brdrol_s_soya_dunno_med0", "brdrol_s_soya_dunno_thick0", "brdrol_s_soya_dunno_thin0",
	"brdrol_s_soya_fat_med0", "brdrol_s_soya_fat_thick0", "brdrol_s_soya_fat_thin0",
	"brdrol_s_soya_lowfat_med0", "brdrol_s_soya_lowfat_thick0", "brdrol_s_soya_lowfat_thin0",
	"brdrol_s_soya_vlowfat_med0", "brdrol_s_soya_vlowfat_thick0", "brdrol_s_soya_vlowfat_thin0",
	"brdsli_s_soya_chol_med0", "brdsli_s_soya_chol_thick0", "brdsli_s_soya_chol_thin0",
	"brdsli_s_soya_dunno_med0", "brdsli_s_soya_dunno_thick0", "brdsli_s_soya_dunno_thin0",
	"brdsli_s_soya_fat_med0", "brdsli_s_soya_fat_thick0", "brdsli_s_soya_fat_thin0",
	"brdsli_s_soya_lowfat_med0", "brdsli_s_soya_lowfat_thick0", "brdsli_s_soya_lowfat_thin0",
	"brdsli_s_soya_vlowfat_med0", "brdsli_s_soya_vlowfat_thick0", "brdsli_s_soya_vlowfat_thin0",
	"oatcak_s_soya_chol_med0", "oatcak_s_soya_chol_thick0", "oatcak_s_soya_chol_thin0",
	"oatcak_s_soya_dunno_med0", "oatcak_s_soya_dunno_thick0", "oatcak_s_soya_dunno_thin0",
	"oatcak_s_soya_fat_med0", "oatcak_s_soya_fat_thick0", "oatcak_s_soya_fat_thin0",
	"oatcak_s_soya_lowfat_med0", "oatcak_s_soya_lowfat_thick0", "oatcak_s_soya_lowfat_thin0",
	"oatcak_s_soya_vlowfat_med0", "oatcak_s_soya_vlowfat_thick0", "oatcak_s_soya_vlowfat_thin0",
	"potato_boil_marg*"
)

df$UPF_rev_others <- per_day(df, sum_items(df, c(others_alysha, others_marg)))

df$UPF_rev_others_5 <- df$UPF_other_g_day

################################################################################
# new subgroups: name = suffix of the variable, value = items
rev0_groups <- list(
	breads       = breads,
	cereals      = cereals,
	bc           = c(breads, cereals),
	SSB          = SSBs,
	ASB          = ASBs,
	beverages    = c(SSBs, ASBs),
	meat_all     = meat_all,
	meat_red     = meatred,
	meat_poultry = meatpoultry,
	meat_fish    = meatfish,
	sweets_nod   = c(sweets1, sweets2, sweets3, sweets_ice),
	sweets_d     = c(sweets1, sweets2, sweets3, sweets_ice, sweets_dairy),
	ready        = ready,
	spreads      = spreads,
	animalp      = c(meat_all, spreads_cheese),
	dairy        = c(spreads_cheese, sweets_dairy),
	pba          = c(others_alysha_pba, spreads_pba),
	others       = c(others_alysha, others_marg)
)

for (nm in names(rev0_groups)) {
	df[[paste0("UPF_rev0_", nm)]] <- per_day(df, sum_items0(df, rev0_groups[[nm]]))
}

################################################################################
# check: are the UPF_rev_ (find_columns) and UPF_rev0_ (find_columns0) variables the same?
################################################################################
for (nm in names(rev0_groups)) {
	old <- df[[paste0("UPF_rev_",  nm)]]
	new <- df[[paste0("UPF_rev0_", nm)]]
	d   <- abs(old - new)
	cat(sprintf("%-13s same: %-5s | max difference: %8.3f | people differing: %6d | NA mismatch: %d\n",
													nm, isTRUE(all.equal(old, new)), max(d, na.rm = TRUE),
													sum(d > 1e-8, na.rm = TRUE), sum(is.na(old) != is.na(new))))
	
	# columns the old star picked up that the digit-only star does not
	extra <- setdiff(find_columns(df, rev0_groups[[nm]]), find_columns0(df, rev0_groups[[nm]]))
	if (length(extra) > 0) cat("   only in old version:", extra, "\n")

################################################################################
#check if an recreate variables from the stata script
################################################################################
#need to remove the unique() in find_columns() to replicate results from before
# stata <- read_dta("data/UKB_data_wUPF_v2.dta")
# 
# items_UPF_sweets_g_day  <- c(items_UPF_sweets_g_day, "biscuit_choc*")
# items_UPF_g_day_noalc   <- c(items_UPF_g_day_noalc, "biscuit_choc*", "drink_other*")
# 
# df$UPF_sweets_g_day <- per_day(df, sum_items(df, items_UPF_sweets_g_day))
# df$UPF_g_day_noalc  <- per_day(df, sum_items(df, items_UPF_g_day_noalc))
# items_UPF_beverages_g_day_noalc <- c(items_UPF_beverages_g_day_noalc, "drink_other*")
# items_UPF_otherv2_g_day         <- c(items_UPF_otherv2_g_day, "biscuit_choc*")
# 
# df$UPF_beverages_g_day_noalc <- per_day(df, sum_items(df, items_UPF_beverages_g_day_noalc))
# df$UPF_otherv2_g_day         <- per_day(df, sum_items(df, items_UPF_otherv2_g_day))
# r <- df
# 
# nrow(stata); nrow(r)
# 
# subgroups <- c("UPF_g_day_noalc", "UPF_beverages_g_day_noalc", "UPF_animalp_g_day",
# 															"UPF_animalp2_g_day", "UPF_sweets_g_day", "UPF_bc_g_day", "UPF_breads_g_day",
# 															"UPF_other_g_day", "UPF_PBA_g_day", "UPF_otherv2_g_day", "UPF_other3_g_day", "UPF_g_day_noalc")
# 
# for (s in subgroups) {
# 	d <- as.numeric(r[[s]]) - as.numeric(stata[[s]])
# 	cat(s, "| mean Stata:", mean(stata[[s]], na.rm = TRUE),
# 					"| mean R:", mean(r[[s]], na.rm = TRUE),
# 					"| largest difference:", max(abs(d), na.rm = TRUE),
# 					"| people differing by > 0.01 g:", sum(abs(d) > 0.01, na.rm = TRUE), "\n")
# }


################################################################################
#check if the _rev created variables match the old ones.
#only the ones that overlap of course
################################################################################

old <- c("UPF_breads_g_day", "UPF_bc_g_day", "UPF_beverages_g_day_noalc", "UPF_animalp2_g_day",
									"UPF_animalp_g_day", "UPF_sweets_g_day", "UPF_PBA_g_day")

new <- c("UPF_rev_breads", "UPF_rev_bc", "UPF_rev_beverages", "UPF_rev_meat_all",
									"UPF_rev_animalp", "UPF_rev_sweets_d", "UPF_rev_pba")

for (i in seq_along(old)) {
	d <- df[[new[i]]] - df[[old[i]]]
	cat(old[i], "vs", new[i], "| largest difference:", max(abs(d), na.rm = TRUE),
					"| people differing by > 0.01 g:", sum(abs(d) > 0.01, na.rm = TRUE), "\n")
}


# same as sum_items, but using find_columns0
sum_items0 <- sum_items
body(sum_items0) <- do.call(substitute, list(body(sum_items), list(find_columns = quote(find_columns0))))
stopifnot(any(grepl("find_columns0", deparse(sum_items0))))

# new subgroups: name = suffix of the variable, value = items
rev0_groups <- list(
	breads       = breads,
	cereals      = cereals,
	bc           = c(breads, cereals),
	SSB          = SSBs,
	ASB          = ASBs,
	beverages    = c(SSBs, ASBs),
	meat_all     = meat_all,
	meat_red     = meatred,
	meat_poultry = meatpoultry,
	meat_fish    = meatfish,
	sweets_nod   = c(sweets1, sweets2, sweets3, sweets_ice),
	sweets_d     = c(sweets1, sweets2, sweets3, sweets_ice, sweets_dairy),
	ready        = ready,
	spreads      = spreads,
	animalp      = c(meat_all, spreads_cheese),
	dairy        = c(spreads_cheese, sweets_dairy),
	pba          = c(others_alysha_pba, spreads_pba),
	others       = c(others_alysha, others_marg)
)

for (nm in names(rev0_groups)) {
	df[[paste0("UPF_rev0_", nm)]] <- per_day(df, sum_items0(df, rev0_groups[[nm]]))
}

################################################################################
# check: are the UPF_rev_ (find_columns) and UPF_rev0_ (find_columns0) variables the same?
################################################################################
for (nm in names(rev0_groups)) {
	old <- df[[paste0("UPF_rev_",  nm)]]
	new <- df[[paste0("UPF_rev0_", nm)]]
	d   <- abs(old - new)
	cat(sprintf("%-13s same: %-5s | max difference: %8.3f | people differing: %6d | NA mismatch: %d\n",
													nm, isTRUE(all.equal(old, new)), max(d, na.rm = TRUE),
													sum(d > 1e-8, na.rm = TRUE), sum(is.na(old) != is.na(new))))
	
	# columns the old star picked up that the digit-only star does not
	extra <- setdiff(find_columns(df, rev0_groups[[nm]]), find_columns0(df, rev0_groups[[nm]]))
	if (length(extra) > 0) cat("   only in old version:", extra, "\n")
}


################################################################################
saveRDS(df, "data/revision/data1_wUPF.rds")
