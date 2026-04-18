
demographics <- c("drugs_new", "alcohol_new", "age", "bmi", "smoking", "sex_nb", "highest_edu_r", "race_eth", "Any_prior_preg", "clinicsite", "marital_status_r", "insurance_r", "employment", "income")

preg_exposures <- c("preg_mep", "preg_dnbp", "preg_dibp", "preg_mbzp", "preg_mcpp", "preg_dehp", "preg_dinp", "preg_mcnp", "preg_dehtp", "preg_dinch")
t1_exposures <- c("tri1_mep", "tri1_dnbp", "tri1_dibp", "tri1_mbzp", "tri1_mcpp", "tri1_dehp", "tri1_dinp", "tri1_mcnp", "tri1_dehtp", "tri1_dinch")
t2_exposures <- c("tri2_mep", "tri2_dnbp", "tri2_dibp", "tri2_mbzp", "tri2_mcpp", "tri2_dehp", "tri2_dinp", "tri2_mcnp", "tri2_dehtp", "tri2_dinch")
t3_exposures <- c("tri3_mep", "tri3_dnbp", "tri3_dibp", "tri3_mbzp", "tri3_mcpp", "tri3_dehp", "tri3_dinp", "tri3_mcnp", "tri3_dehtp", "tri3_dinch")

all_exposures <- c(preg_exposures, t1_exposures, t2_exposures, t3_exposures)

log_exposures <- paste0("log_", all_exposures)

iqr_exposures <- paste0("iqr_", all_exposures)

raw_biometrics <- c("bio_headcircumf", "bio_abcircumf", "bio_femurlength")

raw_outcomes <- c("hpp3d_rot30_liver_1", "hpp3d_liver_image_qual", "hpp3d_rot30_brain_1", "hpp3d_brain_image_qual")

preg_lmw <- c("preg_mep", "preg_dnbp", "preg_dibp")
preg_hmw <- c("preg_mbzp", "preg_mcpp", "preg_dehp", "preg_dinp", "preg_mcnp")
preg_rep <- c("preg_dehtp", "preg_dinch")

preg_log_lmw <- paste0("log_", preg_lmw)
preg_log_hmw <- paste0("log_", preg_hmw)
preg_log_rep <- paste0("log_", preg_rep)

preg_iqr_lmw <- paste0("iqr_", preg_lmw)
preg_iqr_hmw <- paste0("iqr_", preg_hmw)
preg_iqr_rep <- paste0("iqr_", preg_rep)

tri1_lmw <- c("tri1_mep", "tri1_dnbp", "tri1_dibp")
tri1_hmw <- c("tri1_mbzp", "tri1_mcpp", "tri1_dehp", "tri1_dinp", "tri1_mcnp")
tri1_rep <- c("tri1_dehtp", "tri1_dinch")

tri1_log_lmw <- paste0("log_", tri1_lmw)
tri1_log_hmw <- paste0("log_", tri1_hmw)
tri1_log_rep <- paste0("log_", tri1_rep)

tri1_iqr_lmw <- paste0("iqr_", tri1_lmw)
tri1_iqr_hmw <- paste0("iqr_", tri1_hmw)
tri1_iqr_rep <- paste0("iqr_", tri1_rep)

preg_explabels <- c(
  preg_mep = "MEP",
  preg_dnbp = "ΣDnBP",
  preg_dibp = "ΣDiBP",
  preg_mbzp = "MBzP",
  preg_mcpp = "MCPP",
  preg_dehp = "ΣDEHP",
  preg_dinp = "ΣDiNP",
  preg_mcnp = "MCNP",
  preg_dehtp = "ΣDEHTP",
  preg_dinch = "ΣDINCH"
)

t1_explabels <- c(
  tri1_mep = "MEP",
  tri1_dnbp = "ΣDnBP",
  tri1_dibp = "ΣDiBP",
  tri1_mbzp = "MBzP",
  tri1_mcpp = "MCPP",
  tri1_dehp = "ΣDEHP",
  tri1_dinp = "ΣDiNP",
  tri1_mcnp = "MCNP",
  tri1_dehtp = "ΣDEHTP",
  tri1_dinch = "ΣDINCH"
)

unadj.cov <- c("ga_us", "ga_sq")
cov <- c("ga_us", "ga_sq", "sex_nb", "age", "bmi", "race_eth", "highest_edu_r", "Any_prior_preg", "smoking", "drugs_new", "alcohol_new")