-include Makevars.local

.PHONY: all clean dirs


all: \
	results/tables/01_descriptive/table_sample_characteristics_full.html \
	results/tables/01_descriptive/table_sample_characteristics_analytic.html \
	results/figures/01_descriptive/organ_brain_volume_distribution.png \
	results/figures/01_descriptive/biometric_ab_circumference_distribution.png \
	results/figures/01_descriptive/observed_multipanel.png \
	results/tables/01_descriptive/organ_biometric_correlations.csv \
	results/figures/02_exposure/exposure_corr_pregnancy_average.png \
	results/tables/02_exposure/table_exposure_distribution.html \
	results/tables/02_exposure/table_exposure_lod.html \
	results/figures/03_imputation/imputation_example_efw.png \
	results/figures/01_descriptive/ratio_multipanel.png \
	results/models/01_multichemical/preg_average/preg_average_liver.csv \
	results/models/01_multichemical/trimester1/tri1_liver.csv \
	results/models/01_multichemical/sex_interaction/sex_interaction_liver.csv \
	results/figures/04_multichemical/forest_multichem_pavg_organ.png \
	results/figures/04_multichemical/forest_multichem_t1_organ.png \
	results/figures/04_multichemical/forest_allmodels_pavg_organ.png \
	results/tables/03_multichemical/table_multichem_pavg_results.html \
	results/tables/03_multichemical/table_multichem_sex_interaction.html \
	results/models/02_singlechemical/single_chemical_liver.csv \
	results/tables/04_singlechemical/table_singlechem_results.html \
	results/figures/05_singlechemical/forest_singlechem_liver.png \
	results/models/03_trajectory/trajectory_summary_table.csv \
	results/figures/06_trajectory/trajectory_3class_curves.png \
	results/tables/05_trajectory/trajectory_2group_table.html \
	results/tables/05_trajectory/trajectory_3group_table.html \
	results/tables/05_trajectory/avg_measurments_by_class.csv \
	results/models/03_trajectory/deterministic_models/2class_lmw_unadj.csv \
	results/models/03_trajectory/probabilistic_models/2class_lmw_unadj.csv \
	results/models/03_trajectory/deterministic_models/3class_lmw_unadj.csv \
	results/models/03_trajectory/probabilistic_models/3class_lmw_unadj.csv \
	results/figures/06_trajectory/forest_deterministic_2class_odds_unadj.png \
	results/figures/06_trajectory/forest_probabilistic_2class_odds_unadj.png \
	results/figures/06_trajectory/forest_deterministic_3class_odds_unadj.png \
	results/figures/06_trajectory/forest_probabilistic_3class_odds_unadj.png \
	results/tables/05_trajectory/trajectory_odds_deterministic_2group_results.html \
	results/tables/05_trajectory/trajectory_odds_deterministic_3group_results.html \
	results/figures/06_trajectory/curves_forest_3group.png \
	results/models/04_complete_case/complete_case_multichem_brain.csv \
	results/models/04_complete_case/complete_case_single_chemical_brain.csv \
	results/tables/06_complete_case/table_multichem_complete_case_results.html \
	results/figures/07_complete_case/forest_allmodels_complete_case.png \
	results/models/05_mixture_interaction/mix_interaction_liver_hmw_lmw.csv \
	results/tables/07_mixture_interaction/table_mixture_interaction.html \
	results/qaqc/brain30reliability.csv \
	results/models/06_sensitivities/coadjustment_liver.csv \
	results/models/06_sensitivities/quantized_liver.csv \
	results/models/06_sensitivities/mix_interaction_quant_liver_hmw_lmw.csv \
	results/tables/08_sensitivities/table_multichem_coadjustment_results.html \
	results/tables/08_sensitivities/table_multichem_quantized_results.html \
	results/tables/08_sensitivities/table_mixture_interaction_quantized.html \
	results/figures/08_sensitivities/forest_multichem_coadjustment_pavg_organ.png \
	results/figures/08_sensitivities/forest_multichem_quantized_pavg_organ.png


## DIRECTORIES
dirs:
	mkdir -p derived_data
	mkdir -p results/figures/01_descriptive
	mkdir -p results/figures/02_exposure
	mkdir -p results/figures/03_imputation
	mkdir -p results/figures/04_multichemical
	mkdir -p results/figures/05_singlechemical
	mkdir -p results/figures/06_trajectory
	mkdir -p results/figures/07_complete_case
	mkdir -p results/figures/08_sensitivities
	mkdir -p results/models/01_multichemical/preg_average
	mkdir -p results/models/01_multichemical/trimester1
	mkdir -p results/models/01_multichemical/sex_interaction
	mkdir -p results/models/02_singlechemical
	mkdir -p results/models/03_trajectory/fits
	mkdir -p results/models/04_complete_case
	mkdir -p results/models/05_mixture_interaction
	mkdir -p results/models/06_sensitivities
	mkdir -p results/tables/01_descriptive
	mkdir -p results/tables/02_exposure
	mkdir -p results/tables/03_multichemical
	mkdir -p results/tables/04_singlechemical
	mkdir -p results/tables/05_trajectory
	mkdir -p results/tables/06_complete_case
	mkdir -p results/tables/07_mixture_interaction
	mkdir -p results/tables/08_sensitivities
	mkdir -p results/qaqc


## DATA CLEANING
derived_data/cleaned_dataset.csv: scripts/01_data/01_data_clean.R \
                                  scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/01_data/01_data_clean.R


# DESCRIPTIVE
results/tables/01_descriptive/table_sample_characteristics_full.html \
results/tables/01_descriptive/table_sample_characteristics_analytic.html: \
scripts/02_descriptive/11_sample_characteristics_summarize.R \
derived_data/cleaned_dataset.csv | dirs
	$(RSCRIPT) scripts/02_descriptive/11_sample_characteristics_summarize.R

results/figures/01_descriptive/organ_brain_volume_distribution.png: \
scripts/02_descriptive/12_organ_volume_plot_distributions.R \
derived_data/cleaned_dataset.csv | dirs
	$(RSCRIPT) scripts/02_descriptive/12_organ_volume_plot_distributions.R

results/figures/01_descriptive/biometric_ab_circumference_distribution.png: \
scripts/02_descriptive/13_biometrics_plot_distributions.R \
derived_data/cleaned_dataset.csv | dirs
	$(RSCRIPT) scripts/02_descriptive/13_biometrics_plot_distributions.R

results/figures/02_exposure/exposure_corr_pregnancy_average.png: \
scripts/02_descriptive/14_exposure_plot_correlations.R \
derived_data/cleaned_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/02_descriptive/14_exposure_plot_correlations.R

results/tables/02_exposure/table_exposure_distribution.html: \
scripts/02_descriptive/15_exposure_summarize_distributions.R \
derived_data/cleaned_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/02_descriptive/15_exposure_summarize_distributions.R

results/tables/02_exposure/table_exposure_lod.html: \
scripts/02_descriptive/16_exposure_summarize_lod.R | dirs
	$(RSCRIPT) scripts/02_descriptive/16_exposure_summarize_lod.R
	
results/figures/01_descriptive/observed_multipanel.png: \
scripts/02_descriptive/17_observed_values_plot_distributions.R \
derived_data/cleaned_dataset.csv | dirs
	$(RSCRIPT) scripts/02_descriptive/17_observed_values_plot_distributions.R

results/tables/01_descriptive/organ_biometric_correlations.csv: \
scripts/02_descriptive/18_organ_biometric_correlations.R \
derived_data/cleaned_dataset.csv | dirs
	$(RSCRIPT) scripts/02_descriptive/18_organ_biometric_correlations.R

## IMPUTATION
derived_data/imputed_dataset.csv: \
scripts/03_imputation/21_imputation_run_mice.R \
derived_data/cleaned_dataset.csv | dirs
	$(RSCRIPT) scripts/03_imputation/21_imputation_run_mice.R

results/figures/03_imputation/imputation_example_efw.png: \
scripts/03_imputation/22_imputation_plot_examples.R \
derived_data/imputed_dataset.csv | dirs
	$(RSCRIPT) scripts/03_imputation/22_imputation_plot_examples.R

results/figures/01_descriptive/ratio_multipanel.png: \
scripts/03_imputation/23_ratio_outcomes_plot_distributions.R \
derived_data/imputed_dataset.csv | dirs
	$(RSCRIPT) scripts/03_imputation/23_ratio_outcomes_plot_distributions.R


## MULTICHEMICAL
results/models/01_multichemical/preg_average/preg_average_liver.csv: \
scripts/04_multichemical/31_multichem_pavg_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/04_multichemical/31_multichem_pavg_fit.R

results/models/01_multichemical/trimester1/tri1_liver.csv: \
scripts/04_multichemical/32_multichem_t1_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/04_multichemical/32_multichem_t1_fit.R

results/models/01_multichemical/sex_interaction/sex_interaction_liver.csv: \
scripts/04_multichemical/33_multichem_sexint_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/04_multichemical/33_multichem_sexint_fit.R

results/figures/04_multichemical/forest_multichem_pavg_organ.png: \
scripts/04_multichemical/34_multichem_pavg_plot_results.R \
results/models/01_multichemical/preg_average/preg_average_liver.csv | dirs
	$(RSCRIPT) scripts/04_multichemical/34_multichem_pavg_plot_results.R
	
results/figures/04_multichemical/forest_multichem_t1_organ.png: \
scripts/04_multichemical/35_multichem_t1_plot_results.R \
results/models/01_multichemical/trimester1/tri1_liver.csv | dirs
	$(RSCRIPT) scripts/04_multichemical/35_multichem_t1_plot_results.R
	
results/figures/04_multichemical/forest_allmodels_pavg_organ.png: \
scripts/04_multichemical/38_allmodels_pavg_plot_results.R \
results/models/01_multichemical/preg_average/preg_average_liver.csv \
results/models/02_singlechemical/single_chemical_liver.csv | dirs
	$(RSCRIPT) scripts/04_multichemical/38_allmodels_pavg_plot_results.R

results/tables/03_multichemical/table_multichem_pavg_results.html: \
scripts/04_multichemical/36_multichem_make_tables.R \
results/models/01_multichemical/preg_average/preg_average_liver.csv | dirs
	$(RSCRIPT) scripts/04_multichemical/36_multichem_make_tables.R
	
results/tables/03_multichemical/table_multichem_sex_interaction.html: \
scripts/04_multichemical/37_multichem_sexint_make_table.R \
results/models/01_multichemical/sex_interaction/sex_interaction_liver.csv | dirs
	$(RSCRIPT) scripts/04_multichemical/37_multichem_sexint_make_table.R
	

## SINGLE CHEMICAL
results/models/02_singlechemical/single_chemical_liver.csv: \
scripts/05_singlechemical/41_singlechem_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/05_singlechemical/41_singlechem_fit.R

results/tables/04_singlechemical/table_singlechem_results.html: \
scripts/05_singlechemical/42_singlechem_make_tables.R \
results/models/02_singlechemical/single_chemical_liver.csv | dirs
	$(RSCRIPT) scripts/05_singlechemical/42_singlechem_make_tables.R

results/figures/05_singlechemical/forest_singlechem_liver.png: \
scripts/05_singlechemical/43_singlechem_plot_results.R \
results/models/02_singlechemical/single_chemical_liver.csv | dirs
	$(RSCRIPT) scripts/05_singlechemical/43_singlechem_plot_results.R


## TRAJECTORY MODELS
results/models/03_trajectory/trajectory_summary_table.csv: \
scripts/06_trajectory/51_trajectory_fit_latent_classes.R \
derived_data/imputed_dataset.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/51_trajectory_fit_latent_classes.R

results/figures/06_trajectory/trajectory_3class_curves.png: \
scripts/06_trajectory/52_trajectory_plot_classes.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/52_trajectory_plot_classes.R
	
results/tables/05_trajectory/trajectory_2group_table.html: \
scripts/06_trajectory/53.2_trajectory_association_outcomes.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/53.2_trajectory_association_outcomes.R
	
results/tables/05_trajectory/trajectory_3group_table.html: \
scripts/06_trajectory/53.3_trajectory_association_outcomes.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/53.3_trajectory_association_outcomes.R
	
results/tables/05_trajectory/avg_measurments_by_class.csv: \
scripts/06_trajectory/54_trajectory_class_missingness_patterns.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/54_trajectory_class_missingness_patterns.R

results/models/03_trajectory/deterministic_models/2class_lmw_unadj.csv: \
scripts/06_trajectory/55.2_trajectory_fit_deterministic_exposure_models.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/55.2_trajectory_fit_deterministic_exposure_models.R
	
results/models/03_trajectory/deterministic_models/3class_lmw_unadj.csv: \
scripts/06_trajectory/55.3_trajectory_fit_deterministic_exposure_models.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/55.3_trajectory_fit_deterministic_exposure_models.R
	
results/models/03_trajectory/probabilistic_models/2class_lmw_unadj.csv: \
scripts/06_trajectory/56.2_trajectory_fit_probabilistic_exposure_models.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/56.2_trajectory_fit_probabilistic_exposure_models.R
	
results/models/03_trajectory/probabilistic_models/3class_lmw_unadj.csv: \
scripts/06_trajectory/56.3_trajectory_fit_probabilistic_exposure_models.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R \
results/models/03_trajectory/trajectory_summary_table.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/56.3_trajectory_fit_probabilistic_exposure_models.R
	
results/figures/06_trajectory/forest_deterministic_2class_odds_unadj.png: \
scripts/06_trajectory/57.2_deterministic_plot_results.R \
results/models/03_trajectory/deterministic_models/2class_lmw_unadj.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/57.2_deterministic_plot_results.R
	
results/figures/06_trajectory/forest_probabilistic_2class_odds_unadj.png: \
scripts/06_trajectory/58.2_probabilistic_plot_results.R \
results/models/03_trajectory/probabilistic_models/2class_lmw_unadj.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/58.2_probabilistic_plot_results.R
	
results/figures/06_trajectory/forest_deterministic_3class_odds_unadj.png: \
scripts/06_trajectory/57.3_deterministic_plot_results.R \
results/models/03_trajectory/deterministic_models/3class_lmw_unadj.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/57.3_deterministic_plot_results.R
	
results/figures/06_trajectory/forest_probabilistic_3class_odds_unadj.png: \
scripts/06_trajectory/58.3_probabilistic_plot_results.R \
results/models/03_trajectory/probabilistic_models/3class_lmw_unadj.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/58.3_probabilistic_plot_results.R
	
results/tables/05_trajectory/trajectory_odds_deterministic_2group_results.html: \
scripts/06_trajectory/59.2_trajectory_class_membership_make_tables.R \
results/models/03_trajectory/deterministic_models/2class_lmw_unadj.csv \
results/models/03_trajectory/probabilistic_models/2class_lmw_unadj.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/59.2_trajectory_class_membership_make_tables.R

results/tables/05_trajectory/trajectory_odds_deterministic_3group_results.html: \
scripts/06_trajectory/59.3_trajectory_class_membership_make_tables.R \
results/models/03_trajectory/deterministic_models/3class_lmw_unadj.csv \
results/models/03_trajectory/probabilistic_models/3class_lmw_unadj.csv | dirs
	$(RSCRIPT) scripts/06_trajectory/59.3_trajectory_class_membership_make_tables.R

results/figures/06_trajectory/curves_forest_3group.png: \
scripts/06_trajectory/510_curve_forest_plots.R \
results/figures/06_trajectory/trajectory_3class_curves.png \
results/figures/06_trajectory/forest_probabilistic_2class_odds_unadj.png \
results/figures/06_trajectory/forest_probabilistic_3class_odds_unadj.png | dirs
	$(RSCRIPT) scripts/06_trajectory/510_curve_forest_plots.R
	

## QAQC
results/qaqc/brain30reliability.csv: \
scripts/07_qaqc/61_qaqc_volume_reliability.R | dirs
	$(RSCRIPT) scripts/07_qaqc/61_qaqc_volume_reliability.R


## COMPLETE CASE
derived_data/complete_brain.csv: \
scripts/08_complete_case/71_filter_complete_cases.R \
derived_data/cleaned_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/08_complete_case/71_filter_complete_cases.R

results/models/04_complete_case/complete_case_multichem_brain.csv: \
scripts/08_complete_case/72_complete_case_multichem_fit.R \
derived_data/complete_brain.csv scripts/99_utils/config.R  | dirs
	$(RSCRIPT) scripts/08_complete_case/72_complete_case_multichem_fit.R

results/models/04_complete_case/complete_case_single_chemical_brain.csv: \
scripts/08_complete_case/73_complete_case_singlechem_fit.R \
derived_data/complete_brain.csv scripts/99_utils/config.R  | dirs
	$(RSCRIPT) scripts/08_complete_case/73_complete_case_singlechem_fit.R
	
results/tables/06_complete_case/table_multichem_complete_case_results.html: \
scripts/08_complete_case/74_complete_case_make_tables.R \
results/models/04_complete_case/complete_case_multichem_brain.csv \
results/models/04_complete_case/complete_case_single_chemical_brain.csv  | dirs
	$(RSCRIPT) scripts/08_complete_case/74_complete_case_make_tables.R
	
results/figures/07_complete_case/forest_allmodels_complete_case.png: \
scripts/08_complete_case/75_complete_case_all_models_plot_results.R \
results/models/04_complete_case/complete_case_multichem_brain.csv \
results/models/04_complete_case/complete_case_single_chemical_brain.csv  | dirs
	$(RSCRIPT) scripts/08_complete_case/75_complete_case_all_models_plot_results.R


## MIXTURE INTERACTION
results/models/05_mixture_interaction/mix_interaction_liver_hmw_lmw.csv: \
scripts/09_mixture_interaction/81_mixture_interaction_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/09_mixture_interaction/81_mixture_interaction_fit.R
	
results/tables/07_mixture_interaction/table_mixture_interaction.html: \
scripts/09_mixture_interaction/82_mixture_interaction_make_table.R \
results/models/05_mixture_interaction/mix_interaction_liver_hmw_lmw.csv | dirs
	$(RSCRIPT) scripts/09_mixture_interaction/82_mixture_interaction_make_table.R


## SENSITIVITIES
results/models/06_sensitivities/coadjustment_liver.csv: \
scripts/10_sensitivities/91_multichem_coadjustment_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/10_sensitivities/91_multichem_coadjustment_fit.R
	
results/tables/08_sensitivities/table_multichem_coadjustment_results.html: \
scripts/10_sensitivities/92_multichem_coadjustment_make_table.R \
results/models/06_sensitivities/coadjustment_liver.csv | dirs
	$(RSCRIPT) scripts/10_sensitivities/92_multichem_coadjustment_make_table.R

results/models/06_sensitivities/quantized_liver.csv: \
scripts/10_sensitivities/93_multichem_quantized_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/10_sensitivities/93_multichem_quantized_fit.R
	
results/tables/08_sensitivities/table_multichem_quantized_results.html: \
scripts/10_sensitivities/94_multichem_quantized_make_table.R \
results/models/06_sensitivities/quantized_liver.csv | dirs
	$(RSCRIPT) scripts/10_sensitivities/94_multichem_quantized_make_table.R
	
results/models/06_sensitivities/mix_interaction_quant_liver_hmw_lmw.csv: \
scripts/10_sensitivities/95_mixture_interaction_quantized_fit.R \
derived_data/imputed_dataset.csv scripts/99_utils/config.R | dirs
	$(RSCRIPT) scripts/10_sensitivities/95_mixture_interaction_quantized_fit.R
	
results/tables/08_sensitivities/table_mixture_interaction_quantized.html: \
scripts/10_sensitivities/96_mixture_interaction_quantized_make_table.R \
results/models/06_sensitivities/mix_interaction_quant_liver_hmw_lmw.csv | dirs
	$(RSCRIPT) scripts/10_sensitivities/96_mixture_interaction_quantized_make_table.R
	
results/figures/08_sensitivities/forest_multichem_coadjustment_pavg_organ.png: \
scripts/10_sensitivities/97_multichem_coadjustment_plot_results.R \
results/models/06_sensitivities/coadjustment_liver.csv | dirs
	$(RSCRIPT) scripts/10_sensitivities/97_multichem_coadjustment_plot_results.R
	
results/figures/08_sensitivities/forest_multichem_quantized_pavg_organ.png: \
scripts/10_sensitivities/98_multichem_quantized_plot_results.R \
results/models/06_sensitivities/quantized_liver.csv | dirs
	$(RSCRIPT) scripts/10_sensitivities/98_multichem_quantized_plot_results.R
	

## CLEANING
clean:
	rm -rf derived_data/*
	rm -rf results/*