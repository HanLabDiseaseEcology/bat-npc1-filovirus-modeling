Contained in this folder are most data products required to run the model script and figure scripts. Due to storage space limitations on Github, the model results are mostly found on [FigShare](https://figshare.com/s/911bfcb78d49757902f9). Additional files needed for creating the figures are mentioned in a readme in that folder. Those files are not included because they are outputs from other studies that we do not think are appropriate to host elsewhere. The remaining files included are:
- batpcoa.csv: Principal coordinates analysis values for the first 17 axes provided for each of the bats. The names used are from Upham et al. 2019.
- FilovirusFamilyPCoA.csv: Principal coordinate analysis values for all recognized filovirus species. These are calculated using a tree from Biedenkopf et al. 2024.
- bats_obs_pred.csv: Binding strength label values from Lasso et al. 2025
- filobats_threshold.csv: Bats above a binding strength threshold at around a ~100 km resolution across the globe. The binding strength threshold is 217.9 representing the binding strength of Mops condylurus to BOMV. 
- FilovirusPredictions.csv: Binding strength predictions for each bat species to each filovirus.
- Jordan_Updated_Ebola.csv: A record of filovirus outbreaks and detections (no serological evidence included) for all described mammalian filoviruses.
- MamPhy_fullPosterior_BDvr_Completed_5911sp_topoCons_FBDasZhouEtAl_MCC_v2_target.tre: Tree from Upham et al. 2019 that is used to grab family information and act as a backbone for any plotting of phylogenetic information.
- npc1prediction_26August2026.csv: Prediction dataset used that includes most species of bats with trait information. 
- npc1training_04Aug2026.csv: Training dataset that includes trait variables for species used in the training of our models. 
- PredictedBatsHan2016.csv: Predictions from Han et al. 2016 used for easy comparison with results from this paper. The results were available in a PDF format, so this makes them easier to use.
- shap_geometric_mean.csv: The geometric mean of SHAP values at ~100 km resolution across the globe as mapped to bat distributions. Mammal distribution data is from Marsh et al. 2022.
- waterbodies.shp: Large waterbody data to help clean up the plots a bit :)

Files not included here are CSVs containing parameterization evaluations, evaluation metrics for the chosen parameter set, variable importance values using SHAP, and finer scale SHAP values for each variable that can be used to make partial dependence plots. As mentioned above, these are found in the FigShare collection linked above.
