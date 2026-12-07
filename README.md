# From receptor binding to biogeography: Multi-scale prediction of filovirus hosts in bats
Gathered here are all of the scripts dedicated to modeling bat NPC1 binding strength to all currently known mammalian filoviruses. 

The files found here relate to a variety of purposes: 1) scripts that allow for our data collation and modeling pipeline to be transparent and reproducible, and 2) scripts and files that allow for our figures to be recreated. We note that although some of the data required to run these scripts is included in the data folder, the user should also download model results and primary data objects from our [FigShare collection](https://figshare.com/s/911bfcb78d49757902f9), especially to run any of the figures that describe our results. That collection also includes a file for binding strength predictions for 1,342 bats to 11 filoviruses. 

Scripts included here are:
- NPC1DataCollation.Rmd: Shows the process of creating our training and prediction datasets using a variety of publicly available trait databases.
- NPC1BatModel.Rmd: The pipeline for running our boosted regression tree analysis using our trait variables.

The PlotScripts folder contains scripts that should enable the user to recreate the plots used in the manuscript. Note that several of these plots will require model results from the FigShare collection linked above. Data not included here but also required for various plots are: the [African Bat Database](https://www.nature.com/articles/s41597-024-04170-7), [land cover classifications](https://cds.climate.copernicus.eu/datasets/satellite-land-cover?tab=overview) from the European Space Agency's Climate Change Initiative, [Africapolis urbanization data](https://africapolis.org/), and the [Mammal Diversity Database](https://www.mammaldiversity.org/).
