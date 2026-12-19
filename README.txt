A Time Course Analysis of Associative Memory Representational Retrieval


MATERIAL SELECTION FOLDER

-material_selection.R builds the stimuli of Experiment 2 (object-word pairs)
 and writes them to the output sub-folder.

-object_categories.csv lists the object images and their object labels.

-SUBTLEX-US.xlsx gives the word frequencies used to build the word pool.
 Downloaded from
 https://www.ugent.be/pp/experimentele-psychologie/en/research/documents/subtlexus
 (Brysbaert & New, 2009, Behavior Research Methods).

-THINGSplus/category53_wide-format.tsv gives the superordinate categories of
 the objects, used to assign objects to blocks. Downloaded from
 https://osf.io/jum2f/ (Hebart et al., 2019, PLoS ONE; Stoinski et al., 2024,
 Behavior Research Methods).

-block_search_result_12Blocks.rds stores the result of the block search, which
 takes about 20 minutes to run.


ACCURACY AND RT ANALYSES FOLDER

-Contains R scripts for running analyses on recognition proportion correct and
 mean RTs, and for plotting the results. retr_speed_accuracy_final.R (accuracy
 analyses); retr_speed_RT_final.R (RT analyses).

-retr_speed_prop.csv gives the average proportions of recognition responses for
 each participant.

-retr_speed_RT.csv gives the mean RTs for each participant.


MPT ANALYSES FOLDER

-RetrievalSpeed_mpt_analysis.R is the analysis file for fitting the MPT model to
 the data. Results are stored in the Results sub-folder and can be loaded in
 using the load(filename) command.

-RetrievalSpeed_missing.eqn is an equation file for reading in the MPT model
 equations of Experiment 1; passed in to the call to traitMPT() in the MPT
 analysis file.

-RetrievalSpeed_missing_phantom.eqn is the equation file for Experiment 2
 (including a phantom recollection parameter).

-retrievalspeeds_mpt_SpeedWithin.csv contains the raw counts of recognition
 responses for each participant; must be loaded into the MPT analysis file.

-retr_speed_mpt_fig.R takes the fitted models in the Results sub-folder and
 plots them as forest plots of posterior differences across retrieval speed
 conditions.

-The .RData files in the Results sub-folder are too large for this repository;
 download them from the release.
