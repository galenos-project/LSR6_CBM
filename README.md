# Cognitive Bias Modification (CBM) for Social Anxiety: a Living Systematic Review and Network Meta-Analysis and evaluation of automated screening using a large language model

- This project is licensed under the terms of the Creative Commons Attribution 4.0 International license (CC-BY 4.0) (https://creativecommons.org/licenses/by/4.0/).
and is an output of the Wellcome Funded Global Alliance for Living Evidence in aNxiety, depressiOn and pSychosis (GALENOS) project.

- Detailed methods can be found in the protocol: (https://doi.org/10.12688/wellcomeopenres.23278.2)

- The data cleaning and analysis for the NMA is done using R. To run the analysis and knit the R
markdown the working directory must be set to R/

- Cleaning and analysis for the automated screening evaluation is done in python in the folder 'py/'
main.py is the entry point for the workload. The analysis was done in Python 3.14 and used the polars dependency.

## Contents
### R/
- **/data** contains raw data from EPPI-reviewer for cleaning and analysis and a number of helper .xlsx files to aid the analysis
- **/result** contains the raw results from each NMA/pairwise MA, generated automatically by the analysis scripts
- **/util** contains combined_cleaning.R which cleans the EPPI-reviewer export and two analysis scripts, one for NMA and one for pairwise MA.
N.B: the NMA script sources the pairwise and cleaning scripts and cannot be run independently. This folder also contains two helper .R scripts which aid the data cleaning process.
To avoid constant re-generation of the /results file, code that creates them has been suppressed with a '#'. 

### py/
- **/data** contains the human and LLM screening data used in the automation evaluation in .json files.
 Files beginning 'consistency_check' are from the consistency evaluation
 - **eppi_helpers.py** contains helper functions used to transform the .json files from EPPI-Reviewer
 and analyse the results.
 - **main.py** is the entry point to run the python workflow.
 
