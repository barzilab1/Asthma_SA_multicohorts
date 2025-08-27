
# PROJECT NAME: ASTHMA & SUICIDE ATTEMPT

# DATASETS USED:

This project utilizes the following three datasets, each processed and analyzed in separate branches:
1. ABCD Study 5.1: Data and table definitions are specified in ABCD_tables_config.R.
2. YRBSS 2019: Youth Risk Behavior Surveillance System dataset from 2019.
3. CHOP EHR (2013 – early 2025): Electronic Health Records from the Children’s Hospital of Philadelphia.


# ABCD Study 5.1
## https://github.com/barzilab1/Asthma_SA_multicohorts_private/tree/ABCD

1. Data Creation:  
This part uses the [targets](https://books.ropensci.org/targets/) package to create the dataset.   
Ensure the [path_config.R](configurations/path_config.R) is set up with the location of the ABCD 5.1 files.   
To create the datasets, run the function targets::tar_make() which can be found in the [run.R](run.R) file.   
All data cleaning processes are in the [data organization](data organization) folder.


2. Table 1:  
Run [`analysis/table1.R`](analysis/table1.R) to create the descriptive table.

3. Analyses:  
Run [`analysis/abcd_analysis.R`](analysis/abcd_analysis.R) to create the descriptive table.









