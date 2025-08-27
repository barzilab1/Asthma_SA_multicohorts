
# PROJECT NAME: ASTHMA & SUICIDE ATTEMPT

# DATASETS USED:

This project utilizes the following three datasets, each processed and analyzed in separate branches:
1. ABCD Study 5.1: Data and table definitions are specified in ABCD_tables_config.R.
2. YRBSS 2019: Youth Risk Behavior Surveillance System dataset from 2019.
3. CHOP EHR (2013 – early 2025): Electronic Health Records from the Children’s Hospital of Philadelphia.


# CHOP EHR
## https://github.com/barzilab1/Asthma_SA_multicohorts_private/tree/CHOP

The current branch utilizes data from CHOP EHR (2013 - April 2025).

### 1. Data Creation  
To create the datasets, run the following scripts:  
- [`arcus_data_organization/1_data_queries.R`](arcus_data_organization/1_data_queries.R)  
- [`arcus_data_organization/2_data_cleaning_cohort.R`](arcus_data_organization/2_data_cleaning_cohort.R)  
- [`arcus_data_organization/3_data_merging_cohort.R`](arcus_data_organization/3_data_merging_cohort.R)  
All scripts are located in the [`arcus_data_organization`](arcus_data_organization) folder.


### 2. Table 1  
Run [`arcus_analysis/1_table1.R`](arcus_analysis/1_table1.R) to generate the descriptive Table 1.


### 3. Analyses  
Run [`arcus_analysis/2_analysis_cohort.R`](arcus_analysis/2_analysis_cohort.R) to conduct the main analyses.


### 4. Forest plots
Run [`arcus_analysis/3_creating_plots.R`](arcus_analysis/3_creating_plots.R) to generate Figure 1 and Figure 3 of the paper.


