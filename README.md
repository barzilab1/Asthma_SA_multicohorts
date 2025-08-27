# PROJECT NAME: ASTHMA & SUICIDE ATTEMPT


# DATASETS USED:
This project utilizes the following three datasets, each processed and analyzed in separate branches:
1. ABCD Study 5.1: Data and table definitions are specified in ABCD_tables_config.R.
2. YRBSS 2019: Youth Risk Behavior Surveillance System dataset from 2019.
3. CHOP EHR (2013 – early 2025): Electronic Health Records from the Children’s Hospital of Philadelphia.


# YRBSS 2019
https://github.com/barzilab1/Asthma_SA_multicohorts_private/tree/YRBSS


The current project utilizes data from YRBSS 2019 (National High School and State Middle School).

### 1. Data Creation  
To create the datasets, run the following scripts:  
- [`data organization/1_yrbss_clean.R`](data%20organization/1_yrbss_clean.R)  
- [`data organization/2_yrbss_create_data.R`](data%20organization/2_yrbss_create_data.R)  
Both scripts are located in the [`data organization`](data%20organization) folder.


### 2. Table 1  
Run [`analysis/table1.R`](analysis/table1.R) to generate the descriptive Table 1.


### 3. Analyses  
Run [`analysis/yrbss_analysis.R`](analysis/yrbss_analysis.R) to conduct the main analyses.
