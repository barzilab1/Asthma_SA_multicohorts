root <- path.expand("~")
box_path <- "Library/CloudStorage/Box-Box"
yrbss_box_path <- "2. Barzi Lab - Restricted Access/7-YRBSS"
yrbss_year <- "2019" # Update year here

yrbss_data <- file.path(root, box_path, yrbss_box_path, yrbss_year)
yrbss_HS_path <- file.path(yrbss_data, "Combined high school")
yrbss_MS_path <- file.path(yrbss_data, "Combined middle school")

# National high school
data_HS_path <- file.path(yrbss_HS_path, "Data/sadc_2019_national.dat")
instructions_HS_path <- file.path(yrbss_HS_path, "Program/2019-SADC-SAS-Input-Program.sas")

# Middle school
data_path_MS_1 <- file.path(yrbss_MS_path, "Data/sadc_ms_2019_state_a_m.dat")
data_path_MS_2 <- file.path(yrbss_MS_path, "Data/sadc_ms_2019_state_n_z.dat")
instructions_MS_school <- file.path(yrbss_MS_path, "Program/2019_SADC_MS_SAS_Input_Program.sas")