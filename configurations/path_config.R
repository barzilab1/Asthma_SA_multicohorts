############# file paths #############

#path to abcd Restricted Access folder
root = "~"
box_path = "Library/CloudStorage/Box-Box"
abcd_box_path = "2. Barzi Lab - Restricted Access/2-ABCD"
abcd_data_path = "ABCD data"
abcd_version = "5.1"
abcd_core = "core"


abcd_data = file.path(root, box_path, abcd_box_path, abcd_data_path)
additional_files_path = file.path(root, box_path, abcd_box_path,"Additional files")
abcd_core_path = file.path(abcd_data, abcd_version, abcd_core)

# file path for each core domain
abcd_core_general_path = file.path(abcd_core_path, "abcd-general")
abcd_core_mental_health_path = file.path(abcd_core_path, "mental-health")
abcd_core_physical_health_path = file.path(abcd_core_path, "physical-health")

# ksads 1 & 2 coalesce files
ksads_coalesce_path = file.path(additional_files_path, "ksad")
