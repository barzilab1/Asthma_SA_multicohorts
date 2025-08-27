require(bigrquery)

# Authenticate to your Lab's Big Query project
bq_auth()
project_id <- if (exists('project_id')) project_id else bq_projects()[1]

load_data_sql <- function(query){
  bq_table_download(bq_project_query(project_id, query), bigint = "integer64")
}

# If load_data_sql doesn't work for PHQ9 then use arcus_bq_table_download
arcus_bq_table_download <- function(query) {
  bqutils::arcus_bq_table_download(project_id, query)
}

# PHQ-9 # Suicide----
## There are 2 questions: q2 included q1 and have more encounters
### q1 PHQ-9 Scoring Question #13 for Suicide Risk
### q2 Have you EVER, in your WHOLE LIFE, tried to kill yourself or made a suicide attempt? # 114 encounters more than q1 # use this
query_phq9_encounter = "
with phq9 AS (
    select  
        pat_id,
        encounter_id,
        quest_text,
        numeric_answer,
        text_answer
    from arcus.qform_answer as q
    where (
            (lower(q.quest_text) like '%suicide attempt%') or 
            (lower(q.quest_text) like '%total%')
    ) and 
    (
            ((lower(q.form_name) like '%phq%') and (lower(q.form_name) like '%9%')) or
            ((lower(q.form_friendly_name) like '%phq%') and (lower(q.form_friendly_name) like '%9%')) or 
            ((lower(q.form_friendly_name) like '%patient health%') and (lower(q.form_friendly_name) like '%9%')) or 
            ((lower(q.form_section_friendly_name) like '%patient health%') and (lower(q.form_section_friendly_name) like '%9%'))
    )
)

select
    phq9.pat_id,
    phq9.encounter_id,
    phq9.quest_text,
    phq9.numeric_answer,
    phq9.text_answer,
    encounter.effective_age,
from phq9
left join arcus.encounter as encounter
    on phq9.pat_id = encounter.pat_id
    and phq9.encounter_id = encounter.encounter_id;"
        
        
# Patient----
query_patient = "
select  pat_id,
        sex, 
        race, 
        ethnicity, 
from    arcus.patient;
"

# Coverage----
query_coverage = "
select c.payor_category, e.pat_id, e.encounter_id
                  from arcus.coverage as c
                  left join arcus.encounter as e
                  on c.coverage_id = e.coverage_id
"

# Other covariate----
query_covariates = "
select  pat_id,
        encounter_id,
        form_name,
        form_friendly_name,
        form_section_name,
        form_section_friendly_name,
        quest_name,
        quest_text,
        form_name
        answer_line,
        numeric_answer,
        text_answer 
from arcus.qform_answer as q
where (
        (lower(q.quest_text) like '%you feel that you are being bullied%') or
        ((lower(q.quest_text) like '%play video games, or spend time on the computer for more than 2 hours per day%') and
        (lower(q.quest_text) like '%you %')) or
        (lower(q.quest_text) like '%on how many days were you physically active for a total of at least 60%')
);
"

# Asthma cohort----
query_asthma = "
select
        -- Columns from both problem_list and encounter_diagnosis
        coalesce(pl.pat_id, dx.pat_id) AS pat_id,
        coalesce(pl.encounter_id, dx.encounter_id) AS encounter_id,
        --coalesce(pl.dx_id, dx.dx_id) AS dx_id
    from
        (
          -- Problem list query
          select
              pl.pat_id,
              pl.encounter_id,
              pl.dx_id
          from
              arcus.problem_list pl
          left join
              arcus.diagnosis_icd9 icd9
          on
              icd9.dx_id = pl.dx_id
          left join
              arcus.diagnosis_icd10 icd10
          on
              icd10.dx_id = pl.dx_id
          where
              (icd10.code like '%J45%' or icd9.code like '%493%')
              and (lower(pl.problem_status_name) not like '%deleted%' or pl.problem_status_name is null)
        ) pl
    full outer join
        (
          -- Encounter diagnosis query
          select
              dx.pat_id,
              dx.encounter_id,
              dx.dx_id
          from
              arcus.encounter_diagnosis dx
          left join
              arcus.diagnosis_icd9 icd9
          on
              icd9.dx_id = dx.dx_id
          left join
              arcus.diagnosis_icd10 icd10
          on
              icd10.dx_id = dx.dx_id
          where
              (icd10.code like '%J45%' or icd9.code like '%493%')
        ) dx
    on
        pl.pat_id = dx.pat_id
        and pl.encounter_id = dx.encounter_id
        and pl.dx_id = dx.dx_id;
"

# For the cohort design # Get the list of those who had at least 1 chronic diseases
query_ccc = "
select distinct enc.pat_id
from arcus.encounter_diagnosis as enc
full join arcus.master_diagnosis as ccc on enc.dx_id = ccc.dx_id
where 
  malignancy_ccc = 1 or
  hemaimmuno_ccc = 1 or
  respiratory_ccc = 1 or
  gastro_ccc = 1 or
  metabolic_ccc = 1 or
  neuromusc_ccc = 1 or
  cardiovasc_ccc = 1 or
  renal_ccc = 1 or
  othercongen_ccc = 1 or
  neonatal_ccc = 1 or
  tech_dep_ccc = 1 or
  transplant_ccc = 1;
"




