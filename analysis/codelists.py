from ehrql import codelist_from_csv

# Dementia - any type - SNOMED
dementia_snomed = codelist_from_csv(
  "codelists/opensafely-incident-dementia.csv",
  column = "code"
)
dementia_charlson_snomed = codelist_from_csv(
  "codelists/opensafely-incident-dementia-based-on-charlson.csv",
  column = "code"
)
alzheimers_snomed = codelist_from_csv(
  "codelists/opensafely-alzheimers-disease-dementia-codes.csv",
  column = "code"
)
vascular_snomed = codelist_from_csv(
  "codelists/opensafely-vascular-dementia-incidence.csv",
  column = "code"
)

# Dementia - for excluding history of dementia - SNOMED
dementia_exclude_snomed = codelist_from_csv(
  "codelists/nhsd-primary-care-domain-refsets-dem_cod.csv",
  column = "code"
)

# Dementia - any type - ICD-10
dementia_icd10 = codelist_from_csv(
  "codelists/opensafely-incident-dementia-icd-10.csv",
  column = "code"
)
alzheimers_icd10 = codelist_from_csv(
  "codelists/bristol-alzheimers-disease-icd10-v13.csv",
  column = "code"
)
vascular_icd10 = codelist_from_csv(
  "codelists/bristol-vascular-dementia-icd10-v13.csv",
  column = "code"
)

# Ethnicity - 6 categories
ethnicity_codes_6 = codelist_from_csv(
    "codelists/opensafely-ethnicity-snomed-0removed.csv",
    column = "code",
    category_column = "Grouping_6",
)

# smoking (any)
current_smoker_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-lsmok_cod.csv",
    column = "code"
)
past_smoker_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-exsmok_cod.csv",
    column = "code"
)
smoker_snomed = current_smoker_snomed + past_smoker_snomed

###########################################################
#  immunosuppression

autograft_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-autotransp_cod.csv",
    column = "code"
)
allograft_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-allotransp_cod.csv",
    column = "code"
)
gvhd_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-gvhd_cod.csv",
    column = "code"
)
hiv_snomed   = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-hiv_cod.csv",
    column = "code"
)
aids_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-aids_cod.csv",
    column = "code"
)
imtrtatrisk1_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-imtrtatrisk1_cod.csv",
    column = "code"
)
imtemp_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-imtemp_cod.csv",
    column = "code"
)
imatrisk1_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-imatrisk1_cod.csv",
    column = "code"
)
radiotherap_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-radiotherap_cod.csv",
    column = "code"
)
lymphoproldis_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-lymphoproldis_cod.csv",
    column = "code"
)
epphaemcan_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-epphaemcan_cod.csv",
    column = "code"
)
dmards_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-dmards_cod.csv",
    column = "code"
)
imtrtatrisk_dmd = codelist_from_csv(
    "codelists/nhs-drug-refsets-imtrtatriskdrug_cod.csv",
    column = "code"
)
immunosupp_snomed_2yrs = (autograft_snomed + allograft_snomed)
immunosupp_snomed_anytime = (gvhd_snomed + hiv_snomed + aids_snomed + imatrisk1_snomed + lymphoproldis_snomed + epphaemcan_snomed)
immunosupp_snomed_6mos = (imtrtatrisk1_snomed + imtemp_snomed + radiotherap_snomed + dmards_snomed)


##########################################################

shvacgp_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-shvacgp_cod.csv",
    column = "code"
)

##########################################################

shingles_snomed = codelist_from_csv(
    "codelists/opensafely-shingles.csv",
    column = "code"
)
shingles_icd10 = codelist_from_csv(
    "codelists/opensafely-shingles-icd-10.csv",
    column = "code"
)

neuralgia_snomed = codelist_from_csv(
    "codelists/opensafely-post-herpetic-neuralgia.csv",
    column = "code"
)
neuralgia_icd10 = codelist_from_csv(
    "codelists/opensafely-post-herpetic-neuralgia-icd-10.csv",
    column = "code"
)

##########################################################
# controls / assumptions

lrti_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-c19flurti_cod.csv",
    column = "code"
)
lrti_icd10 = codelist_from_csv(
    "codelists/opensafely-lower-respiratory-tract-infection-icd10.csv",
    column = "code"
)
asthma_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-ast_cod.csv",
    column = "code"
)
asthma_icd10 = codelist_from_csv(
    "codelists/bristol-asthma.csv",
    column = "code"
)
afib_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-afib_cod.csv",
    column = "code"
)
afib_icd10 = codelist_from_csv(
    "codelists/reducehf-atrial-fibrillation-and-flutter-icd10.csv",
    column = "code"
)
ckd12_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-ckd1and2_cod.csv",
    column = "code"
)
ckd345_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-ckd_cod.csv",
    column = "code"
)
ckd_snomed = ckd12_snomed + ckd345_snomed
ckd_icd10 = codelist_from_csv(
    "codelists/opensafely-chronic-kidney-disease-icd10.csv",
    column = "code"
)
depression_snomed = codelist_from_csv(
    "codelists/opensafely-incident-depression.csv",
    column = "code"
)
depression_icd10 = codelist_from_csv(
     "codelists/opensafely-depression-icd-10.csv",
    column = "code"
)   
epilepsy_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-epil_cod.csv",
    column = "code"
)
epilepsy_icd10 = codelist_from_csv(
    "codelists/openpregnosis-epilepsy-icd10-codes.csv",
    column = "code"
)
hf_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-hf_cod.csv",
    column = "code"
)
hf_icd10 = codelist_from_csv(
    "codelists/reducehf-heart-failure-secondary-care.csv",
    column = "code"
)
hypothyroid_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-thy_cod.csv",
    column = "code"
)
hypothyroid_icd10 = codelist_from_csv(
    "codelists/opensafely-hypothyroidism-icd-10.csv",
    column = "code"
)
smi_snomed = codelist_from_csv(
    "codelists/opensafely-severe-mental-illness.csv",
    column = "code"
)
smi_icd10 = codelist_from_csv(
    "codelists/opensafely-severe-mental-illness-icd-10.csv",
    column = "code"
)

osteoporosis_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-osteo_cod.csv",
    column = "code"
)
osteoporosis_icd10 = codelist_from_csv(
    "codelists/user-markdrussell-osteoporosis-secondary-care.csv",
    column = "code"
)
obese_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-bmiobese_cod.csv",
    column = "code"
)
obese_icd10 = codelist_from_csv(
     "codelists/opensafely-obesity-icd-10.csv",
    column = "code"
)   
pad_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-pad_cod.csv",
    column = "code"
)
pad_icd10 = codelist_from_csv(
    "codelists/opensafely-peripheral-arterial-disease-icd-10.csv",
    column = "code"
)
ra_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-rarth_cod.csv",
    column = "code"
)
ra_icd10 = codelist_from_csv(
    "codelists/user-markdrussell-rheumatoid-arthritis-secondary-care.csv",
    column = "code"
)
stroke_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-strk_cod.csv",
    column = "code"
)
stroke_icd10 = codelist_from_csv(
    "codelists/opensafely-stroke-excluding-tia-icd10-new.csv",
    column = "code")
tia_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-tia_cod.csv",
    column = "code"
)   
tia_icd10 = codelist_from_csv(
    "codelists/opensafely-transient-ischaemic-attack-tia-icd-10.csv",
    column = "code"
)
chd_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-chd_cod.csv",
    column = "code"
)
chd_icd10 = codelist_from_csv(
    "codelists/opensafely-coronary-heart-disease-icd-10.csv",
    column = "code"
)
hypertension_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-hyp_cod.csv",
    column = "code"
)
hypertension_icd10 = codelist_from_csv(
    "codelists/reducehf-hypertension-icd10.csv",
    column = "code"
)
t2dm_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-dmtype2_cod.csv",
    column = "code"
)
t2dm_icd10 = codelist_from_csv(
    "codelists/reducehf-type-2-diabetes-icd10.csv",
    column = "code"
)
copd_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-copd_cod.csv",
    column = "code"
)
copd_icd10 = codelist_from_csv(
    "codelists/bristol-copd.csv",
    column = "code"
)
antihypertensives_dmd = codelist_from_csv(
    "codelists/nhs-drug-refsets-antihyp_cod.csv",
    column = "code"
)
statins_dmd = codelist_from_csv(
    "codelists/nhs-drug-refsets-stat_cod.csv",
    column = "code"
)
bmi_snomed = codelist_from_csv(
    "codelists/nhsd-primary-care-domain-refsets-bmival_cod.csv",
    column = "code"
)
cognitive_impairment_snomed = codelist_from_csv(
    "codelists/opensafely-cognitive-impairment.csv",
    column = "code"
)
cognitive_impairment_icd10 = codelist_from_csv(
    "codelists/user-chriswood-cognitive-impairment-icd-10.csv",
    column = "code"
)
