library("tidyverse")
library("data.table")
library("ggsignif")
# library("lubridate") # date parsing

reader <- function(x){
  "This function reads and parses an individual SQL table from SCS-OMOP"

  f <- fread(file=x, sep="|", header=T) %>%                                     # "fread" is fast: https://inbo.github.io/tutorials/tutorials/r_large_data_files_handling/
    setNames(make.names(names(.), unique = T)) %>%                              # Assign unique column names ("person_ID"): https://stackoverflow.com/questions/43893955/
    select(-ends_with("datetime"))  %>%                                         # Unable to operate over "POSIXct" "POSIXt" columns, so drop <- SUBOPTIMAL
    mutate_all(na_if,"") %>%                                                    # Convert blanks to NAs
    select(where(~!all(is.na(.x)))) %>%                                         # Remove columns with only NA
    select(-"person_id.1")                                                      # Remove duplicated (by content, checked) "person_ID" column

  return(f)
}

################################################################################
################################### TABLES #####################################
################################################################################

setwd("~/BINF/cohorte_cantabria/EHDEN/TABLES/")

TA_condition_occurrence <- reader(x = "condition_occurrence.csv")               # records of a Person suggesting the presence of a medical condition stated as a diagnosis
TA_drug_exposure <- reader(x = "drug_exposure.csv")                             # records about the exposure to a Drug consumed into the body
TA_measurement <- reader(x = "measurement.csv")                                 # numerical/categorical values obtained through examination of a Person or Person’s sample
TA_observation <- reader(x = "observation.csv")                                 # clinical facts about a Person obtained in the context of examination or questioning 
TA_person <- reader(x = "person.csv")                                           # unique records for all Persons in the database (n=11725 patients, current 16-20 version)
TA_procedure_occurrence <- reader(x = "procedure_occurrence.csv")               # records of activities/processes ordered by a healthcare provider on the patient with a diagnostic
TA_visit_occurrence <- reader(x = "visit_occurrence.csv")                       # events where Persons engage with the healthcare system for a duration of time
  
################################################################################
##################### COMPARISON BETWEEN PERSON TABLES #########################
# Both tables contain the patients, but "TA_person" has more fields whereas
# TA_person_2 only contains the IDs fields
################################################################################

# TA_person2 <- fread(                                                            # 11754 patients
#   file= "../pacientes_cohorte_omop.txt", sep="|", header=T) %>%
#   rename(id_ticares=REGISTRO)
# 
# TA_person2 %>% filter(is.na(person_id))                                         # 29 do not have person_id
# 
# TA_person2 <- fread(
#   file= "../pacientes_cohorte_omop.txt", sep="|", header=T) %>%                 # 11725 patients
#   rename(id_ticares=REGISTRO) %>%
#   drop_na()
# 
# person_person2 <- inner_join(TA_person, TA_person2, by="person_id") %>%         # 11725 patients in both files
#   select(person_id)
# setequal(TA_person$person_id, TA_person2$person_id)

# rm(TA_person2); rm(person_person2)

################################################################################
############################ TICARES - EHDEN ###################################
################################################################################

setwd("~/BINF/cohorte_cantabria/TICARES/")

# 14.783 unique patients in TICARES                                             # Patients in TiCares, at 21-06-22
ticares <- fread("RESULTADO_TICARES_FINAL20220621101510.csv") %>%
  rename(id_ticares=REGISTRO_TICARES_INICIAL,nif_nie=NIF_NIE_TICARES) %>%
  distinct(id_ticares,nif_nie)

sapply(ticares, function(x) length(unique(x)))

# 13.987 unique patients in TICARES-Admission
ticares_admission <- fread("RESULTADO_UNION_ADMISION_TICARES_DNI_REGISTRO20220622140601.csv") %>%
  rename(nif_nie_ADMISSION=dni_nie_ADMISION,nif_nie_TICARES=NIF_NIE_TICARES,id_ticares=REGISTRO_TICARES_INICIAL)

sapply(ticares_admission[,c(1:3)], function(x) length(unique(x)))

# 10.074 unique patients in TICARES-Admission-EHDEN
ticares_admission_EHDEN <- fread("RESULTADO_UNICOS_UNION_ADMISION_TICARES_EHDEN20220622094320.csv")

sapply(ticares_admission_EHDEN, function(x) length(unique(x)))

# 1651 are in EHDEN and not in TICARES-Admission
ehden_not_ticares <- anti_join(TA_person, ticares_admission_EHDEN, by="person_id") %>%
  select(person_id)

length(unique(ehden_not_ticares$person_id))

rm(ticares); rm(ticares_admission); rm(ehden_not_ticares)

################################################################################
######################### OLD TICARES (31-12-21) ###############################
################################################################################

# # 9.207 unique patients in old TICARES
# old_ticares <- fread("TICARES_Cohorte_CreadasHasta31122021_Realizadas.csv") %>%
#   rename(id_ticares=REGISTRO,nif_nie=NIF_NIE) %>% 
#   na_if("") %>%                                                                 # 8 patients with no nif/nie
#   filter(!is.na(nif_nie)) %>%                                                   
#   distinct(id_ticares,nif_nie)
# 
# # Matching the two versions of TICARES
# ticares_versions_dni <- anti_join(old_ticares, ticares, by="nif_nie")           # 116 patients do not match by nif/nie
# ticares_versions_id <- anti_join(old_ticares, ticares, by="id_ticares")         # 69 patients do not match by ID
# 
# ticares_versions <- anti_join(ticares_admission_EHDEN, old_ticares, by="nif_nie")

################################################################################
################################# VOCABULARY ###################################
################################################################################

### Run bash vocabulary_checker.sh ###
# This script checks if there is any vocabulary section that I am not inspecting

### Conflict between CONCEPT.csv and CONCEPT_SYNONYM.csv ###
# These two files contain all the concept_IDs - concept_name (definition) equivalences:
# CONCEPT.csv includes only ONE DEDUPLICATED concept_name
# CONCEPT_SYNONYM.csv includes every concept_name
# What is more, no matter the vocabulary used, I end up obtaining the same results (see below)
# Hence, I will take the definitions from CONCEPT.csv

# # March22 version
# VO_concept <- read.table("~/BINF/cohorte_cantabria/vocabulario_SNOMED_08-03-2022/CONCEPT.csv", 
#                          header = T, sep = "\t", fill = T, quote = "")
# August22 version
VO_concept2 <- read.table("~/BINF/cohorte_cantabria/vocabulario_SNOMED_01-08-2022/CONCEPT.csv", 
                         header = T, sep = "\t", fill = T, quote = "")

# VO_concept_synonym <- read.table("~/BINF/cohorte_cantabria/vocabulario_SNOMED_08-03-2022/CONCEPT_SYNONYM.csv",
#                                  header = T, sep = "\t", fill = T, quote = "")

################################################################################
############### CORRELATION BETWEEN STEPS AND BMI / WEIGHT #####################
################################################################################

setwd("~/BINF/cohorte_cantabria/pasos_patologias_Javier_Sep22/")

steps <- read.table("PULSERAS_PASOS_202210041348.csv", sep = ",", header = T) %>%
  mutate(fecha_medida = str_remove(fecha_medida, "00:00:00.000")) %>%           # Remove hour of measure (constant across all records, 00:00:00)
  drop_na() %>%
  group_by(dni_nie) %>% 
  mutate(average_steps = mean(pasos)) %>%                                       # Calculate average steps across every day
  select(dni_nie, average_steps) %>%
  distinct()                                                                    # 953 unique individuals with average-steps measure

weight_BMI <- read.table("SECA_202210071029.csv", sep = ",", header = T)

# There are patients with no weight and no BMI, and patients with BMI but not weight (3rd party issue, Mar Garriga)
noweight_noBMI <- weight_BMI %>% filter(is.na(BMI.value) & is.na(Weight.value))
noweight_yesBMI <- weight_BMI %>% filter(!is.na(BMI.value) & is.na(Weight.value))

# write.table(noweight_noBMI,file="~/BINF/cohorte_cantabria/noweight_noBMI.csv",quote=F,sep=",",row.names=F)
write.table(noweight_yesBMI,file="~/BINF/cohorte_cantabria/noweight_yesBMI.csv",quote=F,sep=",",row.names=F)

length(unique(weight_BMI$seca_ID)); length(unique(weight_BMI$dni_nie))

steps_weight_BMI <- left_join(steps, weight_BMI, by="dni_nie") %>%              # 951 unique individuals with average-steps measure AND BMI measure
  filter(!is.na(BMI.value))

r <- round(cor(steps_weight_BMI$average_steps, steps_weight_BMI$BMI.value), 2)
p <- cor.test(steps_weight_BMI$average_steps, steps_weight_BMI$BMI.value)$p.value

ggplot(steps_weight_BMI, aes(x=average_steps, y=BMI.value)) + 
  geom_point() + 
  geom_smooth(method="lm", col="black") + 
  annotate("text", x=10000, y=10, label=paste0("r = ", r), hjust=0) +
  annotate("text", x=10000, y=7.5, label=paste0("p = ", round(p, 6)), hjust=0) +
  # scale_y_continuous(breaks = round(seq(0,50,by=10),0)) +
  # ylim(0, 50) +
  theme_classic() +
  labs(x= "Average steps", y = "BMI")

ggsave(filename = "BMI_vs_steps.png")


steps_weight_BMI <- steps_weight_BMI %>% drop_na()                              # 937 unique individuals with average-steps measure AND weight measure

r <- round(cor(steps_weight_BMI$average_steps, steps_weight_BMI$Weight.value), 2)
p <- cor.test(steps_weight_BMI$average_steps, steps_weight_BMI$Weight.value)$p.value

ggplot(steps_weight_BMI, aes(x=average_steps, y=Weight.value)) + 
  geom_point() + 
  geom_smooth(method="lm", col="black") + 
  annotate("text", x=10000, y=30, label=paste0("r = ", r), hjust=0) +
  annotate("text", x=10000, y=20, label=paste0("p = ", round(p, 5)), hjust=0) +
  theme_classic() +
  ylim(20, 160) +
  labs(x= "Average steps", y = "Weight")

ggsave(filename = "Weight_vs_steps.png")

################################################################################
############# CORRELATION BETWEEN STEPS AND THESE CONDITIONS ###################
################################################################################

# Hypercholesterolemia:  13644009
# Hypertriglyceridemia:  302870006
# Hypertension:          multiple entries 
# Myocardial infarction: 22298006
# Cerebral thrombosis:   71444005
# Diabetes:              multiple entries
# Hypertension:          multiple entries

########################### Hypercholesterolemia ###############################

# 1. Capture diagnostic by pattern capturing (broad spectrum)
c_HPCHOL <- filter(VO_concept2, grepl("Hypercholesterolemia", concept_name, ignore.case = T))

# 2. Rename "concept_id" column for matching
colnames(c_HPCHOL)[1] <- "condition_concept_id"

# 3. Records of patients with the concept ID associated to the diagnostics 
HPCHOL <- inner_join(TA_condition_occurrence, c_HPCHOL, by="condition_concept_id")
table(HPCHOL$concept_name)                                                    

# 4. Recode diagnostic and extract unique patients 
HPCHOL <- HPCHOL %>%
  mutate(concept_name=recode(concept_name,  
                           "Pure hypercholesterolemia" = "Hypercholesterolemia")) %>%
  select(person_id,concept_name) %>%
  distinct(person_id,concept_name)                                              # A patient can have multiple diagnostics, so account for each one              

# 5. Assign TICARES/NIF to these patients
HPCHOL_patients <- inner_join(ticares_admission_EHDEN, HPCHOL, by="person_id") %>%          # 26 patients, 22 with NIF / NIE
  select(registro,nif_nie,person_id)
colnames(HPCHOL_patients)[2] <- "dni_nie"

# 6. Check if they have activity records
steps_HPCHOL <- left_join(HPCHOL_patients, steps, by="dni_nie") %>%             # 1 individual with average-steps measure AND hypercholesterolemia
  drop_na()

rm(c_HPCHOL); rm(HPCHOL); rm(HPCHOL_patients); rm(steps_HPCHOL)

########################### Hypertriglyceridemia ###############################

# 1. Capture diagnostic by pattern capturing (broad spectrum)
c_HPTRI <- filter(VO_concept2, grepl("Hypertriglyceridemia", concept_name, ignore.case = T))

# 2. Rename "concept_id" column for matching
colnames(c_HPTRI)[1] <- "condition_concept_id"

# 3. Records of patients with the concept ID associated to the diagnostics 
HPTRI <- inner_join(TA_condition_occurrence, c_HPTRI, by="condition_concept_id")  # No records

rm(c_HPTRI); rm(HPTRI)

########################### Myocardial infarction ##############################

# 1. Capture diagnostic by pattern capturing (broad spectrum)
c_MYOCINF <- filter(VO_concept2, grepl("Myocardial infarction", concept_name, ignore.case = T))

# 2. Rename "concept_id" column for matching
colnames(c_MYOCINF)[1] <- "condition_concept_id"

# 3. Records of patients with the concept ID associated to the diagnostics 
MYOCINF <- inner_join(TA_condition_occurrence, c_MYOCINF, by="condition_concept_id")
table(MYOCINF$concept_name)                                                    

# 4. Recode diagnostic and extract unique patients
MYOCINF <- MYOCINF %>%
  select(person_id,concept_name) %>%
  filter(concept_name == "Acute myocardial infarction" |
           concept_name == "Acute non-ST segment elevation myocardial infarction" | 
           concept_name == "Acute ST segment elevation myocardial infarction" |
           concept_name == "Old myocardial infarction") %>%
  mutate(concept_name=recode(concept_name,  
                             "Acute myocardial infarction" = "Acute MI",
                             "Acute non-ST segment elevation myocardial infarction" = "Acute NSTSE MI",
                             "Acute ST segment elevation myocardial infarction" = "Acute STSE MI",
                             "Old myocardial infarction" = "Old MI")) %>%
  distinct(person_id,concept_name)                                              # A patient can have multiple diagnostics, so account for each one

ggplot(MYOCINF, aes(x = concept_name, fill = concept_name)) +                   
  geom_bar() +
  theme(axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank()) +
  ggtitle("Myocardial infarction (MI)") +
  annotate("text", x = 3, y=100, label = "Total N = 131")

ggsave(filename = "MI.png")

length(unique(MYOCINF$person_id))

# 5. Assign TICARES/NIF to these patients
MYOCINF_patients <- inner_join(ticares_admission_EHDEN, MYOCINF, by="person_id") %>%          # 131 patients, 108 with NIF / NIE
  select(registro,nif_nie,person_id)
colnames(MYOCINF_patients)[2] <- "dni_nie"

length(unique(MYOCINF_patients$person_id))

# 6. Check if they have activity records and add condition
steps_MYOCINF <- left_join(MYOCINF_patients, steps, by="dni_nie") %>%           # 11 individual with average-steps measure AND MI
  drop_na()

############################# Cerebral thrombosis ##############################

# 1. Capture diagnostic by pattern capturing (broad spectrum)
c_CERTRO <- filter(VO_concept2, grepl("Cerebral thrombosis", concept_name, ignore.case = T))

# 2. Rename "concept_id" column for matching
colnames(c_CERTRO)[1] <- "condition_concept_id"

# 3. Records of patients with the concept ID associated to the diagnostics 
CERTRO <- inner_join(TA_condition_occurrence, c_CERTRO, by="condition_concept_id") # No records

rm(c_CERTRO); rm(CERTRO)

################################## Diabetes ####################################

# 1. Capture diagnostic by pattern capturing (broad spectrum)
c_DIABETES <- filter(VO_concept2, grepl("Diabetes", concept_name, ignore.case = T))
# concept_synonym_diabetes <- filter(VO_concept_synonym, grepl("Diabetes", concept_synonym_name, ignore.case = T))  # More entries (duplicates)

# Define the columns to bind:
# https://www.ohdsi.org/web/wiki/doku.php?id=documentation:cdm:concept
# https://www.ohdsi.org/web/wiki/doku.php?id=documentation:cdm:condition_occurrence
# CONCEPT.csv: "concept_id" -> A unique ID for each Concept across all domains
# CONDITION_OCCURRENCE.csv: "condition_concept_id" ->  A foreign key that refers to a Standard Condition Concept identifier in the Standardized Vocabularies

# 2. Rename "concept_id" column for matching
colnames(c_DIABETES)[1] <- "condition_concept_id"
# colnames(concept_synonym_diabetes)[1] <- "condition_concept_id"

# 3. Records of patients with the concept ID associated to the diagnostics 
DIABETES <- inner_join(TA_condition_occurrence, c_DIABETES, by="condition_concept_id")
table(DIABETES$concept_name)                                                    # Major conditions are T1DM and T2DM

# 4. Recode diagnostic and extract unique patients
DIABETES <- DIABETES %>%
  select(person_id,concept_name) %>%
  filter(concept_name == "Type 1 diabetes mellitus" |
           concept_name == "Type 2 diabetes mellitus" | 
           concept_name == "Type 1 diabetes mellitus without complication" |
           concept_name == "Type 2 diabetes mellitus without complication") %>%
  mutate(concept_name=recode(concept_name,  
                             "Type 1 diabetes mellitus" = "T1DM",
                             "Type 2 diabetes mellitus" = "T2DM",
                             "Type 1 diabetes mellitus without complication" = "T1DM-nc",
                             "Type 2 diabetes mellitus without complication" = "T2DM-nc")) %>%
  # A patient can have multiple diabetes diagnostics, but they are deduplicated here (the category is chosen by alph. order with "distinct")
  distinct(person_id,concept_name)                                              

# NUMBER OF PEOPLE WITH T1/T2 DM with/without complications
nrow(DIABETES); length(unique(DIABETES$person_id))                              # 527 patients

DIABETES %>% 
  group_by(concept_name) %>%
  mutate(count = n()) %>%
  ggplot(aes(x=reorder(concept_name, count, decreasing=T), fill = concept_name)) +                 
  geom_bar() +
  theme(axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank()) +
  ggtitle("Diabetes (DM)") +
  annotate("text", x = 3, y=300, label = "Total N = 527")

ggsave(filename = "diabetes.png")

# 5. Assign TICARES/NIF to these patients
DIABETES_patients <- inner_join(ticares_admission_EHDEN, DIABETES, by="person_id") %>%          # 527 patients, 455 with NIF / NIE
  select(registro,nif_nie,person_id)
colnames(DIABETES_patients)[2] <- "dni_nie"

length(unique(DIABETES_patients$person_id))

# 6. Check if they have activity records
steps_DIABETES <- left_join(DIABETES_patients, steps, by="dni_nie") %>%         # 22 individual with average-steps measure AND diabetes
  drop_na()

rm(c_DIABETES); rm(DIABETES); rm(DIABETES_patients); rm(steps_DIABETES)

# To account for more metadata, select these columns
# diabetes <- diabetes %>% 
#   select(person_id,condition_concept_id,concept_name,
#          condition_start_date,condition_end_date,visit_occurrence_id,
#          condition_source_value,condition_source_concept_id)

# To account for every patient, not keeping only those with major conditions    # n = 530
# diabetes <- inner_join(TA_condition_occurrence, concept_diabetes,
#                        by="condition_concept_id") %>%
#   select(person_id,concept_name) %>%
#   distinct(person_id, .keep_all = T)

# Checking with "concept_synonym_diabetes" (SAME NUMBERS)                       # n = 530
# diabetes2 <- inner_join(TA_condition_occurrence, concept_synonym_diabetes,
#                        by="condition_concept_id") %>%
#   select(person_id,concept_synonym_name) %>%
#   distinct(person_id, .keep_all = T)

# setequal(diabetes$person_id, diabetes2$person_id) (SAME PATIENTS)


############################### Hypertension ###################################

patient_concept <- function(my_pattern, bool=T, my_column, my_table, check=F){
  # This function searches a medical pattern in the vocabulary, extracts their
  # corresponding definition-IDs and returns patients in EHDEN with these IDs
  
  # Search pattern in vocabulary by definition and extract id
  x <- filter(VO_concept2, grepl(my_pattern, concept_name, ignore.case = bool))
  
  # Rename column accordingly and join with table of interest
  colnames(x)[1] <- my_column
  y <- inner_join(my_table, x, by=my_column)
  
  # Check the definitions found by pattern-searching
  print(nrow(x))
  
  if(check==T){
    print(x$concept_name)
  }
  
  return(y)
}

# 1. Capture diagnostic by pattern capturing through function (broad spectrum)
CO_hypertension <- patient_concept("hypertension", bool=F, "condition_concept_id", TA_condition_occurrence, check=T)
# ME_hypertension <- patient_concept("hypertension", bool=F, "measurement_concept_id", TA_measurement, check=F)         # no hits
# DE_hypertension <- patient_concept("hypertension", bool=F, "drug_concept_id", TA_drug_exposure, check=F)              # no hits
# rm(ME_hypertension); rm(DE_hypertension)

table(CO_hypertension$concept_name)                                             # Major conditions are Essential hypertension and Maternal hypertension

# Recode diagnostic and extract unique patients 
CO_hypertension <- CO_hypertension %>% 
  select(person_id,concept_name) %>%
  filter(concept_name == "Essential hypertension" |
           concept_name == "Maternal hypertension") %>%
  mutate(concept_name=recode(concept_name,  
                             "Essential hypertension" = "Essential HPT",
                             "Maternal hypertension" = "Maternal HPT")) %>%
  
  # A patient can have multiple diagnostics, so account for each one (the category is chosen by alph. order with "distinct")              
  distinct(person_id, concept_name)  

# NUMBER OF PEOPLE WITH HPT
nrow(CO_hypertension); length(unique(CO_hypertension$person_id))                # 748 patients

ggplot(CO_hypertension, aes(x = concept_name, fill = concept_name)) +
  geom_bar() +
  theme(axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank()) +
  ggtitle("Hypertension (HPT)") +
  annotate("text", x = 2, y=550, label = "Total N = 748")

ggsave(filename = "HPT.png")

# Assign TICARES/NIF to these patients                                          
HPT_patients <- inner_join(ticares_admission_EHDEN, CO_hypertension, by="person_id") %>%  
  select(registro,nif_nie,person_id)

colnames(HPT_patients)[2] <- "dni_nie"
 
length(unique(HPT_patients$person_id))                                          # 748 patients, 619 with NIF / NIE
 
# 6. Check if they have activity records
steps_HPT <- left_join(HPT_patients, steps, by="dni_nie") %>%                   # 46 individual with average-steps measure AND HPT
  drop_na() %>%
  distinct() %>%
  mutate(condition="HPT") %>%
  select(dni_nie,average_steps,condition)

# 7. Extract random group to compare (same N)                                   # dplyr function "slice_sample()" has an issue with preceding 0 on [dni_nie]
set.seed(12345)
steps_CONTROL <- steps[sample(1:nrow(steps), nrow(steps_HPT)), ] %>%
  mutate(condition="CONTROL")

# 8. Merge groups and plot
steps_HPT_CONTROL <- rbind(steps_HPT, steps_CONTROL)

ggplot(steps_HPT_CONTROL, aes(x=condition, y=average_steps)) + 
  geom_boxplot() +
  theme(axis.title.x=element_blank()) +
  labs(y = "Average steps") +
  geom_signif(comparisons = list(c("CONTROL", "HPT")), 
              map_signif_level=TRUE)

ggsave(filename = "HPT_steps.png")

rm(CO_hypertension); rm(HPT_patients); rm(steps_HPT)

################################################################################
############### WHICH PATIENTS OF CC HAVE THESE CONDITIONS #####################
################################################################################

#   ID     |   CODE    |        NAME
# 378419   | 26929004  |  Alzheimer's disease
# 4182210  | 52448006  |  Dementia
# 4048875  | 15662003  |  Senile dementia
# 4200991  | 52674009  |  Ischemia
# 321319   | 85898001  |  Cardiomyopathy
# 4094055  | 281093002 |  Hibernating myocardium
# 4094054  | 281092007 |  Stunned myocardium
# 321318   | 194828000 |  Angina pectoris

# 1. Define pattern: protect it with word boundary (https://stackoverflow.com/questions/69258011)
condition_ids <- c("\\b(378419|4182210|4048875|4200991|321319|4094055|4094054|321318)\\b")

# 2. Confirm concept existence and the uniqueness by ID
condition_concepts <- filter(VO_concept2, grepl(condition_ids, concept_id))

# 3. Recover every condition entry with any of these diagnostics (NB: #conditions != #person)
ids <- filter(TA_condition_occurrence, grepl(condition_ids, condition_concept_id))

# 4. Rename "concept_id" column and match, to add the disease full name
colnames(condition_concepts)[1] <- "condition_concept_id"
ids <- inner_join(ids, condition_concepts, by="condition_concept_id")

table(ids$concept_name)                                                         # 232 condition entries of angina and 29 condition entries of dementia

ids <- ids %>% 
  select(person_id,concept_name) %>%
  # A patient can have multiple diagnostics, and they have to be accounted for each one              
  distinct(person_id,concept_name)

table(ids$concept_name)                                                         # 126 patients with angina and 17 with dementia
ids %>%                                                                         # One of them has both
  group_by(person_id) %>% 
  filter(n()>1)

# write.table(ids,file="~/BINF/cohorte_cantabria/n_pathologies.tsv",
#             quote=F,sep="\t",row.names=F)

ggplot(ids, aes(x = concept_name, fill = concept_name)) +
  geom_bar() +
  theme(axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank()) +
  ggtitle("Dementia & angina") +
  annotate("text", x = 2, y=100, label = "Total N = 141")

ggsave(filename = "dementia_angina.png")

################################################################################
############ WHICH PATIENTS OF CC HAVE DIABETES-RELATED TREATMENT ##############
################################################################################

# Second method (protecting pattern)
# 1. Define pattern
diabetes_drugs <- c("\\b(metformin|insulin|gliclazide|dulaglutide|sitagliptin|vildagliptin|empagliflozin|dapagliflozin|canagliflozin)\\b")

# 2. Confirm concept existence and the uniqueness by ID
diabdrugs_concepts <- filter(VO_concept2, grepl(diabetes_drugs, concept_id))

################################################################################
################ WHICH PATIENTS OF CC HAVE TRANSAMINASES #######################
################################################################################

# Alanine aminotransferase                   ALT
# Alanine transaminase                       ALAT
# Glutamate pyruvate transaminase 		       GPT
# Serum glutamate pyruvate transaminase 		 SGPT
# Glutamate oxalacetate transaminase 		     GOT
# Serum glutamate oxaloacetate transaminase  SGOT
# Alkaline phosphatase                       ALP
# Aspartate aminotransferase 			           AST
# Gamma glutamyl transferase                 GGT

# 3006923        Alanine aminotransferase [Enzymatic activity/volume] in Serum or Plasma
# 3026910        Gamma glutamyl transferase [Enzymatic activity/volume] in Serum or Plasma
# 3035995        Alkaline phosphatase [Enzymatic activity/volume] in Serum or Plasma
# 3013721        Aspartate aminotransferase [Enzymatic activity/volume] in Serum or Plasma

########################### SEARCH BY ACRONYM ##################################

# 1. Define pattern: protect it with word boundary (https://stackoverflow.com/questions/69258011)

# A. Define by acronym
# transaminases <- c("\\b(ALT|ALAT|GPT|SGPT|AST|GOT|SGOT|ALP|GGT)\\b")                                                                   # No hits
# transaminases <- c("\\bALT\\b | \\bALAT\\b | \\bGPT\\b | \\bSGPT\\b | \\bAST\\b | \\bGOT\\b | \\bSGOT\\b | \\bALP\\b | \\bGGT\\b")       # No hits

# B. Define by full name
# transaminases <- c("\\bAlanine aminotransferase\\b | \\bAlanine transaminase\\b
# | \\bGlutamate pyruvate transaminase\\b | \\bSerum glutamate pyruvate transaminase\\b
# | \\bGlutamate oxalacetate transaminase\\b | \\bSerum glutamate oxaloacetate transaminase\\b
# | \\bAlkaline phosphatase\\b | \\bAspartate aminotransferase\\b | \\bGamma glutamyl transferase\\b")
# transaminases <- c("\\b(Alanine aminotransferase|Alanine transaminase|Glutamate pyruvate transaminase|Serum glutamate pyruvate transaminase|Glutamate oxalacetate transaminase|Serum glutamate oxaloacetate transaminase|Alkaline phosphatase|Aspartate aminotransferase|Gamma glutamyl transferase)\\b")

# C. Define by Athenea ID
transaminases <- c("\\b(3006923|3026910|3035995|3013721)\\b")

# 2. Confirm concept existence and the uniqueness by ID
transaminases_concepts <- filter(VO_concept2, grepl(transaminases, concept_id))

# 3. Recover every condition entry with any of these diagnostics (NB: #conditions != #person)
ids <- filter(TA_measurement, grepl(transaminases, measurement_concept_id))

# 4. Rename "concept_id" column and match, to add the disease full name
colnames(transaminases_concepts)[1] <- "measurement_concept_id"
ids <- inner_join(ids, transaminases_concepts, by="measurement_concept_id")

table(ids$concept_name)                                                         # X condition entries of X and X condition entries of X

ids <- ids %>% 
  select(person_id,concept_name) %>%
  # A patient can have multiple diagnostics, and they have to be accounted for each one              
  distinct(person_id,concept_name)

table(ids$concept_name)                                                         # X
# ids %>%                                                                         # One of them has both
#   group_by(person_id) %>% 
#   filter(n()>1)

ggplot(ids, aes(x = concept_name, fill = concept_name)) +
  geom_bar() +
  theme(axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank()) +
  ggtitle("Transaminases") +
  annotate("text", x = 2, y=7500, label = "Total N = 141")

ggsave(filename = "dementia_angina.png")



################################################################################
######################## CAREFUL AT JOINING, BIG LIST ##########################
################################################################################

# df_list <- list(condition_occurrence,drug_exposure,measurement,
#                 person,procedure_occurrence,visit_occurrence)
# 
# # Merge tables by common ID and remove duplicated variables
# d <- df_list %>% reduce(full_join, by = "person_id")                          
# d <- d[!duplicated(as.list(d))]
# d <- d %>% select(-grep("person_id.1", names(d)))
# 
# glimpse(d)
# 
# # There are negative person_ids, but they can be safely converted to absolute
# length(unique(person$person_id))
# length(unique(d$person_id))
# length(unique(abs(d$person_id)))
# d$person_id <- abs(d$person_id)   
# 
# # 
# d %>% distinct(person_id, .keep_all = TRUE)
# 
# 
# length(unique(d$condition_concept_id))

