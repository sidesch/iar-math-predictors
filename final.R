library(readxl)
library(janitor)
library(tidyverse)

# iar (math scores)
schools_iar <- read_excel("~/Desktop/2025-Report-Card-Public-Data-Set.xlsx", sheet = "IAR")
iar <- schools_iar %>% janitor::clean_names() %>% 
  filter(level == "School") %>% 
  select(rcdts, school_name, school_type, 
         iar_math_proficiency_rate_total, iar_ela_proficiency_rate_total)

# general info (demographics)
schools_general <- read_excel("~/Desktop/2025-Report-Card-Public-Data-Set.xlsx", sheet = "General")
general <- schools_general %>% janitor::clean_names() %>% 
  filter(level == "School") %>% 
  select(rcdts, percent_student_enrollment_male, percent_student_enrollment_female, 
         percent_student_enrollment_white, number_student_enrollment, percent_student_enrollment_low_income,
         student_attendance_rate, avg_class_size_all_grades, percent_teachers_white, avg_teaching_exp,
         teacher_with_a_master_s_degree_or_above, pupil_teacher_ratio_elementary,
         pupil_teacher_ratio_high_school, chronic_absenteeism)

# finance
schools_finance <- read_excel("~/Desktop/2025-Report-Card-Public-Data-Set.xlsx", sheet = "Finance")
finance <- schools_finance %>% janitor::clean_names() %>% 
  mutate(valuation = as.numeric(gsub("[^0-9.-]", "", eav_per_pupil))) %>% 
  group_by(district) %>% 
  mutate(avg_val = mean(valuation, na.rm = TRUE)) %>% 
  filter(level == "School") %>% 
  select(rcdts, district, site_level_per_pupil_expenditures_federal, avg_val) 

# discipline
schools_discipline <- read_excel("~/Desktop/2025-Report-Card-Public-Data-Set.xlsx", sheet = "Discipline")
discipline <- schools_discipline %>% janitor::clean_names() %>% 
  filter(level == "School") %>% 
  select(rcdts, number_students_with_discipline_incidents)

# merged together
schools <- iar %>% 
  left_join(finance, by = "rcdts") %>% 
  left_join(discipline, by = "rcdts") %>% 
  left_join(general, by = "rcdts")



# middle school/math scores
subset1_middle_math <- regsubsets(iar_math ~ avg_val + chronic_absenteeism + 
                                    student_teacher_ratio + percent_male + 
                                    percent_white + num_students + 
                                    low_income + attendance_rate + class_size + 
                                    percent_white_teachers + teaching_exp +
                                    masters_degree + num_teachers,
                                  data = middle, nvmax = 7, nbest = 3)
plot(subset1_middle_math, scale = "adjr2")

# middle school/ELA scores
subset1_middle_ela <- regsubsets(iar_ela ~ avg_val + chronic_absenteeism + 
                                   student_teacher_ratio + percent_male + 
                                   percent_white + num_students + 
                                   low_income + attendance_rate + class_size + 
                                   percent_white_teachers + teaching_exp +
                                   masters_degree + num_teachers,
                                 data = middle, nvmax = 7, nbest = 3)
plot(subset1_middle_ela, scale = "adjr2")

# For middle school: Similar findings to the elementary school. Average house valuation and low income are the best predictors, along with some measure of attendance. The class size and percentage of white teachers (especially for ELA) matters a lot more in middle school than it does in elementary school

lm1_math_m <- lm(iar_math ~ avg_val + low_income + attendance_rate + class_size + percent_white_teachers + masters_degree, data = middle)
summary(lm1_math_m)

lm1_ela_m <- lm(iar_ela ~ avg_val + low_income + attendance_rate + class_size + percent_white_teachers, data = middle)
summary(lm1_ela_m)
