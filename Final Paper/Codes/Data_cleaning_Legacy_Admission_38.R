#install.packages("dplyr")
library(dplyr)

########################################################
#SAT, % admitted, and % yield
########################################################
ic2004 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2004.csv")
ic2005 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2005.csv")
ic2006 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2006.csv")
ic2007 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2007.csv")

ic2008 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2008_rv.csv")
ic2009 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2009_rv.csv")
ic2010 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2010_rv.csv")
ic2011 <- read.csv( "/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2011_rv.csv")

ic2012 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2012_rv.csv")
ic2013 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/ic2013_rv.csv")
ic2014 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2014_rv.csv")
ic2015 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2015_rv.csv")
ic2016 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2016_rv.csv")
ic2017 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2017_rv.csv")
ic2018 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2018_rv.csv")
ic2019 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2019_rv.csv")
ic2020 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2020_rv.csv")
ic2021 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2021_rv.csv")
ic2022 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2022_rv.csv")
ic2023 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2023.csv")
ic2024 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Admissions and SAT/adm2024.csv")


########################################################
# Expanded donor pool: 31 universities
########################################################
unitids_donors <- c(
  164924, # Boston College (NEW)
  164988, # Boston University
  165015, # Brandeis University
  217156, # Brown University
  211291, # Bucknell University (NEW)
  110404, # California Institute of Technology
  211440, # Carnegie Mellon University
  201645, # Case Western Reserve University
  190150, # Columbia University
  190415, # Cornell University
  182670, # Dartmouth College
  198419, # Duke University
  139658, # Emory University
  131469, # George Washington University (NEW)
  131496, # Georgetown University
  166027, # Harvard University
  213543, # Lehigh University (NEW)
  166683, # Massachusetts Institute of Technology
  193900, # New York University
  147767, # Northwestern University
  194824, # Rensselaer Polytechnic Institute
  227757, # Rice University
  243744, # Stanford University
  168148, # Tufts University
  160755, # Tulane University
  144050, # University of Chicago
  135726, # University of Miami
  152080, # University of Notre Dame
  215062, # University of Pennsylvania
  233374, # University of Richmond (NEW)
  195030, # University of Rochester
  123961, # University of Southern California
  221999, # Vanderbilt University
  216597, # Villanova University (NEW)
  199847, # Wake Forest University (NEW)
  179867, # Washington University in St. Louis
  130794  # Yale University
)

unitid_treated <- 162928 # Johns Hopkins University

unitids_all <- c(unitid_treated, unitids_donors)
treated_unit <- 162928 #JHU
selected_units <- c(treated_unit, unitids_donors)

# Combine datasets into a list
data_list <- list(
  ic2004, ic2005, ic2006, ic2007,
  ic2008, ic2009, ic2010, ic2011,
  ic2012, ic2013, ic2014, ic2015,
  ic2016, ic2017, ic2018, ic2019,
  ic2020, ic2021, ic2022, ic2023,
  ic2024
)

# Add the corresponding year to each dataset
years <- 2004:2024

for (i in seq_along(data_list)) {
  data_list[[i]]$year <- years[i]
}

# Variables needed for admissions and SAT
variables <- c(
  "UNITID",
  "SATVR25",
  "SATMT25",
  "APPLCN",
  "ADMSSN",
  "ENRLT",
  "ENRLFT",
  "ENRLPT"
)

# Select universities, select variables, and combine years
admissions_data <- bind_rows(
  lapply(data_list, function(df) {
    df %>%
      select(year, any_of(variables)) %>%
      mutate(
        across(
          -year,
          ~ suppressWarnings(as.numeric(as.character(.)))
        )
      ) %>%
      filter(UNITID %in% selected_units)
  })
)

admissions_data <- admissions_data %>%
  mutate(
    pct_admitted = if_else(
      APPLCN > 0,
      ADMSSN / APPLCN * 100,
      NA_real_
    ),
    
    pct_yield = if_else(
      ADMSSN > 0,
      ENRLT / ADMSSN * 100,
      NA_real_
    )
  ) %>%
  arrange(UNITID, year)

#View(admissions_data)

admissions_data %>%
  filter(UNITID == 195030) %>%
  select(UNITID, year, SATVR25) %>%
  arrange(year)


JHU_averages_SAT_Adm_Yield <- admissions_data %>%
  filter(
    UNITID == 162928,
    year %in% 2004:2011
  ) %>%
  summarise(
    Average_SAT_Verbal = mean(SATVR25, na.rm = TRUE),
    Average_SAT_Math = mean(SATMT25, na.rm = TRUE),
    Percent_Admitted = mean(pct_admitted, na.rm = TRUE),
    Percent_Yield = mean(pct_yield, na.rm = TRUE)
  )

JHU_averages_SAT_Adm_Yield
########################################################
#URM
########################################################
ef2004 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2004a_rv.csv")
ef2005 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2005a_rv.csv")
ef2006 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2006a_rv.csv")
ef2007 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2007a_rv.csv")
ef2008 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2008a_rv.csv")
ef2009 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2009a_rv.csv")
ef2010 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2010a_rv.csv")
ef2011 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2011a_rv.csv")
ef2012 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2012a_rv.csv")
ef2013 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2013a_rv.csv")
ef2014 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2014a_rv.csv")
ef2015 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2015a_rv.csv")
ef2016 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2016a_rv.csv")
ef2017 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2017a_rv.csv")
ef2018 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2018a_rv.csv")
ef2019 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2019a_rv.csv")
ef2020 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2020a_rv.csv")
ef2021 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2021a_rv.csv")
ef2022 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2022a_rv.csv")
ef2023 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2023a.csv")
ef2024 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Fall Enrollment — Race and ethnicity (EF) copy/ef2024a.csv")
names(ef2014)
str(ef2014)

years <- 2004:2024

ef_list <- list(
  ef2004, ef2005, ef2006, ef2007,
  ef2008, ef2009, ef2010, ef2011,
  ef2012, ef2013, ef2014, ef2015,
  ef2016, ef2017, ef2018, ef2019,
  ef2020, ef2021, ef2022, ef2023,
  ef2024
)

for (i in seq_along(ef_list)) {
  ef_list[[i]]$year <- years[i]
}

variables <- c(
  "UNITID", "EFALEVEL",
  "EFRACE18", "EFRACE19", "EFRACE21", "EFRACE24",
  "EFBKAAT", "EFAIANT", "EFHISPT", "EFNHPIT",
  "EFTOTLT"
)

# Combine treated and donor university IDs
selected_units <- c(treated_unit, unitids_donors)

# Select variables and universities, and combine years
ef_data <- bind_rows(
  lapply(ef_list, function(df) {
    df %>%
      select(year, any_of(variables)) %>%
      mutate(
        across(
          -year,
          ~ suppressWarnings(as.numeric(as.character(.)))
        )
      ) %>%
      filter(UNITID %in% selected_units)
  })
) %>%
  arrange(UNITID, year)

#View(ef_data)

# Retrieve numeric IPEDS variables
get_num <- function(data, variable) {
  
  if (!variable %in% names(data)) {
    return(rep(NA_real_, nrow(data)))
  }
  
  x <- suppressWarnings(
    as.numeric(as.character(data[[variable]]))
  )
  
  x[x < 0] <- NA_real_
  
  return(x)
}

# Combine historical and modern counts
sum_reported <- function(old, new) {
  if_else(
    is.na(old) & is.na(new),
    NA_real_,
    coalesce(old, 0) + coalesce(new, 0)
  )
}

ef_cohort <- ef_data %>%
  filter(EFALEVEL == 4) %>%
  arrange(UNITID, year)


dim(ef_cohort)

ef_race <- ef_cohort %>%
  transmute(
    UNITID,
    year,
    EFALEVEL,
    
    # Historical variables
    EFRACE18 = get_num(ef_cohort, "EFRACE18"),
    EFRACE19 = get_num(ef_cohort, "EFRACE19"),
    EFRACE21 = get_num(ef_cohort, "EFRACE21"),
    EFRACE24 = get_num(ef_cohort, "EFRACE24"),
    
    # Modern variables
    EFBKAAT = get_num(ef_cohort, "EFBKAAT"),
    EFAIANT = get_num(ef_cohort, "EFAIANT"),
    EFHISPT = get_num(ef_cohort, "EFHISPT"),
    EFNHPIT = get_num(ef_cohort, "EFNHPIT"),
    EFTOTLT = get_num(ef_cohort, "EFTOTLT")
  )

ef_urm <- ef_race %>%
  mutate(
    
    reporting_system = case_when(
      year <= 2007 ~ "Historical",
      year %in% 2008:2009 ~ "Transition",
      year >= 2010 ~ "Modern"
    ),
    
    # Black students
    black = case_when(
      year <= 2007 ~ EFRACE18,
      year %in% 2008:2009 ~ sum_reported(EFRACE18, EFBKAAT),
      year >= 2010 ~ EFBKAAT
    ),
    
    # Hispanic students
    hispanic = case_when(
      year <= 2007 ~ EFRACE21,
      year %in% 2008:2009 ~ sum_reported(EFRACE21, EFHISPT),
      year >= 2010 ~ EFHISPT
    ),
    
    # American Indian or Alaska Native students
    native_american = case_when(
      year <= 2007 ~ EFRACE19,
      year %in% 2008:2009 ~ sum_reported(EFRACE19, EFAIANT),
      year >= 2010 ~ EFAIANT
    ),
    
    # Native Hawaiian or Pacific Islander students
    pacific_islander = EFNHPIT,
    
    # Total first-year cohort
    total_cohort = coalesce(
      if_else(EFTOTLT > 0, EFTOTLT, NA_real_),
      if_else(EFRACE24 > 0, EFRACE24, NA_real_)
    ),
    
    # Individual racial enrollment shares
    black_share = black / total_cohort,
    hispanic_share = hispanic / total_cohort,
    native_american_share = native_american / total_cohort,
    pacific_islander_share = pacific_islander / total_cohort,
    
    # Consistent three-group URM definition
    urm_count_3groups = black + hispanic + native_american,
    
    urm_share_3groups = urm_count_3groups / total_cohort,
    
    # Alternative four-group URM definition
    urm_count_4groups = case_when(
      year >= 2010 ~ urm_count_3groups + pacific_islander,
      TRUE ~ NA_real_
    ),
    
    urm_share_4groups = urm_count_4groups / total_cohort,
    
    # Convert proportions into percentages
    URM_PCT = urm_share_3groups * 100,
    URM_PCT_expanded = urm_share_4groups * 100,
    
    # Treatment indicators
    Treated = if_else(UNITID == treated_unit, 1L, 0L),
    Post = if_else(year >= 2014, 1L, 0L),
    Treatment = Treated * Post
    
  ) %>%
  arrange(UNITID, year)

#View(ef_urm)
str(ef_urm)
summary(ef_urm)

first_year <- ef_urm %>%
  select(
    UNITID,
    year,
    totalclass = total_cohort
  ) %>%
  arrange(UNITID, year)

#View(first_year)
# Verify one observation per institution-year

#Marge total class into admissions_data
admissions_data <- admissions_data %>%
  select(-any_of("totalclass")) %>%
  left_join(
    first_year,
    by = c("UNITID", "year")
  ) %>%
  mutate(
    pct_admitted = if_else(
      APPLCN > 0,
      ADMSSN / APPLCN * 100,
      NA_real_
    ),
    pct_yield = if_else(
      ADMSSN > 0,
      ENRLT / ADMSSN * 100,
      NA_real_
    )
  ) %>%
  arrange(UNITID, year)

#View(admissions_data)

#View(first_year)
JHU_First_Year <- first_year %>%
  filter(
    UNITID == treated_unit,
    year %in% 2004:2011
  ) %>%
  select(year, totalclass)

print(JHU_First_Year)

JHU_avg_First_Year <- mean(
  JHU_First_Year$totalclass,
  na.rm = TRUE
)

JHU_avg_First_Year

JHU_avg_URM <- ef_urm %>%
  filter(
    UNITID == 162928,
    year %in% 2004:2011
  ) %>%
  summarise(
    avg_URM_PCT = mean(URM_PCT, na.rm = TRUE)
  )

JHU_avg_URM


########################################################
#Pell
########################################################
sfa2004 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa0304_rv.csv")
sfa2005 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa0405_rv.csv")
sfa2006 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa0506_rv.csv")
sfa2007 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa0607_rv.csv")
sfa2008 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa0708_rv.csv")
sfa2009 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa0809_rv.csv")
sfa2010 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa0910_rv.csv")
sfa2011 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1011_rv.csv")
sfa2012 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1112_rv.csv")
sfa2013 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1213_rv.csv")
sfa2014 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1314_rv.csv")
sfa2015 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1415_rv.csv")
sfa2016 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1516_rv.csv")
sfa2017 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1617_rv.csv")
sfa2018 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1718_rv.csv")
sfa2019 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1819_rv.csv")
sfa2020 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa1920_rv.csv")
sfa2021 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa2021_rv.csv")
sfa2022 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa2122_rv.csv")
sfa2023 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa2223.csv")
sfa2024 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Financial Aid — Pell Grants and institutional grants (SFA) copy/sfa2324.csv")
names(sfa2024)

years <- 2004:2024
library(dplyr)

years <- 2004:2024

sfa_list <- list(
  sfa2004, sfa2005, sfa2006, sfa2007,
  sfa2008, sfa2009, sfa2010, sfa2011,
  sfa2012, sfa2013, sfa2014, sfa2015,
  sfa2016, sfa2017, sfa2018, sfa2019,
  sfa2020, sfa2021, sfa2022, sfa2023,
  sfa2024
)

# Add the corresponding year to each dataset
for (i in seq_along(sfa_list)) {
  sfa_list[[i]]$year <- years[i]
}

# Variables of interest
variables <- c(
  "UNITID", 
  "PGRNT_P", 
  "UPGRNTP"
)

# Combine treated and donor university IDs
selected_units <- c(treated_unit, unitids_donors)

# Select variables and universities, and combine years
sfa_data <- bind_rows(
  lapply(sfa_list, function(df) {
    df %>%
      select(year, any_of(variables)) %>%
      mutate(
        across(
          -year,
          ~ suppressWarnings(as.numeric(as.character(.)))
        )
      ) %>%
      filter(UNITID %in% selected_units)
  })
) %>%
  arrange(UNITID, year)



#Check the mean calculated by the full draft
#JHU_avg_Pell1 <- sfa_data %>%
 # filter(
  #  UNITID == 162928,
  #  year %in% 2009:2011
  #) %>%
 # summarise(
   # avg_Pell_PCT = mean(UPGRNTP, na.rm = TRUE)
  #)

#JHU_avg_Pell1
#  avg_Pell_PCT 10.66667 with PGRNT_P it was closer to the full draft
# JHU_avg_Pell1 12.66667 with UPGRNTP

#View(sfa_data)

###2004-2007 has to be filled with DoE data
library(readxl)

pell2004 <- read_excel("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Pell_OPE_Original/pell-inst-03-04.xls")
pell2005 <- read_excel("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Pell_OPE_Original/pell-inst-04-05.xls")
pell2006 <- read_excel("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Pell_OPE_Original/pell-inst-05-06.xls")
pell2007 <- read_excel("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Pell_OPE_Original/pell-inst-06-07.xls")
View(pell2004)
pell2008 <- read_excel("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Pell_OPE_Original/pell-inst-07-08.xls")

# Remove the first 6 rows
pell2004 <- pell2004[-c(1:6), ]

# Rename all seven columns
names(pell2004) <- c(
  "OPEID",
  "PELLID",
  "INSTITUTION",
  "STATE",
  "YEAR",
  "AWARDS",
  "Recipients"
)

# Remove unnecessary columns
pell2004 <- pell2004 %>%
  select(-STATE, -AWARDS)

#View(pell2004)


# Remove the first 6 rows
pell2005 <- pell2005[-c(1:6), ]

# Rename all seven columns
names(pell2005) <- c(
  "OPEID",
  "PELLID",
  "INSTITUTION",
  "STATE",
  "Type",
  "Recipients",
  "AWARDS"
)
#View(pell2005)
# Remove unnecessary columns
pell2005 <- pell2005 %>%
  select(-STATE, -Type,-AWARDS)

#View(pell2005)

pell2006 <- pell2006[-c(1:6), ]
#View(pell2006)
names(pell2006) <- c(
  "OPEID",
  "PELLID",
  "INSTITUTION",
  "STATE",
  "Type",
  "Recipients",
  "AWARDS"
)

# Remove unnecessary columns
pell2006 <- pell2006 %>%
  select(-STATE, -Type,-AWARDS)

#View(pell2006)


pell2007 <- pell2007[-c(1:6), ]
#View(pell2007)
names(pell2007) <- c(
  "OPEID",
  "PELLID",
  "INSTITUTION",
  "STATE",
  "Type",
  "Recipients",
  "AWARDS"
)

# Remove unnecessary columns
pell2007 <- pell2007 %>%
  select(-STATE, -Type,-AWARDS)

#View(pell2007)


pell2008 <- pell2008[-c(1:6), ]
#View(pell2008)
names(pell2008) <- c(
  "PELLID",
  "OPEID",
  "INSTITUTION",
  "CITY",
  "STATE",
  "Type",
  "Recipients",
  "AWARDS"
)

# Remove unnecessary columns
pell2008 <- pell2008 %>%
  select(-CITY,-STATE, -Type,-AWARDS)
#View(pell2008)

years <- 2004:2008

pell_list <- list(
  pell2004, pell2005, pell2006, pell2007, pell2008
)

years <- 2004:2008

pell_list <- list(
  pell2004, pell2005, pell2006, pell2007, pell2008
)

for (i in seq_along(pell_list)) {
  pell_list[[i]]$year <- years[i]
}

pell_master <- bind_rows(
  lapply(pell_list, function(df) {
    df %>%
      select(OPEID, PELLID, INSTITUTION, year, Recipients) %>%
      mutate(
        OPEID = as.numeric(OPEID),
        PELLID = as.character(PELLID),
        INSTITUTION = as.character(INSTITUTION),
        year = as.integer(year),
        Recipients = as.numeric(Recipients)
      )
  })
) %>%
  arrange(OPEID, year)

#View(pell_master)

########################################################
# OPEID crosswalk for the expanded donor pool
# 31 universities, excluding Tulane
########################################################

opeid_crosswalk <- data.frame(
  
  UNITID = c(
    162928, # Johns Hopkins
    164988, # Boston University
    165015, # Brandeis
    217156, # Brown
    110404, # Caltech
    211440, # Carnegie Mellon
    201645, # Case Western Reserve
    190150, # Columbia
    190415, # Cornell
    182670, # Dartmouth
    198419, # Duke
    139658, # Emory
    131496, # Georgetown
    166027, # Harvard
    166683, # MIT
    193900, # NYU
    147767, # Northwestern
    194824, # Rensselaer
    227757, # Rice
    243744, # Stanford
    168148, # Tufts
    144050, # Chicago
    135726, # Miami
    152080, # Notre Dame
    215062, # Pennsylvania
    195030, # Rochester
    123961, # USC
    221999, # Vanderbilt
    179867, # Washington University in St. Louis
    130794, # Yale
    197708  # Yeshiva
  ),
  
  OPEID = c(
    "00207700", # Johns Hopkins
    "00213000", # Boston University
    "00213300", # Brandeis
    "00340100", # Brown
    "00113100", # Caltech
    "00324200", # Carnegie Mellon
    "00302400", # Case Western Reserve
    "00270700", # Columbia
    "00271100", # Cornell
    "00257300", # Dartmouth
    "00292000", # Duke
    "00156400", # Emory
    "00144500", # Georgetown
    "00215500", # Harvard
    "00217800", # MIT
    "00278500", # NYU
    "00173900", # Northwestern
    "00280300", # Rensselaer
    "00360400", # Rice
    "00130500", # Stanford
    "00221900", # Tufts
    "00177400", # Chicago
    "00153600", # Miami
    "00184000", # Notre Dame
    "00337800", # Pennsylvania
    "00289400", # Rochester
    "00132800", # USC
    "00353500", # Vanderbilt
    "00252000", # Washington University in St. Louis
    "00142600", # Yale
    "00290300"  # Yeshiva
  )
)

########################################################
# Convert OPEID to numeric for historical Pell data
########################################################

opeid_crosswalk <- opeid_crosswalk %>%
  mutate(OPEID = as.numeric(OPEID)) %>%
  filter(UNITID %in% selected_units)




pell_master_18 <- pell_master %>%
  inner_join(opeid_crosswalk, by = "OPEID") %>%
  select(
    UNITID,
    INSTITUTION,
    year,
    Recipients
  ) %>%
  arrange(UNITID, year)

#View(pell_master_18)


ftenrollment_18 <- ef_data %>%
  filter(
    EFALEVEL == 21,
    UNITID %in% selected_units,
    year %in% 2004:2008
  ) %>%
  mutate(
    Ftenrollment = coalesce(
      get_num(., "EFTOTLT"),
      get_num(., "EFRACE24")
    )
  ) %>%
  select(UNITID, year, Ftenrollment) %>%
  arrange(UNITID, year)

#View(ftenrollment_18)


pell_master_18 <- pell_master_18 %>%
  left_join(
    ftenrollment_18,
    by = c("UNITID", "year")
  ) %>%
  arrange(UNITID, year)

#View(pell_master_18)

pell_master_18 <- pell_master_18 %>%
  mutate(
    Pell_PCT = (Recipients / Ftenrollment) * 100
  )

#View(pell_master_18)


# Check for duplicate university-year observations
stopifnot(
  !anyDuplicated(pell_master_18[c("UNITID", "year")])
)

# Merge historical Pell data with SFA data
sfa_data <- sfa_data %>%
  left_join(
    pell_master_18 %>%
      select(UNITID, year, Pell_PCT),
    by = c("UNITID", "year")
  ) %>%
  mutate(
    UPGRNTP = coalesce(UPGRNTP, Pell_PCT)
  ) %>%
  select(-Pell_PCT) %>%
  arrange(UNITID, year)

#View(sfa_data)

JHU_avg_Pell <- sfa_data %>%
  filter(
    UNITID == 162928,
    year %in% 2009:2011
  ) %>%
  summarise(
    avg_Pell_PCT = mean(UPGRNTP, na.rm = TRUE)
  )

JHU_avg_Pell

########################################################
#Gift
########################################################
f2004 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f0304_f2_rv.csv")
f2005 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f0405_f2_rv.csv")
f2006 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f0506_f2_rv.csv")
f2007 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f0607_f2_rv.csv")
f2008 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f0708_f2_rv.csv")
f2009 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f0809_f2_rv.csv")
f2010 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f0910_f2_rv.csv")
f2011 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1011_f2_rv.csv")
f2012 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1112_f2_rv.csv")
f2013 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1213_f2_rv.csv")
f2014 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1314_f2_rv.csv")
f2015 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1415_f2_rv.csv")
f2016 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1516_f2_rv.csv")
f2017 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1617_f2_rv.csv")
f2018 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1718_f2_rv.csv")
f2019 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1819_f2_rv.csv")
f2020 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f1920_f2_rv.csv")
f2021 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f2021_f2_rv.csv")
f2022 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f2122_f2_rv.csv")
f2023 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f2223_f2.csv")
f2024 <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Private non profit Finance/f2324_f2.csv")
names(f2023)

years <- 2004:2024

f_list <- list(
  f2004, f2005, f2006, f2007,
  f2008,f2009, f2010, f2011,
  f2012, f2013, f2014, f2015,
  f2016, f2017, f2018,f2019,
  f2020, f2021, f2022, f2023,
  f2024)

for (i in seq_along(f_list)) {
  f_list[[i]]$year <- years[i]
}

variables <- c(
  "UNITID",
  "F2D08",
  "F2D082",
  "F2D08A",
  "F2D082A",
  "F2D08B",
  "F2D082B"
)

# Select variables and universities, and combine years
f_data <- bind_rows(
  lapply(f_list, function(df) {
    df %>%
      select(year, any_of(variables)) %>%
      mutate(
        across(
          -year,
          ~ suppressWarnings(as.numeric(as.character(.)))
        )
      ) %>%
      filter(UNITID %in% selected_units)
  })
) %>%
  arrange(UNITID, year)

#View(f_data)

##########################################
#consideration of inflation: multiplier
###########################################

inflation_data <- data.frame(
  year = 2004:2024,
  CPI = c(
    188.883, # 2004
    195.292, # 2005
    201.592, # 2006
    207.342, # 2007
    215.303, # 2008
    214.537, # 2009
    218.056, # 2010
    224.939, # 2011
    229.594, # 2012
    232.957, # 2013
    236.736, # 2014
    237.017, # 2015
    240.007, # 2016
    245.120, # 2017
    251.107, # 2018
    255.657, # 2019
    258.811, # 2020
    270.970, # 2021
    292.655, # 2022
    304.702, # 2023
    313.689  # 2024
  )
)



# Convert to 2024 constant dollars
inflation_data <- inflation_data %>%
  mutate(
    inflation_multiplier = CPI[year == 2024] / CPI
  )

##########################################
# Adjust financial data for inflation
##########################################

f_data <- f_data %>%
  select(-any_of(c("CPI", "inflation_multiplier"))) %>%
  left_join(
    inflation_data,
    by = "year"
  ) %>%
  mutate(
    across(
      c(
        F2D08,
        F2D082,
        F2D08A,
        F2D082A,
        F2D08B,
        F2D082B
      ),
      ~ .x * inflation_multiplier,
      .names = "{.col}_real"
    )
  ) %>%
  arrange(UNITID, year)

#View(f_data)

JHU_avg_gifts <- f_data %>%
  filter(
    UNITID == 162928,
    year %in% 2004:2011
  ) %>%
  summarise(
    Average_Gifts_Nominal = mean(F2D08, na.rm = TRUE),
    Average_Gifts_Real = mean(F2D08_real, na.rm = TRUE),
    N_Gifts = sum(!is.na(F2D08_real))
  )

options(scipen = 999)

JHU_avg_gifts



########################################################
#Tuition Cost
########################################################
ic2004ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2004_ay.csv")
ic2005ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2005_ay.csv")
ic2006ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2006_ay.csv")
ic2007ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2007_ay.csv")
ic2008ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2008_ay.csv")
ic2009ay <- read.csv(
  "/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2009_ay.csv",
  row.names = NULL
)

ic2010ay <- read.csv(
  "/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2010_ay.csv",
  row.names = NULL
)

ic2011ay <- read.csv(
  "/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2011_ay.csv",
  row.names = NULL
)

ic2012ay <- read.csv(
  "/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2012_ay.csv",
  row.names = NULL
)
ic2013ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2013_ay.csv")
ic2014ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2014_ay.csv")
ic2015ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2015_ay.csv")
ic2016ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2016_ay.csv")
ic2017ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2017_ay.csv")
ic2018ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2018_ay.csv")
ic2019ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2019_ay.csv")
ic2020ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2020_ay.csv")
ic2021ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2021_ay.csv")
ic2022ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2022_ay.csv")
ic2023ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /ic2023_ay.csv")
ic2024ay <- read.csv("/Users/RekaFujii4/Desktop/Final Project/Original Data copy/Institutional Charactoristics /cost1_2024.csv")


years <- 2004:2024
fix_columns <- function(df) {
  
  if (names(df)[1] == "row.names" &&
      names(df)[2] == "UNITID") {
    
    original_names <- names(df)[-1]
    
    # Verify that the extra last column is empty
    last_col <- df[[ncol(df)]]
    
    stopifnot(
      all(is.na(last_col) | trimws(as.character(last_col)) == "")
    )
    
    # Remove the extra last column
    df <- df[, -ncol(df), drop = FALSE]
    
    # Correct the column names
    names(df) <- original_names
  }
  
  return(df)
}

ic2009ay <- fix_columns(ic2009ay)
ic2010ay <- fix_columns(ic2010ay)
ic2011ay <- fix_columns(ic2011ay)
ic2012ay <- fix_columns(ic2012ay)
icay_list <- list(
  ic2004ay, ic2005ay, ic2006ay, ic2007ay,
  ic2008ay, ic2009ay, ic2010ay, ic2011ay,
  ic2012ay, ic2013ay, ic2014ay, ic2015ay,
  ic2016ay, ic2017ay, ic2018ay, ic2019ay,
  ic2020ay, ic2021ay, ic2022ay, ic2023ay,
  ic2024ay
)


for (i in seq_along(icay_list)) {
  icay_list[[i]]$year <- years[i]
}
variables <- c("UNITID", "TUITION3")

tuition_data <- bind_rows(
  lapply(icay_list, function(df) {
    df %>%
      select(year, any_of(variables)) %>%
      mutate(
        across(
          -year,
          ~ suppressWarnings(as.numeric(as.character(.)))
        )
      ) %>%
      filter(UNITID %in% selected_units)
  })
) %>%
  arrange(UNITID, year)

#View(tuition_data)
dim(tuition_data)


##########################################
# Adjust tuition cost for inflation
##########################################

tuition_data <- tuition_data %>%
  select(-any_of(c("CPI", "inflation_multiplier"))) %>%
  left_join(
    inflation_data,
    by = "year"
  ) %>%
  mutate(
    TUITION3_real = TUITION3 * inflation_multiplier
  ) %>%
  arrange(UNITID, year)

#View(tuition_data)


JHU_avg_tuition <- tuition_data %>%
  filter(
    UNITID == 162928,
    year %in% 2004:2011
  ) %>%
  summarise(
    Average_Tuition_Nominal = mean(TUITION3, na.rm = TRUE),
    Average_Tuition_Real = mean(TUITION3_real, na.rm = TRUE),
    N_Tuition = sum(!is.na(TUITION3_real))
  )

JHU_avg_tuition


########################################################
# Merge all datasets
########################################################
admissions_clean <- admissions_data %>%
  select(
    UNITID,
    year,
    SATVR25,
    SATMT25,
    APPLCN,
    ADMSSN,
    ENRLT,
    ENRLFT,
    ENRLPT,
    totalclass,
    pct_admitted,
    pct_yield
  )
urm_clean <- ef_urm %>%
  select(
    UNITID,
    year,
    black,
    hispanic,
    native_american,
    pacific_islander,
    total_cohort,
    URM_PCT,
    URM_PCT_expanded
  )

pell_clean <- sfa_data %>%
  select(
    UNITID,
    year,
    PGRNT_P,
    UPGRNTP
  ) %>%
  mutate(year = year - 1)

gift_clean <- f_data %>%
  select(
    UNITID,
    year,
    F2D08,
    F2D082,
    F2D08A,
    F2D082A,
    F2D08B,
    F2D082B,
    F2D08_real,
    F2D082_real,
    F2D08A_real,
    F2D082A_real,
    F2D08B_real,
    F2D082B_real
  )

tuition_clean <- tuition_data %>%
  select(
    UNITID,
    year,
    TUITION3,
    TUITION3_real
  )

datasets <- list(
  Admissions = admissions_clean,
  URM = urm_clean,
  Pell = pell_clean,
  Gifts = gift_clean,
  Tuition = tuition_clean
)

dataset_check <- data.frame(
  Dataset = names(datasets),
  Rows = sapply(datasets, nrow),
  Universities = sapply(
    datasets,
    function(df) n_distinct(df$UNITID)
  ),
  Duplicates = sapply(
    datasets,
    function(df) {
      sum(duplicated(df[c("UNITID", "year")]))
    }
  )
)

print(dataset_check)

master_data <- expand.grid(
  UNITID = selected_units,
  year = 2004:2024
) %>%
  left_join(admissions_clean, by = c("UNITID", "year")) %>%
  left_join(urm_clean, by = c("UNITID", "year")) %>%
  left_join(pell_clean, by = c("UNITID", "year")) %>%
  left_join(gift_clean, by = c("UNITID", "year")) %>%
  left_join(tuition_clean, by = c("UNITID", "year")) %>%
  left_join(inflation_data, by = "year") %>%
  arrange(UNITID, year)

#View(master_data)
dim(master_data)

#Add treatment indicators and gifts per student
########################################################
# Update financial variables and treatment indicators
# Before renaming original IPEDS variables
########################################################

master_data <- master_data %>%
  mutate(
    # Treatment indicators
    Treated = if_else(UNITID == 162928, 1L, 0L),
    Post = if_else(year >= 2012, 1L, 0L),
    Treatment = Treated * Post,
    
    # Total gifts per student: F2D08
    gifts_t_perstudent = if_else(
      totalclass > 0,
      F2D08_real / totalclass,
      NA_real_
    ),
    
    # Unrestricted gifts per student: F2D082
    gifts_u_perstudent = if_else(
      totalclass > 0,
      F2D082_real / totalclass,
      NA_real_
    )
  ) %>%
  arrange(UNITID, year)
#View(master_data)

#View(master_data)
#View(master_data)
dim(master_data)

########################################################
# Rename variables based on the original legacy dataset
########################################################

########################################################
# University names: Expanded donor pool
# 38 universities (1 treated + 37 controls)
# Excluded: Yeshiva and Pepperdine
# Added: 7 universities
########################################################

university_names <- data.frame(
  UnitID = c(
    162928, # Johns Hopkins (Treated)
    164924, # Boston College (NEW)
    164988, # Boston University
    165015, # Brandeis
    217156, # Brown
    211291, # Bucknell (NEW)
    110404, # Caltech
    211440, # Carnegie Mellon
    201645, # Case Western Reserve
    190150, # Columbia
    190415, # Cornell
    182670, # Dartmouth
    198419, # Duke
    139658, # Emory
    131469, # George Washington (NEW)
    131496, # Georgetown
    166027, # Harvard
    213543, # Lehigh (NEW)
    166683, # MIT
    193900, # NYU
    147767, # Northwestern
    194824, # Rensselaer
    227757, # Rice
    243744, # Stanford
    168148, # Tufts
    160755, # Tulane
    144050, # Chicago
    135726, # Miami
    152080, # Notre Dame
    215062, # Pennsylvania
    233374, # Richmond (NEW)
    195030, # Rochester
    123961, # USC
    221999, # Vanderbilt
    216597, # Villanova (NEW)
    199847, # Wake Forest (NEW)
    179867, # WUSTL
    130794  # Yale
  ),
  
  Institution_Name = c(
    "Johns Hopkins",
    "Boston College",
    "Boston University",
    "Brandeis",
    "Brown",
    "Bucknell",
    "Caltech",
    "Carnegie Mellon",
    "Case Western Reserve",
    "Columbia",
    "Cornell",
    "Dartmouth",
    "Duke",
    "Emory",
    "George Washington",
    "Georgetown",
    "Harvard",
    "Lehigh",
    "MIT",
    "NYU",
    "Northwestern",
    "Rensselaer",
    "Rice",
    "Stanford",
    "Tufts",
    "Tulane",
    "U. Chicago",
    "Miami",
    "Notre Dame",
    "Pennsylvania",
    "Richmond",
    "Rochester",
    "USC",
    "Vanderbilt",
    "Villanova",
    "Wake Forest",
    "WUSTL",
    "Yale"
  ),
  
  stringsAsFactors = FALSE
)
########################################################
# Restrict to selected universities
########################################################

university_names <- university_names %>%
  filter(UnitID %in% selected_units)

########################################################
# Rename institutional identification variables
########################################################

master_data <- master_data %>%
  rename(
    UnitID = any_of("UNITID"),
    Year = any_of("year")
  )

########################################################
# Restrict university names to selected institutions
########################################################

university_names <- university_names %>%
  filter(UnitID %in% selected_units)

########################################################
# Merge institution names into master data
########################################################
########################################################
# Create school year and fiscal year
########################################################

master_data <- master_data %>%
  mutate(
    SchoolYear = paste0(Year, "-", Year),
    Fiscal_Year = Year
  )

########################################################
# Reorder master dataset using original IPEDS variables
########################################################

master_data <- master_data %>%
  select(
    # Institutional information
    UnitID,
    Institution_Name,
    Year,
    SchoolYear,
    Fiscal_Year,
    
    # Academic preparation
    SATVR25,
    SATMT25,
    
    # Tuition
    TUITION3,
    TUITION3_real,
    
    # Admissions and enrollment
    totalclass,
    total_cohort,
    APPLCN,
    ADMSSN,
    ENRLT,
    ENRLFT,
    ENRLPT,
    pct_admitted,
    pct_yield,
    
    # Racial diversity
    black,
    hispanic,
    native_american,
    pacific_islander,
    URM_PCT,
    URM_PCT_expanded,
    
    # Socioeconomic diversity
    PGRNT_P,
    UPGRNTP,
    
    # Financial variables: nominal
    F2D08,
    F2D082,
    F2D08A,
    F2D082A,
    F2D08B,
    F2D082B,
    
    # Financial variables: inflation-adjusted
    F2D08_real,
    F2D082_real,
    F2D08A_real,
    F2D082A_real,
    F2D08B_real,
    F2D082B_real,
    
    # Gifts per student
    gifts_t_perstudent,
    gifts_u_perstudent,
    
    # Inflation
    CPI,
    inflation_multiplier,
    
    # Remaining variables
    everything()
  ) %>%
  arrange(UnitID, Year)

dim(master_data)
########################################################
# Create academic year and fiscal year variables
########################################################

master_data <- master_data %>%
  mutate(
    SchoolYear = paste0(Year, "-", Year),
    Fiscal_Year = Year
  )

#View(master_data)
#dim(master_data)



########################################################
# Rename variables to match the original master_data
########################################################
########################################################
# Rename variables to match the original master_data
# Safe to run multiple times
########################################################

rename_vars <- c(
  
  # Academic preparation
  SAT_Verbal = "SATVR25",
  SAT_Math = "SATMT25",
  
  # Tuition
  tuitioncost = "TUITION3",
  tuitioncost_real = "TUITION3_real",
  
  # Admissions and enrollment
  Applicants = "APPLCN",
  Admitted = "ADMSSN",
  Enrolled_FT = "ENRLFT",
  Enrolled_PT = "ENRLPT",
  Admission_PCT = "pct_admitted",
  Yield_PCT = "pct_yield",
  First_Year_Cohort = "total_cohort",
  
  # Racial diversity
  Black_Total = "black",
  Hispanic_Total = "hispanic",
  Native_American_Total = "native_american",
  Pacific_Islander_Total = "pacific_islander",
  
  # Socioeconomic diversity
  Pell_PCT_First_Time = "PGRNT_P",
  Pell_PCT_All = "UPGRNTP",
  
  # Financial variables
  Gifts_Grants_Total = "F2D08",
  Gifts_Grants_Unrestricted = "F2D082",
  Gifts_Total = "F2D08A",
  Gifts_Unrestricted = "F2D082A",
  Grants_Contracts_Total = "F2D08B",
  Grants_Contracts_Unrestricted = "F2D082B",
  
  # Inflation-adjusted financial variables
  Gifts_Grants_Total_real = "F2D08_real",
  Gifts_Grants_Unrestricted_real = "F2D082_real",
  Gifts_Total_real = "F2D08A_real",
  Gifts_Unrestricted_real = "F2D082A_real",
  Grants_Contracts_Total_real = "F2D08B_real",
  Grants_Contracts_Unrestricted_real = "F2D082B_real",
  
  # Gifts per student
  Gifts_Per_Student_real = "gifts_t_perstudent",
  Unrestricted_Gifts_Per_Student_real = "gifts_u_perstudent"
)

master_data <- master_data %>%
  rename(any_of(rename_vars))

View(master_data)
########################################################
# Create missing variables
########################################################

master_data <- master_data %>%
  mutate(
    # Academic and fiscal year
    SchoolYear = paste0(Year, "-", Year),
    Fiscal_Year = Year,
    
    # Total URM students
    URM_Total = Black_Total +
      Hispanic_Total +
      Native_American_Total,
    
    # Compatible with original SCM code
    gifts_t = Gifts_Per_Student_real,
    gifts_u = Gifts_Grants_Unrestricted_real,
    sec.Pell_PCT = Pell_PCT_All
  )

########################################################
# Match the original column order
########################################################

master_data <- master_data%>%
  select(all_of(names(master_data))) %>%
  arrange(UnitID, Year)




write.csv(
  master_data,
  "/Users/RekaFujii4/Desktop/Final Project/master_data_38.csv",
  row.names = FALSE)

names(master_data)
