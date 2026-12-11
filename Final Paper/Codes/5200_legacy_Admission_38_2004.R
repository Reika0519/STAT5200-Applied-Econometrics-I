# install.packages("gt")
library(Synth)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(scales)
library(gt)

###############################################################################
#Start from here
###############################################################################

legacy_gift <- read.csv("/Users/RekaFujii4/Desktop/Final Project/master_data_38.csv")
names(legacy_gift)
str(legacy_gift)
#View(legacy_gift)
unique(legacy_gift$UnitID)

legacy_gift <- legacy_gift %>%
  filter(
    Institution_Name != "Wake Forest",
    Institution_Name != "Tulane")
unique(legacy_gift$UnitID)





########################################################
# JHU predictor averages: 2004–2010
########################################################

calculate_predictors <- function(data) {
  
  data %>%
    summarise(
      
      Average_Tuition = mean(
        tuitioncost_real[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      ),
      
      Average_Class_Size = mean(
        totalclass[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      ),
      
      Average_SAT_Verbal = mean(
        SAT_Verbal[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      ),
      
      Average_SAT_Math = mean(
        SAT_Math[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      ),
      
      Average_URM_PCT = mean(
        URM_PCT[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      ),
      
      Average_Gifts_Per_Student = mean(
        gifts_t[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      ),
      
      Average_Pell_PCT = mean(
        Pell_PCT_All[Fiscal_Year %in% 2009:2010],
        na.rm = TRUE
      ),
      
      Average_Admission_PCT = mean(
        Admission_PCT[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      ),
      
      Average_Yield_PCT = mean(
        Yield_PCT[Fiscal_Year %in% 2004:2010],
        na.rm = TRUE
      )
    )
}

########################################################
# Calculate JHU and donor pool averages
########################################################

JHU_avg_predictors <- legacy_gift %>%
  filter(UnitID == 162928) %>%
  calculate_predictors()

Donor_pool_avg <- legacy_gift %>%
  filter(UnitID != 162928) %>%
  calculate_predictors()


########################################################
# Compare JHU and donor pool averages
########################################################

Predictor_comparison <- data.frame(
  
  Variables = names(JHU_avg_predictors),
  
  Period = c(
    "2004-2010",  # Tuition
    "2004-2010",  # Class size
    "2004-2010",  # SAT Verbal
    "2004-2010",  # SAT Math
    "2004-2010",  # URM
    "2004-2010",  # Gifts
    "2009-2010",  # Pell all
    "2004-2010",  # Admission rate
    "2004-2010"   # Yield rate
  ),
  
  JHU = as.numeric(JHU_avg_predictors[1, ]),
  
  Donor_Pool = as.numeric(Donor_pool_avg[1, ])
)

Predictor_comparison <- Predictor_comparison %>%
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  )

options(scipen = 999)

Predictor_comparison
#                  Variables    Period       JHU Donor_Pool
#1           Average_Tuition 2004-2010  54085.90   51908.01
#2        Average_Class_Size 2004-2010   1285.71    1700.93
#3        Average_SAT_Verbal 2004-2010    628.57     634.75
#4          Average_SAT_Math 2004-2010    657.14     658.33
#5           Average_URM_PCT 2004-2010     12.93      14.04
#6 Average_Gifts_Per_Student 2004-2010 569912.54  218890.46
#7          Average_Pell_PCT 2009-2010     13.50      15.12
#8     Average_Admission_PCT 2004-2010     27.94      29.42
#9         Average_Yield_PCT 2004-2010     30.67      39.49

########################################################
# Figure 1: UMR, Pell grant, and SAT Verbal and Math
# Trends in outcomes: JHU vs. donor pool
########################################################

figure1_data <- legacy_gift %>%
  mutate(
    Group = ifelse(
      UnitID == 162928,
      "JHU",
      "Comparison universities before weighting"
    )
  ) %>%
  group_by(Fiscal_Year, Group) %>%
  summarise(
    URM = mean(URM_PCT, na.rm = TRUE),
    Pell = mean(sec.Pell_PCT, na.rm = TRUE),
    SAT_Verbal = mean(SAT_Verbal, na.rm = TRUE),
    SAT_Math = mean(SAT_Math, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Fiscal_Year, Group)

#View(figure1_data)

########################################################
# Plotting function with outcome-specific time periods
########################################################

plot_trend <- function(data, outcome, ylabel, title,
                       start_year, end_year) {
  
  plot_data <- data %>%
    filter(
      Fiscal_Year >= start_year,
      Fiscal_Year <= end_year
    )
  
  ggplot(
    plot_data,
    aes(
      x = Fiscal_Year,
      y = .data[[outcome]],
      linetype = Group,
      color = Group
    )
  ) +
    
    geom_line(linewidth = 0.9) +
    
    # Treatment year
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_color_manual(
      values = c(
        "JHU" = "magenta",
        "Comparison universities before weighting" = "gray50"
      ),
      breaks = c(
        "JHU",
        "Comparison universities before weighting"
      )
    ) +
    
    scale_linetype_manual(
      values = c(
        "JHU" = "solid",
        "Comparison universities before weighting" = "dashed"
      ),
      breaks = c(
        "JHU",
        "Comparison universities before weighting"
      )
    ) +
    
    scale_x_continuous(
      limits = c(start_year, end_year),
      breaks = sort(unique(c(
        seq(start_year, end_year, by = 2),
        end_year
      )))
    ) +
    
    labs(
      x = "Fiscal Year",
      y = ylabel,
      title = title,
      linetype = NULL,
      color = NULL
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "top",
      
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      plot.title = element_text(
        size = 12,
        face = "bold"
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
}

########################################################
# Figure 2: Financial characteristics
# JHU vs. donor pool before weighting
########################################################

figure2_data <- legacy_gift %>%
  mutate(
    Group = ifelse(
      UnitID == 162928,
      "JHU",
      "Comparison universities before weighting"
    )
  ) %>%
  group_by(Fiscal_Year, Group) %>%
  summarise(
    Pell = mean(sec.Pell_PCT, na.rm = TRUE),
    Tuition = mean(tuitioncost_real, na.rm = TRUE),
    Total_Gifts = mean(Gifts_Grants_Total_real, na.rm = TRUE),
    Gifts_Per_Student = mean(gifts_t, na.rm = TRUE),
    URM = mean(URM_PCT, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Fiscal_Year, Group)

########################################################
# Plotting function for financial characteristics
########################################################

plot_financial <- function(data, outcome, ylabel, title,
                           start_year, end_year,
                           y_labels = waiver()) {
  
  plot_data <- data %>%
    filter(
      Fiscal_Year >= start_year,
      Fiscal_Year <= end_year
    )
  
  ggplot(
    plot_data,
    aes(
      x = Fiscal_Year,
      y = .data[[outcome]],
      linetype = Group,
      color = Group
    )
  ) +
    
    geom_line(linewidth = 0.9) +
    
    # Treatment year
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_color_manual(
      values = c(
        "JHU" = "magenta",
        "Comparison universities before weighting" = "gray50"
      ),
      breaks = c(
        "JHU",
        "Comparison universities before weighting"
      )
    ) +
    
    scale_linetype_manual(
      values = c(
        "JHU" = "solid",
        "Comparison universities before weighting" = "dashed"
      ),
      breaks = c(
        "JHU",
        "Comparison universities before weighting"
      )
    ) +
    
    scale_x_continuous(
      limits = c(start_year, end_year),
      breaks = sort(unique(c(
        seq(start_year, end_year, by = 2),
        end_year
      )))
    ) +
    
    scale_y_continuous(labels = y_labels) +
    
    labs(
      x = "Fiscal Year",
      y = ylabel,
      title = title,
      linetype = NULL,
      color = NULL
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "top",
      
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      plot.title = element_text(
        size = 12,
        face = "bold"
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
}

########################################################
# Figure 2(a): Pell Grant recipients (2009–2024)
########################################################

p5 <- plot_financial(
  data = figure2_data,
  outcome = "Pell",
  ylabel = "Pell Grant recipients (%)",
  title = "(a) Pell Grant recipient enrollment",
  start_year = 2009,
  end_year = 2023
)

#p5

########################################################
# Figure 2(b): Tuition cost (2004–2024)
########################################################

p6 <- plot_financial(
  data = figure2_data,
  outcome = "Tuition",
  ylabel = "Annual tuition (2024 dollars)",
  title = "(b) Tuition cost",
  start_year = 2004,
  end_year = 2024,
  y_labels = label_dollar()
)

#p6

########################################################
# Figure 2(c): Total gifts per student (2004–2024)
########################################################

p7 <- plot_financial(
  data = figure2_data,
  outcome = "Gifts_Per_Student",
  ylabel = "Gifts, grants, and contracts per student (2024 dollars)",
  title = "(c) Gifts, grants, and contracts per entering student",
  start_year = 2004,
  end_year = 2024,
  y_labels = label_dollar(
    scale = 1e-3,
    suffix = "K"
  )
)

#p7
########################################################
# Figure 2(d): URM enrollment (2004–2023)
########################################################

p8 <- plot_trend(
  data = figure2_data,
  outcome = "URM",
  ylabel = "Underrepresented minority students (%)",
  title = "(d) Underrepresented minority enrollment",
  start_year = 2004,
  end_year = 2023
)

#p8

########################################################
# Combine three financial figures
########################################################

Figure2 <- (p5 | p6) /
  (p7 | p8)

Figure2 <- Figure2 +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

Figure2
############################################

########################################################
# Prepare variables for Synthetic Control Method
########################################################

legacy_gift <- as.data.frame(legacy_gift)

legacy_gift$ID <- as.numeric(as.factor(legacy_gift$UnitID))

legacy_gift$Institution_Name <- as.character(legacy_gift$Institution_Name)

legacy_gift$tuitioncost <- as.numeric(legacy_gift$tuitioncost_real)
legacy_gift$totalclass <- as.numeric(legacy_gift$totalclass)
legacy_gift$SAT_Verbal <- as.numeric(legacy_gift$SAT_Verbal)
legacy_gift$SAT_Math <- as.numeric(legacy_gift$SAT_Math)
legacy_gift$URM_PCT <- as.numeric(legacy_gift$URM_PCT)
legacy_gift$sec.Pell_PCT <- as.numeric(legacy_gift$sec.Pell_PCT)
legacy_gift$gifts_t <- as.numeric(legacy_gift$gifts_t)
legacy_gift$Fiscal_Year <- as.numeric(legacy_gift$Fiscal_Year)


########################################################
# Study design
########################################################
treated_id <- unique(legacy_gift$ID[legacy_gift$UnitID == 162928])
treated_id
control_ids <- c(1:10, 12:36)
all_ids <- sort(c(treated_id, control_ids))
pre_years <- 2004:2010
post_years <- 2011:2023
years <- c(pre_years, post_years)


#URM PHUDCFILY
dataprep.out.urm <-
  dataprep(foo = legacy_gift,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2004:2010,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2010 , "mean"),
             list("gifts_t" , 2004:2010 , "mean")
           ),
           dependent = "URM_PCT",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = 11,
           controls.identifier = c(1:10,12:36),
           time.optimize.ssr = 2004:2010,
           time.plot = 2004:2023
  )
synth.out.urm <- synth(data.prep.obj = dataprep.out.urm,
                       optimxmethod = "BFGS")

synth.tables.urm  <- synth.tab(dataprep.res = dataprep.out.urm ,
                               synth.res = synth.out.urm)

synth.tables.urm $tab.pred#[1:5, ]
#Treated  Synthetic Sample Mean
#tuitioncost                     54085.901  53930.448   51915.842
#totalclass                       1285.714   1291.189    1707.955
#SAT_Verbal                        628.571    628.988     635.278
#SAT_Math                          657.143    666.167     659.347
#URM_PCT                            12.933     12.935      14.190
#special.sec.Pell_PCT.2009.2010     13.500     14.375      15.057
#special.gifts_t.2004.2010      569912.536 293565.483  222220.002

synth.tables.urm$tab.w
# > synth.tables.urm$tab.w
#    w.weights           unit.names unit.numbers
# 1      0.104              Caltech            1
# 2      0.003                  USC            2
# 3      0.000                 Yale            3
# 4      0.238    George Washington            4
# 5      0.001           Georgetown            5
# 6      0.005                Miami            6
# 7      0.001                Emory            7
# 8      0.000           U. Chicago            8
# 9      0.000         Northwestern            9
# 10     0.001           Notre Dame           10
# 12     0.002       Boston College           12
# 13     0.003    Boston University           13
# 14     0.001             Brandeis           14
# 15     0.000              Harvard           15
# 16     0.305                  MIT           16
# 17     0.000                Tufts           17
# 18     0.000                WUSTL           18
# 19     0.000            Dartmouth           19
# 20     0.000             Columbia           20
# 21     0.001              Cornell           21
# 22     0.001                  NYU           22
# 23     0.003           Rensselaer           23
# 24     0.005            Rochester           24
# 25     0.000                 Duke           25
# 26     0.004 Case Western Reserve           26
# 27     0.304             Bucknell           27
# 28     0.002      Carnegie Mellon           28
# 29     0.005               Lehigh           29
# 30     0.001         Pennsylvania           30
# 31     0.004            Villanova           31
# 32     0.000                Brown           32
# 33     0.001           Vanderbilt           33
# 34     0.001                 Rice           34
# 35     0.004             Richmond           35
# 36     0.001             Stanford           36
########################################################
# Extract actual and synthetic URM outcomes
########################################################

Ydata_urm <- data.frame(
  
  year = as.numeric(
    rownames(dataprep.out.urm$Y1plot)
  ),
  
  Actual = as.numeric(
    dataprep.out.urm$Y1plot
  ),
  
  Synthetic = as.numeric(
    dataprep.out.urm$Y0plot %*%
      synth.out.urm$solution.w
  )
)

Ydata_urm$Gap <- Ydata_urm$Actual -
  Ydata_urm$Synthetic

Ydata_urm

########################################################
# URM: Estimated treatment effects for Johns Hopkins
########################################################

actual_urm <- Ydata_urm$Actual[
  Ydata_urm$year %in% post_years
]

synthetic_urm <- Ydata_urm$Synthetic[
  Ydata_urm$year %in% post_years
]

########################################################
# Calculate estimated treatment effects
########################################################

actual_mean_urm <- mean(actual_urm)

synthetic_mean_urm <- mean(synthetic_urm)

diff.observed_urm <- actual_mean_urm -
  synthetic_mean_urm

relative_effect_urm <- (
  diff.observed_urm / synthetic_mean_urm
) * 100

symmetric_difference_urm <- (
  diff.observed_urm /
    mean(c(actual_mean_urm, synthetic_mean_urm))
) * 100

########################################################
# Summary of estimated treatment effects
########################################################

URM_effect_summary <- data.frame(
  
  Actual_Mean = actual_mean_urm,
  
  Synthetic_Mean = synthetic_mean_urm,
  
  Average_Treatment_Effect = diff.observed_urm,
  
  Relative_Effect_PCT = relative_effect_urm,
  
  Symmetric_Difference_PCT = symmetric_difference_urm
)

URM_effect_summary
########################################################
# Plot actual vs. synthetic Johns Hopkins
########################################################

p_URM <- ggplot(Ydata_urm, aes(x = year)) +
  
  geom_line(
    aes(y = Actual,
        color = "Johns Hopkins",
        linetype = "Johns Hopkins"),
    linewidth = 1
  ) +
  
  geom_line(
    aes(y = Synthetic,
        color = "Synthetic Johns Hopkins",
        linetype = "Synthetic Johns Hopkins"),
    linewidth = 1
  ) +
  
  # Treatment year
  geom_vline(
    xintercept = 2011,
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  # Line colors
  scale_color_manual(
    values = c(
      "Johns Hopkins" = "magenta",
      "Synthetic Johns Hopkins" = "grey50"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  # Line types
  scale_linetype_manual(
    values = c(
      "Johns Hopkins" = "solid",
      "Synthetic Johns Hopkins" = "dashed"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  # X-axis
  scale_x_continuous(
    breaks = c(seq(2004, 2023, by = 4), 2023)
  ) +
  
  # Y-axis
  scale_y_continuous(
    breaks = seq(5, 35, by = 5)
  ) +
  
  coord_cartesian(
    xlim = c(2004, 2023),
    ylim = c(1, 35)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "Percent URM students",
    color = NULL,
    linetype = NULL
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "top",
    
    panel.border = element_rect(
      color = "grey50",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_URM

########################################################
# URM: Gap between actual and synthetic Johns Hopkins
# Following Figure 3 of Abadie et al. (2010)
########################################################

p_URM_gap <- ggplot(
  Ydata_urm,
  aes(x = year, y = Gap)
) +
  
  # Estimated treatment effect
  geom_line(
    color = "magenta",
    linewidth = 1.2
  ) +
  
  # Horizontal zero line
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.8,
    color = "black"
  ) +
  
  # Treatment year
  geom_vline(
    xintercept = min(post_years),
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  # Y-axis: labels every 5 percentage points
  scale_y_continuous(
    breaks = seq(-20, 20, by = 5)
  ) +

  # X-axis and Y-axis ranges
  coord_cartesian(
    xlim = c(2003.5, 2023.5),
    ylim = c(-20, 20),
    expand = FALSE
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_URM_gap

########################################################
# URM: OLS significance tests for Johns Hopkins
########################################################

n_urm <- length(actual_urm)

stopifnot(
  n_urm > 1,
  length(actual_urm) == length(synthetic_urm),
  all(is.finite(actual_urm)),
  all(is.finite(synthetic_urm)),
  all(actual_urm > 0),
  all(synthetic_urm > 0)
)

l_urm <- data.frame(
  y = c(actual_urm, synthetic_urm),
  tr = c(rep(1, n_urm), rep(0, n_urm))
)

########################################################
# Original-scale OLS
########################################################

OLS_JHU_urm <- lm(y ~ tr, data = l_urm)

summary(OLS_JHU_urm)


########################################################
# URM: Random permutation test (JHU)
########################################################

number_of_permutations <- 50000

diff.random_urm <- numeric(number_of_permutations)

combined_urm <- c(actual_urm, synthetic_urm)

set.seed(47)

########################################################
# Conduct random permutations
########################################################

for (i in seq_len(number_of_permutations)) {
  
  shuffled <- sample(
    combined_urm,
    length(combined_urm),
    replace = FALSE
  )
  
  a.random <- shuffled[1:n_urm]
  
  b.random <- shuffled[(n_urm + 1):(2 * n_urm)]
  
  diff.random_urm[i] <- mean(a.random) -
    mean(b.random)
}

########################################################
# Verify permutation distribution
########################################################

stopifnot(
  length(diff.random_urm) == number_of_permutations,
  all(is.finite(diff.random_urm)),
  sd(diff.random_urm) > 0
)

########################################################
# Calculate two-sided permutation p-value
########################################################

NumberTimesDiffhappenbychance_urm <- sum(
  abs(diff.random_urm) >= abs(diff.observed_urm)
)

pvalue_RPT_JHU_urm <- (
  NumberTimesDiffhappenbychance_urm + 1
) / (
  number_of_permutations + 1
)

########################################################
# Display permutation test results
########################################################
NumberTimesDiffhappenbychance_urm
pvalue_RPT_JHU_urm
diff.observed_urm
mean(diff.random_urm)
summary(diff.random_urm)

########################################################
# URM: Summary of statistical significance tests
########################################################

URM_significance_results <- data.frame(
  
  Method = c(
    "Original-scale OLS",
    "50,000 random permutations"
  ),
  
  Estimate = c(
    coef(OLS_JHU_urm)["tr"],
    diff.observed_urm
  ),
  
  P_value = c(
    summary(OLS_JHU_urm)$coefficients["tr", "Pr(>|t|)"],
    pvalue_RPT_JHU_urm
  ),
  
  row.names = NULL
)

URM_significance_results



###################################################
### Placebo Test #MIT  16
###################################################
dataprep.out.urm.plc <-
  dataprep(foo = legacy_gift,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2004:2010,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2010 , "mean"),
             list("gifts_t", 2004:2010 , "mean")),
           dependent = "URM_PCT",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = 16, #MIT
           controls.identifier = c(1:10,12:15, 17:36),
           time.optimize.ssr = 2004:2010,
           time.plot = 2004:2023)
synth.out.urm.plc <- synth(data.prep.obj = dataprep.out.urm.plc, optimxmethod = "BFGS")



########################################################
# Extract actual and synthetic MIT
########################################################

Ydata_urm_plc <- data.frame(
  
  year = as.numeric(
    rownames(dataprep.out.urm.plc$Y1plot)
  ),
  
  Actual = as.numeric(
    dataprep.out.urm.plc$Y1plot
  ),
  
  Synthetic = as.numeric(
    dataprep.out.urm.plc$Y0plot %*%
      synth.out.urm.plc$solution.w
  )
)

Ydata_urm_plc$Gap <- Ydata_urm_plc$Actual -
  Ydata_urm_plc$Synthetic

########################################################
# Plot actual and synthetic MIT
########################################################
p_MIT_URM <- ggplot(Ydata_urm_plc, aes(x = year)) +
  
  geom_line(
    aes(
      y = Actual,
      color = "MIT (Placebo)",
      linetype = "MIT (Placebo)"
    ),
    linewidth = 1
  ) +
  
  geom_line(
    aes(
      y = Synthetic,
      color = "Synthetic MIT",
      linetype = "Synthetic MIT"
    ),
    linewidth = 1
  ) +
  
  # Treatment year
  geom_vline(
    xintercept = 2011,
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  scale_color_manual(
    values = c(
      "MIT (Placebo)" = "magenta",
      "Synthetic MIT" = "gray50"
    ),
    breaks = c(
      "MIT (Placebo)",
      "Synthetic MIT"
    )
  ) +
  
  scale_linetype_manual(
    values = c(
      "MIT (Placebo)" = "solid",
      "Synthetic MIT" = "dashed"
    ),
    breaks = c(
      "MIT (Placebo)",
      "Synthetic MIT"
    )
  ) +
  
  scale_x_continuous(
    breaks = c(seq(2004, 2023, by = 4), 2023)
  ) +
  
  scale_y_continuous(
    breaks = seq(5, 30, by = 5)
  ) +
  
  coord_cartesian(
    xlim = c(2004, 2023),
    ylim = c(1, 30)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "Percent URM students",
    color = NULL,
    linetype = NULL
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "top",
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_MIT_URM

dev.off()


########################################################
# Average placebo treatment effect: MIT
########################################################
effect_summary_urm_plc <- data.frame(
  
  Actual_Mean = mean(
    Ydata_urm_plc$Actual[
      Ydata_urm_plc$year %in% post_years
    ]
  ),
  
  Synthetic_Mean = mean(
    Ydata_urm_plc$Synthetic[
      Ydata_urm_plc$year %in% post_years
    ]
  ),
  
  Average_Placebo_Effect = mean(
    Ydata_urm_plc$Gap[
      Ydata_urm_plc$year %in% post_years
    ]
  )
)

effect_summary_urm_plc


########################################################
# MIT placebo: Post-treatment data
########################################################

post_urm_plc <- Ydata_urm_plc %>%
  filter(year %in% post_years) %>%
  mutate(Gap = Actual - Synthetic)

effect_summary_urm_plc <- data.frame(
  Actual_Mean = mean(post_urm_plc$Actual),
  Synthetic_Mean = mean(post_urm_plc$Synthetic),
  Average_Placebo_Effect = mean(post_urm_plc$Gap)
)

effect_summary_urm_plc

########################################################
# OLS regression: MIT placebo effect
########################################################

ols_urm_plc <- lm(
  Gap ~ 1,
  data = post_urm_plc
)

summary(ols_urm_plc)

# Confidence interval
confint(ols_urm_plc)

# Extract results
ols_results_urm_plc <- data.frame(
  Estimate = coef(summary(ols_urm_plc))[1, 1],
  Standard_Error = coef(summary(ols_urm_plc))[1, 2],
  t_statistic = coef(summary(ols_urm_plc))[1, 3],
  P_Value = coef(summary(ols_urm_plc))[1, 4]
)

ols_results_urm_plc

########################################################
# OLS with autocorrelation-robust standard errors
########################################################
install.packages("zoo")
library(lmtest)
library(sandwich)

ols_urm_plc_NW <- coeftest(
  ols_urm_plc,
  vcov. = NeweyWest(
    ols_urm_plc,
    lag = 2,
    prewhite = FALSE,
    adjust = TRUE
  )
)

ols_urm_plc_NW


########################################################
# Random permutation test: MIT placebo effect
########################################################

set.seed(123)

B <- 50000

gap <- post_urm_plc$Gap

# Observed placebo effect
observed_effect <- mean(gap)

# Generate permutation distribution
perm_effects <- replicate(
  B,
  {
    signs <- sample(
      c(-1, 1),
      size = length(gap),
      replace = TRUE
    )
    
    mean(gap * signs)
  }
)

# Two-sided permutation p-value
p_value_perm <- (
  1 + sum(abs(perm_effects) >= abs(observed_effect))
) / (B + 1)

observed_effect
p_value_perm



########################################################
# Summary: MIT placebo statistical tests
########################################################

effect_summary_urm_plc <- data.frame(
  
  Actual_Mean = mean(post_urm_plc$Actual),
  
  Synthetic_Mean = mean(post_urm_plc$Synthetic),
  
  Average_Placebo_Effect = mean(post_urm_plc$Gap),
  
  OLS_SE = coef(summary(ols_urm_plc))[1, 2],
  
  OLS_P_Value = coef(summary(ols_urm_plc))[1, 4],
  
  Newey_West_SE = ols_urm_plc_NW[1, 2],
  
  Newey_West_P_Value = ols_urm_plc_NW[1, 4],
  
  Random_Permutation_P_Value = p_value_perm
)

effect_summary_urm_plc
########################################################
#placebo tests: URM enrollment (Gap test)
########################################################

########################################################
# Create matrix to store outcome gaps
########################################################

store <- matrix(
  NA_real_,
  nrow = length(years),
  ncol = length(all_ids)
)

rownames(store) <- years

# Match university names to their numeric IDs
id_names <- legacy_gift %>%
  select(ID, Institution_Name) %>%
  distinct()

colnames(store) <- id_names$Institution_Name[
  match(all_ids, id_names$ID)
]

########################################################
# Reuse previously estimated JHU and MIT gaps
########################################################

placebo_id_urm <- 16

store[, "Johns Hopkins"] <- Ydata_urm$Gap[
  match(years, Ydata_urm$year)
]

store[, "MIT"] <- Ydata_urm_plc$Gap[
  match(years, Ydata_urm_plc$year)
]

########################################################
# Run placebo tests for each university
########################################################
for (iter in setdiff(
  all_ids,
  c(treated_id, placebo_id_urm)
)) {
  
  cat("Estimating university ID:", iter, "\n")
  
  dataprep.placebo <- dataprep(
    foo = legacy_gift,
    
    predictors = c(
      "tuitioncost",
      "totalclass",
      "SAT_Verbal",
      "SAT_Math",
      "URM_PCT"
    ),
    
    predictors.op = "mean",
    
    time.predictors.prior = 2004:2010,
    
    special.predictors = list(
      list("sec.Pell_PCT", 2009:2010, "mean"),
      list("gifts_t", 2004:2010, "mean")
    ),
    
    dependent = "URM_PCT",
    
    unit.variable = "ID",
    unit.names.variable = "Institution_Name",
    time.variable = "Fiscal_Year",
    
    treatment.identifier = iter,
    
    controls.identifier = setdiff(control_ids, iter),
    
    time.optimize.ssr = 2004:2010,
    time.plot = 2004:2023
  )
  
  ######################################################
  # Run synthetic control
  ######################################################
  ######################################################
  # Run synthetic control
  # Try Nelder-Mead if BFGS fails
  ######################################################
  
  synth.placebo <- tryCatch(
    
    synth(
      data.prep.obj = dataprep.placebo,
      optimxmethod = "BFGS"
    ),
    
    error = function(e) {
      
      message(
        "BFGS failed for ID ", iter,
        ". Trying Nelder-Mead."
      )
      
      synth(
        data.prep.obj = dataprep.placebo,
        optimxmethod = "Nelder-Mead"
      )
    }
  )
  ######################################################
  # Store actual minus synthetic outcome gaps
  ######################################################
  
  store[, match(iter, all_ids)] <-
    as.numeric(
      dataprep.placebo$Y1plot -
        (dataprep.placebo$Y0plot %*%
           synth.placebo$solution.w)
    )
}

#View(store)

########################################################
# Prepare data for placebo gap figure
########################################################
gap_data <- as.data.frame(store)
gap_data$year <- as.numeric(rownames(store))
gap_data <- gap_data %>%
  pivot_longer(
    cols = -year,
    names_to = "Institution_Name",
    values_to = "Gap"
  ) %>%
  mutate(
    Group = if_else(
      Institution_Name == "Johns Hopkins",
      "Johns Hopkins",
      "Comparison universities"
    )
  )

########################################################
# URM: Calculate MSPE and RMSPE for each university
########################################################

stopifnot(
  all(is.finite(store)),
  all(as.character(pre_years) %in% rownames(store)),
  all(as.character(post_years) %in% rownames(store)),
  "Johns Hopkins" %in% colnames(store)
)

# Pretreatment MSPE
pre_MSPE <- colMeans(
  store[as.character(pre_years), , drop = FALSE]^2
)

# Post-treatment MSPE
post_MSPE <- colMeans(
  store[as.character(post_years), , drop = FALSE]^2
)

stopifnot(
  all(is.finite(pre_MSPE)),
  all(is.finite(post_MSPE)),
  all(pre_MSPE > 0)
)

# Pretreatment RMSPE
pre_RMSPE <- sqrt(pre_MSPE)

# JHU pretreatment MSPE
JHU_pre_MSPE <- pre_MSPE["Johns Hopkins"]

########################################################
# MSPE results table
########################################################

MSPE_results <- data.frame(
  Institution_Name = colnames(store),
  Pre_MSPE = as.numeric(pre_MSPE),
  Post_MSPE = as.numeric(post_MSPE),
  Pre_RMSPE = as.numeric(pre_RMSPE),
  MSPE_Ratio = as.numeric(post_MSPE / pre_MSPE),
  Relative_Pre_MSPE = as.numeric(
    pre_MSPE / JHU_pre_MSPE
  )
)

MSPE_results

########################################################
# Overall placebo p-value
########################################################

JHU_ratio <- MSPE_results$MSPE_Ratio[MSPE_results$Institution_Name == "Johns Hopkins"]
p_value <- mean(MSPE_results$MSPE_Ratio >= JHU_ratio)
JHU_ratio
p_value

########################################################
# Identify universities satisfying MSPE cutoffs
########################################################
get_MSPE_cutoff <- function(cutoff) {
  
  MSPE_results %>%
    filter(Relative_Pre_MSPE <= cutoff) %>%
    pull(Institution_Name)
}

keep_20 <- get_MSPE_cutoff(20)

keep_5 <- get_MSPE_cutoff(5)

keep_2 <- get_MSPE_cutoff(2)

########################################################
# Summary of retained comparison universities
########################################################

MSPE_cutoff_summary <- data.frame(
  
  Cutoff = c("All", "20x", "5x", "2x"),
  
  Retained_Controls = c(
    ncol(store),
    length(keep_20),
    length(keep_5),
    length(keep_2)
  ) - 1
)

MSPE_cutoff_summary

########################################################
# Identify excluded comparison universities
########################################################

excluded_universities <- list(
  "20x" = setdiff(colnames(store), keep_20),
  "5x" = setdiff(colnames(store), keep_5),
  "2x" = setdiff(colnames(store), keep_2)
)

excluded_universities
########################################################
# Function for MSPE-filtered placebo figures
########################################################

plot_URM_placebo <- function(keep, plot_title) {
  
  filtered_data <- gap_data %>%
    filter(Institution_Name %in% keep)
  
  ggplot() +
    
    # Comparison universities
    geom_line(
      data = filtered_data %>%
        filter(Group == "Comparison universities"),
      aes(
        x = year,
        y = Gap,
        group = Institution_Name,
        color = Group
      ),
      linewidth = 0.6
    ) +
    
    # Horizontal zero line
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.8,
      color = "black"
    ) +
    
    # Treatment year
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    # Johns Hopkins
    geom_line(
      data = filtered_data %>%
        filter(Group == "Johns Hopkins"),
      aes(
        x = year,
        y = Gap,
        color = Group
      ),
      linewidth = 1.3
    ) +
    
    scale_color_manual(
      values = c(
        "Johns Hopkins" = "magenta",
        "Comparison universities" = "gray65"
      ),
      breaks = c(
        "Johns Hopkins",
        "Comparison universities"
      )
    ) +
    
    scale_x_continuous(
      breaks = c(seq(2004, 2023, by = 4), 2023)
    ) +
    
    labs(
      x = "Fiscal Year",
      y = "Gap in percent URM students",
      color = NULL,
      title = plot_title,
      subtitle = paste(
        length(keep) - 1,
        "comparison universities"
      )
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "inside",
      legend.position.inside = c(0.02, 0.98),
      legend.justification = c(0, 1),
      
      legend.background = element_rect(
        fill = "white",
        color = "black",
        linewidth = 0.5
      ),
      
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
}

########################################################
# Placebo figure: 20 times pretreatment MSPE
########################################################

p_URM_Placebo_20 <- plot_URM_placebo(
  keep = keep_20,
  plot_title = "Pre-MSPE cutoff: 20 times JHU"
)

p_URM_Placebo_20

########################################################
# Placebo figure: 5 times pretreatment MSPE
########################################################

p_URM_Placebo_5 <- plot_URM_placebo(
  keep = keep_5,
  plot_title = "Pre-MSPE cutoff: 5 times JHU"
)

p_URM_Placebo_5

########################################################
# Placebo figure: 2 times pretreatment MSPE
########################################################

p_URM_Placebo_2 <- plot_URM_placebo(
  keep = keep_2,
  plot_title = "Pre-MSPE cutoff: 2 times JHU"
)

p_URM_Placebo_2

########################################################
# Combine all four placebo figures
########################################################



p_URM_Placebo_All <- plot_URM_placebo(
  keep = colnames(store),
  plot_title = "All comparison universities"
)

Figure_URM_Placebo <-
  (p_URM_Placebo_All | p_URM_Placebo_20) /
  (p_URM_Placebo_5   | p_URM_Placebo_2)

Figure_URM_Placebo <- Figure_URM_Placebo +
  plot_annotation(tag_levels = "a") +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

Figure_URM_Placebo


#######################
#Plot
#######################
p_URM_MSPE_hist <- ggplot(
  MSPE_results,
  aes(x = MSPE_Ratio)
) +
  
  geom_histogram(
    binwidth = 10,
    boundary = 0,
    fill = "gray80",
    color = "black"
  ) +
  
  # Johns Hopkins MSPE ratio
  geom_vline(
    xintercept = JHU_ratio,
    color = "magenta",
    linewidth = 1.3
  ) +
  
  annotate(
    "text",
    x = JHU_ratio + 5,
    y = Inf,
    label = "Johns Hopkins",
    color = "magenta",
    hjust = 0,
    vjust = 2
  ) +
  
  scale_x_continuous(
    breaks = seq(0, 260, by = 50)
  ) +
  
  labs(
    x = "Post-treatment / Pretreatment MSPE ratio",
    y = "Frequency",
    subtitle = paste0(
      "JHU MSPE ratio = ", round(JHU_ratio, 2),
      "; Placebo p-value = ", round(p_value, 4)
    )
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_URM_MSPE_hist



########################################################
# Adjust annual gaps by pretreatment RMSPE
########################################################

adjusted_gaps <- sweep(
  store,
  MARGIN = 2,
  STATS = pre_RMSPE,
  FUN = "/"
)

########################################################
# Calculate annual two-sided placebo p-values
########################################################

annual_pvalues <- sapply(post_years, function(t) {
  
  year_row <- as.character(t)
  
  JHU_statistic <- abs(
    adjusted_gaps[year_row, "Johns Hopkins"]
  )
  
  mean(
    abs(adjusted_gaps[year_row, ]) >= JHU_statistic
  )
})

########################################################
# Create annual treatment effect table
########################################################

Annual_URM_results <- data.frame(
  
  Year = post_years,
  
  Treatment_Effect = as.numeric(
    store[as.character(post_years), "Johns Hopkins"]
  ),
  
  P_value = as.numeric(annual_pvalues)
)


########################################################
# Add statistical significance stars
########################################################

Annual_URM_results <- Annual_URM_results %>%
  mutate(
    
    Significance = case_when(
      P_value < 0.01 ~ "***",
      P_value < 0.05 ~ "**",
      P_value < 0.10 ~ "*",
      TRUE ~ ""
    )
    
  )


########################################################
# Format annual treatment effects and p-values
########################################################

Annual_URM_table <- Annual_URM_results %>%
  
  mutate(
    
    URM = paste0(
      sprintf("%.3f", Treatment_Effect),
      Significance,
      "<br>",
      "[", sprintf("%.3f", P_value), "]"
    )
    
  ) %>%
  
  select(Year, URM) %>%
  
  gt() %>%
  
  fmt_markdown(columns = URM) %>%
  
  tab_header(
    title = md(
      "**Estimated effects of eliminating legacy preferences**"
    ),
    subtitle = "Johns Hopkins University"
  ) %>%
  
  cols_label(
    Year = "Fiscal Year",
    URM = "URM enrollment (pp)"
  ) %>%
  
  cols_align(
    align = "center",
    columns = everything()
  ) %>%
  
  tab_source_note(
    source_note = md(
      "*** p < 0.01, ** p < 0.05, * p < 0.10"
    )
  ) %>%
  
  tab_source_note(
    source_note = md(
      "Note: Effects are estimated using the synthetic control
      method and expressed in percentage points. P-values in
      brackets are derived from placebo tests adjusted
      for pretreatment RMSPE."
    )
  ) %>%
  
  tab_options(
    table.font.size = px(13),
    table.width = pct(80),
    data_row.padding = px(5),
    column_labels.font.weight = "bold"
  )

Annual_URM_table

###############################################END  URM###############################
treated_id <- unique(legacy_gift$ID[legacy_gift$UnitID == 162928])
treated_id
control_ids <- c(1:10, 12:36)
all_ids <- sort(c(treated_id, control_ids))
pre_years <- 2004:2010
post_years <- 2011:2023
years <- c(pre_years, post_years)
########################################################
# General synthetic control estimation function: Tuition cost
########################################################

fit_SCM <- function(
    outcome,
    unit_id,
    donor_ids,
    pre_period,
    post_period
) {
  
  plot_years <- c(pre_period, post_period)
  
  ######################################################
  # Prepare data
  ######################################################
dataprep.out.tuition <- dataprep(
    foo = legacy_gift,
    predictors = c(
      "tuitioncost",
      "totalclass",
      "SAT_Verbal",
      "SAT_Math",
      "URM_PCT"
    ),
    predictors.op = "mean",
    time.predictors.prior = 2004:2010,
    special.predictors = list(
      list("sec.Pell_PCT", 2009:2010, "mean"),
      list("gifts_t", 2004:2010, "mean")),
    dependent = "tuitioncost",
    unit.variable = "ID",
    unit.names.variable = "Institution_Name",
    time.variable = "Fiscal_Year",
    treatment.identifier = 11,
    controls.identifier = c(1:10,12:36),
    time.optimize.ssr = 2004:2010,
    time.plot = 2004:2023
  )
  
  synth.out.tuition <- synth(data.prep.obj = dataprep.out.tuition,
                         optimxmethod = "BFGS")
  
  synth.tables.tuition  <- synth.tab(dataprep.res = dataprep.out.tuition,
                                 synth.res = synth.out.tuition)
  
  synth.tables.tuition$tab.pred
  # > synth.tables.tuition$tab.pred
  #                                   Treated  Synthetic Sample Mean
  # tuitioncost                     54085.901  54080.801   51915.842
  # totalclass                       1285.714   1285.959    1707.955
  # SAT_Verbal                        628.571    628.598     635.278
  # SAT_Math                          657.143    657.118     659.347
  # URM_PCT                            12.933     12.931      14.190
  # special.sec.Pell_PCT.2009.2010     13.500     13.503      15.057
  # special.gifts_t.2004.2010      569912.536 194772.650  222220.002
  
  synth.tables.tuition$tab.w
  # > synth.tables.tuition$tab.w
  #    w.weights           unit.names unit.numbers
  # 1      0.002              Caltech            1
  # 2      0.006                  USC            2
  # 3      0.004                 Yale            3
  # 4      0.024    George Washington            4
  # 5      0.012           Georgetown            5
  # 6      0.013                Miami            6
  # 7      0.004                Emory            7
  # 8      0.004           U. Chicago            8
  # 9      0.007         Northwestern            9
  # 10     0.010           Notre Dame           10
  # 12     0.012       Boston College           12
  # 13     0.007    Boston University           13
  # 14     0.007             Brandeis           14
  # 15     0.005              Harvard           15
  # 16     0.092                  MIT           16
  # 17     0.007                Tufts           17
  # 18     0.088                WUSTL           18
  # 19     0.007            Dartmouth           19
  # 20     0.143             Columbia           20
  # 21     0.005              Cornell           21
  # 22     0.002                  NYU           22
  # 23     0.011           Rensselaer           23
  # 24     0.008            Rochester           24
  # 25     0.010                 Duke           25
  # 26     0.006 Case Western Reserve           26
  # 27     0.376             Bucknell           27
  # 28     0.034      Carnegie Mellon           28
  # 29     0.019               Lehigh           29
  # 30     0.006         Pennsylvania           30
  # 31     0.016            Villanova           31
  # 32     0.010                Brown           32
  # 33     0.009           Vanderbilt           33
  # 34     0.005                 Rice           34
  # 35     0.014             Richmond           35
  # 36     0.012             Stanford           36
  ######################################################
  # Tuition: Actual and synthetic Johns Hopkins
  ######################################################
  
  Ydata_tuition <- data.frame(
    
    year = as.numeric(
      rownames(dataprep.out.tuition$Y1plot)
    ),
    
    Actual = as.numeric(
      dataprep.out.tuition$Y1plot
    ),
    
    Synthetic = as.numeric(
      dataprep.out.tuition$Y0plot %*%
        synth.out.tuition$solution.w
    )
  )
  
  Ydata_tuition$Gap <- Ydata_tuition$Actual -
    Ydata_tuition$Synthetic
  
  stopifnot(
    all(is.finite(Ydata_tuition$Gap)),
    identical(Ydata_tuition$year, as.numeric(2004:2023))
  )
  
  Ydata_tuition
  
  ######################################################
  # Tuition: OLS regression
  ######################################################
  
  post_tuition <- Ydata_tuition %>%
    filter(year %in% 2011:2023) %>%
    mutate(Gap = Actual - Synthetic)
  
  ols_tuition <- lm(Gap ~ 1, data = post_tuition)
  
  summary(ols_tuition)
  confint(ols_tuition)
  
  # Estimated treatment effect
  coef(ols_tuition)[1]
  
  # OLS p-value
  p_value_ols_tuition <- summary(ols_tuition)$coefficients[1, 4]
  
  p_value_ols_tuition
  
  
  ######################################################
  # Tuition: Random permutation test
  ######################################################
  
  set.seed(123)
  
  B <- 50000
  
  gap_tuition <- post_tuition$Gap
  
  diff.observed_tuition <- mean(gap_tuition)
  
  ######################################################
  # Random permutation using sign flipping
  ######################################################
  
  perm_tuition <- replicate(B, {
    
    signs <- sample(
      c(-1, 1),
      size = length(gap_tuition),
      replace = TRUE
    )
    
    mean(gap_tuition * signs)
  })
  
  ######################################################
  # Two-sided permutation p-value
  ######################################################
  
  p_value_perm_tuition <- (
    1 + sum(
      abs(perm_tuition) >= abs(diff.observed_tuition)
    )
  ) / (B + 1)
  
  diff.observed_tuition
  p_value_perm_tuition
  
  ########################################################
  # Define study periods and institution IDs
  ########################################################
  
  pre_years <- 2004:2010
  post_years <- 2011:2023
  years <- 2004:2023
  
  treated_id <- 11
  placebo_id_tuition <- 27
  
  control_ids <- c(1:10, 12:36)
  all_ids <- sort(c(treated_id, control_ids))
  
  ########################################################
  # Verify institution IDs
  ########################################################
  
  stopifnot(
    unique(legacy_gift$UnitID[
      legacy_gift$ID == treated_id
    ]) == 162928,
    
    unique(legacy_gift$UnitID[
      legacy_gift$ID == placebo_id_tuition
    ]) == 211291
  )
  
  ########################################################
  # Plot actual vs. synthetic Johns Hopkins
  ########################################################
  
  p_Tuition <- ggplot(Ydata_tuition, aes(x = year)) +
    
    geom_line(
      aes(y = Actual,
          color = "Johns Hopkins",
          linetype = "Johns Hopkins"),
      linewidth = 1
    ) +
    
    geom_line(
      aes(y = Synthetic,
          color = "Synthetic Johns Hopkins",
          linetype = "Synthetic Johns Hopkins"),
      linewidth = 1
    ) +
    
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_color_manual(
      values = c(
        "Johns Hopkins" = "magenta",
        "Synthetic Johns Hopkins" = "grey50"
      ),
      breaks = c(
        "Johns Hopkins",
        "Synthetic Johns Hopkins"
      )
    ) +
    
    scale_linetype_manual(
      values = c(
        "Johns Hopkins" = "solid",
        "Synthetic Johns Hopkins" = "dashed"
      ),
      breaks = c(
        "Johns Hopkins",
        "Synthetic Johns Hopkins"
      )
    ) +
    
    scale_x_continuous(
      breaks = c(seq(2004, 2023, by = 4), 2023)
    ) +
    
    scale_y_continuous(
      labels = scales::label_dollar()
    ) +
    
    coord_cartesian(
      xlim = c(2004, 2023)
    ) +
    
    labs(
      x = "Fiscal Year",
      y = "Tuition cost (2024 dollars)",
      color = NULL,
      linetype = NULL
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "top",
      
      panel.border = element_rect(
        color = "grey50",
        fill = NA,
        linewidth = 0.5
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Tuition

  ########################################################
  # Tuition: Gap between actual and synthetic JHU
  ########################################################
  
  p_Tuition_gap <- ggplot(
    Ydata_tuition,
    aes(x = year, y = Gap)
  ) +
    
    geom_line(
      color = "magenta",
      linewidth = 1.2
    ) +
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.8,
      color = "black"
    ) +
    
    geom_vline(
      xintercept = min(post_years),
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_x_continuous(
      breaks = c(seq(2004, 2023, by = 4), 2023)
    ) +
    
    scale_y_continuous(
      labels = scales::label_dollar()
    ) +
    
    coord_cartesian(
      xlim = c(2003.5, 2023.5),
      expand = FALSE
    ) +
    
    labs(
      x = "Fiscal Year",
      y = "Gap in tuition cost (2024 dollars)"
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Tuition_gap
  
  ########################################################
  # Tuition: Average treatment effect
  ########################################################
  
  actual_tuition <- Ydata_tuition$Actual[
    Ydata_tuition$year %in% post_years
  ]
  
  synthetic_tuition <- Ydata_tuition$Synthetic[
    Ydata_tuition$year %in% post_years
  ]
  
  diff.observed_tuition <- mean(actual_tuition) -
    mean(synthetic_tuition)
  
  effect_summary_tuition <- data.frame(
    
    Actual_Mean = mean(actual_tuition),
    
    Synthetic_Mean = mean(synthetic_tuition),
    
    Average_Treatment_Effect = diff.observed_tuition,
    
    Relative_Effect_PCT = 
      100 * diff.observed_tuition /
      mean(synthetic_tuition),
    
    Symmetric_Difference_PCT =
      100 * diff.observed_tuition /
      mean(c(
        mean(actual_tuition),
        mean(synthetic_tuition)
      ))
  )
  
  effect_summary_tuition
  
  
  ########################################################
  # Tuition: OLS significance tests for Johns Hopkins
  ########################################################
  
  n_tuition <- length(actual_tuition)
  
  stopifnot(
    n_tuition > 1,
    length(actual_tuition) == length(synthetic_tuition),
    all(is.finite(actual_tuition)),
    all(is.finite(synthetic_tuition)),
    all(actual_tuition > 0),
    all(synthetic_tuition > 0)
  )
  
  l_tuition <- data.frame(
    y = c(actual_tuition, synthetic_tuition),
    tr = c(rep(1, n_tuition), rep(0, n_tuition))
  )
  
  ########################################################
  # Original-scale OLS
  ########################################################
  
  OLS_JHU_tuition <- lm(
    y ~ tr,
    data = l_tuition
  )
  
  summary(OLS_JHU_tuition)
  
  confint(OLS_JHU_tuition)
  
  ########################################################
  # Tuition: Random permutation test (JHU)
  ########################################################
  
  number_of_permutations <- 50000
  
  diff.random_tuition <- numeric(
    number_of_permutations
  )
  
  combined_tuition <- c(
    actual_tuition,
    synthetic_tuition
  )
  
  set.seed(47)
  
  ########################################################
  # Conduct random permutations
  ########################################################
  
  for (i in seq_len(number_of_permutations)) {
    
    shuffled <- sample(
      combined_tuition,
      length(combined_tuition),
      replace = FALSE
    )
    
    a.random <- shuffled[1:n_tuition]
    
    b.random <- shuffled[
      (n_tuition + 1):(2 * n_tuition)
    ]
    
    diff.random_tuition[i] <- mean(a.random) -
      mean(b.random)
  }
  
  ########################################################
  # Verify permutation distribution
  ########################################################
  
  stopifnot(
    length(diff.random_tuition) ==
      number_of_permutations,
    
    all(is.finite(diff.random_tuition)),
    
    sd(diff.random_tuition) > 0
  )
  
  ########################################################
  # Calculate two-sided permutation p-value
  ########################################################
  
  NumberTimesDiffhappenbychance_tuition <- sum(
    abs(diff.random_tuition) >=
      abs(diff.observed_tuition)
  )
  
  pvalue_RPT_JHU_tuition <- (
    NumberTimesDiffhappenbychance_tuition + 1
  ) / (
    number_of_permutations + 1
  )
  
  ########################################################
  # Display permutation test results
  ########################################################
  
  NumberTimesDiffhappenbychance_tuition
  
  pvalue_RPT_JHU_tuition
  
  diff.observed_tuition
  
  mean(diff.random_tuition)
  
  summary(diff.random_tuition)
  
  ########################################################
  # Tuition: Summary of statistical significance tests
  ########################################################
  
  Tuition_significance_results <- data.frame(
    
    Method = c(
      "Original-scale OLS",
      "50,000 random permutations"
    ),
    
    Estimate = c(
      coef(OLS_JHU_tuition)["tr"],
      diff.observed_tuition
    ),
    
    P_value = c(
      summary(OLS_JHU_tuition)$coefficients[
        "tr", "Pr(>|t|)"
      ],
      pvalue_RPT_JHU_tuition
    ),
    
    row.names = NULL
  )
  
  Tuition_significance_results
  
  ########################################################
  # Placebo Test: Bucknell University (ID = 27)
  ########################################################
  
  dataprep.out.tuition.plc <- dataprep(
    foo = legacy_gift,
    
    predictors = c(
      "tuitioncost",
      "totalclass",
      "SAT_Verbal",
      "SAT_Math",
      "URM_PCT"
    ),
    
    predictors.op = "mean",
    
    time.predictors.prior = 2004:2010,
    
    special.predictors = list(
      list("sec.Pell_PCT", 2009:2010, "mean"),
      list("gifts_t", 2004:2010, "mean")
    ),
    
    dependent = "tuitioncost",
    
    unit.variable = "ID",
    unit.names.variable = "Institution_Name",
    time.variable = "Fiscal_Year",
    
    treatment.identifier = 27, # Bucknell
    
    controls.identifier = c(1:10, 12:26, 28:36),
    
    time.optimize.ssr = 2004:2010,
    
    time.plot = 2004:2023
  )
  
  synth.out.tuition.plc <- synth(
    data.prep.obj = dataprep.out.tuition.plc,
    optimxmethod = "BFGS"
  )
  
  ########################################################
  # Predictor balance and university weights
  ########################################################
  
  synth.tables.tuition.plc <- synth.tab(
    dataprep.res = dataprep.out.tuition.plc,
    synth.res = synth.out.tuition.plc
  )
  
  synth.tables.tuition.plc$tab.pred
  
  synth.tables.tuition.plc$tab.w
  
  synth.tables.tuition.plc$tab.v
  
  ########################################################
  # Extract actual and synthetic Bucknell
  ########################################################
  
  Ydata_tuition_plc <- data.frame(
    
    year = as.numeric(
      rownames(dataprep.out.tuition.plc$Y1plot)
    ),
    
    Actual = as.numeric(
      dataprep.out.tuition.plc$Y1plot
    ),
    
    Synthetic = as.numeric(
      dataprep.out.tuition.plc$Y0plot %*%
        synth.out.tuition.plc$solution.w
    )
  )
  
  Ydata_tuition_plc$Gap <- Ydata_tuition_plc$Actual -
    Ydata_tuition_plc$Synthetic
  
  Ydata_tuition_plc
  
  
  
  
  ########################################################
  # Plot actual and synthetic Bucknell
  ########################################################
  
  p_Bucknell_Tuition <- ggplot(
    Ydata_tuition_plc,
    aes(x = year)
  ) +
    
    geom_line(
      aes(
        y = Actual,
        color = "Bucknell (Placebo)",
        linetype = "Bucknell (Placebo)"
      ),
      linewidth = 1
    ) +
    
    geom_line(
      aes(
        y = Synthetic,
        color = "Synthetic Bucknell",
        linetype = "Synthetic Bucknell"
      ),
      linewidth = 1
    ) +
    
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_color_manual(
      values = c(
        "Bucknell (Placebo)" = "magenta",
        "Synthetic Bucknell" = "gray50"
      ),
      breaks = c(
        "Bucknell (Placebo)",
        "Synthetic Bucknell"
      )
    ) +
    
    scale_linetype_manual(
      values = c(
        "Bucknell (Placebo)" = "solid",
        "Synthetic Bucknell" = "dashed"
      ),
      breaks = c(
        "Bucknell (Placebo)",
        "Synthetic Bucknell"
      )
    ) +
    
    scale_x_continuous(
      breaks = c(seq(2004, 2023, by = 4), 2023)
    ) +
    
    scale_y_continuous(
      labels = scales::label_dollar()
    ) +
    
    coord_cartesian(
      xlim = c(2004, 2023)
    ) +
    
    labs(
      x = "Fiscal Year",
      y = "Tuition cost (2024 dollars)",
      color = NULL,
      linetype = NULL
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "top",
      
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Bucknell_Tuition
  
  ########################################################
  # Bucknell placebo: Post-treatment data
  ########################################################
  
  post_tuition_plc <- Ydata_tuition_plc %>%
    filter(year %in% post_years) %>%
    mutate(Gap = Actual - Synthetic)
  
  ########################################################
  # Average placebo treatment effect
  ########################################################
  
  effect_summary_tuition_plc <- data.frame(
    
    Actual_Mean = mean(post_tuition_plc$Actual),
    
    Synthetic_Mean = mean(post_tuition_plc$Synthetic),
    
    Average_Placebo_Effect = mean(post_tuition_plc$Gap)
  )
  
  effect_summary_tuition_plc
  
  ########################################################
  # OLS regression: Bucknell placebo effect
  ########################################################
  
  ols_tuition_plc <- lm(
    Gap ~ 1,
    data = post_tuition_plc
  )
  
  summary(ols_tuition_plc)
  
  confint(ols_tuition_plc)
  
  ########################################################
  # Extract OLS results
  ########################################################
  
  ols_results_tuition_plc <- data.frame(
    
    Estimate = coef(summary(ols_tuition_plc))[1, 1],
    
    Standard_Error = coef(summary(ols_tuition_plc))[1, 2],
    
    t_statistic = coef(summary(ols_tuition_plc))[1, 3],
    
    P_Value = coef(summary(ols_tuition_plc))[1, 4]
  )
  
  ols_results_tuition_plc
  
  ########################################################
  # OLS with autocorrelation-robust standard errors
  ########################################################
  
  ols_tuition_plc_NW <- coeftest(
    ols_tuition_plc,
    
    vcov. = NeweyWest(
      ols_tuition_plc,
      lag = 2,
      prewhite = FALSE,
      adjust = TRUE
    )
  )
  
  ols_tuition_plc_NW
  
  ########################################################
  # Random permutation test: Bucknell placebo effect
  ########################################################
  
  set.seed(123)
  
  B_tuition_plc <- 50000
  
  gap_tuition_plc <- post_tuition_plc$Gap
  
  ########################################################
  # Observed placebo effect
  ########################################################
  
  observed_effect_tuition_plc <- mean(
    gap_tuition_plc
  )
  
  ########################################################
  # Generate permutation distribution
  ########################################################
  
  perm_effects_tuition_plc <- replicate(
    B_tuition_plc,
    {
      signs <- sample(
        c(-1, 1),
        size = length(gap_tuition_plc),
        replace = TRUE
      )
      
      mean(gap_tuition_plc * signs)
    }
  )
  
  ########################################################
  # Two-sided permutation p-value
  ########################################################
  
  p_value_perm_tuition_plc <- (
    1 + sum(
      abs(perm_effects_tuition_plc) >=
        abs(observed_effect_tuition_plc)
    )
  ) / (B_tuition_plc + 1)
  
  observed_effect_tuition_plc
  
  p_value_perm_tuition_plc
  
  ########################################################
  # Summary: Bucknell placebo statistical tests
  ########################################################
  
  effect_summary_tuition_plc <- data.frame(
    
    Actual_Mean = mean(post_tuition_plc$Actual),
    
    Synthetic_Mean = mean(post_tuition_plc$Synthetic),
    
    Average_Placebo_Effect = mean(post_tuition_plc$Gap),
    
    OLS_SE = coef(summary(ols_tuition_plc))[1, 2],
    
    OLS_P_Value = coef(summary(ols_tuition_plc))[1, 4],
    
    Newey_West_SE = ols_tuition_plc_NW[1, 2],
    
    Newey_West_P_Value = ols_tuition_plc_NW[1, 4],
    
    Random_Permutation_P_Value = p_value_perm_tuition_plc
  )
  
  effect_summary_tuition_plc
  
  
  ########################################################
  # Placebo tests: Tuition cost (Gap test)
  ########################################################
  
  ########################################################
  # Create matrix to store tuition outcome gaps
  ########################################################
  
  store_tuition <- matrix(
    NA_real_,
    nrow = length(years),
    ncol = length(all_ids)
  )
  
  rownames(store_tuition) <- years
  
  ########################################################
  # Match university names to numeric IDs
  ########################################################
  
  id_names <- legacy_gift %>%
    select(ID, Institution_Name) %>%
    distinct()
  
  colnames(store_tuition) <- id_names$Institution_Name[
    match(all_ids, id_names$ID)
  ]
  
  ########################################################
  # Reuse previously estimated JHU and Bucknell gaps
  ########################################################
  
  placebo_id_tuition <- 27
  
  store_tuition[, "Johns Hopkins"] <- Ydata_tuition$Gap[
    match(years, Ydata_tuition$year)
  ]
  
  store_tuition[, "Bucknell"] <- Ydata_tuition_plc$Gap[
    match(years, Ydata_tuition_plc$year)
  ]
  
  ########################################################
  # Run placebo tests for each remaining university
  ########################################################
  
  for (iter in setdiff(
    all_ids,
    c(treated_id, placebo_id_tuition)
  )) {
    
    cat("Estimating tuition for university ID:", iter, "\n")
    
    dataprep.placebo.tuition <- dataprep(
      foo = legacy_gift,
      
      predictors = c(
        "tuitioncost",
        "totalclass",
        "SAT_Verbal",
        "SAT_Math",
        "URM_PCT"
      ),
      
      predictors.op = "mean",
      
      time.predictors.prior = 2004:2010,
      
      special.predictors = list(
        list("sec.Pell_PCT", 2009:2010, "mean"),
        list("gifts_t", 2004:2010, "mean")
      ),
      
      dependent = "tuitioncost",
      
      unit.variable = "ID",
      unit.names.variable = "Institution_Name",
      time.variable = "Fiscal_Year",
      
      treatment.identifier = iter,
      
      controls.identifier = setdiff(control_ids, iter),
      
      time.optimize.ssr = 2004:2010,
      time.plot = 2004:2023
    )
    
    ######################################################
    # Run synthetic control
    # Try Nelder-Mead if BFGS fails
    ######################################################
    
    synth.placebo.tuition <- tryCatch(
      
      synth(
        data.prep.obj = dataprep.placebo.tuition,
        optimxmethod = "BFGS"
      ),
      
      error = function(e) {
        
        message(
          "BFGS failed for ID ", iter,
          ". Trying Nelder-Mead."
        )
        
        synth(
          data.prep.obj = dataprep.placebo.tuition,
          optimxmethod = "Nelder-Mead"
        )
      }
    )
    
    ######################################################
    # Store actual minus synthetic tuition gaps
    ######################################################
    
    store_tuition[, match(iter, all_ids)] <-
      as.numeric(
        dataprep.placebo.tuition$Y1plot -
          (dataprep.placebo.tuition$Y0plot %*%
             synth.placebo.tuition$solution.w)
      )
  }
  
  ########################################################
  # Verify the complete placebo matrix
  ########################################################
  
  stopifnot(
    all(is.finite(store_tuition)),
    nrow(store_tuition) == 20,
    ncol(store_tuition) == 36
  )
  
  dim(store_tuition)
  
  # Expected: 20 36
  
  # View(store_tuition)
  
  ########################################################
  # Prepare tuition placebo gap data
  ########################################################
  
  gap_data_tuition <- as.data.frame(store_tuition)
  
  gap_data_tuition$year <- as.numeric(
    rownames(store_tuition)
  )
  
  gap_data_tuition <- gap_data_tuition %>%
    
    pivot_longer(
      cols = -year,
      names_to = "Institution_Name",
      values_to = "Gap"
    ) %>%
    
    mutate(
      Group = if_else(
        Institution_Name == "Johns Hopkins",
        "Johns Hopkins",
        "Comparison universities"
      )
    )
  
  ########################################################
  # Prepare tuition placebo gap data
  ########################################################
  
  gap_data_tuition <- as.data.frame(store_tuition)
  
  gap_data_tuition$year <- as.numeric(
    rownames(store_tuition)
  )
  
  gap_data_tuition <- gap_data_tuition %>%
    
    pivot_longer(
      cols = -year,
      names_to = "Institution_Name",
      values_to = "Gap"
    ) %>%
    
    mutate(
      Group = if_else(
        Institution_Name == "Johns Hopkins",
        "Johns Hopkins",
        "Comparison universities"
      )
    )
  
  
  ########################################################
  # Tuition: Calculate MSPE and RMSPE
  ########################################################
  
  stopifnot(
    all(is.finite(store_tuition)),
    
    all(as.character(pre_years) %in%
          rownames(store_tuition)),
    
    all(as.character(post_years) %in%
          rownames(store_tuition)),
    
    "Johns Hopkins" %in% colnames(store_tuition)
  )
  
  ########################################################
  # Pretreatment MSPE
  ########################################################
  
  pre_MSPE_tuition <- colMeans(
    store_tuition[
      as.character(pre_years), ,
      drop = FALSE
    ]^2
  )
  
  ########################################################
  # Post-treatment MSPE
  ########################################################
  
  post_MSPE_tuition <- colMeans(
    store_tuition[
      as.character(post_years), ,
      drop = FALSE
    ]^2
  )
  
  stopifnot(
    all(is.finite(pre_MSPE_tuition)),
    all(is.finite(post_MSPE_tuition)),
    all(pre_MSPE_tuition > 0)
  )
  
  ########################################################
  # Pretreatment RMSPE
  ########################################################
  
  pre_RMSPE_tuition <- sqrt(pre_MSPE_tuition)
  
  ########################################################
  # JHU pretreatment MSPE
  ########################################################
  
  JHU_pre_MSPE_tuition <- pre_MSPE_tuition[
    "Johns Hopkins"
  ]
  
  ########################################################
  # MSPE results table
  ########################################################
  
  MSPE_results_tuition <- data.frame(
    
    Institution_Name = colnames(store_tuition),
    
    Pre_MSPE = as.numeric(pre_MSPE_tuition),
    
    Post_MSPE = as.numeric(post_MSPE_tuition),
    
    Pre_RMSPE = as.numeric(pre_RMSPE_tuition),
    
    MSPE_Ratio = as.numeric(
      post_MSPE_tuition / pre_MSPE_tuition
    ),
    
    Relative_Pre_MSPE = as.numeric(
      pre_MSPE_tuition / JHU_pre_MSPE_tuition
    )
  )
  
  MSPE_results_tuition
  
  ########################################################
  # Tuition: Overall placebo p-value
  ########################################################
  
  JHU_ratio_tuition <- MSPE_results_tuition$MSPE_Ratio[
    MSPE_results_tuition$Institution_Name ==
      "Johns Hopkins"
  ]
  
  p_value_tuition <- mean(
    MSPE_results_tuition$MSPE_Ratio >=
      JHU_ratio_tuition
  )
  
  JHU_ratio_tuition
  
  p_value_tuition
  
  ########################################################
  # Rank JHU relative to placebo universities
  ########################################################
  
  placebo_ratios_tuition <- 
    MSPE_results_tuition$MSPE_Ratio[
      MSPE_results_tuition$Institution_Name !=
        "Johns Hopkins"
    ]
  
  n_extreme_tuition <- sum(
    placebo_ratios_tuition >= JHU_ratio_tuition
  )
  
  Tuition_policy_inference <- data.frame(
    
    Treated_University = "Johns Hopkins",
    
    JHU_MSPE_Ratio = JHU_ratio_tuition,
    
    Number_of_Placebos = length(placebo_ratios_tuition),
    
    Extreme_Placebos = n_extreme_tuition,
    
    Rank = n_extreme_tuition + 1,
    
    P_Value = p_value_tuition
  )
  
  Tuition_policy_inference
  
  ########################################################
  # Tuition: Identify MSPE cutoffs
  ########################################################
  
  get_MSPE_cutoff_tuition <- function(cutoff) {
    
    MSPE_results_tuition %>%
      filter(Relative_Pre_MSPE <= cutoff) %>%
      pull(Institution_Name)
  }
  
  keep_20_tuition <- get_MSPE_cutoff_tuition(20)
  
  keep_5_tuition <- get_MSPE_cutoff_tuition(5)
  
  keep_2_tuition <- get_MSPE_cutoff_tuition(2)
  
  ########################################################
  # Summary of retained comparison universities
  ########################################################
  
  MSPE_cutoff_summary_tuition <- data.frame(
    
    Cutoff = c("All", "20x", "5x", "2x"),
    
    Retained_Controls = c(
      ncol(store_tuition),
      length(keep_20_tuition),
      length(keep_5_tuition),
      length(keep_2_tuition)
    ) - 1
  )
  
  MSPE_cutoff_summary_tuition
  
  ########################################################
  # Identify excluded comparison universities
  ########################################################
  
  excluded_universities_tuition <- list(
    
    "20x" = setdiff(
      colnames(store_tuition),
      keep_20_tuition
    ),
    
    "5x" = setdiff(
      colnames(store_tuition),
      keep_5_tuition
    ),
    
    "2x" = setdiff(
      colnames(store_tuition),
      keep_2_tuition
    )
  )
  
  excluded_universities_tuition
  
  
  ########################################################
  # Function for MSPE-filtered tuition placebo figures
  ########################################################
  
  plot_Tuition_placebo <- function(keep, plot_title) {
    
    filtered_data <- gap_data_tuition %>%
      filter(Institution_Name %in% keep)
    
    ggplot() +
      
      ####################################################
    # Comparison universities
    ####################################################
    
    geom_line(
      data = filtered_data %>%
        filter(Group == "Comparison universities"),
      
      aes(
        x = year,
        y = Gap,
        group = Institution_Name,
        color = Group
      ),
      
      linewidth = 0.6
    ) +
      
      ####################################################
    # Horizontal zero line
    ####################################################
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.8,
      color = "black"
    ) +
      
      ####################################################
    # Treatment year
    ####################################################
    
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
      
      ####################################################
    # Johns Hopkins
    ####################################################
    
    geom_line(
      data = filtered_data %>%
        filter(Group == "Johns Hopkins"),
      
      aes(
        x = year,
        y = Gap,
        color = Group
      ),
      
      linewidth = 1.3
    ) +
      
      scale_color_manual(
        values = c(
          "Johns Hopkins" = "magenta",
          "Comparison universities" = "gray65"
        ),
        
        breaks = c(
          "Johns Hopkins",
          "Comparison universities"
        )
      ) +
      
      scale_x_continuous(
        breaks = c(seq(2004, 2023, by = 4), 2023)
      ) +
      
      scale_y_continuous(
        labels = scales::label_dollar()
      ) +
      
      labs(
        x = "Fiscal Year",
        y = "Gap in tuition cost (2024 dollars)",
        color = NULL,
        title = plot_title,
        
        subtitle = paste(
          length(keep) - 1,
          "comparison universities"
        )
      ) +
      
      theme_classic(base_size = 12) +
      
      theme(
        legend.position = "inside",
        legend.position.inside = c(0.02, 0.98),
        legend.justification = c(0, 1),
        
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        
        panel.border = element_rect(
          color = "black",
          fill = NA,
          linewidth = 0.5
        ),
        
        plot.margin = margin(10, 10, 10, 10)
      )
  }
  
  ########################################################
  # Placebo figure: All comparison universities
  ########################################################
  
  p_Tuition_Placebo_All <- plot_Tuition_placebo(
    keep = colnames(store_tuition),
    plot_title = "All comparison universities"
  )
  
  p_Tuition_Placebo_All
  
  ########################################################
  # Placebo figure: 20 times pretreatment MSPE
  ########################################################
  
  p_Tuition_Placebo_20 <- plot_Tuition_placebo(
    keep = keep_20_tuition,
    plot_title = "Pre-MSPE cutoff: 20 times JHU"
  )
  
  p_Tuition_Placebo_20
  
  ########################################################
  # Placebo figure: 5 times pretreatment MSPE
  ########################################################
  
  p_Tuition_Placebo_5 <- plot_Tuition_placebo(
    keep = keep_5_tuition,
    plot_title = "Pre-MSPE cutoff: 5 times JHU"
  )
  
  p_Tuition_Placebo_5
  
  ########################################################
  # Placebo figure: 2 times pretreatment MSPE
  ########################################################
  
  p_Tuition_Placebo_2 <- plot_Tuition_placebo(
    keep = keep_2_tuition,
    plot_title = "Pre-MSPE cutoff: 2 times JHU"
  )
  
  p_Tuition_Placebo_2
  
  ########################################################
  # Combine all four placebo figures
  ########################################################
  
  Figure_Tuition_Placebo <-
    (p_Tuition_Placebo_All | p_Tuition_Placebo_20) /
    (p_Tuition_Placebo_5   | p_Tuition_Placebo_2)
  
  Figure_Tuition_Placebo <- Figure_Tuition_Placebo +
    plot_annotation(tag_levels = "a") +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom")
  
  Figure_Tuition_Placebo
  
  ########################################################
  # Tuition: Post/pre MSPE ratio histogram
  ########################################################
  
  p_Tuition_MSPE_hist <- ggplot(
    MSPE_results_tuition,
    aes(x = MSPE_Ratio)
  ) +
    
    geom_histogram(
      bins = 25,
      boundary = 0,
      fill = "gray80",
      color = "black"
    ) +
    
    geom_vline(
      xintercept = JHU_ratio_tuition,
      color = "magenta",
      linewidth = 1.3
    ) +
    
    annotate(
      "text",
      x = JHU_ratio_tuition,
      y = Inf,
      label = "Johns Hopkins",
      color = "magenta",
      hjust = 0.5,
      vjust = 2
    ) +
    
    labs(
      x = "Post-treatment / Pretreatment MSPE ratio",
      y = "Frequency",
      
      subtitle = paste0(
        "JHU MSPE ratio = ",
        round(JHU_ratio_tuition, 2),
        "; Placebo p-value = ",
        round(p_value_tuition, 4)
      )
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Tuition_MSPE_hist
  
  ########################################################
  # Tuition: Adjust annual gaps by pretreatment RMSPE
  ########################################################
  
  adjusted_gaps_tuition <- sweep(
    store_tuition,
    MARGIN = 2,
    STATS = pre_RMSPE_tuition,
    FUN = "/"
  )
  
  ########################################################
  # Calculate annual two-sided placebo p-values
  ########################################################
  
  annual_pvalues_tuition <- sapply(
    post_years,
    function(t) {
      
      year_row <- as.character(t)
      
      JHU_statistic <- abs(
        adjusted_gaps_tuition[
          year_row, "Johns Hopkins"
        ]
      )
      
      mean(
        abs(adjusted_gaps_tuition[year_row, ]) >=
          JHU_statistic
      )
    }
  )
  
  ########################################################
  # Create annual tuition treatment effect table
  ########################################################
  
  Annual_Tuition_results <- data.frame(
    
    Year = post_years,
    
    Treatment_Effect = as.numeric(
      store_tuition[
        as.character(post_years),
        "Johns Hopkins"
      ]
    ),
    
    P_value = as.numeric(
      annual_pvalues_tuition
    )
  )
  
  ########################################################
  # Add statistical significance stars
  ########################################################
  
  Annual_Tuition_results <- Annual_Tuition_results %>%
    
    mutate(
      Significance = case_when(
        P_value < 0.01 ~ "***",
        P_value < 0.05 ~ "**",
        P_value < 0.10 ~ "*",
        TRUE ~ ""
      )
    )
  
  Annual_Tuition_results
  
  ########################################################
  # Format annual tuition treatment effects and p-values
  ########################################################
  
  Annual_Tuition_table <- Annual_Tuition_results %>%
    
    mutate(
      
      Tuition = paste0(
        scales::dollar(
          Treatment_Effect,
          accuracy = 1
        ),
        Significance,
        "<br>",
        "[", sprintf("%.3f", P_value), "]"
      )
    ) %>%
    
    select(Year, Tuition) %>%
    
    gt() %>%
    
    fmt_markdown(columns = Tuition) %>%
    
    tab_header(
      title = md(
        "**Estimated effects of eliminating legacy preferences**"
      ),
      subtitle = "Johns Hopkins University"
    ) %>%
    
    cols_label(
      Year = "Fiscal Year",
      Tuition = "Tuition cost (2024 dollars)"
    ) %>%
    
    cols_align(
      align = "center",
      columns = everything()
    ) %>%
    
    tab_source_note(
      source_note = md(
        "*** p < 0.01, ** p < 0.05, * p < 0.10"
      )
    ) %>%
    
    tab_source_note(
      source_note = md(
        "Note: Effects are estimated using the synthetic
      control method and expressed in inflation-adjusted
      2024 dollars. P-values in brackets are derived
      from placebo tests adjusted for pretreatment RMSPE."
      )
    ) %>%
    
    tab_options(
      table.font.size = px(13),
      table.width = pct(80),
      data_row.padding = px(5),
      column_labels.font.weight = "bold"
    )
  
  Annual_Tuition_table
#######################################################END#Tuitioncost############
  #######################################################END#Tuitioncost############
  #######################################################END#Tuitioncost############
  
  ########################################################
  # Define study periods and institution IDs for Gift
  ########################################################
  
  treated_id <- unique(
    legacy_gift$ID[legacy_gift$UnitID == 162928]
  )
  
  control_ids <- c(1:10, 12:36)
  
  all_ids <- sort(c(treated_id, control_ids))
  
  pre_years <- 2004:2010
  post_years <- 2011:2018
  years <- c(pre_years, post_years)
  
  stopifnot(
    treated_id == 11,
    "gifts_t" %in% names(legacy_gift)
  )
  
  ########################################################
  # General synthetic control estimation function
  ########################################################
  
  fit_SCM_gifts <- function(
    outcome,
    unit_id,
    donor_ids,
    pre_period,
    post_period
  ) {
    
    plot_years <- c(pre_period, post_period)
    
    ######################################################
    # Prepare data
    ######################################################
    
    dataprep.out <- dataprep(
      foo = legacy_gift,
      
      predictors = c(
        "tuitioncost",
        "totalclass",
        "SAT_Verbal",
        "SAT_Math",
        "URM_PCT"
      ),
      
      predictors.op = "mean",
      
      time.predictors.prior = pre_period,
      
      special.predictors = list(
        list("sec.Pell_PCT", 2009:2010, "mean"),
        list("gifts_t", pre_period, "mean")
      ),
      
      dependent = outcome,
      
      unit.variable = "ID",
      unit.names.variable = "Institution_Name",
      time.variable = "Fiscal_Year",
      
      treatment.identifier = unit_id,
      
      controls.identifier = donor_ids,
      
      time.optimize.ssr = pre_period,
      time.plot = plot_years
    )
    
    ######################################################
    # Estimate synthetic control
    ######################################################
    
    synth.out <- tryCatch(
      
      synth(
        data.prep.obj = dataprep.out,
        optimxmethod = "BFGS"
      ),
      
      error = function(e) {
        
        message(
          "BFGS failed for ID ", unit_id,
          ". Trying Nelder-Mead."
        )
        
        synth(
          data.prep.obj = dataprep.out,
          optimxmethod = "Nelder-Mead"
        )
      }
    )
    
    ######################################################
    # Synthetic control tables
    ######################################################
    
    synth.tables <- synth.tab(
      dataprep.res = dataprep.out,
      synth.res = synth.out
    )
    
    ######################################################
    # Extract actual and synthetic outcomes
    ######################################################
    
    Ydata <- data.frame(
      
      year = as.numeric(
        rownames(dataprep.out$Y1plot)
      ),
      
      Actual = as.numeric(
        dataprep.out$Y1plot
      ),
      
      Synthetic = as.numeric(
        dataprep.out$Y0plot %*%
          synth.out$solution.w
      )
    )
    
    Ydata$Gap <- Ydata$Actual - Ydata$Synthetic
    
    stopifnot(
      all(is.finite(Ydata$Gap)),
      identical(Ydata$year, as.numeric(plot_years))
    )
    
    ######################################################
    # Return results
    ######################################################
    
    return(list(
      dataprep = dataprep.out,
      synth = synth.out,
      tables = synth.tables,
      Ydata = Ydata
    ))
  }
  
  ########################################################
  # Original JHU estimation: Gifts
  ########################################################
  
  JHU_fit_gifts <- fit_SCM_gifts(
    outcome = "gifts_t",
    unit_id = treated_id,
    donor_ids = control_ids,
    pre_period = pre_years,
    post_period = post_years
  )
  
  ########################################################
  # Extract results
  ########################################################
  
  dataprep.out.gifts <- JHU_fit_gifts$dataprep
  
  synth.out.gifts <- JHU_fit_gifts$synth
  
  synth.tables.gifts <- JHU_fit_gifts$tables
  
  Ydata_gifts <- JHU_fit_gifts$Ydata
  
  ########################################################
  # Predictor balance
  ########################################################
  
  synth.tables.gifts$tab.pred
  
  ########################################################
  # University weights
  ########################################################
  
  synth.tables.gifts$tab.w
  
  ########################################################
  # Predictor weights
  ########################################################
  
  synth.tables.gifts$tab.v
  
  ########################################################
  # Actual and synthetic JHU
  ########################################################
  
  Ydata_gifts
  
  ########################################################
  # Check common support: Gifts
  ########################################################
  
  gifts_pre <- legacy_gift %>%
    filter(
      Fiscal_Year %in% pre_years,
      ID %in% all_ids
    ) %>%
    group_by(ID, Institution_Name) %>%
    summarise(
      Average_Gifts = mean(gifts_t),
      .groups = "drop"
    ) %>%
    arrange(desc(Average_Gifts))
  
  gifts_pre
  
  JHU_gifts <- gifts_pre$Average_Gifts[
    gifts_pre$ID == treated_id
  ]
  
  control_gifts <- gifts_pre$Average_Gifts[
    gifts_pre$ID %in% control_ids
  ]
  
  JHU_gifts
  
  range(control_gifts)
  
  ########################################################
  # Check whether JHU is within donor pool range
  ########################################################
  
  common_support_gifts <- (
    JHU_gifts >= min(control_gifts) &
      JHU_gifts <= max(control_gifts)
  )
  
  common_support_gifts
  
  ########################################################
  # JHU pre-treatment fit
  ########################################################
  
  JHU_pre_MSPE_gifts <- mean(
    Ydata_gifts$Gap[
      Ydata_gifts$year %in% pre_years
    ]^2
  )
  
  JHU_pre_RMSPE_gifts <- sqrt(
    JHU_pre_MSPE_gifts
  )
  
  normalized_RMSPE_gifts <- 
    100 * JHU_pre_RMSPE_gifts /
    mean(
      Ydata_gifts$Actual[
        Ydata_gifts$year %in% pre_years
      ]
    )
  
  JHU_pre_MSPE_gifts
  
  JHU_pre_RMSPE_gifts
  
  normalized_RMSPE_gifts
  
  ########################################################
  # Plot actual vs. synthetic Johns Hopkins
  ########################################################
  
  p_Gifts <- ggplot(Ydata_gifts, aes(x = year)) +
    
    geom_line(
      aes(
        y = Actual,
        color = "Johns Hopkins",
        linetype = "Johns Hopkins"
      ),
      linewidth = 1
    ) +
    
    geom_line(
      aes(
        y = Synthetic,
        color = "Synthetic Johns Hopkins",
        linetype = "Synthetic Johns Hopkins"
      ),
      linewidth = 1
    ) +
    
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_color_manual(
      values = c(
        "Johns Hopkins" = "magenta",
        "Synthetic Johns Hopkins" = "grey50"
      ),
      breaks = c(
        "Johns Hopkins",
        "Synthetic Johns Hopkins"
      )
    ) +
    
    scale_linetype_manual(
      values = c(
        "Johns Hopkins" = "solid",
        "Synthetic Johns Hopkins" = "dashed"
      ),
      breaks = c(
        "Johns Hopkins",
        "Synthetic Johns Hopkins"
      )
    ) +
    
    scale_x_continuous(
      breaks = c(seq(2004, 2019, by = 4), 2019)
    ) +
    
    scale_y_continuous(
      labels = scales::label_dollar()
    ) +
    
    coord_cartesian(
      xlim = c(2004, 2019)
    ) +
    
    labs(
      x = "Fiscal Year",
      y = "Gifts, grants and contracts per entering student (2024 dollars)",
      color = NULL,
      linetype = NULL
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "top",
      
      panel.border = element_rect(
        color = "grey50",
        fill = NA,
        linewidth = 0.5
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Gifts
  
  ########################################################
  # Gifts: Gap between actual and synthetic JHU
  ########################################################
  
  p_Gifts_gap <- ggplot(
    Ydata_gifts,
    aes(x = year, y = Gap)
  ) +
    
    geom_line(
      color = "magenta",
      linewidth = 1.2
    ) +
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.8,
      color = "black"
    ) +
    
    geom_vline(
      xintercept = min(post_years),
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_x_continuous(
      breaks = c(seq(2004, 2020, by = 4), 2019)
    ) +
    
    scale_y_continuous(
      labels = scales::label_dollar()
    ) +
    
    coord_cartesian(
      xlim = c(2003.5, 2019),
      expand = FALSE
    ) +
    
    labs(
      x = "Fiscal Year",
      y = "Gap in gifts, grants and contracts per entering student"
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Gifts_gap 
  
  ########################################################
  # Gifts: Average treatment effect
  ########################################################
  
  actual_gifts <- Ydata_gifts$Actual[
    Ydata_gifts$year %in% post_years
  ]
  
  synthetic_gifts <- Ydata_gifts$Synthetic[
    Ydata_gifts$year %in% post_years
  ]
  
  diff.observed_gifts <- mean(actual_gifts) -
    mean(synthetic_gifts)
  
  effect_summary_gifts <- data.frame(
    
    Actual_Mean = mean(actual_gifts),
    
    Synthetic_Mean = mean(synthetic_gifts),
    
    Average_Treatment_Effect = diff.observed_gifts,
    
    Relative_Effect_PCT =
      100 * diff.observed_gifts /
      mean(synthetic_gifts),
    
    Symmetric_Difference_PCT =
      100 * diff.observed_gifts /
      mean(c(
        mean(actual_gifts),
        mean(synthetic_gifts)
      ))
  )
  
  effect_summary_gifts
  
  ########################################################
  # Gifts: OLS significance tests
  ########################################################
  
  n_gifts <- length(actual_gifts)
  
  stopifnot(
    n_gifts > 1,
    length(actual_gifts) == length(synthetic_gifts),
    all(is.finite(actual_gifts)),
    all(is.finite(synthetic_gifts))
  )
  
  l_gifts <- data.frame(
    y = c(actual_gifts, synthetic_gifts),
    tr = c(rep(1, n_gifts), rep(0, n_gifts))
  )
  
  ########################################################
  # Original-scale OLS
  ########################################################
  
  OLS_JHU_gifts <- lm(
    y ~ tr,
    data = l_gifts
  )
  
  summary(OLS_JHU_gifts)
  
  confint(OLS_JHU_gifts)
  
  ########################################################
  # Paired OLS
  ########################################################
  
  post_gifts <- Ydata_gifts %>%
    filter(year %in% post_years) %>%
    arrange(year)
  
  ols_gifts <- lm(
    Gap ~ 1,
    data = post_gifts
  )
  
  summary(ols_gifts)
  confint(ols_gifts)
  
  ########################################################
  # OLS with Newey-West standard errors
  ########################################################
  
  ols_gifts_NW <- coeftest(
    ols_gifts,
    
    vcov. = NeweyWest(
      ols_gifts,
      lag = 2,
      prewhite = FALSE,
      adjust = TRUE
    )
  )
  
  ols_gifts_NW
  
  ########################################################
  # Gifts: Random permutation test (JHU)
  ########################################################
  
  number_of_permutations <- 50000
  
  diff.random_gifts <- numeric(
    number_of_permutations
  )
  
  combined_gifts <- c(
    actual_gifts,
    synthetic_gifts
  )
  
  set.seed(47)
  
  ########################################################
  # Conduct random permutations
  ########################################################
  
  for (i in seq_len(number_of_permutations)) {
    
    shuffled <- sample(
      combined_gifts,
      length(combined_gifts),
      replace = FALSE
    )
    
    a.random <- shuffled[1:n_gifts]
    
    b.random <- shuffled[
      (n_gifts + 1):(2 * n_gifts)
    ]
    
    diff.random_gifts[i] <- mean(a.random) -
      mean(b.random)
  }
  
  ########################################################
  # Verify permutation distribution
  ########################################################
  
  stopifnot(
    length(diff.random_gifts) ==
      number_of_permutations,
    
    all(is.finite(diff.random_gifts))
  )
  
  ########################################################
  # Calculate two-sided permutation p-value
  ########################################################
  
  NumberTimesDiffhappenbychance_gifts <- sum(
    abs(diff.random_gifts) >=
      abs(diff.observed_gifts)
  )
  
  pvalue_RPT_JHU_gifts <- (
    NumberTimesDiffhappenbychance_gifts + 1
  ) / (
    number_of_permutations + 1
  )
  
  NumberTimesDiffhappenbychance_gifts
  
  pvalue_RPT_JHU_gifts
  
  diff.observed_gifts
  
  mean(diff.random_gifts)
  
  summary(diff.random_gifts) 
  
  
  ########################################################
  # Gifts: Paired random permutation test
  ########################################################
  
  set.seed(123)
  
  B_gifts <- 50000
  
  gap_gifts <- post_gifts$Gap
  
  perm_gifts <- replicate(B_gifts, {
    
    signs <- sample(
      c(-1, 1),
      size = length(gap_gifts),
      replace = TRUE
    )
    
    mean(gap_gifts * signs)
  })
  
  p_value_perm_gifts <- (
    1 + sum(
      abs(perm_gifts) >=
        abs(mean(gap_gifts))
    )
  ) / (B_gifts + 1)
  
  p_value_perm_gifts
  
  ########################################################
  # Identify the largest donor weight
  ########################################################
  
  weights_gifts <- synth.tables.gifts$tab.w
  
  weights_gifts$Exact_Weight <- as.numeric(
    synth.out.gifts$solution.w
  )
  
  weights_gifts <- weights_gifts %>%
    arrange(desc(Exact_Weight))
  
  weights_gifts
  
  ########################################################
  # Select placebo university
  ########################################################
  
  placebo_id_gifts <- as.numeric(
    as.character(weights_gifts$unit.numbers[1])
  )
  
  placebo_name_gifts <- as.character(
    weights_gifts$unit.names[1]
  )
  
  placebo_id_gifts
  
  placebo_name_gifts
  
  ########################################################
  # Display selected placebo university
  ########################################################
  
  data.frame(
    Institution_Name = placebo_name_gifts,
    ID = placebo_id_gifts,
    Weight = weights_gifts$Exact_Weight[1]
  )
  
  
  ########################################################
  # Placebo test: Gifts
  ########################################################
  
  Placebo_fit_gifts <- fit_SCM_gifts(
    
    outcome = "gifts_t",
    
    unit_id = placebo_id_gifts,
    
    donor_ids = setdiff(
      control_ids,
      placebo_id_gifts
    ),
    
    pre_period = pre_years,
    
    post_period = post_years
  )
  
  ########################################################
  # Extract placebo results
  ########################################################
  
  dataprep.out.gifts.plc <- Placebo_fit_gifts$dataprep
  
  synth.out.gifts.plc <- Placebo_fit_gifts$synth
  
  synth.tables.gifts.plc <- Placebo_fit_gifts$tables
  
  Ydata_gifts_plc <- Placebo_fit_gifts$Ydata
  
  ########################################################
  # Predictor balance and weights
  ########################################################
  
  synth.tables.gifts.plc$tab.pred
  
  synth.tables.gifts.plc$tab.w
  
  synth.tables.gifts.plc$tab.v
  
  Ydata_gifts_plc 
  
  
  ########################################################
  # Plot actual and synthetic placebo university
  ########################################################
  
  p_Placebo_Gifts <- ggplot(
    Ydata_gifts_plc,
    aes(x = year)
  ) +
    
    geom_line(
      aes(
        y = Actual,
        color = "Actual",
        linetype = "Actual"
      ),
      linewidth = 1
    ) +
    
    geom_line(
      aes(
        y = Synthetic,
        color = "Synthetic",
        linetype = "Synthetic"
      ),
      linewidth = 1
    ) +
    
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    scale_color_manual(
      values = c(
        "Actual" = "magenta",
        "Synthetic" = "gray50"
      ),
      
      labels = c(
        "Actual" = paste0(
          placebo_name_gifts, " (Placebo)"
        ),
        
        "Synthetic" = paste(
          "Synthetic", placebo_name_gifts
        )
      )
    ) +
    
    scale_linetype_manual(
      values = c(
        "Actual" = "solid",
        "Synthetic" = "dashed"
      ),
      guide = "none"
    ) +
    
    scale_x_continuous(
      breaks = c(seq(2004, 2023, by = 4), 2023)
    ) +
    
    scale_y_continuous(
      labels = scales::label_dollar()
    ) +
    
    coord_cartesian(
      xlim = c(2004, 2023)
    ) +
    
    labs(
      x = "Fiscal Year",
      y = "Gifts, grants and contracts per entering student (2024 dollars)",
      color = NULL
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "top",
      
      panel.border = element_rect(
        color = "grey50",
        fill = NA,
        linewidth = 0.5
      ),
      
      panel.grid.major.y = element_line(
        color = "grey92",
        linewidth = 0.3
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Placebo_Gifts
  
  ########################################################
  # Placebo: Post-treatment data
  ########################################################
  
  post_gifts_plc <- Ydata_gifts_plc %>%
    filter(year %in% post_years) %>%
    arrange(year)
  
  ########################################################
  # OLS regression: Placebo effect
  ########################################################
  
  ols_gifts_plc <- lm(
    Gap ~ 1,
    data = post_gifts_plc
  )
  
  summary(ols_gifts_plc)
  
  confint(ols_gifts_plc)
  
  ########################################################
  # OLS with Newey-West standard errors
  ########################################################
  
  ols_gifts_plc_NW <- coeftest(
    ols_gifts_plc,
    
    vcov. = NeweyWest(
      ols_gifts_plc,
      lag = 2,
      prewhite = FALSE,
      adjust = TRUE
    )
  )
  
  ols_gifts_plc_NW
  
  ########################################################
  # Random permutation test
  ########################################################
  
  set.seed(123)
  
  B_gifts_plc <- 50000
  
  gap_gifts_plc <- post_gifts_plc$Gap
  
  observed_effect_gifts_plc <- mean(
    gap_gifts_plc
  )
  
  perm_effects_gifts_plc <- replicate(
    B_gifts_plc,
    {
      signs <- sample(
        c(-1, 1),
        size = length(gap_gifts_plc),
        replace = TRUE
      )
      
      mean(gap_gifts_plc * signs)
    }
  )
  
  ########################################################
  # Two-sided permutation p-value
  ########################################################
  
  p_value_perm_gifts_plc <- (
    1 + sum(
      abs(perm_effects_gifts_plc) >=
        abs(observed_effect_gifts_plc)
    )
  ) / (B_gifts_plc + 1)
  
  ########################################################
  # Summary: Individual placebo statistical tests
  ########################################################
  
  effect_summary_gifts_plc <- data.frame(
    
    Institution_Name = placebo_name_gifts,
    
    Actual_Mean = mean(post_gifts_plc$Actual),
    
    Synthetic_Mean = mean(post_gifts_plc$Synthetic),
    
    Average_Placebo_Effect = mean(post_gifts_plc$Gap),
    
    OLS_SE = coef(summary(ols_gifts_plc))[1, 2],
    
    OLS_P_Value = coef(summary(ols_gifts_plc))[1, 4],
    
    Newey_West_SE = ols_gifts_plc_NW[1, 2],
    
    Newey_West_P_Value = ols_gifts_plc_NW[1, 4],
    
    Random_Permutation_P_Value = p_value_perm_gifts_plc
  )
  
  effect_summary_gifts_plc
  
  ########################################################
  # Gifts: In-space placebo tests
  ########################################################
  
  store_gifts <- matrix(
    NA_real_,
    nrow = length(years),
    ncol = length(all_ids)
  )
  
  rownames(store_gifts) <- years
  
  ########################################################
  # Match institution names
  ########################################################
  
  id_names <- legacy_gift %>%
    select(ID, Institution_Name) %>%
    distinct()
  
  colnames(store_gifts) <- id_names$Institution_Name[
    match(all_ids, id_names$ID)
  ]
  
  ########################################################
  # Reuse previously estimated JHU and placebo gaps
  ########################################################
  
  store_gifts[, "Johns Hopkins"] <- Ydata_gifts$Gap[
    match(years, Ydata_gifts$year)
  ]
  
  store_gifts[, placebo_name_gifts] <-
    Ydata_gifts_plc$Gap[
      match(years, Ydata_gifts_plc$year)
    ]
  
  ########################################################
  # Run remaining placebo models
  ########################################################
  
  for (iter in setdiff(
    all_ids,
    c(treated_id, placebo_id_gifts)
  )) {
    
    cat(
      "Estimating gifts for university ID:",
      iter,
      "\n"
    )
    
    placebo_fit <- fit_SCM_gifts(
      
      outcome = "gifts_t",
      
      unit_id = iter,
      
      donor_ids = setdiff(control_ids, iter),
      
      pre_period = pre_years,
      
      post_period = post_years
    )
    
    store_gifts[, match(iter, all_ids)] <-
      placebo_fit$Ydata$Gap[
        match(years, placebo_fit$Ydata$year)
      ]
  }
  

  ########################################################
  # Gifts: Verify complete placebo matrix
  ########################################################
  
  pre_years_gifts <- 2004:2010
  post_years_gifts <- 2011:2018
  years_gifts <- c(pre_years_gifts, post_years_gifts)
  
  stopifnot(
    all(is.finite(store_gifts)),
    nrow(store_gifts) == length(years_gifts),
    ncol(store_gifts) == length(all_ids),
    identical(
      rownames(store_gifts),
      as.character(years_gifts)
    ),
    "Johns Hopkins" %in% colnames(store_gifts)
  )
  
  dim(store_gifts)
  
  # Expected: 15 36
  
  # View(store_gifts)
  
  ########################################################
  # Gifts: Calculate MSPE and RMSPE
  ########################################################
  
  # Pretreatment MSPE
  
  pre_MSPE_gifts <- colMeans(
    store_gifts[
      as.character(pre_years_gifts), ,
      drop = FALSE
    ]^2
  )
  
  # Post-treatment MSPE
  
  post_MSPE_gifts <- colMeans(
    store_gifts[
      as.character(post_years_gifts), ,
      drop = FALSE
    ]^2
  )
  
  stopifnot(
    all(is.finite(pre_MSPE_gifts)),
    all(is.finite(post_MSPE_gifts)),
    all(pre_MSPE_gifts > 0)
  )
  
  # Pretreatment RMSPE
  
  pre_RMSPE_gifts <- sqrt(pre_MSPE_gifts)
  
  # Post-treatment RMSPE
  
  post_RMSPE_gifts <- sqrt(post_MSPE_gifts)
  
  # JHU pretreatment MSPE
  
  JHU_pre_MSPE_gifts <- pre_MSPE_gifts[
    "Johns Hopkins"
  ]
  
  ########################################################
  # MSPE results table
  ########################################################
  
  MSPE_results_gifts <- data.frame(
    
    Institution_Name = colnames(store_gifts),
    
    Pre_MSPE = as.numeric(pre_MSPE_gifts),
    
    Post_MSPE = as.numeric(post_MSPE_gifts),
    
    Pre_RMSPE = as.numeric(pre_RMSPE_gifts),
    
    Post_RMSPE = as.numeric(post_RMSPE_gifts),
    
    MSPE_Ratio = as.numeric(
      post_MSPE_gifts / pre_MSPE_gifts
    ),
    
    Relative_Pre_MSPE = as.numeric(
      pre_MSPE_gifts / JHU_pre_MSPE_gifts
    )
  )
  
  MSPE_results_gifts
  
  # Rank universities by MSPE ratio
  
  MSPE_results_gifts %>%
    arrange(desc(MSPE_Ratio))
  
  
  ########################################################
  # Gifts: Overall policy p-value (2011-2018)
  ########################################################
  
  JHU_ratio_gifts <- MSPE_results_gifts$MSPE_Ratio[
    MSPE_results_gifts$Institution_Name ==
      "Johns Hopkins"
  ]
  
  p_value_gifts <- mean(
    MSPE_results_gifts$MSPE_Ratio >=
      JHU_ratio_gifts
  )
  
  JHU_ratio_gifts
  
  p_value_gifts
  
  ########################################################
  # Rank JHU relative to placebo universities
  ########################################################
  
  placebo_ratios_gifts <-
    MSPE_results_gifts$MSPE_Ratio[
      MSPE_results_gifts$Institution_Name !=
        "Johns Hopkins"
    ]
  
  n_extreme_gifts <- sum(
    placebo_ratios_gifts >= JHU_ratio_gifts
  )
  
  Gifts_policy_inference <- data.frame(
    
    Outcome = "Gifts",
    
    Post_Period = "2011-2018",
    
    Treated_University = "Johns Hopkins",
    
    JHU_MSPE_Ratio = JHU_ratio_gifts,
    
    Number_of_Placebos = length(placebo_ratios_gifts),
    
    Extreme_Placebos = n_extreme_gifts,
    
    Rank = n_extreme_gifts + 1,
    
    P_Value = p_value_gifts
  )
  
  Gifts_policy_inference
  
  
  ########################################################
  # Gifts: Identify MSPE cutoffs
  ########################################################
  
  get_MSPE_cutoff_gifts <- function(cutoff) {
    
    MSPE_results_gifts %>%
      filter(Relative_Pre_MSPE <= cutoff) %>%
      pull(Institution_Name)
  }
  
  keep_20_gifts <- get_MSPE_cutoff_gifts(20)
  
  keep_5_gifts <- get_MSPE_cutoff_gifts(5)
  
  keep_2_gifts <- get_MSPE_cutoff_gifts(2)
  
  ########################################################
  # Summary of retained comparison universities
  ########################################################
  
  MSPE_cutoff_summary_gifts <- data.frame(
    
    Cutoff = c("All", "20x", "5x", "2x"),
    
    Retained_Controls = c(
      ncol(store_gifts),
      length(keep_20_gifts),
      length(keep_5_gifts),
      length(keep_2_gifts)
    ) - 1
  )
  
  MSPE_cutoff_summary_gifts
  
  ########################################################
  # Identify excluded comparison universities
  ########################################################
  
  excluded_universities_gifts <- list(
    
    "20x" = setdiff(
      colnames(store_gifts),
      keep_20_gifts
    ),
    
    "5x" = setdiff(
      colnames(store_gifts),
      keep_5_gifts
    ),
    
    "2x" = setdiff(
      colnames(store_gifts),
      keep_2_gifts
    )
  )
  
  excluded_universities_gifts
  
  ########################################################
  # Gifts: Sensitivity to MSPE cutoffs
  ########################################################
  
  MSPE_sensitivity_gifts <- do.call(
    rbind,
    lapply(c(Inf, 20, 5, 2), function(cutoff) {
      
      retained <- MSPE_results_gifts %>%
        filter(Relative_Pre_MSPE <= cutoff)
      
      data.frame(
        
        Cutoff = cutoff,
        
        Number_of_Controls = nrow(retained) - 1,
        
        JHU_MSPE_Ratio = JHU_ratio_gifts,
        
        Extreme_Placebos = sum(
          retained$MSPE_Ratio >= JHU_ratio_gifts &
            retained$Institution_Name != "Johns Hopkins"
        ),
        
        P_Value = mean(
          retained$MSPE_Ratio >= JHU_ratio_gifts
        )
      )
    })
  )
  
  MSPE_sensitivity_gifts
  
  ########################################################
  # Prepare gifts placebo gap data
  ########################################################
  
  gap_data_gifts <- as.data.frame(store_gifts)
  
  gap_data_gifts$year <- as.numeric(
    rownames(store_gifts)
  )
  
  gap_data_gifts <- gap_data_gifts %>%
    
    pivot_longer(
      cols = -year,
      names_to = "Institution_Name",
      values_to = "Gap"
    ) %>%
    
    mutate(
      Group = if_else(
        Institution_Name == "Johns Hopkins",
        "Johns Hopkins",
        "Comparison universities"
      )
    )
  
  gap_data_gifts
  
  ########################################################
  # Function for MSPE-filtered gifts placebo figures
  ########################################################
  
  plot_Gifts_placebo <- function(keep, plot_title) {
    
    filtered_data <- gap_data_gifts %>%
      filter(Institution_Name %in% keep)
    
    ggplot() +
      
      ####################################################
    # Comparison universities
    ####################################################
    
    geom_line(
      data = filtered_data %>%
        filter(Group == "Comparison universities"),
      
      aes(
        x = year,
        y = Gap,
        group = Institution_Name,
        color = Group
      ),
      
      linewidth = 0.6
    ) +
      
      ####################################################
    # Horizontal zero line
    ####################################################
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.8,
      color = "black"
    ) +
      
      ####################################################
    # Treatment year
    ####################################################
    
    geom_vline(
      xintercept = min(post_years_gifts),
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
      
      ####################################################
    # Johns Hopkins
    ####################################################
    
    geom_line(
      data = filtered_data %>%
        filter(Group == "Johns Hopkins"),
      
      aes(
        x = year,
        y = Gap,
        color = Group
      ),
      
      linewidth = 1.3
    ) +
      
      scale_color_manual(
        values = c(
          "Johns Hopkins" = "magenta",
          "Comparison universities" = "gray65"
        ),
        
        breaks = c(
          "Johns Hopkins",
          "Comparison universities"
        )
      ) +
      
      scale_x_continuous(
        breaks = sort(unique(c(
          seq(min(years_gifts),
              max(years_gifts),
              by = 4),
          max(years_gifts)
        )))
      ) +
      
      scale_y_continuous(
        labels = scales::label_dollar()
      ) +
      
      coord_cartesian(
        xlim = range(years_gifts)
      ) +
      
      labs(
        x = "Fiscal Year",
        y = "Gap in gifts, grants and contracts",
        color = NULL,
        title = plot_title,
        
        subtitle = paste(
          length(keep) - 1,
          "comparison universities"
        )
      ) +
      
      theme_classic(base_size = 12) +
      
      theme(
        legend.position = "top",
        
        panel.border = element_rect(
          color = "black",
          fill = NA,
          linewidth = 0.5
        ),
        
        panel.grid.major.y = element_line(
          color = "grey92",
          linewidth = 0.3
        ),
        
        plot.margin = margin(10, 10, 10, 10)
      )
  }
  
  ########################################################
  # All comparison universities
  ########################################################
  
  p_Gifts_Placebo_All <- plot_Gifts_placebo(
    keep = colnames(store_gifts),
    plot_title = "All comparison universities"
  )
  
  p_Gifts_Placebo_All
  
  ########################################################
  # 20 times pretreatment MSPE
  ########################################################
  
  p_Gifts_Placebo_20 <- plot_Gifts_placebo(
    keep = keep_20_gifts,
    plot_title = "Pre-MSPE cutoff: 20 times JHU"
  )
  
  p_Gifts_Placebo_20
  
  ########################################################
  # 5 times pretreatment MSPE
  ########################################################
  
  p_Gifts_Placebo_5 <- plot_Gifts_placebo(
    keep = keep_5_gifts,
    plot_title = "Pre-MSPE cutoff: 5 times JHU"
  )
  
  p_Gifts_Placebo_5
  
  ########################################################
  # 2 times pretreatment MSPE
  ########################################################
  
  p_Gifts_Placebo_2 <- plot_Gifts_placebo(
    keep = keep_2_gifts,
    plot_title = "Pre-MSPE cutoff: 2 times JHU"
  )
  
  p_Gifts_Placebo_2
  
  ########################################################
  # Combine all four placebo figures
  ########################################################
  
  Figure_Gifts_Placebo <-
    (p_Gifts_Placebo_All | p_Gifts_Placebo_20) /
    (p_Gifts_Placebo_5   | p_Gifts_Placebo_2)
  
  Figure_Gifts_Placebo <- Figure_Gifts_Placebo +
    
    plot_annotation(
      tag_levels = "a",
      title = "Placebo tests: Gifts, grants and contracts",
      subtitle = "Restricted post-treatment period: 2011-2018"
    ) +
    
    plot_layout(guides = "collect") &
    
    theme(legend.position = "bottom")
  
  Figure_Gifts_Placebo
  
  ########################################################
  # Gifts: Post/pre MSPE ratio histogram
  ########################################################
  
  p_Gifts_MSPE_hist <- ggplot(
    MSPE_results_gifts,
    aes(x = MSPE_Ratio)
  ) +
    
    geom_histogram(
      bins = 25,
      boundary = 0,
      fill = "gray80",
      color = "black"
    ) +
    
    geom_vline(
      xintercept = JHU_ratio_gifts,
      color = "magenta",
      linewidth = 1.3
    ) +
    
    annotate(
      "text",
      x = JHU_ratio_gifts,
      y = Inf,
      label = "Johns Hopkins",
      color = "magenta",
      hjust = 0.5,
      vjust = 2
    ) +
    
    labs(
      x = "Post-treatment / Pretreatment MSPE ratio",
      y = "Frequency",
      
      title = "Gifts: Restricted post-treatment period",
      
      subtitle = paste0(
        "2011-2018; JHU MSPE ratio = ",
        round(JHU_ratio_gifts, 2),
        "; Placebo p-value = ",
        round(p_value_gifts, 4)
      )
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
  
  p_Gifts_MSPE_hist
  
  ########################################################
  # Gifts: Adjust annual gaps by pretreatment RMSPE
  ########################################################
  
  adjusted_gaps_gifts <- sweep(
    store_gifts,
    MARGIN = 2,
    STATS = pre_RMSPE_gifts,
    FUN = "/"
  )
  
  ########################################################
  # Calculate annual two-sided placebo p-values
  ########################################################
  
  annual_pvalues_gifts <- sapply(
    post_years_gifts,
    function(t) {
      
      year_row <- as.character(t)
      
      JHU_statistic <- abs(
        adjusted_gaps_gifts[
          year_row, "Johns Hopkins"
        ]
      )
      
      mean(
        abs(adjusted_gaps_gifts[year_row, ]) >=
          JHU_statistic
      )
    }
  )
  
  ########################################################
  # Create annual gifts treatment effect table
  ########################################################
  
  Annual_Gifts_results <- data.frame(
    
    Year = post_years_gifts,
    
    Treatment_Effect = as.numeric(
      store_gifts[
        as.character(post_years_gifts),
        "Johns Hopkins"
      ]
    ),
    
    P_value = as.numeric(
      annual_pvalues_gifts
    )
  )
  
  ########################################################
  # Add statistical significance stars
  ########################################################
  
  Annual_Gifts_results <- Annual_Gifts_results %>%
    
    mutate(
      Significance = case_when(
        P_value < 0.01 ~ "***",
        P_value < 0.05 ~ "**",
        P_value < 0.10 ~ "*",
        TRUE ~ ""
      )
    )
  
  Annual_Gifts_results
  
  ########################################################
  # Format annual gifts treatment effects and p-values
  ########################################################
  
  Annual_Gifts_table <- Annual_Gifts_results %>%
    
    mutate(
      
      Gifts = paste0(
        scales::dollar(
          Treatment_Effect,
          accuracy = 1
        ),
        Significance,
        "<br>",
        "[", sprintf("%.3f", P_value), "]"
      )
    ) %>%
    
    select(Year, Gifts) %>%
    
    gt() %>%
    
    fmt_markdown(columns = Gifts) %>%
    
    tab_header(
      title = md(
        "**Estimated effects of eliminating legacy preferences**"
      ),
      subtitle = "Johns Hopkins University, 2011-2018"
    ) %>%
    
    cols_label(
      Year = "Fiscal Year",
      Gifts = "Gifts, grants and contracts per entering student ($)"
    ) %>%
    
    cols_align(
      align = "center",
      columns = everything()
    ) %>%
    
    tab_source_note(
      source_note = md(
        "*** p < 0.01, ** p < 0.05, * p < 0.10"
      )
    ) %>%
    
    tab_source_note(
      source_note = md(
        "Note: Effects are estimated using the synthetic
      control method and expressed in inflation-adjusted
      2024 dollars per entering student. P-values in
      brackets are derived from in-space placebo tests
      adjusted for pretreatment RMSPE. The post-treatment
      period is restricted to 2011-2018 to avoid potential
      confounding from the Bloomberg donation in FY2019."
      )
    ) %>%
    
    tab_options(
      table.font.size = px(13),
      table.width = pct(80),
      data_row.padding = px(5),
      column_labels.font.weight = "bold"
    )
  
  Annual_Gifts_table
  
  ########################################################
  # URM: Define study periods
  ########################################################
  
  pre_years_urm <- 2004:2010
  
  post_years_urm <- 2011:2023
  
  years_urm <- 2004:2023
  
  store_urm <- store
  
  ########################################################
  # Verify URM placebo matrix
  ########################################################
  
  stopifnot(
    all(is.finite(store_urm)),
    nrow(store_urm) == 20,
    ncol(store_urm) == 36,
    identical(
      rownames(store_urm),
      as.character(years_urm)
    ),
    "Johns Hopkins" %in% colnames(store_urm)
  )
  
  ########################################################
  # URM: Recalculate pretreatment MSPE and RMSPE
  ########################################################
  
  pre_MSPE_urm <- colMeans(
    store_urm[
      as.character(pre_years_urm), ,
      drop = FALSE
    ]^2
  )
  
  pre_RMSPE_urm <- sqrt(pre_MSPE_urm)
  
  stopifnot(
    all(is.finite(pre_RMSPE_urm)),
    all(pre_RMSPE_urm > 0)
  )
  
  ########################################################
  # URM: Adjust annual gaps by pretreatment RMSPE
  ########################################################
  
  adjusted_gaps_urm <- sweep(
    store_urm,
    MARGIN = 2,
    STATS = pre_RMSPE_urm,
    FUN = "/"
  )
  
  stopifnot(
    all(is.finite(adjusted_gaps_urm))
  )
  
  ########################################################
  # URM: Calculate annual two-sided placebo p-values
  ########################################################
  
  annual_pvalues_urm <- sapply(
    post_years_urm,
    function(t) {
      
      year_row <- as.character(t)
      
      JHU_statistic <- abs(
        adjusted_gaps_urm[
          year_row, "Johns Hopkins"
        ]
      )
      
      mean(
        abs(adjusted_gaps_urm[year_row, ]) >=
          JHU_statistic
      )
    }
  )
  
  annual_pvalues_urm
  
  
  ########################################################
  # URM: Annual treatment effect results
  ########################################################
  
  Annual_URM_results <- data.frame(
    
    Year = post_years_urm,
    
    Treatment_Effect = as.numeric(
      store_urm[
        as.character(post_years_urm),
        "Johns Hopkins"
      ]
    ),
    
    P_value = as.numeric(
      annual_pvalues_urm
    )
  )
  
  ########################################################
  # Add statistical significance stars
  ########################################################
  
  Annual_URM_results <- Annual_URM_results %>%
    
    mutate(
      Significance = case_when(
        P_value < 0.01 ~ "***",
        P_value < 0.05 ~ "**",
        P_value < 0.10 ~ "*",
        TRUE ~ ""
      )
    )
  
  stopifnot(
    all(is.finite(Annual_URM_results$P_value))
  )
  
  Annual_URM_results
  
  
  ########################################################
  # Overall treatment effects and statistical significance
  ########################################################
  
  Overall_results <- data.frame(
    
    Outcome = c(
      "URM",
      "Tuition",
      "Gifts"
    ),
    
    Post_Period = c(
      "2011-2023",
      "2011-2023",
      "2011-2018"
    ),
    
    Average_Effect = c(
      diff.observed_urm,
      diff.observed_tuition,
      diff.observed_gifts
    ),
    
    OLS_P = c(
      
      summary(OLS_JHU_urm)$coefficients[
        "tr", "Pr(>|t|)"
      ],
      
      summary(OLS_JHU_tuition)$coefficients[
        "tr", "Pr(>|t|)"
      ],
      
      summary(OLS_JHU_gifts)$coefficients[
        "tr", "Pr(>|t|)"
      ]
    ),
    
    RPT_P = c(
      pvalue_RPT_JHU_urm,
      pvalue_RPT_JHU_tuition,
      pvalue_RPT_JHU_gifts
    ),
    
    MSPE_Ratio = c(
      JHU_ratio,
      JHU_ratio_tuition,
      JHU_ratio_gifts
    ),
    
    MSPE_P = c(
      p_value,
      p_value_tuition,
      p_value_gifts
    )
  )
  
  Overall_results
  
  ########################################################
  # Combine annual results: All three outcomes
  ########################################################
  
  Annual_Combined_results <- Annual_URM_results %>%
    
    select(
      Year,
      URM_Effect = Treatment_Effect,
      URM_P = P_value,
      URM_Stars = Significance
    ) %>%
    
    left_join(
      
      Annual_Tuition_results %>%
        select(
          Year,
          Tuition_Effect = Treatment_Effect,
          Tuition_P = P_value,
          Tuition_Stars = Significance
        ),
      
      by = "Year"
    ) %>%
    
    left_join(
      
      Annual_Gifts_results %>%
        select(
          Year,
          Gifts_Effect = Treatment_Effect,
          Gifts_P = P_value,
          Gifts_Stars = Significance
        ),
      
      by = "Year"
    )
  
  ########################################################
  # Verify annual p-values
  ########################################################
  
  stopifnot(
    all(is.finite(Annual_Combined_results$URM_P)),
    all(is.finite(Annual_Combined_results$Tuition_P)),
    all(is.finite(
      Annual_Combined_results$Gifts_P[
        Annual_Combined_results$Year %in% 2011:2018
      ]
    ))
  )
  
  Annual_Combined_results  
  
  ########################################################
  # Format annual treatment effects and p-values
  ########################################################
  
  Annual_formatted <- Annual_Combined_results %>%
    
    mutate(
      
      URM = paste0(
        sprintf("%.3f", URM_Effect),
        URM_Stars,
        "<br>",
        "[", sprintf("%.3f", URM_P), "]"
      ),
      
      Tuition = paste0(
        scales::dollar(
          Tuition_Effect,
          accuracy = 1
        ),
        Tuition_Stars,
        "<br>",
        "[", sprintf("%.3f", Tuition_P), "]"
      ),
      
      Gifts = if_else(
        
        is.na(Gifts_Effect),
        
        "N/A",
        
        paste0(
          scales::dollar(
            Gifts_Effect,
            accuracy = 1
          ),
          Gifts_Stars,
          "<br>",
          "[", sprintf("%.3f", Gifts_P), "]"
        )
      ),
      
      Year = as.character(Year)
    ) %>%
    
    select(Year, URM, Tuition, Gifts)
  
  Annual_formatted
  
  ########################################################
  # Function to format p-values
  ########################################################
  
  format_pvalue <- function(p) {
    
    ifelse(
      is.na(p),
      "N/A",
      ifelse(
        p < 0.001,
        "< 0.001",
        sprintf("%.3f", p)
      )
    )
  }
  
  ########################################################
  # Function for significance stars
  ########################################################
  
  get_stars <- function(p) {
    
    case_when(
      p < 0.01 ~ "***",
      p < 0.05 ~ "**",
      p < 0.10 ~ "*",
      TRUE ~ ""
    )
  }
  
  ########################################################
  # Overall summary rows
  ########################################################
  
  Overall_formatted <- data.frame(
    
    Year = c(
      "Post-treatment period",
      "Average treatment effect",
      "OLS p-value",
      "Random permutation p-value",
      "Post/pre MSPE ratio",
      "MSPE ratio p-value"
    ),
    
    URM = c(
      
      Overall_results$Post_Period[1],
      
      sprintf(
        "%.3f",
        Overall_results$Average_Effect[1]
      ),
      
      paste0(
        format_pvalue(Overall_results$OLS_P[1]),
        get_stars(Overall_results$OLS_P[1])
      ),
      
      paste0(
        format_pvalue(Overall_results$RPT_P[1]),
        get_stars(Overall_results$RPT_P[1])
      ),
      
      sprintf(
        "%.3f",
        Overall_results$MSPE_Ratio[1]
      ),
      
      paste0(
        format_pvalue(Overall_results$MSPE_P[1]),
        get_stars(Overall_results$MSPE_P[1])
      )
    ),
    
    Tuition = c(
      
      Overall_results$Post_Period[2],
      
      scales::dollar(
        Overall_results$Average_Effect[2],
        accuracy = 1
      ),
      
      paste0(
        format_pvalue(Overall_results$OLS_P[2]),
        get_stars(Overall_results$OLS_P[2])
      ),
      
      paste0(
        format_pvalue(Overall_results$RPT_P[2]),
        get_stars(Overall_results$RPT_P[2])
      ),
      
      sprintf(
        "%.3f",
        Overall_results$MSPE_Ratio[2]
      ),
      
      paste0(
        format_pvalue(Overall_results$MSPE_P[2]),
        get_stars(Overall_results$MSPE_P[2])
      )
    ),
    
    Gifts = c(
      
      Overall_results$Post_Period[3],
      
      scales::dollar(
        Overall_results$Average_Effect[3],
        accuracy = 1
      ),
      
      paste0(
        format_pvalue(Overall_results$OLS_P[3]),
        get_stars(Overall_results$OLS_P[3])
      ),
      
      paste0(
        format_pvalue(Overall_results$RPT_P[3]),
        get_stars(Overall_results$RPT_P[3])
      ),
      
      sprintf(
        "%.3f",
        Overall_results$MSPE_Ratio[3]
      ),
      
      paste0(
        format_pvalue(Overall_results$MSPE_P[3]),
        get_stars(Overall_results$MSPE_P[3])
      )
    )
  )
  
  Overall_formatted
  
  ########################################################
  # Combine annual and overall results
  ########################################################
  
  Final_Combined_results <- bind_rows(
    
    Annual_formatted %>%
      mutate(
        Section = "Annual treatment effects"
      ),
    
    Overall_formatted %>%
      mutate(
        Section = "Overall treatment effects and inference"
      )
  )
  
  ########################################################
  # Final publication-style table
  ########################################################
  
  Final_Combined_table <- Final_Combined_results %>%
    
    gt(
      groupname_col = "Section"
    ) %>%
    
    fmt_markdown(
      columns = c(URM, Tuition, Gifts)
    ) %>%
    
    tab_header(
      
      title = md(
        "**Estimated effects of eliminating legacy preferences**"
      ),
      
      subtitle = "Johns Hopkins University"
    ) %>%
    
    cols_label(
      
      Year = "Fiscal Year / Statistic",
      
      URM = "URM enrollment (pp)",
      
      Tuition = "Tuition cost ($)",
      
      Gifts = "Gifts, grants and contracts per entering student ($)"
    ) %>%
    
    cols_align(
      align = "center",
      columns = c(URM, Tuition, Gifts)
    ) %>%
    
    cols_align(
      align = "left",
      columns = Year
    ) %>%
    
    ######################################################
  # Style section headings
  ######################################################
  
  tab_style(
    style = list(
      cell_fill(color = "grey90"),
      cell_text(weight = "bold")
    ),
    locations = cells_row_groups()
  ) %>%
    
    ######################################################
  # Highlight average treatment effects
  ######################################################
  
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      rows = Year == "Average treatment effect"
    )
  ) %>%
    
    ######################################################
  # Highlight primary SCM statistical inference
  ######################################################
  
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      rows = Year == "MSPE ratio p-value"
    )
  ) %>%
    
    ######################################################
  # Statistical significance note
  ######################################################
  
  tab_source_note(
    source_note = md(
      "*** p < 0.01, ** p < 0.05, * p < 0.10"
    )
  ) %>%
    
    ######################################################
  # Methodological notes
  ######################################################
  
  tab_source_note(
    source_note = md(
      "Note: Treatment effects are estimated using the
      synthetic control method. URM enrollment effects
      are expressed in percentage points. Financial
      outcomes are expressed in inflation-adjusted
      2024 dollars."
    )
  ) %>%
    
    tab_source_note(
      source_note = md(
        "Annual p-values in brackets are derived from
      two-sided in-space placebo tests adjusted for
      pretreatment RMSPE. Overall statistical inference
      includes original-scale OLS, 50,000 random
      permutations, and post/pre MSPE ratio placebo tests."
      )
    ) %>%
    
    tab_source_note(
      source_note = md(
        "The gifts outcome is restricted to 2011-2018
      to address potential history bias associated
      with the Bloomberg donation. N/A indicates
      years outside the restricted analysis."
      )
    ) %>%
    
    tab_source_note(
      source_note = md(
        "OLS and random permutation p-values are
      supplementary. Primary statistical inference
      is based on institution-level placebo tests."
      )
    ) %>%
    
    ######################################################
  # Table formatting
  ######################################################
  
  tab_options(
    table.font.size = px(13),
    table.width = pct(100),
    data_row.padding = px(5),
    column_labels.font.weight = "bold",
    row_group.font.weight = "bold"
  )
  
  Final_Combined_table
  
  
  
  
  ########################################################
# SCM: Pell Grant recipient enrollment
########################################################
dataprep.out.pell <- dataprep(
  foo = legacy_gift,
  predictors = c(
    "tuitioncost",
    "totalclass",
    "SAT_Verbal",
    "SAT_Math",
    "URM_PCT"
  ),
  
  predictors.op = "mean",
  time.predictors.prior = 2004:2010,
  special.predictors = list(
    list("sec.Pell_PCT", 2009:2010, "mean"),
    list("gifts_t", 2004:2010, "mean")
  ),
  dependent = "sec.Pell_PCT",
  unit.variable = "ID",
  unit.names.variable = "Institution_Name",
  time.variable = "Fiscal_Year",
  treatment.identifier = treated_id,
  controls.identifier = control_ids,
  time.optimize.ssr = 2009:2010,
  time.plot = 2009:2023
)

synth.out.pell <- synth(
  data.prep.obj = dataprep.out.pell,
  method = "BFGS"
)

synth.tables.pell <- synth.tab(
  dataprep.res = dataprep.out.pell,
  synth.res = synth.out.pell
)


# Predictor balance
synth.tables.pell$tab.pred
#                                   Treated  Synthetic Sample Mean
# tuitioncost                     54085.901  52075.790   51287.167
# totalclass                       1285.714   1386.794    1711.948
# SAT_Verbal                        628.571    654.355     640.476
# SAT_Math                          657.143    689.915     663.310
# URM_PCT                            12.933     14.392      14.455
# special.sec.Pell_PCT.2009.2010     13.500     13.500      15.450
# special.gifts_t.2004.2010      569912.536 443105.367  254867.480

# Donor weights
synth.tables.pell$tab.w

# Predictor weights
synth.tables.pell$tab.v





























########################################################
# Pell: Pretreatment fit
########################################################

Pell_pre_fit <- data.frame(
  Year = 2009:2010,
  
  Actual = as.numeric(
    dataprep.out.pell$Z1
  ),
  
  Synthetic = as.numeric(
    dataprep.out.pell$Z0 %*%
      synth.out.pell$solution.w
  )
)

Pell_pre_fit$Gap <- Pell_pre_fit$Actual -
  Pell_pre_fit$Synthetic

Pell_pre_fit

pre_MSPE_pell <- mean(
  Pell_pre_fit$Gap^2
)

pre_RMSPE_pell <- sqrt(
  pre_MSPE_pell
)

pre_MSPE_pell
pre_RMSPE_pell

########################################################
# Study design: Pell Grant enrollment
########################################################

pre_years_pell <- 2009:2010

post_years_pell <- 2011:2023

years_pell <- c(
  pre_years_pell,
  post_years_pell
)

########################################################
# Extract actual and synthetic Pell outcomes
########################################################

Ydata_pell <- data.frame(
  
  year = as.numeric(
    rownames(dataprep.out.pell$Y1plot)
  ),
  
  Actual = as.numeric(
    dataprep.out.pell$Y1plot
  ),
  
  Synthetic = as.numeric(
    dataprep.out.pell$Y0plot %*%
      synth.out.pell$solution.w
  )
)

Ydata_pell$Gap <- Ydata_pell$Actual -
  Ydata_pell$Synthetic

Ydata_pell

########################################################
# Pell: Estimated treatment effects for Johns Hopkins
########################################################

actual_pell <- Ydata_pell$Actual[
  Ydata_pell$year %in% post_years_pell
]

synthetic_pell <- Ydata_pell$Synthetic[
  Ydata_pell$year %in% post_years_pell
]

########################################################
# Calculate estimated treatment effects
########################################################

actual_mean_pell <- mean(actual_pell)

synthetic_mean_pell <- mean(synthetic_pell)

diff.observed_pell <- actual_mean_pell -
  synthetic_mean_pell

relative_effect_pell <- (
  diff.observed_pell / synthetic_mean_pell
) * 100

symmetric_difference_pell <- (
  diff.observed_pell /
    mean(c(actual_mean_pell, synthetic_mean_pell))
) * 100

########################################################
# Summary of estimated treatment effects
########################################################

Pell_effect_summary <- data.frame(
  
  Actual_Mean = actual_mean_pell,
  
  Synthetic_Mean = synthetic_mean_pell,
  
  Average_Treatment_Effect = diff.observed_pell,
  
  Relative_Effect_PCT = relative_effect_pell,
  
  Symmetric_Difference_PCT = symmetric_difference_pell
)

Pell_effect_summary


########################################################
# Plot actual vs. synthetic Johns Hopkins: Pell
########################################################

p_Pell <- ggplot(Ydata_pell, aes(x = year)) +
  
  geom_line(
    aes(
      y = Actual,
      color = "Johns Hopkins",
      linetype = "Johns Hopkins"
    ),
    linewidth = 1
  ) +
  
  geom_line(
    aes(
      y = Synthetic,
      color = "Synthetic Johns Hopkins",
      linetype = "Synthetic Johns Hopkins"
    ),
    linewidth = 1
  ) +
  
  geom_vline(
    xintercept = 2011,
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  scale_color_manual(
    values = c(
      "Johns Hopkins" = "magenta",
      "Synthetic Johns Hopkins" = "grey50"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  scale_linetype_manual(
    values = c(
      "Johns Hopkins" = "solid",
      "Synthetic Johns Hopkins" = "dashed"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  scale_x_continuous(
    breaks = c(2009, 2011, 2015, 2019, 2023)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "Pell Grant recipients (%)",
    color = NULL,
    linetype = NULL
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "top",
    
    panel.border = element_rect(
      color = "grey50",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_Pell

########################################################
# Pell: Gap between actual and synthetic Johns Hopkins
########################################################

p_Pell_gap <- ggplot(
  Ydata_pell,
  aes(x = year, y = Gap)
) +
  
  geom_line(
    color = "magenta",
    linewidth = 1.2
  ) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_vline(
    xintercept = min(post_years_pell),
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  scale_x_continuous(
    breaks = c(2009, 2011, 2015, 2019, 2023)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "Gap in Pell Grant enrollment (percentage points)"
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_Pell_gap

########################################################
# Pell: OLS significance tests for Johns Hopkins
########################################################

n_pell <- length(actual_pell)

stopifnot(
  n_pell > 1,
  length(actual_pell) == length(synthetic_pell),
  all(is.finite(actual_pell)),
  all(is.finite(synthetic_pell))
)

l_pell <- data.frame(
  
  y = c(actual_pell, synthetic_pell),
  
  tr = c(rep(1, n_pell), rep(0, n_pell))
)

OLS_JHU_pell <- lm(
  y ~ tr,
  data = l_pell
)

summary(OLS_JHU_pell)

########################################################
# Pell: Random permutation test (JHU)
########################################################

number_of_permutations <- 50000

diff.random_pell <- numeric(
  number_of_permutations
)

combined_pell <- c(
  actual_pell,
  synthetic_pell
)

set.seed(47)

########################################################
# Conduct random permutations
########################################################

for (i in seq_len(number_of_permutations)) {
  
  shuffled <- sample(
    combined_pell,
    length(combined_pell),
    replace = FALSE
  )
  
  a.random <- shuffled[1:n_pell]
  
  b.random <- shuffled[(n_pell + 1):(2 * n_pell)]
  
  diff.random_pell[i] <- mean(a.random) -
    mean(b.random)
}

########################################################
# Verify permutation distribution
########################################################

stopifnot(
  length(diff.random_pell) == number_of_permutations,
  all(is.finite(diff.random_pell)),
  sd(diff.random_pell) > 0
)

########################################################
# Calculate two-sided permutation p-value
########################################################

NumberTimesDiffhappenbychance_pell <- sum(
  abs(diff.random_pell) >= abs(diff.observed_pell)
)

pvalue_RPT_JHU_pell <- (
  NumberTimesDiffhappenbychance_pell + 1
) / (
  number_of_permutations + 1
)

########################################################
# Display permutation test results
########################################################

NumberTimesDiffhappenbychance_pell

pvalue_RPT_JHU_pell

diff.observed_pell

mean(diff.random_pell)

summary(diff.random_pell)


########################################################
# Pell: Summary of statistical significance tests
########################################################

Pell_significance_results <- data.frame(
  
  Method = c(
    "Original-scale OLS",
    "50,000 random permutations"
  ),
  
  Estimate = c(
    coef(OLS_JHU_pell)["tr"],
    diff.observed_pell
  ),
  
  P_value = c(
    summary(OLS_JHU_pell)$coefficients["tr", "Pr(>|t|)"],
    pvalue_RPT_JHU_pell
  ),
  
  row.names = NULL
)

Pell_significance_results


########################################################
# Identify the largest donor weight: Pell
########################################################

donor_weights_pell <- synth.tables.pell$tab.w

max_index_pell <- which.max(
  synth.out.pell$solution.w
)

placebo_id_pell <- as.numeric(
  as.character(
    donor_weights_pell$unit.numbers[max_index_pell]
  )
)

placebo_name_pell <- as.character(
  donor_weights_pell$unit.names[max_index_pell]
)

placebo_id_pell

placebo_name_pell


########################################################
# Individual placebo test: Pell Grant enrollment
########################################################

dataprep.out.pell.plc <- dataprep(
  
  foo = legacy_gift,
  
  predictors = c(
    "tuitioncost",
    "totalclass",
    "SAT_Verbal",
    "SAT_Math",
    "URM_PCT"
  ),
  
  predictors.op = "mean",
  
  time.predictors.prior = 2004:2010,
  
  special.predictors = list(
    list("sec.Pell_PCT", 2009:2010, "mean"),
    list("gifts_t", 2004:2010, "mean")
  ),
  
  dependent = "sec.Pell_PCT",
  
  unit.variable = "ID",
  unit.names.variable = "Institution_Name",
  time.variable = "Fiscal_Year",
  
  treatment.identifier = placebo_id_pell,
  
  controls.identifier = setdiff(
    control_ids,
    placebo_id_pell
  ),
  
  time.optimize.ssr = pre_years_pell,
  
  time.plot = years_pell
)

synth.out.pell.plc <- tryCatch(
  
  synth(
    data.prep.obj = dataprep.out.pell.plc,
    optimxmethod = "BFGS"
  ),
  
  error = function(e) {
    
    synth(
      data.prep.obj = dataprep.out.pell.plc,
      optimxmethod = "Nelder-Mead"
    )
  }
)


########################################################
# Extract actual and synthetic MIT: Pell
########################################################

Ydata_pell_plc <- data.frame(
  
  year = as.numeric(
    rownames(dataprep.out.pell.plc$Y1plot)
  ),
  
  Actual = as.numeric(
    dataprep.out.pell.plc$Y1plot
  ),
  
  Synthetic = as.numeric(
    dataprep.out.pell.plc$Y0plot %*%
      synth.out.pell.plc$solution.w
  )
)

Ydata_pell_plc$Gap <- Ydata_pell_plc$Actual -
  Ydata_pell_plc$Synthetic

Ydata_pell_plc

########################################################
# Plot actual and synthetic Duke: Pell
########################################################

p_Duke_Pell <- ggplot(
  Ydata_pell_plc,
  aes(x = year)
) +
  
  geom_line(
    aes(
      y = Actual,
      color = "Duke (Placebo)",
      linetype = "Duke (Placebo)"
    ),
    linewidth = 1
  ) +
  
  geom_line(
    aes(
      y = Synthetic,
      color = "Synthetic Duke",
      linetype = "Synthetic Duke"
    ),
    linewidth = 1
  ) +
  
  geom_vline(
    xintercept = 2011,
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  scale_color_manual(
    values = c(
      "Duke (Placebo)" = "magenta",
      "Synthetic Duke" = "gray50"
    )
  ) +
  
  scale_linetype_manual(
    values = c(
      "Duke (Placebo)" = "solid",
      "Synthetic Duke" = "dashed"
    )
  ) +
  
  scale_x_continuous(
    breaks = c(2009, 2011, 2015, 2019, 2023)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "Pell Grant recipients (%)",
    color = NULL,
    linetype = NULL
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "top",
    
    panel.border = element_rect(
      color = "grey50",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_Duke_Pell


########################################################
# Average placebo treatment effect: Duke
########################################################

effect_summary_pell_plc <- data.frame(
  
  Actual_Mean = mean(
    Ydata_pell_plc$Actual[
      Ydata_pell_plc$year %in% post_years_pell
    ]
  ),
  
  Synthetic_Mean = mean(
    Ydata_pell_plc$Synthetic[
      Ydata_pell_plc$year %in% post_years_pell
    ]
  ),
  
  Average_Placebo_Effect = mean(
    Ydata_pell_plc$Gap[
      Ydata_pell_plc$year %in% post_years_pell
    ]
  )
)

effect_summary_pell_plc


########################################################
# Create matrix to store Pell outcome gaps
########################################################

id_names <- legacy_gift %>%
  select(ID, Institution_Name) %>%
  distinct()

store_pell <- matrix(
  
  NA_real_,
  
  nrow = length(years_pell),
  
  ncol = length(all_ids),
  
  dimnames = list(
    
    as.character(years_pell),
    
    id_names$Institution_Name[
      match(all_ids, id_names$ID)
    ]
  )
)

dim(store_pell)


########################################################
# Reuse previously estimated JHU and Duke gaps
########################################################

store_pell[, "Johns Hopkins"] <- Ydata_pell$Gap[
  match(years_pell, Ydata_pell$year)
]

store_pell[, placebo_name_pell] <- Ydata_pell_plc$Gap[
  match(years_pell, Ydata_pell_plc$year)
]


########################################################
# Run placebo tests for each university: Pell
########################################################

failed_placebos_pell <- list()

optimizer_used_pell <- list()

for (iter in setdiff(
  all_ids,
  c(treated_id, placebo_id_pell)
)) {
  
  cat("Estimating university ID:", iter, "\n")
  
  ######################################################
  # Prepare placebo data
  ######################################################
  
  dataprep.placebo.pell <- dataprep(
    
    foo = legacy_gift,
    
    predictors = c(
      "tuitioncost",
      "totalclass",
      "SAT_Verbal",
      "SAT_Math",
      "URM_PCT"
    ),
    
    predictors.op = "mean",
    
    time.predictors.prior = 2004:2010,
    
    special.predictors = list(
      list("sec.Pell_PCT", 2009:2010, "mean"),
      list("gifts_t", 2004:2010, "mean")
    ),
    
    dependent = "sec.Pell_PCT",
    
    unit.variable = "ID",
    unit.names.variable = "Institution_Name",
    time.variable = "Fiscal_Year",
    
    treatment.identifier = iter,
    
    controls.identifier = setdiff(
      control_ids,
      iter
    ),
    
    time.optimize.ssr = pre_years_pell,
    
    time.plot = years_pell
  )
  
  ######################################################
  # Alternative optimization settings
  ######################################################
  
  optimization_settings <- data.frame(
    
    Method = c(
      "BFGS",
      "Nelder-Mead",
      "BFGS",
      "Nelder-Mead"
    ),
    
    Precision = c(5, 5, 3, 3)
  )
  
  synth.placebo.pell <- NULL
  
  last_error <- NULL
  
  ######################################################
  # Attempt synthetic control estimation
  ######################################################
  
  for (k in seq_len(nrow(optimization_settings))) {
    
    candidate <- tryCatch(
      
      synth(
        data.prep.obj = dataprep.placebo.pell,
        
        optimxmethod =
          optimization_settings$Method[k],
        
        Sigf.ipop =
          optimization_settings$Precision[k]
      ),
      
      error = function(e) e
    )
    
    if (inherits(candidate, "error")) {
      
      last_error <- conditionMessage(candidate)
      
      message(
        "Failed: ",
        optimization_settings$Method[k],
        ", Sigf.ipop = ",
        optimization_settings$Precision[k]
      )
      
      next
    }
    
    ####################################################
    # Validate donor weights
    ####################################################
    
    w <- as.numeric(candidate$solution.w)
    
    if (
      all(is.finite(w)) &&
      all(w >= -1e-6) &&
      abs(sum(w) - 1) < 0.001
    ) {
      
      synth.placebo.pell <- candidate
      
      optimizer_used_pell[[as.character(iter)]] <-
        optimization_settings[k, ]
      
      break
      
    } else {
      
      last_error <- "Invalid donor weights"
    }
  }
  
  ######################################################
  # Record unsuccessful placebo estimations
  ######################################################
  
  if (is.null(synth.placebo.pell)) {
    
    failed_placebos_pell[[as.character(iter)]] <-
      last_error
    
    message(
      "All optimization attempts failed for ID ",
      iter
    )
    
    next
  }
  
  ######################################################
  # Store actual minus synthetic outcome gaps
  ######################################################
  
  placebo_gap_pell <- as.numeric(
    
    dataprep.placebo.pell$Y1plot -
      
      (
        dataprep.placebo.pell$Y0plot %*%
          synth.placebo.pell$solution.w
      )
  )
  
  stopifnot(
    length(placebo_gap_pell) == nrow(store_pell),
    all(is.finite(placebo_gap_pell))
  )
  
  store_pell[, match(iter, all_ids)] <-
    placebo_gap_pell
}

########################################################
# Check unsuccessful placebo estimations
########################################################

failed_placebos_pell

optimizer_used_pell

colSums(!is.finite(store_pell))

colnames(store_pell)[
  colSums(!is.finite(store_pell)) > 0
]

stopifnot(
  all(is.finite(store_pell))
)



########################################################
# Pell: Calculate MSPE and RMSPE
########################################################

stopifnot(
  all(is.finite(store_pell)),
  
  all(
    as.character(pre_years_pell) %in%
      rownames(store_pell)
  ),
  
  all(
    as.character(post_years_pell) %in%
      rownames(store_pell)
  )
)

########################################################
# Pretreatment MSPE
########################################################

pre_MSPE_pell <- colMeans(
  
  store_pell[
    as.character(pre_years_pell),
    ,
    drop = FALSE
  ]^2
)

########################################################
# Post-treatment MSPE
########################################################

post_MSPE_pell <- colMeans(
  
  store_pell[
    as.character(post_years_pell),
    ,
    drop = FALSE
  ]^2
)

########################################################
# Pretreatment RMSPE
########################################################

pre_RMSPE_pell <- sqrt(pre_MSPE_pell)

JHU_pre_MSPE_pell <- pre_MSPE_pell[
  "Johns Hopkins"
]

pre_MSPE_pell

post_MSPE_pell

pre_RMSPE_pell


########################################################
# MSPE results table: Pell
########################################################

MSPE_results_pell <- data.frame(
  
  Institution_Name = colnames(store_pell),
  
  Pre_MSPE = as.numeric(pre_MSPE_pell),
  
  Post_MSPE = as.numeric(post_MSPE_pell),
  
  Pre_RMSPE = as.numeric(pre_RMSPE_pell),
  
  MSPE_Ratio = as.numeric(
    post_MSPE_pell / pre_MSPE_pell
  ),
  
  Relative_Pre_MSPE = as.numeric(
    pre_MSPE_pell / JHU_pre_MSPE_pell
  )
)

MSPE_results_pell


MSPE_results_pell %>%
  arrange(Pre_RMSPE)


MSPE_results_pell %>%
  filter(Pre_RMSPE < 0.0001)

########################################################
# Overall placebo p-value: Pell
########################################################

stopifnot(
  all(pre_MSPE_pell > 0),
  all(is.finite(MSPE_results_pell$MSPE_Ratio))
)

JHU_ratio_pell <- MSPE_results_pell$MSPE_Ratio[
  
  MSPE_results_pell$Institution_Name ==
    "Johns Hopkins"
]

p_value_pell <- mean(
  
  MSPE_results_pell$MSPE_Ratio >=
    JHU_ratio_pell
)

JHU_ratio_pell

p_value_pell


########################################################
# Identify universities satisfying MSPE cutoffs: Pell
########################################################

get_MSPE_cutoff_pell <- function(cutoff) {
  
  MSPE_results_pell %>%
    
    filter(Relative_Pre_MSPE <= cutoff) %>%
    
    pull(Institution_Name)
}

keep_20_pell <- get_MSPE_cutoff_pell(20)

keep_5_pell <- get_MSPE_cutoff_pell(5)

keep_2_pell <- get_MSPE_cutoff_pell(2)

########################################################
# Summary of retained comparison universities
########################################################

MSPE_cutoff_summary_pell <- data.frame(
  
  Cutoff = c("All", "20x", "5x", "2x"),
  
  Retained_Controls = c(
    
    ncol(store_pell),
    
    length(keep_20_pell),
    
    length(keep_5_pell),
    
    length(keep_2_pell)
    
  ) - 1
)

MSPE_cutoff_summary_pell

########################################################
# Identify excluded comparison universities
########################################################

excluded_universities_pell <- list(
  
  "20x" = setdiff(
    colnames(store_pell),
    keep_20_pell
  ),
  
  "5x" = setdiff(
    colnames(store_pell),
    keep_5_pell
  ),
  
  "2x" = setdiff(
    colnames(store_pell),
    keep_2_pell
  )
)

excluded_universities_pell

########################################################
# Prepare data for placebo gap figures: Pell
########################################################

gap_data_pell <- as.data.frame(store_pell)

gap_data_pell$year <- as.numeric(
  rownames(store_pell)
)

gap_data_pell <- gap_data_pell %>%
  
  pivot_longer(
    cols = -year,
    names_to = "Institution_Name",
    values_to = "Gap"
  ) %>%
  
  mutate(
    Group = if_else(
      Institution_Name == "Johns Hopkins",
      "Johns Hopkins",
      "Comparison universities"
    )
  )

########################################################
# Verify data
########################################################

head(gap_data_pell)

dim(gap_data_pell)

table(gap_data_pell$Group)

########################################################
# Function for MSPE-filtered placebo figures: Pell
########################################################

plot_Pell_placebo <- function(keep, plot_title) {
  
  filtered_data <- gap_data_pell %>%
    filter(Institution_Name %in% keep)
  
  ggplot() +
    
    geom_line(
      data = filtered_data %>%
        filter(Group == "Comparison universities"),
      
      aes(
        x = year,
        y = Gap,
        group = Institution_Name,
        color = Group
      ),
      linewidth = 0.6
    ) +
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.8,
      color = "black"
    ) +
    
    geom_vline(
      xintercept = 2011,
      linetype = "dotted",
      linewidth = 1.2,
      color = "blue"
    ) +
    
    geom_line(
      data = filtered_data %>%
        filter(Group == "Johns Hopkins"),
      
      aes(
        x = year,
        y = Gap,
        color = Group
      ),
      linewidth = 1.3
    ) +
    
    scale_color_manual(
      values = c(
        "Johns Hopkins" = "magenta",
        "Comparison universities" = "gray65"
      ),
      breaks = c(
        "Johns Hopkins",
        "Comparison universities"
      )
    ) +
    
    scale_x_continuous(
      breaks = c(2009, 2011, 2015, 2019, 2023)
    ) +
    
    labs(
      x = "Fiscal Year",
      
      y = "Gap in Pell enrollment (pp)",
      
      color = NULL,
      
      title = plot_title,
      
      subtitle = paste(
        length(keep) - 1,
        "comparison universities"
      )
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "inside",
      
      legend.position.inside = c(0.02, 0.98),
      
      legend.justification = c(0, 1),
      
      legend.background = element_rect(
        fill = "white",
        color = "black",
        linewidth = 0.5
      ),
      
      panel.border = element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.5
      ),
      
      plot.margin = margin(10, 10, 10, 10)
    )
}


########################################################
# Placebo figures: Pell
########################################################

p_Pell_Placebo_All <- plot_Pell_placebo(
  keep = colnames(store_pell),
  plot_title = "All comparison universities"
)

p_Pell_Placebo_20 <- plot_Pell_placebo(
  keep = keep_20_pell,
  plot_title = "Pre-MSPE cutoff: 20 times JHU"
)

p_Pell_Placebo_5 <- plot_Pell_placebo(
  keep = keep_5_pell,
  plot_title = "Pre-MSPE cutoff: 5 times JHU"
)

p_Pell_Placebo_2 <- plot_Pell_placebo(
  keep = keep_2_pell,
  plot_title = "Pre-MSPE cutoff: 2 times JHU"
)

p_Pell_Placebo_All

p_Pell_Placebo_20

p_Pell_Placebo_5

p_Pell_Placebo_2


########################################################
# Combine all four placebo figures: Pell
########################################################

library(patchwork)

Figure_Pell_Placebo <-
  
  (p_Pell_Placebo_All | p_Pell_Placebo_20) /
  
  (p_Pell_Placebo_5 | p_Pell_Placebo_2)

Figure_Pell_Placebo <- Figure_Pell_Placebo +
  
  plot_annotation(tag_levels = "a") +
  
  plot_layout(guides = "collect") &
  
  theme(legend.position = "bottom")

Figure_Pell_Placebo

########################################################
# Distribution of MSPE ratios: Pell
########################################################

p_Pell_MSPE_hist <- ggplot(
  
  MSPE_results_pell,
  
  aes(x = MSPE_Ratio)
  
) +
  
  geom_histogram(
    bins = 25,
    fill = "gray80",
    color = "black"
  ) +
  
  geom_vline(
    xintercept = JHU_ratio_pell,
    color = "magenta",
    linewidth = 1.3
  ) +
  
  scale_x_log10(
    labels = scales::label_scientific()
  ) +
  
  labs(
    x = "Post-treatment / Pretreatment MSPE ratio (log scale)",
    
    y = "Frequency",
    
    subtitle = paste0(
      "Placebo p-value = ",
      round(p_value_pell, 4)
    )
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_Pell_MSPE_hist


########################################################
# Alternative placebo test: Post-treatment MSPE
########################################################

JHU_post_MSPE_pell <- post_MSPE_pell[
  "Johns Hopkins"
]

p_value_post_MSPE_pell <- mean(
  
  post_MSPE_pell >= JHU_post_MSPE_pell
)

########################################################
# Compare statistical inference
########################################################

Pell_placebo_inference <- data.frame(
  
  Method = c(
    "Post/Pre MSPE ratio",
    "Unadjusted post-MSPE"
  ),
  
  Statistic = c(
    JHU_ratio_pell,
    JHU_post_MSPE_pell
  ),
  
  P_value = c(
    p_value_pell,
    p_value_post_MSPE_pell
  )
)

Pell_placebo_inference

########################################################
# Adjust annual gaps by pretreatment RMSPE: Pell
########################################################

stopifnot(
  
  all(is.finite(store_pell)),
  
  all(is.finite(pre_RMSPE_pell)),
  
  all(pre_RMSPE_pell > 0)
)

adjusted_gaps_pell <- sweep(
  
  store_pell,
  
  MARGIN = 2,
  
  STATS = pre_RMSPE_pell,
  
  FUN = "/"
)

dim(adjusted_gaps_pell)

head(adjusted_gaps_pell)



########################################################
# Annual two-sided placebo p-values: Pell
########################################################

annual_pvalues_pell <- sapply(
  
  post_years_pell,
  
  function(t) {
    
    year_row <- as.character(t)
    
    JHU_statistic <- abs(
      
      adjusted_gaps_pell[
        year_row,
        "Johns Hopkins"
      ]
    )
    
    mean(
      
      abs(
        adjusted_gaps_pell[year_row, ]
      ) >= JHU_statistic
    )
  }
)

annual_pvalues_pell


########################################################
# Annual unadjusted placebo p-values: Pell
########################################################

annual_pvalues_unadjusted_pell <- sapply(
  
  post_years_pell,
  
  function(t) {
    
    year_row <- as.character(t)
    
    JHU_statistic <- abs(
      
      store_pell[
        year_row,
        "Johns Hopkins"
      ]
    )
    
    mean(
      
      abs(
        store_pell[year_row, ]
      ) >= JHU_statistic
    )
  }
)

annual_pvalues_unadjusted_pell



########################################################
# Annual treatment effect table: Pell
########################################################

Annual_Pell_results <- data.frame(
  
  Year = post_years_pell,
  
  Treatment_Effect = as.numeric(
    
    store_pell[
      as.character(post_years_pell),
      "Johns Hopkins"
    ]
  ),
  
  P_value = as.numeric(
    annual_pvalues_pell
  ),
  
  P_value_unadjusted = as.numeric(
    annual_pvalues_unadjusted_pell
  )
)

########################################################
# Add significance stars
########################################################

Annual_Pell_results <- Annual_Pell_results %>%
  
  mutate(
    
    Significance = case_when(
      P_value < 0.01 ~ "***",
      P_value < 0.05 ~ "**",
      P_value < 0.10 ~ "*",
      TRUE ~ ""
    ),
    
    Significance_unadjusted = case_when(
      P_value_unadjusted < 0.01 ~ "***",
      P_value_unadjusted < 0.05 ~ "**",
      P_value_unadjusted < 0.10 ~ "*",
      TRUE ~ ""
    )
  )

Annual_Pell_results



########################################################
# Publication-style annual results: Pell
########################################################

Annual_Pell_table <- Annual_Pell_results %>%
  
  mutate(
    
    Pell_Effect = paste0(
      sprintf("%.3f", Treatment_Effect),
      Significance
    )
  ) %>%
  
  select(
    Year,
    Pell_Effect,
    P_value,
    P_value_unadjusted
  ) %>%
  
  gt() %>%
  
  fmt_number(
    columns = c(
      P_value,
      P_value_unadjusted
    ),
    decimals = 3
  ) %>%
  
  tab_header(
    
    title = md(
      "**Estimated Effects of Eliminating Legacy Preferences**"
    ),
    
    subtitle = "Pell Grant Recipient Enrollment"
  ) %>%
  
  cols_label(
    
    Year = "Fiscal Year",
    
    Pell_Effect = "Treatment Effect (pp)",
    
    P_value = "Adjusted p-value",
    
    P_value_unadjusted = "Unadjusted p-value"
  ) %>%
  
  cols_align(
    align = "center",
    columns = everything()
  ) %>%
  
  tab_source_note(
    
    source_note = md(
      "*** p < 0.01, ** p < 0.05, * p < 0.10.
      Stars correspond to RMSPE-adjusted placebo p-values."
    )
  ) %>%
  
  tab_source_note(
    
    source_note = md(
      "Note: Estimates are expressed in percentage points.
      Adjusted p-values are sensitive to the near-zero
      pretreatment RMSPE. All annual p-values are pointwise
      and are not adjusted for multiple comparisons."
    )
  ) %>%
  
  tab_options(
    
    table.font.size = px(13),
    
    table.width = pct(90),
    
    data_row.padding = px(5),
    
    column_labels.font.weight = "bold"
  )

Annual_Pell_table



########################################################
# Combine URM and Pell annual estimates
########################################################
Annual_Tuition_results <- Tuition_results$annual_results

Annual_Tuition_results


########################################################
# Combine annual treatment effects: URM, Pell, Tuition
########################################################

Annual_Combined_results <- Annual_URM_results %>%
  
  select(
    Year,
    URM_Effect = Treatment_Effect,
    URM_P_value = P_value
  ) %>%
  
  full_join(
    
    Annual_Pell_results %>%
      
      select(
        Year,
        Pell_Effect = Treatment_Effect,
        Pell_P_value = P_value,
        Pell_P_value_unadjusted = P_value_unadjusted
      ),
    
    by = "Year"
  ) %>%
  
  full_join(
    
    Annual_Tuition_results %>%
      
      select(
        Year,
        Tuition_Effect = Treatment_Effect,
        Tuition_P_value = P_value
      ),
    
    by = "Year"
  ) %>%
  
  arrange(Year)

Annual_Combined_results


########################################################
# Combined annual results table: URM, Pell, and Tuition
########################################################

library(gt)

Annual_Combined_table <- Annual_Combined_results %>%
  
  gt() %>%
  
  tab_header(
    title = md("**Estimated Effects of Eliminating Legacy Preferences**"),
    subtitle = "Johns Hopkins University"
  ) %>%
  
  ######################################################
# Group columns by outcome
######################################################

tab_spanner(
  label = "URM Enrollment",
  columns = c(URM_Effect, URM_P_value)
) %>%
  
  tab_spanner(
    label = "Pell Grant Enrollment",
    columns = c(
      Pell_Effect,
      Pell_P_value,
      Pell_P_value_unadjusted
    )
  ) %>%
  
  tab_spanner(
    label = "Tuition Cost",
    columns = c(Tuition_Effect, Tuition_P_value)
  ) %>%
  
  ######################################################
# Column labels
######################################################

cols_label(
  Year = "Year",
  URM_Effect = "Effect (pp)",
  URM_P_value = "p-value",
  Pell_Effect = "Effect (pp)",
  Pell_P_value = "Adjusted p",
  Pell_P_value_unadjusted = "Unadjusted p",
  Tuition_Effect = "Effect ($)",
  Tuition_P_value = "p-value"
) %>%
  
  ######################################################
# Format numerical values
######################################################

fmt_number(
  columns = c(URM_Effect, Pell_Effect),
  decimals = 2
) %>%
  
  fmt_currency(
    columns = Tuition_Effect,
    currency = "USD",
    decimals = 0
  ) %>%
  
  fmt_number(
    columns = c(
      URM_P_value,
      Pell_P_value,
      Pell_P_value_unadjusted,
      Tuition_P_value
    ),
    decimals = 3
  ) %>%
  
  ######################################################
# Replace missing values with dashes
######################################################

sub_missing(
  columns = everything(),
  missing_text = "—"
) %>%
  
  cols_align(
    align = "center",
    columns = everything()
  ) %>%
  
  ######################################################
# Table notes and appearance
######################################################

tab_source_note(
  source_note = md(
    "Note: Enrollment effects are expressed in percentage
      points. Tuition effects are expressed in constant
      2024 dollars. Annual p-values are not adjusted for
      multiple comparisons."
  )
) %>%
  
  tab_source_note(
    source_note = md(
      "Adjusted Pell p-values should be interpreted cautiously
      because of the near-zero pretreatment RMSPE."
    )
  ) %>%
  
  tab_options(
    table.font.size = px(12),
    table.width = pct(100),
    data_row.padding = px(5),
    column_labels.font.weight = "bold"
  )

Annual_Combined_table


########################################################
# Add statistical significance stars
########################################################

# Function to assign significance stars

get_stars <- function(p) {
  
  case_when(
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE ~ ""
  )
}

########################################################
# Add stars to the existing table
########################################################

Annual_Combined_table <- Annual_Combined_table %>%
  
  text_transform(
    locations = cells_body(columns = URM_Effect),
    
    fn = function(x) {
      paste0(
        x,
        get_stars(Annual_Combined_results$URM_P_value)
      )
    }
  ) %>%
  
  text_transform(
    locations = cells_body(columns = Pell_Effect),
    
    fn = function(x) {
      paste0(
        x,
        get_stars(Annual_Combined_results$Pell_P_value)
      )
    }
  ) %>%
  
  text_transform(
    locations = cells_body(columns = Tuition_Effect),
    
    fn = function(x) {
      paste0(
        x,
        get_stars(Annual_Combined_results$Tuition_P_value)
      )
    }
  ) %>%
  
  tab_source_note(
    source_note = "*** p < 0.01, ** p < 0.05, * p < 0.10"
  )

Annual_Combined_table



########################################################
# Overall placebo p-values
########################################################

overall_p_urm <- p_value

overall_p_pell <- p_value_pell

overall_p_pell_unadjusted <- p_value_post_MSPE_pell

overall_p_tuition <- Tuition_results$p_value

########################################################
# Verify overall p-values
########################################################

overall_p_urm
overall_p_pell
overall_p_pell_unadjusted
overall_p_tuition

########################################################
# Add overall placebo p-values
########################################################

Annual_Combined_results_final <- Annual_Combined_results %>%
  
  mutate(Year = as.character(Year)) %>%
  
  bind_rows(
    
    data.frame(
      
      Year = "Overall p-value",
      
      URM_Effect = NA_real_,
      URM_P_value = p_value,
      
      Pell_Effect = NA_real_,
      Pell_P_value = p_value_pell,
      Pell_P_value_unadjusted = p_value_post_MSPE_pell,
      
      Tuition_Effect = NA_real_,
      Tuition_P_value = Tuition_results$p_value
    )
  )

Annual_Combined_results_final

########################################################
# Function to assign significance stars
########################################################

get_stars <- function(p) {
  
  case_when(
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE ~ ""
  )
}

########################################################
# Format treatment effects and p-values
########################################################

Annual_Combined_table <- Annual_Combined_results_final %>%
  
  mutate(
    
    URM_Effect = if_else(
      is.na(URM_Effect),
      "",
      paste0(
        sprintf("%.2f", URM_Effect),
        get_stars(URM_P_value)
      )
    ),
    
    Pell_Effect = if_else(
      is.na(Pell_Effect),
      "",
      paste0(
        sprintf("%.2f", Pell_Effect),
        get_stars(Pell_P_value)
      )
    ),
    
    Tuition_Effect = if_else(
      is.na(Tuition_Effect),
      "",
      paste0(
        scales::dollar(Tuition_Effect, accuracy = 1),
        get_stars(Tuition_P_value)
      )
    )
  ) %>%
  
  gt() %>%
  
  ######################################################
# Table title
######################################################

tab_header(
  title = md(
    "**Estimated Effects of Eliminating Legacy Preferences**"
  ),
  subtitle = "Johns Hopkins University"
) %>%
  
  ######################################################
# Group columns by outcome
######################################################

tab_spanner(
  label = "URM Enrollment",
  columns = c(URM_Effect, URM_P_value)
) %>%
  
  tab_spanner(
    label = "Pell Grant Enrollment",
    columns = c(
      Pell_Effect,
      Pell_P_value,
      Pell_P_value_unadjusted
    )
  ) %>%
  
  tab_spanner(
    label = "Tuition Cost",
    columns = c(Tuition_Effect, Tuition_P_value)
  ) %>%
  
  ######################################################
# Column labels
######################################################

cols_label(
  Year = "Year",
  URM_Effect = "Effect (pp)",
  URM_P_value = "p-value",
  Pell_Effect = "Effect (pp)",
  Pell_P_value = "Adjusted p",
  Pell_P_value_unadjusted = "Unadjusted p",
  Tuition_Effect = "Effect ($)",
  Tuition_P_value = "p-value"
) %>%
  
  ######################################################
# Format p-values
######################################################

fmt_number(
  columns = c(
    URM_P_value,
    Pell_P_value,
    Pell_P_value_unadjusted,
    Tuition_P_value
  ),
  decimals = 3
) %>%
  
  sub_missing(
    columns = everything(),
    missing_text = "—"
  ) %>%
  
  ######################################################
# Add significance stars to overall p-values
######################################################

text_transform(
  locations = cells_body(
    columns = URM_P_value,
    rows = Year == "Overall p-value"
  ),
  fn = function(x) {
    paste0(x, get_stars(p_value))
  }
) %>%
  
  text_transform(
    locations = cells_body(
      columns = Pell_P_value,
      rows = Year == "Overall p-value"
    ),
    fn = function(x) {
      paste0(x, get_stars(p_value_pell))
    }
  ) %>%
  
  text_transform(
    locations = cells_body(
      columns = Pell_P_value_unadjusted,
      rows = Year == "Overall p-value"
    ),
    fn = function(x) {
      paste0(x, get_stars(p_value_post_MSPE_pell))
    }
  ) %>%
  
  text_transform(
    locations = cells_body(
      columns = Tuition_P_value,
      rows = Year == "Overall p-value"
    ),
    fn = function(x) {
      paste0(x, get_stars(Tuition_results$p_value))
    }
  ) %>%
  
  ######################################################
# Highlight overall p-value row
######################################################

tab_style(
  style = list(
    cell_text(weight = "bold"),
    cell_borders(
      sides = "top",
      color = "black",
      weight = px(1.5)
    )
  ),
  locations = cells_body(
    rows = Year == "Overall p-value"
  )
) %>%
  
  cols_align(
    align = "center",
    columns = everything()
  ) %>%
  
  ######################################################
# Table notes
######################################################

tab_source_note(
  source_note = md(
    "Note: Enrollment effects are expressed in percentage
      points. Tuition effects are expressed in constant
      2024 dollars. Annual p-values are not adjusted for
      multiple comparisons."
  )
) %>%
  
  tab_source_note(
    source_note = md(
      "Adjusted Pell p-values should be interpreted cautiously
      because of the near-zero pretreatment RMSPE."
    )
  ) %>%
  
  tab_source_note(
    source_note = md(
      "Overall adjusted p-values are based on post/pre-MSPE
      ratios. The overall unadjusted Pell p-value is based
      on post-treatment MSPE alone."
    )
  ) %>%
  
  tab_source_note(
    source_note = "*** p < 0.01, ** p < 0.05, * p < 0.10"
  ) %>%
  
  tab_options(
    table.font.size = px(12),
    table.width = pct(100),
    data_row.padding = px(5),
    column_labels.font.weight = "bold"
  )

Annual_Combined_table































# now do figure
data <- store
rownames(data) <- 2006:2020

# Set bounds in gaps data
gap.start     <- 1
gap.end       <- nrow(data)
years         <- 2006:2020
gap.end.pre  <- which(rownames(data)=="2012")

#  MSPE Pre-Treatment
mse <- apply(data[ gap.start:gap.end.pre,]^2,2,mean)
basque.mse <- as.numeric(mse["Johns Hopkins"])
Cex.set <- .75

# Plot
# pdf("E:/Users/msgc/My Documents/Ph. D/Dropbox/Stats3PHUDCFILY/Tex/placebo1PHUDCFILY.pdf",width=7.5,height=5)
plot(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],
     ylim=c(-15,20),xlab="year",
     xlim=c(2006,2019),ylab="Percent URM students",
     type="l",lwd=2,col="black",
     xaxs="i",yaxs="i")
# Add lines for control states
for (i in 1:ncol(data)) { lines(years,data[gap.start:gap.end,i],col="gray") }
## Add Basque Line
lines(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],lwd=2,col="black")
lines(years,data[gap.start:gap.end,which(colnames(data)=="Yale")],lwd=2,col="red")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Carnegie Mellon")],lwd=2,col="blue")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Columbia")],lwd=2,col="darkgreen")

# Add grid
abline(v=2012,lty="dotted",lwd=2)
abline(h=0,lty="dashed",lwd=2)
legend("bottomright",legend=c("Johns Hopkins","control universities", "Yale"),
       lty=c(1,1),col=c("black","gray", "red"),lwd=c(2,1),cex=.8)










#SAT Verbal
########################################################
# Reconstruct university IDs for the expanded donor pool
########################################################

dataprep.out <-
  dataprep(foo = legacy_gift,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2004:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean"),
             list("gifts_t" , 2004:2012 , "mean")
           ),
           dependent = "SAT_Verbal",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = 11,
           controls.identifier = c(1:10,12:22, 24:32),
           time.optimize.ssr = 2004:2012,
           time.plot = 2004:2020)
synth.out <- synth(data.prep.obj = dataprep.out,
                   optimxmethod = "BFGS")

synth.tables <- synth.tab(dataprep.res = dataprep.out,
                          synth.res = synth.out)

synth.tables$tab.pred#[1:5, ]


synth.tables$tab.w#[8:14, ]




########################################################
# Extract actual and synthetic SAT Verbal scores
########################################################

Ydata_Verbal <- data.frame(
  year = as.numeric(rownames(dataprep.out$Y1plot)),
  
  Actual = as.numeric(dataprep.out$Y1plot),
  
  Synthetic = as.numeric(
    dataprep.out$Y0plot %*% synth.out$solution.w
  )
)

########################################################
# Plot actual vs. synthetic Johns Hopkins
########################################################

p_Verbal <- ggplot(Ydata_Verbal, aes(x = year)) +
  
  geom_line(
    aes(
      y = Actual,
      color = "Johns Hopkins",
      linetype = "Johns Hopkins"
    ),
    linewidth = 1
  ) +
  
  geom_line(
    aes(
      y = Synthetic,
      color = "Synthetic Johns Hopkins",
      linetype = "Synthetic Johns Hopkins"
    ),
    linewidth = 1
  ) +
  
  # Treatment year
  geom_vline(
    xintercept = 2012,
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  # Line colors
  scale_color_manual(
    values = c(
      "Johns Hopkins" = "magenta",
      "Synthetic Johns Hopkins" = "gray50"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  # Line types
  scale_linetype_manual(
    values = c(
      "Johns Hopkins" = "solid",
      "Synthetic Johns Hopkins" = "dashed"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  # X-axis: 2004–2020, four-year intervals
  scale_x_continuous(
    breaks = seq(2004, 2020, by = 4)
  ) +
  
  # Y-axis
  scale_y_continuous(
    breaks = seq(610, 750, by = 20)
  ) +
  
  coord_cartesian(
    xlim = c(2004, 2020),
    ylim = c(610, 750)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "SAT Verbal score (25th percentile)",
    color = NULL,
    linetype = NULL
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "top",
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_Verbal


pdf("JH_Verbal_Gap.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in average SAT Verbal scores",
          Xlab = "fiscal year",
          Ylim = c(-50,50),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()	

#RPT
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012]) 
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,7),rep(0,7)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue) #
diff.observed #

mean(diff.random)

hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="SAT Verbal scores John Hopkins:\n50,000 random permutations", sub="2,416 random draws (p.=.048) had values higher than actual differences")
abline(v=diff.observed,col="red", lwd=5)

###################################################
### Placebo Test
###################################################
dataprep.out <-
  dataprep(foo = legacy,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2006:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean"),
             list("gifts_t", 2010:2012 , "mean")),
           dependent = "SAT_Verbal",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = "Emory", #Emory
           controls.identifier = c(1:2,4:7,9:17),
           time.optimize.ssr = 2006:2012,
           time.plot = 2006:2020)
synth.out <- synth(data.prep.obj = dataprep.out, method = "BFGS")

pdf("PlaceboEmoryVerbal.pdf",width=7.5,height=5)
path.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          tr.intake = NA,
          Ylab = "Average SAT Verbal scores",
          Xlab = "year",
          Ylim = c(610,750),
          Legend = c("Emory (Placebo)","synthetic Emory"),
          Legend.position = "topleft",
          abline(v=2012, lty="dotted",lwd=2))
dev.off()

###################################################
### gap plot Emory
###################################################
pdf("gapplaceboEmoryVerbal.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in Average SAT Verbal scores",
          Xlab = "year",
          Ylim = c(-50,50),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()	



#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

mean(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))
l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,7),rep(0,7)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue)# 0.01348
diff.observed #-30.28637

mean(diff.random)
hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="SAT Verbal scores Emory:\n50,000 random permutations", sub="580 random draws (p.=.01) had values lower than actual differences")
abline(v=diff.observed,col="red", lwd=5)


###################################################
### chunk number 16:  Gaps Test
###################################################

store <- matrix(NA,length(2010:2020),17)
colnames(store) <- sort(unique(legacy$Institution_Name))#[-1]

table(colnames(store), unique(legacy$ID))

# run placebo test
for(iter in 1:17)
{
  dataprep.out <-
    dataprep(foo = legacy,
             predictors = c("tuitioncost" , "totalclass" ,  
                            "SAT_Verbal" , "SAT_Math", "URM_PCT", "gifts_t"),#
             predictors.op = "mean" ,
             time.predictors.prior = 2010:2012,
             special.predictors = list(
               list("sec.Pell_PCT" , 2009:2012 , "mean"),
               list("gifts_t", 2010:2012 , "mean")),
             dependent = "SAT_Verbal",
             unit.variable = "ID",
             unit.names.variable = "Institution_Name",
             time.variable = "Fiscal_Year",
             treatment.identifier = iter,
             controls.identifier = c(1:17)[-iter],
             time.optimize.ssr = 2010:2012,
             time.plot = 2010:2020
    )
  
  # run synth
  synth.out <- synth(
    data.prep.obj = dataprep.out,
    method = "BFGS"
  )
  
  # store gaps
  store[,iter] <- dataprep.out$Y1plot - (dataprep.out$Y0plot %*% synth.out$solution.w)
}

# now do figure
data <- store
rownames(data) <- 2010:2020

# Set bounds in gaps data
gap.start     <- 1
gap.end       <- nrow(data)
years         <- 2010:2020
gap.end.pre  <- which(rownames(data)=="2012")

#  MSPE Pre-Treatment
mse <- apply(data[ gap.start:gap.end.pre,]^2,2,mean)
basque.mse <- as.numeric(mse["Johns Hopkins"])
Cex.set <- .75

# Plot
# pdf("E:/Users/msgc/My Documents/Ph. D/Dropbox/Stats3PHUDCFILY/Tex/placebo1PHUDCFILY.pdf",width=7.5,height=5)
plot(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],
     ylim=c(-400,450),xlab="year",
     xlim=c(2009,2020),ylab="gap in SAT Verbal Scores",
     type="l",lwd=2,col="black",
     xaxs="i",yaxs="i")
# Add lines for control states
for (i in 1:ncol(data)) { lines(years,data[gap.start:gap.end,i],col="gray") }
## Add Basque Line
lines(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],lwd=2,col="black")
lines(years,data[gap.start:gap.end,which(colnames(data)=="Emory")],lwd=2,col="red")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Duke")],lwd=2,col="blue")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Columbia")],lwd=2,col="darkgreen")

# Add grid
abline(v=2012,lty="dotted",lwd=2)
abline(h=0,lty="dashed",lwd=2)
legend("bottomright",legend=c("Johns Hopkins","control universities", "Emory"),
       lty=c(1,1),col=c("black","gray", "red"),lwd=c(2,1),cex=.8)


#SAT Math
dataprep.out <-
  dataprep(foo = legacy_gift,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2004:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean"),
             list("gifts_t" , 2004:2012 , "mean")
           ),
           dependent = "SAT_Math",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = 11,
           controls.identifier = c(1:10,12:22,24:32),
           time.optimize.ssr = 2004:2012,
           time.plot = 2004:2020)
synth.out <- synth(data.prep.obj = dataprep.out,
                   optimxmethod = "BFGS")

synth.tables <- synth.tab(dataprep.res = dataprep.out,
                          synth.res = synth.out)

synth.tables$tab.pred#[1:5, ]
#Treated  Synthetic Sample Mean
#tuitioncost                     37318.571  37360.019   37369.958
#totalclass                       1318.286   1795.499    1639.838
#SAT_Verbal                        628.571    642.864     657.411
#SAT_Math                          658.571    659.998     673.750
#URM_PCT                            13.186     14.032      14.583
#special.sec.Pell_PCT.2009.2012     11.000     11.171      11.922
#special.gifts_t.2010.2012      236649.374 140825.981  151518.441

synth.tables$tab.w#[8:14, ]
#w.weights      unit.names unit.numbers
#1      0.000            Yale            1
#2      0.000      Georgetown            2
#3      0.057           Emory            3
#4      0.000         Chicago            4
#5      0.000    Northwestern            5
#6      0.606      Notre Dame            6
#7      0.199          Tulane            7
#9      0.000           Tufts            9
#10     0.000           WUSTL           10
#11     0.001       Princeton           11
#12     0.136        Columbia           12
#13     0.001         Cornell           13
#14     0.000            Duke           14
#15     0.000 Carnegie Mellon           15
#16     0.000           Brown           16
#17     0.000      Vanderbilt           17


########################################################
# Extract actual and synthetic SAT Math scores
########################################################

Ydata_Math <- data.frame(
  year = as.numeric(rownames(dataprep.out$Y1plot)),
  
  Actual = as.numeric(dataprep.out$Y1plot),
  
  Synthetic = as.numeric(
    dataprep.out$Y0plot %*% synth.out$solution.w
  )
)

########################################################
# Plot actual vs. synthetic Johns Hopkins: SAT Math
########################################################

p_Math <- ggplot(Ydata_Math, aes(x = year)) +
  
  geom_line(
    aes(
      y = Actual,
      color = "Johns Hopkins",
      linetype = "Johns Hopkins"
    ),
    linewidth = 1
  ) +
  
  geom_line(
    aes(
      y = Synthetic,
      color = "Synthetic Johns Hopkins",
      linetype = "Synthetic Johns Hopkins"
    ),
    linewidth = 1
  ) +
  
  # Treatment year
  geom_vline(
    xintercept = 2012,
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  # Line colors
  scale_color_manual(
    values = c(
      "Johns Hopkins" = "magenta",
      "Synthetic Johns Hopkins" = "gray50"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  # Line types
  scale_linetype_manual(
    values = c(
      "Johns Hopkins" = "solid",
      "Synthetic Johns Hopkins" = "dashed"
    ),
    breaks = c(
      "Johns Hopkins",
      "Synthetic Johns Hopkins"
    )
  ) +
  
  # X-axis: 2004–2020
  scale_x_continuous(
    breaks = seq(2004, 2020, by = 4)
  ) +
  
  # Y-axis
  scale_y_continuous(
    breaks = seq(610, 750, by = 20)
  ) +
  
  coord_cartesian(
    xlim = c(2004, 2020),
    ylim = c(610, 750)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "SAT Math score (25th percentile)",
    color = NULL,
    linetype = NULL
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "top",
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.grid.major.y = element_line(
      color = "grey92",
      linewidth = 0.3
    ),
    
    plot.margin = margin(10, 10, 10, 10)
  )

p_Math

pdf("gapJHMath.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in Average SAT Math scores",
          Xlab = "fiscal year",
          Ylim = c(-50,50),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()	

#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,7),rep(0,7)))
l
summary(lm((l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue)
diff.observed 

mean(diff.random)

hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="SAT Math scores John Hopkins:\n50,000 random permutations", sub="6,343 random draws (p. = .13) had values higher than actual differences")
abline(v=diff.observed,col="red", lwd=5)

###################################################
### Placebo Test
###################################################
dataprep.out <-
  dataprep(foo = legacy,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2006:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean"),
             list("gifts_t", 2010:2012 , "mean")),
           dependent = "SAT_Math",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = "Notre Dame", #Notre Dame
           controls.identifier = c(1:5,7,9:17),
           time.optimize.ssr = 2006:2012,
           time.plot = 2006:2020)
synth.out <- synth(data.prep.obj = dataprep.out, method = "BFGS")

#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

mean(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))
l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,7),rep(0,7)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue) 
diff.observed 


pdf("PlaceboNDMath.pdf",width=7.5,height=5)
path.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          tr.intake = NA,
          Ylab = "Average SAT Math scores",
          Xlab = "year",
          Ylim = c(610,750),
          Legend = c("Notre Dame (Placebo)","synthetic Notre Dame"),
          Legend.position = "topleft",
          abline(v=2012, lty="dotted",lwd=2))
dev.off()

###################################################
### gap plot Notre Dame
###################################################
pdf("gapNDMath.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in average SAT Math scores",
          Xlab = "year",
          Ylim = c(-50,50),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()	
mean(diff.random)
hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="Average Math Scores Notre Dame:\n50,000 random permutations", sub="33,451 random draws (p.=.70) had values lower than actual differences")
abline(v=diff.observed,col="red", lwd=5)


###################################################
### chunk number 16:  Gaps Test
###################################################

store <- matrix(NA,length(2010:2020),17)
colnames(store) <- sort(unique(legacy$Institution_Name))#[-1]

table(colnames(store), unique(legacy$ID))

# run placebo test
for(iter in 1:17)
{
  dataprep.out <-
    dataprep(foo = legacy,
             predictors = c("tuitioncost" , "totalclass" ,  
                            "SAT_Verbal" , "SAT_Math", "URM_PCT", "gifts_t"),#
             predictors.op = "mean" ,
             time.predictors.prior = 2010:2012,
             special.predictors = list(
               list("sec.Pell_PCT" , 2009:2012 , "mean"),
               list("gifts_t", 2010:2012 , "mean")),
             dependent = "SAT_Math",
             unit.variable = "ID",
             unit.names.variable = "Institution_Name",
             time.variable = "Fiscal_Year",
             treatment.identifier = iter,
             controls.identifier = c(1:17)[-iter],
             time.optimize.ssr = 2010:2012,
             time.plot = 2010:2020
    )
  
  # run synth
  synth.out <- synth(
    data.prep.obj = dataprep.out,
    method = "BFGS"
  )
  
  # store gaps
  store[,iter] <- dataprep.out$Y1plot - (dataprep.out$Y0plot %*% synth.out$solution.w)
}

# now do figure
data <- store
rownames(data) <- 2010:2020

# Set bounds in gaps data
gap.start     <- 1
gap.end       <- nrow(data)
years         <- 2010:2020
gap.end.pre  <- which(rownames(data)=="2012")

#  MSPE Pre-Treatment
mse <- apply(data[ gap.start:gap.end.pre,]^2,2,mean)
basque.mse <- as.numeric(mse["Johns Hopkins"])
Cex.set <- .75

# Plot
# pdf("E:/Users/msgc/My Documents/Ph. D/Dropbox/Stats3PHUDCFILY/Tex/placebo1PHUDCFILY.pdf",width=7.5,height=5)
plot(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],
     ylim=c(-400,450),xlab="year",
     xlim=c(2009,2020),ylab="gap in Gift donations in millions (2020 USD)",
     type="l",lwd=2,col="black",
     xaxs="i",yaxs="i")
# Add lines for control states
for (i in 1:ncol(data)) { lines(years,data[gap.start:gap.end,i],col="gray") }
## Add Basque Line
lines(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],lwd=2,col="black")
lines(years,data[gap.start:gap.end,which(colnames(data)=="Emory")],lwd=2,col="red")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Duke")],lwd=2,col="blue")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Columbia")],lwd=2,col="darkgreen")

# Add grid
abline(v=2012,lty="dotted",lwd=2)
abline(h=0,lty="dashed",lwd=2)
legend("bottomright",legend=c("Johns Hopkins","control universities", "Emory"),
       lty=c(1,1),col=c("black","gray", "red"),lwd=c(2,1),cex=.8)


#Pell PCT PHUDCFILY
dataprep.out <-
  dataprep(foo = legacy_gift,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2004:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean"),
             list("gifts_t" , 2010:2012 , "mean")
           ),
           dependent = "sec.Pell_PCT",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = "Johns Hopkins",
           controls.identifier = c(1:4,6:18),
           time.optimize.ssr = 2004:2012,
           time.plot = 2009:2023)
synth.out <- synth(data.prep.obj = dataprep.out,
                   optimxmethod = "BFGS")

synth.tables <- synth.tab(dataprep.res = dataprep.out,
                          synth.res = synth.out)

synth.tables$tab.pred#[1:5, ]
#Treated  Synthetic Sample Mean
#tuitioncost                     39952.500  39940.426   39722.333
#totalclass                       1358.000   1359.668    1669.828
#SAT_Verbal                        630.000    677.767     660.312
#SAT_Math                          665.000    682.167     677.500
#URM_PCT                            13.585     13.610      14.768
#special.sec.Pell_PCT.2009.2012     11.000     11.002      11.922
#special.gifts_t.2010.2012      236649.374 167256.225  151518.441


synth.tables$tab.w#[8:14, ]
#w.weights      unit.names unit.numbers
#1      0.300            Yale            1
#2      0.005      Georgetown            2
#3      0.003           Emory            3
#4      0.000         Chicago            4
#5      0.003    Northwestern            5
#6      0.003      Notre Dame            6
#7      0.078          Tulane            7
#9      0.501           Tufts            9
#10     0.041           WUSTL           10
#11     0.000       Princeton           11
#12     0.048        Columbia           12
#13     0.000         Cornell           13
#14     0.004            Duke           14
#15     0.006 Carnegie Mellon           15
#16     0.004           Brown           16
#17     0.003      Vanderbilt           17


########################################################
# Extract actual and synthetic Pell series
########################################################

Ydata_Pell <- data.frame(
  year = as.numeric(rownames(dataprep.out$Y1plot)),
  Actual = as.numeric(dataprep.out$Y1plot),
  Synthetic = as.numeric(dataprep.out$Y0plot %*% synth.out$solution.w)
)

########################################################
# Create ggplot
########################################################

p_Pell <- ggplot(Ydata_Pell, aes(x = year)) +
  
  geom_line(
    aes(y = Actual,
        color = "Johns Hopkins",
        linetype = "Johns Hopkins"),
    linewidth = 1
  ) +
  
  geom_line(
    aes(y = Synthetic,
        color = "Synthetic Johns Hopkins",
        linetype = "Synthetic Johns Hopkins"),
    linewidth = 1
  ) +
  
  geom_vline(
    xintercept = 2012,
    linetype = "dotted",
    linewidth = 1.2,
    color = "blue"
  ) +
  
  scale_color_manual(
    values = c(
      "Johns Hopkins" = "magenta",
      "Synthetic Johns Hopkins" = "gray50"
    )
  ) +
  
  scale_linetype_manual(
    values = c(
      "Johns Hopkins" = "solid",
      "Synthetic Johns Hopkins" = "dashed"
    )
  ) +
  
  scale_x_continuous(
    breaks = seq(min(Ydata_Pell$year), max(Ydata_Pell$year), by = 4)
  ) +
  
  coord_cartesian(
    ylim = c(-10, 20)
  ) +
  
  labs(
    x = "Fiscal Year",
    y = "Percent Pell students",
    color = NULL,
    linetype = NULL
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = c(0.82, 0.18),   # bottom-right inside plot
    legend.background = element_rect(fill = "white", color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    panel.grid.major.y = element_line(color = "grey92", linewidth = 0.3),
    plot.margin = margin(10, 10, 10, 10)
  )

p_Pell
dev.off()	
pdf("JH_GapPell.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap Percent Pell students",
          Xlab = "fiscal year",
          Ylim = c(-5,5),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()	

#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,7),rep(0,7)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue) 
diff.observed 

mean(diff.random)

hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="Percent Pell students John Hopkins:\n50,000 random permutations", sub="1,479 random draws (p.=.03) had values higher than actual differences")
abline(v=diff.observed,col="red", lwd=5)

###################################################
### Placebo Test
###################################################
dataprep.out <-
  dataprep(foo = legacy,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2009:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean"),
             list("gifts_t", 2010:2012 , "mean")),
           dependent = "sec.Pell_PCT",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = "Tufts", #Tufts
           controls.identifier = c(1:7,10:17),
           time.optimize.ssr = 2009:2012,
           time.plot = 2009:2019)
synth.out <- synth(data.prep.obj = dataprep.out, method = "BFGS")

pdf("placeboTuftsPell.pdf",width=7.5,height=5)
path.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          tr.intake = NA,
          Ylab = "Pct Pell Students",
          Xlab = "year",
          Ylim = c(-10,20),
          Legend = c("Tufts (Placebo)","synthetic Tufts"),
          Legend.position = "topleft",
          abline(v=2012, lty="dotted",lwd=2))
dev.off()

###################################################
### gap plot Tufts
###################################################
pdf("gapplaceboTuftsPell.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in Pct Pell Students",
          Xlab = "year",
          Ylim = c(-10,5),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()	

#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

mean(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))
l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,7),rep(0,7)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue) 
diff.observed

mean(diff.random)
hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="Percent Pell students Tufts:\n50,000 random permutations", sub="46 random draws (p.=.001) had values lower than actual differences")
abline(v=diff.observed,col="red", lwd=5)


###################################################
### chunk number 16:  Gaps Test
###################################################

store <- matrix(NA,length(2010:2019),16)
colnames(store) <- sort(unique(legacy$Institution_Name))#[-1]

table(colnames(store), unique(legacy$ID))

# run placebo test
for(iter in 1:17)
{
  dataprep.out <-
    dataprep(foo = legacy,
             predictors = c("tuitioncost" , "totalclass" ,  
                            "SAT_Verbal" , "SAT_Math", "URM_PCT", "gifts_t"),#
             predictors.op = "mean" ,
             time.predictors.prior = 2010:2012,
             special.predictors = list(
               list("sec.Pell_PCT" , 2009:2012 , "mean"),
               list("gifts_t", 2010:2012 , "mean")),
             dependent = "sec.Pell_PCT",
             unit.variable = "ID",
             unit.names.variable = "Institution_Name",
             time.variable = "Fiscal_Year",
             treatment.identifier = iter,
             controls.identifier = c(1:17)[-iter],
             time.optimize.ssr = 2010:2012,
             time.plot = 2010:2019
    )
  
  # run synth
  synth.out <- synth(
    data.prep.obj = dataprep.out,
    method = "BFGS"
  )
  
  # store gaps
  store[,iter] <- dataprep.out$Y1plot - (dataprep.out$Y0plot %*% synth.out$solution.w)
}

# now do figure
data <- store
rownames(data) <- 2010:2019

# Set bounds in gaps data
gap.start     <- 1
gap.end       <- nrow(data)
years         <- 2010:2020
gap.end.pre  <- which(rownames(data)=="2012")

#  MSPE Pre-Treatment
mse <- apply(data[ gap.start:gap.end.pre,]^2,2,mean)
basque.mse <- as.numeric(mse["Johns Hopkins"])
Cex.set <- .75

# Plot
# pdf("E:/Users/msgc/My Documents/Ph. D/Dropbox/Stats3PHUDCFILY/Tex/placebo1PHUDCFILY.pdf",width=7.5,height=5)
plot(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],
     ylim=c(-400,450),xlab="year",
     xlim=c(2009,2020),ylab="gap in Gift donations in millions (2020 USD)",
     type="l",lwd=2,col="black",
     xaxs="i",yaxs="i")
# Add lines for control states
for (i in 1:ncol(data)) { lines(years,data[gap.start:gap.end,i],col="gray") }
## Add Basque Line
lines(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],lwd=2,col="black")
lines(years,data[gap.start:gap.end,which(colnames(data)=="Emory")],lwd=2,col="red")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Duke")],lwd=2,col="blue")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Columbia")],lwd=2,col="darkgreen")

# Add grid
abline(v=2012,lty="dotted",lwd=2)
abline(h=0,lty="dashed",lwd=2)
legend("bottomright",legend=c("Johns Hopkins","control universities", "Emory"),
       lty=c(1,1),col=c("black","gray", "red"),lwd=c(2,1),cex=.8)

#Pell PHUDCFILY
dataprep.out <-
  dataprep(foo = legacy,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT", "gifts_t"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2010:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean")
           ),
           dependent = "gifts_t",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = "Johns Hopkins",
           controls.identifier = c(1:7,9:17),
           time.optimize.ssr = 2010:2012,
           time.plot = 2010:2019
  )
synth.out <- synth(data.prep.obj = dataprep.out,
                   optimxmethod = "BFGS")

synth.tables <- synth.tab(dataprep.res = dataprep.out,
                          synth.res = synth.out)

synth.tables$tab.pred#[1:5, ]

#Treated  Synthetic Sample Mean
#tuitioncost                     40703.333  41821.895   40427.271
#totalclass                       1371.667   1471.452    1679.812
#SAT_Verbal                        630.000    655.584     662.083
#SAT_Math                          666.667    666.892     679.792
#URM_PCT                            13.230     16.454      14.935
#gifts_t                        236649.374 234261.140  151518.441
#special.sec.Pell_PCT.2009.2012     11.000     11.765      11.922

synth.tables$tab.w#[8:14, ]
#w.weights      unit.names unit.numbers
#1      0.045            Yale            1
#2      0.000      Georgetown            2
#3      0.000           Emory            3
#4      0.000         Chicago            4
#5      0.000    Northwestern            5
#6      0.000      Notre Dame            6
#7      0.359          Tulane            7
#9      0.001           Tufts            9
#10     0.069           WUSTL           10
#11     0.073       Princeton           11
#12     0.363        Columbia           12
#13     0.000         Cornell           13
#14     0.000            Duke           14
#15     0.088 Carnegie Mellon           15
#16     0.001           Brown           16
#17     0.000      Vanderbilt           17

pdf("JH_gifts.pdf",width=7.5,height=5)
path.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gift amounts per student size (2020 USD)",
          Xlab = "fiscal year",
          Ylim = c(100000,2000000),#c(0.1,.25),
          Legend = c("Johns Hopkins","Synthetic Johns Hopkins"),
          Legend.position = "topleft",
          abline(v=2012,lty="dotted",lwd=2))
dev.off()	
pdf("gapJH_gifts.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in Gift amounts per student size (2020 USD)",
          Xlab = "fiscal year",
          Ylim = c(-25000,1500000),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()	

#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

mean(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))
l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,6),rep(0,6)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue)
diff.observed

mean(diff.random)

hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="Gift per student size (2020 USD) John Hopkins:\n50,000 random permutations", sub="561 random draws (p.=.009) had values higher than actual differences")
abline(v=diff.observed,col="red", lwd=5)

###################################################
### Placebo Test
###################################################

dataprep.out <-
  dataprep(foo = legacy,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT", "gifts_t"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2010:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean")
           ),
           dependent = "gifts_t",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = "Columbia", #Columbia
           controls.identifier = c(1:7,9:11, 13:17),
           time.optimize.ssr = 2010:2012,
           time.plot = 2010:2019)
synth.out <- synth(data.prep.obj = dataprep.out,
                   method = "BFGS")

pdf("giftlaceboColumbia.pdf",width=7.5,height=5)
path.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          tr.intake = NA,
          Ylab = "Gift amounts per student size (2020 USD)",
          Xlab = "year",
          Ylim = c(-25000,1500000),
          Legend = c("Columbia (Placebo)","synthetic Columbia"),
          Legend.position = "topright",
          abline(v=2012, lty="dotted",lwd=2) 
)
dev.off()

###################################################
### gap plot Columbia
###################################################
pdf("gapplaceboColumbia.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in Gift amounts per student size (2020 USD)",
          Xlab = "year",
          Ylim = c(-100000,350000),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()
#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

mean(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))
l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,6),rep(0,6)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue)#0.00186
diff.observed#-0.02748944

mean(diff.random)
hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="Gift per student size (2020 USD) Columbia:\n50,000 random permutations", sub="19,679 random draws (p.=.39) had values higher than actual differences")
abline(v=diff.observed,col="red", lwd=5)

## Placebo Test
###################################################

dataprep.out <-
  dataprep(foo = legacy,
           predictors = c("tuitioncost" , "totalclass" ,  #predictors with not
                          "SAT_Verbal" , "SAT_Math", "URM_PCT", "gifts_t"),#
           predictors.op = "mean" ,
           time.predictors.prior = 2010:2012,
           special.predictors = list(
             list("sec.Pell_PCT" , 2009:2012 , "mean")
           ),
           dependent = "gifts_t",
           unit.variable = "ID",
           unit.names.variable = "Institution_Name",
           time.variable = "Fiscal_Year",
           treatment.identifier = "Tulane", #
           controls.identifier = c(1:6,9:17),
           time.optimize.ssr = 2010:2012,
           time.plot = 2010:2019)
synth.out <- synth(data.prep.obj = dataprep.out,
                   method = "BFGS")

pdf("giftplaceboTulane.pdf",width=7.5,height=5)
path.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          tr.intake = NA,
          Ylab = "Gift amounts per student size (2020 USD)",
          Xlab = "year",
          Ylim = c(-25000,1500000),
          Legend = c("Tulane (Placebo)","synthetic Tulane"),
          Legend.position = "topright",
          abline(v=2012, lty="dotted",lwd=2) 
)
dev.off()

###################################################
### gap plot Tulane
###################################################
pdf("gapplaceboTulane.pdf",width=7.5,height=5)
gaps.plot(synth.res = synth.out,
          dataprep.res = dataprep.out,
          Ylab = "Gap in Gift amounts per student size (2020 USD)",
          Xlab = "year",
          Ylim = c(-100000,350000),
          Main = NA,
          abline(v=2013,lty="dotted",lwd=2))
dev.off()
#Placebo
Ydata <- cbind(dataprep.out$Y1plot, (dataprep.out$Y0plot %*% synth.out$solution.w))
Ydata <- as.data.frame(Ydata)
Ydata
class(Ydata)
Ydata$year <- rownames(Ydata)
Ydata
colnames(Ydata)[1:2] <- c("Actual", "Synthetic")
head(Ydata)

###PHUDCFILY percentages
mean(Ydata$Actual[Ydata$year>2012])
mean(Ydata$Synthetic[Ydata$year>2012])
(mean(Ydata$Actual[Ydata$year>2012])- mean(Ydata$Synthetic[Ydata$year>2012]))/(sum(mean(Ydata$Synthetic[Ydata$year>2012]),mean(Ydata$Actual[Ydata$year>2012]))/2)

mean(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))
l<-data.frame(y=c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), tr=c(rep(1,6),rep(0,6)))
l
summary(lm(log(l$y)~l$tr))

# Time one
diff.observed = mean(Ydata$Actual[Ydata$year>2012]) - mean(Ydata$Synthetic[Ydata$year>2012], na.rm = TRUE)
diff.observed
number_of_permutations = 50000
diff.random = NULL
set.seed(47)
for (i in 1 : number_of_permutations) {
  # Sample from the combined dataset without replacement
  shuffled = sample (c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]), length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012])))
  a.random = shuffled[1 : length(Ydata$Actual[Ydata$year>2012])]
  b.random = shuffled[(length(Ydata$Actual[Ydata$year>2012]) + 1) : length(c(Ydata$Actual[Ydata$year>2012], Ydata$Synthetic[Ydata$year>2012]))]
  diff.random[i] = mean(b.random) - mean(a.random)
}

NumberTimesDiffhappenbychange <- length(diff.random[abs(diff.random)>=abs(diff.observed)]) 

NumberTimesDiffhappenbychange

pvalue = length(diff.random[abs(diff.random)>=abs(diff.observed)]) / number_of_permutations
print (pvalue)#0.00186
diff.observed#-0.02748944

mean(diff.random)
hist(diff.random, xlab="Sampling distribution, red line is observed difference", main="Gift per student size (2020 USD) Columbia:\n50,000 random permutations", sub="19,679 random draws (p.=.39) had values higher than actual differences")
abline(v=diff.observed,col="red", lwd=5)


###################################################
### chunk number 16:  Gaps Test
###################################################

store <- matrix(NA,length(2010:2019),17)
colnames(store) <- sort(unique(legacy$Institution_Name))#[-1]

table(colnames(store), unique(legacy$ID))

# run placebo test
for(iter in 1:16)
{
  dataprep.out <-
    dataprep(foo = legacy,
             predictors = c("tuitioncost" , "totalclass" ,  
                            "SAT_Verbal" , "SAT_Math", "URM_PCT", "gifts_t"),#
             predictors.op = "mean" ,
             time.predictors.prior = 2010:2012,
             special.predictors = list(
               list("sec.Pell_PCT" , 2009:2012 , "mean")
             ),
             dependent = "gifts_t",
             unit.variable = "ID",
             unit.names.variable = "Institution_Name",
             time.variable = "Fiscal_Year",
             treatment.identifier = iter,
             controls.identifier = c(1:17)[-iter],
             time.optimize.ssr = 2010:2012,
             time.plot = 2010:2019
    )
  
  # run synth
  synth.out <- synth(
    data.prep.obj = dataprep.out,
    method = "BFGS"
  )
  
  # store gaps
  store[,iter] <- dataprep.out$Y1plot - (dataprep.out$Y0plot %*% synth.out$solution.w)
}

# now do figure
data <- store
rownames(data) <- 2010:2019

# Set bounds in gaps data
gap.start     <- 1
gap.end       <- nrow(data)
years         <- 2010:2019
gap.end.pre  <- which(rownames(data)=="2012")

#  MSPE Pre-Treatment
mse <- apply(data[ gap.start:gap.end.pre,]^2,2,mean)
basque.mse <- as.numeric(mse["Johns Hopkins"])
Cex.set <- .75

# Plot
# pdf("E:/Users/msgc/My Documents/Ph. D/Dropbox/Stats3PHUDCFILY/Tex/placebo1PHUDCFILY.pdf",width=7.5,height=5)
plot(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],
     ylim=c(-400,450),xlab="year",
     xlim=c(2009,2019),ylab="gap in Gift donations in millions (2020 USD)",
     type="l",lwd=2,col="black",
     xaxs="i",yaxs="i")
# Add lines for control states
for (i in 1:ncol(data)) { lines(years,data[gap.start:gap.end,i],col="gray") }
## Add Basque Line
lines(years,data[gap.start:gap.end,which(colnames(data)=="Johns Hopkins")],lwd=2,col="black")
lines(years,data[gap.start:gap.end,which(colnames(data)=="Tulane")],lwd=2,col="red")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Duke")],lwd=2,col="blue")
# lines(years,data[gap.start:gap.end,which(colnames(data)=="Columbia")],lwd=2,col="darkgreen")

# Add grid
abline(v=2012,lty="dotted",lwd=2)
abline(h=0,lty="dashed",lwd=2)
legend("bottomright",legend=c("Johns Hopkins","control universities", "Tulane"),
       lty=c(1,1),col=c("black","gray", "red"),lwd=c(2,1),cex=.8)
# arrows(2009,-1.5,2010.5,-.75,col="black",length=.1)
# text(2010.5,-.75,"Terrorism Onset",cex=Cex.set)
# dev.off()





#  MSPE Post-Treatment
msepost        <-             apply(data[gap.start:gap.end.pre,]^2,2,mean)
basque.msepost <- as.numeric(msepost[16])
# Exclude states with 5 times higher MSPE than basque
basque.msepost/basque.mse
ratios <- as.data.frame(cbind(msepost,mse))
ratios$ratio <- ratios$msepost/ratios$mse
ratios
class(mse)





