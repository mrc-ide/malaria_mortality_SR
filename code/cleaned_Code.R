



library(openxlsx)
library(dplyr)
library(stringr)
# use dplyr
library(data.table)
library(ggplot2)

# I've saved the extraction file to my network drive 
# you might save it to your local desktop (ie c:/users/username/etc)


#read in the file
# set working directory to be where your repository
setwd('C:/Users/lhaile/malaria_mortality_SR') # probably where you will store your repos

#setwd('J:/malaria_mortality_SR/')  #where lydia's repository is 

extraction<- openxlsx::read.xlsx('raw_input_data/Data extraction LO.xlsx')

# look at a few more
extraction$Age_start # what we want to look at today
extraction$Notes
extraction$Outcome



# interested in plotting:
#reduction in malaria outcome
#reduction in all cause mortality

# difficult bc:
# diff studies report it by different age bands/ years/
# sometimes you need to aggregate to get the right metric


# do some basic data cleaning

extraction <- extraction |>
  dplyr::mutate(Ratio_value = ifelse(Ratio_value== 'N/A', NA, Ratio_value)) |>
  dplyr::mutate(Ratio_value = as.numeric(Ratio_value))

extraction$Ratio_value
# run the same plot

ggplot(extraction, mapping= aes(x= Author, y= Ratio_value, color= Intervention)) +
  geom_point() +
 # facet_wrap(~Ratio_measure) +
  theme(axis.text.x =  element_text(angle = 90) )+
  labs(title= 'Range of extracted ratio values', x= 'First author name', y= 'Ratio value')

# Figure out full age range in each study by arm/outcome. Ok all have some <5s. Except Louis et al has no malaria outcomes in <5s - Review
df_age_range <- extraction %>%
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, Outcome) %>%
  summarise(Age_start = min(Age_start, na.rm=T),
            Age_end = max(Age_end, na.rm=T))

# Filter to include intervention period only
df_intv <- extraction |>
  filter(!(Author %in% c('Louis', 'Lindblade', 'Chinbuah'))) |>
  filter(!(Author == 'Binka' & Year_of_publish == 2002)) |>
  filter(!(Author == 'Diallo' & Post_intervention_start > 1)) |>
  filter(!(Author == 'Eisele' & !(Age_start == 1 & Age_end == 59 & 
                                    Intervention_start == 1997 & Intervention_end == 1999))) |>
  filter(!(Author == 'Habluetzel' & !(Post_intervention_start == 0 & Post_intervention_end == 2))) |>
  filter(!(Author == 'Kobbe' & Post_intervention_start >0)) |>
  filter(!(Author == 'Mockenhaupt' & !(Age_start == 3 & Age_end == 18))) |>
  filter(Post_intervention_start!= -4) 



########################################
#### ONLY RUN THIS PART IF WE WANT TO AGGREGATE BY AGE.
# IF WE DON'T, MAKE SURE TO EXCLUDE AGGREGATE AGE ROWS IN FUTURE.
# Check for overlapping age ranges
has_overlap <- function(starts, ends) {
  n <- length(starts)
  if (n < 2) return(FALSE)
  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      if (starts[i] <= ends[j] && starts[j] <= ends[i]) return(TRUE)
    }
  }
  FALSE
}

test<- df_intv |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, Outcome) |>
  mutate(age_overlap = has_overlap(Age_start, Age_end)) |>
  ungroup()


# Returns TRUE for each row whose age range is contained within another row's range
is_contained <- function(starts, ends) {
  n <- length(starts)
  sapply(seq_len(n), function(i) {
    any(sapply(seq_len(n)[-i], function(j) {
      starts[j] <= starts[i] & ends[j] >= ends[i] &
        !(starts[j] == starts[i] & ends[j] == ends[i])
    }))
  })
}

## get rid of duplicate age groups where one is contained in the other.
# prioritise wider age groups.
df_intv2 <- df_intv |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, Outcome) |>
  filter(!is_contained(Age_start, Age_end)) |>
  ungroup()

# Returns TRUE for each row whose age range fully contains another row's range
is_wider <- function(starts, ends) {
  n <- length(starts)
  sapply(seq_len(n), function(i) {
    any(sapply(seq_len(n)[-i], function(j) {
      starts[j] >= starts[i] & ends[j] <= ends[i] &
        !(starts[j] == starts[i] & ends[j] == ends[i])
    }))
  })
}

##################################
# SHARED PIPELINE HELPER FUNCTIONS
##################################

# Recode control arm labels consistently
recode_control_intv <- function(df) {
  df |>
    mutate(
      control_intv = if_else(control_intv == "Placebo", "Control", control_intv),
      control_intv = if_else(control_intv == "Intervention from 6 months", "Control", control_intv),
      control_intv = if_else(Author == "Dicko" & control_intv == "Vaccine", "Control", control_intv)
    )
}

# Add Poisson rates and exact CIs
add_rates <- function(df) {
  df |>
    mutate(
      Rate       = Numerator / Denominator,
      Rate_lower = qchisq(0.025, 2 * Numerator) / (2 * Denominator),
      Rate_upper = qchisq(0.975, 2 * (Numerator + 1)) / (2 * Denominator)
    )
}

# Join control rates and calculate rate ratios with Poisson log CIs.
# Use extra_keys to add additional join variables (e.g. Age_start, Age_end
# for age-stratified analysis where each study has multiple control rows).
add_rrs <- function(df, extra_keys = character(0)) {
  join_keys <- c("Study", "Author", "Year_of_publish", "Country_of_study",
                 "Intervention", "Outcome", extra_keys)

  ctrl <- df |>
    filter(control_intv == "Control") |>
    select(all_of(join_keys), Control_Numerator = Numerator, Control_Rate = Rate)

  df |>
    left_join(ctrl, by = join_keys) |>
    mutate(
      RR       = Rate / Control_Rate,
      RR_lower = exp(log(RR) - 1.96 * sqrt(1/Numerator + 1/Control_Numerator)),
      RR_upper = exp(log(RR) + 1.96 * sqrt(1/Numerator + 1/Control_Numerator))
    )
}

# Assign priority to all-cause mortality outcomes
assign_allcause_priority <- function(df) {
  df |>
    filter(str_detect(Outcome, regex("all-cause mortality", ignore_case = TRUE))) |>
    mutate(
      priority = case_when(
        str_detect(Outcome, "inc\\.") ~ 1,
        Outcome == "All-cause mortality" ~ 1,
        TRUE ~ 2
      )
    )
}

# Assign priority to malaria outcomes
assign_malaria_priority <- function(df) {
  df |>
    mutate(
      Outcome = case_when(
        str_detect(Author, "Ndeketa") & str_detect(Outcome, regex("^any malaria$", ignore_case = TRUE)) ~
          "uncomplicated + severe malaria",
        TRUE ~ Outcome
      )
    ) |>
    filter(str_detect(Outcome, regex("malaria", ignore_case = TRUE))) |>
    mutate(
      priority = case_when(
        str_detect(Outcome, regex("non-malaria specific mortality|malaria and anaemia mortality|First or single event (Malaria)", ignore_case = TRUE)) ~ 99,
        str_detect(Outcome, regex(">5000 parasite", ignore_case = TRUE)) ~ 4,
        str_detect(Outcome, regex("clinical malaria|malaria episodes|uncomplicated \\+ severe malaria|single event (Malaria)", ignore_case = TRUE)) ~ 1,
        str_detect(Outcome, regex(">1 parasite", ignore_case = TRUE)) ~ 2,
        str_detect(Outcome, regex(">2000 parasite", ignore_case = TRUE)) ~ 3,
        str_detect(Outcome, regex("severe", ignore_case = TRUE)) ~ 6,
        str_detect(Outcome, regex("hospital|admission", ignore_case = TRUE)) ~ 5,
        str_detect(Outcome, regex("mortality", ignore_case = TRUE)) ~ 7,
        str_detect(Outcome, regex("parasitaemia", ignore_case = TRUE)) ~ 8,
        TRUE ~ 99
      )
    )
}

# Assign intervention colours for plotting
add_colours <- function(df) {
  df |>
    mutate(
      colour = ifelse(
        grepl("vaccine", Intervention, ignore.case = TRUE) & Cluster == "Vaccine + chemoprevention", "brown",
        ifelse(grepl("vaccine", Intervention, ignore.case = TRUE), "green",
               ifelse(Intervention %in% c("Seasonal malaria chemoprevention", "IPTi + ITN"), "yellow",
                      ifelse(grepl("IPTi", Intervention), "red",
                             ifelse(grepl("bednet|insecticide-treated net", Intervention, ignore.case = TRUE), "blue",
                                    "grey")))))
    )
}

# Aggregate across age groups (collapse to widest age range per group)
df_agg <- df_intv2 |>
  mutate(control_intv = Cluster) |>
  recode_control_intv() |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, control_intv, Outcome) |>
  summarise(
    Numerator   = sum(Numerator, na.rm = TRUE),
    Denominator = sum(Denominator, na.rm = TRUE),
    Age_start   = min(Age_start, na.rm = TRUE),
    Age_end     = max(Age_end, na.rm = TRUE),
    .groups = "drop"
  ) |>
  add_rates()


df_rr <- df_agg |> add_rrs()

write.csv(df_rr, 'test_rr_dataset_for_checking.csv')

############################
## Choose one outcome per study by priority

df_allcause <- df_rr |> assign_allcause_priority()
df_malaria  <- df_rr |> assign_malaria_priority()

df_allcause1 <- df_allcause |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, control_intv) |>
  filter(priority == min(priority)) |>
  mutate(n = n()) |>
  ungroup()

df_malaria1 <- df_malaria |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, control_intv) |>
  filter(priority == min(priority)) |>
  mutate(n = n()) |>
  ungroup()

 
#### merge back the all cause and malaria datasets
df_merge <- df_malaria1 |>
  rename(Outcome_mal = Outcome,
         Numerator_mal = Numerator,
         Denominator_mal = Denominator,
         Rate_mal = Rate,
         Rate_lower_mal = Rate_lower,
         Rate_upper_mal = Rate_upper,
         RR_mal = RR,
         RR_lower_mal = RR_lower,
         RR_upper_mal = RR_upper
         ) |>
  left_join(df_allcause1, by = c("Study", "Author", "Year_of_publish", "Country_of_study",
                                 "Intervention", "Cluster", "control_intv", "Age_start", "Age_end"))

dim(df_merge)

df_merge <- df_merge |> add_colours()

saveRDS(df_merge, 'df_merge.rds')
df_merge<- readRDS('J:/df_merge.rds')
################################
# EXCITING plot.
#################################

p <- df_merge |>
  filter(control_intv != "Control") |>
  ggplot(aes(x = RR_mal, y = RR, colour = colour)) +
  geom_point() +
  geom_errorbar(aes(ymin = RR_lower, ymax = RR_upper), width = 0.02) +
  geom_errorbarh(aes(xmin = RR_lower_mal, xmax = RR_upper_mal), height = 0.02) +
  scale_color_identity(
    guide = "legend",
    breaks = c("brown", "green", "yellow", "red", "blue", "grey"),
    labels = c("Vaccine + chemoprevention", "Vaccine", "SMC / IPTi + ITN", "IPTi", "Bednets", "Other")
  ) +
  theme_bw()
p
ggsave("malaria_vs_allcause_RR_plot.tiff", plot = p, dpi = 300, width = 8, height = 6, units = "in", compression = "lzw")


df_merge |>
  filter(control_intv != "Control") |>
  ggplot(aes(x = RR_mal, y = RR)) +
  geom_point() +
  geom_errorbar(aes(ymin = RR_lower, ymax = RR_upper), width = 0.02) +
  geom_errorbarh(aes(xmin = RR_lower_mal, xmax = RR_upper_mal), height = 0.02) +
  theme_bw() +
  ylim(c(0,1.5))


##################################
#  AGE GRAPHS  (age-disaggregated pipeline)
##################################

# Keep narrowest (non-containing) age groups per group -> the most
# disaggregated age bands available for each study/arm/outcome.
df_intv_age <- df_intv |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, Outcome) |>
  filter(!is_wider(Age_start, Age_end)) |>
  ungroup()

df_agg_age <- df_intv_age |>
  mutate(control_intv = Cluster) |>
  recode_control_intv() |>
  add_rates()

# Calculate rate ratios, joining control arms within each age band
# (Age_start/Age_end added as extra join keys so studies with multiple
# age-stratified control rows match correctly).
df_rr_age <- df_agg_age |> add_rrs(extra_keys = c("Age_start", "Age_end"))

# Filter to priority outcomes (grouped per age band)
df_allcause1_age <- df_rr_age |>
  assign_allcause_priority() |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, control_intv, Age_start, Age_end) |>
  filter(priority == min(priority)) |>
  mutate(n = n()) |>
  ungroup()

df_malaria1_age <- df_rr_age |>
  assign_malaria_priority() |>
  group_by(Study, Author, Year_of_publish, Country_of_study,
           Intervention, Cluster, control_intv, Age_start, Age_end) |>
  filter(priority == min(priority)) |>
  mutate(n = n()) |>
  ungroup()

# Keys defining a unique study/arm/age-band row -- used both for the
# semi_joins below (keep only age bands with BOTH a malaria and an
# all-cause outcome) and for the final merge.
age_keys <- c("Study", "Author", "Year_of_publish", "Country_of_study",
              "Intervention", "Cluster", "control_intv", "Age_start", "Age_end")

# Merge malaria and all-cause age-stratified datasets
df_merge_age <- df_malaria1_age |>
  rename(Outcome_mal    = Outcome,
         Numerator_mal  = Numerator,
         Denominator_mal = Denominator,
         Rate_mal       = Rate,
         Rate_lower_mal = Rate_lower,
         Rate_upper_mal = Rate_upper,
         RR_mal         = RR,
         RR_lower_mal   = RR_lower,
         RR_upper_mal   = RR_upper) |>
  left_join(df_allcause1_age, by = age_keys) |>
  add_colours()

##################################
# EXPORT CLEANED AGE-DISAGGREGATED DATA
##################################
# This is the fully cleaned, most-disaggregated dataset (same cleaning /
# priority-selection logic as df_merge, but WITHOUT collapsing age bands),
# ready for further age-related analysis.

write.csv(df_merge_age, 'age_disaggregated_dataset.csv', row.names = FALSE)
saveRDS(df_merge_age, 'df_merge_age.rds')

# 
df_allcause1_age |>
  filter(control_intv != "Control") |>
  mutate(age_mid = (Age_start + Age_end) / 2) |>
  ggplot(aes(x = age_mid, y = RR)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_point() +
  geom_errorbar(aes(ymin = RR_lower, ymax = RR_upper), width = 0.5) +
  facet_wrap(~Author) +
  labs(x = "Age group midpoint (years)", y = "Rate ratio (all-cause mortality)") +
  theme_bw()


p <- bind_rows(
  df_allcause1_age |> semi_join(df_malaria1_age, by = age_keys) |> mutate(outcome_type = "All-cause mortality"),
  df_malaria1_age  |> semi_join(df_allcause1_age, by = age_keys) |> mutate(outcome_type = "Malaria")
) |>
  filter(control_intv != "Control") |>
  mutate(age_mid = (Age_start + Age_end) / 2) |>
  ggplot(aes(x = age_mid, y = RR, colour = outcome_type, shape = outcome_type)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_point() +
  geom_errorbar(aes(ymin = RR_lower, ymax = RR_upper), width = 0.5) +
  facet_wrap(~Author) +
  coord_cartesian(ylim = c(0, 3)) +
  labs(x = "Age group midpoint (years)", y = "Rate ratio",
       colour = "Outcome", shape = "Outcome") +
  theme_bw()

ggsave("age_stratified_RR_plot.tiff", plot = p, dpi = 300, width = 10, height = 8, units = "in", compression = "lzw")


p <- df_allcause1_age |>
  filter(control_intv != "Control") |>
  mutate(age_mid = (Age_start + Age_end) / 2) |>
  ggplot(aes(x = age_mid, y = RR)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_point() +
  geom_errorbar(aes(ymin = RR_lower, ymax = RR_upper), width = 0.5) +
  facet_wrap(~Author) +
  coord_cartesian(ylim = c(0, 3)) +
  labs(x = "Age group midpoint (years)", y = "Rate ratio (all-cause mortality)") +
  theme_bw()

ggsave("age_stratified_allcause_RR_plot.tiff", plot = p, dpi = 300, width = 10, height = 8, units = "in", compression = "lzw")


### to do: adjust some rates for different denominator units. e.g. births. mid pop.

test<- select(df_malaria, Author, Cluster, Outcome, priority)
 View(test)
 

# would need to review each study manually and determine if age aggregation needs to be done

calculate_rrs <- function(dt, study_author, age_start) {
  require(dplyr)

  # pull the priority outcomes for the allcause and malaria dfs

  outcome_malaria <- df_malaria |>
    filter(Author == study_author) |>
    filter(priority == max(priority)) |>
    pull(Outcome) |>
    unique()

  outcome_allcause <- df_allcause |>
    filter(Author == study_author) |>
    filter(priority == max(priority)) |>
    pull(Outcome) |>
    unique()

  all_cause <- extraction |>
    filter(Author %like% study_author) |>
    filter(Age_start == age_start) |>
  filter(Outcome == outcome_allcause)

  # pull malaria mort results
  mal_mort <- extraction |>
    filter(Author == study_author) |>
    filter(Age_start == age_start) |>
    filter(Outcome == outcome_malaria)


  mal_mort_values <- mal_mort |>
    select(Ratio_value, Author) |>
    unique() |>
    rename(malaria_RR = Ratio_value)

  rrs <- merge(merged_dt, mal_mort_values, by = c('Author'))

  return(rrs)
}


calculation_ratio<- function(dt){
    # sum and recalculate rates
  dt <- dt |>
    group_by(Cluster, Author, Intervention) |>
    mutate(
      Numerator = as.numeric(Numerator),
      Denominator = as.numeric(Denominator)
    ) |>
    summarise(Numerator = sum(Numerator), Denominator = sum(Denominator)) |>
    mutate(Rate = (Numerator / Denominator) * 1000) |>
    ungroup()

  #separate control and rename
  dt_control <- dt |>
    filter(Cluster == 'Control') |>
    rename(
      Numerator_control = Numerator,
      Denominator_control = Denominator,
      Rate_control = Rate
    )

  # separate intervention and rename
  dt_intvn <- dt |>
    filter(Cluster == 'Intervention') |>
    rename(
      Numerator_intvn = Numerator,
      Denominator_intvn = Denominator,
      Rate_intvn = Rate
    )

  merged_dt <- merge(
    dt_control,
    dt_intvn,
    by = c('Author', 'Intervention')
  )

  #calculate rate ratio
  merged_dt <- merged_dt |>
    mutate(RR = Rate_intvn / Rate_control)

  return(merged_dt)

}