## R script

library(openxlsx)

# I've saved the extraction file to my network drive 
# you might save it to your local desktop (ie c:/users/username/etc)


#read in the file


extraction<- openxlsx::read.xlsx('J:/Data extraction final.xlsx')


# dataset has different columns

# can access the columns by using the dollar sign 

extraction$Author


# how many unique values in the vector?

unique(extraction$Author)

# look at a few more
extraction$Age_start
extraction$Notes
extraction$Outcome



# i terested in plotting:
#reduction in malaria outcome
#reduction in all cause mortality

# difficult bc:
# diff studies report it by different age bands/ years/
# sometimes you need to aggregate to get the right metric




# plot the ratios we have in raw space
extraction$Ratio_value


# use ggplot a plotting package
library(ggplot2)
# if you neexd to install it (which you will)
#install.packages('ggplot2')


ggplot(extraction, mapping= aes(x= Author, y= Ratio_value)) +
  geom_point()


class(extraction$Ratio_value)


# do some basic data cleaning
# use dplyr
library(dplyr)
#install.packages('dplyr')

extraction <- extraction |>
  dplyr::mutate(Ratio_value = ifelse(Ratio_value== 'N/A', NA, Ratio_value)) |>
  dplyr::mutate(Ratio_value = as.numeric(Ratio_value))

extraction$Ratio_value
unique(extraction$Ratio_measure)
extraction$Intervention
# run the same plot

ggplot(extraction, mapping= aes(x= Author, y= Ratio_value, color= Intervention)) +
  geom_point() +
 # facet_wrap(~Ratio_measure) +
  theme(axis.text.x =  element_text(angle = 90) )+
  labs(title= 'Range of extracted ratio values', x= 'First author name', y= 'Ratio value')



library(data.table)
# pull all of the all-cause mortality results
all_cause <- extraction |>
  filter(Author %like% 'Alessandro') |>
  filter(Outcome %like% 'All-cause' ) 

# sum and recalculate rate ratios
all_cause <- all_cause |>
    group_by(Cluster, Author, Intervention ) |>
  mutate(Numerator = as.numeric(Numerator), 
Denominator= as.numeric(Denominator))|>
  summarise(Numerator = sum(Numerator), 
Denominator= sum(Denominator)) |>
  mutate(Rate = (Numerator/ Denominator) *1000) |>
  ungroup() 

allcause_control<- all_cause |>
  filter(Cluster== 'Control') |>
  rename(Numerator_control= Numerator,
  Denominator_control= Denominator,
Rate_control= Rate)


allcause_intvn<- all_cause |>
  filter(Cluster== 'Intervention') |>
  rename(Numerator_intvn = Numerator,
  Denominator_intvn= Denominator,
Rate_intvn= Rate)


merged_dt<- merge(allcause_control, allcause_intvn, by = c('Author', 'Intervention'))

#calculate rate ratio
merged_dt<- merged_dt |>
  mutate(all_cause_RR= Rate_intvn/ Rate_control)


# pull malaria mort results
mal_mort<- extraction |>
  filter(Author %like% 'Alessandro') |>
  filter(Outcome == 'Malaria specific mortality')


mal_mort_values <- mal_mort |>
  select(Ratio_value, Author) |>
  unique() |>
  rename(malaria_RR= Ratio_value)


merge_final <- merge(merged_dt, mal_mort_values, by = c('Author'))


# now we have 2 values to plot

ggplot(merge_final, mapping = aes(x= malaria_RR, y= all_cause_RR)) +
  geom_point()
