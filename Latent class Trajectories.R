#setting working library
setwd("E:/Dr.Amutha_LCM")
#importing data
library(readxl)


A1c0 = read_excel("BASELINE DATA 26-5-25.xlsx", 
                  sheet = "Baselinedata3192")
View(A1c0)
print(names(A1c0))

library(dplyr)

# Filter rows where ClinicalClassification is 1 or 2
A1c0 <- A1c0 %>%
  filter(ClinicalClassification %in% c(1, 2))

# Frequency table
table(A1c0$ClinicalClassification)



#Renaming the variable
library(tidyverse)

A1c0 = A1c0 %>% 
  rename(Visit = 'Followup Visit number', Date_f = FollowUpdate, Date_b = 'Date Of First visit', HbA1c = 'Glycosylated Haemoglobin')

str(A1c0)

A1c01 = A1c0 %>% select(Refno, Visit, Date_f, Date_b, HbA1c)
view(A1c01)





A1c = read_excel("FOLLOW UP 26-5-25.xlsx", 
                 sheet = "Followupdata7612")
View(A1c)
print(names(A1c))

A1c = A1c %>% 
  rename(Visit = 'Followup Visit number', Date_f = FollowUpdate, Date_b = 'Date Of First visit', HbA1c = 'Glycosylated Haemoglobin')

str(A1c)

A1c1 = A1c %>% select(Refno, Visit, Date_f, Date_b, HbA1c)
view(A1c1)

library(lubridate)
# A1c1$Date = as.Date(A1c1$Date)
#A1c1$Date = as.Date(A1c1$Date, format("%d/%m/%Y"))
#str(A1c1)
#view(A1c1)
A1c10 = A1c1 %>% 
  pivot_wider(names_from = Visit, values_from = c(HbA1c, Date_f, Date_b), names_prefix = "Visit_") 

A1c10 <- A1c1 %>%
  select(-Date_b) %>%  # remove before pivoting
  pivot_wider(
    names_from = Visit,
    values_from = c(HbA1c, Date_f),
    names_prefix = "Visit_"
  ) %>%
  left_join(A1c1 %>% select(Refno, Date_b) %>% distinct(), by = "Refno")


view(A1c10)

#Checking for duplicate IDNO's
A1c10 %>%
  count(Refno) %>%
  filter(n > 1)

A1c10_dedup <- A1c10 %>%
  distinct(Refno, .keep_all = TRUE)

A1c_merged <- A1c01 %>%
  left_join(A1c10_dedup, by = "Refno")


view(A1c_merged)

#which(sapply(A1c_merged, is.list))
#A1c_merged_fixed <- A1c_merged %>%
#  mutate(across(where(is.list), ~ sapply(., function(x) {
#    if (length(x) == 1) x else paste(x, collapse = ", ")
#  })))

#install.packages("writexl")   # Run once
library(writexl)

write_xlsx(A1c_merged_fixed, "A1c_merged.xlsx")















#setting working library
setwd("E:/Dr.Amutha_LCM")
#importing data
library(readxl)


A1c_merged = read_excel("A1c_merged_07072025.xlsx", 
                        sheet = "Sheet1")
View(A1c_merged)
print(names(A1c_merged))



library(purrr)
library(dplyr)

# Step 1: Define relevant columns
keep_hba1c_vars <- paste0("HbA1c_Visit_", 1:15)
keep_datef_vars <- paste0("Date_f_Visit_", 1:15)
columns_to_keep <- c("Refno", "Date_f", "HbA1c", keep_hba1c_vars, keep_datef_vars)

# Step 2: Convert all HbA1c_Visit_* values to numeric
A1c_merged_fixed <- A1c_merged %>%
  mutate(across(all_of(keep_hba1c_vars), ~ map_dbl(., ~ suppressWarnings(as.numeric(.))[1])))

# Step 3: Convert 0 values in HbA1c and HbA1c_Visit_* columns to NA
A1c_zero_to_na <- A1c_merged_fixed %>%
  mutate(
    HbA1c = na_if(HbA1c, 0),
    across(all_of(keep_hba1c_vars), ~ na_if(., 0))
  )

# Step 4: Select only relevant columns and remove rows with missing HbA1c or HbA1c_Visit_1
A1c_cleaned <- A1c_zero_to_na %>%
  select(any_of(columns_to_keep)) %>%
  filter(!is.na(HbA1c) & !is.na(HbA1c_Visit_1))









#library(purrr)
#library(dplyr)

# Step 1: Define HbA1c Visit columns
#keep_hba1c_vars <- paste0("HbA1c_Visit_", 1:15)
#keep_datef_vars <- paste0("Date_f_Visit_", 1:15)
#columns_to_keep <- c("Refno", "Date_f", "HbA1c", keep_hba1c_vars, keep_datef_vars)

# Step 2: Simplify all HbA1c_Visit_* columns using purrr::map_dbl()
#A1c_merged_fixed <- A1c_merged %>%
#  mutate(across(all_of(keep_hba1c_vars), ~ map_dbl(., ~ suppressWarnings(as.numeric(.))[1])))


#A1c_cleaned <- A1c_merged_fixed %>%
#  select(any_of(columns_to_keep)) %>%
#  filter(
#    !(
#      (HbA1c == 0 | if_all(all_of(keep_hba1c_vars), ~ . == 0)) |
#        (is.na(HbA1c) | is.na(HbA1c_Visit_1))
#    )
#  )





View(A1c_cleaned)

A1c_cleaned <- A1c_cleaned %>%
  rename(HbA1c_Visit_0 = HbA1c) %>%
  mutate(Date_f_Visit_0 = Date_f)


#A1c_cleaned %>%
#  select(starts_with("Date_f_Visit_")) %>%
#  pivot_longer(everything()) %>%
#  filter(!is.na(value)) %>%
#  distinct(value) %>%
#  slice_head(n = 20)



# Define date visit columns
date_visit_vars <- paste0("Date_f_Visit_", 1:15)
str(A1c_cleaned)

# Strip time and convert to Date
#A1c_cleaned <- A1c_cleaned %>%
#  mutate(across(all_of(date_visit_vars), ~ map_chr(., function(x) {
#    if (is.null(x) || length(x) == 0) {
#      NA_character_
#    } else {
#      as.character(x[[1]])
#    }
#  }) %>% as.POSIXct() %>% as.Date()))

# Directly convert character to Date
# Convert character to POSIXct safely


A1c_cleaned <- A1c_cleaned %>%
  mutate(across(all_of(date_visit_vars), ~ as.POSIXct(as.numeric(.), origin = "1970-01-01", tz = "UTC")))


unique(A1c_cleaned$Date_f_Visit_1)


View(A1c_cleaned)

A1c_cleaned <- A1c_cleaned %>%
  rename(Baseline_Date = Date_f)


library(dplyr)
library(tidyr)


# Step 1: Pivot the HbA1c and Date_f columns to long format
A1c_long <- A1c_cleaned %>%
  pivot_longer(
    cols = matches("^(HbA1c_Visit_|Date_f_Visit_)"),
    names_to = c(".value", "Visit"),
    names_pattern = "(.*)_Visit_(\\d+)"
  ) %>%
  mutate(Visit = as.integer(Visit)) %>%
  arrange(Refno, Visit)

View(A1c_long)




# Calculating duration differences as in the row format
A1c3 <- A1c_long %>%
  #group_by(mno) %>%
  mutate(
    #first_date = first(Date[Visit == 1]),
    duration_day = as.numeric(Date_f - Baseline_Date),
    duration_week = as.numeric(difftime(Date_f, Baseline_Date, units = "week"))
  ) 
#ungroup() %>%
#select(-first_date) # Remove the temporary column

# Print the modified data frame
print(A1c3)
View(A1c3)
































# Define the visit columns you want to retain
#keep_hba1c_vars <- paste0("HbA1c_Visit_", 1:15)
#keep_datef_vars <- paste0("Date_f_Visit_", 1:15)
#columns_to_keep <- c("Refno", "HbA1c", keep_hba1c_vars, keep_datef_vars)

# Convert NULLs to NA and coerce to numeric
#A1c_merged_fixed <- A1c_merged %>%
#  mutate(across(all_of(keep_hba1c_vars), ~ as.numeric(sapply(., function(x) {
#    # Convert NULL to NA and unlist if needed
#    if (is.null(x)) NA else as.character(x)
#  }))))



# working after deleting the baselinevalue 0 in all the visits and missing in the first visit
# keeping only the first 15 visits

# Step 1: Define columns
#keep_hba1c_vars <- paste0("HbA1c_Visit_", 1:15)
#keep_datef_vars <- paste0("Date_f_Visit_", 1:15)
#columns_to_keep <- c("Refno", "HbA1c", keep_hba1c_vars, keep_datef_vars)

# Step 2: Flatten HbA1c_Visit_1 to 15 safely
#A1c_merged_fixed <- A1c_merged

#for (col in keep_hba1c_vars) {
#  A1c_merged_fixed[[col]] <- sapply(A1c_merged_fixed[[col]], function(x) {
#    if (is.null(x)) {
#      return(NA_real_)  # numeric NA
#    } else if (length(x) == 0) {
#      return(NA_real_)
#    } else {
#      return(as.numeric(x)[1])  # pick first value if vector
#    }
#  })
#}



#A1c_cleaned <- A1c_merged_fixed %>%
#  select(any_of(columns_to_keep)) %>%
#  filter(
#    !(
#      (HbA1c == 0 & if_all(all_of(keep_hba1c_vars), ~ . == 0)) |
#        (is.na(HbA1c) | is.na(HbA1c_Visit_1))
#    )
#  )



View(A1c_cleaned)










#print(A1c2, width = Inf)
view(A1c2)
#glimpse(A1c2)


#Renaming the variable
library(tidyverse)




#library(dplyr)
#A1c = A1C %>% 
#rename(A1c, Visit = 'Followup Visit number', Date_f = FollowUpdate, Date_b = 'Date Of First visit', HbA1c = 'Glycosylated Haemoglobin')

A1c = A1c %>% 
  rename(Visit = 'Followup Visit number', Date_f = FollowUpdate, Date_b = 'Date Of First visit', HbA1c = 'Glycosylated Haemoglobin')


str(A1c)

#Filtering the dataset

A1c11 = A1c %>% select(Refno, Visit, Date_f, Date_b, HbA1c)
view(A1c11)

#Appending the dataset
# Append two dataframes
A1c1 <- rbind(A1c01, A1c11)
View(A1c1)

#Transposing the dataset

library(tidyr)


#A1c2 = A1c1 %>%
#  spread(HbA1c)
#view(A1c2)

#A1c2 = A1c1 %>% 
#  pivot_wider(names_from = Visit, values_from = c(HbA1c, duration, Date), names_prefix = "Visit_") 
#view(A1c2)

str(A1c1)

library(lubridate)
# A1c1$Date = as.Date(A1c1$Date)
A1c1$Date_b = as.Date(A1c1$Date_b, format("%d/%m/%Y"))
A1c1$Date_f = as.Date(A1c1$Date_f, format("%d/%m/%Y"))
str(A1c1)
view(A1c1)



# Calculating duration differences as in the row format
A1c3 <- A1c1 %>%
  #group_by(mno) %>%
  mutate(
    #first_date = first(Date[Visit == 1]),
    duration_day = as.numeric(Date_f - Date_b),
    duration_week = as.numeric(difftime(Date_f, Date_b, units = "week"))
  ) 
#ungroup() %>%
#select(-first_date) # Remove the temporary column

# Print the modified data frame
print(A1c3)
view(A1c3)

#keeping only the visit < = 10

A1c3 <- A1c3 %>%
  filter(Visit <= 10)

table(A1c3$Visit)





















#Latent class growth analysis using the package 'lcmm'
#install.packages("lcmm")
library(lcmm)
#help("lcmm")


# Categorizing the continuous duration in week as categorical variable with the interval of 6 weeks.
#A1c3$duration_group <- cut(A1c3$duration_week,
#                           breaks = seq(0, 261, by = 6), 
#                           labels = FALSE, 
#                           right = FALSE)


max_week <- ceiling(max(A1c3$duration_week, na.rm = TRUE))
breaks_seq <- seq(0, max_week + 1, by = 6)

A1c3$duration_group <- cut(A1c3$duration_week,
                           breaks = breaks_seq,
                           labels = FALSE,
                           right = FALSE)


head(A1c3)

table(A1c3$duration_group) # Totally 43 groups are there
summary(A1c3$duration_group)


# Example code

# Calculate descriptive statistics
A1c3 %>%
  group_by (duration_group) %>%
  summarise(avg_HbA1c = mean(HbA1c, na.rm = TRUE),
            median_HbA1c = median(HbA1c, na.rm = TRUE),
            minimum_HbA1c= min(HbA1c, na.rm = TRUE),
            maximum_HbA1c = max(HbA1c, na.rm = TRUE),
            standev_HbA1c = sd(HbA1c, na.rm = TRUE),
            num_miss = sum(is.na(HbA1c)),
            n = n())

str(A1c3)

#print(as.numeric(HbA1c_wf$mno))

##LATENT CLASS TRAJECTORY ANALYSIS using "hlme" function##
## number of groups=1##
ng1 = hlme(HbA1c~duration_group+I(duration_group^2),
           random=~duration_group+I(duration_group^2),subject='Refno',
           ng=1 , 
           nwg=FALSE, 
           idiag=FALSE, 
           maxiter = 1000, 
           data=A1c3)

summary(ng1)


# 2. Specify a placeholder model structure (not evaluated)
ng2 = gridsearch(rep = 100,
                 maxiter = 30,
                 minit = ng1,
                 hlme(HbA1c ~ duration_group + I(duration_group^2),
                      mixture = ~ duration_group + I(duration_group^2),
                      random  = ~ duration_group + I(duration_group^2),
                      subject = "Refno",
                      ng = 2,
                      nwg = TRUE,
                      idiag = FALSE,
                      data = A1c3))

summary(ng2)
summarytable(ng2, which = c("G", "loglik", "conv", "npm", "AIC", "BIC", "SABIC", "entropy", "%class"))

# 3. number of groups=3##
ng3 = gridsearch(rep = 100, 
                 maxiter = 30, 
                 minit = ng1, 
                 hlme(HbA1c~duration_group+I(duration_group^2), 
                      mixture=~duration_group+I(duration_group^2),
                      random=~duration_group+I(duration_group^2),
                      subject='Refno', 
                      ng=3, 
                      nwg=TRUE, 
                      idiag=FALSE, 
                      data=A1c3))

summary(ng3)
str(ng3)
# Now extract class assignment
class_assignments <- ng3$pprob[, c("Refno", "class")]

View(class_assignments)

table(class_assignments$class)

# Step 2: Load the haven package
library(haven)

# Step 3: Write the data to SPSS format
write_sav(class_assignments, "class_assignments.sav")


library(ggplot2)
ggplot(A1c3, aes(x = duration_group, y= HbA1c)) + geom_line(aes(color = Refno,group = Refno), colour = "grey") + xlab("duration_group") + ylab("HbA1c") 
tiff("caars_HbA1c_time_continuous.tiff",     height = 7, width = 13, units = 'in', res=300, compression = "lzw")



library(haven)
Final_tragectory_V2 <- read_sav("class_assignments.sav")
#View(Final_tragectory_V2)

nrow(Final_tragectory_V2)
n_distinct(Final_tragectory_V2$Refno)

nrow(A1c3)
n_distinct(A1c3$Refno)

Final_tragectory_V3 = merge(A1c3, Final_tragectory_V2, by = "Refno", all.x = TRUE)
#View(Final_tragectory_V3)
nrow(Final_tragectory_V3)

#Checking that each patient has only one class assigned
Final_tragectory_V3 %>%
  group_by(Refno) %>%
  summarise(n_class = n_distinct(class)) %>%
  filter(n_class > 1)

nrow(Final_tragectory_V3)

sum(Final_tragectory_V3$HbA1c == 0, na.rm = TRUE)

#removing all the missing values
Final_tragectory_V3 <- Final_tragectory_V3 %>%
  filter(HbA1c != 0)


str(Final_tragectory_V3)



























#importing a baseline data to merge a variable 'Clinical classification' to the dataset 'Final tragectory_V3'

CC = read_excel("BASELINE DATA 26-5-25.xlsx", 
                sheet = "Baselinedata3192")
view(CC)
names(CC)

library(dplyr)

Final_tragectory_V3 <- Final_tragectory_V3 %>%
  left_join(CC %>% select(Refno, ClinicalClassification),
            by = "Refno")


write_sav(Final_tragectory_V3, "Final_tragectory_V4.sav")



#setwd("E:/Dr.Amutha_LCM")
#importing data
library(readxl)
library(haven)
Final_tragectory_V4 <- read_sav("Final_tragectory_V4.sav")
#view(Final_tragectory_V4)
T1D = subset(Final_tragectory_V4, ClinicalClassification == 1)
T2D = subset(Final_tragectory_V4, ClinicalClassification == 2)


clus_1 = subset(Final_tragectory_V4, class == 1)
clus_2 = subset(Final_tragectory_V4, class == 2)
clus_3 = subset(Final_tragectory_V4, class == 3)

View(T1D)
View(T2D)

str(T1D)

View(clus_1)
View(clus_2)
View(clus_3)

#clus_1_clean <- clus_1[!is.na(clus_1$cluster_8_cpf_cps), ]
#clus_2_clean <- clus_2[!is.na(clus_2$cluster_8_cpf_cps), ]
#clus_3_clean <- clus_3[!is.na(clus_3$cluster_8_cpf_cps), ]
#View(clus_1_clean)

#str(clus_1)




library(ggplot2)



p <- ggplot(data = Final_tragectory_V4, aes(x = Visit, y = HbA1c, group = Refno))
p + geom_point()
p + geom_line(color = "lightgray", alpha = 0.5)
p + geom_line(color = "lightgray", alpha = 0.5) + facet_grid(. ~ class) + theme_classic()
#p + geom_line() + stat_summary(aes(group = 1), geom = "point", fun.y = mean,
#                               +                                shape = 17, size = 3) + facet_grid(. ~ class)

p + geom_line(color = "lightgray", alpha = 0.5) + stat_smooth(aes(group = 1)) + stat_summary(aes(group = 1),
                                                                                             geom = "point", fun.y = mean, shape = 17, size = 3) + facet_grid(. ~ class)  + theme_classic()

p + geom_line(color = "lightgray", alpha = 0.5) + stat_smooth(aes(group = 1)) + stat_summary(aes(group = 1),
                                                                                             geom = "point", fun.y = mean, shape = 17, size = 3, color = "red") + facet_grid(. ~ class) + theme_classic()


p + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1), fill = "blue", color = "black")  + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") + # Color of points
  facet_grid(. ~ class)



p + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1), 
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ class)


p + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",        # Fit a linear model (regression line)
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ class)

library(ggplot2)

p <- ggplot(data = Final_tragectory_V4, aes(x = Visit, y = HbA1c, group = Refno))

p + 
  geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",
              color = "darkblue",
              fill = "lightblue",
              se = TRUE) +
  stat_summary(aes(group = 1),
               geom = "point",
               fun = mean,
               shape = 17,
               size = 3,
               color = "red") +
  facet_grid(. ~ class) +
  coord_cartesian(ylim = c(0, 20)) +  # ✅ Set x-axis limit
  theme_classic(base_size = 16) +     # ✅ Set base font size
  theme(
    axis.title = element_text(size = 18),  # Axis title font size
    axis.text = element_text(size = 16)    # Axis tick label font size
  )


p + 
  geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",
              color = "darkblue",
              fill = "lightblue",
              se = TRUE) +
  stat_summary(aes(group = 1),
               geom = "point",
               fun = mean,
               shape = 17,
               size = 3,
               color = "red") +
  facet_grid(. ~ class) +
  coord_cartesian(ylim = c(0, 20)) +  # Zoom window
  scale_y_continuous(breaks = seq(0, 20, by = 2)) +  # Control x-axis ticks
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16)
  )

View(Final_tragectory_V4)
library(dplyr)
library(ggplot2)
# Step 1: Summarize by class and visit (first and last only)
mean_labels <- Final_tragectory_V4 %>%
  group_by(class) %>%
  filter(Visit == min(Visit) | Visit == max(Visit)) %>%
  summarise(mean_HbA1c = mean(HbA1c, na.rm = TRUE), Visit = unique(Visit), .groups = "drop")




Final_tragectory_V4$class <- factor(Final_tragectory_V4$class,
                                    levels = c(1, 2, 3),
                                    labels = c("Trajectory group 1",
                                               "Trajectory group 2",
                                               "Trajectory group 3"))

#mean_labels$class <- factor(mean_labels$class,
#                            levels = c(1, 2, 3),
#                            labels = c("Trajectory group 1",
#                                       "Trajectory group 2",
#                                       "Trajectory group 3"))


library(dplyr)

# Step 1: Calculate mean HbA1c for each Visit within each class
mean_per_visit <- Final_tragectory_V4 %>%
  group_by(class, Visit) %>%
  summarise(mean_HbA1c = mean(HbA1c, na.rm = TRUE), .groups = "drop")

# Step 2: From that, extract only first and last Visit per class
mean_labels <- mean_per_visit %>%
  group_by(class) %>%
  filter(Visit == min(Visit) | Visit == max(Visit)) %>%
  ungroup()




# Step 2: Plot with correct per-facet label
p <- ggplot(data = Final_tragectory_V4, aes(x = Visit, y = HbA1c, group = Refno))

p +
  geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",
              color = "darkblue",
              fill = "lightblue",
              se = TRUE) +
  stat_summary(aes(group = 1),
               geom = "point",
               fun = mean,
               shape = 17,
               size = 3,
               color = "red") +
  geom_text(data = mean_labels,
            aes(x = Visit, y = mean_HbA1c,
                label = round(mean_HbA1c, 1)),
            vjust = -1.2,
            #            hjust = -0.01,   # moves text to the right
            size = 4,
            fontface = "bold",
            color = "black",
            inherit.aes = FALSE) +  # prevents Refno error
  facet_grid(. ~ class) +
  coord_cartesian(ylim = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 20, 2)) +
  #  scale_x_continuous(breaks = seq(0, 15, 5), expand = expansion(mult = c(0.1, 0.1)))+
  # ✅ Custom axis labels
  labs(x = "No of fup visits", y = "HbA1c (%)") +
  
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16)
  )






#For cluster 1


p_c1 = ggplot(data = clus_1, aes(x = Visit, y = HbA1c, group = Refno))


p_c1 + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1), 
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ ClinicalClassification)


p_c1 + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",        # Fit a linear model (regression line)
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ ClinicalClassification)




#For cluster 2


p_c2 = ggplot(data = clus_2, aes(x = Visit, y = HbA1c, group = Refno))


p_c2 + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1), 
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ ClinicalClassification)


p_c2 + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",        # Fit a linear model (regression line)
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ ClinicalClassification)






#For cluster 3


p_c3 = ggplot(data = clus_3, aes(x = Visit, y = HbA1c, group = Refno))


p_c3 + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1), 
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ ClinicalClassification)


p_c3 + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",        # Fit a linear model (regression line)
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  facet_grid(. ~ ClinicalClassification)



















library(dplyr)





#table(Final_tragectory_V4$HbA1c, useNA = "ifany")
#str(mean_labels)

#table(mean_labels$class, useNA = "ifany")

#table(mean_labels$Visit, useNA = "ifany")

#sum(is.na(mean_labels$mean_HbA1c))


# Step 2: Plot with correct per-facet label
p <- ggplot(data = Final_tragectory_V4, aes(x = Visit, y = HbA1c, group = Refno))

Ovl = p +
  geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",
              color = "darkblue",
              fill = "lightblue",
              se = TRUE) +
  stat_summary(aes(group = 1),
               geom = "point",
               fun = mean,
               shape = 17,
               size = 3,
               color = "red") +
  geom_text(data = mean_labels,
            aes(x = Visit, y = mean_HbA1c,
                label = round(mean_HbA1c, 1)),
            vjust = -1.2,
            #            hjust = -0.01,   # moves text to the right
            size = 4,
            fontface = "bold",
            color = "black",
            inherit.aes = FALSE) +  # prevents Refno error
  facet_grid(. ~ class) +
  coord_cartesian(ylim = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 20, 2)) +
  scale_x_continuous(breaks = seq(0, 10, 1), expand = expansion(mult = c(0.1, 0.1)))+
  # ✅ Custom axis labels
  labs(x = "No of fup visits", y = "HbA1c (%)") +
  
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16)
  )


ggsave(
  filename = "Overall.tiff",
  plot = Ovl,
  width = 10,
  height = 5,
  units = "in",
  dpi = 600,
  compression = "lzw"
)






#For T1D
T1D$class <- factor(T1D$class,
                    levels = c(1, 2, 3),
                    labels = c("Trajectory group 1",
                               "Trajectory group 2",
                               "Trajectory group 3"))

# Step 1: Calculate mean HbA1c for each Visit within each class
mean_per_visit1 <- T1D %>%
  group_by(class, Visit) %>%
  summarise(mean_HbA1c = mean(HbA1c, na.rm = TRUE), .groups = "drop")

# Step 2: From that, extract only first and last Visit per class
mean_labels1 <- mean_per_visit1 %>%
  group_by(class) %>%
  filter(Visit == min(Visit) | Visit == max(Visit)) %>%
  ungroup()

p_T1D = ggplot(data = T1D, aes(x = Visit, y = HbA1c, group = Refno))


T1D_1 = p_T1D + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1), 
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  geom_text(data = mean_labels1,
            aes(x = Visit, y = mean_HbA1c,
                label = round(mean_HbA1c, 1)),
            vjust = -1.2,
            #            hjust = -0.01,   # moves text to the right
            size = 4,
            fontface = "bold",
            color = "black",
            inherit.aes = FALSE) +  # prevents Refno error
  facet_grid(. ~ class)+
  coord_cartesian(ylim = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 20, 2)) +
  scale_x_continuous(breaks = seq(0, 10, 1), expand = expansion(mult = c(0.1, 0.1)))+
  # ✅ Custom axis labels
  labs(x = "No of fup visits", y = "HbA1c (%)") +
  
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16)
  )

ggsave(
  filename = "T1D_1.tiff",
  plot = T1D_1,
  width = 10,
  height = 5,
  units = "in",
  dpi = 600,
  compression = "lzw"
)

T1D_2 = p_T1D + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",        # Fit a linear model (regression line)
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  geom_text(data = mean_labels1,
            aes(x = Visit, y = mean_HbA1c,
                label = round(mean_HbA1c, 1)),
            vjust = -1.2,
            #            hjust = -0.01,   # moves text to the right
            size = 4,
            fontface = "bold",
            color = "black",
            inherit.aes = FALSE) +  # prevents Refno error
  facet_grid(. ~ class)+
  coord_cartesian(ylim = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 20, 2)) +
  scale_x_continuous(breaks = seq(0, 10, 1), expand = expansion(mult = c(0.1, 0.1)))+
  # ✅ Custom axis labels
  labs(x = "No of fup visits", y = "HbA1c (%)") +
  
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16)
  )

ggsave(
  filename = "T1D_2.tiff",
  plot = T1D_2,
  width = 10,
  height = 5,
  units = "in",
  dpi = 600,
  compression = "lzw"
)




#For T2D
T2D$class <- factor(T2D$class,
                    levels = c(1, 2, 3),
                    labels = c("Trajectory group 1",
                               "Trajectory group 2",
                               "Trajectory group 3"))

# Step 1: Calculate mean HbA1c for each Visit within each class
mean_per_visit2 <- T2D %>%
  group_by(class, Visit) %>%
  summarise(mean_HbA1c = mean(HbA1c, na.rm = TRUE), .groups = "drop")

# Step 2: From that, extract only first and last Visit per class
mean_labels2 <- mean_per_visit2 %>%
  group_by(class) %>%
  filter(Visit == min(Visit) | Visit == max(Visit)) %>%
  ungroup()

p_T2D = ggplot(data = T2D, aes(x = Visit, y = HbA1c, group = Refno))

T2D_1 = p_T2D + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1), 
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun.y = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  geom_text(data = mean_labels2,
            aes(x = Visit, y = mean_HbA1c,
                label = round(mean_HbA1c, 1)),
            vjust = -1.2,
            #            hjust = -0.01,   # moves text to the right
            size = 4,
            fontface = "bold",
            color = "black",
            inherit.aes = FALSE) +  # prevents Refno error
  facet_grid(. ~ class)+
  coord_cartesian(ylim = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 20, 2)) +
  scale_x_continuous(breaks = seq(0, 10, 1), expand = expansion(mult = c(0.1, 0.1)))+
  # ✅ Custom axis labels
  labs(x = "No of fup visits", y = "HbA1c (%)") +
  
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16)
  )

ggsave(
  filename = "T2D_1.tiff",
  plot = T2D_1,
  width = 10,
  height = 5,
  units = "in",
  dpi = 600,
  compression = "lzw"
)

T2D_2 = p_T2D + geom_line(color = "lightgray", alpha = 0.5) +
  stat_smooth(aes(group = 1),
              method = "lm",        # Fit a linear model (regression line)
              color = "darkblue",  # Dark blue for the mean line
              fill = "lightblue",   # Light blue for the confidence interval
              se = TRUE) + theme_classic() +
  stat_summary(aes(group = 1), 
               geom = "point", 
               fun = mean, 
               shape = 17, 
               size = 3, 
               color = "red") +      # Red color for the points
  geom_text(data = mean_labels2,
            aes(x = Visit, y = mean_HbA1c,
                label = round(mean_HbA1c, 1)),
            vjust = -1.2,
            #            hjust = -0.01,   # moves text to the right
            size = 4,
            fontface = "bold",
            color = "black",
            inherit.aes = FALSE) +  # prevents Refno error
  facet_grid(. ~ class)+
  coord_cartesian(ylim = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 20, 2)) +
  scale_x_continuous(breaks = seq(0, 10, 1), expand = expansion(mult = c(0.1, 0.1)))+
  # ✅ Custom axis labels
  labs(x = "No of fup visits", y = "HbA1c (%)") +
  
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16)
  )

ggsave(
  filename = "T2D_2.tiff",
  plot = T2D_2,
  width = 10,
  height = 5,
  units = "in",
  dpi = 600,
  compression = "lzw"
)




library(haven)
Final_1 <- read_sav("Final_tragectory_V4.sav")

Final_1 %>%
  count(Refno, Visit) %>%
  filter(n > 1)

Final_1_wide <- Final_1 %>%
  # Remove unwanted variables
  select(-duration_day,
         -duration_week,
         -duration_group) %>%
  
  # Convert from long to wide
  pivot_wider(
    id_cols = c(
      Refno,
      Date_b,
      class,
      ClinicalClassification
    ),
    names_from = Visit,
    values_from = c(HbA1c, Date_f),
    names_sep = "_"
  )

nrow(Final_1_wide)


Final_merged <- Final_1_wide %>%
  left_join(A1c0, by = "Refno")

nrow(Final_merged)

library(writexl)
write_xlsx(Final_merged, "Final_tragectory_V5.xlsx")

library(janitor)

Final_merged <- Final_merged %>%
  clean_names()

write_sav(Final_merged, "Final_tragectory_V5.sav")


