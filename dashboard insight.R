
library(tidyverse)
library("readxl")
install.packages("ggmosaic")

library(readr)
library(odbc)
library(RMariaDB)
library(psych)
library(janitor)
library(dplyr)
library(ggplot2)
library(plotrix)
library(janitor)




library(shiny)
library(shinydashboard)

install.packages("scales")

library(scales)
library(magrittr)
library(dplyr)
library(ggplot2)
library(janitor)


install.packages("dplyr")
library(DBI)

#connecTing to the database
install.packages(("DBI"))

library(dplyr)

library(DBI)

con <- dbConnect(
  RMariaDB::MariaDB(),
  host = "localhost",
  user = "root",
  password = "Stanley@166_22",
  dbname = "heart"
)

#retrieving data from the database
health_data <- dbGetQuery(con, "SELECT * FROM health")

###
health_data <- health_data %>%
  rename(Exercise_Habits = `Exercise Habits`)


str(health_data)
View(health_data)
summary(health_data$Age)
health_data%>% # nolint
  select(Age, `Cholesterol Level`, `BMI`) %>% # nolint
  summary()

# Count the number of males and females
gender_counts <- health_data %>%
  group_by(Gender) %>%
  filter(!is.na(Gender)) %>%   # drop NA
  group_by(Gender) %>%
  summarise(count = n())


# Create the bar chart
ggplot(gender_counts, aes(x = Gender, y = count, fill = Gender)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Number of Male and Female Patients",
    x = "Gender",
    y = "Count"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Male" = "red", "Female" = "blue"))

#relationship btw gender and cholestrol level
health_data %>%
  filter(!is.na(Gender), !is.na(`Exercise_Habits`)) %>%
  ggplot(aes(x = Gender, y = `Cholesterol Level`, fill = Gender)) +
  geom_boxplot() +
  facet_wrap(~`Exercise_Habits`) +
  labs(
    x = "Gender",
    y = "Cholesterol Level",
    title = "Cholesterol Level by Gender"
  ) +
  theme_minimal()

#percentage heart disease by sleep hours
df <- health_data %>%
  filter(!is.na(`Sleep Hours`), !is.na(`Heart Disease Status`)) %>%
  group_by(`Sleep Hours`, `Heart Disease Status`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  group_by(`Sleep Hours`) %>%
  mutate(Percent = Count / sum(Count) * 100)


#interaction effect
health_data$Smoking <- as.factor(health_data$Smoking)
health_data$`High Blood Pressure` <- as.factor(health_data$`High Blood Pressure`)

health_data %>%
  filter(!is.na(`Smoking`), !is.na(`High Blood Pressure`)) %>%
  group_by(Smoking,`High Blood Pressure`) %>%
  summarise(mean_chol = mean(`Cholesterol Level`, na.rm = TRUE)) %>%
  ggplot(aes(x = Smoking, y = mean_chol, 
             color = `High Blood Pressure`, 
             group = `High Blood Pressure`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  labs(
    x = "Smoking Status",
    y = "Mean Cholesterol Level",
    title = "Interaction Effect of Smoking and High Blood Pressure on Cholesterol"
  ) +
  theme_classic()


#KPis
gender_tab <- tabyl(health_data$Gender)

gender_tab <- tabyl(health_data$Gender) %>%
  rename(Gender = 1) %>%             
  adorn_percentages("col")

health_data %>%
  filter(!is.na(Gender)) %>%          
  tabyl(Gender) %>%                  
  adorn_percentages("col") %>%       
  ggplot(aes(x = 2, y = percent, fill = Gender)) +
  geom_col(color = "white") +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  geom_text(aes(label = scales::percent(percent)), 
            position = position_stack(vjust = 0.5)) +
  labs(title = "Gender Distribution") +
  theme_void()


health_data %>%
  filter(!is.na(Exercise_Habits)) %>%
  tabyl(Exercise_Habits) %>%
  adorn_percentages("col") %>%
  ggplot(aes(x = 2, y = percent, fill = Exercise_Habits)) +
  geom_col(color = "white") +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  geom_text(aes(label = scales::percent(percent)), 
            position = position_stack(vjust = 0.5)) +
  labs(title = "Exercise Habits Distribution") +
  theme_void()



health_data %>%
  filter(!is.na(Smoking)) %>%
  tabyl(Smoking) %>%
  adorn_percentages("col") %>%
  ggplot(aes(x = 2, y = percent, fill = Smoking)) +
  geom_col(color = "white") +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  geom_text(aes(label = scales::percent(percent)), 
            position = position_stack(vjust = 0.5)) +
  labs(title = "Smoking Distribution") +
  theme_void()



health_data %>%
  filter(!is.na(`Family Heart Disease`)) %>%
  tabyl(`Family Heart Disease`) %>%
  adorn_percentages("col") %>%
  ggplot(aes(x = 2, y = percent, fill = `Family Heart Disease`)) +
  geom_col(color = "white") +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  geom_text(aes(label = scales::percent(percent)), 
            position = position_stack(vjust = 0.5)) +
  labs(title = "Family Heart Disease Distribution") +
  theme_void()



## numeric KPIs
mean(health_data$`Cholesterol Level`, na.rm = TRUE)
mean(health_data$`Blood Pressure`, na.rm = TRUE)
mean(health_data$BMI, na.rm = TRUE)



#main analysis

#effect of alcohol consumption on triglyceride level
health_data %>% 
  filter(!is.na(`Alcohol Consumption`), 
         !is.na(`Triglyceride Level`)) %>% 
  ggplot(aes(x = `Alcohol Consumption`, y = `Triglyceride Level`)) +
  stat_summary(fun = mean, geom = "bar", fill = "blue") +
  labs(
    x = "Alcohol Consumption",
    y = "Average Triglyceride Level",
    title = "Average Triglyceride Level by Alcohol Consumption"
  )


#sugar consumption on choelstrol levl
health_data %>% 
  filter(!is.na(`Sugar Consumption`),
         !is.na(`Low HDL Cholesterol`),
         !is.na(`High LDL Cholesterol`)) %>% 
  pivot_longer(
    cols = c(`Low HDL Cholesterol`, `High LDL Cholesterol`),
    names_to = "Type",
    values_to = "Category"
  ) %>% 
  ggplot(aes(x = `Sugar Consumption`, fill = Category)) +
  geom_bar(position = "fill") +
  facet_wrap(~ Type) +
  labs(
    x = "Sugar Consumption",
    y = "Proportion",
    title = "Proportion of Cholesterol Levels by Sugar Consumption"
  ) +
  theme_minimal()



unique(health_data$Diabetes)
unique(health_data$Heart_Disease)




health_data <- health_data %>%
  mutate(
    Diabetes = trimws(as.character(Diabetes)),
    Heart_Disease_Status = trimws(as.character(`Heart Disease Status`)),
    Alcohol_Consumption = trimws(as.character(`Alcohol Consumption`))
  ) %>%
  mutate(
    across(c(Diabetes, Heart_Disease_Status, Alcohol_Consumption),
           ~na_if(trimws(.), "")),
    across(c(Diabetes, Heart_Disease_Status, Alcohol_Consumption),
           ~na_if(., "NA"))
  )

health_data <- health_data %>%
  rename(
    Heart_Disease_Status = `Heart Disease Status`,
    Alcohol_Consumption = `Alcohol Consumption`
  )

rsconnect:: setAccountInfo(
  name="stanalytics-insights",
  token ="AF51EFA6A8A5C1538669B5D9D1405AB3",
  secret ="6T9h9uH3RRKnF5fvPmYaxchkDk1z88gYkm3H6Y7y"
)
