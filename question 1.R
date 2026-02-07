# load necessary libraries
library(dplyr)
library(tidyr)
#load and read csv
df <- read.csv("graduate_survey.csv", header = TRUE , sep=',')
print(df)

#inspect the dataset
head(df)
str(df)
View(df)
summary(df)
#question 1
#clean data
#choose all neccessary columns
cleaned_data <- df%>% 
  select(Campus, StudyField, Branch, Role, EduLevel, 
              ProgLang, Databases, Platform, WebFramework, 
              Industry, AISearch, AITool, Employment)
print(cleaned_data)
View(cleaned_data)
#check of missing data
colSums(is.na(cleaned_data))
#input missing values as unknown
cleaned_data <- cleaned_data %>% 
  replace_na(list(Campus = "Unknown", StudyField = "Unknown", 
                                 ProgLang = "Unknown", Databases = "Unknown", 
                                 Platform = "Unknown", WebFramework = "Unknown", 
                                 AISearch = "Unknown", AITool = "Unknown"))
#standardize categorial columns
cleaned_data <- cleaned_data %>%
  mutate(Campus = case_when(
    Campus %in% c("Durban", "Umhlanga") ~ "Durban",
    TRUE ~ Campus
  ))
cleaned_data <- cleaned_data %>%
  mutate(Role = case_when(
    grepl("full-stack", Role, ignore.case = TRUE) ~ "Full-stack Developer",
    grepl("back-end", Role, ignore.case = TRUE) ~ "Back-end Developer",
    grepl("front-end", Role, ignore.case = TRUE) ~ "Front-end Developer",
    TRUE ~ Role
  ))
print(cleaned_data)
#subsetting campus responds
campus_counts <- cleaned_data%>%
  count(Campus) %>% arrange(desc(n))
top_campuses <- campus_counts$Campus[1:5] #choose top 5 campuses
cleaned_data <- cleaned_data %>% 
  filter(Campus %in% top_campuses)
# change catagorial variables into factors for data analysis
cleaned_data <- cleaned_data %>% 
  mutate(across(c(Campus, StudyField, Branch, Role, EduLevel, Industry, AISearch, AITool, Employment), as.factor))
#remove duplicate data
cleaned_data<- cleaned_data %>% distinct()
#split columns with many values into rows
cleaned_data <- cleaned_data %>% 
  separate_rows(ProgLang, Databases, Platform, WebFramework, AISearch, AITool, Employment, sep = ";")
#inspect cleaned data
str(cleaned_data)
View(cleaned_data)
head(cleaned_data)
#save cleaned data
write.csv(cleaned_data, "clean_graduate_survey.csv", row.names = FALSE)
