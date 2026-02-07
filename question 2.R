#load neccessary libraries
library(dplyr)
library(tidyr)
library(ggplot2) 
#load data set
cleaned_data <- read.csv("cleaned_graduate_survey.csv", header = TRUE)
str(cleaned_data)
#2.1
#top tools used by graduates
tools_data <- cleaned_data %>%
  select(ProgLang, Databases, Platform, WebFramework, AISearch, AITool) %>% #choose relevent columns to be used"
  gather(key = "ToolType", value = "Tool") %>% #merge all tols columns to becoming one 
  separate_rows(Tool, sep = ";") %>% #split by a “;”          
  filter(Tool != "Unknown") #remove "Unknown" values

count_tools <-  tools_data %>%
  count(Tool) %>%
  arrange(desc(n)) #sort results by frequency in descending order
print("The following are the top  tools used by graduates:")
head(tool_counts, 7)

#visualize
ggplot(head(tool_counts, 7), aes(x = reorder(Tool, n), y = n)) +
  geom_bar(stat = "identity", fill = "pink") +
  labs(title = "The Top 7 Tools Used by Graduates", x = "Tool", y = "Count") +
  theme_minimal()
#2.2
industry_data <- cleaned_data %>%
  select(Industry) %>%
  separate_rows(Industry, sep = ";") %>%  # split separated by ";"
  filter(Industry != "Unknown")           # remove "Unknown" values
#count
industry_counts <- industry_data %>%
  count(Industry) %>%
  arrange(desc(n))  #sort results by frequency in descending order
print("The following are top most popular industries graduates enter:")
head(industry_counts, 70)
#visualize
ggplot(head(industry_counts, 7), aes(x = reorder(Industry, -n), y = n)) +
  geom_bar(stat = "identity", fill = "purple") +
  labs(title = "The Top 7 Industries Graduates Enter", x = "Industry", y = "Count") +
  theme_minimal()
#3
role_data <- cleaned_data %>%
  select(Role) %>%
  filter(Role != "Unknown")  # remove "Unknown" values

role_counts <- role_data %>%
  count(Role) %>%
  arrange(desc(n))  # sort out results by frequency in descending order

print("The followig are the top Job Roles for Graduates:")
head(role_counts, 7)
#visualize
ggplot(head(role_counts, 7), aes(x = reorder(Role, -n), y = n)) +
  geom_bar(stat = "identity", fill = "grey") +
  labs(title = "The Top 7 Job Roles for Graduates", x = "Role", y = "Count") +
  theme_minimal()
#4
employment_rate <- cleaned_data %>%
  group_by(StudyField) %>%
  count(Employment) %>%
  spread(key = Employment, value = n, fill = 0) %>% 
  mutate(EmploymentRate = `Employed` / (`Employed` + `Not Employed`)) %>%
  arrange(desc(EmploymentRate))

# Print 
print("The following is the Employment Rate by Study Field:")
head(employment_rate)

# Graph: Employment rate by study field
ggplot(employment_rate, aes(x = reorder(StudyField, EmploymentRate), y = EmploymentRate)) +
  geom_bar(stat = "identity", fill = "orange") +
  coord_flip() +
  labs(title = "The Employment Rate by Study Field", x = "Study Field", y = "Employment Rate (%)") +
  theme_minimal()