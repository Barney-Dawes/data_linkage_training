# this project and code is used to complete the training on the analysis function website at https://learninghub.ons.gov.uk/mod/folder/view.php?id=14695

#loading in packages
library(tidyverse)
library(janitor)
library(RecordLinkage)
library(phonics)
library(PGRdup)


# Importing the data using readr (tidyverse)
group1 <- readr::read_csv("../Data/group1.csv", na = c( "", " ", "NA"))
group2 <- readr::read_csv("../Data/group2.csv", na = c( "", " ", "NA"))

# Check number of missing observations in each column.
colSums(is.na(group1))
colSums(is.na(group2))


# 4.1 Cleaning column names -------------------------------------------------


# Cleaning column names using the janitor package
group1 <- janitor::clean_names(group1)
group2 <- janitor::clean_names(group2)

# We will not use country as a matching variable,
# but lets recode the column name in group1 to match group2 for consistency.

group1 <- dplyr::rename(group1, c('country'='country_of_residence'))


# 4.2 Name Variables ---------------------------------------------------------


# What do we need to change about the name columns? 
# This code only displays the name columns - which are 4 and 5, and shows 10 rows (the default is 5)
head(group1[4:5], 10)
head(group2[4:5], 10)

# Change names in group 2 to match group 1
group2 <- dplyr::rename(group2,c('first_name'='fore_name')) 
group2 <- dplyr::rename(group2,c('last_name'='surname'))

# Making all names in lower case only  
group1$first_name <- base::tolower(group1$first_name) 
group1$last_name <- base::tolower(group1$last_name)

# Removing any hypens (for double barrelled names)
group1$first_name <- base::gsub("-", "", group1$first_name)
group2$first_name <- base::gsub("-", "", group2$first_name)

# Removing any apostrophes
group1$first_name <- base::gsub("'", "", group1$first_name)
group2$first_name <- base::gsub("'", "", group2$first_name)
group1$last_name <- base::gsub("'", "", group1$last_name)
group2$last_name <- base::gsub("'", "", group2$last_name)

# Removing spaces in the names (also for double-barelled names or typing errors)
group1$first_name <- base::gsub(" ", "", group1$first_name)
group2$first_name <- base::gsub(" ", "", group2$first_name)
group1$last_name <- base::gsub(" ", "", group1$last_name)
group2$last_name <- base::gsub(" ", "", group2$last_name)

# Visualising changes
head(group1[4:5], 10)
head(group2[4:5], 10)


# Creating new columns for group1 first and last initial 
# By extracting the first character of the variable
group1$firstinitial <- base::substr(group1$first_name,1,1)
group1$lastinitial <- base::substr(group1$last_name,1,1)

# Creating new columns for group2 first and last initial 
group2$firstinitial <- base::substr(group2$first_name,1,1)
group2$lastinitial <- base::substr(group2$last_name,1,1)


# 4.3 Postcode Variables ---------------------------------------------------------


head(group1[1], 10)
head(group2[1], 10)

# Start by renaming columns to both be 'postcode'
group1 <- dplyr::rename(group1,c('postcode'='home_postcode'))
group2 <- dplyr::rename(group2,c('postcode'='post_code'))

# Remove any spaces 
group1$postcode <- base::gsub(" ", "", group1$postcode)
group2$postcode <- base::gsub(" ", "", group2$postcode)

# Make all characters in postcode lowercase, to match on ones that are mixed
group1$postcode <- base::tolower(group1$postcode)
group2$postcode <- base::tolower(group2$postcode)

# Remove the last three characters, saving these as a new variable postcodedistrict
group1$postcodedistrict <- base::substr(group1$postcode,1,nchar(group1$postcode)-3)
group2$postcodedistrict <- base::substr(group2$postcode,1,nchar(group2$postcode)-3)


# 4.4 Sex Variables ---------------------------------------------------------


# Recode sex to numeric binary.
group1$sex <-dplyr::recode(group1$sex, "female" = 2, "male" = 1)
group2$sex <-dplyr::recode(group2$sex, "female" = 2, "male" = 1)


# 4.5 Date of Birth Variables -----------------------------------------------


# Renaming all the date of birth variables. 
group1 <- dplyr::rename(group1,c('dob'='date_of_birth'))
group2 <- dplyr::rename(group2,c('byear'='year_of_birth'))
group2 <- dplyr::rename(group2,c('bmonth'='month_of_birth'))
group2 <- dplyr::rename(group2,c('bday'='day_of_birth'))

# Removing forward slash from dates
group1$dob <- base::gsub("/", "", group1$dob)

# Extracting the first 2, second 2 and final 4 characters into seperate variables
group1$bday <- base::substr(group1$dob,1,2)
group1$bmonth <- base::substr(group1$dob,3,4)
group1$byear <- base::substr(group1$dob,5,8)

# Converting the variables from character to numeric 
group1$bday <- base::as.numeric(group1$bday)
group1$bmonth <- base::as.numeric(group1$bmonth)
group1$byear <- base::as.numeric(group1$byear)

# Check days are between 1-31, months 1-12 and reasonable years based on dataset type. 
summary(group1[,10:12])
summary(group2[,7:9])


# 4.5.1 Deriving Age -------------------------------------------------------


# First, what is todays date?
today <- base::Sys.Date()
today

# We worked with dob as a character variable so convert it to a date 
# Tell R what the current format is: date, month then capital Y for four character year - lower case for two
dob_date <- as.Date(group1$dob, format = "%d%m%Y")

# Calculate the difference between today and date of birth,
# divide by days to get years and round to be a whole number.
age <- round(((today - dob_date)/365.25), digits = 0)










