# install.packages("rio")
library(rio)
# We LOAD the rio() package which we use to import our data into R

getwd()
setwd("C:/Users/noahv/OneDrive - The University of Western Ontario/Documents/PBRG and Workshops/R Workshops")

ces <- import(file = "ces_for_intro_to_r.csv")
# or
ces <- read.csv(file = "ces_for_intro_to_r.csv")

view(ces)
colnames(ces)

dim(ces)

length(ces$dob)

class(ces)

class(ces$dob)
dob <- ces$dob

class(ces$gender)

head(ces, 5)

unique(ces$educ)

ces[5]
ces[[5]]

ces[5,2]
ces[,3:5]

is.na(ces$gender)
head(is.na(ces$gender))

head(is.na(ces$gender), 5)

factor(ces$gender)

head(factor(ces$vote))

table(ces$gender)

numbers <- c(1:5)
numbers

party <- factor(ces$vote)
#Let's check the class...it is a factor as we expected!
class(party)

min(ces$feel_trudeau)
max(ces$feel_trudeau)
median(ces$feel_trudeau)
mean(ces$feel_trudeau)
sum(ces$feel_trudeau)/nrow(ces)

three <- 3+2
3-5
2*2
twothirds <- 2/3
2*3-3

table(ces$feel_trudeau)

class(ces$leftright)
round(twothirds, 2)

round()

obs_two <- ces[2,10]
# use the assign operator to save this single cell value as a new object.
obs_three <- ces[3,10]
obs_two > obs_three

obs_five <- ces[5,10]

obs_five >= obs_two

ces$gendre

ces[750, 2]

0/0

# install.packages("tidyverse")
library(tidyverse)

ces1 <- ces %>%
  filter(leftright > 5)
summary(ces1$leftright)

# Checking the number of rows or columns in the data versus the filtered data,
# filtering will usually reduce the number of rows
nrow(ces) - nrow(ces1)

ces2 <- ces %>%
  filter(leftright <= 5)
# binding the two filtered dataframes by row
ces3 <- rbind(ces1, ces2)
# Checking the number of rows or columns in the original data versus
# the merged filtered dataframes
nrow(ces) - nrow(ces3)

ces1 <- ces1 %>%
  arrange(leftright)
head(ces1$leftright)

ces1 <- ces1 %>% 
  arrange(desc(ces1$leftright))
head(ces1$leftright)

ces4 <- ces %>%
  dplyr::select(gender, dob, province, leftright)
ncol(ces) - ncol(ces4)
colnames(ces4)

# selecting the vote variable from our original dataset
ces5 <- ces %>%
  dplyr::select(11)
# using cbind to add this variable to our more selective dataset
ces6 <- cbind(ces4, ces5)
ncol(ces6) - ncol(ces4)
colnames(ces6)


head(ces6)

# creating a vector for our new variable in our dataframe
ces$ROC <- NA
# using base R to create a Rest of Canada Variable
ces$ROC[ces$province %in% c("AB", "BC", "MB", "NB", "NL",
                            "NS", "ON", "PE", "SK")] <- 1
# coding Quebec to be equal to an NA character
ces$ROC[ces$province == "QC"] <- NA
# using table to check that we created the variable correctly
table(ces$ROC)
table(ces$province)

# filtering out all NAs from the entire dataframe by row
ces_1 <- na.omit(ces)
# filtering out the NAs by row based on a single column
ces_2 <- ces %>%
  filter(ROC != is.na(ROC))

ggplot(ces_2, aes(x = leftright, y = feel_trudeau)) +
  # adding our data, and then x and y variables
  # using the point geometry to create a scatterplot
  geom_point() +
  # adding labels and a title
  labs(title = "Scatterplot of RILE and Feelings Towards Trudeau",
       x = "RILE Self-Placement (1-10)",
       y = "Feelings Towwards Trudeau (0-100)") +
  # using a theme to make our graph visually clear to present our data
  theme_classic(base_size = 20)

ggplot(ces_2, aes(leftright, feel_trudeau)) +
  geom_point() +
  # using jitter to shift our overlapping points to understand the density
  geom_jitter(width = 0.2, height = 0.2) +
  labs(title = "Scatterplot of RILE and Feelings Towards Trudeau",
       x = "RILE Self-Placement (1-10)",
       y = "Feelings Towwards Trudeau (0-100)") +
  theme_classic(base_size = 20)

ggplot(ces_2, aes(leftright, feel_trudeau)) +
  geom_point(colour = "red") +
  geom_jitter(width = 0.2, height = 0.2, colour = "red") +
  labs(title = "Scatterplot of RILE and Feelings Towards Trudeau",
       x = "RILE Self-Placement (1-10)",
       y = "Feelings Towwards Trudeau (0-100)") +
  # using geom_smooth to add a regression line with a confidence interval
  geom_smooth(method = "lm", se = TRUE) +
  theme_minimal(base_size = 20)

# saving our model as an object to then print using summary()
model_1 <- lm(feel_trudeau ~ leftright, data = ces_2)
# printing the results of our model using summary()
summary(model_1)

