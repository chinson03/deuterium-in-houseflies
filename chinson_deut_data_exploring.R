## Deuterium in Flies
## Data exploring for tables
## Charlie Hinson
## Built upon final_deut_script.R
## Scripts have been separated for easier reading
## Finished 18/12/2025

## Libraries, install if needed

library(ggplot2)
library(patchwork)
library(dplyr)
library(readr)
library(survival)
library(survminer)
library(purrr)

## Import data
## Remember to set working directory
read.csv("final_deut.csv", sep = ",", header = TRUE) -> honours_data

## Rename weight to mass

names(honours_data)[names(honours_data) == "Weight"] <- "Mass"
head(honours_data)

## Do not run all code at once, you will get useless data. Run piece by piece and read comments.

## Exploring for table and methods section

## Set Fly ID 145 to Eclosed = N "Did not eclose properly"
honours_data$Eclosed[honours_data$ID == 145] <- "N"
## Count all eclosed = N
table(honours_data$Eclosed) ## 35
## Count all eclosed = Y by PPM
table(honours_data$Eclosed, honours_data$PPM)
## Remove flies that did not eclose from dataset
honours_data <- filter(honours_data, honours_data$Eclosed == "Y")

# Count DBW
table(honours_data$DBW) ## 68 Died by DBW
## Count DBW by treatment
table(honours_data$DBW, honours_data$PPM)

## Chi-squared test for DBW by treatment

dbw_table <- table(honours_data$DBW, honours_data$PPM)
chisq.test(dbw_table)


## Remove flies that were DBW
honours_data <- filter(honours_data, honours_data$DBW == "N")

## Remove 166 (No food) ## ADD TO 100PM MOULD DEATHS
honours_data[honours_data$ID == "166", ]
honours_data <- filter(honours_data, honours_data$Sex != "NO FOOD")
## Count all with survival under 10 days
table(honours_data$Survival < 10, honours_data$PPM)
## List of flies with survival under 10 days (mould deaths)
honours_data[honours_data$Survival < 10, ] ## 5
## Remove flies with survival under 10 days
honours_data <- filter(honours_data, honours_data$Survival >= 10)

## Check all flies unusable for lifespan removed
table(honours_data$Sex)

## Checking frozen flies were not different to fresh
honours_data$Mass <- as.numeric(as.character(honours_data$Mass))
honours_data$Frozen <- as.factor(honours_data$Frozen)
froz_mod <- lm(data = honours_data, formula = Mass ~ Frozen)
summary (froz_mod)


## Cox proportional hazards model, auto removes unsexed/unweighed, n = 405

honours_data$Mass <- as.numeric(as.character(honours_data$Mass))
honours_data$Frozen <- as.factor(honours_data$Frozen)
honours_data$PPM <- as.factor(honours_data$PPM)
honours_data$event <- 1

cox_model <- coxph(
  Surv(Survival, event) ~ PPM + Mass + Sex,
  data = honours_data
)

summary(cox_model)

## Count number of flies per treatment
table(honours_data$PPM, honours_data$Sex)## 10 223 188

## Histogram of survival
ggplot(honours_data, aes(x = Survival)) +
  geom_histogram(binwidth = 5, fill = "lightblue", color = "black") +
  labs(
    title = "Histogram of Lifespan (Days)",
    x = "Days Alive",
    y = "Count"
  ) +
  theme_minimal()

## Lifespan calc
## Overall mean lifespan with standard error
table(honours_data$Valid)
mean(honours_data$Survival)
sd(honours_data$Survival) / sqrt(nrow(honours_data))
honours_data %>%
  group_by(PPM) %>%
  summarise(
    mean_lifespan = mean(Survival),
    se_lifespan = sd(Survival) / sqrt(n()),
    count = n()
  )

## Remove unsexed
honours_data <- filter(honours_data, honours_data$Sex != "")

## Remove males
honours_data_f <- filter(honours_data, honours_data$Sex == "F")
table(honours_data_f$Sex)
## female mean
mean (honours_data_f$Survival)
## female SE
sd(honours_data_f$Survival) / sqrt(nrow(honours_data_f))
## by treatment
honours_data_f %>%
  group_by(PPM) %>%
  summarise(
    mean_lifespan = mean(Survival),
    se_lifespan = sd(Survival) / sqrt(n()),
    count = n()
  )
## min. lifespan per treatment
honours_data_f %>%
  group_by(PPM) %>%
  summarise(
    min_lifespan = min(Survival)
  )
## max lifespan per treatment
honours_data_f %>%
  group_by(PPM) %>%
  summarise(
    max_lifespan = max(Survival)
  )


## Remove females
honours_data_m <- filter(honours_data, honours_data$Sex == "M")
honours_data_m %>%
  group_by(PPM) %>%
  summarise(
    mean_lifespan = mean(Survival),
    se_lifespan = sd(Survival) / sqrt(n()),
    count = n()
  )
## male mean
mean (honours_data_m$Survival)
## male SE
sd(honours_data_m$Survival) / sqrt(nrow(honours_data_m))
## by treatment
honours_data_m %>%
  group_by(PPM) %>%
  summarise(
    mean_lifespan = mean(Survival),
    se_lifespan = sd(Survival) / sqrt(n()),
    count = n()
  )
## min. lifespan per treatment
honours_data_m %>%
  group_by(PPM) %>%
  summarise(
    min_lifespan = min(Survival)
  )
## max lifespan per treatment
honours_data_m %>%
  group_by(PPM) %>%
  summarise(
    max_lifespan = max(Survival)
  )

## Linear model investigating mass
## Removing blank masses
honours_data <- filter(honours_data, honours_data$Mass != "")
honours_data$Mass <- as.numeric(as.character(honours_data$Mass))
lm_mass <- lm(data = honours_data, formula = Mass ~ PPM + Sex)
summary(lm_mass)              
