## Deuterium in Flies
## Making mortality curves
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

## Data cleaning
## Rename weight to mass
names(honours_data)[names(honours_data) == "Weight"] <- "Mass"
## Set Fly ID 145 to Eclosed = N "Did not eclose properly"
honours_data$Eclosed[honours_data$ID == 145] <- "N"
## Remove flies that did not eclose from dataset
honours_data <- filter(honours_data, honours_data$Eclosed == "Y")
## Remove flies that were DBW
honours_data <- filter(honours_data, honours_data$DBW == "N")
## Remove 166 (No food)
honours_data <- filter(honours_data, honours_data$Sex != "NO FOOD")
## Remove flies with survival under 10 days
honours_data <- filter(honours_data, honours_data$Survival >= 10)

## Check all flies unusable for lifespan removed
table(honours_data$Sex) ## 10 223 186 n = 416

## Making mortality curves
honours_data$event <- 1

## Overall Kaplan-Meier survival curves
surv_object <- Surv(time = honours_data$Survival, event = honours_data$event)

fit <- survfit(surv_object ~ PPM, data = honours_data)

strata_names <- names(fit$strata)
strata_labels <- sub("PPM=", "", strata_names)

deut_curve <- ggsurvplot(fit, data = honours_data, pval = TRUE, conf.int = FALSE,
                         risk.table = FALSE, 
                         ggtheme = theme_minimal(),
                         legend.labs = strata_labels,
                         palette = "Dark2",
                         xlab = "Days Alive",
                         ylab = "Survival Probability",
                         legend.title = "Deuterium (PPM)",
                         title = expression("A) Kaplan-Meier Survival of " * italic("Musca domestica") * " by Deuterium in PPM"))$plot+
  scale_color_viridis_d(option = "turbo") +
  theme_bw()+
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5), panel.grid = element_blank(),
        text = element_text(family = "Liberation Serif", size = 13))

deut_curve

## Remove unsexed
honours_data <- filter(honours_data, honours_data$Sex != "")


## Males only
## Remove females and blanks
honours_data_m <- filter(honours_data, honours_data$Sex == "M")

surv_object <- Surv(time = honours_data_m$Survival, event = honours_data_m$event)

fit <- survfit(surv_object ~ PPM, data = honours_data_m)

strata_names <- names(fit$strata)
strata_labels <- sub("PPM=", "", strata_names)

deut_curve_m <- ggsurvplot(fit, data = honours_data_m, pval = TRUE, conf.int = FALSE,
                         risk.table = FALSE, 
                         ggtheme = theme_minimal(),
                         legend.labs = strata_labels,
                         palette = "Dark2",
                         xlab = "Days Alive",
                         ylab = "Survival Probability",
                         legend.title = "Deuterium (PPM)",
                         title = expression("B) Kaplan-Meier Survival of Male " * italic("Musca domestica") * " by Deuterium in PPM"))$plot+
  scale_color_viridis_d(option = "turbo") +
  theme_bw()+
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5), panel.grid = element_blank(),
        text = element_text(family = "Liberation Serif", size = 13))

deut_curve_m


## Females only
## Remove males and blanks
honours_data_f <- filter(honours_data, honours_data$Sex == "F")

surv_object <- Surv(time = honours_data_f$Survival, event = honours_data_f$event)

fit <- survfit(surv_object ~ PPM, data = honours_data_f)

strata_names <- names(fit$strata)
strata_labels <- sub("PPM=", "", strata_names)

deut_curve_f <- ggsurvplot(fit, data = honours_data_f, pval = TRUE, conf.int = FALSE,
                           risk.table = FALSE, 
                           ggtheme = theme_minimal(),
                           legend.labs = strata_labels,
                           palette = "Dark2",
                           xlab = "Days Alive",
                           ylab = "Survival Probability",
                           legend.title = "Deuterium (PPM)",
                           title = expression("B) Kaplan-Meier Survival of Female " * italic("Musca domestica") * " by Deuterium in PPM"))$plot+
  scale_color_viridis_d(option = "turbo") +
  theme_bw()+
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5), panel.grid = element_blank(),
        text = element_text(family = "Liberation Serif", size = 13))

deut_curve_f

curves <- deut_curve / (deut_curve_m + deut_curve_f)

curves

ggsave("results/honours_curves.png", curves, width = 15, height = 10, units = "in", dpi = 300)
