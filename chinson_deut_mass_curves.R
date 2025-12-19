## Deuterium in flies
## Mass analyses and graphs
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

## Convert to factors
honours_data$Mass <- as.numeric(as.character(honours_data$Mass))
honours_data$Frozen <- as.factor(honours_data$Frozen)
honours_data$PPM <- as.factor(honours_data$PPM)

## Remove blank sexes
honours_data <- filter(honours_data, honours_data$Sex != "")

## Sex curve

honours_data$event <- 1

surv_object <- Surv(time = honours_data$Survival, event = honours_data$event)
fitsex <- survfit(surv_object ~ Sex, data = honours_data)
names(fitsex$strata) <- gsub("Sex=", "", names(fitsex$strata))

sex_curve <- ggsurvplot(fitsex, data = honours_data_mass, pval = TRUE, conf.int = FALSE,
                        risk.table = FALSE, 
                        ggtheme = theme_minimal(),
                        palette = "Dark2",
                        xlab = "Days Alive",
                        ylab = "Survival Probability",
                        legend.title = "Sex",
                        title = expression("C) Kaplan-Meier Survival Analysis of " * italic("Musca domestica") * " by Sex"))$plot+
  scale_color_manual(values = c("F" = "#009E73", "M" = "#D55E00"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5), panel.grid = element_blank(),
        text = element_text(family = "Liberation Serif", size = 13))

sex_curve

## Removing blank masses
honours_data <- filter(honours_data, honours_data$Mass != "")

## Sex by mass boxplot
sex_box <- ggplot(honours_data)+
  geom_boxplot(color = "black", aes(x = Sex, y = Mass, fill = Sex), alpha = 0.5, width = 0.3, staplewidth = 0.5, size = 0.4)+
  labs(
    x = "Sex",
    y = "Mass (mg)",
    title = expression("B) Mass of "* italic("Musca domestica") *" by Sex"))+
  scale_fill_manual(values = c("F" = "#009E73", "M" = "#D55E00"))+
  theme_bw()+
  theme(axis.text.x = element_text(hjust = 0.5), panel.grid = element_blank(), legend.position = "none",
        text = element_text(family = "Liberation Serif", size = 13))

sex_box

## Making ppm mass boxplot
honours_data$PPM <- factor(honours_data$PPM,
                           levels = c(25, 50, 100, 150, 250, 500, 1000),
                           labels = c("25", "50", "100", "150", "250", "500", "1000"))

mass_box <- ggplot(honours_data)+
  geom_boxplot( color = "black", aes(x = PPM, y = Mass, fill = PPM), alpha = 0.8, width = 0.3, staplewidth = 0.5, size = 0.4)+
  labs(
    x = "Deuterium in diet (PPM)",
    y = "Mass (mg)",
    title = expression("A) Mass of "* italic("Musca domestica") *" by Deuterium in PPM"))+
  scale_fill_manual(
    values = c(
      "25"   = "#0D47A1", 
      "50"   = "#2196F3", 
      "100"  = "#BBDEFB", 
      "150"  = "#FFFFFF", 
      "250"  = "#FFCDD2",
      "500"  = "#F44336", 
      "1000" = "#B71C1C"
    )
  )+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank(), legend.position = "none",
        text = element_text(family = "Liberation Serif", size = 13))

mass_box

## Making mass mortality curve with sex curve overlayed

## Mass data prep

honours_data_mass <- honours_data

surv_object <- Surv(time = honours_data$Survival, event = honours_data$event)

fit <- survfit(surv_object ~ PPM, data = honours_data)

strata_names <- names(fit$strata)
strata_labels <- sub("PPM=", "", strata_names)
cox_mass <- coxph(surv_object ~ Mass, data = honours_data_mass)

summary(cox_mass)

mass_seq <- seq(min(honours_data_mass$Mass), max(honours_data_mass$Mass), length.out = 100)

sf_list <- map(mass_seq, ~ survfit(cox_mass, newdata = data.frame(Mass = .x)))

surv_df <- map2_df(sf_list, mass_seq, function(sf, m) {
  data.frame(
    time = sf$time,
    surv = sf$surv,
    Mass = m
  )
})

## Plotting

mass_curve <- ggplot(surv_df, aes(x = time, y = surv, group = Mass, colour = Mass)) +
  geom_step(alpha = 0.5) +
  scale_colour_viridis_c(option = "plasma") +
  labs(
    x = "Days Alive",
    y = "Survival Probability",
    colour = "Mass (mg)",
    title = expression("D) Gradient Cox Analysis of "* italic("Musca domestica") *" by Mass")
  ) +
  theme_minimal() +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.grid = element_blank(),
    text = element_text(family = "Liberation Serif", size = 13)
  )

mass_curve
mass_figs <- (mass_box + sex_box) / (sex_curve + mass_curve)
mass_figs

ggsave("results/mass_fig.png", mass_figs, width = 15, height = 10, units = "in")
