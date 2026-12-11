#Load and inspect the dataset
dat = read.table("datasets/penstemon-2.txt", header=T)
str(dat)
head(dat)
summary(dat)

#Check for missing values
colSums(is.na(dat))
#There are no missing values!

#Check the number of plants from each population
table(dat$Pop)
#NR=30 // TH=26 // WF=32

#Calculate the "abortion rate"
dat$ab_rate = dat$aborted / dat$flowers
dat$ab_rate

#Distribution of reproductive success
hist(dat$fitness,
     main = "Distribution of reproductive fitness",
     xlab = "Fitness")

#Distribution of flower abortion rate
hist(dat$ab_rate,
     main = "Distribution of flower abortion rate",
     xlab = "Abortion rate")

#Distribution of floral traits
par(mfrow = c(2, 2))
hist(dat$flwsize, main = "Flower size",
     xlab = "Flower size (mm)")
hist(dat$FlwDate, main = "Flowering date",
     xlab = "Days since 1 January")
hist(dat$openflws, main = "Open flowers",
     xlab = "Number of simultaneous open flowers")
hist(dat$tscent, main = "Floral scent emission",
     xlab = "Total floral scent emission")
par(mfrow = c(1, 1))

#Select explanatory variables and calculate correlations
predictors <- dat[, c("flwsize", "FlwDate",
                            "openflws", "tscent",
                            "ab_rate")]
cor(predictors, method = "pearson")

#Fit a multiple linear regression model
m1 <- lm(fitness ~ flwsize + FlwDate + openflws +
           tscent + ab_rate + Pop,
         data = dat)
summary(m1)
#Diagnostic plots
par(mfrow = c(2, 2))
plot(m1)
par(mfrow = c(1, 1))
#It doesn't adjust well

#Fit a linear model using log-transformed fitness
m2 <- lm(log(fitness) ~ flwsize + FlwDate +
           openflws + tscent + ab_rate + Pop,
         data = dat)
summary(m2)
#Diagnostic plots
par(mfrow = c(2, 2))
plot(m2)
par(mfrow = c(1, 1))
#It adjusts better than m1

#Shapiro-Wilk normality test
shapiro.test(residuals(m2))
#95% confidence intervals
confint(m2)
#Exponentiated coefficients
exp(coef(m2))

#Plotting
library(ggplot2)
library(tidyr)
library(ggh4x)

#Create a matrix with the data we are going to use
floral_data <- pivot_longer(dat,
                            cols = c(flwsize, FlwDate, openflws, tscent),
                            names_to = "Floral_trait",
                            values_to = "Value")

#Floral traits vs fitness plot
ggplot() +
  geom_point(data = floral_data,
             mapping = aes(x = Value, y = fitness, colour = Pop),
             alpha = 0.6) +
  facet_wrap(~Floral_trait,
             scales = "free_x",
             labeller = as_labeller(
               c(flwsize = "Flower size (mm)",
                 FlwDate = "Flowering date (day of the year)",
                 openflws = "Number of open flowers",
                 tscent = "Floral scent emission"))) +
  facetted_pos_scales(x = list(Floral_trait == "FlwDate" ~
        scale_x_continuous(breaks = scales::breaks_pretty(n = 4),
                           labels = function(x) as.integer(x)))) +
  labs(title = "Relationship between floral traits and fitness",
       x = "Floral trait value",
       y = "Fitness",
       colour = "Population") +
  theme(plot.title = element_text(hjust = 0.5, size = 12),
        strip.text = element_text(size = 10),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 10))

ggsave("floral_traits_plot.png", width = 30, height = 15,
       units = "cm", dpi = 300)

#Abortion rate vs fitness plot
ggplot() +
  geom_point(data = dat,
             mapping = aes(x = ab_rate, y = fitness, colour = Pop),
             alpha = 0.6) +
  labs(title = "Relationship between flower abortion rate and fitness",
       x = "Flower abortion rate",
       y = "Fitness",
       colour = "Population") +
  theme(plot.title = element_text(hjust = 0.5))

ggsave("abortion_rate_plot.png", width = 15, height = 10,
       units = "cm", dpi = 300)
