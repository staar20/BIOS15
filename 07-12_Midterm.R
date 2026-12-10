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