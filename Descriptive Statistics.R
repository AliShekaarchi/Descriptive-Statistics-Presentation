### Frequency table and Weighted mean 
data <- rnorm(60) 

# Use the Rice rule to determine the number of bins
n <- length(data) 
k <- ceiling(2 * n^(1/3)) 

# Create frequency table
breaks <- seq(min(data), max(data), length.out = k + 1) 
table <- table(cut(data, breaks = breaks, include.lowest = TRUE))
freq <- prop.table(table)
percent <- freq * 100 

# Calculate cumulative percentage of frequencies
cumulative_percent <- cumsum(percent)

# Construct and display frequency table
frequency_table <- data.frame(
  Class = names(table),
  Frequency = as.vector(table),
  Relative_Frequency = round(freq, 3),
  Percent_Relative_Frequency = round(percent, 2),
  Cumulative_Percent = round(cumulative_percent, 2)
)
frequency_table
# Plot the histogram
hist(data, breaks=breaks, main="Histogram of Random Data", xlab="Values",
     col="lightblue", border = "black")

### Statistical Indicators
Age <- c(56,34,67,33,25,28)
Weight <- c(78,67,56,44,56,89)
Height <- c(165,171,167,167,166,181)
Bmi <- data.frame(Age,Weight,Height)
Bmi
library(psych)
library(statip)

# Measures of Central Tendency
mean(Age)
geometric.mean(Age)
harmonic.mean(Age)
median(Age)

# Measures of Dispersion
max(Age)
min(Age)
range(Age)
library(DescTools)
cv(Age)
sd(Age)
var(Age)

# Positional Measures
quantile(Age)

# Measures of Dispersion
library(moments)
skewness(Height)
kurtosis(Height)

# row wise sum up of dataframe using apply function
apply(Bmi,1,sum)
# coulumn wise sum up of dataframe using apply function
apply(Bmi,2,sum)
# coulumn wise mean of dataframe using apply function
apply(Bmi,2,mean)
# sapply function
sapply(Bmi,mean)

Age <- c(56,34,67,33,25,28)
Weight <- c(78,67,56,44,56,89)
Height <- c(165,171,167,167,166,181)
Gender <- c("Male","Male","Female","Male","Female","Female")
Locality <- c("Tehran","Tehran","Tabriz","Tabriz","Tabriz","Tehran")
Bmi <- data.frame(Age,Weight,Height,Gender,Locality)
Bmi
# mean Height by gender
tapply(Height,Gender,mean)
# calculating aggregate mean of Height by gender 
aggregate(Height~Gender, FUN = mean)
# calculating aggregate mean of Height by gender and locality
aggregate(Height~Gender+Locality, FUN = mean)
# summary 
summary(Bmi)
library(psych)
describe(Bmi)
describeBy(Bmi,Gender)
# one dimension frequency table
mtcars
help("mtcars")
attach(mtcars)
table(am)
### mode
table(mtcars$cyl)
library(statip)
mfv(mtcars$cyl)

# two dimension frequency table
# ftable function displays data in a more compact
ftable(am,vs)
table(am,vs)
# contingency in table for three or more varibales
ftable(gear,vs,am)
table(gear,vs,am)
# addmargins in function displays rows and columns total 
addmargins(table(gear,vs,am))
# creating table from count data
xtabs(mpg~vs+am, mtcars)
library(stargazer)
stargazer(mtcars, type="text", title="descriptive statistics",
          digits=1, out="table.txt")
stargazer(mtcars, type="text", title="descriptive statistics",
          digits=1, out="table.txt", flip=TRUE)

### summary tools
library(summarytools)
Age <- c(56,34,67,33,25,28)
Weight <- c(78,67,56,44,56,89)
Height <- c(165,171,167,167,166,181)
Gender <- c("Male","Male","Female","Male","Female","Female")
Locality <- c("Tehran","Tehran","Tabriz","Tabriz","Tabriz","Tehran")
Bmi <- data.frame(Age,Weight,Height,Gender,Locality)
Bmi
summarytools::descr(Bmi)
summarytools::freq(Gender)
summarytools::ctable(Gender, Locality)
summarytools::ctable(Gender, Locality, prop="c")
summarytools::ctable(Gender, Locality, prop="r")
# summary of the dataframe
summarytools::dfSummary(Bmi)

summarytools::dfSummary(mtcars)
install.packages("table1")
library(table1)
table1::table1(~Age+Height+Weight|Gender, data=Bmi)


### visualization
install.packages("readr")
library(readr)
surveydata <-read.csv("C:/Users/surface/Downloads/EmployeeSurveyExample.csv")
install.packages("lessR")
library(lessR)

# Bar Chart
BarChart(JobSat1, data=surveydata)
BarChart(JobSat1, data=surveydata, by1=Location)
BarChart(JobSat1, data=surveydata, by=Location)

# Pie Chart
PieChart(Gender, data=surveydata)
categories <- c("Category A", "Category B", "Category C", "Category D", "Category E", 
                "Category F", "Category G", "Category H", "Category I", "Category J")
values <- c(10, 20, 15, 25, 30, 18, 22, 27, 12, 8)
pie(values, labels = categories, main = "Pie Chart Example", col = rainbow(length(values)))

# Box Plot
boxplot(surveydata$Tenure_Yrs, main = "Boxplot Example", ylab = "Values", col = "lightblue")
boxplot(Tenure_Yrs ~ Gender, data = surveydata, 
        main = "Tenure Years by Gender", 
        xlab = "Gender", ylab = "Tenure (Years)", 
        col = c("lightblue", "pink"))

### continious variables: interval or ratio measurement scales

# Histogram
hist(surveydata$Tenure_Yrs)

# Violon Plot
Plot(Tenure_Yrs, data=surveydata)
Plot(Tenure_Yrs, data=surveydata, by1=Location)