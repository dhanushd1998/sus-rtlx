
getwd()
setwd('/cloud/project')

#Read the data from csv file
tetris <- read.csv("tetris.csv")

#Check the data initially 
head(tetris)
tail(tetris)

# Summarize the descriptive statistics of raw data
source ('summarystats.R')
summary.stats (tetris$score)

# Use factor() func to treat condition as a factor, that each unique value is a level or condition in a categorical variable
tetris$condition = factor(tetris$condition)

# Check the names of the conditions with the "levels" command. 
levels (tetris$condition)

# Create 2 distinct subsets (audio and video)of the Data frames based on the levels
auditory = subset (tetris$score, tetris$condition=="auditory")
auditory

visual = subset (tetris$score, tetris$condition=="visual")
visual

# Descriptive statistics for both interruption conditions
source ('summarystats.R')
summary.stats (auditory)
summary.stats (visual)

# Plotting Histograms and Box plots to verify normal data distribution and check outliers respectively
hist (auditory, xlab="Tetris Scores", main="Tetris scores for auditory (green) and visual (orange) conditions",xlim=c(0,100), col=rgb(1,.5,0,1/3))
hist (visual,  col=rgb(0,1,0,1/3), add=TRUE, )

# legend() func to describe the visual representation 
legend("topleft",c("Auditory","Visual"),fill=c(rgb(1,.5,0,1/3),rgb(0,1,0,1/3)))

boxplot(tetris$score~tetris$condition, main="boxplot of tetris scores by condition", xlab = "condition", ylab = "Score")

#Assumption tests 

#Shapiro - Wilk's normality test for Audio and Visual interruption conditions
shapiro.test (visual)
shapiro.test (auditory)

#Levene's for Homogeneity of Variance 
install.packages ('car')
library ('car')
leveneTest(tetris$score, tetris$condition, center = median)

# t-test , and can set paired = FALSE if we dont want it to be 
t.test (visual, auditory, paired=FALSE)
tetris.mean = c( mean(visual), mean(auditory) )
tetris.sd = c( sd(visual), sd(auditory) )

# Label the means using names() func
names(tetris.mean) = c("Visual", "Auditory")

# Lets show the error bars
#R-function to calculate the error bars
se.bar = function(x, y, sds, n, upper=sds/sqrt(n), lower=upper, length=0.1,...)
{
  if(length(x) != length(y) | length(y) !=length(lower) | length(lower) != length(upper))
    stop("vectors must be same length")
  
  arrows(x,y+upper, x, y-lower, angle=90, code=3, length=length, ...)
}

# bar plot for different interruption conditions with Tetris game score
tetris_br = barplot (tetris.mean, main = "Graph of Condition Means", xlab= "Interruption Condition", ylab="Tetris Score", ylim=c(0,100),col=c(col=rgb(1,0.5,0,1/3),rgb(0,1,0,1/3)))

# Set Error bar plotting on the bar plot
se.bar(tetris_br,tetris.mean,tetris.sd,32)