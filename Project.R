# Import libraries needed
library(tidyverse)
library(ggplot2)
library(ggrepel)
library(FactoMineR)

# Import dataset and remove entries with missing values
vgsales <- read.csv("https://gist.githubusercontent.com/jmx147/0d767b3ae7af6614bb70a039902a77fc/raw/420aec3f6d6bc08d6ea430229e1db03ff1f6cda2/vgsales.csv", stringsAsFactors = TRUE)
vgsales <- na.omit(vgsales)

#-------------------------- Pt.1: Linear Regression ---------------------------#

# Manipulate the data so only variables other than Publisher, Other_Sales, and 
# Global_Sales are left. Remove generated entries with missing values as well. 
vgsales.sub <- vgsales[,c(3,4,5,7,8,9)]
vgsales.sub$Year <- as.numeric(levels(vgsales.sub$Year))[vgsales.sub$Year]      # In the original dataset, the type of Year is factor. This line 
                                                                                # converts the type into numeric. 
vgsales.sub <- na.omit(vgsales.sub)

# Final linear regression model for NA_Sales, and its related diagnostic plots
lm_NAsale <- lm(log(NA_Sales+0.01) ~ ., data = vgsales.sub)
summary(lm_NAsale)
plot(lm_NAsale)

# Final linear regression model for EU_Sales, and its related diagnostic plots
lm_EUsale <- lm(log(EU_Sales+0.01) ~ ., data = vgsales.sub)
summary(lm_EUsale)                                                              # In the null model, JP_Sales is not a significant predictor,
                                                                                # so we remove it during variable selection.
lm_EUsale <- lm(log(EU_Sales+0.01) ~ Platform + Year + Genre + NA_Sales, 
                data = vgsales.sub)
summary(lm_EUsale)
plot(lm_EUsale)

# Final linear regression model for JP_Sales, and its related diagnostic plots
lm_JPsale <- lm(log(JP_Sales+0.01) ~ ., data = vgsales.sub)
summary(lm_JPsale)                                                              # In the null model, Year is not a significant predictor, so we 
                                                                                # remove it during variable selection.
lm_JPsale <- lm(log(JP_Sales+0.01) ~ Platform + Genre + NA_Sales + EU_Sales, 
                data = vgsales.sub)
summary(lm_JPsale)
plot(lm_JPsale)


#------------------- Pt.2: Multiple Correspondence Analysis -------------------#

# Manipulate the data to remove rank and name of the games. Remove generated 
# entries with missing values as well.
vgsales.sub2 <- vgsales[,3:10]
vgsales.sub2 <- vgsales.sub2 |> mutate(Year = as.numeric(levels(Year))[Year]) |># In the original dataset, the type of Year is factor. This line 
                                filter(Publisher != "N/A")                      # converts the type into numeric. And since the string "N/A" is
                                                                                # artificially entered in the column of Publishers, na.omit() is
                                                                                # unable to remove these entries. We need to remove them ourselves. 
vgsales.sub2 <- na.omit(vgsales.sub2)

# Create MCA model
vgsales.mca <- MCA(vgsales.sub2, quanti.sup = c(2,5,6,7,8))

# The following is the process to make factor map more analyzable

# Extract the categories each level belongs to and number of levels each 
# category has
cats = apply(vgsales.sub2[c(1,3,4)], 2, function(x) nlevels(as.factor(x)))

# Creating a new data frame containing the coordinates of each level from each 
# category in the factor map. Since it has a nice layout where levels are 
# grouped together by their category, rep() can be used to speed up the process 
# to specify the categories of the levels
mca_vars_df = data.frame(vgsales.mca$var$coord, Variable = rep(names(cats), 
                                                               cats))

# Generate a new MCA factor map, with points color coded by their categories
ggplot(data = mca_vars_df, aes(x = Dim.1, y = Dim.2, 
                               label = rownames(mca_vars_df))) + 
  geom_point(aes(colour = Variable)) + 
  geom_hline(yintercept = 0, colour = "gray70") + 
  geom_vline(xintercept = 0, colour = "gray70") + 
  xlim(-0.3, 0.3) + ylim(-0.3 ,0.3) + 
  geom_text_repel(force = 0.1, box.padding = 0.1)
