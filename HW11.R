#add a two-level categorical x value and simulate sufficient data (100 obs total, split btwn the two levels)
#use this to estimate the parameters of an ancova model
library(tidyverse)
#gravel vs. sand for DOC and NO3?
####----------------- treatment 1--------------------------------####
#simulate linear model for night
#stream DOC btwn 3 and 25 mg/L
#stream NO3 btwn 2-6 and 1-2
# do the same for day (diff means)
#combine into a df
# Set parameters for gravel river
set.seed(123)          # For reproducibility
n <- 100               # Number of observations
beta0 <- 0.0           # Intercept
beta1 <- 0.2           # Slope
sigma <- 0.2           # Standard deviation of noise

# Simulate x values
DOC_1 <- runif(n, min = 3, max = 25)  # Uniformly distributed between 0 and 10

# Simulate y values based on the model y = beta0 + beta1*x + error
error <- rnorm(n, mean = 0, sd = sigma)
NO3_1 <- beta0 + beta1 * DOC_1 + error

# Combine into a data frame
gravel <- data.frame(x= DOC_1, y= NO3_1)
gravel$riverbed<- c("gravel")
# View first few rows
head(gravel)

# Check that the regression recovers the parameters
model <- lm(y ~ x, data = gravel)
summary(model)

# set parameters for sand river
set.seed(123)          # For reproducibility
n <- 100               # Number of observations
beta0 <- 0.0           # Intercept
beta1 <- 0.8           # Slope
sigma <- 0.5           # Standard deviation of noise

# Simulate x values
DOC_2 <- runif(n, min = 3, max = 12)  # Uniformly distributed between 0 and 10

# Simulate y values based on the model y = beta0 + beta1*x + error
error <- rnorm(n, mean = 0, sd = sigma)
NO3_2 <- beta0 + beta1 * DOC_2 + error

# Combine into a data frame
sand <- data.frame(x= DOC_2, y= NO3_2)

# View first few rows
head(sand)

sand$riverbed<- c("sand")
# Check that the regression recovers the parameters
model_2 <- lm(NO3_2 ~ DOC_2, data = sand)
summary(model_2)

# now combining the two dataframes into one
data<- rbind(sand, gravel)
hw11_data<- data %>% rename(DOC= x, NO3= y)
# now exporting to a csv for sharing
write.csv(hw11_data, "data_hw11.csv", row.names = FALSE)

##now looking at Samantha's data-----------------####

####-------- Objective 2, part a----------------------------------------####
obj2_data<- read.csv("DOM_conc_abs_data.csv") #reading it into a data frame



##--------------- part b-------------------------------------------------####
"Scenario: Water entering a drinking water treatment plant was sampled from 
tributaries surrounded by agricultural and urban watersheds. 
DOM concentration(mg/L C) and the UV absorbance at 254 nm (A254) was measured 
to estimate DOM aromaticity. This looks to determine whether land-use influences 
DOM aromaticity (how absorbance scales with concentration before treatment 
and if these differences will influence water quality). "

"Ecological question: Does DOM absorbance increase with DOM concentration in the 
same way for agricultural and urban tributaries supplying the 
drinking water treatment plant?"

#investigating Samantha's data to determine coefficients and whether the
#interaction is significant. pg 270-272 in Faraway

#tried to code this with a pipe, but it wasn't working
lm_obj2= lm(obj2_data$A254 ~ obj2_data$DOM_conc + obj2_data$Watershed +
                obj2_data$DOM_conc:obj2_data$Watershed,obj2_data$urban)

summary(lm_obj2)

#in ag watersheds, the slope of A254 and DOM is 0.102
#in urban watersheds, the slope is 0.102 + 0.103= 0.205
# the interaction with urban and ag is significant p= 0.047

model.matrix(lm_obj2) #the book did this. last column is multiplication of
# the slope and the group (1 or 0)

# Make sure Watershed is a factor since it contains the two groups/treatments
obj2_data$Watershed <- factor(obj2_data$Watershed)

ggplot(obj2_data, aes(x = DOM_conc, y = A254, color = Watershed)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Interaction Between DOM Concentration and Watershed Type",
       x = "DOM Concentration",
       y = "DOM Absorbance (A254)", #aromaticity
       color = "Watershed Type") + #agricultural vs. urban
  theme_bw()

#when plotted, we can see the slopes are quite different and that watershed type matters
#I am not reducing the model down since removing the interaction term doesn't make sense 
# when it is statistically significant.

##------------------ part c-----------------------------------------------####

" The ecological question was: Does DOM absorbance increase with DOM 
concentration in the same way for agricultural and urban tributaries 
supplying the drinking water treatment plant?"

"Based on my analysis, we can support the alternate hypothesis that DOM 
absorbance increases differntly in agricultural vs. urban tributaries. The interaction
with the relationship between DOM absorbance (A254) and DOM concentration vs. watershed
type was significant (p= 0.047). In urban watersheds the slope of DOM absorbance
to DOM concentration is 0.205 compared to 0.102 in agricultural watersheds."

##---------------- part d--------------------------------------------------####

"My parameter estimates for slope are very close to the slopes Samantha used to simulate
the data: the actual slope used to simulate data for urban watersheds was 0.20 and
I got 0.205. The actual slope for agricultural was 0.12 and I got 0.102. These values
changed a bit when fitted due to the standard deviation. 
My values matched perfectly with the fitted model."
