
#######################Import libraries#############################
if (!require(ggplot2)) install.packages("ggplot2")
if (!require(tidyr)) install.packages("tidyr")
if (!require(patchwork)) install.packages("patchwork")
install.packages("dplyr")
install.packages("VIM")
install.packages("e1071")


library(ggplot2)
library(tidyr)
library(patchwork)
library(dplyr)
library(VIM)
library(e1071)

#######################Exploratory data analysis#############################
data2011=read.table(file=file.choose(),header=T,sep=",",dec=".")
data2012=read.table(file=file.choose(),header=T,sep=",",dec=".")
data2013=read.table(file=file.choose(),header=T,sep=",",dec=".")
data2014=read.table(file=file.choose(),header=T,sep=",",dec=".")
data2015=read.table(file=file.choose(),header=T,sep=",",dec=".")


fulldata=rbind(data2011, data2012, data2013, data2014, data2015)
fulldata

############################Data Exploration (EDA) ##################################

summary(fulldata)
# we notice that there are 11 variables in our dataset 

str(fulldata)
#we don't have categorical variables only numerical variables 

#Distribution of quantitative variables using histograms

analyze_quantitative_variables <- function(data, quantitative_vars) {
  plots_list <- list()

  for (var in quantitative_vars) {
    is_continuous <- length(unique(data[[var]])) > 10
    if (is_continuous) {
      plot <- ggplot(data, aes_string(x = var)) +
        geom_histogram(binwidth = 1, fill = "skyblue", color = "black", alpha = 0.7) +
        labs(title = paste("Histogram of", var), x = var, y = "Frequency") +
        theme_minimal()
    } else {
      plot <- ggplot(data, aes_string(x = var)) +
        geom_bar(fill = "skyblue", color = "black", alpha = 0.7) +
        labs(title = paste("Bar Plot of", var), x = var, y = "Count") +
        theme_minimal()
    }
    plots_list[[var]] <- plot
  }

  multiplot_quantitative <- patchwork::wrap_plots(plots_list, ncol = 2)
  print(multiplot_quantitative)
}

analyze_quantitative_variables(fulldata, numeric_vars)


############################Data preparation##################################

missing_percentage <- colSums(is.na(fulldata)) / nrow(fulldata) * 100
print(missing_percentage)
# Detect and visualize missing values using VIM
aggr_plot <- aggr(fulldata, col=c('navyblue','red'), numbers=TRUE, sortVars=TRUE, labels=names(df), cex.axis=.7, gap=3, ylab=c("Histogram of missing data","Pattern"))

# Detect and visualize missing values using naniar
gg_miss_var(fulldata)

# Boxplot after outliers removal
boxplot(fulldata, main = "Box Plots of Numeric Variables")

#we notice no missing values

# Detect outliers in our dataset, display the lower and upper bounds with all the outliers, and replace outlier
# Arrange layout for boxplots in the same window

par(mfrow = c(4, 3))
for (variable in names(fulldata)) {
  if (is.numeric(fulldata[[variable]])) {
    # Calculate IQR and bounds
    Q1 <- quantile(fulldata[[variable]], 0.25, na.rm = TRUE)
    Q3 <- quantile(fulldata[[variable]], 0.75, na.rm = TRUE)
    IQR <- Q3 - Q1
    lower_bound <- Q1 - 1.5 * IQR
    upper_bound <- Q3 + 1.5 * IQR
    
    # Identify outliers
    outliers <- fulldata[[variable]] < lower_bound | fulldata[[variable]] > upper_bound
    outliers_values <- fulldata[[variable]][outliers]
    
    # Print bounds and outliers to console
    print(paste("Variable:", variable))
    print(paste("Lower bound:", round(lower_bound, 2)))
    print(paste("Upper bound:", round(upper_bound, 2)))
    print(paste("Outliers:", toString(round(outliers_values, 2))))
    
    # Replace outliers with NA
    fulldata[[variable]][outliers] <- NA
    
    # Plot the boxplot
    boxplot(fulldata[[variable]], 
            main = paste("Boxplot of", variable), 
            horizontal = TRUE, 
            col = "lightblue", 
            xlab = variable)
  }
}
# Reset layout to default
par(mfrow = c(1, 1))

# Boxplot after outliers removal
boxplot(fulldata, main = "Box Plots of Numeric Variables")
# Justification: Outliers are replaced with NA to prevent distortion in imputation 

#missing values after replacing outilers by NA 

total_missing <- sum(is.na(fulldata))
total_elements <- nrow(fulldata) * ncol(fulldata)
missing_percentage <- (total_missing / total_elements) * 100
print(missing_percentage)

#in fact we have more than 5% missing values so we proceed with the imputation 

# Impute missing values using kNN
fulldata <- kNN(fulldata, k = 5)

#missing values after replacing outilers by NA 
missing_percentage <- colSums(is.na(fulldata)) / nrow(fulldata) * 100
print(missing_percentage)

#  Normalization

# Identify numeric columns 
numeric_columns <- names(fulldata)[sapply(fulldata, is.numeric)]

normalized_data <- fulldata %>%
  mutate(across(all_of(numeric_columns), ~ (. - min(.)) / (max(.) - min(.))))

############################Test normality##################################

#we cannot proceed with shapiro.test as the size of our sample is between [ 3,5000] so we have to use the skewness and kurtosis 
# Loop through each variable and calculate skewness, kurtosis, and Jarque-Bera test
variables <- colnames(normalized_data)
# Create a data frame to store results
results <- data.frame(Variable = variables, Skewness = NA, Kurtosis = NA, JB_Statistic = NA, JB_p_Value = NA)

for (var in variables) {
  # Calculate skewness
  skew <- skewness(normalized_data[[var]], na.rm = TRUE)
  # Calculate kurtosis
  kurt <- kurtosis(normalized_data[[var]], na.rm = TRUE)
  # Calculate Jarque-Bera test
  jb_test <- jarque.bera.test(normalized_data[[var]])
  
  # Store the results in the data frame
  results$Skewness[results$Variable == var] <- skew
  results$Kurtosis[results$Variable == var] <- kurt
  results$JB_Statistic[results$Variable == var] <- jb_test$statistic
  results$JB_p_Value[results$Variable == var] <- jb_test$p.value
}
print(results)

# Create histograms with normal and density curves for each numeric variable
numeric_columns <- sapply(normalized_data, is.numeric)  
numeric_vars <- names(normalized_data)[numeric_columns]

# Set up a grid layout
par(mfrow = c(3, 4))  # Adjust rows and columns as needed (3 rows x 4 columns in this example)
par(mar = c(4, 4, 2, 1))  # Adjust margins for better spacing

# Create histograms for each numeric variable
for (var in numeric_vars) {
  # Print the variable being plotted
  print(paste("Generating histogram for:", var))
  
  # Extract the column data
  data <- normalized_data[[var]]
  
  # Generate the histogram with density and normal curve
  hist(data, 
       prob = TRUE,  # Scale to density
       main = paste("Histogram of", var), 
       xlab = var, 
       col = "skyblue", 
       border = "black", 
       breaks = 30)
  
  # Overlay a normal distribution curve
  curve(dnorm(x, mean = mean(data, na.rm = TRUE), sd = sd(data, na.rm = TRUE)), 
        col = "red", 
        lwd = 2, 
        add = TRUE)
  
  # Add a density curve
  lines(density(data, na.rm = TRUE), 
        col = "blue", 
        lwd = 2)
}

# Reset plotting layout
par(mfrow = c(1, 1))

# from these histograms , we can deduce that AFDP, AP and NOX follow the normal distribution 
# whereas all the others don't follow normal distribution
#so we proceed with test variance and test mean for  (AFDP, AP and NOX) 

#divide the data into normal dist and non normal and put them into two separate data frames


################# Parametric test : Test variances + means #####################
# separate normal and non-normal variables 

# Separate features

normal_vars <- c( "AFDP", "AP")
# Separate target variables 
target_vars <- c("NOX", "CO")
non_normal_vars <- c("CDP", "TEY", "TAT", "TIT", "GTEP", "AT", "AH")


normal_data <- normalized_data[, normal_vars]
non_normal_data <- normalized_data[, non_normal_vars]

#Study the correlation between the variables 
#Null Hypothesis (H0): The variances of the two variables are equal.
#Alternative Hypothesis (H1): The variances of the two variables are not equal.

# compare the variances between AP and AFDP in normal_data

var.test(normal_data$AP, normal_data$AFDP)
#p-value <  1.122e-10 => we accept H1=> the variances are not equal 
# Correlation matrix for normal data 
cor_normal <- cor(normal_data, use = "complete.obs", method = "pearson")
print("Pearson Correlation for Normal Data:")
print(cor_normal)

# Correlation matrix for non-normal data 
cor_non_normal <- cor(non_normal_data, use = "complete.obs", method = "pearson")
print("Pearson Correlation for ,non-Normal Data:")
print(cor_non_normal )

#we then deduce that no correlation between variables in the normally distributed dataset.
 
# in fact , we found that the variances are different ==> AP and AFDP don't contain the same information ==> so they are independent 

==> the variables "CDP", "TEY", "TAT", "TIT", "GTEP", "AT", "AH" don't follow the normal distribution so we perform non-parametric test 


################Simple Linear Regression #####################

#the first hypothesis which is the normality is not verified 
#so we can't perform regression on non-normal distributed variables 

################# non - Parametric test #####################

# we used the non - Parametric test because of the Absence of the conditions for a parametric hypothesis test:
 #✖ The variable measured in a sample follows a "Normal".

# we use Test k > 2 independent samples Kruskall-Wallis test

# Loop through each pair of variables and perform Kruskal-Wallis test
for (i in 1:(length(non_normal_vars) - 1)) {
  for (j in (i + 1):length(non_normal_vars)) {
    var1 <- non_normal_vars[i]
    var2 <- non_normal_vars[j]
    
    # Perform Kruskal-Wallis test
    kruskal_test_result <- kruskal.test(normalized_data[[var1]] ~ normalized_data[[var2]])
    
    # Print the result
    cat("\nKruskal-Wallis Test for", var1, "and", var2, ":\n")
    print(kruskal_test_result)
  }
}


# ==> p_value of TEY and AH > 0.05 ==> so they don't influence the target variables Y= (NOX ,CO) 

#################Multiple Linear Regression #####################

#Multiple linear regression model
target_vars <- c("NOX")
# Construct the formula dynamically for lm
formula <- as.formula(paste(paste(target_vars, collapse = " + "), "~ AFDP + AP"))

# Fit the model
model <- lm(formula, data = normalized_data)

# Print the model summary
summary(model)

# according to the significance code the targets won't be influenced by the addition of new information 

################# Correlation  ##################### 

# Calculate Spearman correlation for target variables and normal_vars

for (target_var in target_vars) {
  for (non_normal_var in non_normal_vars) {
    # Extract the target and non-normal variable data
    target_data <- normalized_data[[target_var]]
    non_normal_data <- normalized_data[[non_normal_var]]
    
    # Calculate Spearman's correlation
    spearman_cor <- cor(target_data, non_normal_data, method = "spearman")
    print(paste("Spearman correlation between", target_var, "and", non_normal_var, ":", spearman_cor))
    
    # Perform the Spearman correlation test
    spearman_test <- cor.test(target_data, non_normal_data, method = "spearman")
    print(spearman_test)
  }
}

for (target_var in target_vars) {
  for (normal_var in normal_vars) {
    # Extract the target and normal variable data
    target_data <- normalized_data[[target_var]]
    normal_data <- normalized_data[[normal_var]]
    
    # Calculate Spearman's correlation
    spearman_cor <- cor(target_data,normal_data, method = "spearman")
    print(paste("Spearman correlation between", target_var, "and", normal_var, ":", spearman_cor))
    
    # Perform the Spearman correlation test
    spearman_test <- cor.test(target_data, normal_data, method = "spearman")
    print(spearman_test)
  }
} 
# we can deduce that all of them are correlated except NOX and TEY 
#H0: r=0 
#H1: r!=0 



##################################Deployment##################################

install.packages("plumber")
saveRDS(model, file = "C:/Users/HP/Documents/linear_model.rds")
function(AFDP, AP) {
    # Convert inputs to numeric
    AFDP <- as.numeric(AFDP)
    AP <- as.numeric(AP)

    # Create a dataframe with the inputs
    input_data <- data.frame(AFDP = AFDP, AP = AP)

    # Predict NOX using the model
    prediction <- predict(model, newdata = input_data)

    # Return the prediction
    list(
        AFDP = AFDP,
        AP = AP,
        NOX_Prediction = prediction
    )
}
library(plumber)
pr <- plumb("C:/Users/HP/Documents/api.R")
pr$run(host = "0.0.0.0", port = 8000)





