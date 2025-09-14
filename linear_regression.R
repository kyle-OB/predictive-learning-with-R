#Linear Regression
# Load the data
data <- read.csv("C:/Users/kokky/Downloads/Global_Cybersecurity_Threats_2015-2024.csv")

# View structure and summary
summary(data)
str(data)

# Data Pre-processing
# Convert categorical variables to factors
data$Security.Vulnerability.Type <- as.factor(data$Security.Vulnerability.Type)
data$Defense.Mechanism.Used <- as.factor(data$Defense.Mechanism.Used)
data$Attack.Type <- as.factor(data$Attack.Type)

# Identify numeric predictors (excluding target)
numeric_vars <- sapply(data, is.numeric)
numeric_vars["Financial.Loss..in.Million..."] <- FALSE  # Do not scale target

# Split into training and test sets
set.seed(1)
sample_index <- sample(1:nrow(data), 0.8 * nrow(data))
train_data <- data[sample_index, ]
test_data <- data[-sample_index, ]

# Get means and sds from training set
means <- sapply(train_data[numeric_vars], mean)
sds <- sapply(train_data[numeric_vars], sd)

# Normalize numeric variables in train and test
train_data[numeric_vars] <- scale(train_data[numeric_vars], center = means, scale = sds)
test_data[numeric_vars] <- scale(test_data[numeric_vars], center = means, scale = sds)

# Fit linear model on training set
lm.fit <- lm(Financial.Loss..in.Million... ~ Incident.Resolution.Time..in.Hours. * 
               Number.of.Affected.Users * 
               Security.Vulnerability.Type * 
               Defense.Mechanism.Used * 
               Attack.Type, data = train_data)


# Predict on test data
predictions <- predict(lm.fit, newdata = test_data)

# Actual values
actuals <- test_data$Financial.Loss..in.Million...


# Plot actual vs predicted
plot(actuals, predictions, main = "Actual vs Predicted Financial Loss",
     xlab = "Actual Financial Loss", ylab = "Predicted Financial Loss",
     pch = 19, col = "blue")
abline(0, 1, col = "red")

# Summary of the model
summary(lm.fit)

# Diagnostic plots
plot(lm.fit)
