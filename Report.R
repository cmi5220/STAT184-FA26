
# Matcha Search Interest and Household Income
# Research Question:
# Is household income associated with Google search interest in matcha?

 
income <- read.csv("~/Downloads/raw_data.csv",
                   skip = 2, header = TRUE)

matcha <- read.csv("~/Downloads/geoMap.csv",
                   skip = 2, header = TRUE)
 

income <- income[-1, ]
names(income) <- c("State", "Income")

income$Income <- as.numeric(
  gsub("[$,]", "", income$Income)
)

 
names(matcha) <- c("State", "MatchaInterest")

matcha$MatchaInterest <- as.numeric(
  matcha$MatchaInterest
)

 
income <- income[income$State != "United States", ]

data <- merge(matcha, income, by = "State")

# Display combined data
print(data)

 
summary(data)
 
correlation <- cor(data$Income, data$MatchaInterest)

print(correlation)

 
plot(data$Income, data$MatchaInterest,
     main = "Household Income and Matcha Search Interest",
     xlab = "Median Household Income ($)",
     ylab = "Google Search Interest",
     pch = 19)

 

model <- lm(MatchaInterest ~ Income, data = data)

# Add regression line
abline(model, col = "red", lwd = 2)

# Show regression results
summary(model)

 
nrow(data)
 

write.csv(data, "matcha_income_combined.csv",
          row.names = FALSE)

