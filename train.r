# Install packages if not already installed
# install.packages("readxl")

# Load library
library(readxl)

# ===================== STEP 1: LOAD DATA =====================
# 👉 CHANGE ONLY THIS PATH
file_path <- "C:/Users/DSF20/OneDrive/Desktop/r project/Cleaned_NSUT.xlsx"

data <- read_excel(file_path)

# ===================== STEP 2: CLEAN DATA =====================
data <- na.omit(data)

# ===================== STEP 3: CHECK COLUMN NAMES =====================
print("Column names in dataset:")
print(colnames(data))

# ===================== STEP 4: AUTO-FIX COLUMN NAMES =====================
# Convert all column names to lowercase for safety
colnames(data) <- tolower(colnames(data))

# Now use lowercase safely
# (this avoids pm2.5 / PM2.5 confusion)
model_data <- data[, c("pm2.5", "pm10", "no2", "co")]

# Rename columns
colnames(model_data) <- c("AQI", "PM10", "NO2", "CO")

print("Data selected for model:")
print(head(model_data))

# ===================== STEP 5: TRAIN MODEL =====================
model <- lm(AQI ~ PM10 + NO2 + CO, data = model_data)

print("✅ MODEL CREATED SUCCESSFULLY")

# ===================== STEP 6: MODEL SUMMARY =====================
print(summary(model))

# ===================== STEP 7: TEST PREDICTION =====================
new_data <- data.frame(
  PM10 = 120,
  NO2 = 40,
  CO = 1.2
)

prediction <- predict(model, new_data)

print("✅ Predicted AQI:")
print(prediction)