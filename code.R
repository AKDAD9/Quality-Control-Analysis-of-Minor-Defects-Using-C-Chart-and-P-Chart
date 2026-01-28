# =========================================
# C-Chart Analysis for Manufacturing Defects
# Statistical Process Control (SPC)
# =========================================

# -------------------------------
# -------------------------------
# install.packages("qcc")   # Run once if not installed
library(qcc)
library(dplyr)

# -------------------------------
# -------------------------------
# Replace with your actual file path
data <- data

# -------------------------------
# -------------------------------

# Ensure correct data types
data$Day <- as.numeric(data$Day)
data$Defects <- as.numeric(data$Defects)

# Convert Sample to time (if not already)
data$Sample <- as.POSIXct(data$Sample, format = "%H:%M")

# Sort data by Day and Sample time
data <- data[order(data$Day, data$Sample), ]

# Preview cleaned data
head(data)
str(data)
summary(data)

# -------------------------------
# -------------------------------

# Mean defects (c̄)
c_bar <- mean(data$Defects)

# Control limits
UCL <- c_bar + 3 * sqrt(c_bar)
LCL <- c_bar - 3 * sqrt(c_bar)

# LCL cannot be negative
LCL <- ifelse(LCL < 0, 0, LCL)

# Print results
cat("Mean defects (c̄):", round(c_bar, 3), "\n")
cat("Upper Control Limit (UCL):", round(UCL, 3), "\n")
cat("Lower Control Limit (LCL):", round(LCL, 3), "\n")

# -------------------------------
# -------------------------------

c_chart <- qcc(
  data$Defects,
  type = "c",
  title = "C-Chart: Minor Defects per Sample",
  xlab = "Sample Number",
  ylab = "Number of Defects"
)

# View control limits from qcc
c_chart$center
c_chart$limits

# -------------------------------
# -------------------------------

# Add control limits to dataset
data$UCL <- UCL
data$LCL <- LCL

# Flag out-of-control points
data$Out_of_Control <- ifelse(
  data$Defects > UCL | data$Defects < LCL,
  "Yes",
  "No"
)

# View out-of-control samples
out_of_control_points <- data %>%
  filter(Out_of_Control == "Yes")

out_of_control_points

# -------------------------------
# -------------------------------

control_summary <- data.frame(
  Central_Line_cbar = c_bar,
  UCL = UCL,
  LCL = LCL,
  Total_Samples = nrow(data),
  Out_of_Control_Count = nrow(out_of_control_points)
)

control_summary
