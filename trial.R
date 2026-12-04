library(readr)
library(dplyr)
library(tidyr)
# defining data path

data_path="data//wwiisicknew.csv"

# Check if a file exists


if (file.exists(data_path)) {
  print("File exists!")
} else {
  print("File does not exist.")
}
# # Check if a directory exists
# dir_path <- "path/to/your/directory"
# if (dir.exists(dir_path)) {
#   print("Directory exists!")
# } else {
#   print("Directory does not exist.")
# }
## defining data varaible
wwiisurv = data.frame(read.csv(data_path))
# View(data)
remove(age)
class(wwiisurv)
# 
# age = wwiisurv$agecat
# age

# Install ggplot2 if not already installed
if (!require(ggplot2)) {
  install.packages("ggplot2")
  library(ggplot2)
}


# Basic line plot
p <- ggplot(wwiisurv, aes(x = agecat, y = new, color = poor)) +
  geom_line(size = 1) +                # Draw lines
  geom_point(size = 3) +               # Add points
  labs(
    title = "Line Plot with ggplot2",
    x = "Year",
    y = "Value",
    color = "Group"
  ) +
  theme_minimal() +                    # Clean theme
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "top"
  )

# Display the plot
print(p)
