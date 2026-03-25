################################################################################
#                                   01_Script                                  #
#______________________________________________________________________________#
#                                                                              #
#                                  Protfolio_R                                 # 
################################################################################

################################# Import data ##################################
#                                                                              # 
################################################################################
Ocean_climate <-realistic_ocean_climate_dataset <- read_csv("dataset/realistic_ocean_climate_dataset.csv")
View(Ocean_climate)

############################### Start of the analysis ##########################
#                                                                              #
################################################################################

################################### DATA CARIBEAN SEA ##########################
################################################################################
# Select data tab 
caribbean_data <- Ocean_climate %>%
  filter(Location == "Caribbean Sea")
# Format check
caribbean_data$Date <- as.Date(caribbean_data$Date)

#------------------------------- PLOT DATA 01 --------------------------------------
### PLOT DATA : Evolution of sea surface temperature over time 
# CARIBBEAN SEA
Temp_caribbean <- ggplot(caribbean_data, aes(x = Date, y = `SST (°C)`)) +
  geom_line(linewidth = 0.5, color = "#265DAB") +
  geom_point(size = 2, color = "black") +
  labs(
    title = "Evolution of sea surface temperature over time",
    subtitle = "Caribbean Sea",
    x = "Years",
    y = "Temperature (°C)"
  ) + scale_x_date(date_labels = "%Y", date_breaks = "1 year")
  theme_bw()

  png(filename = file.path(dir_res, "Evolution_of_SST_over_time.png"),
      width = 800, height = 700) # save
  
print(Temp_caribbean)

dev.off()
#--------------------------------------------------------------------------------


#------------------------------- PLOT DATA 02 --------------------------------------
### PLOT DATA : Evolution of Sea Surface Temperature and Bleaching
# CARIBBEAN SEA
Temp_Bleaching_caribbean <- ggplot(caribbean_data, aes(x = Date, y = `SST (°C)`)) +
  
  geom_line(linewidth = 0.5, color = "#265DAB") +
  geom_point(aes(color = `Bleaching Severity`, shape = `Bleaching Severity`),size = 3) +
  geom_smooth(method = "loess", se = TRUE, color = "red", linewidth = 1) +
  geom_hline(yintercept = 29, linetype = "dashed", color = "darkred") +
  scale_x_date(date_labels = "%Y", date_breaks = "1 year") +
  
  scale_color_manual(values = c(
    "None" = "gray",
    "Low" = "#8fd175",
    "Medium" = "#FAA43A",
    "High" = "#CB2027"
  )) +
  
  scale_shape_manual(values = c(
    "None" = 4,     # croix
    "Low" = 15,     # carré
    "Medium" = 17,  # triangle 
    "High" = 18     # losange 
  )) +
  
  labs(
    title = "Evolution of Sea Surface Temperature and Bleaching",
    subtitle = "Caribbean Sea",
    x = "Years",
    y = "Temperature (°C)",
    color = "Bleaching severity",
    shape = "Bleaching severity"
  ) +
  
  theme_bw()

png(filename = file.path(dir_res, "Evolution_of_SST_and_bleaching.png"),
    width = 800, height = 700) # save

print(Temp_Bleaching_caribbean)

dev.off()
#--------------------------------------------------------------------------------

#------------------------------- PLOT DATA 03 -----------------------------------
### PLOT DATA : Evolution of Sea pH and Bleaching
# CARIBBEAN SEA
PH_Bleaching_caribbean <- ggplot(caribbean_data, aes(x = Date, y = `pH Level`)) +
  
  geom_line(linewidth = 0.5, color = "#265DAB") +
  geom_point(aes(color = `Bleaching Severity`, shape = `Bleaching Severity`),size = 3) +
  scale_x_date(date_labels = "%Y", date_breaks = "1 year") +
  
  scale_color_manual(values = c(
    "None" = "gray",
    "Low" = "#8fd175",
    "Medium" = "#FAA43A",
    "High" = "#CB2027"
  )) +
  
  scale_shape_manual(values = c(
    "None" = 4,     # croix
    "Low" = 15,     # carré
    "Medium" = 17,  # triangle 
    "High" = 18     # losange 
  )) +
  
  labs(
    title = "Evolution of Sea pH and Bleaching",
    subtitle = "Caribbean Sea",
    x = "Years",
    y = "pH level",
    color = "Bleaching severity",
    shape = "Bleaching severity"
  ) +
  
  theme_bw()

png(filename = file.path(dir_res, "Evolution_of_pH_and_bleaching.png"),
    width = 800, height = 700) # save

print(PH_Bleaching_caribbean)

dev.off()
#--------------------------------------------------------------------------------

############################### Stat analysis 

#------------------------------ Compare TEMP / BLEACHING -------------------------
# Normality test 
#p > 0.05 → acceptable normality
#p < 0.05 → rejected normality
model_temp <- aov(`SST (°C)` ~ `Bleaching Severity`, data = caribbean_data)
shapiro.test(residuals(model_temp)) # res = p > 0.05 ; Acceptable Normality

# Homoscédasticity test
#p > 0.05 → variances homo
#p < 0.05 → variances no homo
leveneTest(`SST (°C)` ~ `Bleaching Severity`, data = caribbean_data) # res = p > 0.05 ; Variance Homo 

# Parametric test ANOVA
aov_temp <- aov(`SST (°C)` ~ `Bleaching Severity`, data = caribbean_data)
summary(aov_temp) # p > 0.05 no significant difference

### PLOT 
Temp_Bleaching <- ggplot(caribbean_data, aes(x = `Bleaching Severity`, y = `SST (°C)`)) +
  geom_boxplot() +  theme_bw()
print(Temp_Bleaching)
#----------------------------------------------------------------------------------

#------------------------------ Compare PH / BLEACHING ----------------------------
# Normality test 
#p > 0.05 → acceptable normality
#p < 0.05 → rejected normality
model_pH <- aov(`pH Level` ~ `Bleaching Severity`, data = caribbean_data)
shapiro.test(residuals(model_pH)) # res = p > 0.05 ; Acceptable Normality

# Homoscédasticity test
#p > 0.05 → variances homo
#p < 0.05 → variances no homo
leveneTest(`pH Level` ~ `Bleaching Severity`, data = caribbean_data) # res = p > 0.05 ; Variance Homo 

# Parametric test ANOVA
aov_pH <- aov(`pH Level` ~ `Bleaching Severity`, data = caribbean_data)
summary(aov_pH) #p > 0.05 no significant difference

### PLOT 
pH_Bleaching <- ggplot(caribbean_data, aes(x = `Bleaching Severity`, y = `pH Level`)) +
  geom_boxplot() +  theme_bw()
print(pH_Bleaching)
#----------------------------------------------------------------------------------


################################### GLOBAL DATA ###################################
###################################################################################

#------------------------------- PLOT DATA 04 --------------------------------------
### PLOT DATA : pH distribution depending on location 
# ALL SEA
ph_mean <- Ocean_climate %>%
  group_by(Location) %>%
  summarise(mean_temp = mean(`pH Level`, na.rm = TRUE)) #show mean pH by location
# Save tab ph_mean
write.xlsx(ph_mean, file = file.path(dir_res, "mean_pH_by_location.xlsx"))

Box_plot <- ggplot(Ocean_climate, aes(x = reorder(Location, `pH Level`, FUN = median), y = `pH Level`)) +
  geom_boxplot(fill = "#2C7FB8", outlier.shape = NA) +
  geom_jitter(width = 0.1, alpha = 0.6) +
  coord_flip() +
  labs(
    title = "pH distribution by Location",
    x = "Location",
    y = "pH") +
  theme_bw()

png(filename = file.path(dir_res, "pH_depending_location .png"),
    width = 800, height = 700) # save

print(Box_plot)

dev.off()
#-------------------------------------------------------------------------------

#################################### SAVE AS ###################################
#                                                                              #
################################################################################
# Define the directory to save the script
dir_script <- "script"
file_path <- file.path(dir_script, "01_Script.R")

#______________________________________________________________________________#
#                                                                              #
################################################################################
#                                 END OF SCRIPT                                #
################################################################################



