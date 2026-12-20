#--------------------------------------------------------------------------------------------------------------------------------#

### GENERAL ###

#install libraries
library(tidyverse)
library(Metrics)

#import the dataset
df_raw <- read_csv("student-por.csv")

#create palette and theme
palette_kse <- c(
  navy  = "#1B365D",
  coral = "#D9534F",
  teal  = "#2A9D8F",
  grey  = "#8D99AE"  )

theme_kse <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 15, color = "#1B365D"),
    plot.subtitle = element_text(size = 11, color = "#555555"),
    legend.position = "top"
  )

#--------------------------------------------------------------------------------------------------------------------------------#

### DMYTRO POLIVKO ###

### Slide 2: Hidden dropouts(G3 = 0 with 0 absences) distort school statistics - Dmytro Polivko

#Count all empty N/A cells in the whole table
sum(is.na(df_raw))

#Show all suspicious students who have a zero in G1 or G3
df_raw %>% filter(G1 == 0 | G3 == 0) %>% select(school, sex, age, address, absences, G1, G2, G3)

#Count in which school the 15 students with G3 = 0 
df_raw %>% filter(G3 == 0) %>% count(school)

#Check absences of these 15 students
df_raw %>% filter(G3 == 0) %>% pull(absences) %>% summary()

#Create the clean dataset: keep only students with both G1 and G3 above zero
df_clean <- df_raw %>% filter(G1 > 0 & G3 > 0)
#check the size of the clean data (633 rows, 16 removed)
nrow(df_clean)
nrow(df_raw) - nrow(df_clean)

#Compare mean, sd and median of the final grade before and after cleaning
df_raw %>% summarize(mean_G3 = mean(G3), sd_G3 = sd(G3), median_G3 = median(G3))
df_clean %>% summarize(mean_G3 = mean(G3), sd_G3 = sd(G3), median_G3 = median(G3))

### Slide 3: Absences — right skewness, IQR outliers and log10 transformation - Dmytro Polivko

#Descriptive statistics of absences on the clean data
df_clean %>% summarise(
  mean_absences = mean(absences),
  median_absences = median(absences),
  sd_absences = sd(absences),
  q1_absences = quantile(absences, 0.25),
  q3_absences = quantile(absences, 0.75),
  iqr_absences = IQR(absences),
  #Outlier threshold by the IQR rule: Q3 + 1.5 * IQR = 15
  upper_absences = q3_absences + 1.5 * iqr_absences,
  max_absences = max(absences)
) %>% as.data.frame()

#Count students with zero absences, with at least one absence and outliers above 15
df_clean %>% filter(absences == 0) %>% nrow()
df_clean %>% filter(absences > 0) %>% nrow()
df_clean %>% filter(absences > 15) %>% nrow()


### SLIDE 3: Histogram of raw absences with median, mean and outlier threshold - Dmytro Polivko 

p_abs_raw <- ggplot(df_clean, aes(x = absences)) +
  geom_histogram(binwidth = 2, fill = "#1B365D", color = "white") +
  #Dashed vertical lines: median teal, mean grey and outlier threshold red
  geom_vline(xintercept = 2,    linetype = "dashed", color = "#2A9D8F", linewidth = 1) +
  geom_vline(xintercept = 3.75, linetype = "dashed", color = "#8D99AE", linewidth = 1) +
  geom_vline(xintercept = 15,   linetype = "dashed", color = "#D9534F", linewidth = 1) +
  #Set the labels and theme
  theme_kse + labs(
    title = "Histogram of absences",
    subtitle = "Dashed lines. Median = 2.0 (teal), Mean = 3.75 (grey), IQR Outlier threshold = 15.0 (red)",
    x = "Number of missed classes per year",
    y = "Number of students"
  )
p_abs_raw
#Save the plot as png
ggsave("d1_absences_raw.png", plot = p_abs_raw, width = 10, height = 6, dpi = 300)

#Keep only students with at least one absence and create log column
df_abs_pos <- df_clean %>% filter(absences > 0) %>%
  mutate(log_absences = log10(absences))
nrow(df_abs_pos)

#Statistics of log absences, mean and medium are almost equal, the asymmetry disappeared.
df_abs_pos %>% summarise(
  mean_log_abs = mean(log_absences),
  median_log_abs = median(log_absences),
  sd_log_abs = sd(log_absences)
) %>% as.data.frame()


### SLIDE 3 : Histogram of log10(absences)

p_abs_log <- ggplot(df_abs_pos, aes(x = log_absences)) +
  geom_histogram(bins = 12, fill = "#1B365D", color = "white") +
  #Set the labels and theme
  theme_kse +
  labs(
    title    = "Histogram of log10(absences)",
    x        = "log10(number of missed classes)",
    y        = "Number of students"
  )
p_abs_log
#Save the plot as png
ggsave("d2_absences_log.png", plot = p_abs_log, width = 10, height = 6, dpi = 300)

# Slide 4: Age outliers (IQR vs 3-sigma) - Dmytro Polivko

#Descriptive statistics of age with two upper outlier thresholds
df_clean %>%
  summarise(
    mean_age     = mean(age),
    sd_age       = sd(age),
    median_age   = median(age),
    q1_age       = quantile(age, 0.25),
    q3_age       = quantile(age, 0.75),
    iqr_age      = IQR(age),
    #IQR rule: 18 + 1.5 * 2 = 21
    upper_iqr    = q3_age + 1.5 * iqr_age,
    #3 sigma rule: 16.72 + 3 * 1.21 = 20.35
    upper_3sigma = mean_age + 3 * sd_age
  ) %>%  as.data.frame()

#Students older than the 3 sigma threshold   
df_clean %>%
  filter(age > mean(age) + 3 * sd(age)) %>%
  select(school, sex, age, failures, Dalc, Walc, absences, G1, G2, G3)  

#Students older than the IQR threshold
df_clean %>%
  filter(age > quantile(age, 0.75) + 1.5 * IQR(age)) %>%
  select(school, sex, age, failures, Dalc, Walc, absences, G1, G2, G3)


### SLIDE 4: Boxplot of age by gender - Dmytro Polivko

p_age <- ggplot(df_clean, aes(x = sex, y = age)) +
  #Semi-transparent boxes, outliers shown as big red dots
  geom_boxplot(fill = "#1B365D", alpha = 0.3, outlier.color = "#D9534F", outlier.size = 3, outlier.alpha = 1) +
  #Set the labels and theme
  theme_kse +
  labs(
    title    = "Boxplot age of students by gender",
    x        = "Sex (F = female, M = male)",
    y        = "Age, years"
  )
p_age
#Save the plot as png
ggsave("d3_age_boxplot.png", plot = p_age, width = 10, height = 6, dpi = 300)

### Slide 4: Structural gap between schools - Dmytro Polivko

#Create profile of each school: grades, share of rural students, no internet, parents' education, ambitions 
school_profile <- df_clean %>%
  group_by(school) %>% summarise(
    n = n(),
    mean_G3 = mean(G3),
    median_G3 = median(G3),
    rural_perc  = mean(address == "R") * 100,
    no_internet_perc = mean(internet == "no") * 100,
    mean_Medu = mean(Medu),
    mean_Fedu = mean(Fedu),
    higher_perc = mean(higher == "yes") * 100
  )
as.data.frame(school_profile)


### SLIDE 4 : Boxplot of final grade by school - Dmytro Polivko

p_school_g3 <- ggplot(df_clean, aes(x = school, y = G3, fill = school))+
  geom_boxplot(alpha = 0.7)+
  #Set school colors
  scale_fill_manual(values = c(GP = "#1B365D", MS = "#D9534F")) +
  theme_kse + 
  #Remove the legend
  theme(legend.position = "none") + 
  #Set the labels
  labs(
    title = "Final grade by school",
    x = "School",
    y = "Final grade G3"
  )
p_school_g3
#Save the plot as png
ggsave("d4_school_g3.png", plot = p_school_g3, width = 10, height = 6, dpi = 300) 


### SLIDE 4 : Social profile of students in GP vs MS - Dmytro Polivko

p_school_demo <- school_profile %>%
  #Keep only the school and three percentage indicators
  select(school, rural_perc, no_internet_perc, higher_perc) %>%
  #Convert to long format
  pivot_longer(cols = c(rural_perc, no_internet_perc, higher_perc), names_to = "indicator", values_to = "percent") %>%
  #create bar plot
  ggplot(aes(x = indicator, y = percent, fill = school)) + geom_col(position = "dodge") +
  #Set the colors, readable axis labels and theme
  scale_fill_manual(values = c(GP = "#1B365D", MS = "#D9534F"))+
  scale_x_discrete(labels = c(higher_perc = "Want higher education",
                              no_internet_perc = "No internet at home",
                              rural_perc = "Live in rural area"))+
  theme_kse + labs(
    title = "Social profile of students by school",
    x = NULL, 
    y = "Share of student, %",
    fill = "School"
  )
p_school_demo
#Save the plot as png
ggsave("d5_school_profile.png", plot = p_school_demo, width = 10, height = 6, dpi = 300)

#--------------------------------------------------------------------------------------------------------------------------------#

### TYMOFII PARFENIUK ###

### SLIDE 5 : Temperature map, visualising average grades in different study time - mother education groups - Tymofii Parfeniuk
#filter positive Medu values
plot_t1 <- df_clean %>% 
  filter(Medu > 0) %>%
  #give understandable labels to the numeric data 
  mutate(studytime = factor(studytime, levels = c(1,2,3,4), labels = c('<2 hrs','2-5 hrs','5-10 hrs','>10 hrs')),
         Medu = factor(Medu, levels = c(1,2,3,4), labels = c('Primary', 'Secondary', 'Upper-secondary', 'Higher')) 
  ) %>%
  #create column for average grade per Medu-studytime combination 
  group_by(Medu,studytime) %>% 
  summarise(meanG3 = mean(G3), .groups = 'drop') %>% 
  #create the temperature map plot 
  ggplot(aes(studytime,Medu, fill = meanG3))+
  geom_tile(color = 'white',linewidth = 1) + 
  #set the labels, gradient colors and theme
  geom_text(
    aes(label = paste0(round(meanG3,2))),
    color = 'white',fontface = 'bold',size = 4
  )+
  scale_fill_gradient2(
    low = "#D9534F", mid = "#8D99AE", high = "#2A9D8F", midpoint = 12.2, name = "Average G3"
  )+
  labs(x = 'Time of student individual study',
       y = 'Mother education',
       title = 'Discipline vs educated parents',
       subtitle = 'Average final grade by mother education and weekly self-study hours'
       )+
  theme_kse
#print and save the plot as png
print(plot_t1)
ggsave("t1_social_lift.png", plot = plot_t1, width = 10, height = 6, dpi = 300)

### SLIDE 6 : Alcohol affect on male VS female - Tymofii Parfeniuk
plot_t2 <- df_clean %>% 
  #create columns for average grade and amount of students per gender-alcohol consumption combination
  group_by(sex, Dalc) %>% 
  summarise(
    mean_G3 = mean(G3),
    n = n(),
    .groups = 'drop'
  ) %>% 
  #create line graph plot with points on refractions
  ggplot(aes(factor(Dalc),mean_G3,color = sex, group = sex))+
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  #set the labels, scale, colors and theme
  geom_text(aes(label = paste0(round(mean_G3, 2), "\n", n), vjust = ifelse(sex == "M", 1.5, -1)), size = 3.5, fontface = "bold", show.legend = FALSE)+
  scale_color_manual(
    values = c("M" = "#1B365D", "F" = "#D9534F"),
    labels = c("M" = "Male", "F" = "Female"),
    name = "Sex:"
  )+ 
  scale_y_continuous(limits = c(9, 14.5))+
  labs(
    title = "Alcohol affect on performance",
    subtitle = "Male vs Female",
    x = "Workday alcohol consumption",
    y = "Average G3"
  )+
  theme_kse
#print and save the plot as png
print(plot_t2)
ggsave("t2_alcohol affect.png", plot = plot_t2, width = 10, height = 6, dpi = 300)

### SLIDE 7 : average grade per term for student attending VS not attending extra support classes - Tymofii Parfeniuk
plot_t3 <- df_clean %>% 
  #create columns for term average grades per schoolsup option (yes or no)
  group_by(schoolsup) %>% 
  summarise(
    mean_G1 = mean(G1),
    mean_G2 = mean(G2),
    mean_G3 = mean(G3),
    .groups = "drop"
  ) %>% 
  #convert to long format
  pivot_longer(
    cols = c(mean_G1,mean_G2,mean_G3),
    names_to = 'term',
    values_to = 'grade'
  ) %>% 
  #label the column names for clarity
  mutate(term = factor(term,levels = c("mean_G1", "mean_G2", "mean_G3"), labels = c('1st term','2nd term','3rd term'))) %>% 
  #create line graph with points on refractions
  ggplot(aes(term,grade,color = schoolsup, group = schoolsup))+
  geom_line(linewidth = 1.2)+
  geom_point(size = 4)+
  #set the labels, scale, colors and theme
  geom_text(aes(label = round(grade, 2)), vjust = -1.0, fontface = "bold", show.legend = FALSE) +
  scale_color_manual(
    values = c("yes" = "#1B365D", "no" = "#D9534F"),
    name = "Additional school support:"
  )+
  scale_y_continuous(limits = c(11, 13))+
  labs(
    title = "Average grade per term",
    subtitle = "Support vs no support",
    x = "Term",
    y = "Grade"
  )+
  theme_kse
#print and save the plot as png
print(plot_t3)
ggsave("t3_schoolsupport.png", plot = plot_t3, width = 10, height = 6, dpi = 300) 

### SLIDE 8 : complex facet_grid plot of 4, featuring term 3 to 1 grade regression, with dots based on absence - Tymofii Parfeniuk
plot_t4 <- df_clean %>% 
  mutate(
    school_label = ifelse(school == "GP", "Urban school", "Rural school"),
    address_label = ifelse(address == "U", "Urban living", "Rural living")
  ) %>% 
  #create vertical and horizontal lines on grades to pass, jitter plot (dot width based on absence), and 
  ggplot(aes(x = G1, y = G3, color = higher)) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "#8D99AE") +
  geom_vline(xintercept = 10, linetype = "dashed", color = "#8D99AE") +
  geom_jitter(aes(size = absences), alpha = 0.6, width = 0.25, height = 0.25) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  facet_grid(school_label ~ address_label)+
  #set the labels, scale, colors and theme
  labs(
    title = "Motivation to study higher education",
    subtitle = "Rural vs Urban living address/school",
    x = 'Term 1 Grade',
    y = 'term 3 Grade'
  )+
  scale_color_manual(
    values = c("yes" = "#1B365D", "no" = "#D9534F"),
    name = "Planning higher education:"
    )+
  theme_kse
#print and save the plot as png
print(plot_t4)
ggsave("t4_motivation.png", plot = plot_t4, width = 10, height = 6, dpi = 300)

#--------------------------------------------------------------------------------------------------------------------------------#

### ANDRII MAKSYMOV ###

#====
# preparation work for SLIDE 9: Multiple linear regression models (lm1 -> lm2 -> lm3) - Andrii Maksymov

#fit baseline model with personal motivation and past failures
lm1 <- lm(G3 ~ failures + higher + studytime, data = df_clean)
summary(lm1)
rmse(df_clean$G3, lm1$fitted.values)

#add mother education and Dalc
lm2 <- lm(G3 ~ failures + higher + studytime + Medu + Dalc, data = df_clean)
summary(lm2)
rmse(df_clean$G3, lm2$fitted.values)

#add school to distinguish its influence and absences 
lm3 <- lm(G3 ~ failures + higher + studytime + Medu + Dalc + absences + school, data = df_clean)
summary(lm3)
rmse(df_clean$G3, lm3$fitted.values)

#====
#compare full regression model on raw data vs clean data
lm_raw <- lm(G3 ~ failures + higher + studytime + Medu + Dalc + absences + school, data = df_raw)
summary(lm_raw)

#calculate RMSE for raw and clean full model
rmse(df_raw$G3, lm_raw$fitted.values)
rmse(df_clean$G3, lm3$fitted.values)

#create dataframe with lm3 regression coefficients and factor types
coeff_df <- data.frame(
  fac_n = c(
    "Wants a college",
    "Study time per level",
    "Mother's education per level",
    "Workday alcohol per level",
    "x10 absences",
    "Rural school (MS)",
    "x1 failure "
  ),
  coeff_col = c(1.45, 0.39, 0.36, -0.34, -0.65, -0.75, -1.21)
) %>%
  #label factors as positive or risk based on coefficient sign
  mutate(fac_type = ifelse(coeff_col > 0, "Positive factor", "Risk factor"))

#=================================================
# SLIDE 9 : Bar plot of lm3 regression coefficients  - Andrii Maksymov
## PLOT 1 : horizontal bar plot shows net effect of lm3 factors on G3 
### title : Ambition for Higher Education Outweighs School Penalty
p_slide9_coeff <- ggplot(coeff_df, aes(x = reorder(fac_n, coeff_col), y = coeff_col, fill = fac_type)) +
  #create column plot with zero reference line
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0, color = "#1B365D", linewidth = 0.8) +
  #set the labels, scale, colors and theme
  geom_text(
    aes(
      label = ifelse(coeff_col > 0, paste0("+", coeff_col), as.character(coeff_col)),
      hjust = ifelse(coeff_col > 0, -0.2, 1.2)
    ),
    fontface = "bold",
    size = 4,
    color = "#1B365D"
  ) +
  coord_flip() +
  scale_y_continuous(limits = c(-1.5, 1.8)) +
  scale_fill_manual(
    values = c(
      "Positive factor" = palette_kse[["teal"]],
      "Risk factor" = palette_kse[["coral"]]
    ),
    guide = "none"
  ) +
  theme_kse +
  theme(
    plot.title = element_text(size = 17, color = "#003964", face = "bold"),
    plot.title.position = "plot"
  ) +
  labs(
    title = "Ambition for Higher Education Outweighs School Penalty",
    subtitle = "Net effect on final grade G3 from Multiple Linear Regression lm3",
    x = NULL,
    y = "Effect on G3 in points",
    fill = "Factor type:"
  )
print(p_slide9_coeff)  
#save the plot as png
ggsave("slide9_lm3_coefficients.png", plot = p_slide9_coeff, width = 10, height = 6, dpi = 300)

#=========================
# preparation work for SLIDE 10: Student profile predictions and Cumulative Risk Radar: Palantir  - Andrii Maksymov

#create df for two contrasting student profiles and try to predict their G3 grade
new_students <- data.frame(
  profile = c("Profile 1: rural motivated tryharder", "Profile 2: Cool city partygoer"),
  failures = c(0, 2),
  higher = c("yes", "no"),
  studytime = c(4, 1),
  Medu = c(1, 4),
  Dalc = c(1, 4),
  absences = c(0, 15),
  school = c("MS", "GP")
)
predict(lm3, newdata = new_students)
new_students$predicted_G3 <- round(predict(lm3, newdata = new_students), 2)
print(new_students[, c("profile", "predicted_G3")])

#============================================

#count red flags per student and calculate mean grade and failure % per group
risk_palantir_df <- df_clean %>%
  mutate(
    risk_flags = (failures >= 1) + (higher == "no") + (Dalc >= 3) + (absences > 6)
  ) %>%
  #create columns for amount of students, mean G3 and share of failing students per risk flag group
  group_by(risk_flags) %>%
  summarise(
    n = n(),
    mean_G3 = mean(G3),
    fail_share = mean(G3 < 10) * 100,
    .groups = "drop"
  )

print(risk_palantir_df)

#===============================
# SLIDE 10  - Andrii Maksymov
## PLOT 2 : bar plot of average G3 and failure rate across risk flag groups 
### title: Cumulative Risk Radar: PALANTIR

p_slide10_palantir <- ggplot(risk_palantir_df,aes(x = factor(risk_flags), y = mean_G3, fill = factor(risk_flags))) +
  #create bar plot and horizontal line on pass grade
  geom_col(width = 0.6) +
  geom_hline(yintercept = 10, color = "#D9534F", linetype = "42", linewidth = 0.9, alpha = 0.8) +
  #customising my plot B-) 
  annotate(
    "text", x = 5 , y = 10.6,
    label = "G3 = 10",
    color = "#D9534F", fontface = "bold", size = 5
  ) +
  geom_text(
    aes(label = paste0(round(mean_G3, 2), " pts\n(Fail: ", round(fail_share, 1), "%)")),
    vjust = -0.35, fontface = "bold", size = 3.8, color = "#1B365D"
  ) +
  scale_fill_manual(
    values = c(
      "0" = palette_kse[["teal"]],
      "1" = palette_kse[["navy"]],
      "2" = palette_kse[["coral"]],
      "3" = "#C0392B",
      "4" = "#7B241C"
    ),
    guide = "none"
  ) +
  scale_y_continuous(limits = c(0, 15.2), breaks = seq(0, 15, by = 2.5)) +
  theme_kse +
  theme(
    plot.title = element_text(size = 17, color = "#003964", face = "bold"),
    plot.title.position = "plot"
  ) +
  labs(
    title = "Cumulative Risk Radar: PALANTIR",
    subtitle = "Avg G3 and failure rate by quantity of risk flags",
    x = "Number of Red Flags ",
    y = "Average G3 (0-20)"
  )
print(p_slide10_palantir)

#save the plot as png
ggsave("slide10_risk_radar_palantir.png", plot = p_slide10_palantir, width = 10, height = 6, dpi = 300)

#--------------------------------------------------------------------------------------------------------------------------------#

### VOLODYMYR LISNICHENKO ###

### Slide 10-11 :linear regression - Volodymyr Lisnichenko
lm_traj<-lm(G3~G1+G2,data= df_clean)
names(lm_traj)
threshold_3s<-3*sd(lm_traj$residuals)# 3-sigma threshold
#Save fitted values and residuals, and determine outlier status
df_clean<-df_clean %>%  
  mutate(raw_id=row_number())
df_clean <- df_clean %>%
  mutate(
    fitted= lm_traj$fitted.values,
    resid = lm_traj$residuals,
    outlier_status = case_when(
      resid > threshold_3s~ "Progress",
      resid < -threshold_3s~ "Regression",
      TRUE~ "Standard"
    )
  )
#outlier check
outlier_5 <- df_clean %>%
  filter(abs(resid) > threshold_3s) %>%
  select(raw_id,school,sex,age,absences,failures,Dalc,G1,G2,G3,fitted,resid) %>%
  mutate(
    fitted= round(fitted, 2), 
    resid= round(resid, 2)   
  )%>%
  arrange(desc(resid))         
print(outlier_5)

### Slide 10 : graph Fitted vs Actual - Volodymyr Lisnichenko
p_slide10 <- ggplot(df_clean, aes(x = fitted, y = G3, color = outlier_status)) +
  #Plotting data points, the ideal prediction line, and limit corridors
  geom_point(aes(size = abs(resid) > threshold_3s), alpha = 0.75) +
  geom_abline(slope= 1, intercept= 0,color = "#1B365D",linewidth = 1) +
  geom_abline(slope= 1, intercept= threshold_3s,color = "#D9534F",linetype= "dashed",linewidth= 0.8) +
  geom_abline(slope= 1, intercept= -threshold_3s,color = "#D9534F",linetype= "dashed",linewidth= 0.8) +
  #labels anomalous points
  geom_text(
    data= df_clean %>% filter(abs(resid) > threshold_3s),
    aes(label = paste0("#", raw_id, " (", G1, "->", G2, "->", G3, ")")),
    vjust= -0.9,size= 3.3,fontface= "bold",show.legend= FALSE#configuring anomalies on the chart
  ) +
  #coloring points and configuring the legend
  scale_color_manual(
    name= NULL,
    values= c(
      "Standard"="#8D99AE",
      "Progress"="#2A9D8F",
      "Regression"="#D9534F"
    )
  )+
  #formatting the first graph
  scale_size_manual(values= c("FALSE"= 2,"TRUE" =4),guide ="none")+
  labs(
    title= "Trajectory Model G1 + G2",
    subtitle= "Fitted vs Actual",
    x= "Predicted annual score",
    y= "Actual annual score",
  )+
  theme_kse
print(p_slide10)
ggsave("trajectory_fitted_vs_actual.png",plot = p_slide10,width = 10,height = 6, dpi = 300)

### Slide 11 :Graph Density of the distribution of residuals(Diagnostics of residues) - Volodymyr Lisnichenko
p_slide11_density<- ggplot(df_clean, aes(x = resid)) +
  #the construction of the probability density curve
  geom_density(fill= "#1B365D",color = "#1B365D",alpha = 0.35,linewidth = 1) +
  #Gaussian curve
  stat_function(
    fun= dnorm, 
    args= list(mean=mean(df_clean$resid),sd=sd(df_clean$resid)), 
    color="#2A9D8F",linewidth=1.2
  )+
  geom_vline(xintercept= 0, color= "#1B365D",linewidth = 1) +
  geom_vline(xintercept= c(-threshold_3s,threshold_3s),color= "#D9534F",linetype = "dashed",linewidth = 1) +
  #construction of limit values
  annotate("text",x =threshold_3s+0.3,y =0.35,label="+2.79",color= "#D9534F",fontface= "bold",hjust= 0) +
  annotate("text",x =-threshold_3s-0.3,y =0.35,label="-2.79",color= "#D9534F",fontface= "bold",hjust= 1) +
  labs(
    title= "Diagnostics of residues",
    subtitle= "Residuals =AG3-FG3",
    x="Residual",
    y="Density"
  )+
  theme_kse
print(p_slide11_density)
ggsave("residuals_density_3sigma.png",plot= p_slide11_density,width= 10,height= 6,dpi= 300)