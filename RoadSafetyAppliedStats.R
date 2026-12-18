setwd("C:/Users/LISHA/Desktop/AppliedStats")
library(readr)
install.packages(c("car", "pROC", "randomForest"))
library(car)
library(pROC)
library(randomForest)
install.packages("lubridate")
library(lubridate)
col <- read_csv("dft-road-casualty-statistics-collision-last-5-years.csv", show_col_types = FALSE, guess_max = 100000)
veh <- read_csv("dft-road-casualty-statistics-vehicle-last-5-years.csv", show_col_types = FALSE, guess_max = 100000)
cas <- read_csv("dft-road-casualty-statistics-casualty-last-5-years.csv", show_col_types = FALSE, guess_max = 100000)
dim(col)
dim(veh)
dim(cas)

# do all files cover same year?
table(col$collision_year)
table(veh$collision_year)
table(cas$collision_year)

# Checking inconsistencies
sum(duplicated(col$collision_index))
sum(!(veh$collision_index %in% col$collision_index))
sum(!(cas$collision_index %in% col$collision_index))

# rows of collision in casualty and vehicles file
cas_rows <- table(cas$collision_index)
cas_rows <- as.numeric(cas_rows[as.character(col$collision_index)])
sum(cas_rows == col$number_of_casualties)

veh_rows <- table(veh$collision_index)
veh_rows <- as.numeric(veh_rows[as.character(col$collision_index)])
sum(veh_rows == col$number_of_vehicles)

# severity codes: 1 = fatal, 2 = serious, 3 = slight
worst <- tapply(cas$casualty_severity, cas$collision_index, min)
worst <- as.numeric(worst[as.character(col$collision_index)])
sum(worst == col$collision_severity)

# are police forces present every year?
tapply(col$police_force, col$collision_year, function(x) length(unique(x)))

# dates, times check 

head(col$date, 3)

col$date_clean <- dmy(col$date)

sum(is.na(col$date_clean))

# first and last date in the data
min(col$date_clean)
max(col$date_clean)

col$hour <- as.numeric(substr(col$time, 1, 2))
summary(col$hour)

# month and weekday from the date
col$month <- month(col$date_clean, label = TRUE)
col$weekday <- wday(col$date_clean, label = TRUE, week_start = 1)

table(col$weekday)



table(col$road_type)
table(col$speed_limit)
table(col$weather_conditions)

# how many casualties have age -1 ?
sum(cas$age_of_casualty == -1)

# According to data guide, changing unknown codes to NA
col$road_type[col$road_type %in% c(-1, 9)] <- NA
col$speed_limit[col$speed_limit %in% c(-1, 99)] <- NA
col$light_conditions[col$light_conditions == -1] <- NA
col$weather_conditions[col$weather_conditions %in% c(-1, 9)] <- NA      
col$road_surface_conditions[col$road_surface_conditions %in% c(-1, 9)] <- NA
col$urban_or_rural_area[col$urban_or_rural_area %in% c(-1, 3)] <- NA    
col$junction_detail[col$junction_detail %in% c(-1, 99)] <- NA
col$first_road_class[col$first_road_class == -1] <- NA

cas$age_of_casualty[cas$age_of_casualty == -1] <- NA
cas$age_band_of_casualty[cas$age_band_of_casualty == -1] <- NA
cas$sex_of_casualty[cas$sex_of_casualty %in% c(-1, 9)] <- NA
cas$casualty_type[cas$casualty_type == -1] <- NA

veh$age_of_driver[veh$age_of_driver == -1] <- NA
veh$age_band_of_driver[veh$age_band_of_driver == -1] <- NA
veh$sex_of_driver[veh$sex_of_driver %in% c(-1, 3)] <- NA
veh$vehicle_type[veh$vehicle_type %in% c(-1, 99)] <- NA

# Checking how many NA
table(col$road_type, useNA = "ifany")
table(col$speed_limit, useNA = "ifany")

# NA in each variable
sum(is.na(col$road_type))
sum(is.na(col$speed_limit))
sum(is.na(col$light_conditions))
sum(is.na(col$weather_conditions))
sum(is.na(col$road_surface_conditions))
sum(is.na(col$urban_or_rural_area))
sum(is.na(col$junction_detail))
sum(is.na(col$first_road_class))
sum(is.na(cas$age_of_casualty))
sum(is.na(cas$sex_of_casualty))
sum(is.na(veh$age_of_driver))
sum(is.na(veh$sex_of_driver))

# reslt save
dir.create("clean", showWarnings = FALSE)
saveRDS(col, "clean/collision_step3.rds")
saveRDS(veh, "clean/vehicle_step3.rds")
saveRDS(cas, "clean/casualty_step3.rds")


# severity check
# 1 = fatal, 2 = serious, 3 = slight
col$severity <- factor(col$collision_severity, levels = c(3, 2, 1), labels = c("Slight", "Serious", "Fatal"), ordered = TRUE)

# fatal or serious = 1, slight = 0
col$fatal_or_serious <- ifelse(col$collision_severity %in% c(1, 2), 1, 0)

table(col$severity)
table(col$fatal_or_serious)
round(prop.table(table(col$severity)) * 100, 2)

#system and year 
col$ibrs <- factor(col$collision_injury_based, levels = c(0, 1), labels = c("Severity-based", "Injury-based"))
col$year_f <- factor(col$collision_year)

table(col$ibrs)

#road and place variables 
col$road_type_f <- factor(col$road_type, levels = c(1, 2, 3, 6, 7),
labels = c("Roundabout", "One way street", "Dual carriageway", "Single carriageway", "Slip road"))

# speed limit
col$speed_limit_f <- factor(col$speed_limit, levels = c(20, 30, 40, 50, 60, 70), ordered = TRUE)
col$urban_rural <- factor(col$urban_or_rural_area, levels = c(1, 2), labels = c("Urban", "Rural"))
col$road_class_f <- factor(col$first_road_class, levels = 1:6, labels = c("Motorway", "A(M)", "A", "B", "C", "Unclassified"))

# conditions
col$light_f <- factor(col$light_conditions, levels = c(1, 4, 5, 6, 7), labels = c("Daylight", "Dark - lights lit", "Dark - lights unlit",
"Dark - no lighting", "Dark - lighting unknown"))

col$weather_f <- factor(col$weather_conditions, levels = 1:8,
labels = c("Fine", "Raining", "Snowing", "Fine + high winds",
"Raining + high winds", "Snowing + high winds", "Fog or mist", "Other"))

col$surface_f <- factor(col$road_surface_conditions, levels = 1:7,
labels = c("Dry", "Wet or damp", "Snow", "Frost or ice", "Flood over 3cm", "Oil or diesel", "Mud"))

# how collision was reported 1 = officer, 2 = no officer, 3 = self completion form
col$attend <- col$did_police_officer_attend_scene_of_accident
col$attend[col$attend == -1] <- NA
col$attend_f <- factor(col$attend, levels = c(1, 2, 3),
labels = c("Officer attended", "No officer", "Self-completion form"))

table(col$attend_f, useNA = "ifany")

#casualty 
cas$severity <- factor(cas$casualty_severity, levels = c(3, 2, 1),
labels = c("Slight", "Serious", "Fatal"), ordered = TRUE)
cas$sex <- factor(cas$sex_of_casualty, levels = c(1, 2), labels = c("Male", "Female"))
cas$class_f <- factor(cas$casualty_class, levels = c(1, 2, 3),
labels = c("Driver or rider", "Passenger", "Pedestrian"))
cas$ibrs <- factor(cas$casualty_injury_based, levels = c(0, 1),
labels = c("Severity-based", "Injury-based"))

table(cas$severity)
table(cas$sex, useNA = "ifany")
table(cas$class_f, useNA = "ifany")

#label check
sum(is.na(col$road_type_f))  == sum(is.na(col$road_type))
sum(is.na(col$speed_limit_f)) == sum(is.na(col$speed_limit))
sum(is.na(col$light_f)) == sum(is.na(col$light_conditions))
sum(is.na(col$weather_f)) == sum(is.na(col$weather_conditions))
sum(is.na(col$surface_f)) == sum(is.na(col$road_surface_conditions))

# fatal or serious by reporting system
round(prop.table(table(col$ibrs, col$fatal_or_serious), 1) * 100, 1)

#saving reslts
saveRDS(col, "clean/collision_step4.rds")
saveRDS(cas, "clean/casualty_step4.rds")



# how much missing in each variable 
col_vars <- c("road_type", "speed_limit", "urban_or_rural_area", "light_conditions",
"weather_conditions", "road_surface_conditions", "first_road_class", "junction_detail", "hour")

pct_col <- sapply(col_vars, function(v) round(mean(is.na(col[[v]])) * 100, 2))
pct_col <- c(pct_col, attend = round(mean(is.na(col$attend)) * 100, 2))
pct_col

pct_cas <- c(age = round(mean(is.na(cas$age_of_casualty)) * 100, 2),
sex = round(mean(is.na(cas$sex_of_casualty)) * 100, 2))
pct_cas

pct_veh <- c(driver_age = round(mean(is.na(veh$age_of_driver)) * 100, 2),
driver_sex = round(mean(is.na(veh$sex_of_driver)) * 100, 2),
vehicle_type = round(mean(is.na(veh$vehicle_type)) * 100, 2))
pct_veh

# complete and incomplete cases 

main_vars <- c("road_type", "speed_limit", "urban_or_rural_area", "light_conditions",
"weather_conditions", "road_surface_conditions", "junction_detail")
col$complete <- complete.cases(col[, main_vars])

table(col$complete)
round(prop.table(table(col$complete)) * 100, 1)

# severity differ betwn complete and incomplete? -
tab <- table(col$complete, col$severity)
tab
round(prop.table(tab, 1) * 100, 2)

chisq.test(tab)

# the difference
chi <- chisq.test(tab)$statistic
n <- sum(tab)
k <- min(nrow(tab), ncol(tab)) - 1
sqrt(chi / (n * k))

# how the collision reported
tab2 <- table(col$complete, col$attend_f)
round(prop.table(tab2, 1) * 100, 1)

# severity in self completion reports
round(prop.table(table(col$attend_f, col$severity), 1) * 100, 1)

# does missing data depend on police? 
by_force <- tapply(!col$complete, col$police_force, mean) * 100
round(summary(by_force), 1)



col$junction_f <- factor(col$junction_detail, levels = c(0, 13, 16, 17, 18, 19),
labels = c("Not at junction", "T or staggered", "Crossroads",
"More than four arms", "Private drive", "Other junction"))

main_vars <- c("road_type", "speed_limit", "urban_or_rural_area", "light_conditions",
"weather_conditions", "road_surface_conditions", "junction_detail")
col$complete <- complete.cases(col[, main_vars])

# using variables needed (dropping few columns)
keep_col <- c("collision_index", "collision_year", "police_force",
"date_clean", "month", "weekday", "hour", "number_of_vehicles", "number_of_casualties",
"severity", "fatal_or_serious", "ibrs", "year_f", "collision_adjusted_severity_serious", 
"collision_adjusted_severity_slight", "road_type_f", "speed_limit", "speed_limit_f", 
"urban_rural", "road_class_f", "junction_f", "light_f", "weather_f", "surface_f",
"attend_f", "complete")

col_final <- col[, keep_col]
dim(col_final)
names(col_final)

# casualty table, adding year and police
pos <- match(cas$collision_index, col$collision_index)
cas$collision_year_f <- col$year_f[pos]
cas$police_force <- col$police_force[pos]

keep_cas <- c("collision_index", "casualty_reference", "collision_year", "police_force",
"age_of_casualty", "sex", "class_f", "casualty_type", "severity", "ibrs", 
"casualty_adjusted_severity_serious", "casualty_adjusted_severity_slight")

cas_final <- cas[, keep_cas]
dim(cas_final)

sum(is.na(cas_final$police_force))
sum(cas_final$collision_year != col$collision_year[pos])

# casualty per collision 
set.seed(2026)
shuffled <- cas_final[sample(nrow(cas_final)), ]
cas_one <- shuffled[!duplicated(shuffled$collision_index), ]

nrow(cas_one)
sum(duplicated(cas_one$collision_index))
round(prop.table(table(cas_one$severity)) * 100, 2)

summary(col_final$hour)
summary(cas_final$age_of_casualty)
round(mean(cas_final$age_of_casualty, na.rm = TRUE), 2)

# saving results
saveRDS(col_final, "clean/collision_final.rds")
saveRDS(cas_final, "clean/casualty_final.rds")
saveRDS(cas_one,   "clean/casualty_one.rds")


getwd()
dir.create("outputs", showWarnings = FALSE)
dir.create("outputs/tables", showWarnings = FALSE)


# EDA 

col <- readRDS("clean/collision_final.rds")
cas <- readRDS("clean/casualty_final.rds")

# severity by year 
t1 <- table(col$collision_year, col$severity)
t1 <- as.data.frame.matrix(t1)
t1$collisions <- rowSums(t1)
t1$pct_slight  <- round(t1$Slight / t1$collisions * 100, 1)
t1$pct_serious <- round(t1$Serious / t1$collisions * 100, 1)
t1$pct_fatal   <- round(t1$Fatal / t1$collisions * 100, 2)
t1$pct_fatal_or_serious <- round((t1$Serious + t1$Fatal) / t1$collisions * 100, 1)
t1
write.csv(t1, "outputs/tables/table1_severity_by_year.csv")

# the same numbers for all five years together
all_years <- table(col$severity)
all_years
round(prop.table(all_years) * 100, 2)


# descriptive stats
describe_var <- function(x, name) {
  x <- x[!is.na(x)]
  m <- mean(x)
  skew <- mean((x - m)^3) / (mean((x - m)^2))^1.5
  data.frame(variable = name, n = length(x), mean = round(m, 2),
             median = median(x), sd = round(sd(x), 2),
             min = min(x), max = max(x), skewness = round(skew, 2))
}

t2 <- rbind(describe_var(cas$age_of_casualty, "Casualty age (years)"),
            describe_var(col$number_of_casualties, "Casualties per collision"),
            describe_var(col$number_of_vehicles, "Vehicles per collision"),
            describe_var(col$hour, "Hour of day"))
t2
write.csv(t2, "outputs/tables/table2_descriptive_stats.csv", row.names = FALSE)


# weekday
t3 <- data.frame(collisions = as.numeric(table(col$weekday)))
rownames(t3) <- levels(col$weekday)
t3$pct_fatal_or_serious <- round(tapply(col$fatal_or_serious, col$weekday, mean) * 100, 1)
t3
write.csv(t3, "outputs/tables/table3_weekday.csv")

# weekday against weekend
weekend <- col$weekday %in% c("Sat", "Sun")
round(tapply(col$fatal_or_serious, weekend, mean) * 100, 1)

# time of day
col$time_band <- cut(col$hour, breaks = c(-1, 3, 6, 9, 12, 15, 18, 21, 23),
                     labels = c("00-03", "04-06", "07-09", "10-12",
                                "13-15", "16-18", "19-21", "22-23"))
t4 <- data.frame(collisions = as.numeric(table(col$time_band)))
rownames(t4) <- levels(col$time_band)
t4$pct_fatal_or_serious <- round(tapply(col$fatal_or_serious, col$time_band, mean) * 100, 1)
t4
write.csv(t4, "outputs/tables/table4_time_of_day.csv")

# busiest hour of the day
which.max(table(col$hour)) - 1


# light conditions
t5 <- data.frame(collisions = as.numeric(table(col$light_f)))
rownames(t5) <- levels(col$light_f)
t5$pct_fatal_or_serious <- round(tapply(col$fatal_or_serious, col$light_f, mean) * 100, 1)
t5
write.csv(t5, "outputs/tables/table5_light.csv")





# EDA figures for Q1

library(ggplot2)

dir.create("outputs", showWarnings = FALSE)
dir.create("outputs/figures", showWarnings = FALSE)

blue   <- "#257de0"
orange <- "#f47230"
aqua   <- "#00b894"
sev_colours <- c("Slight" = blue, "Serious" = orange, "Fatal" = aqua)

my_theme <- theme_minimal(base_size = 11) +
theme(panel.grid.minor = element_blank(), legend.position = "bottom")

# collisions per year by severity 
fig1 <- ggplot(col, aes(x = year_f, fill = severity)) +
  geom_bar(colour = "white", linewidth = 0.4) +
  scale_fill_manual(values = sev_colours, name = "Severity") +
  scale_y_continuous(labels = function(x) format(x, big.mark = ",")) +
  labs(x = "Year", y = "Number of collisions") +
  my_theme
fig1
ggsave("outputs/figures/fig1_collisions_per_year.png", fig1, width = 6.5, height = 4, dpi = 300, bg = "white")


# heat map of collisions by hour and weekday
hour_day <- as.data.frame(table(weekday = col$weekday, hour = col$hour))
hour_day$hour <- as.numeric(as.character(hour_day$hour))

fig2 <- ggplot(hour_day, aes(x = hour, y = weekday, fill = Freq)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  scale_fill_gradient(low = "#d6e6fa", high = "#0a3f80", name = "Collisions",
                      labels = function(x) format(x, big.mark = ","),
                      guide = guide_colourbar(barwidth = 12)) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_y_discrete(limits = rev) +
  labs(x = "Hour of day", y = "Day of week") +
  my_theme
fig2
ggsave("outputs/figures/fig2_heatmap_hour_weekday.png", fig2, width = 7, height = 3.8, dpi = 300, bg = "white")

# percent fatal or serious by hour 
by_hour <- data.frame(hour = 0:23,
                      pct = as.numeric(tapply(col$fatal_or_serious, col$hour, mean)) * 100)
by_hour[order(-by_hour$pct)[1:3], ]     # the three worst hours

fig3 <- ggplot(by_hour, aes(x = hour, y = pct)) +
  geom_line(colour = blue, linewidth = 0.9) +
  geom_point(colour = blue, size = 2) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_y_continuous(limits = c(0, 35)) +
  labs(x = "Hour of day", y = "Fatal or serious collisions (%)") +
  my_theme
fig3
ggsave("outputs/figures/fig3_fatal_serious_by_hour.png", fig3, width = 6.5, height = 4, dpi = 300, bg = "white")


# histogram of casualty age 
age <- cas[!is.na(cas$age_of_casualty), ]
age_mean <- mean(age$age_of_casualty)
age_median <- median(age$age_of_casualty)

fig4 <- ggplot(age, aes(x = age_of_casualty)) +
  geom_histogram(binwidth = 2, fill = blue, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = age_mean, linetype = "dashed") +
  geom_vline(xintercept = age_median, linetype = "dotted") +
  annotate("text", x = age_mean + 1, y = 35000, label = "Mean = 38.0",
           hjust = 0, size = 3.3) +
  annotate("text", x = age_median - 1, y = 35000, label = "Median = 35",
           hjust = 1, size = 3.3) +
  scale_y_continuous(labels = function(x) format(x, big.mark = ","),
                     limits = c(0, 37000)) +
  labs(x = "Age of casualty (years)", y = "Number of casualties") +
  my_theme
fig4
ggsave("outputs/figures/fig4_casualty_age_histogram.png", fig4, width = 6.5, height = 4, dpi = 300, bg = "white")


# casualties per collision 
per_col <- as.data.frame(table(casualties = col$number_of_casualties))
per_col$casualties <- as.numeric(as.character(per_col$casualties))
per_col_small <- per_col[per_col$casualties <= 10, ]

fig5 <- ggplot(per_col_small, aes(x = factor(casualties), y = Freq)) +
  geom_col(fill = blue, width = 0.7) +
  scale_y_log10(labels = function(x) format(x, big.mark = ",")) +
  labs(x = "Casualties in one collision (1 to 10 shown)",
       y = "Number of collisions (log scale)") +
  my_theme
fig5
ggsave("outputs/figures/fig5_casualties_per_collision.png", fig5, width = 6.5, height = 4, dpi = 300, bg = "white")

# how many collisions are not shown
sum(per_col$Freq[per_col$casualties > 10])




# Probability
# Question: in a group of 20 collisions, how many are fatal or serious?

col <- col[order(col$date_clean, col$hour), ]

p <- mean(col$fatal_or_serious)
p
n_groups <- floor(nrow(col) / 20)
n_groups

# groups made from collisions in time order
time_counts <- colSums(matrix(col$fatal_or_serious[1:(n_groups * 20)], nrow = 20))

# groups made from randomly shuffled collisions 
set.seed(2026)
shuffled <- sample(col$fatal_or_serious)
random_counts <- colSums(matrix(shuffled[1:(n_groups * 20)], nrow = 20))

# mean and variance
20 * p
20 * p * (1 - p)
mean(time_counts);   var(time_counts)
mean(random_counts); var(random_counts)

# variance
var(time_counts) / (20 * p * (1 - p))
var(random_counts) / (20 * p * (1 - p))

# probability of 8 or more fatal or serious collisions
1 - pbinom(7, 20, p)      
mean(time_counts >= 8)    
mean(random_counts >= 8)  

# observed and expected counts 
obs <- as.numeric(table(factor(time_counts, levels = 0:15)))
expected <- dbinom(0:15, 20, p) * n_groups
round(rbind(observed = obs, expected = expected), 1)

# chi-square goodness of fit 
obs12 <- c(obs[1:12], sum(obs[13:16]))
exp12 <- c(dbinom(0:11, 20, p), 1 - pbinom(11, 20, p))
chisq.test(obs12, p = exp12)

# observed against binomial
fig6_data <- data.frame(successes = rep(0:15, 2),
                        number = c(obs, expected),
                        type = rep(c("Observed", "Binomial model"), each = 16))
fig6 <- ggplot(fig6_data, aes(x = successes, y = number, fill = type)) +
  geom_col(position = "dodge", width = 0.8) +
  scale_fill_manual(values = c("Observed" = blue, "Binomial model" = orange), name = "") +
  scale_y_continuous(labels = function(x) format(x, big.mark = ",")) +
  labs(x = "Fatal or serious collisions in a group of 20", y = "Number of groups") +
  my_theme
fig6
ggsave("outputs/figures/fig6_binomial_check.png", fig6, width = 6.5, height = 4, dpi = 300, bg = "white")


# Question: how many collisions until the next fatal one?

p_fatal <- mean(col$severity == "Fatal")
p_fatal

fatal_position <- which(col$severity == "Fatal")
gaps <- diff(fatal_position)         
length(gaps)

# mean and variance
1 / p_fatal
mean(gaps)
(1 - p_fatal) / p_fatal^2
var(gaps)

# probabilities
pgeom(49, p_fatal)         
mean(gaps <= 50)          
1 - pgeom(149, p_fatal) 
mean(gaps > 150)          

# gaps 
fig7_data <- data.frame(gap = gaps[gaps <= 300])
fig7 <- ggplot(fig7_data, aes(x = gap)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 10, boundary = 0,
                 fill = blue, colour = "white", linewidth = 0.2) +
  stat_function(fun = function(x) dgeom(round(x) - 1, p_fatal),
                colour = orange, linewidth = 1) +
  labs(x = "Collisions until the next fatal collision", y = "Density") +
  my_theme
fig7
ggsave("outputs/figures/fig7_geometric_check.png", fig7, width = 6.5, height = 4, dpi = 300, bg = "white")


# gaps above 300 
sum(gaps > 300)


# Question: how many collisions happen on a weekday?

weekdays <- col[col$weekday %in% c("Mon", "Tue", "Wed", "Thu", "Fri"), ]
daily <- as.numeric(table(weekdays$date_clean))
length(daily)
m <- mean(daily)
s <- sd(daily)
m
s
summary(daily)

# is it normal? 
shapiro.test(daily)

1 - pnorm(1)
mean(daily > m + s)
pnorm(-1)
mean(daily < m - s)

# days with more than 350 collisions
1 - pnorm(350, mean = m, sd = s)
mean(daily > 350)

# histogram
fig8a <- ggplot(data.frame(daily), aes(x = daily)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 15,
                 fill = blue, colour = "white", linewidth = 0.2) +
  stat_function(fun = dnorm, args = list(mean = m, sd = s),
                colour = orange, linewidth = 1) +
  labs(x = "Collisions per weekday", y = "Density") +
  my_theme
fig8a
ggsave("outputs/figures/fig8a_daily_histogram.png", fig8a, width = 6.5, height = 4, dpi = 300, bg = "white")

fig8b <- ggplot(data.frame(daily), aes(sample = daily)) +
  stat_qq(colour = blue, size = 1) +
  stat_qq_line(colour = orange) +
  labs(x = "Theoretical normal quantile", y = "Collisions per weekday") +
  my_theme
fig8b
ggsave("outputs/figures/fig8b_daily_qq.png", fig8b, width = 5, height = 4, dpi = 300, bg = "white")

# which days are far from pattern?
head(sort(daily), 5)
head(sort(daily, decreasing = TRUE), 5)



#confidence interval 

n <- nrow(col)
p <- mean(col$fatal_or_serious)
se <- sqrt(p * (1 - p) / n)
c(p, p - 1.96 * se, p + 1.96 * se)

prop.test(sum(col$severity == "Fatal"), n)$conf.int

# casualties per collision
set.seed(2026)
x <- col$number_of_casualties
sample_means <- function(size) replicate(1000, mean(sample(x, size)))
means <- data.frame(mean = c(sample_means(2), sample_means(30), sample_means(500)),
                    n = rep(c("n = 2", "n = 30", "n = 500"), each = 1000))
means$n <- factor(means$n, levels = c("n = 2", "n = 30", "n = 500"))


skew <- function(v) mean((v - mean(v))^3) / mean((v - mean(v))^2)^1.5
tapply(means$mean, means$n, skew)

mean(x)
tapply(means$mean, means$n, mean)

sd(x) / sqrt(c(2, 30, 500))
tapply(means$mean, means$n, sd)

fig9 <- ggplot(means, aes(x = mean)) +
  geom_histogram(bins = 30, fill = "#257de0", colour = "white", linewidth = 0.2) +
  facet_wrap(~ n, scales = "free") +
  labs(x = "Sample mean of casualties per collision", y = "Count (1,000 samples)") +
  theme_minimal(base_size = 11)
fig9
ggsave("outputs/figures/fig9_clt.png", fig9, width = 8, height = 3.2, dpi = 300, bg = "white")



# 4. has the fatal or serious share changed across the years?

fs <- tapply(col$fatal_or_serious, col$collision_year, sum)   # fatal or serious per year
n  <- tapply(col$fatal_or_serious, col$collision_year, length)
round(fs / n * 100, 1)

# are the five shares equal? chi square test of equal proportions
prop.test(fs, n)

prop.trend.test(fs, n)

prop.test(fs[c("2021", "2025")], n[c("2021", "2025")])


p21 <- fs["2021"] / n["2021"]
p25 <- fs["2025"] / n["2025"]
2 * asin(sqrt(p25)) - 2 * asin(sqrt(p21))


force_share <- function(year) {
  d <- col[col$collision_year == year, ]
  tapply(d$fatal_or_serious, d$police_force, mean) * 100
}
s21 <- force_share(2021)
s25 <- force_share(2025)
diff <- s25 - s21

length(diff)
summary(diff)
sum(diff > 0)               


min(table(col$police_force[col$collision_year == 2021]))
shapiro.test(diff)


t.test(s25, s21, paired = TRUE)
wilcox.test(s25, s21, paired = TRUE)
binom.test(sum(diff > 0), length(diff))   # sign test

mean(diff) / sd(diff)

fig10 <- ggplot(data.frame(diff), aes(x = diff)) +
  geom_histogram(binwidth = 2, fill = "#257de0", colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "Change in fatal or serious share, 2021 to 2025 (percentage points)",
       y = "Number of police forces") +
  theme_minimal(base_size = 11)
fig10
ggsave("outputs/figures/fig10_force_change.png", fig10, width = 6.5, height = 4, dpi = 300, bg = "white")



# 5 does the move to injury based reporting explain the rise?

col <- readRDS("clean/collision_final.rds")
col$ibrs_num <- ifelse(col$ibrs == "Injury-based", 1, 0)
c21 <- col[col$collision_year == 2021, ]
c25 <- col[col$collision_year == 2025, ]

fs_change <- (tapply(c25$fatal_or_serious, c25$police_force, mean) -
tapply(c21$fatal_or_serious, c21$police_force, mean)) * 100
ibrs_change <- (tapply(c25$ibrs_num, c25$police_force, mean) -
tapply(c21$ibrs_num, c21$police_force, mean)) * 100
d <- data.frame(fs_change, ibrs_change)

# correlation
cor.test(d$ibrs_change, d$fs_change, method = "spearman")
cor.test(d$ibrs_change, d$fs_change, method = "pearson")

# simple linear regression
fit <- lm(fs_change ~ ibrs_change, data = d)
summary(fit)
confint(fit)

# checking
shapiro.test(residuals(fit))
max(cooks.distance(fit))
par(mfrow = c(1, 2))
plot(fit, which = 1)
plot(fit, which = 2)
par(mfrow = c(1, 1))

fig11 <- ggplot(d, aes(x = ibrs_change, y = fs_change)) +
  geom_point(colour = "#257de0", size = 2) +
  geom_smooth(method = "lm", colour = "#f47230", fill = "#f47230", alpha = 0.15) +
  labs(x = "Change in injury-based reporting share, 2021 to 2025 (points)",
       y = "Change in fatal or serious share (points)") +
  theme_minimal(base_size = 11)
fig11
ggsave("outputs/figures/fig11_ibrs_vs_change.png", fig11, width = 6.5, height = 4, dpi = 300, bg = "white")

round(tapply(col$fatal_or_serious, list(col$collision_year, col$ibrs), mean) * 100, 1)
table(col$collision_year, col$ibrs)




# 6 - is casualty age linked to injury severity?

cas <- readRDS("clean/casualty_one.rds")
cas <- cas[!is.na(cas$age_of_casualty), ]
nrow(cas)

tapply(cas$age_of_casualty, cas$severity, length)
tapply(cas$age_of_casualty, cas$severity, mean)
tapply(cas$age_of_casualty, cas$severity, median)
tapply(cas$age_of_casualty, cas$severity, sd)

fig12 <- ggplot(cas, aes(x = severity, y = age_of_casualty, fill = severity)) +
  geom_boxplot(show.legend = FALSE) +
  scale_fill_manual(values = c("Slight" = "#257de0", "Serious" = "#f47230", "Fatal" = "#00b894")) +
  labs(x = "Severity", y = "Age of casualty (years)") +
  theme_minimal(base_size = 11)
fig12
ggsave("outputs/figures/fig12_age_by_severity.png", fig12, width = 6.5, height = 4, dpi = 300, bg = "white")

# is age normal? 
set.seed(2026)
shapiro.test(sample(cas$age_of_casualty, 5000))

slight <- cas$age_of_casualty[cas$severity == "Slight"]
fatal  <- cas$age_of_casualty[cas$severity == "Fatal"]
t.test(fatal, slight)
wilcox.test(fatal, slight)

(mean(fatal) - mean(slight)) / sqrt((var(fatal) + var(slight)) / 2)

kruskal.test(age_of_casualty ~ severity, data = cas)
pairwise.wilcox.test(cas$age_of_casualty, cas$severity, p.adjust.method = "bonferroni")

mean(cas$age_of_casualty)
t.test(fatal, mu = mean(cas$age_of_casualty))
wilcox.test(fatal, mu = median(cas$age_of_casualty))



# 7 is severity linked to speed limit and road type?

tab_speed <- table(col$speed_limit_f, col$severity)
tab_speed
round(prop.table(tab_speed, 1) * 100, 1)

test_speed <- chisq.test(tab_speed)
test_speed
test_speed$expected              
round(test_speed$stdres, 1)     

# Cramers V 
sqrt(test_speed$statistic / (sum(tab_speed) * (min(dim(tab_speed)) - 1)))

tab_road <- table(col$road_type_f, col$severity)
tab_road
round(prop.table(tab_road, 1) * 100, 1)

test_road <- chisq.test(tab_road)
test_road
round(test_road$stdres, 1)
sqrt(test_road$statistic / (sum(tab_road) * (min(dim(tab_road)) - 1)))

sev_colours <- c("Slight" = "#257de0", "Serious" = "#f47230", "Fatal" = "#00b894")

fig13 <- ggplot(col[!is.na(col$speed_limit_f), ], aes(x = speed_limit_f, fill = severity)) +
  geom_bar(position = "fill", colour = "white") +
  scale_fill_manual(values = sev_colours, name = "Severity") +
  scale_y_continuous(labels = function(x) paste0(x * 100, "%")) +
  labs(x = "Speed limit (mph)", y = "Share of collisions") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
fig13
ggsave("outputs/figures/fig13_severity_by_speed.png", fig13, width = 6.5, height = 4, dpi = 300, bg = "white")

fig14 <- ggplot(col[!is.na(col$road_type_f), ], aes(x = road_type_f, fill = severity)) +
  geom_bar(position = "fill", colour = "white") +
  scale_fill_manual(values = sev_colours, name = "Severity") +
  scale_y_continuous(labels = function(x) paste0(x * 100, "%")) +
  scale_x_discrete(labels = function(x) gsub(" ", "\n", x)) +
  labs(x = "Road type", y = "Share of collisions") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
fig14
ggsave("outputs/figures/fig14_severity_by_road_type.png", fig14, width = 6.5, height = 4, dpi = 300, bg = "white")


#8 what predicts a fatal or serious collision?

col$speed10  <- col$speed_limit / 10                     
col$weekend  <- ifelse(col$weekday %in% c("Sat", "Sun"), "Weekend", "Weekday")
col$night    <- ifelse(col$hour >= 22 | col$hour <= 5, "Night", "Day")

vars <- c("fatal_or_serious", "speed10", "road_type_f", "urban_rural", "light_f",
          "weather_f", "number_of_vehicles", "weekend", "night", "ibrs", "collision_year")
d <- col[complete.cases(col[, vars]), vars]
nrow(d)                    
nrow(d) / nrow(col)

# train on 2021 to2023, test on 2024 to 2025
train <- d[d$collision_year <= 2023, ]
test  <- d[d$collision_year >= 2024, ]
nrow(train)
nrow(test)

# logistic regression
model <- fatal_or_serious ~ speed10 + road_type_f + urban_rural + light_f +
  weather_f + number_of_vehicles + weekend + night + ibrs
fit <- glm(model, data = train, family = binomial)

round(exp(cbind(OR = coef(fit), confint.default(fit))), 2)

vif(fit)

pred <- predict(fit, test, type = "response")
roc_lr <- roc(test$fatal_or_serious, pred)
auc(roc_lr)
ci.auc(roc_lr)

# confusion matrix
cutoff <- mean(train$fatal_or_serious)
cutoff
class <- ifelse(pred >= cutoff, 1, 0)
tab <- table(Actual = test$fatal_or_serious, Predicted = class)
tab
sum(diag(tab)) / sum(tab)       
tab[2, 2] / sum(tab[2, ])     
tab[1, 1] / sum(tab[1, ])   

png("outputs/figures/fig15_roc.png", width = 1600, height = 1600, res = 300)
plot(roc_lr, col = "#257de0", lwd = 2, legacy.axes = TRUE)
dev.off()

# random forest
set.seed(2026)
small <- train[sample(nrow(train), 50000), ]
small$fatal_or_serious <- factor(small$fatal_or_serious)
rf <- randomForest(model, data = small, ntree = 100, nodesize = 100)
pred_rf <- predict(rf, test, type = "prob")[, 2]
auc(roc(test$fatal_or_serious, pred_rf))


model2 <- fatal_or_serious ~ speed10 + road_type_f + urban_rural + light_f +
  weather_f + number_of_vehicles + weekend + night
for (system in c("Injury-based", "Severity-based")) {
  tr <- train[train$ibrs == system, ]
  te <- test[test$ibrs == system, ]
  f2 <- glm(model2, data = tr, family = binomial)
  print(system)
  print(round(exp(coef(f2))[c("speed10", "urban_ruralRural", "number_of_vehicles")], 2))
  print(auc(roc(te$fatal_or_serious, predict(f2, te, type = "response"))))
}