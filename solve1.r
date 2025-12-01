# for details visit: 
# https://chatgpt.com/share/692de18a-76c0-8009-a36f-b0ee557b5f15

# Install required packages (if not installed)
# install.packages("survival")
# install.packages("survminer")

library(survival)
library(survminer)

# ---------------------------------------------------
# 1. CREATE DUMMY DATA (since real data is not provided)
# ---------------------------------------------------

set.seed(123)

# Suppose we have 40 subjects followed for up to 40 months
n <- 40

# Create dummy time-to-event values (0–40 months)
time <- sample(5:40, n, replace = TRUE)

# Event indicator: 1 = event occurred, 0 = censored
status <- sample(c(0,1), n, replace = TRUE, prob = c(0.4, 0.6))

# Group variable (e.g., Group A and Group B)
group <- sample(c("GroupA", "GroupB"), n, replace = TRUE)

# Combine into a data frame
cvd_data <- data.frame(time, status, group)
head(cvd_data)


#---------------------------------------
#2. FIT THE KAPLAN-MEIER SURVIVAL MODEL
#---------------------------------------

# Create survival object
surv_obj <- Surv(time = cvd_data$time, event = cvd_data$status)

# Fit KM survival curves by group
km_fit <- survfit(surv_obj ~ group, data = cvd_data)

# Display KM summary
summary(km_fit)



# ---------------------------------------------------
# 3. PLOT THE KAPLAN–MEIER CURVES
# ---------------------------------------------------

ggsurvplot(
  km_fit,
  data = cvd_data,
  risk.table = TRUE,
  pval = TRUE,
  conf.int = TRUE,
  xlab = "Time (months)",
  ylab = "Survival Probability",
  title = "Kaplan-Meier Survival Estimates for CVD Experiment",
  legend.title = "Groups",
  legend.labs = c("Group A", "Group B")
)


# ---------------------------------------------------
# 4. OPTIONAL: LOG-RANK TEST (COMPARE GROUPS)
# ---------------------------------------------------
survdiff(Surv(time, status) ~ group, data = cvd_data)
