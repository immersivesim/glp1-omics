
library(readxl)
library(tidyverse)
library(ggplot2)
library(dplyr)
library(flextable)
library(DataEditR)
library(broom)
library(gt)
library(extrafont)
library(ggcorrplot)
library(DemographicTable)
library(ltm)


# Downloading Times New Roman
font_import()
fonts()[grep("Times", fonts())]
loadfonts(device = "win")

glp1 <- read_xlsx("c:~/glp1_pub.xlsx")

glp1$Condition <- factor(glp1$Condition,
                         levels = c("1", "2", "3", "4", "5"),
                         labels= c("GLP-1/usual care", "GLP-1/genomics-guided", "Diet mod/usual care", 
                                   "Diet mod/genomics-guided", "Gene therapy"))


# Grouped Means and SD for evaluated scales ----
vars = c("Beliefs about Weight_1", "Beliefs about Weight_2", "Beliefs about Weight_3","pos_expect","neg_expect","AddtlTreatmentBelief_4", 
         "legit_score","nat_score","effort_score","morality_score","sbeliefs_avg", "AddtlTreatmentBelief_5","AddtlTreatmentBelief_6",
         "InterestUseTreatment")

table_results <- lapply(vars,function(x) {
  glp1 %>%
    group_by(Condition) %>%
    summarize(
      variable = x,
      mean = mean(.data[[x]],na.rm=TRUE),
      sd = sd(.data[[x]],na.rm=TRUE)
    )
})

sum_tab <- bind_rows(table_results)
print(sum_tab)

total_results <- lapply(vars, function(x) {
  glp1 %>%
    summarize(
      variable = x,
      mean = mean(.data[[x]], na.rm = TRUE),
      sd = sd(.data[[x]], na.rm = TRUE)
    ) %>%
    mutate(Condition = "Total")
})

total_tab <- bind_rows(total_results)
sum_tab_full <- bind_rows(sum_tab, total_tab)


label <- c(
  pos_expect = "Positive Treatment Expectations",
  neg_expect = "Negative Treatment Expectations",
  InterestUseTreatment = "Interest in Using Treatment",
  sbeliefs_avg = "Shortcut Beliefs",
  effort_score = "Perceived Effort",
  "Beliefs about Weight_1" = "Genetic Causal Attributions",
  "Beliefs about Weight_2" = "Diet Causal Attributions",
  "Beliefs about Weight_3" = "Physical Activity Attributions",
  legit_score = "Perceived Treatment Legitimacy",
  nat_score = "Perceived Treatment Naturalness",
  morality_score = "Perceived Treatment Morality",
  AddtlTreatmentBelief_6 = "Perceived Treatment Normativity",
  AddtlTreatmentBelief_5 = "Insurance Coverage Opinions",
  AddtlTreatmentBelief_4 = "Perceived Treatment Risk"
)

pub_table <- sum_tab_full %>%
  mutate(mean_sd = sprintf("%.2f (%.2f)", mean, sd)) %>%
  mutate(variable = recode(variable, !!!label)) %>%
  dplyr::select(variable, Condition, mean_sd) %>%
  pivot_wider(names_from = Condition, values_from = mean_sd)


pub_table %>%
  gt() %>%
  tab_header(title = "Descriptive Statistics By Conditions & Totals") %>%
  cols_label(variable = "Scale")

# We added the letters separately, but here's the code to get them
library(multcompView)
library(rcompanion)

letter_results <- list()

for(i in vars) {
  tt <- pairwise.t.test(glp1[[i]], glp1$Condition, p.adjust.method = "bonferroni")
  p_table <- fullPTable (tt$p.value)
  letter_results[[i]] <- multcompLetters(p_table, threshold = 0.05)$Letters
  
}

letter_results # How we notated the grouped means and SDs 


# Main Exploratory Analysis ----

## Causal Attributions----
aov_b1 <- aov(`Beliefs about Weight_1` ~ Condition, data = glp1) # weight influenced by genes
aov_b2 <- aov(`Beliefs about Weight_2` ~ Condition, data = glp1) # weight influenced by diet
aov_b3 <- aov(`Beliefs about Weight_3` ~ Condition, data = glp1) # weight influenced by physical activity

aov_belief <- bind_rows(
  tidy(aov_b1) %>% mutate(variable = "Genes"),
  tidy(aov_b2) %>% mutate(variable = "Diet"),
  tidy(aov_b3) %>% mutate(variable = "Physical Activity")
)

aov_belief %>%
  gt() %>%
  cols_move_to_start(columns = variable) %>%
  tab_header(title = "Omnibus ANOVA: Relationship Between Conditions and Beliefs About Factors That Influence Weight")

## Treatment Expectations----
### Pos/Neg Expectations----

#ANOVA
aov_negex <- aov(neg_expect ~ Condition, data=glp1) # significant
aov_negex %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Negative Treatment Expectation Means")

aov_posex <- aov(pos_expect ~ Condition, data=glp1) # not significant
aov_posex %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Positive Treatment Expectation Means") 

#Neg Expectations T-test
negex_ttest <- pairwise.t.test(glp1$neg_expect, glp1$Condition, p.adjust.method = "bonferroni")
negex_ttest %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Negative Treatment Expectations") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

# Neg Ex Mean & SD Table
negex_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(neg_expect, na.rm=TRUE), 
    SD = sd(neg_expect,na.rm=TRUE))

# Neg Expectations Visualization
ggplot(negex_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Negative Expectation Means",
    title = "Negative Expectation Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

### Risk----

#ANOVA
aov_risk <- aov(AddtlTreatmentBelief_4~Condition, data=glp1) # significant
aov_risk %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Perceived Risk Means")

#Risk t-test
risk_tt <- pairwise.t.test(glp1$AddtlTreatmentBelief_4, glp1$Condition, p.adjust.method = "bonferroni")
risk_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Perceived Risk") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

risk_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(AddtlTreatmentBelief_4, na.rm=TRUE), 
    SD = sd(AddtlTreatmentBelief_4,na.rm=TRUE))

ggplot(risk_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Perceived Risk Means",
    title = "Perceived Risk Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 
## Treatment Evaluations ----
  ### Perceived Legitimacy----
aov_legit <- aov(legit_score ~ Condition, data=glp1) # significant
aov_legit %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Legitimacy Scores Across Conditions")

legit_tt <- pairwise.t.test(glp1$legit_score, glp1$Condition, p.adjust.method = "bonferroni")
legit_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Perceived Legitimacy") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

legit_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(legit_score, na.rm=TRUE), 
    SD = sd(legit_score,na.rm=TRUE))

ggplot(legit_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Perceived Legitimacy Means",
    title = "Perceived Legitimacy Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 
  ### Perceived Naturalness----
aov_nat <- aov(nat_score ~ Condition, data=glp1) # significant
aov_nat %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Naturalness Scores Across Conditions")

nat_tt <- pairwise.t.test(glp1$nat_score, glp1$Condition, p.adjust.method = "bonferroni")
nat_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Perceived Naturalness") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

nat_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(nat_score, na.rm=TRUE), 
    SD = sd(nat_score,na.rm=TRUE))

ggplot(nat_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Perceived Naturalness Means",
    title = "Perceived Naturalness Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

  ### Perceived Effort----
aov_effort <- aov(effort_score ~ Condition, data=glp1) # significant
aov_effort %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Effort Scores Across Conditions")

effort_tt <- pairwise.t.test(glp1$effort_score, glp1$Condition, p.adjust.method = "bonferroni")
effort_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Perceived Effort") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

effort_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(effort_score, na.rm=TRUE), 
    SD = sd(effort_score,na.rm=TRUE))

ggplot(effort_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Perceived Effort Means",
    title = "Perceived Effort Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

  ### Perceived Morality----
aov_moral <- aov(morality_score ~ Condition, data=glp1) # significant
aov_moral %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Morality Scores Across Conditions")

moral_ttest <- pairwise.t.test(glp1$morality_score, glp1$Condition, p.adjust.method = "bonferroni")
moral_ttest %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Perceived Morality") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

moral_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(morality_score, na.rm=TRUE), 
    SD = sd(morality_score,na.rm=TRUE))

ggplot(moral_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Perceived Morality Means",
    title = "Perceived Morality Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

  ### Shortcut Beliefs----
aov_sb <- aov(sbeliefs_avg ~ Condition, data=glp1) # significant
aov_sb %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Shortcut Belief Scores Across Conditions")

sb_tt <- pairwise.t.test(glp1$sbeliefs_avg, glp1$Condition, p.adjust.method = "bonferroni")
sb_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Shortcut Beliefs") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

sb_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(sbeliefs_avg, na.rm=TRUE), 
    SD = sd(sbeliefs_avg,na.rm=TRUE))

ggplot(sb_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Shortcut Belief Means",
    title = "Shortcut Belief Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

## Treatment Acceptance ----
  ### Insurance Coverage Support----
aov_ic <- aov(AddtlTreatmentBelief_5 ~ Condition, data=glp1) # significant
aov_ic %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Insurance Coverage Opinion Across Conditions")

ic_tt <- pairwise.t.test(glp1$AddtlTreatmentBelief_5, glp1$Condition, p.adjust.method = "bonferroni")
ic_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Insurance Coverage Opinion") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

ic_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(AddtlTreatmentBelief_5, na.rm=TRUE), 
    SD = sd(AddtlTreatmentBelief_5,na.rm=TRUE))

ggplot(ic_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Insurance Coverage Support Means",
    title = "Insurance Coverage Support Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

  ### Perceived Approval of Treatment----
aov_approval <- aov(AddtlTreatmentBelief_6 ~ Condition, data=glp1) # significant
aov_approval %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Perceived Approval Scores Across Conditions")

approval_tt <- pairwise.t.test(glp1$AddtlTreatmentBelief_6, glp1$Condition, p.adjust.method = "bonferroni")
approval_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Perceived Approval Scores") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

approval_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(AddtlTreatmentBelief_6, na.rm=TRUE), 
    SD = sd(AddtlTreatmentBelief_6,na.rm=TRUE))

ggplot(approval_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Perceived Approval Means",
    title = "Perceived Approval Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

  ### Interest in Using Treatment----
aov_interest <- aov(InterestUseTreatment ~ Condition, data=glp1) # significant
aov_interest %>%
  tidy() %>%
  gt() %>%
  tab_header(title = "Omnibus ANOVA Comparing Mean Interest Scores Across Conditions")

approval_tt <- pairwise.t.test(glp1$InterestUseTreatment, glp1$Condition, p.adjust.method = "bonferroni")
approval_tt %>%
  tidy() %>%
  mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
         p.value = paste0(p.value, stars)) %>%
  gt() %>%
  tab_header(title="Bonferroni-Adjusted Pairwise T-Tests for Interest Scores") %>%
  cols_label(group1 = "Condition 1", group2="Condition 2", p.value="P-Value") %>%
  tab_footnote(
    footnote = "Significance Labeling: * p<0.05, ** p<0.01, *** p<0.001"
  ) %>%
  cols_hide(stars)

interest_meanSD <- glp1 %>%
  group_by(Condition) %>%
  summarize(
    Mean = mean(InterestUseTreatment, na.rm=TRUE), 
    SD = sd(InterestUseTreatment,na.rm=TRUE))

ggplot(interest_meanSD, aes(x = Condition, y = Mean)) +
  geom_col(fill = "darkseagreen", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2) +
  geom_text(aes(label = round(Mean, 2)), vjust = -1.5, size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(
    x = "Condition",
    y = "Uptake Interest Means",
    title = "Uptake Interest Means by Condition"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) 

# Moderation Analysis ----

## Run each outcome variable as dependent var for the three moderators ----
glp1$WeightScale <- as.factor(glp1$WeightScale)

tidy_aov <- function(model, label) {
  model %>%
    tidy() %>%
    mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
           p.value = ifelse(is.na(p.value), NA_character_, paste0(p.value, stars)),
           Moderator = label)
} #tidy_aov converts the anova table to tidy format and adds p-value stars to significant values

mods <- function(x,y) {
  fit <- function(rhs) aov(reformulate(rhs, response = x), data = glp1)
  
  aov_sex <- tidy_aov(fit("Condition*Sex"), "Sex")
  aov_glp1 <- tidy_aov(fit("Condition*glp1_use"), "GLP-1 Use")
  aov_weight <- tidy_aov(fit("Condition*WeightScale"), "Weight Scale")
  
  moderators <- bind_rows(aov_sex, aov_glp1, aov_weight)
  
  moderators %>%
    gt() %>%
    tab_header(title = paste0("Factorial ANOVAs Evaluating Moderation on Condition &"," ", y)) %>%
    cols_label(term = "Term", statistic = "F statistic") %>%
    cols_move_to_start(Moderator) %>%
    sub_missing(missing_text = "-") %>%
    tab_style(
      style = cell_text(weight = "bold"),
      locations = cells_body(
        columns = p.value,
        rows = stars != ""
      )) %>%
    cols_hide(stars) %>%
    cols_align(align = "left") %>%
    text_replace(
      pattern = "^glp1_use$",
      replacement = "GLP-1 Use"
    ) %>%
    text_replace(
      pattern = "^Condition:glp1_use$",
      replacement = "Condition:GLP-1 Use"
    ) %>%
    text_replace(
      pattern = "^WeightScale",
      replacement = "Weight Scale"
    ) %>%
    text_replace(
      pattern = "^Condition:WeightScale$",
      replacement = "Condition:Weight Scale"
    )
} #the mods function does all the heavy lifting, where x = the variable name and y = the name you want to
# use for the title of the moderation table

### Causal Attributions ----

mods("`Beliefs about Weight_1`", "Genetic Causal Attribution")
mods("`Beliefs about Weight_2`", "Diet Causal Attribution")
mods("`Beliefs about Weight_3`", "Physical Activity Causal Attribution")

### Treatment Expectations ----
mods("pos_expect", "Positive Treatment Expectations")
mods("neg_expect", "Negative Treatment Expectations")
mods("AddtlTreatmentBelief_4", "Perceived Risk")

### Treatment Evaluations ----
mods("legit_score", "Perceived Legitimacy")
mods("nat_score", "Perceived Naturalness")
mods("effort_score", "Perceived Effort")
mods("morality_score", "Perceived Morality")
mods("sbeliefs_avg", "Shortcut Beliefs")

### Treatment Acceptance ----
mods("AddtlTreatmentBelief_5", "Insurance Coverage Support")
mods("AddtlTreatmentBelief_6", "Perceived Approval")
mods("InterestUseTreatment", "Uptake Interest")

## Post-hoc moderation analysis ----
### Pairwise Comparisons ----

# Subset pairwise method 

table(glp1$Condition) #Easy way to pull up condition names

tidy_mod <- function(model) {
  model %>%
    tidy() %>%
    mutate(stars = case_when(p.value < 0.001 ~ "***", p.value<0.01 ~ "**", p.value<0.05 ~ "*", TRUE~""), 
           p.value = ifelse(is.na(p.value), NA_character_, paste0(p.value, stars)))
}

pair <- function(var,varname,bin,binname) {
  # Condition 1
  subset_cond1 <- subset(glp1, Condition=="GLP-1/usual care")
  cond1_mod <- tidy_mod(pairwise.t.test(subset_cond1[[var]], subset_cond1[[bin]], p.adjust.method = "bonferroni"))
  
  # Condition 2
  subset_cond2 <- subset(glp1, Condition=="GLP-1/genomics-guided")
  cond2_mod <- tidy_mod(pairwise.t.test(subset_cond2[[var]], subset_cond2[[bin]], p.adjust.method = "bonferroni"))
  
  # Condition 3
  subset_cond3 <- subset(glp1, Condition=="Diet mod/usual care")
  cond3_mod <- tidy_mod(pairwise.t.test(subset_cond3[[var]], subset_cond3[[bin]], p.adjust.method = "bonferroni"))
  
  # Condition 4
  subset_cond4 <- subset(glp1, Condition=="Diet mod/genomics-guided")
  cond4_mod <- tidy_mod(pairwise.t.test(subset_cond4[[var]], subset_cond4[[bin]], p.adjust.method = "bonferroni"))
  
  # Condition 5
  subset_cond5 <- subset(glp1, Condition=="Gene therapy")
  cond5_mod <- tidy_mod(pairwise.t.test(subset_cond5[[var]], subset_cond5[[bin]], p.adjust.method = "bonferroni"))
  
  # Row bind
  subset_pair <- bind_rows(
    "GLP-1/usual care" = cond1_mod,
    "GLP-1/genomics-guided" = cond2_mod,
    "Diet mod/usual care" = cond3_mod,
    "Diet mod/genomics-guided" = cond4_mod,
    "Gene therapy" = cond5_mod,
    .id = "Condition"
  )
  
  subset_pair %>%
    gt() %>%
    cols_label(
      group1 = "Group 1",
      group2 = "Group 2"
    ) %>%
    tab_header(title = paste0("Pairwise Comparisons Between", " ",binname, " and"," ", varname)) %>%
    cols_hide(stars) %>%
    tab_style(
      style = cell_text(weight = "bold"),
      locations = cells_body(
        columns = p.value,
        rows = stars != ""
      ))
}

# Moderation pairwise comparisons 
pair("pos_expect", "Positive Treatment Expectations", "use_bin", "GLP-1 Use")
pair("pos_expect", "Positive Treatment Expectations", "weight_bin", "Weight Status")

pair("InterestUseTreatment", "Treatment Uptake", "use_bin", "GLP-1 Use")
pair("InterestUseTreatment", "Treatment Uptake", "weight_bin", "Weight Status")


# Effects by condition (moderation & main)

main <- function(var, varname, bin, binname) {
  meanSD_cats <- glp1 %>%
    group_by(across(all_of(c("Condition", bin)))) %>%
    summarize(
      Mean = mean(.data[[var]], na.rm = TRUE),
      SD = sd(.data[[var]], na.rm = TRUE),
      n = n()
    )
  
  meanSD_total <- glp1 %>%
    group_by(.data[[bin]]) %>%
    summarize(
      Mean = mean(.data[[var]], na.rm = TRUE),
      SD = sd(.data[[var]], na.rm = TRUE),
      n = n()
    ) %>%
    mutate(Condition= "Total")
  
  glp1_total <- bind_rows(meanSD_cats, meanSD_total)
  glp1_total %>%
    gt() %>%
    tab_header(title = paste0(varname," ", "Means and SDs By ", binname)) %>%
    cols_label(.list = setNames(list(paste0("Condition:", binname)), bin)) %>%
    cols_align(align = "left", columns = all_of(bin))
}

# NOTE: Tables include total means and SDs to examine main effects

# Genetic causal attributions
main("Beliefs about Weight_1", "Genetic Causal Attributions","use_bin","GLP-1 Use")
main("Beliefs about Weight_1", "Genetic Causal Attributions","weight_bin","Weight Status")

# Positive Treatment Expectations
main("pos_expect", "Positive Treatment Expectations","use_bin","GLP-1 Use")
main("pos_expect", "Positive Treatment Expectations","weight_bin","Weight Status")

# Risk
main("AddtlTreatmentBelief_4", "Perceived Treatment Risk","use_bin","GLP-1 Use")
main("AddtlTreatmentBelief_4", "Perceived Treatment Risk","weight_bin","Weight Status")

# Perceived Legitimacy
main("legit_score", "Perceived Treatment Legitimacy","use_bin","GLP-1 Use")
main("legit_score", "Perceived Treatment Legitimacy","weight_bin","Weight Status")

# Perceived Naturalness
main("nat_score", "Perceived Treatment Naturalness","use_bin","GLP-1 Use")
main("nat_score", "Perceived Treatment Naturalness","weight_bin","Weight Status")

# Perceived Effort
main("effort_score", "Perceived Treatment Effort","use_bin","GLP-1 Use")
main("effort_score", "Perceived Treatment Effort","weight_bin","Weight Status")

# Perceived Morality
main("morality_score", "Perceived Treatment Morality","use_bin","GLP-1 Use")
main("morality_score", "Perceived Treatment Morality","weight_bin","Weight Status")

# Shortcut Beliefs
main("sbeliefs_avg", "Shortcut Beliefs","use_bin","GLP-1 Use")
main("sbeliefs_avg", "Shortcut Beliefs","weight_bin","Weight Status")

# Perceived Approval
main("AddtlTreatmentBelief_6", "Perceived Treatment Approval","use_bin","GLP-1 Use")
main("AddtlTreatmentBelief_6", "Perceived Treatment Approval","weight_bin","Weight Status")

# Insurance Coverage Opinions
main("AddtlTreatmentBelief_5", "Insurance Coverage Opinions","use_bin","GLP-1 Use")
main("AddtlTreatmentBelief_5", "Insurance Coverage Opinions","weight_bin","Weight Status")

# Uptake Interest
main("InterestUseTreatment", "Treatment Uptake","use_bin","GLP-1 Use")
main("InterestUseTreatment", "Treatment Uptake","weight_bin","Weight Status")


## Moderation visualizations for interaction vars ----
### GLP-1 (Interest, positive treatment expectations) ----

mp_glp1 <- data.frame(
  varnames = c("InterestUseTreatment", "pos_expect"),
  vartitles = c("Interest in Treatment Uptake", "Positive Treatment Expectations"),
  meanSD_titles = c("interest_meanSD3", "pos_meanSD"),
  modplot_titles = c("modplot_glp1_interest", "modplot_glp1_pos"),
  stringsAsFactors = FALSE
)

for (i in seq_len(nrow(mp_glp1))) {
  
  var <- mp_glp1$varnames[i]
  meanSD_name <- mp_glp1$meanSD_titles[i]
  modplot_name <- mp_glp1$modplot_titles[i]
  
  assign(meanSD_name,
         glp1 %>%
           group_by(Condition, use_bin) %>%
           summarise(Mean = mean(.data[[var]], na.rm = TRUE), SD = sd(.data[[var]], na.rm=TRUE), .groups = "drop")
  )
  
  assign(modplot_name,
         ggplot(data = get(meanSD_name), mapping = aes(x = Condition, y = Mean, fill = use_bin)) +
           geom_col(position = "dodge") +
           scale_fill_manual(values = c('indianred', 'red4')) +
           theme(
             text = element_text(size=10, family = "Times New Roman"),
             plot.title = element_text(size=12,face="italic")) +
           scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
           labs(fill = "GLP-1 Use Status", title = mp_glp1$vartitles[i]) +
           geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2, 
                         position = position_dodge(width = 0.9)) +
           geom_text(aes(y = Mean + SD, label = round(Mean, 2)), vjust = -0.5, 
                     position = position_dodge(width = 0.9), family = "Times New Roman", size=3) + 
           theme(
             axis.title.x = element_text(margin = margin(t = 15)),
             axis.title.y = element_text(margin = margin(r = 15)),
             plot.title = element_text(margin = margin(b = 15)),
             
           )
  )
  
}

library(patchwork)
modplot_glp1_interest / modplot_glp1_pos + plot_layout(guides = "collect") +
  plot_annotation(title = "Comparing Relationships Between Outcome Variables and Conditions Moderated By GLP-1 Use",
                  theme = theme(plot.title = element_text(size = 14, face = "bold", family = "Times New Roman")))

### Weight status (Interest, positive treatment expectations) ----

mp_weight <- data.frame(
  varnames = c("InterestUseTreatment", "pos_expect"),
  vartitles = c("Interest in Treatment Uptake", "Positive Treatment Expectations"),
  meanSD_titles = c("interest_meanSD3", "pos_meanSD"),
  modplot_titles = c("modplot_weight_interest", "modplot_weight_pos"),
  stringsAsFactors = FALSE
)


for (i in seq_len(nrow(mp_weight))) {
  
  var <- mp_weight$varnames[i]
  meanSD_name <- mp_weight$meanSD_titles[i]
  modplot_name <- mp_weight$modplot_titles[i]
  
  assign(meanSD_name,
         glp1 %>%
           group_by(Condition, weight_bin) %>%
           summarise(Mean = mean(.data[[var]], na.rm = TRUE), SD = sd(.data[[var]], na.rm=TRUE), .groups = "drop")
  )
  
  assign(modplot_name,
         ggplot(data = get(meanSD_name), mapping = aes(x = Condition, y = Mean, fill = weight_bin)) +
           geom_col(position = "dodge") +
           scale_fill_manual(values = c('indianred', 'red4')) +
           theme(
             text = element_text(size=10, family = "Times New Roman"),
             plot.title = element_text(size=12,face="italic")) +
           scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
           labs(fill = "Weight Status", title = mp_glp1$vartitles[i]) +
           geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), width = 0.2, 
                         position = position_dodge(width = 0.9)) +
           geom_text(aes(y = Mean + SD, label = round(Mean, 2)), vjust = -0.5, 
                     position = position_dodge(width = 0.9), family = "Times New Roman", size=3) + 
           theme(
             axis.title.x = element_text(margin = margin(t = 15)),
             axis.title.y = element_text(margin = margin(r = 15)),
             plot.title = element_text(margin = margin(b = 15)),
             
           )
  )
}

library(patchwork)
(modplot_weight_interest / modplot_weight_pos) + plot_layout(guides = "collect") +
  plot_annotation(title = "Comparing Relationships Between Outcome Variables and Conditions Moderated By GLP-1 Use",
                  theme = theme(plot.title = element_text(size = 14, face = "bold", family = "Times New Roman")))

# Demographic Table ----

demo_tab <- DemographicTable(data = glp1, groups = 'Condition', include = c('Age', 'Sex', 'Race', 'Education','Household Income', 'WeightScale', 'glp1_use'), compare = FALSE) |>
  as_flextable()
print(demo_tab)

## Chi-Square Analysis for Demographic Variables & Condition ----

glp1 <- rename(glp1, "GLP-1 Use" = "glp1_use")
 
chi_label <- c("Age", "Education", "Ethnicity", "Race","GLP-1 Use", "WeightScale","Household Income", "Sex")
               
chi_results <- list()
for(i in chi_label) {
  chi_results[[i]] <- chisq.test(glp1[[i]], glp1$Condition) 
}
sum_chi <- map_dfr(chi_results,tidy, .id="Variable")
gt(sum_chi)

for (i in chi_label) {
  print(chi_results[[i]])
}

# We used the statistics and p-values in the main demographics table


# Corr Table for Outcome Variables ####
outcomes_cortable <- glp1[, c("Beliefs about Weight_1", "Beliefs about Weight_2", "Beliefs about Weight_3",
                              "pos_expect","neg_expect","AddtlTreatmentBelief_4",
                              "legit_score","nat_score", "effort_score", "morality_score", "sbeliefs_avg",
                              "AddtlTreatmentBelief_5","AddtlTreatmentBelief_6", "InterestUseTreatment")]

label <- c(
  pos_expect = "Positive Treatment Expectations",
  neg_expect = "Negative Treatment Expectations",
  InterestUseTreatment = "Interest in Using Treatment",
  sbeliefs_avg = "Shortcut Beliefs",
  effort_score = "Perceived Effort",
  "Beliefs about Weight_1" = "Genetic Causal Attributions",
  "Beliefs about Weight_2" = "Diet Causal Attributions",
  "Beliefs about Weight_3" = "Physical Activity Attributions",
  legit_score = "Perceived Treatment Legitimacy",
  nat_score = "Perceived Treatment Naturalness",
  morality_score = "Perceived Treatment Morality",
  AddtlTreatmentBelief_6 = "Perceived Treatment Normativity",
  AddtlTreatmentBelief_5 = "Insurance Coverage Opinions",
  AddtlTreatmentBelief_4 = "Perceived Treatment Risk"
)

label <- label[colnames(outcomes_cortable)]
colnames(outcomes_cortable) <- unname(label)

mat <- as.matrix(outcomes_cortable)
p_mat <- cor_pmat(mat, method = "pearson")


corr_mat  <- cor(mat, method = "pearson", use = "complete.obs")
p_mat <- cor_pmat(outcomes_cortable, method = "pearson")
corr_outcome <- ggcorrplot(
  corr_mat,
  type = "lower",
  lab = TRUE,
  lab_size = 3,
  sig.stars = TRUE,
  p.mat = p_mat,
  legend.title = "r") +
  theme(text = element_text(family = "Times New Roman"),
        geom = element_geom(family = "Times New Roman"))

corr_outcome

# Score validation ----

#Score validation includes all measurements that were the average of several survey items

#Treatment expectations
cronbach.alpha(glp1[, c("Treatment Expect_1","Treatment Expect_3","Treatment Expect_5")], na.rm=TRUE)
cronbach.alpha(glp1[, c("Treatment Expect_2", "Treatment Expect_4", "Treatment Expect_6")], na.rm=TRUE)

#Shortcut beliefs
cronbach.alpha(glp1[, c("Shortcut Beliefs_1", "Shortcut Beliefs_2", "rev_sb3", "rev_sb4")], na.rm=TRUE)

#Perceived Legitimacy
cronbach.alpha(glp1[, c("PTreatmentLegit_1","PTreatmentLegit_2","PTreatmentLegit_3")], na.rm=TRUE)

#Perceived Effort
cronbach.alpha(glp1[, c("Percieved Effort_1","Percieved Effort_2","Percieved Effort_3")], na.rm=TRUE)

#Treatment Naturalness
cronbach.alpha(glp1[, c("TreatmentNaturalness_1","rev_nat2","rev_nat3")], na.rm=TRUE)

#Perceived Morality
cronbach.alpha(glp1[,c("AddtlTreatmentBelief_1","AddtlTreatmentBelief_2","AddtlTreatmentBelief_3")], na.rm=TRUE)


