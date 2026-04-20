#Install and load R packages
options("install.lock"=FALSE)
install.packages("ggplot2")
install.packages("dplyr")
install.packages("reshape2")
install.packages("tidyr")
install.packages("RColorBrewer")

#Set Working Directory
setwd("C:/Users/jenny/Dropbox/My PC (DESKTOP-SK1MO6H)/Documents/Jenny/XR Research/Membership Survey")

#Load packages
library(readr)
library(ggplot2)
library(dplyr)
library(reshape2)
library(tidyr)
library(RColorBrewer)

#Import data set
membership_dataset_for_analysis_in_R <- read_csv("membership_dataset_for_analysis_in_R.csv")

#Create data set with valid records (n=1375)
data_final <- subset(membership_dataset_for_analysis_in_R, AttnCheckConsentPassed != "0")
View(data_final)

#Create a graph for past engagement - attended event

#Create past engagament graphic
#Arrange data (takes selected columns from the dataframe and turns them into a summary by Likert Scale chosen)
summary_data_past_participation <- data_final %>%
  pivot_longer(cols = c(PastParticipation_1, PastParticipation_2, PastParticipation_3, PastParticipation_4, PastParticipation_5, PastParticipation_6), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
past_engagement_graphic <- ggplot(na.omit(summary_data_past_participation), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Past Participation",
       y = "Count",
       fill = "Type of Activity") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
    scale_fill_discrete(
    labels = c("PastParticipation_1" = "Attend events", 
               "PastParticipation_2" = "Organise events", 
               "PastParticipation_3" = "Engaged in outreach",
               "PastParticipation_4" = "Back-office volunteering",
               "PastParticipation_5" = "Online activism",
               "PastParticipation_6" = "Raised or donated money")
  )
print(past_engagement_graphic)

#Create barchart of location
region <- data_final %>% select(Education, Region)
print(region)

graphic_region <- ggplot(na.omit(region), aes(x = factor(Region))) +
  geom_bar(stat = "count", fill = "#14aa37") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  labs(title = NULL, x = "Region", y = "Count")
print(graphic_region)

#Create barchart of perceptions of repression
#Arrange data (takes selected columns from the dataframe and turns them into a summary by Likert Scale chosen)
summary_data_percep_repression <- data_final %>%
  pivot_longer(cols = c(PerceivedRisk_1, PerceivedRisk_2, PerceivedRisk_3, PerceivedRisk_4), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
percep_repression_graphic <- ggplot(na.omit(summary_data_percep_repression), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Perception of Likelihood of Behaviour",
       y = "Count",
       fill = "Repression Behaviour") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Not at all", "2" = "A little", "3" = "Moderately", "4" = "A lot", "5" = "Extremely")  
  ) +
  scale_fill_discrete(
    labels = c("PerceivedRisk_1" = "Surveillance", 
               "PerceivedRisk_2" = "Arrest", 
               "PerceivedRisk_3" = "Fines",
               "PerceivedRisk_4" = "Jail time")
  )
print(percep_repression_graphic)

#Social Idenitification Variables
#SI dataframe
data_SI <- data_final %>% select(SocialIdentification_1, SocialIdentification_2, SocialIdentification_3, SocialIdentification_4, SocialIdentification_5)

#Bargraph of I see myself as a member of XR
graphic_SI1 <- ggplot(na.omit(data_SI), aes(x = factor(SocialIdentification_1))) +
  geom_bar(stat = "count", fill = "#14aa37") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  labs(title = NULL, x = "I see myself as a member of XR", y = "Count") + 
  scale_x_discrete(
    labels = c("1" = "Strongly disagree", "2" = "Disagree", "3" = "Neutral", "4" = "Agree", "5" = "Strongly agree")  
  )
print(graphic_SI1)

#Bargraph of I identify with members of XR
graphic_SI2 <- ggplot(na.omit(data_SI), aes(x = factor(SocialIdentification_2))) +
  geom_bar(stat = "count", fill = "#14aa37") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  labs(title = NULL, x = "I identify with members of XR", y = "Count") + 
  scale_x_discrete(
    labels = c("1" = "Strongly disagree", "2" = "Disagree", "3" = "Neutral", "4" = "Agree", "5" = "Strongly agree")  
  )
print(graphic_SI2)

#Bargraph of I feel strong ties with XR
graphic_SI3 <- ggplot(na.omit(data_SI), aes(x = factor(SocialIdentification_3))) +
  geom_bar(stat = "count", fill = "#14aa37") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  labs(title = NULL, x = "I feel strong ties with XR", y = "Count") + 
  scale_x_discrete(
    labels = c("1" = "Strongly disagree", "2" = "Disagree", "3" = "Neutral", "4" = "Agree", "5" = "Strongly agree")  
  )
print(graphic_SI3)

#Bargraph of I identify with members of the climate protest
graphic_SI4 <- ggplot(na.omit(data_SI), aes(x = factor(SocialIdentification_4))) +
  geom_bar(stat = "count", fill = "#14aa37") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  labs(title = NULL, x = "I identify with members of the climate protest", y = "Count") + 
  scale_x_discrete(
    labels = c("1" = "Strongly disagree", "2" = "Disagree", "3" = "Neutral", "4" = "Agree", "5" = "Strongly agree")  
  )
print(graphic_SI4)

#Bargraph of I see myself as part of the climate protest movement
graphic_SI5 <- ggplot(na.omit(data_SI), aes(x = factor(SocialIdentification_5))) +
  geom_bar(stat = "count", fill = "#14aa37") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  labs(title = NULL, x = "I see myself as part of the climate protest movement", y = "Count") + 
  scale_x_discrete(
    labels = c("1" = "Strongly disagree", "2" = "Disagree", "3" = "Neutral", "4" = "Agree", "5" = "Strongly agree")  
  )
print(graphic_SI5)

#Attitudes to XR
#Pivot variables
summary_data_attitudes_XR <- data_final %>%
  pivot_longer(cols = c(AngerEmotionsXR_1, EmotionsXR_2, EmotionsXR_3, EmotionsXR_4, EmotionsXR_5, EmotionsXR_6), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
past_engagement_graphic <- ggplot(na.omit(summary_data_attitudes_XR), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "When engaging with XR, how much do you feel the following emotions?",
       y = "Count",
       fill = "Emotion") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Not at all", "2" = "A little", "3" = "Moderately", "4" = "A lot", "5" = "Extremely")  
  ) +
  scale_fill_discrete(
    labels = c("AngerEmotionsXR_1" = "Anger", 
               "EmotionsXR_2" = "Indifference", 
               "EmotionsXR_3" = "Fear",
               "EmotionsXR_4" = "Joy",
               "EmotionsXR_5" = "Pride",
               "EmotionsXR_6" = "Hope")
  )
print(past_engagement_graphic)


#Collective Efficacy
#Pivot variables
summary_data_CE <- data_final %>%
  pivot_longer(cols = c(CollectiveEfficacy_1, CollectiveEfficacy_2, CollectiveEfficacy_3, CollectiveEfficacy_4, CollectiveEfficacy_5, CollectiveEfficacy_6, CollectiveEfficacy_7), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
CE_graphic <- ggplot(na.omit(summary_data_CE), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "To what extent do you think climate activism in the UK is effective in the following goals?",
       y = "Count",
       fill = "Goal") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Not at all", "2" = "To a minimal extent", "3" = "Somewhat", "4" = "To a large extent", "5" = "To a very great extent")  
  ) +
  scale_fill_discrete(
    labels = c("CollectiveEfficacy_1" = "Increasing government protection for populations vulnerable to climate change", 
               "CollectiveEfficacy_2" = "Encouraging government action to rapidly reduce CO2 emissions", 
               "CollectiveEfficacy_3" = "Increasing regulation of companies that pollute the environment",
               "CollectiveEfficacy_4" = "Increasing public support for the climate activist movement",
               "CollectiveEfficacy_5" = "Strengthening solidarity within the climate activist movement",
               "CollectiveEfficacy_6" = "Changing the behaviour of individuals to be more environmentally friendly",
               "CollectiveEfficacy_7" = "Improving media coverage of climate activism")
  )
print(CE_graphic)

#Strategy
#Pivot variables
summary_data_strategy <- data_final %>%
  pivot_longer(cols = c(PermanentShift_, TemporaryShift), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
strategy_graphic <- ggplot(na.omit(summary_data_strategy), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Feelings towards XR policy shifts",
       y = "Count",
       fill = "Strategy shifts") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Positive", "2" = "Negative", "3" = "Neutral", "4" = "Mixed")  
  ) +
  scale_fill_discrete(
    labels = c("PermanentShift_" = "PERMANENT shift in 2023 away from targeted public disruption.", 
               "TemporaryShift" = "TEMPORARY shift for The Big One away from non-violent direct action")
  )
print(strategy_graphic)

#Collective Efficacy
#Pivot variables
summary_data_CE <- data_final %>%
  pivot_longer(cols = c(CollectiveEfficacy_1, CollectiveEfficacy_2, CollectiveEfficacy_3, CollectiveEfficacy_4, CollectiveEfficacy_5, CollectiveEfficacy_6, CollectiveEfficacy_7), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
CE_graphic <- ggplot(na.omit(summary_data_CE), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "To what extent do you think climate activism in the UK is effective in the following goals?",
       y = "Count",
       fill = "Goal") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Not at all", "2" = "To a minimal extent", "3" = "Somewhat", "4" = "To a large extent", "5" = "To a very great extent")  
  ) +
  scale_fill_discrete(
    labels = c("CollectiveEfficacy_1" = "Increasing government protection for populations vulnerable to climate change", 
               "CollectiveEfficacy_2" = "Encouraging government action to rapidly reduce CO2 emissions", 
               "CollectiveEfficacy_3" = "Increasing regulation of companies that pollute the environment",
               "CollectiveEfficacy_4" = "Increasing public support for the climate activist movement",
               "CollectiveEfficacy_5" = "Strengthening solidarity within the climate activist movement",
               "CollectiveEfficacy_6" = "Changing the behaviour of individuals to be more environmentally friendly",
               "CollectiveEfficacy_7" = "Improving media coverage of climate activism")
  )
print(CE_graphic)

#Barrier to engagement
#Pivot variables
summary_data_barriers <- data_final %>%
  pivot_longer(cols = c(Barriers_1, Barriers_2, Barriers_3, Barriers_4, Barriers_5, Barriers_6, Barriers_7, Barriers_8), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
barriers_graphic <- ggplot(na.omit(summary_data_barriers), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Amount the barrier has reduced participation in XR",
       y = "Count",
       fill = "Barrier") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Not at all", "2" = "A little", "3" = "Moderately", "4" = "A lot", "5" = "Extremely")  
  ) +
  scale_fill_discrete(
    labels = c("Barriers_1" = "Other commitments", 
               "Barriers_2" = "Lack of knowlegde of how to get involved", 
               "Barriers_3" = "Disillusionment about XR's approaches",
               "Barriers_4" = "Lack of connection to the movement",
               "Barriers_5" = "Disapproval from other people outside of the movement",
               "Barriers_6" = "Financial restraints",
               "Barriers_7" = "Not feeling represented in XR",
               "Barriers_8" = "Vulnerability to agression or arrest")
  )
print(barriers_graphic)

#Willingness to Participate
#Pivot variables
summary_data_willingness <- data_final %>%
  pivot_longer(cols = c(ActionIntentions_1, ActionIntentions_2, ActionIntentions_3, ActionIntentions_4, ActionIntentions_5, ActionIntentions_8), 
               names_to = "Variable", 
               values_to = "Value")%>%
  group_by(Variable, Value) %>%
  summarise(Count = n(), .groups = "drop")

#Create graphic
willingness_graphic <- ggplot(na.omit(summary_data_willingness), aes(x = as.factor(Value), y = Count, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Willingness to take part in climate action",
       y = "Count",
       fill = "Action") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Extremely unlikely", "2" = "Somewhat unlikely", "3" = "Neither likely or unlikely", "4" = "Likely", "5" = "Extremely likely")  
  ) +
  scale_fill_discrete(
    labels = c("ActionIntentions_1" = "A public demonstration", 
               "ActionIntentions_2" = "A workplace strike", 
               "ActionIntentions_3" = "A company boycott",
               "ActionIntentions_4" = "Sign a petition or open letter",
               "ActionIntentions_5" = "A digital action",
               "ActionIntentions_8" = "Protest outside parliament")
  )
print(willingness_graphic)

#Self-efficacy
#SE dataframe
data_SE <- data_final %>% select(Self_Efficacy, SocialIdentification_1)

#Bargraph of I see myself as a member of XR
graphic_SE <- ggplot(na.omit(data_SE), aes(x = factor(Self_Efficacy))) +
  geom_bar(stat = "count", fill = "#14aa37") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  labs(title = NULL, x = "How much, if at all, do you believe that you, as an individual, can contribute to the climate movement’s success?", y = "Count") + 
  scale_x_discrete(
    labels = c("1" = "Not at all", "2" = "A little", "3" = "Moderately", "4" = "A lot", "5" = "Extremely")  
  )
print(graphic_SE)

#Strategy opinion v past engagement
#Dataset
past_engagment_strat_data <- data_final %>% select(PastParticipation_1, PastParticipation_2, PastParticipation_3, PastParticipation_4, PastParticipation_5, PastParticipation_6, PermanentShift_, TemporaryShift)

#PERMANENT STRATEGY CHANGE
#Bargraph protest v strategy
strategy_v_protest <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_1), fill = as.factor(PermanentShift_))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of attending events",
       y = "Count",
       fill = "Opinion of permanent strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_protest)

#Bargraph organising v strategy
strategy_v_organising <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_2), fill = as.factor(PermanentShift_))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of organising events",
       y = "Count",
       fill = "Opinion of permanent strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_organising)

#Bargraph outreach v strategy
strategy_v_outreach <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_3), fill = as.factor(PermanentShift_))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of engaging in outreach",
       y = "Count",
       fill = "Opinion of permanent strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_outreach)

#Bargraph back-office volunteering v strategy
strategy_v_back_office <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_4), fill = as.factor(PermanentShift_))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of back-office volunteering",
       y = "Count",
       fill = "Opinion of permanent strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_back_office)

#Bargraph online activism v strategy
strategy_v_online_act <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_5), fill = as.factor(PermanentShift_))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of online activism",
       y = "Count",
       fill = "Opinion of permanent strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_online_act)

#Bargraph raised/donated money v strategy
strategy_v_money <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_6), fill = as.factor(PermanentShift_))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of raising/donating money",
       y = "Count",
       fill = "Opinion of permanent strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_money)

#TEMPORARY CHANGE
#Bargraph protest v strategy - temporary
strategy_v_protest_temp <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_1), fill = as.factor(TemporaryShift))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of attending events",
       y = "Count",
       fill = "Opinion of temporary strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_protest_temp)

#Bargraph organising v strategy - temporary
strategy_v_organising_temp <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_2), fill = as.factor(TemporaryShift))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of organising events",
       y = "Count",
       fill = "Opinion of temporary strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_organising_temp)

#Bargraph outreach v strategy - temporary
strategy_v_outreach_temp <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_3), fill = as.factor(TemporaryShift))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of engaging in outreach",
       y = "Count",
       fill = "Opinion of temporary strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_outreach_temp)

#Bargraph back-office volunteering v strategy - temporary
strategy_v_back_office_temp <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_4), fill = as.factor(TemporaryShift))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of back-office volunteering",
       y = "Count",
       fill = "Opinion of temporary strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_back_office_temp)

#Bargraph online activism v strategy - temporary
strategy_v_online_act_temp <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_5), fill = as.factor(TemporaryShift))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of online activism",
       y = "Count",
       fill = "Opinion of temporary strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_online_act_temp)

#Bargraph raised/donated money v strategy - temporary
strategy_v_money_temp <- ggplot(na.omit(past_engagment_strat_data), aes(x = as.factor(PastParticipation_6), fill = as.factor(TemporaryShift))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of raising/donating money",
       y = "Count",
       fill = "Opinion of temporary strategy change") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Positive", 
               "2" = "Negative", 
               "3" = "Neutral",
               "4" = "Mixed")
  )
print(strategy_v_money_temp)

#Ties with XR v past engagement - for Pathways
#Dataset
past_engagment_XR_ties <- data_final %>% select(PastParticipation_1, PastParticipation_2, PastParticipation_3, PastParticipation_4, PastParticipation_5, PastParticipation_6, SocialIdentification_1)

#Bargraph protest v XR ties
XR_ties_v_protest <- ggplot(na.omit(past_engagment_XR_ties), aes(x = as.factor(PastParticipation_1), fill = as.factor(SocialIdentification_1))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of attending events",
       y = "Count",
       fill = "I feel strong ties with XR") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Strongly disagree", 
               "2" = "Disagree", 
               "3" = "Neutral",
               "4" = "Agree",
               "5" = "Strongly agree")
  )
print(XR_ties_v_protest)

#Bargraph organising v XR ties
XR_ties_v_organising <- ggplot(na.omit(past_engagment_XR_ties), aes(x = as.factor(PastParticipation_2), fill = as.factor(SocialIdentification_1))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of organising events",
       y = "Count",
       fill = "I feel strong ties with XR") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Strongly disagree", 
               "2" = "Disagree", 
               "3" = "Neutral",
               "4" = "Agree",
               "5" = "Strongly agree")
  )
print(XR_ties_v_organising)

#Bargraph back-office volunteering v XR ties
XR_ties_v_back_office <- ggplot(na.omit(past_engagment_XR_ties), aes(x = as.factor(PastParticipation_3), fill = as.factor(SocialIdentification_1))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of back office volunteering",
       y = "Count",
       fill = "I feel strong ties with XR") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Strongly disagree", 
               "2" = "Disagree", 
               "3" = "Neutral",
               "4" = "Agree",
               "5" = "Strongly agree")
  )
print(XR_ties_v_back_office)

#Bargraph online activism v XR ties
XR_ties_v_online_act <- ggplot(na.omit(past_engagment_XR_ties), aes(x = as.factor(PastParticipation_5), fill = as.factor(SocialIdentification_1))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of online activism",
       y = "Count",
       fill = "I feel strong ties with XR") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Strongly disagree", 
               "2" = "Disagree", 
               "3" = "Neutral",
               "4" = "Agree",
               "5" = "Strongly agree")
  )
print(XR_ties_v_online_act)

#Bargraph raised/donated money v XR ties
XR_ties_v_money <- ggplot(na.omit(past_engagment_XR_ties), aes(x = as.factor(PastParticipation_6), fill = as.factor(SocialIdentification_1))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Frequency of raising or donation money",
       y = "Count",
       fill = "I feel strong ties with XR") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Never", "2" = "Rarely", "3" = "Occasionally", "4" = "Often", "5" = "Frequently")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Strongly disagree", 
               "2" = "Disagree", 
               "3" = "Neutral",
               "4" = "Agree",
               "5" = "Strongly agree")
  )
print(XR_ties_v_money)


#Ties with XR v past engagement - for Pathways
#Dataset
action_intentions_XR_ties <- data_final %>% select(ActionIntentions_1, SocialIdentification_1)

#Bargraph protest v XR ties
XR_ties_v_future_protest <- ggplot(na.omit(action_intentions_XR_ties), aes(x = as.factor(ActionIntentions_1), fill = as.factor(SocialIdentification_1))) +
  geom_bar(position = "dodge", width = 0.8) +
  labs(title = NULL,
       x = "Willingness to protest in the future",
       y = "Count",
       fill = "I feel strong ties with XR") +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(), axis.line = element_line(colour = "black")) +
  scale_x_discrete(
    labels = c("1" = "Extremely unlikely", "2" = "Unlikely", "3" = "Neither likely or unlikely", "4" = "Likely", "5" = "Extremely likely")  
  ) +
  scale_fill_discrete(
    labels = c("1" = "Strongly disagree", 
               "2" = "Disagree", 
               "3" = "Neutral",
               "4" = "Agree",
               "5" = "Strongly agree")
  )
print(XR_ties_v_future_protest)