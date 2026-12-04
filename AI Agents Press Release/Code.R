rm(list=ls())

library(tidyverse)
options(dplyr.summarise.inform = FALSE)

setwd(str_replace(getwd(),
                  "AI Agents Press Release",
                  "Data/"))
yougov = read_csv("CFAI0001_OUTPUT_strings.csv")

#### Data Visualizations #######################################################
yougov = rename(yougov, "ai_agents"="Q6")

# Overall
yougov %>%
  group_by(ai_agents) %>%
  summarize(weighted_count = sum(weight)) %>%
  mutate(weighted_prop = weighted_count / sum(weighted_count),
         pid3="Overall") %>%
  mutate(ai_agents = factor(ai_agents, levels=c("Don’t know",
                                                "Strongly agree",
                                                "Somewhat agree",
                                                "Neutral",
                                                "Somewhat disagree",
                                                "Strongly disagree"))) %>%
  arrange(ai_agents) %>%
  mutate(cum_weighted_prop = cumsum(weighted_prop)) %>% # for plotting text labels
  ggplot(aes(x=pid3, 
             y=weighted_prop, 
             fill=ai_agents)) +
  geom_bar(stat="identity", position="stack") +
  geom_text(aes(y=1.06-cum_weighted_prop,
                label=ifelse(ai_agents %in% c("Strongly disagree", "Somewhat disagree"),
                             paste0(as.character(round(weighted_prop*100)), "%"),
                             "")),
            color="white",
            size=7.5,
            fontface="bold") +
  coord_flip() +
  scale_fill_manual(values=c("Don’t know" = "#A9A9A9",
                             "Strongly agree" = "#2C7BB6",
                             "Somewhat agree" = "#ABD9E9",
                             "Neutral" = "#FFFFBF",
                             "Somewhat disagree" = "#FDAE61",
                             "Strongly disagree" = "#D7191C"),
                    breaks=c("Strongly disagree",
                             "Somewhat disagree",
                             "Neutral",
                             "Somewhat agree",
                             "Strongly agree",
                             "Don’t know")) +
  scale_y_continuous(labels=scales::percent_format()) +
  labs(y="% of Respondents",
       x="",
       fill="") +
  theme_minimal() +
  theme(axis.text=element_text(size=16),
        axis.title=element_text(size=20, face="bold"),
        legend.position="bottom",
        legend.text=element_text(size=16))

# By party identification (Democrat, Republican, independent)
yougov %>% # broken down by party
  filter(pid3 %in% c("Democrat",
                     "Republican",
                     "Independent")) %>%
  group_by(pid3,
           ai_agents) %>%
  summarize(weighted_count = sum(weight)) %>%
  mutate(weighted_prop = weighted_count / sum(weighted_count)) %>%
  mutate(pid3 = factor(pid3, levels = c("Independent",
                                        "Republican",
                                        "Democrat")),
         ai_agents = factor(ai_agents, levels=c("Don’t know",
                                                "Strongly agree",
                                                "Somewhat agree",
                                                "Neutral",
                                                "Somewhat disagree",
                                                "Strongly disagree"))) %>%
  arrange(ai_agents) %>%
  mutate(cum_weighted_prop = cumsum(weighted_prop)) %>%
  ggplot(aes(x=pid3, 
             y=weighted_prop, 
             fill=ai_agents)) +
  geom_bar(stat="identity", position="stack") +
  geom_text(aes(y=1.06-cum_weighted_prop,
                label=ifelse(ai_agents %in% c("Strongly disagree", "Somewhat disagree"),
                             paste0(as.character(round(weighted_prop*100)), "%"),
                             "")),
            color="white",
            size=7.5,
            fontface="bold") +
  coord_flip() +
  scale_fill_manual(values=c("Strongly agree" = "#2C7BB6",
                             "Somewhat agree" = "#ABD9E9",
                             "Neutral" = "#FFFFBF",
                             "Somewhat disagree" = "#FDAE61",
                             "Strongly disagree" = "#D7191C",
                             "Don’t know" = "#A9A9A9"),
                    breaks=c("Strongly disagree",
                             "Somewhat disagree",
                             "Neutral",
                             "Somewhat agree",
                             "Strongly agree",
                             "Don’t know")) +
  scale_y_continuous(labels=scales::percent_format()) +
  labs(y="% of Respondents",
       x="",
       fill="") +
  theme_minimal() +
  theme(axis.text=element_text(size=16),
        axis.title=element_text(size=20, face="bold"),
        legend.position="bottom",
        legend.text=element_text(size=16))
