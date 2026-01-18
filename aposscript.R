install.packages('tidytuesdayR')
library(tidytuesdayR)

tuesdata <-tidytuesdayR::tt_load(2026, week = 3)

apod <- tuesdata$apod


summary(apod)

View(apod)

df <-apod 

df %>% 
  mutate(cosmo_neb = case_when(
    str_detect(explanation, regex("nebula(s|e)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_cluster = case_when(
    str_detect(explanation, regex("cluster(s)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  select(explanation, cosmo_cluster)
 
df %>% 
  mutate(cosmo_neb = case_when(
    str_detect(explanation, regex("nebula(s|e)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_cluster = case_when(
    str_detect(explanation, regex("cluster(s)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_galaxy = case_when(
    str_detect(explanation, regex("galax(y|(ie|s?)?)?", ignore_case = TRUE )) ~ 1, 
    TRUE ~ 0
  )) %>% 
  select(explanation, cosmo_galaxy)

df %>% 
  mutate(cosmo_neb = case_when(
    str_detect(explanation, regex("nebula(s|e)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_cluster = case_when(
    str_detect(explanation, regex("cluster(s)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_galaxy = case_when(
    str_detect(explanation, regex("galax(y|(ie|s?)?)?", ignore_case = TRUE )) ~ 1, 
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_moon = case_when(
    str_detect(explanation, regex("moon(s)?", ignore_case = TRUE)) ~1,
    TRUE ~ 0
  )) %>% 
  select(explanation, cosmo_moon)

df_result <-df %>% 
  mutate(cosmo_neb = case_when(
    str_detect(explanation, regex("nebula(s|e)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_cluster = case_when(
    str_detect(explanation, regex("cluster(s)?", ignore_case = TRUE)) ~ 1,
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_galaxy = case_when(
    str_detect(explanation, regex("galax(y|(ie|s?)?)?", ignore_case = TRUE )) ~ 1, 
    TRUE ~ 0
  )) %>% 
  mutate(cosmo_moon = case_when(
    str_detect(explanation, regex("moon(s)?", ignore_case = TRUE)) ~1,
    TRUE ~ 0
  ))

df_result
df <-df_result

df %>% 
  mutate(cosmo_other = if_else(
    cosmo_cluster == 0 & cosmo_galaxy == 0 & cosmo_moon == 0 & cosmo_neb == 0, 1, 0
  )) %>% 
  select(explanation, cosmo_neb, cosmo_other)

df_result <-df %>% 
  mutate(cosmo_other = if_else(
    cosmo_cluster == 0 & cosmo_galaxy == 0 & cosmo_moon == 0 & cosmo_neb == 0, 1, 0
  )) 
df_result

#Below is not needed because we are working with categorial data
#and the below assumes that we are working with continous data

df_long <-df_result %>% 
  pivot_longer(
    cols = c(cosmo_neb, cosmo_cluster, cosmo_galaxy, cosmo_moon, cosmo_other),
    names_to = "variable",
    values_to = "detected"
  )

df_long
  )

df_plot <-df_long %>% 
  count(variable, detected) %>% 
  group_by(variable) %>% 
  mutate(prop = n /sum(n))

df_plot

df_plot$variable <-recode(
  df_plot$variable,
  cosmo_neb = "Nebula",
  cosmo_galaxy = "Galaxy",
  cosmo_moon = "Moon",
  cosmo_cluster = "Cluster",
  cosmo_other = "Other Phenomena"
)

ggplot(df_plot, aes(x = variable, y = prop, fill = detected)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = NULL,
    y = "Proportion",
    title = "Proportion of Common Astronomical Phenomena Mentioned",
    caption = "Note: Detection based on str_detect(); observations may match multiple categories.",
    fill = "Detected"
  ) +
  theme_bw()


#this is where the new categorical data process starts, but didn't work 


df_result <- df_result %>%
  rename(
    Nebula  = cosmo_neb,
    Galaxy  = cosmo_galaxy,
    Moon    = cosmo_moon,
    Cluster = cosmo_cluster,
    'Other Phenomena' = cosmo_other #backticks on tilda key not quotes
  )

df_long <-df_result %>% 
  pivot_longer(
    cols = c(Nebula, Galaxy, Moon, Cluster, `Other Phenomena`),
    names_to = "variable",
    values_to = "detected"
  )

df_plot <-df_long %>% 
  count(variable, detected) %>% 
  group_by(variable) %>% 
  mutate(prop = n / sum(n)) %>% 
  ungroup() %>% 
  mutate(
    detected = factor(
      detected,
      levels = c(FALSE, TRUE), #this is where it all went wrong. We needed to convert the dummy variables to as.logical in order to use this
      labels = c("Not Detected", "Detected")
    )
  


ggplot(df_plot, aes(x = variable, y = prop, fill = detected)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = scales::percent)+
  labs(
    x = NULL,
    y = "Proportion",
    title = "Proportion of Common Astronomical Phenomena Mentioned",
    fill = NULL,
    caption = "Note: Indicators derived via str_detect(); overlaps allowed, except for Other Phemonena"
  ) +
  theme_minimal()


#below using the as.logic and as a categorical variable


#selected only the columns needed
df_result <-df_result %>% 
  select(cosmo_neb, cosmo_cluster, cosmo_galaxy, cosmo_moon, cosmo_other)

df_result

df_result <- df_result %>%
  rename(
    Nebula  = cosmo_neb,
    Galaxy  = cosmo_galaxy,
    Moon    = cosmo_moon,
    Cluster = cosmo_cluster,
    `Other Phenomena` = cosmo_other
  )


#dummy varibles need to be counted via pivots otherwise you can't count
df_long <-df_result %>% 
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "detected"
  )

#the change into categorical
df_long <- df_long %>%
  mutate(detected = as.logical(detected))

#taking the data and setting it up for ploting
df_plot <-df_long %>% 
  count(variable, detected) %>% 
  group_by(variable) %>% 
  mutate(prop = n / sum(n)) %>% 
  ungroup() %>% 
  mutate(
    detected = factor(
      detected,
      levels = c(TRUE, FALSE),
      labels = c("Detected", "Not Detected"))
  )  
    
  
ggplot(df_plot, aes(x = variable, y = prop, fill = detected)) +
      geom_col(width = 0.7) +
      scale_y_continuous(labels = scales::percent)+
      labs(
        x = NULL,
        y = "Proportion",
        title = "Proportion of Common Astronomical Phenomena Photographed for APOD",
        subtitle = "A #tidyTuesday plot",
        fill = NULL,
        caption = "Note: Indicators derived via str_detect(); overlaps allowed, except for Other Phemonena"
      ) +
      theme_minimal()+
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)# <-- centers the title
  )
    

table(df_plot$variable, df_plot$detected) #this showed where the error was happening with the logical functions