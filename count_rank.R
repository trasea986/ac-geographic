library(tidyverse)
library(fishualize)
library(ggrepel)
library(rfishbase)

#color options
spp <- fishualize::fish_palettes()
dt <- rfishbase::species(gsub("_"," ", spp))
fishualize(n = 6, option = "Oncorhynchus_nerka", end = 0.9)
fishualize(n = 6, option = "Etheostoma_spectabile", end = 0.9)
fishualize(n = 6, option = "Lepomis_megalotis", end = 0.9)
fishualize(n = 6, option = "Salvelinus_fontinalis", end = 0.9)

#load data
df <- read.csv("AC_Habitat Wheel Simplification Form (Responses) - Form Responses 9.csv")

#remove timestamp
df$Timestamp <- NULL

#make data long format
df_long <- df %>% 
  pivot_longer(cols = c(1:36), names_to =c("Metric"), values_to = c("Response"))

#get average value
df_long_sum <- df_long %>% 
  group_by(Metric) %>% 
  summarize(mean = mean(Response, na.rm = TRUE), sd = sd(Response, na.rm = TRUE)) %>%
  arrange(desc(mean))

#view response for any single type
df_long %>% 
  filter(Metric == "Demography..Recruitment") %>% 
  ggplot(aes(x = Response))+
  geom_histogram() +
  theme_classic()

#view all traits
ggplot(df_long_sum, aes(x = reorder(Metric, -mean), y = mean)) +
  geom_col() +
  theme_classic()+
  geom_hline(yintercept = 1, color = "blue") + 
  geom_hline(yintercept = 2, color = "blue") + 
  geom_hline(yintercept = 3, color = "blue") + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))+
  labs(x = "Trait", y = "Mean Score")


#focus on what is most variable
ggplot(df_long_sum, aes(x =reorder(Metric, -sd), y = sd)) +
  geom_col() +
  theme_classic()+
  geom_hline(yintercept = mean(df_long_sum$sd), color = "blue") + 
  geom_hline(yintercept = 0.5, color = "darkgreen")+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))

#write.csv(file = "./df_long_sum.csv", df_long_sum, row.names = FALSE)


#df with categories for color coding
df_long_sum_cat <- df_long_sum |> 
  separate(Metric, c("Category", "Metric"), extra = "merge")

#write.csv(file = "./df_long_sum_cat.csv", df_long_sum_cat, row.names = FALSE)

#do some name clean up manually and bring back
df_long_sum_cat <- read.csv ("./df_long_sum_cat.csv")

#add ymin and ymax for sd
df_long_sum_cat$ymin <- df_long_sum_cat$mean - df_long_sum_cat$sd
df_long_sum_cat$ymax <- df_long_sum_cat$mean + df_long_sum_cat$sd

#view all traits
values <- ggplot(df_long_sum_cat, aes(x = reorder(Metric, -mean), y = mean, fill = Category)) +
  geom_col() +
  theme_classic()+
  #geom_hline(yintercept = 1, color = "blue") + 
  #geom_hline(yintercept = 2, color = "blue") + 
  #geom_hline(yintercept = 3, color = "blue") + 
  scale_fill_fish_d(option = "Oncorhynchus_nerka") +
  #geom_errorbar(aes(ymin = ymin, ymax = ymax)) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))+
  labs(x = "Trait", y = "Mean Score")


#focus on what is most variable
variation <- ggplot(df_long_sum_cat, aes(x =reorder(Metric, -sd), y = sd, fill = Category)) +
  geom_col() +
  theme_classic()+
  geom_hline(yintercept = mean(df_long_sum_cat$sd), color = "blue") + 
  #geom_hline(yintercept = 0.5, color = "darkgreen")+
  scale_fill_fish_d(option = "Oncorhynchus_nerka") +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) +
  labs(x = "Trait", y = "Standard Deviation")

values_sd <- ggplot(df_long_sum_cat, aes(x = reorder(Metric, -mean), y = mean, fill = Category)) +
  geom_col() +
  theme_classic()+
  #geom_hline(yintercept = 1, color = "blue") + 
  #geom_hline(yintercept = 2, color = "blue") + 
  #geom_hline(yintercept = 3, color = "blue") + 
  scale_fill_fish_d(option = "Oncorhynchus_nerka") +
  geom_errorbar(aes(ymin = ymin, ymax = ymax)) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))+
  labs(x = "Trait", y = "Mean Score")

#biplot
bi <- ggplot(df_long_sum_cat, aes(x = mean, y = sd, color = Category, shape = Category)) +
  geom_point(size=3) +
  scale_shape_manual(values = c(15, 16, 17, 18, 19, 20, 10, 9)) +
  geom_text_repel(aes(label = Metric), size = 4, max.overlaps = 10, show.legend=FALSE) +
  theme_classic()+
  scale_color_fish_d(option = "Oncorhynchus_nerka") +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) +
  labs(x = "Mean", y = "Standard Deviation")
bi

ggsave(plot = values, "values.jpeg", width = 20, height = 20, units = "cm")
ggsave(plot = variation, "variation.jpeg", width = 20, height = 20, units = "cm")
ggsave(plot = values_sd, "values_variation.jpeg", width = 20, height = 20, units = "cm")
ggsave(plot = bi, "biplot.jpeg", width = 20, height = 20, units = "cm")
