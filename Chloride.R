# Loading require libraries
library(tidyverse)
library(ggpubr)
library(readxl)

# Import excel file to r as tibble
Data <- read_excel("Data/Historical_Chloride26.xlsx") %>% 
  mutate(Cl = as.numeric(Cl))

# reviewing data
view(Data)

# R code

Data %>% 
  ggplot(aes(`Date Sampled`, Cl))+
  geom_point(aes(color= `Well id`),size=2)+
  geom_line(aes(color= `Well id`, linetype = `Well id`), size = 0.8)+
  scale_color_brewer(palette= "Set2")+
  geom_smooth(method= "lm", se= F, color= "#080200", size= 1, linetype= 5)+
  geom_hline(yintercept= 100, linetype= 4, size= 1, color= "#4A4746")+
  stat_regline_equation(label.y= 60)+
  stat_cor(aes(label=after_stat(rr.label)), label.y=50)+
  annotate("text", x=as.Date("2010-07-15"), y=110, label="Guideline")+
  labs(y= "chloride Concnetration", color= "well id:", linetype= "well id:")+
  theme_bw()+
  theme(legend.position= c(0.5, 0.8),
        plot.title = element_text(hjust= 0.5, face= "bold"),
        axis.title= element_text(face= "italic"),
        axis.text= element_text(face= "italic"))+
  guides(color= guide_legend(nrow=2),
         linetype= guide_legend(nrow=2))

# Save output in jpeg or pdf format 
ggsave("Output/Historical_Chloride.jpeg")
