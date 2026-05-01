install.packages("tidyverse")
install.packages("readxl")

library(tidyverse)
library(readxl)

Employee_data<-read_excel("Data_raw /Employ_GN_wise.xlsx")
str(Employee_data)

Employee_data$DS_D <- as.factor(Employee_data$DS_D)
Employee_data$District <- as.factor(Employee_data$District)
str(Employee_data)

Employee_data<-Employee_data%>%
  mutate(Province=ifelse(District%in%c("Galle","Matara","Hambantota"),"Southern","Other"))

Employee_Clean_Southern <-Employee_data%>%
  filter(Province=="Southern")

 Employee_Clean_Southern<- Employee_Clean_Southern %>%
  mutate (Employed_pct = round((Employed/Total)*100,2))%>%
  mutate (Unemployed_pct = round((Unemployed/Total)*100,2))%>%
  mutate (Not_Active_pct = round((Not_Active/Total)*100,2))
 
 District_Summary <- Employee_Clean_Southern %>% 
   group_by(District) %>% 
summarise(Average_Employe=mean(Employed_pct),
      Average_Unemployee = mean(Unemployed_pct),
      Average_Non_active= mean (Not_Active_pct))

 District_Summary %>%
   filter(District == "Matara") %>%
   pivot_longer(cols = Average_Employe:Average_Non_active,
                names_to = "E_Status",
                values_to = "Percentage") %>%
   ggplot(aes(x = E_Status, y = Percentage)) +
   geom_col()


      