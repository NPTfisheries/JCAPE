#pull data from Stream Net

library(rCAX)
library(tidyverse)

rcax_hli("NOSA", type="colnames")

sf_sal <- rcax_hli("NOSA", flist = list(majorpopgroup = c("South Fork Salmon"), commonname = "Chinook Salmon"))
mf_sal <- rcax_hli("NOSA", flist = list(majorpopgroup = c("Middle Fork Salmon"), commonname = "Chinook Salmon"))
gr_im <- rcax_hli("NOSA", flist = list(majorpopgroup = c("Grande Ronde/Imnaha"), commonname = "Chinook Salmon"))

table(sf_sal$run)
table(mf_sal$run)
table(gr_im$run)

unique(sf_sal$populationname)
unique(sf_sal$waterbody)

unique(mf_sal$populationname)
unique(mf_sal$waterbody)

unique(gr_im$populationname)
unique(gr_im$waterbody)

sf_sal <- sf_sal %>%
  filter(waterbody %in% c("Johnson Creek                                     ", 
                          "Secesh River", 
                          "Secesh River                                      ")) %>%
  mutate(waterbody = fct_recode(waterbody, "Johnson Creek" = "Johnson Creek                                     ", 
                                "Secesh River" = "Secesh River                                      "))

mf_sal <- mf_sal %>%
  filter(waterbody %in% c("Bear Valley Creek",
                          "Big Creek", 
                          "Camas Creek", 
                          "Chamberlain Creek", 
                          "Loon Creek", 
                          "Marsh Creek", 
                          "Sulphur Creek"))

gr_im <- gr_im %>% 
  filter(waterbody %in% c("Minam River", "Wenaha River"))

nosa <- rbind(sf_sal, mf_sal, gr_im)

#all datasets besides Johnson Creek go through 2025
nosa %>% 
  group_by(waterbody, methodnumber) %>% 
  summarise(fyear = min(spawningyear), lyear = max(spawningyear)) %>%
  print(n = 22)

#identify duplicate estimates
dup_est <- nosa %>% 
  group_by(waterbody, spawningyear) %>% 
  count() %>%
  filter(n > 1)

table(nosa$methodnumber)
unique(nosa$metacomments)

nosa %>% 
  select(methodnumber, metacomments) %>% 
  distinct()

#Method 1 = redd expansion, Method 2 = Stadem and Dabom

#Johnson Ck 1987 - 2018, redd expansion
#Secesh River 1997 - 2018 redd expansion, 2010 - 2025 DABOM
#Bear Valley Ck 1957 - 2025 redd expansion, 2015 - 2025 DABOM
#Big Creek 1957 - 2024 redd expansion, 2011 - 2025 DABOM
#Camas Creek 1957 - 2024 redd expansion, 2025 DABOM
#Chamberlain Creek 1957 - 2024 redd expansion, 2025 DABOM
#Loon Creek 1957 - 2024 redd expansion, 2025 DABOM
#Marsh Creek 1957 - 2024 redd expansion, 2021 - 2025 DABOM
#Sulphur Creek 1957 - 2024 redd expansion, 2025 DABOM
#Minam River 1954 - 1996 redd expansion, 1997 - 2025 DABOM
#Wenaha River 1949 - 2015 redd expansion, 1997 - 2025 DABOM 

nosa_methods <- nosa %>%
  mutate(nosaij = as.numeric(nosaij), 
         methodnumber = as.factor(methodnumber)) %>%
  filter(spawningyear >= 1985) %>%
  ggplot(aes(x = spawningyear, y = nosaij)) + 
  geom_point(aes(fill = methodnumber), shape = 21, size = 3) + 
  geom_line(aes(group = methodnumber)) +
  facet_wrap(~waterbody, ncol = 3) + 
  plot_theme + 
  theme(text = element_text(size = 16), 
        legend.position = "inside", 
        legend.position.inside = c(0.85, 0.08)) +
  ylab("NOSAij") + 
  xlab("Year") + 
  scale_fill_brewer(palette = "Set1", name = "Method", labels = c("Redd expansion", "STADEM & DABOM", "STADEM, DABOM, & QRF"))

#ggexport(nosa_methods, filename = "figures/nosa_by_method.jpeg", res = 300, width = 4000, height = 3200)

#write.csv(nosa, file = "data/NOSA_from_CAX_102726.csv")
