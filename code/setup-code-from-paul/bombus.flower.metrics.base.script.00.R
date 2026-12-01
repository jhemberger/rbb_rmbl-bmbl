#### Bombus Floral Resource Metrics Script ####
#Paul J. CaraDonna, Chicago Botanic Garden & Rocky Mountain Biological Laboratory

#script history:
  #20 December 2021: original scripts created (Ogilvie & CaraDonna 2022 JAE)
  #04 March 2024: script updated for Bombus buffet project
  #17 September 2024: script revisted by PJC

#working directory
#setwd("~/Dropbox/PAUL/Science/Projects/Bumble Bee Natural History/projects & manuscripts/Life Stages, Flowers, and Climate/R work") #Paul Working Directory
#setwd("~/Dropbox/*JEO*/1 Bumble Bee Natural History Project/Bumble Bee Natural History/projects & manuscripts/Life Stages, Flowers, and Climate/R work") #Jane working directory
setwd("/Users/pcaradonna/Dropbox/PAUL/Science/Projects/Bumble Bee Natural History/projects & manuscripts/Bee Flower Buffets & Climate Change/BeeFlowerBuffetClimateChangeRwork/BeeFlowerBuffetClimateChangeRwork")

#source code

#source("bombus.bee.flower.base.script.00.R") 
source("rmbl.bee.flw.starter.script.R") #more general script that we will have on OSF

#packages
  #all in source script

#### CONSTRUCTION OF VARIOUS FLORAL RESOURCE METRICS ####

# There is a lot of information in here, and a lot of metrics were calculated as we figured out what we wanted.
# What PJC + JEO (Ogilvie & CaraDonna 2022 JAE) decided upon was flowers scaled by preference (according to visitation rates)
# For each caste, the abundance of flowers represents the cumulative sum of flowers available to the caste and everything coming before.

#### 1. CREATE FLORAL VISIT LISTS (BUFFET MENU FOR EACH SPECIES & CASTE) ####

#There are several different lists created depending on how we want to summarize the diet
#For BBNH Buffet Project, I think we just want the "species list", and maybe also caste specific lists for some questions
#So, we can just filter out the rest of the lists, but it is here for the record.

#### 1.1 Species specific floral visit list ####
flw.visit.list.species <- bee.flw.data %>% 
  dplyr::filter(caste %in% c("q", "w", "m"), plant.species != "") %>%
  dplyr::group_by(species) %>% 
  dplyr::count(plant.species) %>%
  dplyr::mutate(total.visits = sum(n), prop.visits = (n/total.visits), max.visits = max(n), flwr.pref = n/max.visits) %>% 
  dplyr::mutate(total.prop = sum(prop.visits), flw.metric = "species.visit.list", caste = "NA") %>%
  dplyr::select(-n)

#### 1.2 Species x caste specific floral visit list ####
flw.visit.list.caste <- bee.flw.data %>% 
  dplyr::filter(caste %in% c("q", "w", "m"), plant.species != "") %>%
  dplyr::group_by(species, caste) %>% 
  dplyr::count(plant.species) %>%
  dplyr::mutate(total.visits = sum(n), prop.visits = (n/total.visits), max.visits = max(n), flwr.pref = n/max.visits) %>% 
  dplyr::mutate(total.prop = sum(prop.visits), flw.metric = "caste.visit.list") %>%
  dplyr::select(-n)

#### 1.3 Cumulative caste visit lists, so: q = q; w = q + w; m = q + w + m #### 

#1.3.1 queens (which is the same as the non-cumulative queen list, but here for organization)
flw.visit.list.cum_caste_q <- bee.flw.data %>% 
  dplyr::filter(caste %in% c("q"), plant.species != "") %>%
  dplyr::group_by(species) %>% 
  dplyr::count(plant.species) %>%
  dplyr::mutate(total.visits = sum(n), prop.visits = (n/total.visits), max.visits = max(n), flwr.pref = n/max.visits) %>% 
  dplyr::mutate(total.prop = sum(prop.visits), flw.metric = "cum_caste.visit.list", caste = "q") %>%
  dplyr::select(-n)

#1.3.2 workers (q + w)
flw.visit.list.cum_caste_w <- bee.flw.data %>% 
  dplyr::filter(caste %in% c("q", "w"), plant.species != "") %>%
  dplyr::group_by(species) %>% 
  dplyr::count(plant.species) %>%
  dplyr::mutate(total.visits = sum(n), prop.visits = (n/total.visits), max.visits = max(n), flwr.pref = n/max.visits) %>% 
  dplyr::mutate(total.prop = sum(prop.visits), flw.metric = "cum_caste.visit.list", caste = "w") %>%
  dplyr::select(-n)

#1.3.2 males (q + w + m) (which is the same as the entire species list, but here for organization)
flw.visit.list.cum_caste_m <- bee.flw.data %>% 
  dplyr::filter(caste %in% c("q", "w", "m"), plant.species != "") %>%
  dplyr::group_by(species) %>% 
  dplyr::count(plant.species) %>%
  dplyr::mutate(total.visits = sum(n), prop.visits = (n/total.visits), 
                max.visits = max(n), 
                flwr.pref = n/max.visits) %>% 
  dplyr::mutate(total.prop = sum(prop.visits), flw.metric = "cum_caste.visit.list", caste = "m") %>%
  dplyr::select(-n)

#1.3.3 join together these data.frames
flw.visit.list.cum_caste_all <- flw.visit.list.cum_caste_q %>%
  dplyr::full_join(., flw.visit.list.cum_caste_w) %>%
  dplyr::full_join(., flw.visit.list.cum_caste_m)

#### 1.4 Join 1.1, 1.2, and 1.3 into one data.frame #### 
flw.visit.list.all <- flw.visit.list.species %>%
  dplyr::full_join(., flw.visit.list.caste) %>%
  dplyr::full_join(., flw.visit.list.cum_caste_all) %>%
  dplyr::select(species, caste, flw.metric, plant.species, total.visits, prop.visits, max.visits, flwr.pref) #rearrange the columns

#write.csv(flw.visit.list.all, "flw.visit.list.bombus.rmbl.20240304.csv")

#### CONCLUSION OF PART 1 #### 

#This gives us a floral resource list for each species...
#now we must combine it with the long-term data so we can generate the abundance of flowers 

#### 2. CREATE FLORAL METRICS FOR EACH BUMBLE BEE SPECIES ####

#### 2.1 LONG-TERM FLOWERING PHENOLOGY DATA: summarize long-term flowers so we get a single flower count per yer per species #### 
load("./data/all.data.2022.Rdata")
rmbl.flowers.summarized <- all.data.2022 %>%
  dplyr::group_by(plant.species = species, year) %>%
  dplyr::summarize(flwr.count.raw = sum(floralcount))

#### 2.2 join with flower visit list of choice ####
flwr.list.worker <- flw.visit.list.all %>%
  mutate(plant.species = str_replace(plant.species, pattern = "[:punct:]", replacement = " ")) %>%
  dplyr::filter(!caste %in% c("q", "m"), 
                flw.metric %in% c("species.visit.list", "caste.visit.list")) %>%
  dplyr::group_by(species, caste) %>%
  dplyr::full_join(rmbl.flowers.summarized, by = "plant.species") %>%
  dplyr::mutate(flwr.count.weighted = (flwr.count.raw * flwr.pref))

#check work
print(flwr.list.worker, n = 10) #check

#export csv if preferred
write.csv(flwr.list.worker, paste0("./data/bee-flwr-buffet-longterm-rmbl-", Sys.Date(), ".csv"))


