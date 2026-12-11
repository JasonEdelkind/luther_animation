#load libraries
library(dplyr)
library(lubridate)

# read in data
active<-read.csv("./data/active_11DEC26.csv")
inactive<-read.csv("./data/inactive_11DEC26.csv")
removal<-read.csv("./data/removal_11DEC26.csv")



#add eddie to sentinel column of removal df
removal$ID <- dplyr::if_else(removal$ID == "BP01- 08MAR24","BP01-08MAR24",removal$ID) #remove space from name first
removal$Sentinel <- dplyr::if_else(removal$ID == "BP01-08MAR24","Eddie",removal$Sentinel)

#merge active and inactive dfs
telem <- rbind(active,inactive)

#create a list of names of snakes from luther's family tree
luther.fam<-list("Luther","Malcolm","Eddie","Charlie","Harriett","Barack","Saquon","Quarantina","Jensen","Grendel","DeVonta")

#format date column
telem$Date <- as.Date(telem$Date, format = "%Y-%m-%dT%H:%M:%S")
removal$Date <- as.Date(removal$Date, format = "%Y-%m-%dT%H:%M:%S")

##Filtering the removal df to reflect luther's family tree

#filter to only include removal points from luther's family tree
removal.filter <- removal %>% dplyr::filter(removal$Sentinel %in% luther.fam)

#filter to remove all of grendel's pre-recovery removals (luther helped recover grendel via harriet)
removal.filter <- removal.filter %>% dplyr::filter(removal.filter$Sentinel != "Grendel" | removal.filter$Sentinel == "Grendel" & removal.filter$Observer == " IB, IE, JE, NM")

#filter to remove hisstopher removal point attributed to harriet
removal.filter <- removal.filter %>% dplyr::filter(removal.filter$Sentinel != "Harriett" | removal.filter$Sentinel == "Harriett" & removal.filter$Designation != "PSRP")
                                                   
#summarizing removal data to confirm that all scouts have the right number of removals attributed to them
summ <- removal.filter %>% dplyr::group_by(Sentinel) %>% dplyr::summarise(n=n())

##Filtering the telem df to reflect luther's family tree

#filter to only include telemetry and points from luther's family tree
telem.filter <- telem %>% dplyr::filter(telem$Snake_Name %in% luther.fam)

#remove pre-recovery grendel points
telem.filter<- telem.filter %>% dplyr::filter(telem.filter$Snake_Name != "Grendel" | telem.filter$Snake_Name == "Grendel" & telem.filter$Year > 2018)

#fix utms
telem.filter$UTM_E <- dplyr::if_else(telem.filter$UTM_E == 574368.0,425632,telem.filter$UTM_E)

#visualize data
plot(telem.filter$Long,telem.filter$Lat) #visualize telemetry data
plot(removal.filter$Long,removal.filter$Lat)

#write data to csv
write.csv(telem.filter,file = "./cleaned_data/telem_cleaned_11DEC26.csv")
write.csv(removal.filter,file = "./cleaned_data/removal_cleaned_11DEC26.csv")
