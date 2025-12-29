#CREATE DOT-DENSITY MAP FOR MONTGOMERY COUNTY MARYLAND

#by: Chauncey Robbs

#NEEDED LIBRARIES
library(osmdata)
library(curl)
library(tidyverse)
library(tidycensus)
library(tigris)
library(sf)
library(mapgl)
library(classInt)
library(viridisLite)
library(RColorBrewer)
library(ggthemes)
library(camcorder)
library(RColorBrewer)
library(patchwork)
library(cowplot)
library(scales)
library(tigris)


#get working directory####
getwd()





#set working directory
setwd(dir = "~")


#use to review exports of plots at acutal size####
camcorder::gg_record(dir = "~",width = 5.0,height = 4,dpi = 500,bg ="#FFFFFF" , 
                     units = "in",device = "png",scale = 1.25)





#load variable from demograpics and housing characteristics table####
dhc <- load_variables(year = 2020,dataset = "dhc")
#Census DHC (Demographic and Housing Characteristics) variables are data points about people and households collected in the U.S. Census, covering topics like age, sex, race, ethnicity, household type, and housing tenure.#






#GET DATA FOR DOT DENSITY MAP####
moco_race <- get_decennial(geography = "tract",state = "MD",county = "Montgomery",
                           variables = c(
                               Hispanic = "P5_010N",
                               White = "P5_003N",
                               Black = "P5_004N",
                               Asian = "P5_006N",
                               "Two or More Races" = "P10_009N"),
                               summary_var =  "H10_001N",
                               year = 2020,
                               sumfile = "dhc",
                               geometry = TRUE) 
    







#replace summary value name with total pop####    
moco_race <- moco_race |>  rename(total_pop = starts_with("summary"))





#view geometry of dataset#
plot(moco_race[,"total_pop"])





#get all roads in montgomery county####
moco_roads <- roads(state = "MD",county = "Montgomery") 





#filter montgomery county roads by removing major highways####
moco_roads <- moco_roads |> filter(MTFCC != "S1100")





#view geometry of roads####
plot(moco_roads["geometry"])





#colors for each racial and ethnicty group####
race_colors <- c("Hispanic"="#ffd166","Black"="#ef476f","White"= "#118ab2", 
                 "Asian"="#f78c6b","Two or More Races" = "grey60")







#create bar chart to show the distribution of population in montgomery county####
population_by_race <- moco_race |> st_drop_geometry() |>  group_by(variable)|>
    count(name = "total_pop",wt = value ) |> 
    ggplot(mapping = aes(x = reorder(variable,total_pop), y = total_pop ))+
    
    geom_col(mapping = aes(fill= variable),width = .5,position = position_dodge(width = 0.025),
             show.legend = FALSE)+
    geom_text(mapping = aes(label = label_number(scale_cut = cut_short_scale())(total_pop)),
            color = "#FFFFFF",fontface ="bold", family = "Rockwell",hjust = 1.25,size = rel(1.45))+
    
    theme_void()+
   
    coord_flip(expand = TRUE)+
    
    theme(axis.title.x = element_blank())+
    
    theme(axis.text.y = element_text(family = "Rockwell",size =rel(.45),face = "bold",color = "#282828",
    hjust = 1 ))+
    
    theme(axis.text.x =  element_text(family = "Rockwell",size = rel(.45),face = "bold",color = "#282828"))+
    
    theme(axis.ticks.x = element_line(color = "#282828",linewidth = .25,linetype = 1))+
    
    scale_y_continuous(limits = c(0,500000), breaks = seq(0,500000,100000),
    labels = label_number(scale_cut = cut_short_scale()),expand = expansion(mult = c(.01,.05)))+
    
    labs(title =  str_wrap("Population Estimates by Race & Ethnicity"),
         subtitle = "1 Dot  = 25 People")+
    
    theme(plot.title = element_text(family = "Rockwell",size = 5.5,face = "bold",color = "#282828",
    margin = margin(l =0)))+
    
    theme(plot.subtitle = element_text(family = "Rockwell",size = 4, face = "bold", color = "#282828",
    margin = margin(l = 0,t = 1.5)))+
    
    scale_fill_manual(values = race_colors)
   
    







#create moco_race_dots####
moco_dots <- as_dot_density(input_data = moco_race,value = "value",group = "variable",values_per_dot = 10)









#create base layer to use for map####
moco_base_layer <- moco_race[moco_race$variable == "White",]








#view moco_race####
plot(moco_base_layer)








#create single polygon as  boundry layer for montgomery county####
moco_boundary_layer <- st_union(moco_base_layer)









#view moco_race####
plot(moco_boundary_layer)









#create moco layer with sf geometry and lat and long coordinates####
moco_lat_long <- cbind(moco_dots,st_coordinates(moco_dots)) |> rename(longitude = X, latitude = Y)











#create static dot density map####
dot_density_map <- ggplot()+
    geom_sf(data = moco_boundary_layer, alpha = .75,color = "grey88", linewidth = .10, fill = "transparent")+
    
    geom_sf(data = moco_roads,color = "grey88", alpha = .75, linewidth = .12)+
    
    geom_point(data = moco_lat_long,mapping = aes(x = longitude,y = latitude,group = variable, color =  variable),     shape =19,     size  = 0.01,stroke =.12,show.legend = FALSE)+
    
    scale_color_manual(values = race_colors)+
    
    labs(title = "Montgomery County, MD: Diverse and Densely Populated",
         subtitle = str_wrap("A Birds-Eye View Showing Where People Reside and How They Define Themselves According to the 2020       Decennial Census.",90),caption = "Source: US Census Buerau | Map By:")+
    
    theme_map()+ 
    
    theme(plot.title = element_text(family = "Rockwell",face = "bold",colour = "#282828",
         size = 12,hjust = 0, margin = margin(b = 1.75,unit = "pt")))+
    
    theme(plot.subtitle = element_text(family = "Rockwell",colour = "#282828",
         size = 08,lineheight = .95 ,hjust = 0,margin = margin(b = -10,unit = "pt")))+
    
    theme(plot.caption =  element_text(family = "Rockwell",face = "bold",colour = "grey60",size = 3,hjust = 0))+
    
    #theme(plot.background =  element_rect(fill = NA,linewidth = .35, color = "#282828"))+
    coord_sf(crs = st_crs(4269),expand = TRUE)








#combine dot density map and bar chart####
final_map <- dot_density_map  + inset_element(p = population_by_race, left = 0.00,bottom = 0.08,right = 0.45,top = 0.2555, align_to = "full")







#review final map product with bar chart####
final_map



