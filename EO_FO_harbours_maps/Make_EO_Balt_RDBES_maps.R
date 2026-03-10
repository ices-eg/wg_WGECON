# WGINOSE maps ----
# 01/05/25
# Katell Hamon Wageningen Social Economic Research katell.hamon@wur.nl

rm(list=ls());gc()

# libraries ----
library(ggplot2)
library(sf)
library(dplyr)
library(ggforce)
library(ggnewscale)
library(rnaturalearth)
library(openxlsx)

# paths ---- to change by user
inPath <- "C:/Users/hamon004/OneDrive - Wageningen University & Research/projects/ICES/WGECON/" # where is the data stored (landings, effort, harbours)
rectPath <- inPath #"S:/Onderzoek/Projecten VMS/Shapefiles/" # ICES rectangle shapefiles path
resPath <- paste0(inPath,"Maps/") # where to store the maps and quality tables
if (!dir.exists(resPath)) dir.create(resPath)

# Data ----

# read ICES rectangles: https://www.ices.dk/data/maps/Pages/default.aspx
rectangles_sf <- st_read(paste0(rectPath,"ICES_StatRec_mapto_Ecoregions/ICES_StatRec_mapto_Ecoregions.shp"))
rectangles_sf <- rectangles_sf |> mutate(rectangle_id=ICESNAME)

# read in landing data
landdat <- read.csv(paste0(inPath,"CL Landing RDBES 2022.csv"))
#landdat <- read.csv(paste0(inPath,"landings_processed.csv"))
RDBES   <- T     # if RDBES = T, if RDB = F

# read in effort
effdat <- read.csv(paste0(inPath,"CE Effort RDBES 2022.csv"))
#effdat <- read.csv(paste0(inPath,"effort_processed.csv"))


# load harbour list
 load(paste0(inPath,"fullHarbourList_NS_2017-2020.Rdata"))
Baltharb <- read.xlsx(paste0(inPath,"CoordMatch_StaffanICES.xlsx"),sheet="coordinates")

fullharb <- fullharb |>
  bind_rows(Baltharb |> rename(
    Description = Harbour.Desc,
    lon         = Lon,
    lat         = Lat)|>
      mutate(range=NA,
             lon = as.numeric(lon),
             lat = as.numeric(lat)))|>
  distinct(Harbour, .keep_all = TRUE)

save(fullharb, file=paste0(inPath,"fullHarbourList_NS_2017-2020_Balt.Rdata"))   # save the consolidated list of harbours   
  
# case choices ----
# -- --- --- --
# case study name
cs_name   <- "BalticEO 2022" # name used to save the maps

# case study ecoregion - should be one of "Greenland Sea","Oceanic Northeast Atlantic","Arctic Ocean","Azores","Iceland Sea","Celtic Seas","Bay of Biscay and the Iberian Coast","Faroes","Norwegian Sea","Western Mediterranean Sea","Greater North Sea","Barents Sea","Baltic Sea","Ionian Sea and the Central Mediterranean Sea","Adriatic Sea","Aegean-Levantine Sea","Black Sea"
cs_ecoreg <- "Baltic Sea" 
cs_year   <- 2022

# vessel length
table(landdat$CLvesselLengthCategory)
cs_vl <- c("VL1012","VL1218","VL1824","VL2440","VL40XX",
           "10-<12","12-<18","18-<24","24-<40",">40")


# Data processing ----
# -- --- --- --- --

# Filter ICES rectangles for selected region 
cs_rectangles <- rectangles_sf %>% filter(Ecoregion == cs_ecoreg)

# land polygon from rnaturalearth package
land <- ne_countries(scale = "medium", returnclass = "sf")  

# landing data RDBES
if (RDBES){
cslanddat <- landdat |>
  rename(rectangle_id = CLstatisticalRectangle, # rename the variables of RDBES
       harbour_id     = CLlandingLocation,
       vessel_length  = CLvesselLengthCategory, 
       land_wgh       = CLofficialWeightSum ,
       land_val       = CLLandingsValueSum,
       species        = CLspeciesFaoCode,
       Year           = CLyear)|> 
  filter(rectangle_id %in% cs_rectangles$rectangle_id &# subset to keep only the ecoregion rectangles
        Year %in% cs_year)|> 
 
  mutate(land_val = as.numeric(land_val),
         land_wgh = as.numeric(land_wgh),
         vessel_length = case_when(vessel_length %in% c("VL1215","VL1518")~ "VL1218", # correct the vessel length to keep the DCF categories
                                   T ~vessel_length),
         vessel_length = factor(vessel_length,levels=cs_vl))
} else {
  cslanddat <- landdat |>
    rename(rectangle_id = StatisticalRectangle, # rename the variables of RDB
           harbour_id     = Harbour,
           vessel_length  = VesselLengthCategory, 
           land_wgh       = OfficialLandingCatchWeight_kg ,
           land_val       = OfficialLandingValue_Euro,
           species        = SpeciesAphiaID,
           Year           = Year)|> 
    filter(rectangle_id %in% cs_rectangles$rectangle_id & # subset to keep only the ecoregion rectangles
             Year %in% cs_year)|>
    
    mutate(land_val = as.numeric(land_val),
           land_wgh = as.numeric(land_wgh),
           vessel_length = factor(vessel_length,levels=cs_vl))
  
}

# effort data RDBES/RDB
if (RDBES){
  cseffdat <- effdat |>
    rename(rectangle_id  = CEstatisticalRectangle, # rename the variables of RDBES
           harbour_id    = CElandingLocation,
           vessel_length = CEvesselLengthCategory, 
           eff_das       = CEofficialDaysAtSeaSum ,
           eff_kwd       = CEofficialkWDaysAtSeaSum,
           Year          = CEyear)|> 
    filter(rectangle_id %in% cs_rectangles$rectangle_id &# subset to keep only the ecoregion rectangles
             Year %in% cs_year)|> 
    
    mutate(eff_das = as.numeric(eff_das),
           eff_kwd = as.numeric(eff_kwd),
           vessel_length = case_when(vessel_length %in% c("VL1215","VL1518")~ "VL1218", # correct the vessel length to keep the DCF categories
                                     T ~vessel_length),
           vessel_length = factor(vessel_length,levels=cs_vl))
} else {
  cseffdat <- effdat |>
    rename(rectangle_id  = StatisticalRectangle, # rename the variables of RDB
           harbour_id    = Harbour,
           vessel_length = VesselLengthCategory, 
           eff_das       = DaysAtSea ,
           eff_kwd       = KWDays,
           Year          = Year)|> 
    filter(rectangle_id %in% cs_rectangles$rectangle_id & # subset to keep only the ecoregion rectangles
             Year %in% cs_year)|>
    
    mutate(eff_das = as.numeric(eff_das),
           eff_kwd = as.numeric(eff_kwd),
           vessel_length = factor(vessel_length,levels=cs_vl))
  
}


# landings & effort per ICES rectangle  
cs_rectangle_data <- cslanddat |> 
  filter(vessel_length %in% cs_vl)|> # select only some vessel length
  group_by(rectangle_id,Year) |>
  summarise(land_wgh=sum(land_wgh,na.rm=T),
            land_val=sum(land_val,na.rm=T))|>
  left_join(cseffdat |> 
              filter(vessel_length %in% cs_vl)|> # select only some vessel length
              group_by(rectangle_id,Year) |>
              summarise(eff_das=sum(eff_das,na.rm=T),
                        eff_kwd=sum(eff_kwd,na.rm=T)))


# clean up harbour data
fullharb <- fullharb[!duplicated(fullharb$Harbour),]
fullharb <- fullharb |> filter(!is.na(Harbour))

# harbour pie data
cs_harbour_data <- cslanddat |> 
  filter(vessel_length %in% cs_vl)|> # select only some vessel length
  group_by(harbour_id, vessel_length,Year) |>
  summarise(land_wgh=sum(land_wgh,na.rm=T),
            land_val=sum(land_val,na.rm=T))|>
  left_join(cseffdat |> 
              filter(vessel_length %in% cs_vl)|> # select only some vessel length
              group_by(harbour_id, vessel_length,Year) |>
              summarise(eff_das=sum(eff_das,na.rm=T),
                        eff_kwd=sum(eff_kwd,na.rm=T)))|>
  left_join(fullharb,by=c("harbour_id" = "Harbour"))|>
  filter(!is.na(lon))


# add quality check and % of data mapped (due to vessel length selected & harbour location availability ----
cs_cover <- cs_harbour_data|> group_by(Year)|>
  summarise(cs_land_wgh = sum(land_wgh,na.rm=T),
            cs_land_val = sum(land_val,na.rm=T),
            cs_eff_das  = sum(eff_das,na.rm=T),
            cs_eff_kwd  = sum(eff_kwd,na.rm=T))|>
  left_join(cslanddat |>group_by(Year)|>
              summarise(tot_land_wgh = sum(land_wgh,na.rm=T),
                        tot_land_val = sum(land_val,na.rm=T)))|>
  left_join(cseffdat |>group_by(Year)|>
              summarise(tot_eff_das  = sum(eff_das,na.rm=T),
                        tot_eff_kwd  = sum(eff_kwd,na.rm=T)))|>
  mutate(perc_val = cs_land_val/tot_land_val*100,
         perc_wgh = cs_land_wgh/tot_land_wgh*100,
         perc_das = cs_eff_das/tot_eff_das*100,
         perc_kwd = cs_eff_kwd/tot_eff_kwd*100
  )

cat("harbour data coverage")
print(cs_cover|> select(Year,perc_val,perc_wgh,perc_das,perc_kwd))
write.csv2(cs_cover,file=paste0(resPath,cs_name,"data_cover_harbour.csv"),row.names = F)

# code of the harbours without coordinates
harb_nocoord <- cslanddat |> filter(!(harbour_id %in% unique(cs_harbour_data$harbour_id)))|> 
  group_by(harbour_id,Year)|>
  summarise(tot_land_wgh = sum(land_wgh,na.rm=T),
            tot_land_val = sum(land_val,na.rm=T))|>
  arrange(-tot_land_wgh)|>
  left_join(cseffdat|> filter(!(harbour_id %in% unique(cs_harbour_data$harbour_id)))|> 
              group_by(harbour_id,Year)|>
              summarise(tot_eff_das  = sum(eff_das,na.rm=T),
                        tot_eff_kwd  = sum(eff_kwd,na.rm=T)))
write.csv2(harb_nocoord,file=paste0(resPath,cs_name,"harbours_not_included.csv"),row.names = F)


# add quality check and % of data mapped (due to vessel length selected & ICES rect location availability ----
cs_cover_rect <- cs_rectangle_data|> group_by(Year)|>
  summarise(cs_land_wgh = sum(land_wgh,na.rm=T),
            cs_land_val = sum(land_val,na.rm=T),
            cs_eff_das  = sum(eff_das,na.rm=T),
            cs_eff_kwd  = sum(eff_kwd,na.rm=T))|>
  left_join(cslanddat |>group_by(Year)|>
              summarise(tot_land_wgh = sum(land_wgh,na.rm=T),
                        tot_land_val = sum(land_val,na.rm=T)))|>
  left_join(cseffdat |>group_by(Year)|>
              summarise(tot_eff_das  = sum(eff_das,na.rm=T),
                        tot_eff_kwd  = sum(eff_kwd,na.rm=T)))|>
  mutate(perc_val = cs_land_val/tot_land_val*100,
         perc_wgh = cs_land_wgh/tot_land_wgh*100,
         perc_das = cs_eff_das/tot_eff_das*100,
         perc_kwd = cs_eff_kwd/tot_eff_kwd*100
  )

cat("rect data coverage")
print(cs_cover_rect|> select(Year,perc_val,perc_wgh,perc_das,perc_kwd))
write.csv2(cs_cover_rect,file=paste0(resPath,cs_name,"data_cover_rect.csv"),row.names = F)

# function make_ices_map( ) ----
source(paste0(inPath,"make_ices_map.R"))


# totals weight
map_wgh <- make_ices_map(
  rectangles_sf = cs_rectangles,
  rectangle_data = (cs_rectangle_data |> group_by(rectangle_id,Year) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/1000000)),
  harbour_data = (cs_harbour_data |>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_wgh=sum(land_wgh,na.rm=T)/1000000)) ,
  land_sf = land,
  proj_type = "laea",
  data_name = c("land_wgh"),
  data_units=c("thousand tonnes"),
 pie_groupings = c("vessel_length"),
  pie_sca = 6000)

print(map_wgh)
ggsave(paste0(resPath,cs_name,"kg_map.png"),map_wgh)

#check the totals per harbour to check the legend
cs_harbour_data|> group_by(harbour_id) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/length(unique(cs_harbour_data$Year))/1000000)|>
  arrange(-land_wgh)

# totals value
map_val <- make_ices_map(
  rectangles_sf = cs_rectangles,
  rectangle_data = (cs_rectangle_data |> group_by(rectangle_id,Year) |> summarise(land_val=sum(land_val,na.rm=T)/1000000)),
  harbour_data = (cs_harbour_data |>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_val=sum(land_val,na.rm=T)/1000000)) ,
  land_sf = land,
  proj_type = "laea",
  data_name = c("land_val"),
  data_units=c("million euro"),
  pie_groupings = c("vessel_length"),
  pie_sca = 9000)

print(map_val)

ggsave(paste0(resPath,cs_name,"value_map.png"),map_val)

#check the totals per harbour to check the legend
cs_harbour_data|> group_by(harbour_id) |> summarise(land_val=sum(land_val,na.rm=T)/length(unique(cs_harbour_data$Year))/1000000)|>
  arrange(-land_val)


# totals effort
map_eff <- make_ices_map(
  rectangles_sf = cs_rectangles,
  rectangle_data = (cs_rectangle_data |> group_by(rectangle_id,Year) |> summarise(eff_das=sum(eff_das,na.rm=T)/1000)|> filter(eff_das>0)),
  harbour_data = (cs_harbour_data|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(eff_das=sum(eff_das,na.rm=T)/1000)|> filter(eff_das>0)) ,
  land_sf = land,
  proj_type = "laea",
  data_name = c("eff_das"),
  data_units=c("thousand days at sea"),
  pie_groupings = c("vessel_length"),
  pie_sca = 20000)

print(map_eff)

ggsave(paste0(resPath,cs_name,"effort_das_map.png"),map_eff)

#check the totals per harbour to check the legend
cs_harbour_data|> group_by(harbour_id) |> summarise(eff_das=sum(eff_das,na.rm=T)/length(unique(cs_harbour_data$Year))/1000)|>
  arrange(-eff_das)

