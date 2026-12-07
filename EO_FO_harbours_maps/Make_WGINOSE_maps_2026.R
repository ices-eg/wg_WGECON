# WGINOSE maps ----
# 08/10/26
# Katell Hamon Wageningen Social Economic Research katell.hamon@wur.nl

rm(list=ls());gc()

# libraries ----
library(ggplot2)
library(sf)
library(dplyr)
library(ggforce)
library(ggnewscale)
library(rnaturalearth)

# paths ---- to change by user
codePath <- "C:/Users/hamon004/Local_Git_repos/WGECON_EOmaps/"
inPath <- "C:/Users/hamon004/OneDrive - Wageningen University & Research/projects/ICES/WGINOSE/" # where is the data stored (landings, effort, harbours)
rectPath <- "S:/Onderzoek/Projecten VMS/Shapefiles/" # ICES rectangle shapefiles path
resPath <- paste0(inPath,"Maps/") # where to store the maps and quality tables
if (!dir.exists(resPath)) dir.create(resPath)

# Data ----

# read ICES rectangles: https://www.ices.dk/data/maps/Pages/default.aspx
rectangles_sf <- st_read(paste0(rectPath,"ICES_StatRec_mapto_Ecoregions/ICES_StatRec_mapto_Ecoregions.shp"))
rectangles_sf <- rectangles_sf |> mutate(rectangle_id=ICESNAME)

# read in landing data
landdat <- read.csv(paste0(inPath,"RDBES agg CL Landings 2021-2024 WGECON.csv"))
#landdat <- read.csv(paste0(inPath,"landings_processed.csv"))
RDBES   <- T     # if RDBES = T, if RDB = F

# read in effort
effdat <- read.csv(paste0(inPath,"RDBES agg CE Effort 2021-2024 WGECON.csv"))
#effdat <- read.csv(paste0(inPath,"effort_processed.csv"))


# load harbour list
 load(paste0(inPath,"fullHarbourList_NS_2017-2020_Balt.Rdata"))
 fullharb <- fullharb |>
   bind_rows(data.frame(Harbour     = c("NLAMS","FRLQB"),
                        Description = c("Amsterdam","Loguivy-de-la-Mer"),
                        lon         = c(4.817781,-3.061551),
                        lat         = c(52.407505,48.821165)))|>
   arrange(Description)
 save(fullharb,file = paste0(inPath,"fullHarbourList_NS_Balt.Rdata"))

# case choices ----
# -- --- --- --
# case study name
cs_name   <- "WGINOSE 2026 - GNS 2021-2024" # name used to save the maps

# case study ecoregion - should be one of "Greenland Sea","Oceanic Northeast Atlantic","Arctic Ocean","Azores","Iceland Sea","Celtic Seas","Bay of Biscay and the Iberian Coast","Faroes","Norwegian Sea","Western Mediterranean Sea","Greater North Sea","Barents Sea","Baltic Sea","Ionian Sea and the Central Mediterranean Sea","Adriatic Sea","Aegean-Levantine Sea","Black Sea"
cs_ecoreg <- "Greater North Sea" 
cs_year   <- 2021:2024

# vessel length
table(landdat$CLvesselLengthCategory)
cs_vl <- c("VL0012","VL1218","VL1824","VL2440","VL40XX",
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
       land_wgh       = CLofficialWeightSumKg ,
       land_val       = CLLandingsValueSumEuro,
       species        = CLspeciesFaoCode,
       Year           = CLyear)|> 
  filter(rectangle_id %in% cs_rectangles$rectangle_id &# subset to keep only the ecoregion rectangles
        Year %in% cs_year)|> 
 
  mutate(land_val = as.numeric(land_val),
         land_wgh = as.numeric(land_wgh),
         vessel_length = case_when(vessel_length %in% c("VL0006","VL0608","VL0810","VL1012")~ "VL0012", # put all small scale together
                                   vessel_length %in% c("VL1215","VL1518")~ "VL1218", # correct the vessel length to keep the DCF categories
                                   T ~vessel_length),
         vessel_length = factor(vessel_length,levels=cs_vl[cs_vl%in%unique(vessel_length)]))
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
           vessel_length = factor(vessel_length,levels=cs_vl[cs_vl%in%unique(vessel_length)]))
  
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
           vessel_length = case_when(vessel_length %in% c("VL0006","VL0608","VL0810","VL1012")~ "VL0012", # put all small scale together
                                     vessel_length %in% c("VL1215","VL1518")~ "VL1218", # correct the vessel length to keep the DCF categories
                                     T ~vessel_length),
           vessel_length = factor(vessel_length,levels=cs_vl[cs_vl%in%unique(vessel_length)]))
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
           vessel_length = factor(vessel_length,levels=cs_vl[cs_vl%in%unique(vessel_length)]))
  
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

# Quality checks ----

## add quality check and % of data mapped (due to vessel length selected & harbour location availability ----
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

## code of the harbours without coordinates ----
harb_nocoord <- cslanddat |> filter(!(harbour_id %in% unique(cs_harbour_data$harbour_id)))|> 
  group_by(harbour_id,Year)|>
  summarise(tot_land_wgh = sum(land_wgh,na.rm=T),
            tot_land_val = sum(land_val,na.rm=T))|>
  arrange(-tot_land_wgh)|>
  left_join(cseffdat|> filter(!(harbour_id %in% unique(cs_harbour_data$harbour_id)))|> 
              group_by(harbour_id,Year)|>
              summarise(tot_eff_das  = sum(eff_das,na.rm=T),
                        tot_eff_kwd  = sum(eff_kwd,na.rm=T)))
print(harb_nocoord)
write.csv2(harb_nocoord,file=paste0(resPath,cs_name,"harbours_not_included.csv"),row.names = F)


## add quality check and % of data mapped (due to vessel length selected & ICES rect location availability ----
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

## total catch and effort to compare with AER ----
cslanddat|> group_by(CLvesselFlagCountry,Year,CLarea )|>
  summarize(land_val = sum(land_val,na.rm=T),
            land_wgt = sum(land_wgh))|> View()
cslanddat|> group_by(Year,CLarea )|>
  summarize(land_val = sum(land_val,na.rm=T),
            land_wgt = sum(land_wgh))|> View()

## additional corrections ----
### landing in Brazil ----
landdat|> filter(CLlandingLocation == "BRCDO" ) # landings in Brazil for 6-10m british vessels fishing in the North Sea
effdat|> filter(CElandingLocation == "BRCDO" ) # landings in Brazil for 6-10m british vessels fishing in the North Sea
cs_harbour_data <- cs_harbour_data |> filter(harbour_id != "BRCDO")

# # Make maps ----
# ## function make_ices_map( ) ----
# source(paste0(codePath,"make_ices_map.R"))
# 
# 
# ## totals weight ----
# map_wgh <- make_ices_map(
#   rectangles_sf = cs_rectangles,
#   rectangle_data = (cs_rectangle_data |> group_by(rectangle_id,Year) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/1000000)),
#   harbour_data = (cs_harbour_data |>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_wgh=sum(land_wgh,na.rm=T)/1000000)) ,
#   land_sf = land,
#   proj_type = "laea",
#   data_name = c("land_wgh"),
#   data_units=c("thousand tonnes"),
#  pie_groupings = c("vessel_length"),
#   pie_sca = 6000)
# 
# print(map_wgh)
# ggsave(paste0(resPath,cs_name,"kg_map.png"),map_wgh)
# 
# #check the totals per harbour to check the legend
# cs_harbour_data|> group_by(harbour_id) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/length(unique(cs_harbour_data$Year))/1000000)|>
#   arrange(-land_wgh)
# 
# ## totals value ----
# map_val <- make_ices_map(
#   rectangles_sf = cs_rectangles,
#   rectangle_data = (cs_rectangle_data |> group_by(rectangle_id,Year) |> summarise(land_val=sum(land_val,na.rm=T)/1000000)),
#   harbour_data = (cs_harbour_data |>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_val=sum(land_val,na.rm=T)/1000000)) ,
#   land_sf = land,
#   proj_type = "laea",
#   data_name = c("land_val"),
#   data_units=c("million euro"),
#   pie_groupings = c("vessel_length"),
#   pie_sca = 6000)
# 
# print(map_val)
# 
# ggsave(paste0(resPath,cs_name,"value_map.png"),map_val)
# 
# #check the totals per harbour to check the legend
# cs_harbour_data|> group_by(harbour_id) |> summarise(land_val=sum(land_val,na.rm=T)/length(unique(cs_harbour_data$Year))/1000000)|>
#   arrange(-land_val)
# 
# 
# ## totals effort ----
# map_eff <- make_ices_map(
#   rectangles_sf = cs_rectangles,
#   rectangle_data = (cs_rectangle_data |> group_by(rectangle_id,Year) |> summarise(eff_das=sum(eff_das,na.rm=T)/1000)|> filter(eff_das>0)),
#   harbour_data = (cs_harbour_data|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(eff_das=sum(eff_das,na.rm=T)/1000)|> filter(eff_das>0)) ,
#   land_sf = land,
#   proj_type = "laea",
#   data_name = c("eff_das"),
#   data_units=c("thousand days at sea"),
#   pie_groupings = c("vessel_length"),
#   pie_sca = 20000)
# 
# print(map_eff)
# 
# ggsave(paste0(resPath,cs_name,"effort_das_map.png"),map_eff)
# 
# #check the totals per harbour to check the legend
# cs_harbour_data|> group_by(harbour_id) |> summarise(eff_das=sum(eff_das,na.rm=T)/length(unique(cs_harbour_data$Year))/1000)|>
#   arrange(-eff_das)

# Maps per gear type ----

## make data per gear type ----
gelanddat <- cslanddat |> 
  mutate(gear      = sapply(strsplit(CLmetier6,"_"),function(x)x[1]),
         gear_type = case_when(gear %in% c("TBB","OTB","OTT","PTB","SSC","SDN","SPR","DRB","DRH") ~ "bottom contact gears", #demersal trawls and nets, dredges, beamtrawls
                               gear %in% c("OTM","PTM","PS") ~ "pelagic gears", # midwater trawls and purse seines
                               gear %in% c("GNS","GTR","GND","GTN","GNC","LN","FPO","FPN","FYK","LHP","LLS","LLD","LTL","LHM","HMS","HMD") ~ "static gears", # gillnets, traps, longlines
                               T ~ "other"),# MIS, DIV, GES, FOO, SB
         gear_type = factor(gear_type, levels=c("bottom contact gears","pelagic gears","static gears","other")))

geeffdat <- cseffdat |> 
  mutate(gear      = sapply(strsplit(CEmetier6,"_"),function(x)x[1]),
         gear_type = case_when(gear %in% c("TBB","OTB","OTT","PTB","SSC","SDN","SPR","DRB","DRH") ~ "bottom contact gears", #demersal trawls and nets, dredges, beamtrawls
                               gear %in% c("OTM","PTM","PS") ~ "pelagic gears", # midwater trawls and purse seines
                               gear %in% c("GNS","GTR","GND","GTN","GNC","LN","FPO","FPN","FYK","LHP","LLS","LLD","LTL","LHM","HMS","HMD") ~ "static gears", # gillnets, traps, longlines
                               T ~ "other"),# MIS, DIV, GES, FOO, SB
         gear_type = factor(gear_type, levels=c("bottom contact gears","pelagic gears","static gears","other"))) # select only some vessel length

# landings & effort per ICES rectangle  
table(sapply(strsplit(cslanddat$CLmetier6,"_"),function(x)x[1]))
ge_rectangle_data <- gelanddat |> 
  filter(vessel_length %in% cs_vl)|> # select only some vessel length
  group_by(rectangle_id,gear_type,Year) |>
  summarise(land_wgh=sum(land_wgh,na.rm=T),
            land_val=sum(land_val,na.rm=T))|>
  left_join(geeffdat |> 
              filter(vessel_length %in% cs_vl)|> 
              group_by(rectangle_id,gear_type,Year) |>
              summarise(eff_das=sum(eff_das,na.rm=T),
                        eff_kwd=sum(eff_kwd,na.rm=T)))

ge_rectangle_data |> group_by(gear_type,Year) |> summarise(land_wgh=sum(land_wgh,na.rm=T),
                                         land_val=sum(land_val,na.rm=T),
                                         eff_das=sum(eff_das,na.rm=T),
                                         eff_kwd=sum(eff_kwd,na.rm=T))|> View()
# make a summary plot of the landings and effort per gear type and per year


# clean up harbour data
fullharb <- fullharb[!duplicated(fullharb$Harbour),]
fullharb <- fullharb |> filter(!is.na(Harbour))

# harbour pie data
ge_harbour_data <- gelanddat |> 
  filter(vessel_length %in% cs_vl)|> # select only some vessel length
  group_by(harbour_id, vessel_length,gear_type,Year) |>
  summarise(land_wgh=sum(land_wgh,na.rm=T),
            land_val=sum(land_val,na.rm=T))|>
  left_join(geeffdat |> 
              filter(vessel_length %in% cs_vl)|> # select only some vessel length
              group_by(harbour_id, vessel_length,gear_type,Year) |>
              summarise(eff_das=sum(eff_das,na.rm=T),
                        eff_kwd=sum(eff_kwd,na.rm=T)))|>
  left_join(fullharb,by=c("harbour_id" = "Harbour"))|>
  filter(!is.na(lon))
ge_harbour_data <- ge_harbour_data |> filter(harbour_id != "BRCDO" & !(lat<45)&lon <13)

##  maps ----
labels_units  <- list(land_wgh = data.frame(scale_fact = c(1, 1000, 1000000),
                                            unit       = c("kg", "tonnes", "thousand tonnes")),
                      land_val = data.frame(scale_fact = c(1, 1000, 1000000),
                                            unit       = c("euro", "thousand euro", "million euro")),
                      eff_das = data.frame(scale_fact = c(1, 1000, 1000000),
                                           unit       = c("days at sea", "thousand days at sea", "million days at sea")))
library(patchwork)
source(paste0(codePath,"make_ices_map.R"))
for (ge in levels(ge_rectangle_data$gear_type)){
  ge_rect <- ge_rectangle_data |>filter(gear_type==ge)
  ge_harb <- ge_harbour_data |>filter(gear_type==ge) 
  
  ##  weight ----
  # identify the scaling factor depending on the highest value in factor of 1000 
  scale_wgt <- max(ge_rect|> group_by(rectangle_id) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/length(cs_year))|>pull(land_wgh))
  scale_bubble <- max(ge_harb|> group_by(harbour_id) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/length(cs_year))|>pull(land_wgh))
  nice_scalewgt <- as.numeric(as.character(cut(floor(log10(min(c(scale_wgt,scale_bubble)))),breaks = c(-Inf,3,6,Inf),labels=c(1,1000,1000000),right=F)))
 cat(ge,"weight max bubble",scale_bubble,"scale",nice_scalewgt,"\n")
 
  map_gewgh <- make_ices_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/nice_scalewgt)),
    harbour_data = (ge_harb|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_wgh=sum(land_wgh,na.rm=T)/nice_scalewgt)) ,
    land_sf = land,
    proj_type = "laea",
    data_name = c("land_wgh"),
    data_units=labels_units[["land_wgh"]]|>filter(scale_fact==nice_scalewgt)|> pull(unit),
    pie_groupings = c("vessel_length"),
    max_pie_radius = 70000) # same physical size on every map
 # print(map_gewgh)
  ggsave(paste0(resPath,cs_name,ge,"_kg_map.png"),map_gewgh,width=7,height = 4.5)

  ## totals value ----
  # identify the scaling factor depending on the highest value in factor of 1000 
  scale_val <- max(ge_rect|> group_by(rectangle_id) |> summarise(land_val=sum(land_val,na.rm=T)/length(cs_year))|>pull(land_val))
  scale_bubble <- max(ge_harb|> group_by(harbour_id) |> summarise(land_val=sum(land_val,na.rm=T)/length(cs_year))|>pull(land_val))
  nice_scaleval <- as.numeric(as.character(cut(floor(log10(min(c(scale_val,scale_bubble)))),breaks = c(-Inf,3,6,Inf),labels=c(1,1000,1000000),right=F)))
  cat(ge,"value max bubble",scale_bubble,"scale",nice_scaleval,"\n")
  
  map_geval <- make_ices_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(land_val=sum(land_val,na.rm=T)/nice_scaleval)),
    harbour_data = (ge_harb|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_val=sum(land_val,na.rm=T)/nice_scaleval)) ,
    land_sf = land,
    proj_type = "laea",
    data_name = c("land_val"),
    data_units=labels_units[["land_val"]]|>filter(scale_fact==nice_scaleval)|> pull(unit),
    pie_groupings = c("vessel_length"),
    max_pie_radius = 70000) # same physical size on every map
  # print(map_gewgh)
  ggsave(paste0(resPath,cs_name,ge,"_euro_map.png"),map_geval,width=7,height = 4.5)
 

## totals effort ----
  # identify the scaling factor depending on the highest value in factor of 1000 
  scale_eff <- max(ge_rect|> group_by(rectangle_id) |> summarise(eff_das=sum(eff_das,na.rm=T)/length(cs_year))|>pull(eff_das))
  scale_bubble <- max(ge_harb|> group_by(harbour_id) |> summarise(eff_das=sum(eff_das,na.rm=T)/length(cs_year))|>pull(eff_das))
  nice_scaleeff <- as.numeric(as.character(cut(floor(log10(min(c(scale_eff,scale_bubble)))),breaks = c(-Inf,3,6,Inf),labels=c(1,1000,1000000),right=F)))
  cat(ge,"effort max bubble",scale_bubble,"scale",nice_scaleeff,"\n")
  
  map_geeff <- make_ices_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(eff_das=sum(eff_das,na.rm=T)/nice_scaleeff)),
    harbour_data = (ge_harb|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(eff_das=sum(eff_das,na.rm=T)/nice_scaleeff)) ,
    land_sf = land,
    proj_type = "laea",
    data_name = c("eff_das"),
    data_units=labels_units[["eff_das"]]|>filter(scale_fact==nice_scaleeff)|> pull(unit),
    pie_groupings = c("vessel_length"),
    max_pie_radius = 70000) # same physical size on every map
  # print(map_gewgh)
  ggsave(paste0(resPath,cs_name,ge,"_effort_map.png"),map_geeff,width=7,height = 4.5)

## combined plot ----
  # maps: no pie legend, gradient at the bottom of each
  map_gewgh <- make_ices_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/nice_scalewgt)),
    harbour_data = (ge_harb|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_wgh=sum(land_wgh,na.rm=T)/nice_scalewgt)) ,
    land_sf = land,
    proj_type = "laea",
    data_name = c("land_wgh"),
    data_units=labels_units[["land_wgh"]]|>filter(scale_fact==nice_scalewgt)|> pull(unit),
    pie_groupings = c("vessel_length"),
    max_pie_radius = 70000, pie_legend = FALSE, legend_pos = "bottom") # same physical size on every map
  map_geval <- make_ices_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(land_val=sum(land_val,na.rm=T)/nice_scaleval)),
    harbour_data = (ge_harb|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(land_val=sum(land_val,na.rm=T)/nice_scaleval)) ,
    land_sf = land,
    proj_type = "laea",
    data_name = c("land_val"),
    data_units=labels_units[["land_val"]]|>filter(scale_fact==nice_scaleval)|> pull(unit),
    pie_groupings = c("vessel_length"),
    max_pie_radius = 70000, pie_legend = FALSE, legend_pos = "bottom") # same physical size on every map
  map_geeff <- make_ices_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(eff_das=sum(eff_das,na.rm=T)/nice_scaleeff)),
    harbour_data = (ge_harb|>group_by(harbour_id,lon,lat,vessel_length,Year)|> summarise(eff_das=sum(eff_das,na.rm=T)/nice_scaleeff)) ,
    land_sf = land,
    proj_type = "laea",
    data_name = c("eff_das"),
    data_units=labels_units[["eff_das"]]|>filter(scale_fact==nice_scaleeff)|> pull(unit),
    pie_groupings = c("vessel_length"),
    max_pie_radius = 70000, pie_legend = FALSE, legend_pos = "bottom") # same physical size on every map
  
  vl_legend <- make_length_legend(levels(ge_harbour_data$vessel_length), "vessel length")
  
  combined <- (map_gewgh | map_geval | map_geeff) + vl_legend +
    plot_layout(widths = c(1, 1, 1, 0.15))+   # slim panel for the legend
    plot_annotation(
    title = paste(cs_ecoreg, ge),
    subtitle = paste0("RDBES - Average per year, ",cs_year[1],"-",max(cs_year)),     # optional
    theme = theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0),
      plot.subtitle = element_text(size = 10, hjust = 0)
    ))
  
  ggsave(paste0(resPath,cs_name,ge,"_combined_map.png"), combined, width = 12, height = 5)
}


# make maps with offshore wind ---- https://ows.emodnet-humanactivities.eu/geonetwork/srv/api/records/8201070b-4b0b-4d54-8910-abcea5dce57f/attachments/EMODnet_HA_Energy_WindFarms_20260710.zip

OWF <- st_read(paste0(inPath,"EMODnet_HA_Energy_WindFarms_20260710/EMODnet_HA_Energy_WindFarms_pg_20260710.shp"))
source(paste0(codePath,"make_fish_otheract_map.R"))
for (ge in levels(ge_rectangle_data$gear_type)){
  ge_rect <- ge_rectangle_data |>filter(gear_type==ge)
  ge_harb <- ge_harbour_data |>filter(gear_type==ge) 
  
  ##  weight ----
  # identify the scaling factor depending on the highest value in factor of 1000 
  scale_wgt <- max(ge_rect|> group_by(rectangle_id) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/length(cs_year))|>pull(land_wgh))
  nice_scalewgt <- as.numeric(as.character(cut(floor(log10(scale_wgt)),breaks = c(-Inf,3,6,Inf),labels=c(1,1000,1000000),right=F)))
  scale_val <- max(ge_rect|> group_by(rectangle_id) |> summarise(land_val=sum(land_val,na.rm=T)/length(cs_year))|>pull(land_val))
  nice_scaleval <- as.numeric(as.character(cut(floor(log10(scale_val)),breaks = c(-Inf,3,6,Inf),labels=c(1,1000,1000000),right=F)))
  scale_eff <- max(ge_rect|> group_by(rectangle_id) |> summarise(eff_das=sum(eff_das,na.rm=T)/length(cs_year))|>pull(eff_das))
  nice_scaleeff <- as.numeric(as.character(cut(floor(log10(scale_eff)),breaks = c(-Inf,3,6,Inf),labels=c(1,1000,1000000),right=F)))
  map_geOWFwgh <- make_fish_otheract_map(
      rectangles_sf = cs_rectangles,
      rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(land_wgh=sum(land_wgh,na.rm=T)/nice_scalewgt)),
      land_sf = land,
      proj_type = "laea",
      data_name = c("land_wgh"),
      data_units=labels_units[["land_wgh"]]|>filter(scale_fact==nice_scalewgt)|> pull(unit),
      extra_sf   = OWF,
      extra_name = "Offshore wind")
  ggsave(paste0(resPath,cs_name,ge,"_OWF_landings_map.png"),map_geOWFwgh,width=7,height = 4.5)
  
  map_geOWFval <-  make_fish_otheract_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(land_val=sum(land_val,na.rm=T)/nice_scaleval)),
    land_sf = land,
    proj_type = "laea",
    data_name = c("land_val"),
    data_units=labels_units[["land_val"]]|>filter(scale_fact==nice_scaleval)|> pull(unit),
    extra_sf   = OWF,
    extra_name = "Offshore wind")  
  ggsave(paste0(resPath,cs_name,ge,"_OWF_value_map.png"),map_geOWFval,width=7,height = 4.5)
  
  map_geOWFeff <-  make_fish_otheract_map(
    rectangles_sf = cs_rectangles,
    rectangle_data = (ge_rect|> group_by(rectangle_id,Year) |> summarise(eff_das=sum(eff_das,na.rm=T)/nice_scaleeff)),
    land_sf = land,
    proj_type = "laea",
    data_name = c("eff_das"),
    data_units=labels_units[["eff_das"]]|>filter(scale_fact==nice_scaleeff)|> pull(unit),
    extra_sf   = OWF,
    extra_name = "Offshore wind")
  ggsave(paste0(resPath,cs_name,ge,"_OWF_effort_map.png"),map_geOWFeff,width=7,height = 4.5)
  # 
  # vl_legend <- make_length_legend(levels(ge_harbour_data$vessel_length), "vessel length")
  # 
  # combinedOWF <- (map_geOWFwgh | map_geOWFval | map_geOWFeff) + vl_legend +
  #   plot_layout(widths = c(1, 1, 1, 0.15))+   # slim panel for the legend
  #   plot_annotation(
  #     title = paste(cs_ecoreg, ge),
  #     subtitle = paste0("RDBES - Average per year, ",cs_year[1],"-",max(cs_year)),     # optional
  #     theme = theme(
  #       plot.title = element_text(size = 14, face = "bold", hjust = 0),
  #       plot.subtitle = element_text(size = 10, hjust = 0)
  #     ))
  # 
  # ggsave(paste0(resPath,cs_name,ge,"_OWF_combined_map.png"), combinedOWF, width = 12, height = 5)
}

  