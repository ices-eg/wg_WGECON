make_ices_map <- function(rectangles_sf, rectangle_data, harbour_data,
                          data_name = c("land_val","land_wgh","eff_das"),
                          data_units=c("million euro","thousand tonnes","thousand days at sea"),
                          pie_groupings = c("vessel_length"),
                          land_sf = NULL, 
                          proj_type = c("utm", "laea"),
                          pie_sca=2000) {
  
  library(ggplot2)
  library(sf)
  library(dplyr)
  library(ggforce)
  #library(stringr)
  library(ggnewscale)
  
  
  
  # --- Aggregate rectangle & harbour data ---
  xvar <- match.arg(data_name)
  
  rec_yr <- length(unique(rectangle_data$Year))
  rectangle_data <- rectangle_data |>
    group_by(rectangle_id)|>
    summarize(across(all_of(xvar), ~sum(.x, na.rm = T)/rec_yr))
  
  hrb_yr <- length(unique(harbour_data$Year))
  harbour_data <- harbour_data |>
    group_by(harbour_id,vessel_length,lat,lon)|>
    summarize(across(all_of(xvar), ~sum(.x, na.rm = T)/hrb_yr))
  
  
  var_name <- case_when(
    grepl("euro",data_units)~"Value",
    grepl("day",data_units)~"Effort",
    grepl("kg",data_units)|grepl("ton",data_units)~"Landings",
    TRUE~NA_character_
  )
  
  # --- Prepare harbour data for pies ---
  base_radius <- 3000        # min radius in map units
  scale_factor <- pie_sca
  
  yvar <- match.arg(pie_groupings)
  cat_name <- gsub("_"," ",yvar)
  
  harbour_data$x <- harbour_data |> pull(all_of(xvar))
  harbour_data$y <- harbour_data |> pull(all_of(yvar))
  
  harbour_data <- harbour_data %>%
    group_by(harbour_id) %>%
    mutate(total_x = sum(x, na.rm=TRUE)) %>%
    filter(total_x > 0) %>%
    ungroup() %>%
    group_by(harbour_id) %>%
    mutate(prop = x / total_x) %>%
    ungroup() %>%
    arrange(total_x, harbour_id) %>%
    group_by(harbour_id) %>%
    mutate(
      end = 2 * pi * cumsum(prop),
      start = lag(end, default = 0)
    ) %>%
    ungroup() %>%
    mutate(
      r = base_radius + sqrt(total_x) * scale_factor,  # pie radius in map units
      x0 = lon,
      y0 = lat
    )
  
  harbour_sf <- st_as_sf(harbour_data, coords = c("lon", "lat"), crs = 4326) 
  
# crop & transform data
  cs_bbox         <- st_bbox(c(xmin = min(c(harbour_data$lon,rectangles_sf$WEST))-.5,
 			 xmax = max(c(harbour_data$lon,rectangles_sf$EAST))+.5,
			 ymin = min(c(harbour_data$lat,rectangles_sf$SOUTH))-.5, 
                         ymax = max(c(harbour_data$lat,rectangles_sf$NORTH))+.5), crs = 4326)
  
  # --- Choose projection ---
  #use=proj_type
  use <- match.arg(proj_type)
  if (use == "utm"){
    mid_lon <- mean(c(cs_bbox["xmin"], cs_bbox["xmax"]))
    zone <- floor((mid_lon + 180) / 6) + 1
    epsg <- ifelse(mean(c(cs_bbox["ymin"], cs_bbox["ymax"])) >= 0, 32600, 32700) + zone
    crs_proj <- st_crs(epsg)
  } else {
    mid_lon <- mean(c(cs_bbox["xmin"], cs_bbox["xmax"]))
    mid_lat <- mean(c(cs_bbox["ymin"], cs_bbox["ymax"]))
    crs_string <- paste0(
      "+proj=laea +lat_0=", mid_lat,
      " +lon_0=", mid_lon,
      " +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"
    )
    crs_proj <- st_crs(crs_string)
  }

  rectangles_sf <- rectangles_sf %>%
    left_join(rectangle_data, by = "rectangle_id") %>%
    st_transform(crs_proj)
  rectangles_sf$x <- rectangles_sf |> pull(all_of(xvar))
  
  
harbour_sf <- harbour_sf |> st_transform(crs_proj)
  # Update coordinates after transformation
  coords <- st_coordinates(harbour_sf)
  harbour_data$x0 <- coords[, "X"]
  harbour_data$y0 <- coords[, "Y"]
  harbour_data <- harbour_data |> arrange(-total_x)
  
  # projected bbox
  p1 = st_point(c(cs_bbox$xmin,cs_bbox$ymin))
  p2 = st_point(c(cs_bbox$xmax,cs_bbox$ymax))
  sfc = st_sfc(p1, p2, crs = 4326)
  proj_bbox         <- st_bbox(st_transform(sfc, crs_proj))
	
  # --- Crop land_sf ---
  land_sf <- st_crop(land_sf, cs_bbox)
  land_sf <- st_transform(land_sf, crs_proj)

  # --- Base map ---
  p <- ggplot() +
    geom_sf(data = rectangles_sf, aes(fill = x), color = "black", linewidth = 0.1) +
    scale_fill_gradient(low = "grey85", high = "black", name = paste0(var_name,"\n",data_units),na.value = "white")
  
  if(!is.null(land_sf)) p <- p + geom_sf(data = land_sf, fill = "gray90", color = "black", linewidth = 0.2)
  
  p <- p + ggnewscale::new_scale_fill()
  
  # --- Draw pies ---
  for(hid in unique(harbour_data$harbour_id)){
    p <- p + geom_arc_bar(
      data = harbour_data |> filter(harbour_id==hid),
      aes(x0 = x0, y0 = y0, r0 = 0, r = r,
          start = start, end = end, fill = y),
      color = "black", size = 0.2, alpha = 0.85
    )
  }
  
  p <- p + scale_fill_brewer(palette = "Set1", name = cat_name,guide = guide_legend(order = 1))
  
pie_totals <- harbour_data %>% distinct(harbour_id, total_x, r)
  legend_totals <- pretty(pie_totals$total_x, n = 4,min.n=1)
  legend_radii <- base_radius + sqrt(legend_totals) * scale_factor
  
  
 # Position legend under color legend (approximate using data coords)
  legend_x0 <- proj_bbox["xmax"]+(proj_bbox["xmax"]-proj_bbox["xmin"])*.2 + max(legend_radii) * 1
  start_y <- proj_bbox["ymin"] 
  legend_y_positions <- start_y + (seq_along(legend_totals) + 1) * (2.5 * max(legend_radii))
  
  legend_df <- data.frame(
    x0 = legend_x0,
    y0 = legend_y_positions,
    r = legend_radii,
    total = legend_totals
  )
  
  p <- p +
    geom_circle(data = legend_df, aes(x0 = x0, y0 = y0, r = r),
                color = "black", fill = "transparent") +
    geom_text(data = legend_df,
              aes(x = x0 + max(legend_radii) * 2.2, y = y0,
                  label = total),
              hjust = 0.5, vjust = 0.5, size = 3) 
    
  # --- Final plot ---
  p <- p + coord_sf(
    crs = st_crs(crs_proj)) +
    theme_minimal() +
    xlab(NULL) + ylab(NULL)	+
    theme(
      legend.position = "right",
      legend.box = "vertical"
    )
  
  return(p)
}
