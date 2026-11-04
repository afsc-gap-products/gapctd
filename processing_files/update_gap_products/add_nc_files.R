library(gapctd)
library(ncdf4)

channel <- gapctd::get_connected(schema = "AFSC")

sbe19_hauls <- 
  RODBC::sqlQuery(
    channel = channel,
    query = "SELECT 
  h.hauljoin, 
  h.haul, 
  h.haul_type, 
  h.depth_gear_m, 
  h.depth_m, 
  c.cruise, 
  c.year, 
  c.survey_definition_id, 
  c.vessel_id
  FROM
    gap_products.haul h,
    gap_products.cruise c
  WHERE 
    c.survey_definition_id in (47, 52, 98, 134)
    and h.cruisejoin = c.cruisejoin
    and c.year > 2020
")

path_nc <- list.files(here::here("data"), pattern = ".nc", full.names = TRUE)

con <- ncdf4::nc_open(filename = path_nc[6])

print(con)

names(con)

n_depth <- length(ncdf4::ncvar_get(con, varid = "depth"))

vessel_haul <- 
  data.frame(
    DEPTH = ncdf4::ncvar_get(con, varid = "depth"),
    VESSEL = rep(ncdf4::ncvar_get(con, varid = "vessel"), n_depth),
    HAUL_ID = rep(ncdf4::ncvar_get(con, varid = "haul"), n_depth)
    # DIRECTION = rep(ncdf4::ncvar_get(con, varid = "profile"), n_depth)
  )

vessel_haul$DIRECTION[grepl(pattern = "downcast", x = vessel_haul$DIRECTION)] <- "-1"
vessel_haul$DIRECTION[grepl(pattern = "upcast", x = vessel_haul$DIRECTION)] <- "1"

get_nc_var <- function(nc, var_id) {
  if (var_id %in% names(nc$var)) {
    as.vector(ncdf4::ncvar_get(nc, varid = var_id))
  } else {
    NA
  }
}

profiles <- cbind(
  vessel_haul,
  data.frame(
    sea_water_temperature = get_nc_var(con, "sea_water_temperature"),
    sea_water_pressure = get_nc_var(con, "sea_water_pressure"),
    sea_water_practical_salinity = get_nc_var(con, "sea_water_practical_salinity"),
    sea_water_salinity = get_nc_var(con, "sea_water_salinity"),
    sea_water_electrical_conductivity = get_nc_var(con, "sea_water_electrical_conductivity"),
    sea_water_ph_reported_on_total_scale = get_nc_var(con, "sea_water_ph_reported_on_total_scale"),
    sea_water_dissolved_oxygen = get_nc_var(con, "sea_water_dissolved_oxygen")
  )
)


bottom <- data.frame(
  ncdf4::ncvar_get(con, varid = "haul_depth")
  ncdf4::ncvar_get(con, varid = "sea_floor_temperature")
  ncdf4::ncvar_get(con, varid = "sea_floor_practical_salinity")
  ncdf4::ncvar_get(con, varid = "sea_floor_salinity")
  ncdf4::ncvar_get(con, varid = "sea_floor_dissolved_oxygen")
  ncdf4::ncvar_get(con, varid = "sea_floor_sound_speed_in_sea_water")
  ncdf4::ncvar_get(con, varid = "sea_floor_ph_reported_on_total_scale")
)




# Variables







