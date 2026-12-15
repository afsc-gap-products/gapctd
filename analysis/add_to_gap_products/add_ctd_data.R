# Load 2021-2026 CTD data

library(gapctd)

channel <- gapctd::get_connected("AFSC")

ctd_data_2021_2026 <- 
  readRDS(file = here::here("GAPCTD_all_casts_2021_2026.rds"))

dplyr::arrange(ctd_data_2021_2026, depth_m)

ctd_data_2021_2026 |>
  dplyr::group_by(variable, direction) |>
  dplyr::summarise(min = min(value),
                   max = max(value))

# Delete hauljoins that are part of this load
rm_hauljoins <- unique(ctd_data_2021_2026$hauljoin)
max_index <- 1

while(max_index < (length(rm_hauljoins)+999)) {
  
  print(max_index)
  
  RODBC::sqlQuery(
    channel = channel,
    query = paste0("DELETE FROM GAP_PRODUCTS.ENVIRONMENTAL WHERE HAULJOIN IN (",
                   paste(rm_hauljoins[max_index:(max_index+999)], collapse = ", "), ")"))
  
  max_index <- max_index + 999
  
}
# Remove hauljoins prior to appending

RODBC::sqlSave(
  channel = channel, 
  dat = ctd_data_2021_2026, 
  tablename = "RACE_DATA.ENVIRONMENTAL",
  append = TRUE,
  rownames = FALSE, 
  colnames = FALSE, 
  verbose = FALSE,
  safer = FALSE, 
  addPK = FALSE, 
  fast = TRUE, 
  test = FALSE, 
  nastring = NULL
)