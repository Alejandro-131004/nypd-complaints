#===============================================================================
# 04_where.R: where the spike-hour victims are (boroughs, precincts, stations)
# Last layer of the transit sequence:
#   when (04_when.R) -> offence level (04_offence_level.R) -> where (this file)
#
# Victims of every age on public transport, on days with classes
# (04_when.R 2.2: the spike hours are not only an under-18 issue)
#   Spike hours (ORANGE): 6-9h and 13-17h
#   Other hours (NAVY):   the comparison, same days
#
# W1 boroughs: share of the spike-hour victims vs share of the other-hour victims
# W1.1 boroughs, under-18 victims only (P5)
# W2 precincts: the 10 with the most spike-hour victims, by severity
# W3 subway stations: the 10 with the most spike-hour victims, by severity
# W4 subway stations per rider: spike-hour victims per million MTA riders (P9)
#===============================================================================
# The two datasets (NYPD and MTA) have no shared code for stations, and the names are written differently

source("R/04_setup.R")

# ------------ Data ------------

# Victims with a valid age group and a known hour, on days with classes
vic_tr   <- nypd_tr |> filter(vic_age_group %in% names(pal_age), !is.na(hour))
class_tr <- vic_tr |> filter(classes == "Classes")

# "STATEN ISLAND" -> "Staten Island"
class_tr$borough <- tools::toTitleCase(tolower(class_tr$boro_nm))

# Offence level, with the same colours as 1_levels_by_hour (04_offence_level.R)
class_tr$level <- factor(class_tr$law_cat_cd, levels = LEVEL,
                         labels = c("Felony", "Misdemeanor", "Violation"))
pal_level <- c(Felony = NAVY, Misdemeanor = BLUE, Violation = LIGHT_BLUE)

# Only the spike hours (W2, W3)
spike_tr <- class_tr |> filter(hour_group == "Spike hours", !is.na(level))


# ------------ W1. Boroughs: spike hours vs other hours ------------

# Share of each group's victims in each borough.
# Orange longer than navy = more than the borough's usual share at the spike hours

boro <- class_tr |> 
  filter(!is.na(borough)) |>
  count(borough, hour_group) |>
  group_by(hour_group) |>
  mutate(share = n / sum(n)) |>
  ungroup()
boro

p_boro <-ggplot(boro, aes(x=share, y=borough, fill=hour_group)) + 
  geom_col(position = position_dodge(width = 0.8), width = 0.7) + 
  scale_y_discrete(limits = rev) + 
  scale_fill_manual(values = pal_hours, breaks = names(pal_hours)) + #spike hours first
  scale_x_continuous(labels = scales::percent) + 
  labs(title = "Victims on Public Transport, by Borough",
       subtitle = paste0("Days with classes, 2020-2025\n",
                         "n = ", scales::comma(sum(boro$n)), " victims"),
       x = "Share of each group's victims", y = NULL, fill = NULL) + 
  theme(legend.position = "top", panel.grid.major.y= element_blank())
p_boro

save_png(p_boro, FIG_WHERE, "1_boroughs", caption = CAP_NYPD_CAL)


# ------------ W1.1 (P5). Under-18 victims by borough ------------

# Same as W1, only the under-18 victims (P3 -> P5 in the diagram)
boro_u18 <- class_tr |>
  filter(!is.na(borough), vic_age_group == "<18") |>
  count(borough, hour_group) |>
  group_by(hour_group) |>
  mutate(share = n / sum(n)) |>
  ungroup()
boro_u18

p_boro_u18 <- ggplot(boro_u18, aes(x=share, y=borough, fill=hour_group)) + 
  geom_col(position = position_dodge(width = 0.8), width = 0.7) + 
  scale_y_discrete(limits = rev) + 
  scale_fill_manual(values = pal_hours, breaks = names(pal_hours)) + #spike hours first
  scale_x_continuous(labels = scales::percent) + 
  labs(title = "Under-18 Victims on Public Transport, by Borough",
       subtitle = paste0("Days with classes, 2020-2025\n",
                         "n = ", scales::comma(sum(boro_u18$n)), " under-18 victims"),
       x = "Share of each group's victims", y = NULL, fill = NULL) + 
  theme(legend.position = "top", panel.grid.major.y= element_blank())
p_boro_u18

save_png(p_boro_u18, FIG_WHERE, "1_1_boroughs_under18", caption = CAP_NYPD_CAL)

# ------------ W2. Precincts ------------

pct <- spike_tr |>
  filter(!is.na(addr_pct_cd)) |>
  mutate(precinct = paste0("Precinct ", addr_pct_cd, ", ", borough)) |>
  count(precinct, level) |>
  group_by(precinct) |>
  mutate(total = sum(n)) |>
  ungroup()

# The 10 precincts with the most spike-hour victims
top_pct <- pct |> distinct(precinct, total) |> slice_max(total, n = 10, with_ties = FALSE)
top_pct

pct <- pct |> filter(precinct %in% top_pct$precinct)

p_pct <- ggplot(pct, aes(x = n, y = reorder(precinct, total), fill = level)) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  geom_text(data = top_pct, aes(x = total, y = reorder(precinct, total), label = total),
            inherit.aes = FALSE, hjust = -0.2, size = TEXT_SIZE, colour = TEXT_2) +
  scale_fill_manual(values = pal_level) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Precincts with the Most Spike-Hour Victims",
       subtitle = "Public transport, days with classes, 2020-2025, the top 10",
       x = "Spike-hour victims", y = NULL, fill = NULL) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())
p_pct

save_png(p_pct, FIG_WHERE, "2_precincts", wide = TRUE, caption = CAP_NYPD_CAL)

# Interactive: the hover gives the number of each level behind the bar, and
# clicking a level in the legend hides it (e.g. leave only the felonies)
# plotly drops the subtitle, so it goes under the title
p_pct_int <- p_pct +
  aes(text = paste0(precinct, "\n", level, ": ", n, " of ", total, " victims")) +
  labs(title = paste0("Precincts with the Most Spike-Hour Victims",
                      "<br><sup>Public transport, days with classes, 2020-2025, the top 10</sup>"))
save_html(ggplotly(p_pct_int, tooltip = "text"), FIG_WHERE, "2_precincts", caption = CAP_NYPD_CAL)

# ------------ W3. Subway stations ------------

# Station names as NYPD records them, with the precinct
# (one name can be two stations, e.g. 125 STREET in precincts 25 and 26)
st <- spike_tr |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", !is.na(station_name),
         !grepl("^DISTRICT", station_name)) |>   # transit district offices are not stations
  mutate(station = paste0(tools::toTitleCase(tolower(station_name)), " (", addr_pct_cd, ")")) |>
  count(station, level) |>
  group_by(station) |>
  mutate(total = sum(n)) |>
  ungroup()

top_st <- st |> distinct(station, total) |> slice_max(total, n = 10, with_ties = FALSE)
top_st

st <- st |> filter(station %in% top_st$station)

p_st <- ggplot(st, aes(x = n, y = reorder(station, total), fill = level)) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  geom_text(data = top_st, aes(x = total, y = reorder(station, total), label = total),
            inherit.aes = FALSE, hjust = -0.2, size = TEXT_SIZE, colour = TEXT_2) +
  scale_fill_manual(values = pal_level) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Subway Stations with the Most Spike-Hour Victims",
       subtitle = "Days with classes, 2020-2025, the top 10 (precinct in brackets)",
       x = "Spike-hour victims", y = NULL, fill = NULL) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())
p_st

save_png(p_st, FIG_WHERE, "3_stations", wide = TRUE, caption = CAP_NYPD_CAL)


# ------------ W4 (P9). Subway stations per rider ------------

# NYPD and MTA have no shared station code, and the names are written differently:
# each subway complaint goes to the nearest MTA station complex (coordinates), if within 300 m
MAX_STATION_M <- 300

# Stations with fewer spike-hour victims are left out (a few victims on few riders gives a high rate by chance)
MIN_VICTIMS <- 20

complexes <- mta |>
  filter(!is.na(latitude), !is.na(longitude)) |>
  distinct(station_complex_id, .keep_all = TRUE) |>
  select(station_complex_id, station_complex, latitude, longitude)

sub_tr <- spike_tr |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", !is.na(latitude), !is.na(longitude),
         !grepl("^DISTRICT", station_name))   # transit district offices are not stations

# Distance (haversine, metres) from each complaint point to each station complex
pts <- sub_tr |> distinct(latitude, longitude)
to_rad <- pi / 180
dlat <- outer(pts$latitude,  complexes$latitude,  "-") * to_rad
dlon <- outer(pts$longitude, complexes$longitude, "-") * to_rad
a <- sin(dlat / 2)^2 + outer(cos(pts$latitude * to_rad), cos(complexes$latitude * to_rad)) * sin(dlon / 2)^2
dist_m <- 2 * 6371000 * asin(pmin(sqrt(a), 1))

pts$station_complex_id <- complexes$station_complex_id[max.col(-dist_m, ties.method = "first")]
pts$dist_m <- apply(dist_m, 1, min)
pts$station_complex_id[pts$dist_m > MAX_STATION_M] <- NA
cat("Points within", MAX_STATION_M, "m of an MTA station:",
    scales::percent(mean(!is.na(pts$station_complex_id)), accuracy = 0.1), "\n")

# MTA riders (paid entries) at the spike hours, on weekdays (MTA has no school calendar)
riders <- mta |>
  filter(hour %in% SPIKE_HOURS, wday_num <= 5) |>
  group_by(station_complex_id) |>
  summarise(riders = sum(riders, na.rm = TRUE), .groups = "drop")

# Spike-hour victims per million riders, by level
st_rate <- sub_tr |>
  left_join(pts, by = c("latitude", "longitude")) |>
  filter(!is.na(station_complex_id)) |>
  count(station_complex_id, level) |>
  group_by(station_complex_id) |>
  mutate(total = sum(n)) |>
  ungroup() |>
  left_join(riders, by = "station_complex_id") |>
  left_join(select(complexes, station_complex_id, station_complex), by = "station_complex_id") |>
  filter(riders > 0) |>
  mutate(rate       = n / riders * 1e6,
         rate_total = total / riders * 1e6,
         station    = sub("/.*", "", station_complex))   # "Times Sq-42 St (N,Q,R,W,S,1,2,3,7)/42 St (A,C,E)" -> first part

top_rate <- st_rate |>
  filter(total >= MIN_VICTIMS) |>
  distinct(station_complex_id, station, total, riders, rate_total) |>
  slice_max(rate_total, n = 10, with_ties = FALSE)
top_rate

st_rate <- st_rate |> filter(station_complex_id %in% top_rate$station_complex_id)

p_rate <- ggplot(st_rate, aes(x = rate, y = reorder(station, rate_total), fill = level)) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  geom_text(data = top_rate, aes(x = rate_total, y = reorder(station, rate_total),
                                 label = scales::number(rate_total, accuracy = 0.1)),
            inherit.aes = FALSE, hjust = -0.2, size = TEXT_SIZE, colour = TEXT_2) +
  scale_fill_manual(values = pal_level) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Subway Stations with the Most Spike-Hour Victims per Rider",
       subtitle = paste0("Days with classes, 2020-2025, the top 10 with at least ", MIN_VICTIMS, " victims\n",
                         "Riders: MTA paid entries at the spike hours, weekdays"),
       x = "Spike-hour victims per million riders", y = NULL, fill = NULL) +
  theme(legend.position = "inside", legend.position.inside = c(1, 0), legend.justification = c(1, 0),
        panel.grid.major.y = element_blank())
p_rate

save_png(p_rate, FIG_WHERE, "4_stations_per_rider", wide = TRUE,
         caption = paste(CAP_NYPD_CAL, CAP_MTA, sep = "\n"))



