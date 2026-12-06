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
# W2 precincts: the 10 with the most spike-hour victims, by severity
# W3 subway stations: the 10 with the most spike-hour victims, by severity
#===============================================================================
# Station matching (W3, W4) written with AI help.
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

# Only the spike hours (W2, W3, W4)
spike_tr <- class_tr |> filter(hour_group == "Spike hours", !is.na(level))


# ------------ W1. Boroughs: spike hours vs other hours ------------

# Share of each group's victims in each borough.
# Orange longer than navy = more than the borough's usual share at the spiker hours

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
                         "n= ", scales::comma(sum(boro$n)), " victims"),
       x = "Share of each group's victims", y = NULL, fill = NULL) + 
  theme(legend.position = "top", panel.grid.major.y= element_blank())
p_boro

save_png(p_boro, FIG_WHERE, "1_boroughs", caption = CAP_NYPD_CAL)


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



# ------------ Subway stations: NYPD name -> MTA station ------------

# The two datasets (NYPD and MTA) have no shared code for stations, and the names are written differently, 
# so each NYPD station gets the nearest MTA station complex (median position of its complaints).
# A few old or odd NYPD names land on the wrong complex and are fixed by hand.
# The key is name + precinct, because one name can be several stations
# (ATLANTIC AVENUE is the L train in precinct 73 and Barclays Ctr in 78).
STATION_FIX <- c(
  "59 ST.-COLUMBUS CIRCLE 18"         = "59 St-Columbus Circle (A,B,C,D,1)",
  "CHAMBERS ST.-WORLD TRADE CENTE 1"  = "Chambers St (A,C)/WTC (E)/Park Pl (2,3)/Cortlandt (R,W)",
  "PARK PLACE 1"                      = "Chambers St (A,C)/WTC (E)/Park Pl (2,3)/Cortlandt (R,W)",
  "BROADWAY/LAFAYETTE 5"              = "Broadway-Lafayette St (B,D,F,M)/Bleecker St (6)",
  "BROADWAY/LAFAYETTE 9"              = "Broadway-Lafayette St (B,D,F,M)/Bleecker St (6)",
  "ATLANTIC AVENUE 88"                = "Atlantic Av-Barclays Ctr (B,D,N,Q,R,2,3,4,5)",
  "110 ST.-CATHEDRAL PKWY. 24"        = "Cathedral Pkwy (110 St) (1)",
  "45 ROAD-COURT HOUSE SQUARE 108"    = "Court Sq (E,G,M,7)",
  "METROPOLITAN AVENUE 104"           = "Middle Village-Metropolitan Av (M)",
  "BEACH 36 STREET 101"               = "Beach 36 St (A)",
  "BAYCHESTER AVENUE 47"              = "Baychester Av (5)",
  "ROOSEVELT ISLAND 114"              = "Roosevelt Island (F)"
)

# Subway victims (transit district offices are not stations)
sub_tr <- vic_tr |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", !is.na(station_name),
         !grepl("^DISTRICT", station_name))

stations <- sub_tr |>
  group_by(station_name, addr_pct_cd) |>
  summarise(lat = median(latitude), lon = median(longitude), .groups = "drop")

complexes <- mta |> distinct(station_complex, borough, latitude, longitude)

# In New York, 1 degree is about 111 km north-south and 84 km east-west
stations$station_complex <- NA
for (i in 1:nrow(stations)) {
  km <- sqrt(((complexes$latitude  - stations$lat[i]) * 111)^2 +
               ((complexes$longitude - stations$lon[i]) * 84)^2)
  stations$station_complex[i] <- complexes$station_complex[which.min(km)]
}

stations$key <- paste(stations$station_name, stations$addr_pct_cd)
fix <- stations$key %in% names(STATION_FIX)
stations$station_complex[fix] <- STATION_FIX[stations$key[fix]]
sum(fix)   # should be 12, one per fix

sub_tr <- left_join(sub_tr, stations |> select(station_name, addr_pct_cd, station_complex),
                    by = c("station_name", "addr_pct_cd"))

# Station name without the lines, e.g. "14 St-Union Sq (L,N,Q,R,W,4,5,6)" -> "14 St-Union Sq"
sub_tr$station <- gsub(" \\([A-Z0-9,]+\\)", "", sub_tr$station_complex)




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






