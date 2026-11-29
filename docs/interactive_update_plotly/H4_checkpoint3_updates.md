# Checkpoint 3

- **Code:** `R/03_Hypothesis_4_interactive.R`
- **Interactive figures:** `fig/03_interactive/hypothesis_4/h4_interactive_ranking.html` and `fig/03_interactive/hypothesis_4/h4_interactive_monthly.html`
- These interactive plots come from `h4_test_3_station_ranking.png` and `h4_test_5_monthly.png` from **checkpoint 2**.


## Subway stations with the most felonies, 2024-2025
- Hovering over a bar shows the station's **felonies and total complaints, with its rank in each list**, and the share of fare evasion and transit rules among its complaints.
- This shows why a blue station is missed by the ranking of all complaints, without covering the bars with numbers. Clicking an entry in the legend hides that group of stations, so the reader can look only at the stations the total misses.


## Subway complaints per month, 2022-2025
- The **unified hover** shows fare evasion and transit rules and felonies for the same month in one box.
- The **range slider** below the chart zooms into a period, for example around October 2023, when fare evasion and transit rules jumped from 111 to 521 complaints while felonies stayed flat. The static figure shows the whole period at once and cannot show this month in detail.