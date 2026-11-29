# Checkpoint 3

The code used to create [interactive_daily_tr_minor_crime_seasons](../../fig/03_interactive/underage_public_transport/interactive_daily_tr_minor_crime_seasons.html) can be found inside [03_Hypothesis_3_interactive](../../R/03_Hypothesis_3_interactive.R).

I chose the 4 panel plot from the updates given the previous feedback, [class_vs_no_classes_percentage_public_transport](../../fig/02_exploration/02_rafa/hypothesis_revisited/class_vs_no_classes_percentage_public_transport.png), as I thought it was the plot that can benefit the most from:

 1. being able to dynamically select (filter out) which settings to compare simultaneously
 2. being able to see direct counts and percentages just by overing
 3. being able to zoom into zones with intersecting lines

The modifications done to the 4-panel rationale allow me to represent all 4 settings in a single, larger plot. Hovering over each point displays the complaints count and relative percentage to total underage victims on that specific setting (averaged over all setting days), which allows the viewer to identify relative relationships in complaint peaks while also being able to ascertain whether the absolute magnitude of occurrences justifies taking dedicated action. Clicking a selected setting in the label enables/disables it on demand, allowing for more direct comparisons, further proving the clear issue in specific hours. 
