# I-210 Westbound: Sunflower Ave to Azusa (PM 43.389 to 39.809)

PeMS District 7 detector data for Tuesday 2024-12-03. 10 mainline stations, 6 on-ramps, 4 off-ramps.
Length by postmile: 3.58 mi (5.76 km). Westbound means decreasing postmile, so station 1 is most upstream.

## Folders
- `Mainline_VDS_I210W_Glendora_Azusa_15min/<day>/N-<VDS>ML.csv`: 48 rows, 06:00 to 17:45
- `Ramps_VDS_I210W_Glendora_Azusa_15min/<day>/N-<VDS>OR.csv` (on-ramp) and `FR.csv` (off-ramp): same rows
- The same two names without `_15min`: 5-minute data, 205 rows, 06:00 to 23:00
- `station_map.csv`: postmile, GPS, lanes, file name, distance and data quality for all 20 detectors

N is the mainline station's order. A ramp carries the N of the station at, or next upstream of, its postmile.

## Columns (no header row, as the ScalaTion loaders expect)
- Mainline: `HH:MM, total flow, avg speed, lane1 flow, lane1 speed, ..., laneN flow, laneN speed`
- Ramps: `HH:MM, flow`

Flow is vehicles per bin; speed is mph. The 5-minute values are as PeMS reports them. In the 15-minute files
flows are summed and speeds are flow-weighted, the same rule as `extractI210WPasadena`.

Stations 1 to 9 have 4 lanes (11 columns). Station 10 (717678) has 5 lanes (13 columns).
Nothing is padded, so the 5-lane `I210_MainlineLayout` does not fit stations 1 to 9.

## Known data problems (06:00 to 18:00)
- 772954 Bonnie Cove: every lane imputed by PeMS.
- 772902 Pasadena Ave: lane 2 of 4 imputed. 767704 Grand off-ramp: lane 2 of 2 imputed.
- 717688 and 717686 (Grand): about 10% low against their neighbours.
- Ramps with the same postmile as a station: PeMS does not say whether they join before or after it.
- The HOV lane is a separate PeMS station at each location and is not included.

Source: `d07_text_station_5min_2024_12_03.txt`; postmiles, GPS and lanes from `d07_text_meta_2023_12_22.txt`.
