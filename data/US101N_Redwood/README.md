# US-101 Northbound: Redwood Creek

PeMS District 4 detector data for Tuesday 2019-02-12. 5 mainline stations, 2 on-ramps, 1 off-ramp.
Northbound means increasing postmile, so station 1 is most upstream.

## Folders
- `Mainline_VDS_US101N_Redwood_15min/<day>/N-<VDS>ML.csv`: 48 rows, 06:00 to 17:45
- `Ramps_VDS_US101N_Redwood_15min/<day>/N-<VDS>OR.csv` (on-ramp) and `FR.csv` (off-ramp): same rows
- The same two names without `_15min`: 5-minute data, 205 rows, 06:00 to 23:00
- `station_map.csv`: PeMS metadata for all 8 detectors

N is the mainline station's order. A ramp carries the N of the station at, or next upstream of, its postmile.

## Columns (no header row, as the ScalaTion loaders expect)
- Mainline: `HH:MM, total flow, avg speed, lane1 flow, lane1 speed, ..., laneN flow, laneN speed`
- Ramps: `HH:MM, total flow`

Flow is vehicles per bin; speed is mph. The 5-minute values and the lane numbers are exactly as PeMS reports them.
Nothing is reordered, padded, filled or averaged across days. In the 15-minute files flows are summed and speeds are
flow-weighted. 401834 has 4 lanes (11 columns); the other stations have 5 (13 columns).

## station_map.csv
Direction, GPS, postmile, name and lanes are exactly what PeMS lists in `vds_config.xml` on 2026-12-30.
`Direction_In_2019_File`, `Lanes_In_2019_File`, `Pct_Observed_06_18` and `Lanes_Observed` come from the 2019-02-12 data file.

Where the two PeMS sources disagree:
- 401929: PeMS lists it today as southbound, PM 409.813, 6 lanes. The 2019 file has it as northbound with 5 lanes.
  Its listed postmile and GPS may therefore not be its 2019 position.
- 401833: PeMS lists 6 lanes today. The 2019 file has 5.

404531 lane 4 is marked by PeMS as imputed (not observed) all day.

Source: `d04_text_station_5min_2019_02_12.txt.gz`.
