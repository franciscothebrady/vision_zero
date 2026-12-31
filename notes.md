# THIS IS AI SLOP BUT I AM USING IT TO KEEP TRACK OF WHAT I DID WITH THE DATA SUE ME
# Methodology

## 1. Data Sources

### 1.1 Fatality Analysis Reporting System (FARS)
We use FARS, a census of all U.S. motor vehicle crashes resulting in at least one fatality within 30 days. We download annual files for 2010–2024, yielding 509,887 crashes and 1,255,013 person records. The Accident and Person files are linked on `(STATE, ST_CASE, YEAR)`.

### 1.2 TIGER/Line Place Boundaries
Incorporated place boundaries come from Census TIGER/Line shapefiles (2020 vintage, full resolution) via the `tigris` R package.

### 1.3 American Community Survey (ACS)
City- and county-level controls (population, mode share, density) are drawn from ACS 5-year estimates.

### 1.4 Vision Zero Adoption Dates
Treatment dates are drawn from Ferenchak (2023) and the Vision Zero Network directory.

## 2. Sample Construction

### 2.1 Coordinate Cleaning
FARS encodes missing coordinates as sentinel values (lat: 77.7777, 88.8888, 99.9999; lon: 777.7777, 888.8888, 999.9999). These are set to `NA`. After cleaning, ~151,000 crashes (29.7%) lack coordinates and are excluded from the city panel but retained in the county panel.

### 2.2 Geographic Assignment
Crashes with valid coordinates are converted to `sf` points (EPSG:4326) and intersected against TIGER place polygons using `st_intersects(sparse = TRUE)`. Each crash is assigned to the first polygon it intersects; crashes outside all incorporated places receive `NA` for place FIPS.

### 2.3 Panel Construction
We build two balanced panels:
- **City-year panel**: incorporated places with ≥1 crash in any year, crossed with 2010–2024
- **County-year panel**: all counties with ≥1 crash, crossed with 2010–2024

Both include zero-death years.

## 3. Validation

### 3.1 Spot-Check
We validate against five major cities (NYC, LA, Chicago, Houston, Phoenix). In all cases, the modal assignment matches the expected city.

### 3.2 RUR_URB Comparison
Among 356,934 post-2015 crashes with clean urban/rural codes, we find 81.5% agreement between FARS's `RUR_URB` and our spatial join. The 18.5% disagreement reflects conceptual differences (Census urbanized areas vs. incorporated boundaries), not errors.

## 4. Outcome Measures

| Outcome | Source | Construction |
|---|---|---|
| Fatal collisions | Accident file | Count of crash records per unit-year |
| Total deaths | Accident file | Sum of `FATALS` per unit-year |
| Pedestrian deaths | Person file | `PER_TYP == 5` and `INJ_SEV