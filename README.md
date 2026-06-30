# Rotating Machinery RCA Reliability Dashboard

An R Shiny reliability engineering dashboard for Root Cause Analysis (RCA), Mean Time Between Failures (MTBF), and Weibull-based wear-out prediction on rotating machinery sensor logs.

## Engineering Focus

This project combines mechanical component wear behavior with industrial reliability tracking.

Target components include:

- Centrifugal pump bearings
- Pump impellers
- Rotating shafts
- Motor-driven industrial equipment

## What The Dashboard Does

- Parses vibration and thermal sensor CSV logs
- Calculates Mean Time Between Failures (MTBF)
- Flags high-risk vibration and temperature readings
- Generates automated RCA findings
- Plots sensor trends before failure events
- Plots a Weibull-style reliability curve to estimate wear-out behavior

## Tech Stack

- R
- Shiny
- ggplot2
- CSV sensor logs
- Reliability engineering calculations

## Required CSV Format

The input file must include these columns:

```text
timestamp
machine_id
component
vibration_mm_s
temperature_c
failure_event
```

`failure_event` should be:

- `0` for normal operation
- `1` for a recorded failure event

## Sample Data

The repository includes:

```text
data/sample_sensor_log.csv
```

This lets the dashboard run immediately without needing an external data file.

## How To Run

Install the required R packages:

```r
install.packages(c("shiny", "ggplot2", "scales"))
```

Then run:

```r
shiny::runApp()
```

## Example RCA Findings

The dashboard can identify patterns such as:

- Repeated high vibration before failure
- Thermal rise before bearing failure
- Combined vibration and heat stress
- Possible imbalance, misalignment, lubrication degradation, or impeller wear

## Project Structure

```text
Rotating-Machinery-RCA-Reliability-Dashboard/
  app.R
  data/
    sample_sensor_log.csv
  README.md
  .gitignore
```

## GitHub Description

```text
An R Shiny reliability engineering dashboard for RCA, MTBF calculation, and Weibull-based failure prediction on rotating machinery sensor logs.
```
