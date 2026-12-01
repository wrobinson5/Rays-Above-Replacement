# Consistency+

Consistency+ measures how a pitcher’s pitch characteristics change as pitch count increases within an appearance. The project examines velocity, spin rate, induced vertical break, and horizontal break to describe how pitchers maintain or change their pitch profiles as workload increases.

We developed two versions of the metric:
- **Signed Consistency+** rewards more positive attribute trends, including smaller declines or increases.
- **Absolute-Value Consistency+** rewards smaller changes in either direction.

Both versions provide pitch-specific and overall ratings for starting pitchers and relievers. Scores are standardized within season and role, with 100 representing the qualifying average. Consistency+ describes attribute trends rather than overall pitching ability.

## Project Team

Created by Chelsey Chambers, Max Pannell, and William Robinson, with guidance from Dr. Beth Johnson and Michael Model of the Tampa Bay Rays.

## Running the Project

### 1. Obtain the data

Download the 2023, 2024, and 2025 pitch-data CSV files provided to our team by the Tampa Bay Rays:

- `pitches_23.csv`
- `pitches_24.csv`
- `pitches_25.csv`

Place these files in the project’s root folder. The source data are required to reproduce the analyses and are not distributed with this repository.

### 2. Process the pitch data

Run all chunks in `data_processing.Rmd` to prepare the combined pitch dataset and pitcher information.

### 3. Prepare pitcher WAR

Run all chunks in `pitcher_war.Rmd` to prepare season-level pitcher bWAR for comparison with Consistency+.

### 4. Generate the consistency rankings

Run all chunks in each of the four consistency analysis files:

- Starting pitchers — signed slopes
- Relief pitchers — signed slopes
- Starting pitchers — absolute-value slopes
- Relief pitchers — absolute-value slopes

Each file calculates pitcher rankings and saves an RDS score file for the dashboard. Keep the generated RDS files in the project’s root folder.

### 5. Launch the dashboard

Open `app.R` in RStudio and click **Run App**.

The Shiny dashboard displays Consistency+ rankings with filters for consistency method, pitcher role, season, team, pitch type, and pitch characteristic. Users can search for pitchers, sort rankings, and download filtered results.

Team filters display a pitcher’s full-season rating, including all teams they played for that season.

## Exploratory Analysis

The `Initial_Analysis` folder contains our exploratory data analysis, early models, and initial metric drafts.
