# Web Hacking Trends Analysis (R)

An R data analysis project that cleans and explores a dataset of more than
212,000 recorded website hacking (defacement) incidents. It looks at **where**
attacked servers are located, **what technology** they run, and **how severe**
the attacks were in downtime, financial loss and ransom demands.

The project is split into two objectives, each owned by one team member.

---

## Objectives

### Objective 1: Server location vs. hacking incidents
**Author:** AbdelRahman Ashraf · **File:** `objective1_abdelrahman.R`

How does the geographical location of the server relate to how often hacking
incidents happen and how severe they are?

| # | Analysis | Chart |
|---|----------|-------|
| 1 | Top 10 countries by number of incidents | Bar chart |
| 2 | Top 10 countries by average server downtime | Bar chart |
| 3 | Top 10 countries by average financial loss | Bar chart |
| 4 | Top 10 countries by average ransom demand | Bar chart |
| 5 | Top 10 countries by average incidents per IP address | Bar chart |
| 6 | Spread of financial loss in the 8 most attacked countries | Box plot |
| 7 | Average time to recovery by continent | Heatmap |
| 8 | Effect of server OS on loss and frequency, top 5 continents | Interactive 3D bubble chart |

### Objective 2: Web attack trends, impacts and vulnerabilities
**Author:** Mohammed Ashraf · **File:** `objective2_mohammed.R`

Which operating systems, web servers and encodings are most affected, and how
have attacks changed over time?

| # | Analysis | Chart |
|---|----------|-------|
| 1 | Downtime across the top 5 operating systems | Box plot |
| 2 | Total financial loss by the top 10 operating systems | Bar chart |
| 3 | Top 5 character encodings by attack frequency | Bar chart |
| 4 | Top 10 web server versions by median downtime | Lollipop chart |
| 5 | Top 15 web servers by total loss, average loss and downtime | Interactive 3D scatter |
| 6 | Number of attacks per year | Line chart |
| 7 | Downtime distribution for the 10 most attacked web servers | Box plot |
| 8 | Downtime vs. financial loss | Heatmap |

---

## Repository structure

```
web-hacking-trends-analysis-r/
├── setup.R                          # Step 1: install packages, load and clean the data
├── objective1_abdelrahman.R         # Objective 1 analysis
├── objective2_mohammed.R            # Objective 2 analysis
├── hacking_data_not_cleaned 2.csv   # Raw dataset (input)
└── hacking_data_cleaned 3.csv       # Older cleaned copy (not used by the scripts)
```

`setup.R` creates `hacking_data_cleaned.csv` when it runs, and both analysis
scripts read that file.

---

## Dataset

Each row is one hacking incident, with these 12 columns:

| Column | Description |
|--------|-------------|
| `Date` | Date of the incident (dd/mm/yyyy in the raw file) |
| `Notify` | Name or alias of the hacker or group that reported it |
| `URL` | Website that was attacked |
| `IP` | IP address of the server |
| `Country` | Country where the server is located |
| `OS` | Server operating system |
| `WebServer` | Web server software and version |
| `Encoding` | Character encoding of the website |
| `Lang` | Website language |
| `Ransom` | Ransom demanded ($) |
| `DownTime` | Time the server was down (days) |
| `Loss` | Financial loss ($) |

---

## Data cleaning (`setup.R`)

- Removes completely empty rows and columns
- Converts dates to a proper date format and drops rows with invalid dates
- Converts `Ransom`, `DownTime` and `Loss` to numbers. Missing or invalid
  values stay as `NA` (not 0) so they do not pull averages down
- Treats negative values as invalid
- Trims spaces and lowercases text columns
- Removes broken (invalid UTF-8) characters from text
- Fixes cut-off or misspelled country names (e.g. `united state` → `united states`)
- Marks unknown countries and regions that are not countries (e.g. `europe`)
  as `undetectable`
- Fills missing IPs with `0.0.0.0` and labels missing web server, language
  and encoding values
- Removes rows with an unknown OS
- Removes duplicate rows, after the text has been standardized

---

## Requirements

- **R** 4.1 or newer
- **RStudio** (recommended)
- R packages: `dplyr`, `tidyr`, `lubridate`, `ggplot2`, `plotly`, `viridis`,
  `scales`, `forcats`

`setup.R` and `objective1_abdelrahman.R` install any missing packages
automatically. This needs an internet connection the first time.

---

## How to run

1. Clone or download this repository and keep all files in the same folder.
2. Open the project folder in RStudio and set it as the working directory
   (**Session → Set Working Directory → To Source File Location**).
3. Run **`setup.R`** first. It cleans the raw data and saves
   `hacking_data_cleaned.csv`.
4. Run the objective scripts:
   - `objective1_abdelrahman.R`
   - `objective2_mohammed.R`

Charts appear in the RStudio **Plots** pane. The interactive 3D charts open
in the **Viewer** pane.

> `objective1_abdelrahman.R` runs `setup.R` automatically if the cleaned
> dataset does not exist yet, so it can also be run on its own.
