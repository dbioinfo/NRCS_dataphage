# NRCS Data Phage

<div align="center">
  <img src="figs/dataphageicon.png" alt="dplogo" width="300">
</div>


This tool was built for the Pietrasiak Lab as a no-code solution to data ingestion, quality checking, and report generation. Distributables available for every OS (Windows, Mac, Linux) and require no initial set up beyond locating the correct input files with the built in file-browser. Example data cache available upon request. 

## Workflow

```mermaid
flowchart TD
    A[(Local Data: xlsx or csv )] --> B[Automatic Data QC] 
    B --> C(Blacklist Problematic Samples) 
    C --> B
    B --> D(Exploratory Analysis)
    D --> G[Manual Quality Checks]
    G --> C
    D --> E[/Tables: pdf or csv/]
    D --> F[/Figures/]
```

## Phenotypes

Data Phage is engineered to solve the specific recurring tasks of the Pietrasiak Lab. There are three distinct phenotypes available: PLFA, Crust Physical Characteristics, and Field Data. Each phenotype processes a specific kind of data and produces unique graphs depending on the analysis requested.  

### PLFA

The PLFA phenotype digests PLFA data from environmental samples to assess biomass composition across sample sites and experimental conditions. 

#### Inputs

This phenotype requires 2 inputs:

| Input | Required | Format | Location | Example |
|-------|:--------:|--------|----------|---------|
| `metadata` | Yes | .xlsx (req column `Sample.ID.2`) |`data/`| `20261025_MetaData_PLFA.xlsx` |
| `aggregated_data` | No | .csv (req column `Sample.ID.2`) |`data/`| `cleaned_crust_data.csv` |
| `PLFA` | Yes | directory of csv (req column `Sample.ID.2`) |`data/PLFANew` |`Biological-Results-1507396_1_21.csv` |
| `nmds` | No | .rds  |`data/nmds/`| `nmds_2026-11-16_1604.rds` |

#### Outputs

This phenotype can produce 4 classes of outputs from the Exploration tab:

| Output | Format | 
|--------|--------|
| `Biomass Bar Graph` | .png |
| `NMDS Dimension Reduction` | .png & .rds | 
| `Alpha Diversity` | .png |
| `Biocrust Violin Plots` | .png |

### Crust Physical Characteristics

The Crust Physical Characteristic phenotype digests surface roughness and stability measurements of various classes of biocrusts. 

#### Inputs

This phenotype requires 2 inputs:

| Input | Required | Format | Location | Example |
|-------|:--------:|--------|----------|---------|
| `roughness_data_raw` | Yes | .xlsx (req column `SampleID`) |`data/`| `NRCS_BSD_SurfaceRoughnessData.xlsx` |
| `roughness_data_agg` | No | .csv (req column `SampleID`) |`data/`| `surface_roughness_stats.csv` |
| `stability_data_raw` | Yes | .xlsx (req column `SampleID`) |`data/` |`NRCS_BSD_AgreggateStabilityData2.xlsx` |
| `stability_data_agg` | No | .csv (req column `SampleID`)  |`data/`| `stability_fracstable.csv` |

#### Outputs

This phenotype can produce 4 classes of graphical outputs from the Exploration tab:

| Output | Format | 
|--------|--------|
| `Roughness Boxplot` | .png |
| `Roughness Tables` | .csv | 
| `Stability Boxplot` | .png |
| `Stability Tables` | .csv |


### Field Data

The Field Data phenotype digests a large number of related measurements taken from each sample site.

#### Inputs

This phenotype requires 3 inputs:

| Input | Required | Format | Location | Example |
|-------|:--------:|--------|----------|---------|
| `surface_measurements` | Yes | .xlsx (req column `PlotID`) |`data/`| `surface_hit_frequency_summary_2026-04-13.csv` |
| `column_mapping` | Yes | .csv (req columns `biocrust_category_coarse`, `all_categories`) |`data/`| `col_names_refined2.csv` |
| `NMDS` | No | .rds | `data/nmds/`| `nmds_2026-11-16_1604.rds` |


#### Outputs

This phenotype can produce 3 classes of graphical outputs from the Exploration Tab

| Output | Format | 
|--------|--------|
| `Feature Map` | .png |
| `Feature Distribution` | .png | 
| `NMDS` | .png & .rds |


> [!WARNING]
> Package under active development. Distributables not yet available for Mac or Windows, but can be compiled locally using the `src/export_shinyelectron.sh` command. Docker image available upon request.


