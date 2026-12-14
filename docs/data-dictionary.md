# data-dictionary

## Raw data

### [SBE_compiled_data_2002-2024.xlsx](https://doi.org/10.5281/zenodo.10815814)
This dataset contains the data collected from a number of experiments that were conducted within the Sabah Biodiversity Experiment (SBE) project site located within the Malua Forest Reserve in Sabah, Malaysia between 2002–2024. The data collected are measurements taken from 16 species of Dipterocarpaceae seedlings that were planted within the project site. These measurements largely comprise of the diameters at base and breast height of the main stems (in mm), the height of the main stem (in mm), densiometer readings to determine canopy openness, and the level of herbivory experienced by seedlings.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`pl` | Plot number |
|`li`| Line number within each plot |
|`po`| Planting point on each line |
|`location`| Plot location /  seedling tag |
|`plantingdate`| Date of planting |
|`surveydate`| Date of survey |
|`genus`| Genus of the seedling being measured |
|`species`| Species of the seedling being measured |
|`genus_species`| The genus and species of the seedling combined |
|`SpeciesMix`| Type of species mixture (refer to planting design booklet below) |
|`survival`| Did the seedling survive when measurements were being taken? Y or N  |
|`O.N`| Was the seedling planted before the 1<sup>st</sup> or 2<sup>nd</sup> census? (O = Seedlings planted before 1<sup>st</sup> Census, N = Seedlings planted before 2nd census and after 1<sup>st</sup> census) |
|`data_origin`| `full_measurement`, `intensive` or `climber`. The experiment or study that the measurement originated from |
|`sample`| The i<sup>th</sup> sample being measured for a given study  |
|`insectdamage`| Level of leaf damage inflicted by herbivorous insects |
|`mammaldamage`| Level of leaf damage inflicted by herbivorous mammals |
|`treefalldamage`| Type of shoot damage inflicted by falling trees or branches |
|`heightapex`| Measure to the tip of leader shoot (to nearest cm) |
|`diam1`| Measure diameter of stem base at 5cm from the ground (to nearest mm) |
|`diam2`| Same as `diam1` but at right-angle to the first measurement |
|`dbh1`| Measure diameter of stem at 130cm from the ground (to nearest mm) |
|`dbh2`| As with `dbh1`, but at right-angle to the first measurement |
|`DN`| Hemispherical densiometer measurements taken facing North |
|`DE`| Hemispherical densiometer measurement taken facing East |
|`DS`| Hemispherical densiometer measurement taken facing South |
|`DW`| Hemispherical densiometer measurement taken facing West |

## Derived data

### data_cleaned.rds
Cleaned seedling records from the three full Sabah Biodiversity Experiment censuses, produced by [`00_clean-data.R`](../code/scripts/00_clean-data.R). The script reconstructs survival histories, fills missing survey dates, and removes species records outside each plot's inferred planting mixture.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`plant_id`| Seedling identifier combining plot, line, planting position and the original cohort code (`O` or `N`) with underscores |
|`treatment`| Planting treatment (`1-species`, `4-species`, `16-species` or `16-species-cut`). The last category received enhanced liana cutting. |
|`species_mix`| Planting mixture. Monocultures use the accepted species name with an underscore, four-species mixtures use numbered labels such as `4-species(1)`, and both 16-species treatments use `16-species`. |
|`struc_complexity`| Canopy structural complexity treatment (`low` or `high`). Defined for four-species mixtures only. |
|`generic_richness`| Number of genera in a four-species mixture (`2-genera` or `4-genera`). Missing for other mixtures. |
|`block`| Experimental block (`south` for plot numbers below 65, `north` for plot numbers 65 and above) |
|`plot`| Three-digit plot number |
|`line`| Two-digit planting line within a plot |
|`position`| Three-digit planting position within a line |
|`cohort`| `1` for original seedlings or `2` for replacement seedlings planted between the first and second censuses |
|`genus_species`| Accepted genus and specific epithet joined by an underscore. See `species_list.csv` for original names. |
|`planting_date`| Recorded planting date when available |
|`first_survey`| Earliest survey date in the seedling's reconstructed census history |
|`census_no`| Full census number (`01`, `02` or `03`) |
|`census_yr`| Census year range (`2003-2007`, `2011-2013` or `2023-2024`) |
|`survey_date`| Recorded survey date. Missing dates are filled with the plot median for that census, then the overall census median if needed. |
|`survival`| Cleaned census status (`1` = alive, `0` = dead). Missing statuses in surveyed plot lines are initially treated as dead. If a seedling is later found alive, earlier records through the last live census are set to alive. |
|`height_apex`| Height to the tip of the leader shoot (cm) |
|`dbh_mm`| Mean of the available stem diameter measurements at breast height (mm) |
|`dbase_mm`| Mean of the available basal stem diameter measurements (mm), estimated from `dbh_mm` with a stem taper model when basal measurements are missing and DBH is available |

### species_list.csv
Lookup from the original planting names to the accepted World Flora Online names for the 16 species. Generated by [`00_clean-data.R`](../code/scripts/00_clean-data.R).

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`old_name`| Original species name, with a space between genus and specific epithet |
|`family`| Taxonomic family |
|`tribe`| Taxonomic tribe |
|`subgenus`| Taxonomic subgenus, where available |
|`scientific_name`| Accepted scientific name |
|`scientific_name_authorship`| Botanical author citation for the accepted name |

### data_plot_lvl.rds
Plot summaries for seedlings recorded alive in full census `03` (2023–2024), created from `data_cleaned.rds` by [`03_fit-models.R`](../code/scripts/03_fit-models.R). Each row represents one plot.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`plot`| Three-digit plot number |
|`block`| Experimental block (`north` or `south`) |
|`species_mix`| Planting mixture label from `data_cleaned.rds` |
|`treatment`| Planting treatment from `data_cleaned.rds` |
|`generic_richness`| Number of genera in a four-species mixture (`2-genera` or `4-genera`) |
|`struc_complexity`| Canopy structural complexity treatment for four-species mixtures (`low` or `high`) |
|`basal_area`| Total basal area of living seedlings in the plot (m²), calculated by summing `pi * (dbase_mm / 2000)^2` for seedlings with a basal diameter |
|`seedling_density`| Number of living seedlings in the plot |
|`species_richness`| Number of species assigned at planting (1, 4 or 16), taken from `treatment` |
|`log_base4_species_richness`| Base-4 logarithm of planted species richness (0, 1 or 2) |
|`liana_treatment`| `cut` for the `16-species-cut` treatment or `not_cut` for all other treatments |

### biodiv_effects.rds
Additive partitioning of biodiversity effects on plot basal area, calculated by [`02_calculate-biodiversity-effects.R`](../code/scripts/02_calculate-biodiversity-effects.R). Each row represents a four- or 16-species mixture plot without enhanced liana cutting. The calculation uses species counts at census `02` as the baseline and species counts and basal area at census `03` as the outcomes. Monoculture plots provide the reference yields.

|variable                           |definition                        |
|:----------------------------------|:---------------------------------|
|`dens_compl`| Density component of the complementarity effect on basal area (m²) |
|`dens_selec`| Density component of the selection effect on basal area (m²) |
|`size_compl`| Size component of the complementarity effect on basal area (m²) |
|`size_selec`| Size component of the selection effect on basal area (m²) |
|`block`| Experimental block (`north` or `south`) |
|`plot`| Three-digit plot number |
|`treatment`| Planting treatment (`4-species` or `16-species`) |
|`species_mix`| Planting mixture label from `data_cleaned.rds` |
|`struc_complexity`| Canopy structural complexity treatment for four-species mixtures (`low` or `high`) |
|`generic_richness`| Number of genera in a four-species mixture (`2-genera` or `4-genera`) |
|`compl`| Total complementarity effect (m²), equal to `dens_compl + size_compl` |
|`selec`| Total selection effect (m²), equal to `dens_selec + size_selec` |
|`net`| Net biodiversity effect (m²), equal to `compl + selec`. This is observed plot basal area minus the expected basal area based on monoculture yields weighted by the mixture's relative species abundances at census `02`. |
