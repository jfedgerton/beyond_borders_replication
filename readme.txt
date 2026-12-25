README

Study Title
Beyond Borders: Networked Interactions as Spatial Data

Authors
Jared F. Edgerton, Assistant Professor, Pennsylvania State University, Department of Political Science and Faculty Affiliate of the Institute for Computational and Data Sciences, University Park, PA, 16802
Gary Uzonyi, Senior Lecturer, University of Strathclyde, Glasgow, Scotland

Abstract

The analysis of spatial politics has been hampered by methodological limitations in measuring dynamic movements across geographic spaces. This challenge is especially pronounced in conflict studies, where these processes are highly interconnected and local. We address this gap by introducing a novel spatiotemporal network measure that transforms event data into a continuous network of interactions. We validate this measure by testing it against established theories on rebel tactics and conducting exploratory analyses. We also assess the measure's predictive accuracy against existing approaches. Our results support the measure, reaffirm theories, highlight variation in rebel tactics by group goals, and improve predictive accuracy. Beyond conflict studies, the proposed measure can be applied to protests, state repression, and other forms of spatial politics.


Overview

This README documents the replication materials for the study. The analysis uses a structured series of R scripts to generate, analyze, and visualize spatiotemporal network data representing actor movement and interaction patterns in violent conflict. All replication files (data, processed data, R scripts, and a master execution script) are designed to ensure reproducibility and resumable execution with full logging.

The replication has two stages.
  Stage 1, data creation (scripts 01-17). Builds the rebel movement networks and network simulations from the raw data in data/ and writes the processed files to data_for_analysis/. This stage takes roughly 300 hours (about 12-13 days) of computing time, not counting script 17, which was not timed.
  Stage 2, analysis (scripts 18-23). Produces the manuscript tables and figures and the appendix tables (scripts 18 and 21-23), from data/ and data_for_analysis/ (the appendix descriptive table group_table.txt is written by script 09). This stage takes roughly 4 hours.
The processed files from Stage 1 are included in data_for_analysis/, so the analysis can be run without the data-creation stage (see "Running only the analysis" below).


Run times

Times for Stage 1 are from the authors' full run (Windows 11, R 4.5.0). Times for Stage 2 are from the PSRM replication (8 GB RAM laptop) and the authors' check on a MacBook Pro.

Stage 1 (data creation)
01_network_movements_all.R                          about 44 hours
02_network_movements_violence_1.R                   about 27 hours
03_network_movements_violence_3.R                   about 6 hours
04_delete_files.R                                   under 1 minute
05_network_movements_all_vary_time.R                about 42 hours
06_network_movements_violence_1_vary_time.R         about 26 hours
07_network_movements_violence_3_vary_time.R         about 7 hours
08_delete_files.R                                   under 1 minute
09_groups_by_state.R                                about 20 minutes
10_network_movements_all_cutoff_10_pct.R            about 43 hours
11_network_movements_violence_1_10_pct.R            about 26 hours
12_network_movements_violence_3_10_pct.R            about 6 hours
13_delete_files.R                                   under 1 minute
14_network_movements_larger_geo_unit.R              about 42 hours
15_network_movements_violence_1_larger_geo_unit.R   about 26 hours
16_network_movements_violence_3_larger_geo_unit.R   about 6 hours
17_delete_files_and_simulate_alt_networks.R         not timed

Stage 2 (analysis)
18_analyze_data_civilian_vs_state_movement.R        about 2.5 hours (mostly the pseudo-jackknife)
19_matching_data_analysis.R                         about 1 hour (mostly the bootstrap loop)
20_network_movements_case_data_viz.r                about 30 minutes (memory intensive; builds a cell-to-cell grid for Russia)
21_robustness_random_edge_order.R                   about 1 minute
22_robustness_state_cutoff_10_pct.R                 about 1 minute
23_robustness_larger_geo_unit.R                     about 1 minute


Running only the analysis (Stage 2)

1. Unzip the replication files so that master_file.r, data/, data_for_analysis/, and programs/ sit in the same project folder.
2. Start R with the working directory set to that project folder.
3. Run the package section of master_file.r (lines 1-152, through the conflicted::conflict_prefer() calls and the printed package versions). This installs and loads all required packages.
4. Source the analysis scripts in order:
     source("programs/18_analyze_data_civilian_vs_state_movement.R")
     source("programs/19_matching_data_analysis.R")
     source("programs/20_network_movements_case_data_viz.r")
     source("programs/21_robustness_random_edge_order.R")
     source("programs/22_robustness_state_cutoff_10_pct.R")
     source("programs/23_robustness_larger_geo_unit.R")
Tables are written to models/ and figures to images/. Do not run master_file.r itself for this purpose, because it runs every script in programs/ starting with script 01.


Running the full replication (Stages 1 and 2)

Start R in the project folder and run:
     source("master_file.r")
master_file.r creates logs/ (the scripts create the other folders), runs every script in programs/ in numeric order, and logs output to logs/. If the run stops, rerunning master_file.r resumes from the first script that has not completed successfully. Running Stage 1 overwrites the processed files in data_for_analysis/.


Data Contents (data/)

This folder contains all public datasets and supporting materials used in the replication. Each file is attributed to its original source or publication.

File: Banks.dta
Source: Correlates of War Project. State System Membership and Geography Data, Version 3.0 (2017).
Description: Geographic and territorial information for states, including area (in km² and mi²), country codes, and years. Used for spatial characteristics and scale measures.

File: Codebook_extsupp.pdf
Source: Pettersson, Therése, and Magnus Öberg. UCDP External Support Dataset Codebook, v1.0 (2020).
Description: Documentation for variables measuring external support to non-state actors.

File: Codebook_UN and Non-UN Peacekeeping_v2-2019.pdf
Source: Bara, Corinne, and Lisa Hultman (2020). UN and Non-UN Peacekeeping Dataset v2 codebook.
Description: Codebook describing international peacekeeping mission data.

File: cow_nmc.rds
Source: Singer, Bremer, and Stuckey (1972). Correlates of War National Material Capabilities, Version 7.1.
Description: Annual country-level indicators of military and industrial capability.

File: forge_codebook_public.pdf
Source: Braithwaite, Jessica Maves, and Kathleen Gallagher Cunningham. Foundations of Rebel Group Emergence (FORGE) Dataset Codebook v1.0.
Description: Documentation for the FORGE data on rebel group origins, goals, and ideology.

File: forge_v1.0_public.dta
Source: Braithwaite, Jessica Maves, and Kathleen Gallagher Cunningham (2020). When Organizations Rebel: Introducing the Foundations of Rebel Group Emergence (FORGE) Dataset. International Studies Quarterly, 64(1): 183-193.
Description: Group-level data on the origins, goals (e.g., independence, regime change), and ideology of rebel groups, used to code group goals.

File: GEDEvent_v21_1.RData
Source: Sundberg, Ralph, and Erik Melander. UCDP Georeferenced Event Dataset (GED) v21.1.
Description: Event-level data on organized violence by date, location, and actor.

File: gw_sdp_gdp.rds
Source: Anders, Therese, Christopher J. Fariss, and Jonathan N. Markowitz (2020). Bread Before Guns or Butter: Introducing Surplus Domestic Product (SDP). International Studies Quarterly, 64(2): 392-405.
Description: Country-year estimates of GDP, GDP per capita, and surplus domestic product, keyed to Gleditsch-Ward country codes.

File: milc-10.xls
File: milc_10_import.xls
Source: Cunningham, Gleditsch, and Salehyan. Militarized Interstate and Civil Conflict (MILC) Dataset v1.0.
Description: Measures of militarization and conflict episodes.

File: mpd2020.dta
Source: Bolt, Jutta, and Jan Luiten van Zanden (2020). Maddison Project Database, version 2020.
Description: Country-year estimates of GDP per capita and population.

File: nsa_v3.4_21November2013.asc
Source: Cunningham, Gleditsch, and Salehyan. Non-State Actor Dataset (NSA) v3.4.
Description: Characteristics and participation of non-state armed groups.

File: NSAEX_codebook.pdf
Source: Cunningham, Gleditsch, and Salehyan. Non-State Actor Dataset Codebook v3.4.
Description: Codebook for variables in the NSA dataset.

File: PRIO-GRID-Codebook.pdf
File: PRIO-GRID Static Variables - 2022-05-23.csv
File: PRIO-GRID Yearly Variables for 1989-2014 - 2022-05-23.csv
Source: Tollefsen, Andreas Forø, Håvard Strand, and Halvard Buhaug (2012). PRIO-GRID: A Unified Spatial Data Structure. Journal of Peace Research, 49(2): 363-374.
Description: Spatial grid data linking demographic, geographic, and conflict covariates at 0.5° resolution.

File: rebel_strength_by_actorid.rds
Source: Derived by authors from UCDP actor metadata and supplementary conflict data.
Description: Measures estimated relative strength of rebel organizations by actor ID.

File: translate_actor.csv
File: translate_dyad.csv
Source: Created by authors.
Description: Crosswalk files linking UCDP actor and dyad identifiers across datasets.

File: ucdp-dyadic-221.RData
Source: Pettersson, Therése, and Magnus Öberg. UCDP Dyadic Dataset v22.1 (2023).
Description: Dyad-year data on organized armed conflicts between actors.

File: ucdp_mic_codebook.pdf
Source: Eck, Kristine, and Lisa Hultman. UCDP One-Sided and Non-State Conflict (MIC) Dataset v22.
Description: Event-level records of non-state and one-sided violence.

File: UCDP External Support in Non-state Conflict Dataset v.1.0.xlsx
Source: Pettersson, Therése, and Magnus Öberg. UCDP External Support Dataset v1.0 (2020).
Description: Information on military, logistical, and financial support to non-state actors.

File: UN and Non-UN Peacekeeping_v2-2019.dta
File: UN and Non-UN Peacekeeping_v2-2019.xlsx
Source: Bara, Corinne, and Lisa Hultman (2020). Just Different Hats? Comparing UN and Non-UN Peacekeeping. International Peacekeeping, 27(3): 341-368.
Description: Data on the presence, size, and type of peacekeeping operations by mission and year.

File: V-Dem-CY-Core-v12.rds
Source: Coppedge, Michael et al. Varieties of Democracy (V-Dem) Dataset v12. University of Gothenburg.
Description: Country-year measures of democracy and governance attributes.

File: world.cities.rds
Source: world.cities data from the R "maps" package.
Description: Global city coordinate, capital, and population data used to locate capitals and label maps.


Processed Data (data_for_analysis/)

These files are created by scripts 01-17 (and article_data.csv/.xlsx, which is hand-coded by the authors) and are included so that the analysis (scripts 18-23) can be run directly.

all_movements_v2.rds                                  Rebel movement networks, all violence (script 01)
all_movements_type_of_violence_1.rds                  Rebel movement networks, rebel-state violence (script 02)
all_movements_type_of_violence_3.rds                  Rebel movement networks, rebel-civilian violence (script 03)
all_movements_v2_vary_time.rds                        Robustness, randomized order of same-day attacks, all violence (script 05)
all_movements_type_of_violence_1_vary_time.rds        Robustness, randomized order, rebel-state violence (script 06)
all_movements_type_of_violence_3_vary_time.rds        Robustness, randomized order, rebel-civilian violence (script 07)
group_table.txt                                       Appendix descriptive statistics (script 09)
all_movements_v2_10_pct.rds                           Robustness, 10% state cutoff, all violence (script 10)
all_movements_type_of_violence_1_10_pct.rds           Robustness, 10% state cutoff, rebel-state violence (script 11)
all_movements_type_of_violence_3_10_pct.rds           Robustness, 10% state cutoff, rebel-civilian violence (script 12)
all_movements_v2_larger_geo_unit.rds                  Robustness, 100 km regions, all violence (script 14)
all_movements_type_of_violence_1_larger_geo_unit.rds  Robustness, 100 km regions, rebel-state violence (script 15)
all_movements_type_of_violence_3_larger_geo_unit.rds  Robustness, 100 km regions, rebel-civilian violence (script 16)
network_simulations.rds                               Simulated comparison networks (script 17; see note below)
article_data.csv, article_data.xlsx                   Hand-coded review of existing research used for the first figure (read by script 18)
data_for_analysis.rds                                 Analysis data set (written by script 18, read by script 19)

Note on network_simulations.rds. The included file was generated by an earlier version of script 17 from the same observed networks; its observed network measures are identical to all_movements_v2.rds for all 923 groups with at least one edge.


System Information

The original analysis was run on Windows 11 x64 with R 4.5.0 (2025-04-11 ucrt) in RStudio. The analysis stage has also been run by the PSRM replication team, scripts 18 and 19 have been run with R 4.3.3 and ggplot2 4.0.3, and script 20 has been run on macOS with R 4.5.

Attached packages in the original run:
vip_0.4.1, tidyr_1.3.1, texreg_1.39.4, reshape2_1.4.4, plyr_1.8.9, merTools_0.6.3, arm_1.14-4, MatchIt_4.7.2, MASS_7.3-65, lubridate_1.9.4, lme4_1.1-37, Matrix_1.7-3, igraph_2.1.4, haven_2.5.4, ggrepel_0.9.6, ggalluvial_0.12.5, ggplot2_4.0.0, dplyr_1.1.4, cowplot_1.1.3, countrycode_1.6.1
Script 20 also uses patchwork, rnaturalearth, and rnaturalearthdata.

master_file.r installs any missing packages. The vip package has been archived on CRAN, so master_file.r installs vip 0.4.1 from the CRAN archive if it is not already installed.


File Structure

project_directory/
|-- data/                 # Input datasets (included)
|-- data_for_analysis/    # Processed data for analysis (included; recreated by scripts 01-17)
|-- programs/             # Scripts 01-23 (included)
|-- master_file.r         # Main execution script (included)
|-- readme.txt            # This documentation (included)
|-- GED/                  # Networked movements of rebel groups for all violence (created and overwritten during the program sequence)
|-- GED_save/             # Copy of the script 01 networks used for the network simulations in script 17 (created by script 04)
|-- GED_violence_1/       # Networked movements for rebel-state violence (created and overwritten during the program sequence)
|-- GED_violence_3/       # Networked movements for rebel-civilian violence (created and overwritten during the program sequence)
|-- images/               # Figures (created by scripts 18-20)
|-- models/               # Tables and saved models (created by scripts 18 and 21-23)
|-- logs/                 # Logs written by master_file.r


Script Descriptions

01_network_movements_all.R - Creates rebel networks for the movement of rebel groups for all violence and writes them to a GED folder.
02_network_movements_violence_1.R - Creates rebel networks for the movement of rebel-state violence and writes them to a GED_violence_1 folder.
03_network_movements_violence_3.R - Creates rebel networks for the movement of rebel-civilian violence and writes them to a GED_violence_3 folder.
04_delete_files.R - Copies the group networks in GED to GED_save for the network simulations, then deletes the GED, GED_violence_1, and GED_violence_3 folders.
05_network_movements_all_vary_time.R - Creates rebel networks for all violence, randomizing edge order when attacks occur at the same time (robustness check), and writes them to a GED folder.
06_network_movements_violence_1_vary_time.R - Creates rebel networks for rebel-state violence, randomizing edge order when attacks occur at the same time (robustness check), and writes them to a GED_violence_1 folder.
07_network_movements_violence_3_vary_time.R - Creates rebel networks for rebel-civilian violence, randomizing edge order when attacks occur at the same time (robustness check), and writes them to a GED_violence_3 folder.
08_delete_files.R - Deletes the GED, GED_violence_1, and GED_violence_3 folders created with randomized edge order.
09_groups_by_state.R - Produces descriptive statistics on network movement for the appendix.
10_network_movements_all_cutoff_10_pct.R - Creates rebel networks for all violence, including only states where a group carried out more than 10% of its attacks (robustness check), and writes them to a GED folder.
11_network_movements_violence_1_10_pct.R - Creates rebel networks for rebel-state violence with the 10% cutoff (robustness check) and writes them to a GED_violence_1 folder.
12_network_movements_violence_3_10_pct.R - Creates rebel networks for rebel-civilian violence with the 10% cutoff (robustness check) and writes them to a GED_violence_3 folder.
13_delete_files.R - Deletes the GED, GED_violence_1, and GED_violence_3 folders created with the 10% cutoff.
14_network_movements_larger_geo_unit.R - Creates rebel networks for all violence using 100 by 100 kilometer subnational regions as geographic nodes (robustness check) and writes them to a GED folder.
15_network_movements_violence_1_larger_geo_unit.R - Creates rebel networks for rebel-state violence using 100 by 100 kilometer regions (robustness check) and writes them to a GED_violence_1 folder.
16_network_movements_violence_3_larger_geo_unit.R - Creates rebel networks for rebel-civilian violence using 100 by 100 kilometer regions (robustness check) and writes them to a GED_violence_3 folder.
17_delete_files_and_simulate_alt_networks.R - Deletes the GED, GED_violence_1, and GED_violence_3 folders created with the larger regions and simulates comparison networks (Erdos-Renyi, Watts-Strogatz, and Barabasi-Albert) with the same node count (read from GED_save) and density as each observed network.
18_analyze_data_civilian_vs_state_movement.R - Analyzes the network data and produces the main text tables and figures, the appendix models without the lagged dependent variable (SI Tables 7-8), and the local transitivity models (SI Tables 9-10). In the within-group models, the lagged dependent variable is the previous month's transitivity for the same violence type (civilian or state). An earlier version of the code used the lag of the other violence type; this was corrected in November 2026. The correction changes Table 3, Figure 4, and SI Tables 2, 4, and 6, which are updated in the final version of the article.
19_matching_data_analysis.R - Runs the matching analyses, the network simulation figures, and the predictive accuracy comparison. The accuracy comparison uses 1,000 bootstrap resamples drawn with replacement; each model is fit on the resample and evaluated on the out-of-bag rows (those not drawn, about 37% of the data).
20_network_movements_case_data_viz.r - Produces the case maps and network figures for FARC and the Chechen Republic of Ichkeria.
21_robustness_random_edge_order.R - Appendix robustness check with randomized edge order for simultaneous attacks (SI Tables 1-2; models/table_vary_time_main.txt, models/table_random_time.txt). Uses the *_vary_time files from scripts 05-07.
22_robustness_state_cutoff_10_pct.R - Appendix robustness check including only states with more than 10% of a group's attacks (SI Tables 3-4; models/table_10_pct_main.txt, models/table_10_pct.txt). Uses the *_10_pct files from scripts 10-12.
23_robustness_larger_geo_unit.R - Appendix robustness check with 100 x 100 km subnational units (SI Tables 5-6; models/table_larger_unit_main.txt, models/table_larger_unit.txt). Uses the *_larger_geo_unit files from scripts 14-16.

For any issues, contact the project maintainer Jared Edgerton, jared.edgerton@gmail.com.
