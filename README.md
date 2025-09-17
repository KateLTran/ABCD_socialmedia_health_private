# {{PROJECT NAME}}


The current project utilizes data from ABCD version 5.1, as defined in [ABCD_tables_config.R](configurations/ABCD_tables_config.R).

1. Data Creation:
This part uses the [targets](https://books.ropensci.org/targets/) package to create the dataset.   
Ensure the [path_config.R](configurations/path_config.R) is set up with the location of the ABCD 5.1 files.   
To create the datasets, run the function targets::tar_make() which can be found in the [run.R](run.R) file.   
All data cleaning processes are in the [data organization](data organization) folder.


2. Table 1: 

3. AnalysEs
