# Model of infectious bronchitis (IB) in a broiler flock

This model is part of Work Package 4 of the DECIDE Project.
The model is based on the EMULSION framework (Picault et al., 2019).

## Authors

- Yara Slegers, Utrecht University, The Netherlands
- Sébastien Picault, INRAE, France

## Description

The model simulates an outbreak of IB within a broiler flock. It is based on a typical infection in Dutch conventional broiler flocks with a non-nephropathogenic strain. Severe secondary bacterial infections are also taken into account, as are antibiotic treatment and thinning.
Different scenarios can be compared, such as different introduction times, vaccinations, and early slaughter.

## How to run the models

First, you need to install EMULSION. For more information see [here](https://sourcesup.renater.fr/www/emulsion-public/pages/Install.html).

The EMULSION model as specified in the [YAML file](EMULSION_model/model.yaml) can be run directly from the command prompt. Alternatively, the [run_scenarios.py](EMULSION_model/run_scenarios.py) script can be used to run multiple scenarios at once (with all combinations of parameters), and the [run_sens_analysis.py](EMULSION_model/run_sens_analysis.py) script can be used to run the sensitivity analysis.

Broiler growth and feed intake is not implemented within the EMULSION model; instead, an [R script](R_model/R_scripts/output_processing.R) is used to calculate daily growth, flock weight and feed use afterwards, based on the number of chickens with reduced growth at each time step. The datasets that are created by output_processing.R can be used in tables_and_plots.R to create the tables and plots from the manuscript.

The following R packages are used: purrr_1.1.0; dplyr_1.1.4. And for optional visualisations: patchwork_1.3.2; ggplot2_3.5.2; scales_1.4.

## References

S. Picault, Y.-L. Huang, V. Sicard, S. Arnoux, G. Beaunée, P. Ezanno (2019). “EMULSION: Transparent and flexible multiscale stochastic models in human, animal and plant epidemiology”, PLoS Computational Biology 15(9): e1007342.




