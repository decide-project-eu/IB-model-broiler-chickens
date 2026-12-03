
# This is for comparing different scenarios and for sensitivity analysis
# at the end you have datasets that summarize the model outputs


# ------------------------
# Before starting
# ------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr) #for accumulate function
})

source('R_model/R_scripts/output_processing_functions.R')
source('R_model/R_scripts/config_functions.R')

options(scipen = 999)

# load data with growth/feed intake of healthy and diseased birds
# (overwrite this when changing impact disease on growth)
production_info <- read.csv("R_model/data/production_values.csv")


# ------------------------------------------------------
# PARAMETERS AND FILE DIRECTORIES - change in config.yaml
# ------------------------------------------------------

config <- ReadAndValidateConfig("R_model/config/config.yaml")

DOA                   <- config$R_model$DOA
condemnation_base     <- config$R_model$condemnation_base
condemnation_B        <- config$R_model$condemnation_B
slaughter_price       <- config$R_model$slaughter_price
feed_price            <- config$R_model$feed_price
ab_price_per_chick    <- config$R_model$ab_price_per_chick
ab_price_constant     <- config$R_model$ab_price_constant
vaccine_price_per_chick <- config$R_model$vaccine_price_per_chick
growth_factor         <- config$R_model$growth_factor
n_birds               <- config$R_model$n_birds

input_dir             <- config$project$input_dir
output_dir            <- config$project$output_dir
summary_dir           <- config$project$summary_dir

sens_input_dir        <- config$project$sens_input_dir
sens_output_dir       <- config$project$sens_output_dir

sens_condemnation     <- config$R_sensitivity$sens_condemnation
sens_growth_factor    <- config$R_sensitivity$sens_growth_factor

# treated_days is always 3 because this is used for the days when treatment
# is allowed in the EMULSION model.


# ------------------------------------------------------
# EMULSION output: multiple scenarios
# ------------------------------------------------------

files_to_read = list.files(
  path = input_dir,  # directory to search within
  recursive = TRUE,          # search subdirectories
  full.names = TRUE          # return the full path
)

print(paste('Number of files:', length(files_to_read)))

dataFiles = lapply(files_to_read, read.csv)


# loop through all data files
daily_all_scenarios <- list()
all_scenarios <- list()
all_scenarios_summarised <- list()
scenario <- 1
for(model_output in dataFiles){
  
  df <- interpret_output(model_output, growth_factor, production_info)
  
  production_values <- get_production_values(
    df,
    DOA = DOA,
    condemnation_base = condemnation_base,
    condemnation_B = condemnation_B,
    slaughter_price = slaughter_price,
    feed_price = feed_price,
    ab_price_per_chick = ab_price_per_chick,
    ab_price_constant = ab_price_constant,
    vaccine_price_per_chick = vaccine_price_per_chick,
    n_birds = n_birds
    )
  
  end_summary <- get_production_summary(production_values, scenario)
  
  daily_all_scenarios[[scenario]] <- df
  all_scenarios[[scenario]] <- production_values
  all_scenarios_summarised[[scenario]] <- end_summary
  scenario <- scenario + 1
}
daily_all_scenarios <- bind_rows(daily_all_scenarios)
all_scenarios <- bind_rows(all_scenarios)
all_scenarios_summarised <- bind_rows(all_scenarios_summarised)

# provide a summary of different scenarios
check_scenarios(all_scenarios_summarised)

# save output
dir_path <- paste0(output_dir, "/output_", Sys.Date())
dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)

filename_all_days <- file.path(dir_path, "output_all_days.csv")
write.csv(daily_all_scenarios, filename_all_days, row.names = FALSE)
filename <- file.path(dir_path, "output.csv")
write.csv(all_scenarios, filename, row.names = FALSE)
filename_summary <- file.path(dir_path, "output_summarised.csv")
write.csv(all_scenarios_summarised, filename_summary, row.names = FALSE)

# ! note: daily mortality is one day late.


########################
# Sensitivity analysis #
########################

# 1) process and summarise outputs from EMULSION sensitivity runs
# 2) change condemnation and performance in default model


# 1) process and summarise outputs from EMULSION sensitivity runs

files_to_read_sens = list.files(
  path = sens_input_dir,  # directory to search within
  recursive = TRUE,          # search subdirectories
  full.names = TRUE          # return the full path
)
print(paste('Number of files:', length(files_to_read_sens)))
dataFiles_sens = lapply(files_to_read_sens, read.csv)


# loop through all data files
daily_all_scenarios_sens <- list()
all_scenarios_sens <- list()
sens_summarised <- list()
scenario <- 1
for(model_output in dataFiles_sens){

  df <- interpret_output(model_output, growth_factor, production_info)
  production_values <- get_production_values(
    df,
    DOA = DOA,
    condemnation_base = condemnation_base,
    condemnation_B = condemnation_B,
    slaughter_price = slaughter_price,
    feed_price = feed_price,
    ab_price_per_chick = ab_price_per_chick,
    ab_price_constant = ab_price_constant,
    vaccine_price_per_chick = vaccine_price_per_chick,
    n_birds = n_birds
  )
  end_summary <- get_production_summary(production_values, scenario)
  daily_all_scenarios_sens[[scenario]] <- df
  all_scenarios_sens[[scenario]] <- production_values
  sens_summarised[[scenario]] <- end_summary
  scenario <- scenario + 1
}

# 2) change condemnation, performance here

# get default model output
# run loop with condemnation, performance adapted

daily_all_scenarios <- read.csv(filename_all_days)

default_scenario <- daily_all_scenarios %>%
  filter(
    vaccination_scenario == 0,
    introduction_time == 14,
    early_slaughter == 0,
    prop_bact_factor == 1
  )

#search for 'raw' default model (for growth factor change)
files_to_read = list.files(
  path = input_dir,  # directory to search within
  recursive = TRUE,          # search subdirectories
  full.names = TRUE          # return the full path
)
dataFiles = lapply(files_to_read, read.csv)

for(model_output in dataFiles){
  
  # find the default model
  if(model_output$introduction_time[1] == 14){
    if(model_output$vaccination_scenario[1] == 0){
      if(model_output$early_slaughter[1] == 0){
        if(model_output$prop_bact_factor[1] == 1){
          default_model_output <- model_output
          
          # fix bug: add antibiotic_effectiveness if missing
          if(length(default_model_output$antibiotic_effectiveness) == 0){
            print('Antibiotic effectiveness was missing in default model')
            default_model_output$antibiotic_effectiveness = 0.9
          }
        }
      }
    }
  }
}

for(condemnation_B in sens_condemnation){
  production_values <- get_production_values(
    default_scenario,
    DOA = DOA,
    condemnation_base = condemnation_base,
    condemnation_B = condemnation_B,
    slaughter_price = slaughter_price,
    feed_price = feed_price,
    ab_price_per_chick = ab_price_per_chick,
    ab_price_constant = ab_price_constant,
    vaccine_price_per_chick = vaccine_price_per_chick,
    n_birds = n_birds
  )
  end_summary <- get_production_summary(production_values, scenario)
  sens_summarised[[scenario]] <- end_summary
  scenario <- scenario + 1
}

condemnation_B        <- config$R_model$condemnation_B

for(growth_factor in sens_growth_factor){
  # for this one, interpret_output needs to be run
  df <- interpret_output(default_model_output, growth_factor, production_info)
  production_values <- get_production_values(
    df,
    DOA = DOA,
    condemnation_base = condemnation_base,
    condemnation_B = condemnation_B,
    slaughter_price = slaughter_price,
    feed_price = feed_price,
    ab_price_per_chick = ab_price_per_chick,
    ab_price_constant = ab_price_constant,
    vaccine_price_per_chick = vaccine_price_per_chick,
    n_birds = n_birds
  )
  end_summary <- get_production_summary(production_values, scenario)
  sens_summarised[[scenario]] <- end_summary
  scenario <- scenario + 1
}

growth_factor <- "middle"

all_scenarios_summarised_sens <- bind_rows(sens_summarised)

# debug: remove one extra scenario with everything default
all_scenarios_summarised_sens <- all_scenarios_summarised_sens %>%
  filter(
    !(beta == 0.78 & round(recovery, 2) == 0.08 & prop_clinical == 0.90 &
        prop_bact_factor == 1 & mortality_I == 0.0009425 & 
       round(mortality_B, 2) == 0.03 & length_B == 14 & 
       time_before_reduced_growth == 2 & duration_reduced_growth == 8 &
        t_until_bact_inf == 5 & antibiotic_effectiveness == 0.9 & 
       treatment_trigger == 0.002 & condemnation_B == 1 & growth_factor == "middle"
        )
  )

# save output
dir_path <- paste0(sens_output_dir, "/sensitivity_", Sys.Date())
dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)

filename_summary <- file.path(dir_path, "sens_output_summarised.csv")
write.csv(all_scenarios_summarised_sens, filename_summary, row.names = FALSE)

