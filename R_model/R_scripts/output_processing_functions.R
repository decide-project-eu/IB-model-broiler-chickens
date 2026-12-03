
interpret_output <- function(
    df,
    growth_factor,
    production_info
    ){
  
  # takes a dataframe with multiple simulations (rounds or also
  # different scenarios) with one row per step (day)
  
  df <- df %>%
    select(-c(level, agent_id, De)) %>%
    rename(
      day = step,
      red_grow_IB = RGi,
      red_grow_B = RGb,
      total_birds = P
    ) %>%
    left_join(production_info)
  
  # Change growth parameters based on growth factor (for sensitivity analysis)
  if(growth_factor == "low"){
    df <- df %>%
      mutate(
        DG_IB = DG_IB_low,
        DG_B = DG_B_low,
        FI_IB = FI_IB_low,
        FI_B = FI_B_low
      )
    print("growth factor is low")
  }
  else if(growth_factor == "high"){
    df <- df %>%
      mutate(
        DG_IB = DG_IB_high,
        DG_B = DG_B_high,
        FI_IB = FI_IB_high,
        FI_B = FI_B_high
      )
    print("growth factor is high")
  }

   df_clean <- df %>%
    group_by(simu_id) %>%  #for accumulate function of weights
    arrange(simu_id, day) %>%
    mutate(
      # proportions
      normal_growing_birds = NG + NGi + NGr,
      p_normal = normal_growing_birds / total_birds,
      p_IB = red_grow_IB / total_birds,
      p_B = red_grow_B / total_birds,
      p_tot = round(p_normal + p_IB + p_B, 0), # to check
      p_lesions = (B + RL) / total_birds,
      p_no_lesions = (total_birds - (B + RL)) / total_birds,
      
      #mortality
      mortality = percentage_mortality / 100,
      
      # weight
      DG_per_bird = p_normal * DG_healthy + 
        p_IB * DG_IB + 
        p_B * DG_B,
      weight_per_bird = (accumulate(DG_per_bird, ~ .x + .y)) / 1000, # in kg
      total_weight = weight_per_bird * total_birds, # in kg
      
      # weight of thinned birds
      # proportion diseased is the same in thinned and total flock.
      # so fraction thinned * weight at day 34 is a good approximation.
      # This is 0 before thinning.
      thinned_weight = weight_per_bird * cum_thinning,
      
      # feed intake and FCR
      total_daily_FI = (normal_growing_birds * FI_healthy + 
        red_grow_IB * FI_IB +
        red_grow_B * FI_B)
        / 1000, # in kg
      cum_FI = accumulate(total_daily_FI, ~ .x + .y),
      FCR_daily = cum_FI / (total_weight + thinned_weight),
        # this one should be evaluated at thinning and end
      
      #antibiotics
      treatment_start = as.integer(
        not_yet_treated == 0 & lag(not_yet_treated, default = 1) == 1
        ),
      
      growth_factor = growth_factor
    ) %>%
    select(-not_yet_treated)
  
  df_clean
}


get_production_values <- function(
    df,
    DOA,
    condemnation_base,
    condemnation_B,
    slaughter_price,
    feed_price,
    ab_price_per_chick,
    ab_price_constant,
    vaccine_price_per_chick,
    n_birds
    ){
  
  # Get summary statistics (min, mean, max) of outputs, all runs taken together

  # Get outputs at day of thinning
  thinning_summary <- df %>%
    # select only day of thinning for each simulation
    group_by(simu_id) %>%
    filter(day == last(thinning_time)) %>%  #last = value stored at slaughter day
    # calculate outputs
    mutate(
      thinning_day = first(day),
      FCR_thinning = FCR_daily,
      delivered_weight_thinning = thinned_weight - (DOA * thinned_weight),
      condemned_thinning = condemnation_B * p_lesions + 
        condemnation_base * p_no_lesions,
      n_condemned_thinning = condemned_thinning * cum_thinning,
      slaughter_weight_thinning = (1 - condemned_thinning) * delivered_weight_thinning
    ) %>%
    rename(
      n_thinned = cum_thinning,
      weight_per_bird_thinning = weight_per_bird,
      treatment_triggered_thinning = treatment_triggered
    ) %>%
    ungroup() %>%
    select(
      simu_id, 
      thinning_day,
      thinned_weight, 
      FCR_thinning, 
      condemned_thinning,
      n_condemned_thinning,
      slaughter_weight_thinning,
      n_thinned,
      weight_per_bird_thinning,
      treatment_triggered_thinning
    )
  
  # Then get treatment information from day of treatment
  summary_treated_flocks <- df %>%
    filter(treatment_start == 1) %>%
    group_by(simu_id) %>%
    summarise(
      treatment_day = first(day),
      treated = 1,
      treated_flock_size = first(total_birds),
      treated_kg = first(total_weight),
      treated_days = 3, 
      treatment_cost = ab_price_per_chick * treated_flock_size +
        ab_price_constant
    ) %>%
    ungroup()
  
  # Make a df with all simu_ids, otherwise left_join gives error when
  # summary_treated_flocks is empty
  treatment_summary <- df %>%
    distinct(simu_id) %>%
    mutate(
      treatment_day = as.integer(NA),
      treated = 0,
      treated_flock_size = 0,
      treated_kg = 0,
      treated_days = 0, 
      treatment_cost = 0
    ) %>%
    rows_update(summary_treated_flocks, by = "simu_id")
  
  # Then summarise the output at slaughter time,
  # adding output from thinning and treatment days
  end_total <- df %>%
    # select only the last day of each simulation
    arrange(simu_id, day) %>%
    group_by(simu_id) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    # add thinning and treatment summary
    select(-thinned_weight) %>%
    left_join(thinning_summary, by = "simu_id") %>%
    left_join(treatment_summary, by = "simu_id") %>%
    # calculate outputs of slaughter and total (thinning + slaughter)
    mutate(
      condemned_end = condemnation_B * p_lesions + condemnation_base * p_no_lesions,
      n_condemned_end = condemned_end * total_birds,
      condemned_total = (n_condemned_thinning + n_condemned_end) / (n_thinned + total_birds),
      delivered_weight_end = total_weight - (DOA * total_weight),
      slaughter_weight_end = (1 - condemned_end) * delivered_weight_end,
      slaughter_weight_total = slaughter_weight_thinning + 
        slaughter_weight_end,
      weight_revenue = slaughter_weight_total * slaughter_price,
      feed_cost = cum_FI * feed_price,
      vaccination_cost = ifelse(
        vaccination_scenario == 0,
        0,
        vaccine_price_per_chick * n_birds
        ),
      avg_BW = (thinned_weight + total_weight) / (n_thinned + total_birds),
      delta = weight_revenue - feed_cost - treatment_cost - vaccination_cost,
      DDD_year = treated_days / day * 365,   #day is slaughter day
      
      early_thinning_triggered = as.integer(thinning_day < 34),
      early_slaughter_triggered = as.integer(day < 42)
    )
  
  end_total
  
}
  

get_production_summary <- function(df, scenario_id){
  
  # works on the output of get_production_values to summarise to one line
  # per scenario, with mean, min and max values of selected outputs
  # ! the names min and max are used for simplicity, but these are the 
  # 2.5th and 97.5th simulation percentiles.
  
  end_summary <- df %>%
    group_by() %>%
    summarise(
      # Identifiers of scenario and used parameters
      scenario = scenario_id,
      n = n(),
      vaccination_scenario = first(vaccination_scenario),
      introduction_time = first(introduction_time),
      early_slaughter = first(early_slaughter),
      beta = first(beta),
      recovery = first(recovery),
      prop_clinical = first(prop_clinical),
      t_until_bact_inf = first(t_until_bact_inf),
      prop_bact_factor = first(prop_bact_factor),
      time_before_reduced_growth = first(time_before_reduced_growth),
      duration_reduced_growth = first(duration_reduced_growth),
      length_B = first(length_B),
      mortality_I = first(mortality_I),
      mortality_B = first(mortality_B),
      treatment_trigger = first(treatment_trigger),
      antibiotic_effectiveness = first(antibiotic_effectiveness),
      condemnation_B = condemnation_B,
      growth_factor = first(growth_factor),
      slaughter_price = slaughter_price,
      feed_price = feed_price, 
      ab_price_per_chick = ab_price_per_chick,
      ab_price_constant = ab_price_constant,
      vaccine_price = vaccine_price_per_chick,
      
      # summary of infection values
      median_p_prevalence = median(percentage_prevalence)/100,
      min_p_prevalence = quantile(percentage_prevalence, 0.025)/100,
      max_p_prevalence = quantile(percentage_prevalence, 0.975)/100,
      median_p_secondary = median(percentage_prevalence_secondary)/100,
      min_p_secondary = quantile(percentage_prevalence_secondary, 0.025)/100,
      max_p_secondary = quantile(percentage_prevalence_secondary, 0.975)/100,
      median_cum_clin_IB = median(cum_I),
      min_cum_clin_IB = quantile(cum_I, 0.025),
      max_cum_clin_IB = quantile(cum_I, 0.975),
      median_cum_secondary = median(cum_B),
      min_cum_secondary = quantile(cum_B, 0.025),
      max_cum_secondary = quantile(cum_B, 0.975),
      
      # summary of production values
      median_thinned_weight = median(thinned_weight),
      median_end_weight = median(total_weight),
      min_end_weight = quantile(total_weight, 0.025),
      max_end_weight = quantile(total_weight, 0.975),
      median_avg_BW = median(avg_BW), # this includes thinning weights!
      min_avg_BW = quantile(avg_BW, 0.025),
      max_avg_BW = quantile(avg_BW, 0.975),
      median_weight_revenue = median(weight_revenue),
      min_weight_revenue = quantile(weight_revenue, 0.025),
      max_weight_revenue = quantile(weight_revenue, 0.975),
      median_cum_FI = median(cum_FI),
      min_cum_FI = quantile(cum_FI, 0.025),
      max_cum_FI = quantile(cum_FI, 0.975),
      median_FCR = median(FCR_daily), # day 42!
      min_FCR = quantile(FCR_daily, 0.025),
      max_FCR = quantile(FCR_daily, 0.975),
      median_delta = median(delta),
      min_delta = quantile(delta, 0.025),
      max_delta = quantile(delta, 0.975),
      median_cond = median(condemned_total), # includes thinning!
      min_cond = quantile(condemned_total, 0.025),
      max_cond = quantile(condemned_total, 0.975),
      median_feed_cost = median(feed_cost),
      min_feed_cost = quantile(feed_cost, 0.025),
      max_feed_cost = quantile(feed_cost, 0.975),
      median_mort = median(mortality),
      min_mort = quantile(mortality, 0.025),
      max_mort = quantile(mortality, 0.975),
      
      early_thinning_triggered = mean(thinning_day < 34),
      early_slaughter_triggered = mean(day < 42),
      
      #vaccination
      vaccination_cost = mean(vaccination_cost),
      
      #antibiotics
      median_treatment_cost = median(treatment_cost),
      min_treatment_cost = quantile(treatment_cost, 0.025),
      max_treatment_cost = quantile(treatment_cost, 0.975),
      fraction_treatment_triggered = mean(treatment_triggered),
      fraction_treated = mean(treated),
      median_treatment_day = median(treatment_day, na.rm = TRUE),
      min_treatment_day = quantile(treatment_day,0.025, na.rm = TRUE),
      max_treatment_day = quantile(treatment_day, 0.975, na.rm = TRUE),
      median_kg_treated = median(treated_kg),
      min_kg_treated = quantile(treated_kg, 0.025),
      max_kg_treated = quantile(treated_kg, 0.975),
      median_DDD_year = median(DDD_year),
      min_DDD_year = quantile(DDD_year, 0.025),
      max_DDD_year = quantile(DDD_year, 0.975),
      treatment_triggered_at_thinning = mean(treatment_triggered)
    )
  
  end_summary
}
  

check_scenarios <- function(df){
  
  # Get an overview of simulations in the dataset
  
  scenario_check <- df %>%
  summarise(
    n_simulations = n(),
    n_rounds = first(n),
    n_rounds_constant = ifelse(n_distinct(n) > 1, 0, 1),
    vaccination_scenario = list(unique(vaccination_scenario)),
    introduction_times = list(unique(introduction_time)),
    early_slaughter = list(unique(early_slaughter)),
    prop_bact_factor = list(unique(prop_bact_factor))
  )
  View(scenario_check)
}


##################################
#            PLOTS               #
##################################


make_barplot_one_variable <- function(
    x = factor(introduction_time),
    y = median_weight_revenue/1000,
    ymin = min_weight_revenue/1000,
    ymax = max_weight_revenue/1000,
    df = df_day,
    y_lab = "Slaughter weight revenue (x €1,000)",
    x_lab = "IBV introduction day",
    colorscale = c("#00A6D6", "#1F78B4","#6A3D9A"),
    percentage_y = FALSE
){
  p <- ggplot(
    aes(x = {{x}},
        y = {{y}},
        fill = {{x}}
    ),
    data = df
  ) +
    geom_bar(
      position ="dodge",
      stat = "identity"
    ) +
    geom_errorbar(
      aes(
        ymin = {{ymin}},
        ymax = {{ymax}}),
      width=0.5,
      linewidth = 1,
      position ="dodge"
    ) +
    labs(
      y = y_lab, x = x_lab) +
    theme_classic(base_size = 16) +
    theme(
      legend.position="none"
    ) +
    scale_fill_manual(values = colorscale)
    
  if(percentage_y){
    p <- p +
      scale_y_continuous(labels=scales::percent)
  }
  
  p
}

plot_outcomes_per_intro_day <- function(
    vaccination = 0,
    early_slaughter_allowed = 0,
    df = df_summary,
    title_vaccine = FALSE
  ){
  
  df_day <- df %>% 
    dplyr::filter(
    vaccination_scenario == vaccination,
    early_slaughter == early_slaughter_allowed
  )
  
  a <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_cum_clin_IB,
    ymin = min_cum_clin_IB,
    ymax = max_cum_clin_IB,
    y_lab = "Cumulative incidence of \n clinical IB",
    x_lab = "",
    df = df_day
  )
  b <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_cum_secondary,
    ymin = min_cum_secondary,
    ymax = max_cum_secondary,
    y_lab = "Cumulative incidence of \n severe secondary infections",
    x_lab = "",
    df = df_day
  )
  c <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_mort,
    ymin = min_mort,
    ymax = max_mort,
    y_lab = "Mortality",
    x_lab = "",
    df = df_day,
    percentage_y = TRUE
  )
  d <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_cond,
    ymin = min_cond,
    ymax = max_cond,
    y_lab = "Condemnation",
    x_lab = "",
    df = df_day,
    percentage_y = TRUE
  )
  e <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_weight_revenue/1000,
    ymin = min_weight_revenue/1000,
    ymax = max_weight_revenue/1000,
    y_lab = "Slaughter weight revenue \n (x €1,000)",
    x_lab = "IBV introduction day",
    df = df_day
  )
  f <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_feed_cost/1000,
    ymin = min_feed_cost/1000,
    ymax = max_feed_cost/1000,
    y_lab = "Feed cost (x €1,000)",
    x_lab = "IBV introduction day",
    df = df_day
  )
  g <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_treatment_cost,
    ymin = min_treatment_cost,
    ymax = max_treatment_cost,
    y_lab = "Treatment cost (€)",
    x_lab = "IBV introduction day",
    df = df_day
  )
  h <- make_barplot_one_variable(
    x = factor(introduction_time),
    y = median_delta/1000,
    ymin = min_delta/1000,
    ymax = max_delta/1000,
    y_lab = "Margin over feed \n and intervention cost (x €1,000)",
    x_lab = "IBV introduction day",
    df = df_day
  )
  figure <- a / e | b / f | c / g | d / h   # uses patchwork
  figure
  
}
    

make_barplot_with_grouping <- function(
    x = factor(introduction_time),
    y = median_weight_revenue/1000,
    ymin = min_weight_revenue/1000,
    ymax = max_weight_revenue/1000,
    group = factor(
      early_slaughter,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    df = df_day_early,
    y_lab = "Slaughter weight revenue (x €1,000)",
    x_lab = "IBV introduction day",
    colorscale = c("#00A6D6", "#1F78B4","#6A3D9A"),
    pd_width = 0.9,
    percentage_y = FALSE
){
  pd <- position_dodge(width = pd_width)
  
  p <- ggplot(
    aes(x = {{x}},
        y = {{y}},
        group = {{group}},
        fill = {{group}}
    ),
    data = df
  ) +
    geom_bar(
      position = pd,
      stat = "identity"
    ) +
    geom_errorbar(
      aes(
        ymin = {{ymin}},
        ymax = {{ymax}}),
      width = 0.5,
      linewidth = 1,
      position = pd
    ) +
    labs(
      y = y_lab, x = x_lab,
      fill = "Early slaughter allowed"
    ) +
    theme_classic(base_size = 16) +
    theme(
      legend.position="left"
    ) +
    scale_fill_manual(values = colorscale)
  
  if(percentage_y){
    p <- p +
      scale_y_continuous(labels=scales::percent)
  }
  
  p
}


plot_outcomes_with_grouping <- function(
    vaccination = 0,
    df = df_summary,
    title_vaccine = FALSE
) {
  
  df_day_early <- df %>%
    filter(
      vaccination_scenario == vaccination,
      prop_bact_factor == 1
    )
  
  a <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_cum_clin_IB,
    ymin = min_cum_clin_IB,
    ymax = max_cum_clin_IB,
    # group is already defined,
    y_lab = "Cumulative incidence of \n clinical IB",
    x_lab = "",
    df = df_day_early
  )
  
  b <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_cum_secondary,
    ymin = min_cum_secondary,
    ymax = max_cum_secondary,
    y_lab = "Cumulative incidence of \n severe secondary infections",
    x_lab = "",
    df = df_day_early
  )
  
  c <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_mort,
    ymin = min_mort,
    ymax = max_mort,
    y_lab = "Mortality",
    x_lab = "",
    df = df_day_early,
    percentage_y = TRUE
  )
  
  d <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_cond,
    ymin = min_cond,
    ymax = max_cond,
    y_lab = "Condemnation",
    x_lab = "",
    df = df_day_early,
    percentage_y = TRUE
  )
  
  e <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_weight_revenue / 1000,
    ymin = min_weight_revenue / 1000,
    ymax = max_weight_revenue / 1000,
    y_lab = "Slaughter weight revenue \n (x €1,000)",
    x_lab = "IBV introduction day",
    df = df_day_early
  )
  
  f <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_feed_cost / 1000,
    ymin = min_feed_cost / 1000,
    ymax = max_feed_cost / 1000,
    y_lab = "Feed cost (x €1,000)",
    x_lab = "IBV introduction day",
    df = df_day_early
  )
  
  g <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_treatment_cost,
    ymin = min_treatment_cost,
    ymax = max_treatment_cost,
    y_lab = "Treatment cost (€)",
    x_lab = "IBV introduction day",
    df = df_day_early
  )
  
  h <- make_barplot_with_grouping(
    x = factor(introduction_time),
    y = median_delta / 1000,
    ymin = min_delta / 1000,
    ymax = max_delta / 1000,
    y_lab = "Margin over feed \n and intervention cost (x €1,000)",
    x_lab = "IBV introduction day",
    df = df_day_early
  )
  
  figure <- (a / e | b / f | c / g | d / h) +
    plot_layout(guides = 'collect') &
    ggplot2::theme(
      legend.position = "bottom",
      legend.box = "horizontal"
    )
  
  scenario_name <- ifelse(
    vaccination == 0, 'None', ifelse(
      vaccination == 0.5, 'Partial', 'Complete'
    )
  )
  
  if(title_vaccine){
    figure <- figure +
      patchwork::plot_annotation(
        title = paste(
          "Vaccination scenario:",
          scenario_name
        ),
        theme = ggplot2::theme(
          plot.title = ggplot2::element_text(
            hjust = 0.5,
            size = 20,
            face = "bold"
          )
        )
      )
  }
  
  figure
}



plot_infection_dynamics <- function(
    df_daily,
    early_slaughter_values = c(0, 1),
    vaccination_values = c(0, 0.5),
    introduction_time_values = c(14, 21, 28)
) {
  
  # Base filtering
  df_plot <- df_daily %>%
    filter(
      prop_bact_factor == 1,
      early_slaughter %in% early_slaughter_values,
      vaccination_scenario %in% vaccination_values,
      introduction_time %in% introduction_time_values
    ) %>%
  # add labeling
    mutate(
      introduction_label = paste0(
        "Introduction time: ",
        introduction_time
      ),
      early_slaughter_label = ifelse(
        early_slaughter == 0, "Early slaughter: no",
        "Early slaughter: yes"
      ),
      scenario_label = paste(
        introduction_label,
        early_slaughter_label,
        sep = "\n"
      ),
      vaccination_label = case_when(
        vaccination_scenario == 0   ~ "Vaccination: none",
        vaccination_scenario == 0.5 ~ "Vaccination: partial protection",
        vaccination_scenario == 1 ~ "Vaccination: complete protection")
    )
  
  # Calculate medians
  median_df <- df_plot %>%
    group_by(
      scenario_label,
      vaccination_label,
      day
    ) %>%
    summarise(
      median_prev = median(
        percentage_prevalence,
        na.rm = TRUE
      ),
      median_bact = median(
        percentage_prevalence_secondary,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  # Create plot
  ggplot(df_plot, aes(x = day)) +
    
    geom_line(
      aes(
        group = interaction(
          simu_id,
          introduction_time,
          early_slaughter,
          vaccination_scenario,
          drop = TRUE
        ),
        y = percentage_prevalence,
        color = "IBV"
      ),
      linewidth = 0.5,
      alpha = 0.2
    ) +

    geom_line(
      aes(
        group = interaction(
          simu_id,
          introduction_time,
          early_slaughter,
          vaccination_scenario,
          drop = TRUE
        ),
        y = percentage_prevalence_secondary,
        color = "Severe bacterial infection"
      ),
      linewidth = 0.5,
      alpha = 0.2
    ) +

    geom_line(
      data = median_df,
      aes(
        y = median_prev,
        color = "IBV"
      ),
      linewidth = 1.5
    ) +

    geom_line(
      data = median_df,
      aes(
        y = median_bact,
        color = "Severe bacterial infection"
      ),
      linewidth = 1.5
    ) +
    
    facet_grid(
      rows = vars(scenario_label),
      cols = vars(vaccination_label),
      switch = "y"
    ) +
    
    scale_color_manual(
      values = c(
        "IBV" = "#00A6D6",
        "Severe bacterial infection" = "#E99C2B"
      )
    ) +
    
    labs(
      x = "Day",
      y = "Prevalence (%)",
      color = NULL
    ) +
    
    theme_classic(base_size = 16) +
    theme(
      legend.position = "bottom",
      strip.placement = "outside",
      strip.text.y.left = element_text(
        angle = 0,
        hjust = 1,
        size = 12
      ),
      strip.text.x = element_text(
        size = 12
      )
    )
}



