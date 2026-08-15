source('shared_analysis.r')

# Get proportion of photons that
# reflect once (reflect_first)
# reach second end after reflection + attenuation (reflect_second)
reflect_props <- function(data) {
  total_first_end = data %>%
    filter(event_type==0 | reflect > 0) %>%
    count()
  
  reflected = data %>%
    filter(reflect > 0) %>%
    count()
  
  data %>% summarize(
    reflect_first = mean(reflect > 0) / mean(event_type==0 | reflect > 0),
    reflect_second = mean((event_type <= 2 & reflect==1) | reflect > 1) / 
      mean((event_type <= 2 & reflect==1) | reflect > 1 | (event_type==0 & reflect == 0))
  )
}

# combine results from multiple attenuation lengths into one file
combined_reflect_atten <- function() {
  attens = c(6, 8, 10, 12, 14, 16, 18, 20)
  files = paste0('reflect_1.8_', attens, 'att.csv')
  
  combined_df = data.frame()
  
  for (i in 1:length(files)) {
    data <- get_data(files[i]) %>% mutate(fiber_atten=attens[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df
}

# plot reflection proportions against attenuation length of fiber
reflect_plot_by_atten <- function(combined_data) {
  combined_data %>% 
    group_by(fiber_atten) %>%
    reflect_props() %>%
    mutate(reflect_first = 100 * reflect_first, reflect_second = 100 * reflect_second) %>%
    ungroup() %>%
    ggplot(aes(x=fiber_atten)) +
      geom_line(aes(y=reflect_first, color='First')) +
      geom_point(aes(y=reflect_first, color='First')) +
      geom_line(aes(y=reflect_second, color='Second')) +
      geom_point(aes(y=reflect_second, color='Second')) +
      labs(x='Attenuation Length (m)', y='Reflection (%)', color='Measured End') +
      theme_classic(base_size=PLOT_TEXT_SIZE)
}

# Reflection proportion plotted by photon starting radius
reflection_r_hist <- function(data, min.=min(data$r_gen), max.=max(data$r_gen), bins=100) {
  data %>%
    mutate(bin=cut(r_gen,breaks=seq(min., max., by=(max.-min.)/bins), labels=FALSE)) %>%
    group_by(bin) %>%
    filter(event_type==0) %>%
    mutate(total=n()) %>%
    filter(reflect > 0) %>%
    summarize(rad=unique(min. + bin * (max.-min.) / bins), proportion=n()/unique(total)) %>%
    ggplot(aes(x=rad, y=proportion*100)) +
    geom_step() +
    xlim(min., max.) +
    labs(x='Radius',y='% of Photons Reflected') +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}