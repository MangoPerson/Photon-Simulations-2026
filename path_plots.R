source('shared_analysis.r')

# Histogram of Path Length for Photons that Reached the End
path_length_hist <- function(data) {
  only_far_end <- data %>%
    filter(event_type<=1)
  mean_path = only_far_end$path_length %>% mean()
  
  only_far_end %>%
    ggplot(aes(x=path_length)) +
    geom_histogram(bins=50, fill='black',color='black') +
    labs(x='Path Length (mm)',
         y='Number of Photons') +
    geom_vline(xintercept=mean_path,color='red',linewidth=.6) +
    annotate('text', aes(x=mean_path, y=-20,
                         label=sprintf(' Mean Path Length: %smm', format(mean_path,digits=3)), 
                         hjust=0)) +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}

# Path length histograms for multiple fiber diameters
generate_multi_hists <- function() {
  event_labels = c('Accepted', 'Reached End', 'Reached Near End', 'Attenuated', 
                   'Escaped', 'Absorbed', 'Other')
  
  files <- c('fiber14_0.csv', 'fiber18_0.csv')
  sizes <- c('1.4x1000', '1.8x1000')
  
  for (i in 1:length(files)) {
    print(i)
    data <- read_csv(paste0(DATA_FOLDER, '/', files[i]), show_col_types=FALSE) %>%
      mutate(event_type=event_type %>% factor(0:6,event_labels))
    
    path_length_hist_multi(data, sizes[i], 0, 4000, 2000)
  }
}

# Combined data frame for several simulations with multiple absorption values across 
# multiple fiber diameters
path_mean_by_absorption <- function() {
  absorptions <- c('0%', '0.01%', '0.05%', '0.1%', '0.5%', '1%')
  abs_str <- c('0.0', '0.0001', '0.0005', '0.001', '0.005', '0.01')
  
  files_1mm4 <- paste0('fiber_1.4_', abs_str, '.csv')
  files_1mm8 <- paste0('fiber_1.8_', abs_str, '.csv')
  
  combined_df = data.frame()
  
  for (i in 1:length(absorptions)) {
    #    data0 <- get_data(files_1mm[i]) %>% mutate(diameter='1.0mm', absorption=absorptions[i])
    data1 <- get_data(files_1mm4[i]) %>% mutate(diameter='1.4mm', absorption=absorptions[i])
    data2 <- get_data(files_1mm8[i]) %>% mutate(diameter='1.8mm', absorption=absorptions[i])
    
    combined_df <- combined_df %>% bind_rows(data1, data2)
  }
  
  combined_df
}

combined_length <- function() {
  lengths <- seq(1000, 6000, by=1000)
  
  files <- paste0('fiber_', lengths, 'mm.csv')
  
  combined_df <- data.frame()
  
  for (i in 1:length(lengths)) {
    data <- get_data(files[i]) %>% mutate(fiber_len=lengths[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df
}

combined_length_na <- function() {
  lengths <- seq(1000, 6000, by=1000)
  
  files <- paste0('fiber_', lengths, 'mm_na.csv')
  
  combined_df <- data.frame()
  
  for (i in 1:length(lengths)) {
    data <- get_data(files[i]) %>% mutate(fiber_len=lengths[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df
}

combined_rad <- function() {
  rads <- seq(0.5, 1.5, by=.2)
  radstr <- c('0.5', '0.7', '0.9', '1.1', '1.3', '1.5')
  
  files <- paste0('fiber_', radstr, '_0.csv')
  
  combined_df <- data.frame()
  
  for (i in 1:length(rads)) {
    data <- get_data(files[i]) %>% mutate(fiber_rad=rads[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df
}

combined_att <- function() {
  attens <- c(2, 4, 6, 8, 10, 12, 14, 16, 18, 20)
  
  files <- paste0('fiber_', attens, 'e3att.csv')
  
  combined_df <- data.frame()
  
  for (i in 1:length(attens)) {
    data <- get_data(files[i]) %>% mutate(fiber_atten=attens[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df
}

combined_ior <- function() {
  iors <- seq(1.55, 1.75, by=.05)
  iorstr <- c('1.55', '1.6', '1.65', '1.7', '1.75')
  
  files <- paste0('fiber_', iorstr, 'ior.csv')
  
  combined_df <- data.frame()
  
  for (i in 1:length(iors)) {
    data <- get_data(files[i]) %>% mutate(fiber_ior=iors[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df
}

combined_clad_ior <- function() {
  iors <- seq(1.30, 1.50, by=.05)
  #iorstr <- c('1.35', '1.375', '1.40', '1.425', '1.45', '1.475', '1.50')
  iorstr <- c('1.30', '1.35', '1.40', '1.45',  '1.50')
  
  files <- paste0('fiber_clad_ior_', iorstr, '.csv')
  
  combined_df <- data.frame()
  
  for (i in 1:length(iors)) {
    data <- get_data(files[i]) %>% mutate(fiber_ior=iors[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df
}

cladding_acceptance_plot <- function() {
  lengths <- seq(0, .02, by=.0025)
  len_str <- c('1.0', '.9975', '.995', '.9925', '.99', '.9875', '.985', '.9825', '.98')
  
  fiber_len = 1000
  
  files <- paste0('fiber_', len_str, 'clad.csv')
  
  combined_df <- data.frame()
  
  for (i in 1:length(lengths)) {
    data <- get_data(files[i]) %>% mutate(len_clad=lengths[i])
    
    combined_df <- combined_df %>% bind_rows(data)
  }
  
  combined_df %>% 
    mutate(cladding=cladding %>% factor(c(FALSE, TRUE), c('Core', 'Cladding'))) %>%
    group_by(len_clad, cladding) %>% 
    count(event_type) %>% 
    group_by(len_clad) %>%
    mutate(prop=n/sum(n)) %>% 
    filter(event_type==0) %>% 
    ggplot(aes(x=len_clad * fiber_len, y=prop*100, color=cladding)) + 
    geom_line() + 
    geom_point() +
    labs(x='Black Cladding Length (mm)',
         y='Acceptance (%)',
         color='Photon Type') +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}

plot_acc_mean_by_var <- function(combined_data, x_var, y_var, error_width) {
  combined_data %>%
    group_by(!!sym(x_var)) %>%
    summarize(avg=mean(!!sym(y_var)),
              se=sd(!!sym(y_var))/sqrt(n())) %>%
    ggplot(aes(x=!!sym(x_var), y=avg)) +
    geom_line() +
    geom_point() +
    geom_errorbar(aes(ymin=(avg-se),
                      ymax=(avg+se)),
                  width=error_width) +
    theme_classic(base_size=PLOT_TEXT_SIZE) +
    labs(x=x_var,
         y=y_var)
}

path_plot <- function(combined_data, variable, error_width, fiber_length=1000) {
  combined_data %>%
    filter(event_type==0) %>%
    plot_acc_mean_by_var(variable, 'path_length', error_width) +
    labs(y='Path Length (mm)') +
    geom_hline(yintercept=fiber_length, color='red')
}

prop_path_plot <- function(combined_data, error_width) {
  combined_data %>%
    filter(event_type==0) %>%
    mutate(prop_len=path_length/fiber_len) %>%
    plot_acc_mean_by_var('fiber_len', 'prop_len', error_width) +
    labs(x='Fiber Length', y='Path Length / Fiber Length') +
    geom_hline(yintercept=1.0, color='red')
}

signal_speed_plot <- function(combined_data, variable, error_width, ior=1.59) {
  c=300
  combined_data %>%
    filter(event_type==0) %>%
    group_by(!!sym(variable)) %>%
    add_signal_speed(ior) %>%
    # plot_acc_mean_by_var(variable, 'signal_speed', error_width) +
    geom_hline(yintercept=c/ior, color='red') +
    labs(y='Signal Speed (mm/ns)')
}

signal_speed_ior_plot <- function(combined_data, error_width) {
  c=300
  combined_data %>%
    filter(event_type==0) %>%
    group_by('fiber_ior') %>%
    add_signal_speed(combined_data %>% filter(event_type==0) %>% pull(fiber_ior)) %>%
    plot_acc_mean_by_var('fiber_ior', 'signal_speed', error_width) +
    geom_line(aes(y=c/fiber_ior), color='red') +
    labs(x='Core Refractive Index', y='Signal Speed (mm/ns)')
}