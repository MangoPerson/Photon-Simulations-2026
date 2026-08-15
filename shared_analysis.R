library(dplyr)
library(ggplot2)
library(ggcube)
library(readr)

PLOT_TEXT_SIZE = 16
PLOT_FOLDER = 'plots/reflections/'
DATA_FOLDER = 'C:/Users/thoma/Downloads/TRAP-20260615T144908Z-3-001/TRAP/fibtime/out'

# Read simulation data into a data frame, a
get_data <- function(filename) {
  event_labels = c('Core Accepted', 'Too many reflections', 'Reached Near End', 'Attenuated', 
                   'Escaped', 'Absorbed', 'Other')
  
  data_file = sprintf('%s/%s', DATA_FOLDER, filename)
  read_csv(data_file, show_col_types=FALSE) %>%
    mutate(event_type_str=event_type %>% factor(0:6,event_labels),
           r_gen=sqrt(x_gen^2+y_gen^2))
}

# Significance tests for difference in path lengths between different simulations
t_tests <- function(file1, file2) {
  event_labels = c('Accepted', 'Reached End', 'Reached Near End', 'Attenuated', 
                   'Escaped', 'Absorbed', 'Other')
  
  data1 <- read.csv(sprintf('%s/%s', DATA_FOLDER, file1)) %>%
    mutate(event_type=event_type %>% factor(0:6,event_labels))
  data2 <- read.csv(sprintf('%s/%s', DATA_FOLDER, file2)) %>%
    mutate(event_type=event_type %>% factor(0:6,event_labels))
  
  t.test(data1 %>% filter(event_type=='Reached End') %>% select(path_length), 
         data2 %>% filter(event_type=='Reached End') %>% select(path_length),
         var.equal=FALSE)
}

# Value at which peak of probability density function occurs
get_density_peak <- function(values) {
  dens <- density(values)
  dens$x[which.max(dens$y)]
}

# Caculate speed to reach end of fiber for each photon
add_signal_speed <- function(data, ior=1.59) {
  c=300 # speed of light in mm/ns
  data %>%
    filter(event_type==0) %>%
    mutate(signal_speed=(c * (max(z_end) - z_gen)) / (path_length * ior))
}

# Distribution for an arbitrary variable across all photons
hist <- function(data, variable, bins=100, min=NULL, max=NULL) {
  if (is.null(max)) {
    max = data %>% pull(variable) %>% max()
  }
  if (is.null(min)) {
    min = data %>% pull(variable) %>% min()
  }
  data %>%
    ggplot(aes(x=!!sym(variable))) +
    geom_step(stat='bin', breaks=seq(min, max, by=(max-min)/bins)) +
    labs(y="Number of Photons") +
    theme_classic(base_size=PLOT_TEXT_SIZE) +
    xlim(min, max)
}

# Save plot to shared plot folder
save_plot <- function(plot, title, width=5, height=5, folder=PLOT_FOLDER) {
  filename = sprintf('%s/%s.png', folder, title)
  ggsave(filename, plot, width=width, height=height)
}