source('shared_analysis.r')

# 3D Scatter of Photon Starting Position
xyz_gen_scatter <- function(data) {
  data %>% ggplot(aes(x=x_gen,y=y_gen,z=z_gen)) +
    geom_point(size=.7) +
    coord_3d() +
    labs(x='x (mm)', 
         y='y (mm)', 
         z='z (mm)') +
    theme_bw(base_size=PLOT_TEXT_SIZE)
}

# 2D Scatter of Photon Starting x/y
xy_gen_scatter <- function(data) {
  data %>% ggplot(aes(x=x_gen, y=y_gen)) +
    geom_point(size=.7) +
    labs(x='x (mm)',
         y='y (mm)') +
    theme_bw(base_size=PLOT_TEXT_SIZE)
}

# Histogram of Photon Starting cos(theta) Velocity
costh_gen_hist <- function(data) {
  data %>% ggplot(aes(x=vz_gen)) +
    geom_step(stat='bin',bins=100,color='black') +
    labs(x='Vertical Velocity',
         y='Number of Photons') +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}

# Histogram of Photon Starting phi velocity
phi_gen_hist <- function(data) {
  data %>% mutate(phi=atan2(vy_gen, vx_gen)) %>%
    ggplot(aes(x=phi)) +
    geom_step(stat='bin',bins=100,color='black') +
    labs(x='Phi component of Velocity',
         y='Number of Photons') +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}

# 3D Scatter of Photon Starting Velocity
xyz_velocity_scatter <- function(data) {
  data %>% ggplot(aes(x=vx_gen,y=vy_gen,z=vz_gen)) +
    geom_point() +
    coord_3d() +
    zlim(-1, 1) +
    labs(x='x', 
         y='y', 
         z='z') +
    theme_bw(base_size=PLOT_TEXT_SIZE)
}

# Bar Graph of Event Types
event_type_bar <- function(data) {
  data %>% ggplot(aes(x=event_type_str)) +
    geom_bar(fill='black',color='white') +
    labs(x='Event Type',
         y='Number of Photons') +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}

# 3D Scatter of Photon Final Position
xyz_final_scatter <- function(data) {
  data %>% ggplot(aes(x=x_end,y=y_end,z=z_end,color=event_type_str)) +
    geom_point() +
    coord_3d() +
    labs(x='x (mm)', 
         y='y (mm)', 
         z='z (mm)',
         color='Event Type') +
    theme_bw(base_size=PLOT_TEXT_SIZE)
}

# 2D Scatter of Photon Final XY Position
xy_final_scatter <- function(data) {
  data %>% ggplot(aes(x=x_end,y=y_end)) +
    geom_point() +
    labs(x='x (mm)', 
         y='y (mm)') +
    theme_bw(base_size=PLOT_TEXT_SIZE)
}

# Number of accepted photons plotted by starting radius
acceptance_radius_hist <- function(data, radius) {
  data %>%
    filter(event_type==0) %>%
    ggplot(aes(x=sqrt(x_gen^2+y_gen^2))) +
    geom_step(stat='bin', bins=100) +
    labs(x='Generated Radius', y='Number of Accepted Photons') +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}

# Proportion of accepted photons / total, plotted by starting radius
r_hist_acc_total <- function(data, min=min(data$r_gen), max=max(data$r_gen), bins=100) {
  data %>%
    mutate(bin=cut(r_gen,breaks=seq(min, max, by=(max-min)/bins))) %>%
    group_by(bin) %>%
    mutate(total=n()) %>%
    filter(event_type==0) %>%
    summarize(rad=min(r_gen), proportion=n()/unique(total)) %>%
    ggplot(aes(x=rad, y=proportion*100)) +
    geom_step() +
    xlim(min, max) +
    labs(x='Radius', 
         y='% of Photons Accepted') +
    theme_classic(base_size=PLOT_TEXT_SIZE)
}

# All setup plots for a given simulation
generate_all_plots <- function(filename) {
  data <- get_data(filename)
  
  xyz_gen_scatter(data) %>% save_plot('genposition_3d')
  xy_gen_scatter(data) %>% save_plot('genposition_2d')
  costh_gen_hist(data) %>% save_plot('genvelocity_z')
  phi_gen_hist(data) %>% save_plot('genvelocity_phi')
  xyz_velocity_scatter(data) %>% save_plot('genvelocity_xyz')
  event_type_bar(data) %>% save_plot('eventtype')
  xyz_final_scatter(data) %>% save_plot('finalposition_3d')
}
