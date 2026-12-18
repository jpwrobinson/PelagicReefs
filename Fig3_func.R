
# func to recreate Fig 3 for different models
fig3_run<-function(plank_mod, herb_mod, xlab = "Effect on fish-assemblage respiration rate"){
    
  bayes<-data.frame(b = c(bayes_R2(plank_mod, re.form=NA)[1,'Estimate'],
                          bayes_R2(herb_mod, re.form=NA)[1,'Estimate']),
                    x = 0.9, y = 11, fg = c('Planktivore', 'Herbivore'))
  
  direc<-data.frame(b = c('Wetter', 'Deeper'),
                    x = c(0.5, -0.6), 
                    y = c(3.3, 4.3), fg = c('Herbivore', 'Planktivore'))
  
  ## Effect sizes
  effects <- rbind(
    plank_mod %>%
      gather_draws(`b_.*`, regex=TRUE) %>%  
      mutate(fg = 'Planktivore'),
    herb_mod %>%
      gather_draws(`b_.*`, regex=TRUE) %>%  
      mutate(fg = 'Herbivore')) %>% 
    filter(.variable != 'Intercept') %>% 
    mutate(.variable = str_replace_all(.variable, 'b_', ''),
           var_fac = factor(.variable, 
                            levels = rev(c('population_statusU', 'geomorphic_typeIsland','reef_area_km2','island_area_km2','site_bathy_400m', # geomorphic
                                           'ted_mean', 'mld_mean', 'avg_monthly_mm', #oceanographic
                                           'hard_coral', 'depth_m' #habitat
                            )))) %>% 
    filter(!is.na(var_fac)) %>% 
    group_by(var_fac, fg) %>% mutate(medi = abs(median(.value)),
                                     hpdi_lower = HDInterval::hdi(.value, credMass = 0.95)[1],
                                     hpdi_upper = HDInterval::hdi(.value, credMass = 0.95)[2],
                                     median = median(.value),
                                     excludes_zero = !(hpdi_lower < 0 & hpdi_upper > 0)) 
  
  
  # Plot effect sizes
  gA<-ggplot(effects, aes(x = .value, y = var_fac, col = fg)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black") + 
    stat_pointinterval(data = effects, .width = c(0.5, 0.95), pch=19, alpha=0.5,
                       position = position_dodge(width=0.65)) +  
    stat_pointinterval(data = effects %>% filter(excludes_zero == TRUE), 
                       .width = c(0.5, 0.95), pch=19, 
                       position = position_dodge(width=0.65)) +  
    geom_text(data = bayes, aes(x = x, y = y, label = paste0('R² = ', round(b*100,1),'% ')), size=3.5) +
    geom_text(data = direc, aes(x = x, y = y, label = b), size=2.5) +
    facet_grid(~fct_rev(fg)) +
    scale_color_manual(values = fg_cols) +
    labs(x = xlab, y = "") +
    scale_x_continuous(limits=c(-.9, 1.3), expand=c(0,0)) +
    guides(color='none') +
    coord_cartesian(clip='off') +
    scale_y_discrete(labels = c('Depth', 'Hard coral',
                                'Precipitation', 'Mixed layer depth','Tidal energy',
                                'Bathymetric slope','Island area', 'Reef area', 'Island [vs. atoll]', 'Unpopulated'), 
                     sec.axis = dup_axis(labels=NULL)) +
    theme(strip.text = element_text(face=1, hjust=0, vjust=3, size=10),
          strip.background = element_blank(),
          axis.text.y = element_text(size =10),
          axis.text.x = element_text(size =10)) 

  return(gA)
}
