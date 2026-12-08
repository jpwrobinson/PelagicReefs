

mld<-rbind(
    read.csv(file = 'data/GLOBAL_MULTIYEAR_PHY_ENS_001_031/mld_1993-2026_ensemble_island.csv') %>% mutate(dataset = 'ENSEMBLE'),
    read.csv(file = 'data/glorys/mld_1993-2026_glory_island.csv') %>% mutate(dataset = 'GLORYS')) %>% 
    filter(island != 'Maro Reef') %>% 
    mutate(Date = as.Date(time), year = year(Date), month = month(Date), 
           MLD = mean, mean = NULL, time = as.numeric(Date), .before=island)

mld_m<-mld %>% group_by(month, island, dataset) %>% summarise(MLD = mean(MLD))

pdf(file = 'fig/MLD_product_seasonal.pdf', height=7, width=12)
ggplot(mld_m, aes(month, MLD, col=dataset, group=dataset)) + geom_line() +
    facet_wrap(~island, scales='free')
dev.off()

mld_m %>% pivot_wider(names_from = dataset, values_from = MLD) %>% 
    group_by(island) %>% 
    summarise(r = cor(GLORYS, ENSEMBLE)) %>% 
    reframe(range(r))

# MLD datasets correlated between 0.912 and 0.998