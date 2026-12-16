# LOAD 
source('0_loads/00_oceanographic_load.R')

# What is change in MLD over time? seasonality and long-term trend

# pdf(file = 'fig/mld_obs_trend.pdf', height=9, width=20)
# ggplot(mld, aes(Date, MLD, col=REGION)) + geom_line() +
#   facet_wrap(~ island, scales='fixed') +
#   labs(x = '', y = 'Mixed layer depth, m') +
#   guides(colour='none')
# dev.off()

# convert to factor so smoother by term works
mld<-mld %>% filter(dataset=='GLORYS') %>% 
  mutate(island = factor(island), region = factor(region)) %>% 
  arrange(island, time_num) %>%
  mutate(new_series = c(TRUE, diff(as.numeric(island)) != 0))
                    

m1<-bam(log(MLD) ~ 
          island + 
          s(time_num, k=12) +
          s(time_num, by = island, k=12, m=1) +
          s(month, bs = 'cc', k = 12, by = island),
          rho = 0.35,
          AR.start = mld$new_series,
          data=mld)

save(m1, file = 'results/mld_time_mod.rds')


# 1. Explore MLD with season model (m1)
load(file = 'results/mld_time_mod.rds')
hist(resid(m1))
draw(m1)
# plot(m1)
acf(resid(m1))
summary(m1) # 77.1% dev. explained. much of this is month. (how much?)

# 2. get predicted monthly MLD holding time constant
ex_smooths <- grep("month", smooths(m1), value = TRUE)

mld_amp<-expand.grid(month = c(1:12), island = levels(mld$island), time_num = 0)
mld_amp$MLD_pred<-exp(predict(m1, newdata = mld_amp, type='response'))

# 3. get predicted temporal MLD holding month constant
mld_time<-data.frame(mld = exp(predict(m1, newdata = mld, type='response',exclude=ex_smooths)),
                      time = mld$Date,island = mld$island, region = mld$region)

# ggplot(mld_time, aes(time, mld, col=island)) + geom_line() + facet_wrap(~region)

# add categorical vars and survey dates, save to csv
mld_amp<-mld_amp %>% 
  left_join(island %>% rename(island = island) %>% select(island, region)) %>% 
  left_join(region_df %>% select(island, region2)) %>% 
  left_join(island_cols) %>% 
  mutate(month_name = month.abb[month])

write.csv(mld_amp, file = 'results/mld_seasonal_pred.csv', row.names=FALSE) # this is mld amplitude
write.csv(mld_time, file = 'results/mld_time_pred.csv', row.names=FALSE) # this is mld predicted over time


## 4. Derive MLD slopes for islands with SE to use as IME covariate

# 1. Prediction grid: every island x month in the data, month fixed so seasonality drops out
nd <- mld %>%
    distinct(island, time_num, Date) %>%
    mutate(island = factor(island, levels = levels(mld$island)),
           month  = 1) %>%
    arrange(island, time_num)

# 2. Prediction matrix, keeping only the time-trend columns
#    (matches both s(time_num) and s(time_num):island*, drops intercept, island and s(month) terms)
Xp   <- predict(m1, newdata = nd, type = "lpmatrix")
keep <- grepl("^s\\(time_num\\)", colnames(Xp))
Xp[, !keep] <- 0

# 3. Posterior draws of coefficients -> draws of each island's trend curve
n_draws <- 500
B  <- rmvn(n_draws, coef(m1), vcov(m1, unconditional = TRUE))        # vcov from bam already includes the AR(1) correction
Fd <- Xp %*% t(B)                              # rows of nd x n_draws, in log-MLD

# 4. Real time in decades since the start of the record
t_dec <- as.numeric(nd$Date - min(nd$Date)) / 3652.5

# 5. Least-squares slope of each island's curve, for every draw
slope_draws <- split(seq_len(nrow(nd)), nd$island) |>
    imap_dfr(\(i, isl) {
        tc <- t_dec[i] - mean(t_dec[i])
        tibble(island = isl,
               .draw  = seq_len(n_draws),
               b      = colSums(tc * Fd[i, , drop = FALSE]) / sum(tc^2))   # log-MLD per decade
    })

# 6. Summarise per island
mld_trend_tab <- slope_draws %>%
    group_by(island) %>%
    summarise(mld_slope    = mean(b),                         # log-MLD per decade
              mld_slope_se = sd(b),
              lo95         = quantile(b, 0.025),
              hi95         = quantile(b, 0.975),
              p_deepen     = mean(b > 0),                     # posterior prob. MLD deepening
              .groups = "drop") %>%
    mutate(pct_dec    = 100 * (exp(mld_slope) - 1),           # % change in MLD per decade
           pct_dec_lo = 100 * (exp(lo95) - 1),
           pct_dec_hi = 100 * (exp(hi95) - 1),
           # standardised versions for the IME model
           mld_slope_s    = (mld_slope - mean(mld_slope)) / sd(mld_slope),
           mld_slope_se_s = mld_slope_se / sd(mld_slope))

mld_trend_tab %>% arrange(mld_slope) %>% print(n = Inf)
mld_trend_tab %>% summarise(length(island[p_deepen>0.95])) # 31 islands have deepening MLD (out of 39)


write.csv(mld_trend_tab, file = 'results/MLD_island_slopes.csv', row.names=FALSE)


ggplot(mld_trend_tab, aes(fct_reorder(island, mld_slope), mld_slope, ymin = lo95, ymax = hi95)) +
  geom_pointrange() +
  geom_point() +
  coord_flip() 

ggplot(delta_anom, aes(fct_reorder(island, change), change, ymin = change_lower, ymax = change_upper)) +
  geom_pointrange() +
  geom_point() +
  coord_flip()


