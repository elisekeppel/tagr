# scenarios for splitting data:
#   (for comparison)

# 4/3 regions
# crep only
# just month
# night only 

# 2 regions and crep
# 2 regions and night
# day night, pooled months
# crep, pooled months

# mean of means vs. weighted means + plus

ss %>% group_by(split.lon) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# split.lon `length(unique(depid))` `length(unique(hr_bin))`
# <fct>                       <int>                    <int>
# 1 west                            1                       47
# 2 sw                             13                      270
# 3 wc_jdf                         18                      511
# 4 e_jdf                           8                       69
ss %>% group_by(loc.new) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# loc.new `length(unique(depid))` `length(unique(hr_bin))`
# <chr>                     <int>                    <int>
#   1 jdf                          25                      580
# 2 sw                           13                      270
# 3 west                          1                       47

ss %>% group_by(crep30) %>% summarise(length(unique(depid)), length(unique(hr_bin)))

# split.lon night `length(unique(depid))` `length(unique(hr_bin))`
# <fct>     <chr>                   <int>                    <int>
# 1 west      day                         1                       33
# 2 west      night                       1                       14
# 3 sw        day                        13                      213
# 4 sw        night                       6                       57
# 5 wjdf      day                        18                      350
# 6 wjdf      night                      10                      161
# 7 ejdf      day                         8                       65
# 8 ejdf      night                       1                        4
ss %>% group_by(split.lon, month_abb) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# split.lon month_abb `length(unique(depid))` `length(unique(hr_bin))`
# <fct>     <fct>                       <int>                    <int>
# 1 west      Aug                             1                       47
# 2 sw        Jun                             5                      201
# 3 sw        Aug                             4                       40
# 4 sw        Sep                             4                       30
# 5 wc_jdf    Aug                             6                      178
# 6 wc_jdf    Sep                             9                      316
# 7 wc_jdf    Oct                             3                       20
# 8 e_jdf     Jul                             5                       40
# 9 e_jdf     Aug                             1                        6
# 10 e_jdf     Sep                            1                       14
ss %>% group_by(month_abb, loc.split) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# month_abb loc.split     `length(unique(depid))` `length(unique(hr_bin))`
# <fct>     <fct>                           <int>                    <int>
#   1 Jun       sw sw                               5                      201
# 2 Jul       e_jdf e_jdf                         5                       40
# 3 Aug       sww west                            1                       47
# 4 Aug       sww sw                              1                        6
# 5 Aug       sw sw                               3                       34
# 6 Aug       wc_jdf wc_jdf                       6                      178
# 7 Aug       e_jdf e_jdf                         1                        6
# 8 Sep       sw sw                               3                       18
# 9 Sep       sw_jdf sw                           1                       12
# 10 Sep       sw_jdf wc_jdf                       1                       66
# 11 Sep       sw_jdf e_jdf                        1                       14
# 12 Sep       wc_jdf wc_jdf                       8                      250
# 13 Oct       wc_jdf wc_jdf                       3                       20
ss %>% group_by(months.grp, split.lon) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# months.grp split.lon `length(unique(depid))` `length(unique(hr_bin))`
# <fct>      <fct>                       <int>                    <int>
# 1 JunJul     sw                              5                      201
# 2 JunJul     e_jdf                           5                       40
# 3 Aug        west                            1                       47
# 4 Aug        sw                              4                       40
# 5 Aug        wc_jdf                          6                      178
# 6 Aug        e_jdf                           1                        6
# 7 SepOct     sw                              4                       30
# 8 SepOct     wc_jdf                         12                      336
# 9 SepOct     e_jdf                           1                       14

ss %>% group_by(months.grp, loc.split) %>% summarise(length(unique(depid)), length(unique(hr_bin)))
# months.grp loc.split     `length(unique(depid))` `length(unique(hr_bin))`
# <fct>      <fct>                           <int>                    <int>
# 1 JunJul     sw sw                               5                      201
# 2 JunJul     e_jdf e_jdf                         5                       40
# 3 Aug        sww west                            1                       47
# 4 Aug        sww sw                              1                        6
# 5 Aug        sw sw                               3                       34
# 6 Aug        wc_jdf wc_jdf                       6                      178
# 7 Aug        e_jdf e_jdf                         1                        6
# 8 SepOct     sw sw                               3                       18
# 9 SepOct     sw_jdf sw                           1                       12
# 10 SepOct     sw_jdf wc_jdf                       1                       66
# 11 SepOct     sw_jdf e_jdf                        1                       14
# 12 SepOct     wc_jdf wc_jdf                      11                      270

# Summ:
# june sw most tags a bit more time in shallow at night than in day
# july jdf, no nights
# aug jdf night a bit less time in shallow
# aug sw same ?
# aug west of swiftsure - much more time in shallow at night
# sep/oct jdf more time in shallow at night than day
# sep/oct sw reverse - more time in shallow during day
# overall monthly trend of june more time at night in shallow, july? aug less time in shallow at night, sep/oct back to more except swiftsure


