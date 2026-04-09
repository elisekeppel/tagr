# Oct 1, 2025 

# Diff in tag time on whale between loc and dive datasets
sum(sum.depid$hours_in_depid)
# 678.6
sum(sum.depid$secs_in_depid)
# 2443202
sum(loc.data.sum$hours_on)
# 665.4 hours
sum(loc.data.sum$secs_on)
# 2395841

# Different tag-on time period from start time to end time (min time stamp to max time stamp) for individual tags
loc <- loc.data.sum %>% ungroup() %>% select(depid, hours_on, secs_on)
div <- depid.times %>% ungroup() %>% select(depid, hours_in_depid, secs_in_depid)
full_join(loc, div) %>% mutate(
  diff_hours = hours_on - hours_in_depid, 
  diff_secs = secs_on - secs_in_depid
) %>% print(n = "all")

