cats <- dep.data %>% filter(depid %in% c("mn170910-1",
                                      "mn180924-1 ",
                                      "mn190827-1",
                                      "mn200903-2",
                                      
                                      "mn200905-2",
                                      "mn200907-2",
                                      "Mn220722-CAT70",
                                      "Mn220722-CAT71"))
noncats <- dep.data %>% filter(!depid %in% c("mn170910-1",
                                      "mn180924-1 ",
                                      "mn190827-1",
                                      "mn200903-2",
                                      
                                      "mn200905-2",
                                      "mn200907-2",
                                      "Mn220722-CAT70",
                                      "Mn220722-CAT71"))

unique(cats$depid)
unique(noncats$depid)

mean(cats$speedJJ, na.rm = T)
mean(noncats$speedJJ, na.rm = T)

sd(cats$speedJJ, na.rm = T)
sd(noncats$speedJJ, na.rm = T)
