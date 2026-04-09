library(rstudioapi)
library(devtools)
library(dplyr)
library(lubridate)
library(graphics)
library(truncnorm)
# library(solartime)
library(boot)
# library(DescTools)
library(sf)
library(leaflet)
# library(bangarang)
library(knitr)
library(ggplot2)
library(ggpubr)

install.packages("shipstrike")
# not on cran

################################################################################
# TRYING TO INSTALL SHIPSTRIKE PACKAGE
################################################################################
devtools::install_github('ericmkeen/shipstrike')
# Error in utils::download.file(url, path, method = method, quiet = quiet,  : 
#   download from 'https://api.github.com/repos/ericmkeen/shipstrike/tarball/HEAD' failed

devtools::install_github('ericmkeen/shipstrike', dependencies = T)
# Error in utils::download.file(url, path, method = method, quiet = quiet,  : 
#   download from 'https://api.github.com/repos/ericmkeen/shipstrike/tarball/HEAD' failed

devtools::install_github("https://github.com/ericmkeen/shipstrike.git")
# Error in utils::download.file(url, path, method = method, quiet = quiet,  : 
#   download from 'https://api.github.com/repos/ericmkeen/shipstrike/tarball/HEAD' failed

remotes::install_github("https://github.com/ericmkeen/shipstrike.git")
# Error in utils::download.file(url, path, method = method, quiet = quiet,  : 
#   download from 'https://api.github.com/repos/ericmkeen/shipstrike/tarball/HEAD' failed

################################################################################

# git clone https://github.com/ericmkeen/shipstrike.git # in windows shell to folder documents/github
# error: invalid path 'tests/hw/uas/LIDAR/Icon?'
# fatal: unable to checkout working tree
# warning: Clone succeeded, but checkout failed.
# You can inspect what was checked out with 'git status'
# and retry with 'git restore --source=HEAD :/'
# 
################################################################################

# downloaded pkg zip file from https://api.github.com/repos/ericmkeen/shipstrike into github folder
install.packages("C:/users/keppele/documents/github/shipstrike.zip", repos = NULL, type = "source")
# Error in unzip(zipname, exdir = dest) : 
#   ': Invalid argument'C:/Users/keppele/AppData/Local/R/win-library/4.4/file7250ec46e38/shipstrike-main/tests/hw/uas/LIDAR/Icon
# Warning in install.packages :
#   installation of package ‘C:/users/keppele/documents/github/shipstrike.zip’ had non-zero exit status

install.packages("C:/users/keppele/documents/github/shipstrike.zip", repos = NULL, type = "source",
                 lib = "C:/users/keppele/documents/R/win-library/4.4")
# Error in unzip(zipname, exdir = dest) : 
#   ': Invalid argument'C:/Users/keppele/Documents/R/win-library/4.4/file692c1b064a31/shipstrike-main/tests/hw/uas/LIDAR/Icon
# Warning in install.packages :
#   installation of package ‘C:/users/keppele/documents/github/shipstrike.zip’ had non-zero exit status

install.packages("C:/users/keppele/documents/github/shipstrike.zip", repos = NULL, type = "win.binary")
# ': Invalid argumentckages : cannot open file 'C:/Users/keppele/Documents/R/win-library/4.4/file157c52241e43/shipstrike-main/tests/hw/uas/LIDAR/Icon

install.packages("C:/users/keppele/documents/github/shipstrike.zip", repos = NULL, type = "win.binary", dependencies = T, 
                 lib = "C:/users/keppele/documents/R/win-library/4.4")
# ': Invalid argumentckages : cannot open file 'C:/Users/keppele/AppData/Local/R/win-library/4.4/file157c33b1c1/shipstrike-main/tests/hw/uas/LIDAR/Icon

install.packages("C:/users/keppele/documents/github/shipstrike.zip", repos = NULL, type = "source", INSTALL_opts = "--merge-multiarch")

# downloaded pkg zip file from https://api.github.com/repos/ericmkeen/shipstrike into github folder and extracted
devtools::install_local("C:/users/keppele/documents/github/shipstrike-main", repos = NULL, dependencies = T,
                        lib = "C:/users/keppele/documents/R/win-library/4.4")

document('C:/users/keppele/documents/github/shipstrike/')
devtools::load_all('C:/users/keppele/documents/github/shipstrike/')
# keen package bangarang req'd
# r pkg rgeos req'd

################################################################################
devtools::install_github('ericmkeen/bangarang')
library(bangarang)
# ok
################################################################################

install.packages("rgeos")
# rgeos required - but no longer on cran

devtools::install_github("https://github.com/cran/rgeos")
# fatal error: sp.h: No such file or directory

# downloaded 0.6_4 from https://cran.r-project.org/src/contrib/Archive/rgeos/
install.packages("C:/Users/keppele/Documents/R/win-library/rgeos", repos = NULL, type = 'source')
# fatal error: sp.h: No such file or directory

# used git clone in windows powershell to get rgeos
devtools::load_all('C:/users/keppele/documents/github/rgeos')
# fatal error: sp.h: No such file or directory

# downloaded 0.6_3 from https://cran.r-project.org/src/contrib/Archive/rgeos/
devtools::load_all('C:/users/keppele/documents/github/rgeos')
# fatal error: sp.h: No such file or directory

# loaded old version of rgeos still in my library
devtools::load_all("C:/Users/keppele/Documents/R/win-library/4.4/rgeos")

library(rgeos)
# ok
####################################################################################
devtools::load_all('C:/users/keppele/documents/github/shipstrike/')
# ok

################################################################################
################################################################################
# shipstrike installed
################################################################################
################################################################################

# installed bangarang from github
devtools::install_github('ericmkeen/bangarang')
library(bangarang)

# loaded old version of rgeos still in my library
devtools::load_all("C:/Users/keppele/Documents/R/win-library/4.4/rgeos")

# downloaded shipstrike pkg zip file from https://api.github.com/repos/ericmkeen/shipstrike
devtools::load_all('C:/users/keppele/documents/github/shipstrike/')
