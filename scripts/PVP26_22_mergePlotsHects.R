### This script reads in the plot and hect master files (created by script 20 and 21) and merges them to check for data completeness. These data files are in 'wide' form (one row per stem, with many columns covering all years)

rm(list=ls())

# The following packages need to be inspted for the following functions to work: "RCurl", "data.table","picante"
library("RCurl")
library("data.table")
library("picante")

## LOAD PPW FUNCTIONS
# this code is from some delightful human on the internet who figured out how to source from GitHub; run this function in order to source in the script with all the Pepperwood Functions
source_https <- function(url, ...) { 
  # parse and evaluate each .R script
  sapply(c(url, ...), function(u) {
    eval(parse(text = getURL(u, followlocation = TRUE, cainfo = system.file("CurlSSL", "cacert.pem", package = "RCurl"))), envir = .GlobalEnv)
  })
}

# sources in all functions (described below) that allow access to the PPW Vegetation Plot Data

# once functions are uploaded to github, swap these two lines
source_https('https://raw.githubusercontent.com/dackerly/PepperwoodVegPlots/master/Analyses/PW_functions_GitHub_2026update.R')
########

# Note that merging requires identical variable names for any identical variables, and this much be ensured in scripts 20 and 21

# read in plot data; file prepped by K26_10 and K26_20
pt <- read.csv('bigdata/tmp/plotAll.csv')
dim(pt)
names(pt)

# Read in Hectare data. This data file is cleaned and prepared in KR26_10.5.process.hectare.data.R
ht <- read.csv('bigdata/tmp/hectAll.csv')
names(ht)
dim(ht)

allNames <- union(names(pt),names(ht))
(sharedNames <- intersect(names(pt),names(ht)))

length(allNames)
length(sharedNames)
sharedNames

# check no overlap in numbers
length(intersect(pt$Num,ht$Num))

# >200 duplicates is because the hect file has the large trees from the plots. Remove and check again for dups
ht <- ht[-which(ht$Survey=='Plot'),]
length(intersect(pt$Num,ht$Num))

# merge, using all sharedNames, keeping all variables
pw <- merge(pt,ht,by=sharedNames,all=T)
dim(pt);dim(ht)
dim(pw)

names(pw)
table(pw$Survey)
table(pw$Survey,pw$ExcStem,useNA='a')
table(pw$coordOutlier,pw$ExcStem,pw$Survey)

# A fairly large number of hectare plants are tagged for exclusion, including main stem trees in Hect that were < 20 cm at first survey. But they are not being excluded. One reason is that we want the final data set to include all tags that people might encounter in the field.

# larger stem numbers evident for superplots which include hectare samples (e.g. 1301, 1352)
table(pw$Plot,useNA='always') 
table(pw$Plot.Orig,pw$Survey)

# checking that any plants not Alive in 2017 were in plots (these would be later additions). Hectares only surveyed in 2018 (and 2021 for 2152), so only stems Alive or assumed to be Alive in 2017 are included
table(pw$Live.17,pw$Survey,useNA='always')
table(pw$Dead.17,pw$Live.17,pw$Survey,useNA='always')

# plot large trees
LT <- which(pw$DBH_cm.17>=20)
hp <- which(pw$hectPlot==1)
rsel <- which(pw$DBH_cm.17>=20 & pw$hectPlot==1)
plot(pw$Rel.UTM.E[rsel],pw$Rel.UTM.N[rsel],asp=1)
rsel <- which(pw$DBH_cm.17>=20 & pw$hectPlot==1 & pw$coordOutlier==1)
points(pw$Rel.UTM.E[rsel],pw$Rel.UTM.N[rsel],pch=19)


# reorder
names(pw)
length(names(pw))
y13 <- grep('.13',names(pw))
y15 <- grep('.15',names(pw))
y17 <- grep('.17',names(pw))
y18 <- grep('.18',names(pw))
y19 <- grep('.19',names(pw))
y20 <- grep('.20',names(pw))
allyears <- c(y13,y15,y17,y18,y19,y20)
noy <- which(!c(1:length(names(pw))) %in% allyears)
length(c(noy,allyears))

names(pw)
pw <- pw[,c(noy,allyears)]
names(pw)

## COUNT YES,NO data in each col
names(pw)

pRows <- which(pw$Survey=='Plot')
hRows <- which(pw$Survey=='Hect')

countData <- function(i)
{
  pd <- length(which(!is.na(pw[pRows,i])))
  pn <- length(which(is.na(pw[pRows,i])))
  hd <- length(which(!is.na(pw[hRows,i])))
  hn <- length(which(is.na(pw[hRows,i])))
  return(c(pd,pn,hd,hn))
}

dTab <- data.frame(colN=names(pw),pd=NA,pn=NA,hd=NA,hn=NA)
dim(dTab)
for (i in 1:length(names(pw))) dTab[i,2:5] <- countData(i)
head(dTab)
tail(dTab)
write.csv(dTab,'tmp/pwAllColNames.csv')

## Write final data set
dim(pw)
write.csv(pw,'bigdata/masterdata/pvp26All.csv')

# create master wide file
wd <- read.csv('tmp/wideOrder.csv')
head(wd)
nCol <- length(which(!is.na(wd$WideOrder)))
colNames <- wd$colN[which(!is.na(wd$WideOrder))]
pww <- pw[,colNames]
head(pww)
dim(pww)
write.csv(pww,'bigdata/masterdata/pvp26Wide.csv')

# convert to tall data set
c13 <- grep('13',colNames)
c15 <- grep('15',colNames)
c17 <- grep('17',colNames)
c18 <- grep('18',colNames)
c19 <- grep('19',colNames)
c20 <- grep('20',colNames)
yrNames <- c(c13,c15,c17,c18,c19,c20)
(comNames <- which(!1:length(colNames) %in% yrNames))
pww$NAcol <- NA

nch <- nchar(colNames[yrNames])
colNameShort <- substr(colNames[yrNames],1,nch-3)
cbind(colNames[c13],colNameShort[c13])

yrNfl <- floor(wd$WideOrder[yrNames])
fstyrnm <- match(unique(yrNfl),yrNfl)
yrColShortNames <- substr(colNames[yrNames[fstyrnm]],1,nch[fstyrnm]-3)

year=2015
for (year in c(2013,2015,2017,2018,2019,2020))
{
  print(year)
  pww$Year <- year
  yr=paste('.',substr(year,3,4),sep='')
  i=18
  vecloc <- c()
  i=3
  for (i in 1:length(yrColShortNames))
  {
    vname <- paste(yrColShortNames[i],yr,sep='')
    vloc <- match(vname,names(pww))
    if (is.na(vloc)) vloc <- match('NAcol',names(pww))
    vecloc <- c(vecloc,vloc)
  }
  vecloc
  tmp <- pww[which(!is.na(pww[paste('sYear',yr,sep='')])),c('Year',names(pww)[c(comNames,vecloc)])]
  names(tmp)
  names(tmp) <- c('Year',names(pww)[comNames],yrColShortNames)
  head(tmp)
  if (year==2013) pwt <- tmp else pwt <- rbind(pwt,tmp)
}
pwt$OrigOrder <- 1:nrow(pwt)
pwt$BABH <- pi*((pwt$DBH_cm/2)^2)
pwt <- pwt[order(pwt$Num,pwt$Year),]
dim(pwt)

# check some individuals
head(pwt[which(pwt$Survey=='Hect' & pwt$Dead==1),])
head(pwt[which(pwt$Num==7004),])

write.csv(pwt,'bigdata/masterdata/pw26Tall.csv')


