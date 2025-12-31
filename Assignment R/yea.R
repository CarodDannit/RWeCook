library(dplyr)


#3 - a - i
malaccaProp <- table |>
  subset(Year >= 1991 & Year <= 2010) |>
  transform(
    Proportion = Malacca / Peninsular.Malaysia
  )
malaccaProp <- malaccaProp[, c("Year", "Malacca", "Peninsular.Malaysia", "Proportion")]
malaccaProp

#3 - b - i
N9Prop <- table |>
  subset(Year >= 1991 & Year <= 2010) |>
  transform(
    Proportion = Negri.Sembilan / Peninsular.Malaysia
  )
N9Prop <- N9Prop[, c("Year", "Negri.Sembilan", "Peninsular.Malaysia", "Proportion")]
N9Prop


#3 - c - i
#get the proportion of malacca in 2000 ================================
ym2000 <- subset(malaccaProp, Year == 2000) 
pm2000 = ym2000$Proportion 
#get the proportion of Negri9 in 2000 ===============================
yn2000 <- subset(N9Prop, Year == 2000) 
pn2000 <- yn2000$Proportion 
#get the Peninsular Malaysia population in 2000
n2000 <- subset(table,Year==2000) 
tn2000<-n2000$Peninsular.Malaysia 

dif2000=pm2000 -pn2000 #xbar1 - xbar2
se2000<- sqrt((( pm2000*(1-pm2000))/tn2000)+(( pn2000*(1-pn2000))/tn2000)) #formula for population standard deviation
ci2000<-dif2000+c(1,-1)*1.96*se2000 #formula for confidence interval 95%
ci2000


#3 - c - ii
ym2010 = subset(malaccaProp, Year == 2010)
pm2010 = ym2010$Proportion

yn2010 = subset(N9Prop, Year == 2010)
pn2010 = yn2010$Proportion

n2010 = subset(table, Year == 2010)
tn2010 = n2010$Peninsular.Malaysia

dif2010 = pm2010 - pn2010
se2010 = sqrt(
  ((pm2010 * (1 - pm2010))/ tn2010) + ((pn2010 * (1 - pn2010))/ tn2010)
)
ci2010 = dif2010 + c(1, -1) * 1.96 * se2010
ci2010


#3 - d - i ---------------------------------------------------------------------------
#h0: pn <= pm
#h1: pn > pm
#right-tail

#significance level, a = 0.05
#critical value
zcv = qnorm(0.05, lower.tail = FALSE) #give the z value from the right tail

#z-test
zt = ((pn2000 - pm2000) - 0)/ (sqrt(((pn2000 * (1 - pn2000))/ tn2000) + ((pm2000 * (1 - pm2000))/ tn2000)))

rejectH0 = (zt > zcv)
zcv
zt
rejectH0


#3 - d - ii --------------------------------------------------------------------------
#h0: pn <= pm
#h1: pn > pm
#right-tail

#significance level, a = 0.05
#critical value
zcv2 = qnorm(0.05, lower.tail = FALSE) #give the z value from the right tail

#z-test
zt2 = ((pn2010 - pm2010) - 0) / (sqrt(((pn2010 * (1 - pn2010))/ tn2010) + ((pm2010 * (1 - pm2010))/ tn2010)))

rejectH02 = (zt2 > zcv2)
zcv2
zt2
rejectH02

 
