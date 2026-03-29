require (vegan)
require(readxl)
require(tidyr)
require(ggplot2)
library(MASS)
library(patchwork)
library(vcd)


data <- read_xlsx('contest_data.xlsx', sheet = 'round_1')
master<-read_xlsx('contest_data.xlsx', sheet = 'master')
field<-read_xlsx('AnenomeFieldData.xlsx',sheet='Codedata')
master2 <- master[master$contest_type == "D",]

master$genotypeB<-as.factor(master$genotype)
master$loglength<-log(master$contest_length)
field$shoreheightB<-field$shoreheight[field$shoreheight=='H']

  #inflations based on PDCG 
ggplot(master, aes(pdcg, acrorhagial_peels,fill=opp_pdcg))+
  geom_boxplot()+
  labs(x='Pedal disc colour/genotype', y='Acrorhagial peels inflicted',fill='PDC/genotype')+
  scale_x_discrete(labels=c("R.M"='Red/Medium','G.M'='Green/Medium','R.MS'='Red/Medium/Short','R.S'='Red/Short'))+
  scale_fill_manual(labels=c("R.M"='Red/Medium','G.M'='Green/Medium','R.MS'='Red/Medium/Short','R.S'='Red/Short'),
                      values=c("grey",'pink1','pink3','pink4'),
                    guide='none'
)

#inflations based on contest type
ggplot(master, aes(contest_type,inflated_acrohagi,fill=contest_type))+
  geom_boxplot()+
  labs(y="Inflated acrorhagi",x='Contest Type')+
  scale_x_discrete(labels=c("D"='Different genotype','S'='Same genotype'))+
  scale_fill_manual(name="Same/Different genotypic contest",
                      labels=c("D"='Different','S'='Same'),
                      values=c("#F59A53",'#7CEFD9')
  )
#inflations,contest length and acrorhagial peels based on Genotype
plotCL<-ggplot(master, aes(genotypeB,contest_length,colour=genotypeB))+
  theme_classic()+
  geom_point()+
  geom_jitter(width=0.1,height=0.1)+ 
  scale_x_discrete(name = "Genotype",)+
  scale_colour_manual(name="Genotype",breaks=c(0,0.5,1),labels=c('M','M/S','S'),
                      values=c('lightblue','lightblue4','blue'),guide='none')+
  labs(y='Contest Length (s)',x='Genotype',tag='A',title='')

plotIA<-ggplot(master, aes(genotypeB,inflated_acrohagi,colour=genotypeB))+
  theme_classic()+
  geom_point()+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  geom_jitter(width=0.1,height=0.1)+
  labs(y="Number of acrorhagi inflated",tag='B',
       title = 'Inflated acrorhagi by genotype (per contest)')+
  scale_x_discrete(name = "Genotype",labels=c('M','M/S','S'))+
  scale_colour_manual(name="Genotype",breaks=c(0,0.5,1),labels=c('M','M/S','S'),
                      ,values=c('lightblue','lightblue4','blue'),guide='none')

plotAP<-ggplot(master,aes(genotypeB, acrorhagial_peels,colour=genotypeB))+
  theme_classic()+
  geom_point()+
  geom_jitter(width=0.1,height=0.1)+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  scale_x_discrete(name = "Genotype",labels=c('M','M/S','S'))+
  scale_colour_manual(name="Genotype",breaks=c(0,0.5,1),labels=c('M','M/S','S'),
                      values=c('lightblue','lightblue4','blue'),guide='none')+
  guides(theme(legend.text.position = 'left'))+
  labs(y='Number of acrorhagial peels inflicted',x='Genotype',tag='F',
       title = 'Acrorhagial peels by genotype (per contest)')


plotI<-ggplot(master2,aes(genotypeB, initiation,fill=genotypeB))+
  theme_classic()+
  geom_col()+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  scale_x_discrete(name = "Genotype",labels=c('M','M/S','S'))+
  scale_fill_manual(name="Genotype",breaks=c(0,0.5,1),labels=c('M','M/S','S'),
                      guide='none',values=c('lightblue','lightblue4','blue'))+
  guides(theme(legend.text.position = 'left'))+
  labs(y='Initiation',x='Genotype',tag='C', 
       title = 'Total initiations by each genotype')

plotO<-ggplot(master,aes(genotypeB, overtops,fill=genotypeB))+
  theme_classic()+
  geom_col()+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  scale_x_discrete(name = "Genotype",labels=c('M','M/S','S'))+
  scale_fill_manual(name="Genotype",breaks=c(0,0.5,1),labels=c('M','M/S','S'),guide='none',
                      values=c('lightblue','lightblue4','blue'))+
  guides(theme(legend.text.position = 'left'))+
  labs(y='Overtops',x='Genotype',tag='A',
       title='Total overtops by each genotype')


plotW<-ggplot(master2,aes(genotypeB,won_contest,fill=genotypeB))+
  theme_classic()+
  geom_col()+
  scale_x_discrete(name = "Genotype",labels=c('M','M/S','S'))+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  scale_fill_manual(name="Genotype",breaks=c(0,0.5,1),labels=c('M','M/S','S'),
                    values=c('lightblue','lightblue4','blue'),guide='none')+
  guides(theme(legend.text.position = 'left'))+
  labs(y='Wins',x='Genotype',tag='E', 
       title='Total wins by each genotype')

plotAA<-ggplot(master,aes(genotypeB, acrorhagial_applications,colour=genotypeB))+
  theme_classic()+
  geom_point()+
  geom_jitter(width=0.1,height=0.1)+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  scale_x_discrete(name = "Genotype",labels=c('M','M/S','S'))+
  scale_colour_manual(name="Genotype",breaks=c(0,0.5,1),labels=c('M','M/S','S'),
                      values=c('lightblue','lightblue4','blue'),guide='none')+
  labs(y='Acrorhagial applications',x='Genotype',tag='D',
       title='Acrohagial applications by genotype (per contest)')+
  guides(theme(legend.text.position = 'left'))


plotIA + plotAA + plotAP
(plotO + plotIA) / (plotI + plotAA) / (plotW + plotAP)
plotCL + plot7

plot2 <- ggplot(master, aes(pdc,overtops,fill=pdc))+
  theme_classic()+
  geom_col()+
  labs(x='Pedal disc colour', y='Overtops',title='Total number of overtops performed by each PDC',tag='A')+
  scale_x_discrete(labels = c("G" = "Grey/Green","R" = "Red/Pink"))+
  theme(
    plot.title = element_text(size = 9, face = "bold") 
  )+
  scale_fill_manual(values=c("grey",'pink1'),guide='none')
  

plot3 <- ggplot(master2, aes(pdc,won_contest,fill=pdc))+
  theme_classic()+
  geom_col()+
  labs(x='Pedal disc colour', y='Wins',fill='Opponent PDC/genotype',
       title='Total number of contests won by each PDC',tag='C')+
  scale_x_discrete(labels = c("G" = "Grey/Green","R" = "Red/Pink"))+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  scale_fill_manual(values=c("grey",'pink1'),guide='none')

plot4 <- ggplot(master2, aes(pdc,initiation,fill=pdc))+  theme_classic()+

  geom_col()+
  labs(x='Pedal disc colour', y='Initiations',fill='Opponent PDC/genotype',
       title='Number of contests initiated by PDC',tag='E')+
  scale_x_discrete(labels = c("G" = "Grey/Green","R" = "Red/Pink"))+
  theme(
    plot.title = element_text(size = 9, face = "bold") 
  )+
  scale_fill_manual(values=c("grey",'pink1'),guide='none')

plot5 <- ggplot(master, aes(pdc,acrorhagial_applications,fill=pdc))+  theme_classic()+

  geom_boxplot()+
  labs(x='Pedal disc colour', y='Applications',fill='PDC', 
       title='Acrorhagial application distribution by PDC (per contest)',tag='D')+
  scale_x_discrete(labels = c("G" = "Grey/Green","R" = "Red/Pink"))+
  theme(
    plot.title = element_text(size = 9, face = "bold") 
  )+
  scale_fill_manual(values=c("grey",'pink1'),guide='none')

plot6<-ggplot(master, aes(pdc,acrorhagial_peels,fill=pdc))+    theme_classic()+

  geom_boxplot()+
  labs(x='Pedal disc colour', y='Acrorhagial peels',fill='PDC',
       title='Acrorhagial peelsinflicted distribution by PDC (per contest)',tag='F')+
  scale_fill_manual(values=c("grey",'pink1'),guide='none')+
  theme(
    plot.title = element_text(size = 9, face = "bold") 
  )+
  scale_x_discrete(labels = c("G" = "Grey/Green","R" = "Red/Pink")
)
plot1<-ggplot(master, aes(pdc,inflated_acrohagi,fill=pdc))+  theme_classic()+

  geom_boxplot()+
  labs(x='Pedal disc colour', y='Acrorhagial inflations',fill='PDC',
             title='Inflated acrorhagi distribution by PDC (per contest)',tag='B')+
  scale_fill_manual(values=c("grey",'pink1'),guide='none')+
  theme(
    plot.title = element_text(size = 9, face = "bold")
  )+
  scale_x_discrete(labels = c("G" = "Grey/Green","R" = "Red/Pink"))

plot7<-ggplot(master,aes(pdc,contest_length,fill=pdc))+
  theme_bw()+
  geom_boxplot()+
  labs(x='Pedal disc colour', y='Contest length (s)',fill='PDC',
       title='Contest length distribution by PDC (per contest)',tag='B')+
  scale_fill_manual(values=c("grey",'pink1'),guide='none')+
  theme(
    plot.title = element_text(size = 9, face = "bold") 
  )+
  scale_x_discrete(labels = c("G" = "Grey/Green","R" = "Red/Pink"))

(plot2 + plot1) / (plot3 + plot5) / (plot4+ plot6)

plot1 / plot5 / plot6

#master glm
m0<-glm(inflated_acrohagi~1,data=master)


#inflations x pdc
  #measuring influence of opp_pdc, genotype, contest type
m_pdc<-glm(inflated_acrohagi~pdc,data=master,family=quasipoisson)
m_pdc_genotype2<-glm(inflated_acrohagi~pdc+genotypeB,data=master,family=quasipoisson)
m_pdc_genotype<-glm(inflated_acrohagi~pdc+genotype,data=master,family=quasipoisson)
m_pdc_type<-glm(inflated_acrohagi~pdc+contest_type,data=master,family=quasipoisson)


  #anovas
  anova(m_pdc) #0.0203
  anova(m_pdc_genotype)
  anova(m_pdc,m_pdc_type,test='F')
  anova(m_pdc,m_pdc_genotype,test='F') #0.6735
  anova(m_pdc,m_pdc_genotype2) #0.6735
  
  anova(m_pdc,m_pdc_genotype, m_pdc_type) #0.1829

#apps x pdc
m_pdcapps<-glm(acrorhagial_applications~pdc,data=master,family=quasipoisson)
m_pdcapps_geno<-glm(acrorhagial_applications~pdc+genotype,data=master,family=quasipoisson)


  #anova
  anova(m_pdcapps) #0.2342
  anova(m_pdcapps,m_pdcapps_geno) #0.3507


#overtops x pdc
m_overtopspdc<-glm(overtops~pdc,data=master,family=quasipoisson)
m_overtopspdc_geno<-glm(overtops~pdc+genotype,data=master,family=quasipoisson)


  #anovas 
  anova(m_overtopspdc_geno) #0.03441, #0.44264
  anova(m_overtopspdc,m_overtopspdc_geno)
  anova(mnb_overtopspdc,mnb_overtopspdc_geno)
  
#contest length x pdc
  #influence of genotype
m_timepdc<-glm(log(contest_length)~pdc,data=master)
m_timepdc_vs_geno<-glm(log(contest_length)~pdc+genotype,data=master)
  
  #anovas
  anova(m_timepdc) #0.3142
  anova(m_timepdc_vs_geno)
  anova(m_timepdc,m_timepdc_vs_geno) #0.6316
  


#wins x pdc
  #influence of genotype
m_winspdc<-glm(won_contest~pdc,data=master,family=quasipoisson)
m_winspdc_geno<-glm(won_contest~pdc+genotype,data=master,family=quasipoisson)
master$won_contest<-as.integer(master$won_contest)

  #anova
  anova(m_winspdc) #0.2004
  anova(m_winspdc, m_winspdc_geno) #0.7799

#initiations
m_initiationpdc_geno<-glm(initiation~pdc+genotype,data=master,family=quasipoisson)
m_initiationspdc<-glm(initiation~pdc,data=master,family=quasipoisson)

  
  #anova
  anova(m_initiationpdc_geno) #0.8936
  anova(m_initiationspdc,m_initiationpdc_geno)

#peels x pdc
  #influence of genotype, contest type
m_peelspdc<-glm(acrorhagial_peels~pdc,data=master,family=quasipoisson)
m_peelspdc_geno<-glm(acrorhagial_peels~pdc+genotype,data=master,family=quasipoisson)
m_peelspdc_type<-glm(acrorhagial_peels~pdc+genotype+contest_type,data=master,family=quasipoisson)
m_peelsgeno<-glm(acrorhagial_peels~genotypeB,data=master,family=quasipoisson)

TukeyHSD(aov(m_peelsgeno))

#anova
  anova(m_peelspdc) #0.03561
  anova(m_peelspdc_geno)
  aov(m_peelspdc,m_peelspdc_geno) #0.0437
  anova(m_peelspdc_type) #0.4513
  anova(m_peelspdc,m_peelspdc_geno,m_peelspdc_type)
  aov(m_peelspdc_geno)
  #########


#field data analysis
field<-read_xlsx('AnenomeFieldData.xlsx',sheet='Codedata')

  #Height on shore chi squared
shoretable<- matrix(c(35,24,15,31,14,8),ncol = 3,byrow=TRUE)
chisq.test(shoretable)

  #Rockpool chi-squared
pooltable<-matrix(c(30,44,32,21),ncol=2,byrow=TRUE,
                  dimnames=list(c("Grey/green","Red/pink"), c("Not Submerged", "Submerged")))
chisq.test(pooltable)
std_res <- chisq.test(pooltable)$stdres
print(round(std_res, 2))
mosaic(pooltable, shade = TRUE, legend = TRUE, residuals=std_res,
       main = "Chi-squared Direction Visualization")

  #site preference
sitetable<-matrix(c(1,19,3,22,4,23,2,10,6,6,8,4,10,9),ncol=7,byrow=TRUE,
                  dimnames=list(c('G','R'), c('Bream','Castle','Cows','Flushing','Gylly',
                                  'Maenporth','Swanpool')))
chisq.test(sitetable)
mosaic(sitetable, shade = TRUE, legend = TRUE,
       main = "Chi-squared Direction Visualization")


