#V1V2 Metabarcoding - Meiofauna Antarctica 2025 (FKt251011)
#Paper: „Thriving benthic communities beneath an Antarctic ice shelf“ 
#Pedro Martínez Arbizu, Gina Dambrowski 
#Input data:
#ASV_Table_FKt251011.txt #ASV table
#sample.names.FKt251011.csv #Table including sample IDs and sampling areas

#R script used to determine the number of Meiofauna ASVs from George VI Ice Shelf

#gene analyzed                                                             
gene <- 'V1V2'                                                           

#pipeline                                                                   
pip <- 'dada2'                                                                                                                    

#name of projects                                                           
pr <- 'FKt251011'    

#set working directory
#setwd("/Users/ginadambrowski/Dropbox/Antarktis")

#load libraries
library(dada2pp)


#load ASV table 
Antarctica_V1V2 <- read.table("ASV_Table_FKt251011.txt", header = FALSE, sep = " ", dec = ".")

#load table with sample IDs and sampling areas
area <- read.csv("sample.names.FKt251011.csv", header=TRUE, sep=';')


#rename colnames of ASV table (Antarctica_V1V2) 
colnames(Antarctica_V1V2) <- c('ASV','pident','qcovs','eval','length',
                  'accn','Group','Species', area$Sample.ID)

#Check column names
names(Antarctica_V1V2)

#Check row names
nrow(Antarctica_V1V2)

#delete empty colums (positive and negative control)
Antarctica_V1V2 <- Antarctica_V1V2[, 1:(ncol(Antarctica_V1V2) - 3)]



#check for unique groups
unique(Antarctica_V1V2$Group)


#check number of reads per station
apply(Antarctica_V1V2[,9:ncol(Antarctica_V1V2)],FUN=sum,MARGIN=2)


#reduce ASV table to meiofauna only
meio <- Antarctica_V1V2[Antarctica_V1V2$Group %in% c( "crustaceans" , "flatworms",  "nematodes","mud_dragons","mites_&_ticks", 
                                                      "tardigrades","gastrotrichs", "loriciferans"),]

#exclude row with 0 counts
meio <- meio[apply(meio[,9:ncol(meio)],FUN=sum,MARGIN=1)>0,]

#check the number of rows 
nrow(meio)
#5589

#get taxonomy with valid species names from WoRMS 
tax_Antarctica <- taxFromWorrms(meio$Species)

#Combine taxonomy from WoRMS with ASV counts (meio)
Antarctica_meio <-cbind(tax_Antarctica, meio)


#Check ASVs only for George Ice Shelf
#Define colums including sample IDs
george_samples <- c("38", "39", "40", "44","45","46","51","52","53",
                    "56","57","58","62","64","68","69","70","75","76","77")

#Combine with ASV table
george <- rowSums(Antarctica_meio[, george_samples] > 0) > 0

#Check number of ASVs per class for all samples from George Ice Shelf
table(Antarctica_meio$class[george])

#R Output
#Allomalorhagida        Arachnida     Branchiopoda      Chromadorea 
#2                                8                   1                          787 
#Copepoda     Cyclorhagida          Enoplea Heterotardigrada 
#827                7                             352         5 
#Hexanauplia     Malacostraca         no_match        Ostracoda 
#5                       4                              469                154 
#Pilidiophora    Tantulocarida        Trematoda 
#1                     1                             2 

#Check number of ASVs per phylum for all samples from George Ice Shelf
table(Antarctica_meio$phylum[george])

#R Output
#Arthropoda    Gastrotricha     Kinorhyncha  Loriciferans       Nematoda        Nemertea 
#1001              14                      9                     3                       1344                1 
#no_match Platyhelminthes      Tardigrada 
#19             228                          5 






