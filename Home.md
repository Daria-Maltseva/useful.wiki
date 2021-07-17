Welcome to the useful wiki!

### Counting characters

https://app.uio.no/ifi/texcount/howto.html

### Macros in Pajek 

Link to [macros](https://github.com/bavla/biblio/tree/master/Pajek/macro)

### Complete text file out of several
```
getwd()
files <- dir()
files
if (is.element(el = "CompleteWoSDataBase.txt", set = files) == TRUE) file.remove("CompleteWoSDataBase.txt")
for (i in 1:length(files)){
  tmp <- readLines(files[i])
  cat(tmp, file = "CompleteRISDataBase.txt", sep = "\n", append = TRUE)
}
```
### Full iMacros out of test file
```
macro <- readLines ("iMacro_mass.txt")
files <- dir()
if (is.element(el = "CompleteiMacroCode.txt", set = files)==TRUE) file.remove("CompleteiMacroCode.txt")
n.results <- 3556
a <- seq(from = 1, to = n.results, by = 500)
b <- c(seq(from = 1, to = n.results, by = 500) - 1, n.results)
for (i in 1:length(a)){
macro[6] <- paste("TAG POS=1 TYPE=INPUT:TEXT FORM=ACTION:# ATTR=ID:markFrom CONTENT=", a[i], sep = "")
macro[7] <- paste("TAG POS=1 TYPE=INPUT:TEXT FORM=ACTION:# ATTR=ID:markTo CONTENT=", b[i+1], sep = "")
cat(macro, file = "CompleteiMacroCode.txt", sep = "\n", append = TRUE)
}
```
### Get data out of Titles file
```
description <- function(netFile,csvFile,T){
  f <- function(L){
    s <- unlist(strsplit(L,"[[:space:]]+"))
    if(s[1]=="") t <- s[3] else t <- s[2]
    t <- substr(t,2,nchar(t)-1)
    if(substr(t,1,1)=="=") t <- substr(t,2,nchar(t))
    return(t)
  }
  net <- file(netFile,"r")
  L <- readLines(net,n=1)       
  n <- as.integer(unlist(strsplit(L,"[[:space:]]+"))[2])
  S <- readLines(net,n=n);  close(net)
  N <- gsub("&#39;","'",unlist(lapply(S,f)))
  nn <- length(N); tit <- character(nn); aut <- character(nn); jrn <- character(nn);
  cod <- character(nn); wos <- integer(nn); yer <- integer(nn)
  for(k in 1:nn){j <- which(T$name==N[k]); 
  tit[k] <- ifelse(length(j)==0,NA,T$title[j])
  aut[k] <- ifelse(length(j)==0,NA,T$author[j])
  wos[k] <- ifelse(length(j)==0,NA,T$WoSline[j])
  jrn[k] <- ifelse(length(j)==0,NA,T$journal[j])
  cod[k] <- ifelse(length(j)==0,NA,T$code[j])
  yer[k] <- ifelse(length(j)==0,NA,T$year[j])
  #    cat(k,yer[k],tit[k],'\n'); flush.console()
  if(is.na(yer[k])){
    l <- regexpr("(",N[k],fixed=TRUE)[1]+1
    r <- regexpr(")",N[k],fixed=TRUE)[1]-1
    yer[k] <- as.integer(substr(N[k],l,r))
  }
  }
  D <- data.frame(name=as.character(N),WoSline=wos,author=as.character(aut),
                  title=as.character(tit),journal=as.character(jrn),year=yer,code=as.character(cod))
  write.csv2(D,file=csvFile,fileEncoding="UTF-8",row.names=FALSE,quote=FALSE)
  return(D)
}
T <- read.csv('titles.csv',sep=";",colClasses="character")
T$code <- 1
d <- description(netFile = 'SPC_MGP(18).net', csvFile = 'titles.csv', T = T)
```
### RIS to WoS format 
```
ris <- readLines("Additional_RIS_DataBase.txt")
T <- ris[nchar(ris)>0]
writeLines(T,"RISC.txt")

  T <- gsub("^JO","SO",
       gsub("^AD","PI",
       gsub("^SP","BP",
       gsub("^A1","AU",
       gsub("^T1","TI",
       gsub("^Y1","PY",
       gsub("^PB","PU",
       gsub("^KW","DE",
       gsub("^TY (\\S)(\\S*)","PT \\1",
       gsub("  -","",ris[nchar(ris)>0]))))))))))

Encoding(T) <- "UTF-8"
writeLines(T,"AdditionalRIS.WoS")
```

[WoS data fields description](https://images.webofknowledge.com/images/help/WOS/hs_wos_fieldtags.html)

## Counting percentages in R (used for clustering)
```
library(data.table)

options(scipen=999)
number<-read.table(file="Ct'islands.clu", sep=",", header=FALSE, skip=1)
t<-table(number)
head(t)

DT1 <- data.table(t)
head(DT1)

DT1_ord <- DT1[, .(N1 = length(unique(number))), by = N]
DT1_ord
DT1_ord$total <- DT1_ord$N * DT1_ord$N1

DT1_ord[, total2 := sum(total)]
DT1_ord[, percen := total/total2]
DT1_ord
```

## To limit the axe in R plot
```
d <- read.csv("./Cite_outdegree.vec",header=FALSE,skip=1)$V1
t <- table(d)
head(t)
x <- as.numeric(names(t))
head(x)
head(t)
plot(x,t,log="xy",pch=16,cex=1,cex.lab = 1.5, cex.axis = 1.5, xlab='outdegree',ylab='freq', ylim = c(1,610))
help(plot)
```

## WoS2Pajek
Link to [WoS2Pajek](https://docs.google.com/document/d/1ELk9X03MGDjoqClULSO2FyCwxhY8guE7rF4zHWskE0Y/edit?usp=sharing)