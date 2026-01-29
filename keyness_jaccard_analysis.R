############################################################
### Keyword and Jaccard-similarity analysis
############################################################

# Loading libraries
library(readxl)
library("rJava")
library("xlsx")
library(text2vec)
library(rsparse)
library(quanteda)
library(quanteda.textstats)
library(Matrix)
library(viridis)

# Helper functions

term_coder <- function(x){
  if(x < "2002.04.21."){
    return(1)
  }
  if(x >= "2002.04.21." & x < "2006.04.23."){
    return(2)
  }
  if(x >= "2006.04.23." & x < "2010.04.25."){
    return(3)
  }
  if(x >= "2010.04.25." & x < "2014.04.06."){
    return(4)
  }
  if(x >= "2014.04.06." & x < "2018.04.08."){
    return(5)
  }
  if(x >= "2018.04.08."){
    return(6)
  }
}

cos_sim <- function(x,y){
  x = as.numeric(x)
  y = as.numeric(y)
  return(x%*%y / (sqrt(sum(x^2)) * sqrt(sum(y^2))))
}

eucl_sim <- function(x,y){
  x = as.numeric(x)
  y = as.numeric(y)
  return(1/(1 + sqrt(sum((x-y)^2))))
}

jaccard_sim <- function(x, y){
  return(length(intersect(x, y)) / length(union(x, y)))
}

# Loading data

data <- as.data.frame(read_xlsx(DATAFILE_NAME_AND_PATH))
data <- data[order(data$date), ]

texts <- data[, colnames(data) %in% c("doc_id", "ner_stopw_ngram")]
colnames(texts)[2] <- "speech_text"
meta <- data[, -which(colnames(data) == "ner_stopw_ngram")]

sw_kj = read.table(STOPWORDS_NAME_AND_PATH, encoding = "UTF-8")
sw = unique(c(sw_kj$V1, "dr."))

## Adding metadata

year <- sapply(meta$date, function(x){as.numeric(substr(x, 1, 4))})
meta$year <- year
term <- unlist(sapply(meta$date, term_coder))
meta$term <- term

tl <- as.vector(sapply(texts$ner_stopw_ngram, function(x){length(unlist(strsplit(x," ")))}))
meta <- meta[tl > 4,]
texts <- texts[tl > 4,]

## Correcting speaker party

nemzetisegi <- c("szlovák nemzetiségi szószóló", "német nemzetiségi szószóló",
                 "szerb nemzetiségi szószóló", "szlovén nemzetiségi szószóló",
                 "roma nemzetiségi szószóló", "bolgár nemzetiségi szószóló" ,
                 "örmény nemzetiségi szószóló", "horvát nemzetiségi szószóló",
                 "ruszin nemzetiségi szószóló", "görög nemzetiségi szószóló",
                 "ukrán nemzetiségi szószóló", "román nemzetiségi szószóló",
                 "lengyel nemzetiségi szószóló", "nemzetiségi képviselő")

meta$speaker_party[meta$speaker_party %in% nemzetisegi] <- "Fidesz"


# Creating tokens and dfm objects

token_generator <- function(texts, meta, stopw = NA){
  df <- meta
  df$text <- texts
  corp <- corpus(df, docid_field = "doc_id", text_field = "text")
  toks_all <- tokens(corp,
                     remove_numbers = TRUE, remove_punct = TRUE,
                     remove_symbols = TRUE, remove_separators = TRUE,
                     split_hyphens = TRUE)
  toks <- tokens_tolower(toks_all)
  if(!is.na(stopw[1])){
    toks <- tokens_remove(toks, stopw)
  }
  return(toks)
}

toks <- token_generator(texts$speech_text, meta, stopw = sw)
parl_dfm <- dfm(toks)


# Jaccard indices

keyness_party <- as.data.frame(matrix(NA, length(unique(meta$speaker_party)), length(unique(meta$year))-1))
colnames(keyness_party) <- unique(meta$year)[-1]
row.names(keyness_party) <- unique(meta$speaker_party)

M <- 200

for(j in 2:length(unique(meta$year))){
  
  meta_sub_ref <- meta[meta$year == unique(meta$year)[j-1],]
  meta_sub_target <- meta[meta$year == unique(meta$year)[j],]
  
  parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[j-1],]
  parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j],]
  
  for(i in 1:length(unique(meta$speaker_party))){
    
    target_party <- unique(meta$speaker_party)[i]
    
    if(target_party %in% unique(meta_sub_ref$speaker_party) &
       target_party %in% unique(meta_sub_target$speaker_party)){
      keywords_ref <- textstat_keyness(parl_dfm_ref,
                                       target = c(meta_sub_ref$speaker_party == target_party))[1:M,]
      keywords_target <- textstat_keyness(parl_dfm_target,
                                          target = c(meta_sub_target$speaker_party == target_party))[1:M,]
      keyness_party[i,(j-1)] <- jaccard_sim(keywords_ref$feature, keywords_target$feature)
    }
    
  }
  cat("Year",unique(meta$year)[j],"done.\n")
}

keyness_party <- as.data.frame(t(keyness_party))

# Jaccard indices IF only target party changed

keyness_party_onlyparty <- as.data.frame(matrix(NA, length(unique(meta$speaker_party)), length(unique(meta$year))-1))
colnames(keyness_party_onlyparty) <- unique(meta$year)[-1]
row.names(keyness_party_onlyparty) <- unique(meta$speaker_party)

M <- 200

for(j in 2:length(unique(meta$year))){
  
  for(i in 1:length(unique(meta$speaker_party))){
    
    target_party <- unique(meta$speaker_party)[i]
    
    meta_sub_ref <- meta[meta$year == unique(meta$year)[j-1],]
    parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[j-1],]
    
    meta_sub_target_notparty <- meta[meta$year == unique(meta$year)[j-1] & meta$speaker_party != target_party,]
    parl_dfm_target_notparty <- parl_dfm[meta$year == unique(meta$year)[j-1] & meta$speaker_party != target_party,]
    
    meta_sub_target_party <- meta[meta$year == unique(meta$year)[j] & meta$speaker_party == target_party,]
    parl_dfm_target_party <- parl_dfm[meta$year == unique(meta$year)[j] & meta$speaker_party == target_party,]
    
    meta_sub_target <- rbind(meta_sub_target_notparty, meta_sub_target_party)
    parl_dfm_target <- rbind(parl_dfm_target_notparty, parl_dfm_target_party)
    
    if(target_party %in% unique(meta_sub_ref$speaker_party) &
       target_party %in% unique(meta_sub_target$speaker_party)){
      
      keywords_ref <- textstat_keyness(parl_dfm_ref,
                                       target = c(meta_sub_ref$speaker_party == target_party))[1:M,]
      keywords_target <- textstat_keyness(parl_dfm_target,
                                          target = c(meta_sub_target$speaker_party == target_party))[1:M,]
      keyness_party_onlyparty[i,(j-1)] <- jaccard_sim(keywords_ref$feature, keywords_target$feature)
    }
    
  }
  cat("Year",unique(meta$year)[j],"done.\n")
}

keyness_party_onlyparty <- as.data.frame(t(keyness_party_onlyparty))

# Jaccard indices IF target party DID NOT change

keyness_party_notparty <- as.data.frame(matrix(NA, length(unique(meta$speaker_party)), length(unique(meta$year))-1))
colnames(keyness_party_notparty) <- unique(meta$year)[-1]
row.names(keyness_party_notparty) <- unique(meta$speaker_party)

M <- 200

for(j in 2:length(unique(meta$year))){
  
  for(i in 1:length(unique(meta$speaker_party))){
    
    target_party <- unique(meta$speaker_party)[i]
    
    meta_sub_ref <- meta[meta$year == unique(meta$year)[j-1],]
    parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[j-1],]
    
    meta_sub_target_notparty <- meta[meta$year == unique(meta$year)[j] & meta$speaker_party != target_party,]
    parl_dfm_target_notparty <- parl_dfm[meta$year == unique(meta$year)[j] & meta$speaker_party != target_party,]
    
    meta_sub_target_party <- meta[meta$year == unique(meta$year)[j-1] & meta$speaker_party == target_party,]
    parl_dfm_target_party <- parl_dfm[meta$year == unique(meta$year)[j-1] & meta$speaker_party == target_party,]
    
    meta_sub_target <- rbind(meta_sub_target_notparty, meta_sub_target_party)
    parl_dfm_target <- rbind(parl_dfm_target_notparty, parl_dfm_target_party)
    
    
    if(target_party %in% unique(meta_sub_ref$speaker_party) &
       target_party %in% unique(meta_sub_target$speaker_party)){
      
      keywords_ref <- textstat_keyness(parl_dfm_ref,
                                       target = c(meta_sub_ref$speaker_party == target_party))[1:M,]
      keywords_target <- textstat_keyness(parl_dfm_target,
                                          target = c(meta_sub_target$speaker_party == target_party))[1:M,]
      keyness_party_notparty[i,(j-1)] <- jaccard_sim(keywords_ref$feature, keywords_target$feature)
    }
    
  }
  cat("Year",unique(meta$year)[j],"done.\n")
}

keyness_party_notparty <- as.data.frame(t(keyness_party_notparty))

keyness_party$year <- 1999:2020


# Jaccard indices - SENSITIVITY ANALYSIS

sens_party <- c("Fidesz","MSZP","Jobbik","LMP","DK")

p = 1
seq_M <- c(50,100,150,200,250,300,350)

keyness_party_sens <- as.data.frame(matrix(NA, length(seq_M), length(unique(meta$year))-1))
colnames(keyness_party_sens) <- unique(meta$year)[-1]
row.names(keyness_party_sens) <- seq_M

for(j in 2:length(unique(meta$year))){
  
  meta_sub_ref <- meta[meta$year == unique(meta$year)[j-1],]
  meta_sub_target <- meta[meta$year == unique(meta$year)[j],]
  
  parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[j-1],]
  parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j],]
  
  for(i in 1:length(seq_M)){
    
    target_party <- sens_party[p]
    
    if(target_party %in% unique(meta_sub_ref$speaker_party) &
       target_party %in% unique(meta_sub_target$speaker_party)){
      keywords_ref <- textstat_keyness(parl_dfm_ref,
                                       target = c(meta_sub_ref$speaker_party == target_party))[1:seq_M[i],]
      keywords_target <- textstat_keyness(parl_dfm_target,
                                          target = c(meta_sub_target$speaker_party == target_party))[1:seq_M[i],]
      keyness_party_sens[i,(j-1)] <- jaccard_sim(keywords_ref$feature, keywords_target$feature)
    }
    
  }
  cat("Year",unique(meta$year)[j],"done.\n")
}

keyness_party_sens <- as.data.frame(t(keyness_party_sens))

## Plots for sensitivity analysis

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 6.1))
plot(1999:2020, keyness_party_sens_Fidesz[,2], type = "o", ylim = c(0,0.5), col = rev(plasma(length(seq_M)))[2],
     xlab="Year", ylab="Jaccard similarity")
for(i in 3:length(seq_M)){
  lines(1999:2020, keyness_party_sens_Fidesz[,i], type = "o", col = rev(plasma(length(seq_M)))[i])
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
image.plot(as.matrix(seq_M[-1]), legend.only = TRUE, legend.line = -2.2,
           col = rev(plasma(length(seq_M)))[-1], legend.lab = "Number of keywords")


par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 6.1))
plot(1999:2020, keyness_party_sens_MSZP[,2], type = "o", ylim = c(0,0.5), col = rev(plasma(length(seq_M)))[2],
     xlab="Year", ylab="Jaccard similarity")
for(i in 3:length(seq_M)){
  lines(1999:2020, keyness_party_sens_MSZP[,i], type = "o", col = rev(plasma(length(seq_M)))[i])
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
image.plot(as.matrix(seq_M[-1]), legend.only = TRUE, legend.line = -2.2,
           col = rev(plasma(length(seq_M)))[-1], legend.lab = "Number of keywords")


# Jaccard indices for different time-gaps

gaps <- c("Ref.: 1998",
          "Ref.: Same year of term three terms ago",
          "Ref.: Same year of term two terms ago",
          "Ref.: Same year of previous term",
          "Ref.: Previous year")
gaps_ind <- c(NA, 12, 8, 4, 1)


keyness_parl <- as.data.frame(matrix(NA, length(gaps), length(unique(meta$year))-1))
colnames(keyness_parl) <- unique(meta$year)[-1]
row.names(keyness_parl) <- gaps

# for all speeches

M <- 200

for(j in 2:length(unique(meta$year))){
  
  for(i in 1:length(gaps)){
    
    if(i == 1){

      parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[1],]
      parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j],]
      
    }else{

      if(j-gaps_ind[i] >= 1){
        parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[j-gaps_ind[i]],]
        parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j],]
      }
      
    }
    
    keywords_ref <- textstat_frequency(parl_dfm_ref, n = M)
    keywords_target <- textstat_frequency(parl_dfm_target, n = M)
    
    keyness_parl[i,(j-1)] <- jaccard_sim(keywords_ref$feature, keywords_target$feature)
    
  }
  cat("Year",unique(meta$year)[j],"done.\n")
}

keyness_parl <- as.data.frame(t(keyness_parl))

## Gap plots

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_parl[,1], type = "o", ylim = c(0.2,1), col = turbo(ncol(keyness_parl)+1)[1],
     xlab="Year", ylab="Jaccard similarity")
for(i in 2:ncol(keyness_parl)){
  lines(1999:2020, keyness_parl[,i], type = "o", col = turbo(ncol(keyness_parl)+1)[i])
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("bottomleft", legend = gaps, lty = 1, col = turbo(ncol(keyness_parl)+1))


par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_parl[,1], type = "o", ylim = c(0.4,1),
     xlab="Year", ylab="Jaccard similarity", lwd = 1)
lines(1999:2020, keyness_parl[,ncol(keyness_parl)], type = "o", lty = 2, lwd = 1)
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("bottomleft", legend = c(gaps[c(1,ncol(keyness_parl))],"Election"),
       lty = c(1,2,3), lwd = 1, col = c("black","black","grey"))


par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_parl[,1], ylim = c(0.4,1),
     xlab="Year", ylab="Jaccard similarity", col = "grey")
lines(lowess(1999:2020, keyness_parl[,1]), lwd = 1.5)
points(1999:2020, keyness_parl[,ncol(keyness_parl)], col = "grey")
lines(lowess(1999:2020, keyness_parl[,ncol(keyness_parl)]), lty = 2, lwd = 1.5)
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("bottomleft", legend = gaps[c(1,ncol(keyness_parl))], lty = c(1,2), lwd = 1.5)


# Separate parties: Fidesz

keyness_parl_Fidesz <- as.data.frame(matrix(NA, length(gaps), length(unique(meta$year))-1))
colnames(keyness_parl_Fidesz) <- unique(meta$year)[-1]
row.names(keyness_parl_Fidesz) <- gaps

M <- 200

for(j in 2:length(unique(meta$year))){
  
  for(i in 1:length(gaps)){
    
    if(i == 1){

      parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[1] & meta$speaker_party == "Fidesz",]
      parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j] & meta$speaker_party == "Fidesz",]
      
    }else{

      if(j-gaps_ind[i] >= 1){
        parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[j-gaps_ind[i]] & meta$speaker_party == "Fidesz",]
        parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j] & meta$speaker_party == "Fidesz",]
      }
      
    }
    
    keywords_ref <- textstat_frequency(parl_dfm_ref, n = M)
    keywords_target <- textstat_frequency(parl_dfm_target, n = M)
    
    keyness_parl_Fidesz[i,(j-1)] <- jaccard_sim(keywords_ref$feature, keywords_target$feature)
    
  }
  cat("Year",unique(meta$year)[j],"done.\n")
}

keyness_parl_Fidesz <- as.data.frame(t(keyness_parl_Fidesz))

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_parl_Fidesz[,1], type = "o", ylim = c(0.2,1), col = turbo(ncol(keyness_parl_Fidesz)+1)[1],
     xlab="Year", ylab="Jaccard similarity")
for(i in 2:ncol(keyness_parl_Fidesz)){
  lines(1999:2020, keyness_parl_Fidesz[,i], type = "o", col = turbo(ncol(keyness_parl_Fidesz)+1)[i])
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("bottomleft", legend = gaps, lty = 1, col = turbo(ncol(keyness_parl_Fidesz)+1))

# Separate parties: MSZP

keyness_parl_MSZP <- as.data.frame(matrix(NA, length(gaps), length(unique(meta$year))-1))
colnames(keyness_parl_MSZP) <- unique(meta$year)[-1]
row.names(keyness_parl_MSZP) <- gaps

M <- 200

for(j in 2:length(unique(meta$year))){
  
  for(i in 1:length(gaps)){
    
    if(i == 1){
      
      parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[1] & meta$speaker_party == "MSZP",]
      parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j] & meta$speaker_party == "MSZP",]
      
    }else{

      if(j-gaps_ind[i] >= 1){
        parl_dfm_ref <- parl_dfm[meta$year == unique(meta$year)[j-gaps_ind[i]] & meta$speaker_party == "MSZP",]
        parl_dfm_target <- parl_dfm[meta$year == unique(meta$year)[j] & meta$speaker_party == "MSZP",]
      }
      
    }
    
    keywords_ref <- textstat_frequency(parl_dfm_ref, n = M)
    keywords_target <- textstat_frequency(parl_dfm_target, n = M)
    
    keyness_parl_MSZP[i,(j-1)] <- jaccard_sim(keywords_ref$feature, keywords_target$feature)
    
  }
  cat("Year",unique(meta$year)[j],"done.\n")
}

keyness_parl_MSZP <- as.data.frame(t(keyness_parl_MSZP))


par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_parl_MSZP[,1], type = "o", ylim = c(0.2,1), col = turbo(ncol(keyness_parl_MSZP)+1)[1],
     xlab="Year", ylab="Jaccard similarity")
for(i in 2:ncol(keyness_parl_MSZP)){
  lines(1999:2020, keyness_parl_MSZP[,i], type = "o", col = turbo(ncol(keyness_parl_MSZP)+1)[i])
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("bottomleft", legend = gaps, lty = 1, col = turbo(ncol(keyness_parl_MSZP)+1))


# Plots for all parties

term_list <- list(cbind(1:3,1999:2001),
                  cbind(4:7,2002:2005),
                  cbind(8:11,2006:2009),
                  cbind(12:15,2010:2013),
                  cbind(16:19,2014:2017),
                  cbind(20:23,2018:2020))

# Fidesz

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_party$Fidesz, ylim = c(0,0.5),
     xlab="Year", ylab="Jaccard similarity", col = "white")
lines(lowess(1999:2020, keyness_party$Fidesz))
points(keyness_party$year, keyness_party$Fidesz, pch = 16, cex = 0.5)
text(keyness_party$year, keyness_party$Fidesz+0.02, labels = round(keyness_party$Fidesz,2), cex = 0.5)
for(t in 1:length(term_list)){
  lines(lowess(term_list[[t]][,2], keyness_party$Fidesz[term_list[[t]][,1]]), lty = 2)
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("topleft", legend = c("Overall smoothed trend","Within term trend"), lty = c(1,2), lwd = 1.5)


# MSZP

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_party$MSZP, ylim = c(0,0.5),
     xlab="Year", ylab="Jaccard similarity", col = "white")
lines(lowess(1999:2020, keyness_party$MSZP))
points(keyness_party$year, keyness_party$MSZP, pch = 16, cex = 0.5)
text(keyness_party$year, keyness_party$MSZP+0.02, labels = round(keyness_party$MSZP,2), cex = 0.5)
for(t in 1:length(term_list)){
  lines(lowess(term_list[[t]][,2], keyness_party$MSZP[term_list[[t]][,1]]), lty = 2)
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("topleft", legend = c("Overall smoothed trend","Within term trend"), lty = c(1,2), lwd = 1.5)


# Jobbik

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_party$Jobbik, ylim = c(0,0.5), xlim = c(2011,2020),
     xlab="Year", ylab="Jaccard similarity", col = "white")
lines(lowess((1999:2020)[13:22], keyness_party$Jobbik[13:22]))
points(keyness_party$year, keyness_party$Jobbik, pch = 16, cex = 0.5)
text(keyness_party$year, keyness_party$Jobbik+0.02, labels = round(keyness_party$Jobbik,2), cex = 0.5)
for(t in 1:length(term_list)){
  lines(lowess(term_list[[t]][,2], keyness_party$Jobbik[term_list[[t]][,1]]), lty = 2)
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("topleft", legend = c("Overall smoothed trend","Within term trend"), lty = c(1,2), lwd = 1.5)


# LMP

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_party$LMP, ylim = c(0,0.5), xlim = c(2011,2020),
     xlab="Year", ylab="Jaccard similarity", col = "white")
lines(lowess((1999:2020)[13:22], keyness_party$LMP[13:22]))
points(keyness_party$year, keyness_party$LMP, pch = 16, cex = 0.5)
text(keyness_party$year, keyness_party$LMP+0.02, labels = round(keyness_party$LMP,2), cex = 0.5)
for(t in 1:length(term_list)){
  lines(lowess(term_list[[t]][,2], keyness_party$LMP[term_list[[t]][,1]]), lty = 2)
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("topleft", legend = c("Overall smoothed trend","Within term trend"), lty = c(1,2), lwd = 1.5)


# DK

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
plot(1999:2020, keyness_party$DK, ylim = c(0,0.5), xlim = c(2012,2020),
     xlab="Year", ylab="Jaccard similarity", col = "white")
tempdata = data.frame(time = (1999:2020)[14:22], js = keyness_party$DK[14:22])
tempdata[is.na(tempdata[,2]),2] <- mean(tempdata$js, na.rm = TRUE)
lines(lowess(tempdata[,1], tempdata[,2]))
points(keyness_party$year, keyness_party$DK, pch = 16, cex = 0.5)
text(keyness_party$year, keyness_party$DK+0.02, labels = round(keyness_party$DK,2), cex = 0.5)
for(t in 4:length(term_list)){
  tempdata = data.frame(time = term_list[[t]][,2], js = keyness_party$DK[term_list[[t]][,1]])
  lines(loess(js~time, tempdata, na.action = "na.exclude"), lty = 2)
}
abline(v = c(2001.5, 2005.5, 2009.5, 2013.5, 2017.5), col = "grey", lty = 3)
legend("topleft", legend = c("Overall smoothed trend","Within term trend"), lty = c(1,2), lwd = 1.5)

party_colors <- c("orange","red","brown","green","blue")

# All

par(family = "serif")
par(mar = c(4.1, 4.1, 0.5, 2.1))
# Fidesz
plot(1999:2020, keyness_party$Fidesz, ylim = c(0,0.5),
     xlab="Year", ylab="Jaccard similarity", col = "white")
lines(lowess(1999:2020, keyness_party$Fidesz), col = party_colors[1])
# MSZP
lines(lowess(1999:2020, keyness_party$MSZP), col = party_colors[2])
# Jobbik
lines(lowess((1999:2020)[13:22], keyness_party$Jobbik[13:22]), col = party_colors[3])
# LMP
lines(lowess((1999:2020)[13:22], keyness_party$LMP[13:22]), col = party_colors[4])
# DK
tempdata = data.frame(time = (1999:2020)[14:22], js = keyness_party$DK[14:22])
tempdata[is.na(tempdata[,2]),2] <- mean(tempdata$js, na.rm = TRUE)
lines(lowess(tempdata[,1], tempdata[,2]), col = party_colors[5])
legend("topleft", legend = sens_party, lty = 1, lwd = 1, col = party_colors)

