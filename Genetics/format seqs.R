rm(list = ls())
library(ape)
library(strataG)
library(tidyverse)

scoe.seqs <- read.fasta("scoesequ.fas") %>% 
  as.list() %>% 
  as.character()
names(scoe.seqs) <- gsub(" ", "", names(scoe.seqs))
names(scoe.seqs) <- gsub("-", "_", names(scoe.seqs))

genbank.df <- readxl::read_xlsx(
  "Striped dolphin (Stenella coerulealba) Genbank.xlsx",
  sheet = "Accession Numbers" 
)

genbank.seqs <- sapply(split(genbank.df, genbank.df$Locus), function(x) {
  read.GenBank(x$AccessionNumber) %>% 
    as.list() %>% 
    as.character()
}, simplify = FALSE)

for(x in names(genbank.seqs)) {
  seqs <- if(x == "CR") {
    c(scoe.seqs, genbank.seqs[[x]])
  } else genbank.seqs[[x]]
  write.fasta(seqs, paste0("Scoe_", x, "_sequences.fasta"))
}