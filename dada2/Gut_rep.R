setwd("../Gut/dada2/")
meta <- read.csv("./Gut_meta.csv", header = TRUE)
ASV <- read.csv("./Gut_ASV_fixed.csv", header = TRUE)
ASV_taxa <- read.csv("./Gut_ASV_taxa.csv", header = TRUE)
rownames(ASV) <- ASV$X
ASV <- ASV[-1]
colnames(ASV_taxa) <- c("ASV", "Kingdom", "Phylum", "Class", "Order", "Family", "Genus")
rownames(meta) <- meta$sample_id
rownames(ASV_taxa) <- ASV_taxa$ASV

ASV_rep <- read.csv("./Gut_ASV_rawseq.csv")
write(paste(">ASV",1, sep = ""), file = "Gut_ASV_rep.fasta", append = FALSE)
write(colnames(ASV_rep)[2], file = "Gut_ASV_rep.fasta", append = TRUE)

x <- 3
while(x <length(colnames(ASV_rep))+1){
	write(paste(">ASV", x-1, sep = ""), file = "Gut_ASV_rep.fasta", append = TRUE)
	write(colnames(ASV_rep)[x], file = "Gut_ASV_rep.fasta", append = TRUE)
	x = x + 1
}

rownames(ASV)

library(BiocManager)
BiocManager::install("biomformat")


Gut_biom <- biomformat::make_biom(t(ASV), sample_metadata = meta, observation_metadata = ASV_taxa)
write_biom(Gut_biom, biom_file = "Gut.biom")
