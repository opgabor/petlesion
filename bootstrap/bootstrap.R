#!/opt/R/4.1.0/bin/Rscript
##!/usr/bin/Rscript
library(caret)
library(poolr)
options(width = 200)

source("calculate_scores.R")
# ------------------------------------------------------------
# Input data
# ------------------------------------------------------------
prefix <- "../queried_CSVs/"
bw <- ""
df <- read.csv( paste0(prefix,"_bw_",bw,"_df.csv") )

# ------------------------------------------------------------
# Prepare data
# ------------------------------------------------------------
df$segmentation_method <- toupper(df$segmentation_method)
df$group <- NULL

# ------------------------------------------------------------
# Add missing segmentation methods
# ------------------------------------------------------------
#study_id-k szerinti csoportositas
for (i in sort(unique(df$study_id)))
{
    for (j in c("MAJ_6_6","MAJ_6_5","MAJ_6_4","MAJ_6_3","RW","RG","AC","KM","GMM","FCM","NNUNET531","W_MANUAL") )
    {
        if (!j %in% df[which(df$study_id == i), 3]) {
            tmp <- df[which(df$study_id == i),][1, ]  #study_instance_uid,                                                 study_id, segmentation_method, firstorder_10percentile, ...
                                                      #1.3.463465456757567.54756756756.7547546754.467768.56756754.470,     317,      AC,                  8.8619 
            tmp[3] <- j                               #ha nincs benne akkor beletesszuk
            tmp[4:ncol(tmp)] <- NA
            df <- rbind(df,tmp)                       #hozzafuzzuk a df-hez
        }
    }
}

# ------------------------------------------------------------
# Original calculation
# ------------------------------------------------------------
original_scores <- calculate_scores(df)
print("Original scores:")
print(round(original_scores, 2))

# ------------------------------------------------------------
# Bootstrap
# ------------------------------------------------------------
set.seed(12345)
n_boot       <- 1000
patient_ids  <- unique(df$study_id)
method_names <- names(original_scores)
boot_results <- matrix(NA_real_,nrow = n_boot,ncol = length(method_names))
colnames(boot_results) <- method_names

for (b in seq_len(n_boot))
{
    if (b %% 100 == 0) cat( "Bootstrap:", b,"/", n_boot,"\n" )

    # Sample patients with replacement
    # 96 elemu lista az unikalis study_id-kbol
    sampled_ids <- sample( patient_ids, size = length(patient_ids), replace = TRUE )

    # Create bootstrap dataset
    #  a drop = TRUE, ledobna az 1 elemű dimenziókat, a FALSE nem valtoztat a dimenzion. pl. m[1, , drop = FALSE] 1×n-es mátrixot ad vissza
    #  lapply elso arg = bejarhato obj, masodik arg = fun, tovabbi argokat atadja a fun-nak
    #  a df-bol kiszedi a sampled_ids-k soronkovetkezo study_id-jat, es minden ahhoz tartozo parametererteket
    boot_df <- do.call( rbind, lapply( sampled_ids, function(id){ df[df$study_id == id, ,drop = FALSE ] } ) )
    #96x fut le az lapply, minden egyes futaskor 12sorbol allo df-et szur le. Vegul 96x12 sorbol allo df lesz, ahol a sorok a study_id-knak megfelelo szegm alg-ok lesznek, az oszlopok a radparamok
    #  Ez 96x                                   study_instance_uid study_id    segmentation_method firstorder_10percentile firstorder_90percentile

    # Run the complete calculation
    boot_results[b, ] <- calculate_scores(boot_df)
}


# ------------------------------------------------------------
# Save bootstrap results
# ------------------------------------------------------------
print("bootstapped scores:")
print(round(boot_results, 2))
write.csv( round(boot_results, 2), "bootstrap_results_100_new.csv", row.names = FALSE)
cat("\nBootstrap finished.\n")
