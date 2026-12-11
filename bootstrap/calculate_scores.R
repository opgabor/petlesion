calculate_scores <- function(data)
{

    # ============================================================
    # 0. REQUIRED PACKAGE / FUNCTIONS
    # ============================================================
    if (!requireNamespace("poolr", quietly = TRUE))  stop("Package 'poolr' is required.")

    # Az eredeti 08_calculation.R innen kapta a fisherM() függvényt.
    # FONTOS:
    # local = environment(), hogy az 015_funcs.r ne írja felül
    # a globális df objektumot.
    source( "../015_funcs.r", local = environment() )

    # ============================================================
    # 1. COPY INPUT DATA
    # ============================================================
    df <- data

    # ============================================================
    # 2. BASIC PREPROCESSING
    # ============================================================
    df$segmentation_method <-toupper(df$segmentation_method)
    # Az eredeti 08_calculation.R-ben:
    df$group <- NULL

    # ============================================================
    # 3. ADD MISSING SEGMENTATION METHODS
    # ============================================================
    methods_all <- c( "MAJ_6_6", "MAJ_6_5", "MAJ_6_4", "MAJ_6_3", "RW", "RG", "AC", "KM", "GMM", "FCM", "NNUNET531", "W_MANUAL" )
    for (study in sort(unique(df$study_id)))
    {
        for (method in methods_all)
        {
            if ( !method %in% df[which(df$study_id == study),3] )
            {
                tmp <-df[which(df$study_id == study),][1, ]
                tmp[3] <- method
                tmp[4:ncol(tmp)] <- NA
                df <- rbind(df,tmp)
            }
        }
    }

    # ============================================================
    # 4. RADIOMICS COLUMNS
    # 1 = study_instance_uid
    # 2 = study_id
    # 3 = segmentation_method
    # 4:last = radiomics parameters
    # ============================================================
    radiomics_cols <- 4:ncol(df)

    # ============================================================
    # 5. SEGMENTATION METHOD NAMES
    # ============================================================
    segmMethodNames <- as.character(unique(sort(df$segmentation_method)))
    # Remove UT
    segmMethodNames <- segmMethodNames[segmMethodNames != "UT"]

    # ============================================================
    # 6. NORMALITY TEST
    # ============================================================
    goodOrnot <- data.frame( matrix( NA, nrow = length(radiomics_cols), ncol = length(segmMethodNames)))
    colnames(goodOrnot) <- segmMethodNames
    rownames(goodOrnot) <- colnames(df)[radiomics_cols]

    for (s in segmMethodNames)
    {
        for (p in radiomics_cols)
        {
            x <- df[which( df[, 3] == s ), p]
            # NA-k kihagyása
            x <- x[ !is.na(x) ]

            # Shapiro-Wilk minimum 3 elem
            if (length(x) >= 3)
            {   # Shapiro-Wilk maximum 5000 elem
                if (length(x) > 5000 )  x <- sample(x,5000)
                goodOrnot[p - 3,s] <- shapiro.test(x)$p.value
            }
            else goodOrnot[p - 3,s] <- NA
        }
    }

    # ============================================================
    # 7. BONFERRONI CORRECTION a goodOrnot oszlopaira (segm modszerekre) hajtok vegre bonferroni-t
    # ============================================================
    normOrnot  <- apply( goodOrnot, 2, function(x) { p.adjust( x, method = "bonferroni" ) } )
    normOrnot  <- data.frame( normOrnot )
    normalisak <- normOrnot > 0.05

    # ============================================================
    # 8. MIN-MAX SCALING
    # ============================================================
    # Az eredeti scriptben a group ekkor már NULL.
    id_cols <- c("study_instance_uid","study_id","segmentation_method")
    #elobbiek kivetelevel normalunk 0 1 koze
    #ha nincs a csomag, akkor betoltjuk es hataskorben hivjuk
    if ( exists("preProcess") ) {pproc <- preProcess( df[,!(names(df) %in% id_cols),drop = FALSE],method = "range" )}else
    {if (!requireNamespace("caret", quietly = TRUE )) stop("Package 'caret' is required."); pproc <- caret::preProcess( df[ , !(names(df) %in% id_cols), drop = FALSE ], method = "range" )}
    df_norm <- df
    df_norm[,!(names(df) %in% id_cols)] <- predict( pproc,df[ , !(names(df) %in% id_cols) ] )
    df <- df_norm

    # ============================================================
    # 9. SEGMENTATION METHODS AFTER SCALING
    # ============================================================
    #'AC''FCM''GMM''KM''MAJ_6_3''MAJ_6_4''MAJ_6_5''MAJ_6_6''nnunet531''RG''RW''UT' 'w_manual'
    segmMethodNames <- as.character( unique(sort(df$segmentation_method ) ) )
    # Manual reference removed
    segmMethodNames <- segmMethodNames[segmMethodNames != "W_MANUAL"]
    # UT removed
    segmMethodNames <-segmMethodNames[segmMethodNames != "UT"]

    # ============================================================
    # 10. RADIOMICS GROUPS
    # ============================================================
    #c('firstorder','glcm','gldm','glrlm','glszm','ngtdm','shape')
    radiomicsGroupNames <- unique( gsub( "(.*)_.*","\\1",colnames(df)[radiomics_cols]) )

    # ============================================================
    # 11. COLLECT ALL WILCOXON P-VALUES
    # ============================================================
    #itt gyujtom ossze az osszes radiomics parameterhez tartozo p ertekeket
    PVals <- data.frame( matrix( NA,nrow = length(radiomics_cols),ncol = length(segmMethodNames) ) )
    colnames(PVals) <- segmMethodNames
    rownames(PVals) <- colnames(df)[radiomics_cols]
    cntr <- 0

    # ============================================================
    # 12. WILCOXON TESTS
    # ============================================================
    oldw <- getOption("warn") #regi warning beallitasok lemasolasa
    options(warn = -1)        #warnings kikapcs
    for ( radiomicsGroupName in radiomicsGroupNames )
    {   # Parameters belonging to this radiomics group
        radParamsInGroup <- grep( paste0( radiomicsGroupName, "_.*" ), colnames(df) ) #indexeket ad vissza, pl.:  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25

        # Keep only radiomics columns, safe coding by ai
        radParamsInGroup  <- radParamsInGroup[ radParamsInGroup %in% radiomics_cols ]

        from              <- radParamsInGroup[1]
        pValues           <- matrix( NA, nrow = length(radParamsInGroup), ncol = length(segmMethodNames) )
        colnames(pValues) <- segmMethodNames

        # Iterate through radiomics parameters
        for (i in radParamsInGroup)
        {   # Manual values
            manualRadParams <- df[ which(df[, 3] == "W_MANUAL"),i]
            # Compare every algorithm with manual
            for (j in seq_along(segmMethodNames))
            {
                segmMethodName      <- segmMethodNames[j]
                segmMethodRadParams <- df[ which(df[, 3] == segmMethodName ), i ]

                # Remove missing values independently, safe coding by ai, az na-kat kidbalja
                manualRadParams     <- manualRadParams[!is.na(manualRadParams)]
                segmMethodRadParams <- segmMethodRadParams[ !is.na(segmMethodRadParams) ]

                # Wilcoxon test
                if ( length(manualRadParams) > 0 && length(segmMethodRadParams) > 0)  #safe coding by ai
                {
                    test <- wilcox.test( manualRadParams,segmMethodRadParams,exact = FALSE )
                    pValues[i - from + 1, j] <- as.numeric(test$p.value)

                }
                else pValues[i - from + 1,j] <- NA
            }

            # Store parameter p-values
            cntr <- cntr + 1
            PVals[cntr,] <-pValues[ i - from + 1,]    #egy sor egy param, egy oszlop egy alg
            rownames(PVals)[cntr] <-colnames(df)[i]   #rad paramsbol szedegetem ki
        }
    }
    options(warn = oldw)

    # ============================================================
    # 13. ALL P-VALUES
    # ============================================================
    dfresAll <-data.frame(PVals)
    #false discovery rate: FDR = FP / (FP + TP)
    #oszloponkent (algoritmusonkent) tortenik a false discovery rate kompenzalas, mert kulonbozo alg.-kat akarunk osszehasonlitani
    for(k in 1:(length(segmMethodNames)) ){ p.adjust(dfresAll[,k],method="fdr") }

    # ============================================================
    # 16. BROWN METHOD
    # Correlation matrix between radiomic-parameter p-values
    # ============================================================
    r <- cor( t(dfresAll), use = "pairwise.complete.obs" )

    # ============================================================
    # 17. BROWN COMBINED P-VALUES
    # ============================================================
    combined_pvalues <- apply( dfresAll, 2, fisherM, r )
    combined_pvalues <- as.numeric( combined_pvalues )
    names(combined_pvalues) <- colnames(dfresAll)

    # ============================================================
    # 18. NEGATIVE LOG10 TRANSFORMATION
    # These are NOT p-values.
    # They are: -log10(Brown combined p-value)
    # ============================================================
    combined_pvalues <- pmax( combined_pvalues, 1e-300 )  #safe coding by ai
    scores           <- -log10( combined_pvalues )

    # ============================================================
    # 19. RETURN RESULT
    # ============================================================
    return(scores)
}