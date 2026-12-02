# Lesion-symptom mapping (LESYMAP wrapper)
# Moved from code/brainlab.R (2026-12).

# ------- Lesion Symptom Mapping -------------------------------------------------

get_subj_threshold <- function(minSubjectPerVoxel, n_lesions = NULL){
    if (!is.numeric(minSubjectPerVoxel) & is.character(minSubjectPerVoxel)) 
	{#2 # input is percentage
        if (! grepl('%', minSubjectPerVoxel) ) stop('minSubjectPerVoxel set as character with no % symbol, switch to numeric for exact number of subjects.')
        thresholdPercent = as.numeric(gsub('%','', minSubjectPerVoxel)) / 100
    }#2
	else if (is.numeric(minSubjectPerVoxel))
	{ #2
		# user defined exact subject number
		if (is.null(n_lesions)) stop('n_lesions is needed when minSubjectPerVoxel is a number of subjects.')
		thresholdPercent = minSubjectPerVoxel / n_lesions
	}#2

    return(thresholdPercent)
}

load_lesion_if_exists <- function (folder, pcode, format = 'ants'){
    require(ANTsR)

    fname <- file.path(folder, as.character(pcode))
    fn.nii <- paste0(fname,'.nii')
	  fn.nii.gz <- paste0(fname,'.nii.gz')	
    fn <- NULL
    if (file.exists(fn.nii)){
        fn <- fn.nii
    } else if (file.exists(fn.nii.gz)){
        fn <- fn.nii.gz
    } 

    if (!is.null(fn)){
      if (format == 'ants'){
        x <- antsImageRead(fn)}
      else {
        x <- rn(fn)
      }
    }
    else {
        x <- NULL
    }

    return(x)
}

load_behavior <- function(behavior)
{
     # 1. check that behavior is a data frame.
    if (!is.data.frame(behavior)){
       # check whether behavior is a string and if yes, if it exists:
       if (is.character(behavior) && file.exists(behavior)){
           behavior <- read.csv(behavior, header = TRUE)
       } else {
           stop('Behavior must be either data frame or a path to a CSV file.')
       }
    }
    return(behavior)
}

load_lesions <- function(behavior, folder, subject_column = 'pcode', lesion_threshold = 0, mask = NULL, verbose = TRUE){

    require(oro.nifti)
    require(ANTsR)
    require(extrantsr)
    
    #2. Check if folder exists:
    if (!dir.exists(folder)){
        stop(sprintf('Folder %s does not exist.', folder))
    }

    #3. Check if lesion_threshold is numeric and in range [0,1]:
    if (!is.numeric(lesion_threshold) || lesion_threshold < 0 || lesion_threshold > 1){
        stop('Lesion threshold must be a numeric value in range [0,1].')
    }

    #4. If mask is not NULL, check if it is a filename and if it exists:
    if (!is.null(mask)){
        if (is.character(mask) && file.exists(mask)){
            mask <- antsImageRead(mask)
        } 
        # if not, check if it is a NIfTI object:
        else if (is(mask, "nifti")){
            mask <- oro2ants(mask) #convert to ANTs image
        }
        else if (!is(mask, "antsImage")){
            show_info('Mask must be either a NIfTI object or a path to a NIfTI file.',verbose)
            mask <- NULL
        }
    }

    #5. Check if subject_column exists in behavior:
    if (!(subject_column %in% colnames(behavior))){
        stop(sprintf('Column %s does not exist in behavior data frame.', subject_column))
        
    }

    
    lesions <- list()
    for (i in 1:nrow(behavior)){
        pcode <- behavior[[subject_column]][i]
        show_info(sprintf('Load %s... [%d/%d], Thresholding with %1.2f threshold...',pcode,i,nrow(behavior),lesion_threshold), verbose)
        x <- load_lesion_if_exists(folder, pcode)
        if (!is.null(x)){
            #threshold lesion:
            lesions[[paste0(pcode)]] <- thres.lesion(x, lesion_threshold) #Threshold lesion

            # apply binary mask:
            if (!is.null(mask)){
                lesions[[paste0(pcode)]][mask == 0] <- 0 #apply mask
            }
            
        }
        else {
            show_info(sprintf('Lesion file was not found for patient %s.',pcode), verbose)
        }
    }
    return (lesions)
}

compute_patchinfo <- function(lesions_list, minSubjectsPerVoxel = '10%' , verbose = TRUE)
{
    require(oro.nifti)
    require (ANTsR)
    require (LESYMAP)

    # Error checking:
    # 1. Check if lesions_list is a list, and that it containts at least one ANTsImage object:
    if (!is.list(lesions_list) || length(lesions_list) == 0 || !all(sapply(lesions_list, is, "antsImage"))){
        stop('lesions_list must be a list of ANTsImage objects.')
    }


    #convert minSubjectsPerVoxel into thresholdPercent:
    thresholdPercent <- get_subj_threshold(minSubjectsPerVoxel, n_lesions = length(lesions_list))

    # compute average map
    avgles = antsAverageImages(lesions_list, verbose=FALSE) #average lesion

    # Remove voxels with too few, or too many, subjects
    mask = thresholdImage(avgles, thresholdPercent, 1 - thresholdPercent)

    if (thresholdPercent == 0) mask[avgles==0] <- 0

    show_info(sprintf('%d voxels were found.',sum(mask)), verbose)

    # check mask is not empty
    if (max(mask) == 0) show_info('Mask is empty. No voxels to run analysis on.', verbose)

    # compute unique patches

    show_info('Computing unique patches...', verbose)

    patchinfo = getUniqueLesionPatches(lesions_list, mask=mask,
                                showInfo = verbose, returnPatchMatrix = TRUE)
    lesmat = patchinfo$patchmatrix
    voxindx = patchinfo$patchindx
    voxmask = patchinfo$patchimg.samples

    patchimg <- ants2oro(patchinfo$patchimg) #it is easier to modify oro.nifti thans ANTs images
    lesmat.df <- as.data.frame(lesmat)

    n <- dim(lesmat)[2] #no. of patches
    lesmat.df <- as.data.frame(lesmat)
    names(lesmat.df) <- paste0('X',1:n)
    
	return(list(lesion_df = lesmat.df,
                patchinfo = patchinfo,
                mask = mask,
                avgles = avgles))		 
	    
}


LESYMAP_methods <- c('BMfast', 'regresfast', 'chisq','chisqPerm')
brainlab_univ_methods <- c('MW','MWperm')
brainlab_multiv_methods <- c('RM','MANOVA')
numeric_fields <- c('pThreshold', 'nperm', 'v')

analysis_fields_defaults <- list(method = 'BMfast',
                                 multipleComparison = 'none',
                                 pThreshold = 0.05,
                                 minSubjPerVoxel = '10%',
                                 nperm = 1000,
                                 v = 1,
                                idv_factor = 'lesion')

check_analysis_record <- function(analysis_record)
{
  # check if the analysis record has all the required fields
  # browser()
  for (field in names(analysis_fields_defaults)){
    if (!(field %in% names(analysis_record))){
      analysis_record[[field]] <- analysis_fields_defaults[[field]]
    }
    else{
      # check numeric fields:
      if (field %in% numeric_fields && !is.numeric(analysis_record[[field]])){
        analysis_record[[field]] <- as.numeric(analysis_record[[field]])
      }
    }
  }
  
  return(analysis_record)
}

invoke_lesymap_method <- function(method, patchinfo,  behavior_data, multipleComparison, pThreshold, nperm, v, verbose) 
{   
  lesmat = patchinfo$patchmatrix
  voxindx = patchinfo$patchindx
  voxmask = patchinfo$patchimg.samples

  if (method == 'BMfast'){
      #browser()
      lsm <- LESYMAP::lsm_BMfast(lesmat = lesmat,
         behavior = behavior_data,
         FWERperm = (multipleComparison == 'FWERperm'),
         pThreshold = pThreshold,
         nperm = nperm,
         v = v,
         showInfo = verbose)
   }
    else if (method == 'regresfast'){
      lsm <- LESYMAP::lsm_regresfast(lesmat, behavior_data,
                           FWERperm = (multipleComparison=='FWERperm'), nperm=nperm, pThreshold=pThreshold,
                             cPerm=(multipleComparison=='clusterPerm'), voxindx=voxindx, samplemask=voxmask,
                           showInfo=verbose)
    } else if (method == 'chisq'){
      lsm <- LESYMAP::lsm_chisq(lesmat, behavior_data, runPermutations = FALSE)
    } else if (method == 'chisqPerm'){
       lsm <- LESYMAP::lsm_chisq(lesmat, behavior_data, runPermutations = TRUE, nperm=nperm)
    } else {
       stop(sprintf('Unknown method "%s". Available: %s', method, paste(LESYMAP_methods, collapse = ', ')))
    }
    return(lsm)
}

perform_VLSM_analysis <- function(patchinfo, mask, behavior, analysis_record, output_dir, verbose, subject_column = 'pcode')
{
  # instructions contain:
  # idv_levels: independent variable levels (apart from lesion) a list of strings which correspond to column names. NULL = only lesion 
  # (=classical univariate VLSM)
  # idv_factor: independent variable name: string - name of the independent variable (e.g. 'direction')
  # dv: dependent variables: list of strings - column names
  # MANOVA: perform MANOVA on the dependent variables
  # method: string - method to use for VLSM (e.g. 'BMfast')
  # multipleComparison: string - method for multiple comparison correction (e.g. 'FWERperm')
  # pThreshold: numeric - p-value threshold for significance
  # v - if multipleComparison is 'FWERperm', this is the the rank of the extreme voxel to report (v=1 is the most extreme voxel)
  require(oro.nifti)
  require(ANTsR)
  require(extrantsr)
  require(LESYMAP)
  require(dplyr)

  lsm <- NULL # initialize lsm variable
  lesmat = patchinfo$patchmatrix
  voxindx = patchinfo$patchindx
  voxmask = patchinfo$patchimg.samples

  method = analysis_record$method
  multipleComparison = analysis_record$multipleComparison
  pThreshold = analysis_record$pThreshold
  nperm = analysis_record$nperm
  v = analysis_record$v

  
  #analysis_record <- check_analysis_record(analysis_record)


  # extract behavior columns:
    subset_behaviors <- NULL
    # check if there are behaviors column names which are not in the behavior table:
    for (col in analysis_record$dv){
      if (!col %in% colnames(behavior)){
        show_info(paste0('Behavior column ', col, ' not found in behavior table.'), verbose)
      }
      else {
        subset_behaviors <- c(subset_behaviors, col)
      }
    }

    # if there are no behaviors columns, return an error:
    if (length(subset_behaviors) == 0){
      stop('The column names in `dv` do not match any columns in the behavior table.\n dv: ',
           paste(analysis_record$dv, collapse = ', '),
           '\n behavior columns: ',
           paste(colnames(behavior), collapse = ', '))

    }

    # subset the behavior table to only include the specified behaviors:
    behavior_data <- behavior %>% dplyr::select(dplyr::all_of(c(subject_column, subset_behaviors)))

    # check if there are any rows in the behavior data:
    if (nrow(behavior_data) == 0){
      stop('No rows in the behavior data after subsetting. Check the behavior table and the specified behaviors.')
    }
  
  if (method %in% LESYMAP_methods)
    # run the univariate analysis using LESYMAP's functions, for each dependent variable seperately:
    for (behav in subset_behaviors) {
      # if the behavior is a factor, convert it to a numeric variable
      if (is.factor(behavior_data[[behav]])) {
        behavior_data[[behav]] <- as.numeric(behavior_data[[behav]])
      }
      # run the analysis

      show_info(paste('Running VLSM analysis for behavior:', behav), verbose)
      lsm <- invoke_lesymap_method(
        method = method, 
        patchinfo = patchinfo, 
        behavior_data = behavior_data[[behav]], 
        multipleComparison = multipleComparison, 
        pThreshold = pThreshold, 
        nperm = nperm, 
        v = v,
        verbose = verbose
      )

      destpath = file.path(output_dir, behav)

      # save the results
      prepare_results(
        lsm = lsm,
        patchinfo = patchinfo,
        mask = mask,
        analysis_record = analysis_record,
        output_dir = destpath, 
        verbose = verbose
      )
    }
  
  
  return(lsm)
    
}

parse_analysis_record <- function(analysis_record)
{
  method = analysis_record$method
  multipleComparison = analysis_record$multipleComparison
  pThreshold = analysis_record$pThreshold
  v = analysis_record$v
  return(stringr::str_replace_all(paste(method,'FWER=',multipleComparison,'p=',sprintf('%1.1f%%',pThreshold*100),'v=',sprintf('%d',v), sep = '_')," ",""))
}

prepare_results <- function(lsm, patchinfo, multipleComparison, mask, analysis_record, output_dir, verbose = TRUE)
{
  multipleComparison = analysis_record$multipleComparison
  pThreshold = analysis_record$pThreshold
  v = analysis_record$v

  voxindx = patchinfo$patchindx
  voxmask = patchinfo$patchimg.samples
  
  # START POST PROCESSING THE OUTPUT
    statistic = lsm$statistic

    if ('zscore' %in% names(lsm)) {
      haszscore = TRUE
      zscore = lsm$zscore
    } else { haszscore=FALSE }

    if ('pvalue' %in% names(lsm)) {
      haspvalue = TRUE
      pvalue = lsm$pvalue
    } else { haspvalue=FALSE }


    # multiple comparison correction
    if (haspvalue) {
      if (multipleComparison %in% p.adjust.methods ) {
        if (multipleComparison != 'none') show_info(paste('Correcting p-values:',multipleComparison,'...'), verbose)
        pvalue.adj = p.adjust(pvalue, method = as.character(multipleComparison))
        statistic[pvalue.adj>=pThreshold] = 0
        if (haszscore) zscore[pvalue.adj>=pThreshold] = 0
      } else {
        pvalue.adj = pvalue
      }
    }
  
   # a final check to make sure there are no
    # infinite, na, or nan values
    if (any(is.nan(statistic))) show_info('WARNING: NaN values detected in statistic.', verbose)
    if (any(is.na(statistic))) show_info('WARNING: NA values detected in statistic.', verbose)
    if (any(is.infinite(statistic))) show_info('WARNING: Infinite values detected in statistic.', verbose)
    if (haspvalue && any(is.nan(pvalue.adj))) show_info('WARNING: NaN values detected in pvalues.', verbose)
    if (haspvalue && any(is.na(pvalue.adj))) show_info('WARNING: NA values detected in pvalues.', verbose)
    if (haspvalue && any(is.infinite(pvalue.adj))) show_info('WARNING: Infinite values detected in pvalues.', verbose)
    if (haszscore && any(is.nan(zscore))) show_info('WARNING: NaN values detected in zscore.', verbose)
    if (haszscore && any(is.na(zscore))) show_info('WARNING: NA values detected in zscore.', verbose)
    if (haszscore && any(is.infinite(zscore))) show_info('WARNING: Infinite values detected in zscore.', verbose)

   # put results in images
    show_info('Preparing images...', verbose)
    vlsm.stat = makeImage(mask, voxval=statistic[voxindx])
  
    # optional outputs
    if (haspvalue) vlsm.pval = makeImage(mask, voxval=pvalue.adj[voxindx])
    if (haspvalue) vlsm.pval[mask==0] = 1
    if (haszscore) vlsm.zmap = makeImage(mask, voxval=zscore[voxindx])
    
    # return results
    output = list(stat.img=vlsm.stat)
    # optional
    if (exists('vlsm.zmap')) output$zmap.img=vlsm.zmap
    if (exists('vlsm.pval')) output$pval.img=vlsm.pval

    output$mask.img=mask
    otherindx = (! names(lsm) %in% c('statistic', 'pvalue', 'zscore'))
    output = c(output, lsm[otherindx])
    output$patchinfo = patchinfo
    
    # save results
    # check if the VLSM results path exists, if not create it
    output_dir = check_create_dir(output_dir, verbose)
    
    # build name of sub-folder for the results according the analysis record:
    analysis_name = parse_analysis_record(analysis_record)
    output_path = file.path(output_dir, analysis_name)
    output_path = check_create_dir(output_path, verbose)

    # save the results to the output directory
    show_info('Saving results...', verbose)
    save.lesymap(lsm = output, saveDir = output_path, verbose = verbose)

   return(output) 

}


custom_filter <- function(df, filter_list) {
  require(dplyr)
  result <- list()

  for (i in seq_along(filter_list)) {
    condition <- filter_list[[i]]

    # Safely parse and evaluate the expression from string
    expr <- rlang::parse_expr(condition)
  
    # Apply filtering using tidy evaluation
    filtered_df <- df %>% filter(!!expr)

    result[[i]] <- filtered_df
  }

  return(result)
}

perform_LSM_for_cohort <- function(behavior,
                        folder,
                        analysis_plan,
                        output_dir,
                        dv = NULL,
                        subject_column = 'pcode',
                        lesion_threshold = 0,
                        minSubjectsPerVoxel = '10%',
                        pre_mask = NULL,
                        verbose = TRUE)
{
  # GENERAL PROCESS:
  #    INPUT:
  #    OUTPUT:



  # 1. Load the lesions and threshold them
  #    INPUT: 
  #           folder: path to the lesion images
  #           behavior: table with patients codes and behavior information
  #           subject_column: column with patient codes in the behavior table
  #    OUTPUT:
  #           list of ANTs lesion images
  lesions <- load_lesions(behavior = behavior,
                          folder = folder,
                          subject_column = subject_column,
                          lesion_threshold = lesion_threshold,
                          mask = pre_mask,
                          verbose = verbose)

  # keep only patients with a lesion, in the same order as the lesion list
  # (otherwise lesion rows and behaviour scores would be misaligned)
  ids <- as.character(behavior[[subject_column]])
  missing_ids <- setdiff(ids, names(lesions))
  if (length(missing_ids) > 0) {
    warning(sprintf('%d patient(s) without a lesion file were excluded: %s',
                    length(missing_ids), paste(missing_ids, collapse = ', ')))
  }
  behavior <- behavior[match(names(lesions), ids), , drop = FALSE]

  #2.  Compute patch-info
  patch_info_list <- compute_patchinfo(lesions, minSubjectsPerVoxel = minSubjectsPerVoxel, verbose = verbose)
  patchinfo <- patch_info_list$patchinfo
  mask <- patch_info_list$mask
    
  #3. Perform the analysis according to the analysis plan
  for (row_num in (1:nrow(analysis_plan))) {
    analysis_record <- check_analysis_record(as.list(analysis_plan[row_num, ]))
    show_info(paste('Performing analysis:', parse_analysis_record(analysis_record)), verbose)
    # check if dependent variables (dv) are provided, if yes, overide them in an analysis record:
    
    if (!is.null(dv)) analysis_record$dv <- dv
    # dv given in the analysis plan as one string: "a;b;c"
    if (length(analysis_record$dv) == 1) {
      analysis_record$dv <- trimws(strsplit(as.character(analysis_record$dv), ';', fixed = TRUE)[[1]])
    }

    # Perform the VLSM analysis (results are saved per outcome inside)
    lsm <- perform_VLSM_analysis(
      patchinfo = patchinfo,
      mask = mask,
      behavior = behavior,
      analysis_record = analysis_record,
      output_dir = output_dir,
      verbose = verbose,
      subject_column = subject_column
    )

    # Create clusters report
  #   cat(sprintf('Computing clusters for single behavior: %s... ',filt.behave[zmp.indx]))
	# report.clusters (zmap = rn(paste0(input.folder,'/',zmp)), conjunction.map = FALSE, z.threshold = zthreshold[zmp.indx], out.fn = paste0(output.folder,filt.behave[zmp.indx],'_clusters.csv'), atlases = atlas.list)

  }
  

}

perform_LSM <- function(behavior,
                        filter_cohort,
                        folder,
                        analysis_plan,
                        output_dir = 'VLSM_results',
                        dv = NULL,
                        subject_column = 'pcode',
                        lesion_threshold = 0,
                        minSubjectsPerVoxel = '10%',
                        pre_mask = NULL,
                        verbose = TRUE)
{
# cohort is a list of fields and conditions for filtering. 
# Every cell in the list corresponds to one cohort. 
# In case more complex conditions are required, use list recursively.
# For example:
# cohort = list(Side = "=='L'", Side = "=='R'") will create two cohorts filtered by Side
# cohort = list(list(FMA = ">= 10", FMA = "<= 45", improve = "==1")) will filter cohort by FMA >= 10, FMA <= 45 and improve == 1
# The condition string could be anything that dplyr::filter can understand.
  require(oro.nifti)
 
    
 # Check if analysis_plan is a data frame, if not check if it is a filename and if yes check it exists and if yes try to read it as csv:
  if (!is.data.frame(analysis_plan)) {
    if (is.character(analysis_plan) && file.exists(analysis_plan)) {
      analysis_plan <- read.csv(analysis_plan, header = TRUE)
    } else {
      stop('analysis_plan must be a data frame or a path to a CSV file.')
    }
  }
    
 # Load behavior:
  behavior <- load_behavior(behavior)
  
  # Check if filter_cohort is a list, if not raise error
  if (!is.list(filter_cohort)) {
    stop('filter_cohort must be a list of conditions for filtering the cohort.')
  }
    else{
      # decode and filter the behavior data frame
      cohorts<- custom_filter(behavior, filter_cohort)
  }
    
  for (i in seq_along(cohorts)) {
       cohort <- cohorts[[i]]
       cohort_name <- stringr::str_replace_all(filter_cohort[[i]]," ","") # remove spaces from the cohort name
       # Create output directory for the cohort:
       folder_name <- sanitize_filename(cohort_name) # sanitize the cohort name to make it a valid folder name      
       check_create_dir(output_dir)
       
       output_path <- file.path(output_dir, folder_name)
      
       check_create_dir(output_path, verbose = verbose)

       cat(sprintf('Performing LSM for cohort %s...\n', cohort_name))

       perform_LSM_for_cohort(behavior = cohort,
                          folder = folder,
                          analysis_plan = analysis_plan,
                          output_dir = output_path,
                          dv = dv,
                          subject_column = subject_column,
                          lesion_threshold = lesion_threshold,
                          minSubjectsPerVoxel = minSubjectsPerVoxel,
                          pre_mask = pre_mask,
                          verbose = verbose)
  }
}

