# Atlases: registry, loading, lateralisation, S-MATT / HCPA CST, ROI reports
# Moved from code/brainlab.R (2026-12).

load.atlas <- function(atlas.name, temp.op="atlas"){
    #load.atlas: Loads atlas
    #Args:
    #  atlas.name: name of atlas
    #  temp.op: template operation (atlas or template)
    #
    #Returns:
    #  atlas: atlas object
    #

    require(oro.nifti)
    atlas <- list()
    fnames <- NULL
    path = atlas.and.templates.folder    
	fnames <- retrieve.atlas.files(atlas.name)
    
    if (!is.null(fnames)){
        atlas$name <- atlas.name
        
       
        atlas$LUT = read.csv(paste0(path,fnames$LUT.file),header = TRUE) 
		if (temp.op == "atlas")
        {
			atlas$template = rn(paste0(path,fnames$template.file))
			atlas$img <- readNIfTI (paste0(path,fnames$image.file),reorient = F)
		}
		else
		{
			atlas$template <- rn(paste0(path,"/scct_stripped.nii")) 
			atlas$img <- readNIfTI (paste0(path,fnames$image.file.for.scct),reorient = F)
		}
    }

    return (atlas)

    
}


retrieve.atlas.files <- function (atlas.name){
    #retrieve.atlas.files: Retrieves atlas files
    #Args:
    #  atlas.name: name of atlas
    #
    #  Returns:
    #  fnames: list of filenames
	require(oro.nifti)
	
	
	path <- atlas.and.templates.folder
	atlas.df <- read.csv (file = paste0(path,'atlas_list.csv'),header = T)
	query <- atlas.df[atlas.df$atlas.name == atlas.name,]
	if (plyr::empty(query)){
		cat(sprintf ("Atlas named %s was not found in atlas lists. Please update ./Templates_Atlases/atlas_list.csv.\n",atlas.name))
		return(list())	
	}
	else
	{
		return (query)
	}
}

atlas_list <- function()
{
    #atlas_list: Lists atlases
    #Args:
    #   void
    #
    #Returns:
    #   list of atlases
	cat(sprintf('\n'))
	path <- atlas.and.templates.folder
	atlas.df <- read.csv (file = paste0(path,'atlas_list.csv'),header = T)
	for (nm in atlas.df$atlas.name){
		cat(sprintf('%s \n',nm))
	}
	return(as.character(atlas.df$atlas.name))
}

report.ROIs <- function (atlas, n.lesion, thres = 0.5, q.thres = NA, out.file){
    # Generate report of extent of involvement of each region of the atlas by the lesion
    # The lesion must mbe normalized first to atlas.img
    require(oro.nifti)

	
    atlas.img <- atlas$img
    atlas.LUT <- atlas$LUT
    
    if (!is.na(q.thres))
        {
            if (q.thres >=0 && q.thres <= 1)
                {thres = as.numeric(quantile(c(n.lesion[n.lesion>0]) > 0,q.thres))}                
        }
    #cat(sprintf("Using threshold = %1.3f",thres))
	
    roi.df = data.frame(index = c(atlas.img[n.lesion > 0]),roi = c(n.lesion[n.lesion>0]))
    #label_sums = ddply(.data=roi.df, .variables =  .(index),.fun =  summarize, sum_roi = sum(roi), sum_roi_thresh =sum(roi.df$roi > thres))
    eval(parse(text=paste0(" label_sums = plyr::ddply(.data=roi.df, .variables =  .(index),.fun =  summarize, nVoxelsAbove0 = sum(roi>0), nVoxelsAboveThres =sum(roi 
           > ",as.character(thres),"))"))) 
    label_sums = merge (label_sums, atlas.LUT, by="index") 
    sums = label_sums
    label_sums$Label <- label_sums$index <- NULL 
    atlas.tab <- as.data.frame(table(c(atlas.img))) #Creates as table with total size (in voxels) for each region
    colnames(atlas.tab) <- c("index","size")    
    region_pct <- merge(sums, atlas.tab, by="index")
    rownames(region_pct) <- sums$Label
    region_pct$Label <- region_pct$index
    
    region_pct$Extent.NonZero <- region_pct$nVoxelsAbove0 * 100 / region_pct$size 
    region_pct$Extent.AboveThres <- region_pct$nVoxelsAboveThres * 100 / region_pct$size

    if (!missing(out.file)){
        write.csv(region_pct,out.file,row.names=TRUE)
    }
	#save(roi.df,file = "debug.RData")
    return(region_pct)

}

load.SMATTS <- function (SMATTS.path, RST_type = c('none','inclusive','exclusive'))
{
	if (length(RST_type) > 1)
  {
    RST_type <- 'none'
    cat(sprintf('Multiple RST_type options provided, using default: %s\n',RST_type))
  }

	SMATTS <- list()
	tracts <- c('M1','S1','PMd','PMv','SMA','preSMA')
	sides <- c('Left','Right')
	for (sid in sides){
		SMATTS[[sid]] <- list()
		for (trct in tracts){
			cat(sprintf('Loading %s-%s...\n',sid,trct))
			fn <- paste0(sid,'-',trct,'-S-MATT')
			SMATTS[[sid]][[trct]] <- rn(paste0(SMATTS.path,'/',fn))
		}
	}
  if (RST_type != 'none')
   {
     cat(sprintf('Loading RST with type = %s...\n',RST_type))
     postfix <- if (RST_type == 'inclusive') '' else 'x'
     for (sid in sides){
       fn <- paste0(sid,'-CRP-RST',postfix)
       SMATTS[[sid]][[paste0('CRST',postfix)]] <- rn(paste0(SMATTS.path,'/',fn))
     }
  }
	
	
	return(SMATTS)
}


SMATTS.to.atlas <- function(SMATTS, side = c('Left','Right')){
	base_atlas <- load.atlas('BNA1mm') # uses the spm152
  # please beware that my 1mm atlses are aligned with spm152 and not with the mni152_T1_1mm template.
  # I do not recall the reason for this, but lesions as well as many atlases were aligned to this template and
  # it really doesn't worth the effort to re-align everything to mni152_T1_1mm.
	def.temp <- base_atlas$template
	sides <- names(SMATTS)
	tracts <- names(SMATTS[[sides[1]]])
	short.sides <- c('L','R')
	atlases <- list()
	sid.index <- 1
  if (!is.null(side)) sides <- side

	for (sid in sides){
		for (trct in tracts){
      if (length(sides) > 1)
			  { 
          a.name <- paste0('SM.',sid,'.',trct) }
      else
        { 
          a.name <- paste0('SM.',trct)
      }
 
			atlases[[a.name]]$name <- a.name
			atlases[[a.name]]$template <- def.temp
      atlases[[a.name]]$img <- SMATTS[[sid]][[trct]]
      atlases[[a.name]]$LUT <- data.frame(index = 1, 
                                          Label = trct,
                                          Side = sid[1],
                                          Label_NoSide = trct)
		}
	}
	return(atlases)
}




lateralize_atlas <- function(atlas_name, side = c('L','R')){
  require(dplyr)

  atlas <- load.atlas(atlas_name)

  if (!(side %in% unique(atlas$LUT$Side)))
  {
    stop(sprintf('Invalid side %s. Valid sides for atlas %s are: %s', side, atlas_name, paste(unique(atlas$LUT$Side), collapse = ', ')))
  }

  # Create a one-sided mask and atlas
  indices <- (atlas$LUT %>% dplyr::filter(Side != side))$index

  img <- atlas$img

  # zero out the non-relevant side:
  img[(atlas$img %in% indices)] <- 0

  # save as an atlas object:
  lat_atlas <- list(name = paste0(atlas$name,'_',side),
              LUT = atlas$LUT %>% filter(Side == side),
              template = atlas$template,
              img = img)

  return(lat_atlas)
}

prepare_atlases_for_LL <- function(){

  atlases <- list()
  sides <- c('L','R')

  for (side in sides){
    atlases[[side]] <- list(
      all = lateralize_atlas("HCPA_CST_all", side),
      radial = lateralize_atlas("HCPA_CST_radial", side),
      grid = lateralize_atlas("HCPA_CST_grid", side)
    )
  }

  return(atlases)
}

