# Pre-processing: ANALYZE->NIfTI, 8-bit CT, skull stripping, normalisation, healing, flipping, overlap maps
# Moved from code/brainlab.R (2026-12).

analyze2nifti <- function (full.fn, new.full.fn = NA){
    #analyze2nifti: Converts Analyze file into NIfTI file
    #Args:
    #  full.fn: Analyze file (with .hdr extension)
    #  new.full.fn: NIfTI file (optional)
    #Returns:
    #  NIfTI file
    #

    #If new.full.fn is not defined, define it
    if (is.na(new.full.fn)){
        fn <- basename(full.fn)
        path <- dirname(full.fn)
        new.fn <- substr(basename(fn),1,stringr::str_locate(basename(fn),"\\.hdr")-1)
        new.full.fn <- paste0(path,'/',new.fn)        
    }
    
    # Read the Analyze file and flip it
    x <- flp(fslr::fslroi(file = full.fn))
	
	#If depth dimension is too large (e.g. =9 or something), change it into 1.5mm
	if (oro.nifti::pixdim(x)[4] > 1.5)
	{	
		cat(sprintf('Wrong Z pixel dimension (%1.2f), changing into 1.5\n',oro.nifti::pixdim(x)[4]))
		x <- modify.pixel.dim(x = x, index = 3, new.d = 1.5) #Change Z pixel dimension into 1.5   
	}
	
    wn(x, new.full.fn) 
    return(new.full.fn)
}

warp.transform.8bit <- function (folder,fn)
{
	#warp.transform.8bit: transforms a NIfTI brain image from 8-bit. 
    #   The convereted file be saved in the same directory with '.transform' postfix.
    #Args:
    #       folder : path to file
    #       fn : filename of brain image to transform
    #
    #Returns: void
    full.fn <- paste0(folder,'/',fn)
	x <- rn(full.fn);
	y <- transform.8bit(x)
    file_name <- decompose_filename(fn)[1]
	new.fn <- paste0(folder,'/','transform.',file_name)
	wn(y,new.fn)
}

transform.8bit <- function (x)
{
    #transform.8bit: Transforms NIfTI object from 8-bit NIfTI object
    #Args:
    #       x: NifTI object
    #
    #Returns:
    #       new.x : transformed NIfTI object
	sz = dim(x)
	LO = -1000
	dat <- x@.Data
	new.dat <- dat
	new.dat[dat>=50] = new.dat[dat>=50]*0.6
	for (slc in 1:sz[3]){
	cat(sprintf("Slice %d/%d\n",slc,sz[3]))
		for (r in 1:sz[2]){
			
			#first side
			k <- 1
			while (dat[k,r,slc] == 0 && k < sz[1]){
				new.dat[k,r,slc] <- LO
				k <- k + 1
			}
			k <- sz[1]
			while(dat[k,r,slc]==0 && k > 1){
				new.dat[k,r,slc] <-LO
				k <- k - 1
			}
		}
	}
	new.dat = new.dat + 1000
	new.dat[dat >= 250] = 2900
	new.x <- x
	new.x@.Data <- new.dat
	return(new.x)
	
}

warp.deskull.brain <- function (pfolder, fname, ct.op = TRUE, fraq = 0.4)
{
    #warp.deskull.brain: Deskulls brain image
    #Args:
    #       pfolder: path to file
    #       x: NIfTI object
    #       ct.op: TRUE= CT, FALSE = MRI (T1)
    #       fraq: fraction of brain to keep
    #       more.opts: additional options for BET
    #
    #Returns:
    #       y: deskulled NIfTI object
    #
    full.fn <- paste0(pfolder,'/',fname)
    x <- rn(full.fn)
    file_name <- decompose_filename(fname)[1]
    ds.x <- deskull.brain(x, ct.op = ct.op, fraq = fraq)
    new.fn <- paste0(pfolder,'/ds.',file_name)
    wn(ds.x,new.fn)
    return(new.fn)
}   

deskull.brain <- function (x, ct.op = TRUE, fraq = 0.4, more.opts)
{
    #Deskull: Use BET to skull-strip brain.
    #Use:
    #
    #   ds.x <- Deskull(x, ct.op = TRUE)
    #
    # INPUT:
    #        x - NIfTI object, brain with skull
    #        ct.op - TRUE= CT, FALSE = MRI (T1)
    #
    # OUTPUT:
    #         ds.x - NIfTI object, deskulled brain 
    #
    # Recieves 'x' (NIfTI object) and output deskulled NIfTI object
    require(fslr)
    require(oro.nifti)
	

	
    if (ct.op){

        mx = max(x)
        mn = min(x)
        
        
        
        if (mx-mn < 1999){
            cat(sprintf('It seems that image is 8-bit, attempting transformation. If this does not work, try different transform.\n'))
            x <- transform.8bit(x)
            mx = max(x)
            mn = min(x)
        }
        if (mn < -1024){
            x[x < (-1024)] = -1024
            mn = min(x)
        }
        
        range = mx-mn
        cat(sprintf("intensity range: %d\n",round(range)))
        #constants for conversions
        kUDrak = 900 #Uninteresting Dark units
        kIMid = 200 #Interesting Mid units 
        kScaleRatio = 10 #increase dynamic range of interesting voxels by 3
        #convert image
        x = x - mn #translocate so min value is 0
        extra1 = x - kUDrak
        extra1[extra1 <= 0] = 0; #clip dark to 0
        extra9=extra1
        extra9[extra9 > kIMid] = kIMid #clip bright
        extra9 = extra9 * (kScaleRatio - 1) #boost mid range
        #transform image
        #browser()
        x = x + extra1
        x = x + extra9 #dark + bright + boostedMidRange
        x[x>3000] = 100 #Remove bone
        #save to file
        tmp.in <- tmp_nii("bet_in")
        tmp.out <- tmp_nii("bet_out")
        wn(x, tmp.in)
        # run BET
        if (missing(fraq))
          {
            fraq = 0.4
          }
        if (missing(more.opts))
          {
            more.opts = " -v"
          }
        op.str <- paste0(" -f ",fraq," ",more.opts)
        fslbet(infile=tmp.in, outfile = tmp.out, opts=op.str,retimg = FALSE)
        y <- rn(tmp.out)
        unlink(c(tmp.in, tmp.out))
    }
    else
    {
      tmp.in <- tmp_nii("bet_in")
      wn(x, tmp.in)
      if (missing(fraq))
      {
        fraq = 0.5
      }
      if (missing(more.opts)){more.opts = " -v"}
      op.str <- paste0(" -f ",fraq," ",more.opts)
      y = fslbet(tmp.in,betcmd="bet",retimg = T,opts = op.str)
      unlink(tmp.in)
    }

    return(y)
}

warp.norm.brain <- function (patient.folder, p.fname, lesion.fname, file.format = 'nii', atlas.name = 'AAL', is.ct = TRUE, temp.op = 'atlas', heal.op = TRUE, smooth.op = 1.5, deskull=TRUE, fraq = 0.5){
    #load("PipelineData.RData")
    #pd <- pipeline.data

    norm.brain(patient.folder, p.fname, lesion.fname, file.format, atlas.name, is.ct, temp.op, heal.op, smooth.op, deskull, fraq)
}

norm.brain <- function (patient.folder,
                         p.fname, 
                         lesion.fname,
                         file.format = "nii",
                         atlas.name="AAL", 
                         is.ct = TRUE,  
                         temp.op = 'atlas',
                         heal.op = TRUE, 
                         smooth.op = 1.5, 
                         deskull=TRUE, 
                         fraq=0.5, 
                         realign = 'Rigid',
                         reg_method = 'SyN',
                         interim.output = TRUE)
{   
    #Normalize brain image and lesion to template.
    #Args:
    #  patient.folder: path to patient folder
    #  p.fname: brain image filename
    #  lesion.fname: lesion filename
    #  file.format: file format (nii or hdr)
    #  atlas.name: name of atlas
    #  is.ct: TRUE= CT, FALSE = MRI (T1)
    #  temp.op: template operation (atlas or template)
    #  heal.op: TRUE= heal lesion, FALSE = don't heal
    #  smooth.op: smoothing factor
    #  deskull: TRUE= deskull, FALSE = don't deskull
    #  fraq: fraction of brain to keep
    #  realign: pre-alignmemt method (Rigid, Affine of no-prealign)
    #  reg_method: registration method (SyN or Affine)
    #  interim.output: TRUE= save interim output, FALSE = don't save

    p.name <- basename(p.fname)
    x.fname <- paste0(patient.folder,p.fname)
    roi.fname <- paste0(patient.folder,lesion.fname)    
    results.path = paste0(patient.folder);
    atlas <- load.atlas(atlas.name,temp.op)
	temp <- atlas$template
    report.fname <- paste0(results.path,'/',p.name,".",atlas$name,".",temp.op,".csv")
    postfix <- paste0(p.name,".",atlas$name)

    #1. Load files and convert to ANALYZE if needed
    if (tolower(file.format)=="hdr"){ 
		cat(sprintf("Loading ANALYZE files: brain = %s, lesion = %s...\n",x.fname,roi.fname))
		x <- flp(fslr::fslroi (file = x.fname)) #This methods was the only to work. Equivalently, use "crop" tool from 'fsleyes' GUI
		roi <- flp(fslr::fslroi(file = roi.fname))


    }
    else
    {
        cat(sprintf("Loading NIfTI files: brain = %s, lesion = %s...\n",x.fname,roi.fname))
        x <- rn(x = x.fname)
        roi <- rn(x = roi.fname)
    }

    #2. Deskull x
    if (deskull){
        cat(sprintf("Skull stripping...\n"))
        ds.x <- deskull.brain(x, ct.op=is.ct, fraq=fraq, more.opts = "-v")  
		if (interim.output){
            wn(ds.x,paste0(results.path,"/ds.x.",postfix))
        }
    }
    else {
       ds.x <- x

    }

    #3. Register brain image and lesion to template
    #3.a. Realign brain image and lesion
	cat(sprintf('Template chosen: %s\n',temp.op))
	realign.str <- realign
    
    if (tolower(realign)!='none'){
        
        cat(sprintf("Realigning brain and lesion using ANTs %s transformation...\n",realign.str))
        realign <- norm.brain.and.lesion(x = ds.x, template = temp, lesion = roi, out.file = "realigned.ds.x",method = realign.str)        
        if (interim.output){
            wn(realign$n.x,paste0(results.path,"/realign.ds.x.",postfix))
            wn(realign$n.lesion,paste0(results.path,"/realign.lesion.",postfix))
        }
        realign.ds.x <- realign$n.x
        #change the normalized lesion from "continous" to binary (aritfact of transformation):
        realign.lesion <- thres.lesion(realign$n.lesion,0.5)
    }
    else {
       realign.ds.x <- ds.x
       realign.lesion <- roi
       if (heal.op){            
            cat(sprintf("Warning: No pre-alignment was chosen, but healing is ON.\n"))
            cat(sprintf("Make sure that brain image AC-PC line aligned to (0,0,0)!\n"))
            cat(sprintf("Healing of non-aligned images may result in distorted results. Choose either pre-alignment or turn off healing.\n"))
       }
    }
	
    #3.b. Heal the lesion
    if (heal.op){
        cat(sprintf("Healing of lesion = ON...\n"))
        healed.realign.ds.x <- heal.brain(x = realign.ds.x, lesion = realign.lesion, smooth.factor = smooth.op)
		
		if (interim.output){
			wn(healed.realign.ds.x,paste0(results.path,"/heal.realign.ds.x.",postfix))
		}
    }
    else {
        cat(sprintf("Healing of lesion = OFF\n"))
        healed.realign.ds.x <- realign.ds.x #don't heal
    }
    #3.c. registration to template:
    cat(sprintf("Normalizaing brain and lesion using ANTs (method=%s)...\n",reg_method))
    nrm <- norm.brain.and.lesion(x = healed.realign.ds.x, template = temp, lesion = realign.lesion, out.file = "norm", method=reg_method)

    #4. Intersect with atlas
    #cat (sprintf("Calculation extent according to atlas: %s\n", atlas$name))
    #ROIs <- report.ROIs(atlas = atlas, n.lesion = nrm$n.lesion, q.thres = 0.9, out.file = report.fname)
    
    #5. Saving output files
    cat(sprintf("\nSaving results image files...\n"))

    options.df <- data.frame(atlas = atlas$name,
                             temp.op   = temp.op,
                             heal = heal.op,
                             smooth = smooth.op, 
                             deskull = deskull, 
                             fraq = fraq, 
                             pre.alignment = realign,
                             registration = reg_method,
                             interim.output = interim.output)

    write.csv(options.df,paste0(results.path,"/parameters_",postfix,".csv"))	
    wn(temp,paste0(results.path,"/template.",postfix))
    wn(nrm$n.x,paste0(results.path,"/norm.x.",postfix))
    wn(nrm$n.lesion,paste0(results.path,"/norm.lesion.",postfix))   
    cat(sprintf("Done.\n"))
    
    

}

norm.brain.and.lesion <- function(x, template, lesion, out.file, method)
{
    #norm.brain.and.lesion: Normalizes brain image and lesion to template
    #Args:
    #  x: brain image
    #  template: template image
    #  lesion: lesion image
    #  out.file: output file name (prefix, normalized brain image and lesion files)
    #  method: method of transformation (see extrantsr::ants_regwrite documentation for the options)
    #
    # Returns:
    # out: list of normalized brain image and lesion
    #

    require(oro.nifti)
    require(extrantsr)

    tmp.x <- tmp_nii("reg_x")
    tmp.template <- tmp_nii("reg_template")
    out.fname <- tmp_nii(basename(out.file))
    wn(x, tmp.x)
    wn(template, tmp.template)
    out <- list()

    if (!missing(lesion))
    {
        tmp.lesion <- tmp_nii("reg_lesion")
        wn(lesion, tmp.lesion)
        n.lesion.fname = sub("\\.nii\\.gz$", "_lesion.nii.gz", out.fname)
        ants_regwrite(filename=tmp.x, outfile=out.fname, retimg = F,template.file=tmp.template, other.files=tmp.lesion, other.outfiles=n.lesion.fname, typeofTransform = method)
        out$n.lesion <- rn(n.lesion.fname)
        out$n.x <- rn(out.fname)
        unlink(c(tmp.lesion, n.lesion.fname))
    }
    else {
       ants_regwrite(filename=tmp.x, outfile=out.fname, retimg = F,template.file=tmp.template,  typeofTransform = method)
       out$n.x <- rn(out.fname)
       out$n.lesion <- NULL
    }
    unlink(c(tmp.x, tmp.template, out.fname))
    return(out)
}

heal.brain <- function (x, lesion, out.file, smooth.factor = 1.5)
{
    #heal.brain: Heals brain image
    #Args:
    #  x: brain image
    #  lesion: lesion image
    #  out.file: output file name
    #  smooth.factor: smoothing factor (float, default = 1.5)
    #
    #Returns:
    #  healed: healed brain image
    #

    require(oro.nifti)
    require(neurobase)
    require(extrantsr)
    thres = 0.001
    cat(sprintf("Healing lesion with symetrical brain-matter\n"))
    mask = lesion < thres
    mask.flip = flip_img(mask,x=T)
    x.masked = x * mask
    cat(sprintf("Smoothing...\n"))
    if (missing(smooth.factor))
        {
            smooth.factor = 3; #Default
        }
    if (smooth.factor > 0){
            x.sm = smooth_image(x, sigma = smooth.factor, verbose = TRUE)
    }
    else {
       x.sm = x #Don't smooth
    }
    
    patch.origin = (!mask.flip) * x.sm
    patch = flip_img(patch.origin, x= T)
    healed = x.masked + patch
        if (!missing(out.file)){
        writeNIfTI(healed,out.file,gzipped=T)
    }
    return(healed) 
    
}

overlay_lesions <- function (behavior_df, folder, fn_out, subject_column = 'pcode', interim = FALSE, side_column = 'Side', which_side = c('L','R'), threshold = 0.5){
    #overlay_lesions: Overlays brain images
    #Args:
    #  df: data frame
    #  folder: folder
    #  fn_out: output filename
    #  subject_column: subject column
    #  track_lesion: track lesion
    #  side_column: side column
    #  filter_side: filter side
    #
    #Returns:
    #  sum.x: sum of brain images
    #
    df = read.csv(behavior_df, header = TRUE)
    xx <- list()
    
    # Filter subjects by side:
    if (is.null(which_side)){
        which_side <- c('L','R')
    }
    cohort <- df
    if (!(is.null(side_column))){
        cohort <- df[df[[side_column]] %in% which_side,]
    }
    
    cat(sprintf('Lesions folder: %s.\n',folder))
    # Load images:
    images <- paste0(cohort[[subject_column]],'.nii.gz')

    for (img in images){
        cat(sprintf('Overlaying %s...\n',img))
        xx[[img]] <- rn(paste0(folder,"/",img))
        xx[[img]] <- thres.lesion(xx[[img]], threshold)
    }

    # Sum images:
    sum.x <- xx[[1]]
    for (k in 2:length(xx)){
		sum.x <- sum.x + xx[[k]]
		if (interim){
			wn(x = sum.x, nam = paste0(fn_out,cohort[[subject_column]][k])) #This command is used for tracking the overlay, so one can identify images with wrong side labels
		}
    }

    wn(x = sum.x, nam = fn_out)
	wn(x = sum.x / length(xx), nam = paste0(fn_out,'_avg'))

	return(sum.x)
    
    
}

flip_lesions <- function(behavior_fn, folder, subject_column = 'pcode', side_column = 'Side', dest_folder, flip_to = 'L')
{
	#Flip lesions to one side to enable flip-analysis
	#This practice may be controversial, but sometimes we don't have a choice
	
	#1. Load data-frame of patients names and their sides

	cohort <- read.csv(behavior_fn , header = T)
	for (p in 1:nrow(cohort))
	{
			fn <- paste0(folder,'/' ,cohort[[subject_column]][p], '.nii.gz') #We assume that files are .nii.gz files
			if (file.exists(fn))
			{
				out.fn <- paste0(dest_folder, '/', cohort[[subject_column]][p])
				if (!file.exists(dest_folder)) dir.create(dest_folder)
				if (cohort[[side_column]][p] != flip_to) #flip is required
					{
						cat(sprintf('Patient %s: flipped (side = %s)\n',cohort[[subject_column]][p],cohort[[side_column]][p]))
						lesion <- rn(fn) #Load lesion file
						flip.lesion <- flp(lesion)					
						wn(flip.lesion, out.fn)
					}
					else
					{
						cat(sprintf('Patient %s: no need to flip (side = %s), copying only...\n',cohort[[subject_column]][p],cohort[[side_column]][p]))
						file.copy(fn, paste0(out.fn, '.nii.gz'), overwrite = TRUE)
						
					}
			}
			else
			{
				cat(sprintf('Lesion file for patient %s was not found!\n',cohort[[subject_column]][p]))
			}
	}
		
}

