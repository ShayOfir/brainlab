# Cluster reports (FSL cluster + atlas intersection)
# Moved from code/brainlab.R (2026-12).


invoke.fsl.cluster <- function (zmap, z.threshold)
{
	#wrapper function getting ready-cluster table from fsl_cluster()
	require(fslr)
	clusters <- list()
	if (all(zmap == 0)) #Empy map
	{
		clusters$tab <- data.frame()
		clusters$img <- zmap
	}
	else
	{
	tmp.zmap <- tmp_nii('zmap')
	wn(zmap, tmp.zmap)

	clust <- fsl_cluster(tmp.zmap,threshold = z.threshold) #fslr package
	tab <- read_cluster_table(clust$outfile) #flsr package
	
	if (dim(tab)[1] <= 15) {
		clusters$tab <- data.frame()
		clusters$img <- zmap
		}
		else {
			clusters$tab <- retrieve.clusters (tab, zmap)
			clusters$img <- rn(clust$oindex)
		}
	}
	return(clusters)
}


report.max.z <- function (atlas, region, cluster, option = 'max')
{
	#browser()
	cluster[atlas$img!=region] <- 0
	out <- list()
	
	if (option == 'min')
		out$Zmax <- min(cluster[cluster>0])
		else
		out$Zmax <- max(cluster)
	pos <- which(cluster == out$Zmax, arr.ind = T)
	
	out$xyz <- mni.coordinates(pos, cluster)
	#out$cluster.size <- sum(cluster == out$Zmax)
	
	return(c(out$Zmax[1], out$xyz[1,]))
	
}


report.clusters <- function (zmap, z.threshold, atlases, conjunction.map = F, out.fn = NULL, option = 'max')
{
	
	require (dplyr)
	if (all(zmap==0))
	{
	
	cat(sprintf('No significant voxels.\n'))
	out <- NULL
	}
	else{
	cat(sprintf('Significant voxels were found.\n'))
	#browser()
	clusters.img <- list() #will contain an image with values corresponding to cluster codes
	if (!(conjunction.map)){
		clusters<- invoke.fsl.cluster(zmap, z.threshold)
		clusters.tab <- clusters$tab
		clusters.img[[1]] <- clusters$img
		zmaps <- list()
		zmaps[[1]] <- zmap
		}
		else
		{
			#browser()
			mx <- max(zmap)
			#Find the codes that exist in zmap
			codes <- rep(0,mx)
			for (j in 1:mx){
				if (sum(zmap[zmap==j])>0)
					{
						codes[j] = 1
					}
				}
			#For each code, threshold the zmap such as zmap==code and then compute clusters
			zmaps <- list()
			clusters.tab <- data.frame()
			for (j in 1:mx){
				if (codes[j]){
					#code exists
					#cut out the cluster with j and binarize it
					zmaps[[j]] <- zmap
					zmaps[[j]][zmap != j] <- 0
					#zmaps[[j]][zmap == j] <- 1
					#browser()
					clusters <- invoke.fsl.cluster(zmaps[[j]], j)
					clusters.tab <- bind_rows(clusters.tab, clusters$tab)
					clusters.img[[j]] <- clusters$img
				}
			}
			
	
		}
		
		#Intersect with atlases
		#browser()	
		grand.tab <- list()
		
		color.index <- 0
		
		cat(sprintf('Generating clusters report by ROIs...\n'))
		for (clst in clusters.img){	
			if (is.null(clst))
				{
					next
				}
			color.index <- color.index + 1
			grand.tab[[color.index]] <- list()
			cluster.codes <- 1:max(clst)
			for (j in cluster.codes){	
				grand.tab[[color.index]][[j]] <- list()	
				#isolate cluster j
				a.clst <- clst
				a.clst[clst != j] <- 0
				a.clst[clst == j] <- 1				
				for (atlas in atlases){
					#cat(sprintf('Computing clusters for atlas %s\n',atlas$name))
					#browser()

					ROIs1 <- report.ROIs(atlas, a.clst) 
					subset.cols <- c("Label","nVoxelsAbove0","Extent.NonZero")
					subset.flag <- TRUE
					for (col.name in subset.cols){
						if (!(col.name %in% names(ROIs1))) subset.flag <- FALSE
					}
					if(subset.flag){
						ROIs2 <- ROIs1 %>% select("Label","nVoxelsAbove0","Extent.NonZero") %>% filter(Label > 0)
					}
					else {
								cat(sprintf(('No significant voxels..., skipping.\n')))
								next
					}

					
					ROIs <- cbind(ROI.name = row.names(ROIs2),ROIs2)
					if (dim(ROIs)[1] > 0){
						ROIs <- ROIs %>% mutate(atlas = atlas$name, cluster.index = j)
						clust.zmap <- zmap
						clust.zmap[!a.clst] <- 0
						clust.zmap[a.clst] <- 1
						Zmax <- matrix(nrow = dim(ROIs)[1], ncol = 5) #Zmax, X, Y, Z, Cluster-Size
						nxt <- 1						
						for (region in ROIs$Label){
								
								zz <- report.max.z(atlas, region, clust.zmap, option = option)
								zz <- c(zz,sum(a.clst))
								Zmax[nxt,] <- zz
								nxt <- nxt + 1

						}
						
						#browser()
						Zmax.df <- as.data.frame(Zmax)
						Zname <- paste0('Z',option)
						names(Zmax.df) <- c(Zname,'X','Y','Z','Cluster.Size')
						ROIs2 <- bind_cols(ROIs, Zmax.df)
						grand.tab[[color.index]][[j]][[atlas$name]] <- ROIs2
					}
				}				
			}
		}
		#browser()
		tab <- data.frame()
		for (tb1 in grand.tab){
			for (tb2 in tb1){
				for (tb3 in tb2){
					if (dim(tb3)[1] > 0){
						tab <- bind_rows(tab, tb3)
					}
				}
			}
		}
		#browser()
		if (length(atlases)==0)
		{
			out <- clusters.tab
		}
		else
		{
			out <- tab
		}
		
		if (!is.null(out.fn))
		{
			write.csv(out,file=out.fn)
		}
		
		}
		
		
	
	return (out)
}

# Ported from C:\Scripts\Docker\Shared\pipeline_cont4mat.r (legacy pipeline):
# parses the table written by fslr::fsl_cluster and converts peak voxels to MNI.
retrieve.clusters <- function (tab, zmap) 
{
 #tab is a table created by read_cluster_table
 require(oro.nifti)
 #1. cut the relevant lines
 max.lines <- dim(tab)[1]
 offset = 16 #For some reason or bug in fslr, this is first line with information
 tab2 <- tab[offset:max.lines,]
 vars.out <- c('Cluster.Index','Max.X','Max.Y','Max.Z','Max.Value','nVoxels')
 #browser()
 nRows <- dim(tab2)[1] #Number of informative lines
 vars.in.names <- c('Cluster.Index','nVoxels','Max.Value','Max.X','Max.Y','Max.Z','COG.X','COG.Y','COG.Z')
 
 names(tab2) <- vars.in.names
 L <- length(vars.out)
 tab.out <- as.data.frame(matrix(nrow = nRows, ncol = L))
 names(tab.out) <- vars.out
 
 for (r in 1:nRows){
		
		tab.out[['Cluster.Index']][r] <- tab2[['Cluster.Index']][r]
		tab.out[['nVoxels']][r] <- tab2[['nVoxels']][r]
		tab.out[['Max.Value']][r] <- tab2[['Max.Value']][r]
		coor <- c(tab2$Max.X[r], tab2$Max.Y[r], tab2$Max.Z[r])
		tcoor <- oro.nifti::translateCoordinate (i = coor, nim = zmap)
		tab.out[['Max.X']][r] <- tcoor[1]
		tab.out[['Max.Y']][r] <- tcoor[2]
		tab.out[['Max.Z']][r] <- tcoor[3]
		
	}
	
	return(tab.out)
}

