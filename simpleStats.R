dt1 <- fread("Galaxy1126-dataMatrix.tsv")
dt2 <- fread("Galaxy1138-SampleMetadata.tsv")
dt3 <- fread("Galaxy1138-variableMetadata.tsv")

dtstack <- melt(dt1, id=c("name"))
GroupID <- unique(dtstack[,variable])

# set threshold
threshold <- 5000

# number of peaks with intensity > threshold
dtstackfiltered <- dtstack[value>threshold,]
peaknumber <- dtstackfiltered[, .('Number of rows' = .N), by = variable]
plot_ly(x=peaknumber[,variable], y=peaknumber[,`Number of rows`], type="bar")

 # sum of intensities > threshold in each sample


# distribution of intensities along retention times


# distribution of intensities along m/z