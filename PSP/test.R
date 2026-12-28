graphics.off()

HIC<-HairEyeColor
color = colors()
data1 = HIC[,1,1]
data2 = HIC[,1,]
data3 = t(data2)

col1 = c("black", "brown", "red", "lightyellow")

barplot(data1, col =  col1, main = "Hair color of men with brown eyes", col.main = color[55], 
        density = 20, angle = 60, border = color[55], space = 0.5, width = 4, ylim = c(0,25),
        horiz = T, las = 1)

# barplot(data2, col = col1)
# barplot(data3, col = col1[2:3])
# barplot(data2, 
#         col = col1,
#         legend.text = TRUE,
#         args.legend = list(x = "topleft"),
#         ylim = c(0,150),
#         main = "Hair color for people with brown eyes",
#         xlab = "Gender", 
#         ylab = "Number of people")

barplot(data2,
        col = col1,
        ylim = c(0,150),
        main = "Hair color for people with brown eyes",
        xlab = "Gender",
        ylab = "Number of people")
legend("topleft", 
       legend = rownames(data2), 
       fill = col1, 
       title = "Hair color", 
       bty = "n", 
       cex = 1)

barplot(data2, col = col1, beside = T) 

pie(data1, 
    col = col1, 
    main = "Hair color of brown eyed men", 
    clockwise = F, 
    density = 30, angle = 30,
    radius = 1, 
    border = "darkred", lwd = 3,
    edges = 15)

mosaicplot(data2, 
           col = col1[2:3], 
           main = "Hair color for people with brown eyes by gender",
           xlab = "Hair color", ylab = "Gender")

pairs(iris[,1:4],col=color[as.numeric(iris[,5])+30],pch=as.numeric(iris[,5]))

sw = iris$Sepal.Width

par(mfrow = c(2,2))
hist(sw, col = color[26:31], density = 30, angle = 30, main = "Sepal width",
     xlab = NULL, 
     probability = TRUE)
hist(sw, col = color[36:41], density = 50, angle = 130, main = "Sepal width",
     xlab = NULL, 
     probability = TRUE)
hist(sw, col = color[16:21], density = 10, angle = 180, main = "Sepal width",
     xlab = NULL, 
     probability = TRUE)
hist(sw, col = color[10:12], density = 50, angle = 130, main = "Sepal width",
     xlab = NULL, 
     probability = TRUE)

