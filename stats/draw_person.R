plot(c(0,101),c(0,101),col=0,axes=FALSE,xlab="",ylab="",xlim=c(0,101),ylim=c(0,101))
for(i in 1:15){
  points(20,20,cex=16-i,col=i,pch=16)
  points(40,20,cex=16-i,col=i,pch=15)
  points(60,20,cex=16-i,col=i,pch=17)
}

a = 4
x = 50
y = 50
gender = "female"

pant =  "navy"
shirt = "green"
skin = "wheat"
hair = "chocolate"
eyes = "blue"

DrawPerson <- function(x,y,gender){
  skin.colors <- c("bisque","wheat","tan","peru","sienna")
  hair.colors <- c("chocolate", "coral","gold","black","firebrick","#C0C0C0")
  eye.colors <- c("thistle","darkgreen","blue",'brown')
  pant.colors <- c("navy","#2F4F4F","#708090","#123ABC")
  dress.colors <- c("#FF1493","#DDA0DD","#FF00FF","#663399","#7FFFD4","#708090")
  top.colors <- c("red","orange","yellow","green","blue")
  a = runif(1,0.5,1.5)
  skin = sample(skin.colors,1)
  hair = sample(hair.colors,1)
  eyes = sample(eye.colors,1)
  pant = sample(pant.colors,1)
  dress = sample(dress.colors,1)
  shirt = sample(top.colors,1)
  if(gender == 0){pant=dress}
  x.leftLeg = x - 0.7*a
  x.rightLeg = x + 0.7*a
  y.feet = y - 6*a
  y.lowerLeg = y  - 5*a
  y.upperLeg = y  - 3*a
  y.hips = y - a
  y.chest = y + 0.5*a
  y.skirt = y - 1.5*a
  x.leftArm = x - 1.9*a
  x.rightArm = x + 1.9*a
  y.arm = y + 1.8*a
  y.lowerArm = y + a
  y.hand = y + 0.2*a
  y.head = y + 5*a
  y.hair = y + 5.25*a
  y.longHair = y + 3*a
  y.collarCover = y + 3.4*a
  y.collar = y + 3.2*a
  y.lip = y + 4.7*a
  y.lipCover = y + 4.9*a
  x.leftEye = x - 0.5*a
  x.rightEye = x + 0.5*a
  y.eyes = y + 5.5*a
  plot(c(0,101),c(0,101),col=0,axes=FALSE,xlab="",ylab="",xlim=c(0,101),ylim=c(0,101))
  points(x.leftLeg,y.feet,cex = a, col = 1, pch = 16)
  points(x.rightLeg,y.feet,cex = a, col = 1, pch = 16)
  points(x.leftLeg,y.lowerLeg,cex = 1.1*a, col = ifelse(gender == 0,skin,pant), pch = 15)
  points(x.rightLeg,y.lowerLeg,cex = 1.1*a, col = ifelse(gender == 0,skin,pant), pch = 15)
  points(x.leftLeg,y.upperLeg,cex = 1.1*a, col = pant, pch = 15)
  points(x.rightLeg,y.upperLeg,cex = 1.1*a, col = pant, pch = 15)
  points(x,y.hair,cex = 2.2*a, col = hair, pch = 16)
  if(gender == 0) {points(x,y.longHair,cex = 2.2*a, col = hair, pch = 15)}
  points(x,y.head,cex = 2*a, col = skin, pch = 16)
  points(x,y.hips,cex=2.4*a,col=pant,pch=15)
  points(x,y.chest,cex=2.4*a,col=shirt,pch=15)
  if(gender == 1){points(x,y.skirt,cex=2.9*a,col=shirt,pch=17)}
  points(x.leftArm,y.hand,cex = 1.2*a, col=skin,pch=16)
  points(x.rightArm,y.hand,cex = 1.2*a, col=skin,pch=16)
  points(x.leftArm,y.arm,cex = 1.25*a, col=shirt,pch=16)
  points(x.rightArm,y.arm,cex = 1.25*a, col=shirt,pch=16)
  points(x.leftArm,y.lowerArm,cex = 1.2*a, col=shirt,pch=15)
  points(x.rightArm,y.lowerArm,cex = 1.2*a, col=shirt,pch=15)
  points(x,y.collar,cex=a,col=1,pch=16)
  points(x,y.collarCover,cex=a,col=skin,pch=16)
  points(x,y.lip,cex=0.7*a,col="red",pch=16)
  points(x,y.lipCover,cex=0.7*a,col=skin,pch=16)
  points(x.leftEye,y.eyes,cex = 0.5*a,col=1,pch=16)
  points(x.leftEye,y.eyes,cex = 0.45*a,col="white",pch=16)
  points(x.leftEye,y.eyes,cex = 0.25*a,col=eyes,pch=16)
  points(x.leftEye,y.eyes,cex = 0.15*a,col=1,pch=16)
  points(x.rightEye,y.eyes,cex = 0.5*a,col=1,pch=16)
  points(x.rightEye,y.eyes,cex = 0.45*a,col="white",pch=16)
  points(x.rightEye,y.eyes,cex = 0.25*a,col=eyes,pch=16)
  points(x.rightEye,y.eyes,cex = 0.15*a,col=1,pch=16)
}

DrawIllustration <- function(term){
  
  if(term == "Population")
    for(i in 1:100){
      DrawPerson(runif(1,0,101),runif(1,0,101),round(runif(1,0,1.9),0))
      par(new=TRUE)
    }
  
}

populate <- function(){
  renderPlot(width=750, height=750,{
    for(i in 1:50){
      DrawPerson(runif(1,0,101),runif(1,0,101),round(runif(1,0,1.9),0))
      par(new=TRUE)
    }
  })
}

DrawIllustration("Population")
