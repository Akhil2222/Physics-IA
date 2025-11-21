library("tidyverse")
library("ggpubr")
library("spectral")
library("readxl")

bodyStyle <- tbody_style(fill="white", linewidth=1, linecolor="black")
headStyle <- colnames_style(fill="#FF6666", linewidth=2, linecolor = "black")

getVel <- function(x){
  use500 <- read_excel("Book1True.xlsx", sheet=x)
  # View(use500)
  graph <- ggplot(data=use500, aes(x=`Time (ms)`, y=`Distance (mm)`)) + geom_point() + theme_bw()
  print(graph)
  dx500 <- use500 %>%
    mutate(`Delta (mm)` = c(0, diff(use500$`Distance (mm)`)/diff(use500$`Time (ms)`))) %>%
    dplyr::lead(n = 2) %>%
    na.omit()

  quarts <- quantile(dx500$`Delta (mm)`, probs = c(0.25, 0.75))
  print(quarts)
  iqr <- quarts[2] - quarts[1]
  print(quarts[2] + iqr)

  # Filtering out outliers
  dx500 <- filter(dx500, dx500$`Delta (mm)` < (iqr * 1.5 + quarts[2]) & dx500$`Delta (mm)` > (quarts[1] - iqr * 1.5))
  # View(dx500)
  dxGraph <- ggplot(data=dx500, aes(x=`Time (ms)`, y=`Delta (mm)`)) + geom_point() + theme_bw()
  print(dxGraph)

  vMax <- filter(dx500, abs(dx500$`Delta (mm)`) > quantile(dx500$`Delta (mm)`, probs=0.99))
  vMax <- mutate(vMax, `Delta (mm)`=abs(`Delta (mm)`))
  print(ggplot(data=vMax, aes(x=`Time (ms)`, y=`Delta (mm)`)) + geom_point() + theme_bw())
  
  v <- mean(vMax$`Delta (mm)`)
  err <- max(abs(vMax$`Delta (mm)` - v))
return (c(v, err))
}
v500 <- getVel(1)
v400 <- getVel(2)
v300 <- getVel(3)
v250 <- getVel(4)
v200 <- getVel(5)
v500
mv2 <- data.frame(
  Mass = c(0.5, 0.4, 0.3, 0.25, 0.2),
  Velocity = c(v500[1], v400[1], v300[1], v250[1], v200[1]),
  Error = c(v500[2], v400[2], v300[2], v250[2], v200[2])
)
View(mv2)
ggplot(mv2, aes(Mass, Velocity)) + geom_point() + labs(title="Velocity Over Mass", caption="Figure 1: Velocity over mass") + xlab("Mass (kg)") + ylab("Velocity (ms⁻¹)") + theme_bw() + theme(plot.caption = element_text(hjust = 0.5), plot.title = element_text(hjust=0.5)) + xlim(0, 0.6) + ylim(0, 1.6)


a <- mv2$Error
mv2$Error <- signif(mv2$Error, -1)
mv2$Mass <- mv2$Mass * 1000
ggtexttable(signif(mv2,3), rows=NULL, cols=c("Mass (g)", "Velocity (ms⁻¹)", "Error"), theme=ttheme(colnames.style = headStyle, tbody.style = bodyStyle))
mv2$Mass <- mv2$Mass/1000
mv2$Error <- a

mv2$Error <- abs(-2 * mv2$Error/mv2$Velocity) * 1/mv2$Velocity^2

mv2$Velocity <- 1/mv2$Velocity^2
mv2$Velocity
pm = c(1, -1)

points <- filter(mv2, Mass == min(Mass) | Mass == max(Mass))
points

s1 <- (diff(points$Velocity) - sum(points$Error))/(diff(points$Mass) + 0.02)
int1 <- ((points$Velocity[1] + points$Error[1]) - (points$Mass[1] - 0.01) * s1)
s2 <- (diff(points$Velocity) + sum(points$Error))/(diff(points$Mass) - 0.02)
int2 <- ((points$Velocity[1] - points$Error[1]) - (points$Mass[1] + 0.01) * s2)
ts <- (diff(points$Velocity))/(diff(points$Mass))
intt <- (points$Velocity[1] - points$Mass[1]*ts)
bs <- line(mv2$Mass, mv2$Velocity)$coefficients[2]
c(s1, int1)
c(s2, int2)
line(mv2$Mass, mv2$Velocity)
data <- c((s1+s2)/2, (s1 - s2)/2)
data[2]/data[1] * 1/data[1]
data

errSlope <- (max(abs(ts - c(s1, s2))))
ts
errSlope
ts + errSlope * pm
# geom_abline(mapping=aes(slope = ts, intercept = intt))
ggplot(mv2, aes(Mass, Velocity)) + geom_point() + geom_smooth(method="lm", se = FALSE, fullrange=TRUE) + geom_errorbar(aes(mv2$Mass, mv2$Velocity), ymin=mv2$Velocity-mv2$Error, ymax=mv2$Velocity+mv2$Error, width = 0.02) + geom_errorbarh(aes(mv2$Mass, mv2$Velocity), xmin = mv2$Mass - 0.01, xmax = mv2$Mass + 0.01, height=2*mv2$Error) + xlim(0, 0.55) + ylim(-1.5, 2) + geom_abline(mapping=aes(slope = s1, intercept = int1)) + geom_abline(mapping=aes(slope = s2, intercept = int2)) + labs(title="Reciprocal of Velocity Squared Over Mass", caption="Figure 2: Linearised Velocity over Mass") + xlab("Mass (kg)") + ylab("Velocity⁻² (m⁻²s²)") + theme_bw() + theme(plot.caption = element_text(hjust = 0.5), plot.title = element_text(hjust=0.5)) 

mv2$Error <- signif(mv2$Error, -1)
mv2$Mass <- mv2$Mass*1000
ggtexttable(signif(mv2,3), rows=NULL, cols=c("Mass (g)", "Velocity⁻² (m⁻²s²)", "Error"), theme=ttheme(colnames.style = headStyle, tbody.style = bodyStyle))

bs
errSlope
keng <- 1/data[1] 
kerr <- (-1 * data[2]/data[1] * 1/data[1])
keng
kerr


# mv2
psi <- cor(mv2$Mass, mv2$Velocity)
psi
psi^2
# 