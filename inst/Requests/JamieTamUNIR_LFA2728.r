b =lobster.db('process.logs.unfiltered')
bs = subset(b,GRID_NUM %in% 363:368)
aggregate(LICENCE_ID~SYEAR,data=bs,FUN=function(x) length(unique(x)))
t = aggregate(cbind(WEIGHT_KG,NUM_OF_TRAPS)~SYEAR,data=subset(bs,SYEAR>=2008),FUN=sum)

b = ggplot(t,aes(x=SYEAR,y=WEIGHT_KG))+geom_line()
d = ggplot(t,aes(x=SYEAR,y=NUM_OF_TRAPS))+geom_line()
x = ggplot(t,aes(x=SYEAR,y=CPUE))+geom_line()
(b |d)/x
ggLobsterMap('28',addGridLabels = T, addGrids = T)
