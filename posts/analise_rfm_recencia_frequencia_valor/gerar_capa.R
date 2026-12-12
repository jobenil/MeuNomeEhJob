suppressMessages({library(ggplot2);library(dplyr)})
circ <- function(x0,y0,r,n=80,from=0,to=2*pi){t<-seq(from,to,length.out=n);data.frame(x=x0+r*cos(t),y=y0+r*sin(t))}
p <- ggplot() + coord_fixed(xlim=c(0,16), ylim=c(0,9), expand=FALSE) + theme_void() +
  theme(plot.background=element_rect(fill="#FBF8F3", colour=NA))
# ---- notas fiscais (esquerda)
nota <- function(x0,y0,w,h,ang){
  zz <- seq(0,w,length.out=11); zy <- rep(c(0,0.15),length.out=11)
  d <- data.frame(x=c(zz, w, 0), y=c(zy, h, h))
  rot <- ang*pi/180
  data.frame(x=x0 + d$x*cos(rot)-d$y*sin(rot), y=y0 + d$x*sin(rot)+d$y*cos(rot))
}
cores_nota <- c("#FFFFFF","#FFFFFF","#FFFFFF")
for(i in 1:3){
  x0 <- c(0.7,1.3,1.9)[i]; y0 <- c(2.3,1.9,1.5)[i]; a <- c(8,0,-7)[i]
  p <- p + geom_polygon(data=nota(x0,y0,2.2,4.6,a), aes(x,y), fill="white", colour="#C9BBA8", linewidth=0.6)
}
# linhas da nota da frente
for(k in 1:7) p <- p + annotate("segment", x=2.2, xend=3.6 - (k%%3)*0.35, y=5.4-k*0.42-(2.2-1.9)*0.12, yend=5.4-k*0.42-(3.6-1.9)*0.12, colour="#D8CFC2", linewidth=1.2)
p <- p + annotate("text", x=2.95, y=5.85, label="CAFÉ DO CERRADO", size=3.2, fontface="bold", colour="#6B4226", angle=-7) +
  annotate("text", x=3.25, y=2.45, label="R$ 189,90", size=4.6, fontface="bold", colour="#6B4226", angle=-7)
# saco de café
p <- p + annotate("polygon", x=c(0.4,1.9,1.75,0.55), y=c(0.5,0.5,2.6,2.6), fill="#8B5A2B") +
  annotate("rect", xmin=0.55, xmax=1.75, ymin=2.6, ymax=2.85, fill="#6B4226") +
  annotate("text", x=1.15, y=1.55, label="CAFÉ", colour="#F3E3C3", fontface="bold", size=4.2)
for(j in 1:3){ g <- circ(1.15, 1.0, 0.09); p <- p + geom_polygon(data=transform(g, x=x+(j-2)*0.3), aes(x,y), fill="#F3E3C3") }
# ---- medidores R F M (centro)
gx <- 7.0; gys <- c(7.0, 4.5, 2.0)
letras <- c("R","F","M"); nomes <- c("Recência","Frequência","Valor (R$)")
pergs <- c("há quanto tempo comprou?","quantas vezes comprou?","quanto gastou?")
agulha <- c(150, 60, 25)
pal5 <- c("#D7263D","#F46036","#F2C14E","#8CB369","#2E8B57")
for(i in 1:3){
  gy <- gys[i]
  p <- p + geom_polygon(data=circ(gx,gy,1.05), aes(x,y), fill="white", colour="#2B3A55", linewidth=1.3)
  for(s in 1:5){
    a1 <- pi - (s-1)*pi/5; a2 <- pi - s*pi/5
    o <- circ(gx,gy-0.2,0.85,30,a2,a1); inn <- circ(gx,gy-0.2,0.55,30,a1,a2)
    p <- p + geom_polygon(data=rbind(o,inn), aes(x,y), fill=pal5[s], colour="white", linewidth=0.6)
  }
  ang <- agulha[i]*pi/180
  p <- p + annotate("segment", x=gx, y=gy-0.2, xend=gx+0.75*cos(ang), yend=gy-0.2+0.75*sin(ang), colour="#2B3A55", linewidth=1.6, lineend="round") +
    geom_polygon(data=circ(gx,gy-0.2,0.1), aes(x,y), fill="#2B3A55") +
    annotate("text", x=gx, y=gy-0.62, label=letras[i], size=6, fontface="bold", colour="#2B3A55") +
    annotate("text", x=gx+1.3, y=gy+0.22, label=nomes[i], hjust=0, size=4.6, fontface="bold", colour="#2B3A55") +
    annotate("text", x=gx+1.3, y=gy-0.22, label=pergs[i], hjust=0, size=3.9, colour="#5A6478")
  p <- p + annotate("curve", x=4.95, y=4.4, xend=gx-1.15, yend=gy, curvature=ifelse(i==1,-0.3,ifelse(i==3,0.3,0)),
                    colour="#C08552", linewidth=1.1, arrow=arrow(length=unit(0.18,"cm"), type="closed"), alpha=0.8)
}
# ---- segmentos (direita)
segs <- data.frame(nome=c("Campeões","Fiéis","Novos","Em risco","Quase dormindo","Perdidos"),
                   cor=c("#2E8B57","#3A6EA5","#2AA6A6","#F46036","#F2C14E","#8C8C8C"),
                   x=c(11.6,14.1,11.6,14.1,11.6,14.1), y=c(7.0,7.0,4.5,4.5,2.0,2.0))
for(i in seq_len(nrow(segs))){
  sx <- segs$x[i]; sy <- segs$y[i]
  p <- p + annotate("rect", xmin=sx-1.1, xmax=sx+1.1, ymin=sy-1.05, ymax=sy+1.05, fill=segs$cor[i], alpha=0.15, colour=segs$cor[i], linewidth=0.8)
  for(k in -1:1){
    p <- p + geom_polygon(data=circ(sx+k*0.55, sy+0.35, 0.16), aes(x,y), fill=segs$cor[i]) +
      geom_polygon(data=circ(sx+k*0.55, sy-0.15, 0.28, 40, 0, pi), aes(x,y), fill=segs$cor[i])
  }
  p <- p + annotate("text", x=sx, y=sy-0.65, label=segs$nome[i], size=4, fontface="bold", colour="#2B3A55")
}
p <- p + annotate("segment", x=9.6, xend=10.3, y=c(7,4.5,2), yend=c(7,4.5,2), colour="#2B3A55", linewidth=1.1,
                  arrow=arrow(length=unit(0.18,"cm"), type="closed"))
p <- p + annotate("text", x=8, y=8.6, label="Do caixa à estratégia: Análise RFM", size=6.5, fontface="bold", colour="#2B3A55")
ggsave("C:/Users/pjobe/OneDrive/Documentos/ScriptsR/Meu Nome e Job/posts/analise_rfm_recencia_frequencia_valor/images/analise_rfm_capa.png", p, width=16, height=9, dpi=110, bg="#FBF8F3")
