# FIN443 - E3 Parte B - Tomas Hallows
# Integra y adapta los lectores y calculos propios de D4, D5 y D6 con asistencia de IA.
# Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
inicio_ejecucion <- proc.time()[3]
options(digits=15, OutDec=".")
args <- commandArgs(trailingOnly=TRUE)
if(length(args)!=3L) stop('Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>')
if(!requireNamespace('data.table',quietly=TRUE)) stop('Instale data.table: install.packages("data.table")')
library(data.table)
setDTthreads(min(4L,getDTthreads()))
datos <- normalizePath(args[1],winslash='/',mustWork=TRUE)
normalizar_rut <- function(x) toupper(gsub('[.[:space:]]','',x))
rut_objetivo <- normalizar_rut(args[2])
rut <- rut_objetivo
dir.create(args[3],recursive=TRUE,showWarnings=FALSE)
salida <- normalizePath(args[3],winslash='/',mustWork=TRUE)
if(tolower(salida)==tolower(datos) || startsWith(tolower(salida),paste0(tolower(datos),'/')))
 stop('Use una carpeta de salida fuera de la carpeta de datos.')
requeridos <- c('maestro_emisores','precios_SCL','precios_NYC','tipo_cambio',
 'eventos_corporativos','salidas_de_bolsa','parametros_riesgo','tasas_mercado',
 'bonos_fondo','parametros_D5','tbill_3m','parametros_D6','carteras_E3')
faltan <- requeridos[!file.exists(file.path(datos,paste0(requeridos,'.csv')))]
if(length(faltan)) stop('Faltan archivos: ',paste(faltan,collapse=', '))
leer <- function(nombre) fread(file.path(datos,paste0(nombre,'.csv')))
guardar <- function(x,file,...) fwrite(x,file.path(salida,file),...)
cart <- leer('carteras_E3')
pesos <- cart[normalizar_rut(cart$rut)==rut_objetivo,.(id,peso)]
if(nrow(pesos)!=20L) stop('El RUT debe tener exactamente 20 emisores en carteras_E3.csv: ',rut)
stopifnot(!anyDuplicated(pesos$id),all(is.finite(pesos$peso)),all(pesos$peso>=0),abs(sum(pesos$peso)-1)<1e-8)
guardar(pesos,'cartera_seleccionada.csv')
cat('RUT:',rut,'| Emisores:',nrow(pesos),'| Suma pesos:',sum(pesos$peso),'\n')
maestro <- leer("maestro_emisores")
maestro[, c("desde", "hasta") := lapply(.SD, as.IDate), .SDcols=c("desde","hasta")]
stopifnot(!anyDuplicated(pesos$id),all(is.finite(pesos$peso)),all(pesos$peso>=0),abs(sum(pesos$peso)-1)<1e-8)
tc <- fread(file.path(datos,"tipo_cambio.csv"), sep=";", dec=",")
tc[, fecha := as.IDate(fecha, "%d-%m-%Y")]
setorder(tc, fecha)
salidas <- leer("salidas_de_bolsa")
if (!is.numeric(salidas$retorno_final))
  salidas[, retorno_final := as.numeric(chartr(",", ".", retorno_final))]
salidas[, ultimo_dia := as.IDate(ultimo_dia)]
eventos <- leer("eventos_corporativos")
eventos[, fecha := as.IDate(fecha)]

# Las vigencias son inclusivas; un ticker puede reutilizarse en otro periodo.
identificar <- function(tabla, mapa) {
  mapa[tabla, on=.(ticker, desde <= fecha, hasta >= fecha), x.id]
}
eventos[, id := identificar(eventos, maestro)]
ev <- eventos[!is.na(id), .(k=prod(valor[tipo=="SPLIT"]),
                            d=sum(valor[tipo=="DIVIDENDO"])), by=.(id,fecha)]

# Cada bolsa se lee una vez. Porciones por emisor mantienen acotadas
# las copias temporales al calcular los retornos y resumir el indice.
procesar_bolsa <- function(mercado) {
  scl <- mercado == "SCL"
  entrada <- file(file.path(datos,paste0("precios_",mercado,".csv")), "r")
  on.exit(close(entrada))
  cabecera <- readLines(entrada,1L)
  mapa <- maestro[bolsa==mercado]
  ids <- sort(unique(mapa$id))
  archivos <- tempfile(pattern=paste0(mercado,"_"),tmpdir=tempdir(),
                       fileext=paste0("_",seq_len(1L+ceiling(length(ids)/64)), ".csv"))
  on.exit(unlink(archivos), add=TRUE)
  filas <- 0L
  dias <- as.IDate(character())
  repeat {
    lineas <- readLines(entrada, n=100000L, warn=FALSE)
    if (!length(lineas)) break
    raw <- fread(text=paste(c(cabecera,lineas),collapse="\n"), drop=4L,
                 sep=if (scl) ";" else ",", dec=if (scl) "," else ".")
    setnames(raw,c("fecha","ticker","precio","version"))
    etiquetas <- unique(raw$fecha)
    fechas <- as.IDate(etiquetas,if (scl) "%d/%m/%Y" else "%Y-%m-%d")
    stopifnot(!anyNA(fechas))
    raw[,fecha:=fechas[match(fecha,etiquetas)]]
    dias <- unique(c(dias,fechas))
    filas <- filas+nrow(raw)
    raw[,id:=identificar(raw,mapa)]
    grupo <- 1L+ceiling(match(raw$id,ids,nomatch=0L)/64)
    for (g in unique(grupo)) fwrite(raw[grupo==g], archivos[g], append=file.exists(archivos[g]))
  }
  partes <- lapply(archivos[file.exists(archivos)], function(archivo) {
    x <- fread(archivo,colClasses=c(id="character",ticker="character"))
    setorder(x,ticker,fecha,-version)
    repite <- duplicated(x,by=c("ticker","fecha"))
    dup <- sum(repite)
    x <- x[!repite & !is.na(id) & nzchar(id)]
    x[,fecha:=as.IDate(fecha)]
    x[salidas, on="id", ultimo := i.ultimo_dia]
    post <- sum(x$fecha > x$ultimo, na.rm=TRUE)
    x <- x[is.na(ultimo) | fecha <= ultimo]
    setorder(x, id, fecha)
    x[, cambio := 1.0]
    if (scl && nrow(x)) {
      idx <- findInterval(x$fecha, tc$fecha)
      stopifnot(all(idx > 0L))
      x[, cambio := tc$clp_por_usd[idx]]
    }
    x[, `:=`(k=1.0, d=0.0)]
    x[ev, on=.(id,fecha), `:=`(k=i.k,d=i.d)]
    x[, anterior_usd := shift(precio/cambio), by=id]
    x <- x[!is.na(anterior_usd)]
    x[, retorno := (precio*k+d)/cambio/anterior_usd-1]
    mercado_dia <- x[, .(suma=sum(retorno), n=.N), by=fecha]
    cartera_dia <- x[pesos, on="id", nomatch=0L][, .(
      rp=sum(peso*retorno),
      sin_split=sum(peso*precio*(1-k)/cambio/anterior_usd),
      sin_div=sum(-peso*d/cambio/anterior_usd)), by=fecha]
    list(m=mercado_dia, p=cartera_dia, post=post, dup=dup)
  })
  duplicados <- sum(vapply(partes,"[[",integer(1),"dup"))
  list(filas=filas, dias=dias, dup=duplicados, partes=partes)
}
bolsas <- lapply(c("SCL","NYC"), procesar_bolsa)
cal <- sort(unique(c(bolsas[[1]]$dias, bolsas[[2]]$dias)))
partes <- c(bolsas[[1]]$partes, bolsas[[2]]$partes)
terminal <- salidas[, .(id, fecha=cal[findInterval(ultimo_dia,cal)+1L], retorno_final)]
terminal <- terminal[!is.na(fecha)]
mt <- terminal[, .(suma=sum(retorno_final), n=.N), by=fecha]
pt <- terminal[pesos,on="id",nomatch=0L][, .(terminal=sum(peso*retorno_final)), by=fecha]
m <- rbindlist(c(lapply(partes, "[[","m"),list(mt)))[, .(rm=sum(suma)/sum(n)), by=fecha]
p <- rbindlist(lapply(partes, "[[","p"))[, lapply(.SD,sum), by=fecha]
serie <- data.table(fecha=cal, rm=0.0, rp=0.0, sin_split=0.0, sin_div=0.0, terminal=0.0)
serie[m,on="fecha",rm:=i.rm]
serie[p,on="fecha",`:=`(rp=i.rp,sin_split=i.sin_split,sin_div=i.sin_div)]
serie[pt,on="fecha",terminal:=i.terminal]
serie[,rp:=rp+terminal]

serie_completa <- copy(serie)
guardar(serie_completa,"retornos_E3.csv")

# D4: toda la muestra desde su propio inicio; niveles y ventana de parametros_riesgo.
calcular_D4 <- function(serie,par_r) {
 serie <- copy(serie[fecha>=as.IDate(par_r$inicio)])
alfa <- par_r$alfa
v <- par_r$ventana
lambda <- par_r$lambda
a <- par_r$garch_alfa
b <- par_r$garch_beta
r <- serie$rp
L <- -r
n <- length(r)
stopifnot(n >= 2*v+1L)
q <- function(x) unname(quantile(x, alfa, type=7))
z <- qnorm(alfa)
sr <- sg <- numeric(n+1L)
sr[v+1L] <- sg[v+1L] <- var(r[seq_len(v)])
omega <- (1-a-b)*sg[v+1L]
for (t in (v+2L):(n+1L)) {
  sr[t] <- lambda*sr[t-1L]+(1-lambda)*r[t-1L]^2
  sg[t] <- omega+a*r[t-1L]^2+b*sg[t-1L]
}
idx <- (v+1L):n
bt <- data.table(fecha=serie$fecha[idx], perdida=L[idx])
ventanas <- t(vapply(idx, function(t) {
  w <- L[(t-v):(t-1L)]
  h <- q(w)
  c(h, mean(w[w>=h]),mean(w)+sd(w)*z)
}, numeric(3)))
bt[, `:=`(var_hist=ventanas[,1], es_hist=ventanas[,2],
         var_normal=ventanas[,3], var_rm=z*sqrt(sr[idx]),
         var_garch=z*sqrt(sg[idx]), var_fhs=NA_real_)]
e <- rep(NA_real_,n)
e[idx] <- ifelse(sr[idx]>0,L[idx]/sqrt(sr[idx]),0)
fhs <- function(t) sqrt(sr[t])*q(e[(t-v):(t-1L)])
fidx <- (2L*v+1L):n
bt[match(fidx,idx),var_fhs:=vapply(fidx,fhs,numeric(1))]
for (modelo in c("hist","normal","rm","garch","fhs")) {
  bt[, (paste0("incumpl_",modelo)) := as.integer(perdida>get(paste0("var_",modelo)))]
}

# Log-verosimilitud binomial con la convencion 0 log 0 = 0.
ll <- function(n0,n1,p) {
  (if (n0) n0*log1p(-p) else 0)+(if (n1) n1*log(p) else 0)
}
ajustada <- function(n0,n1) {
  if (n0+n1==0) return(0)
  ll(n0,n1,n1/(n0+n1))
}
pruebas <- function(h) {
  h <- h[!is.na(h)]
  x <- sum(h)
  T <- length(h)
  uc <- max(0,2*(ajustada(T-x,x)-ll(T-x,x,1-alfa)))
  antes <- head(h,-1)
  despues <- tail(h,-1)
  tr <- table(factor(antes,levels=0:1),factor(despues,levels=0:1))
  ind <- max(0,2*(ajustada(tr[1,1],tr[1,2])+ajustada(tr[2,1],tr[2,2])-
                    ajustada(sum(tr[,1]),sum(tr[,2]))))
  c(uc,pchisq(uc,1,lower.tail=FALSE),ind,pchisq(ind,1,lower.tail=FALSE),
    uc+ind,pchisq(uc+ind,2,lower.tail=FALSE))
}
ph <- pruebas(bt$incumpl_hist)
pr <- pruebas(bt$incumpl_rm)
pg <- pruebas(bt$incumpl_garch)
pf <- pruebas(bt$incumpl_fhs)
h <- q(L)
z2 <- sum(bt[incumpl_hist==1L, perdida/es_hist])/(nrow(bt)*(1-alfa))-1
metricas <- c(VAR_HIST=h,ES_HIST=mean(L[L>=h]),VAR_NORMAL=mean(L)+z*sd(r),
  ES_NORMAL=mean(L)+sd(r)*dnorm(z)/(1-alfa),VAR_RM_SIGUIENTE=z*sqrt(sr[n+1]),
  VAR_GARCH_SIGUIENTE=z*sqrt(sg[n+1]),VAR_FHS_SIGUIENTE=fhs(n+1),
  N_DIAS=n,RET_ACUM=prod(1+r)-1,BT_N_OBS=nrow(bt),BT_INCUMPL_HIST=sum(bt$incumpl_hist),
  BT_INCUMPL_NORMAL=sum(bt$incumpl_normal),BT_INCUMPL_RM=sum(bt$incumpl_rm),
  BT_INCUMPL_GARCH=sum(bt$incumpl_garch),KUPIEC_LR=ph[1],KUPIEC_PVALOR=ph[2],
  CHRIST_LR_IND=ph[3],CHRIST_PVALOR_IND=ph[4],CHRIST_LR_CC=ph[5],CHRIST_PVALOR_CC=ph[6],
  KUPIEC_PVALOR_RM=pr[2],CHRIST_PVALOR_CC_RM=pr[6],KUPIEC_PVALOR_GARCH=pg[2],
  CHRIST_PVALOR_CC_GARCH=pg[6],BT_N_OBS_FHS=length(fidx),BT_INCUMPL_FHS=sum(bt$incumpl_fhs,na.rm=TRUE),
  KUPIEC_PVALOR_FHS=pf[2],ES_BT_Z2=z2,RET_ACUM_MERCADO=prod(1+serie$rm)-1,
  BETA_MERCADO=cov(r,serie$rm)/var(serie$rm),VAR_HIST_ACTIVO=q(serie$rm-r))

 resumen_bt <- rbindlist(lapply(c('hist','normal','rm','garch','fhs'),function(mod) {
  hits<-bt[[paste0('incumpl_',mod)]]; pp<-pruebas(hits)
  usar<-!is.na(hits); pred<-bt[[paste0('var_',mod)]][usar]; loss<-bt$perdida[usar]
  data.table(modelo=mod,n=sum(usar),incumplimientos=sum(hits,na.rm=TRUE),
   p_kupiec=pp[2],p_independencia=pp[4],p_conjunta=pp[6],
   perdida_cuantil=mean((alfa-as.numeric(loss<pred))*(loss-pred)))
 }))
 guardar(data.table(metrica=names(metricas),valor=unname(metricas)),'riesgo_D4.csv')
 guardar(bt,'backtest_D4.csv',na='')
 guardar(resumen_bt,'comparacion_VaR.csv')
 cat('\nBACKTEST VAR D4\n');print(resumen_bt)
 list(metricas=metricas,backtest=resumen_bt)
}

# D5: cuota SIN dividendos; corte e inicio exclusivos de parametros_D5.
calcular_D5 <- function(serie,par_r) {
 corte<-as.IDate(par_r$fecha_valoracion)
 serie<-copy(serie[fecha>=as.IDate(par_r$inicio) & fecha<=corte])
# Cuota sin dividendos y dividendos pagados, en fracciones del patrimonio.
r_precio <- serie$rp + serie$sin_div
dividendos <- -serie$sin_div
n <- length(r_precio)
v <- par_r$ventana
stopifnot(n >= max(v,252), all(is.finite(r_precio)), abs(sum(pesos$peso)-1)<1e-8)
q_div <- log1p(sum(tail(dividendos,252)))
sigma_hist <- sd(tail(r_precio,v))*sqrt(252)
var_objetivo <- var(head(r_precio,v))
a <- par_r$garch_alfa
b <- par_r$garch_beta
omega <- (1-a-b)*var_objetivo
h_garch <- h_ewma <- var_objetivo
for (x in r_precio[seq_len(n-v)+v]) {
  h_garch <- omega + a*x^2 + b*h_garch
  h_ewma <- par_r$lambda*h_ewma+(1-par_r$lambda)*x^2
}
horizonte <- seq_len(par_r$horizonte_dias)-1L
pronostico <- var_objetivo+(h_garch-var_objetivo)*(a+b)^horizonte
sigma_garch <- sqrt(252*mean(pronostico))
sigma_ewma <- sqrt(252*h_ewma)

# Tasas: version antes de estado; las cifras con magnitud > 1 vienen en porcentaje.
tasas_raw <- fread(file.path(datos,"tasas_mercado.csv"),skip="instrumento")
setorder(tasas_raw,instrumento,-version)
tasas_actuales <- unique(tasas_raw,by="instrumento")
tasas_ok <- tasas_actuales[estado=="ok"]
convertir_tasas <- function(tabla, escala=TRUE, unidades=TRUE, convenciones=TRUE) {
  x <- copy(tabla)
  x[, porcentaje := abs(tasa)>1]
  x[, y := tasa]
  if (escala) x[porcentaje==TRUE,y:=y/100]
  x[, m := plazo]
  if (unidades) {
    x[unidad=="dias",m:=plazo/365]
    x[unidad=="meses",m:=plazo/12]
  }
  x[, z := y]
  if (convenciones) {
    x[convencion=="efectiva_anual",z:=log1p(y)]
    x[convencion=="nominal_semestral",z:=2*log1p(y/2)]
  }
  stopifnot(all(is.finite(x$z)),all(x$m>0))
  x
}
tasas <- convertir_tasas(tasas_ok)
f1 <- function(m,tau) {
  x <- m/tau
  respuesta <- rep(1,length(x))
  distinto <- x!=0
  respuesta[distinto] <- -expm1(-x[distinto])/x[distinto]
  respuesta[is.infinite(x) & x>0] <- 0
  respuesta
}
diseno <- function(m,t1,t2) cbind(1,f1(m,t1),f1(m,t1)-exp(-m/t1),f1(m,t2)-exp(-m/t2))
ajustar_curva <- function(x) {
  mejor <- list(sse=Inf)
  for (t1 in seq(0.25,5,0.25)) for (t2 in seq(5.5,20,0.5)) {
    ajuste <- lm.fit(diseno(x$m,t1,t2),x$z)
    sse <- sum(ajuste$residuals^2)
    if (ajuste$rank==4 && sse < mejor$sse) {
      mejor <- list(beta=unname(ajuste$coefficients),t1=t1,t2=t2,sse=sse)
    }
  }
  stopifnot(is.finite(mejor$sse))
  mejor$rmse <- sqrt(mejor$sse/nrow(x))*1e4
  mejor
}
curva <- ajustar_curva(tasas)
z_curva <- function(t,ajuste=curva) as.vector(diseno(t,ajuste$t1,ajuste$t2)%*%ajuste$beta)
S <- par_r$S0
K <- par_r$k_put*S
T <- par_r$T
r <- z_curva(T)

# Black-Scholes-Merton europeo, tasa y dividendo continuos.
bs <- function(S,K,T,r,q,sigma) {
  if (T==0 || sigma==0) {
    sp <- S*exp(-q*T)
    kp <- K*exp(-r*T)
    return(c(put=max(kp-sp,0),call=max(sp-kp,0),
             delta=-exp(-q*T)*(kp>sp),gamma=0,vega=0,prob=as.numeric(kp>sp)))
  }
  d1 <- (log(S/K)+(r-q+sigma^2/2)*T)/(sigma*sqrt(T))
  d2 <- d1-sigma*sqrt(T)
  c(put=K*exp(-r*T)*pnorm(-d2)-S*exp(-q*T)*pnorm(-d1),
    call=S*exp(-q*T)*pnorm(d1)-K*exp(-r*T)*pnorm(d2),
    delta=-exp(-q*T)*pnorm(-d1),
    gamma=exp(-q*T)*dnorm(d1)/(S*sigma*sqrt(T)),
    vega=S*exp(-q*T)*dnorm(d1)*sqrt(T)/100,
    prob=pnorm(-d2))
}
opcion <- bs(S,K,T,r,q_div,sigma_garch)
crr <- function(S,K,T,r,q,sigma,N) {
  if (T==0 || sigma==0) return(unname(bs(S,K,T,r,q,sigma)["put"]))
  dt <- T/N
  u <- exp(sigma*sqrt(dt))
  d <- 1/u
  p <- (exp((r-q)*dt)-d)/(u-d)
  stopifnot(p>=0,p<=1)
  terminal <- S*exp((2*(0:N)-N)*log(u))
  pagos <- pmax(K-terminal,0)
  for (j in N:1) pagos <- exp(-r*dt)*((1-p)*pagos[1:j]+p*pagos[2:(j+1)])
  pagos[1]
}
bin_put <- crr(S,K,T,r,q_div,sigma_garch,par_r$N_binomial)
stopifnot(par_r$n_mc %% 2==0,par_r$n_mc>=4)
set.seed(par_r$semilla_mc)
Z <- rnorm(par_r$n_mc/2)
st_mas <- S*exp((r-q_div-sigma_garch^2/2)*T+sigma_garch*sqrt(T)*Z)
st_menos <- S*exp((r-q_div-sigma_garch^2/2)*T-sigma_garch*sqrt(T)*Z)
pares <- (pmax(K-st_mas,0)+pmax(K-st_menos,0))/2
mc_put <- exp(-r*T)*mean(pares)
mc_se <- exp(-r*T)*sd(pares)/sqrt(length(pares))
paridad <- opcion["call"]-opcion["put"]-(S*exp(-q_div*T)-K*exp(-r*T))
perdida_max <- (S-K+opcion["put"]*exp(r*T))/S
call_collar <- function(k) unname(bs(S,k,T,r,q_div,sigma_garch)["call"]-opcion["put"])
if (call_collar(S)>0) {
  superior <- 2*S
  while (call_collar(superior)>0) superior <- 2*superior
  collar <- uniroot(call_collar,c(S,superior),tol=1e-10)$root
} else {
  collar <- NA_real_
  warning("No existe un collar de costo cero con K_call > S0 para estos parametros.")
}

# Cupones hacia atras desde vencimiento. Ajuste de fin de mes sin fechas imposibles.
bonos <- fread(file.path(datos,"bonos_fondo.csv"))
bonos[,vencimiento:=as.IDate(vencimiento)]
vigentes <- bonos[vencimiento>corte]
fecha_menos_meses <- function(fecha,meses) {
  indice <- as.integer(format(fecha,"%Y"))*12+as.integer(format(fecha,"%m"))-1-meses
  primero <- as.Date(sprintf("%04d-%02d-01",indice%/%12,indice%%12+1))
  siguiente <- as.Date(sprintf("%04d-%02d-01",(indice+1)%/%12,(indice+1)%%12+1))
  primero+pmin(as.integer(format(fecha,"%d")),as.integer(siguiente-primero))-1
}
flujos_bono <- function(fila) {
  venc <- as.Date(fila$vencimiento)
  paso <- 12/fila$frecuencia
  stopifnot(paso==as.integer(paso),paso>0)
  cantidad <- ceiling(as.numeric(venc-as.Date(corte))/365*12/paso)+3L
  fechas <- fecha_menos_meses(venc,(0:cantidad)*paso)
  fechas <- fechas[fechas>corte]
  data.table(bono=fila$bono,fecha=as.IDate(fechas),
             t=as.numeric(fechas-as.Date(corte))/365,
             cf=fila$nominal_usd_mm*fila$cupon_anual_pct/100/fila$frecuencia+
                fila$nominal_usd_mm*(fechas==venc))
}
flujos <- rbindlist(lapply(seq_len(nrow(vigentes)),function(i) flujos_bono(vigentes[i])))
valor_bonos <- function(shock=0,ajuste=curva) sum(flujos$cf*exp(-(z_curva(flujos$t,ajuste)+shock)*flujos$t))
V0 <- valor_bonos()
h <- 1e-4
Vmenos <- valor_bonos(-h)
Vmas <- valor_bonos(h)
duracion <- (Vmenos-Vmas)/(2*V0*h)
convexidad <- (Vmas+Vmenos-2*V0)/(V0*h^2)
dv01 <- (Vmenos-Vmas)/2
shock <- par_r$shock_pb/1e4
cambio_real <- valor_bonos(shock)/V0-1
cambio_duracion <- -duracion*shock
cambio_convexidad <- cambio_duracion+0.5*convexidad*shock^2

resultados <- c(NSS_B0=curva$beta[1],NSS_B1=curva$beta[2],NSS_B2=curva$beta[3],
  NSS_B3=curva$beta[4],NSS_TAU1=curva$t1,NSS_TAU2=curva$t2,NSS_RMSE_PB=curva$rmse,
  R_T=r,N_DIAS_HIST=n,Q_DIVIDENDOS=q_div,SIGMA_HIST=sigma_hist,SIGMA_EWMA=sigma_ewma,
  SIGMA_GARCH_T=sigma_garch,BS_PUT=unname(opcion["put"]),BS_CALL=unname(opcion["call"]),
  PARIDAD=unname(paridad),BIN_PUT=bin_put,MC_PUT=mc_put,MC_SE=mc_se,
  PUT_DELTA=unname(opcion["delta"]),PUT_GAMMA=unname(opcion["gamma"]),
  PUT_VEGA=unname(opcion["vega"]),PROB_EJERCICIO=unname(opcion["prob"]),
  BS_PUT_SIGMA_HIST=unname(bs(S,K,T,r,q_div,sigma_hist)["put"]),
  BS_PUT_SIGMA_EWMA=unname(bs(S,K,T,r,q_div,sigma_ewma)["put"]),
  PERDIDA_MAX_CUBIERTA=unname(perdida_max),COLLAR_K_CALL=collar,N_BONOS_VIGENTES=nrow(vigentes),
  VALOR_BONOS=V0,DURACION_MOD=duracion,CONVEXIDAD=convexidad,DV01=dv01,
  CAMBIO_SHOCK_REAL=cambio_real,CAMBIO_SHOCK_DURACION=cambio_duracion,
  CAMBIO_SHOCK_DUR_CONV=cambio_convexidad)
calidad <- c(FILAS_TASAS=nrow(tasas_raw),FILAS_VERSION_ANTIGUA=nrow(tasas_raw)-nrow(tasas_actuales),
  FILAS_STALE=sum(tasas_actuales$estado!="ok"),TASAS_USADAS=nrow(tasas),
  TASAS_EN_PORCENTAJE=sum(tasas$porcentaje),PLAZOS_EN_DIAS=sum(tasas$unidad=="dias"),
  PLAZOS_EN_MESES=sum(tasas$unidad=="meses"),TASAS_CONTINUAS=sum(tasas$convencion=="continua"),
  TASAS_EFECTIVAS=sum(tasas$convencion=="efectiva_anual"),
  TASAS_NOMINAL_SEMESTRAL=sum(tasas$convencion=="nominal_semestral"),BONOS_VENCIDOS=sum(bonos$vencimiento<=corte))
stopifnot(length(resultados)==35,length(calidad)==11,abs(paridad)<1e-8)
guardar(data.table(metrica=names(resultados),valor=unname(resultados)),"resultados_D5.csv",na="NA")
guardar(data.table(indicador=names(calidad),valor=unname(calidad)),"calidad_tasas.csv")
print(data.table(metrica=names(resultados),valor=unname(resultados)),digits=10)
print(data.table(indicador=names(calidad),valor=unname(calidad)))


 auditoria <- c(COSTO_PUT_FRACCION=unname(opcion['put'])/S,
  PUT_USD_POR_MILLON=unname(opcion['put'])/S*1e6,
  COLLAR_PISO_PERDIDA=(S-K)/S,COLLAR_TECHO_RETORNO=collar/S-1,
  PERDIDA_BONOS_MM=-V0*cambio_real,SHOCK_PB=par_r$shock_pb,
  ERROR_COLLAR=if(is.finite(collar)) call_collar(collar) else NA_real_,
  ERROR_BIN_BS=bin_put-unname(opcion['put']),ERROR_MC_EN_SE=(mc_put-unname(opcion['put']))/mc_se)
 guardar(data.table(metrica=names(auditoria),valor=unname(auditoria)),'apoyo_cobertura.csv')
 guardar(tasas,'tasas_limpias.csv');guardar(flujos,'flujos_bonos.csv')
 cat('\nCOBERTURA Y TASAS\n');print(auditoria)
 list(metricas=resultados,apoyo=auditoria)
}

# D6: muestra y parametros distintos de D4; media cero en las varianzas.
calcular_D6 <- function(serie,par_r) {
 serie<-copy(serie[fecha>=as.IDate(par_r$inicio)])
# TASA: proveedor DATE mes/dia/anio, porcentaje anual; punto significa ausencia.
tb <- fread(file.path(datos,'tbill_3m.csv'),colClasses='character',na.strings=c('','NA','N/A','null','.'))
stopifnot(all(c('DATE','DTB3') %in% names(tb)),nrow(par_r)==1)
tb[, orden_original:=.I]
tb[, fecha:=as.IDate(trimws(DATE),'%m/%d/%Y')]
iso <- grepl('^[0-9]{4}-[0-9]{2}-[0-9]{2}$',tb$DATE)
tb[iso,fecha:=as.IDate(DATE)]
tb[, tasa:=suppressWarnings(as.numeric(trimws(DTB3)))]
tb[!is.finite(tasa),tasa:=NA_real_]
validas <- tb[!is.na(fecha) & !is.na(tasa)]
setorder(validas,fecha,orden_original)
validas <- validas[!duplicated(fecha,fromLast=TRUE)]
stopifnot(nrow(validas)>0)
ii <- findInterval(serie$fecha,validas$fecha)
if(any(ii==0L)) stop('No hay cotizacion Tbill anterior o del mismo dia para una fecha del fondo.')
serie[, `:=`(rf=validas$tasa[ii]/100/252,tbill_pct=validas$tasa[ii])]
is <- serie$fecha<=as.IDate(par_r$fin_estimacion)
n <- sum(is); N <- nrow(serie); oos <- which(!is)
v <- as.integer(par_r$ventana); conf <- par_r$alfa; lambda <- par_r$lambda
stopifnot(n>=3,n>=v,length(oos)>0,all(diff(serie$fecha)>0),v>=2,
          conf>0,conf<1,lambda>0,lambda<1,par_r$garch_alfa_d4>=0,
          par_r$garch_beta_d4>=0,par_r$garch_alfa_d4+par_r$garch_beta_d4<1)
calidad <- data.table(indicador=c('FILAS_TBILL','TBILL_FALTANTES','DIAS_FONDO_SIN_TBILL','RF_PROMEDIO_PCT'),
 valor=c(nrow(tb),sum(is.na(tb$tasa)),sum(!serie$fecha %in% validas$fecha),mean(serie$tbill_pct[is])))
guardar(calidad,'calidad_D6.csv',dec='.')

# HAC: Bartlett, denominador n en autocovarianzas; sandwich sin ajuste de grados.
inferencia <- function(r,rm,rf,L=NULL) {
  e<-r-rf; em<-rm-rf; n<-length(e)
  if(is.null(L)) L<-floor(4*(n/100)^(2/9))
  stopifnot(n>2,L<n,all(is.finite(c(e,em))))
  z<-e-mean(e); V<-sum(z*z)/n
  X<-cbind(1,em); A<-solve(crossprod(X)); co<-as.vector(A%*%crossprod(X,e))
  u<-as.vector(e-X%*%co); xu<-X*u; S<-crossprod(xu)
  if(L>0) for(j in seq_len(L)) {
    w<-1-j/(L+1); a<-(j+1):n; b<-1:(n-j)
    V<-V+2*w*sum(z[a]*z[b])/n
    C<-crossprod(xu[a,,drop=FALSE],xu[b,,drop=FALSE]);S<-S+w*(C+t(C))
  }
  se<-unname(sqrt(diag(A)*sum(u*u)/(n-2))); senw<-unname(sqrt(diag(A%*%S%*%A)))
  c(N_IS=n,MEDIA_EXCESO=mean(e),T_CLASICO=mean(e)/(sd(e)/sqrt(n)),NW_LAGS=L,
    T_NW=mean(e)/sqrt(V/n),ALFA_ANUAL=252*co[1],BETA=co[2],
    T_ALFA_CLASICO=co[1]/se[1],T_ALFA_NW=co[1]/senw[1],T_BETA_NW=co[2]/senw[2])
}
inf <- inferencia(serie$rp[is],serie$rm[is],serie$rf[is])

# VARIANZAS: media cero, s0 DM muestral; h[t] depende de r[t-1], nunca de r[t].
recursion <- function(r,s0,a,b) {
  h<-numeric(length(r)+1L);h[1]<-s0;omega<-(1-a-b)*s0
  for(t in seq_along(r)) h[t+1L]<-omega+a*r[t]^2+b*h[t]
  h
}
logver <- function(r,h) -0.5*sum(log(2*pi)+log(h)+r*r/h)
r <- serie$rp; s0 <- var(r[is]);stopifnot(is.finite(s0),s0>0)
grilla <- expand.grid(beta=(50:98)/100,alfa=(1:30)/100)
grilla <- grilla[grilla$alfa+grilla$beta<0.995,]
grilla <- grilla[order(grilla$alfa,grilla$beta),]
# Vectorizacion por candidatos; recursiones identicas para cada punto de la grilla.
hgrid<-rep(s0,nrow(grilla)); ll<-numeric(nrow(grilla))
omega_grid<-(1-grilla$alfa-grilla$beta)*s0
for(t in seq_len(n)) {
  ll<-ll-0.5*(log(2*pi)+log(hgrid)+r[t]^2/hgrid)
  hgrid<-omega_grid+grilla$alfa*r[t]^2+grilla$beta*hgrid
}
grilla$logver<-ll; best<-which.max(ll)
a<-grilla$alfa[best]; b<-grilla$beta[best]
hg<-recursion(r,s0,a,b)
hd4<-recursion(r,s0,par_r$garch_alfa_d4,par_r$garch_beta_d4)
hrm<-recursion(r,s0,1-lambda,lambda)
hh<-rep(NA_real_,N)
for(t in (v+1L):N) hh[t]<-var(r[(t-v):(t-1L)])
stopifnot(all(hg>0),all(hrm>0),all(hh[oos]>0))
ql <- c(HIST=mean(log(hh[oos])+r[oos]^2/hh[oos]),
        EWMA=mean(log(hrm[oos])+r[oos]^2/hrm[oos]),
        GARCH=mean(log(hg[oos])+r[oos]^2/hg[oos]))

# KUPIEC: convencion 0 log 0 = 0; prueba de frecuencia, no independencia.
kupiec <- function(x,T,p) {
  xlog <- function(n,p) if(n==0) 0 else n*log(p)
  null<-xlog(x,p)+xlog(T-x,1-p)
  libre<-xlog(x,x/T)+xlog(T-x,1-x/T)
  LR<-max(0,-2*(null-libre));pchisq(LR,df=1,lower.tail=FALSE)
}
incumpl <- -r[oos]>qnorm(conf)*sqrt(hg[oos]); x<-sum(incumpl)
resultados <- c(inf,GARCH_ALFA=a,GARCH_BETA=b,GARCH_PERSISTENCIA=a+b,
 GARCH_VIDA_MEDIA=log(.5)/log(a+b),GARCH_LOGVER=ll[best],
 LOGVER_D4=logver(r[is],hd4[seq_len(n)]),LOGVER_RM=logver(r[is],hrm[seq_len(n)]),
 N_OOS=length(oos),QLIKE_HIST=unname(ql[1]),QLIKE_EWMA=unname(ql[2]),QLIKE_GARCH=unname(ql[3]),
 MEJOR_MODELO=unname(which.min(ql)),INCUMPL_GARCH_OOS=x,
 KUPIEC_PVALOR_GARCH_OOS=kupiec(x,length(oos),1-conf),VOL_GARCH_SIGUIENTE=sqrt(252*hg[N+1L]))
stopifnot(length(resultados)==25,all(is.finite(resultados)))
guardar(data.table(metrica=names(resultados),valor=unname(resultados)),'resultados_D6.csv',dec='.')
cat('\nRESULTADOS D6 (fracciones salvo conteos, estadisticos y logverosimilitud)\n')
print(data.table(metrica=names(resultados),valor=unname(resultados)))
cat('\nCALIDAD DEL PROVEEDOR\n');print(calidad)


 evidencia <- c(P_MEDIA_NW=unname(2*pnorm(-abs(inf['T_NW']))),
  P_ALFA_NW=unname(2*pnorm(-abs(inf['T_ALFA_NW']))))
 guardar(data.table(metrica=names(evidencia),valor=unname(evidencia)),'inferencia_apoyo.csv')
 serie[,`:=`(h_hist=hh,h_ewma=hrm[seq_len(N)],h_garch=hg[seq_len(N)],muestra=ifelse(is,'DM','FM'))]
 guardar(serie,'serie_D6.csv');guardar(grilla,'grilla_GARCH.csv')
 cat('\nP-VALORES HAC\n');print(evidencia)
 list(metricas=resultados,apoyo=evidencia)
}

p4<-leer('parametros_riesgo');p5<-leer('parametros_D5');p6<-leer('parametros_D6')
stopifnot(nrow(p4)==1L,nrow(p5)==1L,nrow(p6)==1L)
d4<-calcular_D4(serie_completa,p4)
d5<-calcular_D5(serie_completa,p5)
d6<-calcular_D6(serie_completa,p6)
orden4<-c('N_DIAS','RET_ACUM','VAR_HIST','ES_HIST','VAR_NORMAL','ES_NORMAL',
 'BT_INCUMPL_HIST','KUPIEC_PVALOR','CHRIST_PVALOR_CC','BETA_MERCADO')
orden5<-c('R_T','Q_DIVIDENDOS','SIGMA_HIST','BS_PUT','PUT_DELTA','COLLAR_K_CALL',
 'VALOR_BONOS','DURACION_MOD','CONVEXIDAD','CAMBIO_SHOCK_REAL')
orden6<-c('T_CLASICO','T_NW','ALFA_ANUAL','T_ALFA_NW','GARCH_ALFA','GARCH_BETA',
 'QLIKE_HIST','QLIKE_EWMA','QLIKE_GARCH','MEJOR_MODELO')
valores<-c(d4$metricas[orden4],d5$metricas[orden5],d6$metricas[orden6])
stopifnot(length(valores)==30L,identical(names(valores),c(orden4,orden5,orden6)),all(is.finite(valores)))
resultado<-data.table(metrica=names(valores),valor=unname(valores))
guardar(resultado,'resultados_E3.csv',dec='.')
cat('\nRESULTADOS E3 -',rut,'\n');print(resultado,nrows=30,digits=15)
cat('\nTiempo total:',proc.time()[3]-inicio_ejecucion,'segundos\nSalida:',salida,'\n')
