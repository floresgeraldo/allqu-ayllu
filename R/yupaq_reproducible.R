# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Cálculos, figuras y exportadores compartidos de Yupaq.
yupaq_semilla <- function(semilla, codigo) {
  withr::with_seed(semilla, codigo, .rng_kind = "Mersenne-Twister",
                   .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection")
}

yupaq_tema_grafico <- function(base_size=13) {
  ggplot2::theme_minimal(base_size=base_size) +
    ggplot2::theme(
      plot.title=ggplot2::element_text(face="bold",color="#203F59"),
      plot.subtitle=ggplot2::element_text(color="#5f6f78"),
      axis.title=ggplot2::element_text(face="bold",color="#203F59"),
      panel.grid.minor=ggplot2::element_blank(),
      legend.position="bottom"
    )
}

yupaq_calcular_afc <- function(d, m) {
  if(any(!nzchar(trimws(m$Dimension)))) { return(list(error="Este instrumento no tiene una estructura dimensional declarada. Use AFE o vuelva a Allqucha para definir la estructura teórica.")) }
  if(!requireNamespace("lavaan",quietly=TRUE)){return(list(error="Instale el paquete lavaan para ejecutar AFC."))}
  dims<-unique(m$Dimension)
  modelo<-paste(vapply(dims,function(di) paste0(make.names(di)," =~ ",paste(make.names(m$Item[m$Dimension==di]),collapse=" + ")),character(1)),collapse="\n")
  names(d)<-make.names(names(d)); vars<-unique(make.names(m$Item)); x<-d[,vars,drop=FALSE]
  ordinales <- unique(make.names(m$Item[m$Tipo_medicion == "Ordinal"]))
  if(length(ordinales)) fit<-tryCatch(lavaan::cfa(modelo,data=x,ordered=intersect(ordinales,names(x)),estimator="WLSMV",std.lv=TRUE),error=function(e) e)
  else fit<-tryCatch(lavaan::cfa(modelo,data=x,missing="fiml",estimator="MLR",std.lv=TRUE),error=function(e) e)
  if(inherits(fit,"error")){return(list(error=conditionMessage(fit)))}
  fm<-lavaan::fitMeasures(fit,c("chisq.scaled","df.scaled","pvalue.scaled","cfi.robust","tli.robust","rmsea.robust","srmr","aic","bic"))
  pe_all<-lavaan::parameterEstimates(fit,standardized=TRUE)
  pe<-pe_all[pe_all$op=="=~",c("lhs","rhs","est","se","pvalue","std.all")]
  cor_lat<-pe_all[pe_all$op=="~~" & pe_all$lhs!=pe_all$rhs & pe_all$lhs %in% unique(pe$lhs) & pe_all$rhs %in% unique(pe$lhs),c("lhs","rhs","std.all"),drop=FALSE]
  list(error=NULL,fit=fm,cargas=pe,cor_latentes=cor_lat,modelo=modelo,mapa=as.data.frame(m,check.names=FALSE),datos=x,ordinales=intersect(ordinales,names(x)))
}

yupaq_calcular_validez <- function(r) {
  cargas <- r$cargas
  factores <- unique(cargas$lhs)
  dims_originales <- unique(r$mapa$Dimension)
  etiquetas_factor <- stats::setNames(dims_originales, make.names(dims_originales))
  filas <- lapply(factores, function(f) {
    lam <- cargas$std.all[cargas$lhs == f]
    lam <- lam[is.finite(lam)]
    if (!length(lam)) return(NULL)
    ave <- mean(lam^2)
    err <- pmax(0, 1 - lam^2)
    cr <- (sum(lam)^2) / ((sum(lam)^2) + sum(err))
    data.frame(
      Clave = f, Factor = if(f %in% names(etiquetas_factor)) unname(etiquetas_factor[f]) else f, Items = length(lam), AVE = ave, CR = cr,
      Lectura_referencia = ifelse(ave >= .50 && cr >= .70, "Alcanza ambos puntos de referencia descriptivos", ifelse(ave >= .50 || cr >= .70, "Alcanza uno de los dos puntos de referencia", "No alcanza estos puntos de referencia; requiere revisión contextual")),
      stringsAsFactors = FALSE
    )
  })
  conv <- do.call(rbind, Filter(Negate(is.null), filas))
  corlat <- r$cor_latentes
  disc <- data.frame()
  if (!is.null(corlat) && nrow(corlat) && nrow(conv) >= 2) {
    disc <- do.call(rbind, lapply(seq_len(nrow(corlat)), function(i) {
      f1 <- corlat$lhs[i]; f2 <- corlat$rhs[i]; rr <- corlat$std.all[i]
      a1 <- conv$AVE[match(f1, conv$Clave)]; a2 <- conv$AVE[match(f2, conv$Clave)]
      lab1 <- conv$Factor[match(f1, conv$Clave)]; lab2 <- conv$Factor[match(f2, conv$Clave)]
      ok <- is.finite(rr) && is.finite(a1) && is.finite(a2) && sqrt(a1) > abs(rr) && sqrt(a2) > abs(rr)
      data.frame(Factor_1=lab1, Factor_2=lab2, Correlacion_latente=rr,
                 Raiz_AVE_1=sqrt(a1), Raiz_AVE_2=sqrt(a2),
                 Criterio_Fornell_Larcker=ifelse(ok,"Compatible","Revisar"), stringsAsFactors=FALSE)
    }))
  }
  list(convergente=conv, discriminante=disc, mapa=r$mapa, modelo=r$modelo, datos=r$datos, ordinales=r$ordinales %||% character(0))
}

yupaq_calcular_invar <- function(d, m, modelo, grupo) {
  names(d)<-make.names(names(d)); g<-make.names(grupo)
  vars<-unique(make.names(m$Item)); ord<-unique(make.names(m$Item[m$Tipo_medicion=="Ordinal"])); ord<-intersect(ord,vars)
  keep<-unique(c(vars,g)); x<-d[,keep,drop=FALSE]; x[[g]]<-droplevels(factor(x[[g]]))
  nt<-table(x[[g]],useNA="no")
  if (length(nt) < 2L) return(list(error = "La variable de agrupación necesita al menos dos categorías."))
  if (any(nt < 20L)) return(list(error = "Cada grupo necesita al menos 20 casos para intentar esta comparación."))

  # Diagnóstico previo de representación por grupo. No sustituye una evaluación de potencia.
  diag_grupos <- data.frame(Grupo=names(nt), N=as.integer(nt), stringsAsFactors=FALSE)
  diag_grupos$Estado <- ifelse(diag_grupos$N>=100,"100 o más casos",ifelse(diag_grupos$N>=50,"50 a 99 casos","Menos de 50 casos: revise estabilidad y representación"))
  diag_categorias <- data.frame()
  if(length(ord)) {
    filas_cat <- list()
    for(v in ord) {
      for(gr in levels(x[[g]])) {
        z <- x[x[[g]]==gr, v, drop=TRUE]
        tt <- table(z, useNA="no")
        if(length(tt)) filas_cat[[length(filas_cat)+1]] <- data.frame(Item=v,Grupo=gr,Categorias_observadas=length(tt),Frecuencia_minima=min(tt),stringsAsFactors=FALSE)
      }
    }
    if(length(filas_cat)) diag_categorias <- do.call(rbind,filas_cat)
    if(nrow(diag_categorias) && any(diag_categorias$Categorias_observadas<2)) {
      return(list(error="Hay al menos un ítem ordinal sin dos categorías observadas dentro de algún grupo. No es seguro estimar la invariancia con esa distribución."))
    }
  }

  ajustar <- function(equal=character()) {
    args<-list(model=modelo,data=x,group=g,std.lv=TRUE,group.equal=equal)
    if(length(ord)){args$ordered<-ord;args$estimator<-"WLSMV";args$parameterization<-"theta"} else {args$missing<-"fiml";args$estimator<-"MLR"}
    tryCatch(do.call(lavaan::cfa,args),error=function(e)e)
  }

  if(length(ord)) {
    # En indicadores ordinales se prueban primero los umbrales y después las cargas,
    # evitando trasladar mecánicamente las etiquetas métrica/escalar del caso continuo.
    fits<-list(
      Configural=ajustar(character()),
      Umbrales=ajustar("thresholds"),
      `Cargas + umbrales`=ajustar(c("loadings","thresholds"))
    )
  } else {
    fits<-list(
      Configural=ajustar(character()),
      Métrica=ajustar("loadings"),
      Escalar=ajustar(c("loadings","intercepts"))
    )
  }
  err<-vapply(fits,inherits,logical(1),what="error")
  if(any(err)){return(list(error=paste(names(fits)[err],vapply(fits[err],conditionMessage,character(1)),collapse="; ")))}
  convergio<-vapply(fits,function(f) tryCatch(isTRUE(lavaan::lavInspect(f,"converged")),error=function(e)FALSE),logical(1))
  if(any(!convergio)){return(list(error=paste("No convergió el modelo",paste(names(fits)[!convergio],collapse=", "),". Revise tamaño de grupos, categorías y especificación factorial.")))}
  pick<-function(fm,keys){ z<-fm[intersect(keys,names(fm))]; z<-z[is.finite(z)]; if(length(z)) unname(z[1]) else NA_real_ }
  filas<-lapply(names(fits),function(nm){ fm<-lavaan::fitMeasures(fits[[nm]]); data.frame(Modelo=nm,CFI=pick(fm,c("cfi.robust","cfi.scaled","cfi")),RMSEA=pick(fm,c("rmsea.robust","rmsea.scaled","rmsea")),SRMR=pick(fm,c("srmr")),stringsAsFactors=FALSE) })
  tab<-do.call(rbind,filas); tab$Delta_CFI<-c(NA,diff(tab$CFI)); tab$Delta_RMSEA<-c(NA,diff(tab$RMSEA)); tab$Lectura_cambio_ajuste<-c("Modelo de referencia",vapply(2:nrow(tab),function(i) if(is.finite(tab$Delta_CFI[i])&&is.finite(tab$Delta_RMSEA[i])&&tab$Delta_CFI[i]>=-.010&&tab$Delta_RMSEA[i]<=.015) "Dentro de referencias prácticas" else "Revisar cambio de ajuste",character(1)))
  list(error=NULL,tabla=tab,grupo=grupo,n_grupos=diag_grupos,diag_categorias=diag_categorias,ordinal=length(ord)>0,modelo=modelo,mapa=m,datos=x,ordinales=ord)
}

yupaq_calcular_conf <- function(d, m) {
  out<-list(); diag<-list(); idx<-1
  for(di in unique(m$Dimension)){
    vars<-m$Item[m$Dimension==di]; vars<-vars[vars%in%names(d)]; if(length(vars)<2) next
    x<-d[,vars,drop=FALSE]; a<-alpha_manual(x); om<-NA_real_
    if(requireNamespace("psych",quietly=TRUE)) om<-tryCatch(suppressWarnings(yupaq_semilla(11224L, psych::omega(as.data.frame(lapply(x,num)),plot=FALSE)$omega.tot)),error=function(e)NA_real_)
    out[[idx]]<-data.frame(Nivel="Dimensión",Escala=di,Items=length(vars),Alfa=a,Omega=om,Interpretacion=interpretar_coef(a),stringsAsFactors=FALSE)
    xa<-as.data.frame(lapply(x,num)); sc<-rowMeans(xa,na.rm=TRUE)
    rdrop<-vapply(seq_along(vars),function(j) suppressWarnings(cor(xa[[j]],rowMeans(xa[-j],na.rm=TRUE),use="pairwise.complete.obs")),numeric(1))
    diag[[di]]<-data.frame(Item=vars,Correlacion_item_resto=rdrop,Posible_inverso = rdrop < -.10,stringsAsFactors=FALSE)
    idx<-idx+1
  }
  vars<-unique(m$Item); vars<-vars[vars%in%names(d)]; if(length(vars)>=2){ a<-alpha_manual(d[,vars,drop=FALSE]); om<-NA_real_; if(requireNamespace("psych",quietly=TRUE)) om<-tryCatch(suppressWarnings(yupaq_semilla(11224L, psych::omega(as.data.frame(lapply(d[,vars,drop=FALSE],num)),plot=FALSE)$omega.tot)),error=function(e)NA_real_); out[[idx]]<-data.frame(Nivel="Constructo completo",Escala="Total",Items=length(vars),Alfa=a,Omega=om,Interpretacion=interpretar_coef(a),stringsAsFactors=FALSE); xa<-as.data.frame(lapply(d[,vars,drop=FALSE],num)); rdrop<-vapply(seq_along(vars),function(j) suppressWarnings(cor(xa[[j]],rowMeans(xa[-j],na.rm=TRUE),use="pairwise.complete.obs")),numeric(1)); diag[["Constructo completo"]]<-data.frame(Item=vars,Correlacion_item_resto=rdrop,Posible_inverso = rdrop < -.10,stringsAsFactors=FALSE) }
  list(tabla=do.call(rbind,out),diag=diag,mapa=as.data.frame(m,check.names=FALSE),datos=d[,vars,drop=FALSE])
}

yupaq_calcular_paralelo <- function(d, vars) {
  x <- as.data.frame(lapply(d[, vars, drop = FALSE], num))
  x <- x[stats::complete.cases(x), , drop = FALSE]
  if (nrow(x) < 10L) stop("Se necesitan como mínimo 10 casos completos.")
  withr::local_options(list(mc.cores = 1L))
  pa <- yupaq_semilla(2026L, psych::fa.parallel(x, fa = "fa", fm = "minres", plot = FALSE, n.iter = 50))
  sugerido <- pa$nfact
  if (is.null(sugerido) || !is.finite(sugerido)) sugerido <- 1L
  list(n_factores = as.integer(sugerido), n = nrow(x), vars = vars,
       fa_values = pa$fa.values %||% numeric(), fa_sim = pa$fa.sim %||% numeric())
}

yupaq_calcular_afe <- function(d, cfg) {
  x <- as.data.frame(lapply(d[cfg$items], num))
  x <- x[complete.cases(x), , drop = FALSE]
  kmo <- tryCatch(psych::KMO(cor(x))$MSA, error = function(e) NA_real_)
  bart <- tryCatch(psych::cortest.bartlett(cor(x), n = nrow(x)), error = function(e) NULL)
  fit <- yupaq_semilla(11225L, psych::fa(x, nfactors = cfg$n_factores, rotate = cfg$rotacion, fm = "minres"))
  list(kmo = kmo, bart = bart, fit = fit, n = nrow(x), vars = cfg$items,
       n_factores = cfg$n_factores, rotacion = cfg$rotacion, datos = x)
}

yupaq_figura_afe <- function(r) {
  L<-as.data.frame(unclass(r$fit$loadings)); L$Item<-rownames(L)
  factores<-setdiff(names(L),"Item")
  largo<-do.call(rbind,lapply(factores,function(f)data.frame(Item=L$Item,Factor=f,Carga=L[[f]],stringsAsFactors=FALSE)))
  largo$Item<-factor(largo$Item,levels=rev(L$Item))
  ggplot2::ggplot(largo,ggplot2::aes(x=Factor,y=Item,fill=Carga)) +
    ggplot2::geom_tile(color="white",linewidth=.6) +
    ggplot2::geom_text(ggplot2::aes(label=sprintf("%.2f",Carga),colour=abs(Carga)>.50),fontface="bold",size=3.8) +
    ggplot2::scale_colour_manual(values=c(`TRUE`="white",`FALSE`="#203F59"),guide="none") +
    ggplot2::scale_fill_gradient2(low="#203F59",mid="#F7FAFC",high="#147D6B",midpoint=0,limits=c(-max(1,max(abs(largo$Carga),na.rm=TRUE)),max(1,max(abs(largo$Carga),na.rm=TRUE)))) +
    ggplot2::labs(title="Mapa de cargas factoriales",subtitle="La figura ayuda a reconocer cargas principales, secundarias y factores poco definidos",x=NULL,y=NULL,fill="Carga") + yupaq_tema_grafico()
}

yupaq_figura_paralelo <- function(pa) {
  obs<-as.numeric(pa$fa_values); sim<-as.numeric(pa$fa_sim); k<-max(length(obs),length(sim));
  df<-data.frame(Componente=seq_len(k),Observado=c(obs,rep(NA_real_,k-length(obs))),Simulado=c(sim,rep(NA_real_,k-length(sim))))
  largo<-rbind(data.frame(Componente=df$Componente,Valor=df$Observado,Serie="Datos observados"),data.frame(Componente=df$Componente,Valor=df$Simulado,Serie="Referencia simulada"))
  largo<-largo[is.finite(largo$Valor),,drop=FALSE]
  ggplot2::ggplot(largo,ggplot2::aes(x=Componente,y=Valor,linetype=Serie,shape=Serie,color=Serie)) + ggplot2::geom_line(linewidth=1) + ggplot2::geom_point(size=2.2) +
    ggplot2::scale_color_manual(values=c("Datos observados"="#203F59","Referencia simulada"="#20B89A")) +
    ggplot2::labs(title="Análisis paralelo",subtitle=paste0("Sugerencia inicial: ",pa$n_factores," factor(es); la decisión final requiere teoría e interpretabilidad"),x="Factor",y="Valor propio",color=NULL,linetype=NULL,shape=NULL) + yupaq_tema_grafico()
}

yupaq_figura_afc <- function(r) {
  d<-r$cargas; d$Factor<-d$lhs; d$Item<-d$rhs; d$Carga<-d$std.all; d$Item<-factor(d$Item,levels=rev(unique(d$Item)))
  ggplot2::ggplot(d,ggplot2::aes(x=Carga,y=Item)) + ggplot2::geom_vline(xintercept=0,color="#d9e3e8") + ggplot2::geom_segment(ggplot2::aes(x=0,xend=Carga,y=Item,yend=Item),linewidth=.8,color="#6FA0B8") + ggplot2::geom_point(size=3,color="#147D6B") + ggplot2::facet_wrap(~Factor,scales="free_y") + ggplot2::labs(title="Cargas estandarizadas del AFC",subtitle="Interprete las cargas junto con ajuste global, residuos, teoría y calidad de medición",x="Carga completamente estandarizada",y=NULL) + yupaq_tema_grafico()
}

yupaq_figura_conf <- function(r, escala) {
  d <- r$diag[[escala]]
  d$Item <- factor(d$Item, levels = rev(d$Item))
  ggplot2::ggplot(d,ggplot2::aes(x=Correlacion_item_resto,y=Item)) + ggplot2::geom_vline(xintercept=0,linetype=2,color="#203F59") + ggplot2::geom_segment(ggplot2::aes(x=0,xend=Correlacion_item_resto,y=Item,yend=Item),color="#6FA0B8",linewidth=.8) + ggplot2::geom_point(ggplot2::aes(shape=Posible_inverso),size=3,color="#147D6B") + ggplot2::labs(title=paste0("Diagnóstico por ítem · ",escala),subtitle="Correlación del ítem con el puntaje formado por los demás ítems",x="Correlación ítem-resto",y=NULL,shape="Posible inverso") + yupaq_tema_grafico()
}

yupaq_figura_validez <- function(v) {
  d<-v$convergente; largo<-rbind(data.frame(Factor=d$Factor,Indicador="AVE",Valor=d$AVE),data.frame(Factor=d$Factor,Indicador="CR",Valor=d$CR))
  ggplot2::ggplot(largo,ggplot2::aes(x=Factor,y=Valor,shape=Indicador,color=Indicador,group=Indicador)) + ggplot2::geom_point(size=3) + ggplot2::geom_line(linewidth=.8) + ggplot2::scale_color_manual(values=c("AVE"="#203F59","CR"="#20B89A")) + ggplot2::coord_cartesian(ylim=c(0,max(1,max(largo$Valor,na.rm=TRUE)))) + ggplot2::labs(title="Evidencias convergentes por factor",subtitle="AVE y confiabilidad compuesta son evidencias parciales; no certificados de validez",x=NULL,y="Valor",color=NULL,shape=NULL) + yupaq_tema_grafico()
}

yupaq_figura_invar <- function(r) {
  d<-r$tabla; largo<-rbind(data.frame(Modelo=d$Modelo,Indice="CFI",Valor=d$CFI),data.frame(Modelo=d$Modelo,Indice="RMSEA",Valor=d$RMSEA),data.frame(Modelo=d$Modelo,Indice="SRMR",Valor=d$SRMR));largo$Modelo<-factor(largo$Modelo,levels=d$Modelo)
  ggplot2::ggplot(largo,ggplot2::aes(x=Modelo,y=Valor,group=Indice,color=Indice,shape=Indice)) + ggplot2::geom_line(linewidth=1) + ggplot2::geom_point(size=3) + ggplot2::scale_color_manual(values=c("CFI"="#203F59","RMSEA"="#20B89A","SRMR"="#6FA0B8")) + ggplot2::labs(title="Evolución del ajuste en la secuencia de invariancia",subtitle="Los índices tienen direcciones de interpretación distintas; observe el cambio entre modelos y consulte la tabla de deltas",x=NULL,y="Índice",color=NULL,shape=NULL) + yupaq_tema_grafico()
}

yupaq_word_afe <- function(file, r, paralelo = FALSE) {
  L<-as.data.frame(unclass(r$fit$loadings));L$Item<-rownames(L);h<-r$fit$communality;com<-data.frame(Item=names(h),Comunalidad=as.numeric(h),check.names=FALSE);yupaq_word(L,file,"Análisis factorial exploratorio", referencias=c("kmo", "bartlett", "efa", "factor_rotation", if (paralelo) "parallel"), paquetes=c("psych"),tablas_extra=list("Comunalidades"=com))
}

yupaq_word_afc <- function(file, r) {
  aj<-data.frame(Indicador=names(r$fit),Valor=as.numeric(r$fit));yupaq_word(r$cargas,file,"Análisis factorial confirmatorio", referencias=c(if (length(r$ordinales)) "cfa_ordinal", "fit_cfa"), paquetes=c("lavaan"),tablas_extra=list("Índices de ajuste"=aj))
}

yupaq_word_conf <- function(file, r) {
  dg<-do.call(rbind,lapply(names(r$diag),function(nm)cbind(Escala=nm,r$diag[[nm]])));yupaq_word(r$tabla,file,"Confiabilidad", referencias=c("alpha","omega"), paquetes=c("psych"),tablas_extra=list("Diagnóstico por ítem"=dg))
}

yupaq_word_validez <- function(file, v) {
  yupaq_word(v$convergente[,setdiff(names(v$convergente),"Clave"),drop=FALSE],file,"Evidencias convergentes y discriminantes", referencias=c("ave","composite_reliability"), paquetes=c("lavaan"), tablas_extra=list("Evidencia discriminante"=v$discriminante))
}

yupaq_word_invar <- function(file, r) {
  extras<-list("Representación por grupo"=r$n_grupos);if(nrow(r$diag_categorias))extras[["Categorías ordinales por grupo"]]<-r$diag_categorias;yupaq_word(r$tabla,file,"Invariancia factorial", referencias=c("invariance","invariance_fit","fit_cfa"), paquetes=c("lavaan"),tablas_extra=extras)
}

yupaq_referencia <- function(tipo, r, paralelo = NULL) {
  switch(tipo,
    paralelo = r,
    afe = list(kmo = r$kmo, bartlett = r$bart, n = r$n,
               cargas = unclass(r$fit$loadings), comunalidades = r$fit$communality,
               varianza = r$fit$Vaccounted, correlaciones = r$fit$Phi, paralelo = paralelo),
    afc = r[c("fit", "cargas", "cor_latentes", "ordinales")],
    conf = r[c("tabla", "diag")],
    validez = r[c("convergente", "discriminante")],
    invar = r[c("tabla", "n_grupos", "diag_categorias", "ordinales")]
  )
}


yupaq_word_paralelo <- function(file, pa) {
  k <- max(length(pa$fa_values), length(pa$fa_sim))
  observado <- c(pa$fa_values, rep(NA_real_, k - length(pa$fa_values)))
  simulado <- c(pa$fa_sim, rep(NA_real_, k - length(pa$fa_sim)))
  tabla <- data.frame(Factor = seq_len(k), Observado = observado, Simulado = simulado)
  yupaq_word(tabla, file, "Análisis paralelo", referencias = "parallel", paquetes = "psych")
}
