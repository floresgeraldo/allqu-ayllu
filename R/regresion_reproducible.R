# Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3.
# Ajustes de regresión y salidas compartidas por Allqu y el guion.
allqu_vif_regresion <- function(df, predictores) {
  vif <- stats::setNames(rep(1, length(predictores)), predictores)
  if (length(predictores) > 1) for (v in predictores) {
    otros <- setdiff(predictores, v)
    aux <- tryCatch(stats::lm(stats::reformulate(otros, response=v), data=df), error=function(e) NULL)
    if (!is.null(aux)) { r2aux <- summary(aux)$r.squared; vif[v] <- if(is.finite(r2aux) && r2aux < 1) 1/(1-r2aux) else Inf }
  }
  vif
}

allqu_calcular_regresion <- function(datos, configuracion, validar = function(...) {
  errores <- unlist(list(...))
  if (length(errores)) stop(paste(errores, collapse = "\n"), call. = FALSE)
}, notificar = function(mensaje, ...) stop(mensaje, call. = FALSE)) {
  condicion <- function(ok, mensaje) if (!isTRUE(ok)) mensaje
  modelo_tipo <- configuracion$tipo
  validar(condicion(length(configuracion$x) >= 1, "Selecciona al menos un predictor."))

  vars <- c(configuracion$y, configuracion$x)
  df <- datos[, vars, drop = FALSE]
  for (v in configuracion$x) df[[v]] <- convertir_numerica(df[[v]])

  if (identical(modelo_tipo, "lineal")) {
    df[[configuracion$y]] <- convertir_numerica(df[[configuracion$y]])
    df <- df[complete.cases(df), , drop = FALSE]
    validar(condicion(nrow(df) >= max(20, 8 * length(configuracion$x)),
                  "La muestra es pequeña para el número de predictores seleccionado."))

    formula <- stats::reformulate(configuracion$x, response = configuracion$y)
    modelo <- stats::lm(formula, data = df)
    sm <- summary(modelo)
    coefs <- as.data.frame(coef(sm))
    coefs$Variable <- rownames(coefs)
    rownames(coefs) <- NULL

    # Betas estandarizados e IC 95 % para B y beta.
    sd_y <- stats::sd(df[[configuracion$y]])
    betas <- beta_li <- beta_ls <- rep(NA_real_, nrow(coefs))
    ci_b <- tryCatch(stats::confint(modelo, level=.95), error=function(e) NULL)
    coefs$LI <- coefs$LS <- NA_real_
    if (!is.null(ci_b)) {
      idx_ci <- match(coefs$Variable, rownames(ci_b)); coefs$LI <- ci_b[idx_ci,1]; coefs$LS <- ci_b[idx_ci,2]
    }
    for (i in seq_len(nrow(coefs))) {
      v <- coefs$Variable[i]
      if (v != "(Intercept)" && v %in% configuracion$x && is.finite(sd_y) && sd_y > 0) {
        escala <- stats::sd(df[[v]]) / sd_y
        betas[i] <- coefs$Estimate[i] * escala
        beta_li[i] <- coefs$LI[i] * escala
        beta_ls[i] <- coefs$LS[i] * escala
      }
    }

    pred <- stats::predict(modelo)
    resid <- stats::residuals(modelo)
    cook <- stats::cooks.distance(modelo)
    sh <- if (length(resid) <= 5000) stats::shapiro.test(resid) else NULL
    # Breusch-Pagan aproximado a partir de los valores ajustados.
    aux_bp <- stats::lm(I(resid^2) ~ pred)
    bp <- nrow(df) * summary(aux_bp)$r.squared
    p_bp <- stats::pchisq(bp, df = 1, lower.tail = FALSE)
    dw <- sum(diff(resid)^2) / sum(resid^2)

    # VIF manual mediante R² de cada predictor contra los demás
    vif <- stats::setNames(rep(1, length(configuracion$x)), configuracion$x)
    if (length(configuracion$x) > 1) {
      for (v in configuracion$x) {
        otros <- setdiff(configuracion$x, v)
        aux <- stats::lm(stats::reformulate(otros, response = v), data = df)
        r2aux <- summary(aux)$r.squared
        vif[v] <- 1 / (1 - r2aux)
      }
    }

    fstat <- sm$fstatistic
    list(
      tipo = "lineal", modelo = modelo, datos = df,
      y = configuracion$y, x = configuracion$x,
      etiqueta_y = configuracion$etiqueta_y,
      etiquetas_x = configuracion$etiquetas_x,
      coefs = coefs, betas = betas, beta_li=beta_li, beta_ls=beta_ls,
      n = nrow(df), r2 = sm$r.squared, r2_adj = sm$adj.r.squared,
      F = unname(fstat[1]), gl1 = unname(fstat[2]), gl2 = unname(fstat[3]),
      p_modelo = stats::pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE),
      pred = pred, resid = resid, cook = cook, shapiro = sh, vif = vif,
      bp = bp, p_bp = p_bp, dw = dw
    )

  } else if (identical(modelo_tipo, "logistica")) {
    yfac <- convertir_factor(df[[configuracion$y]])
    df[[configuracion$y]] <- yfac
    df <- df[complete.cases(df), , drop = FALSE]
    df[[configuracion$y]] <- droplevels(df[[configuracion$y]])
    validar(
      condicion(nlevels(df[[configuracion$y]]) == 2, "La variable dependiente debe tener dos categorías."),
      condicion(all(table(df[[configuracion$y]]) >= 5), "Cada categoría debe tener al menos cinco casos."),
      condicion(nrow(df) >= max(30, 10 * (length(configuracion$x) + 1)),
           "La muestra puede ser pequeña para el número de predictores.")
    )
    niveles <- levels(df[[configuracion$y]])
    evento <- configuracion$evento_logistico %||% niveles[2]
    validar(condicion(evento %in% niveles, "Seleccione la categoría que se modelará como evento."))
    referencia_logistica <- setdiff(niveles, evento)[1]
    ybin <- as.numeric(as.character(df[[configuracion$y]]) == evento)
    df_modelo <- df; df_modelo$.evento <- ybin
    formula <- stats::reformulate(configuracion$x, response = ".evento")
    modelo <- stats::glm(formula, data = df_modelo, family = stats::binomial())
    sm <- summary(modelo); coefs <- as.data.frame(coef(sm)); coefs$Variable <- rownames(coefs); rownames(coefs) <- NULL
    coefs$OR <- exp(coefs$Estimate); coefs$LI <- exp(coefs$Estimate - 1.96 * coefs$`Std. Error`); coefs$LS <- exp(coefs$Estimate + 1.96 * coefs$`Std. Error`)
    probs <- stats::predict(modelo, type = "response"); pred <- as.integer(probs >= .5)
    sensibilidad <- if (sum(ybin == 1) > 0) mean(pred[ybin == 1] == 1) else NA_real_; especificidad <- if (sum(ybin == 0) > 0) mean(pred[ybin == 0] == 0) else NA_real_; exactitud <- mean(pred == ybin)
    n1 <- sum(ybin == 1); n0 <- sum(ybin == 0); auc <- (sum(rank(probs)[ybin == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
    chi_modelo <- modelo$null.deviance - modelo$deviance; gl_modelo <- modelo$df.null - modelo$df.residual; p_modelo <- stats::pchisq(chi_modelo, gl_modelo, lower.tail = FALSE); pseudo_r2 <- 1 - modelo$deviance / modelo$null.deviance
    cook <- stats::cooks.distance(modelo); vif <- allqu_vif_regresion(df_modelo, configuracion$x); eventos_min <- min(sum(ybin == 1), sum(ybin == 0)); epv <- eventos_min / max(1, length(configuracion$x))
    list(tipo="logistica",modelo=modelo,datos=df_modelo,y=configuracion$y,x=configuracion$x,etiqueta_y=configuracion$etiqueta_y,etiquetas_x=configuracion$etiquetas_x,niveles=niveles,evento=evento,referencia=referencia_logistica,coefs=coefs,n=nrow(df),chi=chi_modelo,gl=gl_modelo,p_modelo=p_modelo,pseudo_r2=pseudo_r2,auc=auc,sensibilidad=sensibilidad,especificidad=especificidad,exactitud=exactitud,probs=probs,ybin=ybin,cook=cook,vif=vif,epv=epv)

  } else if (identical(modelo_tipo, "ordinal")) {
    if (!requireNamespace("ordinal", quietly = TRUE)) {
      notificar(
        "Se requiere el paquete ordinal para la regresión ordinal.",
        type = "error"
      )
      return()
    }

    # El orden ordinal nunca se infiere silenciosamente.
    # El usuario debe revisarlo y confirmarlo antes de estimar.
    y0 <- df[[configuracion$y]]
    categorias_reales <- unique(as.character(y0[!is.na(y0)]))
    orden <- configuracion$orden_ordinal %||% character(0)
    validar(
      condicion(
        length(orden) == length(categorias_reales) && setequal(orden, categorias_reales),
        "Ordene todas las categorías de la variable dependiente antes de ejecutar el modelo."
      ),
      condicion(
        isTRUE(configuracion$confirmar_orden_ordinal),
        "Confirme explícitamente que el orden de categorías es sustantivamente correcto."
      )
    )
    yord <- ordered(as.character(y0), levels = orden)

    df$.respuesta <- yord
    df <- df[complete.cases(df), , drop = FALSE]
    df$.respuesta <- droplevels(df$.respuesta)

    validar(
      condicion(
        nlevels(df$.respuesta) >= 3,
        "La respuesta ordinal necesita al menos tres categorías ordenadas."
      ),
      condicion(
        all(table(df$.respuesta) >= 5),
        "Cada categoría debe tener al menos cinco casos."
      )
    )

    # Los predictores ya fueron convertidos por el flujo común.
    # Antes de llamar al optimizador se descartan predictores sin variación.
    sin_variacion <- configuracion$x[
      vapply(
        df[configuracion$x],
        function(z) length(unique(z[!is.na(z)])) < 2L,
        logical(1)
      )
    ]
    if (length(sin_variacion)) {
      notificar(
        paste0(
          "No se puede estimar el modelo. Predictor(es) sin variación: ",
          paste(sin_variacion, collapse = ", "),
          "."
        ),
        type = "error",
        duration = 8
      )
      return()
    }

    formula <- stats::reformulate(configuracion$x, response = ".respuesta")
    environment(formula) <- baseenv()

    avisos <- character(0)
    modelo <- tryCatch(
      withCallingHandlers(
        ordinal::clm(
          formula = formula,
          data = df,
          link = "logit",
          Hess = TRUE,
          model = FALSE
        ),
        warning = function(w) {
          avisos <<- c(avisos, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) e
    )

    if (inherits(modelo, "error")) {
      notificar(
        paste0(
          "No fue posible estimar la regresión ordinal: ",
          conditionMessage(modelo)
        ),
        type = "error",
        duration = 10
      )
      return()
    }

    # Extraer de inmediato únicamente los resultados que necesita Allqu.
    b <- modelo$beta
    V <- tryCatch(stats::vcov(modelo), error = function(e) NULL)

    if (is.null(V) || !length(b)) {
      notificar(
        "El modelo ordinal se estimó, pero no fue posible obtener coeficientes y varianzas estables.",
        type = "error",
        duration = 8
      )
      rm(modelo)
      invisible(gc(FALSE))
      return()
    }

    se <- sqrt(diag(V)[names(b)])
    if (
      length(se) != length(b) ||
      any(!is.finite(se)) ||
      any(se <= 0)
    ) {
      notificar(
        "El modelo ordinal produjo errores estándar inestables. Revise categorías, predictores y tamaño de muestra.",
        type = "error",
        duration = 8
      )
      rm(modelo, V)
      invisible(gc(FALSE))
      return()
    }

    z <- b / se
    pp <- 2 * stats::pnorm(abs(z), lower.tail = FALSE)

    coefs <- data.frame(
      Variable = names(b),
      Estimate = as.numeric(b),
      `Std. Error` = as.numeric(se),
      `z value` = as.numeric(z),
      `Pr(>|z|)` = as.numeric(pp),
      check.names = FALSE
    )
    coefs$OR <- exp(coefs$Estimate)
    coefs$LI <- exp(coefs$Estimate - 1.96 * coefs$`Std. Error`)
    coefs$LS <- exp(coefs$Estimate + 1.96 * coefs$`Std. Error`)

    ll <- tryCatch(stats::logLik(modelo), error = function(e) NA)

    # Modelo nulo mínimo. No necesita Hessiana porque solo se usa su logLik.
    nulo <- tryCatch(
      suppressWarnings(
        ordinal::clm(
          .respuesta ~ 1,
          data = df,
          link = "logit",
          Hess = FALSE,
          model = FALSE
        )
      ),
      error = function(e) NULL
    )
    ll0 <- if (is.null(nulo)) NA else
      tryCatch(stats::logLik(nulo), error = function(e) NA)

    ll_num <- suppressWarnings(as.numeric(ll))
    ll0_num <- suppressWarnings(as.numeric(ll0))

    chi <- if (
      length(ll_num) && length(ll0_num) &&
      is.finite(ll_num) && is.finite(ll0_num)
    ) {
      2 * (ll_num - ll0_num)
    } else {
      NA_real_
    }

    gl <- if (
      length(ll_num) && length(ll0_num) &&
      is.finite(ll_num) && is.finite(ll0_num)
    ) {
      attr(ll, "df") - attr(ll0, "df")
    } else {
      NA_real_
    }

    pmod <- if (is.finite(chi) && is.finite(gl) && gl > 0) {
      stats::pchisq(chi, gl, lower.tail = FALSE)
    } else {
      NA_real_
    }

    pseudo <- if (
      length(ll_num) && length(ll0_num) &&
      is.finite(ll_num) && is.finite(ll0_num) &&
      ll0_num != 0
    ) {
      1 - ll_num / ll0_num
    } else {
      NA_real_
    }

    pred_obj <- tryCatch(
      # ordinal resuelve los empates de probabilidad al azar.
      withr::with_seed(11226L, predict(modelo, newdata = df, type = "class"),
                       .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion",
                       .rng_sample_kind = "Rejection"),
      error = function(e) NULL
    )
    pred_clase <- if (is.null(pred_obj)) {
      NULL
    } else if (is.list(pred_obj) && !is.null(pred_obj$fit)) {
      pred_obj$fit
    } else {
      pred_obj
    }

    exactitud <- if (is.null(pred_clase)) {
      NA_real_
    } else {
      mean(
        as.character(pred_clase) == as.character(df$.respuesta),
        na.rm = TRUE
      )
    }

    vif <- tryCatch(
      allqu_vif_regresion(df, configuracion$x),
      error = function(e)
        stats::setNames(rep(NA_real_, length(configuracion$x)), configuracion$x)
    )

    mincat <- min(table(df$.respuesta))
    parametros <- if (
      length(ll_num) && is.finite(ll_num) &&
      !is.null(attr(ll, "df"))
    ) {
      attr(ll, "df")
    } else {
      length(b) + nlevels(df$.respuesta) - 1L
    }
    casos_por_parametro <- nrow(df) / max(1, parametros)

    # Guardar solamente vectores y tablas pequeños para la interfaz.
    niveles_out <- levels(df$.respuesta)
    observado_out <- df$.respuesta
    pred_out <- if (is.null(pred_clase)) {
      factor(
        rep(NA_character_, nrow(df)),
        levels = niveles_out
      )
    } else {
      factor(
        as.character(pred_clase),
        levels = niveles_out
      )
    }
    n_out <- nrow(df)

    # Odds proporcionales: diagnóstico opcional, no automático.
    po_tab <- NULL
    po_pmin <- NA_real_
    po_disponible <- FALSE

    # Conservar una copia exacta de los datos analíticos antes de liberar objetos pesados.
    datos_out <- as.data.frame(df, check.names = FALSE)

    # Liberar los objetos de ajuste ANTES de actualizar resultado().
    rm(modelo, nulo, V, df, y0, yord, pred_obj, pred_clase)
    invisible(gc(FALSE))

    list(
      tipo = "ordinal",
      datos = datos_out,
      y = configuracion$y,
      x = configuracion$x,
      etiqueta_y = configuracion$etiqueta_y,
      etiquetas_x = configuracion$etiquetas_x,
      niveles = niveles_out,
      coefs = coefs,
      n = n_out,
      chi = chi,
      gl = gl,
      p_modelo = pmod,
      pseudo_r2 = pseudo,
      exactitud = exactitud,
      pred_clase = pred_out,
      observado = observado_out,
      vif = vif,
      min_categoria = mincat,
      parametros = parametros,
      casos_por_parametro = casos_por_parametro,
      po_tab = po_tab,
      po_pmin = po_pmin,
      po_disponible = po_disponible,
      avisos = unique(avisos)
    )
  } else {
    if(!requireNamespace("nnet",quietly=TRUE)){notificar("Se requiere el paquete nnet para la regresión multinomial.",type="error");return()}
    df$.respuesta<-droplevels(convertir_factor(df[[configuracion$y]])); df<-df[complete.cases(df),,drop=FALSE]; df$.respuesta<-droplevels(df$.respuesta)
    referencia_multi <- configuracion$referencia_multinomial %||% levels(df$.respuesta)[1]
    validar(condicion(referencia_multi %in% levels(df$.respuesta), "Seleccione una categoría de referencia."))
    df$.respuesta <- stats::relevel(df$.respuesta, ref = referencia_multi)
    validar(condicion(nlevels(df$.respuesta)>=3,"La respuesta multinomial necesita al menos tres categorías."),condicion(all(table(df$.respuesta)>=5),"Cada categoría debe tener al menos cinco casos."))
    formula<-stats::reformulate(configuracion$x,response=".respuesta"); modelo<-tryCatch(withr::with_seed(11222L, nnet::multinom(formula,data=df,trace=FALSE,Hess=TRUE), .rng_kind="Mersenne-Twister", .rng_normal_kind="Inversion", .rng_sample_kind="Rejection"),error=function(e)e); if(inherits(modelo,"error")){notificar(conditionMessage(modelo),type="error");return()}
    sm<-summary(modelo); bm<-sm$coefficients; sem<-sm$standard.errors; if(is.null(dim(bm))){bm<-matrix(bm,nrow=1,dimnames=list(levels(df$.respuesta)[-1],names(bm)));sem<-matrix(sem,nrow=1,dimnames=dimnames(bm))}
    filas<-lapply(seq_len(nrow(bm)),function(i){z<-bm[i,]/sem[i,]; data.frame(Categoria=rownames(bm)[i],Variable=colnames(bm),Estimate=as.numeric(bm[i,]),`Std. Error`=as.numeric(sem[i,]),`z value`=as.numeric(z),`Pr(>|z|)`=2*stats::pnorm(abs(z),lower.tail=FALSE),check.names=FALSE)})
    coefs<-do.call(rbind,filas); coefs$RRR<-exp(coefs$Estimate); coefs$LI<-exp(coefs$Estimate-1.96*coefs$`Std. Error`); coefs$LS<-exp(coefs$Estimate+1.96*coefs$`Std. Error`)
    nulo<-tryCatch(withr::with_seed(11222L, nnet::multinom(.respuesta~1,data=df,trace=FALSE), .rng_kind="Mersenne-Twister", .rng_normal_kind="Inversion", .rng_sample_kind="Rejection"),error=function(e)NULL); ll<-stats::logLik(modelo); ll0<-if(is.null(nulo)) NA else stats::logLik(nulo); chi<-if(is.finite(as.numeric(ll0))) 2*(as.numeric(ll)-as.numeric(ll0)) else NA_real_; gl<-if(is.finite(as.numeric(ll0))) attr(ll,"df")-attr(ll0,"df") else NA_real_; pmod<-if(is.finite(chi)&&gl>0) stats::pchisq(chi,gl,lower.tail=FALSE) else NA_real_; pseudo<-if(is.finite(as.numeric(ll0))) 1-as.numeric(ll)/as.numeric(ll0) else NA_real_
    pred_clase<-tryCatch(predict(modelo,newdata=df,type="class"), error=function(e) NULL)
    exactitud<-if(is.null(pred_clase)) NA_real_ else mean(pred_clase==df$.respuesta)
    vif<-tryCatch(allqu_vif_regresion(df,configuracion$x), error=function(e) stats::setNames(rep(NA_real_,length(configuracion$x)),configuracion$x))
    mincat<-min(table(df$.respuesta))
    parametros<-attr(ll,"df"); casos_por_parametro<-nrow(df)/max(1,parametros)
    list(tipo="multinomial",modelo=modelo,datos=df,y=configuracion$y,x=configuracion$x,etiqueta_y=configuracion$etiqueta_y,etiquetas_x=configuracion$etiquetas_x,niveles=levels(df$.respuesta),referencia=referencia_multi,coefs=coefs,n=nrow(df),chi=chi,gl=gl,p_modelo=pmod,pseudo_r2=pseudo,exactitud=exactitud,pred_clase=pred_clase,observado=df$.respuesta,vif=vif,min_categoria=mincat,parametros=parametros,casos_por_parametro=casos_por_parametro)
  }
}

allqu_tabla_regresion <- function(r, mapa) {
  ctab<-r$coefs[r$coefs$Variable!="(Intercept)",,drop=FALSE]
  if(r$tipo=="lineal"){
    idx<-match(ctab$Variable,r$coefs$Variable); etiquetas<-nombre_para_reporte(ctab$Variable,mapa)
    data.frame(Predictor=etiquetas,B=formato_num_apa(ctab$Estimate,2,FALSE),EE=formato_num_apa(ctab$`Std. Error`,2,FALSE),`IC 95 % de B`=paste0("[",formato_num_apa(ctab$LI,2,FALSE),", ",formato_num_apa(ctab$LS,2,FALSE),"]"),`β`=formato_num_apa(r$betas[idx],2),`IC 95 % de β`=paste0("[",formato_num_apa(r$beta_li[idx],2),", ",formato_num_apa(r$beta_ls[idx],2),"]"),t=formato_num_apa(ctab$`t value`,2,FALSE),p=vapply(ctab$`Pr(>|t|)`,formatear_p_tabla,character(1)),check.names=FALSE)
  } else if(r$tipo %in% c("logistica","ordinal")){
    etiquetas<-nombre_para_reporte(ctab$Variable,mapa)
    data.frame(Predictor=etiquetas,B=formato_num_apa(ctab$Estimate,2,FALSE),EE=formato_num_apa(ctab$`Std. Error`,2,FALSE),Wald=formato_num_apa(ctab$`z value`^2,2,FALSE),OR=formato_num_apa(ctab$OR,2,FALSE),`IC 95 % del OR`=paste0("[",formato_num_apa(ctab$LI,2,FALSE),", ",formato_num_apa(ctab$LS,2,FALSE),"]"),p=vapply(ctab$`Pr(>|z|)`,formatear_p_tabla,character(1)),check.names=FALSE)
  } else {
    ctab<-ctab[ctab$Variable!="(Intercept)",,drop=FALSE]; etiquetas<-nombre_para_reporte(ctab$Variable,mapa)
    data.frame(Categoría=ctab$Categoria,Predictor=etiquetas,B=formato_num_apa(ctab$Estimate,2,FALSE),EE=formato_num_apa(ctab$`Std. Error`,2,FALSE),Wald=formato_num_apa(ctab$`z value`^2,2,FALSE),RRR=formato_num_apa(ctab$RRR,2,FALSE),`IC 95 % de RRR`=paste0("[",formato_num_apa(ctab$LI,2,FALSE),", ",formato_num_apa(ctab$LS,2,FALSE),"]"),p=vapply(ctab$`Pr(>|z|)`,formatear_p_tabla,character(1)),check.names=FALSE)
  }
}

allqu_figura_regresion <- function(r) {
  if(r$tipo=="lineal"){
    df<-data.frame(Observado=r$datos[[r$y]],Predicho=r$pred); ggplot(df,aes(x=Predicho,y=Observado))+geom_point(alpha=.7,color="#6FA0B8")+geom_abline(slope=1,intercept=0,linetype=2,color="#20B89A")+labs(title="Valores observados y predichos",x="Predicho",y="Observado")+tema_allqu_grafico()
  } else if(r$tipo=="logistica"){
    df<-data.frame(Probabilidad=r$probs,Evento=factor(r$ybin)); ggplot(df,aes(x=Probabilidad,fill=Evento))+geom_histogram(position="identity",alpha=.55,bins=20,color="#6FA0B8",linewidth=.35)+escala_fill_allqu()+labs(title="Probabilidades predichas según resultado observado",x="Probabilidad predicha",y="Frecuencia")+tema_allqu_grafico()
  } else {
    df<-data.frame(Observado=factor(r$observado),Predicho=factor(r$pred_clase)); ggplot(df,aes(x=Observado,fill=Predicho))+geom_bar(position="fill",width=.68,colour=NA)+escala_fill_allqu()+scale_y_continuous(labels=function(x) paste0(round(100*x),"%"))+labs(title="Clasificación observada y predicha",x="Categoría observada",y="Proporción",fill="Predicha")+tema_barras_allqu()
  }
}

allqu_referencias_regresion <- function(r) {
  switch(r$tipo,
    lineal = c("linear_regression", "shapiro_wilk", "breusch_pagan", "durbin_watson", "cook", "vif"),
    logistica = c("glm", "vif"),
    ordinal = c("ordinal", "vif"),
    multinomial = c("multinomial", "vif"),
    character()
  )
}

allqu_referencia_regresion <- function(r, mapa) {
  estadisticos <- r[setdiff(names(r), c("modelo", "datos"))]
  estadisticos$tabla <- allqu_tabla_regresion(r, mapa)
  estadisticos
}

allqu_word_regresion <- function(file, r, mapa) {
  exportar_tabla_word(allqu_tabla_regresion(r, mapa), paste("Modelo de", r$etiqueta_y),
                      switch(r$tipo,
                        lineal=paste0("Nota. R² = ",allqu_num_apa(r$r2,2,sin_cero=TRUE),"."),
                        logistica=paste0("Nota. Evento modelado = ",r$evento,"."),
                        ordinal="Nota. Regresión ordinal con enlace logit.",
                        multinomial=paste0("Nota. Categoría de referencia = ",r$referencia,".")), file, referencias = allqu_referencias_regresion(r), paquetes = switch(r$tipo, ordinal="ordinal", multinomial="nnet", character()))
}

allqu_detalle_regresion <- function(r) {
  detalles <- list()
  if(r$tipo=="lineal"){
    psh<-if(is.null(r$shapiro)) NA_real_ else unname(r$shapiro$p.value); wsh<-if(is.null(r$shapiro)) NA_real_ else unname(r$shapiro$statistic); est<-estado_por_p(psh,.05,"mayor_igual")
    detalles[[length(detalles)+1]]<-detalle_residuos(supuesto="Normalidad de los residuos",prueba="Shapiro a Wilk",evidencia=paste0("W = ",round(wsh,3),"; ", p_texto_apa(psh)),criterio="p ≥ .05, junto con un gráfico Q-Q aproximadamente lineal.",estado=est,interpretacion=if(est=="verde") "No se detectó una desviación estadísticamente significativa." else "Los residuos requieren revisión visual.",efecto="Puede afectar la inferencia en muestras pequeñas o con observaciones extremas.")
    estbp<-estado_por_p(r$p_bp,.05,"mayor_igual"); detalles[[length(detalles)+1]]<-detalle_homocedasticidad(supuesto="Homocedasticidad",prueba="Breusch a Pagan",evidencia=paste0("BP = ",round(r$bp,2),"; ", p_texto_apa(r$p_bp)),criterio="p ≥ .05",estado=estbp,interpretacion=if(estbp=="verde") "No se detectó un cambio importante en la dispersión residual." else "La dispersión residual requiere revisión.",efecto="La heterocedasticidad puede volver imprecisos los errores estándar convencionales.")
  }
  vmax<-max(r$vif,na.rm=TRUE); evif<-estado_por_umbral(vmax,5,10); vif_tab<-data.frame(Predictor=names(r$vif),VIF=round(as.numeric(r$vif),2),check.names=FALSE)
  detalles[[length(detalles)+1]]<-detalle_colinealidad(supuesto="Colinealidad",prueba="Factor de inflación de la varianza",evidencia=paste0("VIF máximo = ",round(vmax,2)),criterio="VIF < 5; entre 5 y 10 requiere revisión; > 10 constituye una alerta importante.",estado=evif,interpretacion=if(!is.finite(vmax)) "Colinealidad perfecta: al menos un predictor es una combinación exacta de otros (por ejemplo, un puntaje total junto a todas sus dimensiones). Retire uno de ellos." else if(evif=="verde") "Los predictores aportan información suficientemente diferenciada." else "Algunos predictores comparten mucha información.",efecto="Puede inflar los errores estándar y volver inestables los coeficientes individuales.",datos_complementarios=vif_tab)
  if(r$tipo %in% c("ordinal","multinomial")){
    cpp<-r$casos_por_parametro %||% NA_real_; ecpp<-if(is.finite(cpp)&&cpp>=10) "verde" else if(is.finite(cpp)&&cpp>=5) "amarillo" else "rojo"
    detalles[[length(detalles)+1]]<-detalle_residuos(supuesto="Información disponible para la complejidad del modelo",prueba="Razón diagnóstica de casos por parámetro",evidencia=paste0("n/parámetros ≈ ",round(cpp,1)),criterio="Referencia diagnóstica: valores mayores implican más información por parámetro; no existe un corte universal.",estado=ecpp,interpretacion=if(ecpp=="verde") "La relación casos/parámetros no activa esta alerta práctica." else "El modelo puede ser inestable para la información disponible.",efecto="Con poca información por parámetro, los coeficientes e intervalos pueden volverse inestables.")
  }
  if(r$tipo=="ordinal"){
    epo<-if(isTRUE(r$po_disponible) && is.finite(r$po_pmin) && r$po_pmin>=.05) "verde" else "amarillo"
    detalles[[length(detalles)+1]]<-detalle_residuos(supuesto="Odds proporcionales",prueba=if(isTRUE(r$po_disponible)) "Pruebas nominales del modelo ordinal" else "No disponible",evidencia=if(isTRUE(r$po_disponible)) paste0("p mínimo = ",formatear_p(r$po_pmin)) else "No evaluado",criterio="p ≥ .05 no aporta evidencia de una desviación nominal para el predictor evaluado.",estado=epo,interpretacion=if(isTRUE(r$po_disponible) && epo=="verde") "No se detectó evidencia de violación mediante las pruebas disponibles." else if(isTRUE(r$po_disponible)) "Al menos un predictor requiere revisión por posible falta de proporcionalidad." else "Allqu no ejecuta automáticamente esta comprobación dentro del modelo principal. Revísela por separado con el código R visible si corresponde.",efecto="Si no se cumple, un único OR por predictor puede resumir de forma inadecuada efectos que cambian entre puntos de corte.",datos_complementarios=r$po_tab)
  }
  if(r$tipo %in% c("lineal","logistica")){
    cmax<-max(r$cook,na.rm=TRUE); ec<-estado_por_umbral(cmax,1); detalles[[length(detalles)+1]]<-detalle_residuos(supuesto="Observaciones influyentes",prueba="Distancia de Cook",evidencia=paste0("Máximo = ",round(cmax,3),"; casos > 4/n = ",sum(r$cook>4/r$n)),criterio="Referencia general: Cook < 1; también conviene revisar 4/n.",estado=ec,interpretacion=if(ec=="verde") "No se detectó una influencia extrema según el corte general." else "Al menos una observación puede cambiar de manera importante los coeficientes.",efecto="Conviene realizar análisis de sensibilidad cuando existan casos influyentes.")
  }
  if(r$tipo=="lineal"){
    edw<-if(is.na(r$dw)) "amarillo" else if(r$dw>=1.5&&r$dw<=2.5) "verde" else "amarillo"; detalles[[length(detalles)+1]]<-detalle_residuos(supuesto="Independencia de residuos",prueba="Durbin a Watson",evidencia=paste0("DW = ",round(r$dw,2)),criterio="Valor cercano a 2; referencia práctica 1.5 a 2.5.",estado=edw,interpretacion=if(edw=="verde") "La dependencia residual se encuentra dentro del rango de referencia." else "El valor se aleja del rango de referencia.",efecto="La dependencia residual puede afectar los errores estándar convencionales.")
  }
  detalles
}

allqu_word_supuestos_regresion <- function(file, r, incluir_graficos = FALSE) {
  graficos <- list()
  if (r$tipo=="lineal") {
    dfres <- data.frame(ajustado=r$pred,residuo=r$resid,cook=r$cook,indice=seq_along(r$resid))
    g1 <- ggplot(dfres,aes(sample=residuo)) + stat_qq() + stat_qq_line() + labs(title="Gráfico Q-Q de los residuos") + tema_allqu_grafico()
    g2 <- ggplot(dfres,aes(x=ajustado,y=residuo)) + geom_point(alpha=.7,color="#6FA0B8") + geom_hline(yintercept=0,linetype=2,color="#20B89A") +
      geom_smooth(method="loess",se=FALSE) + labs(title="Residuos frente a valores ajustados",x="Valores ajustados",y="Residuos") + tema_allqu_grafico()
    g3 <- ggplot(dfres,aes(x=indice,y=cook)) + geom_col(width=.68,fill="#BFD7E2",color="#6FA0B8",linewidth=.30) + geom_hline(yintercept=4/r$n,linetype=2,color="#20B89A") +
      labs(title="Distancia de Cook",x="Caso",y="Distancia de Cook") + tema_allqu_grafico()
    graficos <- list(list(titulo="Normalidad de los residuos",plot=g1),list(titulo="Dispersión residual",plot=g2),list(titulo="Influencia de las observaciones",plot=g3))
  } else if (r$tipo=="logistica") {
    dfl <- data.frame(probabilidad=r$probs,evento=factor(r$ybin),cook=r$cook,indice=seq_along(r$probs))
    g1 <- ggplot(dfl,aes(x=probabilidad,fill=evento)) + geom_histogram(position="identity",alpha=.55,bins=20) + labs(title="Probabilidades predichas según resultado observado",x="Probabilidad predicha",y="Frecuencia") + tema_allqu_grafico()
    g2 <- ggplot(dfl,aes(x=indice,y=cook)) + geom_col(width=.68,fill="#BFD7E2",color="#6FA0B8",linewidth=.30) + geom_hline(yintercept=4/r$n,linetype=2,color="#20B89A") + labs(title="Distancia de Cook",x="Caso",y="Distancia de Cook") + tema_barras_allqu()
    graficos <- list(list(titulo="Distribución de las probabilidades predichas",plot=g1),list(titulo="Influencia de las observaciones",plot=g2))
  } else {
    dfl <- data.frame(observado=factor(r$observado),predicho=factor(r$pred_clase))
    g1 <- ggplot(dfl,aes(x=observado,fill=predicho)) + geom_bar(position="fill",width=.68,colour=NA) + escala_fill_allqu() + labs(title="Clasificación observada y predicha",x="Categoría observada",y="Proporción",fill="Predicha") + tema_allqu_grafico()
    graficos <- list(list(titulo="Clasificación del modelo",plot=g1))
  }
  exportar_informe_diagnostico_word(
    allqu_detalle_regresion(r), file, analisis=switch(r$tipo,lineal="Regresión lineal",logistica="Regresión logística binaria",ordinal="Regresión ordinal",multinomial="Regresión multinomial"),
    variables=paste(c(r$etiqueta_y,r$etiquetas_x),collapse=", "),
    decision="El informe documenta las condiciones diagnósticas del modelo ajustado y las alertas que deben considerarse al interpretar sus coeficientes.",
    graficos=graficos, incluir_graficos=isTRUE(incluir_graficos)
  )
}

allqu_graficos_regresion <- function(r) {
  if (r$tipo == "lineal") {
    dfres <- data.frame(ajustado=r$pred,residuo=r$resid,cook=r$cook,indice=seq_along(r$resid))
    list(
      ggplot2::ggplot(dfres,ggplot2::aes(sample=residuo)) + ggplot2::stat_qq() + ggplot2::stat_qq_line(color="#203F59") + ggplot2::labs(title="Q-Q de residuos") + tema_allqu_grafico(),
      ggplot2::ggplot(dfres,ggplot2::aes(x=ajustado,y=residuo)) + ggplot2::geom_point(alpha=.7,color="#6FA0B8") + ggplot2::geom_hline(yintercept=0,linetype=2,color="#20B89A") + ggplot2::geom_smooth(method="loess",se=FALSE,color="#203F59") + ggplot2::labs(title="Residuos frente a ajustados",x="Valores ajustados",y="Residuos") + tema_allqu_grafico(),
      ggplot2::ggplot(dfres,ggplot2::aes(x=indice,y=cook)) + ggplot2::geom_col(width=.68,fill="#BFD7E2",color="#6FA0B8",linewidth=.30) + ggplot2::geom_hline(yintercept=4/r$n,linetype=2,color="#20B89A") + ggplot2::labs(title="Distancia de Cook",x="Caso",y="Distancia de Cook") + tema_barras_allqu()
    )
  } else if (r$tipo == "logistica") {
    dfl <- data.frame(probabilidad=r$probs,evento=factor(r$ybin),cook=r$cook,indice=seq_along(r$probs))
    list(ggplot2::ggplot(dfl,ggplot2::aes(x=indice,y=cook)) + ggplot2::geom_col(width=.68,fill="#BFD7E2",color="#6FA0B8",linewidth=.30) + ggplot2::geom_hline(yintercept=4/r$n,linetype=2,color="#20B89A") + ggplot2::labs(title="Distancia de Cook",x="Caso",y="Distancia de Cook") + tema_barras_allqu())
  } else list()
}
