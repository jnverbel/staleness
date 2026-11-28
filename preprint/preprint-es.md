---
title: "Cinco señales publicadas para actualizar metanálisis, aplicadas y evaluadas: un estudio exploratorio y confirmatorio sobre cuándo funcionan y cuándo pueden usarse siquiera"
author:
  - "Javier Núñez — Investigador independiente · ORCID: 0009-0003-9770-4986 · jnverbel@gmail.com"
date: "28 de noviembre de 2026"
lang: es
keywords: [actualización de revisiones sistemáticas, metanálisis, síntesis de evidencia, revisiones sistemáticas vivas, señales de vigilancia, reproducibilidad]
---

**Título corto:** Evaluación de señales para actualizar metanálisis

# Resumen

**Antecedentes.** Entre 1999 y 2007 se publicaron cinco señales estadísticas
para detectar revisiones sistemáticas desactualizadas, comparadas una junto a
otra una sola vez sobre 80 revisiones Cochrane no significativas (Kappa = 0,14).
No existía ninguna implementación reutilizable para repetir ni auditar esa
comparación.

**Métodos.** Implementamos las cinco señales en el paquete abierto de R
`staleness` y las evaluamos en dos brazos. El brazo A (exploratorio) reproduce
los cinco detectores a lo largo de 185 cortes anuales de 17 metanálisis
longitudinales de `metadat`. El brazo B (confirmatorio, bajo protocolo
congelado) evalúa los tres detectores de estimación resumida sobre 560 pares
consecutivos comparables de versiones Cochrane (extraídos de 6.686
actualizaciones en Europe PMC) frente a cambios registrados de conclusión,
seguido de una auditoría *post hoc* de seis brazos (933 pares multi-desenlace;
230 con ensayos nuevos).

**Resultados.** En el brazo A, el 91 % de los cortes tenían un metanálisis
previo ya significativo, dejando indefinidos los métodos de Barrowman y Sutton
en 13 y 12 de las 17 revisiones. El cociente cuantitativo de Ottawa divide por
la reducción relativa del riesgo previa, diverge cerca del nulo y dispara en el
64 % de simulaciones nulas sin cambio (especificidad de 0,14 en una revisión
nula). La pendiente acumulada de Mullen carece de distribución nula válida y
disparó en 209 de 300 series sin cambio. En el brazo B, `rcma`, `ottawa` y
`barrowman` dispararon en el 1,5 %, 6,2 % y 4,8 % de los pares respondidos; bajo
etiquetados preespecificado, corregido por prevalencia, libre de modelos de
lenguaje con vocabulario controlado de Cochrane (prevalencia de 8,6 %) y con
crecimiento de ensayos, la sensibilidad nunca superó 0,21 frente a la meta de
0,60.

**Conclusiones.** Los disparadores aislados basados en el efecto combinado
fallan por restricción de dominio, inestabilidad algebraica, distribución nula
inválida e insensibilidad ante cambios cualitativos o de certeza. El programa,
los barridos y el corpus son abiertamente reproducibles.

**Palabras clave:** actualización de revisiones sistemáticas; metanálisis;
revisiones sistemáticas vivas; señales de vigilancia; síntesis de evidencia;
reproducibilidad.

# Puntos destacados

## Qué se sabe ya

- Cinco señales estadísticas propuestas entre 1999 y 2007 buscan detectar cuándo
  un metanálisis ha quedado desactualizado a partir de estimaciones resumidas o
  acumuladas, y se compararon una sola vez en 2012 sobre 80 revisiones Cochrane
  no significativas (Kappa = 0,14).
- Los programas operativos de vigilancia y las listas de consenso tratan el
  cambio cuantitativo como una entrada más junto al juicio clínico, los daños
  emergentes y la certeza de la evidencia, pero no existía software abierto para
  auditar cómo se comportan en la práctica esos disparadores estadísticos.

## Qué aporta este estudio

- Entregamos `staleness`, la primera implementación abierta en R y banco de
  evaluación retrospectiva de las cinco señales publicadas, construida sobre
  `metafor` y diseñada para separar inaplicabilidad de dominio, veredictos
  negativos y circularidad con el criterio evaluado.
- Dos señales (`barrowman` y `simulation`) no están definidas en el 91 % de los
  cortes históricos no preseleccionados porque el metanálisis previo ya es
  significativo; el cociente de reducción relativa del riesgo de Ottawa diverge
  cerca del nulo (64 % de falsas alarmas en series nulas sin cambio); y la
  pendiente acumulada de Mullen carece de distribución nula válida (69,7 % de
  falsas alarmas).
- En una evaluación confirmatoria preespecificada de 560 pares de actualización
  Cochrane —reforzada por una auditoría *post hoc* de seis brazos con desenlace
  libre de modelos de lenguaje (prevalencia de 8,6 %), 933 pares multi-desenlace
  y 230 actualizaciones con ensayos nuevos— los tres detectores resumidos
  disparan en 1,5 %–6,2 % de los pares y nunca superan 0,21 de sensibilidad.

## Impacto potencial para los lectores de *Research Synthesis Methods*

- Los grupos de revisión y desarrolladores de guías no deben apoyarse en
  disparadores aislados del efecto combinado para priorizar actualizaciones; la
  vigilancia cuantitativa requiere combinar crecimiento de estudios e
  información con señales clínicas cualitativas y de certeza GRADE.
- Quienes propongan nuevas reglas de actualización disponen ahora de un paquete
  de referencia en R, una serie longitudinal de prueba y un corpus reconstruible de
  actualizaciones Cochrane para calibrar señales candidatas sin sesgo de mirada
  al futuro ni circularidad.

---

# 1. Introducción

Un metanálisis es una fotografía, no un hecho permanente. La evidencia se
acumula de forma gradual y selectiva en el tiempo —mediante sesgo de retardo
temporal clásico e inverso, patrones temporales no monótonos y ventanas
anómalas localizadas [@xing2026]— y alrededor de una cuarta parte de las
revisiones sistemáticas quedan desactualizadas a los dos años de publicadas, y
la mitad a los cinco y medio [@shojania2007]. Decidir
*cuándo* una revisión concreta necesita actualizarse sigue siendo en buena
medida una cuestión de juicio: los sistemas operativos de vigilancia de
agencias combinan búsquedas abreviadas y revisión clínica experta con señales
cuantitativas [@chung2012; @ahmadzai2013], la lista de comprobación de consenso
[@garner2016] trata la estimación combinada como una entrada entre varias, y
las revisiones sistemáticas vivas [@elliott2014; @elliott2017] acompañan la
vigilancia continua con fronteras secuenciales de control de error
[@higgins2011; @wetterslev2008; @simmonds2017].

Antes de que maduraran esos marcos, se propusieron cinco señales estadísticas
autónomas para informar la parte cuantitativa de esa decisión, publicadas entre
1999 y 2007: el metanálisis acumulativo recursivo [@ioannidis1999;
@ioannidis2001], los indicadores de suficiencia y estabilidad [@mullen2001], el
criterio de razón de participantes de Barrowman [@barrowman2003], la mitad
cuantitativa del método Ottawa [@shojania2007] y la simulación de potencia
prospectiva [@sutton2007].

Se han ejecutado uno junto a otro exactamente una vez. Pattanittum y
colaboradores [@pattanittum2012] aplicaron los cinco a 80 revisiones Cochrane
y reportaron que dos no marcaron absolutamente nada, mientras que los tres que
sí discriminaron —Ottawa marcando 34 revisiones, el metanálisis acumulativo
recursivo 7 y Barrowman 7— concordaron con un Kappa de 0,14, indistinguible
del azar. Solo una revisión fue marcada por los tres a la vez.

Ese resultado lleva más de una década sin examinarse, y la razón es prosaica.
Cada método se publicó como una descripción en un artículo, y no pudimos
encontrar ninguna implementación reutilizable de ninguno. Una búsqueda en los
metadatos de los 24.734 paquetes de CRAN, hecha el 2026-08-09, no devuelve
ninguna implementación del método Ottawa, de Barrowman, ni del metanálisis
acumulativo recursivo como diagnóstico de actualización; cada coincidencia
sobre esos nombres es un falso positivo, y todas quedan adjudicadas una por
una en `inst/cran-search/` del paquete. La afirmación es *no encontramos
ninguna*, no *no existe ninguna*: la búsqueda lee metadatos de paquetes y no
código fuente, y el propio `metafor` no coincide ni con «cumulative
meta-analysis» ni con «fail-safe» en sus propios metadatos, aun exportando
`cumul()` y `fsn()`.

La consecuencia es que un equipo que quiera saber en qué señal de
actualización confiar tiene primero que reimplementar cinco métodos a partir
de prosa, y cada reimplementación es una oportunidad nueva de diferir de todas
las demás.

Este artículo reporta qué ocurre cuando los cinco se implementan una vez, en
abierto, y se ejecutan contra historia real. Los hallazgos son en su mayoría
negativos, y el más útil trata de **cuándo pueden usarse siquiera los métodos**
antes que de si aciertan.

# 2. Qué establece este estudio y qué no

Enunciamos las cotas antes que los resultados, porque califican cada cifra que
sigue.

**Los objetivos de evaluación no son desenlaces.** El brazo A contrasta cada
detector con tres definiciones operativas de que la estimación combinada se
movió entre un punto de corte y un objetivo posterior. Ninguna de las tres
observa lo que un equipo de revisión hizo, si cambió alguna recomendación, ni
si alguien resultó perjudicado por actuar sobre la estimación antigua. Una
sensibilidad de 0,32 significa por tanto «coincidió con un criterio declarado
sobre la estimación el 32 % de las veces», no «acertó el 32 % de las veces».
Dos de los tres comparten un numerador idéntico y difieren solo en qué error
estándar los divide, así que son una distancia en dos escalas y no
comprobaciones independientes; el acuerdo entre ellos es lo esperable y el
desacuerdo es el caso informativo.

**El brazo A son 17 revisiones y no hay nada retenido.** Las 17 son lo que
sobrevive de las 110 tablas de `metadat`, y 54 de las 93 exclusiones caen por
una sola causa: el conjunto de datos no registra el año de publicación por
estudio. Los que sí lo registran tienden hacia los clásicos bien curados, de
modo que las 17 son una muestra de conveniencia cuya selección puede
correlacionar con lo que se mide, en una dirección que desconocemos. Toda
cifra del brazo A se genera y se enuncia sobre esas mismas 17.

**Dos de los cinco detectores no son reproducciones literales.** La mitad de
estabilidad del método de suficiencia se sustituye por un estadístico de punto
de cambio, por las razones del §5.3, y la sustitución va en el nombre de la
función. El detector de simulación simula efectos por estudio y no
participantes individuales, siguiendo la operacionalización de potencia
condicional del Apéndice S1 de @pattanittum2012 en lugar de la varianza
predictiva completa de @sutton2007 y @higgins2009 (bajo la cual la varianza
epistémica del metanálisis previo eleva la potencia hacia 1 ante ensayos
futuros grandes incluso en un nulo exacto), y declina metanálisis previos de
dos estudios donde una distribución *t* con `k - 1` grados de libertad degenera
en una Cauchy. Ambas desviaciones están medidas; ninguna está oculta.

**El brazo B no alcanza los datos por estudio.** El texto completo de Cochrane
está tras un muro de pago, y las tablas de análisis están ausentes del texto
completo disponible en abierto en Europe PMC (comprobado en cinco revisiones:
ninguna tabla de datos en ninguna). El grano más fino disponible a escala es
por tanto la estimación combinada, lo que da soporte a `rcma`, `ottawa` y
`barrowman`, y no a `sufficiency_changepoint` ni a `simulation`. Eso es una
propiedad del acceso a los datos, no del diseño.

# 3. Métodos

## 3.1 Implementación

Los cinco detectores están implementados en `staleness`, un paquete de R con
licencia MIT construido enteramente sobre `metafor` [@viechtbauer2010] para el
ajuste de modelos. Las corrientes temporales de evidencia pueden construirse a
partir de una tabla de estudios validada (`validate_stream_data()` y
`stream_from_data()`, que imponen controles explícitos de procedencia y
dependencia antes de ajustar) o de un modelo `rma.uni` existente
(`evidence_stream()`). Cada detector es una función pura con una firma común y
devuelve un veredicto, una señal y un registro de detalle. Un detector que no
puede responder devuelve `not_applicable` y no `current`, de modo que
abstenerse nunca se contabiliza como acierto.

La retroevaluación (*backtesting*) reajusta el metanálisis en cada punto de
corte a partir de los estudios disponibles en esa fecha, así que ningún
detector ve evidencia que todavía no existía. Los cortes demasiado próximos al
final de la serie como para tener un futuro observable se marcan como
censurados y se excluyen de las métricas, en lugar de contrastarse contra un
objetivo que no puede conocerse.

Cuando un procedimiento publicado resulta ambiguo, la lectura adoptada se
declara y se justifica a partir de ejemplos trabajados en la literatura que lo
aplica, en vez de elegirse por conveniencia. El §5.2 recoge el caso donde esto
más importó.

## 3.2 Brazo A: barrido histórico con datos por estudio

Se cribó cada tabla de `metadat` exigiendo año de publicación por estudio, una
medida de efecto de dos grupos construible con `escalc()`, al menos ocho
estudios, un solo efecto por par estudio-año, y al menos tres cortes no
censurados. Sobrevivieron diecisiete. Cada una se retroevaluó con un único
juego de parámetros (`horizon = 3`, `window = 5`, `min_k = 3`) para que la
comparación fuera equivalente, y los cinco detectores se ejecutaron en cada
corte anual.

## 3.3 Brazo B: cadenas de versiones con un desenlace editorial

Cochrane asigna a cada revisión un identificador estable y a cada versión un
sufijo dentro del DOI: `10.1002/14651858.CD005343.pub7` es la revisión
`CD005343`, versión 7. Agrupar por identificador y ordenar por sufijo
reconstruye por tanto el historial completo de versiones de una revisión solo
a partir de metadatos, sin ninguna consulta adicional; Crossref expone además,
de forma independiente, las relaciones `update-to` y `updated-by` con fechas.

Cosechamos 17.247 versiones de revisiones de la API REST abierta de Europe
PMC, que cubren 9.862 revisiones distintas. De ellas, 4.132 tienen más de una
versión y aportan por tanto los 6.686 pares consecutivos que representan una
actualización; el resto tiene una sola versión y no puede aportar ninguno. La
sección de conclusiones de los autores está presente en el resumen gratuito de
cada versión, lo que da la posición editorialmente registrada en ambos
extremos de un par.

Comparar estimaciones combinadas a lo largo de un par exige que ambas citen el
mismo desenlace. Exigimos la misma medida de efecto y una similitud textual de
al menos 0,80 entre las palabras que preceden a cada estimación; 746 pares lo
cumplen, de los cuales 560 llevan además conclusiones en ambos extremos.

Nada del brazo B toca cochranelibrary.com. Toda la entrada la sirve Europe PMC
bajo sus términos normales, así que cualquiera puede reconstruir el corpus sin
suscripción: de `corpus/01-harvest.py` a `corpus/03-screen.py` lo regeneran,
aunque las cifras se mueven a medida que Cochrane publica versiones nuevas, y
`key.json` fija los 120 pares codificados. Las salidas del corpus —los
resultados congelados del análisis confirmatorio y de los análisis post hoc, y la clave de codificación— están
en el repositorio. Los registros cosechados y los archivos intermedios que se
construyen con ellos no, porque reproducen textualmente pasajes de Cochrane.

## 3.4 El brazo B está retenido para los detectores, y no para el cribado

La cronología registrada en control de versiones respalda esta separación y
hace auditable la historia relevante de la implementación. El comportamiento de
los detectores quedó congelado en el commit `f59bb41` (2026-08-09 19:30 −0500);
el corpus del brazo B se introdujo por primera vez en el commit `c7e9505`
(2026-08-10 07:56 −0500). Desde ese segundo commit, `git diff` reporta **cero
líneas de código cambiadas** en cualquier archivo fuente de detector: las
únicas ediciones son de documentación.

Eso es lo que el repositorio demuestra, y conviene ser exactos sobre sus
límites. El control de versiones muestra que ningún comportamiento *versionado*
de detector cambió una vez que el corpus existía; no puede mostrar que ningún
archivo sin versionar ni ninguna exploración externa precediera al
congelamiento. Así que la parte restante es una declaración de los autores y no
una propiedad de la historia: **ningún parámetro, umbral ni interpretación de
un criterio publicado ambiguo se eligió tras inspeccionar el brazo B, y ningún
detector se ha ejecutado siquiera contra él.** La segunda mitad es a su vez
comprobable —nada en `corpus/` invoca un detector, y los registros cosechados
no llevan campo de veredicto— pero la primera descansa en nuestra palabra, y
preferimos decirlo a dejar que un grafo de commits parezca demostrar más de lo
que puede.

El brazo B es por tanto un conjunto genuinamente retenido **para los
detectores**. No lo es para el cribado de conclusiones, que se desarrolló y se
calibró dentro del corpus y está validado solo en la medida en que su muestra
estratificada ha sido codificada. Son dos afirmaciones distintas y no las
mezclamos:

| | estatus |
|---|---|
| Brazo A | desarrollo y exploratorio |
| Brazo B, evaluación de detectores | retenido |
| Brazo B, cribado de conclusiones | desarrollo, parcialmente validado |

La consecuencia es que una evaluación confirmatoria de los detectores no exige
reunir evidencia nueva. Exige especificar el análisis antes de ejecutarlo, y esa
especificación ya existe: `corpus/PROTOCOL.md` fija la unidad y el estimando,
qué detectores son evaluables y por qué, la separación en tres de
elegible-y-respondió, elegible-pero-se-abstuvo y no-evaluable, el desenlace y
dos análisis de sensibilidad preespecificados para su validación parcial, las
exclusiones, la incertidumbre agrupada por revisión y —antes de ejecutar nada—
qué contaría como resultado positivo, negativo e inconcluyente.

Está escrito de modo que el argumento de este artículo no dependa de cuál de
los tres resultados ocurra, que es la condición bajo la cual vale la pena
gastar evidencia retenida. **Se ejecutó una sola vez el 2026-08-22, y el §5.6
reporta el resultado** — junto con el defecto hallado después en su umbral de
desenlace y una auditoría *post hoc* de seis brazos que somete a prueba cada
supuesto del diseño.

# 4. Reproducibilidad

Tres barridos regeneran toda afirmación cuantitativa de más abajo a partir de
fuentes públicas: `inst/applicability/` produce el brazo A,
`inst/calibration/` regenera cada figura de calibración desde sus semillas
originales **y reconstruye los estadísticos que fueron reemplazados**, de modo
que el antes y el después puede volver a derivarse en lugar de aceptarse de
palabra, y `corpus/` reconstruye el brazo B en unos diez minutos.

El paquete lleva 1.413 comprobaciones de prueba y el corpus 38 pruebas, con la
prueba de mutación como estándar: para cada guarda, se modifica el código y se
exige que la prueba se ponga en rojo. Se reporta porque detectó errores que la
lectura no detectó, incluidos cuatro en la tubería del corpus descritos en el
§5.5.

# 5. Resultados

## 5.1 Dos de los cinco detectores son estructuralmente incapaces de responder

A lo largo de las 17 revisiones del brazo A y sus 185 cortes anuales, **168
cortes (91 %) tenían un metanálisis previo ya significativo**. En 11 de las 17
revisiones, todos los cortes lo tenían.

Tanto `barrowman` como `simulation` exigen un previo no significativo: el
primero pregunta cuántos participantes harían falta para alcanzar
significación, y el segundo simula la potencia del siguiente lote para
lograrla. Ninguna de las dos preguntas está definida una vez que el previo ya
es significativo. Por eso solo pueden interrogarse en **4 y 5 de las 17
revisiones**, respectivamente.

| Detector | ¿Publicado? | Puede responder | Sensibilidad media | Revisiones con cero |
|---|---|---|---|---|
| `ottawa` | tal cual | 17 de 17 | 0,320 | 8 |
| `rcma` | tal cual | 17 de 17 | 0,309 | 9 |
| `barrowman` | tal cual | **4 de 17** | 0,167 | 2 de 3 |
| `simulation` | nivel de efecto | **5 de 17** | 0,167 | 2 de 3 |
| `sufficiency_changepoint` | **sustituto** | 17 de 17 | 0,041 | 11 |

La segunda columna no es decoración. `sufficiency_changepoint` ejecuta un
estadístico que su fuente nunca describió, así que **0,041 es una propiedad de
nuestro sustituto y no aporta ninguna información sobre el método de
suficiencia publicado** —cuyo propio estadístico de estabilidad se muestra en
el §5.3 que carece de distribución nula válida y por tanto no tiene
sensibilidad significativa que reportar—. `simulation` simula efectos y no
participantes. Ninguna de las dos filas puede leerse como evidencia sobre el
procedimiento al que su nombre alude, y ninguna conclusión de más abajo lo
hace.

Esto no es un hallazgo sobre que esos métodos estén equivocados. Es un
hallazgo sobre cuándo pueden usarse, y era **invisible para la comparación
publicada porque sus 80 revisiones se seleccionaron por tener un resultado
combinado no significativo** — la única cohorte en la que esos dos detectores
siempre pueden interrogarse.

La cifra no depende de la configuración de la retroevaluación: ejecutado con
`horizon = 6`, el barrido devuelve las mismas 17 revisiones, los mismos 168 de
185 cortes y la misma cobertura. Eso es esperable antes que tranquilizador
—que un previo ya fuera significativo es un hecho sobre la evidencia en un
corte— pero significa que el hallazgo es una propiedad de las revisiones y no
de esta parametrización.

## 5.2 El criterio de efecto de Ottawa es inestable justo donde el método debe usarse

El método Ottawa enuncia sus señales cuantitativas como «cambios en la
significación estadística o cambios relativos en la magnitud del efecto de al
menos el 50 %» [@shojania2007]. La formulación no dice *de qué*, y la elección
importa: las dos lecturas dan detectores materialmente distintos.

Dos aplicaciones independientes la resuelven del mismo modo, sobre datos que
pueden comprobarse. Pattanittum et al. [@pattanittum2012], tabla 1, calcula el
cambio sobre las *reducciones* relativas del riesgo, `(1 − RR_new) /
(1 − RR_prev)`; de las diez revisiones con el mayor indicador Ottawa del
apéndice de ese estudio, las diez disparan bajo esa lectura y ninguna dispara
bajo el cociente de las razones de riesgo. Mickenautsch y Yengopal
[@mickenautsch2013] trabajan dos ejemplos más —RR de 2,10 a 1,51 y RR de 2,61
a 1,66— describiendo ambos, con sus propias palabras, como «un cambio en el
tamaño relativo del efecto de más del 50 %». Ninguno lo cumple sobre el
cociente de los efectos (0,719 y 0,636) ni como cambio porcentual de la
estimación (28 % y 36 %); una cuarta lectura candidata, el cambio expresado
sobre la estimación *nueva*, da 39 % y 57 %, y por tanto supera el umbral en un
ejemplo y no en el otro. Solo el cociente de reducciones del riesgo encaja en
los cuatro ejemplos trabajados de los dos artículos.

La corrección arrastra un hallazgo. El denominador `1 − RR_prev` tiende a cero
a medida que el efecto previo se acerca a la ausencia de efecto, de modo que el
criterio es inestable precisamente sobre los metanálisis nulos a los que el
método apunta (figura 1). Sobre evidencia simulada que **no contiene cambio alguno**, la
señal de efecto dispara en el **64 % de las muestras bajo un efecto nulo** y en
el **0 %** una vez que el efecto es real y preciso. Confirmado fuera de
simulación en `metadat::dat.laopaiboon2015`, una revisión nula donde la
especificidad de este detector cae a **0,14** mientras los otros cuatro se
mantienen en 1,00.

![**Figura 1.** El criterio de efecto de Ottawa tal como está escrito, `(1 - RR_new) / (1 - RR_prev)`, para una actualización que mueve el riesgo relativo combinado hacia el beneficio en una cantidad pequeña y fija *d*. El cociente vale `1 + d / (1 - RR_prev)`, así que entra en la zona de disparo (sombreada, al menos 1,5) en cuanto el previo queda a menos de *2d* de la ausencia de efecto: cuanto más débil el efecto previo, menor el cambio que lo dispara. Un movimiento igual en sentido contrario da `1 - d / (1 - RR_prev)` y cruza el límite inferior de 0,5 en el mismo punto. Generada por `preprint/figures/figures.R`.](figures/fig1-ottawa-ratio.png){alt="Gráfico de líneas del cociente de Ottawa frente al riesgo relativo combinado previo, de 0,4 a 1. Tres curvas, para actualizaciones que mueven el riesgo relativo en 0,02, 0,05 y 0,10, suben despacio desde poco más de 1 con un previo de 0,4 y luego con fuerza al acercarse a 1, y entran en la zona sombreada de disparo por encima de 1,5 con previos de 0,96, 0,90 y 0,80 respectivamente." width="100%"}

Esto no es un artefacto de implementación; se sigue del criterio tal como está
escrito. Explica además la comparación publicada: Ottawa marcó 34 de 80
revisiones donde el metanálisis acumulativo recursivo y Barrowman marcaron 7
cada uno, sobre una cohorte de metanálisis nulos por criterio de inclusión.

No lo corregimos. Corregirlo supondría implementar un método distinto, y el
propósito del ejercicio es averiguar cómo se comportan los publicados. Lo que
sí corregimos es el silencio: el veredicto ahora reporta el denominador por el
que dividió, y señala cuándo ese denominador está cerca de cero.

## 5.3 El estadístico de estabilidad de la suficiencia carece de distribución nula válida

La mitad de estabilidad del método de suficiencia se describe como la
«pendiente absoluta de la regresión lineal ajustada sobre los efectos de
tratamiento acumulados frente al incremento de información»
[@pattanittum2012]. Tomada al pie de la letra, la regla es degenerada —sobre
datos continuos esa pendiente nunca es exactamente cero— así que alguna regla
de significación tiene que ocupar su lugar.

Se probaron y se midieron tres implementaciones:

1. **La prueba *t* de mínimos cuadrados.** Una media acumulada está
   autocorrelacionada casi perfectamente por construcción y converge sobre el
   efecto combinado por la ley de los grandes números, de modo que la prueba
   detecta *convergencia* y reporta *inestabilidad*. Sobre 300 muestras de
   evidencia genuinamente inmóvil devolvió `out_of_date` **209 veces**, donde
   `rcma` y `ottawa` no lo devolvieron ninguna.

2. **Permutar el orden de los estudios, conservando la pendiente.** Esto lleva
   la tasa de falsas alarmas a 16 de 300, nominal en promedio, pero la
   pendiente de una serie acumulada está dominada por sus primeros puntos, así
   que un cambio *tardío* no puede superar la nula de permutación: la potencia
   frente a diez estudios nuevos con RR de 0,30 fue de **1 entre 200**, y caía
   a cero a medida que el desplazamiento crecía. Peor aún, la nula de
   permutación es en sí misma inválida cuando las varianzas de los estudios
   cambian a lo largo del tiempo calendario: con ensayos pequeños al principio,
   grandes después y ninguna deriva en absoluto, disparó en el **28 %** de las
   muestras, y sobre un esquema de 20 ensayos pequeños seguidos de 10 grandes,
   en el **42 %**.

3. **Un estadístico de punto de cambio** —la mayor diferencia estandarizada
   entre los estudios anteriores y posteriores a cualquier división—
   contrastado contra la misma nula de permutación por orden. Falsas alarmas
   15 de 300 (5,0 %); potencia de 200 de 200 frente a diez estudios nuevos en
   cada uno de cuatro tamaños de efecto; y la tasa de falsas alarmas sin
   deriva bajo heterocedasticidad baja a 5,3 %, 6,7 % y 6,7 % en los esquemas
   que arriba produjeron 28 % y 42 %.

El tercero es lo que ejecuta el paquete, y el detector se llama
`sufficiency_changepoint()` y no `sufficiency()` para que la sustitución sea
visible en el punto de llamada y en toda tabla de resultados. La pendiente
publicada se sigue calculando y devolviendo como diagnóstico; no decide nada.

El sustituto tampoco está uniformemente calibrado, y reportamos dónde falla con
el mismo cuidado con que reportamos dónde falla el original. A lo largo de once
regímenes de varianza la tasa de falsas alarmas va del 2,4 % (conservadora) al
11,1 %, aproximadamente el doble de lo nominal, con el peor caso en una rampa
de precisión monótona y suave de 650 a 1. El patrón no es la dirección de la
tendencia —crecimiento y decrecimiento son igual de malos— sino su suavidad,
monotonía y rango: las mismas varianzas de `dat.bcg` reordenadas de forma
creciente llevan la tasa de 5,0 % a 9,4 %, que es la demostración más limpia
de que lo que importa es la disposición y no los números.

Un segundo límite importa más para la interpretación, y es el único punto en
que este artículo corrige una cifra que el propio paquete había publicado. El
estadístico es un máximo sobre puntos de división, y la división que aísla un
único estudio está entre ellos, así que un solo estudio discordante que llegue
último puede cargarlo. Medido por `inst/persistence/persistence.R` sobre 400
réplicas por celda, contra una línea base sin atípico alguno:

| k | sin atípico | un estudio a 5 EE, último | un estudio a 5 EE, en medio |
|---|---|---|---|
| 20 | 0,050 | 0,035 | 0,005 |
| 30 | 0,052 | 0,207 | 0,003 |
| 40 | 0,043 | 0,395 | 0,000 |

El efecto es real y crece con `k` —con 40 estudios, un único estudio final
discordante fuerza `unstable` unas ocho veces más a menudo que el azar— pero
está confinado a los estudios que llegan **últimos**. Uno situado en mitad de
la serie no hace prácticamente nada, porque la división que lo aísla deja
bloques grandes a ambos lados.

Una versión anterior de esta afirmación, en la documentación del paquete,
reportaba tasas mucho más altas (0,995 con `k` = 40) y sostenía que un estudio
así fuerza `unstable` «casi siempre a partir de `k` = 25 aproximadamente». No
pudimos reproducir esas cifras. Una reimplementación independiente que coincide
exactamente con el estadístico que envía el paquete en 200 entradas aleatorias,
y que reproduce la fila de control sin atípico, devuelve entre 0,44 y 0,48 con
`k` = 40 cuando el último estudio se fija a cinco errores estándar de la media
exacta (frente a 0,395 en `persistence.R`, que suma el desplazamiento de cinco
errores estándar sobre la propia extracción normal de ese estudio), y se satura
cerca de 0,55 incluso con veinte. La tabla documentada no tenía ningún guion
generador en el repositorio, que es por lo que sobrevivió; las cifras de arriba
sí lo tienen, y la afirmación cualitativa —que en la cola esto es en buena
medida un detector de un solo atípico— sobrevive con ellas, mientras que la
magnitud no.

### Una regla de persistencia arregla la mayor parte

Si un desplazamiento tiene que persistir para contar, la división que aísla un
solo estudio deja de estar disponible. Exigir que ambos lados de una división
tengan al menos `r` estudios da, promediando sobre `k` = 20, 30 y 40:

| r | deriva detectada | un atípico, último | un atípico, en medio | sin cambio |
|---|---|---|---|---|
| 1 (el que se envía) | 0,802 | 0,212 | 0,003 | 0,048 |
| 2 | 0,815 | 0,226 | 0,003 | 0,051 |
| 3 | 0,825 | 0,147 | 0,006 | 0,054 |
| 5 | 0,845 | **0,083** | 0,013 | 0,052 |

Exigir cinco es estrictamente mejor sobre esta evidencia: la potencia frente a
un desplazamiento tardío real sube un poco (de 0,802 a 0,845), el falso
positivo por un solo atípico cae a menos de la mitad (de 0,212 a 0,083), y la
calibración sin cambio queda intacta (de 0,048 a 0,052). Con `k` = 40 la tasa
del atípico baja de 0,395 a 0,090.

No lo hemos adoptado. La medición son cuatro regímenes sobre evidencia simulada
con un solo esquema de varianza, y el paquete envía el estadístico que estos
resultados cuestionan en vez del que favorecen, porque cambiarlo con la fuerza
de un único experimento repetiría el error que esta misma sección documenta.
Queda enunciado como la siguiente prueba a correr, junto con el guion que la
corre.

## 5.4 Un desenlace editorial es alcanzable, para tres de los cinco detectores

El brazo B adjunta a cada par de versiones las conclusiones de los autores tal
como quedaron registradas en ambos extremos. De 6.686 pares consecutivos,
4.530 llevan conclusiones en ambos extremos una vez eliminados los registros
duplicados, y 560 llevan además estimaciones combinadas que pueden compararse.

Se aplicó a todos los pares un cribado que combina similitud textual con el
vocabulario controlado de la propia Cochrane —los niveles de certeza de GRADE,
los enunciados estandarizados de matización, y la aparición o desaparición de
«evidencia insuficiente»—, y se extrajo una muestra de 120 estratificada a lo
largo del rango de puntuación, codificada en una única pasada ciega
(`corpus/data/coding/blind.txt`, sin puntuación, banderas ni estrato visibles)
mediante un modelo de lenguaje de gran tamaño (Anthropic Claude; salida
archivada en `corpus/data/coding/codes-claude.json`) frente a las tres
categorías de French et al. [@french2005], para quienes una conclusión cambiada
es la que «altera la sustancia o el significado de una sección o altera la
interpretación», con las reescrituras de estilo explícitamente excluidas.

| Estrato | n | Mayor | Menor | Ninguno | % mayor (IC 95 %) |
|---|---|---|---|---|---|
| Alto | 40 | 34 | 6 | 0 | 85 % (71–93) |
| Medio | 40 | 26 | 14 | 0 | 65 % (50–78) |
| Bajo | 40 | 3 | 20 | 17 | 8 % (3–20) |

El cribado separa con una razón de 11,3, que es lo que lo hace utilizable para
ordenar los pares restantes. La muestra se estratificó en vez de tomarse de la
cabeza del ordenamiento precisamente para que esto pudiera medirse: una
muestra de los N primeros habría mostrado una tasa alta y no habría dicho nada
sobre lo que el cribado deja pasar.

**La tasa resultante del 52 % (sobre la población muestreada de 1.825 pares;
23 % al reponderar sobre los 560 pares comparables) supera el 9 % que French et
al. midieron sobre 254 revisiones actualizadas, y la reportamos como cifra de
trabajo antes que como hallazgo.** Cuatro explicaciones están disponibles, y
una auditoría objetiva en `corpus/07-posthoc-sensitivity.R` acota las dos
principales. Primero pesa la selección: el denominador de French abarca todas
las revisiones actualizadas, mientras que el conjunto muestreado exige un
efecto extraíble en ambos extremos. Segundo, Cochrane reestructuró las
conclusiones en torno a enunciados de certeza GRADE hacia 2011, y un único
codificador basado en modelo de lenguaje sin doble revisión humana tiende a
clasificar reescrituras amplias de plantilla como sustantivas: de los 63 pares
codificados como `major`, 41 presentan un cambio explícito de escalón GRADE,
evidencia insuficiente, dirección o significación, mientras que 20 son
reescrituras amplias con similitud inferior a 0,50. Cuando se prescinde por
completo del codificador automático y del umbral en favor de una regla objetiva
basada únicamente en un cambio explícito del vocabulario controlado de Cochrane
(`certainty_moved`, `no_evidence_flipped` o `no_difference_flipped`), la tasa
de eventos en los 560 pares comparables es del **8,6 % (48/560)** —
prácticamente idéntica al 9 % de French. Por ello evaluamos los detectores más
abajo en ambos extremos de ese espectro.

## 5.5 Lo que las pruebas detectaron y la lectura no

Cuatro defectos de la tubería del corpus fueron silenciosos, y tres de ellos
produjeron salidas bien formadas que habrían entrado en el análisis sin que
nadie lo notara.

Un DOI sin sufijo se leyó como versión 1; dado que Europe PMC guarda varios
registros de índice bajo el mismo DOI pelado, 551 revisiones tenían varios
registros de «versión 1» y 681 pares (9 %) tenían la misma versión en ambos
extremos. Lo que lo destapó fue una **comprobación de rango**: el intervalo
entre versiones salió de −13 años, y un intervalo negativo no puede existir.

142 pares tenían un resumen idéntico byte a byte en ambos extremos. Eso no es
lo mismo que una actualización cuyas conclusiones se sostuvieron —ese caso es
real y frecuente: 662 pares tienen conclusiones idénticas con la sección de
resultados principales visiblemente reescrita— sino el mismo registro llegando
al índice dos veces.

El recuento de pares utilizables para el análisis de detectores se reportó
inicialmente como 1.907 y es 746, porque nada comprobaba que las dos versiones
citaran el mismo desenlace; el 42 % nombra desenlaces claramente distintos y el
12 % ni siquiera comparte medida de efecto. Salió a la luz a partir de un caso
leído a simple vista.

Y 14 pares llevaban un intervalo que no contiene su propia estimación
puntual. Aquí el analizador tenía razón y **los resúmenes publicados están
equivocados**: `MD −2,76; IC 95 % 3,57 a 1,96` con los signos negativos
perdidos, `RD 0,03; IC 95 % −0,01 a −0,07` corriendo al revés. Se rechazan en
vez de repararse, porque adivinar qué dígito está mal inventa datos, y tampoco
se reordenan, porque un signo perdido en ambos extremos no se arregla
intercambiándolos.

Reportamos todo esto porque un corpus ensamblado a partir de metadatos
bibliográficos invita exactamente a esta clase de error, y porque las
comprobaciones que los detectaron fueron sobre todo comprobaciones de rango y
no pruebas sofisticadas.

## 5.6 La evaluación confirmatoria y su auditoría *post hoc*

`corpus/PROTOCOL.md` quedó congelado el 2026-08-10 con su huella SHA-256
registrada, se completó con una enmienda fechada antes de tocar la evidencia
(`corpus/AMENDMENT-01.md`, 2026-08-21) y se ejecutó una sola vez el
2026-08-22. Sobre 560 pares en 483 revisiones:

| detector | elegibilidad | sensibilidad | especificidad | dispara en |
|---|---|---|---|---|
| `rcma` | 1,00 | 0,03 [0,01–0,05] | 1,00 | 1,5 % de 541 |
| `ottawa` † | 0,89 | 0,11 [0,07–0,15] | 0,98 | 6,2 % de 499 |
| `barrowman` | 0,33 | 0,04 [0,00–0,11] | 0,94 | 4,8 % de 62 |

† `ottawa` comparte lógica con un desenlace de cambio de conclusión y queda
marcado como contaminado. El §7 del protocolo exigía sensibilidad y
especificidad de 0,60 con ambos límites inferiores por encima de 0,50 sobre
elegibilidad de 0,50, y fijó de antemano que un resultado negativo era
publicable. El resultado es negativo para los tres.

**El umbral preespecificado de desenlace tenía un defecto propio.** Se fijó
para reproducir la prevalencia reponderada del 52 %, que pertenecía a la
población muestreada de 1.825 pares con efecto en ambos extremos y no al
subconjunto analizado de 560 pares con efectos comparables (donde el 74 % cae
en el estrato bajo y la prevalencia reconstruida es del 23 %). Un primer
reanálisis *post hoc* a la prevalencia corregida del 23 %
(`corpus/06-posthoc-prevalence.R`) deja el veredicto intacto: sensibilidades de
0,03, 0,16 y 0,07 frente a la meta de 0,60, con tasas de disparo idénticas.

**Una auditoría *post hoc* de seis brazos somete a prueba los artefactos de
diseño (`corpus/07-posthoc-sensitivity.R`).** Cuatro objeciones adicionales
aplican al diseño de los 560 pares, y ninguna rescata a ningún detector:

1. *Sesgo de selección del filtro de primer efecto.* Como el 78,2 % de los
   resúmenes con efectos en ambos extremos reportan dos o más estimaciones
   combinadas (mediana 3, media 4,38), exigir similitud ≥ 0,80 solo sobre el
   *primer* efecto selecciona resúmenes no reescritos: el **75,2 % (421/560)**
   de los pares retenidos llevan exactamente la misma estimación puntual e
   intervalo, frente al **11,1 % (140/1.265)** de los excluidos (y solo el
   1,4 % frente al 29,8 % se mueven un 50 % o más en medidas de razón). Al
   emparejar a través de *todos* los efectos extraídos de ambos resúmenes tras
   limpiar recuentos de ensayos y participantes del contexto local de cada
   efecto (**P5**), la muestra crece un 67 % hasta **933 pares en 735
   revisiones**: las tasas de disparo suben apenas a 3,0 %, 10,7 % y 4,4 %, y
   las sensibilidades permanecen en **0,050 [0,029–0,074], 0,172 [0,130–0,217]
   y 0,038 [0,000–0,087]**.
2. *Dominio estricto de Ottawa y eliminación de circularidad numérica.*
   Restringir `ottawa` exclusivamente a `RR` y `OR` (`n = 467`, excluyendo 32
   pares `HR` donde solo su señal de significación podía hablar, **P1**) y
   eliminar `significance_flipped` y `direction_flipped` de `screen.score` para
   dejar un puntaje puramente textual (**P2**) arroja sensibilidades de
   **0,032, 0,168 y 0,071** (P1) y **0,031, 0,159 y 0,037** (P2).
3. *Eliminación completa del codificador de lenguaje y del umbral.* Definir el
   evento directamente por un cambio explícito del vocabulario controlado de
   Cochrane (`certainty_moved`, `no_evidence_flipped` o
   `no_difference_flipped`, **P3**, prevalencia del 8,6 %) arroja
   sensibilidades de **0,021 [0,000–0,070], 0,095 [0,021–0,191] y 0,000
   [0,000–0,000]**.
4. *Separación entre el techo por ausencia de movimiento y la insensibilidad de
   los detectores.* En los 560 pares preespecificados, el 45,3 % de los eventos
   al umbral del 23 % (60,5 % al 52 %; 49,0 % en los 933 pares
   multi-desenlace) tienen una estimación emparejada idéntica, lo que fija un
   techo de sensibilidad de 0,40 a 0,55 en esos conjuntos —en parte por
   actualizaciones sin ensayos nuevos en ese desenlace o movidas por señales
   cualitativas como nuevos daños [@shojania2007; @ahmadzai2013]—. Al
   restringir a actualizaciones donde el número de estudios creció de forma
   documentada (`k_to > k_from`: `n = 99` en **P4**, `n = 230` en **P5b**), el
   techo teórico supera la meta y sube a **0,731** y **0,624**, pero las
   sensibilidades en **P5b** siguen siendo **0,030 [0,007–0,061] en `rcma`,
   0,209 [0,137–0,289] en `ottawa` (especificidad 0,836) y 0,022 [0,000–0,068]
   en `barrowman`**. Donde la estimación no se mueve, ningún disparador basado
   solo en ella puede hablar; donde entran ensayos nuevos y sí se mueve, estas
   tres reglas siguen pasando por alto casi cuatro de cada cinco cambios
   editoriales (figura 2).

![**Figura 2.** Brazo B: sensibilidad de los tres detectores basados en la estimación combinada, con los intervalos de confianza del 95 % guardados en las salidas congeladas, en el análisis primario preespecificado (sobre la línea punteada) y en cada análisis post hoc, frente a la meta preespecificada de 0,60. Ninguna estimación ni ningún límite superior la alcanza; la estimación más alta es la de `ottawa` en P4, 0,21 [0,09–0,35]. Datos: `corpus/data/confirmatory.json`, `posthoc-prevalence.json` y `posthoc-sensitivity.json`; generada por `preprint/figures/figures.R`.](figures/fig2-arm-b-sensitivity.png){alt="Gráfico de puntos con intervalos. Las filas son ocho análisis: el preespecificado y siete post hoc. En todas, los tres detectores, rcma, ottawa y barrowman, tienen sensibilidades entre 0 y 0,21, y todos los intervalos terminan por debajo de 0,36, muy a la izquierda de una línea vertical discontinua en la meta preespecificada de 0,60." width="100%"}

# 6. Discusión

Los resultados son de dos clases y no deben leerse como una sola. `barrowman` y
`simulation` **no están definidos** una vez que el metanálisis previo es
significativo, que es el caso en el 91 % de los cortes de esta muestra. Eso es
una propiedad de las preguntas que formulan —cuántos participantes harían falta
para alcanzar significación, y qué potencia tiene el siguiente lote para
lograrla— y ninguna de las dos es un defecto. Sí significa que, sobre evidencia
tomada como viene, normalmente no pueden interrogarse.

El criterio de efecto de Ottawa y la pendiente de estabilidad de la suficiencia
son otra cosa, porque ambos fallan allí donde sí aplican: el primero tiene un
denominador que tiende a cero precisamente sobre los metanálisis nulos a los
que su método apunta, y el segundo carece por completo de distribución nula
válida. `rcma` es implementable tal como se describe y se comporta sin
sorpresas.

No son métodos nuevos y esto no es una propuesta para reemplazarlos. La
contribución es que la pregunta ahora puede formularse siquiera, de forma
repetida, por cualquiera, sobre cualquier cuerpo de evidencia — y que cuando se
formula, las respuestas son en su mayoría poco halagadoras.

**La cobertura merece ir junto a la sensibilidad y la especificidad, no en una
nota al pie.** La forma convencional de comparar detectores es una tabla de
contingencia, y una tabla de contingencia no tiene casilla para «este método no
tenía derecho a responder». Nuestros resultados sugieren que la primera
pregunta no es cuál detector acierta más, sino *en qué fracción de situaciones
un detector está siquiera definido* — y que esas dos preguntas pueden tener
respuestas opuestas, porque un método que responde rara vez puede lucir
excelente en las pocas ocasiones en que lo hace. Por eso el paquete devuelve
una fila con `n = 0` y métricas `NA` para un detector que nunca aplicó, en vez
de omitirla: así una ausencia es un valor en la tabla y no algo que el lector
tenga que notar.

El resultado de aplicabilidad merece énfasis porque cambia cómo debe leerse la
única comparación existente — y enlaza de forma directa con la disponibilidad
temporal selectiva de la evidencia [@xing2026]. Bajo el sesgo clásico de retardo
temporal, los efectos estadísticamente significativos o de mayor magnitud
suelen difundirse antes mientras que los ensayos nulos o atenuantes llegan
después, por lo que los metanálisis tempranos ya son desproporcionadamente
significativos; los patrones temporales no monótonos y las ventanas anómalas
localizadas violan del mismo modo los supuestos direccionales de pendientes
acumuladas simples o estadísticos de un solo corte. Pattanittum et al. no
hallaron que `barrowman` y `simulation` no marquen nada porque esos métodos
sean insensibles; lo hallaron sobre una cohorte seleccionada por la única
condición bajo la cual esos métodos están definidos. Sobre evidencia tomada
como viene, el problema es más básico: normalmente ni siquiera pueden
interrogarse.

La ruta hacia sistemas más sólidos es coherente con la evolución posterior del
campo. Los sistemas operativos de vigilancia [@chung2012; @ahmadzai2013] y el
método Ottawa completo descansan en señales cualitativas —nuevos daños,
ensayos decisivos opuestos u obsolescencia del comparador— que ningún programa
puede leer de `yi` y `vi`, mientras que las revisiones sistemáticas vivas
abordan las pruebas repetidas mediante fronteras secuenciales [@higgins2011;
@wetterslev2008; @simmonds2017]. El brazo B muestra por qué ambos giros estaban
justificados: incluso sobre 933 actualizaciones emparejadas por desenlace y 230
con incorporación efectiva de ensayos nuevos, los tres disparadores resumidos
pasan por alto entre el 80 % y el 97 % de los cambios de conclusión. Lo que el
brazo B sigue sin alcanzar, porque las tablas de análisis de Cochrane están
tras muro de pago, es la serie por estudio que `sufficiency_changepoint` y
`simulation` requieren.

# 7. Limitaciones

Reenunciadas de forma compacta, porque cada una ya ha calificado un resultado
más arriba.

El brazo A son 17 revisiones, seleccionadas por disponibilidad de datos y no
muestreadas, sin nada retenido; sus cifras son exploratorias. Sus objetivos de
evaluación observan el movimiento de la estimación combinada y no ninguna
decisión, de modo que sus tasas miden concordancia con un criterio declarado.
Dos de los cinco detectores se apartan de su procedimiento publicado, y ambos
quedan nombrados o documentados por ello. El brazo B alcanza solo estimaciones
combinadas de resumen, dando soporte a tres detectores y no a cinco, y evalúa
únicamente la mitad cuantitativa de `ottawa`. Su submuestra de calibración de
120 pares fue codificada en una sola pasada ciega por un modelo de lenguaje
(Anthropic Claude) sin doble codificación humana; aunque una prueba libre de
modelos de lenguaje basada en el vocabulario controlado de Cochrane reproduce
tanto el ~9 % basal de French et al. como el resultado negativo de los tres
detectores, la adjudicación humana independiente sigue siendo deseable antes de
tratar las prevalencias reponderadas como estimaciones autónomas. Asimismo, el
filtro preespecificado de primer efecto selecciona con fuerza resúmenes apenas
editados (75,2 % de estimaciones idénticas); la ampliación a 933 pares
multi-desenlace y el subconjunto con crecimiento de estudios (`k_to > k_from`)
corrigen ese sesgo *post hoc* y no de forma prospectiva.

La corrida confirmatoria añade tres salvedades de protocolo propias: el umbral
primario se fijó con la prevalencia de los 1.825 pares muestreados en lugar de
los 560 analizados; S1 se redujo de 120 a 42 pares tras el filtro de
comparabilidad; y el ancho de intervalo de 0,40 en `classify()`, así como la
inclusión inicial de 32 pares `HR` en `ottawa` (separados en **P1**), quedaron
escritos en el guion de análisis antes de ver resultados pero no en
`PROTOCOL.md`.

# 8. Disponibilidad de datos y programa

El paquete es público y tiene licencia MIT en
<https://github.com/jnverbel/staleness>, archivado en Zenodo bajo el DOI
conceptual `10.5281/zenodo.22050351` (`preprint-v1`: `10.5281/zenodo.22050352`;
`preprint-v2`: `10.5281/zenodo.22057504`). El protocolo preespecificado
(`corpus/PROTOCOL.md`, SHA-256 `c55593ec5ca8eb27…`), la enmienda fechada
(`corpus/AMENDMENT-01.md`), el resultado confirmatorio congelado
(`corpus/data/confirmatory.json`), el reanálisis de prevalencia
(`corpus/06-posthoc-prevalence.R`) y la auditoría metodológica de seis brazos
(`corpus/07-posthoc-sensitivity.R`, `corpus/data/posthoc-sensitivity.json`) se
conservan por separado y son reproducibles desde el repositorio. Los códigos
ciegos de la submuestra de calibración de 120 pares
(`corpus/data/coding/codes-claude.json`) y su clave —revisión, par de versiones,
estrato y puntaje del cribado de cada par codificado
(`corpus/data/coding/key.json`)— se publican, porque una única pasada de un
modelo de lenguaje no puede regenerarse. La hoja de codificación (`blind.txt`)
no se redistribuye, porque reproduce textualmente conclusiones de Cochrane;
puede reconstruirse a mano a partir de la clave y de los registros de Europe PMC
que cosecha `corpus/01-harvest.py`. La integración continua corre las 1.413
comprobaciones del paquete en ocho plataformas, de R 4.2.3 a R-devel; las 38
pruebas del corpus (`corpus/test_corpus.py`) se corren en local, 25 de ellas,
con dos omitidas, sin los datos cosechados. El brazo A lo regenera
`inst/applicability/applicability.R`, las figuras de calibración
`inst/calibration/calibration.R`, y el brazo B los guiones de `corpus/`. La
búsqueda fechada en CRAN que respalda el §1 está en `inst/cran-search/`.

# Declaración de impacto

Las revisiones sistemáticas sustentan guías clínicas y políticas públicas, pero
decidir cuándo los nuevos ensayos han dejado desactualizada una revisión sigue
careciendo de disparadores cuantitativos validados. Este estudio entrega la
primera implementación abierta de las cinco señales estadísticas publicadas
(1999–2007) y las evalúa sobre metanálisis históricos no preseleccionados y
6.686 actualizaciones de revisiones Cochrane. Mostramos que dos métodos no
pueden aplicarse en el 91 % de los cortes históricos, otros dos descansan en
cantidades algebraicamente inestables o estadísticamente inválidas, y los
disparadores resumidos omiten más de tres cuartas partes de los cambios
registrados de conclusión en todos los análisis, estableciendo un banco abierto para métodos futuros.

# Declaraciones

**Contribuciones de autoría.** Javier Núñez: Conceptualización, Metodología,
Software, Validación, Análisis formal, Investigación, Curaduría de datos,
Redacción – borrador original, Redacción – revisión y edición.

**Agradecimientos.** `staleness` se apoya en `metafor` [@viechtbauer2010] para
la estimación metanalítica y en `metadat` para los conjuntos históricos de
datos, y el brazo B emplea registros bibliográficos abiertos de Europe PMC.

**Financiación.** Esta investigación no recibió subvención específica de
ninguna agencia de financiación de los sectores público, comercial ni sin ánimo
de lucro.

**Conflicto de intereses.** El autor declara no tener ninguno.

**Estándares éticos.** Este estudio analiza datos agregados públicos de
revisiones sistemáticas y ensayos clínicos publicados; no involucró
participantes humanos ni animales y no requirió aprobación de comité de ética.

**Declaración sobre inteligencia artificial generativa y tecnologías asistidas
por IA.** Como se documenta en los §§5.4 y 7, la submuestra de calibración de
120 pares del brazo B (`corpus/data/coding/codes-claude.json`) se codificó en
una única pasada ciega sobre `corpus/data/coding/blind.txt` mediante Anthropic
Claude, usado a través de Claude Code el 10 de agosto de 2026, frente a las tres
categorías de @french2005; la versión exacta del modelo y el texto de la
instrucción no se registraron en su momento. Los códigos se publican sin
cambios. La codificación se contrastó contra un
desenlace libre de modelos de lenguaje basado en el vocabulario controlado de
Cochrane en `corpus/07-posthoc-sensitivity.R`. También se emplearon
herramientas de IA generativa (Anthropic Claude y Google Gemini) durante la
ingeniería de software para apoyar la auditoría adversarial de casos borde, la
redacción de pruebas y la edición de prosa. El autor verificó cada cálculo,
guion, prueba, cita y afirmación, y asume la responsabilidad exclusiva por la
integridad del trabajo.

# Referencias
