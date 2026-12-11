PROYECTO: RECONSTRUCCIÓN DE CADENAS (SECUENCIAL Y PARALELA)
Lenguaje: Scala 3.9.0

INTEGRANTES: 
- Julian Arley Mosquera cuesta - 2229367- 2724
- Miguel angel osorio amezquita - 2369249 - 2724
- Juan Toro - 2342746 - 2724
- Jorge Castro


1. ESTRUCTURA DEL PROYECTO
- Oraculo: definición del alfabeto (a, c, g, t) y creación del oráculo con retardo configurable.
- ArbolSufijos: estructura inmutable de árbol de sufijos (Trie) y operaciones para insertar,
  construir el árbol y consultar pertenencia de cadenas/subcadenas.
- ReconstCadenas: implementaciones secuenciales (Ingenuo, Mejorado, Turbo, TurboMejorada,
  TurboAcelerada) apoyadas en el patrón `doblar` para la familia Turbo.
- ReconstCadenasPar: implementaciones paralelas equivalentes usando paralelismo de tareas
  (`common.parallel`) en Ingenuo y Mejorado, y paralelismo de datos (`.par` vía `doblarPar`)
  en Turbo, TurboMejorada y TurboAcelerada.
- Pruebas y evaluación: scripts de verificación funcional y mediciones de rendimiento
  con ScalaMeter.

2. REQUISITOS Y EJECUCIÓN
- JDK instalado y `sbt` (configurado para Scala 3.9.0).
- Desde la raíz del proyecto en terminal o IntelliJ IDEA:
    - Compilar todo el proyecto: `sbt compile`
    - Ejecutar pruebas (si están en `src/test`): `sbt test`
    - Ejecutar la clase principal o script deseado desde el IDE o `sbt "runMain <NombreObjeto>"`.

3. SUPUESTOS Y PARÁMETROS CLAVE

4. CONTENIDO DE LA ENTREGA
- Scripts de pruebas y mediciones con ScalaMeter.
- Informe técnico en PDF con diseño, estructuras de datos, técnicas funcionales,
  argumentación de corrección, análisis de paralelismo y evaluación experimental.
