PROYECTO: RECONSTRUCCIÓN DE CADENAS (PRC)
Fundamentos de Programación funcional y concurrente


AUTORES
  Miguel Angel Osorio Amezquita -> 2369249-2724
  Juan Carlos Toro Cifuentes -> 2342746-2724
  Julian Arley Mosquera Cuesta -> 2229367-2724
  Jorge Luis Castro Scarpetta -> 2517065-2724

Profesor:
  [Juan Fransisco Diaz]


----------------------------------------
1. DESCRIPCIÓN GENERAL
----------------------------------------
Dada la longitud n de una cadena de ADN desconocida (alfabeto a, c, g, t) y un
oraculo que responde si una secuencia es subcadena de ella, se reconstruye la
cadena haciendole preguntas al oraculo. Se implementan cinco soluciones
(Ingenua, Mejorada, Turbo, Turbo mejorada y Turbo acelerada) y una version
paralela de cada una, más un árbol de sufijos (trie) usado por la última.

el código esta escrito en estilo funcional: usando estructuras inmutables,
recursion, reconocimiento de patrones y funciones de alto orden.


-----------------------------------------
2. ARCHIVOS ENTREGADOS
-----------------------------------------
Informe.pdf
    Informe del proyecto: introduccion, estructuras de datos, diseño e
    implementación funcional (tablas de tecnicas), argumentación de corrección,
    evaluación comparativa secuencial vs paralelo y conclusiones.

Readme.txt
    Este archivo.

build.sbt
    Configuración del proyecto (Scala 3.9.0) y dependencias: scala-parallel-
    collections, ScalaTest (solo pruebas) y ScalaMeter (solo benchmarks).

ArbolSufijos/package.scala
    Trie inmutable (Trie, Nodo, Hoja) y las funciones:
      raíz, cabezas, pertenece, adicionar, arbolDeSufijos.

ReconstCadenas/package.scala
    Versiones secuenciales:
      reconstruirCadenaIngenuo, reconstruirCadenaMejorado,
      reconstruirCadenaTurbo, reconstruirCadenaTurboMejorada,
      reconstruirCadenaTurboAcelerada.
    Las tres versiones Turbo comparten la funcion privada `doblar`.

ReconstCadenasPar/package.scala
    Versiones paralelas, con el parametro adicional `umbral`:
      reconstruirCadenaIngenuoPar, reconstruirCadenaMejoradoPar,
      reconstruirCadenaTurboPar, reconstruirCadenaTurboMejoradaPar,
      reconstruirCadenaTurboAceleradaPar.
    Ingenuo y Mejorado usan paralelismo de tareas (common.parallel); las tres
    Turbo usan paralelismo de datos (colecciones paralelas, .par) mediante la
    función privada `doblarPar`.

common/package.scala
Oraculo/package.scala

Hojas de trabajo (worksheets) para probar y medir:
  PruebasArbolSufijos.sc
      Pruebas del arbol de sufijos (incluye el ejemplo {ACAC, CACT} del enunciado).
  PruebasPar.sc
      Pruebas de las 5 versiones paralelas con varios umbrales, comparacion
      contra las secuenciales y tiempos aproximados.
  BenchmarkRecon.scala
      Evaluación comparativa con ScalaMeter;




-------------------------------------
3. REQUISITOS Y EJECUCIÓN
-------------------------------------
  - JDK 11 instalado o superior
  - sbt [versión 1.7.0]
  - Scala 3.9.0 (lo descarga sbt automaticamente según el build.sbt)
  - IntelliJ IDEA



--------------------------------------
4. COMO EJECUTAR
--------------------------------------
4.1 Con IntelliJ IDEA
  1. File > Open, seleccionar build.sbt y elegir "Open as Project".
  2. Esperar a que termine la importacion de sbt.
  3. Para probar: abrir una hoja de trabajo (.sc) de src/main/scala y pulsar
     "Run Worksheet" (Ctrl+Shift+F10 en Windows/Linux, Ctrl+R en Mac).

4.2 Con sbt (terminal, en la carpeta donde esta build.sbt)
    sbt compile  compila los paquetes
    sbt console  consola de Scala con el proyecto cargado

4.3 Evaluación comparativa (tablas del informe)
    Abrir BenchmarkRecon y ejecutarlo. TARDA VARIOS MINUTOS: con un
    oraculo de 1 ms, las versiones Turbo hacen miles de consultas por ejecución.
    Los parametros (n, umbrales, retardo del oraculo, repeticiones) los tiempos de respuesta también
    dependen del hardware del equipo o computador usado.



------------------------------
5. SUPUESTOS Y NOTAS
------------------------------
  - Se asume que las entradas son válidas y
    no se hacen validaciones ni se lanzan excepciones:
      * Ingenuo y Mejorado (secuenciales y paralelas): cualquier n >= 1.
      * Turbo, Turbo mejorada y Turbo acelerada (secuenciales y paralelas):
        n debe ser potencia de 2.
      * El ingenuo recorre 4^n cadenas; solo es practico para n pequeno (n <= 8).
  - El parametro `umbral` de las versiones paralelas se compara con el tamano
    del conjunto SC de cadenas candidatas (en IngenuoPar, con el numero de
    letras que faltan por generar). Con un umbral grande la version paralela
    se ejecuta de forma secuencial.
  - Los resultados de la evaluacion comparativa dependen del equipo (número de
    nucleos, carga de la máquina); en el informe se indican las condiciones de
    medicion.
  - Los cinco paquetes (ArbolSufijos, common, Oraculo, ReconstCadenas y
    ReconstCadenasPar) deben compilar juntos;