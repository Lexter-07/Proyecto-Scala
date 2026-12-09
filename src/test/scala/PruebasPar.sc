import Oraculo.*
import ReconstCadenasPar.*

import scala.util.Random

// ======================================================
// 1. CONFIGURACION DE LAS PRUEBAS
// ======================================================

val random = new Random(42)

val costoOraculo = 0

val umbrales = Seq(1, 2, 4, 8, 64)


// ======================================================
// 2. GENERACION DE SECUENCIAS
// ======================================================

def secAlAzar(long: Int, s: Seq[Char]): Seq[Char] = {
  if (s.length == long) s
  else {
    val indiceAzar = random.nextInt(4)
    secAlAzar(long, alfabeto(indiceAzar) +: s)
  }
}


def secsCortasParaPruebas(n: Int): Seq[Seq[Char]] = for {
  i <- 1 to n
  s = secAlAzar(i, Vector.empty[Char])
} yield s


def secsLargasParaPruebas(n: Int): Seq[Seq[Char]] = for {
  i <- 1 to n
  s = secAlAzar(math.pow(2, i).toInt, Vector.empty[Char])
} yield s


// ======================================================
// 3. FUNCION GENERAL DE VERIFICACION
// ======================================================

def verificar(
               algoritmo: String,
               umbral: Int,
               original: Seq[Char],
               reconstruida: Seq[Char]
             ): Boolean = {

  assert(
    original == reconstruida,
    s"""
       |Error en $algoritmo
       |Longitud: ${original.length}
       |Umbral: $umbral
       |Esperado: ${original.mkString}
       |Obtenido: ${reconstruida.mkString}
       |""".stripMargin
  )

  original == reconstruida
}


// ======================================================
// 4. FUNCIONES DE PRUEBA POR ALGORITMO
// ======================================================


// Algoritmo ingenuo paralelo

def pruebasIngenuoPar(
                       ss: Seq[Seq[Char]],
                       umbral: Int
                     ) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaIngenuoPar(umbral)(s.length, o)
  correcto = verificar("IngenuoPar", umbral, s, r)
} yield (s.length, umbral, s, r, correcto)


// Algoritmo mejorado paralelo

def pruebasMejoradoPar(
                        ss: Seq[Seq[Char]],
                        umbral: Int
                      ) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaMejoradoPar(umbral)(s.length, o)
  correcto = verificar("MejoradoPar", umbral, s, r)
} yield (s.length, umbral, s, r, correcto)


// Algoritmo turbo paralelo

def pruebasTurboPar(
                     ss: Seq[Seq[Char]],
                     umbral: Int
                   ) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaTurboPar(umbral)(s.length, o)
  correcto = verificar("TurboPar", umbral, s, r)
} yield (s.length, umbral, s, r, correcto)


// Algoritmo turbo mejorado paralelo

def pruebasTurboMejoradaPar(
                             ss: Seq[Seq[Char]],
                             umbral: Int
                           ) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaTurboMejoradaPar(umbral)(s.length, o)
  correcto = verificar("TurboMejoradaPar", umbral, s, r)
} yield (s.length, umbral, s, r, correcto)


// Algoritmo turbo acelerado paralelo

def pruebasTurboAceleradaPar(
                              ss: Seq[Seq[Char]],
                              umbral: Int
                            ) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaTurboAceleradaPar(umbral)(s.length, o)
  correcto = verificar("TurboAceleradaPar", umbral, s, r)
} yield (s.length, umbral, s, r, correcto)


// ======================================================
// 5. SECUENCIAS PARA LAS PRUEBAS
// ======================================================

// Casos base

val secVacia = Seq.empty[Char]

val secA = Seq('a')
val secC = Seq('c')
val secG = Seq('g')
val secT = Seq('t')

// Secuencias del enunciado

val sec1 = Seq('a', 'a', 'a', 'a')
val sec2 = Seq('a', 'g', 'g', 'a')

// Secuencias con caracteres diferentes

val sec3 = Seq('a', 'c', 'g', 't')
val sec4 = Seq('t', 'g', 'c', 'a')

// Secuencias de longitud impar

val sec5 = "acg".toVector
val sec6 = "acgca".toVector
val sec7 = "acgtacg".toVector

// Secuencias con caracteres repetidos

val sec8 = "aaaaaaaa".toVector
val sec9 = "tttttttt".toVector

// Secuencias con patrones repetitivos

val sec10 = "acgtacgt".toVector
val sec11 = "agagagag".toVector

// Agrupacion de casos especiales

val casosEspeciales = Seq(
  secVacia,
  secA,
  secC,
  secG,
  secT,
  sec1,
  sec2,
  sec3,
  sec4,
  sec5,
  sec6,
  sec7,
  sec8,
  sec9,
  sec10,
  sec11
)


// Secuencias aleatorias de longitud 1 hasta 8

val ss1_8 = secsCortasParaPruebas(8)


// Secuencias aleatorias de longitud 1 hasta 16

val ss1_16 = secsCortasParaPruebas(16)


// Secuencias aleatorias con longitudes potencia de 2

val ss2_128 = secsLargasParaPruebas(7)


// Secuencias adicionales que no son potencias de 2

val ssLongitudesImpares = for {
  i <- Seq(17, 31, 33, 63, 65, 127)
  s = secAlAzar(i, Vector.empty[Char])
} yield s


// ======================================================
// 6. PRUEBAS FUNCIONALES CON CASOS ESPECIALES
// ======================================================

val casosIngenuoPar = for {
  u <- umbrales
} yield pruebasIngenuoPar(casosEspeciales, u)


val casosMejoradoPar = for {
  u <- umbrales
} yield pruebasMejoradoPar(casosEspeciales, u)


val casosTurboPar = for {
  u <- umbrales
} yield pruebasTurboPar(casosEspeciales, u)


val casosTurboMejoradaPar = for {
  u <- umbrales
} yield pruebasTurboMejoradaPar(casosEspeciales, u)


val casosTurboAceleradaPar = for {
  u <- umbrales
} yield pruebasTurboAceleradaPar(casosEspeciales, u)


// ======================================================
// 7. PRUEBAS POR LOTES: INGENUO PARALELO
// ======================================================

// Se limita a cadenas cortas debido a su complejidad.

val loteIngenuoPar = for {
  u <- umbrales
} yield pruebasIngenuoPar(ss1_8, u)


// ======================================================
// 8. PRUEBAS POR LOTES: MEJORADO PARALELO
// ======================================================

val loteMejoradoPar1 = for {
  u <- umbrales
} yield pruebasMejoradoPar(ss1_16, u)


val loteMejoradoPar2 = for {
  u <- umbrales
} yield pruebasMejoradoPar(ss2_128, u)


val loteMejoradoPar3 = for {
  u <- umbrales
} yield pruebasMejoradoPar(ssLongitudesImpares, u)


// ======================================================
// 9. PRUEBAS POR LOTES: TURBO PARALELO
// ======================================================

val loteTurboPar1 = for {
  u <- umbrales
} yield pruebasTurboPar(ss1_16, u)


val loteTurboPar2 = for {
  u <- umbrales
} yield pruebasTurboPar(ss2_128, u)


val loteTurboPar3 = for {
  u <- umbrales
} yield pruebasTurboPar(ssLongitudesImpares, u)


// ======================================================
// 10. PRUEBAS POR LOTES: TURBO MEJORADO PARALELO
// ======================================================

val loteTurboMejoradaPar1 = for {
  u <- umbrales
} yield pruebasTurboMejoradaPar(ss1_16, u)


val loteTurboMejoradaPar2 = for {
  u <- umbrales
} yield pruebasTurboMejoradaPar(ss2_128, u)


val loteTurboMejoradaPar3 = for {
  u <- umbrales
} yield pruebasTurboMejoradaPar(ssLongitudesImpares, u)


// ======================================================
// 11. PRUEBAS POR LOTES: TURBO ACELERADO PARALELO
// ======================================================

val loteTurboAceleradaPar1 = for {
  u <- umbrales
} yield pruebasTurboAceleradaPar(ss1_16, u)


val loteTurboAceleradaPar2 = for {
  u <- umbrales
} yield pruebasTurboAceleradaPar(ss2_128, u)


val loteTurboAceleradaPar3 = for {
  u <- umbrales
} yield pruebasTurboAceleradaPar(ssLongitudesImpares, u)


// ======================================================
// 12. AGRUPACION DE LOS RESULTADOS
// ======================================================

val resultadosIngenuoPar = (
  casosIngenuoPar ++
    loteIngenuoPar
  ).flatten


val resultadosMejoradoPar = (
  casosMejoradoPar ++
    loteMejoradoPar1 ++
    loteMejoradoPar2 ++
    loteMejoradoPar3
  ).flatten


val resultadosTurboPar = (
  casosTurboPar ++
    loteTurboPar1 ++
    loteTurboPar2 ++
    loteTurboPar3
  ).flatten


val resultadosTurboMejoradaPar = (
  casosTurboMejoradaPar ++
    loteTurboMejoradaPar1 ++
    loteTurboMejoradaPar2 ++
    loteTurboMejoradaPar3
  ).flatten


val resultadosTurboAceleradaPar = (
  casosTurboAceleradaPar ++
    loteTurboAceleradaPar1 ++
    loteTurboAceleradaPar2 ++
    loteTurboAceleradaPar3
  ).flatten


// ======================================================
// 13. RESUMEN DE LAS PRUEBAS
// ======================================================

val resultados = Seq(
  ("IngenuoPar", resultadosIngenuoPar),
  ("MejoradoPar", resultadosMejoradoPar),
  ("TurboPar", resultadosTurboPar),
  ("TurboMejoradaPar", resultadosTurboMejoradaPar),
  ("TurboAceleradaPar", resultadosTurboAceleradaPar)
)


val resumen = for {
  (nombre, pruebas) <- resultados
  total = pruebas.length
  exitosas = pruebas.count(_._5)
} yield (nombre, total, exitosas)


println("==========================================")
println(" RESULTADOS DE LAS PRUEBAS PARALELAS")
println("==========================================")

resumen.foreach {
  case (nombre, total, exitosas) =>
    println(s"$nombre: $exitosas/$total correctas")
}


val totalPruebas = resumen.map(_._2).sum

val totalExitosas = resumen.map(_._3).sum

println("------------------------------------------")
println(s"Total de pruebas: $totalPruebas")
println(s"Pruebas exitosas: $totalExitosas")
println(s"Pruebas fallidas: ${totalPruebas - totalExitosas}")
println("==========================================")

assert(totalPruebas == totalExitosas)

println("Todas las pruebas finalizaron correctamente.")