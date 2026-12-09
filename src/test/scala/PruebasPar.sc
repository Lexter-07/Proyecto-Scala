import Oraculo.*
import ReconstCadenasPar.*

import scala.util.Random

val random = new Random()
val costoOraculo = 0
val umbrales = Seq(1, 2, 4, 64)

// Generacion de secuencias aleatorias

def secAlAzar(long: Int, s: Seq[Char]): Seq[Char] = {
  if (s.length == long) s
  else {
    val indiceAzar = random.nextInt(4)
    secAlAzar(long, alfabeto(indiceAzar) +: s)
  }
}

def secsCortasParaPruebas(n: Int): Seq[Seq[Char]] = for {
  i <- 1 to n
  s = secAlAzar(i, Seq())
} yield s


// Pruebas de los cinco algoritmos paralelos.
// Cada resultado contiene (longitud, umbral, original, reconstruida).
// assert comprueba que la reconstruccion sea correcta.

def pruebasIngenuoPar(ss: Seq[Seq[Char]], umbral: Int) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaIngenuoPar(umbral)(s.length, o)
} yield {
  assert(s == r)
  (s.length, umbral, s, r)
}

def pruebasMejoradoPar(ss: Seq[Seq[Char]], umbral: Int) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaMejoradoPar(umbral)(s.length, o)
} yield {
  assert(s == r)
  (s.length, umbral, s, r)
}

def pruebasTurboPar(ss: Seq[Seq[Char]], umbral: Int) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaTurboPar(umbral)(s.length, o)
} yield {
  assert(s == r)
  (s.length, umbral, s, r)
}

def pruebasTurboMejoradaPar(ss: Seq[Seq[Char]], umbral: Int) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaTurboMejoradaPar(umbral)(s.length, o)
} yield {
  assert(s == r)
  (s.length, umbral, s, r)
}

def pruebasTurboAceleradaPar(ss: Seq[Seq[Char]], umbral: Int) = for {
  s <- ss
  o = crearOraculo(costoOraculo)(s)
  r = reconstruirCadenaTurboAceleradaPar(umbral)(s.length, o)
} yield {
  assert(s == r)
  (s.length, umbral, s, r)
}

// Secuencias para las pruebas funcionales

val casosEspeciales: Seq[Seq[Char]] = Seq(
  Seq(),
  Seq('a'),
  Seq('c'),
  Seq('g'),
  Seq('t'),
  Seq('a', 'a', 'a', 'a'),
  Seq('a', 'g', 'g', 'a'),
  Seq('a', 'c', 'g', 't'),
  Seq('a', 'c', 'g'),
  Seq('a', 'c', 'g', 'c', 'a'),
  Seq('a', 'g', 'a', 'g', 'a', 'g', 'a', 'g'),
  Seq('t', 't', 't', 't', 't', 't', 't', 't')
)

val casosEspecialesTurbo: Seq[Seq[Char]] = Seq(
  Seq('a'),
  Seq('c'),
  Seq('g'),
  Seq('t'),
  Seq('a', 'a', 'a', 'a'),
  Seq('a', 'g', 'g', 'a'),
  Seq('a', 'c', 'g', 't'),
  Seq('a', 'g', 'a', 'g', 'a', 'g', 'a', 'g'),
  Seq('t', 't', 't', 't', 't', 't', 't', 't')
)

val ss1_16 = secsCortasParaPruebas(16)
val ss1_8 = ss1_16.slice(0, 8)
val ss2_64 = for {
  i <- Seq(2, 4, 8, 16, 32, 64)
} yield secAlAzar(i, Seq())

// Pruebas funcionales con diferentes umbrales

val casosIngenuoPar = for {
  u <- umbrales
} yield pruebasIngenuoPar(casosEspeciales, u)

val casosMejoradoPar = for {
  u <- umbrales
} yield pruebasMejoradoPar(casosEspeciales, u)

val casosTurboPar = for {
  u <- umbrales
} yield pruebasTurboPar(casosEspecialesTurbo, u)


val casosTurboMejoradaPar = for {
  u <- umbrales
} yield pruebasTurboMejoradaPar(casosEspecialesTurbo, u)


val casosTurboAceleradaPar = for {
  u <- umbrales
} yield pruebasTurboAceleradaPar(casosEspecialesTurbo, u)



// Pruebas por lotes con secuencias aleatorias.
// El algoritmo ingenuo se limita a longitud 8 por su costo exponencial.


val loteIngenuoPar = for {
  u <- umbrales
} yield pruebasIngenuoPar(ss1_8, u)

val loteMejoradoPar = for {
  u <- umbrales
} yield pruebasMejoradoPar(ss1_16 ++ ss2_64, u)



val loteTurboPar = for {
  u <- umbrales
} yield pruebasTurboPar(ss2_64, u)


val loteTurboMejoradaPar = for {
  u <- umbrales
} yield pruebasTurboMejoradaPar(ss2_64, u)


val loteTurboAceleradaPar = for {
  u <- umbrales
} yield pruebasTurboAceleradaPar(ss2_64, u)

// Si alguna reconstruccion es incorrecta, assert detiene la ejecucion.
// Si se llega a este punto, todas las pruebas anteriores pasaron.