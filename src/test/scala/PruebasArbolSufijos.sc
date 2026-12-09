import ArbolSufijos._
import Oraculo._

// ---------- 1. El trie del enunciado (página 6) para {ACAC, CACT} ----------
val trieEnunciado: Trie = Nodo('_', false, List(
  Nodo('a', false, List(
    Nodo('c', true, List(
      Nodo('a', false, List(Hoja('c', true))),
      Hoja('t', true))))),
  Nodo('c', true, List(
    Nodo('a', false, List(
      Nodo('c', true, List(Hoja('t', true))))),
    Hoja('t', true))),
  Hoja('t', true)))

val calculado = arbolDeSufijos(Seq("acac".toSeq, "cact".toSeq))
println(calculado)
calculado == trieEnunciado          // debe dar true

// ---------- 2. pertenece ----------
// Sufijos de acac y cact: deben dar true
List("acac", "cac", "ac", "c", "cact", "act", "ct", "t")
  .map(s => (s, pertenece(s.toSeq, calculado)))

// No son sufijos: deben dar false
List("a", "ca", "aca", "cc", "tt", "acacc")
  .map(s => (s, pertenece(s.toSeq, calculado)))

// ---------- 3. adicionar ----------
val t1 = adicionar("gat".toSeq, trieVacio)
t1
pertenece("gat".toSeq, t1)          // true
pertenece("ga".toSeq, t1)           // false

val t2 = adicionar("ga".toSeq, t1)  // marca un nodo existente
pertenece("ga".toSeq, t2)           // true
pertenece("gat".toSeq, t2)          // true

val t3 = adicionar("gatc".toSeq, t1) // la Hoja 't' pasa a Nodo
t3
pertenece("gatc".toSeq, t3)         // true
pertenece("gat".toSeq, t3)          // true

adicionar("gat".toSeq, t1) == t1    // true (idempotente)

// ---------- 4. Verificación exhaustiva ----------
// pertenece(w, arbol) debe ser igual a "w es sufijo de alguna secuencia"
// para TODAS las cadenas de longitud <= 4
def todas(maxLen: Int): Seq[Seq[Char]] =
  (1 to maxLen).flatMap { k =>
    (1 to k).foldLeft(Seq(Seq.empty[Char])) { (acc, _) =>
      for (s <- acc; c <- alfabeto) yield s :+ c
    }
  }

val ss = Seq("gaatccagat", "acgt").map(_.toSeq)
val arbol = arbolDeSufijos(ss)
val errores = todas(4).filter(w => pertenece(w, arbol) != ss.exists(_.endsWith(w)))
println(s"Cadenas revisadas: ${todas(4).length}, errores: ${errores.length}")
errores                              // debe ser List() vacía


arbolDeSufijos(Seq(Seq('a', 'c', 'a', 'c'), Seq('c', 'a', 'c', 't')))

