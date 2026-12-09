import ArbolSufijos.*
import Oraculo.*
import scala.annotation.tailrec


package object ReconstCadenas {

  /** Ingenuo: recorre perezosamente Σ^n y devuelve la primera cadena que el
   * oráculo acepte. Hay 4^n candidatas, y solo sirve para 'n' pequeño */
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    def candidatas(k: Int): Iterator[Seq[Char]] =
      if (k == 0) Iterator(Vector[Char]())
      else for (prefijo <- candidatas(k - 1); letra <- alfabeto.iterator) yield prefijo :+ letra

    candidatas(n).find(o).get
  }

  /** Mejorado. Invariante: sc = SC_{k-1} = subcadenas de S de longitud k-1.
   * SC_k se obtiene extendiendo cada elemento de SC_{k-1} con una letra y
   * conservando las que el oráculo acepta (toda subcadena de longitud k
   * extiende una de longitud k-1, así que no se pierde ninguna).
   * En el último nivel basta la primera aceptada: SC_n = {S}. */
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {
    @tailrec
    def iterar(k: Int, sc: Vector[Vector[Char]]): Seq[Char] = {
      val candidatas = for (s <- sc.iterator; letra <- alfabeto.iterator) yield s :+ letra
      if (k == n) candidatas.find(o).get
      else iterar(k + 1, candidatas.filter(o).toVector)
    }
    iterar(1, Vector(Vector[Char]()))                   
  }

  /** Esqueleto común de las tres versiones Turbo (n potencia de 2).
   * Invariante: sc = SC_k. Cada paso calcula SC_{2k} a partir de pares de
   * SC_k (toda subcadena de longitud 2k es s1·s2 con s1, s2 en SC_k) y
   * deja solo las que acepta el oráculo. Solo cambia cómo se generan los
   * candidatos: `combinar(sc, k)`. En el último nivel basta la primera. */
  private def doblar(n: Int, o: Oraculo)(
    combinar: (Vector[Vector[Char]], Int) => Iterator[Vector[Char]]): Seq[Char] = {
    @tailrec
    def iterar(k: Int, sc: Vector[Vector[Char]]): Seq[Char] =
      if (k == n) sc.head
      else {
        val candidatas = combinar(sc, k)
        if (2 * k == n) candidatas.find(o).get
        else iterar(2 * k, candidatas.filter(o).toVector)
      }

    iterar(1, alfabeto.map(c => Vector(c)).filter(o).toVector)   // SC_1
  }

  /** Turbo: todos los pares de SC_k. */
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] =
    doblar(n, o)((sc, _) =>
      for (s1 <- sc.iterator; s2 <- sc.iterator) yield s1 ++ s2)

  /** Turbo mejorada: Filtrar descarta s1·s2 si alguna subcadena de longitud k
   * (las ventanas interiores; la primera y la última ya están en SC_k)
   * no está en SC_k. Así no se gastan consultas en candidatas imposibles. */
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] =
    doblar(n, o) { (sc, k) =>
      val conocidas = sc.toSet
      for {
        s1 <- sc.iterator
        s2 <- sc.iterator
        w = s1 ++ s2
        if (1 until k).forall(i => conocidas(w.slice(i, i + k)))
      } yield w
    }

  /** Turbo acelerada: igual, pero SC_k se guarda en un árbol de sufijos
   * (ArbolSufijos). Como los elementos de SC_k miden exactamente k,
   * pertenece(sub, arbol) con |sub| = k equivale a sub ∈ SC_k. */
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] =
    doblar(n, o) { (sc, k) =>
      val arbol = arbolDeSufijos(sc)
      for {
        s1 <- sc.iterator
        s2 <- sc.iterator
        w = s1 ++ s2
        if (1 until k).forall(i => pertenece(w.slice(i, i + k), arbol))
      } yield w
    }
}