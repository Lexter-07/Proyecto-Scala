import common.*
import ArbolSufijos.*
import Oraculo.*
import scala.annotation.tailrec
import scala.collection.parallel.CollectionConverters.*

// Mismos supuestos que ReconstCadenas: Ingenuo y Mejorado aceptan cualquier n >= 1;
// las versiones Turbo asumen n potencia de 2. Sin validaciones ni excepciones.
//
// Mismo algoritmo que la versión secuencial; solo cambia QUIÉN ejecuta el trabajo:
//  - Ingenuo y Mejorado: paralelismo de TAREAS (common.parallel).
//  - Turbo, TurboMejorada, TurboAcelerada: paralelismo de DATOS (.par) sobre los candidatos.
// Todas las operaciones son puras (colecciones inmutables, el oráculo solo se consulta),
// y las colecciones paralelas conservan el orden, así que el resultado es idéntico
// al de la versión secuencial para cualquier umbral.
package object ReconstCadenasPar {

  /** Ingenuo (tareas). Se fija un prefijo y se bifurca en las 4 letras del alfabeto.
   * umbral = cuántas letras faltan por generar para dejar de crear tareas y
   * buscar secuencialmente (4^umbral candidatas por hoja). */
  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def completar(prefijo: Vector[Char], faltan: Int): Iterator[Vector[Char]] =
      if (faltan == 0) Iterator(prefijo)
      else alfabeto.iterator.flatMap(c => completar(prefijo :+ c, faltan - 1))

    def buscar(prefijo: Vector[Char]): Option[Vector[Char]] = {
      val faltan = n - prefijo.length
      if (faltan <= umbral) completar(prefijo, faltan).find(o)
      else {
        val (a, b, c, d) = parallel(
          buscar(prefijo :+ alfabeto(0)), buscar(prefijo :+ alfabeto(1)),
          buscar(prefijo :+ alfabeto(2)), buscar(prefijo :+ alfabeto(3)))
        a.orElse(b).orElse(c).orElse(d)
      }
    }

    buscar(Vector()).get
  }

  /** Mejorado (tareas). Invariante: sc = SC_{k-1}. Para obtener SC_k se parte sc
   * por la mitad en dos tareas hasta que quede de tamaño <= umbral, y ahí se
   * extiende y filtra secuencialmente. El umbral se compara con |SC|.
   * Nota: en el último nivel se calcula SC_n completo (la secuencial se detiene
   * en la primera aceptada): como mucho unas pocas consultas de más. */
  def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    val u = math.max(umbral, 1)    // con 0 una lista de 1 elemento no se dividiría nunca

    def expandir(sc: Vector[Vector[Char]]): Vector[Vector[Char]] =
      if (sc.length <= u)
        for (s <- sc; letra <- alfabeto; w = s :+ letra if o(w)) yield w
      else {
        val (izq, der) = sc.splitAt(sc.length / 2)
        val (resIzq, resDer) = parallel(expandir(izq), expandir(der))
        resIzq ++ resDer
      }

    @tailrec
    def iterar(k: Int, sc: Vector[Vector[Char]]): Seq[Char] =
      if (k > n) sc.head
      else iterar(k + 1, expandir(sc))

    iterar(1, Vector(Vector[Char]()))                       // SC_0 = {λ}
  }

  /** Esqueleto común de las tres Turbo paralelas (n potencia de 2).
   * Invariante: sc = SC_k. Candidatas = todos los pares de SC_k. Cada candidata
   * w se acepta si pasa `filtro` (barato, sin oráculo) y luego el oráculo.
   * Si |SC| > umbral, las candidatas se procesan con colecciones paralelas
   * (datos); si no, de forma secuencial. En el último nivel basta una aceptada. */
  private def doblarPar(umbral: Int, n: Int, o: Oraculo)(
    filtro: (Vector[Vector[Char]], Int) => Vector[Char] => Boolean): Seq[Char] = {
    @tailrec
    def iterar(k: Int, sc: Vector[Vector[Char]]): Seq[Char] =
      if (k == n) sc.head
      else {
        val plausible = filtro(sc, k)                       // se construye una vez por nivel
        def acepta(w: Vector[Char]): Boolean = plausible(w) && o(w)
        val candidatas = for (s1 <- sc; s2 <- sc) yield s1 ++ s2
        val enParalelo = sc.length > umbral

        if (2 * k == n)
          (if (enParalelo) candidatas.par.find(acepta) else candidatas.find(acepta)).get
        else
          iterar(2 * k,
            if (enParalelo) candidatas.par.filter(acepta).seq.toVector
            else candidatas.filter(acepta))
      }

    iterar(1, alfabeto.map(c => Vector(c)).filter(o).toVector)   // SC_1
  }

  /** Turbo: sin filtro previo. */
  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] =
    doblarPar(umbral, n, o)((_, _) => (_: Vector[Char]) => true)

  /** Turbo mejorada: las ventanas interiores de longitud k deben estar en SC_k (Set). */
  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] =
    doblarPar(umbral, n, o) { (sc, k) =>
      val conocidas = sc.toSet
      (w: Vector[Char]) => (1 until k).forall(i => conocidas(w.slice(i, i + k)))
    }

  /** Turbo acelerada: igual, con SC_k guardado en un árbol de sufijos. El árbol es
   * inmutable, así que todas las tareas lo comparten sin problema. */
  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] =
    doblarPar(umbral, n, o) { (sc, k) =>
      val arbol = arbolDeSufijos(sc)
      (w: Vector[Char]) => (1 until k).forall(i => pertenece(w.slice(i, i + k), arbol))
    }
}
