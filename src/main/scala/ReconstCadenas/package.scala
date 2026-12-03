import ArbolSufijos._
import Oraculo._

package object ReconstCadenas {

  /** Solución ingenua: genera todas las cadenas del alfabeto a la n (^n) 
   * y devuelve la primera que el oráculo acepte.
   * Solo es viable si 'n' es pequeño. */
  def reconstruirCadenaIngenuo(n: Int, o: Oraculo): Seq[Char] = {
    require(n >= 0, "La longitud debe ser mayor o igual a cero")

    def candidatas(k: Int): Iterator[Seq[Char]] =
      if (k == 0) Iterator.single(Vector.empty[Char])
      else for {
        prefijo <- candidatas(k - 1)
        letra <- alfabeto.iterator
      } yield prefijo :+ letra

    candidatas(n).find(o).getOrElse {
      throw new NoSuchElementException(s"El oráculo no aceptó ninguna cadena de longitud $n")
    }
  }

  /** Extiende de a una letra las subcadenas aceptadas por el oráculo. */
  def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {
    require(n >= 0, "La longitud debe ser mayor o igual a cero")

    @scala.annotation.tailrec
    def buscar(longitud: Int, prefijos: Vector[Vector[Char]]): Option[Vector[Char]] = {
      val candidatas = for {
        prefijo <- prefijos.iterator
        letra <- alfabeto.iterator
      } yield prefijo :+ letra

      if (longitud == n) candidatas.find(o)
      else {
        val aceptadas = candidatas.filter(o).toVector
        if (aceptadas.isEmpty) None else buscar(longitud + 1, aceptadas)
      }
    }

    val vacia = Vector.empty[Char]
    val resultado = if (n == 0) Option.when(o(vacia))(vacia) else buscar(1, Vector(vacia))
    resultado.getOrElse {
      throw new NoSuchElementException(s"El oráculo no aceptó ninguna cadena de longitud $n")
    }
  }

  /** Combina pares de bloques aceptados y, para longitudes impares, añade una letra. */
  def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] =
    reconstruirPorBloques(n, o, comprobarCruces = false)

  /** Descarta un par si contiene un bloque de longitud conocida que el oráculo rechazó. */
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] =
    reconstruirPorBloques(n, o, comprobarCruces = true)

  private def reconstruirPorBloques(n: Int, o: Oraculo, comprobarCruces: Boolean): Seq[Char] = {
    require(n >= 0, "La longitud debe ser mayor o igual a cero")

    def candidatas(longitud: Int): Iterator[Vector[Char]] = {
      if (longitud == 0) Iterator.single(Vector.empty[Char])
      else if (longitud == 1) alfabeto.iterator.map(letra => Vector(letra))
      else {
        val mitad = longitud / 2
        val bloques = candidatas(mitad).filter(o).toVector
        val pares = for {
          izquierda <- bloques.iterator
          derecha <- bloques.iterator
        } yield izquierda ++ derecha

        val candidatos = if (comprobarCruces && mitad > 1) {
          val aceptados = bloques.toSet
          // Las dos mitades ya están aceptadas. Solo quedan las ventanas que cruzan la unión.
          pares.filter { par =>
            (1 until mitad).forall(inicio => aceptados.contains(par.slice(inicio, inicio + mitad)))
          }
        } else pares

        if (longitud % 2 == 0) candidatos
        else for {
          par <- candidatos.filter(o)
          letra <- alfabeto.iterator
        } yield par :+ letra
      }
    }

    candidatas(n).find(o).getOrElse {
      throw new NoSuchElementException(s"El oráculo no aceptó ninguna cadena de longitud $n")
    }
  }

//  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {}


}
