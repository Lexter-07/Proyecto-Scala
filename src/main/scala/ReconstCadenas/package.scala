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
    reconstruirPorBloques(n, o)((bloques, _) => paresDeBloques(bloques))

  /** Descarta un par si contiene un bloque de longitud conocida que el oráculo rechazó. */
  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] =
    reconstruirPorBloques(n, o) { (bloques, mitad) =>
      val aceptados = bloques.toSet
      paresDeBloques(bloques).filter { par =>
        (1 until mitad).forall(inicio => aceptados.contains(par.slice(inicio, inicio + mitad)))
      }
    }

  /** Recorre el trie de mitades derechas y abandona una rama al encontrar un cruce imposible. */
  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] =
    reconstruirPorBloques(n, o) { (bloques, mitad) =>
      val trie = trieDeBloques(bloques, mitad)
      val extensiones = bloques.groupMap(_.init)(_.last)

      bloques.iterator.flatMap { izquierda =>
        val completos = (1 to mitad).foldLeft(Vector((izquierda, trie))) { (parciales, _) =>
          for {
            (parcial, nodo) <- parciales
            permitidas <- extensiones.get(parcial.takeRight(mitad - 1)).iterator
            hijo <- nodo match {
              case Nodo(_, _, hijos) => hijos
              case Hoja(_, _) => Nil
            }
            letra = raiz(hijo)
            if permitidas.contains(letra)
          } yield (parcial :+ letra, hijo)
        }
        completos.iterator.map(_._1)
      }
    }

  /** Todos los bloques tienen la misma longitud. Agrupa las ramas desde las hojas hasta la raíz. */
  private def trieDeBloques(bloques: Vector[Vector[Char]], longitud: Int): Trie = {
    val hojas = bloques.map(bloque => bloque.init -> (Hoja(bloque.last, true): Trie))
    val ramas = (1 until longitud).foldLeft(hojas) { (nivel, _) =>
      nivel.groupMap(_._1)(_._2).iterator.map { (prefijo, hijos) =>
        prefijo.init -> Nodo(prefijo.last, false, hijos.sortBy(raiz).toList)
      }.toVector
    }
    Nodo('_', false, ramas.map(_._2).sortBy(raiz).toList)
  }

  private def paresDeBloques(bloques: Vector[Vector[Char]]): Iterator[Vector[Char]] =
    for {
      izquierda <- bloques.iterator
      derecha <- bloques.iterator
    } yield izquierda ++ derecha

  private def reconstruirPorBloques(n: Int, o: Oraculo)(
      combinar: (Vector[Vector[Char]], Int) => Iterator[Vector[Char]]
  ): Seq[Char] = {
    require(n >= 0, "La longitud debe ser mayor o igual a cero")

    def candidatas(longitud: Int): Iterator[Vector[Char]] = {
      if (longitud == 0) Iterator.single(Vector.empty[Char])
      else if (longitud == 1) alfabeto.iterator.map(letra => Vector(letra))
      else {
        val mitad = longitud / 2
        val bloques = candidatas(mitad).filter(o).toVector
        val candidatos = combinar(bloques, mitad)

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

}
