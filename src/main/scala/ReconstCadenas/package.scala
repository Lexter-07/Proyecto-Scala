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

// def reconstruirCadenaMejorado(n: Int, o: Oraculo): Seq[Char] = {}

// def reconstruirCadenaTurbo(n: Int, o: Oraculo): Seq[Char] = {}

//  def reconstruirCadenaTurboMejorada(n: Int, o: Oraculo): Seq[Char] = {}

//  def reconstruirCadenaTurboAcelerada(n: Int, o: Oraculo): Seq[Char] = {}


}
