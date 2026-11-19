package object ArbolSufijos {

  abstract class Trie

  case class Nodo(car: Char, marcada: Boolean,
                  hijos: List[Trie]) extends Trie

  case class Hoja(car: Char, marcada: Boolean) extends Trie

  def raiz(t: Trie): Char = {
    t match {
      case Nodo(c,_,_) => c
      case Hoja(c,_) => c
    }
  }

  def cabezas (t: Trie): Seq[Char] = {
    t match {
    case Nodo (_, _, lt) => lt.map (t => raiz (t) )
    case Hoja (c, _) => Seq[Char] (c)
    }
  }

  /**

  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    // Devuelve true si la secuencia es reconocida por el triet, y false si no.
    false
  }
   */


  /**

  def adicionar(s: Seq[Char], t: Trie): Trie = {
    // Adiciona una secuencia de uno o mas caracteres a un trie
   }

  */


  /**

  def arbolDeSufijos (s s: Seq[Seq[Char]]): Trie = {
    // dada una secuencia no vacia de secuencias devuelve el arbol de sufijos asociado a esas secuencias
  }

  */

}
