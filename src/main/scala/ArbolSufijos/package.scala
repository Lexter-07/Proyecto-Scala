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


  // El carácter no representa nada. Las cadenas se leen desde sus hijos.
  val trieVacio: Trie = Nodo('_', false, Nil)

  /** Devuelve true si la secuencia es reconocida por el triet, y false si no. */
  def pertenece(s: Seq[Char], t: Trie): Boolean = {
    t match {
      case Hoja(_, m) => s.isEmpty && m
      case Nodo(_, m, hijos) =>
        if (s.isEmpty) m
        else hijos.find(h => raiz(h) == s.head).exists(h => pertenece(s.tail, h))
    }
  }


  /** Adiciona una secuencia de uno o más caracteres a un trie.
   * Devuelve un trie nuevo, y el original no va a cambiar. */
  def adicionar(s: Seq[Char], t: Trie): Trie = {

    // Cadena de nodos para una secuencia NO vacía; el último queda marcado.
    def cadena(s: Seq[Char]): Trie =
      if (s.tail.isEmpty) Hoja(s.head, true)
      else Nodo(s.head, false, List(cadena(s.tail)))

    def marcar(t: Trie): Trie = t match {
      case Nodo(c, _, hs) => Nodo(c, true, hs)
      case Hoja(c, _) => Hoja(c, true)
    }


    // Precondición: s no debe ser vacía. Inserta s por debajo de t.
    def insertar(s: Seq[Char], t: Trie): Trie = t match {
      case Hoja(c, m) =>            // una Hoja no tiene hijos: se vuelve Nodo
        Nodo(c, m, List(cadena(s)))
      case Nodo(c, m, hijos) =>
        if (hijos.exists(h => raiz(h) == s.head))
          Nodo(c, m, hijos.map { h =>
            if (raiz(h) != s.head) h
            else if (s.tail.isEmpty) marcar(h)
            else insertar(s.tail, h)
          })
        else Nodo(c, m, hijos :+ cadena(s))
    }

    if (s.isEmpty) t else insertar(s, t)
  }



  /** Dada una secuencia no vacía de secuencias, devuelve el árbol de sufijos
   * asociado a esas secuencias, o sea todos los sufijos no vacíos de cada una. */
  def arbolDeSufijos(ss: Seq[Seq[Char]]): Trie = {
    ss.foldLeft(trieVacio) { (trie, s) =>
      s.tails.filter(_.nonEmpty).foldLeft(trie)((acc, suf) => adicionar(suf, acc))
    }
  }
}

