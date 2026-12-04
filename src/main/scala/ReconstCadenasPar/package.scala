
import common._
// import scala.collection.parallel.CollectionConverters._
import ArbolSufijos._
import Oraculo._


package object ReconstCadenasPar {

  def reconstruirCadenaIngenuoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    
    def buscar(s: Seq[Char]): Option[Seq[Char]] = {
      if (s.length == n) {
        if (o(s)) Some(s) else None
      } else if (n - s.length <= umbral) {
        // Caso base secuencial: genera las cadenas restantes sin crear más tareas
        def seqRestante(prefijo: Seq[Char]): LazyList[Seq[Char]] =
          if (prefijo.length == n) LazyList(prefijo)
          else alfabeto.to(LazyList).flatMap(c => seqRestante(prefijo :+ c))

        seqRestante(s).find(o)
      } else {
        // Paraleliza las 4 ramas del alfabeto con common.parallel
        val (r1, r2, r3, r4) = parallel(
          buscar(s :+ alfabeto(0)),
          buscar(s :+ alfabeto(1)),
          buscar(s :+ alfabeto(2)),
          buscar(s :+ alfabeto(3))
        )
        r1.orElse(r2).orElse(r3).orElse(r4)
      }
    }

    buscar(Seq.empty).getOrElse(Seq.empty)

  }

    def reconstruirCadenaMejoradoPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
      def expandirYFiltrar(sc: Seq[Seq[Char]]): Seq[Seq[Char]] = {
        if (sc.length <= umbral) {
          for {
            s <- sc
            c <- alfabeto
            cand = s :+ c
            if o(cand)
          } yield cand
        } else {
          val (izq, der) = sc.splitAt(sc.length / 2)
          val (resIzq, resDer) = parallel(expandirYFiltrar(izq), expandirYFiltrar(der))
          resIzq ++ resDer
        }
      }

      def paso(k: Int, sc: Seq[Seq[Char]]): Seq[Char] =
        if (k > n) sc.headOption.getOrElse(Seq.empty)
        else paso(k + 1, expandirYFiltrar(sc))

      paso(1, Seq(Seq.empty))
    }

  def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
  // Combina cada elemento de 'izq' con todos los de 'der' y filtra con 'o' en paralelo
    def combinarYFiltrar(izq: Seq[Seq[Char]], der: Seq[Seq[Char]]): Seq[Seq[Char]] =
      if (izq.length <= umbral) {
        for {
          s1 <- izq
          s2 <- der
          cand = s1 ++ s2
          if o(cand)
        } yield cand
      } else {
        val (a, b) = izq.splitAt(izq.length / 2)
        val (resA, resB) = parallel(combinarYFiltrar(a, der), combinarYFiltrar(b, der))
        resA ++ resB
      }

    def paso(k: Int, sc: Seq[Seq[Char]]): Seq[Char] =
      if (k == n) sc.headOption.getOrElse(Seq.empty)
      else if (2 * k <= n) {
        paso(2 * k, combinarYFiltrar(sc, sc))
      } else {
        // Si n no es potencia de 2 (ej. n = 10..15 en Pruebas.sc),
        // tomamos los sufijos de longitud (n - k) de sc para completar exactamente hasta n
        val resto = sc.map(_.takeRight(n - k)).distinct
        combinarYFiltrar(sc, resto).headOption.getOrElse(Seq.empty)
      }

    if (n == 0) Seq.empty
    else {
      val sc1 = alfabeto.map(Seq(_)).filter(o)
      paso(1, sc1)
    }
  }


  def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def combinarYFiltrar(izq: Seq[Seq[Char]], der: Seq[Seq[Char]], k: Int, scSet: Set[Seq[Char]]): Seq[Seq[Char]] = {
      if (izq.length <= umbral) {
        for {
          s1 <- izq
          s2 <- der
          cand = s1 ++ s2
          if cand.sliding(k).forall(scSet.contains)
          if o(cand)
        } yield cand
      } else {
        val (a, b) = izq.splitAt(izq.length / 2)
        val (resA, resB) = parallel(
          combinarYFiltrar(a, der, k, scSet),
          combinarYFiltrar(b, der, k, scSet)
        )
        resA ++ resB
      }
    }

    def paso(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k == n) sc.headOption.getOrElse(Seq.empty)
      else {
        val scSet = sc.toSet
        if (2 * k <= n) {
          paso(2 * k, combinarYFiltrar(sc, sc, k, scSet))
        } else {
          val resto = sc.map(_.takeRight(n - k)).distinct
          combinarYFiltrar(sc, resto, k, scSet).headOption.getOrElse(Seq.empty)
        }
      }
    }

    if (n == 0) Seq.empty
    else {
      val sc1 = alfabeto.map(Seq(_)).filter(o)
      paso(1, sc1)
    }
  }

  def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {
    def combinarYFiltrar(izq: Seq[Seq[Char]], der: Seq[Seq[Char]], k: Int, trie: Trie): Seq[Seq[Char]] = {
      if (izq.length <= umbral) {
        for {
          s1 <- izq
          s2 <- der
          cand = s1 ++ s2
          if cand.sliding(k).forall(sub => pertenece(sub, trie))
          if o(cand)
        } yield cand
      } else {
        val (a, b) = izq.splitAt(izq.length / 2)
        val (resA, resB) = parallel(
          combinarYFiltrar(a, der, k, trie),
          combinarYFiltrar(b, der, k, trie)
        )
        resA ++ resB
      }
    }

    def paso(k: Int, sc: Seq[Seq[Char]]): Seq[Char] = {
      if (k == n) sc.headOption.getOrElse(Seq.empty)
      else {
        val trie = arbolDeSufijos(sc)
        if (2 * k <= n) {
          paso(2 * k, combinarYFiltrar(sc, sc, k, trie))
        } else {
          val resto = sc.map(_.takeRight(n - k)).distinct
          combinarYFiltrar(sc, resto, k, trie).headOption.getOrElse(Seq.empty)
        }
      }
    }

    if (n == 0) Seq.empty
    else {
      val sc1 = alfabeto.map(Seq(_)).filter(o)
      paso(1, sc1)
    }
  }

}