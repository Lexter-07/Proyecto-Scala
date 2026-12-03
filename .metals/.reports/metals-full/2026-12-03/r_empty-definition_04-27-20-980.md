error id: file:///C:/Users/Miguel/Desktop/semestre%207/fundamentos%20funcional%20y%20concurrente/FINAL%20Proyecto%20scala/Proyecto-Scala/src/main/scala/ReconstCadenasPar/package.scala:ddef.
file:///C:/Users/Miguel/Desktop/semestre%207/fundamentos%20funcional%20y%20concurrente/FINAL%20Proyecto%20scala/Proyecto-Scala/src/main/scala/ReconstCadenasPar/package.scala
empty definition using pc, found symbol in pc: 
empty definition using semanticdb
empty definition using fallback
non-local guesses:
	 -common/ddef.
	 -common/ddef#
	 -common/ddef().
	 -ArbolSufijos.ddef.
	 -ArbolSufijos.ddef#
	 -ArbolSufijos.ddef().
	 -Oraculo.ddef.
	 -Oraculo.ddef#
	 -Oraculo.ddef().
	 -ddef.
	 -ddef#
	 -ddef().
	 -scala/Predef.ddef.
	 -scala/Predef.ddef#
	 -scala/Predef.ddef().
offset: 1813
uri: file:///C:/Users/Miguel/Desktop/semestre%207/fundamentos%20funcional%20y%20concurrente/FINAL%20Proyecto%20scala/Proyecto-Scala/src/main/scala/ReconstCadenasPar/package.scala
text:
```scala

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
      if (sc.length == n) {
        if (o(sc)) Some(sc) else None
          for {
            s <- sc
            c <- alfabeto
            cand = s :+ c
            if o(cand)
          } yield cand
      } else  {
        val (izq, der) = sc.splitAt(sc.length / 2)
        val (resIzq, resDer) = parallel(
          parallel (expandirYFiltrar(izq)),
          expandirYFiltrar(der)
          resIzq ++ resDer
      }    
        // Caso base secuencial: genera las cadenas restantes sin crear más tareas
        dd@@ef paso(k: Int, sc: Seq[Seq[Char]]): Seq[Char] =
    if (k > n) sc.headOption.getOrElse(Seq.empty)
    else paso(k + 1, expandirYFiltrar(sc))

  paso(1, Seq(Seq.empty))
}

  // def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {...}

  // def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {...}

  // def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {...}


}

```


#### Short summary: 

empty definition using pc, found symbol in pc: 