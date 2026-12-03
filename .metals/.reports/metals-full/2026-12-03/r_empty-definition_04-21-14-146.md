error id: file:///C:/Users/Miguel/Desktop/semestre%207/fundamentos%20funcional%20y%20concurrente/FINAL%20Proyecto%20scala/Proyecto-Scala/src/main/scala/ReconstCadenasPar/package.scala:orElse.
file:///C:/Users/Miguel/Desktop/semestre%207/fundamentos%20funcional%20y%20concurrente/FINAL%20Proyecto%20scala/Proyecto-Scala/src/main/scala/ReconstCadenasPar/package.scala
empty definition using pc, found symbol in pc: orElse.
empty definition using semanticdb
empty definition using fallback
non-local guesses:
	 -common/r1/orElse.
	 -common/r1/orElse#
	 -common/r1/orElse().
	 -ArbolSufijos.r1.orElse.
	 -ArbolSufijos.r1.orElse#
	 -ArbolSufijos.r1.orElse().
	 -Oraculo.r1.orElse.
	 -Oraculo.r1.orElse#
	 -Oraculo.r1.orElse().
	 -r1/orElse.
	 -r1/orElse#
	 -r1/orElse().
	 -scala/Predef.r1.orElse.
	 -scala/Predef.r1.orElse#
	 -scala/Predef.r1.orElse().
offset: 1996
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
        r1.orElse@@(r2).orElse(r3).orElse(r4)
      }
    }

    buscar(Seq.empty).getOrElse(Seq.empty)
  }

  // def reconstruirCadenaTurboPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {...}

  // def reconstruirCadenaTurboMejoradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {...}

  // def reconstruirCadenaTurboAceleradaPar(umbral: Int)(n: Int, o: Oraculo): Seq[Char] = {...}


}

```


#### Short summary: 

empty definition using pc, found symbol in pc: orElse.