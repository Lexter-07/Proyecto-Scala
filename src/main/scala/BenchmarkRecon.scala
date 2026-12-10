import org.scalameter._
import Oraculo._
import ReconstCadenas._
import ReconstCadenasPar._
import scala.util.Random

object BenchmarkRecon extends App {

  val standardConfig = config(
    Key.exec.minWarmupRuns := 2,
    Key.exec.maxWarmupRuns := 3,
    Key.exec.benchRuns := 3,
    Key.verbose := false
  ) withWarmer new Warmer.Default

  def generarCadena(n: Int, semilla: Long = 42L): Vector[Char] = {
    val rnd = new Random(semilla)
    Vector.fill(n)(alfabeto(rnd.nextInt(alfabeto.length)))
  }

  // 1. INGENUO vs INGENUO_PAR (n pequeño porque crece 4^n; umbral = letras faltantes)
  println("=== 1. INGENUO vs INGENUO_PAR (delay = 0) ===")
  for {
    n <- Seq(6, 8, 9)
    umbral <- Seq(1, 2, 3)
  } {
    val s = generarCadena(n)
    val o = crearOraculo(0)(s)
    val tSeq = standardConfig measure { reconstruirCadenaIngenuo(n, o) }
    val tPar = standardConfig measure { reconstruirCadenaIngenuoPar(umbral)(n, o) }
    println(f"n=$n%2d | u=$umbral%2d | Seq=${tSeq.value}%8.2f ms | Par=${tPar.value}%8.2f ms | Speedup=${tSeq.value / tPar.value}%5.2fx")
  }

  // 2. MEJORADO vs MEJORADO_PAR (cualquier n; umbral = tamaño de SC)
  println("\n=== 2. MEJORADO vs MEJORADO_PAR (delay = 0) ===")
  for {
    n <- Seq(32, 128, 256)
    umbral <- Seq(2, 8, 32)
  } {
    val s = generarCadena(n)
    val o = crearOraculo(0)(s)
    val tSeq = standardConfig measure { reconstruirCadenaMejorado(n, o) }
    val tPar = standardConfig measure { reconstruirCadenaMejoradoPar(umbral)(n, o) }
    println(f"n=$n%3d | u=$umbral%2d | Seq=${tSeq.value}%8.2f ms | Par=${tPar.value}%8.2f ms | Speedup=${tSeq.value / tPar.value}%5.2fx")
  }

  // 3. FAMILIA TURBO (n potencia de 2; umbral = tamaño de SC)
  println("\n=== 3. TURBO / TURBO_MEJORADA / TURBO_ACELERADA (delay = 0) ===")
  for {
    n <- Seq(32, 128, 256, 512)
    umbral <- Seq(4, 16, 64)
  } {
    val s = generarCadena(n)
    val o = crearOraculo(0)(s)

    val tTSeq  = standardConfig measure { reconstruirCadenaTurbo(n, o) }
    val tTPar  = standardConfig measure { reconstruirCadenaTurboPar(umbral)(n, o) }

    val tTMSeq = standardConfig measure { reconstruirCadenaTurboMejorada(n, o) }
    val tTMPar = standardConfig measure { reconstruirCadenaTurboMejoradaPar(umbral)(n, o) }

    val tTASeq = standardConfig measure { reconstruirCadenaTurboAcelerada(n, o) }
    val tTAPar = standardConfig measure { reconstruirCadenaTurboAceleradaPar(umbral)(n, o) }

    println(
      f"n=$n%3d | u=$umbral%2d || " +
        f"Turbo: ${tTSeq.value}%7.2f/${tTPar.value}%7.2f (${tTSeq.value / tTPar.value}%4.2fx) | " +
        f"TMej: ${tTMSeq.value}%7.2f/${tTMPar.value}%7.2f (${tTMSeq.value / tTMPar.value}%4.2fx) | " +
        f"TAcel: ${tTASeq.value}%7.2f/${tTAPar.value}%7.2f (${tTASeq.value / tTAPar.value}%4.2fx)"
    )
  }

  // 4. PRUEBA CON RETARDO REAL EN EL ORÁCULO (delay = 1 ms, n pequeño)
  println("\n=== 4. EFECTO DEL ORÁCULO CON RETARDO (delay = 1 ms, n = 16 y 32) ===")
  for {
    n <- Seq(16, 32)
    umbral <- Seq(2, 8)
  } {
    val s = generarCadena(n)
    val o = crearOraculo(1)(s)
    val tTMSeq = standardConfig measure { reconstruirCadenaTurboMejorada(n, o) }
    val tTMPar = standardConfig measure { reconstruirCadenaTurboMejoradaPar(umbral)(n, o) }
    println(f"n=$n%2d | u=$umbral%2d | TMej(delay=1) Seq=${tTMSeq.value}%8.2f ms | Par=${tTMPar.value}%8.2f ms | Speedup=${tTMSeq.value / tTMPar.value}%5.2fx")
  }
}