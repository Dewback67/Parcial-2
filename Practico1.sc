// Aca Empieza el primer ejercicio
def crearTransformacion(
    factor: Double,
    desplazamiento: Double
): Double => Double = {
  x => factor * x + desplazamiento
}

val corregirError: Double => Double =
  crearTransformacion(1.0, -1.5)

val calibrarSensor: Double => Double =
  crearTransformacion(1.04, 0.0)

val convertirFahrenheit: Double => Double =
  crearTransformacion(1.8, 32.0)

val procesarTemperatura: Double => Double =
  corregirError
    .andThen(calibrarSensor)
    .andThen(convertirFahrenheit)

println(procesarTemperatura(20))
println(procesarTemperatura(30))
println(procesarTemperatura(10))

// Aca Termina el primer ejercicio

// Aca Empieza el segundo ejercicio

def crearValidador(minimo: Int)(maximo: Int)(numero: Int): Boolean = {
  numero >= minimo && numero <= maximo
}

val validarPorcentaje: Int => Boolean =
  crearValidador(0)(100)

val validarEdad: Int => Boolean =
  crearValidador(18)(65)

val validarNota: Int => Boolean =
  crearValidador(0)(100)

def evaluar(numero: Int, validador: Int => Boolean): String = {
  if (validador(numero)) "VALIDO"
  else "INVALIDO"
}

println(evaluar(75, validarPorcentaje))
println(evaluar(15, validarEdad))
println(evaluar(100, validarNota))
println(evaluar(70, validarEdad))
println(evaluar(-10, validarNota))
// Aqui termina el segundo ejercicio

// Aca empieza el ejercicio 3


import scala.annotation.tailrec

def procesarRango(
    desde: Int,
    hasta: Int,
    transformar: Int => Int,
    combinar: (Int, Int) => Int,
    valorInicial: Int
): Int = {
  @tailrec
  def recorrer(n: Int, acumulado: Int): Int = {
    if (n > hasta) acumulado
    else recorrer(n + 1, combinar(acumulado, transformar(n)))
  }

  recorrer(desde, valorInicial)
}

def contarDivisores(n: Int): Int = {
  def contar(d: Int): Int = {
    if (d > n) 0
    else if (n % d == 0) 1 + contar(d + 1)
    else contar(d + 1)
  }

  if (n <= 0) 0 else contar(1)
}

def maximoDivisores(desde: Int, hasta: Int): Int =
  procesarRango(
    desde,
    hasta,
    contarDivisores,
    (a: Int, b: Int) => a.max(b),
    0
  )

def buscar(
    desde: Int,
    hasta: Int,
    condicion: Int => Boolean
): Int = {
  if (desde > hasta) -1
  else if (condicion(desde)) desde
  else buscar(desde + 1, hasta, condicion)
}

def esPrimo(n: Int): Boolean = {
  def comprobar(d: Int): Boolean = {
    if (d * d > n) true
    else if (n % d == 0) false
    else comprobar(d + 1)
  }

  if (n < 2) false else comprobar(2)
}


println(maximoDivisores(22, 26)) 
println(buscar(6, 11, esPrimo)) 
println(buscar(24, 28, esPrimo)) 

// Termina el 3 RAH RAH RAH
// LOS HUESOS PARA LOS PERROS, LA CARNE PARA LOS LEONES