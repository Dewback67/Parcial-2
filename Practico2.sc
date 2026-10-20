// Ejercicio 4

trait Reservable {
  def reservar(): String = "Servicio reservado"
}

abstract class Servicio(val nombre: String, val precio: Double) {
  def descripcion: String

  def +(otro: Servicio): Paquete =
    Paquete(this, otro)
}

class Catering(nombre: String, precio: Double)
    extends Servicio(nombre, precio)
    with Reservable {

  def descripcion: String =
    s"Catering: $nombre, precio: $precio Bs"
}

class Fotografia(nombre: String, precio: Double)
    extends Servicio(nombre, precio)
    with Reservable {

  def descripcion: String =
    s"Fotografía: $nombre, precio: $precio Bs"
}

object Servicio {
  def crearCatering(nombre: String, precio: Double): Catering =
    new Catering(nombre, precio)

  def crearFotografia(nombre: String, precio: Double): Fotografia =
    new Fotografia(nombre, precio)
}

case class Paquete(servicio1: Servicio, servicio2: Servicio) {
  def total: Double =
    servicio1.precio + servicio2.precio

  def mostrar(): Unit = {
    println(servicio1.descripcion)
    println(servicio2.descripcion)
    println(s"Total: $total Bs")
  }
}

val catering = Servicio.crearCatering("Comida para eventos", 1500)
val fotografia = Servicio.crearFotografia("Fotografía profesional", 800)

println(catering.descripcion)
println(fotografia.descripcion)
println(catering.reservar())

val paquete = catering + fotografia
paquete.mostrar()

