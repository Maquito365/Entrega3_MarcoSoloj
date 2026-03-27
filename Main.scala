import scala.collection.immutable.Seq

// -----------------------
// Datos
// -----------------------
case class Person(id: Int, name: String, age: Int, country: String, score: Double)

object Main extends App {

  val people = Seq(
    Person(1, "Ana", 28, "ES", 88.5),
    Person(2, "Luis", 34, "MX", 92.0),
    Person(3, "Marta", 22, "ES", 75.0),
    Person(4, "John", 40, "US", 95.0),
    Person(5, "Sofía", 30, "AR", 82.0)
  )

  // -----------------------
  // 1) Imperativo
  // -----------------------
  def procAverageScore(data: Seq[Person]): Double = {
    var total = 0.0
    var count = 0

    for (p <- data) {
      total += p.score
      count += 1
    }

    if (count == 0) 0.0 else total / count
  }

  println(s"Procedural avg score: ${procAverageScore(people)}")

  // -----------------------
  // 2) Funcional
  // -----------------------
  def isFrom(country: String): Person => Boolean =
    p => p.country == country

  def functionalStats(data: Seq[Person]): Map[String, Double] = {
    val avgAge = data.map(_.age).sum.toDouble / data.size
    val maxScore = data.map(_.score).max
    val prodNorm = data.map(_.score / 100.0).foldLeft(1.0)(_ * _)

    Map(
      "avgAge" -> avgAge,
      "maxScore" -> maxScore,
      "prodNorm" -> prodNorm
    )
  }

  println(s"Functional stats: ${functionalStats(people)}")
  println(s"From ES: ${people.filter(isFrom("ES")).map(_.name)}")

  // -----------------------
  // 3) Orientado a objetos
  // -----------------------
  class PeopleCollection(private val persons: Seq[Person]) {

    def add(p: Person): PeopleCollection =
      new PeopleCollection(persons :+ p)

    def filter(pred: Person => Boolean): PeopleCollection =
      new PeopleCollection(persons.filter(pred))

    def sortByKey[T](f: Person => T)(implicit ord: Ordering[T]): PeopleCollection =
      new PeopleCollection(persons.sortBy(f))

    def topN(n: Int): Seq[Person] =
      persons.sortBy(- _.score).take(n)

    def groupByCountry: Map[String, Seq[Person]] =
      persons.groupBy(_.country)

    def toSeq: Seq[Person] = persons
  }

  val coll = new PeopleCollection(people)
  println(s"OOP top 2: ${coll.topN(2).map(_.name)}")
  println(s"OOP grouped: ${coll.groupByCountry.keys}")

  // -----------------------
  // 4) Declarativo (DSL)
  // -----------------------
  sealed trait Cond {
    def test(p: Person): Boolean
  }

  case class Eq[T](field: Person => T, value: T) extends Cond {
    def test(p: Person): Boolean = field(p) == value
  }

  case class Gt[T](field: Person => T, value: T)(implicit ord: Ordering[T]) extends Cond {
    def test(p: Person): Boolean = ord.gt(field(p), value)
  }

  case class Lt[T](field: Person => T, value: T)(implicit ord: Ordering[T]) extends Cond {
    def test(p: Person): Boolean = ord.lt(field(p), value)
  }

  case class Query(
    where: Seq[Cond] = Seq.empty,
    select: Seq[Person => Any] = Seq.empty,
    orderBy: Option[Person => Double] = None,
    limit: Option[Int] = None
  )

  object Query {
    def run(q: Query, data: Seq[Person]): Seq[Any] = {

      def matches(p: Person): Boolean =
        q.where.forall(_.test(p))

      val filtered = data.filter(matches)

      val ordered =
        q.orderBy.map(f => filtered.sortBy(p => -f(p))).getOrElse(filtered)

      val limited =
        q.limit.map(n => ordered.take(n)).getOrElse(ordered)

      if (q.select.isEmpty)
        limited
      else
        limited.map(p => q.select.map(sel => sel(p)))
    }
  }

  // -----------------------
  // Ejemplo declarativo
  // -----------------------
  val q = Query(
    where = Seq(
      Eq(_.country, "ES"),
      Gt(_.age, 25)
    ),
    select = Seq(_.id, _.name),
    orderBy = Some(_.score),
    limit = Some(10)
  )

  println(s"Declarative result: ${Query.run(q, people)}")
}