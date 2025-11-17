import scala.language.implicitConversions

trait FilterCond {
  def eval(r: Row): Option[Boolean]

  // TODO 2.2 - Operatorii logici
  def ===(other: FilterCond): FilterCond = Equal(this, other)
  def &&(other: FilterCond): FilterCond = And(this, other)
  def ||(other: FilterCond): FilterCond = Or(this, other)
  def unary_! : FilterCond = Not(this)
}

case class Field(colName: String, predicate: String => Boolean) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    Some(predicate(r.get(colName).get)) // predicate(r.get(colName).get)
  }
}

case class Compound(op: (Boolean, Boolean) => Boolean, conditions: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
      val evaluations = conditions.map(_.eval(r).get) // creem o lista de booleene
      Some(evaluations.reduce(op)) // o reducem adica aplicam && sau || pe toata lista
  }
}

case class Not(f: FilterCond) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    f.eval(r).map(v => !v) // returnam rezulatatul negat
  }
}

def And(f1: FilterCond, f2: FilterCond): FilterCond = Compound(_ && _, List(f1, f2))

def Or(f1: FilterCond, f2: FilterCond): FilterCond = Compound(_ || _, List(f1, f2))

def Equal(f1: FilterCond, f2: FilterCond): FilterCond = new FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    // conditiile dau acelasi rezultat pe acelasi rand
    (f1.eval(r), f2.eval(r)) match {
      case (Some(v1), Some(v2)) => Some(v1 == v2)
      case _ => None
    }
  }
}

case class Any(fs: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    val evaluations = fs.flatMap(_.eval(r))
    if (evaluations.isEmpty) None
    else Some(evaluations.exists(identity))
  }
}

case class All(fs: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    val evaluations = fs.flatMap(_.eval(r))
    if (evaluations.isEmpty) None
    else Some(evaluations.forall(identity))
  }
}
