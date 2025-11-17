object Queries {
  def query_1(db: Database, ageLimit: Int, cities: List[String]): Option[Table] =
    Some(db.selectTables(List("Customers")).get(0) // luam tabela customers
      .filter(Field("age", _.toInt > ageLimit) && Field("city", cities.contains(_))) // filtram dupa 2 fielduri age si city
      .sort("id")) // sortam cresacator dupa id


  def query_2(db: Database, date: String, employeeID: Int): Option[Table] =
    Some(db.selectTables(List("Orders")).get(0) // luam tabela orders
      .filter(Not(Field("employee_id", _.toInt == employeeID)) && Field("date", _ > date)) // filtram dupa doua fielduri
      .select(List("order_id", "cost")) // selectam doar coloanele order_id si cost
      .sort("cost", false)) // sortam descrescator dupa cost

  def query_3(db: Database, minCost: Int): Option[Table] =
    Some(db.selectTables(List("Orders")).get(0) // luam tabela orders
    .filter(Field("cost", _.toInt > minCost)) // filtram dupa cost
    .select(List("order_id", "employee_id", "cost")) // selectam doar coloanele dorite
    .sort("employee_id")) // sortam crescator dupa employee id
}

