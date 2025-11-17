case class Database(tables: List[Table]) {
  // TODO 3.0
  override def toString: String = tables.map(_.toString).mkString("\n") // practic scriem un tabel si dupa creem spatiu intre tabele

  // TODO 3.1
  def insert(tableName: String): Database = {
    val newTable = Table(tableName, List()) // un nou tabel
    Database(this.tables :+ newTable); // adaugam tabelul in coada
  }

  // TODO 3.2
  def update(tableName: String, newTable: Table): Database = {
    // inlocuim tabelul tableName cu noul tabel
    val updated = tables.map { t =>
      if (t.name == tableName) newTable
      else t
    }
    Database(updated)
  }

  // TODO 3.3
  def delete(tableName: String): Database = {
    // scoatem tabelul tablename din baza de date
    val newTables = tables.foldRight(Nil : List[Table])((table, acc)=> {
      if(table.tableName == tableName)
        acc
      else table :: acc
    });
    Database(newTables); // returnam baza de date fara tabela respectiva
  }

  // TODO 3.4
  def selectTables(tableNames: List[String]): Option[Database] = {
    val selected = tables.filter(t => tableNames.contains(t.name)) // tabelele cu numele in lista
    Some(Database(selected)) // o noua baza de date
  }

  // TODO 3.5 - Access table by table name
  def apply(index: Int): Table = {
    tables(index) // tabela de la un index
  }
}
