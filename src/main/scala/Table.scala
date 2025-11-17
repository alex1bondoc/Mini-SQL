
type Row = Map[String, String]
type Tabular = List[Row]

case class Table (tableName: String, tableData: Tabular) {

  // TODO 1.0
  def header: List[String] = tableData.head.keys.toList; // cheile din primul rand pentru ca toate randurile au aceleasi chei
  def data: Tabular = tableData; // lista de map
  def name: String = tableName; // numele tabelului


  // TODO 1.1
  override def toString: String = {
    val headers = header.mkString(","); // facem string de tipul cheie,cheie,cheie...
    val rows = tableData.map(row => header.map(col => row.getOrElse(col, "")).mkString(",")); // luam fiecare rand si il facem de tip string value,value,value...
    val sol = (headers :: rows); // combinam toate stringurile
    sol.mkString("\n") // separam cu endline la fiecare rand
  }

  // TODO 1.3
  def insert(row: Row): Table = {
    // verificam daca mai exista coloana asta
    if (!tableData.contains(row)) {
      // daca nu exista
      Table(tableName, tableData :+ row) //tabel nou cu un rand nou adaugat la final
    } else {
      // daca exista nu mai trebuie sa adaugam iar
      this
    }
  }



  // TODO 1.4
  def delete(row: Row): Table = {
    // daca randul nu exista in table
    if(!tableData.contains(row)){
      this // returnam tabelul asa cum e
    }
    else {
      // daca exista atunci il scoate folosind un foldright
      val newTableData = tableData.foldRight(Nil : List[Row])((curr, acc)=> {
        if(row == curr){
          acc
        }
        else {
          acc match
            case Nil => curr :: acc
            case xs => curr ::xs
        }
      }); // adaugam toate randurile mai putin ala pe care nu-l vrem
      Table(tableName, newTableData) // un tabel nou fara randul pe care nu-l vrem
    }
  }


  // TODO 1.5
  def sort(column: String, ascending: Boolean = true): Table = {
    val sortedData = tableData.sortBy(_.getOrElse(column, "")) // sortam dupa coloana column
    if (ascending) Table(tableName, sortedData) // daca vrea crescator returnam tabel sortat crescator
    else Table(tableName, sortedData.reverse) // daca vrea descrescator returnam un tabel sortat descrescator
  }


  // TODO 1.6
  def select(columns: List[String]): Table = {
    val newData = tableData.map(row => columns.map(col => col -> row.getOrElse(col, "")).toMap) // luam doar coloanele din lista de stringrui
    Table(tableName, newData) // tabel nou doar cu coloanele bune
  }


  // TODO 1.7
  // Construiti headerele noi concatenand numele tabelei la headere
  def cartesianProduct(otherTable: Table): Table = {
    val newData = this.tableData.foldLeft(Nil : List[Map[String, String]]) { (acc, row1) =>
      val combinedRows = otherTable.tableData.map { row2 =>
        val newRow1 = this.header.map(key => this.name + "." + key -> row1.getOrElse(key, "")).toMap // randul din primul table
        val newRow2 = otherTable.header.map(key => otherTable.name + "." + key -> row2.getOrElse(key, "")).toMap // randul din other
        newRow1 ++ newRow2 // concatenarea celor doua mapuri
      }
      acc ++ combinedRows // adaugam randurile noi in acc
    }
    Table("", newData) // returnam un tabel anonim
  }


  // TODO 1.8
  def join(other: Table)(col1: String, col2: String): Table = {
    val combinedHeaders = (header ++ other.header.filter(_ != col2)).distinct // noul header pentru a vedea tot ce luam fara col2 pentru ca dispare si se suprapune cu col1

    // vedem unde se potriveste col1 cu col2 adica row1(col1) == row2(col2)
    val matchingRows = tableData.foldLeft(List.empty[Map[String, String]]) { (acc, row1) =>
      // luam un rand din prima tabela si vedem daca ii gasim perechea in cea de a doua tabela
      val newRows = other.tableData.filter { row2 =>
        row1.getOrElse(col1, "") == row2.getOrElse(col2, "") // coloanele respective sunt egale
      }.map { row2 =>
        // pentru fiecare header nou construim noul rand
        combinedHeaders.map { col =>
          if (header.contains(col) && other.header.contains(col)) { // daca avem aceeasi coloana in ambele tabele
            val value1 = row1.getOrElse(col, "")
            val value2 = row2.getOrElse(col, "")
            col -> (if (value1 == value2) value1 // daca val sunt egale punem valoarea
            else value1 + ";" + value2) // daca sunt diferite le punem cu ; intre ele
          } else { // daca apare doar in una
            col -> row1.getOrElse(col, row2.getOrElse(col, ""))
          }
        }.toMap
      }
      acc ++ newRows // adaugam noul rand creat in acc
    }

    // luam doar randurile din prima tabela care nu exista si in tabela 2
    val onlyInThis = tableData.filterNot { row1 =>
      other.tableData.exists { row2 =>
        row1.getOrElse(col1, "") == row2.getOrElse(col2, "")
      }
    }.map { row1 =>
      // adaugam valoarea din tabela 1 sau "" daca col apare in prima tabela
      combinedHeaders.map { col =>
        col -> row1.getOrElse(col, "")
      }.toMap
    }

    // elementele care sunt doar in cel de al doilea tabel
    val emptyRow1 = Map.empty[String, String]
    val onlyInOther = other.tableData.filterNot { row2 =>
      tableData.exists { row1 =>
        row1.getOrElse(col1, "") == row2.getOrElse(col2, "")
      }
    }.map { row2 =>
      combinedHeaders.map { col =>
        // adaugam elementele care apar doar in cea de a doua tabela verificand ca col == col1 sa puntem valoarea din col2
        if (col == col1) col-> row2.getOrElse(col2, "")
        else col -> row2.getOrElse(col, "")
      }.toMap
    }
    // Final result
    Table("", matchingRows ++ onlyInThis ++ onlyInOther)

  }

  // TODO 2.3
  def filter(f: FilterCond): Table = {
    val filteredData = tableData.filter(row => f.eval(row).contains(true))
    Table(tableName, filteredData)
  }


  // TODO 2.4
  def update(f: FilterCond, updates: Map[String, String]): Table = {
    val newData = tableData.map { row =>
      if (f.eval(row).contains(true)) row ++ updates
      else row
    }
    Table(tableName, newData)
  }


  // TODO 3.5
  // Implement indexing
  def apply(i: Int): Row = tableData(i)

}

object Table {
  // TODO 1.2
  def fromCSV(csv: String): Table = {
    val lines = csv.trim.split("\n").toList // liniile sub forma de stringuri
    val header = lines.head.split(",").map(_.trim).toList // luam prima lista care reprezinta headerul
    val data = lines.tail.map { line =>
      header.zip(line.split(",", -1).map(_.trim)).toMap // creem un map folosind zip luan linia si lista elementelor din header
    }
    Table("", data) // returnam un table anonim cu data
  }


  // TODO 1.9
  def apply(name: String, s: String): Table = {
    val table = fromCSV(s)
    Table(name, table.tableData) // creem un tabel cu ce luam din string
  }

}
