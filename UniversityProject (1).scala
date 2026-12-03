import scala.util.Random

class Address(val country: String, val city: String) {
  require(country.trim.nonEmpty && city.trim.nonEmpty, "Порожня адреса")
  override def toString: String = s"$country, $city"
}

class Token(val amount: Int, val symb: String) {
  require(amount >= 0 && symb.trim.nonEmpty, "Некоректний токен")
  def +(value: Token): Token = {
    require(symb == value.symb, "Різні токени")
    new Token(Math.addExact(amount, value.amount), symb)
  }
  def -(value: Token): Token = {
    require(symb == value.symb && amount >= value.amount, "Недостатньо токенів або різні символи")
    new Token(amount - value.amount, symb)
  }
  override def toString: String = s"$amount $symb"
}

trait Trading {
  def sell(amount: Token): Unit
  def buy(amount: Token): Unit
}

class Human(private val _name: String, private val _age: Int,
            val address: Address, private var _balance: Token) extends Trading {
  require(_name.trim.nonEmpty && _age >= 0, "Некоректні дані людини")
  def name: String = _name
  def age: Int = _age
  def balance: Token = _balance
  def deposite(value: Token): Unit = { _balance = _balance + value }
  def withdraw(value: Token): Unit = { _balance = _balance - value }
  override def buy(amount: Token): Unit = deposite(amount)
  override def sell(amount: Token): Unit = withdraw(amount)
  def show(): String = s"Ім'я: $name, вік: $age, адреса: $address, баланс: $balance"
}

class Student(name: String, age: Int, val group: String,
              address: Address, initialBalance: Token) extends Human(name, age, address, initialBalance) {
  require(group.trim.nonEmpty, "Порожня група")
  private var _estimation = Random.nextInt(5) + 1
  def estimation: Int = _estimation
  def study(): Unit = { _estimation = Random.nextInt(5) + 1 }
  private var _fiat: Double = 1000.0
  def fiat: Double = _fiat
  def buyTokens(value: Token): Unit = {
    require(value.symb == this.balance.symb, "Різні токени")
    val cost = Exchange.quote(value)
    require(_fiat >= cost, "Недостатньо грошей")
    require(this.balance.amount <= Int.MaxValue - value.amount, "Переповнення балансу")
    Exchange.buy(value)
    buy(value)
    _fiat -= cost
  }
  override def show(): String = s"${super.show()}, група: $group, оцінка: $estimation, гроші: $fiat"
}

class Course(val title: String, val price: Token, val start: Int, val end: Int) {
  require(title.trim.nonEmpty && start >= 1 && start <= end, "Некоректний курс")
  private var _students: List[Student] = Nil
  def students: List[Student] = _students
  def studentCount: Int = students.size
  def addStudent(student: Student): Unit = {
    require(!_students.contains(student), "Студент вже записаний")
    _students = _students :+ student
  }
  override def toString: String = s"$title ($start-$end), ціна: $price"
}

class Teacher(name: String, age: Int, val salary: Double, val limit: Int,
              address: Address, initialBalance: Token) extends Human(name, age, address, initialBalance) {
  require(salary >= 0 && limit >= 0, "Некоректна зарплата або ліміт")
  private var _courses: List[Course] = Nil
  def courses: List[Course] = _courses
  def students: List[Student] = courses.flatMap(_.students).distinct
  def studentCount: Int = students.size
  def addCourses(course: Course): Unit = {
    require(courses.size < limit && !courses.contains(course), "Ліміт курсів або повторний курс")
    _courses = _courses :+ course
  }
  def findStudentsByGroup(group: String): List[Student] = students.filter(_.group == group)
  def averageEstimation: Option[Double] =
    if (students.isEmpty) None else Some(students.map(_.estimation).sum.toDouble / studentCount)
  override def show(): String = s"${super.show()}, зарплата: $salary, курси: ${courses.size}/$limit, студентів: $studentCount"
}

class DataList(private var _teachers: List[Teacher] = Nil) {
  def teachers: List[Teacher] = _teachers
  def addTeacher(teacher: Teacher): Unit = {
    require(!_teachers.contains(teacher), "Викладача вже додано")
    _teachers = _teachers :+ teacher
  }
  def printAllInformation(): Unit = teachers.foreach { t =>
    println(t.show())
    t.courses.foreach { c =>
      println("  " + c)
      c.students.foreach(s => println("    " + s.show()))
    }
  }
  def findTeachers(count: Int): List[Teacher] = teachers.filter(_.studentCount > count)
  def sortByStudentCount(): List[Teacher] = teachers.sortBy(t => -t.studentCount)
  def findTeachersByCity(city: String): List[Teacher] = teachers.filter(_.address.city == city)
  def totalStudentAssignments: Int = teachers.map(_.studentCount).sum
}

trait UnivFactory {
  def createAddress(): Address
  def createToken(amount: Int): Token
  def createStudent(name: String, age: Int, group: String): Student
  def createTeacher(name: String, age: Int, salary: Double, limit: Int): Teacher
  def createCourse(title: String, price: Int, start: Int, end: Int): Course
}

class KhersonStateUniversityFactory extends UnivFactory {
  def createAddress(): Address = new Address("Ukraine", "Kherson")
  def createToken(amount: Int): Token = new Token(amount, "e-EDU")
  def createStudent(name: String, age: Int, group: String): Student =
    new Student(name, age, group, createAddress(), createToken(0))
  def createTeacher(name: String, age: Int, salary: Double, limit: Int): Teacher =
    new Teacher(name, age, salary, limit, createAddress(), createToken(0))
  def createCourse(title: String, price: Int, start: Int, end: Int): Course =
    new Course(title, createToken(price), start, end)
}

object Exchange extends Trading {
  private var fiat = 0.0
  private var reserve: Option[Token] = None
  def init(money: Double, token: Token): Unit = {
    require(reserve.isEmpty && money > 0 && !money.isInfinity && !money.isNaN && token.amount > 0)
    fiat = money
    reserve = Some(token)
  }
  def tokenReserve: Token = reserve.getOrElse(throw new IllegalStateException("Біржу не ініціалізовано"))
  def getTokenPrice(): Double = fiat / tokenReserve.amount
  def get(): (Double, String) = (fiat, tokenReserve.toString)
  def quote(amount: Token): Double = {
    require(amount.symb == tokenReserve.symb && amount.amount > 0 && amount.amount < tokenReserve.amount)
    amount.amount * getTokenPrice()
  }
  override def buy(amount: Token): Unit = {
    val cost = quote(amount)
    val next = tokenReserve - amount
    require(!(fiat + cost).isInfinity)
    fiat += cost
    reserve = Some(next)
  }
  override def sell(amount: Token): Unit = {
    require(amount.amount > 0)
    val next = tokenReserve + amount
    val cost = amount.amount * getTokenPrice()
    require(cost < fiat, "Недостатньо грошей на біржі")
    fiat -= cost
    reserve = Some(next)
  }
}

object Platform {
  private var token = new Token(1000000, "e-EDU")
  private var data: Option[DataList] = None
  private var day = 0
  def init(value: DataList): Unit = { require(data.isEmpty); data = Some(value) }
  def balance: Token = token
  def scholarship(grade: Int, priceCourse: Int): Int = {
    require(grade >= 1 && grade <= 5)
    val rate = grade match {
      case 5 => 1.1
      case 4 => 1.0
      case 3 => 0.9
      case 2 => 0.8
      case 1 => 0.7
    }
    math.round(priceCourse * rate).toInt
  }
  def runDay(): Unit = {
    val university = data.getOrElse(throw new IllegalStateException("Платформу не ініціалізовано"))
    day += 1
    println(s"\n=== День $day ===")
    university.teachers.foreach { teacher =>
      teacher.courses.foreach { course =>
        if (day == course.start) {
          course.students.foreach { student =>
            val missing = course.price.amount - student.balance.amount
            if (missing > 0) student.buyTokens(new Token(missing, course.price.symb))
            student.withdraw(course.price)
            teacher.deposite(course.price)
            println(s"${student.name}: оплачено ${course.title}")
          }
        }
        if (day >= course.start && day <= course.end) {
          course.students.foreach(_.study())
          println(s"Навчання: ${course.title}")
        }
        if (day == course.end) sendScholarship(course)
      }
    }
  }
  def sendScholarship(course: Course): Unit = {
    course.students.foreach { student =>
      val reward = new Token(scholarship(student.estimation, course.price.amount), course.price.symb)
      val next = token - reward
      student.deposite(reward)
      token = next
      println(s"${student.name}: оцінка ${student.estimation}, стипендія $reward")
    }
  }
}

object HelloWorld {
  def main(args: Array[String]): Unit = {
    val ksu: UnivFactory = new KhersonStateUniversityFactory()
    val students = List(ksu.createStudent("Ivan", 19, "131 M"),
      ksu.createStudent("Valerii", 20, "131 M"), ksu.createStudent("Anna", 18, "132 M"),
      ksu.createStudent("Oleh", 21, "133 M"), ksu.createStudent("Maria", 19, "133 M"))
    students.foreach(_.deposite(ksu.createToken(100)))
    val ruslan = ksu.createTeacher("Ruslan", 40, 20000, 10)
    val andry = ksu.createTeacher("Andry", 35, 18000, 11)
    val olena = ksu.createTeacher("Olena", 32, 15000, 2)
    val scala = ksu.createCourse("Scala", 100, 1, 2)
    val web = ksu.createCourse("Semantic Web", 150, 1, 3)
    students.take(3).foreach(scala.addStudent)
    students.drop(3).foreach(web.addStudent)
    ruslan.addCourses(scala)
    andry.addCourses(web)
    val data = new DataList()
    List(ruslan, andry, olena).foreach(data.addTeacher)
    Exchange.init(10000.0, ksu.createToken(1000))
    Platform.init(data)
    println("=== Початкові дані ===")
    data.printAllInformation()
    println(s"Біржа: ${Exchange.get()}, ціна: ${Exchange.getTokenPrice()}")
    (1 to 3).foreach(_ => Platform.runDay())
    println("\n=== Після навчання ===")
    data.printAllInformation()
    println(s"Баланс платформи: ${Platform.balance}")
    println(s"Біржа: ${Exchange.get()}, ціна: ${Exchange.getTokenPrice()}")
    println(s"Пошук: ${data.findTeachers(2).map(_.name)}")
    println(s"Сортування: ${data.sortByStudentCount().map(_.name)}")
    println(s"Група 131 M: ${ruslan.findStudentsByGroup("131 M").map(_.name)}")
    println(s"Середня оцінка: ${ruslan.averageEstimation}")
    println(s"Херсон: ${data.findTeachersByCity("Kherson").map(_.name)}")
    println(s"Усього студентів: ${data.totalStudentAssignments}")
    val people: List[Human] = List(students.head, ruslan)
    people.foreach(p => println(p.show()))
  }
}
