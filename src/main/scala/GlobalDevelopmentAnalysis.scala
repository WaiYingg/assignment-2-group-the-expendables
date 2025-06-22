
case class DevIndicator(
  year:Int;
  country:String;
  lifeExpectancy:Option[Double],
  childMortality:Option[Double],
  schoolEnrollment:Option[Double],
  healthcareCapacity:Option[Double],
  healthDevRatio:Option[Double],
  forestArea:Option[Double]
)

object GlobalDevelopmentAnalysis {

    def parseLine(line:String): Option[DevIndicator]={
      val fields= line.split(",(?=([^\"]*\"[^\"]*\")*[^\"]*$)", -1)

      Try {
        DevIndicator(
          fields(0).toInt,
          fields(2),
          Try(fields(17).toDouble).toOption,  //life expectancy
          Try(fields(18).toDouble).toOption, //child mortality
          Try(fields(19).toDouble).toOption, //school enrollment
          Try(fields(34).toDouble).toOption,  // healthcare capacity
          Try(fields(36).toDouble).toOption, //health dev ratio
          Try(fields(15).toDouble).toOption, //forest area
        )
      }.toOption
    }

  def main(args: Array[String]): Unit = {
    val path = "Global_Development_Indicators_2000_2020.csv"

    val data: Seq[DevIndicator] = Using(Source.fromFile(path)) {
      source => source.getLines().drop(1).flatMap(parseLine).toSeq
    } match {
      caseSuccess(records) => records
      caseFailure(ex) =>
        println(s"Failed to load data: ${ex.Message}")
        return
    }

    // Question 1: Highest life expectancy
    val bestLife = data
      .filter(_.lifeExpectancy.isDefined)
      .maxBy(_.lifeExpectancy.get)
    println(s"Question 1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} ($(bestLife.year})")

  }

}