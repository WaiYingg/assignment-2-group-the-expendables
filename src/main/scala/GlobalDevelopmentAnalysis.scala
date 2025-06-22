import scala.io.Source
import scala.util.{Try,Using, Success, Failure}

case class DevIndicator(
  year:Int,
  country:String,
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
    val path = "src/main/resources/Global_Development_Indicators_2000_2020.csv"

    val data: Seq[DevIndicator] = Using(Source.fromFile(path)) {
      source => source.getLines().drop(1).flatMap(parseLine).toSeq
    } match {
      case Success(records) => records
      case Failure(ex) =>
        println(s"Failed to load data: ${ex.getMessage}")
        return
    }

    // Question 1: Highest life expectancy
    val bestLife = data
      .filter(_.lifeExpectancy.isDefined)
      .maxBy(_.lifeExpectancy.get)
    println(s"Question 1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year})")

    // Question 2: Best overall health and education
    val countryScores = data.groupBy(_.country).map { case (country, records) =>
      val avgScore = records.flatMap(r =>
        for {
          le <- r.lifeExpectancy
          cm <- r.childMortality
          se <- r.schoolEnrollment
          hc <- r.healthcareCapacity
          hd <- r.healthDevRatio
        } yield (le + (100 - cm) + se + hc + hd) / 5
      ).sum / records.size
      (country, avgScore)
    }
    val bestCountry = countryScores.maxBy(_._2)
    println(f"Q2: Best Health & Education: ${bestCountry._1} with average score ${bestCountry._2}%.2f")

    // Q3: Forest loss from 2000 to 2020
    val forestData = data.filter(r => r.year == 2000 || r.year == 2020)
      .groupBy(_.country)
      .collect {
        case (country, records) if records.length == 2 =>
          val loss = records.find(_.year == 2000).flatMap(_.forestArea).getOrElse(0.0) -
            records.find(_.year == 2020).flatMap(_.forestArea).getOrElse(0.0)
          (country, loss)
      }
    val highestLoss = forestData.maxBy(_._2)
    println(f"Q3: Highest Forest Loss: ${highestLoss._1} with ${highestLoss._2}%.2f%% loss")
  }
}

