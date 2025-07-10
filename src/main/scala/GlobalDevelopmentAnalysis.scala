import com.opencsv.CSVReader
import java.io.{File, FileReader}
import scala.collection.JavaConverters._
import scala.collection.mutable.{ListBuffer, Map => MutableMap}
import scala.util.{Try, Using, Success, Failure}
import GlobalDevelopmentAnalysis._


case class DevIndicator(
                         year: Option[Int],
                         country: String,
                         lifeExpectancy: Option[Double],
                         childMortality: Option[Double],
                         schoolEnrollment: Option[Double],
                         healthcareCapacityIndex: Option[Double],
                         healthDevelopmentRatio: Option[Double],
                         forestArea: Option[Double]
                       )

trait Indicator {
  def normalize(value: Double, min: Double, max: Double): Double
}


case object PositiveIndicator extends Indicator {
  override def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else (value - min) / (max - min)
  }
}


case object NegativeIndicator extends Indicator {
  override def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else 1.0 - ((value - min) / (max - min))
  }
}


class CSVProcessor(filePath: String) {


  def readCSV(): Option[List[DevIndicator]] = {
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>
      val rows = reader.readAll().asScala.toList




      if (rows.isEmpty) {
        println(s"CSV file at $filePath is empty or contains no data rows.")
        List.empty[DevIndicator]
      } else {
        val header = rows.head.map(_.trim)


        val indices: MutableMap[String, Int] = MutableMap(
          "year" -> header.indexOf("year"),
          "country" -> header.indexOf("country_name"),
          "lifeExpectancy" -> header.indexOf("life_expectancy"),
          "childMortality" -> header.indexOf("child_mortality"),
          "schoolEnrollment" -> header.indexOf("school_enrollment_secondary"),
          "healthcareCapacityIndex" -> header.indexOf("healthcare_capacity_index"),
          "healthDevelopmentRatio" -> header.indexOf("health_development_ratio"),
          "forestArea" -> header.indexOf("forest_area_pct")
        )


        val missingHeaders = indices.filter { case (_, index) => index == -1 }.keys
        if (missingHeaders.nonEmpty) {
          throw new IllegalArgumentException(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}")
        }


        val dataBuffer = ListBuffer.empty[DevIndicator] // Changed ArrayBuffer to ListBuffer


        val totalRowsToDrop = 1010


        val dataRows = if (rows.size > totalRowsToDrop) rows.drop(totalRowsToDrop) else List.empty[Array[String]]


        dataRows.foreach { colsArray =>
          val cols = colsArray.map(_.trim)


          def getValue(index: Int): String =
            if (index >= 0 && index < cols.length && cols(index).nonEmpty) cols(index) else ""


          val country = getValue(indices("country"))


          if (country.nonEmpty) {
            val year = Try(getValue(indices("year")).toInt).toOption


            if (year.isDefined) {
              val lifeExpectancy = Try(getValue(indices("lifeExpectancy")).toDouble).toOption
              val childMortality = Try(getValue(indices("childMortality")).toDouble).toOption
              val schoolEnrollment = Try(getValue(indices("schoolEnrollment")).toDouble).toOption
              val healthcareCapacityIndex = Try(getValue(indices("healthcareCapacityIndex")).toDouble).toOption
              val healthDevelopmentRatio = Try(getValue(indices("healthDevelopmentRatio")).toDouble).toOption
              val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption


              dataBuffer += DevIndicator(
                year,
                country,
                lifeExpectancy,
                childMortality,
                schoolEnrollment,
                healthcareCapacityIndex,
                healthDevelopmentRatio,
                forestArea
              )
            } else {


            }
          }
        }
        dataBuffer.toList
      }
    } match {
      case Success(records) => Some(records)
      case Failure(ex) =>
        println("An error occurred during CSV file processing: " + ex.getMessage)
        None
    }
  }
}
