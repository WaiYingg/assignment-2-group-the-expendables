import com.opencsv.CSVReader
import java.io.{File, FileReader}
import scala.collection.JavaConverters._ 
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.{Map => MutableMap}
import scala.util.{Try, Using, Success, Failure}
import GlobalDevelopmentAnalysis._ 

case class DevIndicator(
                         year: Int,
                         country: String,
                         lifeExpectancy: Option[Double],
                         childMortality: Option[Double],
                         schoolEnrollment: Option[Double],
                         hospitalBeds: Option[Double],
                         physicians: Option[Double],
                         forestArea: Option[Double]
                       )

trait Indicator {
  def normalize(value: Double, min: Double, max: Double): Double
}

case object PositiveIndicator extends Indicator {
  def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else (value - min) / (max - min)
  }
}

case object NegativeIndicator extends Indicator {
  def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else 1.0 - ((value - min) / (max - min))
  }
}

class CSVProcessor(filePath: String) {

  private val excludeRegions = Set(
    "World", "Africa Eastern and Southern", "Africa Western and Central",
    "East Asia & Pacific", "East Asia & Pacific (excluding high income)", "East Asia & Pacific (IDA & IBRD countries)",
    "Europe & Central Asia", "Europe & Central Asia (excluding high income)", "Europe & Central Asia (IDA & IBRD countries)",
    "European Union", "High income", "IDA & IBRD total", "IDA countries", "IDA total", "IDA blend", "IDA only",
    "IBRD only", "Latin America & Caribbean", "Latin America & Caribbean (excluding high income)",
    "Latin America & Caribbean (IDA & IBRD countries)", "Least developed countries: UN classification", "Low income",
    "Lower middle income", "Middle East & North Africa", "Middle East & North Africa (excluding high income)",
    "Middle East & North Africa (IDA & IBRD countries)", "North America", "OECD members", "Other small states",
    "Pacific island small states", "Post-demographic dividend", "Pre-demographic dividend", "Small states",
    "South Asia", "South Asia (IDA & IBRD countries)", "Sub-Saharan Africa", "Sub-Saharan Africa (excluding high income)",
    "Sub-Saharan Africa (IDA & IBRD countries)", "Upper middle income", "Euro Area",
    "Fragile and conflict affected situations", "Developing economies", "Heavily indebted poor countries (HIPC)"
  )
  
  def readCSV(): Option[List[DevIndicator]] = {
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>
      val rows = reader.readAll().asScala.toArray

      if (rows.isEmpty) {
        println(s"CSV file at $filePath is empty or contains no data rows.")
        return Some(List.empty[DevIndicator]) 
      }

      val header = rows.head.map(_.trim)
      
      val indices: MutableMap[String, Int] = MutableMap(
        "year" -> header.indexOf("year"),
        "country" -> header.indexOf("country_name"),
        "lifeExpectancy" -> header.indexOf("life_expectancy"),
        "childMortality" -> header.indexOf("child_mortality"),
        "schoolEnrollment" -> header.indexOf("school_enrollment_secondary"),
        "hospitalBeds" -> header.indexOf("hospital_beds_per_1000"),
        "physicians" -> header.indexOf("physicians_per_1000"),
        "forestArea" -> header.indexOf("forest_area_pct")
      )

      val missingHeaders = indices.filter { case (_, index) => index == -1 }.keys
      if (missingHeaders.nonEmpty) {
        throw new IllegalArgumentException(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}")
      }

      val dataBuffer = ArrayBuffer.empty[DevIndicator]
      for (i <- 1 until rows.size) {
        val cols = rows(i).map(_.trim)

        def getValue(index: Int): String =
          if (index >= 0 && index < cols.length && cols(index).nonEmpty) cols(index) else ""

        val year = Try(getValue(indices("year")).toInt).getOrElse(0)
        val country = getValue(indices("country"))
        val lifeExpectancy = Try(getValue(indices("lifeExpectancy")).toDouble).toOption
        val childMortality = Try(getValue(indices("childMortality")).toDouble).toOption
        val schoolEnrollment = Try(getValue(indices("schoolEnrollment")).toDouble).toOption
        val hospitalBeds = Try(getValue(indices("hospitalBeds")).toDouble).toOption
        val physicians = Try(getValue(indices("physicians")).toDouble).toOption
        val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption

        if (!excludeRegions.contains(country) && country.nonEmpty && year > 0) {
          dataBuffer += DevIndicator(
            year,
            country,
            lifeExpectancy,
            childMortality,
            schoolEnrollment,
            hospitalBeds,
            physicians,
            forestArea
          )
        }
      }
      dataBuffer.toList
    } match {
      case Success(records) => Some(records)
      case Failure(ex) =>
        println("An error occurred during CSV file processing: " + ex.getMessage)
        None
    }
  }
}

object GlobalDevelopmentAnalysis {

  def main(args: Array[String]): Unit = {

    val path = System.getProperty("user.dir") + "\\src\\main\\resources\\Global_Development_Indicators_2000_2020.csv"

    val csvProcessor = new CSVProcessor(path)
    val dataOption = csvProcessor.readCSV()

    dataOption match {
      case Some(data) =>
        val analysisService = new GlobalDevelopmentAnalysisService(data)
        println("Starting Global Development Analysis:\n")
        analysisService.analyzeLifeExpectancyQ1()
        analysisService.analyzeHealthEducationQ2()
        analysisService.analyzeForestAreaLossQ3()
        println("\nAnalysis Complete.")
      case None =>
        println("Analysis could not proceed due to failure in reading CSV data. Check file path and format.")
    }
  }
  
  implicit class RichDoubleCollection(val self: Iterable[Double]) extends AnyVal {
    def minMax: (Double, Double) = {
      if (self.isEmpty) throw new NoSuchElementException("Empty collection for minMax")
      var minVal = Double.MaxValue
      var maxVal = Double.MinValue
      self.foreach { x =>
        if (x < minVal) minVal = x
        if (x > maxVal) maxVal = x
      }
      (minVal, maxVal)
    }
  }
}
