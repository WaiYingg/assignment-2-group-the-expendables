import com.opencsv.CSVReader
import java.io.{File, FileReader}
import scala.collection.JavaConverters._ // For converting Java List to Scala Seq
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.{Map => MutableMap} // Alias mutable.Map to MutableMap

// ONLY scala.util imports remaining for resource management and error handling
import scala.util.{Try, Using, Success, Failure}
import GlobalDevelopmentAnalysis._ // Keep this for your RichDoubleCollection

// Case class to represent Global Development Indicator data
case class DevIndicator(
                         year: Int,
                         country: String,
                         lifeExpectancy: Option[Double],
                         childMortality: Option[Double],
                         schoolEnrollment: Option[Double],
                         healthcareCapacityIndex: Option[Double], // Changed from hospitalBeds
                         healthDevelopmentRatio: Option[Double],  // Changed from physicians
                         forestArea: Option[Double]
                       )

// Trait and objects for normalization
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


// CSVProcessor class adapted for DevIndicator using opencsv and header indexing
class CSVProcessor(filePath: String) {


  // Regions to exclude during parsing. Defined here to ensure data is clean before analysis.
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


  // Method to read CSV file and parse it into a list of DevIndicator instances
  def readCSV(): Option[List[DevIndicator]] = {
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>
      val rows = reader.readAll().asScala.toArray


      if (rows.isEmpty) {
        println(s"CSV file at $filePath is empty or contains no data rows.")
        return Some(List.empty[DevIndicator]) // Return empty list if no data rows
      }


      val header = rows.head.map(_.trim)


      // Map to store indices of relevant columns. These must exactly match your CSV headers.
      val indices: MutableMap[String, Int] = MutableMap(
        "year" -> header.indexOf("year"),
        "country" -> header.indexOf("country_name"),
        "lifeExpectancy" -> header.indexOf("life_expectancy"),
        "childMortality" -> header.indexOf("child_mortality"),
        "schoolEnrollment" -> header.indexOf("school_enrollment_secondary"),
        "healthcareCapacityIndex" -> header.indexOf("healthcare_capacity_index"), // Changed
        "healthDevelopmentRatio" -> header.indexOf("health_development_ratio"), // Changed
        "forestArea" -> header.indexOf("forest_area_pct")
      )


      // Validate that all required headers exist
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
        val healthcareCapacityIndex = Try(getValue(indices("healthcareCapacityIndex")).toDouble).toOption // Changed
        val healthDevelopmentRatio = Try(getValue(indices("healthDevelopmentRatio")).toDouble).toOption // Changed
        val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption


        if (!excludeRegions.contains(country) && country.nonEmpty && year > 0) {
          dataBuffer += DevIndicator(
            year,
            country,
            lifeExpectancy,
            childMortality,
            schoolEnrollment,
            healthcareCapacityIndex, // Changed
            healthDevelopmentRatio, // Changed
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


// Main analysis object
object GlobalDevelopmentAnalysis {


  def main(args: Array[String]): Unit = {
    // Define the CSV file path.
    // This uses System.getProperty("user.dir") to construct a path relative to the project's root directory.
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


  // Implicit class to extend Iterable[Double] with a minMax method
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








