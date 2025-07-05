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




