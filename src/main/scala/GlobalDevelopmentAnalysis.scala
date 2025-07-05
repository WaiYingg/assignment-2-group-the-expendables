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


