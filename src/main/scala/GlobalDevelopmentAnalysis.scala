import com.opencsv.CSVReader
import java.io.{File, FileReader}
import scala.jdk.CollectionConverters._
import scala.collection.mutable.{ListBuffer, Map as MutableMap}
import scala.util.{Try, Using, Success, Failure}


// Extension methods for Iterable[Double].
// Adds a `minMax` method to find the minimum and maximum values in a collection of doubles.
object DoubleIterableExtensions:
  extension (self: Iterable[Double])
    def minMax: (Double, Double) =
      var minVal = Double.MaxValue
      var maxVal = Double.MinValue
      self.foreach { x =>
        if x < minVal then minVal = x
        if x > maxVal then maxVal = x
      }
      (minVal, maxVal)

// Import the new minMax method.
import DoubleIterableExtensions._


// Represents a single row of development indicator data from the CSV.
// Uses Option[T] to handle potentially missing data safely.
case class DevIndicator(
                         year: Option[Int],
                         country: String,
                         region: Option[String],
                         lifeExpectancy: Option[Double],
                         childMortality: Option[Double],
                         schoolEnrollment: Option[Double],
                         healthcareCapacityIndex: Option[Double],
                         healthDevelopmentRatio: Option[Double],
                         forestArea: Option[Double]
                       )


// Trait defining a normalization method for indicators.
trait Indicator:
  def normalize(value: Double, min: Double, max: Double): Double

// Normalization for indicators where higher values are better.
case object PositiveIndicator extends Indicator:
  override def normalize(value: Double, min: Double, max: Double): Double =
    if max - min == 0 then 0.0 else (value - min) / (max - min)


// Normalization for indicators where lower values are better.
case object NegativeIndicator extends Indicator:
  override def normalize(value: Double, min: Double, max: Double): Double =
    if max - min == 0 then 0.0 else 1.0 - ((value - min) / (max - min))


// Handles loading, parsing, and categorizing CSV data.
class CSVProcessor(filePath: String):


  // Variables to hold parsed data. Options are used for potential loading failures.
  var headers: Option[List[String]] = None
  var allRecords: Option[List[DevIndicator]] = None
  var countryRecords: Option[List[DevIndicator]] = None
  var regionRecords: Option[List[DevIndicator]] = None


  // Reads raw CSV data using CSVReader, handling file I/O errors with Try.
  // Ensures reader resources are closed automatically.
  private def loadRawCsvData(): Try[List[Array[String]]] =
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>
      val rows = reader.readAll().asScala.toList
      if rows.isEmpty then
        throw new IllegalArgumentException(s"CSV file at $filePath is empty or contains no data rows.")
      rows
    } match {
      case Success(rows) => Success(rows)
      case Failure(ex) => Failure(ex)
    }

