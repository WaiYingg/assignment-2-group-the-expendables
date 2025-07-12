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


// Orchestrates the data loading and initial categorization.
def load(): Unit =
  loadRawCsvData() match
    case Failure(ex) =>
      println("An error occurred during CSV file loading: " + ex.getMessage)
      this.headers = None
      this.allRecords = None
      this.countryRecords = None
      this.regionRecords = None
    case Success(rawRows) =>
      // Extract headers from the first row.
      val header = rawRows.head.map(_.trim).toList
      this.headers = Some(header)


      // Map column names to their indices for flexible parsing.
      val indices: MutableMap[String, Int] = MutableMap(
        "year" -> header.indexOf("year"),
        "country" -> header.indexOf("country_name"),
        "region" -> header.indexOf("region"),
        "lifeExpectancy" -> header.indexOf("life_expectancy"),
        "childMortality" -> header.indexOf("child_mortality"),
        "schoolEnrollment" -> header.indexOf("school_enrollment_secondary"),
        "healthcareCapacityIndex" -> header.indexOf("healthcare_capacity_index"),
        "healthDevelopmentRatio" -> header.indexOf("health_development_ratio"),
        "forestArea" -> header.indexOf("forest_area_pct")
      )


      // Define and check for required headers. Halt if any are missing.
      val requiredHeaders = List("year", "country", "lifeExpectancy", "childMortality", "schoolEnrollment",
        "healthcareCapacityIndex", "healthDevelopmentRatio", "forestArea")
      val missingHeaders = requiredHeaders.filter(h => indices(h) == -1)


      if missingHeaders.nonEmpty then
        println(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}")
        this.allRecords = None
        this.countryRecords = None
        this.regionRecords = None
        return


      val dataBuffer = ListBuffer.empty[DevIndicator]
      val dataRowsWithoutHeader = rawRows.tail // Skip the header row.


      // Process each data row, parsing values into DevIndicator objects.
      dataRowsWithoutHeader.foreach { colsArray =>
        val cols = colsArray.map(_.trim)


        // Helper to safely get a column value.
        def getValue(index: Int): String =
          if index >= 0 && index < cols.length && cols(index).nonEmpty then cols(index) else ""


        val country = getValue(indices("country"))
        val region = indices.get("region").flatMap(idx =>
          if idx >= 0 && idx < cols.length && cols(idx).nonEmpty then Some(cols(idx)) else None
        )


        if country.nonEmpty then // Only process rows with a country name.
          val year = Try(getValue(indices("year")).toInt).toOption


          if year.isDefined then // Only proceed if year is valid.
            // Safely parse numeric indicators to Option[Double].
            val lifeExpectancy = Try(getValue(indices("lifeExpectancy")).toDouble).toOption
            val childMortality = Try(getValue(indices("childMortality")).toDouble).toOption
            val schoolEnrollment = Try(getValue(indices("schoolEnrollment")).toDouble).toOption
            val healthcareCapacityIndex = Try(getValue(indices("healthcareCapacityIndex")).toDouble).toOption
            val healthDevelopmentRatio = Try(getValue(indices("healthDevelopmentRatio")).toDouble).toOption
            val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption


            dataBuffer += DevIndicator(
              year,
              country,
              region,
              lifeExpectancy,
              childMortality,
              schoolEnrollment,
              healthcareCapacityIndex,
              healthDevelopmentRatio,
              forestArea
            )
      }
      val allParsedRecords = dataBuffer.toList
      this.allRecords = Some(allParsedRecords)


      // Filter for country-specific records (region defined and non-empty).
      val filteredCountryRecords = allParsedRecords.filter(indicator =>
        indicator.region.isDefined && indicator.region.getOrElse("").nonEmpty
      )
      this.countryRecords = Some(filteredCountryRecords)


      // Filter for region/aggregate records (region empty or None).
      val filteredRegionRecords = allParsedRecords.filter(indicator =>
        indicator.region.isEmpty || indicator.region.getOrElse("").isEmpty
      )
      this.regionRecords = Some(filteredRegionRecords)


// Returns a list of unique, sorted country names from the country records.
def getAllCountries: Option[List[String]] =
  countryRecords.map(_.map(_.country).distinct.sorted)


// Returns a list of unique, sorted region/aggregate names from the region records.
def getAllRegions: Option[List[String]] =
  regionRecords.map(_.map(_.country).distinct.sorted)


// Main application object, serving as the program's entry point.
object GlobalDevelopmentAnalysis:


def main(args: Array[String]): Unit =
  // Constructs the path to the CSV file.
  val csvFilePath = System.getProperty("user.dir") + File.separator + "src" + File.separator + "main" + File.separator + "resources" + File.separator + "Global_Development_Indicators_2000_2020.csv"


  val csvProcessor = new CSVProcessor(csvFilePath)


  println("\n--- Loading CSV data for assignment ---")
  csvProcessor.load()
  println("CSV data loading process completed.")


  // Get the categorized data.
  val countryDevIndicatorsOption = csvProcessor.countryRecords
  val regionDevIndicatorsOption = csvProcessor.regionRecords


  // Analyze country-specific data.
  countryDevIndicatorsOption match
    case Some(countryDevIndicators) =>
      if (countryDevIndicators.isEmpty) then
        println("Analysis could not proceed: No country-specific data available after filtering by non-empty region column.")
      else
        val analysisService = new GlobalDevelopmentAnalysisService(countryDevIndicators)
        println("Starting Global Development Analysis:\n")
        analysisService.analyzeLifeExpectancyQ1()
        analysisService.analyzeHealthEducationQ2()
        analysisService.analyzeForestAreaLossQ3()
        println("\nAnalysis Complete for Countries.")
    case None =>
      println("Analysis could not proceed: CSV data for countries was not loaded successfully or no records were found.")


  // Provide status for region/aggregate data.
  regionDevIndicatorsOption match
    case Some(regionDevIndicators) =>
      if (regionDevIndicators.isEmpty) then
        println("\nNo region/aggregate-specific data available after filtering by empty/None region column.")
    case None =>
      println("\nRegion/Aggregate data was not loaded successfully.")

