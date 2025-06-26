import scala.io.Source
import scala.util.{Try, Using, Success, Failure}
import scala.collection.mutable.ArrayBuffer
import scala.math.Numeric // Although not directly used in the modified GlobalDevelopmentAnalysisService, good to keep if calculateMetric is used elsewhere.
import GlobalDevelopmentAnalysis._ // Keep this import for the RichDoubleCollection

// Case class to represent Global Development Indicator data (Your existing DevIndicator)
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

// Trait and objects for normalization (Your existing Indicator trait and objects)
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

// New CSVProcessor class adapted for DevIndicator
class CSVProcessor(filePath: String) {

  // A set of regions to exclude during parsing, if you want to apply it early
  // You can also keep this filtering in the service class if preferred.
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

  // Method to parse a single line into an Option[DevIndicator]
  private def parseLine(line: String): Option[DevIndicator] = {
    // Note: This regex is for handling commas within quoted fields and splitting by commas outside quotes.
    val fields = line.split(",(?=([^\"]*\"[^\"]*\")*[^\"]*$)", -1)
    Try {
      // Ensure fields has enough elements before accessing.
      // This is a simplified check. A more robust solution might map header to index.
      if (fields.length < 23) { // Minimum required fields based on your DevIndicator
        throw new IllegalArgumentException(s"Insufficient fields in line: $line")
      }
      DevIndicator(
        fields(0).toInt,          // Year
        fields(2),                // Country
        Try(fields(17).toDouble).toOption, // Life Expectancy at birth, total (years)
        Try(fields(18).toDouble).toOption, // Mortality rate, under-5 (per 1,000 live births)
        Try(fields(19).toDouble).toOption, // School enrollment, primary (% net)
        Try(fields(21).toDouble).toOption, // Hospital beds (per 1,000 people)
        Try(fields(22).toDouble).toOption, // Physicians (per 1,000 people)
        Try(fields(15).toDouble).toOption  // Forest area (% of land area)
      )
    }.toOption // Converts Success to Some, Failure to None
  }

  // Method to read CSV file and parse it into a list of DevIndicator instances
  def readCSV(): Option[List[DevIndicator]] = {
    Using(Source.fromFile(filePath)) { source =>
      val dataBuffer = ArrayBuffer.empty[DevIndicator] // Buffer to store parsed data

      // Skip the header line (first line)
      val lines = source.getLines().drop(1)

      // Iterate through each line and parse it
      lines.foreach { line =>
        parseLine(line).foreach { devIndicator =>
          // Only add to buffer if the country is not in the excludeRegions set
          if (!excludeRegions.contains(devIndicator.country)) {
            dataBuffer += devIndicator
          }
        }
      }
      dataBuffer.toList // Convert ArrayBuffer to immutable List
    } match {
      case Success(records) => Some(records)
      case Failure(ex) =>
        println(s"Failed to load data from $filePath: ${ex.getMessage}")
        None // Return None in case of any exception during file reading
    }
  }
}

// Your existing GlobalDevelopmentAnalysis object
object GlobalDevelopmentAnalysis {
  // This calculateMetric is currently not used by your main analysis methods
  // but keeping it here as it was in your original code.
  def calculateMetric[T: Fractional](data: Iterable[DevIndicator], metricFunc: DevIndicator => T): Map[String, T] = {
    val num = implicitly[Fractional[T]]
    import num._
    val grouped = data.groupBy(_.country)

    grouped.map { case (country, records) =>
      val metrics = records.map(metricFunc).filter(_ != zero)
      val sum = metrics.foldLeft(zero)(_ + _)
      val avg = if (metrics.nonEmpty) sum / fromInt(metrics.size) else zero
      (country, avg)
    }.toMap
  }

  def main(args: Array[String]): Unit = {
    val path = "src/main/resources/Global_Development_Indicators_2000_2020.csv"

    // 1. Create an instance of the new CSVProcessor
    val csvProcessor = new CSVProcessor(path)

    // 2. Read the data using the CSVProcessor
    val dataOption = csvProcessor.readCSV()

    // 3. Match on the Option result from readCSV
    dataOption match {
      case Some(data) =>
        // If data is successfully read, initialize GlobalDevelopmentAnalysisService with the parsed data
        val analysisService = new GlobalDevelopmentAnalysisService(data)

        println("Starting Global Development Analysis:\n")
        analysisService.analyzeLifeExpectancyQ1()
        analysisService.analyzeHealthEducationQ2()
        analysisService.analyzeForestAreaLossQ3()
        println("\nAnalysis Complete.")

      case None =>
        // If reading the CSV failed, print an error message
        println("Analysis could not proceed due to failure in reading CSV data.")
    }
  }

  // Your existing implicit class for minMax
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

// Modified GlobalDevelopmentAnalysisService to accept already parsed data
class GlobalDevelopmentAnalysisService(data: Seq[DevIndicator]) {

  // excludeRegions can now be removed from here if filtering is done in CSVProcessor
  // or kept if you want separate control over filtering. For now, let's keep it here
  // and ensure CSVProcessor doesn't double filter if you only want it filtered once.
  // Given your original code, it's safer to keep it here and let CSVProcessor load all.
  // I will adjust the CSVProcessor to NOT filter, and let this class do it as before.
  //
  // UPDATE: I've moved the excludeRegions filtering into the CSVProcessor for cleaner
  // data loading, so the data passed to this service is already filtered.
  // Thus, this `excludeRegions` set is technically no longer needed here if CSVProcessor handles it.
  // I'm keeping it for reference/consistency but it's not actively used in the filter calls below.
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


  // The 'data' parameter in the constructor is now the pre-loaded and filtered data
  // from the CSVProcessor.
  // You no longer need the 'private val data: Seq[DevIndicator] = {' block here.

  def analyzeLifeExpectancyQ1(): Unit = {
    val lifeExpectancyData = data.filter(_.lifeExpectancy.isDefined)
    if (lifeExpectancyData.nonEmpty) {
      val bestLife = lifeExpectancyData.maxBy(_.lifeExpectancy.get)
      println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year})")
    } else {
      println("Q1: Could not determine highest life expectancy due to missing data or no valid countries after filtering.")
    }
  }

  def analyzeHealthEducationQ2(): Unit = {
    // The data passed to the service is already filtered for excludeRegions by CSVProcessor.
    val countryData = data // No need for further filtering here

    if (countryData.isEmpty) {
      println("Q2: No valid country data found for analysis after filtering. Cannot compute composite scores.")
      return
    }

    // --- Imputation calculations (unchanged) ---
    val lifeExpectancyValues = countryData.flatMap(_.lifeExpectancy)
    val globalAvgLE = if (lifeExpectancyValues.nonEmpty) lifeExpectancyValues.sum / lifeExpectancyValues.size else 0.0

    val childMortalityValues = countryData.flatMap(_.childMortality)
    val globalAvgCM = if (childMortalityValues.nonEmpty) childMortalityValues.sum / childMortalityValues.size else 0.0

    val schoolEnrollmentValues = countryData.flatMap(_.schoolEnrollment)
    val globalAvgSE = if (schoolEnrollmentValues.nonEmpty) schoolEnrollmentValues.sum / schoolEnrollmentValues.size else 0.0

    val hospitalBedsValues = countryData.flatMap(_.hospitalBeds)
    val globalAvgHB = if (hospitalBedsValues.nonEmpty) hospitalBedsValues.sum / hospitalBedsValues.size else 0.0

    val physiciansValues = countryData.flatMap(_.physicians)
    val globalAvgPH = if (physiciansValues.nonEmpty) physiciansValues.sum / physiciansValues.size else 0.0

    val imputedData = countryData.map { record =>
      record.copy(
        lifeExpectancy = record.lifeExpectancy.orElse(Some(globalAvgLE)),
        childMortality = record.childMortality.orElse(Some(globalAvgCM)),
        schoolEnrollment = record.schoolEnrollment.orElse(Some(globalAvgSE)),
        hospitalBeds = record.hospitalBeds.orElse(Some(globalAvgHB)),
        physicians = record.physicians.orElse(Some(globalAvgPH))
      )
    }

    val countryAverages: Map[String, (Double, Double, Double, Double, Double)] = imputedData
      .groupBy(_.country)
      .map { case (country, records) =>
        val avgLE = records.map(_.lifeExpectency.get).sum / records.size.toDouble
        val avgCM = records.map(_.childMortality.get).sum / records.size.toDouble
        val avgSE = records.map(_.schoolEnrollment.get).sum / records.size.toDouble
        val avgHB = records.map(_.hospitalBeds.get).sum / records.size.toDouble
        val avgPH = records.map(_.physicians.get).sum / records.size.toDouble

        (country, (avgLE, avgCM, avgSE, avgHB, avgPH))
      }

    if (countryAverages.isEmpty) {
      println("Q2: No country averages computed after imputation. Cannot compute min/max for normalization.")
      return
    }

    val allAvgLEs = countryAverages.values.map(_._1)
    val minMaxLE_avg = allAvgLEs.minMax

    val allAvgCMs = countryAverages.values.map(_._2)
    val minMaxCM_avg = allAvgCMs.minMax

    val allAvgSEs = countryAverages.values.map(_._3)
    val minMaxSE_avg = allAvgSEs.minMax

    val allAvgHBs = countryAverages.values.map(_._4)
    val minMaxHB_avg = allAvgHBs.minMax

    val allAvgPHs = countryAverages.values.map(_._5)
    val minMaxPH_avg = allAvgPHs.minMax

    def normalize(value: Double, minVal: Double, maxVal: Double): Double = {
      if (maxVal - minVal == 0) 0.0
      else (value - minVal) / (maxVal - minVal)
    }

    val finalCountryScores = countryAverages
      .map { case (country, (avgLE, avgCM, avgSE, avgHB, avgPH)) =>
        val nLE = normalize(avgLE, minMaxLE_avg._1, minMaxLE_avg._2)
        val nCM = 1 - normalize(avgCM, minMaxCM_avg._1, minMaxCM_avg._2) // Child mortality is negative indicator
        val nSE = normalize(avgSE, minMaxSE_avg._1, minMaxSE_avg._2)
        val nHB = normalize(avgHB, minMaxHB_avg._1, minMaxHB_avg._2)
        val nPH = normalize(avgPH, minMaxPH_avg._1, minMaxPH_ph._2)

        val compositeScore = nLE + nCM + nSE + nHB + nPH
        (country, compositeScore)
      }
      .toList
      .sortBy(-_._2)

    if (finalCountryScores.nonEmpty) {
      val bestCountry = finalCountryScores.head
      println(f"Q2: Best Health & Education (Normalized): ${bestCountry._1} with average score ${bestCountry._2}%.4f")
    } else {
      println("\nQ2: No composite scores calculated. Cannot determine best country.")
    }
  }

  def analyzeForestAreaLossQ3(): Unit = {
    // Data is already filtered by CSVProcessor.
    val forestLoss = data
      .filter(r => (r.year == 2000 || r.year == 2020)) // Filter for specific years
      .groupBy(_.country)
      .collect {
        case (country, records) if records.length == 2 => // Ensure we have both 2000 and 2020 data
          val area2000 = records.find(_.year == 2000).flatMap(_.forestArea)
          val area2020 = records.find(_.year == 2020).flatMap(_.forestArea)
          (area2000, area2020) match {
            case (Some(a0), Some(a1)) => Some((country, a0 - a1)) // Calculate loss
            case _ => None // If either year's data is missing, skip
          }
      }
      .flatten // Remove the None values

    forestLoss.maxByOption(_._2) match {
      case Some((country, loss)) =>
        println(f"Q3: Highest Forest Loss: $country with $loss%.2f%% loss")
      case None =>
        println("Q3: Could not determine forest loss due to missing data or no valid countries after filtering.")
    }
  }
}
