import scala.io.Source 
import scala.util.{Try, Using, Success, Failure} // Imports utilities for functional error handling (Try) and resource management (Using).
import scala.collection.mutable.ArrayBuffer // Imports ArrayBuffer for mutable, growable arrays (though not explicitly used in the final version, often useful).
import scala.math.Numeric // Imports the Numeric trait for generic numeric operations (used implicitly by Fractional).
import GlobalDevelopmentAnalysis._ // Imports all members from the GlobalDevelopmentAnalysis object.


trait Indicator {
  // Declares an abstract method 'normalize' that takes a value, min, and max, and returns a normalized Double.
  def normalize(value: Double, min: Double, max: Double): Double
}


// Defines a case object PositiveIndicator that extends the Indicator trait.
// This is for indicators where a higher value is better (e.g., life expectancy).
case object PositiveIndicator extends Indicator {
  // Implements the normalize method for positive indicators.
  // Normalizes the value to a range between 0 and 1.
  // If max - min is 0, it means all values are the same, so returns 0.0 to avoid division by zero.
  def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else (value - min) / (max - min)
  }
}


// Defines a case object NegativeIndicator that extends the Indicator trait.
// This is for indicators where a lower value is better (e.g., child mortality).
case object NegativeIndicator extends Indicator {
  // Implements the normalize method for negative indicators.
  // It normalizes the value and then subtracts it from 1.0, effectively inverting the scale.
  // If max - min is 0, returns 0.0.
  def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else 1.0 - ((value - min) / (max - min))
  }
}


// Case class to represent selected indicators from the dataset for a given year and country.
// Option[Double] is used for fields that might have missing data.
case class DevIndicator(
                         year: Int, // The year of the indicator data.
                         country: String, // The name of the country.
                         lifeExpectancy: Option[Double], // Life expectancy at birth.
                         childMortality: Option[Double], // Child mortality rate.
                         schoolEnrollment: Option[Double], // Secondary school enrollment rate.
                         healthcareCapacity: Option[Double], // Healthcare capacity index.
                         healthDevRatio: Option[Double], // Health development ratio.
                         forestArea: Option[Double] // Forest area percentage.
                       )


// Companion object for GlobalDevelopmentAnalysisService, serving as the main entry point and utility holder.
object GlobalDevelopmentAnalysis { // This object now acts as the entry point


  // A generic method to calculate a metric (e.g., average) for a given data set.
  // It uses a Fractional type class for generic numeric operations.
  def calculateMetric[T: Fractional](data: Iterable[DevIndicator], metricFunc: DevIndicator => T): Map[String, T] = {
    val num = implicitly[Fractional[T]] // Obtains the implicit Fractional instance for type T.
    import num._ // Imports all members of the Fractional instance, like 'zero', '+', '/'.


    val grouped = data.groupBy(_.country) // Groups the DevIndicator records by country.


    grouped.map { case (country, records) => // Iterates over each country and its associated records.
      val metrics = records.map(metricFunc).filter(_ != zero) // Applies the metric function to each record and filters out zero values.
      val sum = metrics.foldLeft(zero)(_ + _) // Calculates the sum of the metrics.
      // Calculates the average; handles empty 'metrics' to avoid division by zero.
      val avg = if (metrics.nonEmpty) sum / fromInt(metrics.size) else zero
      (country, avg) // Returns a tuple of country and its average metric.
    }.toMap // Converts the result to a Map.
  }


  // The main method, which is the entry point of the application.
  def main(args: Array[String]): Unit = {
    // Defines the path to the CSV data file.
    val path = "C:\\Users\\waiyi\\OneDrive\\Documents\\GitHub\\Assigment2\\src\\main\\resources\\Global_Development_Indicators_2000_2020.csv"


    // Creates an instance of GlobalDevelopmentAnalysisService with the data file path.
    val analysisService = new GlobalDevelopmentAnalysisService(path)


    // Calls the analysis methods for each question.
    analysisService.analyzeLifeExpectancyQ1() // Analyzes life expectancy for Q1.
    analysisService.analyzeHealthEducationQ2() // Analyzes health and education for Q2.
    analysisService.analyzeForestAreaLossQ3() // Analyzes forest area loss for Q3.
  }


  // Implicit class to add a 'minMax' method to collections of Doubles.
  implicit class RichDoubleCollection(val self: Iterable[Double]) extends AnyVal {
    // Calculates the minimum and maximum values in a collection of Doubles.
    def minMax: (Double, Double) = {
      // Throws an exception if the collection is empty to prevent errors.
      if (self.isEmpty) throw new NoSuchElementException("Empty collection for minMax")
      var minVal = Double.MaxValue // Initializes minVal to the largest possible double.
      var maxVal = Double.MinValue // Initializes maxVal to the smallest possible double.
      self.foreach { x => // Iterates through each double in the collection.
        if (x < minVal) minVal = x // Updates minVal if a smaller value is found.
        if (x > maxVal) maxVal = x // Updates maxVal if a larger value is found.
      }
      (minVal, maxVal) // Returns the found min and max values as a tuple.
    }
  }
}


// Class to encapsulate the data loading and analysis logic.
class GlobalDevelopmentAnalysisService(path: String) {


  // A set of region names to be excluded from country-specific analysis.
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


  // Private helper method to parse a single line of CSV data into a DevIndicator case class.
  private def parseLine(line: String): Option[DevIndicator] = {
    // Splits the line by comma, handling commas within quoted fields.
    val fields = line.split(",(?=([^\"]*\"[^\"]*\")*[^\"]*$)", -1)
    // Uses Try to safely attempt parsing and convert potential exceptions into None.
    Try {
      DevIndicator(
        fields(0).toInt, // Parses the year from the first field.
        fields(2), // Takes the country name from the third field.
        Try(fields(17).toDouble).toOption, // Parses life expectancy, converts to Option[Double].
        Try(fields(18).toDouble).toOption, // Parses child mortality, converts to Option[Double].
        Try(fields(19).toDouble).toOption, // Parses school enrollment, converts to Option[Double].
        Try(fields(34).toDouble).toOption, // Parses healthcare capacity, converts to Option[Double].
        Try(fields(36).toDouble).toOption, // Parses health development ratio, converts to Option[Double].
        Try(fields(15).toDouble).toOption  // Parses forest area percentage, converts to Option[Double].
      )
    }.toOption // Converts the Try result to an Option, making it None on failure.
  }


  // Lazily loads and parses the data from the CSV file. 'private val' ensures it's loaded once.
  private val data: Seq[DevIndicator] = {
    // Uses 'Using' to ensure the Source is closed automatically after use.
    Using(Source.fromFile(path)) { source =>
      source.getLines().drop(1).flatMap(parseLine).toSeq // Skips header, parses each line, and converts to a sequence.
    } match {
      case Success(records) => records // If successful, returns the parsed records.
      case Failure(ex) => // If loading fails, prints an error message.
        println(s"Failed to load data from $path: ${ex.getMessage}")
        Seq.empty // Returns an empty sequence on failure.
    }
  }


  /**
   * Analyzes and prints the country with the highest life expectancy (Q1).
   */
  def analyzeLifeExpectancyQ1(): Unit = {
    // Filters data to include only records with defined life expectancy.
    val lifeExpectancyData = data.filter(_.lifeExpectancy.isDefined)
    // Checks if there is any valid data.
    if (lifeExpectancyData.nonEmpty) {
      // Finds the record with the maximum life expectancy. .get is safe due to isDefined check.
      val bestLife = lifeExpectancyData.maxBy(_.lifeExpectancy.get)
      // Prints the result.
      println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year})")
    } else {
      // Prints a message if no data is available for analysis.
      println("Q1: Could not determine highest life expectancy due to missing data.")
    }
  }


  /**
   * Calculates and prints the country with the best composite Health & Education score (Q2).
   */
  def analyzeHealthEducationQ2(): Unit = {
    // --- Step 0a: Filter out regional/income group aggregates (matches Python) ---
    // Filters the data to include only actual country data, excluding regions.
    val countryData = data.filter { record =>
      !excludeRegions.contains(record.country)
    }


    // Early exit if no valid country data remains after filtering.
    if (countryData.isEmpty) {
      println("Q2: No valid country data found for analysis after filtering. Cannot compute composite scores.")
      return
    }


    // --- Step 0b: Calculate global means for each indicator from the 'countryData' (matches Python) ---
    // These means will be used for imputation. Handle division by zero if a list could be empty.


    // Extracts and flattens all life expectancy values.
    val lifeExpectancyValues = countryData.flatMap(_.lifeExpectancy)
    // Calculates the global average life expectancy, handling empty lists.
    val globalAvgLE = if (lifeExpectancyValues.nonEmpty) lifeExpectancyValues.sum / lifeExpectancyValues.size else 0.0


    // Extracts and flattens all child mortality values.
    val childMortalityValues = countryData.flatMap(_.childMortality)
    // Calculates the global average child mortality.
    val globalAvgCM = if (childMortalityValues.nonEmpty) childMortalityValues.sum / childMortalityValues.size else 0.0


    // Extracts and flattens all school enrollment values.
    val schoolEnrollmentValues = countryData.flatMap(_.schoolEnrollment)
    // Calculates the global average school enrollment.
    val globalAvgSE = if (schoolEnrollmentValues.nonEmpty) schoolEnrollmentValues.sum / schoolEnrollmentValues.size else 0.0


    // Extracts and flattens all healthcare capacity values.
    val healthcareCapacityValues = countryData.flatMap(_.healthcareCapacity)
    // Calculates the global average healthcare capacity.
    val globalAvgHC = if (healthcareCapacityValues.nonEmpty) healthcareCapacityValues.sum / healthcareCapacityValues.size else 0.0


    // Extracts and flattens all health development ratio values.
    val healthDevRatioValues = countryData.flatMap(_.healthDevRatio)
    // Calculates the global average health development ratio.
    val globalAvgHD = if (healthDevRatioValues.nonEmpty) healthDevRatioValues.sum / healthDevRatioValues.size else 0.0


    // --- Step 0c: Create a new dataset where missing values (None) are replaced with the global means (matches Python) ---
    // Imputes missing values by replacing 'None' with the calculated global averages.
    val imputedData = countryData.map { record =>
      record.copy( // Creates a copy of the record with updated Option fields.
        lifeExpectancy = record.lifeExpectancy.orElse(Some(globalAvgLE)), // Replaces None with globalAvgLE.
        childMortality = record.childMortality.orElse(Some(globalAvgCM)), // Replaces None with globalAvgCM.
        schoolEnrollment = record.schoolEnrollment.orElse(Some(globalAvgSE)), // Replaces None with globalAvgSE.
        healthcareCapacity = record.healthcareCapacity.orElse(Some(globalAvgHC)), // Replaces None with globalAvgHC.
        healthDevRatio = record.healthDevRatio.orElse(Some(globalAvgHD)) // Replaces None with globalAvgHD.
      )
    }


    // --- Step 1: Compute Average Indicator Values per Country from imputedData (matches Python) ---
    // This creates a Map from Country Name to a Tuple of averaged indicator values
    // Groups the imputed data by country and calculates the average for each indicator for each country.
    val countryAverages: Map[String, (Double, Double, Double, Double, Double)] = imputedData
      .groupBy(_.country) // Groups records by country.
      .map { case (country, records) => // For each country and its records:
        // Calculates the average for each indicator. .get is safe because values are imputed.
        val avgLE = records.map(_.lifeExpectancy.get).sum / records.size.toDouble
        val avgCM = records.map(_.childMortality.get).sum / records.size.toDouble
        val avgSE = records.map(_.schoolEnrollment.get).sum / records.size.toDouble
        val avgHC = records.map(_.healthcareCapacity.get).sum / records.size.toDouble
        val avgHD = records.map(_.healthDevRatio.get).sum / records.size.toDouble


        (country, (avgLE, avgCM, avgSE, avgHC, avgHD)) // Returns a tuple of country and its averaged indicators.
      }


    // --- Step 2: Compute Min and Max Values for these AVERAGED Indicators (matches Python) ---
    // This is the crucial change: min/max are calculated from the *averages*, not individual records.
    // Early exit if no country averages were computed.
    if (countryAverages.isEmpty) {
      println("Q2: No country averages computed after imputation. Cannot compute min/max for normalization.")
      return
    }


    // Extracts all averaged life expectancies and calculates their min and max.
    val allAvgLEs = countryAverages.values.map(_._1)
    val minMaxLE_avg = allAvgLEs.minMax


    // Extracts all averaged child mortalities and calculates their min and max.
    val allAvgCMs = countryAverages.values.map(_._2)
    val minMaxCM_avg = allAvgCMs.minMax


    // Extracts all averaged school enrollments and calculates their min and max.
    val allAvgSEs = countryAverages.values.map(_._3)
    val minMaxSE_avg = allAvgSEs.minMax


    // Extracts all averaged healthcare capacities and calculates their min and max.
    val allAvgHCs = countryAverages.values.map(_._4)
    val minMaxHC_avg = allAvgHCs.minMax


    // Extracts all averaged health development ratios and calculates their min and max.
    val allAvgHDs = countryAverages.values.map(_._5)
    val minMaxHD_avg = allAvgHDs.minMax




    // --- Step 3: Define min-max normalization function (same as before) ---
    // Defines a local normalization function.
    def normalize(value: Double, minVal: Double, maxVal: Double): Double = {
      if (maxVal - minVal == 0) 0.0 // Avoid division by zero, returns 0.0 if range is zero.
      else (value - minVal) / (maxVal - minVal) // Standard min-max normalization formula.
    }


    // --- Step 4: Compute Final Composite Score per Country using Normalized Averages (matches Python) ---
    // Calculates the final composite score for each country.
    val finalCountryScores = countryAverages
      .map { case (country, (avgLE, avgCM, avgSE, avgHC, avgHD)) => // For each country and its averaged indicators:
        // Apply normalization using the min/max values derived from *averaged* indicators
        val nLE = normalize(avgLE, minMaxLE_avg._1, minMaxLE_avg._2) // Normalized Life Expectancy.
        val nCM = 1 - normalize(avgCM, minMaxCM_avg._1, minMaxCM_avg._2) // Inverted Normalized Child Mortality (lower is better).
        val nSE = normalize(avgSE, minMaxSE_avg._1, minMaxSE_avg._2) // Normalized School Enrollment.
        val nHC = normalize(avgHC, minMaxHC_avg._1, minMaxHC_avg._2) // Normalized Healthcare Capacity.
        val nHD = normalize(avgHD, minMaxHD_avg._1, minMaxHD_avg._2) // Normalized Health Development Ratio.


        // Sum the normalized scores to get the composite score.
        val compositeScore = nLE + nCM + nSE + nHC + nHD
        (country, compositeScore) // Returns a tuple of country and its composite score.
      }
      .toList // Convert to List to ensure sortBy is available.
      .sortBy(-_._2) // Sorts the list of (country, score) tuples in descending order by score.


    // --- Print the best country (as requested) ---
    // Checks if any composite scores were calculated.
    if (finalCountryScores.nonEmpty) {
      val bestCountry = finalCountryScores.head // Gets the country with the highest score.
      // Prints the best country and its composite score, formatted to 4 decimal places.
      println(f"Q2: Best Health & Education (Normalized): ${bestCountry._1} with average score ${bestCountry._2}%.4f")
    } else {
      // Prints a message if no composite scores could be calculated.
      println("\nQ2: No composite scores calculated. Cannot determine best country.")
    }
  }


  /**
   * Calculates and prints the country with the highest forest area loss (Q3).
   */
  def analyzeForestAreaLossQ3(): Unit = {
    val forestLoss = data
      // Filters records for years 2000 and 2020 and excludes regions.
      .filter(r => (r.year == 2000 || r.year == 2020) && !excludeRegions.contains(r.country))
      .groupBy(_.country) // Groups the filtered data by country.
      .collect { // Collects results from the groupBy operation, discarding incomplete groups.
        case (country, records) if records.length == 2 => // Only proceeds if exactly two records (2000 and 2020) are found for a country.
          // Finds forest area for 2000 and 2020.
          val area2000 = records.find(_.year == 2000).flatMap(_.forestArea)
          val area2020 = records.find(_.year == 2020).flatMap(_.forestArea)
          (area2000, area2020) match { // Pattern matches on the Options for 2000 and 2020 areas.
            case (Some(a0), Some(a1)) => Some((country, a0 - a1)) // If both are present, calculates loss and returns Some tuple.
            case _ => None // If either is missing, returns None.
          }
      }
      .flatten // Flattens the Option[Tuple] to a Sequence of Tuples, removing Nones.


    // Finds the country with the maximum forest loss using maxByOption for safety.
    forestLoss.maxByOption(_._2) match {
      case Some((country, loss)) => // If a country with loss is found:
        println(f"Q3: Highest Forest Loss: $country with $loss%.2f%% loss") // Prints the result formatted to 2 decimal places.
      case None => // If no valid forest loss data is found:
        println("Q3: Could not determine forest loss due to missing data.") // Prints a message.
    }
  }
}
