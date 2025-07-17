import com.opencsv.CSVReader // Imports library for reading CSV files
import java.io.{File, FileReader} // Imports classes for file operations
import scala.jdk.CollectionConverters._ // Enables conversion between Java and Scala collections
import scala.collection.mutable.{ListBuffer, Map as MutableMap} // Imports mutable list and map types
/* Reference:
   Functional Error Handling in Scala. (2025). Scala Documentation.
      https://docs.scala-lang.org/overviews/scala-book/functional-error-handling.html
 */
import scala.util.{Try, Using, Success, Failure} // Provides utilities for error handling and resource management

object DoubleIterableExtensions: // Defines utility methods for collections of Doubles
  /* Reference:
     Extension Methods. (2025). Scala-Lang.org.
        https://docs.scala-lang.org/scala3/reference/contextual/extension-methods.html
   */
  extension (self: Iterable[Double]) // Extends the functionality of any collection of Double
    /* Reference:
       GeeksforGeeks. (2021, June 15). Problems on minmax normalization. GeeksforGeeks.
          https://www.geeksforgeeks.org/data-analysis/problems-on-min-max-normalization/
     */
    def minMax: (Double, Double) = // Calculates the minimum and maximum values in the collection
      var minVal = Double.MaxValue // Initializes minimum to the largest possible value
      var maxVal = Double.MinValue // Initializes maximum to the smallest possible value
      self.foreach { x => // Iterates through each number in the collection
        if x < minVal then minVal = x // Updates minimum if a smaller value is found
        if x > maxVal then maxVal = x // Updates maximum if a larger value is found
      }
      (minVal, maxVal) // Returns the determined minimum and maximum as a pair

import DoubleIterableExtensions._ // Makes the 'minMax' extension method available throughout the code

case class DevIndicator( // Represents a single row of development indicator data.
                         year: Option[Int], // Optional integer for the year.
                         country: String, // String for the country name.
                         region: Option[String], // Optional string for the region.
                         lifeExpectancy: Option[Double], // Optional double for life expectancy.
                         childMortality: Option[Double], // Optional double for child mortality.
                         schoolEnrollment: Option[Double], // Optional double for school enrollment.
                         healthcareCapacityIndex: Option[Double], // Optional double for healthcare capacity index.
                         healthDevelopmentRatio: Option[Double], // Optional double for health development ratio.
                         forestArea: Option[Double] // Optional double for forest area percentage.
                       )

trait Indicator: // Defines a contract for how indicators should be normalized
  def normalize(value: Double, min: Double, max: Double): Double // Method to normalize a given value between 0 and 1

case object PositiveIndicator extends Indicator: // For indicators where higher values are better.
  override def normalize(value: Double, min: Double, max: Double): Double = // Normalizes value (higher is better).
    if max - min == 0 then 0.0 else (value - min) / (max - min) // Applies min-max normalization, handles division by zero

case object NegativeIndicator extends Indicator: // For indicators where lower values are better.
  override def normalize(value: Double, min: Double, max: Double): Double = // Normalizes value (lower is better).
    if max - min == 0 then 0.0 else 1.0 - ((value - min) / (max - min)) // Inverts min-max normalization, handles division by zero

// Manages loading, parsing, and categorizing data from a CSV file
class CSVProcessor(filePath: String):


  // Variables to hold parsed data. Options are used for potential loading failures.
  var headers: Option[List[String]] = None // Stores the column headers from the CSV
  var allRecords: Option[List[DevIndicator]] = None // Stores all record from the CSV file
  var countryRecords: Option[List[DevIndicator]] = None // Stores country records
  var regionRecords: Option[List[DevIndicator]] = None // Stores region records.


  // Loads raw data from the CSV file.
  private def loadRawCsvData(): Try[List[Array[String]]] =
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>   // Uses 'Using' to ensure the CSVReader is closed automatically.
      val rows = reader.readAll().asScala.toList  // Reads all lines from the CSV and converts them to a Scala list
      if rows.isEmpty then // Checks if the file is empty.
        throw new IllegalArgumentException(s"CSV file at $filePath is empty or contains no data rows.")  // Throws an error if the file is empty
      rows // Returns the raw rows.
    } match {   // Handles success or failure of reading the CSV.
      case Success(rows) => Success(rows)  // Returns the rows if reading was successful
      case Failure(ex) => Failure(ex) // Returns the exception if reading failed
    }


  // Orchestrates the data loading and initial categorization.
  def load(): Unit =  // Public method to load and parse the CSV data.
    loadRawCsvData() match // Calls the private method to load raw data and matches the result.
      case Failure(ex) => // If loading failed.
        println("An error occurred during CSV file loading: " + ex.getMessage) // Print error message
        this.headers = None   // Resets headers to None.
        this.allRecords = None  // Resets allRecords to None
        this.countryRecords = None  // Resets countryRecords to None.
        this.regionRecords = None   // Resets regionRecords to None.
      case Success(rawRows) =>   // If raw data was successfully loaded
        // Extracts the first row as headers, trimming whitespace
        val header = rawRows.head.map(_.trim).toList
        this.headers = Some(header)  // Store the headers.

        /* Reference:
           Chin, T.M. (2025). Lecture 10 Parametric Polymorphism [PowerPoint slides].
        */

        // Map column names to their indices for flexible parsing.
        val indices: MutableMap[String, Int] = MutableMap( // Creates a map to quickly find column indices by header name
          "year" -> header.indexOf("year"),  // Index for 'year'
          "country" -> header.indexOf("country_name"),  // Index for 'country_name'
          "region" -> header.indexOf("region"), // Index for 'region'
          "lifeExpectancy" -> header.indexOf("life_expectancy"),   // Index for 'life_expectancy'
          "childMortality" -> header.indexOf("child_mortality"),   // Index for 'child_mortality'
          "schoolEnrollment" -> header.indexOf("school_enrollment_secondary"),  // Index for 'school_enrollment_secondary'
          "healthcareCapacityIndex" -> header.indexOf("healthcare_capacity_index"), // Index for 'healthcare_capacity_index'
          "healthDevelopmentRatio" -> header.indexOf("health_development_ratio"), // Index for 'health_development_ratio'
          "forestArea" -> header.indexOf("forest_area_pct")  // Index for 'forest_area_pct'
        )


        val requiredHeaders = List("year", "country", "lifeExpectancy", "childMortality", "schoolEnrollment",
          "healthcareCapacityIndex", "healthDevelopmentRatio", "forestArea") // Defines headers that must be present
        val missingHeaders = requiredHeaders.filter(h => indices(h) == -1)  // Find any missing required headers.


        if missingHeaders.nonEmpty then // If any required headers are missing.
          println(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}") //Print missing headers
          this.allRecords = None  // Clear all records.
          this.countryRecords = None   // Clears country records
          this.regionRecords = None  // Clears region records
          return  // Stops the load operation


        val dataBuffer = ListBuffer.empty[DevIndicator]  // A temporary buffer to hold parsed DevIndicator objects
        val dataRowsWithoutHeader = rawRows.tail // Gets all rows excluding the header row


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
  
  
      case None =>
        println("Analysis could not proceed: CSV data for countries was not loaded successfully or no records were found.")
  


class GlobalDevelopmentAnalysisService(data: Seq[DevIndicator]): // Performs various development analyses.
    def analyzeLifeExpectancyQ1(): Unit = // Analyzes the highest life expectancy.
      val lifeExpectancyData = data.filter(_.lifeExpectancy.isDefined) // Filter for records with life expectancy.
      if lifeExpectancyData.nonEmpty then // Proceeds only if there's valid life expectancy data
        val bestLife = lifeExpectancyData.maxBy(_.lifeExpectancy.get) // Finds the record with the maximum life expectancy
        println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year.map(_.toString).getOrElse("N/A")})") // Prints the country and its highest life expectancy
      else // If no valid life expectancy data is found
        println("Q1: Could not determine highest life expectancy due to missing data or no valid countries.") // Print error message.


  def analyzeHealthEducationQ2(): Unit = // Calculates a composite health and education score to identify top-performing countries
    if data.isEmpty then // If data is empty.
      println("Q2: No valid country data found for analysis. Cannot compute composite scores.") // Print error message.
      return // Exits the method
  
    val countryAverages: Map[String, (Option[Double], Option[Double], Option[Double], Option[Double], Option[Double])] = data // Calculate the average value for each relevant indicator per country
      .groupBy(_.country) // Groups all records by country
      .map { case (country, records) => // For each country's records.
        val leValues = records.flatMap(_.lifeExpectancy) // Extracts all life expectancy values for the country
        val cmValues = records.flatMap(_.childMortality) // Extracts all child mortality values
        val seValues = records.flatMap(_.schoolEnrollment) // Extracts all school enrollment values
        val hciValues = records.flatMap(_.healthcareCapacityIndex) // Extracts all healthcare capacity index values
        val hdrValues = records.flatMap(_.healthDevelopmentRatio) // Extracts all health development ratio values
  
        val avgLE = if leValues.nonEmpty then Some(leValues.sum / leValues.size) else None // Calculates average life expectancy
        val avgCM = if cmValues.nonEmpty then Some(cmValues.sum / cmValues.size) else None // Calculates average child mortality
        val avgSE = if seValues.nonEmpty then Some(seValues.sum / seValues.size) else None // Calculates average school enrollment
        val avgHCI = if hciValues.nonEmpty then Some(hciValues.sum / hciValues.size) else None // Calculates average healthcare capacity index
        val avgHDR = if hdrValues.nonEmpty then Some(hdrValues.sum / hdrValues.size) else None // Calculates average health development ratio
  
        (country, (avgLE, avgCM, avgSE, avgHCI, avgHDR)) // Return country with its averages.
      }
  
    if countryAverages.isEmpty then // If no country averages calculated.
      println("Q2: No country averages computed. Cannot compute min/max for normalization.") // Print error message
      return // Exits the method
  
    // Collects all average values across all countries to determine global min/max for normalization
    val allLE_avg = countryAverages.values.flatMap(_._1) // All average life expectancy values
    val allCM_avg = countryAverages.values.flatMap(_._2) // All average child mortality values
    val allSE_avg = countryAverages.values.flatMap(_._3) // All average school enrollment values
    val allHCI_avg = countryAverages.values.flatMap(_._4) // All average healthcare capacity index values
    val allHDR_avg = countryAverages.values.flatMap(_._5) // All average health development ratio values
  
    val minMaxLE_avg = if allLE_avg.nonEmpty then allLE_avg.minMax else (0.0, 0.0) // Global min/max for average life expectancy
    val minMaxCM_avg = if allCM_avg.nonEmpty then allCM_avg.minMax else (0.0, 0.0) // Global min/max for average child mortality
    val minMaxSE_avg = if allSE_avg.nonEmpty then allSE_avg.minMax else (0.0, 0.0) // Global min/max for average school enrollment
    val minMaxHCI_avg = if allHCI_avg.nonEmpty then allHCI_avg.minMax else (0.0, 0.0) // Global min/max for average healthcare capacity index
    val minMaxHDR_avg = if allHDR_avg.nonEmpty then allHDR_avg.minMax else (0.0, 0.0) // Global min/max for average health development ratio
  
    def normalizeOption(value: Option[Double], minVal: Double, maxVal: Double, indicatorType: Indicator): Option[Double] = // To normalize optional value
      value.map { v => // If the value is present
        indicatorType.normalize(v, minVal, maxVal) // Applies the specific normalization based on indicator type
      }
  
    val finalCountryScoresWithNormalizedValues: List[(String, Double, (Option[Double], Option[Double], Option[Double], Option[Double], Option[Double]))] = countryAverages // Calculates composite scores using normalized values
      .flatMap { case (country, (avgLE, avgCM, avgSE, avgHCI, avgHDR)) => // For each country and its average indicators
        val nLE = normalizeOption(avgLE, minMaxLE_avg._1, minMaxLE_avg._2, PositiveIndicator) // Normalized life expectancy
        val nCM = normalizeOption(avgCM, minMaxCM_avg._1, minMaxCM_avg._2, NegativeIndicator) // Normalized child mortality (negative)
        val nSE = normalizeOption(avgSE, minMaxSE_avg._1, minMaxSE_avg._2, PositiveIndicator) // Normalized school enrollment
        val nHCI = normalizeOption(avgHCI, minMaxHCI_avg._1, minMaxHCI_avg._2, PositiveIndicator) // Normalized healthcare capacity index
        val nHDR = normalizeOption(avgHDR, minMaxHDR_avg._1, minMaxHDR_avg._2, PositiveIndicator) // Normalized health development ratio
  
        val compositeScore = for { // Calculates the composite score only if all normalized values are available
          le <- nLE // Retrieves normalized life expectancy
          cm <- nCM // Retrieves normalized child mortality
          se <- nSE // Retrieves normalized school enrollment
          hci <- nHCI // Retrieves normalized healthcare capacity index
          hdr <- nHDR // Retrieves normalized health development ratio
        } yield le + cm + se + hci + hdr // Sums the normalized scores
  
        compositeScore.map(score => (country, score, (nLE, nCM, nSE, nHCI, nHDR))) // Returns the country, its composite score, and individual normalized values
      }
      .toList // Converts the resulting collection to a List.
      .sortBy(-_._2) // Sorts countries by composite score in descending order
  
    if finalCountryScoresWithNormalizedValues.nonEmpty then // If composite scores were successfully calculated for any country
      val bestCountryData = finalCountryScoresWithNormalizedValues.head // Retrieves the top-scoring country
      val countryName = bestCountryData._1 // Extracts the country's name
      val compositeScore = bestCountryData._2 // Extracts the composite score
      val (nLE, nCM, nSE, nHCI, nHDR) = bestCountryData._3 // Extracts the individual normalized scores
  
      println(f"Q2: Best Health & Education (Normalized): $countryName with average score $compositeScore%.4f") // Prints the top country and its overall score
      println(f"    Normalized Values:")
      println(f"        Life Expectancy: ${nLE.map(v => f"$v%.4f").getOrElse("N/A")}") // Prints normalized life expectancy
      println(f"        Child Mortality: ${nCM.map(v => f"$v%.4f").getOrElse("N/A")}") // Prints normalized child mortality
      println(f"        School Enrollment: ${nSE.map(v => f"$v%.4f").getOrElse("N/A")}") // Prints normalized school enrollment
      println(f"        Healthcare Capacity Index: ${nHCI.map(v => f"$v%.4f").getOrElse("N/A")}") // Prints normalized healthcare capacity index
      println(f"        Health Development Ratio: ${nHDR.map(v => f"$v%.4f").getOrElse("N/A")}") // Prints normalized health development ratio
  
    else // If no composite scores could be calculated
      println("\nQ2: No composite scores calculated. This may be due to missing data for all indicators across all countries.") // Print error message


  def analyzeForestAreaLossQ3(): Unit = // Method for Q3: analyze forest area loss.
    val forestLoss = data // Calculates forest area loss
      .filter(r => r.year.contains(2000) || r.year.contains(2020)) // Filter for years 2000 or 2020.
      .groupBy(_.country) // Groups records by country
      .collect { // Process each country group.
        case (country, records) => // For each country and its relevant records
          val area2000 = records.find(.year.contains(2000)).flatMap(.forestArea) // Gets forest area for 2000
        val area2020 = records.find(.year.contains(2020)).flatMap(.forestArea) // Gets forest area for 2020
        (area2000, area2020) match // Check if both years have data.
          case (Some(a0), Some(a1)) => Some((country, a0 - a1)) // If both exist, calculates the loss (2000 - 2020)
          case _ => None // Otherwise, no loss data.
      }
      .flatten // Removes any None results from the collect operation
  
  
    forestLoss.maxByOption(_._2) match // Find country with highest forest loss.
      case Some((country, loss)) => // If a country with forest loss is found
        println(f"Q3: Highest Forest Loss: $country with $loss%.2f%% loss") // Prints the country and its forest area loss
      case None => // If no forest loss data.
        println("Q3: Could not determine forest loss due to missing data or no valid countries.") // Print error message
  

