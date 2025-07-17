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
                         forestArea: Option[Double], // Optional double for forest area percentage.
                         incomeGroup: Option[String], // Optional string for income group.
                         currencyUnit: Option[String], //  Optional string for currency unit.
                         population: Option[Double], // Optional double for population.
                         inflationRate: Option[Double], //  Optional double for inflation rate.
                         unemploymentRate: Option[Double], // Optional double for unemployment rate.
                         fdiPctGdp: Option[Double], // Optional double for FDI as percentage of GDP.
                         co2EmissionsKt: Option[Double], // Optional double for CO2 emissions in kilotons.
                         energyUsePerCapita: Option[Double], // Optional double for energy use per capita.
                         renewableEnergyPct: Option[Double], // Optional double for renewable energy percentage.
                         electricityAccessPct: Option[Double], // Optional double for electricity access percentage.
                         healthExpenditurePctGdp: Option[Double], // Optional double for health expenditure as percentage of GDP.
                         hospitalBedsPer1000: Option[Double], // Optional double for hospital beds per 1000.
                         physiciansPer1000: Option[Double], // Optional double for physicians per 1000.
                         internetUsagePct: Option[Double], // Optional double for internet usage percentage.
                         mobileSubscriptionsPer100: Option[Double], // Optional double for mobile subscriptions per 100.
                         realEconomicGrowthIndicator: Option[Double], // Optional double for real economic growth indicator.
                         econOpportunityIndex: Option[Double], // Optional double for economic opportunity index.
                         co2EmissionsPerCapitaTons: Option[Double], // Optional double for CO2 emissions per capita (tons).
                         co2IntensityPerMillionGdp: Option[Double], // Optional double for CO2 intensity per million GDP.
                         greenTransitionScore: Option[Double], // Optional double for green transition score.
                         ecologicalPreservationIndex: Option[Double], // Optional double for ecological preservation index.
                         renewableEnergyEfficiency: Option[Double], // Optional double for renewable energy efficiency.
                         humanDevelopmentComposite: Option[Double], // Optional double for human development composite.
                         digitalConnectivityIndex: Option[Double], // Optional double for digital connectivity index.
                         educationHealthRatio: Option[Double], // Optional double for education health ratio.
                         yearsSince2000: Option[Int], // Optional integer for years since 2000.
                         yearsSinceCentury: Option[Int], // Optional integer for years since century.
                         isPandemicPeriod: Option[Boolean], // Optional boolean for pandemic period.
                         humanDevelopmentIndex: Option[Double], // Optional double for human development index.
                         climateVulnerabilityIndex: Option[Double], // Optional double for climate vulnerability index.
                         digitalReadinessScore: Option[Double], // Optional double for digital readiness score.
                         governanceQualityIndex: Option[Double], // Optional double for governance quality index.
                         globalResilienceScore: Option[Double], // Optional double for global resilience score.
                         globalDevelopmentResilienceIndex: Option[Double] // Optional double for global development resilience index.
                       )

trait Indicator: // Defines a contract for how indicators should be normalized
  def normalize(value: Double, min: Double, max: Double): Double // Method to normalize a given value between 0 and 1

case object PositiveIndicator extends Indicator: // For indicators where higher values are better.
  override def normalize(value: Double, min: Double, max: Double): Double = // Normalizes value (higher is better).
    if max - min == 0 then 0.0 else (value - min) / (max - min) // Applies min-max normalization, handles division by zero

case object NegativeIndicator extends Indicator: // For indicators where lower values are better.
  override def normalize(value: Double, min: Double, max: Double): Double = // Normalizes value (lower is better).
    if max - min == 0 then 0.0 else 1.0 - ((value - min) / (max - min)) // Inverts min-max normalization, handles division by zero

class CSVProcessor(filePath: String): // Manages loading, parsing, and categorizing data from a CSV file

  var headers: Option[List[String]] = None // Stores the column headers from the CSV
  var allRecords: Option[List[DevIndicator]] = None // Stores all record from the CSV file
  var countryRecords: Option[List[DevIndicator]] = None // Stores country records
  var regionRecords: Option[List[DevIndicator]] = None // Stores region records.

  private def loadRawCsvData(): Try[List[Array[String]]] = // Loads raw data from the CSV file.
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader => // Uses 'Using' to ensure the CSVReader is closed automatically.
      val rows = reader.readAll().asScala.toList // Reads all lines from the CSV and converts them to a Scala list
      if rows.isEmpty then // Checks if the file is empty.
        throw new IllegalArgumentException(s"CSV file at $filePath is empty or contains no data rows.") // Throws an error if the file is empty
      rows // Returns the raw rows.
    } match { // Handles success or failure of reading the CSV.
      case Success(rows) => Success(rows) // Returns the rows if reading was successful
      case Failure(ex) => Failure(ex) // Returns the exception if reading failed
    }

  def load(): Unit = // Public method to load and parse the CSV data.
    loadRawCsvData() match // Calls the private method to load raw data and matches the result.
      case Failure(ex) => // If loading failed.
        println("An error occurred during CSV file loading: " + ex.getMessage) // Print error message
        this.headers = None // Resets headers to None.
        this.allRecords = None // Resets allRecords to None
        this.countryRecords = None // Resets countryRecords to None.
        this.regionRecords = None // Resets regionRecords to None.
      case Success(rawRows) => // If raw data was successfully loaded
        val header = rawRows.head.map(_.trim).toList // Extracts the first row as headers, trimming whitespace
        this.headers = Some(header) // Store the headers.
        /* Reference:
           Chin, T.M. (2025). Lecture 10 Parametric Polymorphism [PowerPoint slides].
        */
        val indices: MutableMap[String, Int] = MutableMap( // Creates a map to quickly find column indices by header name
          "year" -> header.indexOf("year"), // Index for 'year'
          "country" -> header.indexOf("country_name"), // Index for 'country_name'
          "region" -> header.indexOf("region"), // Index for 'region'
          "lifeExpectancy" -> header.indexOf("life_expectancy"), // Index for 'life_expectancy'
          "childMortality" -> header.indexOf("child_mortality"), // Index for 'child_mortality'
          "schoolEnrollment" -> header.indexOf("school_enrollment_secondary"), // Index for 'school_enrollment_secondary'
          "healthcareCapacityIndex" -> header.indexOf("healthcare_capacity_index"), // Index for 'healthcare_capacity_index'
          "healthDevelopmentRatio" -> header.indexOf("health_development_ratio"), // Index for 'health_development_ratio'
          "forestArea" -> header.indexOf("forest_area_pct"), // Index for 'forest_area_pct'
          "incomeGroup" -> header.indexOf("income_group"), // Index for 'income_group'
          "currencyUnit" -> header.indexOf("currency_unit"), // Index for 'currency_unit'
          "population" -> header.indexOf("population"), // Index for 'population'
          "inflationRate" -> header.indexOf("inflation_rate"), // Index for 'inflation_rate'
          "unemploymentRate" -> header.indexOf("unemployment_rate"), // Index for 'unemployment_rate'
          "fdiPctGdp" -> header.indexOf("fdi_pct_gdp"), // Index for 'fdi_pct_gdp'
          "co2EmissionsKt" -> header.indexOf("co2_emissions_kt"), // Index for 'co2_emissions_kt'
          "energyUsePerCapita" -> header.indexOf("energy_use_per_capita"), // Index for 'energy_use_per_capita'
          "renewableEnergyPct" -> header.indexOf("renewable_energy_pct"), // Index for 'renewable_energy_pct'
          "electricityAccessPct" -> header.indexOf("electricity_access_pct"), // Index for 'electricity_access_pct'
          "healthExpenditurePctGdp" -> header.indexOf("health_expenditure_pct_gdp"), // Index for 'health_expenditure_pct_gdp'
          "hospitalBedsPer1000" -> header.indexOf("hospital_beds_per_1000"), // Index for 'hospital_beds_per_1000'
          "physiciansPer1000" -> header.indexOf("physicians_per_1000"), // Index for 'physicians_per_1000'
          "internetUsagePct" -> header.indexOf("internet_usage_pct"), // Index for 'internet_usage_pct'
          "mobileSubscriptionsPer100" -> header.indexOf("mobile_subscriptions_per_100"), // Index for 'mobile_subscriptions_per_100'
          "realEconomicGrowthIndicator" -> header.indexOf("real_economic_growth_indicator"), // Index for 'real_economic_growth_indicator'
          "econOpportunityIndex" -> header.indexOf("econ_opportunity_index"), // Index for 'econ_opportunity_index'
          "co2EmissionsPerCapitaTons" -> header.indexOf("co2_emissions_per_capita_tons"), // Index for 'co2_emissions_per_capita_tons'
          "co2IntensityPerMillionGdp" -> header.indexOf("co2_intensity_per_million_gdp"), // Index for 'co2_intensity_per_million_gdp'
          "greenTransitionScore" -> header.indexOf("green_transition_score"), // Index for 'green_transition_score'
          "ecologicalPreservationIndex" -> header.indexOf("ecological_preservation_index"), // Index for 'ecological_preservation_index'
          "renewableEnergyEfficiency" -> header.indexOf("renewable_energy_efficiency"), // Index for 'renewable_energy_efficiency'
          "humanDevelopmentComposite" -> header.indexOf("human_development_composite"), // Index for 'human_development_composite'
          "digitalConnectivityIndex" -> header.indexOf("digital_connectivity_index"), // Index for 'digital_connectivity_index'
          "educationHealthRatio" -> header.indexOf("education_health_ratio"), // Index for 'education_health_ratio'
          "yearsSince2000" -> header.indexOf("years_since_2000"), // Index for 'years_since_2000'
          "yearsSinceCentury" -> header.indexOf("years_since_century"), // Index for 'years_since_century'
          "isPandemicPeriod" -> header.indexOf("is_pandemic_period"), // Index for 'is_pandemic_period'
          "humanDevelopmentIndex" -> header.indexOf("human_development_index"), // Index for 'human_development_index'
          "climateVulnerabilityIndex" -> header.indexOf("climate_vulnerability_index"), // Index for 'climate_vulnerability_index'
          "digitalReadinessScore" -> header.indexOf("digital_readiness_score"), // Index for 'digital_readiness_score'
          "governanceQualityIndex" -> header.indexOf("governance_quality_index"), // Index for 'governance_quality_index'
          "globalResilienceScore" -> header.indexOf("global_resilience_score"), // Index for 'global_resilience_score'
          "globalDevelopmentResilienceIndex" -> header.indexOf("global_development_resilience_index") // Index for 'global_development_resilience_index'
        )

        val requiredHeaders = List("year", "country", "lifeExpectancy", "childMortality", "schoolEnrollment", // Defines headers that must be present
          "healthcareCapacityIndex", "healthDevelopmentRatio", "forestArea")
        val missingHeaders = requiredHeaders.filter(h => !indices.contains(h) || indices(h) == -1) // Find any missing required headers.

        if missingHeaders.nonEmpty then // If any required headers are missing.
          println(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}") // Print missing headers
          this.allRecords = None // Clear all records.
          this.countryRecords = None // Clears country records
          this.regionRecords = None // Clears region records
          return // Stops the load operation

        val dataBuffer = ListBuffer.empty[DevIndicator] // A temporary buffer to hold parsed DevIndicator objects
        val dataRowsWithoutHeader = rawRows.tail // Gets all rows excluding the header row

        dataRowsWithoutHeader.foreach { colsArray => // Processes each data row individually
          val cols = colsArray.map(_.trim) // Trims whitespace from all string values in the current row

          def getValue(index: Int): String = // Get column value by index.
            if index >= 0 && index < cols.length && cols(index).nonEmpty then cols(index) else "" // Returns the value if valid, otherwise an empty string

          val country = getValue(indices("country")) // Get country name.
          val region = indices.get("region").flatMap(idx => // Get region name if available.
            if idx >= 0 && idx < cols.length && cols(idx).nonEmpty then Some(cols(idx)) else None // Returns region as Option[String]
          )

          if country.nonEmpty then // Only processes rows that have a country name
            val year = Try(getValue(indices("year")).toInt).toOption // Safely parses the year to an `Option[Int]`

            if year.isDefined then // Continues only if a valid year was parsed
              val lifeExpectancy = Try(getValue(indices("lifeExpectancy")).toDouble).toOption // Safely parses life expectancy to `Option[Double]`
              val childMortality = Try(getValue(indices("childMortality")).toDouble).toOption // Safely parses child mortality to `Option[Double]`
              val schoolEnrollment = Try(getValue(indices("schoolEnrollment")).toDouble).toOption // Safely parses school enrollment to `Option[Double]`
              val healthcareCapacityIndex = Try(getValue(indices("healthcareCapacityIndex")).toDouble).toOption // Safely parses healthcare capacity index to `Option[Double]`
              val healthDevelopmentRatio = Try(getValue(indices("healthDevelopmentRatio")).toDouble).toOption // Safely parses health development ratio to `Option[Double]`
              val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption // Safely parses forest area to `Option[Double]`
              val incomeGroup = Try(getValue(indices("incomeGroup"))).toOption.filter(_.nonEmpty) // Safely retrieves income group to `Option[String]`
              val currencyUnit = Try(getValue(indices("currencyUnit"))).toOption.filter(_.nonEmpty) // Safely retrieves currency unit to `Option[String]`
              val population = Try(getValue(indices("population")).toDouble).toOption // Safely parses population to `Option[Double]`
              val inflationRate = Try(getValue(indices("inflationRate")).toDouble).toOption // Safely parses inflation rate to `Option[Double]`
              val unemploymentRate = Try(getValue(indices("unemploymentRate")).toDouble).toOption // Safely parses unemployment rate to `Option[Double]`
              val fdiPctGdp = Try(getValue(indices("fdiPctGdp")).toDouble).toOption // Safely parses FDI as percentage of GDP to `Option[Double]`
              val co2EmissionsKt = Try(getValue(indices("co2EmissionsKt")).toDouble).toOption // Safely parses CO2 emissions in kilotons to `Option[Double]`
              val energyUsePerCapita = Try(getValue(indices("energyUsePerCapita")).toDouble).toOption // Safely parses energy use per capita to `Option[Double]`
              val renewableEnergyPct = Try(getValue(indices("renewableEnergyPct")).toDouble).toOption // Safely parses renewable energy percentage to `Option[Double]`
              val electricityAccessPct = Try(getValue(indices("electricityAccessPct")).toDouble).toOption // Safely parses electricity access percentage to `Option[Double]`
              val healthExpenditurePctGdp = Try(getValue(indices("healthExpenditurePctGdp")).toDouble).toOption // Safely parses health expenditure as percentage of GDP to `Option[Double]`
              val hospitalBedsPer1000 = Try(getValue(indices("hospitalBedsPer1000")).toDouble).toOption // Safely parses hospital beds per 1000 to `Option[Double]`
              val physiciansPer1000 = Try(getValue(indices("physiciansPer1000")).toDouble).toOption // Safely parses physicians per 1000 to `Option[Double]`
              val internetUsagePct = Try(getValue(indices("internetUsagePct")).toDouble).toOption // Safely parses internet usage percentage to `Option[Double]`
              val mobileSubscriptionsPer100 = Try(getValue(indices("mobileSubscriptionsPer100")).toDouble).toOption // Safely parses mobile subscriptions per 100 to `Option[Double]`
              val realEconomicGrowthIndicator = Try(getValue(indices("realEconomicGrowthIndicator")).toDouble).toOption // Safely parses real economic growth indicator to `Option[Double]`
              val econOpportunityIndex = Try(getValue(indices("econOpportunityIndex")).toDouble).toOption // Safely parses economic opportunity index to `Option[Double]`
              val co2EmissionsPerCapitaTons = Try(getValue(indices("co2EmissionsPerCapitaTons")).toDouble).toOption // Safely parses CO2 emissions per capita in tons to `Option[Double]`
              val co2IntensityPerMillionGdp = Try(getValue(indices("co2IntensityPerMillionGdp")).toDouble).toOption // Safely parses CO2 intensity per million GDP to `Option[Double]`
              val greenTransitionScore = Try(getValue(indices("greenTransitionScore")).toDouble).toOption // Safely parses green transition score to `Option[Double]`
              val ecologicalPreservationIndex = Try(getValue(indices("ecologicalPreservationIndex")).toDouble).toOption // Safely parses ecological preservation index to `Option[Double]`
              val renewableEnergyEfficiency = Try(getValue(indices("renewableEnergyEfficiency")).toDouble).toOption // Safely parses renewable energy efficiency to `Option[Double]`
              val humanDevelopmentComposite = Try(getValue(indices("humanDevelopmentComposite")).toDouble).toOption // Safely parses human development composite to `Option[Double]`
              val digitalConnectivityIndex = Try(getValue(indices("digitalConnectivityIndex")).toDouble).toOption // Safely parses digital connectivity index to `Option[Double]`
              val educationHealthRatio = Try(getValue(indices("educationHealthRatio")).toDouble).toOption // Safely parses education health ratio to `Option[Double]`
              val yearsSince2000 = Try(getValue(indices("yearsSince2000")).toInt).toOption // Safely parses years since 2000 to `Option[Int]`
              val yearsSinceCentury = Try(getValue(indices("yearsSinceCentury")).toInt).toOption // Safely parses years since century to `Option[Int]`
              val isPandemicPeriod = Try(getValue(indices("isPandemicPeriod")).toBoolean).toOption // Safely parses pandemic period status to `Option[Boolean]`
              val humanDevelopmentIndex = Try(getValue(indices("humanDevelopmentIndex")).toDouble).toOption // Safely parses human development index to `Option[Double]`
              val climateVulnerabilityIndex = Try(getValue(indices("climateVulnerabilityIndex")).toDouble).toOption // Safely parses climate vulnerability index to `Option[Double]`
              val digitalReadinessScore = Try(getValue(indices("digitalReadinessScore")).toDouble).toOption // Safely parses digital readiness score to `Option[Double]`
              val governanceQualityIndex = Try(getValue(indices("governanceQualityIndex")).toDouble).toOption // Safely parses governance quality index to `Option[Double]`
              val globalResilienceScore = Try(getValue(indices("globalResilienceScore")).toDouble).toOption // Safely parses global resilience score to `Option[Double]`
              val globalDevelopmentResilienceIndex = Try(getValue(indices("globalDevelopmentResilienceIndex")).toDouble).toOption // Safely parses global development resilience index to `Option[Double]`


              dataBuffer += DevIndicator( // Create and add a new `DevIndicator` object.
                year, // Set year.
                country, // Set country.
                region, // Set region.
                lifeExpectancy, // Set life expectancy.
                childMortality, // Set child mortality.
                schoolEnrollment, // Set school enrollment.
                healthcareCapacityIndex, // Set healthcare capacity index.
                healthDevelopmentRatio, // Set health development ratio.
                forestArea, // Set forest area.
                incomeGroup, // Set income group.
                currencyUnit, // Set currency unit.
                population, // Set population.
                inflationRate, // Set inflation rate.
                unemploymentRate, // Set unemployment rate.
                fdiPctGdp, // Set FDI as percentage of GDP.
                co2EmissionsKt, // Set CO2 emissions in kilotons.
                energyUsePerCapita, // Set energy use per capita.
                renewableEnergyPct, // Set renewable energy percentage.
                electricityAccessPct, // Set electricity access percentage.
                healthExpenditurePctGdp, // Set health expenditure as percentage of GDP.
                hospitalBedsPer1000, // Set hospital beds per 1000.
                physiciansPer1000, // Set physicians per 1000.
                internetUsagePct, // Set internet usage percentage.
                mobileSubscriptionsPer100, // Set mobile subscriptions per 100.
                realEconomicGrowthIndicator, // Set real economic growth indicator.
                econOpportunityIndex, // Set economic opportunity index.
                co2EmissionsPerCapitaTons, // Set CO2 emissions per capita (tons).
                co2IntensityPerMillionGdp, // Set CO2 intensity per million GDP.
                greenTransitionScore, // Set green transition score.
                ecologicalPreservationIndex, // Set ecological preservation index.
                renewableEnergyEfficiency, // Set renewable energy efficiency.
                humanDevelopmentComposite, // Set human development composite.
                digitalConnectivityIndex, // Set digital connectivity index.
                educationHealthRatio, // Set education health ratio.
                yearsSince2000, // Set years since 2000.
                yearsSinceCentury, // Set years since century.
                isPandemicPeriod, // Set pandemic period status.
                humanDevelopmentIndex, // Set human development index.
                climateVulnerabilityIndex, // Set climate vulnerability index.
                digitalReadinessScore, // Set digital readiness score.
                governanceQualityIndex, // Set governance quality index.
                globalResilienceScore, // Set global resilience score.
                globalDevelopmentResilienceIndex // Set global development resilience index.
              )

        }
        val allParsedRecords = dataBuffer.toList // Convert buffer to immutable list.
        this.allRecords = Some(allParsedRecords) // Stores all parsed records

        val filteredCountryRecords = allParsedRecords.filter(indicator => // Filters for country records
          indicator.region.exists(_.nonEmpty) // Check if region exists and is not empty.
        )
        this.countryRecords = Some(filteredCountryRecords) // Stores country records

        val filteredRegionRecords = allParsedRecords.filter(indicator => // Filters for region records
          indicator.region.isEmpty || indicator.region.getOrElse("").isEmpty // Check if region is empty or not defined.
        )
        this.regionRecords = Some(filteredRegionRecords) // Store region records.

  def getAllCountries: Option[List[String]] = // Get a sorted list of unique country names from the country records
    countryRecords.map(_.map(_.country).distinct.sorted) // If country records exist, extracts names, removes duplicates, and sorts

  def getAllRegions: Option[List[String]] = // Get a sorted list of unique region names from the region records
    regionRecords.map(_.map(_.country).distinct.sorted) // If region records exist, extracts names, removes duplicates, and sorts

object GlobalDevelopmentAnalysis: // Main object to run the analysis.

  def main(args: Array[String]): Unit =
    val file = getClass.getResource("/Global_Development_Indicators_2000_2020.csv").toURI.getPath // Retrieves the path to the CSV file located in the resources folder.
    val csvProcessor = new CSVProcessor(file) // Creates an instance of the CSV processor to handle the file

    println("\n--- Loading CSV data ---") // Print loading CSV data
    csvProcessor.load() // Load data from the CSV
    println("CSV data loading process completed.") // Print data loading completed

    val countryDevIndicatorsOption = csvProcessor.countryRecords // Get country-specific development indicators.

    countryDevIndicatorsOption match // Check if country data is available.
      case Some(countryDevIndicators) => // If country data is available
        if (countryDevIndicators.isEmpty) then // If the country data list is empty.
          println("Analysis could not proceed: No country-specific data available after filtering by non-empty region column.") // Print error message.
        else // If country data is available.
          val analysisService = new GlobalDevelopmentAnalysisService(countryDevIndicators) // Create analysis service.
          println("Starting Global Development Analysis:\n") // Print starting global analysis
          analysisService.analyzeLifeExpectancyQ1() // Executes analysis for Question 1: Highest Life Expectancy
          analysisService.analyzeHealthEducationQ2() // Executes analysis for Question 2: Composite Health & Education Score
          analysisService.analyzeForestAreaLossQ3() // Executes analysis for Question 3: Forest Area Loss

      case None => // If the country data was not loaded successfully
        println("Analysis could not proceed: CSV data for countries was not loaded successfully or no records were found.") // Print error message.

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
          val area2000 = records.find(_.year.contains(2000)).flatMap(_.forestArea) // Gets forest area for 2000
          val area2020 = records.find(_.year.contains(2020)).flatMap(_.forestArea) // Gets forest area for 2020
          (area2000, area2020) match // Check if both years have data.
            case (Some(a0), Some(a1)) => Some((country, a0 - a1)) // If both exist, calculates the loss (2000 - 2020)
            case _ => None // Otherwise, no loss data.
      }
      .flatten // Removes any `None` results from the `collect` operation

    forestLoss.maxByOption(_._2) match // Find country with the highest forest loss.
      case Some((country, loss)) => // If a country with forest loss is found
        println(f"Q3: Highest Forest Loss: $country with $loss%.2f%% loss") // Prints the country and its forest area loss
      case None => // If no forest loss data.
        println("Q3: Could not determine forest loss due to missing data or no valid countries.") // Print error message