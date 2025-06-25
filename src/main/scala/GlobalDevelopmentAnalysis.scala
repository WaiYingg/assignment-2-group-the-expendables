import scala.io.Source
import scala.util.{Try, Using, Success, Failure}
import scala.collection.mutable.ArrayBuffer
import scala.math.Numeric
import GlobalDevelopmentAnalysis._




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


// Case class to represent selected indicators
case class DevIndicator(
                         year: Int,
                         country: String,
                         lifeExpectancy: Option[Double],
                         childMortality: Option[Double],
                         schoolEnrollment: Option[Double],
                         healthcareCapacity: Option[Double],
                         healthDevRatio: Option[Double],
                         forestArea: Option[Double]
                       )


object GlobalDevelopmentAnalysis {


  def calculateMetric[T: Fractional](data: ArrayBuffer[DevIndicator], metricFunc: DevIndicator => T): Map[String, T] = {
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
    val path ="src/main/resources/Global_Development_Indicators_2000_2020.csv"

    val analysisService = new GlobalDevelopmentAnalysisService(path)

    analysisService.analyzeLifeExpectancyQ1()
    analysisService.analyzeHealthEducationQ2()
    analysisService.analyzeForestAreaLossQ3()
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


class GlobalDevelopmentAnalysisService(path: String) {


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


  private def parseLine(line: String): Option[DevIndicator] = {
    val fields = line.split(",(?=([^\"]*\"[^\"]*\")*[^\"]*$)", -1)
    Try {
      DevIndicator(
        fields(0).toInt,
        fields(2), // country_name
        Try(fields(17).toDouble).toOption, // life_expectancy
        Try(fields(18).toDouble).toOption, // child_mortality
        Try(fields(19).toDouble).toOption, // school_enrollment_secondary
        Try(fields(34).toDouble).toOption, // healthcare_capacity_index
        Try(fields(36).toDouble).toOption, // health_development_ratio
        Try(fields(15).toDouble).toOption  // forest_area_pct
      )
    }.toOption
  }


  private val data: Seq[DevIndicator] = {
    Using(Source.fromFile(path)) { source =>
      source.getLines().drop(1).flatMap(parseLine).toSeq
    } match {
      case Success(records) => records
      case Failure(ex) =>
        println(s"Failed to load data from $path: ${ex.getMessage}")
        Seq.empty // Return empty sequence on failure
    }
  }


  /**
   * Analyzes and prints the country with the highest life expectancy (Q1).
   */
  def analyzeLifeExpectancyQ1(): Unit = {
    val lifeExpectancyData = data.filter(_.lifeExpectancy.isDefined)
    if (lifeExpectancyData.nonEmpty) {
      val bestLife = lifeExpectancyData.maxBy(_.lifeExpectancy.get)
      println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year})")
    } else {
      println("Q1: Could not determine highest life expectancy due to missing data.")
    }
  }


  /**
   * Calculates and prints the country with the best composite Health & Education score (Q2).
   */
  def analyzeHealthEducationQ2(): Unit = {
    //Step 0: Filter out regional/income group aggregates
    val countryData = data.filter { record =>
      !excludeRegions.contains(record.country)
    }


    if (countryData.isEmpty) {
      println("Q2: No valid country data found for analysis after filtering. Cannot compute composite scores.")
      return
    }


    // Step 0b: Calculate global means for each indicator from the 'countryData'
    val lifeExpectancyValues = countryData.flatMap(_.lifeExpectancy)
    val globalAvgLE = if (lifeExpectancyValues.nonEmpty) lifeExpectancyValues.sum / lifeExpectancyValues.size else 0.0


    val childMortalityValues = countryData.flatMap(_.childMortality)
    val globalAvgCM = if (childMortalityValues.nonEmpty) childMortalityValues.sum / childMortalityValues.size else 0.0


    val schoolEnrollmentValues = countryData.flatMap(_.schoolEnrollment)
    val globalAvgSE = if (schoolEnrollmentValues.nonEmpty) schoolEnrollmentValues.sum / schoolEnrollmentValues.size else 0.0


    val healthcareCapacityValues = countryData.flatMap(_.healthcareCapacity)
    val globalAvgHC = if (healthcareCapacityValues.nonEmpty) healthcareCapacityValues.sum / healthcareCapacityValues.size else 0.0


    val healthDevRatioValues = countryData.flatMap(_.healthDevRatio)
    val globalAvgHD = if (healthDevRatioValues.nonEmpty) healthDevRatioValues.sum / healthDevRatioValues.size else 0.0


    //Step 0: Create a new dataset where missing values (None) are replaced with the global means
    val imputedData = countryData.map { record =>
      record.copy(
        lifeExpectancy = record.lifeExpectancy.orElse(Some(globalAvgLE)),
        childMortality = record.childMortality.orElse(Some(globalAvgCM)),
        schoolEnrollment = record.schoolEnrollment.orElse(Some(globalAvgSE)),
        healthcareCapacity = record.healthcareCapacity.orElse(Some(globalAvgHC)),
        healthDevRatio = record.healthDevRatio.orElse(Some(globalAvgHD))
      )
    }


    // Step 1: Compute Average Indicator Values per Country from imputedData
    val countryAverages: Map[String, (Double, Double, Double, Double, Double)] = imputedData
      .groupBy(_.country)
      .map { case (country, records) =>
        val avgLE = records.map(_.lifeExpectancy.get).sum / records.size.toDouble
        val avgCM = records.map(_.childMortality.get).sum / records.size.toDouble
        val avgSE = records.map(_.schoolEnrollment.get).sum / records.size.toDouble
        val avgHC = records.map(_.healthcareCapacity.get).sum / records.size.toDouble
        val avgHD = records.map(_.healthDevRatio.get).sum / records.size.toDouble


        (country, (avgLE, avgCM, avgSE, avgHC, avgHD))
      }


    // --- Step 2: Compute Min and Max Values for these AVERAGED Indicators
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


    val allAvgHCs = countryAverages.values.map(_._4)
    val minMaxHC_avg = allAvgHCs.minMax


    val allAvgHDs = countryAverages.values.map(_._5)
    val minMaxHD_avg = allAvgHDs.minMax




    // Step 3: Define min-max normalization function
    def normalize(value: Double, minVal: Double, maxVal: Double): Double = {
      if (maxVal - minVal == 0) 0.0 // Avoid division by zero
      else (value - minVal) / (maxVal - minVal)
    }


    // Step 4: Compute Final Composite Score per Country using Normalized Averages
    val finalCountryScores = countryAverages
      .map { case (country, (avgLE, avgCM, avgSE, avgHC, avgHD)) =>
        val nLE = normalize(avgLE, minMaxLE_avg._1, minMaxLE_avg._2)
        val nCM = 1 - normalize(avgCM, minMaxCM_avg._1, minMaxCM_avg._2) // Inverted for child mortality
        val nSE = normalize(avgSE, minMaxSE_avg._1, minMaxSE_avg._2)
        val nHC = normalize(avgHC, minMaxHC_avg._1, minMaxHC_avg._2)
        val nHD = normalize(avgHD, minMaxHD_avg._1, minMaxHD_avg._2)


        // Sum the normalized scores
        val compositeScore = nLE + nCM + nSE + nHC + nHD
        (country, compositeScore)
      }
      .toList // Convert to List to ensure sortBy is available
      .sortBy(-_._2) // Sort by composite score in descending order


    if (finalCountryScores.nonEmpty) {
      val bestCountry = finalCountryScores.head
      println(f"Q2: Best Health & Education (Normalized): ${bestCountry._1} with average score ${bestCountry._2}%.4f")
    } else {
      println("\nQ2: No composite scores calculated. Cannot determine best country.")
    }
  }


  /**
   * Calculates and prints the country with the highest forest area loss (Q3).
   */
  def analyzeForestAreaLossQ3(): Unit = {
    val forestLoss = data
      .filter(r => (r.year == 2000 || r.year == 2020) && !excludeRegions.contains(r.country))
      .groupBy(_.country)
      .collect {
        case (country, records) if records.length == 2 =>
          val area2000 = records.find(_.year == 2000).flatMap(_.forestArea)
          val area2020 = records.find(_.year == 2020).flatMap(_.forestArea)
          (area2000, area2020) match {
            case (Some(a0), Some(a1)) => Some((country, a0 - a1))
            case _ => None
          }
      }
      .flatten


    forestLoss.maxByOption(_._2) match {
      case Some((country, loss)) =>
        println(f"Q3: Highest Forest Loss: $country with $loss%.2f%% loss")
      case None =>
        println("Q3: Could not determine forest loss due to missing data.")
    }
  }
}
