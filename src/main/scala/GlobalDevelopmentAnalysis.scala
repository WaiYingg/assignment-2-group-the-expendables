import scala.io.Source
import scala.util.{Try, Using, Success, Failure}
import scala.collection.mutable.ArrayBuffer
import scala.math.Numeric
import GlobalDevelopmentAnalysis.RichDoubleCollection

// Q2: Trait and polymorphic implementations for normalization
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
    val path = "C:\\Users\\waiyi\\OneDrive\\Documents\\GitHub\\Assigment2\\src\\main\\resources\\Global_Development_Indicators_2000_2020.csv"


    // Instantiate the analysis service
    val analysisService = new GlobalDevelopmentAnalysisService(path)


    // Call the analysis methods
    analysisService.analyzeLifeExpectancyQ1()
    analysisService.analyzeHealthEducationQ2()
    analysisService.analyzeForestAreaLossQ3()
  }


  // Extension for minMax - kept here as an implicit extension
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


// NEW CLASS: Encapsulates all the analysis logic
class GlobalDevelopmentAnalysisService(path: String) {




  // Define regions/aggregates to exclude from country-specific analysis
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


  // Private helper method to parse a single line from the CSV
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
        Try(fields(15).toDouble).toOption  // forest_area_sqkm
      )
    }.toOption
  }


  // Private helper method to load data from the specified path
  private val data: Seq[DevIndicator] = {
    Using(Source.fromFile(path)) { source =>
      source.getLines().drop(1).flatMap(parseLine).toSeq
    } match {
      case Success(records) => records
      case Failure(ex) =>
        println(s"Failed to load data: ${ex.getMessage}")
        Seq.empty // Return empty sequence on failure
    }
  }


  // Q2 Data Preparation (Imputation and Normalization parameters)
  // MODIFIED: Filter out regional aggregates for Q2 calculations
  private val filteredDataForQ2 = data.filter(r => !excludeRegions.contains(r.country))


  // NEW STEP: Calculate the mean for each indicator from filteredDataForQ2
  // These means will be used for imputation. Handle division by zero if a list could be empty.
  private val lifeExpectancyValues = filteredDataForQ2.flatMap(_.lifeExpectancy)
  private val avgLifeExpectancy = if (lifeExpectancyValues.nonEmpty) lifeExpectancyValues.sum / lifeExpectancyValues.size else 0.0


  private val childMortalityValues = filteredDataForQ2.flatMap(_.childMortality)
  private val avgChildMortality = if (childMortalityValues.nonEmpty) childMortalityValues.sum / childMortalityValues.size else 0.0


  private val schoolEnrollmentValues = filteredDataForQ2.flatMap(_.schoolEnrollment)
  private val avgSchoolEnrollment = if (schoolEnrollmentValues.nonEmpty) schoolEnrollmentValues.sum / schoolEnrollmentValues.size else 0.0


  private val healthcareCapacityValues = filteredDataForQ2.flatMap(_.healthcareCapacity)
  private val avgHealthcareCapacity = if (healthcareCapacityValues.nonEmpty) healthcareCapacityValues.sum / healthcareCapacityValues.size else 0.0


  private val healthDevRatioValues = filteredDataForQ2.flatMap(_.healthDevRatio)
  private val avgHealthDevRatio = if (healthDevRatioValues.nonEmpty) healthDevRatioValues.sum / healthDevRatioValues.size else 0.0


  // NEW STEP: Create a new sequence of DevIndicator with imputed values
  // All Option[Double] values for these indicators will now be Some(Double)
  private val imputedDataForQ2 = filteredDataForQ2.map { r =>
    r.copy(
      lifeExpectancy = r.lifeExpectancy.orElse(Some(avgLifeExpectancy)),
      childMortality = r.childMortality.orElse(Some(avgChildMortality)),
      schoolEnrollment = r.schoolEnrollment.orElse(Some(avgSchoolEnrollment)),
      healthcareCapacity = r.healthcareCapacity.orElse(Some(avgHealthcareCapacity)),
      healthDevRatio = r.healthDevRatio.orElse(Some(avgHealthDevRatio))
    )
  }


  // Now use imputedDataForQ2 for minMax calculations (all values are guaranteed to be Double)
  private val minMaxLE = imputedDataForQ2.map(_.lifeExpectancy.get).minMax
  private val minMaxCM = imputedDataForQ2.map(_.childMortality.get).minMax
  private val minMaxSE = imputedDataForQ2.map(_.schoolEnrollment.get).minMax
  private val minMaxHC = imputedDataForQ2.map(_.healthcareCapacity.get).minMax
  private val minMaxHD = imputedDataForQ2.map(_.healthDevRatio.get).minMax


  // Normalization indicators map using the min/max from imputed data
  private val indicators: Map[String, (Indicator, (Double, Double))] = Map(
    "LE" -> (PositiveIndicator, minMaxLE),
    "CM" -> (NegativeIndicator, minMaxCM),
    "SE" -> (PositiveIndicator, minMaxSE),
    "HC" -> (PositiveIndicator, minMaxHC),
    "HD" -> (PositiveIndicator, minMaxHD)
  )


  // MODIFIED: metricFunc to use the (now guaranteed) present Double values from imputed data
  private val metricFunc: DevIndicator => Double = r => {
    // Use .get directly as values are now guaranteed to be present after imputation
    val le = r.lifeExpectancy.get
    val cm = r.childMortality.get
    val se = r.schoolEnrollment.get
    val hc = r.healthcareCapacity.get
    val hd = r.healthDevRatio.get


    val nLE = indicators("LE")._1.normalize(le, indicators("LE")._2._1, indicators("LE")._2._2)
    val nCM = indicators("CM")._1.normalize(cm, indicators("CM")._2._1, indicators("CM")._2._2)
    val nSE = indicators("SE")._1.normalize(se, indicators("SE")._2._1, indicators("SE")._2._2)
    val nHC = indicators("HC")._1.normalize(hc, indicators("HC")._2._1, indicators("HC")._2._2)
    val nHD = indicators("HD")._1.normalize(hd, indicators("HD")._2._1, indicators("HD")._2._2)


    // MODIFIED: Sum the normalized scores without dividing by 5.0
    nLE + nCM + nSE + nHC + nHD
  }


  /**
   * Analyzes and prints the country with the highest life expectancy (Q1).
   */
  def analyzeLifeExpectancyQ1(): Unit = {
    val bestLife = data.filter(_.lifeExpectancy.isDefined).maxBy(_.lifeExpectancy.get)
    println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year})")
  }


  /**
   * Calculates and prints the country with the best composite Health & Education score (Q2).
   */
  def analyzeHealthEducationQ2(): Unit = {
    val bufferData = ArrayBuffer(imputedDataForQ2: _*) // Use the imputed data for calculation
    val countryScores = GlobalDevelopmentAnalysis.calculateMetric(bufferData, metricFunc) // Call the static helper
    val bestCountry = countryScores.maxBy(_._2)
    println(f"Q2: Best Health & Education (Normalized): ${bestCountry._1} with average score ${bestCountry._2}%.4f")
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
