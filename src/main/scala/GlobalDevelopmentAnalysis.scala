import scala.io.Source
import scala.util.{Try, Using, Success, Failure}
import scala.collection.mutable.ArrayBuffer
import scala.math.Numeric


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


  // Parse a CSV line into DevIndicator object
  def parseLine(line: String): Option[DevIndicator] = {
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


  // Generic metric calculator
  def calculateMetric[T: Fractional](data: ArrayBuffer[DevIndicator], metricFunc: DevIndicator => T): Map[String, T] = {
    val num = implicitly[Fractional[T]]
    import num._


    val grouped = data.groupBy(_.country)


    grouped.map { case (country, records) =>
      // Only include metrics where the composite score was successfully calculated (not 0.0 from getOrElse(0.0))
      val metrics = records.map(metricFunc).filter(_ != zero)
      val sum = metrics.foldLeft(zero)(_ + _)
      val avg = if (metrics.nonEmpty) sum / fromInt(metrics.size) else zero
      (country, avg)
    }.toMap
  }




  def main(args: Array[String]): Unit = {
    val path = "/Users/angelleong/Documents/GitHub/assignment-2-group-the-expendables/src/main/resources/Global_Development_Indicators_2000_2020.csv"


    val data: Seq[DevIndicator] = Using(Source.fromFile(path)) { source =>
      source.getLines().drop(1).flatMap(parseLine).toSeq
    } match {
      case Success(records) => records
      case Failure(ex) =>
        println(s"Failed to load data: ${ex.getMessage}")
        return
    }


    // Define regions/aggregates to exclude from country-specific analysis
    val excludeRegions = Set(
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


    // Q1: Highest life expectancy
    // Use the original 'data' for Q1 if regional aggregates are relevant for this specific question
    val bestLife = data.filter(_.lifeExpectancy.isDefined).maxBy(_.lifeExpectancy.get)
    println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year})")


    // ---------------- Q2: Composite Health & Education Score ----------------


    // MODIFIED: Filter out regional aggregates for Q2 calculations
    val filteredDataForQ2 = data.filter(r => !excludeRegions.contains(r.country))


    // NEW STEP: Calculate the mean for each indicator from filteredDataForQ2
    // These means will be used for imputation. Handle division by zero if a list could be empty.
    val lifeExpectancyValues = filteredDataForQ2.flatMap(_.lifeExpectancy)
    val avgLifeExpectancy = if (lifeExpectancyValues.nonEmpty) lifeExpectancyValues.sum / lifeExpectancyValues.size else 0.0


    val childMortalityValues = filteredDataForQ2.flatMap(_.childMortality)
    val avgChildMortality = if (childMortalityValues.nonEmpty) childMortalityValues.sum / childMortalityValues.size else 0.0


    val schoolEnrollmentValues = filteredDataForQ2.flatMap(_.schoolEnrollment)
    val avgSchoolEnrollment = if (schoolEnrollmentValues.nonEmpty) schoolEnrollmentValues.sum / schoolEnrollmentValues.size else 0.0


    val healthcareCapacityValues = filteredDataForQ2.flatMap(_.healthcareCapacity)
    val avgHealthcareCapacity = if (healthcareCapacityValues.nonEmpty) healthcareCapacityValues.sum / healthcareCapacityValues.size else 0.0


    val healthDevRatioValues = filteredDataForQ2.flatMap(_.healthDevRatio)
    val avgHealthDevRatio = if (healthDevRatioValues.nonEmpty) healthDevRatioValues.sum / healthDevRatioValues.size else 0.0


    // NEW STEP: Create a new sequence of DevIndicator with imputed values
    // All Option[Double] values will now be Some(Double)
    val imputedDataForQ2 = filteredDataForQ2.map { r =>
      r.copy(
        lifeExpectancy = r.lifeExpectancy.orElse(Some(avgLifeExpectancy)),
        childMortality = r.childMortality.orElse(Some(avgChildMortality)),
        schoolEnrollment = r.schoolEnrollment.orElse(Some(avgSchoolEnrollment)),
        healthcareCapacity = r.healthcareCapacity.orElse(Some(avgHealthcareCapacity)),
        healthDevRatio = r.healthDevRatio.orElse(Some(avgHealthDevRatio))
      )
    }


    // Now use imputedDataForQ2 for minMax calculations (all values are now Double, no Option)
    val minMaxLE = imputedDataForQ2.map(_.lifeExpectancy.get).minMax
    val minMaxCM = imputedDataForQ2.map(_.childMortality.get).minMax
    val minMaxSE = imputedDataForQ2.map(_.schoolEnrollment.get).minMax
    val minMaxHC = imputedDataForQ2.map(_.healthcareCapacity.get).minMax
    val minMaxHD = imputedDataForQ2.map(_.healthDevRatio.get).minMax


    val indicators: Map[String, (Indicator, (Double, Double))] = Map(
      "LE" -> (PositiveIndicator, minMaxLE),
      "CM" -> (NegativeIndicator, minMaxCM),
      "SE" -> (PositiveIndicator, minMaxSE),
      "HC" -> (PositiveIndicator, minMaxHC),
      "HD" -> (PositiveIndicator, minMaxHD)
    )


    // Use imputedDataForQ2 as bufferData
    val bufferData = ArrayBuffer(imputedDataForQ2: _*)


    // MODIFIED: metricFunc to use the (now guaranteed) present Double values
    val metricFunc: DevIndicator => Double = r => {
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


    val countryScores = calculateMetric(bufferData, metricFunc)
    val bestCountry = countryScores.maxBy(_._2)
    println(f"Q2: Best Health & Education (Normalized): ${bestCountry._1} with average score ${bestCountry._2}%.4f")


    // ---------------- Q3: Forest Area Loss ----------------


    // Q3 already uses excludeRegions correctly and original 'data' as it processes specific years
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


  // Extension for minMax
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
