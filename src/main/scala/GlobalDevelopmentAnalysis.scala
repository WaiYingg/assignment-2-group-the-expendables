import scala.io.Source
import scala.util.{Try, Using, Success, Failure}


// Case class for selected indicators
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
  // Parse a line from CSV into DevIndicator
  def parseLine(line: String): Option[DevIndicator] = {
    val fields = line.split(",(?=([^\"]*\"[^\"]*\")*[^\"]*$)", -1)
    Try {
      DevIndicator(
        fields(0).toInt,                     // year
        fields(2),                           // country
        Try(fields(17).toDouble).toOption,   // life expectancy
        Try(fields(18).toDouble).toOption,   // child mortality
        Try(fields(19).toDouble).toOption,   // school enrollment
        Try(fields(34).toDouble).toOption,   // healthcare capacity
        Try(fields(36).toDouble).toOption,   // health development ratio
        Try(fields(15).toDouble).toOption    // forest area
      )
    }.toOption
  }

  def main(args: Array[String]): Unit = {
    val path = "src/main/resources/Global_Development_Indicators_2000_2020.csv"

    val data: Seq[DevIndicator] = Using(Source.fromFile(path)) { source =>
      source.getLines().drop(1).flatMap(parseLine).toSeq
    } match {
      case Success(records) => records
      case Failure(ex) =>
        println(s"Failed to load data: ${ex.getMessage}")
        return
    }


    // Q1: Highest life expectancy
    val bestLife = data.filter(_.lifeExpectancy.isDefined).maxBy(_.lifeExpectancy.get)
    println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year})")

    // Q2
    // Step 1: Compute min and max values for each indicator across all data
    val minMaxLE = data.flatMap(_.lifeExpectancy).minMax
    val minMaxCM = data.flatMap(_.childMortality).minMax
    val minMaxSE = data.flatMap(_.schoolEnrollment).minMax
    val minMaxHC = data.flatMap(_.healthcareCapacity).minMax
    val minMaxHD = data.flatMap(_.healthDevRatio).minMax

    // Step 2: Define min-max normalization function
    def normalize(value: Double, minVal: Double, maxVal: Double): Double = {
      if (maxVal - minVal == 0) 0.0
      else (value - minVal) / (maxVal - minVal)
    }

    // Step 3: Compute average composite score per country using normalized values
    val countryScores = data
      .groupBy(_.country)
      .map { case (country, records) =>
        val validScores = records.flatMap { r =>
          for {
            le <- r.lifeExpectancy
            cm <- r.childMortality
            se <- r.schoolEnrollment
            hc <- r.healthcareCapacity
            hd <- r.healthDevRatio
          } yield {
            val nLE = normalize(le, minMaxLE._1, minMaxLE._2)
            val nCM = 1 - normalize(cm, minMaxCM._1, minMaxCM._2) // inverted
            val nSE = normalize(se, minMaxSE._1, minMaxSE._2)
            val nHC = normalize(hc, minMaxHC._1, minMaxHC._2)
            val nHD = normalize(hd, minMaxHD._1, minMaxHD._2)
            (nLE + nCM + nSE + nHC + nHD) / 5.0
          }
        }


        val avgComposite = if (validScores.nonEmpty) validScores.sum / validScores.size else 0.0
        (country, avgComposite)
      }

    val bestCountry = countryScores.maxBy(_._2)
    println(f"Q2: Best Health & Education (Normalized): ${bestCountry._1} with average score ${bestCountry._2}%.4f")

    // --- Q3: Forest area loss between 2000 and 2020 ---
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


  // Extension method for min/max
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
