import com.opencsv.CSVReader
import java.io.{File, FileReader}
import scala.jdk.CollectionConverters._
import scala.collection.mutable.{ListBuffer, Map as MutableMap}
import scala.util.{Try, Using, Success, Failure}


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


import DoubleIterableExtensions._


case class DevIndicator(
                         year: Option[Int],
                         country: String,
                         lifeExpectancy: Option[Double],
                         childMortality: Option[Double],
                         schoolEnrollment: Option[Double],
                         healthcareCapacityIndex: Option[Double],
                         healthDevelopmentRatio: Option[Double],
                         forestArea: Option[Double]
                       )


trait Indicator:
  def normalize(value: Double, min: Double, max: Double): Double


case object PositiveIndicator extends Indicator:
  override def normalize(value: Double, min: Double, max: Double): Double =
    if max - min == 0 then 0.0 else (value - min) / (max - min)


case object NegativeIndicator extends Indicator:
  override def normalize(value: Double, min: Double, max: Double): Double =
    if max - min == 0 then 0.0 else 1.0 - ((value - min) / (max - min))


class CSVProcessor(filePath: String):


  def readCSV(): Option[List[DevIndicator]] =
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>
      val rows = reader.readAll().asScala.toList


      if rows.isEmpty then
        println(s"CSV file at $filePath is empty or contains no data rows.")
        List.empty[DevIndicator]
      else
        val header = rows.head.map(_.trim)


        val indices: MutableMap[String, Int] = MutableMap(
          "year" -> header.indexOf("year"),
          "country" -> header.indexOf("country_name"),
          "lifeExpectancy" -> header.indexOf("life_expectancy"),
          "childMortality" -> header.indexOf("child_mortality"),
          "schoolEnrollment" -> header.indexOf("school_enrollment_secondary"),
          "healthcareCapacityIndex" -> header.indexOf("healthcare_capacity_index"),
          "healthDevelopmentRatio" -> header.indexOf("health_development_ratio"),
          "forestArea" -> header.indexOf("forest_area_pct")
        )


        val missingHeaders = indices.filter { case (_, index) => index == -1 }.keys
        if missingHeaders.nonEmpty then
          throw IllegalArgumentException(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}")


        val dataBuffer = ListBuffer.empty[DevIndicator]


        val totalRowsToDrop = 1010


        val dataRows = if rows.size > totalRowsToDrop then rows.drop(totalRowsToDrop) else List.empty[Array[String]]


        dataRows.foreach { colsArray =>
          val cols = colsArray.map(_.trim)


          def getValue(index: Int): String =
            if index >= 0 && index < cols.length && cols(index).nonEmpty then cols(index) else ""


          val country = getValue(indices("country"))


          if country.nonEmpty then
            val year = Try(getValue(indices("year")).toInt).toOption


            if year.isDefined then
              val lifeExpectancy = Try(getValue(indices("lifeExpectancy")).toDouble).toOption
              val childMortality = Try(getValue(indices("childMortality")).toDouble).toOption
              val schoolEnrollment = Try(getValue(indices("schoolEnrollment")).toDouble).toOption
              val healthcareCapacityIndex = Try(getValue(indices("healthcareCapacityIndex")).toDouble).toOption
              val healthDevelopmentRatio = Try(getValue(indices("healthDevelopmentRatio")).toDouble).toOption
              val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption


              dataBuffer += DevIndicator(
                year,
                country,
                lifeExpectancy,
                childMortality,
                schoolEnrollment,
                healthcareCapacityIndex,
                healthDevelopmentRatio,
                forestArea
              )
            else
              ()
        }
        dataBuffer.toList
    } match
      case Success(records) => Some(records)
      case Failure(ex) =>
        println("An error occurred during CSV file processing: " + ex.getMessage)
        None


object GlobalDevelopmentAnalysis:


  def main(args: Array[String]): Unit =
    val path = System.getProperty("user.dir") + File.separator + "src" + File.separator + "main" + File.separator + "resources" + File.separator + "Global_Development_Indicators_2000_2020.csv"


    val csvProcessor = new CSVProcessor(path)
    val dataOption = csvProcessor.readCSV()


    dataOption match
      case Some(data) =>
        val analysisService = new GlobalDevelopmentAnalysisService(data)
        println("Starting Global Development Analysis:\n")
        analysisService.analyzeLifeExpectancyQ1()
        analysisService.analyzeHealthEducationQ2()
        analysisService.analyzeForestAreaLossQ3()
        println("\nAnalysis Complete.")
      case None =>
        println("Analysis could not proceed due to failure in reading CSV data. Check file path and format.")


class GlobalDevelopmentAnalysisService(data: Seq[DevIndicator]):


  def analyzeLifeExpectancyQ1(): Unit =
    val lifeExpectancyData = data.filter(_.lifeExpectancy.isDefined)
    if lifeExpectancyData.nonEmpty then
      val bestLife = lifeExpectancyData.maxBy(_.lifeExpectancy.get)
      println(s"Q1: Highest Life Expectancy: ${bestLife.lifeExpectancy.get} in ${bestLife.country} (${bestLife.year.map(_.toString).getOrElse("N/A")})")
    else
      println("Q1: Could not determine highest life expectancy due to missing data or no valid countries.")


  def analyzeHealthEducationQ2(): Unit =
    if data.isEmpty then
      println("Q2: No valid country data found for analysis. Cannot compute composite scores.")
      return


    // Step 0: Calculate global min/max for each indicator across ALL data points
    val allLifeExpectancy = data.flatMap(_.lifeExpectancy)
    val allChildMortality = data.flatMap(_.childMortality)
    val allSchoolEnrollment = data.flatMap(_.schoolEnrollment)
    val allHealthcareCapacityIndex = data.flatMap(_.healthcareCapacityIndex)
    val allHealthDevelopmentRatio = data.flatMap(_.healthDevelopmentRatio)


    val minMaxLE = if allLifeExpectancy.nonEmpty then allLifeExpectancy.minMax else (0.0, 0.0)
    val minMaxCM = if allChildMortality.nonEmpty then allChildMortality.minMax else (0.0, 0.0)
    val minMaxSE = if allSchoolEnrollment.nonEmpty then allSchoolEnrollment.minMax else (0.0, 0.0)
    val minMaxHCI = if allHealthcareCapacityIndex.nonEmpty then allHealthcareCapacityIndex.minMax else (0.0, 0.0)
    val minMaxHDR = if allHealthDevelopmentRatio.nonEmpty then allHealthDevelopmentRatio.minMax else (0.0, 0.0)


    def normalizeOption(value: Option[Double], minVal: Double, maxVal: Double, indicatorType: Indicator): Option[Double] =
      value.map { v =>
        indicatorType.normalize(v, minVal, maxVal)
      }


    // Step 1: For Each Year, calculate yearScore for each country
    val countryYearlyScores: Map[String, Iterable[(Int, Double, (Option[Double], Option[Double], Option[Double], Option[Double], Option[Double]))]] = data
      .filter(_.year.isDefined) // Only consider records with a year
      .groupBy(_.country)
      .map { case (country, recordsByCountry) =>
        val yearlyScores = recordsByCountry
          .groupBy(_.year.get) // Group by year within each country
          .flatMap { case (year, recordsForYear) =>
            // Assuming there's only one DevIndicator record per country per year
            val record = recordsForYear.head


            val normalizedIndicators = List(
              normalizeOption(record.lifeExpectancy, minMaxLE._1, minMaxLE._2, PositiveIndicator),
              normalizeOption(record.childMortality, minMaxCM._1, minMaxCM._2, NegativeIndicator),
              normalizeOption(record.schoolEnrollment, minMaxSE._1, minMaxSE._2, PositiveIndicator),
              normalizeOption(record.healthcareCapacityIndex, minMaxHCI._1, minMaxHCI._2, PositiveIndicator),
              normalizeOption(record.healthDevelopmentRatio, minMaxHDR._1, minMaxHDR._2, PositiveIndicator)
            ).flatten // Only keep the Some(normalizedValue)s


            if normalizedIndicators.nonEmpty then
              val yearScore = normalizedIndicators.sum / normalizedIndicators.size
              // Also store the normalized values for printing later, using the values from this specific year
              Some((year, yearScore, (
                normalizeOption(record.lifeExpectancy, minMaxLE._1, minMaxLE._2, PositiveIndicator),
                normalizeOption(record.childMortality, minMaxCM._1, minMaxCM._2, NegativeIndicator),
                normalizeOption(record.schoolEnrollment, minMaxSE._1, minMaxSE._2, PositiveIndicator),
                normalizeOption(record.healthcareCapacityIndex, minMaxHCI._1, minMaxHCI._2, PositiveIndicator),
                normalizeOption(record.healthDevelopmentRatio, minMaxHDR._1, minMaxHDR._2, PositiveIndicator)
              )))
            else
              None // No valid indicators for this country-year combination
          }
          .toList // Convert to List to ensure stable iteration and size
        (country, yearlyScores)
      }


    // Step 2: Across All Years (Per Country)
    val finalCountryScores: List[(String, Double, (Option[Double], Option[Double], Option[Double], Option[Double], Option[Double]))] = countryYearlyScores
      .flatMap { case (country, yearlyScores) =>
        if yearlyScores.nonEmpty then
          val sumOfYearScores = yearlyScores.map(_._2).sum
          val numberOfYearsWithData = yearlyScores.size
          val finalCompositeScore = sumOfYearScores / numberOfYearsWithData


          // For displaying the normalized values of the best country, we need to average them over all years.
          // This ensures the displayed normalized values reflect the overall performance.
          val recordsForCountry = data.filter(_.country == country).filter(_.year.isDefined)
          val avgLE_country = recordsForCountry.flatMap(_.lifeExpectancy).headOption.map(l => recordsForCountry.flatMap(_.lifeExpectancy).sum / recordsForCountry.flatMap(_.lifeExpectancy).size)
          val avgCM_country = recordsForCountry.flatMap(_.childMortality).headOption.map(c => recordsForCountry.flatMap(_.childMortality).sum / recordsForCountry.flatMap(_.childMortality).size)
          val avgSE_country = recordsForCountry.flatMap(_.schoolEnrollment).headOption.map(s => recordsForCountry.flatMap(_.schoolEnrollment).sum / recordsForCountry.flatMap(_.schoolEnrollment).size)
          val avgHCI_country = recordsForCountry.flatMap(_.healthcareCapacityIndex).headOption.map(h => recordsForCountry.flatMap(_.healthcareCapacityIndex).sum / recordsForCountry.flatMap(_.healthcareCapacityIndex).size)
          val avgHDR_country = recordsForCountry.flatMap(_.healthDevelopmentRatio).headOption.map(r => recordsForCountry.flatMap(_.healthDevelopmentRatio).sum / recordsForCountry.flatMap(_.healthDevelopmentRatio).size)




          val nLE_overall = normalizeOption(avgLE_country, minMaxLE._1, minMaxLE._2, PositiveIndicator)
          val nCM_overall = normalizeOption(avgCM_country, minMaxCM._1, minMaxCM._2, NegativeIndicator)
          val nSE_overall = normalizeOption(avgSE_country, minMaxSE._1, minMaxSE._2, PositiveIndicator)
          val nHCI_overall = normalizeOption(avgHCI_country, minMaxHCI._1, minMaxHCI._2, PositiveIndicator)
          val nHDR_overall = normalizeOption(avgHDR_country, minMaxHDR._1, minMaxHDR._2, PositiveIndicator)


          Some((country, finalCompositeScore, (nLE_overall, nCM_overall, nSE_overall, nHCI_overall, nHDR_overall)))
        else
          None // Country has no years with valid indicator data
      }
      .toList
      .sortBy(-_._2) // Sort by the final composite score in descending order


    if finalCountryScores.nonEmpty then
      val bestCountryData = finalCountryScores.head
      val countryName = bestCountryData._1
      val compositeScore = bestCountryData._2
      val (nLE, nCM, nSE, nHCI, nHDR) = bestCountryData._3


      println(f"Q2: Best Health & Education (Normalized): $countryName with average score $compositeScore%.4f")
      println(f"    Normalized Values (based on overall country averages):")
      println(f"        Life Expectancy: ${nLE.map(v => f"$v%.4f").getOrElse("N/A")}")
      println(f"        Child Mortality: ${nCM.map(v => f"$v%.4f").getOrElse("N/A")}")
      println(f"        School Enrollment: ${nSE.map(v => f"$v%.4f").getOrElse("N/A")}")
      println(f"        Healthcare Capacity Index: ${nHCI.map(v => f"$v%.4f").getOrElse("N/A")}")
      println(f"        Health Development Ratio: ${nHDR.map(v => f"$v%.4f").getOrElse("N/A")}")


    else
      println("\nQ2: No composite scores calculated. This could be due to missing data for all indicators across all countries or years.")


  def analyzeForestAreaLossQ3(): Unit =
    val forestLoss = data
      .filter(r => r.year.contains(2000) || r.year.contains(2020))
      .groupBy(_.country)
      .collect {
        case (country, records) =>
          val area2000 = records.find(_.year.contains(2000)).flatMap(_.forestArea)
          val area2020 = records.find(_.year.contains(2020)).flatMap(_.forestArea)
          (area2000, area2020) match
            case (Some(a0), Some(a1)) => Some((country, a0 - a1))
            case _ => None
      }
      .flatten


    forestLoss.maxByOption(_._2) match
      case Some((country, loss)) =>
        println(f"Q3: Highest Forest Loss: $country with $loss%.2f%% loss")
      case None =>
        println("Q3: Could not determine forest loss due to missing data or no valid countries.")
