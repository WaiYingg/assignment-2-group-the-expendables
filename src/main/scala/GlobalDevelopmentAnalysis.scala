import com.opencsv.CSVReader
import java.io.{File, FileReader}
import scala.collection.JavaConverters._
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.{Map => MutableMap}
import scala.util.{Try, Using, Success, Failure}
import GlobalDevelopmentAnalysis._


case class DevIndicator(
                         year: Int,
                         country: String,
                         lifeExpectancy: Option[Double],
                         childMortality: Option[Double],
                         schoolEnrollment: Option[Double],
                         healthcareCapacityIndex: Option[Double],
                         healthDevelopmentRatio: Option[Double],
                         forestArea: Option[Double]
                       )


trait Indicator {
  def normalize(value: Double, min: Double, max: Double): Double
}


case object PositiveIndicator extends Indicator {
  override def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else (value - min) / (max - min)
  }
}


case object NegativeIndicator extends Indicator {
  override def normalize(value: Double, min: Double, max: Double): Double = {
    if (max - min == 0) 0.0 else 1.0 - ((value - min) / (max - min))
  }
}


class CSVProcessor(filePath: String) {


  def readCSV(): Option[List[DevIndicator]] = {
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>
      val allRows = reader.readAll().asScala.toList


      if (allRows.isEmpty) {
        println(s"CSV file at $filePath is empty or contains no data rows.")
        return Some(List.empty[DevIndicator])
      }


      val header = allRows.head.map(_.trim)


      val indices: Map[String, Int] = Map(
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
      if (missingHeaders.nonEmpty) {
        throw new IllegalArgumentException(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}")
      }


      val dataBuilder = List.newBuilder[DevIndicator]

      val totalRowsToDrop = 1010

      allRows.drop(totalRowsToDrop).foreach { colsArray =>
        val cols = colsArray.map(_.trim)


        def getValue(index: Int): String =
          if (index >= 0 && index < cols.length && cols(index).nonEmpty) cols(index) else ""


        val country = getValue(indices("country"))


        if (country.nonEmpty) {
          val year = Try(getValue(indices("year")).toInt).getOrElse(0)


          if (year > 0) {
            val lifeExpectancy = Try(getValue(indices("lifeExpectancy")).toDouble).toOption
            val childMortality = Try(getValue(indices("childMortality")).toDouble).toOption
            val schoolEnrollment = Try(getValue(indices("schoolEnrollment")).toDouble).toOption
            val healthcareCapacityIndex = Try(getValue(indices("healthcareCapacityIndex")).toDouble).toOption
            val healthDevelopmentRatio = Try(getValue(indices("healthDevelopmentRatio")).toDouble).toOption
            val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption


            dataBuilder += DevIndicator(
              year,
              country,
              lifeExpectancy,
              childMortality,
              schoolEnrollment,
              healthcareCapacityIndex,
              healthDevelopmentRatio,
              forestArea
            )
          }
        }
      }
      dataBuilder.result() 
    } match {
      case Success(records) => Some(records)
      case Failure(ex) =>
        println(s"An error occurred during CSV file processing: ${ex.getMessage}")
        None
    }
  }
}


object GlobalDevelopmentAnalysis {


  def main(args: Array[String]): Unit = {
    val path = System.getProperty("user.dir") + File.separator + "src" + File.separator + "main" + File.separator + "resources" + File.separator + "Global_Development_Indicators_2000_2020.csv"


    val csvProcessor = new CSVProcessor(path)
    val dataOption = csvProcessor.readCSV()


    dataOption match {
      case Some(data) =>
        val analysisService = new GlobalDevelopmentAnalysisService(data)
        println("Starting Global Development Analysis:\n")
        analysisService.analyzeLifeExpectancyQ1()
        analysisService.analyzeHealthEducationQ2()
        analysisService.analyzeForestAreaLossQ3()
        println("\nAnalysis Complete.")
      case None =>
        println("Analysis could not proceed due to failure in reading CSV data. Check file path and format.")
    }
  }


  implicit class RichDoubleCollection(val self: Iterable[Double]) extends AnyVal {
    def minMaxOption: Option[(Double, Double)] = {
      if (self.isEmpty) None
      else {
        var minVal = Double.MaxValue
        var maxVal = Double.MinValue
        self.foreach { x =>
          if (x < minVal) minVal = x
          if (x > maxVal) maxVal = x
        }
        Some((minVal, maxVal))
      }
    }
  }
}


class GlobalDevelopmentAnalysisService(data: Seq[DevIndicator]) {


  def analyzeLifeExpectancyQ1(): Unit = {
    val lifeExpectancyData = data.filter(_.lifeExpectancy.isDefined)
    if (lifeExpectancyData.nonEmpty) {
      lifeExpectancyData.maxByOption(_.lifeExpectancy) match {
        case Some(bestLife) =>
          println(f"  Highest Life Expectancy:")
          println(f"    Country: ${bestLife.country}")
          println(f"    Year: ${bestLife.year}")
          // FIX: Apply formatting inside map for Option[Double]
          println(f"    Life Expectancy: ${bestLife.lifeExpectancy.map(v => f"$v%.2f").getOrElse("N/A")}")
        case None =>
          println("  No valid life expectancy data found after filtering.")
      }
    } else {
      println("  Could not determine highest life expectancy due to missing data or no valid countries.")
    }
  }


  def analyzeHealthEducationQ2(): Unit = {
    if (data.isEmpty) {
      println("  No valid country data found for analysis. Cannot compute composite scores.")
      println("---------------------------------------------------\n")
      return
    }


    val countryAverages: Map[String, (Option[Double], Option[Double], Option[Double], Option[Double], Option[Double])] = data
      .groupBy(_.country)
      .collect {
        case (country, records) =>
          val leValues = records.flatMap(_.lifeExpectancy)
          val cmValues = records.flatMap(_.childMortality)
          val seValues = records.flatMap(_.schoolEnrollment)
          val hciValues = records.flatMap(_.healthcareCapacityIndex)
          val hdrValues = records.flatMap(_.healthDevelopmentRatio)


        val avgLE = if (leValues.nonEmpty) Some(leValues.sum / leValues.size) else None
        val avgCM = if (cmValues.nonEmpty) Some(cmValues.sum / cmValues.size) else None
        val avgSE = if (seValues.nonEmpty) Some(seValues.sum / seValues.size) else None
        val avgHCI = if (hciValues.nonEmpty) Some(hciValues.sum / hciValues.size) else None
        val avgHDR = if (hdrValues.nonEmpty) Some(hdrValues.sum / hdrValues.size) else None


          (country, (avgLE, avgCM, avgSE, avgHCI, avgHDR))
      }


    if (countryAverages.isEmpty) {
      println("  No country averages computed. Cannot compute min/max for normalization.")
      println("---------------------------------------------------\n")
      return
    }


    val allLE_avg = countryAverages.values.flatMap(_._1)
    val allCM_avg = countryAverages.values.flatMap(_._2)
    val allSE_avg = countryAverages.values.flatMap(_._3)
    val allHCI_avg = countryAverages.values.flatMap(_._4)
    val allHDR_avg = countryAverages.values.flatMap(_._5)


    val minMaxLE_avg = if (allLE_avg.nonEmpty) allLE_avg.minMax else (0.0, 0.0)
    val minMaxCM_avg = if (allCM_avg.nonEmpty) allCM_avg.minMax else (0.0, 0.0)
    val minMaxSE_avg = if (allSE_avg.nonEmpty) allSE_avg.minMax else (0.0, 0.0)
    val minMaxHCI_avg = if (allHCI_avg.nonEmpty) allHCI_avg.minMax else (0.0, 0.0)
    val minMaxHDR_avg = if (allHDR_avg.nonEmpty) allHDR_avg.minMax else (0.0, 0.0)


    // --- MODIFIED normalizeOption function ---
    def normalizeOption(value: Option[Double], minVal: Double, maxVal: Double, indicatorType: Indicator): Option[Double] = {
      value.map { v =>
        indicatorType.normalize(v, minVal, maxVal)
      }
    }
    // --- END MODIFIED normalizeOption function ---


    val finalCountryScores = countryAverages
      .flatMap { case (country, (avgLE, avgCM, avgSE, avgHCI, avgHDR)) =>
        // --- MODIFIED CALLS TO normalizeOption ---
        val nLE = normalizeOption(avgLE, minMaxLE_avg._1, minMaxLE_avg._2, PositiveIndicator)
        val nCM = normalizeOption(avgCM, minMaxCM_avg._1, minMaxCM_avg._2, NegativeIndicator) // Child mortality is a negative indicator
        val nSE = normalizeOption(avgSE, minMaxSE_avg._1, minMaxSE_avg._2, PositiveIndicator)
        val nHCI = normalizeOption(avgHCI, minMaxHCI_avg._1, minMaxHCI_avg._2, PositiveIndicator)
        val nHDR = normalizeOption(avgHDR, minMaxHDR_avg._1, minMaxHDR_avg._2, PositiveIndicator)
        // --- END MODIFIED CALLS ---


        val compositeScore = for {
          le <- nLE
          cm <- nCM
          se <- nSE
          hci <- nHCI
          hdr <- nHDR
        } yield le + cm + se + hci + hdr


        compositeScore.map(score => (country, score))
      }
      .toList
      .sortBy(-_._2)


    if (finalCountryScores.nonEmpty) {
      val bestCountry = finalCountryScores.head
      println(f"Q2: Best Health & Education (Normalized): ${bestCountry._1} with average score ${bestCountry._2}%.4f")
    } else {
      println("\nQ2: No composite scores calculated. This could be due to missing data for all indicators across all countries.")
    }
  }


  def analyzeForestAreaLossQ3(): Unit = {
    val forestLoss = data
      .filter(r => (r.year == 2000 || r.year == 2020))
      .groupBy(_.country)
      .collect {
        case (country, records) =>
          val area2000 = records.find(.year == 2000).flatMap(.forestArea)
        val area2020 = records.find(.year == 2020).flatMap(.forestArea)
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
        println("Q3: Could not determine forest loss due to missing data or no valid countries.")
    }
  }
}
