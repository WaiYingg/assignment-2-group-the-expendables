import com.opencsv.CSVReader
import java.io.{File, FileReader, FileNotFoundException}
import scala.collection.JavaConverters._
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.Map
import scala.io.Source
import scala.util.{Try, Using, Success, Failure}
import scala.math.Numeric
import GlobalDevelopmentAnalysis._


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

class CSVProcessor(filePath: String) {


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

  def readCSV(): Option[List[DevIndicator]] = {
    try {
      /* Reference:
       * Title: Lecture 1 source code
       * Author: Chin, T.M
       * Date: 09 Jul 2024
       */
      val reader = new CSVReader(new FileReader(new File(filePath)))
      val rows = reader.readAll().asScala.toArray

      val dataBuffer = ArrayBuffer.empty[DevIndicator]


      if (rows.isEmpty) {
        println(s"CSV file at $filePath is empty or contains no data rows.")
        reader.close()
        return Some(dataBuffer.toList)
      }

      val header = rows.head.map(_.trim)

      val indices = Map(
        "year" -> header.indexOf("Year"),
        "country" -> header.indexOf("Country Name"),
        "lifeExpectancy" -> header.indexOf("Life expectancy at birth, total (years)"),
        "childMortality" -> header.indexOf("Mortality rate, under-5 (per 1,000 live births)"),
        "schoolEnrollment" -> header.indexOf("School enrollment, primary (% net)"),
        "hospitalBeds" -> header.indexOf("Hospital beds (per 1,000 people)"),
        "physicians" -> header.indexOf("Physicians (per 1,000 people)"),
        "forestArea" -> header.indexOf("Forest area (% of land area)")
      )


      val missingHeaders = indices.filter { case (_, index) => index == -1 }.keys
      if (missingHeaders.nonEmpty) {
        throw new IllegalArgumentException(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}")
      }


      for (i <- 1 until rows.size) {
        val cols = rows(i).map(_.trim)

        def getValue(index: Int): String =
          if (index >= 0 && index < cols.length && cols(index).nonEmpty) cols(index) else ""


        val year = Try(getValue(indices("year")).toInt).getOrElse(0)
        val country = getValue(indices("country"))
        val lifeExpectancy = Try(getValue(indices("lifeExpectancy")).toDouble).toOption
        val childMortality = Try(getValue(indices("childMortality")).toDouble).toOption
        val schoolEnrollment = Try(getValue(indices("schoolEnrollment")).toDouble).toOption
        val hospitalBeds = Try(getValue(indices("hospitalBeds")).toDouble).toOption
        val physicians = Try(getValue(indices("physicians")).toDouble).toOption
        val forestArea = Try(getValue(indices("forestArea")).toDouble).toOption


        if (!excludeRegions.contains(country) && country.nonEmpty && year > 0) {
          dataBuffer += DevIndicator(
            year,
            country,
            lifeExpectancy,
            childMortality,
            schoolEnrollment,
            hospitalBeds,
            physicians,
            forestArea
          )
        }
      }
      reader.close()
      Some(dataBuffer.toList)
    } catch {
      case _: FileNotFoundException =>
        println(s"File not found at: $filePath")
        None
      case ex: Exception =>
        println("An exception occurred during CSV processing: " + ex.getMessage)
        None
    }
  }
}


object GlobalDevelopmentAnalysis {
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

    val path = "C:\\Users\\waiyi\\OneDrive\\Documents\\GitHub\\Assigment2\\src\\main\\resources\\Global_Development_Indicators_2000_2020.csv"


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


class GlobalDevelopmentAnalysisService(data: Seq[DevIndicator]) {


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
    val countryData = data

    if (countryData.isEmpty) {
      println("Q2: No valid country data found for analysis after filtering. Cannot compute composite scores.")
      return
    }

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
        val avgLE = records.map(_.lifeExpectancy.get).sum / records.size.toDouble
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
        val nCM = 1 - normalize(avgCM, minMaxCM_avg._1, minMaxCM_avg._2)
        val nSE = normalize(avgSE, minMaxSE_avg._1, minMaxSE_avg._2)
        val nHB = normalize(avgHB, minMaxHB_avg._1, minMaxHB_avg._2)
        val nPH = normalize(avgPH, minMaxPH_avg._1, minMaxPH_avg._2)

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
    val forestLoss = data
      .filter(r => (r.year == 2000 || r.year == 2020))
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
        println("Q3: Could not determine forest loss due to missing data or no valid countries after filtering.")
    }
  }
}

