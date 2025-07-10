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


  // Class members to store raw records and processed headers for reusability
  private var allRawRecords: Option[List[Array[String]]] = None
  private var cachedHeaders: Option[Array[String]] = None


  // loadCsv method now populates allRawRecords for reuse
  // Returns Try[Unit] to indicate success or failure of loading
  private def loadCsv(): Try[Unit] =
    Using(new CSVReader(new FileReader(new File(filePath)))) { reader =>
      val rows = reader.readAll().asScala.toList
      if rows.isEmpty then
        throw new IllegalArgumentException(s"CSV file at $filePath is empty or contains no data rows.")
      allRawRecords = Some(rows) // Store all raw rows in the class member
      Success(())
    } match {
      case Success(_) => Success(())
      case Failure(ex) => Failure(ex)
    }


  def readCSV(): Option[List[DevIndicator]] =
    // If raw records are not already loaded, load them
    if allRawRecords.isEmpty then
      loadCsv() match
        case Failure(ex) =>
          println("An error occurred during CSV file loading: " + ex.getMessage)
          return None // Return None if loading failed
        case Success(_) => () // Loading succeeded, proceed


    // Get the allRawRecords (guaranteed to be Some due to the check above)
    val allRows = allRawRecords.get


    // Extract and trim header if not already cached
    val header = cachedHeaders match
      case Some(h) => h
      case None =>
        val h = allRows.head.map(_.trim)
        cachedHeaders = Some(h)
        h


    val dataRowsWithoutHeader = allRows.tail // These are the raw data rows after the header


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
      println(s"Missing required CSV headers: ${missingHeaders.mkString(", ")}")
      return None // Return None if headers are missing


    val dataBuffer = ListBuffer.empty[DevIndicator]


    val totalRowsToDrop = 1010 // As per original logic


    // Apply the dropping of rows here from dataRowsWithoutHeader
    val actualDataRowsToProcess = if dataRowsWithoutHeader.size > totalRowsToDrop then dataRowsWithoutHeader.drop(totalRowsToDrop) else List.empty[Array[String]]


    actualDataRowsToProcess.foreach { colsArray =>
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
          () // Skip row if year is not defined
    }
    Some(dataBuffer.toList)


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

