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

