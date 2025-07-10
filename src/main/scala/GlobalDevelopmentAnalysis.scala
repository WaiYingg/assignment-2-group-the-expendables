import com.opencsv.CSVReader
import java.io.{File, FileReader}
import scala.collection.JavaConverters._
import scala.collection.mutable.{ListBuffer, Map => MutableMap}
import scala.util.{Try, Using, Success, Failure}
import GlobalDevelopmentAnalysis._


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

