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

