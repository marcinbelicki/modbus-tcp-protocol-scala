package pl.belicki.modbus.models.function

import pl.belicki.modbus.models.{DataAccess, ExceptionCode}
import pl.belicki.modbus.models.validator.RangeValidator

import java.nio.ByteBuffer

object WriteMultipleCoils extends ModbusFunction(0x0f) {

  case class Request(
      address: Int,
      quantity: Int,
      value: Array[Byte]
  ) extends super.Request {
    override lazy val size: Int = java.lang.Short.BYTES * 2 + java.lang.Byte.BYTES + value.length

    override def encode(byteBuffer: ByteBuffer): Either[String, ByteBuffer] =
      for {
        _ <- validateRequest(this)
      } yield {
        byteBuffer.putShort(address.toShort)
        byteBuffer.putShort(quantity.toShort)
        byteBuffer.put(value.length.toByte)
        byteBuffer.put(value)
      }

    override def equals(obj: Any): Boolean = obj match {
      case that: Request => address == that.address && quantity == that.quantity && value.sameElements(that.value)
      case _             => false
    }
  }

  type REQ = Request

  private object Initial extends RequestDecodeState {
    override def decode(byteBuffer: ByteBuffer): Either[ModbusError, RequestDecodeState] = {
      if (byteBuffer.remaining() < 5) return ExceptionCode.ILLEGAL_DATA_VALUE

      val address   = java.lang.Short.toUnsignedInt(byteBuffer.getShort)
      val quantity  = java.lang.Short.toUnsignedInt(byteBuffer.getShort)
      val byteCount = java.lang.Byte.toUnsignedInt(byteBuffer.get())

      if (!QuantityValidator.validateBool(quantity)) return ExceptionCode.ILLEGAL_DATA_VALUE
      if (!validateByteCount(byteCount, quantity)) return ExceptionCode.ILLEGAL_DATA_VALUE

      Right(ReadingValue(address, quantity, byteCount))

    }

    override def toReq: Either[ModbusError, Request] = ExceptionCode.ILLEGAL_DATA_VALUE
  }

  private case class ReadingValue(address: Int, quantity: Int, byteCount: Int) extends RequestDecodeState {

    override def decode(byteBuffer: ByteBuffer): Either[ModbusError, RequestDecodeState] = {
      if (byteBuffer.remaining() != byteCount) return ExceptionCode.ILLEGAL_DATA_VALUE

      val value = new Array[Byte](byteCount)
      byteBuffer.get(value)

      Right(RequestFinalState(Request(address, quantity, value)))
    }

    override def toReq: Either[ModbusError, Request] = ExceptionCode.ILLEGAL_DATA_VALUE
  }

  override def initialRequestDecodeState: RequestDecodeState = Initial

  def validateByteCount(byteCount: Int, quantity: Int): Boolean = {
    lazy val fullBytes = quantity / 8

    val expectedByteCount = quantity % 8 match {
      case 0 => fullBytes
      case _ => fullBytes + 1
    }

    expectedByteCount == byteCount
  }

  object QuantityValidator extends RangeValidator(0x0001, 0x07b0, "quantity")
  object AddressValidator extends RangeValidator(0x0000, 0xffff, "address")

  override def validateRequest(request: Request): Either[String, Request] = for {
    _ <- Either.cond(
      validateByteCount(request.value.length, request.quantity),
      (),
      s"The length of the value: ${request.value.length} must correspond with the quantity: ${request.quantity}."
    )
    _ <- QuantityValidator.validate(request.quantity)
    _ <- AddressValidator.validate(request.address)
  } yield request

  case class Response(
      address: Int,
      quantity: Int
  ) extends super.Response {
    override val size: Int = Response.size

    override def encode(byteBuffer: ByteBuffer): Either[String, ByteBuffer] =
      for {
        _ <- validateResponse(this)
      } yield {
        byteBuffer.putShort(address.toShort)
        byteBuffer.putShort(quantity.toShort)
      }
  }

  object Response {
    val size: Int = java.lang.Short.BYTES * 2
  }

  private object InitialResponseDecodeState extends ResponseDecodeState {
    override def decode(byteBuffer: ByteBuffer): Either[String, ResponseDecodeState] = {
      if (byteBuffer.remaining() != Response.size) return Left(s"The remaining bytes: ${byteBuffer.remaining()} must be equal to ${Response.size}")
      val address, quantity = java.lang.Short.toUnsignedInt(byteBuffer.getShort)

      Right(ResponseFinalState(Response(address, quantity)))
    }

    override def toRes: Either[String, Response] = Left("Can't convert initial state into Response")
  }

  override type RES = Response

  override def initialResponseDecodeState: ResponseDecodeState = InitialResponseDecodeState

  override def validateResponse(response: Response): Either[String, Response] = for {
    _ <- AddressValidator.validate(response.address)
    _ <- QuantityValidator.validate(response.quantity)
  } yield response

  override def dataAccess: DataAccess = DataAccess.COILS
}
