package pl.belicki.modbus.models.function

import pl.belicki.modbus.models.{DataAccess, ExceptionCode}
import pl.belicki.modbus.models.validator.RangeValidator

import java.nio.ByteBuffer

object ReadWriteMultipleRegisters extends ModbusFunction(0x17) {

  case class Request(
      readAddress: Int,
      readQuantity: Int,
      writeAddress: Int,
      writeValue: Array[Byte]
  ) extends super.Request {

    override lazy val size: Int = java.lang.Short.BYTES * 4 + java.lang.Byte.BYTES + writeValue.length

    override def encode(byteBuffer: ByteBuffer): Either[String, ByteBuffer] =
      for {
        _ <- validateRequest(this)
      } yield {
        byteBuffer.putShort(readAddress.toShort)
        byteBuffer.putShort(readQuantity.toShort)
        byteBuffer.putShort(writeAddress.toShort)
        byteBuffer.putShort((writeValue.length / 2).toShort)
        byteBuffer.put(writeValue.length.toByte)
        byteBuffer.put(writeValue)
      }

    override def equals(obj: Any): Boolean = obj match {
      case that: Request => readAddress == that.readAddress && readQuantity == that.readQuantity && writeAddress == that.writeAddress &&
        writeValue.sameElements(that.writeValue)
      case _ => false
    }
  }

  object Request {}

  type REQ = Request

  private object Initial extends RequestDecodeState {
    override def decode(byteBuffer: ByteBuffer): Either[ModbusError, RequestDecodeState] = {
      if (byteBuffer.remaining() < 9) return ExceptionCode.ILLEGAL_DATA_VALUE

      val readAddress  = java.lang.Short.toUnsignedInt(byteBuffer.getShort)
      val readQuantity = java.lang.Short.toUnsignedInt(byteBuffer.getShort)
      if (!ReadQuantityValidator.validateBool(readQuantity)) return ExceptionCode.ILLEGAL_DATA_VALUE

      val writeAddress  = java.lang.Short.toUnsignedInt(byteBuffer.getShort)
      val writeQuantity = java.lang.Short.toUnsignedInt(byteBuffer.getShort)
      if (!WriteQuantityValidator.validateBool(writeQuantity)) return ExceptionCode.ILLEGAL_DATA_VALUE

      val byteCount = java.lang.Byte.toUnsignedInt(byteBuffer.get())
      if (!validateByteCount(byteCount, writeQuantity)) return ExceptionCode.ILLEGAL_DATA_VALUE

      Right(ReadBytes(byteCount, readAddress, readQuantity, writeAddress))
    }

    override def toReq: Either[ModbusError, Request] = ExceptionCode.ILLEGAL_DATA_VALUE
  }

  private case class ReadBytes(byteCount: Int, readAddress: Int, readQuantity: Int, writeAddress: Int) extends RequestDecodeState {
    override def decode(byteBuffer: ByteBuffer): Either[ModbusError, RequestDecodeState] = {
      val writeValue = new Array[Byte](byteCount)
      byteBuffer.get(writeValue)

      Right(RequestFinalState(Request(readAddress, readQuantity, writeAddress, writeValue)))
    }

    override def toReq: Either[ModbusError, Request] = ExceptionCode.ILLEGAL_DATA_VALUE
  }

  override def initialRequestDecodeState: RequestDecodeState = Initial

  def validateByteCount(byteCount: Int, quantity: Int): Boolean = byteCount == quantity * 2

  object ReadAddressValidator extends RangeValidator(0x0000, 0xffff, "read address")
  object ReadQuantityValidator extends RangeValidator(0x0001, 0x007d, "read quantity")
  object WriteAddressValidator extends RangeValidator(0x0000, 0xffff, "write address")
  object WriteQuantityValidator extends RangeValidator(0x0001, 0x0079, "write quantity")

  override def validateRequest(request: Request): Either[String, Request] =
    for {
      _ <- ReadAddressValidator.validate(request.readAddress)
      _ <- ReadQuantityValidator.validate(request.readQuantity)
      _ <- WriteAddressValidator.validate(request.writeAddress)
      _ <- Either.cond(request.writeValue.length % 2 == 0, (), s"The length of the write value: ${request.writeValue.length} must be even number")
      _ <- WriteQuantityValidator.validate(request.writeValue.length / 2)
    } yield request

  object RegistersValueLengthValidator extends RangeValidator(0x00, 0xff, "registers value length")

  case class Response(
      registersValue: Array[Byte]
  ) extends super.Response {
    override lazy val size: Int = registersValue.length + java.lang.Byte.BYTES

    override def encode(byteBuffer: ByteBuffer): Either[String, ByteBuffer] =
      for {
        _ <- validateResponse(this)
      } yield {
        byteBuffer.put(registersValue.length.toByte)
        byteBuffer.put(registersValue)
      }

    override def equals(obj: Any): Boolean = obj match {
      case that: Response => registersValue sameElements that.registersValue
      case _ => false
    }
  }

  override type RES = Response

  private object InitialDecodeResponse extends ResponseDecodeState {
    override def decode(byteBuffer: ByteBuffer): Either[String, ResponseDecodeState] = {
      if (byteBuffer.remaining() < 2) return Left("The byte buffer must contain at least 2 bytes.")

      val registersValueLength = java.lang.Byte.toUnsignedInt(byteBuffer.get)

      for {
        _ <- validateRegistersValueEvenLength(registersValueLength)
        _ <- Either.cond(
          byteBuffer.remaining() == registersValueLength,
          (),
          s"The number of bytes remaining: ${byteBuffer.remaining()} must be equal to registersValueLength: $registersValueLength"
        )
        registersValue = new Array[Byte](registersValueLength)

      } yield {
        byteBuffer.get(registersValue)
        ResponseFinalState(Response(registersValue))
      }
    }

    override def toRes: Either[String, Response] = Left("Can't convert initial state into Response")

  }

  override def initialResponseDecodeState: ResponseDecodeState = InitialDecodeResponse

  override def validateResponse(response: Response): Either[String, Response] = {
    for {
      _ <- validateRegistersValueEvenLength(response.registersValue.length)
      _ <- RegistersValueLengthValidator.validate(response.registersValue.length)
    } yield response
  }

  private def validateRegistersValueEvenLength(length: Int) = {
    Either.cond(
      length % 2 == 0,
      (),
      s"The length of the registersValue: $length must be an even number."
    )
  }

  override def dataAccess: DataAccess = DataAccess.HOLDING_REGISTERS
}
