package pl.belicki.modbus.models.function

import pl.belicki.modbus.models.DataAccess

import java.nio.ByteBuffer

object ReadHoldingRegisters extends ModbusFunction(0x03) with ReadRegisters {

  case class Request(
      address: Int,
      quantity: Int
  ) extends super.Request {
    override def size: Int = ReadAddressQuantity.requestSize

    override def encode(byteBuffer: ByteBuffer): Either[String, ByteBuffer] = encodeRequest(byteBuffer, this)
  }

  override type REQ = Request

  override def toRequest(address: Int, quantity: Int): Request = Request(address, quantity)

  override protected def getAddress(request: Request): Int = request.address

  override protected def getQuantity(request: Request): Int = request.quantity

  case class Response(
      registers: Array[Byte]
  ) extends super.Response {
    override def size: Int = registers.length + java.lang.Byte.BYTES

    override def encode(byteBuffer: ByteBuffer): Either[String, ByteBuffer] = for {
      _ <- validateResponse(this)
    } yield {
      byteBuffer.put(registers.length.toByte)
      byteBuffer.put(registers)
    }

    override def equals(obj: Any): Boolean = obj match {
      case response: Response => registers sameElements response.registers
      case _                  => false
    }
  }

  override type RES = Response

  override def toResponse(bytes: Array[Byte]): Response = Response(bytes)

  override def getByteCount(res: Response): Int = res.registers.length

  override def dataAccess: DataAccess = DataAccess.HOLDING_REGISTERS
}
