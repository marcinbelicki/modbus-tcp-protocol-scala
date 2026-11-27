package pl.belicki.modbus.communication

import org.apache.pekko.actor.Actor.emptyBehavior
import org.apache.pekko.actor.{Actor, ActorLogging, ActorRef, DiagnosticActorLogging, Props, Status}
import org.apache.pekko.event.Logging.MDC
import org.apache.pekko.pattern.StatusReply.{Ack, Error}
import pl.belicki.modbus.communication.ModbusMasterDevice.{AddUnit, StartConstruction, StartListening}
import pl.belicki.modbus.communication.diagnostic.MDCs
import pl.belicki.modbus.communication.msg.WithRemote
import pl.belicki.modbus.communication.util.ByteStringUtils.{ByteStringHelper, MessageToByteString}
import pl.belicki.modbus.models.{ExceptionCode, ModbusTCPADU}
import pl.belicki.modbus.models.function.{ModbusError, ModbusFunction}
import pl.belicki.modbus.models.function.decoder.ModbusRequestDecoder

import java.net.{InetAddress, InetSocketAddress}

class ModbusMasterDevice extends Actor with DiagnosticActorLogging with MessageToByteString {

  override def mdc(currentMessage: Any): MDC =
    WithRemote.mdc(currentMessage)

  class ModbusUnit(unitId: Byte) extends Actor with DiagnosticActorLogging {

    override def mdc(currentMessage: Any): MDC =
      ModbusMasterDevice.this.mdc(currentMessage) + ("unitId" -> f"U:$unitId%02X")


    override def receive: Receive =

      def
  }

  override def receive: Receive = {
    case StartConstruction =>
      context.become(constructing(Map.empty))
      sender() ! Ack
    case StartListening =>
      context.become(listening(Map.empty))
      sender() ! Ack
  }

  def constructing(units: Map[Byte, ActorRef]): Receive = {
    case AddUnit(unitId) =>
      val newUnits = units.updatedWith(unitId) {
        case Some(actorRef) =>
          log.warning(s"Actor: $actorRef of unitId: $unitId already exists.")
          sender() ! Error(s"Actor: $actorRef of unitId: $unitId already exists.")
          Some(actorRef)
        case None =>
          log.info(s"Creating a new unit with id $unitId")
          val newUnit = context.actorOf(Props(new ModbusUnit(unitId)))
          sender() ! newUnit
          Some(newUnit)
      }
      context.become(constructing(newUnits))
    case StartListening =>
      listening(units)
  }

  def listening(units: Map[Byte, ActorRef]): Receive = {
    case adu @ WithRemote(_, ModbusTCPADU(header, request: ModbusFunction#Request)) =>
      units.get(header.unitIdentifier) match {
        case Some(unit) =>
          unit forward adu
        case None =>
          log.warning(s"No unit of id: ${header.unitIdentifier} was found.")
          sender() ! WriteOrClose(ModbusTCPADU(header, request.function.noUnitError))
      }
  }
}

object ModbusMasterDevice {
  case class AddUnit(unitId: Byte)
  case object StartConstruction
  case object StartListening

  object ModbusUnit {

  }
}
