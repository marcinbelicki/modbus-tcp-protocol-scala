package pl.belicki.modbus.communication

import org.apache.pekko.actor.{ActorRef, ActorSystem, Props}
import org.apache.pekko.pattern.StatusReply.Ack
import org.apache.pekko.testkit.{ImplicitSender, TestKit}
import org.scalatest.wordspec.AnyWordSpecLike
import pl.belicki.modbus.communication.ModbusMasterDevice.{AddUnit, StartConstruction}

class ModbusMasterDeviceTest extends TestKit(ActorSystem("ModbusMasterDeviceTest")) with AnyWordSpecLike with ImplicitSender {

  "ModbusMasterDevice" must {
    "be properly constructed" in {
      val modbusMasterDevice = system.actorOf(Props[ModbusMasterDevice])
      modbusMasterDevice ! StartConstruction
      expectMsg(Ack)

      modbusMasterDevice ! AddUnit(0x01)
      val unit = expectMsgType[ActorRef]
      println(unit)
    }
  }
}
