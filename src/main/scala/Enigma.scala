import Audio.{AudioSynth, WaveGen}

import math._
import util._
import org.jline.terminal.TerminalBuilder
import scala.annotation.tailrec


/**
 * Implements a basic Enigma machine
 * 
 * Structure is per Genrmal milspec machines:
 *   1. Plugboard
 *   2. 3 x cipher wheel rotors
 *   3. Reflector UKM, fixed (does not rotate) but does reverse output of forward 
 *     pass back through wheels and plugboard in revese order
 * 
 * Coding of thee available wheels and reflectors taken from documentation of the real enigma
 * 
 * Notes:
 *   Initially issued with rotors, 1, 2, 3 but later this was increaded to 5 (so 3 picked from 5)
 *   Plugboard initially issued with 6 substituion wires, later increased to 10
 *  
 * Todo:
 *   Missing - input 'plugboard'
 *   Allow wheel slot selection (hardcoded for now)
 *   Allow initial wheel rotor orientations (starts in 000 for now)
 *   Only last wheel rotates, this should move following rotors on for each full rotation, needs adding
 */
object Enigma {
  import AnsiUtils._
  import Utils._
  val debugEnabled = false
  val version = "0.1"

  val defaultSampleRate = 44100
  val defaultBitDepth = 8

  def main(args: Array[String]): Unit =
    run()
  
  def run(): Unit = {
    // Put the terminal in raw char by char mode
    val terminal = TerminalBuilder.terminal()
    terminal.enterRawMode()
    val reader = terminal.reader()
    clrScr()

    print(GREEN)

    AudioSynth.withAudioSynth(defaultSampleRate, defaultBitDepth) { audioSynth =>
      import audioSynth._
    
      // output in an old slow char printer mode with sound  
      def termPrint(msg: String, mute: Boolean = false, delay: Int = 50): Unit = {
        msg.foreach { c =>
          print(c)
          if (!mute)
            audioSynth.blip(800, 400, 1, 32)
          Thread.sleep(max(delay-32, 10))
        }
      }
    
      termPrint("Welcome to Engigma " + version + "\n\n")
      termPrint("Use space key to separate words as normal. Use [ to reset the wheels")

      // fixed wheel selection, for now
      val cw1 = CipherWheel1
      val cw2 = CipherWheel2
      val cw3 = CipherWheel3
      val cwSet = CipherWheels(
        Seq( // the selected wheelset
          CipherWheelAndPos(cw1, 0),
          CipherWheelAndPos(cw2, 0),
          CipherWheelAndPos(cw3, 0)
        ),
        CipherWheelUkmA, // the reflector
        (msg: String) => termPrint(msg)
      )

      @tailrec
      def readKey(): Int = reader.read() match {
        case p if p == 27 =>
          println("Exiting on " + p)
          System.exit(0)
          0
        case p if (p == ' ' || p == '[') =>
          p.toChar
        case p if (p >= 'a' && p <= 'z') || (p >= 'A' && p <= 'Z') =>
          p.toChar.toUpper
        case _ => readKey()
      }

      var msg = ""
      // loop until exit detected, encrypt each key as it is typed
      while(true) {
        val k = readKey()
        if (k == '[') {
          println("Resetting wheels and cipher message")
          cwSet.reset()
          msg = ""
          Thread.sleep(2000)
          clrScr()
          println("Reset")
        } else if (k == ' ')
          msg = msg + " "
        else {
          println(GREEN + k.toChar + WHITE)
          val n = toNum(k)
          val c = fromNum(cwSet.enc(n))
          msg = msg + c.toChar
          print(GREEN)
          termPrint("" + k.toChar + s" ($k, $n)")
          print(WHITE)
          termPrint(" -> ")
          print(RED + BOLD)
          termPrint("" + c.toChar + s" ($c)" + "\n")
          print(BOLDR)
          cwSet.showWheels()
          termPrint(s"Cipher Message: $msg\n")
          termPrint("$> ")
        }
      }
    }
  }

  def debug(msg: String) = if(debugEnabled) {
    print(CYAN)
    println(dim(msg))
    print(WHITE)
  }
}

object Utils {
  def toNum(k: Int) = {
    require(k >= 'A' && k <= 'Z')
    k - 'A'.toInt
  }
  def fromNum(n: Int) = {
    require(n < 26)
    n + 'A'.toInt
  }

  // a simple wrapping always 0 or positive mod function (won't go negative)
  def mod(x: Int, p: Int) = (x % p) match {
    case a if a >= 0 => a
    case b => b + p
  }
}

object AnsiUtils {
  // https://gist.github.com/fnky/458719343aabd01cfb17a3a4f7296797
  def clrScr() = print("\u001b[2J")
  
  val WHITE = "\u001b[37m"
  val CYAN = "\u001b[36m"
  val RED = "\u001b[31m"
  val GREEN = "\u001b[32m"
  val PURPLE = "\u001B[35m"

  val DIM = "\u001b[2m" 
  val DIMR = "\u001b[22m"
  val BOLD = "\u001b[1m"
  val BOLDR = "\u001b[22m" 
  def dim(m: String) = DIM + m + DIMR
}

case class CipherWheels(cws: Seq[CipherWheelAndPos], ukm: CipherWheel, termPrint: String => Unit) {
  import Enigma._
  import Utils._
  import AnsiUtils._
  private var curCws = scala.collection.mutable.Seq() ++ cws

  print(GREEN)
  termPrint("Cipher wheels, initally set as :\n")
  showWheels()
  //termprint(cws.zipWithIndex.map((cw, idx) => s"idx: $idx, $cw").mkString("\n") + "\n")
  def enc(p: Int): Int = {
    // forward pass
    val f = curCws.foldLeft(p){ (c, cwp) => 
      cwp.fwd(c)
    }
    val r = ukm.fwd(f) // reflector (UKM)
    debug(s"UKW reflector: input: $f, output: $r")
    // backward pass
    val b = curCws.foldRight(r){ (cwp, c) => 
      cwp.bck(c)
    }
    inc()
    b
  }

  def inc() = {
    curCws.zipWithIndex.foldRight(true)((cwIdx, r) => {
      if (r) {
        val lp = cwIdx._1.pos
        val np = cwIdx._1.inc
        curCws(cwIdx._2) = np
        lp - np.pos > 0
      }
      else false
    })
  }
  def showWheels() = {
    print(PURPLE + DIM)
    val msg = curCws.zipWithIndex.map((cw, i) => s"$i: $cw").mkString("\n") + "\n"
    debug(msg)
    print(WHITE + DIMR)
  }
  def reset() = curCws = curCws.map(_.reset)
}

case class CipherWheelAndPos(cw: CipherWheel, pos: Int) {
  import Enigma._
  import Utils._
  val wheelSize = 26

  // not this only rotates the last wheel and does not propogate to the others, todo - fixme  
  def inc: CipherWheelAndPos =
    this.copy(cw, (pos + 1) % wheelSize)
  
  def reset: CipherWheelAndPos =
    this.copy(cw, 0)
  
  def fwd(p: Int) =
    mod(cw.fwd(mod(p+pos, wheelSize)) - pos, wheelSize)

  def bck(p: Int) =
    mod(cw.bck(mod(p+pos, wheelSize)) - pos, wheelSize)

  override def toString() = {
    s"Wheel: ${cw.name} at pos: $pos"
  }
}

trait CipherWheel {
  def name: String
  def fwd(p: Int): Int // forward pass through wheels before reflection
  def bck(p: Int): Int // backwards pass through wheels after reflection
}

trait ShiftWheel {
  val shift: Int // the wheel shift offset
  def fwd(p: Int): Int = p+shift
  def bck(p: Int): Int = p-shift
}

object CipherWheelTest1 extends CipherWheel with ShiftWheel {
  val name = "test forward shift wheel"
  val shift = 1
}

object CipherWheelTest2 extends CipherWheel with ShiftWheel {
  val name = "test backward shift wheel"
  val shift = -1
}

trait CipherWheelRing extends CipherWheel {
  import Enigma._
  import Utils._
  lazy val lookup: String

  require(lookup.length == 26)
  require(lookup.toSet.size == 26)

  def fwd(p: Int) = {
    val c = lookup(p)
    val n = toNum(c)
    debug(s"fwd: p: $p, c: $c, n: $n")
    n
  }

  def bck(p: Int) = {
    val c = fromNum(p)
    val n = lookup.indexOf(c)
    debug(s"bck: p: $p, c: ${c.toChar}, n: $n")
    n
  }
}

// https://www.cryptomuseum.com/crypto/enigma/wiring.htm#14
// These are from:
//   Enigma I
//   Service Enigma
//   German Army and Air Force (Wehrmacht, Luftwaffe)
// Note: for mil enigma the eentry disc (Eintrittswalze (ETW))
//   this is 1:1 direct from plugboard to 1st rotor disc    
object CipherWheel1 extends CipherWheelRing {
  val name = "Enigma wheel 1"
  lazy val lookup = "EKMFLGDQVZNTOWYHXUSPAIBRCJ"
}
object CipherWheel2 extends CipherWheelRing {
  val name = "Enigma wheel 2"
  lazy val lookup = "AJDKSIRUXBLHWTMCQGZNPYFVOE"
}
object CipherWheel3 extends CipherWheelRing {
  val name = "Enigma wheel 3"
  lazy val lookup = "BDFHJLCPRTXVZNYEIWGAKMUSQO"
}
// extra wheels issued
object CipherWheel4 extends CipherWheelRing {
  val name = "Enigma wheel 4"
  lazy val lookup = "ESOVPZJAYQUIRHXLNFTGKDCMWB"
}
object CipherWheel5 extends CipherWheelRing {
  val name = "Enigma wheel 5"
  lazy val lookup = "VZBRGITYUPSDNHLXAWMJQOFECK"
}
// Reflectors aka Umkehrwalze (UKW)
//   these never move or rotate
object CipherWheelUkmA extends CipherWheelRing {
  val name = "Enigma UKM A"
  lazy val lookup = "EJMZALYXVBWFCRQUONTSPIKHGD"
}
object CipherWheelUkmB extends CipherWheelRing {
  val name = "Enigma UKM B"
  lazy val lookup = "YRUHQSLDPXNGOKMIEBFZCWVJAT"
}
object CipherWheelUkmC extends CipherWheelRing {
  val name = "Enigma UKM C"
  lazy val lookup = "YRUHQSLDPXNGOKMIEBFZCWVJAT"
}
