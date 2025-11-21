package o1.adventure
import scala.util.Random

/** The class `Item` represents items in a text adventure game. Each item has a name
  * and a longer description. (In later versions of the adventure game, items may
  * have other features as well.)
  *
  * N.B. It is assumed, but not enforced by this class, that items have unique names.
  * That is, no two items in a game world have the same name.
  *
  * @param name         the item’s name
  * @param description  the item’s description */
class Item(val name: String, val description: String):
  var equipped = false
  /** Returns a short textual representation of the item (its name, that is). */
  override def toString = this.name

end Item

class Weapon(name: String, val damage: Int, val accuracy: Int) extends Item(name, s"Deals $damage damage with $accuracy% accuracy."):
  def isHit: Boolean = Random.nextInt(100) + 1 < this.accuracy

object Fists extends Weapon("Fists", 3, 70)

abstract class Usable(name: String, description: String) extends Item(name, description):
  def use(player: Player): String

class Healing(name: String, val healingAmount: Int) extends Usable(name, s"Heals you for ${healingAmount} health."):
  override def use(player: Player): String =
    val healed = player.heal(this.healingAmount)
    player.removeItem(this.name)
    s"$name healed you for $healed health!" + s"\n${player.getHealthString}"

class Damaging(name: String, val damagePercentage: Double) extends Usable(name, s"Damages an enemy for $damagePercentage% of its health."):
  override def use(player: Player): String =
    if player.isFighting then {
      val npc = player.getCurrentNPC
      val amount: Int = (npc.getHealth * (this.damagePercentage * 0.01)).toInt
      npc.takeDamage(amount)
      player.removeItem(this.name)
      var reply = s"$name damages the enemy for $amount of its health!"
      if npc.isDead then
        player.isFighting = false
        reply += s"\n\n${npc.name} is now dead!" + player.getDrop()
        player.stopTalking()
      reply
    } else {
      "You can not use this outside of a fight."
    }