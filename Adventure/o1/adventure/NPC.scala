package o1.adventure

class NPC(val name: String, val reply: String, private val maxHealth: Int = 1, val isAggressive: Boolean = false) {
  def talk: String = this.reply

  var weapon: Option[Weapon] = None
  def setWeapon(weapon: Weapon): Unit = this.weapon = Some(weapon)
  def getWeapon = this.weapon.getOrElse(Fists)
  def isFightable = this.weapon.nonEmpty

  var drop: Option[Item] = None
  def setDrop(drop: Item): Unit = this.drop = Some(drop)
  def getDrop = this.drop.getOrElse(Item("",""))
  def hasDrop = this.drop.nonEmpty

  var hasTraded: Boolean = false
  private var neededItem: Option[String] = None
  def getNeededItem = this.neededItem.getOrElse("")
  private var givenItem: Option[Item] = None
  def getGivenItem = this.givenItem.getOrElse(Item("",""))
  def setTrade(neededItem: Option[String], givenItem: Item): Unit =
    this.neededItem = neededItem
    this.givenItem = Some(givenItem)
  def isTradable = this.givenItem.nonEmpty && !this.hasTraded
  def isFree = this.neededItem.isEmpty

  private var health = this.maxHealth
  def takeDamage(amount: Int) = this.health = math.max(this.health - amount, 0)
  def isDead = this.health <= 0

  def getHealthString: String = s"${this.health}/${this.maxHealth}"
  def getHealth: Int = this.health
}
