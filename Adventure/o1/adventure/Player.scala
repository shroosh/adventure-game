package o1.adventure

import scala.collection.mutable.Map

/** A `Player` object represents a player character controlled by the real-life user
  * of the program.
  *
  * A player object’s state is mutable: the player’s location and possessions can change,
  * for instance.
  *
  * @param startingArea  the player’s initial location */
class Player(startingArea: Area):

  private var currentLocation = startingArea        // gatherer: changes in relation to the previous location
  private var quitCommandGiven = false              // one-way flag



  /** Determines if the player has indicated a desire to quit the game. */
  def hasQuit = this.quitCommandGiven

  /** Returns the player’s current location. */
  def location = this.currentLocation


  /** Attempts to move the player in the given direction. This is successful if there
    * is an exit from the player’s current location towards the direction name. Returns
    * a description of the result: "You go DIRECTION." or "You can't go DIRECTION." */
  def go(direction: String) =
    val destination = this.location.neighbor(direction)
    this.currentLocation = destination.getOrElse(this.currentLocation)
    if destination.isDefined then s"You go $direction." else s"You can't go $direction."

  /** Signals that the player wants to quit the game. Returns a description of what happened
    * within the game as a result (which is the empty string, in this case). */
  def quit() =
    this.quitCommandGiven = true
    ""


  /** Returns a brief description of the player’s state, for debugging purposes. */
  override def toString = "Now at: " + this.location.name

  val items = Map[String, Item]()

  def addItem(item: Item): Unit = this.items += item.name.toLowerCase -> item
  def removeItem(itemName: String): Unit = this.items.remove(itemName.toLowerCase)
  def hasItem(itemName: String): Boolean = this.items.contains(itemName.toLowerCase)

  def inventory: String =
    if this.items.isEmpty then return "Your inventory is empty."

    val nonEquipped = this.items.values.filterNot(_.equipped)
    val equipped = this.items.values.filter(_.equipped)

    var output = ""
    if nonEquipped.nonEmpty then
      output += "-------------------- Inventory --------------------"
      nonEquipped.foreach((item) => output += s"\n ${item.name} - ${item.description}")
      output += "\n-----------------------------------------------------\n\n"

    if equipped.nonEmpty then
      output += "-------------------- Equipped ---------------------"
      equipped.foreach((item) => output += s"\n ${item.name} - ${item.description}")
      output += "\n-------------------------------------------------------"

    output

  var currentWeapon: Weapon = Fists

  def equip(weaponName: String): String =
    this.items.get(weaponName.toLowerCase) match {
      case Some(weapon: Weapon) =>
        this.currentWeapon.equipped = false
        this.currentWeapon = weapon
        weapon.equipped = true
        s"You equipped ${weapon.name}."
      case other => s"You cannot equip ${weaponName}"
    }

  var interactingWith: Option[NPC] = None
  def isInteracting: Boolean = this.interactingWith.nonEmpty
  def getCurrentNPC = this.interactingWith.getOrElse(NPC("","",0, false))

  def talkTo(name: String): String =
    this.currentLocation.npcs.get(name.toLowerCase) match {
      case Some(npc) => {
        if npc.isDead then return s"${name.capitalize} is dead."
        this.interactingWith = Some(npc)
        if npc.isAggressive && npc.isFightable then
          this.isFighting = true
          val attack = this.enemyAttack()
          return s"${npc.name} attacks you!\n\n" + attack
        npc.talk
      }
      case other => s"\"$name\" is not here."
    }

  def stopTalking(): String =
    val reply = s"You stop talking to ${this.getCurrentNPC.name}."
    this.interactingWith = None
    reply


  private val maxHealth = 100
  private var health = maxHealth

  def takeDamage(amount: Int) = this.health = math.max(this.health - amount, 0)
  def getHealthString: String = s"Your health is at ${this.health}/${this.maxHealth}."
  def heal(amount: Int): Int =
    val oldHealth = this.health
    this.health = math.min(this.health + amount, this.maxHealth)
    this.health - oldHealth

  def use(itemName: String): String =
    this.items.get(itemName.toLowerCase) match {
      case None => s"You don't have $itemName!"
      case Some(item: Usable) => return item.use(this)
      case Some(item) => s"$itemName is not usable"
    }

  var isFighting: Boolean = false

  def getDrop(): String =
    this.getCurrentNPC.drop match {
      case Some(drop) =>
        this.addItem(drop)
        s"\nYou obtained ${drop.name} from the enemy!"
      case other => ""
    }

  def fight(): String =
    if this.isInteracting && this.getCurrentNPC.isFightable then
      this.isFighting = true
      s"You are now fighting: ${this.getCurrentNPC.name}!"
    else if this.isInteracting then
      s"You cannot fight ${this.getCurrentNPC.name}."
    else
      "You have to talk to the person you want to fight."

  def playerAttack(): String =
    val enemy = this.getCurrentNPC
    if this.currentWeapon.isHit then
      enemy.takeDamage(this.currentWeapon.damage)
      s"You hit ${enemy.name} for ${this.currentWeapon.damage} damage with your ${this.currentWeapon.name}!\n${enemy.name}'s health is now at ${enemy.getHealthString}!"
    else
      s"You missed!\n${enemy.name}'s health is at ${enemy.getHealthString}."

  def enemyAttack(): String =
    val enemy = this.getCurrentNPC

    if enemy.isDead then
      this.isFighting = false
      val reply = s"${enemy.name} is now dead!" + getDrop()
      this.stopTalking()
      return reply

    if enemy.getWeapon.isHit then
      this.takeDamage(enemy.getWeapon.damage)
      s"${enemy.name} hits you for ${enemy.getWeapon.damage}!\nYour health is now at ${this.health}/${this.maxHealth}."
    else
      s"${enemy.name} missed!\nYour health is at ${this.health}/${this.maxHealth}."

  def attack() =
    playerAttack() +
    "\n\n" +
    enemyAttack()

  def trade(): String =
    val trader = this.getCurrentNPC

    if trader.isTradable then

      if trader.isFree then
        val item = trader.getGivenItem
        this.addItem(item)
        trader.hasTraded = true
        return s"${trader.name} gave you ${item.name}!"

      else
        val required = trader.getNeededItem
        val newItem = trader.getGivenItem

        if this.hasItem(required) then
          this.removeItem(required)
          this.addItem(newItem)
          trader.hasTraded = true
          return s"You traded your ${required.capitalize} for ${newItem.name}!"
        else
          return s"${trader.name} wants ${required.capitalize}"

    s"${trader.name} doesn't want to trade with you."

  private val bossarena = Area("Gladiator Ring", "The crowd is cheering you on. The sun is shining. Bloodmarks from defeated gladiators mark the walls of the arena.")
  object Boss extends NPC("The Champion", "", 300)
  Boss.setWeapon(Weapon("",20, 70))

  def startBossFight() =
    this.currentLocation = bossarena
    this.interactingWith = Some(Boss)
    this.fight()

end Player

