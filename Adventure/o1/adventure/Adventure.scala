package o1.adventure

/** The class `Adventure` represents text adventure games. An adventure consists of a player and
  * a number of areas that make up the game world. It provides methods for playing the game one
  * turn at a time and for checking the state of the game.
  *
  * N.B. This version of the class has a lot of “hard-coded” information that pertains to a very
  * specific adventure game that involves a small trip through a twisted forest. All newly created
  * instances of class `Adventure` are identical to each other. To create other kinds of adventure
  * games, you will need to modify or replace the source code of this class. */
class Adventure:

  /** the name of the game */
  val title = "Gladiator: Fight for survival."

  private val cell = Area("The Shadow Cell", "A cramped stone cell lit only by a thin slit in the ceiling. Damp chains hang from the wall.\nThe air reeks of sweat, rust, and fear. You hear muffled roars from above.")
  object Ragor extends NPC("Ragor the Broken", "A new pup, eh? I was once like you. Remember this—fear keeps you alive longer than pride.\nThe only way out of here is to fight and win in the arena.\nI'm willing to lend you my knife so that you stand a chance in here.\n\nUse command \"trade\" to get the knife.")
  Ragor.setTrade(None, Weapon("Rusty Knife", 10, 80))
  cell.addNPC(Ragor)

  private val corridor = Area("The Maw Corridor", "A long corridor with flickering torches. Iron doors line the hall, and each one echoes with cries, laughter, or whispers.")
  object Rat extends NPC("Rat", "", 15, true)
  Rat.setWeapon(Weapon("",4,70))
  Rat.setDrop(Item("Rat's Tail", "The tail from a hungry rat."))
  corridor.addNPC(Rat)


  private val market = Area("The black market", "A dark tunnel lined with shady merchants and dim lanterns.")
  object Witch extends NPC("Old Witch", "I'm making a batch of some healing potion. If you can get me a rat's tail I can give you a potion.")
  Witch.setTrade(Some("Rat's Tail"), Healing("Healing Potion", 60))
  market.addNPC(Witch)
  object Scammer extends NPC("Sketchy Trader", "Hello there. I have a magical knife its power is beyond your imagination.\nI'll let you have it for, hmm. Let's say a Weapon Token.", 80, false)
  Scammer.setTrade(Some("Weapon Token"), Weapon("\"Magical\" Knife", 1, 100))
  Scammer.setWeapon(Weapon("", 5, 90))
  Scammer.setDrop(Weapon("Heavy Sword", 50, 40))
  market.addNPC(Scammer)



  private val training_lobby = Area("Hall of the Bruised", "You can see many tired warriors training to get out of here.")
  object trainer extends NPC("Master Flint", "You come here for training eh. Anyways, through that door over there you'll find some enemies, that should be sufficient training.\nYou can have a bread for free if you're willing to take care of them. Before attempting to fight you should acquire a weapon.")
  trainer.setTrade(None, Healing("Bread", 20))
  training_lobby.addNPC(trainer)

  private val training = Area("Warriors", "A dirt training arena with wooden dummies and blood stains.")
  object goblin extends NPC("Goblin", "", 30, true)
  goblin.setWeapon(Weapon("",5, 80))
  goblin.setDrop(Damaging("Poison", 40))
  training.addNPC(goblin)
  object trainee extends NPC("Greedy Fighter", "", 50, true)
  trainee.setWeapon(Weapon("",12, 55))
  trainee.setDrop(Healing("Bandages", 40))
  training.addNPC(trainee)
  object ratking extends NPC("Rat King", "", 65, true)
  ratking.setWeapon(Weapon("",8, 90))
  trainee.setDrop(Item("Weapon Token","Black market currency."))
  training.addNPC(ratking)

  private val gate = Area("Gate of Rising Sand", "A guarded iron gate with sunlight shining through the cracks. You hear the crowd above.")
  object Guard extends NPC("Guard", "Only the worthy will be rewarded with freedom.\nDo you wish to get an attempt in the gladiator arena? (\"fight\" to proceed, \"go\" to stop talking.)")
  gate.addNPC(Guard)

  cell.setNeighbors(Vector("door" -> corridor))
  corridor.setNeighbors(Vector("door" -> cell, "forward" -> market, "ladder" -> training_lobby))
  market.setNeighbors(Vector("backwards" -> corridor,"big gate" -> gate))
  training_lobby.setNeighbors(Vector("ladder" -> corridor, "door" -> training))
  training.setNeighbors(Vector("door" -> training_lobby))
  gate.setNeighbors(Vector("big gate" -> corridor))

  /** The character that the player controls in the game. */
  val player = Player(cell)

  /** The number of turns that have passed since the start of the game. */
  //var turnCount = 0 //TODO remove
  /** The maximum number of turns that this adventure game allows before time runs out. */
  //val timeLimit = 40


  /** Determines if the adventure is complete, that is, if the player has won. */
  def isComplete = false //TODO

  /** Determines whether the player has won, lost, or quit, thereby ending the game. */
  def isOver = this.isComplete || this.player.hasQuit

  /** Returns a message that is to be displayed to the player at the beginning of the game. */
  def welcomeMessage =
    """COMMANDS:
      | Can be used anywhere:
      |    inventory - Displays your inventory and equipped weapons.
      |    health - Displays your health.
      |    use "item" - Uses an item.
      |    equip "item" - Equips an item if it's a weapon.
      |    talk "name" - Used to talk to an npc.
      |    talk "name" - Used to talk to an npc.
      |    quit - Quits the game.
      |
      | Can be used while exploring:
      |    talk "name" - Used to talk to an npc.
      |    go "direction" - used to go somewhere.
      |
      | Can be used while talking:
      |    fight - Used to start a fight if possible.
      |    trade - Used to trade with an npc or get a free item if they have one.
      |    go - Used to stop talking to the npc.
      |
      | Can be used while talking:
      |    attack - Attacks the enemy with your equipped weapon (otherwise with your fists).
      |    (Useful tip: "equip" and "use" might be useful while fighting)
      |
    """.stripMargin

  /** Returns a message that is to be displayed to the player at the end of the game. The message
    * will be different depending on whether the player has completed their quest. */
  def goodbyeMessage =
    if this.isComplete then
      "Home at last... and phew, just in time! Well done!"
    else  // game over due to player quitting
      "Quitter!"


  /** Plays a turn by executing the given in-game command, such as “go west”. Returns a textual
    * report of what happened, or an error message if the command was unknown. In the latter
    * case, no turns elapse. */
  def playTurn(command: String): String =
    val action = Action(command)
    val outcomeReport = action.execute(this.player)
    outcomeReport.getOrElse(s"""Unknown command: "$command".""")



end Adventure

