package o1.adventure

/** The class `Action` represents actions that a player may take in a text adventure game.
  * `Action` objects are constructed on the basis of textual commands and are, in effect,
  * parsers for such commands. An action object is immutable after creation.
  * @param input  a textual in-game command such as “go east” or “rest” */
class Action(input: String):

  private val commandText = input.trim.toLowerCase
  private val verb        = commandText.takeWhile( _ != ' ' )
  private val modifiers   = commandText.drop(verb.length).trim

  /** Causes the given player to take the action represented by this object, assuming
    * that the command was understood. Returns a description of what happened as a result
    * of the action (such as “You go west.”). The description is returned in an `Option`
    * wrapper; if the command was not recognized, `None` is returned. */
  def execute(actor: Player): Option[String] =
    if actor.getCurrentNPC.name == "Guard" then
      this.verb match {
        case "yes" => return Some(actor.startBossFight())
        case other => return Some("Come back when you are ready.\n" + actor.stopTalking())
      }

    if actor.isFighting then
      this.verb match
        case "attack" => return Some(actor.attack())
        case "inventory" => return Some(actor.inventory)
        case "equip" => return Some(actor.equip(this.modifiers))
        case "health" => return Some(actor.getHealthString)
        case "use" => return Some(actor.use(this.modifiers))
        case "quit"      => return Some(actor.quit())
        case other => return Some("You are in a fight you can either \"attack\" or \"dodge\".")

    if actor.isInteracting then
      this.verb match
        case "fight" => return Some(actor.fight())
        case "go" => return Some(actor.stopTalking())
        case "inventory" => return Some(actor.inventory)
        case "equip" => return Some(actor.equip(this.modifiers))
        case "trade" => return Some(actor.trade())
        case "health" => return Some(actor.getHealthString)
        case "use" => return Some(actor.use(this.modifiers))
        case "quit"      => return Some(actor.quit())
        case other => return Some(s"You are talking to ${actor.getCurrentNPC.name}, you can; \"trade\", fight\" or \"go\"\".")

    this.verb match
      case "go"        => Some(actor.go(this.modifiers))
      case "quit"      => Some(actor.quit())
      case "talk"     => Some(actor.talkTo(this.modifiers))
      case "inventory" => Some(actor.inventory)
      case "equip" => return Some(actor.equip(this.modifiers))
      case "health" => return Some(actor.getHealthString)
      case "use" => return Some(actor.use(this.modifiers))
      case other       => None

  /** Returns a textual description of the action object, for debugging purposes. */
  override def toString = s"$verb (modifiers: $modifiers)"

end Action

