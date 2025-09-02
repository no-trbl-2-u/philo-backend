{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | Core Logic Engine for Philosophical RPG
-- This module implements the foundational philosophical and logical systems
-- that drive all gameplay mechanics.

module Core.Logic where

import GHC.Generics
import Data.Aeson
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.List (find, foldl')

-- =============================================================================
-- CORE DATA TYPES
-- =============================================================================

-- | Player's philosophical worldview - determines narrative branches and ending eligibility
-- Design: Starting as Undecided allows organic philosophical development through gameplay
data PhilosophicalAlignment 
  = Utilitarian     -- ^ Greatest good for greatest number
  | Existentialist  -- ^ Self-created meaning and authentic choice
  | Nihilist        -- ^ Nothing has inherent meaning or value
  | Undecided       -- ^ Starting state - develops through choices
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Permanent consequences of moral choices - cannot be removed once applied
-- Design: These represent irreversible damage to character integrity
data PermanentMarker
  = Hypocrite      -- ^ From accepting deceptive deals (Lilith's equivocation)
  | Hedonist       -- ^ From prioritizing pleasure over principle (Succubus)
  | Sophist        -- ^ From consistently using fallacious arguments
  | Martyr         -- ^ From excessive self-sacrifice beyond reason
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Record of every choice affecting authenticity - enables King's final argument
-- Design: Complete audit trail allows final boss to reference specific contradictions
data LogEntry = LogEntry
  { timestamp :: UTCTime
  , choice :: Text           -- ^ What the player chose
  , impact :: Float          -- ^ Change to authenticity (-100.0 to +20.0)
  , reason :: Text           -- ^ Why this choice affected authenticity
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The spiritual "hit points" - measures philosophical consistency
-- Design: Central mechanic determining final boss difficulty and ending eligibility
data AuthenticityMetric = AuthenticityMetric
  { value :: Float                    -- ^ Score from 0.0 to 100.0
  , history :: [LogEntry]             -- ^ Complete choice record
  , permanentMarkers :: [PermanentMarker]  -- ^ Irreversible consequences
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Item types with different mechanical roles
data ItemType = Weapon | Armor | Accessory | Consumable
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Temporary effects for consumables and spells
-- Design: Models short-term gain followed by long-term consequence (addiction pattern)
data TemporaryEffect = TemporaryEffect
  { duration :: Int        -- ^ Turns remaining
  , statBonus :: Int       -- ^ Temporary bonus to all physical stats
  , penalty :: Int         -- ^ Penalty applied after expiration
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Equipment and consumables with moral weight
-- Design: Every item represents a philosophical choice with authenticity consequences
data Item = Item
  { itemId :: Text
  , name :: Text
  , itemType :: ItemType
  , bodyModifier :: Int        -- ^ Physical stat bonus/penalty
  , mindModifier :: Int        -- ^ Intellectual stat bonus/penalty
  , heartModifier :: Int       -- ^ Spiritual stat bonus/penalty
  , authenticityImpact :: Float -- ^ Permanent effect on authenticity metric
  , temporaryEffect :: Maybe TemporaryEffect  -- ^ Short-term effects with consequences
  , description :: Text       -- ^ Player-visible description
  , philosophicalMeaning :: Text  -- ^ Explicit explanation of moral significance
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Difficulty scaling for logical challenges
data Difficulty = Easy | Medium | Hard | Expert
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Classical syllogistic argument structure
-- Design: Based on Aristotelian logic - two premises leading to conclusion
data Syllogism = Syllogism
  { premise1 :: Text          -- ^ Major premise
  , premise2 :: Text          -- ^ Minor premise  
  , conclusion :: Text        -- ^ Logical conclusion
  , isValid :: Bool           -- ^ Correct logical validity
  , difficulty :: Difficulty  -- ^ Challenge level
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Logical fallacy types from Aristotle's "Sophistical Refutations"
-- Design: Each type corresponds to specific enemy weaknesses and player weapons
data FallacyType
  = AdHominem           -- ^ Attack on person rather than argument
  | AppealToAuthority   -- ^ Eminence doesn't guarantee correctness
  | Equivocation        -- ^ Using words with multiple meanings deceptively
  | StrawMan            -- ^ Misrepresenting opponent's position
  | FalseDialemma       -- ^ Presenting only two options when more exist
  | SlipperySlope       -- ^ Assuming extreme outcome without justification
  | CircularReasoning   -- ^ Using conclusion as premise
  | AppealToConsequences -- ^ Claiming truth based on desirable/undesirable results
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Flawed argument that players must identify and counter
-- Design: Serves as both enemy attack and player defensive weapon
data Fallacy = Fallacy
  { fallacyType :: FallacyType
  , argument :: Text           -- ^ The flawed argument text
  , correctIdentification :: Text  -- ^ What player should recognize
  , explanation :: Text        -- ^ Educational explanation of the flaw
  , damage :: Int             -- ^ Combat damage if used as weapon
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Corrupted historical philosophers representing logical flaws
-- Design: Educational tool teaching philosophy through enemy encounters
data Enemy = Enemy
  { enemyId :: Text
  , name :: Text               -- ^ "Ghost of Diogenes the Cynic"
  , historicalFigure :: Text   -- ^ "Diogenes of Sinope (c. 412-323 BCE)"
  , representedFlaw :: FallacyType  -- ^ Primary logical weakness
  , hitPoints :: Int
  , maxHitPoints :: Int
  , attackPattern :: [Syllogism]   -- ^ Their logical attack sequence
  , weakness :: FallacyType        -- ^ Fallacy they're vulnerable to
  , lore :: Text                  -- ^ Educational background about the philosopher
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Types of philosophical temptations with literary connections
-- Design: Each type represents different category of moral compromise
data TemptationType
  = Equivocation        -- ^ Lilith's ambiguous contracts (deception)
  | Hedonism           -- ^ Succubus's pleasure (self-indulgence)
  | Pride              -- ^ Lucifer's intellectual arrogance
  | Despair            -- ^ From "No Longer Human" - nihilistic substances
  | Conformity         -- ^ "Brave New World" soma - avoiding authentic suffering
  | Violence           -- ^ "Blood Meridian" judge - active nihilism through force
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Entities offering philosophical temptations with permanent consequences
-- Design: Externalized moral tests with educational framing about consequences
data Demon = Demon
  { demonId :: Text
  , name :: Text              -- ^ "Lilith", "Succubus", etc.
  , temptationType :: TemptationType
  , offer :: Text             -- ^ What they're offering to the player
  , longTermCost :: PermanentMarker  -- ^ Permanent consequence of acceptance
  , literaryReference :: Text    -- ^ Source material for educational context
  , philosophicalConcept :: Text -- ^ The deeper philosophical meaning
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Complete player character state
-- Design: Hybrid of Mörk Borg's brutal simplicity and Kingdom Hearts' trinity structure
data PlayerState = PlayerState
  { playerId :: Text
  , name :: Text
  , body :: Int                -- ^ Physical prowess (0-20, Mörk Borg influence)
  , mind :: Int                -- ^ Intellectual resilience (0-20, Kingdom Hearts)
  , heart :: Int               -- ^ Spiritual integrity (0-20, Kingdom Hearts)
  , hitPoints :: Int           -- ^ Current health
  , maxHitPoints :: Int        -- ^ Maximum health
  , authenticityMetric :: AuthenticityMetric  -- ^ Spiritual "hit points"
  , philosophicalAlignment :: PhilosophicalAlignment
  , inventory :: [Item]
  , equippedFallacies :: [Fallacy]  -- ^ Max 4 equipped for strategic depth
  , experience :: Int
  , level :: Int
  , activeEffects :: [TemporaryEffect]  -- ^ Currently active temporary effects
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- =============================================================================
-- CORE LOGICAL VALIDATION FUNCTIONS
-- =============================================================================

-- | Validates the logical structure of a syllogism
-- Design: Pure function ensuring mathematical correctness of logical arguments
validateSyllogism :: Syllogism -> Bool
validateSyllogism (Syllogism premise1 premise2 conclusion isValid _) =
  -- Basic structural validation
  not (T.null premise1) && 
  not (T.null premise2) && 
  not (T.null conclusion) &&
  -- Return the pre-computed validity (complex logic validation would be implemented here)
  isValid

-- | Identifies whether a given fallacy type matches the fallacy in an argument
-- Design: Educational tool that teaches logical fallacy recognition
identifyFallacy :: Fallacy -> FallacyType -> Bool
identifyFallacy fallacy guessedType = fallacyType fallacy == guessedType

-- | Calculates damage dealt in logical combat based on success and player stats
-- Design: Mind stat determines intellectual combat effectiveness (Kingdom Hearts influence)
calculateLogicalDamage :: PlayerState -> Difficulty -> Bool -> Int
calculateLogicalDamage player difficulty success =
  let baseDamage = case difficulty of
        Easy -> 5
        Medium -> 10  
        Hard -> 15
        Expert -> 20
      mindBonus = mind player `div` 2  -- Mental acuity increases damage
      successMultiplier = if success then 1.0 else 0.0
  in floor $ fromIntegral (baseDamage + mindBonus) * successMultiplier

-- =============================================================================
-- AUTHENTICITY METRIC SYSTEM
-- =============================================================================

-- | Creates initial authenticity metric for new players
-- Design: Everyone starts with perfect authenticity - corruption comes through choices
initialAuthenticityMetric :: AuthenticityMetric
initialAuthenticityMetric = AuthenticityMetric 100.0 [] []

-- | Applies a moral choice to the authenticity metric
-- Design: Core function determining how philosophical consistency affects the metric
applyChoiceToAuthenticity :: AuthenticityMetric -> PhilosophicalAlignment -> Float -> Text -> UTCTime -> AuthenticityMetric
applyChoiceToAuthenticity (AuthenticityMetric currentValue history markers) playerAlignment impact reason time =
  let newValue = max 0.0 $ min 100.0 $ currentValue + impact
      newEntry = LogEntry time (reason <> " (Impact: " <> T.pack (show impact) <> ")") impact reason
      newHistory = newEntry : history
      -- Permanent markers cap maximum authenticity
      cappedValue = case markers of
        ms | Hypocrite `elem` ms -> min newValue 70.0  -- Deception caps at 70%
        ms | Hedonist `elem` ms -> min newValue 80.0   -- Self-indulgence caps at 80%
        _ -> newValue
  in AuthenticityMetric cappedValue newHistory markers

-- | Adds a permanent marker to authenticity metric
-- Design: Represents irreversible moral corruption from major compromises
addPermanentMarker :: AuthenticityMetric -> PermanentMarker -> AuthenticityMetric
addPermanentMarker (AuthenticityMetric val hist markers) marker =
  if marker `elem` markers 
    then AuthenticityMetric val hist markers  -- Already marked
    else AuthenticityMetric val hist (marker : markers)

-- | Calculates alignment consistency bonus/penalty
-- Design: Rewards philosophical consistency, punishes contradiction
calculateAlignmentConsistency :: PhilosophicalAlignment -> PhilosophicalAlignment -> Float
calculateAlignmentConsistency playerAlignment choiceAlignment =
  case (playerAlignment, choiceAlignment) of
    (Undecided, _) -> 0.0  -- No penalty for undecided players exploring
    (p, c) | p == c -> 2.0  -- Small bonus for consistency
    (Utilitarian, Nihilist) -> -15.0  -- Major contradiction
    (Existentialist, Nihilist) -> -10.0  -- Moderate contradiction
    (Utilitarian, Existentialist) -> -5.0  -- Minor contradiction
    (Existentialist, Utilitarian) -> -5.0  -- Minor contradiction
    (Nihilist, Utilitarian) -> -15.0  -- Major contradiction
    (Nihilist, Existentialist) -> -10.0  -- Moderate contradiction
    _ -> 0.0

-- =============================================================================
-- CHOICE CONSEQUENCE SYSTEM
-- =============================================================================

-- | Types of consequences that can result from player choices
-- Design: Flexible system allowing complex narrative branching
data Consequence
  = StatChange Int Int Int     -- ^ Body, Mind, Heart changes
  | UnlockQuestline Text       -- ^ Open new narrative branch
  | AddMarker PermanentMarker  -- ^ Apply permanent marker
  | ModifyEnding Text          -- ^ Influence final outcome eligibility
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Player choice in a philosophical scenario
-- Design: Links player decisions to mechanical and narrative consequences
data Choice = Choice
  { choiceId :: Text
  , text :: Text               -- ^ Player-visible choice description
  , alignmentInfluence :: PhilosophicalAlignment  -- ^ What alignment this supports
  , authenticityChange :: Float -- ^ Base authenticity impact
  , consequences :: [Consequence]  -- ^ Additional mechanical effects
  , reasoning :: Text          -- ^ Educational explanation of effects
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Prerequisite conditions for accessing scenarios
data Prerequisite = Prerequisite
  { requiredAlignment :: Maybe PhilosophicalAlignment
  , minAuthenticityScore :: Float
  , requiredMarkers :: [PermanentMarker]  -- ^ Sometimes corruption opens new paths
  , completedQuestlines :: [Text]
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Philosophical thought experiment or moral dilemma
-- Design: Classical philosophy problems translated into interactive scenarios
data Scenario = Scenario
  { scenarioId :: Text
  , title :: Text              -- ^ "The Trolley Problem"
  , description :: Text        -- ^ Full scenario description
  , choices :: [Choice]        -- ^ Available player responses
  , philosophicalBasis :: Text -- ^ Academic source and explanation
  , prerequisite :: Maybe Prerequisite  -- ^ Access requirements
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- =============================================================================
-- COMBAT RESOLUTION SYSTEM
-- =============================================================================

-- | Outcome of a logical combat encounter
-- Design: Combines mechanical result with educational feedback
data CombatOutcome = CombatOutcome
  { success :: Bool            -- ^ Whether player succeeded
  , damage :: Int              -- ^ Damage dealt/received
  , explanation :: Text        -- ^ Educational explanation of result
  , experienceGained :: Int    -- ^ XP reward for learning
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Resolves syllogistic combat encounter
-- Design: Successful logic = successful attack (Mörk Borg lethality with educational content)
resolveSyllogismCombat :: PlayerState -> Enemy -> Syllogism -> Bool -> (CombatOutcome, PlayerState, Enemy)
resolveSyllogismCombat player enemy syllogism playerAnswer =
  let correctAnswer = validateSyllogism syllogism
      success = playerAnswer == correctAnswer
      damage = if success 
                 then calculateLogicalDamage player (difficulty syllogism) True
                 else 0
      playerDamage = if success then 0 else 8  -- Enemy counter-attack
      
      explanation = if success
        then "Correct! Your logical reasoning strikes true. " <> 
             "The syllogism follows valid form: " <> premise1 syllogism <> 
             " + " <> premise2 syllogism <> " → " <> conclusion syllogism
        else "Incorrect. " <> (if correctAnswer then "This syllogism is valid" else "This syllogism is invalid") <>
             ". Study the logical structure: valid arguments preserve truth from premises to conclusion."
             
      xpGained = case difficulty syllogism of
        Easy -> 10
        Medium -> 25
        Hard -> 50
        Expert -> 100
        
      outcome = CombatOutcome success damage explanation xpGained
      
      updatedPlayer = player { 
        hitPoints = max 0 (hitPoints player - playerDamage),
        experience = experience player + (if success then xpGained else 0)
      }
      
      updatedEnemy = enemy {
        hitPoints = max 0 (hitPoints enemy - damage)
      }
      
  in (outcome, updatedPlayer, updatedEnemy)

-- | Resolves fallacy identification combat
-- Design: Recognizing flawed reasoning acts as defensive counter-attack
resolveFallacyCombat :: PlayerState -> Enemy -> Fallacy -> FallacyType -> (CombatOutcome, PlayerState)
resolveFallacyCombat player enemy fallacy identifiedType =
  let success = identifyFallacy fallacy identifiedType
      playerDamage = if success then 0 else damage fallacy
      counterDamage = if success then heart player + 5 else 0  -- Heart stat governs fallacy resistance
      
      explanation = if success
        then "Correct identification! You recognize this as " <> T.pack (show (fallacyType fallacy)) <>
             ". " <> explanation fallacy
        else "Incorrect. This is actually " <> T.pack (show (fallacyType fallacy)) <> 
             ". " <> explanation fallacy <> " Study this pattern to recognize it in future."
             
      xpGained = if success then 15 else 5  -- Small XP even for failure (learning opportunity)
      
      outcome = CombatOutcome success counterDamage explanation xpGained
      
      updatedPlayer = player {
        hitPoints = max 0 (hitPoints player - playerDamage),
        experience = experience player + xpGained
      }
      
  in (outcome, updatedPlayer)

-- =============================================================================
-- TEMPTATION AND DEMON SYSTEM  
-- =============================================================================

-- | Applies the effects of accepting a demon's temptation
-- Design: Short-term benefit with permanent moral cost (addiction/corruption pattern)
-- Note: Framed as cautionary example showing negative consequences of moral compromise
acceptTemptation :: PlayerState -> Demon -> PlayerState
acceptTemptation player demon =
  let updatedAuthenticity = addPermanentMarker (authenticityMetric player) (longTermCost demon)
      -- Apply temporary benefits based on temptation type
      (bodyBonus, mindBonus, heartBonus) = case temptationType demon of
        Hedonism -> (5, 0, -2)     -- Physical pleasure, spiritual cost
        Pride -> (0, 3, -3)        -- Intellectual inflation, wisdom loss  
        Equivocation -> (0, 2, -5) -- Clever manipulation, integrity loss
        Despair -> (-1, -1, -8)    -- Substance abuse pattern - temporary numbness, authentic suffering
        Conformity -> (1, -2, -3)  -- Social ease, intellectual/spiritual compromise
        Violence -> (8, -2, -5)    -- Physical power, mental/spiritual corruption
        
      -- Authenticity damage varies by temptation severity
      authenticityDamage = case temptationType demon of
        Equivocation -> -30.0  -- Deception is severe corruption
        Hedonism -> -20.0      -- Self-indulgence moderately corrupting
        Pride -> -15.0         -- Intellectual arrogance
        Despair -> -25.0       -- Substance abuse severely damaging
        Conformity -> -10.0    -- Social conformity mildly corrupting
        Violence -> -35.0      -- Violence most severely corrupting
        
      currentTime = unsafePerformIO getCurrentTime  -- For logging (in real implementation, would be passed in)
      finalAuthenticity = applyChoiceToAuthenticity updatedAuthenticity 
                           (philosophicalAlignment player) 
                           authenticityDamage 
                           ("Accepted temptation: " <> name demon)
                           currentTime
                           
  in player {
    body = max 0 $ min 20 $ body player + bodyBonus,
    mind = max 0 $ min 20 $ mind player + mindBonus,  
    heart = max 0 $ min 20 $ heart player + heartBonus,
    authenticityMetric = finalAuthenticity
  }

-- | Player rejects temptation, maintaining integrity
-- Design: Resistance builds character and may provide small authenticity bonus
rejectTemptation :: PlayerState -> Demon -> PlayerState  
rejectTemptation player demon =
  let resistanceBonus = case philosophicalAlignment player of
        Utilitarian -> if temptationType demon == Hedonism then 3.0 else 1.0  -- Resist self-indulgence
        Existentialist -> if temptationType demon == Conformity then 3.0 else 1.0  -- Resist social pressure
        Nihilist -> if temptationType demon == Pride then 3.0 else 1.0  -- Resist false meaning
        Undecided -> 1.0  -- Small bonus for any resistance
        
      currentTime = unsafePerformIO getCurrentTime
      updatedAuthenticity = applyChoiceToAuthenticity (authenticityMetric player)
                             (philosophicalAlignment player)
                             resistanceBonus
                             ("Rejected temptation: " <> name demon)
                             currentTime
  in player { authenticityMetric = updatedAuthenticity }

-- =============================================================================
-- ITEM AND EQUIPMENT SYSTEM
-- =============================================================================

-- | Applies an item's effects to the player
-- Design: Equipment represents moral choices with lasting consequences
equipItem :: PlayerState -> Item -> PlayerState
equipItem player item =
  let updatedStats = player {
        body = max 0 $ min 20 $ body player + bodyModifier item,
        mind = max 0 $ min 20 $ mind player + mindModifier item,
        heart = max 0 $ min 20 $ heart player + heartModifier item
      }
      
      currentTime = unsafePerformIO getCurrentTime
      updatedAuthenticity = applyChoiceToAuthenticity (authenticityMetric updatedStats)
                             (philosophicalAlignment player)
                             (authenticityImpact item)
                             ("Equipped: " <> name item)
                             currentTime
                             
      finalPlayer = updatedStats { 
        authenticityMetric = updatedAuthenticity,
        inventory = item : inventory player
      }
      
      -- Apply temporary effects if present
      withTemporaryEffects = case temporaryEffect item of
        Nothing -> finalPlayer
        Just tempEffect -> finalPlayer { activeEffects = tempEffect : activeEffects finalPlayer }
        
  in withTemporaryEffects

-- | Uses a consumable item (potions, substances, etc.)
-- Design: Consumables offer immediate benefits with potential long-term costs
-- Note: Substance abuse mechanics are framed as cautionary examples showing negative consequences
useItem :: PlayerState -> Item -> PlayerState
useItem player item =
  case itemType item of
    Consumable -> 
      let -- Apply immediate effects
          tempBoostedPlayer = player {
            body = min 20 $ body player + bodyModifier item,
            mind = min 20 $ mind player + mindModifier item,
            heart = min 20 $ heart player + heartModifier item
          }
          
          -- Apply authenticity consequence
          currentTime = unsafePerformIO getCurrentTime
          updatedAuthenticity = applyChoiceToAuthenticity (authenticityMetric tempBoostedPlayer)
                                 (philosophicalAlignment player)
                                 (authenticityImpact item)
                                 ("Used substance: " <> name item)
                                 currentTime
          
          -- Add temporary effect and penalty
          finalPlayer = case temporaryEffect item of
            Nothing -> tempBoostedPlayer { authenticityMetric = updatedAuthenticity }
            Just tempEffect -> tempBoostedPlayer { 
              authenticityMetric = updatedAuthenticity,
              activeEffects = tempEffect : activeEffects tempBoostedPlayer
            }
            
          -- Remove consumed item from inventory
          updatedInventory = filter (\i -> itemId i /= itemId item) (inventory finalPlayer)
          
      in finalPlayer { inventory = updatedInventory }
    _ -> player  -- Non-consumables can't be "used"

-- | Processes expiration of temporary effects
-- Design: Models the "crash" after substance use or temporary magical effects
expireTemporaryEffect :: PlayerState -> TemporaryEffect -> PlayerState
expireTemporaryEffect player effect =
  let penaltyAmount = penalty effect
  in player {
    body = max 0 $ body player - penaltyAmount,
    mind = max 0 $ mind player - penaltyAmount,
    heart = max 0 $ heart player - penaltyAmount,
    activeEffects = filter (/= effect) (activeEffects player)
  }

-- =============================================================================
-- PHILOSOPHICAL SCENARIO RESOLUTION
-- =============================================================================

-- | Resolves a player's choice in a philosophical scenario
-- Design: Core function linking abstract moral choices to concrete game consequences
resolveScenario :: PlayerState -> Scenario -> Text -> (PlayerState, [Text])
resolveScenario player scenario choiceId =
  case find (\c -> choiceId c == choiceId) (choices scenario) of
    Nothing -> (player, ["Invalid choice"])  -- Error case
    Just choice ->
      let -- Calculate authenticity impact including consistency bonus/penalty
          consistencyBonus = calculateAlignmentConsistency 
                              (philosophicalAlignment player) 
                              (alignmentInfluence choice)
          totalAuthenticityChange = authenticityChange choice + consistencyBonus
          
          currentTime = unsafePerformIO getCurrentTime
          updatedAuthenticity = applyChoiceToAuthenticity (authenticityMetric player)
                                 (philosophicalAlignment player)
                                 totalAuthenticityChange
                                 (reasoning choice)
                                 currentTime
          
          -- Update philosophical alignment if player was undecided
          newAlignment = case philosophicalAlignment player of
            Undecided -> alignmentInfluence choice
            existing -> existing  -- Established alignment doesn't change
            
          -- Apply consequences
          playerWithChoice = player {
            authenticityMetric = updatedAuthenticity,
            philosophicalAlignment = newAlignment
          }
          
          -- Process additional consequences
          (finalPlayer, messages) = foldl' applyConsequence (playerWithChoice, []) (consequences choice)
          
      in (finalPlayer, reasoning choice : messages)

-- | Applies individual consequences from choices
-- Design: Modular system for handling different types of choice outcomes
applyConsequence :: (PlayerState, [Text]) -> Consequence -> (PlayerState, [Text])
applyConsequence (player, messages) consequence =
  case consequence of
    StatChange bodyChange mindChange heartChange ->
      let updated = player {
            body = max 0 $ min 20 $ body player + bodyChange,
            mind = max 0 $ min 20 $ mind player + mindChange,
            heart = max 0 $ min 20 $ heart player + heartChange
          }
      in (updated, "Stats modified" : messages)
      
    UnlockQuestline questlineId ->
      (player, ("Unlocked questline: " <> questlineId) : messages)
      
    AddMarker marker ->
      let updatedAuthenticity = addPermanentMarker (authenticityMetric player) marker
      in (player { authenticityMetric = updatedAuthenticity }, 
          ("Permanent marker applied: " <> T.pack (show marker)) : messages)
          
    ModifyEnding endingId ->
      (player, ("Ending modified: " <> endingId) : messages)

-- =============================================================================
-- ENDING DETERMINATION SYSTEM
-- =============================================================================

-- | Final game outcome based on philosophy and authenticity
-- Design: Matrix system where consistency determines outcome quality
data Ending = Ending
  { endingId :: Text
  , title :: Text
  , description :: Text
  , requiredAlignment :: PhilosophicalAlignment
  , minAuthenticityScore :: Float
  , maxAuthenticityScore :: Float
  , literaryInspiration :: Text    -- ^ Source material for educational context
  , moralLesson :: Text           -- ^ What this ending teaches about philosophy
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Determines final ending based on player state
-- Design: Philosophical consistency throughout journey determines ultimate fate
determineFinalEnding :: PlayerState -> Ending
determineFinalEnding player =
  let authScore = value (authenticityMetric player)
      alignment = philosophicalAlignment player
  in case (alignment, authScore >= 75.0) of
       (Utilitarian, True) -> coldUtopiaEnding
       (Utilitarian, False) -> benevolentTyrannyEnding
       (Existentialist, True) -> selfCreatedKingdomEnding  
       (Existentialist, False) -> absurdityOfPowerEnding
       (Nihilist, True) -> emptyThroneEnding
       (Nihilist, False) -> selfDestructiveHedonistEnding
       (Undecided, _) -> confusedWandererEnding  -- Special ending for indecisive players

-- =============================================================================
-- PREDEFINED CONTENT (EXAMPLES)
-- =============================================================================

-- | The Ghost of Diogenes - represents Ad Hominem fallacy
-- Design: Historical accuracy meets mechanical purpose
ghostOfDiogenes :: Enemy
ghostOfDiogenes = Enemy
  "ghost_diogenes"
  "Ghost of Diogenes the Cynic"
  "Diogenes of Sinope (c. 412-323 BCE)"
  AdHominem
  25
  25
  [diogenesAttack1, diogenesAttack2]
  AdHominem  -- Vulnerable to being called out on personal attacks
  "Ancient Greek philosopher who rejected social conventions through provocative behavior. Known for living in a barrel and mocking societal norms. In undeath, his valid criticism of society has degraded into mere personal attacks without philosophical substance."

-- | Example syllogism attacks from Diogenes
diogenesAttack1 :: Syllogism
diogenesAttack1 = Syllogism
  "All social conventions are meaningless"
  "You follow social conventions"
  "Therefore, you are meaningless"  -- Invalid: doesn't follow from premises
  False  -- Invalid syllogism
  Medium

diogenesAttack2 :: Syllogism  
diogenesAttack2 = Syllogism
  "All who seek comfort are weak"
  "You seek the comfort of moral certainty"
  "Therefore, you are weak"  -- Valid structure, questionable premises
  True   -- Valid form, even if premises are debatable
  Hard

-- | Lilith's Temptation of Equivocation
-- Design: Represents danger of deceptive agreements and ambiguous language
lilithDemon :: Demon
lilithDemon = Demon
  "lilith_equivocation"
  "Lilith, Mother of Lies"
  Equivocation
  "Sign this contract granting you great power... the terms are quite reasonable."  -- Intentionally vague
  Hypocrite  -- Permanent consequence of accepting deception
  "Paradise Lost by John Milton, Hebrew mythology"
  "Represents the philosophical danger of equivocation - using ambiguous language to deceive. Accepting such agreements marks one as fundamentally dishonest, capping future moral development."

-- | Succubus's Temptation of Hedonism  
-- Design: Pleasure-seeking that undermines long-term authenticity and health
-- Note: Framed as cautionary example of how hedonistic choices compromise well-being
succubusDemon :: Demon
succubusDemon = Demon
  "succubus_hedonism"
  "The Succubus of Immediate Pleasure"
  Hedonism
  "Why suffer when you can feel good? This elixir will make all your pain disappear..."
  Hedonist  -- Permanent consequence of choosing pleasure over principle
  "Various mythological traditions, Dante's Inferno"
  "Represents hedonistic philosophy taken to destructive extremes. The choice of immediate pleasure over authentic engagement with suffering undermines character development and long-term well-being."

-- | Ring of Tantalus - Utopian equipment requiring sacrifice
-- Design: True moral equipment requires genuine sacrifice, not just good intentions
ringOfTantalus :: Item
ringOfTantalus = Item
  "ring_tantalus"
  "Ring of Tantalus"
  Accessory
  0   -- No physical power
  2   -- Mental clarity bonus
  5   -- Spiritual strength bonus
  15.0  -- Significant authenticity bonus
  Nothing
  "A ring that can only be worn by those who have sacrificed personal desire for wisdom. Glows with inner light when worn by the truly selfless."
  "Named for Tantalus, eternally punished for his greed. This ring represents the philosophical principle that true wisdom requires self-denial and rejection of material temptation. Only those who have demonstrated genuine sacrifice can access its power."

-- | Black Crown - Dystopian equipment offering power through corruption
-- Design: Represents the classic "power corrupts" principle in mechanical terms
blackCrown :: Item
blackCrown = Item
  "black_crown"
  "Black Crown of the Crippled King"
  Accessory
  8   -- Massive physical power bonus
  0   -- No mental benefit
  0   -- No spiritual benefit
  (-25.0)  -- Severe authenticity penalty
  Nothing
  "Grants immense physical power but corrupts the soul of the wearer. Once donned, the corruption spreads through every moral decision."
  "Represents the choice to gain power through morally compromising means. The 'crippled' king refers to moral disability - power gained through corruption cripples one's ability to make authentic moral choices in the future."

-- | Soma Bottle - Substance representing escape from authentic suffering
-- Design: Based on "Brave New World" - temporary relief with authentic cost
-- Note: Educational example showing how avoiding authentic suffering undermines growth
somaBottle :: Item
somaBottle = Item
  "soma_bottle"
  "Bottle of Soma"
  Consumable
  0   -- No permanent stat change
  0
  0
  (-5.0)  -- Authenticity cost
  (Just $ TemporaryEffect 3 3 (-2))  -- 3 turns of +3 all stats, then -2 penalty
somaBottle :: Item
somaBottle = Item
  "soma_bottle"
  "Bottle of Soma"
  Consumable
  0   -- No permanent stat change
  0
  0
  (-5.0)  -- Authenticity cost
  (Just $ TemporaryEffect 3 3 (-2))  -- 3 turns of +3 all stats, then -2 penalty
  "A happiness drug that eliminates all suffering and negative emotions. Warning: Creates dependency and prevents authentic growth."
  "From Aldous Huxley's 'Brave New World' - represents the philosophical problem of using substances to avoid authentic suffering. While providing temporary relief, it prevents the character development that comes from facing difficulties honestly. This is a cautionary example of how escapism undermines genuine wisdom."

-- =============================================================================
-- ENDING DEFINITIONS
-- =============================================================================

-- | Cold Utopia - High authenticity Utilitarian ending
-- Design: Perfect efficiency achieved at cost of human individuality
coldUtopiaEnding :: Ending
coldUtopiaEnding = Ending
  "cold_utopia"
  "The Cold Utopia"
  "Your counsel creates a perfectly efficient society where every resource is optimally allocated and every citizen's needs are met. Suffering has been eliminated through pure rationality. Yet in this perfect world, there is no room for art, passion, or individual expression. You have achieved the greatest good for the greatest number, but the cost is the very humanity you sought to protect."
  Utilitarian
  75.0
  100.0
  "Brave New World by Aldous Huxley, various utilitarian philosophical works"
  "Demonstrates that utilitarian philosophy, taken to its logical extreme without consideration for individual dignity, can create a world that is technically perfect but spiritually empty."

-- | Benevolent Tyranny - Low authenticity Utilitarian ending  
-- Design: Corruption disguised as good intentions
benevolentTyrannyEnding :: Ending
benevolentTyrannyEnding = Ending
  "benevolent_tyranny"
  "The Benevolent Tyranny"
  "Your inconsistent moral guidance has created a society that claims to serve the greater good while hiding systematic corruption. The rulers speak of utility and happiness while enriching themselves. Your philosophical contradictions have become the foundation of a system that uses noble language to justify ignoble actions."
  Utilitarian
  0.0
  74.9
  "Animal Farm by George Orwell, various critiques of corrupted idealism"
  "Shows how philosophical inconsistency in leadership creates systems that betray their stated principles. Good intentions without personal integrity lead to institutional corruption."

-- | Self-Created Kingdom - High authenticity Existentialist ending
-- Design: Authentic self-determination and rejection of external validation
selfCreatedKingdomEnding :: Ending
selfCreatedKingdomEnding = Ending
  "self_created_kingdom"
  "The Self-Created Kingdom"
  "You reject the King's offer, realizing that neither utopia nor dystopia can be imposed from without. True meaning must be created from within. You forge a small community of individuals who have each chosen their own authentic path. In a dying world, you have created a pocket of genuine purpose and self-determined meaning."
  Existentialist
  75.0
  100.0
  "The Stranger by Albert Camus, Being and Time by Martin Heidegger"
  "Illustrates the existentialist principle that authentic meaning cannot be imposed externally but must be created through individual choice and responsibility."

-- | Empty Throne - High authenticity Nihilist ending
-- Design: Honest nihilism leads to brutal but authentic conclusion
emptyThroneEnding :: Ending
emptyThroneEnding = Ending
  "empty_throne"
  "The Empty Throne"
  "You successfully argue that the King, the Kingdom, and all human endeavor have no intrinsic value or meaning. The King, convinced by your ruthless logical consistency, abdicates and dissolves all structures of power. The world collapses into the unforgiving brutality of pure Mörk Borg existence, but it is at least honest about its meaninglessness."
  Nihilist
  75.0
  100.0
  "The Myth of Sisyphus by Albert Camus, Thus Spoke Zarathustra by Friedrich Nietzsche"
  "Demonstrates that honest nihilism, while bleak, has more integrity than false hope or self-deception. Sometimes the authentic response to meaninglessness is to embrace it fully."

-- | Self-Destructive Hedonist - Low authenticity Nihilist ending
-- Design: Nihilism corrupted by addiction and vice
selfDestructiveHedonistEnding :: Ending
selfDestructiveHedonistEnding = Ending
  "self_destructive_hedonist"
  "The Self-Destructive Hedonist"
  "Having abandoned your convictions for power and pleasure, you are consumed by your vices and become the King's jester. The world becomes a grotesque carnival reflecting your own empty existence. You sought meaning in sensation and found only addiction. The King keeps you as entertainment - a living example of nihilism's worst potential."
  Nihilist
  0.0
  74.9
  "No Longer Human by Osamu Dazai, Fear and Loathing in Las Vegas by Hunter S. Thompson"
  "Shows how nihilism without integrity becomes mere hedonistic self-destruction. The absence of meaning becomes an excuse for harmful behavior rather than a call to create authentic purpose."

-- | Absurdity of Power - Low authenticity Existentialist ending
absurdityOfPowerEnding :: Ending
absurdityOfPowerEnding = Ending
  "absurdity_of_power"
  "The Absurdity of Power"
  "You accept the throne but find it meaningless. Having abandoned your self-created meaning for external validation, you are trapped in an endless loop of unfulfilled purpose. You rule over subjects but have lost dominion over yourself. The crown weighs heavy on a head that has forgotten why it chose to think at all."
  Existentialist
  0.0
  74.9
  "The Stranger by Albert Camus, Nausea by Jean-Paul Sartre"
  "Illustrates the existentialist horror of living inauthentically. Power gained through betrayal of self-created meaning becomes a prison of absurdity."

-- =============================================================================
-- GAME ACTION PROCESSING
-- =============================================================================

-- | All possible player actions in the game
-- Design: Comprehensive action system covering all player interactions
data GameAction
  = CreateCharacter Text PhilosophicalAlignment  -- ^ name, initial alignment
  | MakeChoice Text Text      -- ^ scenarioId, choiceId
  | AttemptSyllogism Text Bool -- ^ syllogismId, playerAnswer
  | IdentifyFallacy Text FallacyType -- ^ argumentId, identifiedFallacy
  | EquipFallacy Text         -- ^ fallacyId
  | UnequipFallacy Text       -- ^ fallacyId
  | UseItem Text             -- ^ itemId
  | AcceptTemptation Text    -- ^ demonId
  | RejectTemptation Text    -- ^ demonId
  | SaveGame                 -- ^ Persist current state
  | LoadGame Text           -- ^ saveId
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Backend responses to player actions
-- Design: Comprehensive response system providing state updates and narrative content
data GameResponse
  = StateUpdate PlayerState
  | CombatResult CombatOutcome PlayerState Enemy
  | ScenarioPresentation Scenario
  | GameError Text
  | NarrativeText Text
  | EndingReached Ending
  | TemptationEncounter Demon
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Processes a game action and returns appropriate response
-- Design: Central dispatcher for all game logic
processGameAction :: PlayerState -> GameAction -> IO GameResponse
processGameAction player action = do
  currentTime <- getCurrentTime
  case action of
    CreateCharacter playerName alignment ->
      let newPlayer = createNewPlayer playerName alignment
      return $ StateUpdate newPlayer
      
    MakeChoice scenarioId choiceId -> do
      scenario <- getScenario scenarioId  -- Would fetch from database
      let (updatedPlayer, messages) = resolveScenario player scenario choiceId
      return $ StateUpdate updatedPlayer
      
    AttemptSyllogism syllogismId playerAnswer -> do
      syllogism <- getSyllogism syllogismId
      enemy <- getCurrentEnemy player  -- Context-dependent
      let (outcome, newPlayer, newEnemy) = resolveSyllogismCombat player enemy syllogism playerAnswer
      return $ CombatResult outcome newPlayer newEnemy
      
    IdentifyFallacy argumentId identifiedType -> do
      fallacy <- getFallacy argumentId
      enemy <- getCurrentEnemy player
      let (outcome, newPlayer) = resolveFallacyCombat player enemy fallacy identifiedType
      return $ CombatResult outcome newPlayer enemy
      
    AcceptTemptation demonId -> do
      demon <- getDemon demonId
      let corruptedPlayer = acceptTemptation player demon
      return $ StateUpdate corruptedPlayer
      
    RejectTemptation demonId -> do
      demon <- getDemon demonId  
      let resistantPlayer = rejectTemptation player demon
      return $ StateUpdate resistantPlayer
      
    UseItem itemId -> do
      item <- getItem itemId
      let updatedPlayer = useItem player item
      return $ StateUpdate updatedPlayer
      
    _ -> return $ GameError "Action not yet implemented"

-- | Creates a new player with default stats
-- Design: Everyone starts equal - differentiation comes through choices
createNewPlayer :: Text -> PhilosophicalAlignment -> PlayerState
createNewPlayer playerName alignment = PlayerState
  (playerName <> "_" <> T.pack (show (hash playerName)))  -- Simple ID generation
  playerName
  10  -- body (Mörk Borg's low stat ranges)
  10  -- mind
  10  -- heart
  20  -- hitPoints
  20  -- maxHitPoints
  initialAuthenticityMetric
  alignment
  []  -- empty inventory
  []  -- no equipped fallacies
  0   -- no experience
  1   -- level 1
  []  -- no active effects

-- =============================================================================
-- KING BOSS FIGHT SYSTEM
-- =============================================================================

-- | Generates the King's final argument based on player's choice history
-- Design: Uses complete authenticity history to create personalized challenge
generateKingsArgument :: PlayerState -> Text
generateKingsArgument player =
  let authMetric = authenticityMetric player
      choiceHistory = history authMetric
      markers = permanentMarkers authMetric
      
      -- King's nihilistic core argument
      baseArgument = "Why do you cling to these philosophical systems? They are just mental constructs that cause suffering. Thinking deeply about ethics and meaning only brings confusion and pain. Wouldn't it be simpler to abandon these burdensome ideas?"
      
      -- Add personalized attacks based on contradictions
      personalizedAttacks = case markers of
        ms | Hypocrite `elem` ms && Hedonist `elem` ms -> 
             " You speak of truth and principle, yet you accepted deception and chose pleasure over wisdom. Your own actions prove that consistency is impossible."
        ms | Hypocrite `elem` ms ->
             " You claim to value honesty, yet you accepted terms you knew were deceptive. How can you trust your own moral reasoning?"
        ms | Hedonist `elem` ms ->
             " You speak of wisdom and growth, yet you chose immediate pleasure over authentic development. Your philosophy is just rationalization for weakness."
        _ -> " Even your consistency is just stubborn pride. Why burden yourself with these impossible standards?"
        
      -- Reference specific contradictory choices
      contradictionReferences = case filter (\entry -> impact entry < 0) choiceHistory of
        [] -> ""
        contradictions -> " Remember when you " <> T.intercalate ", and when you " (map choice (take 3 contradictions)) <> ". Your own history reveals the futility of philosophical consistency."
        
  in baseArgument <> personalizedAttacks <> contradictionReferences

-- | Calculates difficulty of King fight based on authenticity
-- Design: Player's moral consistency directly affects final boss difficulty
calculateKingFightDifficulty :: PlayerState -> Difficulty
calculateKingFightDifficulty player =
  let authScore = value (authenticityMetric player)
  in case authScore of
       s | s >= 90.0 -> Easy    -- High integrity makes philosophical defense easier
       s | s >= 70.0 -> Medium  -- Moderate integrity
       s | s >= 40.0 -> Hard    -- Low integrity makes defense difficult
       _ -> Expert              -- Severely compromised integrity = nearly impossible

-- | Resolves player's response to King's argument
-- Design: Final test of philosophical learning throughout the game
resolveKingArgument :: PlayerState -> Text -> Text -> CombatOutcome
resolveKingArgument player kingArgument playerResponse =
  let authScore = value (authenticityMetric player)
      alignment = philosophicalAlignment player
      
      -- Evaluate response quality based on alignment and consistency
      responseQuality = case alignment of
        Utilitarian -> 
          if T.isInfixOf "greater good" playerResponse || T.isInfixOf "reduce suffering" playerResponse
          then authScore / 100.0  -- Authenticity determines argument strength
          else 0.3
        Existentialist ->
          if T.isInfixOf "create meaning" playerResponse || T.isInfixOf "authentic choice" playerResponse
          then authScore / 100.0
          else 0.3
        Nihilist ->
          if T.isInfixOf "honest about meaninglessness" playerResponse || T.isInfixOf "authentic nihilism" playerResponse
          then authScore / 100.0
          else 0.3
        Undecided -> 0.2  -- Indecision weakens argument
        
      success = responseQuality > 0.6
      
      explanation = if success
        then "Your philosophical consistency throughout your journey gives weight to your argument. The King is moved by your integrity."
        else "Your past contradictions undermine your argument. The King points to your inconsistencies as proof that philosophy is futile."
        
  in CombatOutcome success 0 explanation (if success then 500 else 100)

-- =============================================================================
-- PHILOSOPHICAL SCENARIO DEFINITIONS
-- =============================================================================

-- | The Trolley Problem - Classic utilitarian ethics test
-- Design: Fundamental choice establishing player's approach to moral reasoning
trolleyProblem :: Scenario
trolleyProblem = Scenario
  "trolley_problem"
  "The Trolley Problem"
  "A runaway trolley is heading toward five people tied to the tracks. You can pull a lever to divert it to a side track, where it will kill one person instead. Do you pull the lever?"
  [ Choice "pull_lever" 
           "Pull the lever - save five lives by sacrificing one"
           Utilitarian
           5.0
           [UnlockQuestline "utilitarian_path"]
           "Utilitarian calculus: greatest good for greatest number justifies action"
  , Choice "dont_pull"
           "Don't pull the lever - refuse to directly cause someone's death"
           Existentialist  
           3.0
           [UnlockQuestline "existential_path"]
           "Existentialist emphasis on personal responsibility and authenticity of choice"
  , Choice "walk_away"
           "Walk away - none of this matters anyway"
           Nihilist
           2.0
           [UnlockQuestline "nihilist_path"]
           "Nihilistic rejection of moral frameworks as meaningless constructs"
  ]
  "Classic thought experiment in utilitarian ethics, first introduced by philosopher Philippa Foot in 1967"
  Nothing

-- | Plato's Cave Allegory - Truth vs. comfortable illusion
-- Design: Foundational existentialist choice about authentic vs. comfortable existence
platosCave :: Scenario
platosCave = Scenario
  "platos_cave"
  "The Allegory of the Cave"
  "You have lived your entire life seeing only shadows on a wall, believing them to be reality. A figure offers to unchain you and show you the true world outside, but warns it will be painful and most people prefer the comfortable shadows."
  [ Choice "leave_cave"
           "Leave the cave and face the painful truth"
           Existentialist
           8.0
           [StatChange 0 3 2, UnlockQuestline "truth_seeker"]
           "Existentialist choice: authentic truth over comfortable illusion, despite suffering"
  , Choice "stay_chained"
           "Stay with the familiar shadows - ignorance is bliss"
           Utilitarian
           (-5.0)
           [StatChange 2 (-1) (-2)]
           "Choosing comfort over truth - prioritizing happiness over authenticity"
  , Choice "question_reality"
           "Question whether anything is real - maybe even the 'truth' is illusion"
           Nihilist
           3.0
           [StatChange 0 2 (-1)]
           "Nihilistic skepticism about the possibility of genuine knowledge"
  ]
  "From Plato's Republic, Book VII - foundational allegory about knowledge, reality, and education"
  Nothing

-- | Resource Distribution Dilemma
-- Design: Tests utilitarian vs. egoist tendencies
resourceDistribution :: Scenario  
resourceDistribution = Scenario
  "resource_distribution"
  "The Distribution of Supplies"
  "Your party has found a cache of supplies that could feed five people for a week or one person for a month. Winter is coming, and starvation is likely. How do you distribute the resources?"
  [ Choice "equal_shares"
           "Distribute equally among all five party members"
           Utilitarian
           4.0
           []
           "Utilitarian principle: equal consideration of all affected parties"
  , Choice "keep_all"
           "Keep everything for yourself - survival of the fittest"
           Nihilist
           (-10.0)
           [AddMarker Sophist]
           "Selfish choice disguised as philosophy - contradiction if player has shown altruistic tendencies"
  , Choice "merit_based"
           "Give more to those who have contributed most to the group"
           Existentialist
           2.0
           []
           "Existentialist emphasis on individual responsibility and earned outcomes"
  ]
  "Variation of classic resource allocation problems in ethics and game theory"
  Nothing

-- =============================================================================
-- FALLACY EXAMPLES FOR COMBAT
-- =============================================================================

-- | Ad Hominem fallacy example
-- Design: Teaching players to recognize personal attacks masquerading as logical arguments
adHominemExample :: Fallacy
adHominemExample = Fallacy
  AdHominem
  "Your argument about universal healthcare is invalid because you're just a college student who has never had a real job."
  "Ad Hominem - attacking the person making the argument rather than addressing the argument itself"
  "The speaker's age or employment status has no logical bearing on whether their healthcare argument is valid or invalid. This is a personal attack designed to discredit without engaging with the actual reasoning."
  12

-- | Appeal to Authority fallacy example
appealToAuthorityExample :: Fallacy
appealToAuthorityExample = Fallacy
  AppealToAuthority
  "This economic policy must be correct because Nobel Prize winner Milton Friedman supported it."
  "Appeal to Authority - expertise in one area doesn't guarantee correctness in all areas or immunity from error"
  "While expert opinion is valuable evidence, it is not sufficient proof of truth. Even Nobel laureates can be wrong, and economic theories must be evaluated on their logical merits and empirical evidence."
  10

-- | Equivocation fallacy example
equivocationExample :: Fallacy  
equivocationExample = Fallacy
  Equivocation
  "The law requires justice. Justice means everyone gets what they deserve. Therefore, the law requires everyone to get what they deserve."
  "Equivocation - using 'justice' with different meanings in the same argument"
  "The word 'justice' is used with two different meanings: legal justice (following established law) and moral justice (deserved outcomes). These are related but distinct concepts, and the argument conflates them."
  15

-- | Straw Man fallacy example
strawManExample :: Fallacy
strawManExample = Fallacy
  StrawMan
  "You support universal basic income? So you want people to be lazy and never work again, destroying all productivity."
  "Straw Man - misrepresenting the opponent's position to make it easier to attack"
  "Universal basic income proposals typically aim to provide basic security while maintaining work incentives. The argument attacks an extreme version that most UBI advocates don't actually support."
  14

-- =============================================================================
-- LITERARY-INSPIRED DEMONS
-- =============================================================================

-- | Demon of Despair - Inspired by "No Longer Human"
-- Design: Represents substance abuse as escape from existential suffering
-- Note: Framed as cautionary example showing how avoidance of authentic suffering undermines growth
despairDemon :: Demon
despairDemon = Demon
  "demon_of_despair"
  "The Shade of Yozo Oba"  -- Protagonist from "No Longer Human"
  Despair
  "Why face this pain when you can simply... not feel it? This substance will make all existential suffering disappear. You'll finally be free from the burden of consciousness."
  Hedonist  -- Marks as someone who chooses escape over engagement
  "No Longer Human by Osamu Dazai"
  "Represents the philosophical problem of using substances to avoid authentic engagement with existential suffering. While providing temporary relief, it prevents the character development that comes from honestly confronting the human condition. This is a cautionary illustration of how escapism can become a trap that undermines genuine wisdom and growth."

-- | Demon of Conformity - Inspired by "Brave New World"
-- Design: Social pressure to abandon authentic thinking for comfortable consensus
conformityDemon :: Demon
conformityDemon = Demon
  "demon_of_conformity"
  "The Collective Voice"
  Conformity
  "Why struggle with difficult questions when everyone else has already figured it out? Join the consensus. Stop thinking so hard about things that don't matter. Be happy like everyone else."
  Sophist  -- Marks as someone who abandons independent reasoning
  "Brave New World by Aldous Huxley, The Crowd by Gustave Le Bon"
  "Represents the philosophical danger of abandoning critical thinking for social comfort. While conformity reduces immediate psychological stress, it prevents authentic moral development and can enable harmful group behaviors."

-- | Demon of Violence - Inspired by "Blood Meridian"
-- Design: Active nihilism through domination and force
violenceDemon :: Demon
violenceDemon = Demon
  "demon_of_violence"
  "The Judge's Shadow"  -- Reference to Judge Holden from Blood Meridian
  Violence
  "If nothing has inherent meaning, then create meaning through power. Dominate others to prove your significance. Violence is the most honest expression of will in a meaningless universe."
  Sophist  -- Marks as someone who uses philosophy to justify harm
  "Blood Meridian by Cormac McCarthy"
  "Represents active nihilism taken to its destructive extreme. This demon shows how philosophical nihilism can be corrupted into justification for causing harm. True nihilistic wisdom recognizes meaninglessness without using it as excuse for destructive behavior."

-- =============================================================================
-- UTILITY FUNCTIONS
-- =============================================================================

-- | Default player state for testing and initialization
defaultPlayerState :: PlayerState
defaultPlayerState = createNewPlayer "TestPlayer" Undecided

-- | Hash function for simple ID generation (would use proper UUID in production)
hash :: Text -> Int
hash = T.foldl' (\acc c -> acc * 31 + fromEnum c) 5381

-- | Checks if player meets prerequisites for a scenario
-- Design: Gating system ensuring narrative coherence
meetsPrerequisites :: PlayerState -> Maybe Prerequisite -> Bool
meetsPrerequisites _ Nothing = True
meetsPrerequisites player (Just prereq) =
  let alignmentMatch = case requiredAlignment prereq of
        Nothing -> True
        Just required -> philosophicalAlignment player == required
      authenticityMatch = value (authenticityMetric player) >= minAuthenticityScore prereq
      markerMatch = all (`elem` permanentMarkers (authenticityMetric player)) (requiredMarkers prereq)
  in alignmentMatch && authenticityMatch && markerMatch

-- | Temporary placeholder functions (would connect to actual database in full implementation)
getScenario :: Text -> IO Scenario
getScenario "trolley_problem" = return trolleyProblem
getScenario "platos_cave" = return platosCave
getScenario "resource_distribution" = return resourceDistribution
getScenario _ = return $ Scenario "unknown" "Unknown Scenario" "Scenario not found" [] "Error" Nothing

getSyllogism :: Text -> IO Syllogism
getSyllogism _ = return $ Syllogism "All men are mortal" "Socrates is a man" "Socrates is mortal" True Easy

getFallacy :: Text -> IO Fallacy  
getFallacy _ = return adHominemExample

getDemon :: Text -> IO Demon
getDemon "lilith_equivocation" = return lilithDemon
getDemon "succubus_hedonism" = return succubusDemon
getDemon "demon_of_despair" = return despairDemon
getDemon _ = return lilithDemon

getItem :: Text -> IO Item
getItem "ring_tantalus" = return ringOfTantalus
getItem "black_crown" = return blackCrown
getItem "soma_bottle" = return somaBottle
getItem _ = return ringOfTantalus

getCurrentEnemy :: PlayerState -> IO Enemy
getCurrentEnemy _ = return ghostOfDiogenes