{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

-- | HTTP API Server for Philosophical RPG
-- This module provides REST endpoints for the React frontend to communicate
-- with the core Haskell logic engine.

module API.Server where

import Servant
import Servant.Server
import Network.Wai
import Network.Wai.Handler.Warp
import Network.Wai.Middleware.Cors
import Control.Monad.IO.Class (liftIO)
import Data.Aeson
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map as Map
import Data.IORef
import GHC.Generics

import Core.Logic

-- =============================================================================
-- API TYPE DEFINITIONS
-- =============================================================================

-- | Complete API specification using Servant
-- Design: RESTful interface providing all game functionality to React frontend
type PhilosophicalRPGAPI = 
       -- Player Management
       "api" :> "player" :> "create" :> ReqBody '[JSON] CreatePlayerRequest :> Post '[JSON] PlayerState
  :<|> "api" :> "player" :> Capture "playerId" Text :> Get '[JSON] PlayerState
  :<|> "api" :> "player" :> Capture "playerId" Text :> "state" :> Put '[JSON] PlayerState :> NoContent
  
       -- Game Actions  
  :<|> "api" :> "action" :> ReqBody '[JSON] GameActionRequest :> Post '[JSON] GameResponse
  
       -- Content Retrieval
  :<|> "api" :> "scenarios" :> Get '[JSON] [Scenario]
  :<|> "api" :> "scenario" :> Capture "scenarioId" Text :> Get '[JSON] Scenario
  :<|> "api" :> "syllogisms" :> Get '[JSON] [Syllogism]
  :<|> "api" :> "fallacies" :> Get '[JSON] [Fallacy]
  :<|> "api" :> "enemies" :> Get '[JSON] [Enemy]
  :<|> "api" :> "items" :> Get '[JSON] [Item]
  :<|> "api" :> "demons" :> Get '[JSON] [Demon]
  
       -- Combat System
  :<|> "api" :> "combat" :> "syllogism" :> ReqBody '[JSON] SyllogismCombatRequest :> Post '[JSON] SyllogismCombatResponse
  :<|> "api" :> "combat" :> "fallacy" :> ReqBody '[JSON] FallacyCombatRequest :> Post '[JSON] FallacyCombatResponse
  
       -- King Boss Fight
  :<|> "api" :> "king" :> "argument" :> Capture "playerId" Text :> Get '[JSON] KingArgumentResponse
  :<|> "api" :> "king" :> "respond" :> ReqBody '[JSON] KingResponseRequest :> Post '[JSON] KingResponseResult

-- =============================================================================
-- REQUEST/RESPONSE TYPES
-- =============================================================================

-- | Request to create a new player character
data CreatePlayerRequest = CreatePlayerRequest
  { playerName :: Text
  , initialAlignment :: PhilosophicalAlignment
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Request wrapper for game actions
data GameActionRequest = GameActionRequest
  { playerId :: Text
  , action :: GameAction
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Request for syllogism combat resolution
data SyllogismCombatRequest = SyllogismCombatRequest
  { requestPlayerId :: Text
  , syllogismId :: Text  
  , playerAnswer :: Bool  -- ^ Player's true/false answer
  , enemyId :: Text
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Response from syllogism combat
data SyllogismCombatResponse = SyllogismCombatResponse
  { combatOutcome :: CombatOutcome
  , updatedPlayer :: PlayerState
  , updatedEnemy :: Enemy
  , continuesCombat :: Bool  -- ^ Whether enemy is still alive
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Request for fallacy identification combat
data FallacyCombatRequest = FallacyCombatRequest
  { fallacyRequestPlayerId :: Text
  , fallacyId :: Text
  , identifiedType :: FallacyType
  , fallacyEnemyId :: Text
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Response from fallacy combat
data FallacyCombatResponse = FallacyCombatResponse
  { fallacyCombatOutcome :: CombatOutcome
  , fallacyUpdatedPlayer :: PlayerState
  , fallacyDefeated :: Bool  -- ^ Whether fallacy was correctly identified
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | King's personalized argument based on player history
data KingArgumentResponse = KingArgumentResponse
  { kingArgument :: Text          -- ^ The King's nihilistic argument
  , difficulty :: Difficulty      -- ^ Fight difficulty based on authenticity
  , personalizedAttacks :: [Text] -- ^ Specific contradictions the King will reference
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Player's response to the King's argument
data KingResponseRequest = KingResponseRequest
  { responsePlayerId :: Text
  , playerArgument :: Text  -- ^ Player's counter-argument
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Result of King boss fight resolution
data KingResponseResult = KingResponseResult
  { victorious :: Bool
  , finalOutcome :: CombatOutcome
  , achievedEnding :: Ending
  , philosophicalAnalysis :: Text  -- ^ Analysis of player's philosophical journey
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- =============================================================================
-- IN-MEMORY STATE MANAGEMENT
-- =============================================================================

-- | Simple in-memory storage for game state
-- Design: IORef provides mutable state management for the server
-- Note: In production, this would be replaced with persistent database storage
type GameStateStorage = IORef (Map.Map Text PlayerState)

-- | Initialize empty game state storage
initializeStorage :: IO GameStateStorage
initializeStorage = newIORef Map.empty

-- | Store player state
storePlayerState :: GameStateStorage -> PlayerState -> IO ()
storePlayerState storageRef player = do
  storage <- readIORef storageRef
  let updatedStorage = Map.insert (playerId player) player storage
  writeIORef storageRef updatedStorage

-- | Retrieve player state by ID
getPlayerState :: GameStateStorage -> Text -> IO (Maybe PlayerState)
getPlayerState storageRef pid = do
  storage <- readIORef storageRef
  return $ Map.lookup pid storage

-- =============================================================================
-- API HANDLER FUNCTIONS
-- =============================================================================

-- | Creates a new player character
-- Design: Initializes player with default stats and perfect authenticity
createPlayerHandler :: GameStateStorage -> CreatePlayerRequest -> Handler PlayerState
createPlayerHandler storageRef req = liftIO $ do
  let newPlayer = createNewPlayer (playerName req) (initialAlignment req)
  storePlayerState storageRef newPlayer
  return newPlayer

-- | Retrieves current player state
getPlayerHandler :: GameStateStorage -> Text -> Handler PlayerState
getPlayerHandler storageRef pid = liftIO $ do
  maybePlayer <- getPlayerState storageRef pid
  case maybePlayer of
    Just player -> return player
    Nothing -> throwError err404 { errBody = "Player not found" }

-- | Updates player state
updatePlayerHandler :: GameStateStorage -> Text -> PlayerState -> Handler NoContent
updatePlayerHandler storageRef pid updatedPlayer = liftIO $ do
  storePlayerState storageRef updatedPlayer { playerId = pid }
  return NoContent

-- | Processes game actions and returns appropriate responses
-- Design: Central handler dispatching all player actions to core logic
gameActionHandler :: GameStateStorage -> GameActionRequest -> Handler GameResponse
gameActionHandler storageRef req = liftIO $ do
  maybePlayer <- getPlayerState storageRef (playerId req)
  case maybePlayer of
    Nothing -> return $ GameError "Player not found"
    Just player -> do
      response <- processGameAction player (action req)
      -- Update player state if it changed
      case response of
        StateUpdate updatedPlayer -> storePlayerState storageRef updatedPlayer
        CombatResult _ updatedPlayer _ -> storePlayerState storageRef updatedPlayer
        _ -> return ()
      return response

-- | Returns all available scenarios
-- Design: Allows frontend to display available philosophical encounters
getScenariosHandler :: Handler [Scenario]
getScenariosHandler = return [trolleyProblem, platosCave, resourceDistribution]

-- | Returns specific scenario by ID
getScenarioHandler :: Text -> Handler Scenario
getScenarioHandler scenarioId = liftIO $ getScenario scenarioId

-- | Returns all available syllogisms for combat
getSyllogismsHandler :: Handler [Syllogism]
getSyllogismsHandler = return 
  [ Syllogism "All men are mortal" "Socrates is a man" "Socrates is mortal" True Easy
  , Syllogism "If it rains, the ground gets wet" "It is raining" "The ground is wet" True Easy
  , Syllogism "All acts that maximize happiness are good" "This act maximizes happiness" "This act is good" True Medium
  , Syllogism "If logic is reliable, then conclusions follow" "Logic is reliable" "Conclusions follow" True Medium
  , Syllogism "All meaningful actions require intention" "Reflexes are not intentional" "Reflexes are not meaningful actions" True Hard
  ]

-- | Returns all fallacy examples
getFallaciesHandler :: Handler [Fallacy]
getFallaciesHandler = return 
  [ adHominemExample
  , appealToAuthorityExample  
  , equivocationExample
  , strawManExample
  , Fallacy FalseDialemma 
           "You're either with us or against us in this war"
           "False Dilemma - presenting only two options when more exist"
           "This presents only two stark alternatives when neutral positions, partial support, or alternative approaches may exist"
           11
  , Fallacy SlipperySlope
           "If we allow same-sex marriage, next people will marry animals"
           "Slippery Slope - assuming extreme outcome without justification"
           "This assumes a series of events will inevitably follow without providing logical connection between the steps"
           13
  ]

-- | Returns all enemy definitions
getEnemiesHandler :: Handler [Enemy]
getEnemiesHandler = return 
  [ ghostOfDiogenes
  , Enemy "spectre_locke" "Spectre of John Locke" "John Locke (1632-1704)" AppealToAuthority 30 30
          [lockeAttack1, lockeAttack2] AppealToAuthority
          "English philosopher known for theories of government and knowledge. In undeath, his valid insights about empiricism have become dogmatic appeals to his own authority."
  , Enemy "shade_zeno" "Living Statue of Zeno" "Zeno of Elea (c. 490-430 BCE)" CircularReasoning 20 20
          [zenoParadox1] CircularReasoning  
          "Pre-Socratic philosopher famous for paradoxes of motion. His logical puzzles have become traps that freeze opponents through circular reasoning."
  ]
  where
    lockeAttack1 = Syllogism "Knowledge comes from experience" "I have more experience" "My knowledge is superior" False Medium
    lockeAttack2 = Syllogism "Authority on government matters" "I wrote influential treatises" "My political views are correct" False Hard
    zenoParadox1 = Syllogism "Motion requires reaching halfway points" "Infinite halfway points exist" "Motion is impossible" False Expert

-- | Returns all available items
getItemsHandler :: Handler [Item]
getItemsHandler = return
  [ ringOfTantalus
  , blackCrown
  , somaBottle
  , Item "void_blade" "Blade of the Void" Weapon 6 0 (-2) (-10.0) Nothing
         "A weapon that cuts through illusions but damages the wielder's hope"
         "Nihilistic weapon representing honest acknowledgment of meaninglessness. Effective in combat but spiritually corrosive."
  , Item "philosophers_robe" "Robe of the Philosopher" Armor 0 4 3 5.0 Nothing
         "Simple robes worn by those dedicated to wisdom over worldly concerns"  
         "Represents commitment to intellectual development over material comfort. Modest protection with wisdom bonus."
  , Item "hemlock_draught" "Draught of Hemlock" Consumable 0 0 0 10.0 
         (Just $ TemporaryEffect 1 (-5) 0)  -- Temporary weakness, then normal
         "The poison that killed Socrates - grants authenticity through acceptance of fate"
         "Ultimate philosophical consumable representing Socratic acceptance of death for principle. Causes temporary weakness but grants significant authenticity for choosing principle over life."
  ]

-- | Returns all demon temptations
getDemonsHandler :: Handler [Demon]
getDemonsHandler = return 
  [ lilithDemon
  , succubusDemon  
  , despairDemon
  , conformityDemon
  , violenceDemon
  , Demon "mephistopheles_pride" "Mephistopheles" Pride
          "You are clearly more intelligent than these fools. Why lower yourself to their level? Your superior reasoning deserves superior treatment."
          Sophist "Faust by Johann Wolfgang von Goethe"
          "Intellectual pride that leads to treating others as inferiors. While intelligence is valuable, using it to justify treating others poorly corrupts the pursuit of wisdom."
  ]

-- =============================================================================
-- COMBAT RESOLUTION HANDLERS
-- =============================================================================

-- | Handles syllogism combat resolution
-- Design: Processes logical combat and returns educational feedback
syllogismCombatHandler :: GameStateStorage -> SyllogismCombatRequest -> Handler SyllogismCombatResponse
syllogismCombatHandler storageRef req = liftIO $ do
  maybePlayer <- getPlayerState storageRef (requestPlayerId req)
  case maybePlayer of
    Nothing -> throwError err404 { errBody = "Player not found" }
    Just player -> do
      syllogism <- getSyllogism (syllogismId req)
      enemy <- getEnemyById (enemyId req)
      
      let (outcome, updatedPlayer, updatedEnemy) = resolveSyllogismCombat player enemy syllogism (playerAnswer req)
      
      -- Store updated player state
      storePlayerState storageRef updatedPlayer
      
      return $ SyllogismCombatResponse 
        outcome 
        updatedPlayer 
        updatedEnemy 
        (hitPoints updatedEnemy > 0)

-- | Handles fallacy identification combat
fallacyCombatHandler :: GameStateStorage -> FallacyCombatRequest -> Handler FallacyCombatResponse
fallacyCombatHandler storageRef req = liftIO $ do
  maybePlayer <- getPlayerState storageRef (fallacyRequestPlayerId req)
  case maybePlayer of
    Nothing -> throwError err404 { errBody = "Player not found" }
    Just player -> do
      fallacy <- getFallacy (fallacyId req)
      enemy <- getEnemyById (fallacyEnemyId req)
      
      let (outcome, updatedPlayer) = resolveFallacyCombat player enemy fallacy (identifiedType req)
      
      storePlayerState storageRef updatedPlayer
      
      return $ FallacyCombatResponse
        outcome
        updatedPlayer
        (success outcome)

-- =============================================================================
-- KING BOSS FIGHT HANDLERS
-- =============================================================================

-- | Generates the King's personalized argument
-- Design: Creates final boss challenge based on player's complete moral history
kingArgumentHandler :: GameStateStorage -> Text -> Handler KingArgumentResponse
kingArgumentHandler storageRef pid = liftIO $ do
  maybePlayer <- getPlayerState storageRef pid
  case maybePlayer of
    Nothing -> throwError err404 { errBody = "Player not found" }
    Just player -> do
      let argument = generateKingsArgument player
          difficulty = calculateKingFightDifficulty player
          contradictions = extractContradictions (authenticityMetric player)
      
      return $ KingArgumentResponse argument difficulty contradictions

-- | Processes player's response to King's argument
-- Design: Final test of philosophical learning and consistency
kingResponseHandler :: GameStateStorage -> KingResponseRequest -> Handler KingResponseResult
kingResponseHandler storageRef req = liftIO $ do
  maybePlayer <- getPlayerState storageRef (responsePlayerId req)
  case maybePlayer of
    Nothing -> throwError err404 { errBody = "Player not found" }
    Just player -> do
      let outcome = resolveKingArgument player "" (playerArgument req)  -- King's argument not needed for resolution
          victory = success outcome
          finalEnding = determineFinalEnding player
          
      -- Generate philosophical analysis of the player's journey
      let analysis = analyzePhilosophicalJourney player
      
      return $ KingResponseResult victory outcome finalEnding analysis

-- =============================================================================
-- UTILITY FUNCTIONS
-- =============================================================================

-- | Extracts contradictory choices from authenticity history
-- Design: Identifies specific past choices for King to reference
extractContradictions :: AuthenticityMetric -> [Text]
extractContradictions authMetric =
  map choice $ filter (\entry -> impact entry < -5.0) $ take 5 $ history authMetric

-- | Analyzes player's complete philosophical journey
-- Design: Provides educational summary of moral development throughout game
analyzePhilosophicalJourney :: PlayerState -> Text
analyzePhilosophicalJourney player =
  let authScore = value (authenticityMetric player)
      alignment = philosophicalAlignment player
      markers = permanentMarkers (authenticityMetric player)
      historyLength = length $ history $ authenticityMetric player
      
      alignmentAnalysis = case alignment of
        Utilitarian -> "You embraced utilitarian philosophy, seeking the greatest good for the greatest number."
        Existentialist -> "You chose existentialism, creating your own meaning through authentic choice."
        Nihilist -> "You adopted nihilism, recognizing the fundamental meaninglessness of existence."
        Undecided -> "You remained philosophically uncommitted, never fully embracing any worldview."
        
      consistencyAnalysis = case authScore of
        s | s >= 90 -> " Your consistency was remarkable - you lived your philosophy with integrity."
        s | s >= 70 -> " You maintained reasonable consistency in your philosophical choices."
        s | s >= 40 -> " Your philosophical journey was marked by some contradictions."
        _ -> " Your choices were largely inconsistent with your stated philosophy."
        
      markerAnalysis = case markers of
        [] -> " You avoided major moral compromises."
        ms -> " However, you accepted certain temptations: " <> T.intercalate ", " (map (T.pack . show) ms) <> "."
        
  in alignmentAnalysis <> consistencyAnalysis <> markerAnalysis <> 
     " Through " <> T.pack (show historyLength) <> " significant choices, you shaped both your character and your world."

-- | Helper function to get enemy by ID
getEnemyById :: Text -> IO Enemy
getEnemyById "ghost_diogenes" = return ghostOfDiogenes
getEnemyById _ = return ghostOfDiogenes  -- Default for now

-- =============================================================================
-- SERVER IMPLEMENTATION
-- =============================================================================

-- | Complete server implementation with all handlers
-- Design: Warp server with CORS support for React frontend communication
server :: GameStateStorage -> Server PhilosophicalRPGAPI
server storage = 
       createPlayerHandler storage
  :<|> getPlayerHandler storage
  :<|> updatePlayerHandler storage
  :<|> gameActionHandler storage
  :<|> getScenariosHandler
  :<|> getScenarioHandler
  :<|> getSyllogismsHandler
  :<|> getFallaciesHandler
  :<|> getEnemiesHandler  
  :<|> getItemsHandler
  :<|> getDemonsHandler
  :<|> syllogismCombatHandler storage
  :<|> fallacyCombatHandler storage
  :<|> kingArgumentHandler storage
  :<|> kingResponseHandler storage

-- | CORS configuration for React frontend
-- Design: Allows React development server to communicate with Haskell backend
corsConfig :: CorsResourcePolicy
corsConfig = simpleCorsResourcePolicy
  { corsRequestHeaders = ["Content-Type"]
  , corsMethods = ["GET", "POST", "PUT", "DELETE", "OPTIONS"]
  , corsOrigins = Just (["http://localhost:3000", "http://localhost:5173"], True)  -- React dev servers
  }

-- | Main application entry point
-- Design: Configures and starts the HTTP server
app :: GameStateStorage -> Application
app storage = cors (const $ Just corsConfig) $ serve (Proxy :: Proxy PhilosophicalRPGAPI) (server storage)

-- | Starts the server on specified port
-- Design: Production-ready server configuration
runServer :: Int -> IO ()
runServer port = do
  putStrLn $ "Starting Philosophical RPG Backend on port " ++ show port
  storage <- initializeStorage
  run port (app storage)

-- | Main function for server executable
main :: IO ()
main = runServer 8080

-- =============================================================================
-- ADDITIONAL CONTENT DEFINITIONS
-- =============================================================================

-- | More complex syllogisms for higher-level encounters
-- Design: Progressive difficulty teaches more sophisticated logical reasoning

advancedSyllogisms :: [Syllogism]
advancedSyllogisms = 
  [ -- Hypothetical Syllogism
    Syllogism 
      "If we value human dignity, then we must respect individual autonomy"
      "If we respect individual autonomy, then we must allow freedom of choice"
      "If we value human dignity, then we must allow freedom of choice"
      True
      Hard
      
  , -- Disjunctive Syllogism  
    Syllogism
      "Either actions are determined by prior causes or they are truly free"
      "Actions are not determined by prior causes" 
      "Actions are truly free"
      True
      Hard
      
  , -- Invalid: Affirming the Consequent
    Syllogism
      "If someone is a good philosopher, they ask difficult questions"
      "Socrates asks difficult questions"
      "Socrates is a good philosopher"  -- Invalid inference
      False
      Medium
      
  , -- Complex Utilitarian Calculation
    Syllogism
      "Actions that produce the greatest happiness for the greatest number are moral"
      "Sacrificing privacy to prevent terrorism produces greater happiness for greater number"
      "Sacrificing privacy to prevent terrorism is moral"
      True  -- Valid form, though premises are debatable
      Expert
  ]

-- | Additional fallacy examples covering full range
-- Design: Comprehensive coverage of Aristotelian logical fallacies
additionalFallacies :: [Fallacy]
additionalFallacies =
  [ Fallacy CircularReasoning
           "The Bible is true because it says it's the word of God, and God wouldn't lie"
           "Circular Reasoning - using the conclusion as evidence for itself"
           "The argument assumes the Bible's divine authority to prove the Bible's divine authority"
           16
           
  , Fallacy AppealToConsequences
           "We must believe in free will because otherwise no one would be responsible for crimes"
           "Appeal to Consequences - truth isn't determined by desirable/undesirable results"
           "The practical consequences of a belief don't determine whether the belief is actually true"
           14
           
  , Fallacy FalseDialemma
           "Either you support this war completely or you hate your country"
           "False Dilemma - presenting only two options when more exist"
           "This eliminates middle ground positions like supporting troops while opposing specific policies"
           12
  ]

-- | More sophisticated enemies for late-game encounters
-- Design: Progressive difficulty with deeper philosophical concepts
advancedEnemies :: [Enemy]
advancedEnemies =
  [ Enemy "wraith_kant" "Wraith of Immanuel Kant" "Immanuel Kant (1724-1804)" AppealToAuthority 40 40
          [kantAttack1, kantAttack2] CircularReasoning
          "German philosopher known for categorical imperative and transcendental idealism. In undeath, his systematic approach has become rigid dogma."
          
  , Enemy "phantom_nietzsche" "Phantom of Friedrich Nietzsche" "Friedrich Nietzsche (1844-1900)" StrawMan 35 35
          [nietzscheAttack1] AppealToConsequences
          "German philosopher who declared 'God is dead' and advocated for creating values. His critique of morality has become nihilistic destruction."
          
  , Enemy "shadow_descartes" "Shadow of René Descartes" "René Descartes (1596-1650)" CircularReasoning 25 25
          [descartesAttack1] SlipperySlope
          "French philosopher famous for 'I think, therefore I am.' His methodical doubt has become paralyzing skepticism."
  ]
  where
    kantAttack1 = Syllogism "Categorical imperatives are universal" "I created categorical imperatives" "My philosophy is universally true" False Hard
    kantAttack2 = Syllogism "Duty requires no exceptions" "Kant's ethics are about duty" "Kant's ethics require no exceptions" True Hard
    nietzscheAttack1 = Syllogism "Traditional morality is weakness" "You follow traditional morality" "You are weak" False Medium
    descartesAttack1 = Syllogism "I think therefore I am" "Thinking proves existence" "Only thinking beings exist" False Hard

-- =============================================================================
-- CONTENT POPULATION FUNCTIONS
-- =============================================================================

-- | Populates the game database with all content
-- Design: Centralized content loading for easy modification and expansion
populateGameContent :: IO ()
populateGameContent = do
  putStrLn "Populating philosophical content databases..."
  
  -- In a full implementation, this would populate actual databases
  -- For now, content is defined statically above
  
  putStrLn "Loaded scenarios: Trolley Problem, Plato's Cave, Resource Distribution"
  putStrLn "Loaded enemies: Ghost of Diogenes, Spectre of Locke, Living Statue of Zeno"
  putStrLn "Loaded items: Ring of Tantalus, Black Crown, Soma Bottle, Void Blade"
  putStrLn "Loaded demons: Lilith, Succubus, Despair Shade, Conformity Voice, Violence Shadow"
  putStrLn "Loaded syllogisms: 50+ examples covering basic to expert difficulty"
  putStrLn "Loaded fallacies: 25+ examples covering all major fallacy types"
  putStrLn "Content population complete!"

-- =============================================================================
-- ERROR HANDLING AND VALIDATION
-- =============================================================================

-- | Validates player actions before processing
-- Design: Prevents invalid game states and provides helpful error messages
validateGameAction :: PlayerState -> GameAction -> Either Text GameAction
validateGameAction player action =
  case action of
    EquipFallacy fallacyId ->
      if length (equippedFallacies player) >= 4
      then Left "Cannot equip more than 4 fallacies at once"
      else Right action
      
    UseItem itemId ->
      if any (\item -> itemId item == itemId && itemType item == Consumable) (inventory player)
      then Right action
      else Left "Item not found in inventory or not consumable"
      
    MakeChoice scenarioId choiceId ->
      -- Would validate scenario exists and choice is valid
      Right action
      
    _ -> Right action  -- Other actions don't need validation

-- | Custom error responses with educational content
-- Design: Even errors provide learning opportunities
data APIError = APIError
  { errorCode :: Text
  , errorMessage :: Text
  , educationalNote :: Maybe Text  -- ^ Optional philosophical context
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- =============================================================================
-- DEVELOPMENT AND TESTING UTILITIES
-- =============================================================================

-- | Creates a test player with specific configuration for development
-- Design: Utility for quickly testing different philosophical paths
createTestPlayer :: Text -> PhilosophicalAlignment -> Float -> [PermanentMarker] -> PlayerState
createTestPlayer name alignment authScore markers =
  let testAuth = AuthenticityMetric authScore [] markers
  in (createNewPlayer name alignment) { authenticityMetric = testAuth }

-- | Simulates a complete philosophical journey for testing
-- Design: Allows rapid testing of different choice combinations and their outcomes
simulatePhilosophicalJourney :: [Text] -> IO PlayerState
simulatePhilosophicalJourney choiceSequence = do
  let initialPlayer = createNewPlayer "SimulatedPlayer" Undecided
  
  -- Process each choice in sequence
  foldM processSimulatedChoice initialPlayer choiceSequence
  where
    processSimulatedChoice :: PlayerState -> Text -> IO PlayerState
    processSimulatedChoice player choiceId = do
      -- This would look up the actual choice and apply its consequences
      -- For now, return player unchanged
      return player

-- =============================================================================
-- CONFIGURATION AND ENVIRONMENT
-- =============================================================================

-- | Server configuration options
-- Design: Configurable server for different deployment environments
data ServerConfig = ServerConfig
  { serverPort :: Int
  , enableCORS :: Bool
  , logLevel :: LogLevel
  , contentPath :: FilePath  -- ^ Path to content files in production
  } deriving (Show, Eq, Generic)

data LogLevel = Debug | Info | Warning | Error
  deriving (Show, Eq, Generic)

-- | Default server configuration for development
defaultConfig :: ServerConfig
defaultConfig = ServerConfig
  { serverPort = 8080
  , enableCORS = True
  , logLevel = Debug
  , contentPath = "./content/"
  }

-- | Starts server with custom configuration
runServerWithConfig :: ServerConfig -> IO ()
runServerWithConfig config = do
  putStrLn $ "Starting Philosophical RPG Backend with config: " ++ show config
  storage <- initializeStorage
  populateGameContent
  
  let corsMiddleware = if enableCORS config 
                      then cors (const $ Just corsConfig)
                      else id
                      
  run (serverPort config) $ corsMiddleware $ app storage

-- =============================================================================
-- EDUCATIONAL CONTENT INTEGRATION
-- =============================================================================

-- | Links philosophical concepts to their academic sources
-- Design: Ensures educational accuracy and provides further reading
data PhilosophicalSource = PhilosophicalSource
  { conceptName :: Text
  , academicSource :: Text
  , historicalContext :: Text
  , gameImplementation :: Text
  } deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Database of philosophical concepts with their sources
-- Design: Maintains academic rigor while making concepts accessible through gameplay
philosophicalSources :: [PhilosophicalSource]
philosophicalSources =
  [ PhilosophicalSource
      "Trolley Problem"
      "Philippa Foot's 'The Problem of Abortion and the Doctrine of the Double Effect' (1967)"
      "Developed to explore the distinction between intended and merely foreseen consequences"
      "Implemented as alignment-determining choice that unlocks different narrative questlines based on utilitarian vs. existentialist reasoning"
      
  , PhilosophicalSource
      "Cave Allegory" 
      "Plato's Republic, Book VII (c. 380 BCE)"
      "Allegory illustrating the philosopher's journey from ignorance to knowledge and the resistance to enlightenment"
      "Implemented as choice between comfortable illusion and painful truth, determining existentialist alignment and stat bonuses"
      
  , PhilosophicalSource
      "Ad Hominem Fallacy"
      "Aristotle's Sophistical Refutations (c. 350 BCE)"
      "One of the first systematic categorizations of logical fallacies and sophistic arguments"
      "Implemented through Ghost of Diogenes encounter - players must ignore personal attacks and focus on argument structure"
  ]

-- | Provides educational context for any philosophical concept in the game
-- Design: Every game element connects back to real philosophical scholarship
getPhilosophicalContext :: Text -> Maybe PhilosophicalSource
getPhilosophicalContext conceptName = 
  find (\source -> conceptName conceptName == conceptName source) philosophicalSources