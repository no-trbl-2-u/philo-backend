# Comprehensive Test Suite
## Philosophical RPG: Test-Driven Development Plan

This document outlines the complete test suite for our philosophical RPG, organized by system components and testing layers. Tests are written before implementation to ensure robust, correct behavior.

---

## Backend Tests (Haskell)

### 1. Core Logic Tests

#### Syllogism Validation Tests
```haskell
-- Test file: test/LogicSpec.hs

describe "Syllogism Validation" $ do
  it "validates correct Modus Ponens syllogism" $ do
    let syllogism = Syllogism 
          "If it rains, then the ground is wet"
          "It is raining" 
          "The ground is wet"
          True
          Easy
    validateSyllogism syllogism `shouldBe` True

  it "rejects invalid syllogism with affirming consequent" $ do
    let syllogism = Syllogism
          "If it rains, then the ground is wet"
          "The ground is wet"
          "It is raining"  -- Invalid: affirming consequent
          False
          Easy  
    validateSyllogism syllogism `shouldBe` False

  it "validates complex philosophical syllogism" $ do
    let syllogism = Syllogism
          "All actions that maximize happiness for the greatest number are moral"
          "Sacrificing one to save five maximizes happiness for the greatest number"
          "Sacrificing one to save five is moral"
          True
          Hard
    validateSyllogism syllogism `shouldBe` True

  it "handles edge cases with empty premises" $ do
    let syllogism = Syllogism "" "" "Invalid conclusion" False Easy
    validateSyllogism syllogism `shouldBe` False
```

**Test Rationale**: These tests ensure the logical foundation is mathematically sound. The game's core premise depends on accurate logical validation.

---

#### Fallacy Identification Tests
```haskell
-- Test file: test/FallacySpec.hs

describe "Fallacy Identification" $ do
  it "correctly identifies Ad Hominem fallacy" $ do
    let fallacy = Fallacy
          AdHominem
          "You're wrong about ethics because you're just a poor student"
          "Ad Hominem - attacking the person rather than the argument"
          "This attacks the speaker's economic status rather than addressing the ethical claim"
          15
    identifyFallacy fallacy AdHominem `shouldBe` True
    identifyFallacy fallacy AppealToAuthority `shouldBe` False

  it "correctly identifies Appeal to Authority fallacy" $ do
    let fallacy = Fallacy
          AppealToAuthority
          "This economic policy is correct because Nobel laureate Milton Friedman supported it"
          "Appeal to Authority - expertise in one area doesn't guarantee correctness in all areas"
          "Authority alone is insufficient evidence for truth"
          12
    identifyFallacy fallacy AppealToAuthority `shouldBe` True

  it "correctly identifies Equivocation fallacy" $ do
    let fallacy = Fallacy
          Equivocation
          "The law requires justice. Justice is fairness. Therefore, the law requires fairness."
          "Equivocation - 'justice' used with different meanings"
          "Justice as legal concept vs. justice as moral concept are conflated"
          18
    identifyFallacy fallacy Equivocation `shouldBe` True
```

**Test Rationale**: Fallacy identification is the defensive component of logical combat. Accurate identification determines whether players can counter enemy attacks.

---

### 2. AuthenticityMetric Tests

#### State Transition Tests
```haskell
-- Test file: test/AuthenticitySpec.hs

describe "AuthenticityMetric State Transitions" $ do
  it "reduces authenticity for contradictory choices" $ do
    let initialPlayer = defaultPlayerState { philosophicalAlignment = Utilitarian }
    let selfishChoice = Choice "selfish1" "Take all the money for yourself" 
                              Nihilist (-15.0) [] "Contradicts utilitarian values"
    let updatedMetric = applyChoice initialPlayer selfishChoice
    value (authenticityMetric updatedMetric) `shouldBe` 85.0  -- Started at 100.0

  it "maintains authenticity for consistent choices" $ do
    let initialPlayer = defaultPlayerState { philosophicalAlignment = Utilitarian }
    let utilChoice = Choice "util1" "Distribute resources equally"
                           Utilitarian 0.0 [] "Consistent with utilitarian values"
    let updatedMetric = applyChoice initialPlayer utilChoice
    value (authenticityMetric updatedMetric) `shouldBe` 100.0

  it "logs all choices in history" $ do
    let initialPlayer = defaultPlayerState
    let choice = Choice "test1" "Test choice" Utilitarian (-5.0) [] "Test reason"
    let updatedPlayer = applyChoice initialPlayer choice
    length (history (authenticityMetric updatedPlayer)) `shouldBe` 1

  it "applies permanent markers for severe contradictions" $ do
    let lilithChoice = Choice "lilith1" "Accept Lilith's ambiguous contract"
                             Nihilist (-30.0) [AddMarker Hypocrite] "Accepting deceptive deal"
    let updatedPlayer = applyChoice defaultPlayerState lilithChoice
    permanentMarkers (authenticityMetric updatedPlayer) `shouldContain` [Hypocrite]

  it "caps authenticity at 0 for permanent markers" $ do
    let player = defaultPlayerState { authenticityMetric = AuthenticityMetric 10.0 [] [Hypocrite] }
    let badChoice = Choice "bad1" "Another lie" Nihilist (-20.0) [] "More deception"
    let updated = applyChoice player badChoice
    value (authenticityMetric updated) `shouldBe` 0.0  -- Can't go below 0
```

**Test Rationale**: The AuthenticityMetric is the spiritual "hit points" of the game. These tests ensure moral choices have correct mechanical consequences.

---

### 3. Combat Resolution Tests

#### Logical Combat Tests
```haskell
-- Test file: test/CombatSpec.hs

describe "Logical Combat Resolution" $ do
  it "resolves successful syllogism as player attack" $ do
    let player = defaultPlayerState { body = 10, mind = 15 }
    let enemy = ghostOfDiogenes  -- Ad Hominem specialist
    let correctSyllogism = validModusPonens
    let result = resolveSyllogismCombat player enemy correctSyllogism True
    success (combatOutcome result) `shouldBe` True
    hitPoints (enemyState result) `shouldSatisfy` (< maxHitPoints enemy)

  it "resolves failed syllogism as enemy attack" $ do
    let player = defaultPlayerState { hitPoints = 20 }
    let enemy = spectreOfLocke  -- Appeal to Authority specialist
    let incorrectAnswer = False
    let result = resolveSyllogismCombat player enemy validSyllogism incorrectAnswer
    success (combatOutcome result) `shouldBe` False
    hitPoints (playerState result) `shouldSatisfy` (< 20)

  it "applies damage based on mind stat and difficulty" $ do
    let highMindPlayer = defaultPlayerState { mind = 18 }
    let lowMindPlayer = defaultPlayerState { mind = 5 }
    let hardSyllogism = Syllogism "premise1" "premise2" "conclusion" True Hard
    
    -- Higher mind stat should deal more damage
    let highResult = resolveSyllogismCombat highMindPlayer ghostOfDiogenes hardSyllogism True
    let lowResult = resolveSyllogismCombat lowMindPlayer ghostOfDiogenes hardSyllogism True
    
    damage (combatOutcome highResult) `shouldSatisfy` (> damage (combatOutcome lowResult))

  it "provides educational explanations for failed attempts" $ do
    let result = resolveSyllogismCombat defaultPlayerState ghostOfDiogenes validSyllogism False
    explanation (combatOutcome result) `shouldSatisfy` (not . null)
    explanation (combatOutcome result) `shouldContain` "syllogism"
```

**Test Rationale**: Combat is where logical learning meets mechanical consequences. These tests ensure the educational and gameplay elements work together correctly.

---

#### Fallacy Combat Tests
```haskell
describe "Fallacy Combat Resolution" $ do
  it "resolves successful fallacy identification as defense" $ do
    let player = defaultPlayerState { heart = 12 }
    let adHominemAttack = Fallacy AdHominem 
          "Your argument is wrong because you dress poorly"
          "Ad Hominem - attacking person not argument"
          "Personal appearance is irrelevant to argument validity"
          10
    let result = resolveFallacyCombat player adHominemAttack AdHominem
    success (combatOutcome result) `shouldBe` True
    -- Player should take no damage when correctly identifying fallacy
    hitPoints (playerState result) `shouldBe` hitPoints player

  it "resolves failed fallacy identification as enemy success" $ do
    let player = defaultPlayerState { hitPoints = 20 }
    let strawManAttack = Fallacy StrawMan
          "You say we should have universal healthcare, but you just want free stuff"
          "Straw Man - misrepresenting opponent's position"
          "Oversimplifies complex policy position into selfish motivation"
          12
    let result = resolveFallacyCombat player strawManAttack AdHominem  -- Wrong identification
    success (combatOutcome result) `shouldBe` False
    hitPoints (playerState result) `shouldBe` 8  -- 20 - 12 damage

  it "provides educational feedback for fallacy encounters" $ do
    let result = resolveFallacyCombat defaultPlayerState adHominemFallacy AppealToAuthority
    explanation (combatOutcome result) `shouldContain` "Ad Hominem"
    explanation (combatOutcome result) `shouldContain` "person rather than argument"
```

**Test Rationale**: Fallacy identification forms the defensive layer of combat. Players must learn to recognize flawed reasoning to survive intellectual battles.

---

### 4. Demon Temptation Tests

#### Temptation Resistance Tests
```haskell
-- Test file: test/TemptationSpec.hs

describe "Demon Temptation System" $ do
  it "applies permanent marker when accepting Lilith's equivocation" $ do
    let player = defaultPlayerState
    let lilith = Demon "lilith1" "Lilith" Equivocation 
                      "Sign this contract for great power..."
                      undefined  -- Function not testable directly
                      Hypocrite
                      "Paradise Lost"
                      "The danger of ambiguous agreements"
    let result = acceptTemptation player lilith
    permanentMarkers (authenticityMetric result) `shouldContain` [Hypocrite]
    value (authenticityMetric result) `shouldSatisfy` (< 100.0)

  it "provides temporary benefit when accepting Succubus temptation" $ do
    let player = defaultPlayerState { body = 10, mind = 10, heart = 10 }
    let succubus = Demon "succubus1" "Succubus" Hedonism
                        "Indulge in pleasure, gain strength..."
                        undefined
                        Hedonist  
                        "Various mythologies"
                        "Short-term pleasure vs. long-term consequences"
    let result = acceptTemptation player succubus
    -- Should get temporary stat boost
    body result `shouldSatisfy` (> 10)
    -- But permanent marker applied
    permanentMarkers (authenticityMetric result) `shouldContain` [Hedonist]

  it "maintains authenticity when rejecting temptation" $ do
    let player = defaultPlayerState
    let result = rejectTemptation player lilithDemon
    value (authenticityMetric result) `shouldBe` 100.0
    permanentMarkers (authenticityMetric result) `shouldBe` []

  it "applies philosophy-specific temptation resistance bonuses" $ do
    let utilPlayer = defaultPlayerState { philosophicalAlignment = Utilitarian }
    let existPlayer = defaultPlayerState { philosophicalAlignment = Existentialist }
    
    -- Utilitarian should resist hedonistic temptations better
    let utilResult = calculateTemptationResistance utilPlayer HedonismTemptation
    let existResult = calculateTemptationResistance existPlayer HedonismTemptation
    
    utilResult `shouldSatisfy` (> existResult)
```

**Test Rationale**: Temptation encounters test the player's commitment to their philosophical principles. These tests ensure that resistance/acceptance has appropriate mechanical consequences.

---

### 5. Philosophical Scenario Tests

#### Thought Experiment Tests
```haskell
-- Test file: test/ScenarioSpec.hs

describe "Philosophical Scenarios" $ do
  it "handles Trolley Problem utilitarian choice correctly" $ do
    let player = defaultPlayerState { philosophicalAlignment = Undecided }
    let trolleyScenario = Scenario "trolley1" "The Trolley Problem"
          "A runaway trolley will kill five people. You can pull a lever to divert it, killing one person instead."
          [utilChoice, existChoice, nihilChoice]
          "Classic utilitarian ethics thought experiment"
          Nothing
          
    let utilChoice = Choice "util_trolley" "Pull the lever - save five lives"
                           Utilitarian 5.0 [UnlockQuestline "utilitarian_path"] 
                           "Greatest good for greatest number"
                           
    let result = resolveScenario player trolleyScenario "util_trolley"
    philosophicalAlignment (playerState result) `shouldBe` Utilitarian
    value (authenticityMetric (playerState result)) `shouldBe` 105.0

  it "handles Cave Allegory existentialist choice correctly" $ do
    let player = defaultPlayerState { philosophicalAlignment = Undecided }
    let caveScenario = Scenario "cave1" "Plato's Cave"
          "You see shadows on the wall. A voice offers to show you the truth outside, though it will be painful."
          [exitChoice, stayChoice]
          "Plato's Allegory of the Cave - truth vs. comfortable illusion"
          Nothing
          
    let exitChoice = Choice "exit_cave" "Leave the cave and face the painful truth"
                           Existentialist 8.0 [UnlockQuestline "existential_path"]
                           "Choosing authentic truth over comfortable illusion"
                           
    let result = resolveScenario player caveScenario "exit_cave"
    philosophicalAlignment (playerState result) `shouldBe` Existentialist

  it "penalizes choices that contradict established alignment" $ do
    let establishedUtil = defaultPlayerState { 
          philosophicalAlignment = Utilitarian,
          authenticityMetric = AuthenticityMetric 80.0 [] []
        }
    let selfishChoice = Choice "selfish2" "Hoard resources for personal gain"
                              Nihilist (-20.0) [] "Direct contradiction of utilitarian principles"
    let result = resolveScenario establishedUtil anyScenario "selfish2"
    value (authenticityMetric (playerState result)) `shouldBe` 60.0
```

**Test Rationale**: Scenarios are where players develop their philosophical identity. These tests ensure choices have meaningful consequences for character development.

---

### 6. Equipment and Item Tests

#### Moral Equipment Tests
```haskell
-- Test file: test/EquipmentSpec.hs

describe "Equipment Moral Effects" $ do
  it "Ring of Tantalus increases authenticity over time" $ do
    let player = defaultPlayerState
    let ring = Item "ring_tantalus" "Ring of Tantalus" Accessory 0 2 5 10.0
                   Nothing "Grants wisdom through self-denial" 
                   "Requires sacrifice to obtain, represents rejection of material temptation"
    let equippedPlayer = equipItem player ring
    value (authenticityMetric equippedPlayer) `shouldBe` 110.0

  it "Black Crown provides power but corrupts authenticity" $ do
    let player = defaultPlayerState
    let crown = Item "black_crown" "Black Crown of the Crippled King" Accessory 8 0 0 (-25.0)
                    Nothing "Immense power at moral cost"
                    "Represents choosing power over principle - permanent corruption"
    let equippedPlayer = equipItem player crown
    value (authenticityMetric equippedPlayer) `shouldBe` 75.0
    body equippedPlayer `shouldBe` 18  -- 10 + 8 bonus

  it "consumable substances provide temporary benefits with penalties" $ do
    let player = defaultPlayerState { body = 10, mind = 10 }
    let soma = Item "soma_bottle" "Bottle of Soma" Consumable 0 0 0 (-5.0)
                   (Just $ TemporaryEffect 3 5 (-2))  -- 3 turns, +5 all stats, then -2 penalty
                   "Brave New World's happiness drug"
                   "Temporary escape from reality at cost of authentic experience"
    
    let afterUse = useItem player soma
    -- Immediate boost
    body afterUse `shouldBe` 15
    mind afterUse `shouldBe` 15
    -- Authenticity damage
    value (authenticityMetric afterUse) `shouldBe` 95.0
    
    -- After effect expires (simulated)
    let afterExpiry = expireTemporaryEffect afterUse
    body afterExpiry `shouldBe` 8  -- 10 - 2 penalty
    mind afterExpiry `shouldBe` 8
```

**Test Rationale**: Equipment choices represent moral decisions with lasting consequences. Tests ensure the risk/reward balance aligns with philosophical principles.

---

## Integration Tests

### 7. API Endpoint Tests

#### HTTP Communication Tests
```haskell
-- Test file: test/APISpec.hs

describe "HTTP API Endpoints" $ do
  it "POST /api/player/create creates new player" $ do
    request methodPost "/api/player/create" 
      [json|{name: "TestPlayer", alignment: "Utilitarian"}|] `shouldRespondWith` 200

  it "POST /api/action processes game actions correctly" $ do
    let action = GameAction (MakeChoice "trolley1" "util_trolley")
    request methodPost "/api/action" (toJSON action) `shouldRespondWith` 200

  it "GET /api/player/:id returns current player state" $ do
    playerId <- createTestPlayer "TestPlayer" Utilitarian
    request methodGet ("/api/player/" <> playerId) "" `shouldRespondWith` 200

  it "handles invalid actions gracefully" $ do
    let invalidAction = GameAction (MakeChoice "nonexistent" "invalid")
    response <- request methodPost "/api/action" (toJSON invalidAction)
    responseStatus response `shouldBe` 400
    responseBody response `shouldContain` "Invalid scenario"
```

**Test Rationale**: API tests ensure reliable communication between Haskell backend and React frontend.

---

## Frontend Tests (TypeScript/Jest)

### 8. Component Behavior Tests

#### Game State Management Tests
```typescript
// Test file: src/__tests__/GameState.test.ts

describe('Game State Management', () => {
  it('updates player stats correctly after successful syllogism', async () => {
    const initialState = createDefaultPlayerState();
    const action: GameAction = {
      type: 'AttemptSyllogism',
      syllogismId: 'modus_ponens_1',
      playerAnswer: true
    };
    
    const response = await submitGameAction(action);
    expect(response.type).toBe('CombatResult');
    expect(response.outcome.success).toBe(true);
    expect(response.playerState.experience).toBeGreaterThan(initialState.experience);
  });

  it('decreases authenticity for contradictory choices', async () => {
    const utilPlayer = createPlayerWithAlignment('Utilitarian');
    const selfishAction: GameAction = {
      type: 'MakeChoice',
      scenarioId: 'resource_distribution',
      choiceId: 'hoard_resources'
    };
    
    const response = await submitGameAction(selfishAction);
    expect(response.playerState.authenticityMetric.value)
      .toBeLessThan(utilPlayer.authenticityMetric.value);
  });

  it('applies permanent markers correctly', async () => {
    const player = createDefaultPlayerState();
    const temptationAction: GameAction = {
      type: 'AcceptTemptation',
      demonId: 'lilith_equivocation'
    };
    
    const response = await submitGameAction(temptationAction);
    expect(response.playerState.authenticityMetric.permanentMarkers)
      .toContain('Hypocrite');
  });
});
```

#### UI Component Tests
```typescript
// Test file: src/__tests__/GameUI.test.tsx

describe('Game UI Components', () => {
  it('renders authenticity compass correctly', () => {
    const playerState = createPlayerWithAuthenticity(75.5);
    render(<AuthenticityCompass player={playerState} />);
    
    expect(screen.getByText('75.5')).toBeInTheDocument();
    expect(screen.getByText('Authentic')).toBeInTheDocument();
  });

  it('displays fallacy hotbar with equipment slots', () => {
    const player = createPlayerWithEquippedFallacies(['AdHominem', 'StrawMan']);
    render(<FallacyHotbar player={player} />);
    
    expect(screen.getAllByRole('button')).toHaveLength(4); // 4 slots total
    expect(screen.getByText('Ad Hominem')).toBeInTheDocument();
    expect(screen.getByText('Straw Man')).toBeInTheDocument();
  });

  it('shows philosophical alignment in sidebar', () => {
    const utilPlayer = createPlayerWithAlignment('Utilitarian');
    render(<PlayerSidebar player={utilPlayer} />);
    
    expect(screen.getByText('Utilitarian')).toBeInTheDocument();
    expect(screen.getByText('Body: 10')).toBeInTheDocument();
    expect(screen.getByText('Mind: 10')).toBeInTheDocument();
    expect(screen.getByText('Heart: 10')).toBeInTheDocument();
  });
});
```

#### Canvas Rendering Tests
```typescript
// Test file: src/__tests__/GameCanvas.test.tsx

describe('Game Canvas Rendering', () => {
  it('renders game world with proper sprite positioning', () => {
    const mockPlayer = createDefaultPlayerState();
    const mockEnemies = [createGhostOfDiogenes()];
    
    render(<GameCanvas player={mockPlayer} enemies={mockEnemies} />);
    
    const canvas = screen.getByRole('img'); // Canvas has img role
    expect(canvas).toBeInTheDocument();
    expect(canvas).toHaveAttribute('width', '800');
    expect(canvas).toHaveAttribute('height', '600');
  });

  it('handles sprite replacement correctly', () => {
    const customSprite = { url: '/custom/player-sprite.png', width: 32, height: 32 };
    render(<GameCanvas playerSprite={customSprite} />);
    
    // Test that custom sprite configuration is applied
    // Implementation will verify sprite loading and positioning
  });
});
```

---

## End-to-End Scenario Tests

### 9. Complete Gameplay Flow Tests

#### Philosophical Journey Tests
```haskell
-- Test file: test/EndToEndSpec.hs

describe "Complete Philosophical Journeys" $ do
  it "completes consistent utilitarian path to Cold Utopia ending" $ do
    player <- createTestPlayer "Utilitarian Journey" Undecided
    
    -- Make series of consistent utilitarian choices
    player1 <- resolveScenario player trolleyProblem "pull_lever"
    player2 <- resolveScenario player1 resourceDistribution "equal_shares"  
    player3 <- rejectTemptation player2 succubusTemptation
    player4 <- equipItem player3 ringOfTantalus
    
    -- Final authenticity should be high
    value (authenticityMetric player4) `shouldSatisfy` (>= 90.0)
    philosophicalAlignment player4 `shouldBe` Utilitarian
    
    -- Should reach Cold Utopia ending
    ending <- determineFinalEnding player4
    endingId ending `shouldBe` "cold_utopia"

  it "completes inconsistent nihilist path to Self-Destructive Hedonist ending" $ do
    player <- createTestPlayer "Fallen Nihilist" Nihilist
    
    -- Make contradictory choices and accept temptations
    player1 <- acceptTemptation player lilithDemon  -- Becomes Hypocrite
    player2 <- acceptTemptation player1 succubusDemon  -- Becomes Hedonist  
    player3 <- equipItem player2 blackCrown
    player4 <- useItem player3 somaBottle
    
    -- Authenticity should be very low
    value (authenticityMetric player4) `shouldSatisfy` (<= 20.0)
    permanentMarkers (authenticityMetric player4) 
      `shouldContain` [Hypocrite, Hedonist]
    
    -- Should reach Self-Destructive Hedonist ending
    ending <- determineFinalEnding player4
    endingId ending `shouldBe` "self_destructive_hedonist"

  it "handles edge case of perfect authenticity nihilist" $ do
    player <- createTestPlayer "Honest Nihilist" Nihilist
    
    -- Make consistently nihilistic but honest choices
    player1 <- resolveScenario player meaningQuestion "embrace_meaninglessness"
    player2 <- rejectTemptation player1 allTemptations
    player3 <- equipItem player2 voidBlade  -- Nihilistic but honest weapon
    
    -- High authenticity + Nihilist alignment = Empty Throne
    value (authenticityMetric player3) `shouldSatisfy` (>= 85.0)
    philosophicalAlignment player3 `shouldBe` Nihilist
    
    ending <- determineFinalEnding player3
    endingId ending `shouldBe` "empty_throne"
```

**Test Rationale**: End-to-end tests verify that the philosophical consistency mechanics work correctly across complete player journeys.

---

#### King Boss Fight Tests
```haskell
describe "The King's Final Encounter" $ do
  it "uses player's contradictory history against them" $ do
    let inconsistentPlayer = defaultPlayerState {
          authenticityMetric = AuthenticityMetric 30.0 contradictoryChoiceHistory [Hypocrite]
        }
    let kingsFinalArgument = generateKingsArgument inconsistentPlayer
    
    -- King should reference specific past contradictions
    kingsFinalArgument `shouldContain` "You claimed to value truth, yet you accepted Lilith's deception"
    
    -- Fight should be more difficult with low authenticity
    let difficulty = calculateKingFightDifficulty inconsistentPlayer
    difficulty `shouldBe` Expert

  it "provides easier fight for authentic players" $ do
    let authenticPlayer = defaultPlayerState {
          authenticityMetric = AuthenticityMetric 95.0 consistentChoiceHistory []
        }
    let difficulty = calculateKingFightDifficulty authenticPlayer
    difficulty `shouldBe` Easy
    
    -- King should acknowledge player's consistency
    let argument = generateKingsArgument authenticPlayer
    argument `shouldContain` "consistent" <||> argument `shouldContain` "integrity"

  it "handles nihilistic argument against nihilistic king correctly" $ do
    let nihilistPlayer = defaultPlayerState { 
          philosophicalAlignment = Nihilist,
          authenticityMetric = AuthenticityMetric 90.0 [] []
        }
    let kingArgument = "Nothing matters, so why do you even try to think?"
    let playerResponse = "If nothing matters, then your kingship doesn't matter either"
    
    let result = resolveKingArgument nihilistPlayer kingArgument playerResponse
    success result `shouldBe` True
    explanation result `shouldContain` "logical consistency"
```

**Test Rationale**: The King represents the ultimate test of philosophical integrity. These tests ensure the final boss scales appropriately with player choices.

---

## Property-Based Tests

### 10. AuthenticityMetric Properties

```haskell
-- Test file: test/PropertySpec.hs

describe "AuthenticityMetric Properties" $ do
  it "never exceeds bounds (0.0 to 100.0)" $ property $ \choices ->
    let finalState = foldl applyChoice defaultPlayerState choices
    in value (authenticityMetric finalState) >= 0.0 && 
       value (authenticityMetric finalState) <= 100.0

  it "consistent choices never decrease authenticity" $ property $ \alignment ->
    let consistentChoice = generateConsistentChoice alignment
        result = applyChoice (playerWithAlignment alignment) consistentChoice
    in value (authenticityMetric result) >= value (authenticityMetric (playerWithAlignment alignment))

  it "permanent markers prevent authenticity recovery above threshold" $ property $ \marker ->
    let markedPlayer = addPermanentMarker defaultPlayerState marker
        positiveChoice = Choice "good" "Good choice" (philosophicalAlignment markedPlayer) 20.0 [] "Positive"
        result = applyChoice markedPlayer positiveChoice
    in case marker of
         Hypocrite -> value (authenticityMetric result) <= 70.0  -- Capped due to deception
         Hedonist -> value (authenticityMetric result) <= 80.0   -- Capped due to self-indulgence
         _ -> True  -- Other markers have different caps
```

**Test Rationale**: Property-based tests verify that the AuthenticityMetric behaves correctly under all possible input conditions.

---

## Performance and Stress Tests

### 11. System Performance Tests

```haskell
-- Test file: test/PerformanceSpec.hs

describe "System Performance" $ do
  it "validates syllogisms efficiently at scale" $ do
    let largeSyllogismSet = replicate 1000 complexSyllogism
    let startTime = getCurrentTime
    results <- mapM validateSyllogism largeSyllogismSet
    endTime <- getCurrentTime
    
    let duration = diffUTCTime endTime startTime
    duration `shouldSatisfy` (< 1.0)  -- Should complete in under 1 second

  it "handles concurrent player state updates" $ do
    player <- createTestPlayer "Concurrent Test" Utilitarian
    
    -- Simulate multiple rapid choices
    let actions = replicate 10 (MakeChoice "quick_choice" "consistent_util")
    results <- mapConcurrently (processGameAction player) actions
    
    -- All should succeed without race conditions
    all isSuccess results `shouldBe` True
    
    -- Final state should be consistent
    finalPlayer <- getPlayerState (playerId player)
    value (authenticityMetric finalPlayer) `shouldSatisfy` (>= 100.0)
```

**Test Rationale**: Performance tests ensure the system can handle rapid gameplay without lag or corruption.

---

## Educational Content Tests

### 12. Philosophical Accuracy Tests

```haskell
-- Test file: test/EducationalSpec.hs

describe "Philosophical Education Accuracy" $ do
  it "correctly represents historical philosopher positions" $ do
    let diogenes = ghostOfDiogenes
    lore diogenes `shouldContain` "Cynic"
    lore diogenes `shouldContain` "ancient Greece" 
    representedFlaw diogenes `shouldBe` AdHominem
    -- Historically accurate: Diogenes was known for personal attacks on social conventions

  it "provides accurate fallacy explanations" $ do
    let adHominem = Fallacy AdHominem 
          "Your economic theory is wrong because you're not an economist"
          "Ad Hominem - attacking the person rather than addressing their argument"
          "Professional credentials don't automatically invalidate logical reasoning"
          10
    explanation adHominem `shouldContain` "person rather than"
    explanation adHominem `shouldContain` "argument"

  it "connects literary references to philosophical concepts correctly" $ do
    let somaItem = somaBottle  -- From Brave New World
    literaryReference somaItem `shouldBe` "Brave New World by Aldous Huxley"
    philosophicalMeaning somaItem `shouldContain` "utilitarian society"
    philosophicalMeaning somaItem `shouldContain` "authentic suffering"
    
    let bloodMeridianWeapon = judgesGun  -- From Blood Meridian
    literaryReference bloodMeridianWeapon `shouldBe` "Blood Meridian by Cormac McCarthy"
    philosophicalMeaning bloodMeridianWeapon `shouldContain` "active nihilism"
    philosophicalMeaning bloodMeridianWeapon `shouldContain` "violence as meaning"
```

**Test Rationale**: The game must be educationally accurate while remaining engaging. These tests ensure philosophical content is historically and academically sound.

---

## Test Data Fixtures

### 13. Shared Test Data

```haskell
-- Test file: test/Fixtures.hs

-- Standard test player states
defaultPlayerState :: PlayerState
defaultPlayerState = PlayerState 
  "test_player_1"
  10  -- body
  10  -- mind  
  10  -- heart
  20  -- hitPoints
  20  -- maxHitPoints
  (AuthenticityMetric 100.0 [] [])  -- Perfect authenticity to start
  Undecided
  []  -- inventory
  []  -- equippedFallacies
  0   -- experience
  1   -- level

-- Test enemies representing specific philosophical flaws
ghostOfDiogenes :: Enemy
ghostOfDiogenes = Enemy
  "ghost_diogenes"
  "Ghost of Diogenes the Cynic"
  "Diogenes of Sinope (c. 412-323 BCE)"
  AdHominem
  25  -- hitPoints
  25  -- maxHitPoints
  [adHominemSyllogism1, adHominemSyllogism2]  -- Attack patterns
  AdHominem  -- Vulnerable to being called out on personal attacks
  "Ancient Greek philosopher known for rejecting social conventions through provocative behavior. In death, his criticism has become mere personal attack without substance."

-- Test items representing moral choices
ringOfTantalus :: Item
ringOfTantalus = Item
  "ring_tantalus"
  "Ring of Tantalus" 
  Accessory
  0   -- no body bonus
  2   -- mind bonus
  5   -- heart bonus
  10.0  -- authenticity bonus
  Nothing  -- no temporary effect
  "A ring that can only be worn by those who have sacrificed personal desire for wisdom"
  "Represents the philosophical principle that true wisdom requires self-denial and the rejection of immediate gratification in favor of deeper understanding"

blackCrown :: Item  
blackCrown = Item
  "black_crown"
  "Black Crown of the Crippled King"
  Accessory
  8   -- massive body bonus
  0   -- no mind bonus
  0   -- no heart bonus  
  (-25.0)  -- severe authenticity penalty
  Nothing
  "Grants immense physical power but corrupts the soul of the wearer"
  "Represents the choice to gain power through morally compromising means - once worn, the corruption is permanent and affects all future moral reasoning"
```

**Test Rationale**: Consistent test fixtures ensure all tests operate on the same baseline data, making results reliable and comparable.

---

## Test Coverage Goals

### Code Coverage Targets
- **Backend Logic**: 95% coverage for core philosophy/logic functions
- **API Endpoints**: 100% coverage for all HTTP routes  
- **Frontend Components**: 90% coverage for UI components
- **Integration**: 100% coverage for critical user journeys

### Philosophical Coverage Targets
- **Classical Logic**: Complete coverage of basic syllogistic forms
- **Common Fallacies**: All 8 major fallacy types from Aristotle's "Sophistical Refutations"
- **Thought Experiments**: 5-7 major scenarios from different philosophical traditions
- **Literary Integration**: 3-5 major works representing different philosophical schools

### Educational Validation
Each philosophical concept must include:
- Historically accurate representation
- Clear explanation of the underlying principle
- Explicit connection between concept and mechanical effect
- Academic source citation where applicable

---

This comprehensive test suite ensures that our philosophical RPG is both mechanically sound and educationally valuable. The tests drive implementation toward a system where abstract philosophical concepts have concrete, meaningful consequences in gameplay.