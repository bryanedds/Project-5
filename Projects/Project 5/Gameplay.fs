namespace MyGame
open System
open System.Collections.Generic
open System.Numerics
open Prime
open Nu

type GameplayState =
    | Playing
    | Quit

// this extends the Screen API to expose the Gameplay properties as well as the Quit event.
[<AutoOpen>]
module GameplayExtensions =
    type Screen with
        member this.GetGameplayState world : GameplayState = this.Get (nameof Screen.GameplayState) world
        member this.SetGameplayState (value : GameplayState) world = this.Set (nameof Screen.GameplayState) value world
        member this.GameplayState = lens (nameof Screen.GameplayState) this this.GetGameplayState this.SetGameplayState
        member this.GetInventory world : Inventory = this.Get (nameof Screen.Inventory) world
        member this.SetInventory (value : Inventory) world = this.Set (nameof Screen.Inventory) value world
        member this.Inventory = lens (nameof Screen.Inventory) this this.GetInventory this.SetInventory
        member this.GetAdvents world : Advent Set = this.Get (nameof Screen.Advents) world
        member this.SetAdvents (value : Advent Set) world = this.Set (nameof Screen.Advents) value world
        member this.Advents = lens (nameof Screen.Advents) this this.GetAdvents this.SetAdvents
        member this.GetHuntedTimeOpt world : GameTime option = this.Get (nameof Screen.HuntedTimeOpt) world
        member this.SetHuntedTimeOpt (value : GameTime option) world = this.Set (nameof Screen.HuntedTimeOpt) value world
        member this.HuntedTimeOpt = lens (nameof Screen.HuntedTimeOpt) this this.GetHuntedTimeOpt this.SetHuntedTimeOpt
        member this.GetStalkerSpawnAllowed world : bool = this.Get (nameof Screen.StalkerSpawnAllowed) world
        member this.SetStalkerSpawnAllowed (value : bool) world = this.Set (nameof Screen.StalkerSpawnAllowed) value world
        member this.StalkerSpawnAllowed = lens (nameof Screen.StalkerSpawnAllowed) this this.GetStalkerSpawnAllowed this.SetStalkerSpawnAllowed
        member this.GetStalkerSpawnState world : StalkerSpawnState = this.Get (nameof Screen.StalkerSpawnState) world
        member this.SetStalkerSpawnState (value : StalkerSpawnState) world = this.Set (nameof Screen.StalkerSpawnState) value world
        member this.StalkerSpawnState = lens (nameof Screen.StalkerSpawnState) this this.GetStalkerSpawnState this.SetStalkerSpawnState
        member this.GetDanger world : single = this.Get (nameof Screen.Danger) world
        member this.SetDanger (value : single) world = this.Set (nameof Screen.Danger) value world
        member this.Danger = lens (nameof Screen.Danger) this this.GetDanger this.SetDanger
        member this.GetGameplayTime world : GameTime = this.Get (nameof Screen.GameplayTime) world
        member this.SetGameplayTime (value : GameTime) world = this.Set (nameof Screen.GameplayTime) value world
        member this.GameplayTime = lens (nameof Screen.GameplayTime) this this.GetGameplayTime this.SetGameplayTime
        member this.GetGameplayDelta (world : World) = world.ScaledDelta

// this is the dispatcher that defines the behavior of the screen where gameplay takes place.
type GameplayDispatcher () =
    inherit ScreenDispatcherImSim ()

    static let processPlayerHidingSpot (hidingSpot : Entity) (doorSpotCollisionOpt : Entity option) (player : Entity) world =
        match player.GetActionState world with
        | NormalState ->
            if World.doButton "Hide" [Entity.Text .= "Hide"; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                player.SetActionState (HideState { HideTime = player.GetCharacterTime world; HidePhase = HideEntering }) world
                match doorSpotCollisionOpt with
                | Some doorSpot -> doorSpot.SetDoorState (DoorClosing (doorSpot.GetDoorSpotTime world)) world
                | None -> ()
        | HideState hide ->
            match hide.HidePhase with
            | HideWaiting ->
                if World.doButton "Emerge" [Entity.Text .= "Emerge"; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                    player.SetActionState (HideState { HideTime = player.GetCharacterTime world; HidePhase = HideEmerging }) world
                    match doorSpotCollisionOpt with
                    | Some doorSpot -> doorSpot.SetDoorState (DoorOpening (doorSpot.GetDoorSpotTime world)) world
                    | None -> ()
            | _ -> ()
        | _ -> ()

    static let processPlayerInsertionSpot (insertionSpot : Entity) (player : Entity) (screen : Screen) world =
        match player.GetActionState world with
        | NormalState ->
            let insertionKey =
                insertionSpot.GetInsertionKey world
            World.beginPanel "Inventory"
                [Entity.Position .= v3 0.0f 144.0f 0.0f
                 Entity.Size .= v3 460.0f 40.0f 0.0f
                 Entity.Color .= Color.White.WithA 0.25f
                 Entity.Layout .= Flow (FlowRightward, FlowUnlimited)
                 Entity.LayoutMargin .= v2Dup 4.0f] world
            for (itemType, itemCount) in (screen.GetInventory world).Pairs do
                let itemName = scstringMemo itemType
                let clicked =
                    World.doButton itemName
                        [Entity.UpImage @= asset Assets.Gameplay.PackageName (itemName + "Up")
                         Entity.DownImage @= asset Assets.Gameplay.PackageName (itemName + "Down")
                         Entity.Size .= v3 32.0f 32.0f 0.0f] world
                if clicked && itemType = insertionKey then
                    player.SetActionState (InsertionState { InsertionSpot = insertionSpot }) world
                    insertionSpot.SetInsertionPhase (InsertionStarted (insertionSpot.GetInsertionSpotTime world)) world
                    screen.Inventory.Map (fun inv ->
                        match inv.TryGetValue insertionKey with
                        | (true, count) -> if count > 1 then Map.add insertionKey (dec count) inv else Map.remove insertionKey inv
                        | (false, _) -> Log.error "Unexpected match error."; inv)
                        world
            World.endPanel world
        | InsertionState insertion ->
            match insertionSpot.GetInsertionPhase world with
            | InsertionNotStarted ->
                player.SetActionState NormalState world
            | InsertionStarted _ ->
                match insertionSpot.GetInteractionResult world with
                | Description description ->
                    World.doText "InteractionResult" [Entity.Text @= description; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                | Narration narration ->
                    World.doText "InteractionResult" [Entity.Text @= narration; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                | Find itemType ->
                    let itemNameSpaced = (scstringMemo itemType).Spaced
                    World.doText "InteractionResult" [Entity.Text @= "Found " + itemNameSpaced; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                | FindNonUnique (itemType, _) ->
                    let itemNameSpaced = (scstringMemo itemType).Spaced
                    World.doText "InteractionResult" [Entity.Text @= "Found " + itemNameSpaced; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                | EndGame ->
                    World.doText "InteractionResult" [Entity.Text @= "And the story ends here..."; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                | Nothing ->
                    World.doText "InteractionResult" [Entity.Text @= "Nothing of interest here..."; Entity.Size .= v3 640.0f 32.0f 0.0f] world
            | InsertionFinished ->
                match insertionSpot.GetInteractionResult world with
                | Description _ ->
                    player.SetActionState NormalState world
                | Narration narration ->
                    screen.Advents.Map (Set.add (Narrated narration)) world
                    player.SetActionState NormalState world
                | Find itemType ->
                    screen.Inventory.Map (Map.add itemType 1) world
                    screen.Advents.Map (Set.add (Found itemType)) world
                    player.SetActionState NormalState world
                | FindNonUnique (itemType, advent) ->
                    screen.Inventory.Map (Map.add itemType 1) world
                    screen.Advents.Map (Set.add advent) world
                    player.SetActionState NormalState world
                | EndGame ->
                    screen.SetGameplayState Quit world
                | Nothing ->
                    player.SetActionState NormalState world                                    
        | _ -> ()

    static let processPlayerDoorSpot (doorSpot : Entity) (player : Entity) (_ : Screen) world =
        match player.GetActionState world with
        | NormalState ->
            match doorSpot.GetDoorState world with
            | DoorClosed ->
                if World.doButton "OpenDoor" [Entity.Text .= "Open"; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                    doorSpot.SetDoorState (DoorOpening (doorSpot.GetDoorSpotTime world)) world
            | DoorOpened ->
                if  doorSpot.GetClosable world &&
                    World.doButton "CloseDoor" [Entity.Text .= "Close"; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                    doorSpot.SetDoorState (DoorClosing (doorSpot.GetDoorSpotTime world)) world
            | DoorClosing _ | DoorOpening _ -> ()
        | _ -> ()

    static let processPlayerInvestigationSpot (investigationSpot : Entity) (player : Entity) (screen : Screen) world =
        match player.GetActionState world with
        | NormalState ->
            if World.doButton "Investigate" [Entity.Text .= "Investigate"; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                investigationSpot.SetInvestigationPhase (InvestigationStarted (investigationSpot.GetInvestigationSpotTime world)) world
                player.SetActionState (InvestigationState { InvestigationSpot = investigationSpot }) world
        | InvestigationState investigation ->
            match investigation.InvestigationSpot.GetInvestigationPhase world with
            | InvestigationNotStarted ->
                player.SetActionState NormalState world
            | InvestigationStarted startTime ->
                let localTime = investigationSpot.GetInvestigationSpotTime world - startTime
                if  localTime < 8.0 &&
                    World.doButton "Abandon" [Entity.Text .= "Abandon"; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                    investigationSpot.SetInvestigationPhase InvestigationNotStarted world
                else investigationSpot.SetInvestigationPhase (InvestigationFinished (investigationSpot.GetInvestigationSpotTime world)) world
            | InvestigationFinished startTime ->
                let localTime = investigationSpot.GetInvestigationSpotTime world - startTime
                if localTime < 2.0 then
                    match investigationSpot.GetInteractionResult world with
                    | Description description ->
                        World.doText "InteractionResult" [Entity.Text @= description; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                    | Narration narration ->
                        World.doText "InteractionResult" [Entity.Text @= narration; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                    | Find itemType ->
                        let itemNameSpaced = (scstringMemo itemType).Spaced
                        World.doText "InteractionResult" [Entity.Text @= "Found " + itemNameSpaced; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                    | FindNonUnique (itemType, _) ->
                        let itemNameSpaced = (scstringMemo itemType).Spaced
                        World.doText "InteractionResult" [Entity.Text @= "Found " + itemNameSpaced; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                    | EndGame ->
                        World.doText "InteractionResult" [Entity.Text @= "And the story ends here..."; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                    | Nothing ->
                        World.doText "InteractionResult" [Entity.Text @= "Nothing of interest here..."; Entity.Size .= v3 640.0f 32.0f 0.0f] world
                else
                    match investigationSpot.GetInteractionResult world with
                    | Description _ -> ()
                    | Narration narration -> screen.Advents.Map (Set.add (Narrated narration)) world
                    | Find itemType ->
                        screen.Inventory.Map (fun inv -> Map.add itemType 1 inv) world
                        screen.Advents.Map (Set.add (Found itemType)) world
                    | FindNonUnique (itemType, advent) ->
                        screen.Inventory.Map (fun inv -> Map.add itemType 1 inv) world
                        screen.Advents.Map (Set.add advent) world
                    | EndGame -> screen.SetGameplayState Quit world
                    | Nothing -> ()
                    player.SetActionState NormalState world
        | _ -> ()

    // here we define default property values
    static member Properties =
        [define Screen.GameplayState Quit
         define Screen.Inventory Inventory.initial
         define Screen.Advents Set.empty
         define Screen.HuntedTimeOpt None
         define Screen.StalkerSpawnAllowed true
         define Screen.StalkerSpawnState StalkerSpawnState.initial
         define Screen.Danger 0.0f
         define Screen.GameplayTime GameTime.zero]

    // here we advance the gameplay's clock before anything this frame reads it
    override this.PreUpdate (screen, world) =
        screen.SetGameplayTime (screen.GetGameplayTime world + screen.GetGameplayDelta world) world

    // here we define the behavior of our gameplay
    override this.Process (screenResults, screen, world) =

        // only process when selected
        if screen.GetSelected world then

            // process screen selection
            let selecting = FQueue.contains Select screenResults
            if selecting then
                World.setEye3dFieldOfView 1.13446f world // ~65 degrees in radians
                screen.SetStalkerSpawnState (StalkerUnspawned (screen.GetGameplayTime world)) world

            // begin scene declaration
            let sceneFilePath = "Assets/ClassicMansion/ClassicMansion"
            World.beginGroupFromFile "Scene" (sceneFilePath + ".nugroup") [] world
            
            // process nav sync at end of selection frame since optimized scene entities (like frozen entities) won't
            // have their nav info registered until then; also do a GC.Collect () for scene entry.
            if selecting then
                let sceneNavFilePath = PathF.ChangeExtension (sceneFilePath, ".nav")
                World.defer (fun world ->
                    World.synchronizeNav3d false (Some sceneNavFilePath) screen world
                    Core.collectGarbage true)
                    screen world

            // protect player from accidental deletion in Gaia
            World.doEntity<PlayerDispatcher> Simulants.GameplayPlayer.Name [Entity.Protection .= ManualProtection] world
            let player = world.DeclaredEntity

            // process player interaction spots
            let hidingSpotCollisionOpt = player.GetHidingSpotCollisions world |> Seq.filter (fun c -> c.GetExists world && c.GetBodyEnabled world) |> Seq.tryHead
            let insertionSpotCollisionOpt = player.GetInsertionSpotCollisions world |> Seq.filter (fun c -> c.GetExists world && c.GetBodyEnabled world) |> Seq.tryHead
            let doorSpotCollisionOpt = player.GetDoorSpotCollisions world |> Seq.filter (fun c -> c.GetExists world && c.GetBodyEnabled world) |> Seq.tryHead
            let investigationSpotCollisionOpt = player.GetInvestigationSpotCollisions world |> Seq.filter (fun c -> c.GetExists world && c.GetBodyEnabled world) |> Seq.tryHead
            match hidingSpotCollisionOpt with
            | Some hidingSpot -> processPlayerHidingSpot hidingSpot doorSpotCollisionOpt player world
            | None ->
                match insertionSpotCollisionOpt with
                | Some insertionSpot -> processPlayerInsertionSpot insertionSpot player screen world
                | None ->
                    match doorSpotCollisionOpt with
                    | Some doorSpot -> processPlayerDoorSpot doorSpot player screen world
                    | None ->
                        match investigationSpotCollisionOpt with
                        | Some investigationSpot -> processPlayerInvestigationSpot investigationSpot player screen world
                        | None -> ()

            // process player view flip
            player.SetViewFlip (World.isKeyboardShiftDown world) world

            // toggle player flash light
            if World.isKeyboardKeyPressed KeyboardKey.Space world then
                player.FlashLightEnabled.Map not world

            // declare inventory view
            match player.GetActionState world with
            | InventoryState ->
                World.beginPanel "Inventory"
                    [Entity.Position .= v3 0.0f 144.0f 0.0f
                     Entity.Size .= v3 460.0f 40.0f 0.0f
                     Entity.Color .= Color.White.WithA 0.25f
                     Entity.Layout .= Flow (FlowRightward, FlowUnlimited)
                     Entity.LayoutMargin .= v2Dup 4.0f] world
                for (itemType, itemCount) in (screen.GetInventory world).Pairs do
                    let itemName = scstringMemo itemType
                    World.doButton itemName
                        [Entity.UpImage @= asset Assets.Gameplay.PackageName (itemName + "Up")
                         Entity.DownImage @= asset Assets.Gameplay.PackageName (itemName + "Down")
                         Entity.Size .= v3 32.0f 32.0f 0.0f] world |> ignore<bool>
                World.endPanel world
                if World.doButton "Close Inventory" [Entity.Text .= "Close Inv."; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                    player.SetActionState NormalState world
            | InvestigationState _ | InsertionState _ | WoundState _ -> ()
            | _ ->
                if  hidingSpotCollisionOpt.IsNone &&
                    insertionSpotCollisionOpt.IsNone &&
                    doorSpotCollisionOpt.IsNone &&
                    investigationSpotCollisionOpt.IsNone &&
                    World.doButton "Open Inventory" [Entity.Text .= "Open Inv."; Entity.Position .= v3 232.0f -104.0f 0.0f] world then
                    player.SetActionState InventoryState world

            // process stalker spawn state
            if screen.GetStalkerSpawnAllowed world then
                match screen.GetStalkerSpawnState world with
                | StalkerUnspawned unspawnTime ->
                    let unspawnDuration = screen.GetGameplayTime world - unspawnTime
                    let spawnPoints =
                        world
                        |> World.getEntitiesAs<SpawnPointDispatcher> Simulants.GameplayScene 
                        |> Seq.filter (fun entity -> entity.Surnames.[0] <> "Palettes")
                    if unspawnDuration >= Constants.Gameplay.StalkDelay && Seq.notEmpty spawnPoints then
                        let spawnPoint = Gen.randomChoice spawnPoints
                        screen.SetStalkerSpawnState (StalkerStalking (false, spawnPoint, screen.GetGameplayTime world)) world
                | StalkerStalking (caughtTargetHiding, spawnPoint, spawnTime) ->
                    let spawnDuration = screen.GetGameplayTime world - spawnTime
                    if spawnDuration >= Constants.Gameplay.StalkDuration && not caughtTargetHiding then
                        screen.SetStalkerSpawnState (StalkerLeaving (spawnPoint, spawnTime)) world
                | StalkerLeaving (_, _) -> ()
            else
                match screen.GetStalkerSpawnState world with
                | StalkerStalking (_, spawnPoint, spawnTime) ->
                    screen.SetStalkerSpawnState (StalkerLeaving (spawnPoint, spawnTime)) world
                | StalkerUnspawned _ | StalkerLeaving (_, _) -> ()

            // declare stalker
            match screen.GetStalkerSpawnState world with
            | StalkerStalking (caughtTargetHiding, spawnPoint, spawnTime) ->

                // declare stalker in spawned state
                let spawnPosition = spawnPoint.GetPosition world
                let stalkState =
                    let stalkerTime =
                        if Simulants.GameplayStalker.GetExists world
                        then Simulants.GameplayStalker.GetCharacterTime world
                        else GameTime.zero
                    let awareness =
                        if caughtTargetHiding
                        then AwareOfTargetHiding stalkerTime
                        else AwareOfTargetTraversing stalkerTime
                    StalkingState { SpawnPosition = spawnPosition; Awareness = awareness }
                World.doEntity<StalkerDispatcher> Simulants.GameplayStalker.Name
                    [if spawnTime = screen.GetGameplayTime world then
                        Entity.Position @= spawnPosition
                        Entity.StalkState @= stalkState] world
                let stalker = world.DeclaredEntity

                // process potentially resetting to late spawn state
                let position = stalker.GetPosition world
                let rotation = stalker.GetRotation world
                let bodyId = stalker.GetBodyId world
                let playerEhs = player / Constants.Gameplay.CharacterExpandedHideSensorName
                let playerBodyIds = Set.ofList [player.GetBodyId world; playerEhs.GetBodyId world]                    
                if Algorithm.getTargetInSight Constants.Gameplay.EnemySightDistance position rotation bodyId playerBodyIds world then
                    let caughtTargetHiding = match player.GetActionState world with HideState hide -> hide.HidePhase.IsHideEntering | _ -> false
                    let resetTime = max spawnTime (screen.GetGameplayTime world - (Constants.Gameplay.StalkDuration - GameTime.ofSeconds 10.0))
                    screen.SetStalkerSpawnState (StalkerStalking (caughtTargetHiding, spawnPoint, resetTime)) world

            | StalkerLeaving (unspawnPoint, _) ->

                // declare stalker in unspawning state
                let unspawnPosition = unspawnPoint.GetPosition world
                let stalkState = LeavingState { UnspawnPosition = unspawnPosition; Awareness = UnawareOfTarget }
                World.doEntity<StalkerDispatcher> Simulants.GameplayStalker.Name [Entity.StalkState @= stalkState] world
                let stalker = world.DeclaredEntity

                // process resetting to late spawn state or unspawning
                let position = stalker.GetPosition world
                let rotation = stalker.GetRotation world
                let bodyId = stalker.GetBodyId world
                let playerEhs = player / Constants.Gameplay.CharacterExpandedHideSensorName
                let playerBodyIds = Set.ofList [player.GetBodyId world; playerEhs.GetBodyId world]                    
                if Algorithm.getTargetInSight Constants.Gameplay.EnemySightDistance position rotation bodyId playerBodyIds world then
                    let caughtTargetHiding = match player.GetActionState world with HideState hide -> hide.HidePhase.IsHideEntering | _ -> false
                    let resetTime = screen.GetGameplayTime world - (Constants.Gameplay.StalkDuration - GameTime.ofSeconds 10.0)
                    screen.SetStalkerSpawnState (StalkerStalking (caughtTargetHiding, unspawnPoint, resetTime)) world
                elif (stalker.GetPosition world).Distance unspawnPosition < 0.5f then
                    screen.SetStalkerSpawnState (StalkerUnspawned (screen.GetGameplayTime world)) world

            | StalkerUnspawned _ -> ()

            // collect characters
            let characters =
                world
                |> World.getEntitiesAs<CharacterDispatcher> Simulants.GameplayScene
                |> Seq.filter (fun entity -> entity.Surnames.[0] <> "Palettes")

            // process hunted time
            let hunted =
                Seq.exists (fun (character : Entity) ->
                    match character.GetCharacterType world with
                    | Hunter ->
                        match character.GetAwareness world with
                        | UnawareOfTarget -> false
                        | _ -> true
                    | _ -> false)
                    characters
            match (hunted, screen.GetHuntedTimeOpt world) with
            | (true, None) -> screen.SetHuntedTimeOpt (Some (screen.GetGameplayTime world)) world
            | (false, _) -> screen.SetHuntedTimeOpt None world
            | (_, _) -> ()

            // process song playback
            let ambientSong = Assets.Gameplay.CountryNightCricketsSong
            let huntedDurationOpt = match screen.GetHuntedTimeOpt world with Some huntedTime -> Some (screen.GetGameplayTime world - huntedTime) | None -> None
            let stalkedDurationOpt = (screen.GetStalkerSpawnState world).SpawnDurationOpt (screen.GetGameplayTime world)
            match (huntedDurationOpt, stalkedDurationOpt) with
            | (_, Some _) ->
                match World.getSongOpt world with
                | Some songDescriptor when songDescriptor.Song <> Assets.Gameplay.StalkedSong ->
                    World.playSong 0.0 0.0 0.0 None 0.15f Assets.Gameplay.StalkedSong world
                | None ->
                    World.playSong 0.0 0.0 0.0 None 0.15f Assets.Gameplay.StalkedSong world
                | Some _ -> ()
            | (Some _, _) ->
                let playHuntedSong =
                    match World.getSongOpt world with
                    | Some songDescriptor -> songDescriptor.Song <> Assets.Gameplay.HuntedSong || World.getSongFadingOut world
                    | None -> true
                if playHuntedSong then
                    World.playSong 0.0 0.0 0.0 None 0.2f Assets.Gameplay.HuntedSong world
            | (None, None) ->
                match World.getSongOpt world with
                | Some songDescriptor ->
                    if (songDescriptor.Song = Assets.Gameplay.HuntedSong || songDescriptor.Song = Assets.Gameplay.StalkedSong) && not (World.getSongFadingOut world) then
                        World.fadeOutSong 7.5 world
                    elif songDescriptor.Song <> ambientSong && not (World.getSongFadingOut world) then
                        World.playSong 0.0 0.0 0.0 None 1.0f ambientSong world
                | None ->
                    World.playSong 0.0 0.0 0.0 None 1.0f ambientSong world

            // process danger
            screen.Danger.Map (fun danger ->
                match max huntedDurationOpt stalkedDurationOpt with
                | Some dangerDuration -> min 1.0f dangerDuration.SecondsF
                | None -> max 0.0f (danger - (screen.GetGameplayDelta world).SecondsF / 7.5f))
                world

            // process attacks
            for character in characters do
                for attacked in World.doSubscription "Attack" character.AttackEvent world do
                    match attacked.GetActionState world with
                    | HideState hide when hide.HidePhase.IsHideUncovered ->
                        attacked.SetHitPoints 0 world
                        World.publish Fatal attacked.DamageEvent screen world
                    | _ ->
                        let damage = 1 // a single unit of damage
                        attacked.HitPoints.Map (fun hp -> hp - damage) world
                        World.publish (Damage damage) attacked.DamageEvent screen world

            // process damages
            for character in characters do
                for _ in World.doSubscription "Damage" character.DamageEvent world do
                    let actionState = character.GetActionState world
                    if character.GetHitPoints world > 0 then
                        if not actionState.IsInjuryState then
                            match actionState with
                            | InvestigationState investigation -> investigation.InvestigationSpot.SetInvestigationPhase InvestigationNotStarted world
                            | _ -> ()
                            character.SetActionState (InjuryState { InjuryTime = character.GetCharacterTime world }) world
                            character.LinearVelocity.Map ((*) v3Up) world // zero out horizontal velocity on injury
                            World.playSound 0.0f 0.0f 1.0f Assets.Gameplay.InjureSound world
                    elif not actionState.IsWoundState then
                        character.SetActionState (WoundState { WoundTime = character.GetCharacterTime world; WoundEventPublished = false }) world
                        character.LinearVelocity.Map ((*) v3Up) world // zero out horizontal velocity on injury
                        World.playSound 0.0f 0.0f 1.0f Assets.Gameplay.InjureSound world

            // process deaths
            for character in characters do
                if World.doSubscriptionAny "Death" character.DeathEvent world then
                    match character.GetCharacterType world with
                    | Hunter | Stalker -> World.destroyEntity character world
                    | Player -> screen.SetGameplayState Quit world

            // update eye to look at player
            if world.TimeAdvancing then
                let position = player.GetPositionInterpolated world
                let rotation = player.GetRotationInterpolated world
                let actionState = player.GetActionState world
                let eyeRotation = rotation * Quaternion.CreateFromAxisAngle (v3Right, -0.25f)
                let eyeDistanceRotation =
                    rotation *
                    Quaternion.CreateFromAxisAngle (v3Up, Constants.Gameplay.PlayerEyeShiftAngle * if player.GetViewFlip world then -1.0f else 1.0f) *
                    Quaternion.CreateFromAxisAngle (v3Right, -0.25f)
                let eyeDistanceScalar = Algorithm.computeEyeDistanceScalar (player.GetCharacterTime world) position eyeDistanceRotation actionState player world
                let eyeOrigin = position + v3Up * Constants.Gameplay.PlayerEyeLevel
                let eyeDistancing = eyeDistanceRotation.Forward * Constants.Gameplay.PlayerEyeDistance * eyeDistanceScalar
                let eyeCenter = eyeOrigin - eyeDistancing
                World.setEye3dCenter eyeCenter world
                World.setEye3dRotation eyeRotation world

            // update eye light
            let eyeLightColor = Color.Lerp (Color.White, Color.Red, screen.GetDanger world * 0.5f)
            Simulants.GameplayEyeLight.SetPosition (World.getEye3dCenter world) world
            Simulants.GameplayEyeLight.SetColor eyeLightColor world

            // declare quit button
            if World.doButton "Quit" [Entity.Text .= "Quit"; Entity.Position .= v3 232.0f -144.0f 0.0f] world then
                screen.SetGameplayState Quit world

            // end scene declaration
            World.endGroup world

        // otherwise, clear game state
        else
            screen.SetInventory Inventory.initial world
            screen.SetAdvents Set.empty world

    override this.Edit (op, _, world) =
        match op with
        | ViewportOverlay _ ->

            // show points of interest
            let entitiesInView = World.getEntities3dInView (HashSet ()) world
            for entity in entitiesInView do
                match entity.GetDispatcher world with
                | :? WayPointDispatcher -> World.imGuiCircle3d (entity.GetPosition world) 10.0f false Color.Yellow world
                | :? SpawnPointDispatcher -> World.imGuiCircle3d (entity.GetPosition world) 10.0f false Color.Magenta world
                | :? InsertionSpotDispatcher -> World.imGuiCircle3d (entity.GetPosition world) 5.0f false Color.LightGreen world
                | :? DoorSpotDispatcher -> World.imGuiCircle3d (entity.GetPosition world) 5.0f false Color.Brown world
                | :? InvestigationSpotDispatcher -> World.imGuiCircle3d (entity.GetPosition world) 5.0f false Color.LightBlue world
                | :? HidingSpotDispatcher -> World.imGuiCircle3d (entity.GetPosition world) 5.0f false Color.Turquoise world
                | _ -> ()

        | _ -> ()