namespace MyGame
open System
open System.Numerics
open Prime
open Nu
open MyGame

[<AutoOpen>]
module CharacterExtensions =
    type Entity with
        member this.GetCharacterType world : CharacterType = this.Get (nameof this.CharacterType) world
        member this.SetCharacterType (value : CharacterType) world = this.Set (nameof this.CharacterType) value world
        member this.CharacterType = lens (nameof this.CharacterType) this this.GetCharacterType this.SetCharacterType
        member this.GetActionState world : ActionState = this.Get (nameof this.ActionState) world
        member this.SetActionState (value : ActionState) world = this.Set (nameof this.ActionState) value world
        member this.ActionState = lens (nameof this.ActionState) this this.GetActionState this.SetActionState
        member this.GetMovementState world : MovementState = this.Get (nameof this.MovementState) world
        member this.SetMovementState (value : MovementState) world = this.Set (nameof this.MovementState) value world
        member this.MovementState = lens (nameof this.MovementState) this this.GetMovementState this.SetMovementState
        member this.GetHitPoints world : int = this.Get (nameof this.HitPoints) world
        member this.SetHitPoints (value : int) world = this.Set (nameof this.HitPoints) value world
        member this.HitPoints = lens (nameof this.HitPoints) this this.GetHitPoints this.SetHitPoints
        member this.GetCharacterTime world : GameTime = this.Get (nameof this.CharacterTime) world
        member this.SetCharacterTime (value : GameTime) world = this.Set (nameof this.CharacterTime) value world
        member this.CharacterTime = lens (nameof this.CharacterTime) this this.GetCharacterTime this.SetCharacterTime
        member this.GetInsertionSpotCollisions world : Entity Set = this.Get (nameof this.InsertionSpotCollisions) world
        member this.SetInsertionSpotCollisions (value : Entity Set) world = this.Set (nameof this.InsertionSpotCollisions) value world
        member this.InsertionSpotCollisions = lens (nameof this.InsertionSpotCollisions) this this.GetInsertionSpotCollisions this.SetInsertionSpotCollisions
        member this.GetDoorSpotCollisions world : Entity Set = this.Get (nameof this.DoorSpotCollisions) world
        member this.SetDoorSpotCollisions (value : Entity Set) world = this.Set (nameof this.DoorSpotCollisions) value world
        member this.DoorSpotCollisions = lens (nameof this.DoorSpotCollisions) this this.GetDoorSpotCollisions this.SetDoorSpotCollisions
        member this.GetInvestigationSpotCollisions world : Entity Set = this.Get (nameof this.InvestigationSpotCollisions) world
        member this.SetInvestigationSpotCollisions (value : Entity Set) world = this.Set (nameof this.InvestigationSpotCollisions) value world
        member this.InvestigationSpotCollisions = lens (nameof this.InvestigationSpotCollisions) this this.GetInvestigationSpotCollisions this.SetInvestigationSpotCollisions
        member this.GetHidingSpotCollisions world : Entity Set = this.Get (nameof this.HidingSpotCollisions) world
        member this.SetHidingSpotCollisions (value : Entity Set) world = this.Set (nameof this.HidingSpotCollisions) value world
        member this.HidingSpotCollisions = lens (nameof this.HidingSpotCollisions) this this.GetHidingSpotCollisions this.SetHidingSpotCollisions
        member this.GetWeaponCollisions world : Entity Set = this.Get (nameof this.WeaponCollisions) world
        member this.SetWeaponCollisions (value : Entity Set) world = this.Set (nameof this.WeaponCollisions) value world
        member this.WeaponCollisions = lens (nameof this.WeaponCollisions) this this.GetWeaponCollisions this.SetWeaponCollisions
        member this.GetWeaponModel world : StaticModel AssetTag = this.Get (nameof this.WeaponModel) world
        member this.SetWeaponModel (value : StaticModel AssetTag) world = this.Set (nameof this.WeaponModel) value world
        member this.WeaponModel = lens (nameof this.WeaponModel) this this.GetWeaponModel this.SetWeaponModel
        member this.GetCharacterDelta (world : World) = if this.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta
        member this.AttackEvent = Events.AttackEvent --> this
        member this.DamageEvent = Events.DamageEvent --> this
        member this.DeathEvent = Events.DeathEvent --> this

type [<AbstractClass>] CharacterDispatcher () =
    inherit Entity3dDispatcherImSim (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<TraversalInterpolatedFacet>]

    static member Properties =
        [define Entity.Size (v3Dup 2.0f)
         define Entity.Offset (v3 0.0f 1.0f 0.0f)
         define Entity.Static false
         define Entity.BodyType KinematicCharacter
         define Entity.Substance (Mass 50.0f)
         define Entity.ActionState NormalState
         define Entity.MovementState (Standing GameTime.zero)
         define Entity.HitPoints 1
         define Entity.CharacterTime GameTime.zero
         define Entity.InsertionSpotCollisions Set.empty
         define Entity.DoorSpotCollisions Set.empty
         define Entity.InvestigationSpotCollisions Set.empty
         define Entity.HidingSpotCollisions Set.empty
         define Entity.WeaponCollisions Set.empty
         define Entity.WeaponModel Assets.Gameplay.GreatSwordModel]

    static member processEnemyNavigation (goalPosition : Vector3) (entity : Entity) world =
        let navSpeedsOpt =
            match entity.GetActionState world with
            | NormalState ->
                let characterType = entity.GetCharacterType world
                Some (characterType.WalkSpeed, characterType.TurnSpeed)
            | _ -> None
        match navSpeedsOpt with
        | Some (moveSpeed, turnSpeed) ->
            let position = entity.GetPosition world
            let rotation = entity.GetRotation world
            let velocity = entity.GetLinearVelocity world
            let followOutput = World.nav3dFollow None None moveSpeed turnSpeed position rotation velocity goalPosition [||] Simulants.Gameplay world
            entity.SetLinearVelocity (followOutput.NavLinearVelocity.WithY 0.0f + v3Up * entity.GetLinearVelocity world) world
            entity.SetAngularVelocity followOutput.NavAngularVelocity world
            entity.SetRotation followOutput.NavRotation world
        | None -> ()

    static member processEnemyAggression (targetPosition : Vector3) (targetBodyIds : BodyId Set) (entity : Entity) world =

        // process attacking
        match entity.GetActionState world with
        | NormalState ->
            let position = entity.GetPosition world
            let positionFlat = position.WithY 0.0f
            let rotation = entity.GetRotation world
            let bodyId = entity.GetBodyId world
            if Algorithm.getTargetInSight Constants.Gameplay.EnemySightDistance position rotation bodyId targetBodyIds world then
                let rotationForwardFlat = rotation.Forward.WithY(0.0f).Normalized
                let playerPositionFlat = targetPosition.WithY 0.0f
                if  playerPositionFlat.Distance positionFlat < 1.0f &&
                    rotationForwardFlat.AngleBetween (playerPositionFlat - positionFlat) < 0.1f then
                    entity.SetActionState (AttackState (AttackState.make (entity.GetCharacterTime world))) world
                    entity.SetLinearVelocity (v3Up * entity.GetLinearVelocity world) world
        | _ -> ()

        // process navigation
        let navSpeedsOpt =
            match entity.GetActionState world with
            | NormalState ->
                let characterType = entity.GetCharacterType world
                Some (characterType.WalkSpeed, characterType.TurnSpeed)
            | _ -> None
        match navSpeedsOpt with
        | Some (moveSpeed, turnSpeed) ->
            let position = entity.GetPosition world
            let rotation = entity.GetRotation world
            let velocity = entity.GetLinearVelocity world
            let sphere =
                if position.Y - targetPosition.Y >= 0.25f
                then Sphere (targetPosition, 0.1f) // when above player
                else Sphere (targetPosition, 0.4f) // when at or below player
            let nearest = sphere.Nearest position
            let followOutput = World.nav3dFollow (Some Constants.Gameplay.AttackProximity) None moveSpeed turnSpeed position rotation velocity nearest [||] Simulants.Gameplay world
            entity.SetLinearVelocity (followOutput.NavLinearVelocity.WithY 0.0f + v3Up * entity.GetLinearVelocity world) world
            entity.SetAngularVelocity followOutput.NavAngularVelocity world
            entity.SetRotation followOutput.NavRotation world
        | None -> ()

    static member processEnemyUncovering (targetPosition : Vector3) (entity : Entity) world =

        // process opening door
        let uncoveredPlayer =
            match entity.GetActionState world with
            | NormalState ->
                let doorSpotCollisions = entity.GetDoorSpotCollisions world
                match Seq.tryHead doorSpotCollisions with
                | Some doorSpot ->
                    match doorSpot.GetDoorState world with
                    | DoorClosed ->
                        doorSpot.SetDoorState (DoorOpening (doorSpot.GetDoorSpotTime world)) world
                        true
                    | _ -> false
                | None -> false
            | _ -> false

        // process navigation
        let navSpeedsOpt =
            match entity.GetActionState world with
            | NormalState ->
                let characterType = entity.GetCharacterType world
                Some (characterType.WalkSpeed, characterType.TurnSpeed)
            | _ -> None
        match navSpeedsOpt with
        | Some (moveSpeed, turnSpeed) ->
            let position = entity.GetPosition world
            let rotation = entity.GetRotation world
            let velocity = entity.GetLinearVelocity world
            let sphere =
                if position.Y - targetPosition.Y >= 0.25f
                then Sphere (targetPosition, 0.1f) // when above player
                else Sphere (targetPosition, 0.4f) // when at or below player
            let nearest = sphere.Nearest position
            let followOutput = World.nav3dFollow (Some Constants.Gameplay.AttackProximity) None moveSpeed turnSpeed position rotation velocity nearest [||] Simulants.Gameplay world
            entity.SetLinearVelocity (followOutput.NavLinearVelocity.WithY 0.0f + v3Up * entity.GetLinearVelocity world) world
            entity.SetAngularVelocity followOutput.NavAngularVelocity world
            entity.SetRotation followOutput.NavRotation world
        | None -> ()

        // fin
        uncoveredPlayer

    override this.PreUpdate (entity, world) =
        entity.SetCharacterTime (entity.GetCharacterTime world + entity.GetCharacterDelta world) world

    override this.Process (entity, world) =

        // unmount when advancing to enable physics
        if world.TimeAdvancing
        then entity.SetMountOptWithAdjustment false None world
        else entity.SetMountOptWithAdjustment false (Some Address.parent) world

        // process body events
        for bodyEvent in World.doSubscriptionToBodyEvents "BodyEvents" entity world do
            match bodyEvent with
            | BodyPenetrationData penetration ->
                match penetration.BodyShapePenetratee.BodyId.BodySource with
                | :? Entity as penetratee ->
                    if penetratee.Is<InsertionSpotDispatcher> world then
                        entity.InsertionSpotCollisions.Map (Set.add penetratee) world
                    elif penetratee.Is<DoorSpotDispatcher> world then
                        entity.DoorSpotCollisions.Map (Set.add penetratee) world
                    elif penetratee.Is<InvestigationSpotDispatcher> world then
                        entity.InvestigationSpotCollisions.Map (Set.add penetratee) world
                    elif penetratee.Is<HidingSpotDispatcher> world then
                        entity.HidingSpotCollisions.Map (Set.add penetratee) world
                | _ -> ()
            | BodySeparationExplicitData explicit ->
                match explicit.BodyShapeSeparatee.BodyId.BodySource with
                | :? Entity as separatee ->
                    entity.InsertionSpotCollisions.Map (Set.remove separatee) world
                    entity.DoorSpotCollisions.Map (Set.remove separatee) world
                    entity.InvestigationSpotCollisions.Map (Set.remove separatee) world
                    entity.HidingSpotCollisions.Map (Set.remove separatee) world
                | _ -> ()
            | BodySeparationImplicitData implicit ->
                match implicit.BodyId.BodySource with
                | :? Entity as separatee ->
                    entity.InsertionSpotCollisions.Map (Set.remove separatee) world
                    entity.DoorSpotCollisions.Map (Set.remove separatee) world
                    entity.InvestigationSpotCollisions.Map (Set.remove separatee) world
                    entity.HidingSpotCollisions.Map (Set.remove separatee) world
                | _ -> ()
            | BodyTransformData _ -> ()

        // process expanded hide sensor on state
        let characterType = entity.GetCharacterType world
        let expandedHideSensorBodyEnabled =
            match entity.GetActionState world with
            | HideState hide -> hide.HidePhase.IsHideEntering
            | _ -> false
        World.doSensorModel Constants.Gameplay.CharacterExpandedHideSensorName
            [Entity.PositionLocal @= entity.GetPosition world
             Entity.VisibleLocal .= false
             Entity.BodyEnabled @= expandedHideSensorBodyEnabled
             Entity.BodyShape .= characterType.ExpandedHideSensorBodyShape
             Entity.MountOpt .= None] world |> ignore<_ * _>

        // process character state
        this.ProcessCharacterState (entity, world)

        // process action state
        if world.TimeAdvancing then
            match entity.GetActionState world with
            | NormalState -> ()
            | AttackState attack as actionState ->
                let localTime = entity.GetCharacterTime world - attack.AttackTime
                let actionState = if localTime <= 0.92 then actionState else NormalState
                entity.SetActionState actionState world
            | InventoryState -> ()
            | InsertionState _ -> ()
            | InvestigationState _ -> ()
            | HideState hide ->
                match hide.HidePhase with
                | HideEntering ->
                    let localTime = entity.GetCharacterTime world - hide.HideTime
                    if localTime >= 1.5 then
                        entity.SetActionState (HideState { HideTime = entity.GetCharacterTime world; HidePhase = HideWaiting }) world
                | HideWaiting -> ()
                | HideEmerging ->
                    let localTime = entity.GetCharacterTime world - hide.HideTime
                    if localTime >= 1.5 then entity.SetActionState NormalState world
                | HideUncovered -> ()
            | InjuryState injury as actionState ->
                let localTime = entity.GetCharacterTime world - injury.InjuryTime
                let injuryTime = characterType.InjuryTime
                let actionState = if localTime < injuryTime then actionState else NormalState
                entity.SetActionState actionState world
            | WoundState _ -> ()

        // declare character visuals
        let animatedModel = this.DeclareCharacterVisuals (entity, world)

        // process traversal animations
        match entity.GetActionState world with
        | NormalState ->
            let rotation = entity.GetRotationInterpolated world
            let linearVelocity = entity.GetLinearVelocityInterpolated world
            let angularVelocity = entity.GetAngularVelocityInterpolated world
            let forwardness = linearVelocity.Dot rotation.Forward
            let backness = linearVelocity.Dot -rotation.Forward
            let rightness = linearVelocity.Dot rotation.Right
            let leftness = linearVelocity.Dot -rotation.Right
            let turnRightness = if angularVelocity.Y < 0.0f then -angularVelocity.Y * 0.5f else 0.0f
            let turnLeftness = if angularVelocity.Y > 0.0f then angularVelocity.Y * 0.5f else 0.0f
            let localTime =
                match entity.GetMovementState world with
                | Standing startTime -> entity.GetCharacterTime world - startTime
                | Moving (startTime, _) -> entity.GetCharacterTime world - startTime
            let animations =
                [|(1.0f, Animation.makeFrame "Idle" localTime Loop)
                  if forwardness >= 0.01f then (forwardness, Animation.makeFrame "WalkForward" localTime Loop)
                  elif backness >= 0.01f then (backness, Animation.makeFrame "WalkBack" localTime Loop)
                  if rightness >= 0.01f then (rightness, Animation.makeFrame "WalkRight" localTime Loop)
                  elif leftness >= 0.01f then (leftness, Animation.makeFrame "WalkLeft" localTime Loop)
                  if turnRightness >= 0.01f then (turnRightness, Animation.makeFrame "TurnRight" localTime Loop)
                  elif turnLeftness >= 0.01f then (turnLeftness, Animation.makeFrame "TurnLeft" localTime Loop)|]
            let movementState = entity.GetMovementState world
            if animations.Length >= 2 then
                if movementState.IsStanding then
                    entity.SetMovementState (Moving (entity.GetCharacterTime world, entity.GetCharacterTime world)) world
            else
                if movementState.IsMoving then
                    entity.SetMovementState (Standing (entity.GetCharacterTime world)) world
            animatedModel.SetAnimation (Animation.makeMix animations) world
        | _ -> ()

        // process action animations
        match entity.GetActionState world with
        | NormalState ->
            match entity.GetMovementState world with
            | Standing _ -> ()
            | Moving (startTime, lastStepTime) ->
                match entity.GetCharacterType world with
                | Player ->
                    let strideTime = GameTime.ofSeconds 0.75
                    let offsetTime = GameTime.ofSeconds 0.255
                    let localStepTime = entity.GetCharacterTime world - lastStepTime + offsetTime
                    if localStepTime >= strideTime then
                        let notJustTurning =
                            animatedModel.GetAnimation world
                            |> Animation.tryFindClip (function Frame (name, _, _) -> name.Contains "Walk" | _ -> false)
                            |> _.IsSome
                        let volume = if notJustTurning then 0.15f else 0.0f
                        let velocityFlat = (entity.GetLinearVelocity world).WithY(0.0f).Length() * 0.5f
                        let volume = volume * velocityFlat
                        World.playSound 0.0f 0.0f volume Assets.Gameplay.StepSound world
                        entity.SetMovementState (Moving (startTime, lastStepTime + strideTime)) world
                | Hunter | Stalker ->
                    let strideTime = GameTime.ofSeconds 0.7
                    let offsetTime = GameTime.ofSeconds 0.3
                    let localStepTime = entity.GetCharacterTime world - lastStepTime + offsetTime
                    if localStepTime >= strideTime then
                        let playerPosition = Simulants.GameplayPlayer.GetPosition world
                        let entityPosition = entity.GetPosition world
                        let deltaWithYScaled = (playerPosition - entityPosition).MapY ((*) Constants.Gameplay.StepSoundDistanceYScalar)
                        let distanceFromPlayer = deltaWithYScaled.Length ()
                        let volume = 0.5f
                        World.playSound distanceFromPlayer 0.0f volume Assets.Gameplay.StompSound world
                        entity.SetMovementState (Moving (startTime, lastStepTime + strideTime)) world
        | AttackState attack ->
            let localTime = entity.GetCharacterTime world - attack.AttackTime
            if localTime > 0.12 && not attack.AttackSoundPlayed then
                let attack = { attack with AttackSoundPlayed = true }
                entity.SetActionState (AttackState attack) world
                World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Gameplay.SlashSound world
            let animation = Animation.makeFrame "Attack" localTime Once
            animatedModel.SetAnimation animation world
        | InventoryState -> ()
        | InsertionState insertion -> ()
        | InvestigationState investigation -> ()
        | HideState hide -> ()
        | InjuryState injury ->
            let localTime = entity.GetCharacterTime world - injury.InjuryTime
            let animation = Animation.makeFrame "WalkBack" localTime Once
            animatedModel.SetAnimation animation world
        | WoundState wound ->
            let localTime = entity.GetCharacterTime world - wound.WoundTime
            let animation = Animation.makeFrame "WalkBack" localTime Loop
            animatedModel.SetAnimation animation world

        // declare weapon
        let weaponTransform =
            match animatedModel.TryGetBoneTransformByName Constants.Gameplay.CharacterWeaponHandBoneName world with
            | Some weaponHandBoneTransform ->
                Matrix4x4.CreateTranslation (v3 -0.1f 0.0f 0.02f) *
                Matrix4x4.CreateFromAxisAngle (v3Forward, MathF.PI_OVER_2) *
                weaponHandBoneTransform
            | None -> m4Identity
        let (_, results) =
            World.doRigidModel Constants.Gameplay.CharacterWeaponName
                [Entity.Position @= weaponTransform.Translation
                 Entity.Rotation @= weaponTransform.Rotation
                 Entity.Offset .= v3 0.0f 0.5f 0.0f
                 Entity.MountOpt .= None
                 Entity.Visible .= false
                 Entity.Pickable .= false
                 Entity.StaticModel @= entity.GetWeaponModel world
                 Entity.BodyEnabled @= characterType.IsEnemy
                 Entity.BodyType .= Static
                 Entity.BodyShape .= BoxShape { Size = v3 0.3f 1.2f 0.3f; TransformOpt = Some (Affine.makeTranslation (v3 0.0f 0.6f 0.0f)); PropertiesOpt = None }
                 Entity.Sensor .= true
                 Entity.NavShape .= EmptyNavShape] world

        // process weapon collisions
        for result in results do
            match result with
            | BodyPenetrationData penetration ->
                match penetration.BodyShapePenetratee.BodyId.BodySource with
                | :? Entity as penetratee when penetratee.Is<CharacterDispatcher> world && penetratee <> entity ->
                    if characterType.IsPlayer <> (penetratee.GetCharacterType world).IsPlayer then
                        entity.WeaponCollisions.Map (Set.add penetratee) world
                | _ -> ()
            | BodySeparationExplicitData explicit ->
                match explicit.BodyShapeSeparatee.BodyId.BodySource with
                | :? Entity as separatee when separatee.Is<CharacterDispatcher> world && separatee <> entity ->
                    entity.WeaponCollisions.Map (Set.remove separatee) world
                | _ -> ()
            | BodySeparationImplicitData implicit ->
                match implicit.BodyId.BodySource with
                | :? Entity as separatee -> entity.WeaponCollisions.Map (Set.remove separatee) world
                | _ -> ()
            | BodyTransformData _ -> ()

        // process attacks
        match entity.GetActionState world with
        | AttackState attack ->
            let localTime = entity.GetCharacterTime world - attack.AttackTime
            if localTime >= 0.2 && localTime < 0.8 then
                let weaponCollisions = entity.GetWeaponCollisions world
                let attackedCharacters = Set.difference weaponCollisions attack.AttackedCharacters
                entity.SetActionState (AttackState { attack with AttackedCharacters = Set.union attack.AttackedCharacters weaponCollisions }) world
                for character in attackedCharacters do
                    World.publish character entity.AttackEvent entity world
            else entity.SetActionState (AttackState attack) world
        | _ -> ()

        // process death
        match entity.GetActionState world with
        | WoundState wound when wound.WoundTime >= entity.GetCharacterTime world - GameTime.ofSeconds 1.0 && not wound.WoundEventPublished ->
            World.publish () entity.DeathEvent entity world
            let wound = { wound with WoundEventPublished = true }
            entity.SetActionState (WoundState wound) world
        | _ -> ()

    override this.RayCast (ray, entity, world) =
        let animatedModel = entity / Constants.Gameplay.CharacterAnimatedModelName
        match animatedModel.RayCast ray world with
        | [||] ->
            let weapon = entity / Constants.Gameplay.CharacterWeaponName
            weapon.RayCast ray world
        | intersections -> intersections

    /// Process the character state.
    abstract ProcessCharacterState : Entity * World -> unit

    /// Process the character visuals, returning at least an animated model.
    abstract DeclareCharacterVisuals : Entity * World -> Entity