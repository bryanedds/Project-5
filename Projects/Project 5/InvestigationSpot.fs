namespace MyGame
open System
open System.Numerics
open Prime
open Nu
open MyGame

[<AutoOpen>]
module InvestigationSpotExtensions =
    type Entity with
        member this.GetViewDistance world : single = this.Get (nameof this.ViewDistance) world
        member this.SetViewDistance (value : single) world = this.Set (nameof this.ViewDistance) value world
        member this.ViewDistance = lens (nameof this.ViewDistance) this this.GetViewDistance this.SetViewDistance
        member this.GetInvestigationPhase world : InvestigationPhase = this.Get (nameof this.InvestigationPhase) world
        member this.SetInvestigationPhase (value : InvestigationPhase) world = this.Set (nameof this.InvestigationPhase) value world
        member this.InvestigationPhase = lens (nameof this.InvestigationPhase) this this.GetInvestigationPhase this.SetInvestigationPhase
        member this.GetInvestigationSpotTime world : GameTime = this.Get (nameof this.InvestigationSpotTime) world
        member this.SetInvestigationSpotTime (value : GameTime) world = this.Set (nameof this.InvestigationSpotTime) value world
        member this.InvestigationSpotTime = lens (nameof this.InvestigationSpotTime) this this.GetInvestigationSpotTime this.SetInvestigationSpotTime
        member this.GetInvestigationSpotDelta (world : World) = if this.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta

type InvestigationSpotDispatcher () =
    inherit Entity3dDispatcherImSim (true)

    static member Facets =
        [typeof<RigidBodyFacet>]

    static member Properties =
        [define Entity.BodyShape (BoxShape { Size = v3One; TransformOpt = None; PropertiesOpt = None })
         define Entity.Sensor true
         define Entity.ViewDistance 5.0f
         define Entity.InvestigationPhase InvestigationNotStarted
         define Entity.InteractionResult Nothing
         define Entity.InvestigationSpotTime GameTime.zero]

    override this.PreUpdate (entity, world) =
        entity.SetInvestigationSpotTime (entity.GetInvestigationSpotTime world + entity.GetInvestigationSpotDelta world) world

    override this.Process (entity, world) =

        // declare multi-layer icon
        let phase = entity.GetInvestigationPhase world
        let viewDistance = entity.GetViewDistance world
        let distanceScalar =
            let playerPosition = Simulants.GameplayPlayer.GetPosition world + v3Up * 1.25f
            let playerDistance = playerPosition.Distance (entity.GetPosition world)
            if playerDistance < dec viewDistance then 1.0f
            elif playerDistance > viewDistance then 0.0f
            else (viewDistance - playerDistance) / viewDistance
        let visibility = single (inc (entity.GetInvestigationSpotTime world).Seconds % 2.0 * double distanceScalar / 2.0)
        let albedoImage =
            match phase with
            | InvestigationNotStarted -> Assets.Gameplay.InvestigationPendingIconAlbedoImage
            | InvestigationStarted _ -> Assets.Gameplay.InvestigationProcedingIconAlbedoImage
            | InvestigationFinished _ -> Assets.Gameplay.InvestigationConcludedIconAlbedoImage
        let emissionImage = Assets.Gameplay.IconEmissionImage
        let albedoColor = colorOne.WithA visibility
        let cels = if phase.IsInvestigationStarted then 8 else 1
        for layer in 0 .. dec 2 do
            let depthTest = if layer = 0 then LessThanOrEqualTest else AlwaysPassTest
            let material = { Material.defaultMaterial with AlbedoImageOpt = ValueSome albedoImage; EmissionImageOpt = ValueSome emissionImage; DepthTestOpt = ValueSome depthTest }
            let albedoColor = albedoColor.MapA (fun a -> if layer = 0 then a * 0.8f else a * 0.2f)
            let materialProperties = { MaterialProperties.defaultProperties with AlbedoOpt = ValueSome albedoColor; SpecularScalarOpt = ValueSome 0.0f }
            World.doAnimatedBillboard ("InvestigationIcon+" + string layer)
                [Entity.Rotation @= quatIdentity
                 Entity.ScaleLocal .= v3Dup 0.1f
                 Entity.CastShadow .= false
                 Entity.MaterialProperties @= materialProperties
                 Entity.Material @= material
                 Entity.RenderStyle .= Forward (0.0f, Single.MaxValue)
                 Entity.AnimationDelay .= 1.0
                 Entity.CelCount @= cels
                 Entity.CelRun @= cels] world

        // toggle based on result and advents
        match entity.GetInteractionResult world with
        | Description _ -> ()
        | Narration narration ->
            let advents = Simulants.Gameplay.Get "Advents" world
            let visible = not (Set.contains (Narrated narration) advents)
            entity.SetBodyEnabled visible world
            match entity.TryGetMountee world with
            | Some mountee -> mountee.SetVisibleLocal visible world
            | None -> ()
        | Find itemType ->
            let advents = Simulants.Gameplay.Get "Advents" world
            let visible = not (Set.contains (Found itemType) advents)
            entity.SetBodyEnabled visible world
            match entity.TryGetMountee world with
            | Some mountee -> mountee.SetVisibleLocal visible world
            | None -> ()
        | FindNonUnique (_, advent) ->
            let advents = Simulants.Gameplay.Get "Advents" world
            let visible = not (Set.contains advent advents)
            entity.SetBodyEnabled visible world
            match entity.TryGetMountee world with
            | Some mountee -> mountee.SetVisibleLocal visible world
            | None -> ()
        | EndGame -> ()
        | Nothing -> ()

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important (v3Dup 1.0f) v3Zero