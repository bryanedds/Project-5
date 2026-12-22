namespace MyGame
open System
open System.Numerics
open Prime
open Nu
open MyGame

[<AutoOpen>]
module InsertionSpotExtensions =
    type Entity with
        member this.GetInsertionPhase world : InsertionPhase = this.Get (nameof this.InsertionPhase) world
        member this.SetInsertionPhase (value : InsertionPhase) world = this.Set (nameof this.InsertionPhase) value world
        member this.InsertionPhase = lens (nameof this.InsertionPhase) this this.GetInsertionPhase this.SetInsertionPhase
        member this.GetInsertionKey world : ItemType = this.Get (nameof this.InsertionKey) world
        member this.SetInsertionKey (value : ItemType) world = this.Set (nameof this.InsertionKey) value world
        member this.InsertionKey = lens (nameof this.InsertionKey) this this.GetInsertionKey this.SetInsertionKey
        member this.GetInteractionResult world : InteractionResult = this.Get (nameof this.InteractionResult) world
        member this.SetInteractionResult (value : InteractionResult) world = this.Set (nameof this.InteractionResult) value world
        member this.InteractionResult = lens (nameof this.InteractionResult) this this.GetInteractionResult this.SetInteractionResult
        member this.GetInsertionSpotTime world : GameTime = this.Get (nameof this.InsertionSpotTime) world
        member this.SetInsertionSpotTime (value : GameTime) world = this.Set (nameof this.InsertionSpotTime) value world
        member this.InsertionSpotTime = lens (nameof this.InsertionSpotTime) this this.GetInsertionSpotTime this.SetInsertionSpotTime
        member this.GetInsertionSpotDelta (world : World) = if this.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta

type InsertionSpotDispatcher () =
    inherit Entity3dDispatcherImSim (true)

    static member Facets =
        [typeof<RigidBodyFacet>]

    static member Properties =
        [define Entity.BodyShape (BoxShape { Size = v3One; TransformOpt = None; PropertiesOpt = None })
         define Entity.Sensor true
         define Entity.InsertionPhase InsertionNotStarted
         define Entity.InsertionKey BlackKey
         define Entity.InteractionResult Nothing
         define Entity.InsertionSpotTime GameTime.zero]

    override this.PreUpdate (entity, world) =
        entity.SetInsertionSpotTime (entity.GetInsertionSpotTime world + entity.GetInsertionSpotDelta world) world

    override this.Process (entity, world) =
        match entity.GetInsertionPhase world with
        | InsertionNotStarted -> ()
        | InsertionStarted startTime ->
            let localTime = entity.GetInsertionSpotTime world - startTime
            if localTime > 4.0 then entity.SetInsertionPhase InsertionFinished world
        | InsertionFinished -> ()

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important (v3Dup 1.0f) v3Zero