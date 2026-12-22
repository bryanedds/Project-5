namespace MyGame
open System
open System.Numerics
open Prime
open Nu
open MyGame

[<AutoOpen>]
module DoorSpotExtensions =
    type Entity with
        member this.GetDoorState world : DoorState = this.Get (nameof this.DoorState) world
        member this.SetDoorState (value : DoorState) world = this.Set (nameof this.DoorState) value world
        member this.DoorState = lens (nameof this.DoorState) this this.GetDoorState this.SetDoorState
        member this.GetRotationInitial world : Quaternion = this.Get (nameof this.RotationInitial) world
        member this.SetRotationInitial (value : Quaternion) world = this.Set (nameof this.RotationInitial) value world
        member this.RotationInitial = lens (nameof this.RotationInitial) this this.GetRotationInitial this.SetRotationInitial
        member this.GetClosable world : bool = this.Get (nameof this.Closable) world
        member this.SetClosable (value : bool) world = this.Set (nameof this.Closable) value world
        member this.Closable = lens (nameof this.Closable) this this.GetClosable this.SetClosable
        member this.GetDoorSpotTime world : GameTime = this.Get (nameof this.DoorSpotTime) world
        member this.SetDoorSpotTime (value : GameTime) world = this.Set (nameof this.DoorSpotTime) value world
        member this.DoorSpotTime = lens (nameof this.DoorSpotTime) this this.GetDoorSpotTime this.SetDoorSpotTime
        member this.GetDoorSpotDelta (world : World) = if this.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta

type DoorSpotDispatcher () =
    inherit Entity3dDispatcherImSim (true)

    static member Facets =
        [typeof<RigidBodyFacet>]

    static member Properties =
        [define Entity.BodyShape (BoxShape { Size = v3One; TransformOpt = None; PropertiesOpt = None })
         define Entity.Sensor true
         define Entity.DoorState DoorClosed
         define Entity.RotationInitial quatIdentity
         define Entity.Closable true
         define Entity.DoorSpotTime GameTime.zero]

    override this.Register (entity, world) =
        match entity.Parent with
        | :? Entity as parent -> entity.SetRotationInitial (parent.GetRotation world) world
        | _ -> Log.warn "Door parent not an entity as intended."

    override this.PreUpdate (entity, world) =
        entity.SetDoorSpotTime (entity.GetDoorSpotTime world + entity.GetDoorSpotDelta world) world

    override this.Process (entity, world) =
        match entity.Parent with
        | :? Entity as parent ->
            let rotationInitial = entity.GetRotationInitial world
            match entity.GetDoorState world with
            | DoorClosed ->
                parent.SetRotationLocal rotationInitial world
            | DoorOpening startTime ->
                let progress = GameTime.progressF startTime (entity.GetDoorSpotTime world) 1.25
                let openness = progress * 2.0f
                parent.SetRotation (Quaternion.CreateFromAxisAngle (v3Down, openness) * rotationInitial) world
                if progress = 1.0f then entity.SetDoorState DoorOpened world
            | DoorOpened ->
                parent.SetRotation (Quaternion.CreateFromAxisAngle (v3Down, 2.0f) * rotationInitial) world
            | DoorClosing startTime ->
                let progress = GameTime.progressF startTime (entity.GetDoorSpotTime world) 1.25
                let openness = (1.0f - progress) * 2.0f
                parent.SetRotation (Quaternion.CreateFromAxisAngle (v3Down, openness) * rotationInitial) world
                if progress = 1.0f then entity.SetDoorState DoorClosed world
        | _ -> ()

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important (v3Dup 1.0f) v3Zero