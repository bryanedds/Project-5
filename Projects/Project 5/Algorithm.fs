namespace MyGame
open System
open System.Numerics
open Prime
open Nu
open MyGame

[<RequireQualifiedAccess>]
module Algorithm =

    let computeSightRays (sightDistance : single) position rotation =
        let sightPosition = position + v3Up * 1.25f
        let sightRotation = rotation
        seq {
            for i in 0 .. dec 15 do
                let angle = Quaternion.CreateFromAxisAngle (v3Up, single i * 5.0f - 35.0f |> degToRadF)
                let scanRotation = sightRotation * angle
                Ray3 (sightPosition, scanRotation.Forward * sightDistance) }

    let getTargetInSight sightDistance position rotation bodyId targetIds world =
        let targetSightings =
            seq {
                for sightRay in computeSightRays sightDistance position rotation do
                    let sightedOpt =
                        World.rayCastBodies3d sightRay UInt64.MaxValue UInt64.MaxValue false world
                        |> Seq.filter (fun intersection -> intersection.BodyShapeIntersected.BodyId <> bodyId)
                        |> Seq.filter (fun intersection -> intersection.BodyShapeIntersected.BodyId.BodySource.Name <> Constants.Gameplay.CharacterWeaponName)
                        |> Seq.tryHead
                    match sightedOpt with
                    | Some scanned when Set.contains scanned.BodyShapeIntersected.BodyId targetIds -> true
                    | Some _ | None -> () }
        Seq.notEmpty targetSightings

    let computeEyeDistanceScalar time position (rotation : Quaternion) actionState (entity : Entity) (world : World) =
        let eyeDistanceScalarA = ActionState.computeEyeDistanceScalar time actionState
        let positionEyeLevel = position + v3Up * Constants.Gameplay.PlayerEyeLevel
        let ray = Ray3 (positionEyeLevel, rotation.Back * Constants.Gameplay.PlayerEyeDistance)
        let entityEhs = entity / Constants.Gameplay.CharacterExpandedHideSensorName
        let eyeDistanceScalarBOpt =
            if entity = Simulants.GameplayPlayer then
                World.rayCastBodies3d ray UInt64.MaxValue UInt64.MaxValue false world
                |> Seq.filter (fun intersection -> not (World.getBodySensor intersection.BodyShapeIntersected.BodyId world))
                |> Seq.filter (fun intersection -> intersection.BodyShapeIntersected.BodyId.BodySource <> entity)
                |> Seq.filter (fun intersection -> intersection.BodyShapeIntersected.BodyId.BodySource <> entityEhs)
                |> Seq.choose (fun intersection -> match tryCast<Entity> intersection.BodyShapeIntersected.BodyId.BodySource with Some entity -> Some (intersection.Progress, entity) | None -> None)
                |> Seq.map fst
                |> Seq.tryHead
            else None
        match eyeDistanceScalarBOpt with
        | Some eyeDistanceScalarB -> min eyeDistanceScalarA eyeDistanceScalarB
        | None -> eyeDistanceScalarA

    let computePlayerVisibilityScalar time position rotation actionState entity world =
        let eyeDistanceScalar = computeEyeDistanceScalar time position rotation actionState entity world
        let eyeDistance = eyeDistanceScalar * Constants.Gameplay.PlayerEyeDistance
        if eyeDistance > Constants.Gameplay.PlayerVisibilityDistanceMin then
            (eyeDistance - Constants.Gameplay.PlayerVisibilityDistanceMin) /
            (Constants.Gameplay.PlayerEyeDistance - Constants.Gameplay.PlayerVisibilityDistanceMin) +
            0.0001f |> saturate
        else 0.0f