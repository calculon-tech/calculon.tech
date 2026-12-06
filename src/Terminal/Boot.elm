module Terminal.Boot exposing
    ( advanceBoot
    , finishBoot
    , scheduleBootTick
    )

import Process
import Task
import Types
    exposing
        ( BootState(..)
        , Model
        , Msg(..)
        , charDelayMs
        , enterPauseMs
        , nextCmdPauseMs
        , normalizedStartupCommands
        )


scheduleBootTick : Int -> Float -> Cmd Msg
scheduleBootTick runId delayMs =
    Process.sleep delayMs
        |> Task.perform (\_ -> BootTick runId)


-- Incrementing bootRunId invalidates in-flight sleep timers from an interrupted run.
finishBoot : Model -> Model
finishBoot model =
    case model.bootState of
        BootDone ->
            model

        _ ->
            { model
                | bootState = BootDone
                , bootRunId = model.bootRunId + 1
            }


advanceBoot : Int -> Model -> ( Model, Cmd Msg )
advanceBoot runId model =
    if runId /= model.bootRunId then
        ( model, Cmd.none )

    else
        let
            commands =
                normalizedStartupCommands model.config
        in
        case model.bootState of
            BootDone ->
                ( model, Cmd.none )

            BootTyping state ->
                if state.runId /= runId then
                    ( model, Cmd.none )

                else
                    case commands |> List.drop state.cmdIndex |> List.head of
                        Nothing ->
                            ( { model | bootState = BootDone }, Cmd.none )

                        Just cmd ->
                            let
                                nextCount =
                                    state.charCount + 1
                            in
                            if nextCount < String.length cmd then
                                ( { model
                                    | bootState =
                                        BootTyping
                                            { runId = runId
                                            , cmdIndex = state.cmdIndex
                                            , charCount = nextCount
                                            }
                                  }
                                , scheduleBootTick runId charDelayMs
                                )

                            else
                                ( { model
                                    | bootState =
                                        BootPauseBeforePrint
                                            { runId = runId
                                            , cmdIndex = state.cmdIndex
                                            }
                                  }
                                , scheduleBootTick runId enterPauseMs
                                )

            BootPauseBeforePrint state ->
                if state.runId /= runId then
                    ( model, Cmd.none )

                else
                    ( { model
                        | bootState =
                            BootPauseBeforeNext
                                { runId = runId
                                , completedCount = state.cmdIndex + 1
                                }
                      }
                    , scheduleBootTick runId nextCmdPauseMs
                    )

            BootPauseBeforeNext state ->
                if state.runId /= runId then
                    ( model, Cmd.none )

                else if state.completedCount >= List.length commands then
                    ( { model | bootState = BootDone }, Cmd.none )

                else
                    ( { model
                        | bootState =
                            BootTyping
                                { runId = runId
                                , cmdIndex = state.completedCount
                                , charCount = 0
                                }
                      }
                    , scheduleBootTick runId charDelayMs
                    )
