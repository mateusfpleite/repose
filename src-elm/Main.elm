port module Main exposing (main)

import Browser
import Html exposing (Html, button, div, h1, h2, p, span, text)
import Html.Attributes exposing (class, disabled, value)
import Html.Events exposing (onClick, onInput)
import Json.Decode as Decode
import Json.Encode as Encode
import Time


port sendToJs : Encode.Value -> Cmd msg
port receiveFromJs : (Decode.Value -> msg) -> Sub msg


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }


type alias Flags =
    { isOverlay : Bool
    }


type Page
    = StatusPage
    | SettingsPage
    | PausePage
    | DailyPlanPage


type SettingsLockState
    = Unlocked           -- First save allowed
    | FirstWarning       -- Show "Nice try" dialog
    | PleaseClicked      -- Show "Ok, but only this time"
    | FullyLocked        -- No more changes today


-- Times are minutes since local midnight
type alias FocusWindow =
    { start : Int
    , end : Int
    }


type alias Rhythm =
    { interval : Int
    , duration : Int
    }


defaultRhythm : Rhythm
defaultRhythm =
    Rhythm 45 30


type alias DailyPlan =
    { windows : List FocusWindow
    , locked : Bool
    , canPlan : Bool
    , locksAt : Maybe Int
    , focusUntil : Maybe Int
    , activeStart : Int
    , activeEnd : Int
    , day : String
    , personalLocked : Bool
    , rememberedPersonal : Maybe Rhythm
    }


maxFocusWindows : Int
maxFocusWindows =
    3


type alias Model =
    { currentPage : Page
    , pauseCountdown : Int
    , timerRemaining : Int
    , message : String
    , dndActive : Bool
    , dndRemaining : Int
    , isOverlay : Bool
    -- Settings lock state
    , settingsLockState : SettingsLockState
    , showDialog : Bool
    , savedRhythm : Rhythm
    , settingsDraft : Maybe Rhythm
    , settingsVisit : Int
    -- Toast notification
    , toastMessage : Maybe String
    , toastVisible : Bool
    -- Daily plan
    , dailyPlan : DailyPlan
    , saving : Bool
    , usePersonal : Bool
    , editingInterval : String
    , editingDuration : String
    , editingWindows : List FocusWindow
    }


type Msg
    = NoOp
    | ReceivedFromJs Decode.Value
    | ContinueClicked
    | GoToSettings
    | GoToStatus
    | SelectPreset Int Int
    | SaveSettings
    | ToggleDnd
    | CloseApp
    -- Dialog messages
    | DismissDialog
    | PleaseLetMeChange
    | ConfirmOverride
    -- Toast
    | HideToast
    -- Daily plan
    | GoToDailyPlan
    | AddFocusWindow
    | RemoveFocusWindow Int
    | SetWindowStart Int String
    | SetWindowEnd Int String
    | UsePersonal Bool
    | EditInterval String
    | EditDuration String
    | SaveDailyPlan
    | PlanLater


-- Witty messages for pause screen
pauseMessages : List String
pauseMessages =
    [ "Your spine called. It has opinions."
    , "Stand up. Look around. Remember you have legs."
    , "Your screen will still be here. Probably."
    , "This is the part where you stretch."
    , "Blink. Breathe. Be a human for a moment."
    ]


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { currentPage = if flags.isOverlay then PausePage else StatusPage
      , pauseCountdown = 30
      , timerRemaining = 0
      , message = "Stand up. Stretch. Your work isn't going anywhere."
      , dndActive = False
      , dndRemaining = 2
      , isOverlay = flags.isOverlay
      -- Settings lock
      , settingsLockState = Unlocked
      , showDialog = False
      , savedRhythm = defaultRhythm
      , settingsDraft = Nothing
      , settingsVisit = 0
      -- Toast
      , toastMessage = Nothing
      , toastVisible = False
      -- Daily plan
      , dailyPlan =
            { windows = []
            , locked = False
            , canPlan = False
            , locksAt = Nothing
            , focusUntil = Nothing
            , activeStart = 540
            , day = ""
            , personalLocked = False
            , rememberedPersonal = Nothing
            , activeEnd = 1080
            }
      , saving = False
      , usePersonal = False
      , editingInterval = ""
      , editingDuration = ""
      , editingWindows = []
      }
    , sendToJs (Encode.object [ ( "action", Encode.string "init" ) ])
    )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NoOp ->
            ( model, Cmd.none )

        ReceivedFromJs value ->
            case Decode.decodeValue decodeJsMessage value of
                Ok jsMsg ->
                    handleJsMessage jsMsg model

                Err _ ->
                    ( model, Cmd.none )

        ContinueClicked ->
            ( model
            , sendToJs (Encode.object [ ( "action", Encode.string "closePause" ) ])
            )

        GoToSettings ->
            -- Reload config so a new day's unlock shows up without restarting
            ( { model | currentPage = SettingsPage, settingsDraft = Nothing, settingsVisit = model.settingsVisit + 1 }
            , sendToJs (Encode.object [ ( "action", Encode.string "loadConfig" ) ])
            )

        GoToStatus ->
            ( { model | currentPage = StatusPage }, Cmd.none )

        SelectPreset interval duration ->
            if model.saving || model.dailyPlan.personalLocked then
                ( model, Cmd.none )

            else
                ( { model | settingsDraft = Just (Rhythm interval duration) }, Cmd.none )

        SaveSettings ->
            case model.settingsLockState of
                Unlocked ->
                    saveSettings model

                FirstWarning ->
                    -- Second attempt - show dialog
                    ( { model | showDialog = True }, Cmd.none )

                PleaseClicked ->
                    -- After clicking "please" - this shouldn't happen, dialog handles it
                    ( model, Cmd.none )

                FullyLocked ->
                    -- Third+ attempt - show final locked dialog
                    ( { model | showDialog = True }, Cmd.none )

        ToggleDnd ->
            ( model
            , sendToJs
                (Encode.object
                    [ ( "action", Encode.string "toggleDnd" )
                    ]
                )
            )

        CloseApp ->
            ( model
            , sendToJs
                (Encode.object
                    [ ( "action", Encode.string "closeApp" )
                    ]
                )
            )

        DismissDialog ->
            -- Discard the unconfirmed preset.
            ( { model
                | showDialog = False
                , settingsDraft = Nothing
              }
            , Cmd.none
            )

        PleaseLetMeChange ->
            -- User clicked "Please, I really need to change"
            ( { model | settingsLockState = PleaseClicked }, Cmd.none )

        ConfirmOverride ->
            saveSettings model

        HideToast ->
            ( { model | toastVisible = False }, Cmd.none )

        GoToDailyPlan ->
            ( openDailyPlan model, Cmd.none )

        AddFocusWindow ->
            case newFocusWindow model.dailyPlan model.editingWindows of
                Just window ->
                    ( { model | editingWindows = model.editingWindows ++ [ window ] }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        RemoveFocusWindow index ->
            ( { model
                | editingWindows =
                    List.indexedMap Tuple.pair model.editingWindows
                        |> List.filter (\( i, _ ) -> i /= index)
                        |> List.map Tuple.second
              }
            , Cmd.none
            )

        SetWindowStart index str ->
            ( updateEditingWindow index (\w minutes -> { w | start = minutes }) str model
            , Cmd.none
            )

        SetWindowEnd index str ->
            ( updateEditingWindow index (\w minutes -> { w | end = minutes }) str model
            , Cmd.none
            )

        UsePersonal selected ->
            ( { model | usePersonal = selected }, Cmd.none )

        EditInterval str ->
            ( { model | editingInterval = str }, Cmd.none )

        EditDuration str ->
            ( { model | editingDuration = str }, Cmd.none )

        SaveDailyPlan ->
            case ( model.usePersonal, personalDraft model ) of
                ( True, Nothing ) ->
                    ( model, Cmd.none )

                ( _, draft ) ->
                    ( { model | saving = True }
                    , sendToJs
                        (Encode.object
                            [ ( "action", Encode.string "saveDailyPlan" )
                            , ( "expectedDay", Encode.string model.dailyPlan.day )
                            , ( "windows", Encode.list encodeFocusWindow model.editingWindows )
                            , ( "personal", if model.usePersonal then encodePersonal draft else Encode.null )
                            ]
                        )
                    )

        PlanLater ->
            -- Planning reopens by itself at the next reminder
            ( { model | currentPage = StatusPage }, Cmd.none )


saveSettings : Model -> ( Model, Cmd Msg )
saveSettings model =
    let
        rhythm =
            Maybe.withDefault model.savedRhythm model.settingsDraft
    in
    if model.dailyPlan.personalLocked || model.saving then
        ( model, Cmd.none )

    else
        ( { model | saving = True, showDialog = False }
        , sendToJs
            (Encode.object
                [ ( "action", Encode.string "saveConfig" )
                , ( "interval", Encode.int rhythm.interval )
                , ( "pauseDuration", Encode.int rhythm.duration )
                , ( "settingsVisit", Encode.int model.settingsVisit )
                ]
            )
        )


encodePersonal : Maybe Rhythm -> Encode.Value
encodePersonal draft =
    case draft of
        Just rhythm ->
            Encode.object
                [ ( "interval_minutes", Encode.int rhythm.interval )
                , ( "pause_duration_seconds", Encode.int rhythm.duration )
                ]

        Nothing ->
            Encode.null


openDailyPlan : Model -> Model
openDailyPlan model =
    let
        current =
            model.savedRhythm

        initial =
            model.dailyPlan.rememberedPersonal
                |> Maybe.withDefault
                    (if validPersonal current then current else defaultRhythm)
    in
    { model
        | currentPage = DailyPlanPage
        , editingWindows = model.dailyPlan.windows
        , usePersonal = False
        , editingInterval = String.fromInt initial.interval
        , editingDuration = String.fromInt initial.duration
        , showDialog = False
    }


validPersonal : Rhythm -> Bool
validPersonal rhythm =
    rhythm.interval >= 1 && rhythm.interval <= 90 && rhythm.duration >= 1 && rhythm.duration <= 300


newFocusWindow : DailyPlan -> List FocusWindow -> Maybe FocusWindow
newFocusWindow plan windows =
    let
        -- Start where the last window ends
        start =
            windows
                |> List.map .end
                |> List.maximum
                |> Maybe.withDefault plan.activeStart
    in
    if List.length windows < maxFocusWindows && start < plan.activeEnd then
        Just { start = start, end = min (start + 60) plan.activeEnd }

    else
        Nothing


updateEditingWindow : Int -> (FocusWindow -> Int -> FocusWindow) -> String -> Model -> Model
updateEditingWindow index setTime str model =
    case String.toInt str of
        Just minutes ->
            { model
                | editingWindows =
                    List.indexedMap
                        (\i w ->
                            if i == index then
                                setTime w minutes

                            else
                                w
                        )
                        model.editingWindows
            }

        Nothing ->
            model


encodeFocusWindow : FocusWindow -> Encode.Value
encodeFocusWindow window =
    Encode.object
        [ ( "start", Encode.int window.start )
        , ( "end", Encode.int window.end )
        ]


type JsMessage
    = TimerTick Int
    | ShowStatus
    | ShowPause Int
    | ConfigSaved Int
    | ConfigLoaded Int Int Int
    | DndStatus Bool Int
    | DailyPlanLoaded DailyPlan
    | DailyPlanSaved DailyPlan
    | DailyPlanError String
    | ShowDailyPlan
    | ShowSettings


decodeJsMessage : Decode.Decoder JsMessage
decodeJsMessage =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\msgType ->
                case msgType of
                    "timerTick" ->
                        Decode.map TimerTick (Decode.field "remaining" Decode.int)

                    "showStatus" ->
                        Decode.succeed ShowStatus

                    "showPause" ->
                        Decode.map ShowPause (Decode.field "duration" Decode.int)

                    "configSaved" ->
                        Decode.map ConfigSaved (Decode.field "settingsVisit" Decode.int)

                    "configLoaded" ->
                        Decode.map3 ConfigLoaded
                            (Decode.field "interval" Decode.int)
                            (Decode.field "pauseDuration" Decode.int)
                            (Decode.field "settingsChangesToday" Decode.int)

                    "dndStatus" ->
                        Decode.map2 DndStatus
                            (Decode.field "active" Decode.bool)
                            (Decode.field "remaining" Decode.int)

                    "dailyPlanLoaded" ->
                        Decode.map DailyPlanLoaded (Decode.field "plan" decodeDailyPlan)

                    "dailyPlanSaved" ->
                        Decode.map DailyPlanSaved (Decode.field "plan" decodeDailyPlan)

                    "dailyPlanError" ->
                        Decode.map DailyPlanError (Decode.field "message" Decode.string)

                    "showDailyPlan" ->
                        Decode.succeed ShowDailyPlan

                    "showSettings" ->
                        Decode.succeed ShowSettings

                    _ ->
                        Decode.fail "Unknown message type"
            )


decodeDailyPlan : Decode.Decoder DailyPlan
decodeDailyPlan =
    Decode.map8 DailyPlan
        (Decode.field "windows"
            (Decode.list
                (Decode.map2 FocusWindow
                    (Decode.field "start" Decode.int)
                    (Decode.field "end" Decode.int)
                )
            )
        )
        (Decode.field "locked" Decode.bool)
        (Decode.field "canPlan" Decode.bool)
        (Decode.field "locksAt" (Decode.nullable Decode.int))
        (Decode.field "focusUntil" (Decode.nullable Decode.int))
        (Decode.field "activeStart" Decode.int)
        (Decode.field "activeEnd" Decode.int)
        (Decode.field "day" Decode.string)
        |> Decode.andThen
            (\withRemembered ->
                Decode.map2 withRemembered
                    (Decode.field "personalLocked" Decode.bool)
                    (Decode.field "rememberedPersonal"
                        (Decode.nullable
                            (Decode.map2 Rhythm
                                (Decode.field "interval_minutes" Decode.int)
                                (Decode.field "pause_duration_seconds" Decode.int)
                            )
                        )
                    )
            )


handleJsMessage : JsMessage -> Model -> ( Model, Cmd Msg )
handleJsMessage jsMsg model =
    case jsMsg of
        TimerTick remaining ->
            ( { model | timerRemaining = remaining }
            , Cmd.none
            )

        ShowStatus ->
            update GoToStatus model

        ShowPause duration ->
            ( { model
                | currentPage = PausePage
                , pauseCountdown = duration
              }
            , Cmd.none
            )

        ConfigSaved visit ->
            ( { model
                | saving = False
                , currentPage =
                    if model.currentPage == SettingsPage && model.settingsVisit == visit then
                        StatusPage

                    else
                        model.currentPage
                , toastVisible = True
                , toastMessage =
                    Just (if model.settingsLockState == FullyLocked then
                              "Fine. Changed. Don't make me regret this."
                          else
                              "Locked in. No take-backs (well, one)."
                         )
              }
            , Cmd.none
            )

        ConfigLoaded interval pauseDuration settingsChangesToday ->
            ( { model
                | savedRhythm = Rhythm interval pauseDuration
                , settingsLockState = lockStateFromChanges settingsChangesToday
              }
            , Cmd.none
            )

        DndStatus active remaining ->
            ( { model
                | dndActive = active
                , dndRemaining = remaining
              }
            , Cmd.none
            )

        DailyPlanLoaded plan ->
            if plan.locked && not model.dailyPlan.locked && model.currentPage == DailyPlanPage then
                -- Deadline passed while planning
                ( { model
                    | dailyPlan = plan
                    , currentPage = StatusPage
                    , toastMessage = Just "Time's up. No focus windows today."
                    , toastVisible = True
                  }
                , Cmd.none
                )

            else if model.dailyPlan.day /= "" && model.dailyPlan.day /= plan.day then
                let
                    refreshed =
                        { model | dailyPlan = plan, showDialog = False }
                in
                ( if model.currentPage == DailyPlanPage then openDailyPlan refreshed else refreshed
                , sendToJs (Encode.object [ ( "action", Encode.string "loadConfig" ) ])
                )

            else
                ( { model | dailyPlan = plan }, Cmd.none )

        DailyPlanSaved plan ->
            ( { model
                | saving = False
                , dailyPlan = plan
                , currentPage = StatusPage
                , toastMessage = Just "Locked in. No take-backs today."
                , toastVisible = True
              }
            , Cmd.none
            )

        DailyPlanError message ->
            ( { model | saving = False, toastMessage = Just message, toastVisible = True }
            , Cmd.none
            )

        ShowSettings ->
            update GoToSettings model

        ShowDailyPlan ->
            if model.dailyPlan.locked || model.currentPage == DailyPlanPage || model.currentPage == PausePage then
                ( model, Cmd.none )

            else
                update GoToDailyPlan model


lockStateFromChanges : Int -> SettingsLockState
lockStateFromChanges changesToday =
    case changesToday of
        0 ->
            Unlocked

        1 ->
            FirstWarning

        _ ->
            FullyLocked


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ receiveFromJs ReceivedFromJs
        , if model.toastVisible then
            Time.every 2500 (\_ -> HideToast)
          else
            Sub.none
        ]


view : Model -> Html Msg
view model =
    div []
        [ case model.currentPage of
            PausePage ->
                viewPauseOverlay model

            SettingsPage ->
                viewSettings model

            StatusPage ->
                viewStatus model

            DailyPlanPage ->
                viewDailyPlan model
        , if model.showDialog then
            viewSettingsDialog model
          else
            text ""
        , viewToast model
        ]


viewToast : Model -> Html Msg
viewToast model =
    case model.toastMessage of
        Just message ->
            div
                [ class
                    (if model.toastVisible then
                        "toast visible"
                     else
                        "toast"
                    )
                ]
                [ text message ]

        Nothing ->
            text ""


viewPauseOverlay : Model -> Html Msg
viewPauseOverlay model =
    div [ class "overlay" ]
        [ div [ class "overlay-content" ]
            [ h1 [] [ text "Time for a break" ]
            , p [ class "message" ] [ text model.message ]
            , div [ class "countdown" ]
                [ text (formatCountdown model.pauseCountdown) ]
            , button
                [ class "continue-btn"
                , disabled (model.pauseCountdown > 0)
                , onClick ContinueClicked
                ]
                [ text
                    (if model.pauseCountdown > 0 then
                        "Wait " ++ String.fromInt model.pauseCountdown ++ "s"
                     else
                        "I stretched, I promise"
                    )
                ]
            ]
        ]


viewStatus : Model -> Html Msg
viewStatus model =
    div [ class "container" ]
        [ h1 [] [ text "Repose" ]
        , if model.dndActive then
            div []
                [ span [ class "dnd-badge" ] [ text "Do Not Disturb" ]
                , p [ class "text-muted" ] [ text "Your spine disapproves, but ok." ]
                ]
          else
            case model.dailyPlan.focusUntil of
                Just end ->
                    div []
                        [ span [ class "focus-badge" ] [ text "Focus mode" ]
                        , p [ class "focus-ends" ] [ text ("until " ++ formatMinuteOfDay end) ]
                        , p [ class "text-muted" ] [ text "Go. Be important. I'll wait." ]
                        ]

                Nothing ->
                    div []
                        [ p [ class "status-label" ] [ text "Next break in" ]
                        , p [ class "status-timer" ] [ text (formatTime model.timerRemaining) ]
                        ]
        , viewTodaysPlan model.dailyPlan
        , div [ class "buttons" ]
            [ button [ class "btn btn-secondary", onClick GoToSettings ] [ text "Settings" ]
            , button
                [ class "btn btn-secondary"
                , onClick ToggleDnd
                , disabled (not model.dndActive && model.dndRemaining == 0)
                ]
                [ text
                    (if model.dndActive then
                        "End snooze"
                     else
                        "Snooze (" ++ String.fromInt model.dndRemaining ++ " left)"
                    )
                ]
            , button [ class "btn btn-ghost", onClick CloseApp ] [ text "Quit" ]
            ]
        ]


viewSettings : Model -> Html Msg
viewSettings model =
    let
        selected =
            Maybe.withDefault model.savedRhythm model.settingsDraft
    in
    div [ class "container settings" ]
        [ h1 [] [ text "Settings" ]
        , p [ class "field-value" ]
            [ text ("A " ++ String.fromInt selected.duration ++ "s break every " ++ String.fromInt selected.interval ++ " min") ]
        , if model.dailyPlan.personalLocked then
            p [ class "text-muted" ] [ text "Your personal rhythm is locked until tomorrow." ]
          else
            text ""
        , div [ class "buttons" ]
            (List.map
                (\rhythm ->
                    button
                        [ class "btn btn-secondary"
                        , disabled (model.saving || model.dailyPlan.personalLocked || rhythm == selected)
                        , onClick (SelectPreset rhythm.interval rhythm.duration)
                        ]
                        [ text (rhythmLabel rhythm ++ (if rhythm == defaultRhythm then " (default)" else "")) ]
                )
                [ defaultRhythm, Rhythm 60 45, Rhythm 30 120 ]
            )
        , div [ class "buttons" ]
            [ button [ class "btn", disabled (model.saving || model.dailyPlan.personalLocked), onClick SaveSettings ] [ text "Save" ]
            , button [ class "btn btn-secondary", onClick GoToStatus ] [ text "Back" ]
            ]
        ]


viewSettingsDialog : Model -> Html Msg
viewSettingsDialog model =
    div [ class "dialog-overlay visible" ]
        [ div [ class "dialog" ]
            ( case model.settingsLockState of
                FirstWarning ->
                    [ h2 [] [ text "Nice try." ]
                    , p []
                        [ text ("You already picked " ++ String.fromInt model.savedRhythm.interval ++ " minutes today. ")
                        , text "Commitment is hard, I know."
                        ]
                    , div [ class "buttons" ]
                        [ button [ class "btn btn-secondary", onClick DismissDialog ] [ text "Fine, nevermind" ]
                        , button [ class "btn", onClick PleaseLetMeChange ] [ text "Please, I really need to change" ]
                        ]
                    ]

                PleaseClicked ->
                    [ h2 [] [ text "Ok, but only this time." ]
                    , p [] [ text "I'm watching you." ]
                    , div [ class "buttons" ]
                        [ button [ class "btn", disabled model.dailyPlan.personalLocked, onClick ConfirmOverride ] [ text "Thanks, I owe you one" ]
                        ]
                    ]

                FullyLocked ->
                    [ h2 [] [ text "No." ]
                    , p []
                        [ text "You already used your one exception today. "
                        , text "See you tomorrow."
                        ]
                    , div [ class "buttons" ]
                        [ button [ class "btn btn-secondary", onClick DismissDialog ] [ text "Fair enough" ]
                        ]
                    ]

                Unlocked ->
                    -- This shouldn't happen, but handle it gracefully
                    [ text "" ]
            )
        ]


viewTodaysPlan : DailyPlan -> Html Msg
viewTodaysPlan plan =
    if plan.canPlan then
        div [ class "todays-plan" ]
            [ p [ class "plan-label" ] [ text "No plan yet" ]
            , button [ class "btn-link", onClick GoToDailyPlan ] [ text "Plan your day" ]
            ]

    else if plan.locked && not (List.isEmpty plan.windows) then
        div [ class "todays-plan" ]
            (p [ class "plan-label" ] [ text "Today's focus" ]
                :: List.map
                    (\w -> p [ class "window-summary" ] [ text (formatWindow w) ])
                    plan.windows
            )

    else
        text ""


viewDailyPlan : Model -> Html Msg
viewDailyPlan model =
    let
        plan =
            model.dailyPlan

        totalMinutes =
            model.editingWindows
                |> List.map (\w -> max 0 (w.end - w.start))
                |> List.sum
    in
    div [ class "container daily-plan" ]
        [ h1 [] [ text "What's too important to pause today?" ]
        , p [ class "text-muted plan-hint" ]
            [ text "Breaks wait until these windows end. Once locked, no changes until tomorrow." ]
        , div [ class "windows-list" ]
            (List.indexedMap (viewFocusWindowEditor plan) model.editingWindows)
        , if newFocusWindow plan model.editingWindows /= Nothing then
            button [ class "btn btn-secondary add-window", onClick AddFocusWindow ]
                [ text "+ Add focus window" ]

          else
            text ""
        , if totalMinutes > 240 then
            p [ class "warning" ]
                [ text ("That's " ++ String.fromInt (totalMinutes // 60) ++ "h without breaks. Your spine is taking notes.") ]

          else
            text ""
        , viewRhythmEditor model
        , case plan.locksAt of
            Just at ->
                p [ class "text-muted plan-deadline" ]
                    [ text ("Locks at " ++ formatMinuteOfDay at ++ " with no focus windows.") ]

            Nothing ->
                text ""
        , div [ class "buttons" ]
            [ button [ class "btn btn-secondary", onClick PlanLater ] [ text "Later" ]
            , button [ class "btn", disabled (model.saving || (model.usePersonal && personalDraft model == Nothing)), onClick SaveDailyPlan ] [ text "Lock it in" ]
            ]
        ]


rhythmLabel : Rhythm -> String
rhythmLabel rhythm =
    String.fromInt rhythm.interval ++ " min / "
        ++ (if remainderBy 60 rhythm.duration == 0 then
                String.fromInt (rhythm.duration // 60) ++ " min"
            else
                String.fromInt rhythm.duration ++ "s"
           )


personalDraft : Model -> Maybe Rhythm
personalDraft model =
    Maybe.map2 Rhythm (String.toInt model.editingInterval) (String.toInt model.editingDuration)
        |> Maybe.andThen (\rhythm -> if validPersonal rhythm then Just rhythm else Nothing)


viewRhythmEditor : Model -> Html Msg
viewRhythmEditor model =
    Html.fieldset [ class "rhythm-editor" ]
        [ Html.legend [] [ text "Break rhythm" ]
        , Html.label []
            [ Html.input
                [ Html.Attributes.type_ "checkbox"
                , Html.Attributes.checked model.usePersonal
                , Html.Events.onCheck UsePersonal
                ] []
            , text " Use my personal rhythm"
            ]
        , if model.usePersonal then
            div [ class "rhythm-fields" ]
                [ viewNumberField "Interval (1–90 min)" "90" model.editingInterval EditInterval
                , viewNumberField "Minimum break (1–300 s)" "300" model.editingDuration EditDuration
                , p [ class "text-muted" ] [ text "Locks until tomorrow when you confirm." ]
                ]
          else
            p [ class "text-muted" ]
                [ text ("Keep current rhythm: " ++ rhythmLabel model.savedRhythm) ]
        ]


viewNumberField : String -> String -> String -> (String -> Msg) -> Html Msg
viewNumberField caption upper current edit =
    Html.label []
        [ text caption
        , Html.input
            [ Html.Attributes.type_ "number"
            , Html.Attributes.min "1"
            , Html.Attributes.max upper
            , class "time-select"
            , value current
            , onInput edit
            ] []
        ]


viewFocusWindowEditor : DailyPlan -> Int -> FocusWindow -> Html Msg
viewFocusWindowEditor plan index window =
    div [ class "focus-window" ]
        [ Html.select [ class "time-select", onInput (SetWindowStart index) ]
            (timeOptions plan.activeStart (plan.activeEnd - 30) window.start)
        , span [ class "time-separator" ] [ text "to" ]
        , Html.select [ class "time-select", onInput (SetWindowEnd index) ]
            (timeOptions (plan.activeStart + 30) plan.activeEnd window.end)
        , button [ class "btn-remove", onClick (RemoveFocusWindow index) ] [ text "×" ]
        ]


timeOptions : Int -> Int -> Int -> List (Html msg)
timeOptions from to selected =
    List.range 0 ((to - from) // 30)
        |> List.map (\i -> from + i * 30)
        |> List.map
            (\minutes ->
                Html.option
                    [ value (String.fromInt minutes)
                    , Html.Attributes.selected (minutes == selected)
                    ]
                    [ text (formatMinuteOfDay minutes) ]
            )


formatWindow : FocusWindow -> String
formatWindow window =
    formatMinuteOfDay window.start ++ " – " ++ formatMinuteOfDay window.end


formatMinuteOfDay : Int -> String
formatMinuteOfDay minutes =
    String.padLeft 2 '0' (String.fromInt (minutes // 60))
        ++ ":"
        ++ String.padLeft 2 '0' (String.fromInt (remainderBy 60 minutes))


formatTime : Int -> String
formatTime seconds =
    let
        mins = seconds // 60
        secs = remainderBy 60 seconds
    in
    String.fromInt mins ++ ":" ++ String.padLeft 2 '0' (String.fromInt secs)


formatCountdown : Int -> String
formatCountdown seconds =
    String.fromInt seconds ++ "s"
