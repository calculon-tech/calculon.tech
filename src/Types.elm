module Types exposing
    ( BootState(..)
    , Flags
    , Model
    , Msg(..)
    , OutputBody(..)
    , ResolvedTarget(..)
    , ScrollEntry
    , TabCycle
    , allCommands
    , charDelayMs
    , enterPauseMs
    , hasEmail
    , initialBootDelayMs
    , maxHistory
    , maxInputLen
    , maxScrollback
    , modelEmail
    , nextCmdPauseMs
    , normalizedStartupCommands
    )

import Http
import Json.Decode as Decode
import Pinball.Types as Pinball
import SiteConfig exposing (SiteConfig)



-- CONSTANTS


maxInputLen : Int
maxInputLen =
    500


maxHistory : Int
maxHistory =
    50


maxScrollback : Int
maxScrollback =
    40


initialBootDelayMs : Float
initialBootDelayMs =
    180


charDelayMs : Float
charDelayMs =
    42


enterPauseMs : Float
enterPauseMs =
    180


nextCmdPauseMs : Float
nextCmdPauseMs =
    320


allCommands : List String
allCommands =
    [ "cat"
    , "cd"
    , "clear"
    , "contact"
    , "email"
    , "exit"
    , "finger"
    , "git"
    , "help"
    , "ls"
    , "mail"
    , "open"
    , "pinball"
    , "pwd"
    , "reset"
    , "whoami"
    , "whois"
    ]



-- TYPES


type alias Flags =
    { config : Decode.Value
    , siteOrigin : String
    , reducedMotion : Bool
    , skipBoot : Bool
    , visitorInfo : String
    , pinball : Pinball.PinballFlags
    }


type ResolvedTarget
    = TargetHome
    | TargetAbout
    | TargetContact
    | TargetNotFound String


type OutputBody
    = OutHelp
    | OutBio
    | OutWhoami
    | OutPinball
    | OutPwd String
    | OutContact Bool
    | OutLsHome
    | OutLsSingleFile String
    | OutAsciiCat
    | OutOpen String String String
    | OutGitHelp
    | OutGitStatus
    | OutCompletions (List String)
    | OutError String


type alias ScrollEntry =
    { id : Int
    , promptDir : String
    , cmdText : Maybe String
    , body : OutputBody
    }


type alias TabCycle =
    { baseInput : String
    , matches : List String
    , index : Int
    }


type BootState
    = BootDone
    | BootTyping { runId : Int, cmdIndex : Int, charCount : Int }
    | BootPauseBeforePrint { runId : Int, cmdIndex : Int }
    | BootPauseBeforeNext { runId : Int, completedCount : Int }


type alias Model =
    { config : SiteConfig
    , reducedMotion : Bool
    , visitorInfo : String
    , totalRepos : Maybe Int
    , input : String
    , isFocused : Bool
    , isCleared : Bool
    , bootState : BootState
    , bootRunId : Int
    , history : List String
    , histIdx : Int
    , draft : String
    , scrollback : List ScrollEntry
    , nextEntryId : Int
    , tabCycle : Maybe TabCycle
    , copiedKey : Maybe String
    , pinball : Pinball.Model
    }


type Msg
    = InputChanged String
    | InputFocused
    | InputBlurred
    | PromptRowClicked
    | FormSubmitted
    | KeyPressed String Bool
    | ShortcutReceived String
    | TypeChar String
    | RunChipCommand String
    | CopyClicked String String
    | ClearCopied String
    | BootTick Int
    | PinballMsg Pinball.Msg
    | GotTotalRepos (Result Http.Error (Maybe Int))



-- CONFIG HELPERS


hasEmail : SiteConfig -> Bool
hasEmail cfg =
    not (String.isEmpty cfg.contact.emailUser)
        && not (String.isEmpty cfg.contact.emailDomain)


modelEmail : Model -> String
modelEmail model =
    if hasEmail model.config then
        model.config.contact.emailUser ++ "@" ++ model.config.contact.emailDomain

    else
        ""


normalizedStartupCommands : SiteConfig -> List String
normalizedStartupCommands cfg =
    cfg.startupCommands
        |> List.map String.trim
        |> List.filter (not << String.isEmpty)
