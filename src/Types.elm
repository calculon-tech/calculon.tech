module Types exposing
    ( BootState(..)
    , CommitCountPayload
    , CommitInfo
    , Cwd(..)
    , Flags
    , LangStat
    , Model
    , Msg(..)
    , OutputBody(..)
    , Project
    , RepoMetaPayload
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
    , projectFromConfig
    )

import Dict exposing (Dict)
import Http
import Json.Decode as Decode
import Pinball.Types as Pinball
import SiteConfig exposing (GitForge, GitProjectConfig, SiteConfig)
import Time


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


type Cwd
    = HomeDir
    | ProjectsDir
    | ProjectDir String


type alias LangStat =
    { name : String
    , bytes : Int
    , pct : Int
    , color : String
    }


type alias Project =
    { forge : GitForge
    , repo : String
    , slug : String
    , title : String
    , url : String
    , cta : String
    , hasCustomCta : Bool
    , repoUrl : String
    , cloneUrl : String
    , description : String
    , readmeSummary : String
    , languages : List LangStat
    , primaryLang : String
    , commits : Maybe Int
    , tags : Maybe Int
    , stars : Int
    , forks : Int
    , pushedAt : Maybe String
    }


type alias CommitInfo =
    { sha : String
    , shortSha : String
    , message : String
    , date : String
    , url : String
    }


type ResolvedTarget
    = TargetHome
    | TargetProjectsDir
    | TargetProject Project
    | TargetProjectReadme Project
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
    | OutLsProjects
    | OutLsSingleFile String
    | OutProjectDetail Project Bool
    | OutAsciiCat
    | OutOpen String String String
    | OutGitHelp
    | OutGitStatus
    | OutGitClone Project
    | OutGitLogLoading String
    | OutGitLogLoaded String (List CommitInfo)
    | OutGitLogError String
    | OutGitLogUnsupported String String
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
    , nowMs : Int
    , cwd : Cwd
    , projects : List Project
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
    | Tick Time.Posix
    | PinballMsg Pinball.Msg
    | GotRepoMeta String (Result Http.Error RepoMetaPayload)
    | GotRepoCommits String (Result Http.Error CommitCountPayload)
    | GotRepoLangs String (Result Http.Error (Dict String Int))
    | GotRepoTags String (Result Http.Error (Maybe Int))
    | GotTotalRepos (Result Http.Error (Maybe Int))
    | GotGitLog Int String (Result Http.Error (List CommitInfo))


type alias RepoMetaPayload =
    { description : String
    , htmlUrl : String
    , cloneUrl : String
    , language : String
    , stars : Int
    , forks : Int
    , updatedAt : String
    , homepage : String
    }


type alias CommitCountPayload =
    { count : Maybe Int
    , latestDate : Maybe String
    }



-- CONFIG HELPERS


projectFromConfig : GitProjectConfig -> Project
projectFromConfig cfg =
    { forge = cfg.forge
    , repo = cfg.repo
    , slug = cfg.slug
    , title = cfg.title
    , url = cfg.url
    , cta = cfg.cta
    , hasCustomCta = cfg.hasCustomCta
    , repoUrl = cfg.repoUrl
    , cloneUrl = cfg.cloneUrl
    , description = cfg.description
    , readmeSummary = cfg.readmeSummary
    , languages = []
    , primaryLang = cfg.primaryLang
    , commits = Nothing
    , tags = Nothing
    , stars = 0
    , forks = 0
    , pushedAt = Nothing
    }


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
