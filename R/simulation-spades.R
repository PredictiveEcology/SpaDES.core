utils::globalVariables(c(".", ".I", "tagKey", "whi"))

#' @keywords internal
## Made by .onLoad(), not here: an environment made here is built into the lazy-load database, and
## serializing a source reference of the package's code reaches those environments. future sends
## sys.calls() with every future, so (with source references kept) a simList saved in one of them
## went to the worker with every future started inside an event.
.savedSimEnv <- NULL

#' Retrieve environment for saving interrupted simulations
#'
#' If the user sets `options(reproducible.memoisePersist = TRUE)`,
#' the global environment will be used, otherwise, a package environment.
#'
#' @param envir an environment to use to store the `.sim` (`simList`) object.
#'              default is to use the user's global environment (`.GlobalEnv`).
#'
#' @return An environment: `envir` if `options(reproducible.memoisePersist = TRUE)`,
#'   otherwise the `SpaDES.core` package environment used to hold the saved `simList`.
#'
#' @export
#' @rdname savedSimEnv
savedSimEnv <- function(envir = .GlobalEnv) {
  if (isTRUE(getOption("reproducible.memoisePersist"))) {
    envir
  } else {
    .savedSimEnv
  }
}

#' Process a simulation event
#'
#' Internal function called from `spades`.
#'
#' Calls the module corresponding to the event call, and executes the event.
#'
#' Here, we implement a simulation in a more modular fashion so it's easier to add
#' submodules to the simulation. We use S4 classes and methods.
#'
#' @param sim Character string for the `simList` simulation object.
#' @param useFuture Experimental use of future::future package. Not fully implemented.
#' @param eventsBeforeAfter The `.stopBefore`/`.stopAfter` barriers of the `events`
#'   argument, already parsed by [spades()] into a list with `before` and `after`
#'   elements (see the `events` argument of [spades()]). `NULL`, the default, means
#'   no barrier, and is what makes the feature free for runs that do not use it: the
#'   event loop then only tests `length()`. The reserved names themselves are not
#'   understood here; `spades()` strips them from `events` and passes them through
#'   this argument instead.
#'
#' @inheritParams spades
#' @return Returns the modified `simList` object.
#'
#' @references Matloff, N. (2011). The Art of R Programming (ch. 7.8.3).
#'             San Francisco, CA: No Starch Press, Inc. ISBN 978-1-59327-384-2.
#'
#' @author Alex Chubaty
#' @export
#' @importFrom data.table data.table rbindlist fread
#' @importFrom reproducible Cache messageDF
#' @importFrom Require messageVerbose
#' @importFrom utils write.table
#' @include helpers.R memory-leaks.R
#' @keywords internal
#' @rdname doEvent
doEvent <- function(sim, debug = FALSE, notOlderThan,
                    useFuture = getOption("spades.futureEvents", FALSE),
                    events = NULL,
                    eventsBeforeAfter = NULL,
                    ...) {
  if (!inherits(sim, "simList")) {
    stop("doEvent can only accept a simList object")
  }

  set_console_width(update = TRUE) # sets options(width = XXX) to correct width

  # core modules
  core <- .pkgEnv$.coreModules

  if (isTRUE(useFuture)) {
    # Check here if resolved
    curForFuture <- sim@events[[1]]
    if (!curForFuture[["moduleName"]] %in% .pkgEnv$.coreModulesMinusSave) {
      if (length(sim$.simFuture)) {
        modInFuture <- modNameInFuture(sim$.simFuture)
        futureNeeds <- getFutureNeeds(deps = sim@depends@dependencies,
                                      curModName = modInFuture[1])#sim$.simFuture[[1]]$thisModOutputs$dontAllowModules)#curForFuture[["moduleName"]])
        canProceed <- if (length(futureNeeds)) {
          # with the assumption that the "unresolved" future could schedule itself,
          # must block any module who's outputs are needed by the same module as the
          # unresolved future module
          nextScheduledEvent <- curForFuture$moduleName
          if (nextScheduledEvent %in% "save") {
            outs <- outputs(sim)
            objsNeeded <- outs$objectName[outs$saveTime == events(sim)$eventTime[1]]
            nOtherFutures <- length(sim$.simFuture) - 1
            futureNeedsOther <- lapply(seq(nOtherFutures) + 1, function(i)
              getFutureNeeds(deps = sim@depends@dependencies,
                             curModName = modInFuture[i]))
            futureNeedsOther <- append(list(futureNeeds), futureNeedsOther)
            futureNeedsOtherDAM <- lapply(futureNeedsOther, function(fno) fno$dontAllowModules)
            futureNeeds$dontAllowModules <- colSums(Reduce(rbind, futureNeedsOtherDAM)) > 0
          }
          immediateDownstream <- names(futureNeeds$dontAllowModules)[futureNeeds$dontAllowModules]

          if (length(immediateDownstream) && !nextScheduledEvent %in% "save")
            immediateDownstream <- immediateDownstream[immediateDownstream %in% curForFuture$moduleName]#&&
          length(immediateDownstream) == 0
        } else {
          TRUE
        }

        if (!canProceed || future::resolved(sim$.simFuture[[1]][[1]])) {
          cause <- if (!canProceed) paste0(curForFuture$moduleName, " requires outputs from ", modInFuture[1])
          else if (curForFuture$moduleName == "save") paste0("Current event is 'save'; so resolving all")
          else paste0(modInFuture[1], " finished running")

          sim <- resolveFutureNow(sim, cause = cause)
          return(invisible(sim))
        }
      }
    }
  }

  if (length(sim@current) == 0) {
    # get next event from the queue and remove it from the queue
    if (length(sim@events)) {
      # Section for allowing events to be specified in `spades` call
      dots <- list(...)
      eventIndex <- if (!is.null(events))
        isListedEvent(sim@events, events) else 1L

      ## Barriers, if any were given. `events` arrives already stripped of them by
      ## spades(), so this is the only cost when the feature is unused.
      if (length(eventsBeforeAfter) && eventIndex > 0L &&
          .matchesEventSpec(sim@events[[eventIndex]], eventsBeforeAfter$before)) {
        ## Stop *before* this event: do not run it and do not remove it from the
        ## queue, so the returned simList is resumable from exactly here.
        ev <- sim@events[[eventIndex]]
        message("spades: stopping before ", ev[["moduleName"]], "'s '", ev[["eventType"]],
                "' event at time ",
                convertTimeunit(ev[["eventTime"]], sim@simtimes[["timeunit"]], sim@.xData),
                " (events = list(.stopBefore = ...)); it is still queued.")
        sim <- .recordStop(sim, ev, "before")
        eventIndex <- 0L
      }

      if (eventIndex == 0L) {
        slot(sim, "current", check = FALSE) <- list() # same as no events left
      } else {
        # Do same check as would be done with "slot(..., check = FALSE)", but much faster
        if (is.list(sim@events[[eventIndex]]))
          slot(sim, "current", check = FALSE) <- sim@events[[eventIndex]]
        if (is.list(sim@events[-eventIndex]))
          slot(sim, "events", check = FALSE) <- sim@events[-eventIndex]
      }
    } else {
      # no more events, return empty event list
      slot(sim, "current", check = FALSE) <- list() # this is guaranteed to be a list
    }
  }

  # catches the situation where no future event is scheduled,
  #  but stop time is not reached
  cur <- sim@current
  .updateUrlLogExtra(sim)  # tag any URL accesses inside this event w/ module + event

  # loggingMessage helpers
  simNestingRevert <- sim[[._txtSimNesting]]
  on.exit(sim[[._txtSimNesting]] <- simNestingRevert, add = TRUE)
  sim[[._txtSimNesting]] <- simNestingOverride(sim, sim@current$moduleName)
  ._simNesting <- sim[[._txtSimNesting]]

  curModuleName <- cur[["moduleName"]]
  if  (length(cur) == 0) {
    # Test replacement for speed
    #slot(sim, "simtimes")[["current"]] <- sim@simtimes[["end"]] + 1
    st <- slot(sim, "simtimes")
    st[["current"]] <- sim@simtimes[["end"]] + 1
    slot(sim, "simtimes", check = FALSE) <- st
  } else {
    # if the current time is greater than end time, then don't run it
    if (cur[["eventTime"]] <= sim@simtimes[["end"]]) {
      fnEnv <- sim@.xData[[dotMods]][[curModuleName]]

      # This allows spades to run even if all the functions are in the .GlobalEnv;
      #   while this is generally bad practice, and none of the tools in spades
      #   enable this to happen, this allows a user can manually run individual functions
      #   like `doEvent.XXX` and `scheduleEvent`, then run `spades(sim)` without failing
      if (is.null(fnEnv)) {
        if (!curModuleName %in% .coreModules())
          fnEnv <- asNamespace("SpaDES.core")
      }
      fnEnvIsSpaDES.core <- identical(fnEnv, asNamespace("SpaDES.core"))

      # update current simulated time
      # Test replacement for speed
      st <- slot(sim, "simtimes")
      st[["current"]] <- cur[["eventTime"]]
      slot(sim, "simtimes", check = FALSE) <- st

      if (identical(cur[["eventType"]], ".inputObjects")) {
        ## `.inputObjects` is dispatched specially: unlike a normal event, it is not a
        ## `doEvent.<module>(sim, eventTime, eventType)` handler but a separate module
        ## function (`.inputObjects(sim)`) with its own caching / user-object contract.
        ## Handling it here lets the event queue -- and therefore the spades loop and
        ## recoveryMode -- drive `.inputObjects` exactly like any other event.
        ## The user-supplied `objects` (stashed by simInit on the simList) must be passed
        ## through: .runModuleInputObjects() places the module's provided input objects
        ## into the simList *before* calling .inputObjects(), which is what makes them
        ## visible to suppliedElsewhere() (incl. via objectSynonyms).
        ntot <- if (missing(notOlderThan)) NULL else notOlderThan
        ioObjects <- sim@.xData[["._simInitContext"]][["objects"]]
        sim <- if (is.null(ioObjects)) {
          .runModuleInputObjects(sim, curModuleName, notOlderThan = ntot, debug = debug)
        } else {
          .runModuleInputObjects(sim, curModuleName, objects = ioObjects,
                                 notOlderThan = ntot, debug = debug)
        }
      } else {
        # call the module responsible for processing this event
        moduleCall <- paste("doEvent", curModuleName, sep = ".")
        # Modules can use either the doEvent approach or defineEvent approach, with doEvent taking priority
        if (!is.null(fnEnv)) {
          if (!exists(moduleCall, envir = fnEnv)) {
            moduleCallSeparateEventFns <- makeEventFn(curModuleName, cur[["eventType"]])
            if (!is.null(sim@.xData[[eventFnElementEnvir()]])) {
              fnEnv <- sim@.xData[[eventFnElementEnvir()]][[moduleCallSeparateEventFns]]$envir
              moduleCall <- moduleCallSeparateEventFns
            } else {
              if (exists(moduleCallSeparateEventFns, envir = fnEnv)) { # don't specify inherits = FALSE because might be elsewhere
                moduleCall <- moduleCallSeparateEventFns
              }
            }
          }
        }
        
        # if debug is TRUE
        if (is.null(attr(sim, "needDebug"))) {
          attr(sim, "needDebug") <- if (length(debug) > 1) {
            !(all(unlist(lapply(debug, identical, FALSE))))
          } else {
            !identical(debug, FALSE)
          }
        }
        if (attr(sim, "needDebug") + 1) {
          debugHere <- if (!is.numeric(debug)) debug else ifelse(debug < 1, debug + 1, debug)
          # debugMessage(ifelse(debug < 1, debug + 1, debug), sim, cur, fnEnv, curModuleName)
          debugMessage(debugHere, sim, cur, fnEnv, curModuleName)
        }
        
        # if the moduleName exists in the simList -- i.e,. go ahead with doEvent
        moduleIsInSim <- curModuleName %in% sim@modules
        if (!moduleIsInSim && !fnEnvIsSpaDES.core)
          stop("Invalid module call. The module `", curModuleName, "` wasn't specified to be loaded.")
        # if (curModuleName %in% sim@modules) {
        if (curModuleName %in% core) {
          sim <- get(moduleCall)(sim, cur[["eventTime"]], cur[["eventType"]])
        } else {
          # for future caching of modules
          cacheIt <- FALSE
          eventSeed <- sim@params[[curModuleName]][[".seed"]][[cur[["eventType"]]]]
          eventCache <- .eventIsCached(sim@params[[curModuleName]], cur[["eventType"]],
                                       curModuleName, verbose = debugToVerbose(debug))
          cacheIt <- eventCache$cache
          if (!is.null(eventCache$notOlderThan)) notOlderThan <- eventCache$notOlderThan

          if (!.spadesUseCache()$events) cacheIt <- FALSE # options(spades.useCache = "off")
          # browser(expr = exists("._doEvent_2"))
          showSimilar <- if (is.null(sim@params[[curModuleName]][[".showSimilar"]]) ||
                             isTRUE(is.na(sim@params[[curModuleName]][[".showSimilar"]]))) {
            isTRUE(getOption("reproducible.showSimilar", FALSE))
          } else {
            isTRUE(sim@params[[curModuleName]][[".showSimilar"]])
          }
          
          # This is to create a namespaced module call
          # if (!.pkgEnv[["skipNamespacing"]])
          #   .modifySearchPath(sim@depends@dependencies[[curModuleName]]@reqdPkgs,
          #                     removeOthers = FALSE)
          
          skipEvent <- FALSE
          if (!is.null(eventSeed)) {
            initialRandomSeed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
            set.seed(eventSeed) # will create .Random.seed
            ## restore the session's stream even if the event errors
            on.exit({
              if (is.null(initialRandomSeed))
                rm(".Random.seed", envir = .GlobalEnv)
              else
                assign(".Random.seed", initialRandomSeed, envir = .GlobalEnv)
            }, add = TRUE)
          }
          
          .pkgEnv <- as.list(get(".pkgEnv", envir = asNamespace("SpaDES.core")))
          if (useFuture) {
            # stop("using future for spades events is not yet fully implemented")
            futureNeeds <- getFutureNeeds(deps = sim@depends@dependencies,
                                          curModName = cur[["moduleName"]])
            
            # In general... allow a spawning, unless it is literally next event
            #   This is just a heuristic because other events could be inserted before
            #    the next event ... but this is a decent guess
            # don't use cur from above because it is "seconds" which mess with future
            
            # by running scheduleEvents first, we can see what the "next" event will actually
            #   be so we can determine what inputs will be needed.
            simNext <- runScheduleEventsOnly(sim, currnt = cur) # run the scheduleEvents only
            nextScheduledEvent <- simNext@events[[1]]$moduleName
            
            objsNeeded <- NULL
            if (nextScheduledEvent %in% "save") {
              outs <- outputs(sim)
              objsNeeded <- outs$objectName[outs$saveTime == events(sim)$eventTime[1]]
            }
            objsNeededForNextMod <- futureNeeds$anyModInputs[[nextScheduledEvent]]
            # selfObjects <- futureNeeds$thisModOutputs[futureNeeds$thisModOutputs %in% futureNeeds$thisModsInputs]
            objsNeeded <- na.omit(unique(c(objsNeeded, objsNeededForNextMod)))#, selfObjects)))
            if (!any(futureNeeds$thisModOutputs %in% objsNeeded)) {
              spacing <- paste(rep(" ", sim[["._spadesDebugWidth"]][1] + 1), collapse = "")
              messageVerbose(
                cli::col_magenta(paste0(spacing, cur[["moduleName"]], " outputs not needed by ",
                                        "next module (", nextScheduledEvent, ")")),
                verbose = 1 - (debug %in% FALSE))
              simFuture <- sim$.simFuture
              sim$.simFuture <- list()
              cur2 <- unlist(current(sim))
              cur2[["eventTime"]] <- as.numeric(cur2[["eventTime"]])
              sim <- .runEventFuture(sim, cacheIt, debug, moduleCall, fnEnv, cur2, notOlderThan,
                                     showSimilar = showSimilar, .pkgEnv, envir = environment(),
                                     futureNeeds = futureNeeds)
              sim$.simFuture <- append(simFuture, sim$.simFuture)
              # sim <- runScheduleEventsOnly(sim, currnt = cur2) # run the scheduleEvents only
              sim@events <- simNext@events
              skipEvent <- TRUE
            }
          }
          
          if (!skipEvent) {
            sim <- .runEvent(sim, cacheIt, debug, moduleCall, fnEnv, cur, notOlderThan,
                             showSimilar = showSimilar, .pkgEnv,
                             jumpControls = list(events = events, eventsBeforeAfter = eventsBeforeAfter))
          }
          
          # browser(expr = exists("._doEvent_3"))
          if (!fnEnvIsSpaDES.core) {
            if (!exists(curModuleName, envir = sim@.xData[[dotMods]], inherits = FALSE))
              stop("The module named ", curModuleName, " just corrupted the object with that ",
                   "name from from the simList. ",
                   "Please remove the section of code that does this in the event named: ",
                   cur[["eventType"]])
            
            if (!is.environment(get(curModuleName, envir = sim@.xData[[dotMods]])))
              stop("The module named ", curModuleName, " just corrupted the object with that ",
                   "name from from the simList. ",
                   "Please remove the section of code that does this in the event named: ",
                   cur[["eventType"]])
            
            if (!exists("mod", envir = sim@.envir[[dotMods]][[curModuleName]], inherits = FALSE)) {
              if (!isNamespace(tryCatch(asNamespace(.moduleNameNoUnderscore(curModuleName)),
                                        silent = TRUE, error = function(x) FALSE)
              ))
                warning("The module named ", curModuleName, " just deleted the object named 'mod' from ",
                        "sim$", curModuleName, ". ",
                        "Please remove the section of code that does this in the event named: ",
                        cur[["eventType"]])
            }
          }
        }
      } # end normal-event dispatch (`.inputObjects` is handled by the branch above)
      
      # add to list of completed events
      jumped <- attr(sim, "cacheChainingJumped") # events a cacheChaining jump recovered along with this one
      if (.pkgEnv[["spades.keepCompleted"]]) { # can skip it with option
        # cur[[._txtClockTime]] <- Sys.time() # adds between 1 and 3 microseconds, per event b/c R won't let us use .Internal(Sys.time())
        sim <- appendCompleted(sim, cur)
        for (k in seq_len(NROW(jumped))) {
          sim <- appendCompleted(sim, list(
            eventTime = if (is.na(jumped$eventTime[k])) cur[["eventTime"]] else jumped$eventTime[k],
            moduleName = jumped$module[k], eventType = jumped$event[k],
            eventPriority = cur[["eventPriority"]]))
        }
      }
      if (!is.null(jumped)) attr(sim, "cacheChainingJumped") <- NULL

      # current event completed, replace current with empty
      slot(sim, "current", check = FALSE) <- list() # is a list

      ## Stop *after* this event: it has run, and whatever it scheduled stays on
      ## the queue. Advancing the clock is what ends the loop in `spades()`; the
      ## `current`-is-empty branch above only ends it when nothing was selected.
      if (length(eventsBeforeAfter) && .matchesEventSpec(cur, eventsBeforeAfter$after)) {
        message("spades: stopping after ", cur[["moduleName"]], "'s '", cur[["eventType"]],
                "' event at time ",
                convertTimeunit(cur[["eventTime"]], sim@simtimes[["timeunit"]], sim@.xData),
                " (events = list(.stopAfter = ...)).")
        sim <- .recordStop(sim, cur, "after")
        sim <- .endRunNow(sim)
      }
    } else {
      # update current simulated time and event
      # Test replacement for speed
      #slot(sim, "simtimes")[["current"]] <- sim@simtimes[["end"]] + 1
      st <- slot(sim, "simtimes")
      st[["current"]] <- sim@simtimes[["end"]] + 1
      slot(sim, "simtimes", check = FALSE) <- st

      # i.e., if no more events
      slot(sim, "events", check = FALSE) <- append(list(sim@current), sim@events) # will be a list b/c append
      slot(sim, "current", check = FALSE) <- list() # is a list
    }
  }

  if (exists("objectSynonyms", envir = sim, inherits = FALSE)) {
    sim <- .checkObjectSynonyms(sim)
  }

  return(invisible(sim))
}

################################################################################
#' Schedule a simulation event
#'
#' Adds a new event to the simulation's event queue, updating the simulation object.
#'
#' Here, we implement a simulation in a more modular fashion so it's easier to add
#' submodules to the simulation. We use S4 classes and methods, and use `data.table`
#' instead of `data.frame` to implement the event queue (because it is much faster).
#'
#' @param sim            A `simList` simulation object.
#'
#' @param eventTime      A numeric specifying the time of the next event.
#'
#' @param moduleName     A character string specifying the module from which to
#'                       call the event. If missing, it will use
#'                       `currentModule(sim)`
#'
#' @param eventType      A character string specifying the type of event from
#'                       within the module.
#'
#' @param eventPriority  A numeric specifying the priority of the event.
#'                       Lower number means higher priority. As a best practice, it is
#'                       recommended that decimal values are conceptual
#'                       grouped by their integer values (e.g., 4.0, 4.25, 4.5 are conceptually
#'                       similar).
#'                       See [priority()].
#' @param .skipChecks Logical. If `TRUE`, then internal checks that arguments match
#'                    expected types are skipped. Should only be used if speed is critical.
#'
#' @return Returns the modified `simList` object.
#'
#' @include priority.R
#' @export
#' @rdname scheduleEvent
#' @seealso [priority()], [scheduleConditionalEvent()]
#'
#' @author Alex Chubaty
#'
#' @references Matloff, N. (2011). The Art of R Programming (ch. 7.8.3).
#'             San Francisco, CA: No Starch Press, Inc. ISBN 978-1-59327-384-2.
#'
#' @examples
#'  sim <- simInit()
#'  sim <- scheduleEvent(sim, time(sim) + 1.0, "fireSpread", "burn") # default priority
#'  sim <- scheduleEvent(sim, time(sim) + 1.0, "fireSpread", "burn", .normal()) # default priority
#'
#'  sim <- scheduleEvent(sim, time(sim) + 1.0, "fireSpread", "burn", .normal()-1) # higher priority
#'  sim <- scheduleEvent(sim, time(sim) + 1.0, "fireSpread", "burn", .normal()+1) # lower priority
#'
#'  sim <- scheduleEvent(sim, time(sim) + 1.0, "fireSpread", "burn", .highest()) # highest priority
#'  sim <- scheduleEvent(sim, time(sim) + 1.0, "fireSpread", "burn", .lowest()) # lowest priority
#'  events(sim) # shows all scheduled , with eventTime and priority
scheduleEvent <- function(sim,
                          eventTime,
                          moduleName,
                          eventType,
                          eventPriority = .pkgEnv$.normalVal,
                          .skipChecks = FALSE) {

  if (missing(moduleName)) moduleName <- currentModule(sim)

  if (!.skipChecks) {
    if (!inherits(sim, "simList")) {
      stop("sim must be a simList")  ## July 2022: R 4.2 flags against using class()
    }

    if (!is.numeric(eventTime)) {
      if (is.na(eventTime)) {
        eventTime <- NA_real_
      } else {
        stop(paste(
          "Invalid or missing eventTime. eventTime must be a numeric.",
          "This is usually caused by an attempt to scheduleEvent at time NULL",
          "or by using an undefined parameter."
        ))
      }
    }
    if (!is.character(eventType)) stop("eventType must be a character")
    if (!is.character(moduleName)) stop("moduleName must be a character")
    if (!is.numeric(eventPriority)) stop("eventPriority must be a numeric")

  }
  if (length(eventTime)) {
    sim <- appendEvents(sim, eventTime, eventType, moduleName, eventPriority)
  } else {
    warning(
      paste(
        "Invalid or missing eventTime. ",
        "This is usually caused by an attempt to scheduleEvent at an empty eventTime ",
        "or by using an undefined parameter."
      )
    )
  }

  return(invisible(sim))
}

#' Schedule a conditional simulation event
#'
#' Adds a new event to the simulation's conditional event queue,
#' updating the simulation object by creating or appending to
#' `sim$._conditionalEvents`.
#' *This is very experimental. Use with caution.*
#'
#' This conditional event queue will be assessed at every single event in the normal event
#' queue. If there are no conditional events, then `spades` will proceed as normal.
#' As conditional event conditions are found to be true, then it will trigger a call to
#' `scheduleEvent(...)` with the current time passed to `eventTime` *and*
#' it will remove the conditional event from the conditional queue.
#' If the user would like the triggered conditional event to occur as the very next event,
#' then a possible strategy would be to set `eventPriority` of the conditional event
#' to very low or even negative to ensure it gets inserted at the top of the event queue.
#'
#' @inheritParams scheduleEvent
#'
#' @param minEventTime   A numeric specifying the time before which the event should not occur,
#'         even if the condition is met. Defaults to `start(sim)`
#'
#' @param maxEventTime   A numeric specifying the time after which the event should not occur,
#'         even if the condition is met. Defaults to `end(sim)`
#'
#' @param condition A string, call or expression that will be assessed for `TRUE`
#'      after each event in the regular event queue.
#'      It can access objects in the `simList` by using functions of `sim`,
#'      e.g., `"sim$age > 1"`
#'
#' @return Returns the modified `simList` object, i.e., `sim$._conditionalEvents`.
#'
#'
#' @include priority.R
#' @export
#' @rdname scheduleConditionalEvent
#' @seealso [scheduleEvent()], [conditionalEvents()]
#'
#' @author Eliot McIntire
#'
#' @references Matloff, N. (2011). The Art of R Programming (ch. 7.8.3).
#'             San Francisco, CA: No Starch Press, Inc. ISBN 978-1-59327-384-2.
#'
#' @examples
#'   sim <- simInit(times = list(start = 0, end = 2))
#'   condition <- "sim$age > 1" # provide as string
#'   condition <- quote(sim$age > 1) # provide as a call
#'   condition <- expression(sim$age > 1) # provide as an expression
#'   sim <- scheduleConditionalEvent(sim, condition, "firemodule", "burn")
#'   conditionalEvents(sim)
#'   sim <- spades(sim) # no changes to sim$age, i.e., it is absent
#'   events(sim) # nothing scheduled
#'   sim$age <- 2 # change the value
#'   sim <- spades(sim) # Run spades, the condition is now true, so event is
#'                      #  scheduled at current time
#'   events(sim)        # now scheduled in the normal event queue
scheduleConditionalEvent <- function(sim,
                                     condition,
                                     moduleName,
                                     eventType,
                                     eventPriority = .normal(),
                                     minEventTime = start(sim),
                                     maxEventTime = end(sim)) {
  if (!inherits(sim, "simList")) {
    stop("sim must be a simList") ## July 2022: R 4.2 flags against using class()
  }

  if (!is.numeric(minEventTime)) {
    if (is.na(minEventTime)) {
      eventTime <- NA_real_
    } else {
      stop(paste(
        "Invalid or missing minEventTime. minEventTime must be a numeric.",
        "This is usually caused by an attempt to scheduleEvent at time NULL",
        "or by using an undefined parameter."
      ))
    }
  }
  if (!is.numeric(maxEventTime)) {
    if (is.na(maxEventTime)) {
      eventTime <- NA_real_
    } else {
      stop(paste(
        "Invalid or missing maxEventTime. maxEventTime must be a numeric.",
        "This is usually caused by an attempt to scheduleEvent at time NULL",
        "or by using an undefined parameter."
      ))
    }
  }

  if (!is.character(eventType)) stop("eventType must be a character")
  if (!is.character(moduleName)) stop("moduleName must be a character")
  #if (missing(eventPriority)) eventPriority <- .pkgEnv$.normalVal
  if (!is.numeric(eventPriority)) stop("eventPriority must be a numeric")

  if (length(condition)) {
    #if (!is.na(condition)) {

    # Convert quote or "" to expression
    if (is.call(condition)) {
      cond <- as.expression(condition)
    } else if (is.character(condition)) {
      cond <- parse(text = condition)
    } else if (is.expression(condition)) {
      cond <- condition
    } else {
      stop("condition must be a character string or call or expression")
    }

    # minEventTime
    minEventTimeInSeconds <- calculateEventTimeInSeconds(sim, minEventTime, moduleName)
    attr(minEventTimeInSeconds, "unit") <- "second"

    # maxEventTime
    maxEventTimeInSeconds <- calculateEventTimeInSeconds(sim, maxEventTime, moduleName)
    attr(maxEventTimeInSeconds, "unit") <- "second"

    newEventList <- list(list(
      condition = cond,
      minEventTime = minEventTimeInSeconds,
      maxEventTime = maxEventTimeInSeconds,
      moduleName = moduleName,
      eventType = eventType,
      eventPriority = eventPriority
    ))
    numEvents <- length(sim$._conditionalEvents)

    # put new event into event queue
    if (numEvents == 0L) {
      sim$._conditionalEvents <- newEventList
    } else {
      sim$._conditionalEvents <- append(sim$._conditionalEvents, newEventList)
      needSort <- TRUE
      if (minEventTimeInSeconds > sim$._conditionalEvents[[numEvents]]$minEventTime) {
        needSort <- FALSE
      } else if (minEventTimeInSeconds == sim$._conditionalEvents[[numEvents]]$minEventTime &&
                 eventPriority >= sim$._conditionalEvents[[numEvents]]$eventPriority) {
        needSort <- FALSE
      }
      if (needSort) {
        ## conditional events carry minEventTime/maxEventTime, not eventTime;
        ## sorting on a field that does not exist yields NULL and errors
        ord <- order(unlist(lapply(sim$._conditionalEvents, function(x) x$minEventTime)),
                     unlist(lapply(sim$._conditionalEvents, function(x) x$eventPriority)))
        sim$._conditionalEvents <- sim$._conditionalEvents[ord]
      }
      #      }
    }
  } else {
    warning(
      paste(
        "Invalid or missing condition ",
        "This is usually caused by an attempt to scheduleEvent at an empty condition ",
        "or by using an undefined parameter."
      )
    )
  }

  return(invisible(sim))
}

################################################################################
#' Run a spatial discrete event simulation
#'
#' Here, we implement a simulation in a more modular fashion so it's easier to add
#' submodules to the simulation. We use S4 classes and methods, and use `data.table`
#' instead of `data.frame` to implement the event queue (because it is much faster).
#'
#' @param sim A `simList` simulation object, generally produced by `simInit`.
#'
#' @param debug Optional tools for invoking debugging. Supplying a `list`
#'              will invoke the more powerful `logging` package. See details.
#'              Default is to use the value in `getOption("spades.debug")`.
#'
#' @param progress Logical (`TRUE` or `FALSE` show a graphical progress bar),
#'                 character (`"graphical"`, `"text"`) or numeric indicating
#'                 the number of update intervals to show in a graphical progress bar.
#'
#' @param cache Logical or character. If `TRUE` (same as `"local"`), then the `spades` call
#'              will be cached.
#'              This means that if the call is made again with the same `simList`,
#'              then `spades` will return the return value from the previous run
#'              of that exact same `simList`. Default `FALSE`. See Details.
#'              The cached `simList` points at its input and output files where they are, so
#'              the entry only works on this machine; a cache hit whose output files are gone
#'              warns and still returns the `simList`. `"portable"` also saves those files with
#'              [saveSimList()] into the cache, and a hit unpacks them with [loadSimList()]
#'              into the working directory, so the entry can be used on another machine.
#'              In [simInitAndSpades()] and [simInit()] (where it is passed in `...`), `cache`
#'              caches the whole call, and the key includes the content of each module's code
#'              files (child modules and non-R files too), so editing a module reruns.
#'              `.useCache` in `...` is the same argument under another name.
#'              See also the vignette on caching for examples.
#'
#' @param .saveInitialTime Numeric. Temporarily override the `.saveInitialTime`
#'                                  parameter (see [dotParameters]) for all modules. See Details.
#'
#' @param .plots Character. Sets the `.plots` parameter (see [dotParameters]) in
#'   all modules for this call. See [Plots()] for possible values. Setting this
#'   without `"screen"` turns off all plotting; setting it with `"screen"` triggers
#'   plotting for any module that uses this parameter, and has no effect on modules
#'   that do not.
#'
#'   This replaces the `.plotInitialTime` argument, which was removed. Use
#'   `.plots = NA` where you previously used `.plotInitialTime = NA`. The
#'   `.plotInitialTime` *module parameter* is unaffected and can still be set
#'   per module through `params`.
#'
#' @param notOlderThan Date or time. Passed to `reproducible::Cache` to update the cache.
#'                     Default is `NULL`, meaning don't update the cache.
#'                     If `Sys.time()` is provided, then it will force a recache,
#'                     i.e., remove old value and replace with new value.
#'                     Ignored if `cache` is `FALSE`.
#' @param events A character vector or a named list of character vectors. If specified,
#'   the simulations will only do the events indicated here. If a named list, the names
#'   must correspond to the modules and the character vectors can be specific events within
#'   each of the named modules. With the `list` form, all unspecified modules
#'   will run *all* their events, including internal spades modules, e.g., `save`,
#'   that get invoked with the `outputs` argument in  `simInit`. However, if NOT a named list
#'   internal spades modules' events will not run, if not listed in the character vector.
#'   See example.
#'
#'   Two reserved names, `.stopBefore` and `.stopAfter`, instead specify a
#'   *barrier*: everything the modules schedule runs as usual, and the call ends at
#'   the named event. Each takes the same form as `events` itself, i.e. a named
#'   list of event types per module (or a bare character vector, meaning those
#'   event types in any module):
#'
#'   ```
#'   spades(sim, events = list(.stopBefore = list(fireSense_SpreadFit = "run")))
#'   spades(sim, events = list(.stopAfter  = list(fireSense_SpreadFit = "run")))
#'   ```
#'
#'   Use these when the run must not cross a line but the events before it cannot
#'   be enumerated: in a discrete event simulation the schedule is emergent, so a
#'   whitelist cannot be written ahead of time without risking the omission of
#'   something that ought to have run. A `.stopBefore` event is not run and is left
#'   on the queue, so the returned `simList` can be resumed from exactly that
#'   point; a `.stopAfter` event runs first. Either may be combined with an
#'   ordinary whitelist in the same list, in which case both apply. The two are
#'   parsed once per `spades()` call, so an event loop that uses neither pays only a
#'   `length()` check per event; [doEvent()] called directly takes the parsed object
#'   as `eventsBeforeAfter`, not the reserved names.
#'
#'   Three limits are worth knowing, since a barrier that does not fire is worse
#'   than one that does not exist. A barrier belongs to the `spades()` call it is
#'   passed to: a module that itself calls `spades()` or `simInitAndSpades()` builds
#'   a separate `simList` and does not inherit it, so a barrier only guarantees
#'   anything if no nested run contains a module of that name. `simInit()`'s
#'   `.inputObjects` phase runs through the same event machinery but is not given
#'   the barrier, and admits only `.inputObjects` events, so a barrier naming
#'   `.inputObjects` is inert there. And [restartSpades()] re-enters `spades()`
#'   without the original call's arguments, so the barrier does not survive a
#'   restart.
#'
#'   Use [stoppedAt()] to tell a call that hit a barrier from one that ran to the
#'   end: `.stopBefore` leaves the clock and queue untouched, so calling again with
#'   the same barrier returns an equivalent object, and `.stopAfter` leaves the
#'   `simList` reporting itself finished with events still queued.
#'
#' @param ... Any. Can be used to make a unique cache identity, such as "replicate = 1".
#'            This will be included in the `Cache` call, so will be unique
#'            and thus `spades` will not use a cached copy as long as
#'            anything passed in `...` is unique, i.e., not cached previously.
#'
#' @return Invisibly returns the modified `simList` object.
#'
#' @seealso [SpaDES.core-package()],
#' [simInit()], and the caching vignette (very important for reproducibility):
#' <https://spades-core.predictiveecology.org/articles/iii-cache.html> which
#' uses [reproducible::Cache()].
#'
#'
#' @details
#' The is the workhorse function in the SpaDES package. It runs simulations by
#' implementing the rules outlined in the `simList`.
#'
#' This function gives simple access to module plotting and saving: `.plots`
#' and `.saveInitialTime`. The primary use of these arguments is to temporarily
#' turn off plotting and saving. "Temporary" means that the `simList` is not
#' changed, so it can be used again with the `simList` values reinstated. To
#' turn off plotting and saving, use `.plots = NA` or `.saveInitialTime = NA`.
#' NOTE: if a module did not use these parameters, then these arguments will
#' not do anything.
#'
#' @section Caching with SpaDES:
#'
#' There are numerous ways in which Caching can be used within SpaDES. Please
#' see the vignette
#' <https://spades-core.predictiveecology.org/articles/iii-cache.html>
#' for many examples. Briefly, functions, events, modules, entire spades calls or
#' experiment calls (see <https://github.com/PredictiveEcology/SpaDES.experiment>)
#' can be cached and mixtures of all of these will work. For functions, simply
#' wrap the call with `Cache`, moving the original function name into
#' the first argument of Cache. For events or modules, set the module `parameters`,
#' `.useCache` (see [dotParameters]), e.g.,
#' `simInit(..., params = list(myModule = list(.useCache = "init")))`.
#' This can be set to an event name, which will cache that event, or a logical,
#' which will cache *every* event in that module. Event and module caching
#' makes most sense when the event or module only runs once, such as an initialization
#' or data preparation event/module. To cache an entire simulation, use
#' `simInitAndSpades(..., cache = TRUE)`. Do not wrap it in `Cache()` instead: there the
#' modules are only names, so an edit to a module's code does not rerun it.
#' The final way Caching can be done is in `experiment` or `spades`, by setting the
#' `cache` argument.
#'
#' If `cache` is TRUE, this allows for a seamless way to "save" results
#' of a simulation. The  user does not have to intentionally do any saving manually.
#' Instead, upon a call to `spades` in which the `simList` is identical,
#' the function will simply return the result that would have come if it had
#' been rerun. Use this with caution, as it will return exactly the result from
#' a previous run, even if there is stochasticity internally.
#' Caching is only based on the input `simList.`
#' See also the vignette on caching for examples.
#'
#' A module whose events run for their side effects can list them in its `.neverCache`
#' parameter (a character vector of event names, possibly `".inputObjects"`). `.neverCache`
#' wins over every form of `.useCache` (`TRUE`, event names, a time), whether the module, the
#' user or `.globals` set it, and it is not part of the event cache key. Being declared-only,
#' `.globals` sets it only in modules that declare it.
#'
#' @section `debug`:
#'
#' The most powerful way to use debug is to invoke the `logging`
#' R package. To invoke this, `debug` must be a list with up to 3
#' named elements:
#' `console`, `file`, and `debug`. Each of these list elements
#' must be a list (including empty `list()` for defaults) with the
#' sub-list elements here:
#' \tabular{lll}{
#'   `console` \tab `level` \tab The `level`, see below, of information shown\cr
#'   `file` \tab `append` \tab Logical. If `TRUE`, the default, then
#'                                       log entries are appended to file, if it exists\cr
#'               \tab `file` \tab A filename. Defaults to `log.txt`\cr
#'               \tab `level` \tab The `level`, see below, of information shown\cr
#'   `debug` \tab See possible values below\cr
#'   }
#'
#' `level` can be a number from 0 to 100 or a character string matching one
#' of the values in `logging::loglevels`. These are hierarchical levels of
#' information passed to the console. Set a lower number for more information and a
#' higher number for less information. Errors in code will be shown if `level`
#' is set to `"ERROR"` or `40` or above; warnings in code will be shown if
#' `level` is set to `"WARN"` or `30` or above;
#' normal messages in code will
#' be shown if `level` is set to `"INFO"` or `20` or above. For
#' consistency with base R messaging, if default level is used, then normal
#' messaging via `message` will be shown; this means that `suppressMessages`
#' will work to suppress messaging only when level is set to `"INFO"` or `20`.
#' Some functions in the SpaDES ecosystem may have information at the lower levels,
#' but currently, there are few to none.
#'
#' `debug` is specified as a non-list argument to `spades` or as
#' `list(debug = ...)`, then it can be a logical, a quoted call, a character vector
#' or a numeric scalar (currently 1 or 2) or a list of any of these to get multiple
#' outputs. This will be run at the start of every event. The following options for debug
#' are available. Each of these can also be in a list to get multiple outputs:
#'
#' \tabular{ll}{
#'   `TRUE` \tab `current(sim)` will be printed at the start of each event as
#'                     it runs\cr
#'   a function name (as character string) \tab If a function, then it will be run on the
#'                                            `simList`, e.g., "time" will run
#'                                            `time(sim)` at each event.\cr
#'   `moduleName` (as character string) \tab All calls to that module will be entered
#'                                         interactively\cr
#'   `eventName` (as character string) \tab All calls that have that event name (in any module)
#'                                        will be entered interactively\cr
#'   `c(<moduleName>, <eventName>)`  \tab Only the event in that specified module
#'                                             will be entered into. \cr
#'   Any other R expression expressed as a character string or quoted call \tab
#'                                 Will be evaluated with access to the `simList` as `sim`.
#'                                If this is more than one character string, then all will
#'                                be printed to the screen in their sequence. \cr
#'   A numeric scalar, currently 1 or 2 (maybe others) \tab This will print out alternative forms of event
#'                                           information that users may find useful \cr
#' }
#'
#' If not specified in the function call, the package
#' option `spades.debug` is used.
#'
#' If `options("spades.browserOnError" = TRUE)` (experimental still) if
#' there is an error, it will attempt to open a browser
#' in the event where the error occurred. You can edit, and then press `c` to continue
#' or `Q` to quit, plus all other normal interactive browser tools.
#' `c` will trigger a reparse and events will continue as scheduled, starting
#' with the one just edited. There may be some unexpected consequences if the
#' `simList` objects had already been changed before the error occurred.
#'
#' @note The debug option is primarily intended to facilitate building simulation
#' models by the user.
#' Will print additional outputs informing the user of updates to the values of
#' various `simList` slot components.
#' See <https://github.com/PredictiveEcology/SpaDES/wiki/Debugging> for details.
#'
#' @author Alex Chubaty and Eliot McIntire
#' @importFrom cli ansi_strip col_blue col_magenta start_app
#' @importFrom data.table setDTthreads
#' @seealso vignettes
#' @export
#' @rdname spades
#' @references Matloff, N. (2011). The Art of R Programming (ch. 7.8.3).
#'             San Francisco, CA: No Starch Press, Inc. ISBN 978-1-59327-384-2.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("SpaDES.tools", quietly = TRUE) &&
#'       packageVersion("SpaDES.tools") > "3.0.0") {
#'   # some options are not necessary when not interactive
#'   opts <- options("spades.moduleCodeChecks" = FALSE, "spades.useRequire" = FALSE)
#'   if (!interactive()) opts <- append(opts, options("spades.plots" = NA))
#'   mySim <- simInit(
#'    times = list(start = 0.0, end = 1.0, timeunit = "year"),
#'    params = list(
#'      randomLandscapes = list(nx = 10, ny = 10),
#'      .globals = list(stackName = "landscape", burnStats = "nPixelsBurned",
#'                      .plots = NA) # plotting off --> not relevant for example
#'    ),
#'    modules = list("randomLandscapes", "fireSpread", "caribouMovement"),
#'    paths = list(modulePath = getSampleModules(tempdir()))
#'   )
#'   spades(mySim)
#'
#' # Example of `events` misuse: only the .inputObjects runs because "init"
#' # (an internal event) was not listed, does not run and, therefore, does
#' # not schedule other events
#' spades(mySim, events = c(".inputObjects", "burn", "move", "stats"))
#' completed(mySim)
#'
#' # Example of correct use of `events`: this adequately narrows down the
#' # events to be executed by a particular module, without affecting the
#' # events of other modules or internal events
#' spades(mySim, events = list(caribouMovement = c(".inputObjects", "init", "move")))
#' completed(mySim)
#'
#'   options(opts) # reset options
#' }
#' }
#'
setGeneric(
  "spades",
  function(sim, debug = getOption("spades.debug"), progress = NA, cache,
           .saveInitialTime = NULL, notOlderThan = NULL,
           events = NULL, .plots = getOption("spades.plots", NULL), ...) {
    standardGeneric("spades")
  })

#' @rdname spades
setMethod(
  "spades",
  signature(sim = "simList", cache = "missing"),
  definition = function(sim, debug, progress, cache, .saveInitialTime,
                        notOlderThan, events, .plots, ...) {
    .warnPlotInitialTimeArg(...names())

    ## `.useCache` is the `cache` argument under another name
    if (".useCache" %in% ...names()) {
      dots <- list(...)
      mode <- .wholeRunCacheMode(NULL, dots[[".useCache"]])
      dots[[".useCache"]] <- NULL
      return(doCallSafe("spades", c(list(sim = sim, debug = debug, progress = progress,
                                       cache = if (isFALSE(mode)) FALSE else mode,
                                       .saveInitialTime = .saveInitialTime, notOlderThan = notOlderThan,
                                       events = events, .plots = .plots), dots)))
    }

    ## set the options; then set them back on exit
    optsFromDots <- dealWithOptions(sim = sim, dotNames = ...names())
    if (!is.null(optsFromDots$optsPrev)) {
      ## remove from `sim` as these should not be there
      rm(list = unique(names(optsFromDots$optionsAsProvided)), envir = envir(sim))
      on.exit({
        ## reset options in session
        options(optsFromDots$optsPrev)
        ## put them back in simList for reassessment during spades
        if (exists("sim", inherits = FALSE))
          list2env(optsFromDots$optionsAsProvided, envir = envir(sim))
      }, add = TRUE)
    }

    ## loggingMessage helpers
    ._simNesting <- simNestingSetup(...)
    # sim[[._txtSimNesting]] <- ._simNesting
    sim[[._txtSimNesting]] <- ._simNesting

    ## URL access log: route prepInputs/preProcess calls during spades into
    ## envir(sim)$._urlLog. See R/urlLog.R.
    .urlLogToken <- .installUrlLog(sim)
    on.exit(.restoreUrlLog(.urlLogToken), add = TRUE)

    # cacheChaining -- remove Cache tag if it isn't inside a simInitAndSpades call
    ## A call-stack heuristic on purpose: it is stack-scoped, so it cannot go
    ##   stale, and a miss only turns chaining off (slower) rather than on while
    ##   the simList may have been modified. It does depend on how the call is
    ##   spelled -- `do.call(simInitAndSpades, args)` and an aliased
    ##   `f <- simInitAndSpades` do not match; `simInitAndSpades()`,
    ##   `do.call("simInitAndSpades", args)` and `doCallSafe(simInitAndSpades, l)`
    ##   (what `simInitAndSpades2()` uses) do.
    cacheChaining <- getOption("spades.cacheChaining", FALSE)
    if (isTRUE(cacheChaining)) {
      inSIAS <- .grepSysCalls(sys.calls(), "simInitAndSpades|simInitAndExperiment")
      if (length(inSIAS) == 0) {
        attr(sim, "tags") <- NULL # a bit draconian; remove the cacheId... when the goal is just to say, "don't do cacheChaining"
      }
    }

    opt <- options("encoding" = "UTF-8")
    on.exit(options(opt), add = TRUE)

    ## options(spades.useCache = "eventsOnly" / "off"): Cache() calls inside module code take
    ## reproducible.useCache, so set it for the run; the event-level calls pass useCache explicitly
    .pkgEnv$neverCacheMsgd <- NULL ## one `.neverCache` message per module and event, per call
    innerUseCache <- .spadesUseCache()$inner
    if (!is.null(innerUseCache)) {
      optInner <- options(reproducible.useCache = innerUseCache)
      on.exit(options(optInner), add = TRUE)
    }

    if (is.character(getOption("spades.covr", FALSE)) &&  getOption("spades.covr2", TRUE) ) {
      modNam <- getOption("spades.covr")
      tf <- tempfile();
      on.exit(unlink(tf))
      cat(file = tf, paste("spades(sim, events = ", capture.output(dput(events)),
                           ")", collapse = "\n"))
      sim[[dotMods]][[modNam]]$sim <- sim
      opts <- options("spades.covr2" = FALSE) ## turn off this chunk 2nd time through
      on.exit(options(opts), add = TRUE)
      aa <- covr::environment_coverage(sim[[dotMods]][[modNam]], test_files = tf)
      rm(list = "sim", envir = sim[[dotMods]][[modNam]])
      options("spades.covr2" = TRUE)
      if (is.null(.pkgEnv$._covr)) .pkgEnv$._covr <- list()
      .pkgEnv$._covr <- append(.pkgEnv$._covr, list(aa))
      return(savedSimEnv()$.sim)
    }
    oldWd <- getwd()
    on.exit({
      setwd(oldWd)
    }, add = TRUE)
    # useNormalMessaging <- TRUE
    useLoggingPkg <- is.list(debug)
    if (useLoggingPkg) {
      if (requireNamespace("logging", quietly = TRUE)) {
        debug <- setupDebugger(debug)
        useLoggingPkg <- !(# !useLoggingPkg ||
          all(!grepl("writeToConsole", names(logging::getLogger()[["handlers"]]))))
      }  else {
        useLoggingPkg <- FALSE
      }
      if (!useLoggingPkg)
        debug <- unlist(debug)
      # }
    }
    if (!identical(debug, getOption("spades.debug"))) {
      opts <- options("spades.debug" = debug)
      on.exit(options(opts), add = TRUE)
    }


    ## need to recheck package loading because `simInit` may have been cached; not when
    ## simInitAndSpades() or restartSpades() marked this simList as having its packages loaded
    pkgsLoaded <- isTRUE(attr(sim, ".reqdPkgsLoaded"))
    attr(sim, ".reqdPkgsLoaded") <- NULL
    if (getOption("spades.loadReqdPkgs", TRUE) && !pkgsLoaded) {
      pkgs <- packages(sim)
      loadPkgs(pkgs)
    }

    sim <- withCallingHandlers({
      cli::start_app(output = "message", .auto_close = TRUE, .envir = environment())
      .pkgEnv$.inProgressBar <- FALSE
      .pkgEnv$.progressInPlace <- FALSE
      .pkgEnv$.progressLastShown <- NULL

      ## RecoverMode Step 1 -- set up
      recoverModeTypo()
      # recoverModeWrong <- getOption("spades.recoverMode")
      # if (!is.null(recoverModeWrong)) {
      #   warning("Please set options('recoveryMode') with a 'y', not options('recoverMode')")
      # }
      recoverMode <- getOption("spades.recoveryMode", FALSE)

      ## If there already is a sim object saved in the package .savdeSimEnv, it may have objects,
      ##   and those objects may have temporary files from file-backed objects stored.
      ##   This will remove those file-backed temp files.
      clearFileBackedObjs(savedSimEnv()$.sim$.recoverableObjs, recoverMode)
      svdSimEnv <- savedSimEnv() # can't assign to a function
      svdSimEnv$.sim <- NULL
      svdSimEnv$.sim <- sim # set up pointer
      ## RecoverMode Step 1 -- End

      ## set the options("spades.xxxPath") to the values in the sim@paths
      oldGetPaths <- getPaths()
      do.call(setPaths, append(sim@paths, list(silent = TRUE)))
      on.exit({
        do.call(setPaths, append(list(silent = TRUE), oldGetPaths))
      }, add = TRUE)

      # Make file-backed objects (e.g. SpatRaster) cached during this run portable
      #   across machines/users by storing them relative to the sim's project
      #   anchors (see reproducible.fileBackedAnchors). Skips if already set.
      if (isTRUE(.useFileBackedAnchors(sim@paths)))
        on.exit(options(reproducible.fileBackedAnchors = NULL), add = TRUE)

      if (!is.null(sim@.xData[["._randomSeed"]])) {
        message("Resetting .Random.seed of session to the pre-existing value \n",
                "because sim$._randomSeed is not NULL. ",
                "To get a different seed, run: sim$._randomSeed <- NULL to clear it.")
        assign(".Random.seed", sim@.xData$._randomSeed[[1]], envir = .GlobalEnv)
        if (!is.null(sim$._rng.kind)) {
          do.call("RNGkind", as.list(sim$._rng.kind))
        }
        sim@.xData[["._randomSeed"]] <- NULL
        sim@.xData[["._rng.kind"]] <- NULL
      }
      if (is.null(sim@.xData[["._startClockTime"]]))
        sim@.xData[["._startClockTime"]] <- Sys.time()

      ## store the events filter so a subsequent restartSpades reuses the same
      ## subset of events (issue #354). The sim env is the one saved on a crash,
      ## so this persists into savedSimEnv()$.sim. Set unconditionally (incl. NULL)
      ## so a later spades() call without `events` clears any stale filter.
      sim@.xData[["._spadesEvents"]] <- events

      if (is.list(events)) {
        unspecifiedEvents <- setdiff(unlist(modules(sim, TRUE)), names(events))
        unspecifiedEvents <- setdiff(unspecifiedEvents, "progress")
        if (NROW(sim@outputs) == 0L)
          unspecifiedEvents <- setdiff(unspecifiedEvents, "save")
        if (NROW(sim@inputs) == 0L)
          unspecifiedEvents <- setdiff(unspecifiedEvents, "load")
        useChkpnt <- !any(is.na(params(sim)$checkpoint))
        if (!useChkpnt)
          unspecifiedEvents <- setdiff(unspecifiedEvents, "checkpoint")
        if (length(unspecifiedEvents)) {
          message("NOTE: ", paste(unspecifiedEvents, collapse = ", "), " not specified in events argument. ")
          message("This means all events in the module(s) will run. You may have intended to add e.g.,")
          message(" list(", unspecifiedEvents[1], "= 'init')")
        }
      }

      ## This sets up checking for memory leaks
      if (is.null(sim@.xData[["._knownObjects"]])) {
        moduleNames <- unname(modules(sim))
        names(moduleNames) <- moduleNames
        sim@.xData[["._knownObjects"]] <- lapply(moduleNames, function(x) character())
        sim@.xData[["._knownObjects"]]$sim <- character()
      }
      if (is.null(sim@.xData[["._simRndString"]]))
        sim@.xData[["._simRndString"]] <- rndstr(1, 8, characterFirst = TRUE)
      .pkgEnv$searchPath <- search()
      .pkgEnv[["spades.browserOnError"]] <- (interactive() & !identical(debug, FALSE) &
                                               getOption("spades.browserOnError"))
      .pkgEnv[["spades.nCompleted"]] <- getOption("spades.nCompleted")
      # .pkgEnv[["skipNamespacing"]] <- !getOption("spades.switchPkgNamespaces")
      .pkgEnv[["spades.keepCompleted"]] <- getOption("spades.keepCompleted", TRUE)

      ## Memory Use
      ## memory estimation of each event/sim
      if (getOption("spades.memoryUseInterval", 0) > 0) {
        if (requireNamespace("future", quietly = TRUE) &&
            requireNamespace("future.callr", quietly = TRUE)) {
          originalPlan <- future::plan()
          sim <- memoryUseSetup(sim, originalPlan)
          on.exit({
            sim <- memoryUseOnExit(sim, originalPlan)
          }, add = TRUE)
        } else {
          stop(.message$futureMessage)
        }
      }

      ## timeunits gets accessed every event -- this should only be needed once per simList
      sim@.xData$.timeunits <- timeunits(sim)
      on.exit({
        rm(".timeunits", envir = sim@.xData)


        ## RecoverMode Step 2 -- on exit (read the accumulator from sim@.xData so a
        ##   snapshot taken before an erroring event is not lost)
        if (isTRUE(getOption("spades.saveSimOnExit", FALSE))) {
          sim <- saveSimOnExit(recoverMode, sim, sim@.xData[["._rmo"]])
        }
        ## RecoverMode Step 2 -- End

        # For restarting R -- a few extra pieces, including saving the simList as the last thing
        # if (!is.null(sim$._restartRList)) {
        #   sim@simtimes[["current"]] <- sim@events[[1]]$eventTime
        #   sim$._restartRList$.spadesCall <- match.call()
        #
        #   restartFormals <- formals(restartR)
        #   # can change end(sim) back to original now because we are already ending
        #   end(sim) <- sim$._restartRList$endOrig
        #   restartR(
        #     sim = sim,
        #     reloadPkgs = getOption("spades.restartR.reloadPkgs", restartFormals$reloadPkgs),
        #     .First = getOption("spades.restartR..First", restartFormals$.First),
        #     .RDataFile = getOption("spades.restartR.filename", sim$._restartRList$simFilename),
        #     restartDir = getOption("spades.restartR.restartDir", restartFormals$restartDir)
        #   )
        # }

        # seconds <- "secs"
        # sim$._totalElapsedTime <- difftime(Sys.time(), sim$._startClockTime, units = seconds)
        # subtractOff <- difftime(Sys.time(), tail(completed(sim)[["clockTime"]], 1), units = seconds)
        # sim$._elapsedTimeIncompleteFinaleEvent <- subtractOff
      }, add = TRUE)

      if (!is.null(.plots)) {
        sim@params <- updateParamSlotInAllModules(
          sim@params, .plots, ".plots",
          needClass = "character",
          needValuesMess = paste0("It must be one or more of 'screen', ",
                                  "'object', 'raw' and any of the classes that ggplot2::ggsave ",
                                  "can handle, e.g., 'png'"))
        if (!any(.plots %in% "screen"))
          sim@params <- updateParamSlotInAllModules(
            sim@params, NA_integer_, ".plotInitialTime",
            needClass = "integer")
      }

      if (!is.null(.saveInitialTime)) {
        sim@params <- updateParamSlotInAllModules(
          sim@params, .saveInitialTime, ".saveInitialTime",
          needClass = "numeric")
      }

      if (!is.na(progress)) {
        tu <- sim@simtimes[["timeunit"]]
        if (isTRUE(progress)) {
          progress <- "graphical"
        }
        if (is.numeric(progress)) {
          sim@params$.progress$interval <- (end(sim, tu) - start(sim, tu)) / progress
          progress <- "graphical"
        }

        if (!is.na(pmatch(progress, "graphical"))) {
          sim@params$.progress$type <- "graphical"
        } else if (!is.na(pmatch(progress, "text"))) {
          sim@params$.progress$type <- "text"
        }

        if (!is.na(sim@params$.progress$type) &&
            is.na(sim@params$.progress$interval)) {
          sim@params$.progress$interval <- NULL
        }
      }

      if (!(all(unlist(lapply(debug, identical, FALSE))))) {
        .pkgEnv[[".spadesDebugFirst"]] <- TRUE
        # sim[["._spadesDebugWidth"]] <- c(9, 10, 9, 13)
      }

      sim@.xData[["._firstEventClockTime"]] <- Sys.time()

      ## This was introduced when sim@completed became an environment for speed purposes
      ## (list got slow as size increased)
      ## This is an attempt to deal with the expected behaviour of a list --
      ## i.e., delete it if this appears to be the original sim object again passed in
      if (length(sim@completed)) {
        existingCompleted <- sort(as.integer(ls(sim@completed, sorted = FALSE)))
        prevStart <- get(as.character(existingCompleted[1]), envir = sim@completed)
        # prevEnd <- get(as.character(existingCompleted[length(existingCompleted)]), envir = sim@completed)
        if (length(.grepSysCalls(sys.calls(), "restartSpades")) == 0 &&
            length(sim@.xData$._ranInitDuringSimInit) == 0 &&
            prevStart$eventType != ".inputObjects")  { # don't crop off completed events if Init(s) ran during simInit
          prevEvUnit <- attr(prevStart[["eventTime"]], "unit")
          stTime <- start(sim, unit = prevEvUnit)
          if (stTime <= prevStart[["eventTime"]] && (time(sim, unit = prevEvUnit) == stTime))
            sim@completed <- new.env(parent = emptyenv())
        }
      }

      ## RecoverMode Step 3 -- Initiate the RMO (recovery mode object)
      ## The accumulator lives on sim@.xData[["._rmo"]] (an environment slot) so that the
      ##   snapshot taken just before an event survives even if that event errors -- which
      ##   is exactly when recovery is needed. (A return-value accumulator would be lost
      ##   when an erroring `.stepEvent()` call never returns.) allObjNames and
      ##   thisSpadesCallRandomStr are always defined so `.stepEvent()` can reference them
      ##   even with recovery off.
      sim@.xData[["._rmo"]] <- NULL ## the recovery mode object
      allObjNames <- NULL
      thisSpadesCallRandomStr <- NULL
      if (recoverMode > 0) {
        thisSpadesCallRandomStr <- basename(tempfile(pattern = "rmo"))
        on.exit({
          toDel <- dir(dotRMOFilepath(thisSpadesCallRandomStr), full.names = TRUE)
          if (length(toDel) > 0)
            unlink(toDel)
                 }, add = TRUE) # for file-backed files)
        allObjNames <- outputObjectNames(sim)
        if (is.null(allObjNames)) recoverMode <- 0
      }
      ## RecoverMode Step 3 -- End

      useFuture <- getOption("spades.futureEvents", FALSE)
      if (useFuture) {
        if (!requireNamespace("future", quietly = TRUE))
          stop("To use 'spades.futureEvents', please run \ninstall.packages('future') ")

        message(cli::col_magenta("useFuture is set to TRUE; this will attempt to spawn events"))
        message(cli::col_magenta("  in a separate process, if their outputs are not needed immediately"))
        message(cli::col_magenta("  STILL EXPERIMENTAL. Use cautiously."))
        message(cli::col_magenta("  User must manage future::plan, e.g., \nfuture::plan(multisession(workers = 2))"))
        sim$.futureEventsSkipped <- 0
        sim$.simFuture <- list()
      }

      ## There are some edge cases where there is an event scheduled before current time,
      ##   even though current time is after end time
      if (length(sim@events)) {
        specialStart <- sim@events[[1]][["eventTime"]] < sim@simtimes[["current"]] &&
          sim@simtimes[["current"]] > sim@simtimes[["end"]]
        if (isTRUE(specialStart)) sim@simtimes[["current"]] <- sim@events[[1]][["eventTime"]]
      }

      ## The barrier form of `events` (.stopBefore/.stopAfter) is parsed exactly
      ## once, here: `events` continues downstream as a plain whitelist, and the
      ## event loop pays only `length(eventsBeforeAfter)` per event when unused.
      ## `doEvent()` called directly takes the parsed object, not the raw form.
      eventStops <- .parseEventStops(events)
      eventsBeforeAfter <- eventStops$eventsBeforeAfter
      events <- eventStops$events
      sim <- .clearStop(sim)  # so stoppedAt() can never describe an earlier call

      simDTthreads <- getOption("spades.DTthreads", 1L)
      message("Using setDTthreads(", simDTthreads, "). To change: 'options(spades.DTthreads = X)'.")
      origDTthreads <- setDTthreads(simDTthreads)
      on.exit(setDTthreads(origDTthreads), add = TRUE)

      while (sim@simtimes[["current"]] <= sim@simtimes[["end"]]) {
        ## RecoverMode Steps 4 & 5 + the event itself, as one shared step
        ##   (`.stepEvent()` = recoverModePre -> doEvent -> recoverModePost, with the
        ##   accumulator on sim@.xData[["._rmo"]]). The same step is intended to drive
        ##   simInit's `.inputObjects` phase.
        ## the event about to run; a conditional event must not re-fire
        ## immediately after itself
        justRan <- if (length(sim@events)) sim@events[[1]]

        sim <- .stepEvent(sim, recoverMode, allObjNames,
                          thisSpadesCallRandomStr = thisSpadesCallRandomStr,
                          debug = debug, notOlderThan = notOlderThan,
                          events = events, eventsBeforeAfter = eventsBeforeAfter, ...)

        ## Conditional Scheduling -- adds only 900 nanoseconds per event, if none exist
        if (exists("._conditionalEvents", envir = sim, inherits = FALSE)) {
          condEventsToOmit <- integer()
          ## `sim@simtimes[["current"]]` and cond$min/maxEventTime are both in
          ## seconds. `time(sim)` is in the sim's timeunit, so comparing against
          ## it never matched for a non-zero minEventTime.
          curTime <- as.numeric(sim@simtimes[["current"]])
          for (condNum in seq(sim$._conditionalEvents)) {
            cond <- sim$._conditionalEvents[[condNum]]
            ## never run a conditional event twice in a row: a different event
            ## must always come between two runs of the same one
            if (!is.null(justRan) &&
                identical(cond$moduleName, justRan[["moduleName"]]) &&
                identical(cond$eventType, justRan[["eventType"]]))
              next
            if (isTRUE(eval(cond$condition))) {
              if (curTime <= as.numeric(cond$maxEventTime)) {
                ## a conditional event jumps the queue: scheduling at the
                ## current time puts it at the head, so it can run immediately
                ## on becoming true. The `justRan` skip above is what stops it
                ## doing that twice in a row.
                schedTime <- if (curTime < as.numeric(cond$minEventTime)) {
                  ## not into the window yet -- run at the start of it
                  as.numeric(cond$minEventTime)
                } else {
                  curTime
                }
                attr(schedTime, "unit") <- "second"
                message("  Conditional Event -- ", cond$condition,
                        " is true. Scheduling.")
                sim <- scheduleEvent(sim, eventTime = schedTime, moduleName = cond$moduleName,
                                     eventType = cond$eventType, eventPriority = cond$eventPriority)
                condEventsToOmit <- c(condEventsToOmit, condNum)
              }
            }
          }
          if (length(condEventsToOmit)) {
            sim$._conditionalEvents <- sim$._conditionalEvents[-condEventsToOmit]
            if (length(sim$._conditionalEvents) == 0) {
              rm("._conditionalEvents", envir = sim)
            }
          }
        }
        # if (useFuture) {
        #   if (length(sim$.simFuture) > 1) {
        #     for (simFut in seq_along(sim$.simFuture)) {
        #       if (future::resolved(sim$.simFuture[[1]][[1]])) {
        #         sim <- resolveFutureNow(sim, cause = paste0(modNameInFuture(sim$.simFuture[1]), " finished running"))
        #       }
        #     }
        #   }
        # }
      }
      if (useFuture) {
        if (length(sim$.simFuture)) {
          for (simFut in seq_along(sim$.simFuture)) {
            sim <- resolveFutureNow(sim, cause = "End of simulation")
          }
        }
        message(cli::col_magenta(sim$.futureEventsSkipped, " events ran in futures"))
      }
      sim@simtimes[["current"]] <- sim@simtimes[["end"]]

      ## for determining if clean ending to spades call
      .pkgEnv$.cleanEnd <- TRUE

      if (!is.null(sim$._restartRList)) {
        sim@simtimes[["current"]] <- sim@events[[1]]$eventTime
        sim$._restartRList$.spadesCall <- match.call()

        restartFormals <- formals(restartR)
        # can change end(sim) back to original now because we are already ending
        end(sim) <- sim$._restartRList$endOrig
        restartR(
          sim = sim,
          reloadPkgs = getOption("spades.restartR.reloadPkgs", restartFormals$reloadPkgs),
          .First = getOption("spades.restartR..First", restartFormals$.First),
          .RDataFile = getOption("spades.restartR.filename", sim$._restartRList$simFilename),
          restartDir = getOption("spades.restartR.restartDir", restartFormals$restartDir)
        )
      }
      return(invisible(sim))
    },
    warning = function(w) {
      w$message <- gsub("^In modCall\\(sim = sim.+\"]]\\): ", "", w$message)
      if (any(grepl("NAs introduced by coercion", w$message))) {
        if (useLoggingPkg) { # && requireNamespace("logging", quietly = TRUE)) {
          logging::logwarn(paste0(collapse = " ", c(names(w), w)))
        }
      }
      if (any(grepl("In .+:", w$message))) {
        warningSplitOnColon(w)
        invokeRestart("muffleWarning")
      } else if (isTRUE(any(grepl("'package:stats' may not be available when loading",
                                  w$message)))) {
        invokeRestart("muffleWarning")
      } else {
        warning(w)
        tryCatch(invokeRestart("muffleWarning"), error = function(e) NULL)
      }
    },
    error = function(e) {
      if (useLoggingPkg) { # && requireNamespace("logging", quietly = TRUE)) {
        if (isTRUE(any(debug > 0))) {
          logging::logerror(e)
        }
      } else {
        fn <- get0("onError")
        if (!is.null(fn)) {
          fn(sim)
        }
        stop(e)
      }
    },
    message = function(m) {
      msg <- m$message
      # cli progress ticks: dynamic TTY -> single in-place line; otherwise
      # throttle. See .handleProgressTick().
      if (.handleProgressTick(m, msg)) return()
      .endProgressTick()
      if (useLoggingPkg) { # && requireNamespace("logging", quietly = TRUE)) {
        logging::loginfo(msg)
      } else {
        message(loggingMessage(msg))
      }
      # This will "muffle" the original message
      tryCatch(invokeRestart("muffleMessage"), error = function(e) NULL)
    }
    )
    return(invisible(sim))
})

#' @rdname spades
#' @importFrom reproducible Cache
setMethod(
  "spades",
  signature(cache = "logical"),
  definition = function(sim,
                        debug,
                        progress,
                        cache,
                        .saveInitialTime,
                        notOlderThan = NULL,
                        events,
                        .plots,
                        ...) {
    stopifnot(inherits(sim, "simList")) ## July 2022: R 4.2 flags against using class()

    oldGetPaths <- getPaths()
    do.call(setPaths, append(list(silent = TRUE), sim@paths))
    on.exit(do.call(setPaths, append(list(silent = TRUE), oldGetPaths)), add = TRUE)

    dots <- list(...)
    omitArgs <- c("cl", "notOlderThan")
    if (isTRUE("omitArgs" %in% names(dots))) {
      omitArgs <- c(dots$omitArgs, omitArgs)
      dots$omitArgs <- NULL
    }

    if (cache) {
      ## the sim's ledger is the sink while the outer Cache() collects the run's urls (it writes
      ##   them when it exits, after the inner spades() has restored the option) -- otherwise
      ##   they go to the session log and never reach the sim; see R/urlLog.R
      .urlLogToken <- .installUrlLog(sim)
      on.exit(.restoreUrlLog(.urlLogToken), add = TRUE)
      out <- Cache(spades(sim = sim,
                          debug = debug,
                          progress = progress,
                          .saveInitialTime = .saveInitialTime,
                          omitArgs = omitArgs,
                          notOlderThan = notOlderThan,
                          events = events,
                          .plots = .plots,
                          cache = FALSE,
                          ...
      ))
      if (.loadedFromCache(out)) .warnMissingOutputs(out)
      return(
        out
        # do.call(quote = TRUE, Cache,
        #         args = append(
        #           list(
        #             spades,
        #             sim = sim,
        #             debug = debug,
        #             progress = progress,
        #             .plotInitialTime = .plotInitialTime,
        #             .saveInitialTime = .saveInitialTime,
        #             omitArgs = omitArgs,
        #             notOlderThan = notOlderThan,
        #             events = events,
        #             .plots = .plots
        #           ),
        #           dots
        #        )
        # )
      )
    } else {
      return(
        spades(
          sim,
          debug = debug,
          progress = progress,
          .saveInitialTime = .saveInitialTime,
          events = events,
          .plots = .plots
        )
      )
    }
})

#' @rdname spades
setMethod(
  "spades",
  signature(cache = "character"),
  definition = function(sim, debug, progress, cache, .saveInitialTime, notOlderThan = NULL,
                        events, .plots, ...) {
    mode <- .wholeRunCacheMode(cache)
    if (identical(mode, "local"))
      return(spades(sim, debug = debug, progress = progress, cache = TRUE,
                    .saveInitialTime = .saveInitialTime, notOlderThan = notOlderThan,
                    events = events, .plots = .plots, ...))
    .urlLogToken <- .installUrlLog(sim) # as in the cache = TRUE method
    on.exit(.restoreUrlLog(.urlLogToken), add = TRUE)
    .cacheWholeRun("spades", c(list(sim = sim, .saveInitialTime = .saveInitialTime, events = events,
                                    .plots = .plots), list(...)),
                   mode, untracked = list(debug = debug, progress = progress, notOlderThan = notOlderThan))
})

#' @keywords internal
#' @importFrom cli bg_yellow
.runEvent <- function(sim, cacheIt, debug, moduleCall, fnEnv, cur, notOlderThan,
                      showSimilar, .pkgEnv, jumpControls = NULL) {
  cacheChaining <- getOption("spades.cacheChaining", FALSE)
  classOptions <- moduleSpecificObjects <- NULL # set defaults
  # cacheIt <- cacheChaining || cacheIt
  if (!is.null(sim@depends@dependencies[[cur[["moduleName"]]]]) || cacheChaining) { # allow for super simple simList without a slot outputObjects
    expectsInputs <- sim@depends@dependencies[[cur[["moduleName"]]]]@inputObjects$objectName
    ## only the outputs this event type may write (createsOutput(events = )): its cache entry keeps,
    ##   and its hit restores, no copy of an output another event of the module writes
    createsOutputs <- .outputsOfEvent(sim@depends@dependencies[[cur[["moduleName"]]]], cur[["eventType"]])

    if (cacheIt) { # means that a module or event is to be cached

      fns <- setdiff(ls(fnEnv, all.names = TRUE), .notEventFns)
      objs <- setdiff(ls(sim@.xData[[dotObjs]][[cur[["moduleName"]]]], all.names = TRUE), .notEventFns)
      moduleSpecificObjects <-
        c(ls(sim@.xData, all.names = TRUE, pattern = cur[["moduleName"]]), # functions in the main .xData that are prefixed with moduleName
          paste0(attr(fnEnv, "name"), ":", fns), # functions in the namespaced location
          paste0(attr(fnEnv, "name"), ":", objs), # objects in the namespaced location
          na.omit(expectsInputs)) # objects that should exist at the time of calling the module

      #fnsWOhidden <- paste0(cur[["moduleName"]], ":",
      #                      grep("^\\._", fns, value = TRUE, invert = TRUE))
      moduleSpecificOutputObjects <- c(createsOutputs, paste0(dotMods, "$", cur[["moduleName"]]),
                                       paste0(dotObjs, "$", cur[["moduleName"]]),
                                       objSynName
                                       )
      modParamsFull <- sim@params[[cur[["moduleName"]]]]
      ## options(spades.cacheKeyReachable = TRUE): only what the event's code reaches
      keyParts <- .narrowKeyParts(sim, fnEnv, cur[["moduleName"]], cur[["eventType"]], fns = fns,
                                  modParamsFull = modParamsFull, dependsSlots = metadataToDigest,
                                  verbose = isTRUE(showSimilar) || .verboseKeyScope())
      if (!identical(keyParts$fns, fns))
        moduleSpecificObjects <- c(ls(sim@.xData, all.names = TRUE, pattern = cur[["moduleName"]]),
                                   paste0(attr(fnEnv, "name"), ":", keyParts$fns),
                                   paste0(attr(fnEnv, "name"), ":", objs),
                                   na.omit(expectsInputs))
      paramsDontCacheOnActual <- !keyParts$paramsInKey
      # simParamsDontCacheOn <- modParamsFull[paramsDontCacheOnActual]
      modParams <- modParamsFull[!paramsDontCacheOnActual]

      classOptions <- classOptionsForCache(events = cur[["eventType"]],
                                           paramsWoKnowns = modParams, dependsSlots = keyParts$dependsSlots,
                                           mBase = cur[["moduleName"]], eventCode = keyParts$eventCode)

      # classOptions <- list(events = cur[["eventType"]], current = FALSE, completed = FALSE, simtimes = FALSE,
      #                      paths = FALSE, outputs = FALSE,
      #                      params = modParams,
      #                      modules = cur[["moduleName"]])
    }
  }
  verbose <- debugToVerbose(debug)

  fnCallAsExpr <- if (cacheIt) { # means that a module or event is to be cached
    modCall <- get(moduleCall, envir = fnEnv)
    # if (isTRUE(cur$moduleName %in% "fireSense_dataPrepFit")) browser()
    # if (isTRUE(cur$eventType %in% c(".inputObjects", "init"))) browser()
    extraCacheArgs <- .extraCacheArgsFor(sim@params[[cur[["moduleName"]]]], cur[["eventType"]])
    isCalls <- sapply(extraCacheArgs, function(x) is.call(x))
    if (isTRUE(any(isCalls))) 
      extraCacheArgs[isCalls] <- lapply(extraCacheArgs[isCalls], eval, envir = environment())
    
    defaultCacheArgs <- list(
      FUN = quote(modCall(sim = sim,
                          eventTime = cur[["eventTime"]],
                          eventType = cur[["eventType"]])),
      .objects = quote(moduleSpecificObjects),
      notOlderThan = quote(notOlderThan),
      outputObjects = quote(moduleSpecificOutputObjects),
      classOptions = quote(classOptions),
      showSimilar = quote(showSimilar),
      cachePath = quote(sim@paths[["cachePath"]]),
      .functionName = quote(paste0(moduleCall, "::", cur[["eventType"]])),
      verbose = quote(verbose),
      userTags = quote(c(paste0("module:", cur[["moduleName"]]),
                         paste0("eventType:", cur[["eventType"]]),
                         paste0("eventTime:", time(sim))))
    )
    ## "eventsOnly"/"off"/numeric pass useCache explicitly; "all" leaves it to reproducible.useCache
    useCacheSpades <- .spadesUseCache()$useCache
    if (!is.null(useCacheSpades)) defaultCacheArgs$useCache <- useCacheSpades
    as.expression(as.call(c(list(quote(Cache)),
                            modifyList(defaultCacheArgs, extraCacheArgs))))
  } else {
    ## Faster just to pass the NULL and just call it directly inside .runEvent
    expression(get(moduleCall, envir = fnEnv)(sim, cur[["eventTime"]], cur[["eventType"]]))
  }

  if (verbose) {
    objsIsNullBefore <- objsAreNull(sim)
  }

  if (any(cur[["moduleName"]] %in% getOption("spades.debugModule"))) {
    browser()
  }
  if (.pkgEnv[["spades.browserOnError"]]) {
    sim <- .runEventWithBrowser(sim, fnCallAsExpr, moduleCall, fnEnv, cur)
    .checkEventReturn(sim, cur[["moduleName"]], cur[["eventType"]], fromCache = isTRUE(cacheIt))
  } else {
    runFnCallAsExpr <- TRUE

    rr <- .Random.seed

    ## Recording is unconditional; `cacheChaining` only decides whether the chain is USED.
    ## A pass run with the option off would otherwise leave no tags for a later pass.
    {
      nonObjects <- nonObjectsForCacheChaining(moduleSpecificObjects, fnEnv, classOptions,
                                               sim@depends@dependencies[[cur[["moduleName"]]]],
                                               extraCacheArgs = if (isTRUE(cacheIt)) extraCacheArgs)
      # append(as.list(fnEnv, all.names = TRUE)[extractFns(moduleSpecificObjects)],
      #        classOptions)

      prevCache <- attr(sim, "tags")
      chaining <- cacheChainingSetup(
        cacheIt = cacheIt,
        prevCache = prevCache,
        # The next line is not evaluated it `cacheIt` is FALSE (lazy evaluation);
        #   so can't pre-calculate it
        nonObjects = nonObjects, # append(as.list(fnEnv, all.names = TRUE)[extractFns(moduleSpecificObjects)],
                            # classOptions),
        fnCallAsExpr = fnCallAsExpr,
        module = cur[["moduleName"]],
        event = cur[["eventType"]],
        led = attr(sim, lastEventDetails),
        use = cacheChaining,
        verbose = verbose,
        sim = sim,
        jumpControls = jumpControls)
      fnCallAsExpr <- chaining$fnCallAsExpr
      ## A jump lands on a later event's entry: that event becomes the current one, so the
      ## entry is merged as if it had just run (see .unwrap.simList()).
      if (!is.null(chaining$jump))
        sim <- .chainJumpPrepare(sim, chaining$jump, verbose = verbose)
    }
    ## A Cache() hit (`fnCallAsExpr` above) returns a brand-new simList (a fresh
    ## @.xData) built by .unwrap.simList(), which never carries simInit()/spades()-only
    ## transient state (see .transientSimStateNames) -- that state was never part of what
    ## was cached. During simInit()'s `.inputObjects` phase, the live `sim` carries
    ## ._simInitContext; put it back.
    simInitContextPreCall <- sim@.xData[["._simInitContext"]]
    eventsPreCall <- sim@events
    outputsPreCall <- sim@outputs
    if (runFnCallAsExpr) {
      sim <- eval(fnCallAsExpr) ## slower than more direct version just above
      # attr(sim, lastEventDetails) <- paste(cur[["moduleName"]], cur[["eventType"]], collapse = "_")
    }
    if (!is.null(simInitContextPreCall) && is.null(sim@.xData[["._simInitContext"]]))
      sim@.xData[["._simInitContext"]] <- simInitContextPreCall
    ## The return guard runs FIRST. An event that returned something other than a simList
    ## must produce .checkEventReturn()'s clear, named error; handing that value to
    ## cacheChainingPost() would fail earlier and less helpfully. This ordering only became
    ## load-bearing when recording stopped being gated by spades.cacheChaining -- before,
    ## the guard was reached first whenever the option was off, which is the common case.
    .checkEventReturn(sim, cur[["moduleName"]], cur[["eventType"]], fromCache = isTRUE(cacheIt))
    if (!is.null(chaining$jump))
      sim <- .chainJumpFinish(sim, chaining$jump, cachePath = sim@paths[["cachePath"]], verbose = verbose)
    chainLast <- .chainLast(chaining$jump, cur[["moduleName"]], cur[["eventType"]])
    sim <- cacheChainingPost(sim, cacheIt, prevCache,
                             chaining$cacheIdOfSkip, chaining$df,
                             moduleName = chainLast$module,
                             eventType = chainLast$event,
                             queueDelta = .chainDeltaIfRan(sim, cacheIt, chaining, eventsPreCall,
                                                           cur[["eventTime"]]),
                             outputsText = .chainOutTextIfRan(sim, cacheIt, chaining, outputsPreCall),
                             modText = .chainModTextIfRan(sim, cacheIt, chaining, cur[["moduleName"]]),
                             ## no `modParamsFull` for a module without an @depends entry
                             paramsText = if (exists("modParamsFull", inherits = FALSE))
                               .chainParamsTextIfRan(sim, cacheIt, chaining, cur[["moduleName"]],
                                                     pre = modParamsFull))

    if (identical(rr, .Random.seed) && isTRUE(verbose)) {
      message(cli::bg_yellow(cur[["moduleName"]]))
    }
  }

  if (verbose) {
    sim <- objectsCreatedPost(sim, objsIsNullBefore, verbose = verbose)
  }
  evalPostEvent() # this is getOption("spades.evalPostEvent")

  ## Test for memory leaks
  if (getOption("spades.testMemoryLeaks", TRUE)) {
    if (!is.null(sim@.xData[[dotObjs]][[cur[["moduleName"]]]])) { # $.objects
      sim$._knownObjects <- testMemoryLeaks(
        simEnv = sim@.xData,
        modEnv = sim@.xData[[dotObjs]][[cur[["moduleName"]]]], # .objects
        modName = cur[["moduleName"]],
        knownObjects = sim@.xData$._knownObjects
      )
    }
  }

  return(sim) # TEMPORARY THIS IS FOR TESTING DEBUGGING IN FUTURE
}

#' @keywords internal
.runEventWithBrowser <- function(sim, fnCallAsExpr, moduleCall, fnEnv, cur) {
  canContinue <- TRUE
  numTries <- 0
  while (canContinue) {
    out <- try(eval(fnCallAsExpr))
    if (isTRUE(inherits(out, "try-error"))) {
      numTries <- numTries + 1
      if (numTries > 1) {
        tmp <- .parseConditional(filename = sim@.xData[[dotMods]][[cur[["moduleName"]]]]$._sourceFilename)
        eval(tmp[["parsedFile"]][!tmp[["defineModuleItem"]]],
             envir = sim@.xData[[dotMods]][[cur[["moduleName"]]]])
        numTries <- 0
      } else {
        message("There was an error in the code in the ", moduleCall, ".\n",
                "Entering browser. You can correct it and press c to continue or Q to quit.")
        debugonce(get(moduleCall, envir = fnEnv))
      }
    } else {
      canContinue <- FALSE
    }
  }
  sim <- out
}

#' @keywords internal
calculateEventTimeInSeconds <- function(sim, eventTime, moduleName) {
  #if (!is.null(sim@depends@dependencies[[1]])) {
  unitAttr <- attr(eventTime, "unit")
  if (is.null(unitAttr)) {
    attributes(eventTime)$unit <- .callingFrameTimeunit(sim)
    eventTime <- as.numeric(convertTimeunit((
      eventTime -
        convertTimeunit(sim@simtimes[["start"]],
                        sim@simtimes[["timeunit"]], sim@.xData,
                        skipChecks = TRUE)
    ),
    "seconds",
    sim@.xData, skipChecks = TRUE) +
      sim@simtimes[["current"]])
  } else {
    #if (!startsWith(unitAttr, "second")) {
    if (unitAttr != "second") { # faster to do 2 sequential tests like this than !startsWith
      if (unitAttr != "seconds") {
        eventTime <- as.numeric(convertTimeunit(eventTime, "seconds", sim@.xData,
                                                skipChecks = TRUE))
      }
    }
  } #else eventTime

  #} else {
  # when eventTime is NA... can't seem to get an example
  #eventTimeInSeconds <-
  #  as.numeric(convertTimeunit(eventTime, "seconds", sim@.xData,
  #                             skipChecks = TRUE))
  #}
  eventTime
}

#' @keywords internal
#' @importFrom stats runif
# `curMod`: optional character string naming the module whose state should be captured.
#   If `NULL` (the default, used by the `spades` event loop), the module of the next
#   event (`sim@events[[1]]`) is used. The `.inputObjects` recovery in `simInit` passes
#   the current module explicitly because there is no event queue yet.
# `events`: optional event list used only to build the file-backed scratch directory
#   (see `dotRMOFilepath`). Defaults to `sim@events`; the `.inputObjects` recovery passes
#   a synthetic one-element list describing the `.inputObjects` "event".
recoverModePre <- function(sim, rmo = NULL, allObjNames = NULL, recoverMode,
                           thisSpadesCallRandomStr, curMod = NULL, events = NULL) {
  if (is.null(events)) events <- sim@events
  if (is.null(allObjNames)) {
    allObjNames <- outputObjectNames(sim)
  }

  if (is.null(rmo)) {
    rmo <- list(
      recoverModeTiming = 0,
      recoverableObjs = list(),
      recoverableModObjs = list(),
      addedEvents = list(list()),
      randomSeed = list(list())
    )
  }

  # Remove the tail entry in each of the lists
  if (length(rmo$addedEvents) > (recoverMode - 1))
    rmo$addedEvents <- rmo$addedEvents[seq_len(recoverMode - 1)]
  if (length(rmo$randomSeed) > (recoverMode - 1))
    rmo$randomSeed <- rmo$randomSeed[seq_len(recoverMode - 1)]
  startTime <- Sys.time()
  if (length(rmo$recoverableObjs) > (recoverMode - 1)) {
    # remove the previous rmo files, making way for subsequent Copy below. These files
    #   should be temporary versions and so can be safely deleted
    clearFileBackedObjs(rmo$recoverableObjs, recoverMode)
    rmo$recoverableObjs <- rmo$recoverableObjs[seq_len(recoverMode - 1)]
    rmo$recoverableModObjs <- rmo$recoverableModObjs[seq_len(recoverMode - 1)]
  }

  if (is.null(curMod) && length(sim@events) > 0)
    curMod <- sim@events[[1]][["moduleName"]]

  if (!is.null(curMod)) {
    objsInSimListAndModule <- ls(sim) %in% allObjNames[[curMod]]
    # This makes a copy of the objects that are needed, and adds them to the list of rmo$recoverableObjs

    mess <- capture.output(type = "message", {
      newList <- list(if (any(objsInSimListAndModule)) {
        # files may disappear for one reason or another; this will fail, silently
        try(Copy(mget(ls(sim)[objsInSimListAndModule], envir = sim@.xData),
             filebackedDir = dotRMOFilepath(thisSpadesCallRandomStr, events)))
      } else {
        list()
      })
      if (inherits(newList, "try-error"))
        stop(newList)

      names(newList) <- curMod
      rmo$recoverableObjs <- append(newList, rmo$recoverableObjs)
    })

    if (!is.null(sim[[dotObjs]]) && exists(curMod, envir = sim[[dotObjs]])) {
      newList <- if (!is.null(sim[[dotObjs]][[curMod]])) {
          modObjEnv <- sim[[dotObjs]][[curMod]]# $.objects
          objsInModObjects <- ls(modObjEnv, all.names = TRUE)
          list(
            if (length(objsInModObjects)) {
              Copy(mget(objsInModObjects, envir = modObjEnv),
                   # filebackedDir = file.path(getOption("spades.scratchPath"), "._rmo"))
                   filebackedDir = dotRMOFilepath(thisSpadesCallRandomStr, events))
            } else {
              list()
            })
      } else {
        list()
      }
      names(newList) <- curMod
      mess2 <- capture.output(type = "message",
                              rmo$recoverableModObjs <- append(newList, rmo$recoverableModObjs)
      )
    }

    mess <- grep("Hardlinked version", mess, invert = TRUE)
    if (length(mess) > 0)
      lapply(mess, message)
  }

  endTime <- Sys.time()
  rmo$preEvents <- sim@events
  if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) tmp <- runif(1)
  rmo$randomSeed <- append(list(get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)),
                           rmo$randomSeed)

  timeElapsedHere <- difftime(endTime, startTime, units = "secs")
  if (timeElapsedHere > 1)
    message(cli::col_magenta(paste0("... spades.recoveryMode used ",
                                   format(timeElapsedHere, units = "auto", digits = 3))))

  rmo$recoverModeTiming <- rmo$recoverModeTiming + timeElapsedHere

  rmo
}

#' @keywords internal
recoverModePost <- function(sim, rmo, recoverMode) {
  rmo$postEvents <- sim@events
  rmo$addedEvents <- append(list(setdiff(rmo$postEvents, rmo$preEvents)), rmo$addedEvents)
  rmo
}

#' Process one event with recovery wrapping
#'
#' The single-event step shared by the `spades` event loop and (later) the `simInit`
#' `.inputObjects` phase: take a recovery snapshot (`recoverModePre`), run the next event
#' via `doEvent()`, then record any events it added (`recoverModePost`). Both recovery
#' calls are skipped when `recoverMode <= 0`.
#'
#' The recovery accumulator is kept on `sim@.xData[["._rmo"]]` (an environment slot)
#' rather than threaded as a return value. This is deliberate: `recoverModePre` snapshots
#' the state *before* the event, and if `doEvent()` then errors, this function never
#' returns -- so a returned accumulator would be lost exactly when recovery is needed.
#' Mutating the environment slot makes the pre-event snapshot visible to the caller's
#' `on.exit` handler regardless of whether the event succeeds.
#'
#' @param sim A `simList`.
#' @param recoverMode Numeric/logical; `> 0` enables the pre/post snapshots.
#' @param allObjNames Per-module object-name list to snapshot (output objects for the
#'   `spades` loop; input objects for the `.inputObjects` phase). Passed to
#'   `recoverModePre()`.
#' @param thisSpadesCallRandomStr Scratch-dir token for file-backed snapshots.
#' @param debug,notOlderThan,events,... Passed through to `doEvent()`.
#' @return The updated `simList` (with `sim@.xData[["._rmo"]]` advanced).
#' @keywords internal
.stepEvent <- function(sim, recoverMode, allObjNames, thisSpadesCallRandomStr,
                       debug, notOlderThan, events = NULL, eventsBeforeAfter = NULL, ...) {
  ## RecoverMode -- snapshot state before the event (was "Step 4" inline in the loop)
  if (recoverMode > 0)
    sim@.xData[["._rmo"]] <- recoverModePre(sim, sim@.xData[["._rmo"]], allObjNames,
                                            recoverMode,
                                            thisSpadesCallRandomStr = thisSpadesCallRandomStr)

  sim <- doEvent(sim, debug = debug, notOlderThan = notOlderThan,
                 events = events, eventsBeforeAfter = eventsBeforeAfter, ...)  # process the next event

  ## RecoverMode -- record events added during the event (was "Step 5" inline in the loop)
  if (recoverMode > 0)
    sim@.xData[["._rmo"]] <- recoverModePost(sim, sim@.xData[["._rmo"]], recoverMode)

  sim
}

#' @keywords internal
#' @importFrom cli cli_code cli_text col_magenta
# `unit`: length-2 character vector giving the singular and plural noun used in the
#   recovery message (default `c("event", "events")`; `simInit` passes
#   `c(".inputObjects", ".inputObjects")`).
# `restartFn`: character string naming the function the user should call to recover
#   (default `"restartSpades"`; `simInit` passes `"restartSimInit"`).
recoverModeOnExit <- function(sim, rmo, recoverMode, unit = c("event", "events"),
                              restartFn = "restartSpades") {
  sim@.xData$.recoverableObjs <- rmo$recoverableObjs
  sim@.xData$.recoverableModObjs <- rmo$recoverableModObjs
  recoverableObjsSize <- sum(unlist(objSize(rmo$recoverableObjs)))
  class(recoverableObjsSize) <- "object_size"
  rmo$postEvents <- sim@events
  rmo$addedEvents <- append(list(setdiff(rmo$postEvents, rmo$preEvents)), rmo$addedEvents)
  sim@.xData$.addedEvents <- rmo$addedEvents
  sim@.xData$._randomSeed <- rmo$randomSeed
  message(cli::col_magenta(paste0("Setting options('spades.recoveryMode' = ",recoverMode,") used ",
                                  format(rmo$recoverModeTiming, units = "auto", digits = 3),
                                  " and ", format(recoverableObjsSize, units = "auto"))))
  recmod <- as.integer(recoverMode)
  message(cli::cli_text(cli::col_magenta(
    paste(
      "The initial state of the last ", recmod,
      singularPlural(unit, v = recmod),
      isAre(v = recmod)," cached and saved",
      "in the {.var simList} located at {.code savedSimEnv()$.sim} as",
      "{.code sim$.recoverableObjs} with the most recent ", unit[[1]], " as the first element in the list,",
      "second most recent ", unit[[1]], " as the second element, etc.",
      "The objects contained in each of those are only the objects that may have",
      "changed, according to the metadata for each module.\n",
      paste0("To recover, use: {.code ", restartFn, "()}")
    )
  )))
  return(sim)
}

#' @keywords internal
messageInterrupt1 <- function(recoverMode, call = "spades") {
  message(
    cli::col_magenta(
      "Because of an interrupted ", call, " call, the sim object ",
      c("at the time of interruption ",
        "at the start of the interrupted event ")[(recoverMode > 0) + 1],
      "was saved in"
    ), "\n",
    cli::col_blue("SpaDES.core:::savedSimEnv()$.sim"), "\n",
    cli::col_magenta("It will be deleted on next call to spades().")
  )
}

setupDebugger <- function(debug = getOption("spades.debug")) {
  if (!missing(debug)) {
    if (!isFALSE(debug)) {
      if (is.list(debug)) {
        needInstall("logging",
                    messageStart = "debug cannot be a list unless logging package is installed: ")

        logging::logReset()
        if (is.null(names(debug))) stop("debug must be a named list if it is a list. See ?spades")
        hasConsole <- grepl("console", names(debug))
        if (any(hasConsole)) {
          if (!is.list(debug$console)) stop("debug has an element named 'console', which is not a list.",
                                            "Try 'debug = list(console = list())'")
          consoleLevel <- if (!is.null(debug$console$level)) {
            debug$console$level
          } else {
            "INFO"
          }
          if (!any(grepl("20|INFO", consoleLevel))) {
            if (!"basic.stdout" %in% names(logging::getLogger()[["handlers"]])) {
              #basicConfig()
              logging::addHandler(logging::writeToConsole, level = consoleLevel#,
                                  #formatter = spadesDefaultFormatter
              )
            }
            logging::setLevel(consoleLevel, logging::getHandler(logging::writeToConsole))
            #setLevel(consoleLevel, getHandler('basic.stdout'))
          }

        }
        hasFile <- grepl("file", names(debug))
        if (any(hasFile)) {
          fileLevel <- if (!is.null(debug$file$level)) {
            debug$file$level
          } else {
            "INFO"
          }
          if (!"writeToFile" %in% names(logging::getLogger()[["handlers"]])) {
            if (is.null(debug$file$file))
              debug$file$file <- "log.txt"
            logging::addHandler(logging::writeToFile, file = debug$file$file, level = fileLevel)
          }
          logging::setLevel(fileLevel, logging::getHandler(logging::writeToFile))
          cat(file = debug$file$file, "##################################\n",
              append = !isFALSE(debug$file$append)) # default append it TRUE
        }
        # with(getLogger(), names(handlers))

        hasDebug <- grepl("debug", names(debug))
        if (any(hasDebug)) {
          debug <- debug$debug
        } else {
          debug <- 1
        }


      } else {
        stop("debug cannot be a list unless logging package is installed: ",
             "install.packages('logging')")
      }
    }
  }
  debug
}

spadesDefaultFormatter <- function(record) {
  text <- paste(record$timestamp, paste(record$levelname, record$logger,
                                        gsub("\n$", "", record$msg), sep = ":"), sep = "")
}

#' @importFrom reproducible Filenames
clearFileBackedObjs <- function(recoverableObjs, recoverMode) {
  if (isTRUE(recoverMode > 0)) {
    if (length(recoverableObjs) >= as.numeric(recoverMode)) {
      toClear <- recoverableObjs[[as.numeric(recoverMode)]]
      if (length(toClear)) {
        out <- lapply(toClear, function(x) {
          if (inherits(x, "Raster")) {
            Filenames(x)
          }
        })
        files <- unname(unlist(out))
        files <- files[nzchar(files)]
        if (length(files) != 0 ) {
          unlink(files)
          dirs <- unique(dirname(files))
          filesLeft <- dir(dirs, full.names = TRUE)
          if (length(filesLeft) == 0 || all(grepl("cache", filesLeft))) {
            unlink(dirs, recursive = TRUE)
          }
        }
      }
    }
  }
  return(invisible())
}

resolveFutureNow <- function(sim, cause = "") {
  futureRunning <- sim@events[[1]]
  futureRunning[1:4] <- as.list(strsplit(names(sim$.simFuture)[1], split = "_")[[1]])
  futureRunning[["eventTime"]] <- as.numeric(futureRunning[["eventTime"]])
  futureRunning[["eventPriority"]] <- as.numeric(futureRunning[["eventPriority"]])
  futureRunningSimTU <- futureRunning
  setDT(futureRunningSimTU)
  setDT(futureRunning)
  spacing <- paste(rep(" ", sim[["._spadesDebugWidth"]][1] + 1), collapse = "")

  outMess <- debugMessTRUE(sim, events = futureRunningSimTU)

  # # If it had no outputs, then skip -- wait -- comment out for now ... the "events" stuff; but that may be unnecessary
  #   because of the runScheduleEventsOnly, which "should" have found all the events.
  # if (length(sim$.simFuture[[1]]$thisModOutputs$objects)) {
  tmpSim <- future::value(sim$.simFuture[[1]][[1]])
  tmpSim <- .unwrap(tmpSim)
  simMetadata <- sim$.simFuture[[1]][[2]]

  # objects
  list2env(mget(simMetadata$objects, envir = envir(tmpSim)), envir = envir(sim))
  # }
  message(cli::col_magenta(paste0(" Resolved: ", outMess)))
  message(cli::col_magenta("   ", spacing, "because", cause))
  allCols <- c("eventTime", "moduleName", "eventTime", "eventPriority")
  # events
  evntsFut <- events(tmpSim, unit = "seconds")
  compltd <- completed(sim, unit = "seconds")[, 1:4]
  evntsNormal <- rbindlist(list(compltd, current(sim, unit = "seconds"), events(sim, unit = "seconds")))
  newEvents <- evntsFut[!evntsNormal, on = allCols]

  if (NROW(newEvents)) {
    warning("Seeing this message means that the runScheduleEventsOnly did not find all events; ",
            "please use `switch` and `scheduleEvent` inside the doEvent.", currentModule(tmpSim),
            " function")
    newEvents <- lapply(seq_len(NROW(newEvents)), function(x) as.list(newEvents[x]))
    slot(sim, "events", check = FALSE) <- append(sim@events, newEvents)
    ord <- order(unlist(lapply(sim@events, function(x) x$eventTime)),
                 unlist(lapply(sim@events, function(x) x$eventPriority)))
    slot(sim, "events") <- sim@events[ord]
  }
  sim$.simFuture <- sim$.simFuture[-1]

  sim
}

getFutureNeeds <- function(deps, curModName) {
  #browser(expr = curModName == "fireSpread")
  out <- list()
  mods <- names(deps)
  if (isTRUE(curModName %in% mods)) {
    moduleNamesNotThisOne <- mods[!mods %in% curModName]
    out$thisMod <- curModName
    allOtherModNames <- deps[names(deps) != curModName]
    out$anyModInputs <- na.omit(unique(unlist(lapply(
      deps, # can be a different event, don't exclude self
      function(modu)
        modu@inputObjects$objectName
    ))))
    out$thisModsInputs <- na.omit(unique(unlist(lapply(
      deps[curModName], # can be a different event, don't exclude self
      function(modu)
        modu@inputObjects$objectName
    ))))
    out$thisModOutputs <- na.omit(unique(unlist(lapply(
      deps[curModName],
      function(modu)
        modu@outputObjects$objectName
    ))))
    out$anyModOutputs <- lapply(
      deps,
      function(modu)
        modu@outputObjects$objectName
    )
    out$anyModInputs <- lapply(
      deps,
      function(modu)
        modu@inputObjects$objectName
    )
    out$dontAllowModules <- unlist(lapply(out$anyModInputs, function(x) any(x %in% out$thisModOutputs)))
  }
  out
}

.runEventFuture <- function(sim, cacheIt, debug, moduleCall, fnEnv, cur, notOlderThan,
                            showSimilar = showSimilar, .pkgEnv, envir, futureNeeds) {
  spacing <- paste(rep(" ", sim[["._spadesDebugWidth"]][1]), collapse = "")
  message(cli::col_magenta(spacing, "-- Spawning in a future"))
  sim$.futureEventsSkipped <- sim$.futureEventsSkipped + 1
  modFnEnv <- sim[[dotMods]][[cur[["moduleName"]]]]
  objsToGet <- grep("^\\._", ls(envir = modFnEnv, all.names = TRUE), value = TRUE, invert = TRUE)
  modObjs <- mget(objsToGet, envir = modFnEnv)
  pkgs <- getFromNamespace("extractPkgName", "Require")(unlist(sim@depends@dependencies[[cur[["moduleName"]]]]@reqdPkgs))
  list2env(modObjs, envir = envir)
  objsKepts <- na.omit(inputObjects(sim, module = currentModule(sim))[["objectName"]])
  globs <- list(sim = .wrap(sim[objsKepts]), cacheIt, debug, moduleCall, fnEnv, cur,
                notOlderThan, showSimilar, .pkgEnv)# names(modObjs))
  names(globs) <- c("sim", "cacheIt", "debug", "moduleCall", "fnEnv", "cur", "notOlderThan",
                    "showSimilar", ".pkgEnv") #names(modObjs))

  # When a name begins with a number, touchy to access it. Here reverse 1st 2 so character is first
  futureListLabel <- paste(unlist(cur), collapse = "_")
  sim$.simFuture[[futureListLabel]] <-
    list(sim = future::future(
      getFromNamespace(".runForFutureWrapper", "SpaDES.core")(sim,
                                                              cacheIt = cacheIt,
                                                              debug = debug,
                                                              moduleCall = moduleCall,
                                                              fnEnv = fnEnv,
                                                              cur = cur,
                                                              notOlderThan = notOlderThan,
                                                              showSimilar = showSimilar,
                                                              .pkgEnv = .pkgEnv),
      globals = globs,
      packages = unique(c("SpaDES.core", pkgs)),
      # envir = envir,
      seed = TRUE),
      thisModOutputs = list(
        moduleName = cur[["moduleName"]],
        objects = futureNeeds$thisModOutputs,
        dontAllowModules = names(futureNeeds$dontAllowModules)[futureNeeds$dontAllowModules]
      )
    )
  sim
}

.runForFutureWrapper <- function(sim, ...) {
  sim <- .unwrap(sim)
  sim <- .runEvent(sim, ...)
  .wrap(sim)
}

modNameInFuture <- function(simFuture) {
  gsub("^.+\\_(.+)\\_.+\\_.+", "\\1", names(simFuture))
}

isListedEvent <- function(eventQueue, eventsToDo) {
  foundEventToDo <- FALSE
  i <- 1
  if (!is.null(eventsToDo)) {
    while (isFALSE(foundEventToDo)) {
      if (length(eventQueue) < i) { # check for
        # slot(sim, "current", check = FALSE) <- list() # same as no events left
        foundEventToDo <- NA
      } else {
        eventsToDoThisMod <- if (is.list(eventsToDo))
          eventsToDo[[eventQueue[[i]]$moduleName]]
        else
          eventsToDo
        if (is.null(eventsToDoThisMod)) {
          foundEventToDo <- TRUE
        } else if (eventQueue[[i]]$eventType %in% eventsToDoThisMod) {
          foundEventToDo <- TRUE
        } else {
          i <- i + 1
        }
      }
    }
  } else {
    foundEventToDo <- TRUE
  }
  if (is.na(foundEventToDo)) i <- 0L
  i
}

#' @importFrom cli col_green
debugMessage <- function(debug, sim, cur, fnEnv, curModuleName) {
  if (!inherits(debug, "list") && !is.character(debug)) debug <- list(debug)
  if ( !(any(debug %in% FALSE) || any(debug %in% 0))) {
    if (!any(vapply(debug, function(x) if (is.numeric(x)) x %in% 1:2 else isTRUE(x), FUN.VALUE = logical(1))))
      debug <- append(list(1L), debug)
    for (i in seq_along(debug)) {
      if (isTRUE(debug[[i]]) || identical(debug[[i]], "current") || identical(debug[[i]], "step")) {
        if (length(cur) > 0) {
          if (debug[[i]] == "step") {
            if (interactive())
              readline("Press any key to continue...")
          }
          outMess <- debugMessTRUE(sim)
        }
      } else if (isTRUE(if (is.numeric(debug[[i]])) debug[[i]] %in% 1 else isTRUE(debug[[i]]))) {
        totalDiff <- difftime(Sys.time(), sim@.xData$._startClockTime - sim$._simInitElapsedTime)

        outMess <- paste0("total elpsd: ", format(totalDiff, digits = 2, unit = "auto"),
                          " | ", paste(format(unname(current(sim)), digits = 4), collapse = " "))
      } else if (isTRUE(if (is.numeric(debug[[i]])) debug[[i]] %in% 2 else isTRUE(debug[[i]]))) {
        compareTime <- if (is.null(attr(sim, "completedCounter")) ||
                           attr(sim, "completedCounter") == 1) {
          sim@.xData$._startClockTime
        } else {
          .POSIXct(sim@completed[[as.character(attr(sim, "completedCounter") - 1)]][[._txtClockTime]])
        }
        outMess <- paste0("elpsd: ", format(Sys.time() - compareTime, digits = 2),
                          " | ", paste(format(unname(current(sim)), digits = 4), collapse = " "))
      } else {
        if (is.call(debug[[i]])) {# || is(debug[[i]], "if") || is(debug[[i]], "{")) {
          outMess <- try(eval(debug[[i]]))
        } else if (identical(debug[[i]], "simList")) {
          outMess <- try(capture.output(sim))
        } else if (isTRUE(grepl(debug[[i]], pattern = "\\(")) && !cli::ansi_has_any(debug[i])) {
          outMess <- try(eval(parse(text = debug[[i]])))
        } else if (isTRUE(any(debug[[i]] %in% unlist(cur[c("moduleName", "eventType")])))) {
          outMess <- NULL
          if (is.environment(fnEnv)) {
            if (all(debug[[i]] %in% unlist(cur[c("moduleName", "eventType")]))) {
              debugonce(get(paste0("doEvent.", curModuleName), envir = fnEnv))
              on.exit(get(paste0("doEvent.", curModuleName), envir = fnEnv))
            }
          }
        } else if (!any(debug[[i]] %in% c("browser"))) { # any other
          if (!is.function(debug[[i]])) {
            outMess <- tryCatch(do.call(debug[[i]], list(sim)), silent = TRUE,
                                error = function(e) NULL)
          } else  {
            outMess <- try(debug[[i]](sim))
          }
        } else {
          outMess <- NULL
        }
      }
      if (is.data.frame(outMess)) {
        reproducible::messageDF(outMess, colour = "green", colnames = FALSE)
      } else {
        w <- getOption("width")
        suppress <- lapply(outMess, function(x)
          message(cli::col_green(substring(x, first = 1, last = w - 30))))
      }
    }
  }
}

updateParamSlotInAllModules <- function(paramsList, newParamValues, paramSlot,
                                        needClass, needValuesMess) {
  if (!inherits(newParamValues, needClass) && !is.na(newParamValues)) {
    if (missing(needValuesMess))
      needValuesMess <- ""
    stop(newParamValues, " must be class '", needClass, "'. It must be ", needValuesMess)
  }
  paramsLocal <- paramsList
  whNonHiddenModules <- !grepl(names(paramsList), pattern = "\\.")
  paramsList[whNonHiddenModules] <- lapply(paramsList[whNonHiddenModules], function(x) {
    x[[paramSlot]] <- newParamValues
    x
  })
  paramsList
}

loggingMessagePrefixLength <- 15

# Is a captured message a cli progress-bar tick?
#
# Progress bars (e.g. from archive::archive_extract() or pak) are routed through
# message() by cli::start_app(output = "message"), so they reach our
# withCallingHandlers() message handler. We must recognise them to throttle,
# rather than prepend a Date-Time-Module-Event prefix to every animation frame.
# There are several emission styles:
#
# 1. Dynamic terminals: each tick carries a carriage return (\r) or a
#    cursor-movement/erase CSI sequence (\x1b[...[A-HJ-KST], or \x1b[?...[hl]
#    cursor show/hide). Colour/SGR codes end in 'm' and are excluded so coloured
#    regular messages are not mistaken for ticks.
#
# 2. *C-level* progress bar (e.g. archive::archive_extract()): the bar lives in
#    compiled libarchive code, so cli_progress_num() stays 0. Match the Braille
#    spinner family (U+2800-U+28FF) anywhere in the frame -- not anchored to "^",
#    since under nested handlers the spinner arrives after a prefixed
#    Date-Time-Module-Event stamp. Checked before the "cliMessage" test because on
#    Windows these frames lack that class. Matched on raw UTF-8 bytes
#    (useBytes = TRUE) for locale/Encoding immunity.
# 3. The blank frame that closes such a bar: an empty message arriving while a
#    progress bar is already in progress. Treated as a tick so the empty-frame
#    handling muffles it instead of printing a bare, prefixed, empty line.
# 4. *R-level* cli progress bar (e.g. pak): a "cliMessage" while cli reports at
#    least one active progress bar via cli_progress_num(). cli alerts are also
#    "cliMessage" but report zero active bars, so they are not throttled. (A plain
#    base message() with no Braille glyph and no active bar is never a tick.)
.isCliProgressTick <- function(m, msg) {
  if (isTRUE(grepl("\r|\x1b\\[[0-9;]*[A-HJ-KST]|\x1b\\[\\?[0-9;]+[hl]", msg, perl = TRUE)))
    return(TRUE)
  clean <- trimws(cli::ansi_strip(msg))
  # Braille spinner anywhere (see note 2): unanchored so prefixed frames match;
  # raw-byte match (U+2800-U+28FF) for locale immunity.
  if (isTRUE(grepl("\xe2[\xa0-\xa3]", clean, useBytes = TRUE)))
    return(TRUE)
  # Blank frame that closes a bar already in progress.
  if (!nzchar(clean) && isTRUE(.pkgEnv$.inProgressBar))
    return(TRUE)
  # R-level cli progress bar (e.g. pak): cliMessage while a bar is active.
  inherits(m, "cliMessage") &&
    isTRUE(tryCatch(cli::cli_progress_num() >= 1L, error = function(e) FALSE))
}

# Emit one progress-bar frame and muffle the original. The frame's own carriage
# return is the signal: cli only emits `\r`-framed ticks when the terminal is
# dynamic, so a `\r` means overwrite the (prefixed) line in place; without one
# (non-dynamic sink, where a line can't be overwritten) throttle to one line per
# `spades.progressInterval`. Used by both the simInit and spades handlers.
.handleProgressTick <- function(m, msg, prefix = NULL) {
  if (!.isCliProgressTick(m, msg)) return(FALSE)
  clean <- trimws(cli::ansi_strip(msg))
  if (nzchar(clean)) {
    line <- if (is.null(prefix)) loggingMessage(clean) else loggingMessage(clean, prefix = prefix)
    now <- Sys.time()
    if (grepl("\r", msg, fixed = TRUE)) {
      cat("\r", cli::ansi_strtrim(line, cli::console_width()), "\033[K", sep = "", file = stderr())
      .pkgEnv$.progressInPlace <- TRUE
      .pkgEnv$.inProgressBar <- TRUE
      # A dynamic frame opens the bar too; without this, the first non-dynamic frame
      # that follows one (a Drive download inside an event, 2026-09-12) reached the
      # throttle with `.progressLastShown` NULL: "argument is of length zero".
      .pkgEnv$.progressLastShown <- now
    } else {
      if (!isTRUE(.pkgEnv$.inProgressBar)) {
        .pkgEnv$.inProgressBar <- TRUE
        .pkgEnv$.progressLastShown <- now
        message(line)
      } else if (is.null(.pkgEnv$.progressLastShown) ||
                 as.numeric(now - .pkgEnv$.progressLastShown) >=
                 getOption("spades.progressInterval", 2)) {
        message(line)
        .pkgEnv$.progressLastShown <- now
      }
    }
  }
  tryCatch(invokeRestart("muffleMessage"), error = function(e) NULL)
  TRUE
}

# Close an in-place progress line (one newline) before a normal message prints.
.endProgressTick <- function() {
  if (isTRUE(.pkgEnv$.progressInPlace)) {
    cat("\n", file = stderr())
    .pkgEnv$.progressInPlace <- FALSE
  }
  .pkgEnv$.inProgressBar <- FALSE
}

loggingMessage <- function(mess, suffix = NULL, prefix = NULL) {
  if (!isTRUE(any(grepl(.message$NoPrefix, mess)))) {
    st <- Sys.time()
    stForm1 <- "%h%d"
    stForm2 <- paste(stForm1, "%H:%M:%S")
    numCharsMax <- max(0, getOption("spades.messagingNumCharsModule", 21) - loggingMessagePrefixLength)
    middleFix <- ""
    noNew <- FALSE
    if (numCharsMax > 0) {
      # innermost simList `sim` on the stack; a `sim` that is not a simList (e.g. a module
      #   helper's local variable) is skipped. Not named `sim` so this frame is not found.
      simFound <- NULL
      for (fr in rev(sys.frames())) {
        s <- get0("sim", envir = fr, inherits = FALSE)
        if (inherits(s, "simList")) {
          simFound <- s
          break
        }
      }

      if (!is.null(simFound)) {
        # If this is a nested spades call, will have time already at start
        if (startsWith(mess, strftime(st, format = "%h%d"))) {
          noNew <- TRUE
        } else {
          middleFix <- paste(simFound[[._txtSimNesting]], collapse = "/")
        }
      }
    }
    prependTime <- strftime(st, format = stForm2)

    # need to remove final \n, but strsplit on any internal \n
    slashN <- gregexpr("\n", mess)[[1]]
    if (isTRUE(slashN[1] > 0)) {
      # Eliot -- I tried various ways of doing this ... they are similar execution time; this is simplest
      len <- length(slashN)
      mess <- gsub(pattern = "\\n$", replacement = "", mess)
      if (len > 1) {
        mess <- strsplit(mess, "\n")[[1]]
        mess[-len] <- paste0(mess[-len], "\n")
        len2 <- length(mess)
        mess[len2] <- gsub(pattern = "\\n$", replacement = "", mess[len2])
      }
    }

    # Prepend the middle
    if (isTRUE(any(grepl("\b", mess)))) {
      # noNew <- TRUE
      # Done here, not in the callers, so the simInit and spades message handlers cannot differ:
      #   the continuation marker `\b` (reproducible's "done! took: ...") stays first, and the
      #   `\b` characters and the spaces after them become one space
      mess <- gsub("\b *", " ", mess)
      mess[1] <- paste0("\b", mess[1])
      mess <- gsub(" {2,100}", " ", mess) # get rid of multi-space -- but only if \b because could be indent
    } else {
      messPoss <- paste0(middleFix, " ", mess)
      if (!isTRUE(noNew)) {
        # Prepend the time
        mess <- paste0(prependTime, " ", messPoss)

      }
    }
  } else {
    mess <- gsub(.message$NoPrefix, "", mess)
  }

  mess
}

#' Alternative way to define events in SpaDES.core
#'
#' There are two ways to define what occurs during an event: defining a function
#' called `doEvent.moduleName`, where `moduleName` is the actual module name.
#' This approach is the original approach used in SpaDES.core, and it must have an
#' explicit `switch` statement branching on `eventType`.
#' The newer approach (still experimental) uses `defineEvent()`.
#' Instead of creating, `doEvent.moduleName()`, it creates one function
#' for each event, each with the name `doEvent.moduleName.eventName`.
#' This may be a little bit cleaner, but both with still work.
#'
#' @param sim A `simList`
#' @param eventName Character string of the desired event name to define. Default is "init"
#' @param moduleName Character string of the name of the module. If this function is
#'    used within a module, then it will try to find the module name.
#' @param code An expression that defines the code to execute during the event. This will
#'    be captured, and pasted into a new function (`doEvent.moduleName.eventName`),
#'    remaining unevaluated until that new function is called.
#' @param envir An optional environment specifying where to put the resulting
#'     function. The default is the `parent.frame()`, i.e. the calling environment,
#'     which for an interactive user is the global environment. Placing the function
#'     directly in the module environment (`sim[[dotMods]][[moduleName]]`) is not yet
#'     implemented; it requires `defineEvent()` to be integrated into the module
#'     parsing steps. Until then, `defineEvent()` is intended for standalone use.
#'
#' @return Invisibly, the `simList` supplied as `sim`. Called for its side effect of
#'   creating the event function `doEvent.<moduleName>.<eventName>` in `envir` and
#'   recording its digest in the `simList`.
#'
#' @export
#' @seealso [defineModule()], [simInit()], [scheduleEvent()]
#' @examples
#' sim <- simInit()
#'
#' # these put the functions in the parent.frame() which is .GlobalEnv for an interactive user
#' defineEvent(sim, "init", moduleName = "thisTestModule", code = {
#'   sim <- Init(sim) # initialize
#'   # Now schedule some different event for "current time", i.e., will
#'   #   be put in the event queue to run *after* this current event is finished
#'   sim <- scheduleEvent(sim, time(sim), "thisTestModule", "grow")
#' }, envir = envir(sim))
#'
#' defineEvent(sim, "grow", moduleName = "thisTestModule", code = {
#'   sim <- grow(sim) # grow
#'   # Now schedule this same event for "current time plus 1", i.e., a "loop"
#'   sim <- scheduleEvent(sim, time(sim) + 1, "thisTestModule", "grow") # for "time plus 1"
#' })
#'
#' Init <- function(sim) {
#'   sim$messageToWorld <- "Now the sim has an object in it that can be accessed"
#'   sim$size <- 1 # initializes the size object --> this can be anything, Raster, list, whatever
#'   message(sim$messageToWorld)
#'   return(sim)   # returns all the things you added to sim as they are in the simList
#' }
#'
#' grow <- function(sim) {
#'   sim$size <- sim$size + 1 # increments the size
#'   message(sim$size)
#'   return(sim)
#' }
#'
#' # schedule that first "init" event
#' sim <- scheduleEvent(sim, 0, "thisTestModule", "init")
#' # Look at event queue
#' events(sim) # shows the "init" we just added
#' \donttest{
#'   # this is skipped when running in automated tests; it is fine in interactive use
#'   out <- spades(sim)
#' }
#'
defineEvent <- function(sim, eventName = "init", code, moduleName = NULL,
                        envir = parent.frame()) {
  code <- substitute(code)
  if (is.null(moduleName))
    moduleName <- currentModule(sim)

  ## TODO: placing the event function in `sim[[dotMods]][[moduleName]]` is not
  ##   implemented yet -- it needs `defineEvent()` woven into `.parseModule()` and
  ##   the rest of the `.parse*` family, which is where the module environment is
  ##   actually available. Until then this is standalone-only: the function is
  ##   always assigned into `envir` (`parent.frame()` by default) and always
  ##   recorded in the registry below, so the event loop can find it.

  eventFnName <-  makeEventFn(moduleName, eventName)
  fn <- defineEventFnMaker(substitute(code), eventFnName)
  # fn <- paste0("
  #   fn <- function(sim, eventTime, eventType, priority) {
  #   ",
  #        paste(format(substitute(code)), collapse = "\n")
  #   ,"
  #   return(sim)
  #   }
  # ")

  parsedFn <- parse(text = fn)
  if (is.null(sim@.xData[[eventFnElementEnvir()]])) {
    sim@.xData[[eventFnElementEnvir()]] <- new.env(parent = asNamespace("SpaDES.core"))
  }
  sim@.xData[[eventFnElementEnvir()]][[eventFnName]] <- list(envir = envir,
                                                             digest = .robustDigest(parsedFn))

  assign(eventFnName, eval(parsedFn, envir = new.env(parent = asNamespace("SpaDES.core"))),
         envir = envir)
  # assign(eventFnName, eval(parsedFn, envir = new.env(parent = asNamespace("SpaDES.core"))),
  #        envir = envir)
  theEvalEnvir <- environment(get(eventFnName, envir = envir))
  rm(list = ls(theEvalEnvir), envir = theEvalEnvir)
  return(invisible(sim))
}

makeEventFn <- function(curModuleName, eventType) {
  paste("doEvent", curModuleName, eventType, sep = ".")
}

eventFnElement <- function() ".eventFnDigest"
eventFnElementEnvir <- function() ".eventFnEnvir"

moduleNameStripped <- function(modName, numCharsMax) {
  if (!is.null(modName)) {
    nchr <- nchar(modName)
    tooManyVowels <- nchr - numCharsMax
    numConsonnants <- nchar(gsub("[AEIOUaeiou]", "", modName))
    tooFewVowels <- if (numConsonnants >= numCharsMax) 0 else min(tooManyVowels, numCharsMax - numConsonnants)
    modName8Chars <-
      paste0(substr(gsub(paste0("(?<=\\S)[AEIOUaeiou]{",
                                tooFewVowels,",",tooManyVowels,"}"), "",
                         modName, perl = TRUE), 1, numCharsMax))
    nchr <- nchar(modName8Chars)
    if (nchr < numCharsMax) {
      modName8Chars <- paste0(modName8Chars,
                              paste(collapse = "", rep(" ", numCharsMax - nchr)))
    }
    modName <- modName8Chars
  } else {
    modName <- ""
  }
  modName
}

debugMessTRUE <- function(sim, events) {
  if (missing(events))
    events <- current(sim)
  evnts1 <- data.frame(events)
  widths <- unname(unlist(lapply(format(evnts1), nchar)))
  if (is.null(sim[["._spadesDebugWidth"]]))
    sim[["._spadesDebugWidth"]] <- spadesDebugWidthDefault

  sim[["._spadesDebugWidth"]] <- pmax(widths, sim[["._spadesDebugWidth"]], na.rm = TRUE)
  evnts1[1L, ] <- sprintf(paste0("%-", sim[["._spadesDebugWidth"]],"s"), evnts1)
  evnts1[1L, 1L] <- sprintf(paste0("%.4", "g"), as.numeric(evnts1[1L, 1L]))
  evnts1[1L, 1L] <- sprintf(paste0("%-", sim[["._spadesDebugWidth"]][1L], "s"), evnts1[1L, 1L])
  if (isTRUE(.pkgEnv[[".spadesDebugFirst"]])) {
    evnts2 <- evnts1
    evnts2[1L:2L, ] <- rbind(sprintf(paste0("%-",sim[["._spadesDebugWidth"]], "s"), names(evnts2)),
                             sprintf(paste0("%-",sim[["._spadesDebugWidth"]], "s"), evnts2))

    outMess <- paste(unname(evnts2[1, ]), collapse = ' ')
    outMess <- c(outMess, paste(unname(evnts2[2, ]), collapse = ' '))
    # write.table(evnts2, quote = FALSE, row.names = FALSE, col.names = FALSE)
    .pkgEnv[[".spadesDebugFirst"]] <- FALSE
  } else {
    colnames(evnts1) <- NULL
    # write.table(evnts1, quote = FALSE, row.names = FALSE)
    outMess <- paste(unname(evnts1), collapse = ' ')
  }
  outMess
}

runScheduleEventsOnly <- function(sim, fn, env, wh = c("switch", "scheduleEvent"), currnt) {
  if (missing(currnt)) {
    currnt <- unlist(current(sim))
    currnt[["eventTime"]] <- as.numeric(currnt[["eventTime"]])
  }

  if (missing(fn)) {
    fn <- parse(text = deparse(sim[[dotMods]][[currnt[["moduleName"]]]][[paste0("doEvent.", currnt[["moduleName"]])]]))[[1]]
    env <- environment(sim[[dotMods]][[currnt[["moduleName"]]]][[paste0("doEvent.", currnt[["moduleName"]])]])
  }
  num <- grep(wh[1], fn)
  if (wh[1] != "scheduleEvent") {
    if (num == 1) {
      num <- which(names(fn) %in% currnt[["eventType"]])
      wh <- wh[-1]
    }
    sim <- runScheduleEventsOnly(sim = sim, fn = fn[[num]], env = env, wh = wh, currnt = currnt)
  } else {
    env2 <- new.env(parent = env)
    env2$sim <- sim
    for (i in num) {
      sim <- eval(fn[[i]], envir = env2)
    }
  }
  sim
}

## paramsDontCacheOn (helpers.R): don't change Caching based on .useCache etc. -
## e.g., add "init" to .inputObjects vector shouldn't recalculate

appendCompleted <- function(sim, cur) {

  cur[[._txtClockTime]] <- Sys.time() # adds between 1 and 3 microseconds, per event b/c R won't let us use .Internal(Sys.time())

  last <- attr(sim, "completedCounter")
  isLastWrong <- length(sim@completed) != last
  if (isTRUE(isLastWrong)) {
    last <- attr(sim, "completedCounter") <- NULL
  }
  if (is.null(last)) {
    prevTime <- cur[[._txtClockTime]]
  } else {
    prevTime <- sim@completed[[as.character(last)]][[._txtClockTime]]
  }
  cur[[._txtPrevEventTimeFinish]] <- prevTime

  if (!is.null(attr(sim, "completedCounter"))) { # use attr(sim, "completedCounter")
    #instead of sim@.xData because collisions with parallel sims from same sim object

    # next section replaces sim@completed <- append(sim@completed, list(cur)),
    # which gets slower with size of sim@completed
    # sim@completed <- append(sim@completed, list(cur))
    #   following does not: it is more or less O(1). Algorithm from: https://stackoverflow.com/questions/17046336/here-we-go-again-append-an-element-to-a-list-in-r?lq=1
    #   it basically increases size of list by *2 every time it fills up

    # increase length of list by doubling as it grows
    # if(attr(sim, "completedCounter")==attr(sim, "completedSize")) {
    #   lenCompl <- length(sim@completed)
    #   if (lenCompl > .pkgEnv[["spades.nCompleted"]]) { # we are above desired
    #     if (attr(sim, "completedCounter") >= lenCompl ) { # We can now cull earlier ones
    #       keepFrom <- lenCompl - .pkgEnv[["spades.nCompleted"]]
    #       sim@completed <- sim@completed[keepFrom:lenCompl] # keep 10000 of them, from lenCompl - nCompleted to current
    #       attr(sim, "completedSize") <- length(sim@completed)
    #       attr(sim, "completedCounter") <- attr(sim, "completedSize")
    #     }
    #   }
    #   attr(sim, "completedSize") <- attr(sim, "completedSize") * 2
    #   #length(sim@completed) <- attr(sim, "completedSize")
    # }

    # faster to use assign
    attr(sim, "completedCounter") <- attr(sim, "completedCounter") + 1
    assign(as.character(attr(sim, "completedCounter")), value = cur, envir = sim@completed)
    #sim@completed[[as.character(attr(sim, "completedCounter"))]] <- cur
  } else {
    # This chunk only occurs during the first event of a `spades` call
    if (!isFALSE(sim@.xData$._ranInitDuringSimInit)) {
      cc <- NROW(sim@completed) + 1
      cs <- cc * 2
    } else {
      cc <- 1
      cs <- 2
    }
    attr(sim, "completedCounter") <- cc
    attr(sim, "completedSize") <- cs
    sim@completed[[as.character(cc)]] <- cur
  }
  sim
}


appendEvents <- function(sim, eventTime, eventType, moduleName, eventPriority) {
  if (!is.na(eventTime)) {
    if (eventTime < 0) {
      stop("You have tried to schedule an event with negative time. You cannot do this. ",
           " Reschedule event (", eventType," event in ", moduleName, " module) with positive time.")
    }
    eventTimeInSeconds <- calculateEventTimeInSeconds(sim, eventTime, moduleName)
    attr(eventTimeInSeconds, "unit") <- "second"

    if (eventTimeInSeconds < sim@simtimes$start)
      stop("You have tried to schedule an event before start(sim). You cannot do this.",
           " Reschedule event (", eventType," event in ", moduleName, " module) at or after start(sim).")

    newEventList <- list(list(
      eventTime = eventTimeInSeconds,
      moduleName = moduleName,
      eventType = eventType,
      eventPriority = eventPriority
    ))
    numEvents <- length(sim@events)

    # put new event into event queue
    if (numEvents == 0L) {
      slot(sim, "events", check = FALSE) <- newEventList
    } else {
      slot(sim, "events", check = FALSE) <- append(sim@events, newEventList)
      needSort <- TRUE
      if (eventTimeInSeconds > sim@events[[numEvents]][[1]]) {
        needSort <- FALSE
      } else if (eventTimeInSeconds == sim@events[[numEvents]][[1]] &&
                 eventPriority >= sim@events[[numEvents]][[4]]) {
        needSort <- FALSE
      }
      if (needSort) {
        ord <- order(unlist(lapply(sim@events, function(x) x$eventTime)),
                     unlist(lapply(sim@events, function(x) x$eventPriority)))
        slot(sim, "events") <- sim@events[ord]
      }
    }
  }
  sim
}

defineEventFnMaker <- function(code, eventFnName) {
  codeAsTxt <- format(code)
  if (identical(codeAsTxt[1], "{"))
    codeAsTxt <- codeAsTxt[-1]
  if (identical(codeAsTxt[length(codeAsTxt)], "}"))
    codeAsTxt <- codeAsTxt[-length(codeAsTxt)]
  fn <- paste0("
", eventFnName, " <- function(sim, eventTime, eventType, priority) {
", paste(codeAsTxt, collapse = "\n") ,"
  return(sim)
}
")
}


saveSimOnExit <- function(recoverMode, sim, rmo) {
  if (!isTRUE(.pkgEnv$.cleanEnd)) {
    if (recoverMode > 0) {
      sim <- recoverModeOnExit(sim, rmo, recoverMode)
    }
    messageInterrupt1(recoverMode)
  } else {
    message(cli::col_magenta("simList saved in"), "\n",
            cli::col_blue("SpaDES.core:::savedSimEnv()$.sim"), "\n",
            cli::col_magenta("It will be deleted at next spades() call."))
  }
  ## the raw accumulator has been consumed (into sim$.recoverableObjs et al.); drop it
  if (!is.null(sim@.xData[["._rmo"]])) sim@.xData[["._rmo"]] <- NULL
  svdSimEnv <- savedSimEnv() # can't assign to a function
  svdSimEnv$.sim <- sim # no copy of objects -- essentially 2 pointers throughout
  .pkgEnv$.cleanEnd <- NULL
  sim
}

#' Save the `simList` on exit from `simInit`, mirroring `saveSimOnExit()`
#'
#' Like its `spades` counterpart, this is registered via `on.exit` inside
#' `simInit` so it fires whether `simInit` completes cleanly or is interrupted
#' (e.g., an error in a module's `.inputObjects`). On a non-clean exit, and when
#' `options('spades.recoveryMode') > 0`, the accumulated recovery object (`rmo`)
#' is written into the `simList` so that [restartSimInit()] can rewind the state
#' to the start of the interrupted `.inputObjects`. The clean/interrupted
#' distinction uses a separate flag (`.pkgEnv$.cleanEndSimInit`) so it does not
#' interfere with the `spades` event-recovery flag (`.pkgEnv$.cleanEnd`).
#' @keywords internal
saveSimOnExitSimInit <- function(recoverMode, sim, rmo) {
  if (!isTRUE(.pkgEnv$.cleanEndSimInit)) {
    if (recoverMode > 0 && !is.null(rmo)) {
      sim <- recoverModeOnExit(sim, rmo, recoverMode,
                               unit = c(".inputObjects", ".inputObjects"),
                               restartFn = "restartSimInit")
      messageInterrupt1(recoverMode, call = "simInit")
    }
    svdSimEnv <- savedSimEnv() # can't assign to a function
    svdSimEnv$.sim <- sim # no copy of objects -- essentially 2 pointers throughout
  }
  .pkgEnv$.cleanEndSimInit <- NULL
  sim
}

recoverModeTypo <- function() {
  recoverModeWrong <- getOption("spades.recoverMode")
  if (!is.null(recoverModeWrong)) {
    warning("Please set options('recoveryMode') with a 'y', not options('recoverMode')")
  }
}



# fixPointers <- function(sim, cachePath = getOption("reproducible.cachePath"),
#                         verbose = getOption("reproducible.verbose")) {
#   lsSim <- ls(sim)
#   a <- Map(x = lsSim, function(x) if (isS4(sim[[x]])) {# This is a fast way to filter out non terra objects
#     if (is(sim[[x]], "SpatRaster") ||
#         is(sim[[x]], "SpatVector") ||
#         is(sim[[x]], "SpatExtent")) {
#       rr <- try(sim[[x]]@pntr$size(), silent = TRUE)
#       !is.null(rr) && is(rr, "try-error")
#     }
#   } else {FALSE})
#
#   a <- a[unlist(a)]
#   if (length(a)) {
#     opt <- options(reproducible.useMemoise = FALSE)
#     on.exit(options(opt))
#
#     failedNams <- names(a)
#     for (nam in failedNams) {
#       cid <- cacheId(sim[[nam]])
#       if (!is.null(cid)) {
#         sim[[nam]] <- loadFromCache(cachePath, cid, verbose = verbose - 1)
#         messageCache("Pointer to ", nam, " was corrupt: fixed from Cached object", verbose = verbose)
#       }
#     }
#   }
#   sim
# }
#



dotRMOFilepath <- function(thisSpadesCallRandomStr, events) {
  sub <- if (missing(events))
    sub <- ""
  else
    paste(events[[1]][["moduleName"]], events[[1]][["eventType"]],
                 sep = "_", round(events[[1]][["eventTime"]]))
  file.path(getOption("spades.scratchPath"), "._rmo", thisSpadesCallRandomStr, sub)
}

evalPostEvent <- function(envir = parent.frame()) {
  if (!is.null(getOption("spades.evalPostEvent"))) {
    # print(getOption("spades.evalPostEvent"))
    eval(getOption("spades.evalPostEvent"), envir = envir)
  }
}

#' @param use Logical. When `FALSE`, the chain is still RECORDED -- `df` is built and
#'   `cacheChainingPost()` writes it -- but it is not USED to skip ahead. Writing must not
#'   depend on the option: a pass run with chaining off would otherwise record nothing, and
#'   a later pass would have no chain to follow. Recording costs a `CacheDigest()` of the
#'   module's functions plus one tag write, measured at ~4 ms per event.
#' @param sim The `simList`. When given (and `use` is `TRUE`), a chain hit is followed
#'   forward through the recorded chain -- see `.chainWalk()` -- and `fnCallAsExpr` is
#'   pointed at the last entry that checks out; the skipped events are returned as `jump`.
#' @param userObjects The user-supplied `objects` of `simInit()`, for the `.inputObjects`
#'   phase: an input a skipped module would have taken from there is digested from there.
#' @param jumpControls The per-event controls a jump must respect: a list with `events` (the
#'   whitelist) and `eventsBeforeAfter` (the barriers), as `doEvent()` has them. `NULL` -- a caller
#'   that does not pass them, e.g. an event run in a future -- means no jump.
cacheChainingSetup <- function(cacheIt, prevCache, nonObjects, fnCallAsExpr,
                               module, event, led, use = TRUE,
                               verbose = getOption("reproducible.verbose"),
                               sim = NULL, userObjects = NULL, jumpControls = NULL) {
  df <- cacheIdOfSkip <- jump <- NULL
  if (!is.null(prevCache) && isTRUE(cacheIt)) {
    digestNonObjects <- .chainDigest(nonObjects)

    df <- setDT(list(prevCache = prevCache, digestNonObjects = digestNonObjects,
                     module = module, event = event))
    #df <- data.table(prevCache = prevCache, digestNonObjects = digestNonObjects,
    #                 module = module, event = event)
    set(df, NULL, lastEventDetails, led)
    ## Recording is done: `df` is built. The rest is the USE half -- reading the chain
    ## back and pointing this call at the entry it can skip to.
    if (!isTRUE(use)) return(list(cacheIdOfSkip = NULL, df = df, fnCallAsExpr = fnCallAsExpr, jump = NULL))

    cacheId <- gsub("cacheId:", "", prevCache)
    sc <- .chainEntryTags(cacheId)
    ## One recorded chain per postCacheId, one row each (see .chainSuccessors()).
    prevDF <- if (is.null(sc)) NULL else .chainSuccessors(sc)
    if (!is.null(prevDF)) {
      # THIS IS THE IMPORTANT LINE; JOIN on ALL COLUMNS especially digestNonObjects
      anyExisting <- prevDF[df, on = colnames(df), nomatch = NULL]


      ## The ".inputObjects as previous event" and "jumped from simInit to
      ##   spades" cases this used to worry about are already covered:
      ##   `lastEventDetails` is one of the join columns, so a chain is only
      ##   reusable when the previous event was the same one that recorded it.
      if (NROW(anyExisting)) {
        ## >1 match would mean two chains recorded the same state under different
        ##   postCacheIds; either recovers it, so take the first.
        cacheIdOfSkip <- anyExisting$postCacheId[[1]]
        ## The chain keys on the previous entry plus this module's code and parameters, plus
        ##   every input this module reads that was NOT produced by an event restored from the
        ##   recorded chain in THIS run -- a chain hit itself, or an event jumped over / landed
        ##   on by a jump (see cacheChainingPost(): only those events' outputs go into `produced`).
        ##   An input produced instead by a freshly computed or ordinarily cache-hit event is not
        ##   covered by the chain even if the same object was produced by a genuine chain hit
        ##   earlier in the run; it is digested and compared with what the entry recorded
        ##   (`preDigest` tags); a difference is not a chain hit.
        produced <- if (!is.null(sim)) attr(sim, "cacheChainingProduced") else NULL
        ## one memo of object digests for this hit's check and every link of its walk (.chainExternalInputsMatch())
        digests <- new.env(parent = emptyenv())
        okExternal <- if (is.null(sim)) TRUE else {
          postTags <- .chainEntryTags(cacheIdOfSkip, sim@paths[["cachePath"]])
          !is.null(postTags) &&
            .chainExternalInputsMatch(sim, module, postTags, produced = produced, userObjects = userObjects,
                                      digests = digests)
        }
        if (!okExternal) {
          messageCache("Using cacheChaining; but an input of ", module, " that the chain did not produce ",
                       "has changed; not chaining", verbose = verbose)
          cacheIdOfSkip <- NULL
        } else {
          ## The attribute tells reproducible::Cache() not to repeat, as "cacheId passed to override",
          ##   what cacheChaining announces itself (ignored by a reproducible that does not know it)
          fnCallAsExpr[[1]]$cacheId <- structure(cacheIdOfSkip, cacheIdAnnounced = TRUE)
          ## Follow the chain on from this entry; land on the last entry that checks out. Only with
          ##   the per-event controls to respect, and never while spades.evalPostEvent is set: it
          ##   observes the simList after EACH event, and a jump never materialises the states between.
          if (!is.null(sim) && !is.null(jumpControls) && is.null(getOption("spades.evalPostEvent"))) {
            jump <- .chainWalk(sim, cacheIdOfSkip, module, event, cachePath = sim@paths[["cachePath"]],
                               produced = produced, userObjects = userObjects,
                               controls = jumpControls, verbose = verbose, digests = digests)
            if (!is.null(jump)) {
              ## row 1 is this event's own entry: with the call pointed at the last entry it is
              ##   never loaded itself, so its outputs are restored like the other skipped ones
              liveQueue <- attr(jump, "queue") # the queue once every restored event has run (.chainWalk())
              jump <- rbindlist(list(
                data.table(cacheId = cacheIdOfSkip, module = module, event = event, eventTime = NA_real_),
                jump), use.names = TRUE)
              attr(jump, "queue") <- liveQueue
              last <- NROW(jump)
              fnCallAsExpr[[1]]$cacheId <- structure(jump$cacheId[last], cacheIdAnnounced = TRUE)
              ## the entry loaded is the landing event's: name it, not the event the call started from
              fnCallAsExpr[[1]]$.functionName <- if (identical(jump$event[last], ".inputObjects"))
                paste0(".inputObjects_", jump$module[last])
              else paste0("doEvent.", jump$module[last], "::", jump$event[last])
            }
          }
          ## a jump announces itself in .chainJumpPrepare()
          if (is.null(jump))
            messageCache("Using cacheChaining ... ", verbose = verbose)
        }
      }
    }
  }
  list(cacheIdOfSkip = cacheIdOfSkip, df = df, fnCallAsExpr = fnCallAsExpr, jump = jump)
}


cacheChainingPost <- function(sim, cacheIt, prevCache,
                              cacheIdOfSkip, df, moduleName, eventType, queueDelta = NULL, outputsText = NULL,
                              modText = NULL, paramsText = NULL) {
  attr(sim, lastEventDetails) <- paste(moduleName, eventType, collapse = "_")
  ## The objects the current unbroken run of cached events has produced; what a later link
  ##   may trust without digesting (cacheChainingSetup(), .chainWalk()). Reset with the chain.
  ##   Only events RESTORED FROM THE RECORDED CHAIN belong here: this event itself when it was
  ##   a chain hit (`cacheIdOfSkip` non-NULL), or an event jumped over / landed on by a jump
  ##   (`cacheChainingJumped`; each such step was already re-validated by .chainWalk()). A cached
  ##   event that instead ran fresh, or matched an ordinary (non-chain) cache entry, is not backed
  ##   by the recorded chain -- its outputs are removed from `produced`, not added, in case an
  ##   earlier, genuine chain hit in this same run had produced the same name.
  produced <- if (isTRUE(cacheIt)) {
    prev <- if (is.null(prevCache)) character() else attr(sim, "cacheChainingProduced")
    jumped <- attr(sim, "cacheChainingJumped")
    if (!is.null(jumped)) {
      steps <- Map(function(m, e) list(module = m, event = e), jumped$module, jumped$event)
      Reduce(union, lapply(steps, function(s) .chainOutputs(sim, s$module, s$event)), prev)
    } else if (!is.null(cacheIdOfSkip)) {
      union(prev, .chainOutputs(sim, moduleName, eventType))
    } else {
      setdiff(prev, .chainOutputs(sim, moduleName, eventType))
    }
  } else {
    NULL
  }
  attr(sim, "cacheChainingProduced") <- produced
  if (!isTRUE(cacheIt)) {
    attr(sim, "tags") <- NULL # Remove the tag from Cache recovery
  } else if (!is.null(prevCache)) {
    if (is.null(cacheIdOfSkip)) {
      # It can already be there, especially when it is .inputObjects to init transition
      postCacheId <- gsub("cacheId:", "", attr(sim, "tags"))
      df <- set(df, NULL, "postCacheId", postCacheId)
      ## The chain lives in the cache repository as tags on the previous entry;
      ##   that is the only copy. An in-memory mirror used to be accumulated here
      ##   in a per-cachePath environment in .GlobalEnv, but nothing ever read it
      ##   and it grew for the life of the session.
      ## Replace, do not append: the same link can be recorded again under the same postCacheId
      ##   (its digest changed, e.g. across versions), and a copy appended beside the stale one
      ##   leaves the reader two recordings of one link. The whole link is one tag (see .chainLinkText()),
      ##   so a single write, under the tag lock, records all of it.
      reproducible::.updateTagsRepo(cacheId = gsub("cacheId:", "", df$prevCache), cachePath = cachePath(sim),
                                    tagKey = .chainLinkTagKey(postCacheId), tagValue = .chainLinkText(df))
    }
  }
  ## What this event did to the event queue, stored with its entry: a jump replays it (.chainWalk()).
  ##   Only an event that ran has one; a hit's queue change depends on the queue it was merged into.
  ##   Its object synonyms go with it, so a jump over it can give them to the live sim (.chainJumpFinish()),
  ##   and the objects it changed, so a jump loads it only for one of those (.chainJumpFinish()).
  ##   On every new entry, not only one with a previous entry to chain from: the first cached event after
  ##   an uncached one has none, and a walk cannot start from an entry without a delta.
  if (!is.null(queueDelta)) {
    reproducible::.updateTagsRepo(cacheId = cacheId(sim), cachePath = cachePath(sim),
                                  tagKey = .chainDeltaTag, tagValue = queueDelta)
    reproducible::.updateTagsRepo(cacheId = cacheId(sim), cachePath = cachePath(sim),
                                  tagKey = .chainSynTag, tagValue = .chainSynText(sim))
    reproducible::.updateTagsRepo(cacheId = cacheId(sim), cachePath = cachePath(sim),
                                  tagKey = .chainObjTag, tagValue = .chainObjText(sim, moduleName, eventType))
  }
  ## The outputs rows this event added, on every new entry -- not only one with a previous entry to
  ##   chain from: a hit restores only those rows (.prepareOutput(), .chainOutAddedRows()), so the first
  ##   cached event of a run needs the record as much as any other. NULL unless the event ran.
  if (!is.null(outputsText))
    reproducible::.updateTagsRepo(cacheId = cacheId(sim), cachePath = cachePath(sim),
                                  tagKey = .chainOutTag, tagValue = outputsText)
  ## The `mod` objects this event changed, likewise on every new entry (.chainJumpFinish()).
  if (!is.null(modText))
    reproducible::.updateTagsRepo(cacheId = cacheId(sim), cachePath = cachePath(sim),
                                  tagKey = .chainModTag, tagValue = modText)
  ## The params of its own module this event changed, likewise (.prepareOutput(), .chainJumpFinish()).
  if (!is.null(paramsText))
    reproducible::.updateTagsRepo(cacheId = cacheId(sim), cachePath = cachePath(sim),
                                  tagKey = .chainParamsTag, tagValue = paramsText)
  sim
}



extractFns <- function(moduleSpecificObjects) {
  fns2 <- grep(":", moduleSpecificObjects, value = TRUE) |>
    gsub(pattern = "^.+:", replacement = "")
  fns2[nzchar(fns2)]
}


set_console_width <- function(update = TRUE, min_width = 120, check_interval = 20) {
  if (!requireNamespace("cli", quietly = TRUE)) {
    stop("Package 'cli' is required. Install it with install.packages('cli').")
  }

  # Current time
  now <- Sys.time()

  # Check if we have cached width and timestamp
  if (exists("last_width", envir = .pkgEnv) && exists("last_time", envir = .pkgEnv)) {
    elapsed <- as.numeric(difftime(now, .pkgEnv$last_time, units = "secs"))
    if (elapsed < check_interval) {
      # Use cached value
      cols <- .pkgEnv$last_width
      if (update) options(width = cols)
      return(cols)
    }
  }

  # Detect width using cli
  cols <- cli::console_width()

  # Enforce minimum width
  if (cols < min_width) cols <- min_width

  # Cache result
  .pkgEnv$last_width <- cols
  .pkgEnv$last_time <- now

  # Update options if requested
  if (update) options(width = cols)

  return(cols)
}

