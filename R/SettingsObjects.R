# Copyright 2026 Observational Health Data Sciences and Informatics
#
# This file is part of PrevalentNewUser
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# ---- AbstractSerializableSettings ----------------------------------------

#' Abstract base class for serializable settings objects
#'
#' @description
#' Provides JSON round-tripping (`toJson()` / `json` constructor argument) and
#' a `validate()` hook for all concrete settings classes in this package.
#' Adapted from CohortMethod's `R/SettingsObjects.R` (Apache 2.0 licence).
#'
#' @keywords internal
AbstractSerializableSettings <- R6::R6Class(
  classname = "AbstractSerializableSettings",
  cloneable = FALSE,
  public = list(
    #' @description Populate fields from a JSON string.
    #' @param json A JSON string produced by `toJson()`.
    initialize = function(json = NULL) {
      if (!is.null(json)) {
        fields <- jsonlite::fromJSON(json, simplifyVector = TRUE, simplifyDataFrame = FALSE)
        for (nm in names(fields)) {
          self[[nm]] <- fields[[nm]]
        }
      }
    },

    #' @description Serialise the object to a JSON string.
    #' @return A single JSON string.
    toJson = function() {
      env <- self$.__enclos_env__$self
      nms <- setdiff(ls(env, sorted = TRUE), ".__enclos_env__")
      flds <- Filter(function(nm) !is.function(env[[nm]]), nms)
      result <- stats::setNames(lapply(flds, function(nm) env[[nm]]), flds)
      jsonlite::toJSON(result, pretty = TRUE, auto_unbox = TRUE, null = "null", digits = 15)
    },

    #' @description Validate the object's fields. Override in subclasses.
    validate = function() invisible(self)
  )
)
