# dv.manager 3.2.2-9003

 - UI and functionality:
   - A session loads one dataset list and applies its subgroups once, when it starts. Picking another dataset list or
     applying subgroups bookmarks the app and offers to open the bookmark in this tab or in a new one
   - The dataset list selector input id changes from `selector` to `dataset_list_selector`. Tests that switch the
     dataset list with `set_inputs(selector = ...)` and bookmarks saved with earlier versions must use the new id
   - `afmm[["url_parameters"]]` is removed, and the `data_name` URL parameter no longer selects the dataset list
   - `afmm[["unfiltered_dataset_list_with_filter_info"]]` is kept for backward compatibility only, with the
     `unfiltered_dataset_list`, `filter_info` and `get_filtered_dataset` fields. It will be removed in a future version
   - `get_filtered_dataset()` and `get_filtered_dataset_list()` take `(dataset_list, filter_info, ...)`, and
     `txt_tree_from_filter_info()` takes `(dataset_list, filter_info, json_filter)`, instead of
     `unfiltered_dataset_list_with_filter_info`

 - ODG:
   - ODG elements must be chunks: `codegen[["pdf"]]` is a `function(header)` returning Rmd markup. A `codegen` given as
     a shinymeta metareactive shows an error in the document, see `vignette("odg")`
   - The document is PDF only, the ODG menu no longer has a format selection
   - The document rebuilds the data with the same functions as the app (`prepare_dataset_list()`, `apply_subgroups()`,
     `filter_info_from_json()`, `get_filtered_dataset_list()`). `load_fn` is copied whole, without its environment,
     instead of its body
   - The document variables are prefixed with `odg_`. Modules refer to them by the names in `afmm[["odg"]][["id"]]`:
     `DATASET_LIST`, `FILTERED_DATASET_LIST`, `FILTER_KEY`, `FILTER_JSON`, `FILTER_INFO` and
     `UNFILTERED_INFO_DATASET_LIST`. `SELECTED_DATASET_LIST` and `UNFILTERED_DATASET_LIST` are removed
   - Exports `prepare_dataset_list()`, `filter_info_from_json()`, `odg_apply_subgroups()`,
     `odg_unfiltered_dataset_list_with_filter_info()` and `format_date_range()` for the document

 - Maintenance:
   - Removes the `shinymeta` dependency
   - Removes the defunct `session$userData$manager_utils$switch_tab`

# dv.manager 3.2.2-9002

 - UI and functionality:
   - Introduces file name field for ODG
   - The ODG dynamic data hash section highlights mismatching datasets
   - The ODG PDF no longer shows the placeholder author "A user"
   - The ODG button uses the same navbar style as the bookmark button
   - ODG chunks added by dv.manager are labelled under the `odg-` namespace (e.g. `odg-setup`, `odg-data_source`).
     `run_app` produces an error when a module id is `odg` or starts with `odg-`
   - `filtered dataset list` is always included
   - Adds `fvextra`, to the template
   - ODG vignette describes the document contents and chunk labelling conventions 

# dv.manager 3.2.2-9001

 - UI and functionality:
   - Includes first Output Document Generation version (ODG)
   - App info module uses `sessioninfo` instead of `devtools`  

# dv.manager 3.2.2-9000

 - UI and functionality:
   - `run_app` produces an error when two datasets in the same dataset list share a label
   - `run_app` produces an error when two datasets in the same dataset list share a name
   - `run_app` produces an error when two dataset lists share a name
- Bugfix:
   - Overlay behavior is improved showed on app/start selection change removed when the app is ready for interaction
   
# dv.manager 3.2.2

 - Bugfix:
   - Categorical and numerical filters removed while open no longer leave orphaned widgets behind
   - Improved security for XSS in filter states

# dv.manager 3.2.1

 - Bugfix:
   - Map `character` to `factors` before calling early error feedback functions


# dv.manager 3.2.0

 - Performance:
    - Minimize dataset function evaluation during `run_app` dataset checks
    - Reduce reactive-time dataset function evaluation

 - UI and functionality:
    - Add support for special characters in filter selectors
    - Change default behavior of filters to NOT include NA values

 - Bugfix:
    - Fix lvl dropping when filtering, that was broken in 3.1.0
    - Fix superfluous incompatible state messages in filter
    - Fix row counting that was not present in latest release
    - Originally grouped data.frames keep the relevant attributes after being ungrouped

 - Maintenance:
    - Filter clean up
    - Check that dataset list elements produced by functions have the expected structure

# dv.manager 3.1.0

 - Performance: 
    - Filter data computation is done once on app start.
    - Improves performance of filter set up
    - Moves early error feedback to run app and integrates early error feedback wrappers
    - Includes code for instrumenting code for time measurements    
    - Allow bypassing filter data computation, early error feedback and some checks on app start
    - Includes an experimental `afmm` mask approach to improve memory performance

 - UI and functionality:
   - Introduces collapsed tab menus
   - Bookmarks filter type

 - Bugfix:
    - Dataset labels were not retained after filtering

 - Maintenance:
   - Remove minimally used dependencies, `glue`, `cli`, `shinyjs`
   - fixes dataset selection error when instead of using dataset objects, functions are passed instead. 

# dv.manager 3.0.0

    - Upgrades Bootstrap to version 5.0.0
        - Switches to a green color palette
    - Moves the development filter into production, replacing dv.filter
    - Drops factor levels when filtered out
    - Formally removes defunct dispatchers
    - Dataset can have labels that appear in the filter menus
    - Adds an information overlay for startup and filter operations
    - Removes Azure authentication

# dv.manager 2.2.0

- Blockly filter:
    - Expands operations in blockly filter under development
    - Improve the documentation for the blockly filter in development
    - Removes the `run_app_dev_filter` function and includes a new arugment `filter_type` in `run_app` to set which filter should be used
    in each of the applications. `enable_dataset_filter` is deprecated and replaced by `filter_type = 'datasets'` argument in
    the `run_app` call.
    
- Refactors UI
    - Top menus are no longer shiny tabsets and all is managed directly by css and javascript
    - Module UIs are no longer nested as required by shiny tabsets and all are child of the same container divisor.
    - All module containers have an absolute height.
    - Filter menus height is fixed, to avoid sizing errors depending on the sidebar vertical localtion of the filter menus.

# dv.manager 2.1.11

- Fails when modules try to access a non-existent module output

# dv.manager 2.1.10

- Includes a new blockly filter in development mode
- Updates old documentation
- De-exports several util functions
- `dv.manager` automatically maps `character` variables into `factors`
- Fixes tab group menu rendering

# dv.manager 2.1.5

- dv.manager dataset filters are now deactivated by default and can be activated by setting `enable_dataset_filter` parameter in `run_app`.
- dv.manager filter hide/shows filters depending on the selected module.
- Empty datasets can be included in the application again.
- Fixed a bug that removed labels from column datasets when data was filtered.
- Module names can no longer be an empty string `''`.

# dv.manager 2.1.4

- Removes leftover title automatic capitalization.

- Extends Arguments From Module Manager to include include a `data` slot that acts as a pass-through of the `run_app` argument by the same name.

# dv.manager 2.1.3

- dv.manager includes the option to filter using several datasets
- dv.manager includes `tab_group` that allows grouping of modules in TabSets.

# dv.manager 2.1.2

- Tab titles are no longer capitalized

- Removes `golem` dependency

# dv.manager 2.1.1

- General code housekeeping

- Move all tests from `shinytest` to `shinytest2`

# dv.manager 2.1.0

- `dispatchers` now include a flatten argument. When selection length is 1 it flattens the list if TRUE. If selection length is greater than 1 flatten must be FALSE.
- Passing expressions and using session$userData$manager_utils$switch_tab are now defunct
- It no longer hardcodes the `enableBookmarking` as `"url"`. The argument passed to the `enableBookmarking` parameter is forwarded to shiny runApp. Therefore, bookmarking is delegated to `Shiny` and no special implementacion happens inside dv.manager.
    - When `"server"` bookmarking is selected and the app is running in shiny-server we refer the user to: https://docs.rstudio.com/shiny-server/#bookmark_state_dir forbookmark storage configuration.
    - For local or other approaches: https://community.rstudio.com/t/changing-bookmark-state-directory-when-saving-to-disk/37877 (Undocumented)
- It now includes a simple logging system described in: [here](https://boehringer-ingelheim.github.io/dv.manager/articles/logging.html)
- The arguments from module manager will now include an entry `dataset_metadata` entry that will contain the name and date of the selected dataset.
    - `dataset_name` entry will be deprecated in following versions.
- Allows periodical reloading of the datasets via the `reload_period` parameter.

# dv.manager 2.0.0

## Major changes
Instantiating modules is no longer done by means of an rlang expression but with a function with a single argument.
Documentation about this can be found [here](https://boehringer-ingelheim.github.io/dv.manager/articles/developing_module.html) and
[here](https://boehringer-ingelheim.github.io/dv.manager/articles/arguments_from_module_manager.html) This argument contains a list with:

-   `unfiltered_dataset`: a metaReactive list containing the tables inside the selected dataset before filtering them.

-   `filtered_dataset`: a metaReactive list containing the tables inside the selected dataset after filtering them.

-   `url_parameters`: a reactive list of the parameters passed in the url.

-   `dataset_name`: a reactive string containing the name of the selected dataset.

-   `module_output`: a function that when called returns a list of all the values returned by the different modules indexed by the module_id.

-   `module_names`: a non-reactive named list containing as values the names of the module entries as displayed on the tab and as names the ids of the module entries as used by Shiny.

-   `utils`: a list of convenience functions:
    - `switch2`: a function that allows switching between tabs programatically

- A set of dispatcher functions that facilitate the access are included. Documentation can be found
[here](https://boehringer-ingelheim.github.io/dv.manager/articles/arguments_from_module_manager.html#dispatchers-1).

dv.manager isolates custom CSS styling for loaded modules. This ensures CSS styles are applied where they are intended.

dv.manager allows including an startup message

dv.manager now includes the possibility of SSO using Azure Active Directory

## Minor Changes

-   Data selector disappears when no, or one, dataset is passed into the app.

-   The format of the date presented in the application is now "2021-Jan-01 (UTC)".

-   The size of the package has been reduced to avoid check notes.

# dv.manager 1.0.0

-   modulemanager packages is now **dv.manager**
-   This is is the first productive release of module manager
-   Easily generates a Shiny app from simple code
-   Offers a UI container for Shiny modules developed to be compatible with it
-   Acts as a data dispatcher that transparently allows dataset switching and filtering
-   Allows **bookmarking** of the state of the generated Shiny app (included modules must be compatible with this feature)
