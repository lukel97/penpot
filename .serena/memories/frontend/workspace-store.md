# Workspace store and refs

- `app.main.store` owns the Potok store; `app.main.refs` provides derived refs. `emit!` dispatches and returns nil, not the result of a watch. To inspect a live stream, use `mem:frontend/cljs-repl`.
- `app.main.streams` keeps high-frequency WASM modifier and selection-rectangle previews out of the normal store to avoid ref churn; do not treat those previews as committed shape data. See `mem:frontend/workspace-transforms`.
- Preserve page-object map identity when possible: `refs/workspace-page-objects` compares with `identical?`. Keep the selection input equality check before processing selected shapes. Prefer selecting libraries from `refs/files` with component memoization over the broad deprecated `refs/libraries`.
- Keyboard modifier state must clear on window blur. Focus mode tracks added and removed objects as the page changes; exit when none remain and restore the surviving pre-focus selection. Otherwise a later draw can re-arm a mode the user already left.
- Reloading a workspace initializes again without finalizing the existing one; finalizing would drop transient state. Consumers started by initialization must stop on a newer initialization, not just on exit, or reload doubles undo and other side effects.
- Undo and remote rebase: `mem:frontend/workspace-commits`. Save queue and unload guard: `mem:frontend/workspace-persistence`.
- A file stored in board space (`fdata/board-space`) stays in the state as stored, and the `dsh` lookups of files, file data, pages and page objects return page views of it (`app.common.files.page-view`). Code that feeds render-wasm, the worker or text layout, or that writes stored geometry, reads `dsh/lookup-stored-page-objects`. Read libraries through `dsh/lookup-libraries`, not `(:files state)`.
