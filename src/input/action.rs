/// All possible semantic actions in Kando.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Action {
    // Navigation
    FocusPrevColumn,
    FocusNextColumn,
    SelectPrevCard,
    SelectNextCard,
    CycleNextCard,
    CyclePrevCard,
    JumpToFirstCard,
    JumpToLastCard,
    JumpToFirstCardGlobal,
    JumpToLastCardGlobal,
    JumpToFirstColumn,
    JumpToLastColumn,
    JumpToColumnByLetter(char),

    // Card movement
    MoveCardPrevColumn,
    MoveCardNextColumn,

    // Card actions
    NewCard,
    DeleteCard,
    EditCardExternal,
    EditTags,
    EditAssignees,
    PickPriority,
    MoveToColumn,
    ToggleBlocker,
    SetDueDate,
    ArchiveCard,
    PipeCard,
    OpenCardDetail,
    ClosePanel,
    DetailScrollUp,
    DetailScrollDown,
    DetailNextCard,
    DetailPrevCard,

    // Column mode
    ToggleHiddenColumns,
    ToggleFocusedColumnHidden,
    ColRenameSelected,
    ColAddBefore,
    ColRemoveSelected,
    ColSetWip,
    EnterColMoveMode,
    ColMoveLeft,
    ColMoveRight,
    ColMoveFirst,
    ColMoveLast,
    ColMoveToPosition(usize),

    // Sort
    StartSort,

    // Search & filter
    StartFilter,
    StartTagFilter,
    StartAssigneeFilter,
    StartStalenessFilter,
    StartOverdueFilter,
    EnterFilterMode,
    FindNext,
    FindPrev,
    ClearFilters,
    // Undo / Repeat
    Undo,
    RepeatLast,

    // View
    /// Collapse cards to one row each, and back.
    ToggleCompactView,

    // Board
    ReloadBoard,
    ShowHelp,
    ToggleHelpPage,
    ShowMetrics,
    Quit,

    // Template actions
    EnterTemplateMode,
    TemplateNew,
    TemplateEdit,
    TemplateDelete,
    TemplateRename,

    // Minor mode entry
    EnterGotoMode,
    EnterGotoColumnMode,
    EnterSpaceMode,
    EnterColumnMode,
    // Input modal
    InputConfirm,
    InputCancel,
    InputChar(char),
    InputBackspace,
    InputLeft,
    InputRight,
    InputHome,
    InputEnd,
    InputDeleteWord,
    InputCompleteForward,
    InputCompleteBackward,

    // Confirmation
    Confirm,
    Deny,

    // No-op
    None,
}

impl Action {
    /// False for actions that only move around or change what is on screen.
    /// Any other action may save the board, so the app locks the board before
    /// it runs one.
    ///
    /// Every action is listed, so a new one does not compile until someone
    /// decides where it belongs. When in doubt, answer true.
    pub fn may_change_board(&self) -> bool {
        match self {
            // Moving around.
            Action::FocusPrevColumn
            | Action::FocusNextColumn
            | Action::SelectPrevCard
            | Action::SelectNextCard
            | Action::CycleNextCard
            | Action::CyclePrevCard
            | Action::JumpToFirstCard
            | Action::JumpToLastCard
            | Action::JumpToFirstCardGlobal
            | Action::JumpToLastCardGlobal
            | Action::JumpToFirstColumn
            | Action::JumpToLastColumn
            | Action::JumpToColumnByLetter(_)
            | Action::FindNext
            | Action::FindPrev => false,

            // Looking at things.
            Action::OpenCardDetail
            | Action::ClosePanel
            | Action::DetailScrollUp
            | Action::DetailScrollDown
            | Action::DetailNextCard
            | Action::DetailPrevCard
            | Action::ToggleHiddenColumns
            | Action::ToggleCompactView
            | Action::ShowHelp
            | Action::ToggleHelpPage
            | Action::ShowMetrics
            | Action::StartOverdueFilter
            | Action::ClearFilters
            | Action::Quit
            | Action::None => false,

            // Opening a menu or a prompt. Nothing is saved until it is
            // answered, and the answer is an action of its own.
            Action::NewCard
            | Action::DeleteCard
            | Action::EditTags
            | Action::EditAssignees
            | Action::PickPriority
            | Action::MoveToColumn
            | Action::SetDueDate
            | Action::PipeCard
            | Action::ColRenameSelected
            | Action::ColAddBefore
            | Action::ColRemoveSelected
            | Action::ColSetWip
            | Action::EnterColMoveMode
            | Action::StartSort
            | Action::StartFilter
            | Action::StartTagFilter
            | Action::StartAssigneeFilter
            | Action::StartStalenessFilter
            | Action::EnterFilterMode
            | Action::EnterTemplateMode
            | Action::EnterGotoMode
            | Action::EnterGotoColumnMode
            | Action::EnterSpaceMode
            | Action::EnterColumnMode => false,

            // Typing in a prompt.
            Action::InputChar(_)
            | Action::InputBackspace
            | Action::InputLeft
            | Action::InputRight
            | Action::InputHome
            | Action::InputEnd
            | Action::InputDeleteWord
            | Action::InputCompleteForward
            | Action::InputCompleteBackward
            | Action::InputCancel
            | Action::Deny => false,

            // Reloading the board. The template entries only open a prompt
            // or a picker, and the answer is an action of its own.
            Action::ReloadBoard
            | Action::TemplateNew
            | Action::TemplateEdit
            | Action::TemplateDelete
            | Action::TemplateRename => false,

            // Changing cards and columns. Answering a prompt.
            Action::MoveCardPrevColumn
            | Action::MoveCardNextColumn
            | Action::EditCardExternal
            | Action::ToggleBlocker
            | Action::ArchiveCard
            | Action::ToggleFocusedColumnHidden
            | Action::ColMoveLeft
            | Action::ColMoveRight
            | Action::ColMoveFirst
            | Action::ColMoveLast
            | Action::ColMoveToPosition(_)
            | Action::Undo
            | Action::RepeatLast
            | Action::InputConfirm
            | Action::Confirm => true,
        }
    }
}
