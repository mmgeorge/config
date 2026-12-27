local bind = require('forge.rpc.bind')
local M = {}

-- Repository and actor

---@class ForgeGithubRepositoryId
---@field hostname string
---@field owner string
---@field name string

---@class ForgeGithubActorParams
---@field repository ForgeGithubRepositoryId

---@class ForgeGithubRemoteActor
---@field login string
---@field node_id string

---@class ForgeGithubMetadataRequest
---@field repository ForgeGithubRepositoryId
---@field ttl_seconds? integer

---@class ForgeGithubMetadataParams
---@field cache_directory string
---@field request ForgeGithubMetadataRequest

---@class ForgeGithubRepositoryUser
---@field login string
---@field name? string

---@alias ForgeGithubRemoteFailureKind
---| 'busy'
---| 'rate_limited'
---| 'unauthorized'
---| 'not_found'
---| 'invalid_response'
---| 'transport'

---@class ForgeGithubRemoteFailure
---@field kind ForgeGithubRemoteFailureKind
---@field message string

---@class ForgeGithubRepositoryMetadata
---@field repo string
---@field hostname? string
---@field fetched_at integer
---@field contributors ForgeGithubRepositoryUser[]
---@field failure? ForgeGithubRemoteFailure[]

-- Issue cache and synchronization

---@alias ForgeGithubSyncScope
---| 'open'
---| 'all'

---@class ForgeGithubLabelRecord
---@field name string
---@field color? string
---@field description? string

---@class ForgeGithubIssueRecord
---@field repo string
---@field number integer
---@field title string
---@field state string
---@field url string
---@field created_at? string
---@field updated_at? string
---@field body? string
---@field labels? ForgeGithubLabelRecord[]

---@class ForgeGithubConversationComment
---@field body string
---@field author string
---@field created_at string
---@field updated_at string
---@field url string

---@class ForgeGithubIssueDetail
---@field kind string
---@field node_id string
---@field repo string
---@field number integer
---@field title string
---@field body string
---@field url string
---@field state string
---@field author string
---@field created_at string
---@field updated_at string
---@field labels string[]
---@field assignees string[]
---@field milestone string
---@field projects string[]
---@field comments_count integer
---@field comments ForgeGithubConversationComment[]
---@field subscription string
---@field is_draft boolean

---@class ForgeIssueSearch
---@field query string
---@field filters GithubIssueRules
---@field offset integer
---@field hostname string
---@field pinned string[]
---@field archived string[]
---@field show_archived boolean

---@alias ForgeGithubIssueOperation
---| { operation: 'search', search: ForgeIssueSearch }
---| { operation: 'delete_cache' }
---| { operation: 'open_issues' }

---@class ForgeGithubIssueRequest
---@field database string
---@field repo string
---@field request ForgeGithubIssueOperation

---@class ForgeGithubOpenIssue
---@field number integer
---@field title string
---@field labels? string Label names separated by spaces

---@alias ForgeGithubIssueResult
---| { issues: ForgeGithubIssueRecord[], more: boolean, revision: integer }
---| { issues: ForgeGithubOpenIssue[] }
---| { deleted: boolean }

---@class ForgeGithubSyncRequest
---@field repository ForgeGithubRepositoryId
---@field scope ForgeGithubSyncScope
---@field manual? boolean

---@class ForgeGithubIssueSyncRequest
---@field database string
---@field request ForgeGithubSyncRequest
---@field progress? boolean

---@class ForgeGithubSyncOutcome
---@field refreshed boolean
---@field fetched integer
---@field pages integer

-- Document edits, rendering and patches

---@class ForgeGithubRegionEdit
---@field document string
---@field region string
---@field base integer
---@field sequence integer
---@field text string

---@alias ForgeGithubAmbiguousWidth
---| 'single'
---| 'double'

---@class ForgeGithubCellWidthRange
---@field first integer
---@field last integer
---@field cells integer

---@class ForgeGithubWidthProfile
---@field columns integer
---@field tabstop integer
---@field variable_tabstop? integer[]
---@field minimum_wrapped_text_width? integer Minimum text width after continuation indentation.
---@field ambiguous? ForgeGithubAmbiguousWidth
---@field cell_width? ForgeGithubCellWidthRange[]

---@class ForgeGithubTextPosition
---@field row integer
---@field column integer

---@class ForgeGithubTextRange
---@field start ForgeGithubTextPosition
---@field end ForgeGithubTextPosition

---@class ForgeGithubMarkdownSegment
---@field display ForgeGithubTextRange
---@field source { start: integer, end: integer }
---@field cell? integer
---@field join? string

---@class ForgeGithubChangeRange
---@field before { start: integer, end: integer }
---@field after { start: integer, end: integer }

---@alias ForgeGithubChangeLine { before: integer }|{ after: integer }

---@alias ForgeGithubChangeScope
---| { file: string, kind: 'file', total?: integer }
---| { file: string, kind: 'group', ranges: ForgeGithubChangeRange[] }
---| { file: string, kind: 'line', range: ForgeGithubChangeRange, line: ForgeGithubChangeLine }
---| { file: string, kind: 'context' }

---@class ForgeGithubSourceAnchor
---@field owner string
---@field before? { start: integer, end: integer }
---@field after? { start: integer, end: integer }

---@alias ForgeGithubStatusHint
---| 'working'
---| 'question'
---| 'review'
---| 'permission'

---@class ForgeGithubStatusPresentation
---@field row integer
---@field animated boolean
---@field hint? ForgeGithubStatusHint
---@field handoff? boolean
---@field stopping? boolean

---@alias ForgeGithubNodeKind
---| 'exchange'
---| 'message'
---| 'thought'
---| 'tool_group'
---| 'tool'
---| 'changes'
---| 'file'
---| 'hunk'
---| 'group'

---@alias ForgeGithubNodeLifecycle
---| 'live'
---| 'settled'

---@alias ForgeGithubNodeDisplay
---| 'heading'
---| 'preview'
---| 'full'

---@class ForgeGithubNodeState
---@field id string
---@field parent? string
---@field kind ForgeGithubNodeKind
---@field order integer
---@field lifecycle ForgeGithubNodeLifecycle
---@field default_display ForgeGithubNodeDisplay
---@field expansion? boolean
---@field display ForgeGithubNodeDisplay
---@field generation integer
---@field content_revision integer
---@field loaded_rows integer
---@field loaded_bytes integer
---@field more boolean

---@class ForgeGithubDeferredSection
---@field id string
---@field revision integer
---@field open boolean
---@field more boolean

---@class ForgeGithubBlockAnchor
---@field block string
---@field position ForgeGithubTextPosition

---@class ForgeGithubCollapse
---@field id string
---@field closed boolean
---@field opening ForgeGithubBlockAnchor

---@class ForgeGithubTextChunk
---@field text string
---@field capture string

---@class ForgeGithubContentLayout
---@field indent integer
---@field marker? ForgeGithubTextChunk
---@field source_indent? integer

---@class ForgeGithubTargetRange
---@field id string
---@field range ForgeGithubTextRange

---@class ForgeGithubDecoration
---@field range ForgeGithubTextRange
---@field capture string
---@field priority integer

---@class ForgeGithubConceal
---@field range ForgeGithubTextRange
---@field replacement string
---@field line boolean
---@field priority integer

---@class ForgeGithubSourceOverlay
---@field range ForgeGithubTextRange
---@field text string
---@field capture string
---@field priority integer

---@class ForgeGithubEditableRegion
---@field id string
---@field revision integer
---@field sequence? integer
---@field range ForgeGithubTextRange

---@class ForgeGithubFoldRange
---@field collapsed_suffix? string
---@field heading_start? ForgeGithubBlockAnchor
---@field id string
---@field start ForgeGithubTextPosition
---@field end ForgeGithubBlockAnchor
---@field closed boolean
---@field collapse_children? boolean
---@field expand_children? boolean
---@field heading_marker? boolean

---@alias ForgeGithubGutterPlacement
---| 'inline'
---| 'sign'
---| 'overlay'

---@class ForgeGithubGutter
---@field placement? ForgeGithubGutterPlacement
---@field position ForgeGithubTextPosition
---@field chunk ForgeGithubTextChunk[]
---@field priority integer

---@class ForgeGithubBlockMetadata
---@field markdown_segment? ForgeGithubMarkdownSegment[]
---@field import_row? boolean
---@field type_row? boolean
---@field thought? ForgeGithubTextRange[]
---@field change_scope? ForgeGithubChangeScope
---@field prompt_input_id? string
---@field prompt_preview? string
---@field transcript_exchange? string
---@field diff_question_anchor? string
---@field diff_question_file? string
---@field extraction_target? ForgeGithubBlockAnchor
---@field replacement_target? string
---@field source_anchor? ForgeGithubSourceAnchor
---@field status? ForgeGithubStatusPresentation
---@field node? ForgeGithubNodeState
---@field content_node? string
---@field section? ForgeGithubDeferredSection[]
---@field collapse? ForgeGithubCollapse[]
---@field layout? ForgeGithubContentLayout
---@field marker_highlight? string
---@field markdown? boolean
---@field target ForgeGithubTargetRange[]
---@field decoration ForgeGithubDecoration[]
---@field visible_decoration? ForgeGithubDecoration[]
---@field source_highlight? ForgeGithubDecoration[]
---@field conceal? ForgeGithubConceal[]
---@field source_overlay? ForgeGithubSourceOverlay[]
---@field editable_region ForgeGithubEditableRegion[]
---@field fold? ForgeGithubFoldRange[]
---@field gutter? ForgeGithubGutter[]

---@class ForgeGithubBufferBlock
---@field id string
---@field text string[]
---@field metadata ForgeGithubBlockMetadata

---@class ForgeGithubBufferSnapshot
---@field document string
---@field revision integer
---@field block ForgeGithubBufferBlock[]

---@class ForgeGithubTextEdit
---@field start_row integer
---@field removed_rows integer
---@field text string[]
---@field append_column? integer

---@class ForgeGithubMetadataEdit
---@field block string
---@field row_count integer
---@field metadata ForgeGithubBlockMetadata

---@class ForgeGithubBlockOrderEdit
---@field start_block integer
---@field removed_blocks integer
---@field inserted string[]

---@class ForgeGithubBufferPatch
---@field document string
---@field base integer
---@field next integer
---@field base_rows integer
---@field next_rows integer
---@field base_blocks integer
---@field next_blocks integer
---@field text_edit ForgeGithubTextEdit[]
---@field metadata_edit ForgeGithubMetadataEdit[]
---@field removed_block string[]
---@field block_edit ForgeGithubBlockOrderEdit[]

-- Issue documents

---@alias ForgeGithubProjectKind 'text'|'date'|'number'|'single_select'|'multi_select'|'iteration'
---@alias ForgeGithubProjectField { id: string, name: string, kind: ForgeGithubProjectKind, value?: string|string[], options?: {id:string,name:string}[] }
---@alias ForgeGithubProject { id: string, title: string, item_id?: string, fields: ForgeGithubProjectField[] }
---@alias ForgeGithubProjectChange { action: 'add'|'remove'|'set'|'clear', content_id:string, project_id:string, item_id?:string, field_id?:string, kind?:ForgeGithubProjectKind, value?:string|string[] }

---@alias ForgeGithubIssueDocumentRequest
---| { operation: 'conversation_head', repository: ForgeGithubRepositoryId, number: integer }
---| { operation: 'upload_image', repository: ForgeGithubRepositoryId, path: string, digest: string }
---| { operation: 'projects', repository: ForgeGithubRepositoryId, number: integer }
---| { operation: 'project_change', repository: ForgeGithubRepositoryId, number?: integer, baseline?: string|string[], mode?: 'apply'|'reconcile', change: ForgeGithubProjectChange }
---| { operation: 'choices', repository: ForgeGithubRepositoryId, field: 'assignees'|'reviewers'|'labels'|'milestone'|'base' }
---| { operation: 'open', document: string, database: string, repository: ForgeGithubRepositoryId, number: integer }
---| { operation: 'preview', document: string, database: string, repository: ForgeGithubRepositoryId, number: integer, summary?: ForgeGithubIssueDetail, width: ForgeGithubWidthProfile }
---| { operation: 'snapshot', document: string }
---| { operation: 'save', document: string, region?: string, capture?: ForgeGithubRegionEdit[] }
---| { operation: 'reply', document: string, comment_id?: integer, body: string, operation_id: string }
---| { operation: 'refresh', document: string }
---| { operation: 'view', document: string, view: string, width: ForgeGithubWidthProfile }
---| { operation: 'close_view', document: string, view: string }
---| { operation: 'act', input: ForgeDocumentInput }
---| { operation: 'resolve', document: string, operation_id: string, resolution: ForgeGithubRecoveryResolution }
---| { operation: 'close', document: string }

---@class ForgeGithubIssueFieldState
---@field region string
---@field baseline string
---@field revision integer
---@field sequence integer
---@field dirty boolean
---@field uncertain boolean
---@field conflict boolean

---@class ForgeGithubIssueOpen
---@field refresh_on_open boolean
---@field fresh_required boolean
---@field snapshot ForgeGithubBufferSnapshot
---@field fields ForgeGithubIssueFieldState[]
---@field recovery? ForgeGithubRecoveryRecord

---@class ForgeGithubIssueSave
---@field fresh_required boolean
---@field fields ForgeGithubIssueFieldState[]
---@field recovery? ForgeGithubRecoveryRecord
---@field diagnostic? string

---@class ForgeGithubIssueReply
---@field outcome 'confirmed'|'rejected'|'uncertain'
---@field diagnostic? string
---@field recovery? ForgeGithubRecoveryRecord

---@class ForgeGithubIssueUpdate
---@field patch? ForgeGithubBufferPatch
---@field fields ForgeGithubIssueFieldState[]
---@field recovery? ForgeGithubRecoveryRecord
---@field fresh_required boolean

---@class ForgeGithubIssueBrowserRequest : ForgeDocumentInput
---@field id string
---@field kind string
---@field url string

---@alias ForgeGithubIssueDocumentResult
---| ForgeGithubConversationHead
---| { url: string }
---| { content_id: string, projects: ForgeGithubProject[] }
---| { item_id: string }
---| string[]
---| ForgeGithubIssueOpen
---| ForgeGithubBufferSnapshot
---| ForgeGithubIssueSave
---| ForgeGithubIssueReply
---| ForgeGithubIssueUpdate
---| ForgeGithubBufferPatch
---| ForgeGithubIssueBrowserRequest
---| { collected: boolean }

-- Notifications

---@class ForgeGithubNotificationReadRequest
---@field repository ForgeGithubRepositoryId
---@field archived boolean
---@field cursor? integer

---@class ForgeGithubNotificationPageParams
---@field directory string
---@field request ForgeGithubNotificationReadRequest

---@class ForgeGithubNotificationRecord
---@field id string
---@field repository ForgeGithubRepositoryId
---@field title string
---@field kind 'Issue'|'PullRequest'
---@field unread boolean
---@field reason string
---@field updated_at string
---@field number integer
---@field browser_url string

---@class ForgeGithubNotificationPage
---@field record ForgeGithubNotificationRecord[]
---@field next_cursor? integer
---@field complete boolean

---@alias ForgeGithubNotificationActionParams
---| { directory: string, repository: ForgeGithubRepositoryId, id: string, action: 'read'|'done'|'unsubscribe' }
---| { directory: string, repository: ForgeGithubRepositoryId, id: string, action: 'count', number: integer }

---@class ForgeGithubNotificationActionResult
---@field comments? integer

-- Pull requests and comments

---@class ForgeGithubPullRequestTarget
---@field repository ForgeGithubRepositoryId
---@field number integer
---@field node_id string

---@alias ForgeGithubPullRequestOutcome
---| 'confirmed'
---| 'rejected'
---| 'outcome_unknown'

---@alias ForgeGithubPullRequestLifecycle
---| 'OPEN'
---| 'CLOSED'
---| 'MERGED'

---@class ForgeGithubPullRequestResult
---@field outcome ForgeGithubPullRequestOutcome
---@field message? string

---@class ForgeGithubCreationContextParams
---@field directory string

---@class ForgeGithubCreationContext
---@field repository ForgeGithubRepositoryId
---@field repository_node_id string
---@field branch string
---@field head_commit string

---@class ForgeGithubCreationPrepareParams
---@field directory string
---@field base_commit string
---@field head_commit string

---@class ForgeGithubPrepared
---@field title string
---@field body string

---@class ForgeGithubCommentTarget
---@field pull_request ForgeGithubPullRequestTarget
---@field node_id string
---@field database_id integer

---@alias ForgeGithubCommentResult
---| { outcome: 'confirmed' }
---| { outcome: 'reconciled' }
---| { outcome: 'rejected', message: string }
---| { outcome: 'outcome_unknown', message: string }

-- Review mutations, recovery and saved drafts

---@alias ForgeGithubRecoveryResolution
---| { resolution: 'link', remote_id: integer }
---| { resolution: 'close_unknown' }
---| { resolution: 'not_dispatched' }

---@alias ForgeGithubRecoveryResourceKind
---| 'repository'
---| 'pull_request'
---| 'issue'

---@class ForgeGithubRecoveryResource
---@field repository ForgeGithubRepositoryId
---@field kind ForgeGithubRecoveryResourceKind
---@field number integer

---@alias ForgeGithubRecoveryOperation
---| 'pull_request_create'
---| 'conversation_create'
---| 'review_submit'
---| 'comment_edit'
---| 'comment_delete'
---| 'pull_request_edit'
---| 'reviewer_set'
---| 'issue_edit'

---@alias ForgeGithubPullRequestAction
---| 'close'
---| 'reopen'
---| 'draft'
---| 'ready'

---@alias ForgeGithubDiffSide
---| 'LEFT'
---| 'RIGHT'

---@alias ForgeGithubReviewEvent
---| 'APPROVE'
---| 'REQUEST_CHANGES'
---| 'COMMENT'

---@class ForgeGithubReviewSubmissionComment
---@field body string
---@field path string
---@field line integer
---@field side ForgeGithubDiffSide
---@field start_line? integer
---@field start_side? ForgeGithubDiffSide

---@class ForgeGithubReviewerSelection
---@field reviewer string[]
---@field team string[]

---@class ForgeGithubHeaderChange
---@field field 'title'|'body'|'labels'|'assignees'|'milestone'|'base'|'status'
---@field baseline string
---@field text string

---@alias ForgeGithubReviewMutation
---| { operation: 'header_edit', edit: { node_id?:string, changes:ForgeGithubHeaderChange[] } }
---| { operation: 'pull_request_create', repository_node_id: string, title: string, body: string, base: string, head: string, head_commit: string, draft: boolean }
---| { operation: 'pull_request_step', node_id: string, action: ForgeGithubPullRequestAction }
---| { operation: 'conversation_create', body: string }
---| { operation: 'review_submit', body: string, event: ForgeGithubReviewEvent, commit_id?: string, comment?: ForgeGithubReviewSubmissionComment[] }
---| { operation: 'conversation_edit', comment_id: integer, body: string }
---| { operation: 'conversation_delete', comment_id: integer }
---| { operation: 'reviewer_change', add: ForgeGithubReviewerSelection, remove: ForgeGithubReviewerSelection }
---| { operation: 'reviewer_add', reviewer: string[], team: string[] }
---| { operation: 'reviewer_remove', reviewer: string[], team: string[] }

---@class ForgeGithubReviewMutationRequest
---@field parent_node_id? string
---@field resource ForgeGithubRecoveryResource
---@field operation_id string
---@field actor_node_id string
---@field edit_sequence? integer
---@field draft_target? string
---@field mutation ForgeGithubReviewMutation

---@class ForgeGithubRecoveryCapture
---@field operation_id string
---@field actor string
---@field operation ForgeGithubRecoveryOperation
---@field edit_sequence? integer
---@field submitted ForgeGithubReviewMutationRequest

---@class ForgeGithubMutationReceipt
---@field id? integer|string
---@field node_id? string
---@field number? integer
---@field title? string
---@field body? string
---@field state? string
---@field draft? boolean
---@field html_url? string
---@field user? { node_id: string, login?: string }
---@field head? { ref: string, sha: string }
---@field base? { ref: string, repo: { node_id: string } }

---@alias ForgeGithubRecoveryPhase
---| { phase: 'prepared' }
---| { phase: 'dispatch_possible' }
---| { phase: 'confirmed', result?: ForgeGithubMutationReceipt }
---| { phase: 'rejected', diagnostic: string }
---| { phase: 'outcome_unknown', diagnostic: string }
---| { phase: 'user_linked', result?: ForgeGithubMutationReceipt, diagnostic: string }
---| { phase: 'user_closed_unknown', diagnostic: string }

---@class ForgeGithubRecoveryRecord
---@field version integer
---@field resource ForgeGithubRecoveryResource
---@field capture ForgeGithubRecoveryCapture
---@field state ForgeGithubRecoveryPhase
---@field confirmed_steps ForgeGithubMutationReceipt[]

---@class ForgeGithubReviewCreationRequest
---@field resource ForgeGithubRecoveryResource
---@field parent_node_id? string
---@field mutation ForgeGithubReviewMutation

---@alias ForgeGithubReviewCreationResult
---| { outcome: 'submitted', record: ForgeGithubRecoveryRecord }
---| { outcome: 'recovery_required', record: ForgeGithubRecoveryRecord }
---| { outcome: 'settlement_failed', record: ForgeGithubRecoveryRecord, diagnostic: string }

---@alias ForgeGithubReviewMutateParams
---| { request: ForgeGithubReviewMutationRequest }
---| { creation: ForgeGithubReviewCreationRequest }

---@class ForgeGithubRecoveryInspectParams
---@field resource ForgeGithubRecoveryResource

---@alias ForgeGithubRecoveryResolveParams
---| { resource: ForgeGithubRecoveryResource, operation_id: string, resolution: ForgeGithubRecoveryResolution }
---| { resource: ForgeGithubRecoveryResource, operation_id: string, decision: ForgeGithubRecoveryResolution|{ resolution: 'retry_settlement' } }

---@class ForgeGithubRecoveryAcknowledgeParams
---@field resource ForgeGithubRecoveryResource
---@field operation_id string

---@class ForgeGithubAcknowledged
---@field acknowledged boolean

---@class ForgeGithubDraft
---@field repo string
---@field number integer

---@class ForgeGithubRecoverySettleDraftParams
---@field resource ForgeGithubRecoveryResource
---@field operation_id string
---@field draft ForgeGithubDraft

---@class ForgeGithubReviewDraftWriteParams
---@field resource ForgeGithubRecoveryResource
---@field draft ForgeGithubDraft

---@class ForgeGithubSaved
---@field saved boolean

-- Review documents and input

---@class ForgeGithubInitial
---@field number integer
---@field id string
---@field title string
---@field body string
---@field url string
---@field state ForgeGithubPullRequestLifecycle
---@field isDraft boolean
---@field baseRefOid string
---@field baseRefName string
---@field headRefOid string
---@field headRefName string
---@field author? { login: string }
---@field labels? { name: string }[]
---@field assignees? { login: string }[]
---@field milestone? { title: string, number: integer }
---@field createdAt string
---@field updatedAt string
---@field commits? { oid: string, messageHeadline: string, committedDate: string }[]
---@field reviewRequests { login?: string, slug?: string, requestedReviewer?: { login?: string, slug?: string } }[]

---@class ForgeGithubReviewOpenParams
---@field initial? ForgeGithubInitial
---@field directory string
---@field repository ForgeGithubRepositoryId
---@field number integer

---@alias ForgeGithubDiffPresentation
---| 'full'
---| 'semantic'

---@class ForgeGithubDiffViewOptions
---@field compact_context? boolean
---@field tree_sitter_diff? boolean
---@field hide_rename_references? boolean
---@field disable_extractions? boolean
---@field hide_delimiter_changes? boolean
---@field visibility 'all'|'public'
---@field presentation ForgeGithubDiffPresentation

---@class ForgeGithubReviewField
---@field region string
---@field revision integer
---@field sequence integer
---@field text string
---@field baseline string
---@field dirty boolean
---@field uncertain boolean

---@class ForgeGithubReviewSnapshot
---@field diff_view ForgeGithubDiffViewOptions
---@field document string
---@field field ForgeGithubReviewField[]
---@field saving boolean
---@field uncertain boolean

---@class ForgeGithubReviewLoadParams
---@field document string
---@field directory string
---@field initial? ForgeGithubInitial

---@class ForgeGithubReviewHeader
---@field comparison_changed boolean
---@field timing table<string, table<string, integer>>

---@class ForgeGithubReviewLoad
---@field diagnostic string[]
---@field timing table<string, table<string, integer>>

---@class ForgeGithubReviewRenderParams
---@field document string
---@field width ForgeGithubWidthProfile
---@field overview? boolean

---@class ForgeGithubReviewComparisonIdentity
---@field base_commit string
---@field head_commit string

---@alias ForgeGithubCommentSide
---| 'left'
---| 'right'

---@class ForgeGithubCommentAnchor
---@field revision string
---@field path string
---@field side ForgeGithubCommentSide
---@field first_line integer
---@field last_line integer

---@class ForgeGithubReviewCommentSnapshot
---@field document string
---@field comment integer
---@field region string
---@field revision integer
---@field sequence integer
---@field text string
---@field baseline string
---@field conflict? string
---@field dirty boolean
---@field uncertain boolean
---@field saving boolean
---@field deleted boolean
---@field viewer_did_author boolean

---@alias ForgeGithubWalkthroughSide
---| 'before'
---| 'after'

---@class ForgeGithubWalkthroughStep
---@field path string
---@field symbol string
---@field title? string
---@field comment string
---@field side ForgeGithubWalkthroughSide
---@field anchor? integer
---@field first integer
---@field last integer

---@class ForgeGithubWalkthroughStepPresentation : ForgeGithubWalkthroughStep
---@field scope string

---@class ForgeGithubWalkthroughPresentation
---@field stale boolean
---@field step ForgeGithubWalkthroughStepPresentation[]

---@class ForgeGithubReviewDraftComment
---@field comment integer
---@field anchor ForgeGithubCommentAnchor
---@field text string
---@field stale? boolean

---@alias ForgeGithubReviewSubmissionPhase
---| 'running'
---| 'outcome_unknown'

---@class ForgeGithubReviewSubmissionState
---@field operation_id string
---@field phase ForgeGithubReviewSubmissionPhase

---@class ForgeGithubReviewDraftState
---@field revision string
---@field summary string
---@field comment ForgeGithubReviewDraftComment[]
---@field submission? ForgeGithubReviewSubmissionState

---@class ForgeGithubReviewMaterialization
---@field diff_view ForgeGithubDiffViewOptions
---@field comparison? ForgeGithubReviewComparisonIdentity
---@field field ForgeGithubReviewField[]
---@field comment ForgeGithubReviewCommentSnapshot[]
---@field inline_anchor table<string, ForgeGithubCommentAnchor>
---@field timing table<string, integer>
---@field snapshot ForgeGithubBufferSnapshot
---@field patch? ForgeGithubBufferPatch
---@field walkthrough? ForgeGithubWalkthroughPresentation
---@field draft? ForgeGithubReviewDraftState

---@class ForgeGithubReviewViewParams
---@field document string
---@field view string
---@field width ForgeGithubWidthProfile

---@class ForgeGithubReviewInputParams
---@field input ForgeDocumentInput
---@field directory string

---@class ForgeGithubReviewDiffTiming
---@field path? string
---@field commit? string
---@field source_us integer
---@field diff_us integer
---@field syntax_us integer
---@field ["projection_us"] integer

---@class ForgeGithubReviewEditorAction : ForgeDocumentInput
---@field id string
---@field kind string
---@field url? string
---@field path? string
---@field workspace? string
---@field oid? string

---@class ForgeGithubReviewActionReply
---@field timing? ForgeGithubReviewDiffTiming
---@field diff_view? ForgeGithubDiffViewOptions
---@field patch ForgeGithubBufferPatch[]
---@field inline_anchor? table<string, ForgeGithubCommentAnchor>
---@field effect? ForgeGithubReviewEditorAction
---@field syntax_diagnostic? string
---@field comment? ForgeGithubReviewCommentSnapshot

-- Review sections

---@alias ForgeGithubReviewSectionKind
---| 'overview'
---| 'commits'
---| 'files'
---| 'conversation'
---| 'checks'
---| 'requested_reviewers'

---@class ForgeGithubReviewSectionParams
---@field document string
---@field directory string
---@field section ForgeGithubReviewSectionKind
---@field cursor? string

---@class ForgeGithubReviewSectionReply
---@field timing table<string, integer>

-- Comment editing

---@alias ForgeGithubCommentSaveAction
---| 'save'
---| 'delete'

---@alias ForgeGithubReviewCommentCommand
---| { operation: 'recover', comment: integer, resolution?: ForgeGithubRecoveryResolution }
---| { operation: 'load', target: ForgeGithubCommentTarget }
---| { operation: 'save', comment: integer, action: ForgeGithubCommentSaveAction }

---@class ForgeGithubReviewCommentParams
---@field document string
---@field command ForgeGithubReviewCommentCommand
---@field capture? ForgeGithubRegionEdit[]

---@class ForgeGithubReviewCommentResult
---@field snapshot ForgeGithubReviewCommentSnapshot
---@field remote? ForgeGithubCommentResult
---@field patch? ForgeGithubBufferPatch

---@class ForgeGithubReviewDocumentParams
---@field document string
---@field region? string
---@field capture? ForgeGithubRegionEdit[]

---@class ForgeGithubReviewSaveResult
---@field snapshot ForgeGithubReviewSnapshot
---@field remote? ForgeGithubPullRequestResult

---@class ForgeGithubClosed
---@field closed boolean

-- Batched reviews

---@class ForgeGithubReviewBatchedReply
---@field draft ForgeGithubReviewDraftState

---@alias ForgeGithubReviewSetViewedParams
---| { document: string, path: string, viewed: boolean }
---| { document: string, revision: integer, selected_blocks: string[], visual: boolean, viewed: boolean }

---@alias ForgeGithubReviewDraftOperation
---| { operation: 'summary', text: string }
---| { operation: 'upsert', comment?: integer, anchor?: ForgeGithubCommentAnchor, text: string }
---| { operation: 'delete', comment: integer }

---@class ForgeGithubReviewDraftApplyParams
---@field document string
---@field revision string
---@field draft ForgeGithubReviewDraftOperation

---@alias ForgeGithubReviewDraftApplyOutcome
---| 'saved'
---| 'conflict'

---@class ForgeGithubReviewDraftApplyReply
---@field outcome ForgeGithubReviewDraftApplyOutcome
---@field draft ForgeGithubReviewDraftState
---@field comment? integer

---@alias ForgeGithubReviewVerdict
---| 'approve'
---| 'request_changes'
---| 'comment'

---@class ForgeGithubReviewBatchSubmitParams
---@field document string
---@field verdict ForgeGithubReviewVerdict
---@field revision string
---@field summary string

---@alias ForgeGithubReviewSubmissionBlock
---| { reason: 'stale_anchor', comment: integer[] }
---| { reason: 'no_inline_draft' }

---@class ForgeGithubReviewBatchedSubmissionReply
---@field outcome string
---@field message? string
---@field block? ForgeGithubReviewSubmissionBlock
---@field draft ForgeGithubReviewDraftState

---@class ForgeGithubReviewBatchRecoverParams
---@field document string
---@field operation_id string
---@field posted boolean Whether the user found the review on GitHub.

-- Walkthroughs

---@class ForgeGithubReviewWalkthroughPromptParams
---@field document string
---@field directory string

---@class ForgeGithubWalkthroughPrompt
---@field head string
---@field prompt string

---@class ForgeGithubReviewWalkthroughSetParams
---@field document string
---@field directory string
---@field head string
---@field text string

---@class ForgeGithubReviewWalkthroughReply
---@field walkthrough? ForgeGithubWalkthroughPresentation
---@field patch ForgeGithubBufferPatch[]
---@field inline_anchor? table<string, ForgeGithubCommentAnchor>
---@field diagnostic string[]
---@field syntax_diagnostic? string

---@class ForgeGithubReviewWalkthroughRevealParams
---@field document string
---@field directory string
---@field step integer

---@type fun(params:ForgeGithubActorParams, callback:fun(result:ForgeGithubRemoteActor?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.actor_get = bind('github.actor.get')

---@type fun(params:ForgeGithubMetadataParams, callback:fun(result:ForgeGithubRepositoryMetadata?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.repository_metadata = bind('github.repository.metadata')

---@type fun(params:ForgeGithubIssueRequest, callback:fun(result:ForgeGithubIssueResult?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.issue_list = bind('github.issue.list')

---@type fun(params:ForgeGithubIssueSyncRequest, callback:fun(result:ForgeGithubSyncOutcome?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.issue_sync = bind('github.issue.sync')

---@type fun(params:ForgeGithubIssueDocumentRequest, callback:fun(result:ForgeGithubIssueDocumentResult?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.issue_document = bind('github.issue.document')

---@type fun(params:ForgeGithubNotificationPageParams, callback:fun(result:ForgeGithubNotificationPage?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.notification_list = bind('github.notification.list')

---@type fun(params:ForgeGithubNotificationActionParams, callback:fun(result:ForgeGithubNotificationActionResult?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.notification_action = bind('github.notification.action')

---@type fun(params:ForgeGithubCreationContextParams, callback:fun(result:ForgeGithubCreationContext?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.pull_request_creation_context = bind('github.pull_request.creation.context')

---@type fun(params:ForgeGithubCreationPrepareParams, callback:fun(result:ForgeGithubPrepared?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.pull_request_creation_prepare = bind('github.pull_request.creation.prepare')

---@type fun(params:ForgeGithubReviewMutateParams, callback:fun(result:ForgeGithubReviewCreationResult|ForgeGithubRecoveryRecord|nil, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_mutate = bind('github.review.mutate')

---@type fun(params:ForgeGithubRecoveryInspectParams, callback:fun(result:ForgeGithubRecoveryRecord?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.recovery_inspect = bind('github.recovery.inspect')

---@type fun(params:ForgeGithubRecoveryResolveParams, callback:fun(result:ForgeGithubRecoveryRecord?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.recovery_resolve = bind('github.recovery.resolve')

---@type fun(params:ForgeGithubRecoveryAcknowledgeParams, callback:fun(result:ForgeGithubAcknowledged?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.recovery_acknowledge = bind('github.recovery.acknowledge')

---@type fun(params:ForgeGithubRecoverySettleDraftParams, callback:fun(result:ForgeGithubAcknowledged?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.recovery_draft_settle = bind('github.recovery.draft.settle')

---@type fun(params:ForgeGithubRecoveryInspectParams, callback:fun(result:ForgeGithubDraft?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_draft_get = bind('github.review.draft.get')

---@type fun(params:ForgeGithubReviewDraftWriteParams, callback:fun(result:ForgeGithubSaved?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_draft_save = bind('github.review.draft.save')

---@type fun(params:ForgeGithubReviewOpenParams, callback:fun(result:ForgeGithubReviewSnapshot?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_open = bind('github.review.document.open')

---@type fun(params:ForgeGithubReviewLoadParams, callback:fun(result:ForgeGithubReviewHeader?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_header_load = bind('github.review.document.header.load')

---@type fun(params:ForgeGithubReviewLoadParams, callback:fun(result:ForgeGithubReviewLoad?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_load = bind('github.review.document.load')

---@type fun(params:ForgeGithubReviewRenderParams, callback:fun(result:ForgeGithubReviewMaterialization?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_render = bind('github.review.document.render')

---@type fun(params:ForgeGithubReviewViewParams, callback:fun(result:ForgeGithubReviewMaterialization?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_view_set = bind('github.review.document.view.set')

---@type fun(params:ForgeGithubReviewInputParams, callback:fun(result:ForgeGithubReviewActionReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_input_apply = bind('github.review.document.input.apply')

---@type fun(params:ForgeGithubReviewSectionParams, callback:fun(result:ForgeGithubReviewSectionReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_section_get = bind('github.review.document.section.get')

---@type fun(params:ForgeGithubReviewCommentParams, callback:fun(result:ForgeGithubReviewCommentResult?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_comment = bind('github.review.document.comment')

---@type fun(params:ForgeGithubReviewDocumentParams, callback:fun(result:ForgeGithubReviewSaveResult?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_save = bind('github.review.document.save')

---@type fun(params:ForgeGithubReviewDocumentParams, callback:fun(result:ForgeGithubReviewSnapshot?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_reconcile = bind('github.review.document.reconcile')

---@type fun(params:ForgeGithubReviewDocumentParams, callback:fun(result:ForgeGithubClosed?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_close = bind('github.review.document.close')

---@type fun(params:ForgeGithubReviewDocumentParams, callback:fun(result:ForgeGithubReviewBatchedReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_batch_begin = bind('github.review.document.batch.begin')

---@type fun(params:ForgeGithubReviewSetViewedParams, callback:fun(result:ForgeGithubSaved?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_file_viewed_set = bind('github.review.document.file.viewed.set')

---@type fun(params:ForgeGithubReviewDraftApplyParams, callback:fun(result:ForgeGithubReviewDraftApplyReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_batch_draft_apply = bind('github.review.document.batch.draft.apply')

---@type fun(params:ForgeGithubReviewBatchSubmitParams, callback:fun(result:ForgeGithubReviewBatchedSubmissionReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_batch_submit = bind('github.review.document.batch.submit')

---@type fun(params:ForgeGithubReviewBatchRecoverParams, callback:fun(result:ForgeGithubReviewBatchedReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_batch_recover = bind('github.review.document.batch.recover')

---@type fun(params:ForgeGithubReviewWalkthroughPromptParams, callback:fun(result:ForgeGithubWalkthroughPrompt?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_walkthrough_prompt = bind('github.review.document.walkthrough.prompt')

---@type fun(params:ForgeGithubReviewWalkthroughSetParams, callback:fun(result:ForgeGithubReviewWalkthroughReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_walkthrough_set = bind('github.review.document.walkthrough.set')

---@type fun(params:ForgeGithubReviewWalkthroughRevealParams, callback:fun(result:ForgeGithubReviewWalkthroughReply?, failure:string?, detail:ForgeRpcError?), progress?:function)
M.review_document_walkthrough_reveal = bind('github.review.document.walkthrough.reveal')

return M
