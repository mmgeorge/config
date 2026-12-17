# Forge API reference

One Lua client owns one native connection. Each operation carries its own session, repository, or document identity. The host correlates replies by request ID and executes admitted requests independently.

The [Lua client](lua-client.md) defines initialization, explicit context, callbacks, progress, and recovery. The shared [method policy](../../../lua/forge/protocol_contract.json) determines session context, readiness, admission, and mutation recovery. Provider-native protocols are separate from this interface.

The [native schemas](native-schemas.md) preserve accepted field types, defaults, and Serde encodings. The [session runtime schemas](runtime-schemas.md) define snapshots, input operations, models, and saved session state. The [operation schemas](operation-schemas.md) enumerate the typed multiplexed operations and their fields. [Session command configuration](session-command-configuration.md) specifies the configuration actions sharing the command carrier.

The [repository result schemas](repository-schemas.md) define status inventory, captured navigation, source delivery, and Git write actions. Wire examples are captured before Lua null normalization. Fixture paths are replaced with `/fixture` for readability.

The [GitHub request and result schemas](github-schemas.md) define remote reads, captured writes, durable outcomes, and explicit recovery resolutions. The [native review schemas](review-schemas.md) define review, issue, and notification document results, including custom serialization rules.

## Method index

| Method | Reference | Session context |
| --- | --- | --- |
| `agent.profile.get` | [shared](shared.md#agentprofileget) | Optional explicit session ID |
| `agent.profile.save` | [shared](shared.md#agentprofilesave) | Optional explicit session ID |
| `background.session.document` | [background](background.md#backgroundsessiondocument) | Session ID forbidden |
| `background.settings` | [background](background.md#backgroundsettings) | Session ID forbidden |
| `github.actor.get` | [github](github.md#githubactorget) | Session ID forbidden |
| `github.comment` | [github](github.md#githubcomment) | Session ID forbidden |
| `github.issue.document` | [github](github.md#githubissuedocument) | Session ID forbidden |
| `github.issue.get` | [github](github.md#githubissueget) | Session ID forbidden |
| `github.issue.list` | [github](github.md#githubissuelist) | Session ID forbidden |
| `github.issue.sync` | [github](github.md#githubissuesync) | Session ID forbidden |
| `github.notification.action` | [github](github.md#githubnotificationaction) | Session ID forbidden |
| `github.notification.list` | [github](github.md#githubnotificationlist) | Session ID forbidden |
| `github.pull_request` | [github](github.md#githubpull_request) | Session ID forbidden |
| `github.pull_request.creation.context` | [github](github.md#githubpull_requestcreationcontext) | Session ID forbidden |
| `github.pull_request.creation.prepare` | [github](github.md#githubpull_requestcreationprepare) | Session ID forbidden |
| `github.recovery.acknowledge` | [github](github.md#githubrecoveryacknowledge) | Session ID forbidden |
| `github.recovery.draft.settle` | [github](github.md#githubrecoverydraftsettle) | Session ID forbidden |
| `github.recovery.inspect` | [github](github.md#githubrecoveryinspect) | Session ID forbidden |
| `github.recovery.resolve` | [github](github.md#githubrecoveryresolve) | Session ID forbidden |
| `github.repository.metadata` | [github](github.md#githubrepositorymetadata) | Session ID forbidden |
| `github.review.document.batch.begin` | [github](github.md#githubreviewdocumentbatchbegin) | Session ID forbidden |
| `github.review.document.batch.draft.apply` | [github](github.md#githubreviewdocumentbatchdraftapply) | Session ID forbidden |
| `github.review.document.batch.recover` | [github](github.md#githubreviewdocumentbatchrecover) | Session ID forbidden |
| `github.review.document.batch.submit` | [github](github.md#githubreviewdocumentbatchsubmit) | Session ID forbidden |
| `github.review.document.close` | [github](github.md#githubreviewdocumentclose) | Session ID forbidden |
| `github.review.document.comment` | [github](github.md#githubreviewdocumentcomment) | Session ID forbidden |
| `github.review.document.file.get` | [github](github.md#githubreviewdocumentfileget) | Session ID forbidden |
| `github.review.document.file.page.get` | [github](github.md#githubreviewdocumentfilepageget) | Session ID forbidden |
| `github.review.document.file.viewed.set` | [github](github.md#githubreviewdocumentfileviewedset) | Session ID forbidden |
| `github.review.document.header.load` | [github](github.md#githubreviewdocumentheaderload) | Session ID forbidden |
| `github.review.document.input.apply` | [github](github.md#githubreviewdocumentinputapply) | Session ID forbidden |
| `github.review.document.lifecycle.reconcile` | [github](github.md#githubreviewdocumentlifecyclereconcile) | Session ID forbidden |
| `github.review.document.lifecycle.resolve` | [github](github.md#githubreviewdocumentlifecycleresolve) | Session ID forbidden |
| `github.review.document.load` | [github](github.md#githubreviewdocumentload) | Session ID forbidden |
| `github.review.document.open` | [github](github.md#githubreviewdocumentopen) | Session ID forbidden |
| `github.review.document.reconcile` | [github](github.md#githubreviewdocumentreconcile) | Session ID forbidden |
| `github.review.document.render` | [github](github.md#githubreviewdocumentrender) | Session ID forbidden |
| `github.review.document.save` | [github](github.md#githubreviewdocumentsave) | Session ID forbidden |
| `github.review.document.section.get` | [github](github.md#githubreviewdocumentsectionget) | Session ID forbidden |
| `github.review.document.thread.get` | [github](github.md#githubreviewdocumentthreadget) | Session ID forbidden |
| `github.review.document.transition` | [github](github.md#githubreviewdocumenttransition) | Session ID forbidden |
| `github.review.document.view.set` | [github](github.md#githubreviewdocumentviewset) | Session ID forbidden |
| `github.review.document.walkthrough.prompt` | [github](github.md#githubreviewdocumentwalkthroughprompt) | Session ID forbidden |
| `github.review.document.walkthrough.reveal` | [github](github.md#githubreviewdocumentwalkthroughreveal) | Session ID forbidden |
| `github.review.document.walkthrough.set` | [github](github.md#githubreviewdocumentwalkthroughset) | Session ID forbidden |
| `github.review.draft.get` | [github](github.md#githubreviewdraftget) | Session ID forbidden |
| `github.review.draft.save` | [github](github.md#githubreviewdraftsave) | Session ID forbidden |
| `github.review.mutate` | [github](github.md#githubreviewmutate) | Session ID forbidden |
| `github.review.submission.context` | [github](github.md#githubreviewsubmissioncontext) | Session ID forbidden |
| `host.initialize` | [host](host.md#hostinitialize) | Session ID forbidden |
| `host.shutdown` | [host](host.md#hostshutdown) | Session ID forbidden |
| `host.trace.configure` | [host](host.md#hosttraceconfigure) | Optional explicit session ID |
| `host.trace.status` | [host](host.md#hosttracestatus) | Optional explicit session ID |
| `host.transport.consumed` | [host](host.md#hosttransportconsumed) | Session ID forbidden |
| `permissions.document.open` | [shared](shared.md#permissionsdocumentopen) | Optional explicit session ID |
| `permissions.document.save` | [shared](shared.md#permissionsdocumentsave) | Optional explicit session ID |
| `provider.model.jumplist.get` | [shared](shared.md#providermodeljumplistget) | Optional explicit session ID |
| `provider.model.jumplist.set` | [shared](shared.md#providermodeljumplistset) | Optional explicit session ID |
| `provider.model.pin.list` | [shared](shared.md#providermodelpinlist) | Optional explicit session ID |
| `provider.model.pin.set` | [shared](shared.md#providermodelpinset) | Optional explicit session ID |
| `repository.generation` | [repository](repository.md#repositorygeneration) | Session ID forbidden |
| `repository.revision.list` | [repository](repository.md#repositoryrevisionlist) | Session ID forbidden |
| `repository.source.document` | [repository](repository.md#repositorysourcedocument) | Session ID forbidden |
| `repository.status.context` | [repository](repository.md#repositorystatuscontext) | Session ID forbidden |
| `repository.status.document` | [repository](repository.md#repositorystatusdocument) | Session ID forbidden |
| `repository.status.navigate` | [repository](repository.md#repositorystatusnavigate) | Session ID forbidden |
| `repository.walkthrough.document` | [repository](repository.md#repositorywalkthroughdocument) | Session ID forbidden |
| `repository.write` | [repository](repository.md#repositorywrite) | Session ID forbidden |
| `session.active.agent.followup` | [session](session.md#sessionactiveagentfollowup) | Required explicit session ID |
| `session.active.agent.interrupt` | [session](session.md#sessionactiveagentinterrupt) | Required explicit session ID |
| `session.active.agent.interrupt_all` | [session](session.md#sessionactiveagentinterrupt_all) | Required explicit session ID |
| `session.active.agent.message.send` | [session](session.md#sessionactiveagentmessagesend) | Required explicit session ID |
| `session.active.agent.model.list` | [session](session.md#sessionactiveagentmodellist) | Required explicit session ID |
| `session.active.agent.start` | [session](session.md#sessionactiveagentstart) | Required explicit session ID |
| `session.active.approval.resolve` | [session](session.md#sessionactiveapprovalresolve) | Required explicit session ID |
| `session.active.check.complete` | [session](session.md#sessionactivecheckcomplete) | Required explicit session ID |
| `session.active.check.editing.set` | [session](session.md#sessionactivecheckeditingset) | Required explicit session ID |
| `session.active.check.list` | [session](session.md#sessionactivechecklist) | Required explicit session ID |
| `session.active.check.override` | [session](session.md#sessionactivecheckoverride) | Required explicit session ID |
| `session.active.check.status` | [session](session.md#sessionactivecheckstatus) | Required explicit session ID |
| `session.active.command.apply` | [session](session.md#sessionactivecommandapply) | Required explicit session ID |
| `session.active.command.operation.get` | [session](session.md#sessionactivecommandoperationget) | Required explicit session ID |
| `session.active.command.status.get` | [session](session.md#sessionactivecommandstatusget) | Required explicit session ID |
| `session.active.compact` | [session](session.md#sessionactivecompact) | Required explicit session ID |
| `session.active.configure` | [session](session.md#sessionactiveconfigure) | Required explicit session ID |
| `session.delete` | [session](session.md#sessiondelete) | Required explicit session ID |
| `session.active.document` | [session](session.md#sessionactivedocument) | Required explicit session ID |
| `session.exchange.answer.get` | [session](session.md#sessionexchangeanswerget) | Required explicit session ID |
| `session.status.question.list` | [session](session.md#sessionstatusquestionlist) | Required explicit session ID |
| `session.active.status.question.save` | [session](session.md#sessionactivestatusquestionsave) | Required explicit session ID |
| `session.exchange.list` | [session](session.md#sessionexchangelist) | Required explicit session ID |
| `session.active.exchange.recovery` | [session](session.md#sessionactiveexchangerecovery) | Required explicit session ID |
| `session.active.exchange.rollback.apply` | [session](session.md#sessionactiveexchangerollbackapply) | Required explicit session ID |
| `session.active.exchange.rollback.prepare` | [session](session.md#sessionactiveexchangerollbackprepare) | Required explicit session ID |
| `session.active.exchange.rollback.preview` | [session](session.md#sessionactiveexchangerollbackpreview) | Required explicit session ID |
| `session.fork` | [session](session.md#sessionfork) | Required explicit session ID |
| `session.active.goal.clear` | [session](session.md#sessionactivegoalclear) | Required explicit session ID |
| `session.active.goal.pause` | [session](session.md#sessionactivegoalpause) | Required explicit session ID |
| `session.active.goal.resume` | [session](session.md#sessionactivegoalresume) | Required explicit session ID |
| `session.active.goal.set` | [session](session.md#sessionactivegoalset) | Required explicit session ID |
| `session.active.health.get` | [session](session.md#sessionactivehealthget) | Required explicit session ID |
| `session.initialize` | [session](session.md#sessioninitialize) | Session ID forbidden |
| `session.active.input.apply` | [session](session.md#sessionactiveinputapply) | Required explicit session ID |
| `session.active.input.get` | [session](session.md#sessionactiveinputget) | Required explicit session ID |
| `session.active.input.operation.get` | [session](session.md#sessionactiveinputoperationget) | Required explicit session ID |
| `session.active.input.timeout.configure` | [session](session.md#sessionactiveinputtimeoutconfigure) | Required explicit session ID |
| `session.list` | [session](session.md#sessionlist) | Session ID forbidden |
| `session.archive.set` | [session](session.md#sessionarchiveset) | Session ID forbidden |
| `session.pin.set` | [session](session.md#sessionpinset) | Session ID forbidden |
| `session.active.lsp.analyze` | [session](session.md#sessionactivelspanalyze) | Required explicit session ID |
| `session.active.lsp.authorize` | [session](session.md#sessionactivelspauthorize) | Required explicit session ID |
| `session.active.lsp.respond` | [session](session.md#sessionactivelsprespond) | Required explicit session ID |
| `session.new` | [session](session.md#sessionnew) | Optional explicit session ID |
| `session.active.permission.set` | [session](session.md#sessionactivepermissionset) | Required explicit session ID |
| `session.active.plan.accept` | [session](session.md#sessionactiveplanaccept) | Required explicit session ID |
| `session.active.plan.cancel` | [session](session.md#sessionactiveplancancel) | Required explicit session ID |
| `session.active.plan.changes.request` | [session](session.md#sessionactiveplanchangesrequest) | Required explicit session ID |
| `session.active.plan.check.update` | [session](session.md#sessionactiveplancheckupdate) | Required explicit session ID |
| `session.plan.declaration.get` | [session](session.md#sessionplandeclarationget) | Required explicit session ID |
| `session.active.plan.entity.rename` | [session](session.md#sessionactiveplanentityrename) | Required explicit session ID |
| `session.plan.get` | [session](session.md#sessionplanget) | Required explicit session ID |
| `session.plan.list` | [session](session.md#sessionplanlist) | Required explicit session ID |
| `session.active.plan.test.delete` | [session](session.md#sessionactiveplantestdelete) | Required explicit session ID |
| `session.preview` | [session](session.md#sessionpreview) | Session ID forbidden |
| `session.active.prompt.history.record` | [session](session.md#sessionactiveprompthistoryrecord) | Required explicit session ID |
| `session.active.prompt.submit` | [session](session.md#sessionactivepromptsubmit) | Required explicit session ID |
| `session.active.provider.capabilities.get` | [session](session.md#sessionactiveprovidercapabilitiesget) | Required explicit session ID |
| `session.active.provider.mcp.list` | [session](session.md#sessionactiveprovidermcplist) | Required explicit session ID |
| `session.active.provider.mock_response` | [session](session.md#sessionactiveprovidermock_response) | Required explicit session ID |
| `session.active.provider.model.list` | [session](session.md#sessionactiveprovidermodellist) | Required explicit session ID |
| `session.active.provider.skill.list` | [session](session.md#sessionactiveproviderskilllist) | Required explicit session ID |
| `session.active.question.answer_batch` | [session](session.md#sessionactivequestionanswer_batch) | Required explicit session ID |
| `session.active.question.answer` | [session](session.md#sessionactivequestionanswer) | Required explicit session ID |
| `session.active.question.continue` | [session](session.md#sessionactivequestioncontinue) | Required explicit session ID |
| `session.active.question.skip` | [session](session.md#sessionactivequestionskip) | Required explicit session ID |
| `session.active.rename` | [session](session.md#sessionactiverename) | Required explicit session ID |
| `session.resume` | [session](session.md#sessionresume) | Required explicit session ID |
| `session.active.state.get` | [session](session.md#sessionactivestateget) | Required explicit session ID |
| `session.active.task.get` | [session](session.md#sessionactivetaskget) | Required explicit session ID |
| `session.trace.clear` | [session](session.md#sessiontraceclear) | Required explicit session ID |
| `session.active.turn.cancel` | [session](session.md#sessionactiveturncancel) | Required explicit session ID |
| `session.active.turn.interrupt` | [session](session.md#sessionactiveturninterrupt) | Required explicit session ID |
| `session.active.turn.steer` | [session](session.md#sessionactiveturnsteer) | Required explicit session ID |
| `settings.get` | [shared](shared.md#settingsget) | Optional explicit session ID |
| `settings.import.apply` | [shared](shared.md#settingsimportapply) | Optional explicit session ID |
| `settings.import.preview` | [shared](shared.md#settingsimportpreview) | Optional explicit session ID |
| `settings.mcp.set_enabled` | [shared](shared.md#settingsmcpset_enabled) | Optional explicit session ID |
| `settings.skill.set_enabled` | [shared](shared.md#settingsskillset_enabled) | Optional explicit session ID |
| `settings.update` | [shared](shared.md#settingsupdate) | Optional explicit session ID |
| `review.thread.list` | [session](session.md#reviewthreadlist) | Session ID forbidden |
| `review.thread.update` | [session](session.md#reviewthreadupdate) | Session ID forbidden |
| `status.change.list` | [session](session.md#statuschangelist) | Session ID forbidden |
| `text.correct` | [text](text.md#textcorrect) | Session ID forbidden |
| `text.initialize` | [text](text.md#textinitialize) | Session ID forbidden |
| `thread.archive` | [session](session.md#threadarchive) | Required receiving session ID |
| `thread.exchange.list` | [session](session.md#threadexchangelist) | Required discussion fork or receiving session ID |
| `thread.list` | [session](session.md#threadlist) | Session ID forbidden |
| `thread.open` | [session](session.md#threadopen) | Required originating session ID |
| `thread.status.get` | [session](session.md#threadstatusget) | Required discussion fork or receiving session ID |
