# Package index

## Recordings and assays

- [`PhysioExperiment()`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioExperiment.md)
  : Construct a PhysioExperiment object
- [`PhysioExperiment-class`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioExperiment-class.md)
  : PhysioExperiment class definition
- [`defaultAssay()`](https://x-biosignal.github.io/PhysioExperiment/reference/defaultAssay.md)
  : Retrieve the default assay name
- [`duration()`](https://x-biosignal.github.io/PhysioExperiment/reference/duration.md)
  : Get signal duration
- [`samplingRate()`](https://x-biosignal.github.io/PhysioExperiment/reference/samplingRate.md)
  [`` `samplingRate<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/samplingRate.md)
  : Accessors for PhysioExperiment
- [`assaySamplingRates()`](https://x-biosignal.github.io/PhysioExperiment/reference/assaySamplingRates.md)
  : Per-assay sampling rates
- [`setAssaySamplingRate()`](https://x-biosignal.github.io/PhysioExperiment/reference/setAssaySamplingRate.md)
  : Set the sampling rate of a specific assay
- [`inheritAssaySamplingRate()`](https://x-biosignal.github.io/PhysioExperiment/reference/inheritAssaySamplingRate.md)
  : Propagate the sampling rate of a derived assay
- [`cbindPhysio()`](https://x-biosignal.github.io/PhysioExperiment/reference/cbindPhysio.md)
  : Combine PhysioExperiment objects by channels
- [`rbindPhysio()`](https://x-biosignal.github.io/PhysioExperiment/reference/rbindPhysio.md)
  : Combine PhysioExperiment objects by time
- [`extractWindow()`](https://x-biosignal.github.io/PhysioExperiment/reference/extractWindow.md)
  : Extract time window
- [`asMultiAssayExperiment()`](https://x-biosignal.github.io/PhysioExperiment/reference/asMultiAssayExperiment.md)
  : Coerce a PhysioLongitudinal to a MultiAssayExperiment
- [`asMSKTracker()`](https://x-biosignal.github.io/PhysioExperiment/reference/asMSKTracker.md)
  : Bridge a longitudinal container to a PhysioMSKNet tracker
- [`readPhysioRDS()`](https://x-biosignal.github.io/PhysioExperiment/reference/readPhysioRDS.md)
  : Read a saved object, migrating a pre-unification container

## Subsetting and display

- [`` `[`( ``*`<PhysioExperiment>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/sub-PhysioExperiment-ANY-ANY-ANY-method.md)
  : Subset PhysioExperiment by time indices
- [`as.data.frame(`*`<PhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/as.data.frame-PhysioExperiment-method.md)
  : Coerce to data.frame
- [`dim(`*`<PhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/dim-PhysioExperiment-method.md)
  : Dim method for PhysioExperiment
- [`length(`*`<PhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/length-PhysioExperiment-method.md)
  : Length method for PhysioExperiment
- [`show(`*`<PhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/show-PhysioExperiment-method.md)
  : S4 Methods for PhysioExperiment
- [`summary(`*`<PhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/summary-PhysioExperiment-method.md)
  : Summary statistics for PhysioExperiment

## Channels and electrodes

- [`channelInfo()`](https://x-biosignal.github.io/PhysioExperiment/reference/channelInfo.md)
  : Channel information management for PhysioExperiment
- [`` `channelInfo<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/channelInfo-set.md)
  : Set channel information
- [`channelNames()`](https://x-biosignal.github.io/PhysioExperiment/reference/channelNames.md)
  : Get channel names/labels
- [`` `channelNames<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/channelNames-set.md)
  : Set channel names/labels
- [`nChannels()`](https://x-biosignal.github.io/PhysioExperiment/reference/nChannels.md)
  : Get number of channels
- [`pickChannels()`](https://x-biosignal.github.io/PhysioExperiment/reference/pickChannels.md)
  : Pick specific channels
- [`dropChannels()`](https://x-biosignal.github.io/PhysioExperiment/reference/dropChannels.md)
  : Drop channels
- [`renameChannels()`](https://x-biosignal.github.io/PhysioExperiment/reference/renameChannels.md)
  : Rename channels
- [`setChannelTypes()`](https://x-biosignal.github.io/PhysioExperiment/reference/setChannelTypes.md)
  : Set channel types
- [`setChannelUnits()`](https://x-biosignal.github.io/PhysioExperiment/reference/setChannelUnits.md)
  : Set channel units
- [`getChannelsByType()`](https://x-biosignal.github.io/PhysioExperiment/reference/getChannelsByType.md)
  : Get channels by type
- [`setElectrodePositions()`](https://x-biosignal.github.io/PhysioExperiment/reference/setElectrodePositions.md)
  : Set electrode positions
- [`getElectrodePositions()`](https://x-biosignal.github.io/PhysioExperiment/reference/getElectrodePositions.md)
  : Get electrode positions
- [`applyMontage()`](https://x-biosignal.github.io/PhysioExperiment/reference/applyMontage.md)
  : Apply standard montage
- [`getReference()`](https://x-biosignal.github.io/PhysioExperiment/reference/getReference.md)
  : Get reference electrode
- [`setReference()`](https://x-biosignal.github.io/PhysioExperiment/reference/setReference.md)
  : Set reference electrode

## Events and queries

- [`PhysioEvents()`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioEvents.md)
  : Create a PhysioEvents object
- [`PhysioEvents-class`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioEvents-class.md)
  : Event management for PhysioExperiment
- [`show(`*`<PhysioEvents>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/show-PhysioEvents-method.md)
  : Show method for PhysioEvents
- [`getEvents()`](https://x-biosignal.github.io/PhysioExperiment/reference/getEvents.md)
  : Get events from a PhysioExperiment object
- [`setEvents()`](https://x-biosignal.github.io/PhysioExperiment/reference/setEvents.md)
  : Set events for a PhysioExperiment object
- [`addEvents()`](https://x-biosignal.github.io/PhysioExperiment/reference/addEvents.md)
  : Add events to a PhysioExperiment object
- [`removeEvents()`](https://x-biosignal.github.io/PhysioExperiment/reference/removeEvents.md)
  : Remove events from a PhysioExperiment object
- [`nEvents()`](https://x-biosignal.github.io/PhysioExperiment/reference/nEvents.md)
  : Get number of events
- [`eventQuery()`](https://x-biosignal.github.io/PhysioExperiment/reference/eventQuery.md)
  : Create an EventQuery from a PhysioExperiment
- [`EventQuery-class`](https://x-biosignal.github.io/PhysioExperiment/reference/EventQuery-class.md)
  : EventQuery class for composable event filtering
- [`filterType()`](https://x-biosignal.github.io/PhysioExperiment/reference/filterType.md)
  : Filter events by type
- [`filterValue()`](https://x-biosignal.github.io/PhysioExperiment/reference/filterValue.md)
  : Filter events by value
- [`resolveQuery()`](https://x-biosignal.github.io/PhysioExperiment/reference/resolveQuery.md)
  : Resolve an EventQuery to get filtered events

## Time and missing samples

- [`timeIndex()`](https://x-biosignal.github.io/PhysioExperiment/reference/timeIndex.md)
  : Time index helper
- [`timeWindow()`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md)
  : Select a time window across all streams
- [`samplesToTime()`](https://x-biosignal.github.io/PhysioExperiment/reference/samplesToTime.md)
  : Convert sample indices to times
- [`timeToSamples()`](https://x-biosignal.github.io/PhysioExperiment/reference/timeToSamples.md)
  : Convert event times to sample indices
- [`hasMeasuredTimes()`](https://x-biosignal.github.io/PhysioExperiment/reference/hasMeasuredTimes.md)
  : Does a stream carry measured sample times?
- [`detectGaps()`](https://x-biosignal.github.io/PhysioExperiment/reference/detectGaps.md)
  : Gaps in a series of sample times
- [`hasNA()`](https://x-biosignal.github.io/PhysioExperiment/reference/hasNA.md)
  : Check if data contains any NA values
- [`checkNA()`](https://x-biosignal.github.io/PhysioExperiment/reference/checkNA.md)
  : Check for NA values in assay data
- [`naSummary()`](https://x-biosignal.github.io/PhysioExperiment/reference/naSummary.md)
  : Get NA summary for all assays
- [`handleNA()`](https://x-biosignal.github.io/PhysioExperiment/reference/handleNA.md)
  : Handle NA values in signal data
- [`replaceNA()`](https://x-biosignal.github.io/PhysioExperiment/reference/replaceNA.md)
  : Replace NA values in assay
- [`fillEdgeNA()`](https://x-biosignal.github.io/PhysioExperiment/reference/fillEdgeNA.md)
  : Fill NA values at edges

## Multiple streams and sampling rates

- [`MultiPhysioExperiment()`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md)
  [`MultiRatePhysioExperiment()`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md)
  : Construct a MultiPhysioExperiment
- [`MultiPhysioExperiment-class`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment-class.md)
  : Multimodal container for PhysioExperiment streams
- [`length(`*`<MultiPhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment-methods.md)
  [`names(`*`<MultiPhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment-methods.md)
  [`` `[[`( ``*`<MultiPhysioExperiment>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment-methods.md)
  [`dim(`*`<MultiPhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment-methods.md)
  [`show(`*`<MultiPhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment-methods.md)
  : Display, size and stream-extraction methods for
  MultiPhysioExperiment
- [`MultiRatePhysioExperiment-class`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiRatePhysioExperiment-class.md)
  : Legacy multi-rate container
- [`` `[`( ``*`<MultiPhysioExperiment>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/sub-MultiPhysioExperiment-ANY-ANY-ANY-method.md)
  : Subset a MultiPhysioExperiment by time and stream
- [`nStreams()`](https://x-biosignal.github.io/PhysioExperiment/reference/nStreams.md)
  : Number of streams
- [`streams()`](https://x-biosignal.github.io/PhysioExperiment/reference/streams.md)
  [`` `streams<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/streams.md)
  : Access the streams of a MultiPhysioExperiment
- [`streamNames()`](https://x-biosignal.github.io/PhysioExperiment/reference/streamNames.md)
  : Names of the streams
- [`streamRates()`](https://x-biosignal.github.io/PhysioExperiment/reference/streamRates.md)
  : Per-stream sampling rates
- [`streamTimeIndex()`](https://x-biosignal.github.io/PhysioExperiment/reference/streamTimeIndex.md)
  : Sample times of a stream on the shared clock
- [`streamCoverage()`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
  : Coverage of a time span by a stream's samples
- [`commonClock()`](https://x-biosignal.github.io/PhysioExperiment/reference/commonClock.md)
  : The shared clock
- [`alignStreams()`](https://x-biosignal.github.io/PhysioExperiment/reference/alignStreams.md)
  : Align all streams to the reference rate
- [`resampleToCommon()`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md)
  : Resample all streams onto a single common-rate view

## Cohorts and follow-up

- [`PhysioCohort()`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioCohort.md)
  : Construct a PhysioCohort
- [`PhysioCohort-class`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioCohort-class.md)
  : Multi-subject cohort / study container
- [`length(`*`<PhysioCohort>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioCohort-methods.md)
  [`` `[`( ``*`<PhysioCohort>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioCohort-methods.md)
  [`show(`*`<PhysioCohort>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioCohort-methods.md)
  : Size, subsetting and display for PhysioCohort
- [`PhysioLongitudinal()`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioLongitudinal.md)
  : Construct a PhysioLongitudinal container
- [`PhysioLongitudinal-class`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioLongitudinal-class.md)
  : Longitudinal subject/session container
- [`length(`*`<PhysioLongitudinal>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioLongitudinal-methods.md)
  [`` `[`( ``*`<PhysioLongitudinal>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioLongitudinal-methods.md)
  [`show(`*`<PhysioLongitudinal>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioLongitudinal-methods.md)
  : Display, size and subsetting for PhysioLongitudinal
- [`design(`*`<PhysioLongitudinal>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/design.md)
  [`` `design<-`( ``*`<PhysioLongitudinal>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/design.md)
  : The design schema of a PhysioLongitudinal
- [`cohortData()`](https://x-biosignal.github.io/PhysioExperiment/reference/cohortData.md)
  [`` `cohortData<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/cohortData.md)
  : Subject-level metadata table of a PhysioCohort
- [`cohortDesign()`](https://x-biosignal.github.io/PhysioExperiment/reference/cohortDesign.md)
  : Long design table of a cohort (subjects x sessions)
- [`addSubject()`](https://x-biosignal.github.io/PhysioExperiment/reference/addSubject.md)
  : Add a subject to a PhysioCohort
- [`subject()`](https://x-biosignal.github.io/PhysioExperiment/reference/subject.md)
  : Retrieve a single subject's longitudinal record by id
- [`subjectData()`](https://x-biosignal.github.io/PhysioExperiment/reference/subjectData.md)
  [`` `subjectData<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/subjectData.md)
  : Subject-level metadata
- [`subjectIds()`](https://x-biosignal.github.io/PhysioExperiment/reference/subjectIds.md)
  [`nSubjects()`](https://x-biosignal.github.io/PhysioExperiment/reference/subjectIds.md)
  [`groups()`](https://x-biosignal.github.io/PhysioExperiment/reference/subjectIds.md)
  : Subject ids, subject count and group labels of a PhysioCohort
- [`subjects()`](https://x-biosignal.github.io/PhysioExperiment/reference/subjects.md)
  [`` `subjects<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/subjects.md)
  : Subjects of a PhysioCohort
- [`subsetCohort()`](https://x-biosignal.github.io/PhysioExperiment/reference/subsetCohort.md)
  : Subset a PhysioCohort by group (or a predicate on colData)
- [`addSession()`](https://x-biosignal.github.io/PhysioExperiment/reference/addSession.md)
  : Add a session to a PhysioLongitudinal
- [`session()`](https://x-biosignal.github.io/PhysioExperiment/reference/session.md)
  : Retrieve a single session by visit label or id
- [`sessions()`](https://x-biosignal.github.io/PhysioExperiment/reference/sessions.md)
  [`` `sessions<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/sessions.md)
  : Access the sessions of a PhysioLongitudinal
- [`recordings()`](https://x-biosignal.github.io/PhysioExperiment/reference/recordings.md)
  : The recordings held by a trial set
- [`recordingMap()`](https://x-biosignal.github.io/PhysioExperiment/reference/recordingMap.md)
  [`` `recordingMap<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/recordingMap.md)
  : How trials map onto recordings

## Trials, waveforms and features

- [`trial()`](https://x-biosignal.github.io/PhysioExperiment/reference/trial.md)
  : Extract one trial
- [`trials()`](https://x-biosignal.github.io/PhysioExperiment/reference/trials.md)
  [`` `trials<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/trials.md)
  : Trials recorded in a container
- [`trialSet()`](https://x-biosignal.github.io/PhysioExperiment/reference/trialSet.md)
  : Hold several independently recorded trials together
- [`trialIntervals()`](https://x-biosignal.github.io/PhysioExperiment/reference/trialIntervals.md)
  [`` `trialIntervals<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/trialIntervals.md)
  : Trial intervals on a stream
- [`trialCoverage()`](https://x-biosignal.github.io/PhysioExperiment/reference/trialCoverage.md)
  : Coverage of one trial across every stream it names
- [`elapsedBetweenTrials()`](https://x-biosignal.github.io/PhysioExperiment/reference/elapsedBetweenTrials.md)
  : Elapsed time between two trials
- [`subjectTrials()`](https://x-biosignal.github.io/PhysioExperiment/reference/subjectTrials.md)
  : Every trial of one subject, across sessions
- [`cohortTrials()`](https://x-biosignal.github.io/PhysioExperiment/reference/cohortTrials.md)
  : Every trial in a cohort
- [`aggregateTrials()`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrials.md)
  : Aggregate per-trial features, choosing what counts as a trial
- [`aggregateTrialWaveforms()`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrialWaveforms.md)
  : Align and average trial waveforms through the experimental hierarchy
- [`extractTrialFeatures()`](https://x-biosignal.github.io/PhysioExperiment/reference/extractTrialFeatures.md)
  : Extract scalar trial features across sessions and participants
- [`aggregatePhysioFeatures()`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md)
  : Aggregate features through trial, session, subject and cohort levels

## Harmonization

- [`harmonize()`](https://x-biosignal.github.io/PhysioExperiment/reference/harmonize.md)
  : Harmonize channels, reference and montage across sessions
- [`harmonizeChannels()`](https://x-biosignal.github.io/PhysioExperiment/reference/harmonizeChannels.md)
  : Harmonize channels across sessions
- [`harmonizeMontage()`](https://x-biosignal.github.io/PhysioExperiment/reference/harmonizeMontage.md)
  : Harmonize the montage across sessions
- [`harmonizeReference()`](https://x-biosignal.github.io/PhysioExperiment/reference/harmonizeReference.md)
  : Harmonize the reference across sessions
- [`harmonizeReport()`](https://x-biosignal.github.io/PhysioExperiment/reference/harmonizeReport.md)
  : Report the channels dropped / renamed per session by harmonization

## Biomarkers and normative references

- [`PhysioBiomarker()`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioBiomarker.md)
  : Construct a PhysioBiomarker
- [`show(`*`<PhysioBiomarker>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/PhysioBiomarker-class.md)
  : PhysioBiomarker: a single computed biomarker with metadata
- [`physioBiomarker()`](https://x-biosignal.github.io/PhysioExperiment/reference/physioBiomarker-constructor.md)
  : Construct a reliability-characterised biomarker
- [`is.PhysioBiomarker()`](https://x-biosignal.github.io/PhysioExperiment/reference/is.PhysioBiomarker.md)
  : Test whether an object is a PhysioBiomarker
- [`as.data.frame(`*`<PhysioBiomarker>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/as.data.frame.PhysioBiomarker.md)
  : Coerce a PhysioBiomarker to a one-row data.frame
- [`format(`*`<PhysioBiomarker>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/format.PhysioBiomarker.md)
  : Format a PhysioBiomarker as a compact string
- [`NormativeReference()`](https://x-biosignal.github.io/PhysioExperiment/reference/NormativeReference.md)
  : Construct a NormativeReference
- [`show(`*`<NormativeReference>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/NormativeReference-class.md)
  : NormativeReference: stratified normative values for a metric
- [`zScore()`](https://x-biosignal.github.io/PhysioExperiment/reference/NormativeReference-compare.md)
  [`percentPredicted()`](https://x-biosignal.github.io/PhysioExperiment/reference/NormativeReference-compare.md)
  : Normative comparisons for an observed value
- [`normativeLookup()`](https://x-biosignal.github.io/PhysioExperiment/reference/normativeLookup.md)
  : Look up normative values for a biomarker

## Reliability and effect sizes

- [`icc()`](https://x-biosignal.github.io/PhysioExperiment/reference/icc.md)
  : Intraclass Correlation Coefficient (ICC)
- [`sem()`](https://x-biosignal.github.io/PhysioExperiment/reference/sem.md)
  : Standard Error of Measurement (SEM)
- [`mdc()`](https://x-biosignal.github.io/PhysioExperiment/reference/mdc.md)
  : Minimal Detectable Change (MDC)
- [`changeScores()`](https://x-biosignal.github.io/PhysioExperiment/reference/changeScores.md)
  : Per-visit change scores across a longitudinal container
- [`blandAltman()`](https://x-biosignal.github.io/PhysioExperiment/reference/blandAltman.md)
  : Bland-Altman Analysis for Method Agreement
- [`cohensD()`](https://x-biosignal.github.io/PhysioExperiment/reference/cohensD.md)
  : Cohen's d Effect Size
- [`etaSquared()`](https://x-biosignal.github.io/PhysioExperiment/reference/etaSquared.md)
  : Eta-Squared Effect Size
- [`waveformCMC()`](https://x-biosignal.github.io/PhysioExperiment/reference/waveformCMC.md)
  : Coefficient of multiple correlation for repeated waveforms (Kadaba
  CMC)
- [`waveformICC()`](https://x-biosignal.github.io/PhysioExperiment/reference/waveformICC.md)
  : Pointwise intraclass correlation across the movement cycle
- [`waveformReliability()`](https://x-biosignal.github.io/PhysioExperiment/reference/waveformReliability.md)
  : Waveform reliability report: CMC, ICC / SEM / MDC curves

## Circular statistics, functional data and connectivity

- [`circularSummary()`](https://x-biosignal.github.io/PhysioExperiment/reference/circularSummary.md)
  : Circular mean direction and spread
- [`circularLinearCorrelation()`](https://x-biosignal.github.io/PhysioExperiment/reference/circularLinearCorrelation.md)
  : Mardia's circular-linear correlation
- [`rayleighTest()`](https://x-biosignal.github.io/PhysioExperiment/reference/rayleighTest.md)
  : Rayleigh test for a preferred direction
- [`watsonWilliamsTest()`](https://x-biosignal.github.io/PhysioExperiment/reference/watsonWilliamsTest.md)
  : Watson-Williams test for equal mean directions
- [`fPCA()`](https://x-biosignal.github.io/PhysioExperiment/reference/fPCA.md)
  : Functional Data Analysis (FDA) for Biomechanics
- [`print(`*`<fpca_result>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/print.fpca_result.md)
  : Print fPCA result
- [`reconstructFPCA()`](https://x-biosignal.github.io/PhysioExperiment/reference/reconstructFPCA.md)
  : Reconstruct waveforms from fPCA
- [`registerCurves()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerCurves.md)
  : Curve registration (time warping)
- [`mvarFit()`](https://x-biosignal.github.io/PhysioExperiment/reference/mvarFit.md)
  : Fit an MVAR model (user-facing)
- [`mvarOrderSelect()`](https://x-biosignal.github.io/PhysioExperiment/reference/mvarOrderSelect.md)
  : MVAR model-order selection by AIC / BIC
- [`mvarTransfer()`](https://x-biosignal.github.io/PhysioExperiment/reference/mvarTransfer.md)
  : MVAR transfer function and spectra (user-facing)
- [`wpliEstimate()`](https://x-biosignal.github.io/PhysioExperiment/reference/wpliEstimate.md)
  : Weighted phase-lag index estimator (raw and debiased)

## Analysis results and provenance

- [`AnalysisResult()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult.md)
  : Construct an AnalysisResult
- [`show(`*`<AnalysisResult>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-class.md)
  : AnalysisResult: a uniform container for ecosystem analysis outputs
- [`resultType()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-accessors.md)
  [`resultValue()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-accessors.md)
  [`biomarkerValue()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-accessors.md)
  : Accessors for analysis results
- [`estimateOf()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-carrier.md)
  [`uncertaintyOf()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-carrier.md)
  [`provenanceOf()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-carrier.md)
  [`estimandOf()`](https://x-biosignal.github.io/PhysioExperiment/reference/AnalysisResult-carrier.md)
  : Estimand / uncertainty carrier accessors
- [`provenance()`](https://x-biosignal.github.io/PhysioExperiment/reference/provenance.md)
  [`` `provenance<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/provenance.md)
  : Provenance / audit trail for PhysioExperiment objects
- [`provenanceHash()`](https://x-biosignal.github.io/PhysioExperiment/reference/provenanceHash.md)
  : Deterministic hash of the provenance audit trail
- [`addProvenance()`](https://x-biosignal.github.io/PhysioExperiment/reference/addProvenance.md)
  : Append a provenance step, capturing an optional seed
- [`appendProvenance()`](https://x-biosignal.github.io/PhysioExperiment/reference/appendProvenance.md)
  : Append a provenance activity
- [`recordActivity()`](https://x-biosignal.github.io/PhysioExperiment/reference/recordActivity.md)
  : Record a PROV activity around an operation
- [`logStep()`](https://x-biosignal.github.io/PhysioExperiment/reference/logStep.md)
  : Record an analysis step in the provenance log
- [`withProvenance()`](https://x-biosignal.github.io/PhysioExperiment/reference/withProvenance.md)
  : Carry a provenance log onto a derived object and record a step

## Plot styling

- [`theme_physio()`](https://x-biosignal.github.io/PhysioExperiment/reference/theme_physio.md)
  : A clean, accessible ggplot2 theme for x-biosignal figures
- [`physioPalette()`](https://x-biosignal.github.io/PhysioExperiment/reference/physioPalette.md)
  : Colorblind-safe palettes (qualitative, sequential, diverging)
- [`scale_color_physio()`](https://x-biosignal.github.io/PhysioExperiment/reference/scale_color_physio.md)
  [`scale_colour_physio()`](https://x-biosignal.github.io/PhysioExperiment/reference/scale_color_physio.md)
  [`scale_fill_physio()`](https://x-biosignal.github.io/PhysioExperiment/reference/scale_color_physio.md)
  : Colorblind-safe discrete colour / fill scales for ggplot2

## Registry and migration

- [`physio-registry`](https://x-biosignal.github.io/PhysioExperiment/reference/physio-registry.md)
  : PhysioExperiment plugin / registration API
- [`registerOperation()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerOperation.md)
  [`getOperation()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerOperation.md)
  [`availableOperations()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerOperation.md)
  [`unregisterOperation()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerOperation.md)
  : Register and dispatch named operations
- [`registerReader()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerReader.md)
  [`getReader()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerReader.md)
  [`availableReaders()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerReader.md)
  [`unregisterReader()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerReader.md)
  : Register and dispatch file readers
- [`registerWriter()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerWriter.md)
  [`getWriter()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerWriter.md)
  [`availableWriters()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerWriter.md)
  [`unregisterWriter()`](https://x-biosignal.github.io/PhysioExperiment/reference/registerWriter.md)
  : Register and dispatch file writers
- [`migrateContainer()`](https://x-biosignal.github.io/PhysioExperiment/reference/migrateContainer.md)
  [`updateObject(`*`<MultiPhysioExperiment>`*`)`](https://x-biosignal.github.io/PhysioExperiment/reference/migrateContainer.md)
  : Convert a pre-unification multimodal container
- [`experiments()`](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
  [`` `experiments<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
  [`modalities()`](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
  [`samplingRates()`](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
  [`nModalities()`](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
  [`alignment()`](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
  [`` `alignment<-`() ``](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
  : Legacy accessors for the multimodal container
- [`deprecate_physio()`](https://x-biosignal.github.io/PhysioExperiment/reference/deprecate_physio.md)
  **\[stable\]** : Emit a Physio-ecosystem deprecation warning or error
