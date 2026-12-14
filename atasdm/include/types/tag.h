/*!
 * \file tag.h
 * \brief Definitions for all the Tag types required
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_TAG_H
#define ASDMLIB_TYPES_TAG_H

/*!
 * \brief The maximum length of a Tag string
 */
#define TAG_LENGTH 1000

/*!
 * \brief A macro to define a Tag that can be reused and doesn't
 *        show up as a compatible type in _Generic macros
 */
#define TAGTYPE union { int id; }

/*
 * We have different typedefs for each type of
 * ID so we can simplify the code.
 * The following (apart from the generic) should be sorted into
 * alphabetical order.
 */
/*!
 * \brief Sometimes a generic tag type will be useful
 */
typedef TAGTYPE Tag;

/*!
 * \brief The tag for an antenna identifier
 */
typedef TAGTYPE AntennaTag;
/*!
 * \brief The prefix used for an Antenna
 */
#define ANTENNATAG_PREFIX "Antenna"

/*!
 * \brief The tag for a configuration description identifier
 */
typedef TAGTYPE ConfigDescriptionTag;
/*!
 * \brief The prefix used for a ConfigDescriptionTag
 */
#define CONFIGDESCRIPTIONTAG_PREFIX "ConfigDescription"

/*!
 * \brief The tag for a correlator mode identifier
 */
typedef TAGTYPE CorrelatorModeTag;
/*!
 * \brief The prefix used for a CorrelatorModeTag
 */
#define CORRELATORMODETAG_PREFIX "CorrelatorMode"

/*!
 * \brief The tag for a data description identifier
 */
typedef TAGTYPE DataDescriptionTag;
/*!
 * \brief The prefix used for a DataDescriptionTag
 */
#define DATADESCRIPTIONTAG_PREFIX "DataDescription"

/*!
 * \brief The tag for an execution block identifier
 */
typedef TAGTYPE ExecBlockTag;
/*!
 * \brief The prefix used for an ExecBlockTag
 */
#define EXECBLOCKTAG_PREFIX "ExecBlock"

/*!
 * \brief The tag for a field identifier
 */
typedef TAGTYPE FieldTag;
/*!
 * \brief The prefix used for a FieldTag
 */
#define FIELDTAG_PREFIX "Field"

/*!
 * \brief The tag for a flag identifier
 */
typedef TAGTYPE FlagTag;
/*!
 * \brief The prefix used for a FlagTag
 */
#define FLAGTAG_PREFIX "Flag"

/*!
 * \brief The tag for a holography identifier
 */
typedef TAGTYPE HolographyTag;
/*!
 * \brief The prefix used for a HolographyTag
 */
#define HOLOGRAPHYTAG_PREFIX "Holography"

/*!
 * \brief The tag for a polarization identifier
 */
typedef TAGTYPE PolarizationTag;
/*!
 * \brief The prefix used for a PolarizationTag
 */
#define POLARIZATIONTAG_PREFIX "Polarization"

/*!
 * \brief The tag for a processor identifier
 */
typedef TAGTYPE ProcessorTag;
/*!
 * \brief The prefix used for a ProcessorTag
 */
#define PROCESSORTAG_PREFIX "Processor"

/*!
 * \brief The tag used for a receiver
 */
typedef TAGTYPE ReceiverTag;
/*!
 * \brief The prefix used for a scheduling block summary
 */
#define RECEIVERTAG_PREFIX "Receiver"

/*!
 * \brief The tag used for a scheduling block summary
 */
typedef TAGTYPE SBSummaryTag;
/*!
 * \brief The prefix used for a scheduling block summary
 */
#define SBSUMMARYTAG_PREFIX "SBSummary"

/*!
 * \brief The tag used for a spectral window
 */
typedef TAGTYPE SpectralWindowTag;
/*!
 * \brief The prefix used for a spectral window
 */
#define SPECTRALWINDOWTAG_PREFIX "SpectralWindow"

/*!
 * \brief The tag for a state identifier
 */
typedef TAGTYPE StateTag;
/*!
 * \brief The prefix used for a StateTag
 */
#define STATETAG_PREFIX "State"

/*!
 * \brief The tag for a station identifier
 */
typedef TAGTYPE StationTag;
/*!
 * \brief The prefix used for a Station
 */
#define STATIONTAG_PREFIX "Station"

/*!
 * \brief The tag for a switchcycle identifier
 */
typedef TAGTYPE SwitchCycleTag;
/*!
 * \brief The prefix used for a Station
 */
#define SWITCHCYCLETAG_PREFIX "SwitchCycle"

/*!
 * \brief A tag name creation macro
 */
#define TAGNAME(_s, _l, _v)						\
  snprintf(_s, _l, "%s_%d",						\
	   _Generic((_v),						\
		    AntennaTag: ANTENNATAG_PREFIX,			\
		    ConfigDescriptionTag: CONFIGDESCRIPTIONTAG_PREFIX,	\
		    CorrelatorModeTag: CORRELATORMODETAG_PREFIX,	\
		    DataDescriptionTag: DATADESCRIPTIONTAG_PREFIX,	\
		    ExecBlockTag: EXECBLOCKTAG_PREFIX,			\
		    FieldTag: FIELDTAG_PREFIX,				\
		    FlagTag: FLAGTAG_PREFIX,				\
		    HolographyTag: HOLOGRAPHYTAG_PREFIX,		\
		    PolarizationTag: POLARIZATIONTAG_PREFIX,		\
		    ProcessorTag: PROCESSORTAG_PREFIX,			\
		    ReceiverTag: RECEIVERTAG_PREFIX,			\
		    SBSummaryTag: SBSUMMARYTAG_PREFIX,			\
                    SpectralWindowTag: SPECTRALWINDOWTAG_PREFIX,	\
		    StateTag: STATETAG_PREFIX,				\
		    StationTag: STATIONTAG_PREFIX,			\
		    SwitchCycleTag: SWITCHCYCLETAG_PREFIX,		\
		    default: "Unknown"),				\
           _v.id)

/*!
 * \brief A tag name creation macro with an ID modifier
 */
#define TAGNAME_MOD(_s, _l, _v, _m)					\
  snprintf(_s, _l, "%s_%d",						\
	   _Generic((_v),						\
		    AntennaTag: ANTENNATAG_PREFIX,			\
		    ConfigDescriptionTag: CONFIGDESCRIPTIONTAG_PREFIX,	\
		    CorrelatorModeTag: CORRELATORMODETAG_PREFIX,	\
		    DataDescriptionTag: DATADESCRIPTIONTAG_PREFIX,	\
		    ExecBlockTag: EXECBLOCKTAG_PREFIX,			\
		    FieldTag: FIELDTAG_PREFIX,				\
		    FlagTag: FLAGTAG_PREFIX,				\
		    HolographyTag: HOLOGRAPHYTAG_PREFIX,		\
		    PolarizationTag: POLARIZATIONTAG_PREFIX,		\
		    ProcessorTag: PROCESSORTAG_PREFIX,			\
		    ReceiverTag: RECEIVERTAG_PREFIX,			\
		    SBSummaryTag: SBSUMMARYTAG_PREFIX,			\
                    SpectralWindowTag: SPECTRALWINDOWTAG_PREFIX,	\
		    StateTag: STATETAG_PREFIX,				\
		    StationTag: STATIONTAG_PREFIX,			\
		    SwitchCycleTag: SWITCHCYCLETAG_PREFIX,		\
		    default: "Unknown"),				\
	     ( _v.id + _m))


#endif
