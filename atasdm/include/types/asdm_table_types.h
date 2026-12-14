/*!
 * \file asdm_table_types.h
 * \brief The definition of the asdm_table_types_t enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_ASDM_TABLE_TYPES_H
#define ASDMLIB_TYPES_ASDM_TABLE_TYPES_H

/*!
 * \brief The tables we know about as an enumeration
 *
 * This should be listed in the order that they should appear as summaries
 * in the ASDM.xml file. That is, ASDM should always be first, Main should
 * always be second, and the other tables should be in alphabetical order.
 */
typedef enum asdm_table_types_e {
  /*!
   * \brief The ASDM table
   */
  ASDM_TABLE_TYPE_ASDM = 0,
  /*!
   * \brief The Main table
   */
  ASDM_TABLE_TYPE_MAIN,
  /*!
   * \brief The Antenna table
   */
  ASDM_TABLE_TYPE_ANTENNA,
  /*!
   * \brief The ConfigDescription table
   */
  ASDM_TABLE_TYPE_CONFIGDESCRIPTION,
  /*!
   * \brief The CorrelatorMode table
   */
  ASDM_TABLE_TYPE_CORRELATORMODE,
  /*!
   * \brief The DataDescription table
   */
  ASDM_TABLE_TYPE_DATADESCRIPTION,
  /*!
   * \brief The ExecBlock table
   */
  ASDM_TABLE_TYPE_EXECBLOCK,
  /*!
   * \brief The Feed table
   */
  ASDM_TABLE_TYPE_FEED,
  /*!
   * \brief The Field table
   */
  ASDM_TABLE_TYPE_FIELD,
  /*!
   * \brief The Flag table
   */
  ASDM_TABLE_TYPE_FLAG,
  /*!
   * \brief The Polarization table
   */
  ASDM_TABLE_TYPE_POLARIZATION,
  /*!
   * \brief The Processor table
   */
  ASDM_TABLE_TYPE_PROCESSOR,
  /*!
   * \brief The Receiver table
   */
  ASDM_TABLE_TYPE_RECEIVER,
  /*!
   * \brief The SBSummary table
   */
  ASDM_TABLE_TYPE_SBSUMMARY,
  /*!
   * \brief The Scan table
   */
  ASDM_TABLE_TYPE_SCAN,
  /*!
   * \brief The Source table
   */
  ASDM_TABLE_TYPE_SOURCE,
  /*!
   * \brief The SpectralWindow table
   */
  ASDM_TABLE_TYPE_SPECTRALWINDOW,
  /*!
   * \brief The State table
   */
  ASDM_TABLE_TYPE_STATE,
  /*!
   * \brief The Station table
   */
  ASDM_TABLE_TYPE_STATION,
  /*!
   * \brief The Subscan table
   */
  ASDM_TABLE_TYPE_SUBSCAN,
  /*!
   * \brief The SwitchCycle table
   */
  ASDM_TABLE_TYPE_SWITCHCYCLE,
  /*!
   * \brief The SysCal table
   */
  ASDM_TABLE_TYPE_SYSCAL,
  /*!
   * \brief The SysPower table
   */
  ASDM_TABLE_TYPE_SYSPOWER,
  /*!
   * \brief The Weather table
   */
  ASDM_TABLE_TYPE_WEATHER,
  /*!
   * \brief This last element allows us to work out the number
   *        of tables we know about
   */
  ASDM_TABLE_TYPE_COUNT
} asdm_table_types_t;

/*!
 * \brief The entity strings corresponding to the table types enumeration
 */
#define ASDM_TABLE_TYPE_STRINGS                                             \
  {                                                                         \
    "ASDM", "MainTable", "AntennaTable", "ConfigDescriptionTable",          \
        "CorrelatorModeTable", "DataDescriptionTable", "ExecBlockTable",    \
        "FeedTable", "FieldTable", "FlagTable", "PolarizationTable",        \
        "ProcessorTable", "ReceiverTable", "SBSummaryTable", "ScanTable",   \
        "SourceTable", "SpectralWindowTable", "StateTable", "StationTable", \
      "SubscanTable", "SwitchCycleTable", "SysCalTable", "SysPowerTable", "WeatherTable" \
      }


/*!
 * \brief The file name strings corresponding to the table types enumeration
 */
#define ASDM_TABLE_TYPE_FILES                                         \
  {                                                                   \
    "ASDM", "Main", "Antenna", "ConfigDescription", "CorrelatorMode", \
        "DataDescription", "ExecBlock", "Feed", "Field", "Flag",      \
        "Polarization", "Processor", "Receiver", "SBSummary", "Scan", \
        "Source", "SpectralWindow", "State", "Station", "Subscan",    \
      "SwitchCycle", "SysCal", "SysPower", "Weather"		      \
  }

#endif
