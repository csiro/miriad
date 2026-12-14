/*!
 * \file correlatorname.h
 * \brief The definition of the CorrelatorName enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TYPES_CORRELATORNAME_H
#define ASDMLIB_TYPES_CORRELATORNAME_H

/*!
 * \brief The correlator name enumeration
 */
typedef enum {
  CORRELATORNAME_ALMA_ACA = 0,
  CORRELATORNAME_ALMA_ACASPEC,
  CORRELATORNAME_ALMA_BASELINE,
  CORRELATORNAME_ALMA_BASELINE_ATF,
  CORRELATORNAME_ALMA_BASELINE_PROTO_OSF,
  CORRELATORNAME_HERSCHEL,
  CORRELATORNAME_IRAM_PDB,
  CORRELATORNAME_IRAM_30M_VESPA,
  CORRELATORNAME_IRAM_WILMA,
  CORRELATORNAME_NRAO_VLA,
  CORRELATORNAME_NRAO_WIDAR,
  CORRELATORNAME_ATNF_CABB,
  CORRELATORNAME_ATNF_BIGCAT,
  /*!
   * \brief The count of correlator names
   */
  CORRELATORNAME_COUNT
} CorrelatorName;

/*!
 * \brief The string array for the correlator names
 */
#define CORRELATORNAME_STRINGS                                                 \
  {                                                                            \
    "ALMA_ACA", "ALMA_ACASPEC", "ALMA_BASELINE", "ALMA_BASELINE_ATF",          \
        "ALMA_BASELINE_PROTO_OSF", "HERSCHEL", "IRAM_PDB", "IRAM_30M_VESPA",   \
        "IRAM_WILMA", "NRAO_VLA", "NRAO_WIDAR", "ATNF_CABB", "ATNF_BIGCAT"     \
  }

#endif
