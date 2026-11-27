window.CE_COMPANION_DATA = {
  "metadata": {
    "sample_n": 994,
    "weighted_population": 408524,
    "primary_specification": "male + age + urban + edu2 + job + know2 + kids_13 + sec_home_owner + sec_social_net + sec_income",
    "barrier_specifications": {
      "secondhand": "male + age + urban + norm4_lifestyle + barrier_2hand_effort + barrier_2hand_available + barrier_2hand_secure + barrier_2hand_trust + motiv_2hand_cheap + motiv_2hand_easy + motiv_2hand_enviro + motiv_2hand_social",
      "repair": "male + age + urban + norm4_lifestyle + barrier_repair_effort + barrier_repair_available + barrier_repair_peer + barrier_repair_trust + motiv_repair_convinient + motiv_repair_easy + motiv_repair_enviro + motiv_repair_social",
      "recycle": "male + age + urban + norm4_lifestyle + barrier_recycle_effort + barrier_recycle_time + barrier_recycle_available + barrier_recycle_trust + motiv_recycle_cheap + motiv_recycle_easy + motiv_recycle_enviro + motiv_recycle_social"
    },
    "binary_threshold": "Never/Rarely = 0; Sometimes/Often = 1",
    "ci_method": "95% normal-based Wald intervals from survey design-based covariance",
    "ce6_project_label": "recycling",
    "ce6_publication_label": "upcycling",
    "raw_respondent_data_published": false
  },
  "frequencies": [
    {
      "outcome": "reduce",
      "response": "Never",
      "weighted_percent": 0.7631205,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "reduce",
      "response": "Rarely",
      "weighted_percent": 3.8371102,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "reduce",
      "response": "Sometimes",
      "weighted_percent": 19.2127144,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "reduce",
      "response": "Often",
      "weighted_percent": 76.187055,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "secondhand",
      "response": "Never",
      "weighted_percent": 22.6413795,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "secondhand",
      "response": "Rarely",
      "weighted_percent": 35.1856219,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "secondhand",
      "response": "Sometimes",
      "weighted_percent": 34.2365874,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "secondhand",
      "response": "Often",
      "weighted_percent": 7.9364112,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "repair",
      "response": "Never",
      "weighted_percent": 1.5458584,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "repair",
      "response": "Rarely",
      "weighted_percent": 8.031727,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "repair",
      "response": "Sometimes",
      "weighted_percent": 35.7763796,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "repair",
      "response": "Often",
      "weighted_percent": 54.646035,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "share",
      "response": "Never",
      "weighted_percent": 3.6106444,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "share",
      "response": "Rarely",
      "weighted_percent": 16.4998723,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "share",
      "response": "Sometimes",
      "weighted_percent": 41.0075907,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "share",
      "response": "Often",
      "weighted_percent": 38.8818926,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "donate",
      "response": "Never",
      "weighted_percent": 5.5276211,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "donate",
      "response": "Rarely",
      "weighted_percent": 17.7436167,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "donate",
      "response": "Sometimes",
      "weighted_percent": 44.649728,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "donate",
      "response": "Often",
      "weighted_percent": 32.0790341,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "recycle",
      "response": "Never",
      "weighted_percent": 24.0138454,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "recycle",
      "response": "Rarely",
      "weighted_percent": 33.6045108,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "recycle",
      "response": "Sometimes",
      "weighted_percent": 34.0835165,
      "n": 994,
      "weighted_population": 408523.9999987
    },
    {
      "outcome": "recycle",
      "response": "Often",
      "weighted_percent": 8.2981273,
      "n": 994,
      "weighted_population": 408523.9999987
    }
  ],
  "main": [
    {
      "outcome": "reduce",
      "predictor": "Men vs women",
      "odds_ratio": 1.3680985,
      "ci_low": 0.9894583,
      "ci_high": 1.8916346,
      "p_value": 0.0579786,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 1.5683199,
      "ci_low": 1.099292,
      "ci_high": 2.237465,
      "p_value": 0.0130603,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 1.5016635,
      "ci_low": 0.8916819,
      "ci_high": 2.5289213,
      "p_value": 0.1263001,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Urban vs rural",
      "odds_ratio": 1.0250977,
      "ci_low": 0.6825826,
      "ci_high": 1.5394844,
      "p_value": 0.9049033,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Higher vs lower education",
      "odds_ratio": 1.6135515,
      "ci_low": 1.1826809,
      "ci_high": 2.2013956,
      "p_value": 0.00254,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Part-time vs unemployed",
      "odds_ratio": 0.853261,
      "ci_low": 0.4988973,
      "ci_high": 1.4593272,
      "p_value": 0.5622157,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Full-time vs unemployed",
      "odds_ratio": 1.1272,
      "ci_low": 0.6977623,
      "ci_high": 1.8209349,
      "p_value": 0.6246224,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Higher vs lower CE knowledge",
      "odds_ratio": 1.1226663,
      "ci_low": 0.8301776,
      "ci_high": 1.5182049,
      "p_value": 0.4524291,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Children under 13 vs none",
      "odds_ratio": 1.5241736,
      "ci_low": 1.0278678,
      "ci_high": 2.2601206,
      "p_value": 0.0360194,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Home owner vs not",
      "odds_ratio": 1.4525312,
      "ci_low": 0.9775517,
      "ci_high": 2.158297,
      "p_value": 0.0646609,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Social network vs not",
      "odds_ratio": 1.1949178,
      "ci_low": 0.5614487,
      "ci_high": 2.5431149,
      "p_value": 0.6440138,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Sometimes sufficient income",
      "odds_ratio": 0.9975907,
      "ci_low": 0.6073843,
      "ci_high": 1.6384803,
      "p_value": 0.9923975,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "reduce",
      "predictor": "Sufficient vs insufficient income",
      "odds_ratio": 1.1656079,
      "ci_low": 0.7384359,
      "ci_high": 1.8398913,
      "p_value": 0.5105422,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Men vs women",
      "odds_ratio": 0.8413963,
      "ci_low": 0.6533283,
      "ci_high": 1.083602,
      "p_value": 0.1809228,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 0.5944988,
      "ci_low": 0.4484541,
      "ci_high": 0.7881048,
      "p_value": 0.0002998,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 0.4431734,
      "ci_low": 0.2986032,
      "ci_high": 0.6577381,
      "p_value": 0.0000535,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Urban vs rural",
      "odds_ratio": 0.8193577,
      "ci_low": 0.5927691,
      "ci_high": 1.1325608,
      "p_value": 0.2277087,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Higher vs lower education",
      "odds_ratio": 0.8176864,
      "ci_low": 0.6414434,
      "ci_high": 1.042354,
      "p_value": 0.1041514,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Part-time vs unemployed",
      "odds_ratio": 1.3235257,
      "ci_low": 0.8725577,
      "ci_high": 2.0075696,
      "p_value": 0.1872919,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Full-time vs unemployed",
      "odds_ratio": 1.0039384,
      "ci_low": 0.6917986,
      "ci_high": 1.4569159,
      "p_value": 0.9834946,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Higher vs lower CE knowledge",
      "odds_ratio": 1.3123918,
      "ci_low": 1.0252194,
      "ci_high": 1.6800034,
      "p_value": 0.0309555,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Children under 13 vs none",
      "odds_ratio": 2.0742293,
      "ci_low": 1.55261,
      "ci_high": 2.7710933,
      "p_value": 7.9395155e-07,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Home owner vs not",
      "odds_ratio": 1.0984402,
      "ci_low": 0.8013725,
      "ci_high": 1.5056306,
      "p_value": 0.5594847,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Social network vs not",
      "odds_ratio": 0.9626214,
      "ci_low": 0.5306122,
      "ci_high": 1.7463601,
      "p_value": 0.9002426,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Sometimes sufficient income",
      "odds_ratio": 1.1578588,
      "ci_low": 0.769381,
      "ci_high": 1.7424877,
      "p_value": 0.4821602,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Sufficient vs insufficient income",
      "odds_ratio": 0.9623262,
      "ci_low": 0.6532959,
      "ci_high": 1.4175377,
      "p_value": 0.8459221,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Men vs women",
      "odds_ratio": 1.0281111,
      "ci_low": 0.7879928,
      "ci_high": 1.3413985,
      "p_value": 0.8381341,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 1.9042922,
      "ci_low": 1.407952,
      "ci_high": 2.5756052,
      "p_value": 0.0000291,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 1.8464591,
      "ci_low": 1.2297143,
      "ci_high": 2.7725229,
      "p_value": 0.0031064,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Urban vs rural",
      "odds_ratio": 0.959132,
      "ci_low": 0.6794526,
      "ci_high": 1.3539342,
      "p_value": 0.8124791,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Higher vs lower education",
      "odds_ratio": 1.0816973,
      "ci_low": 0.835961,
      "ci_high": 1.3996693,
      "p_value": 0.5503288,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Part-time vs unemployed",
      "odds_ratio": 0.9383992,
      "ci_low": 0.5943151,
      "ci_high": 1.4816938,
      "p_value": 0.7849926,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Full-time vs unemployed",
      "odds_ratio": 1.0267459,
      "ci_low": 0.7089061,
      "ci_high": 1.48709,
      "p_value": 0.888932,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Higher vs lower CE knowledge",
      "odds_ratio": 1.3724127,
      "ci_low": 1.060622,
      "ci_high": 1.7758604,
      "p_value": 0.0160591,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Children under 13 vs none",
      "odds_ratio": 1.1021809,
      "ci_low": 0.8075664,
      "ci_high": 1.504276,
      "p_value": 0.5398108,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Home owner vs not",
      "odds_ratio": 1.3679531,
      "ci_low": 0.9373762,
      "ci_high": 1.9963124,
      "p_value": 0.1042416,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Social network vs not",
      "odds_ratio": 1.2557132,
      "ci_low": 0.6871373,
      "ci_high": 2.2947607,
      "p_value": 0.4591726,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Sometimes sufficient income",
      "odds_ratio": 1.1470839,
      "ci_low": 0.7439991,
      "ci_high": 1.7685526,
      "p_value": 0.5344516,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Sufficient vs insufficient income",
      "odds_ratio": 1.0919404,
      "ci_low": 0.7326853,
      "ci_high": 1.6273478,
      "p_value": 0.6656956,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Men vs women",
      "odds_ratio": 0.3635489,
      "ci_low": 0.2806207,
      "ci_high": 0.4709837,
      "p_value": 1.8635343e-14,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 1.4352492,
      "ci_low": 1.0753252,
      "ci_high": 1.9156441,
      "p_value": 0.0141682,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 1.45642,
      "ci_low": 0.9591321,
      "ci_high": 2.2115402,
      "p_value": 0.0777024,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Urban vs rural",
      "odds_ratio": 1.3181242,
      "ci_low": 0.9579981,
      "ci_high": 1.8136272,
      "p_value": 0.0898059,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Higher vs lower education",
      "odds_ratio": 1.0026831,
      "ci_low": 0.7815928,
      "ci_high": 1.2863136,
      "p_value": 0.9831794,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Part-time vs unemployed",
      "odds_ratio": 1.0306478,
      "ci_low": 0.6583388,
      "ci_high": 1.6135079,
      "p_value": 0.8949825,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Full-time vs unemployed",
      "odds_ratio": 0.930961,
      "ci_low": 0.6311343,
      "ci_high": 1.3732233,
      "p_value": 0.718308,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Higher vs lower CE knowledge",
      "odds_ratio": 1.1607536,
      "ci_low": 0.9056728,
      "ci_high": 1.4876773,
      "p_value": 0.2390313,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Children under 13 vs none",
      "odds_ratio": 1.3297044,
      "ci_low": 0.9905978,
      "ci_high": 1.7848958,
      "p_value": 0.0578182,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Home owner vs not",
      "odds_ratio": 0.7411301,
      "ci_low": 0.5274676,
      "ci_high": 1.0413415,
      "p_value": 0.0842571,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Social network vs not",
      "odds_ratio": 1.216795,
      "ci_low": 0.6545295,
      "ci_high": 2.2620675,
      "p_value": 0.5351004,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Sometimes sufficient income",
      "odds_ratio": 0.9760651,
      "ci_low": 0.6391871,
      "ci_high": 1.4904917,
      "p_value": 0.9106943,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "share",
      "predictor": "Sufficient vs insufficient income",
      "odds_ratio": 0.9811913,
      "ci_low": 0.6532702,
      "ci_high": 1.4737187,
      "p_value": 0.9271045,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Men vs women",
      "odds_ratio": 0.5056344,
      "ci_low": 0.3898403,
      "ci_high": 0.6558229,
      "p_value": 2.7594557e-07,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 1.5403283,
      "ci_low": 1.1579703,
      "ci_high": 2.0489395,
      "p_value": 0.0030027,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 1.4233093,
      "ci_low": 0.9308333,
      "ci_high": 2.1763395,
      "p_value": 0.1032799,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Urban vs rural",
      "odds_ratio": 1.7495918,
      "ci_low": 1.2493702,
      "ci_high": 2.4500917,
      "p_value": 0.0011307,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Higher vs lower education",
      "odds_ratio": 1.0351094,
      "ci_low": 0.8087663,
      "ci_high": 1.3247973,
      "p_value": 0.7840146,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Part-time vs unemployed",
      "odds_ratio": 1.0522989,
      "ci_low": 0.6701408,
      "ci_high": 1.6523885,
      "p_value": 0.8247673,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Full-time vs unemployed",
      "odds_ratio": 0.8950265,
      "ci_low": 0.6082223,
      "ci_high": 1.317072,
      "p_value": 0.5736649,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Higher vs lower CE knowledge",
      "odds_ratio": 1.641808,
      "ci_low": 1.2823496,
      "ci_high": 2.1020269,
      "p_value": 0.0000841,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Children under 13 vs none",
      "odds_ratio": 1.6236257,
      "ci_low": 1.2048672,
      "ci_high": 2.1879262,
      "p_value": 0.0014499,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Home owner vs not",
      "odds_ratio": 0.8541448,
      "ci_low": 0.5883115,
      "ci_high": 1.2400969,
      "p_value": 0.4072417,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Social network vs not",
      "odds_ratio": 1.3568506,
      "ci_low": 0.6136902,
      "ci_high": 2.9999557,
      "p_value": 0.4509494,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Sometimes sufficient income",
      "odds_ratio": 1.1241081,
      "ci_low": 0.7375932,
      "ci_high": 1.7131652,
      "p_value": 0.5863107,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "donate",
      "predictor": "Sufficient vs insufficient income",
      "odds_ratio": 1.0597439,
      "ci_low": 0.7262353,
      "ci_high": 1.5464096,
      "p_value": 0.763453,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Men vs women",
      "odds_ratio": 0.5634468,
      "ci_low": 0.4390805,
      "ci_high": 0.7230389,
      "p_value": 6.5260854e-06,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 1.0692873,
      "ci_low": 0.8111166,
      "ci_high": 1.4096314,
      "p_value": 0.6346758,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 0.8118201,
      "ci_low": 0.5452742,
      "ci_high": 1.2086613,
      "p_value": 0.3045733,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Urban vs rural",
      "odds_ratio": 0.7998531,
      "ci_low": 0.5918531,
      "ci_high": 1.0809524,
      "p_value": 0.146119,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Higher vs lower education",
      "odds_ratio": 0.7902457,
      "ci_low": 0.6201177,
      "ci_high": 1.0070478,
      "p_value": 0.0570163,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Part-time vs unemployed",
      "odds_ratio": 0.7998791,
      "ci_low": 0.5214036,
      "ci_high": 1.227085,
      "p_value": 0.3064505,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Full-time vs unemployed",
      "odds_ratio": 0.8301277,
      "ci_low": 0.5728577,
      "ci_high": 1.2029374,
      "p_value": 0.3252604,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Higher vs lower CE knowledge",
      "odds_ratio": 1.2263106,
      "ci_low": 0.9670525,
      "ci_high": 1.5550733,
      "p_value": 0.0922783,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Children under 13 vs none",
      "odds_ratio": 1.1702181,
      "ci_low": 0.8776,
      "ci_high": 1.5604039,
      "p_value": 0.2843227,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Home owner vs not",
      "odds_ratio": 1.1558286,
      "ci_low": 0.8449412,
      "ci_high": 1.5811039,
      "p_value": 0.364966,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Social network vs not",
      "odds_ratio": 1.3723824,
      "ci_low": 0.7881205,
      "ci_high": 2.3897786,
      "p_value": 0.2633195,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Sometimes sufficient income",
      "odds_ratio": 1.1082292,
      "ci_low": 0.7390354,
      "ci_high": 1.6618579,
      "p_value": 0.6191165,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Sufficient vs insufficient income",
      "odds_ratio": 0.8562023,
      "ci_low": 0.587053,
      "ci_high": 1.2487498,
      "p_value": 0.4200837,
      "model": "Survey-weighted ordinal logit; socio-economic predictors",
      "n": 994
    }
  ],
  "barriers": [
    {
      "outcome": "secondhand",
      "predictor": "Men vs women",
      "odds_ratio": 0.9306844,
      "ci_low": 0.6775591,
      "ci_high": 1.2783733,
      "p_value": 0.6573659,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 0.5863995,
      "ci_low": 0.4055865,
      "ci_high": 0.8478201,
      "p_value": 0.0045451,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 0.3689128,
      "ci_low": 0.236938,
      "ci_high": 0.5743976,
      "p_value": 0.0000101,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Urban vs rural",
      "odds_ratio": 0.7494817,
      "ci_low": 0.5013038,
      "ci_high": 1.1205238,
      "p_value": 0.1599081,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Lifestyle norms",
      "odds_ratio": 1.8026354,
      "ci_low": 1.2922472,
      "ci_high": 2.5146075,
      "p_value": 0.0005213,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Search effort / time",
      "odds_ratio": 0.4030911,
      "ci_low": 0.26552,
      "ci_high": 0.6119404,
      "p_value": 0.0000199,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Product availability",
      "odds_ratio": 0.5378536,
      "ci_low": 0.3773777,
      "ci_high": 0.7665702,
      "p_value": 0.0006028,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Security / fraud concern",
      "odds_ratio": 0.3285006,
      "ci_low": 0.2337663,
      "ci_high": 0.4616262,
      "p_value": 1.4253222e-10,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Trust in product quality",
      "odds_ratio": 0.2918991,
      "ci_low": 0.2045815,
      "ci_high": 0.4164846,
      "p_value": 1.1224451e-11,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Value / cost savings",
      "odds_ratio": 2.7306992,
      "ci_low": 1.9462016,
      "ci_high": 3.8314212,
      "p_value": 6.1188981e-09,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Ease / convenience",
      "odds_ratio": 3.3044619,
      "ci_low": 1.9979083,
      "ci_high": 5.4654503,
      "p_value": 3.2265978e-06,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Environmental motivation",
      "odds_ratio": 2.5081708,
      "ci_low": 1.8140374,
      "ci_high": 3.4679113,
      "p_value": 2.6570642e-08,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "secondhand",
      "predictor": "Social motivation",
      "odds_ratio": 2.62009,
      "ci_low": 1.039261,
      "ci_high": 6.6055314,
      "p_value": 0.0411924,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Men vs women",
      "odds_ratio": 1.0121456,
      "ci_low": 0.6407248,
      "ci_high": 1.5988749,
      "p_value": 0.9587278,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 0.9299621,
      "ci_low": 0.5604686,
      "ci_high": 1.543047,
      "p_value": 0.7786713,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 1.0672798,
      "ci_low": 0.5655495,
      "ci_high": 2.0141227,
      "p_value": 0.8407353,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Urban vs rural",
      "odds_ratio": 0.7889589,
      "ci_low": 0.4459949,
      "ci_high": 1.3956575,
      "p_value": 0.4153629,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Lifestyle norms",
      "odds_ratio": 1.3812309,
      "ci_low": 0.9322754,
      "ci_high": 2.0463897,
      "p_value": 0.1073284,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Effort / complexity",
      "odds_ratio": 0.6064667,
      "ci_low": 0.3842752,
      "ci_high": 0.9571312,
      "p_value": 0.0317005,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Repair service availability",
      "odds_ratio": 0.6065075,
      "ci_low": 0.3605,
      "ci_high": 1.020392,
      "p_value": 0.0595772,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Social pressure against repair",
      "odds_ratio": 0.7152264,
      "ci_low": 0.4433408,
      "ci_high": 1.1538501,
      "p_value": 0.1695948,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Trust in repair quality",
      "odds_ratio": 0.4650163,
      "ci_low": 0.2179037,
      "ci_high": 0.9923656,
      "p_value": 0.0477283,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Repair convenience",
      "odds_ratio": 2.2146922,
      "ci_low": 1.3726143,
      "ci_high": 3.5733722,
      "p_value": 0.0011238,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Repair ease",
      "odds_ratio": 1.5960239,
      "ci_low": 0.8790904,
      "ci_high": 2.8976453,
      "p_value": 0.1244277,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Environmental motivation",
      "odds_ratio": 2.7010089,
      "ci_low": 1.663758,
      "ci_high": 4.384922,
      "p_value": 0.0000584,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "repair",
      "predictor": "Social motivation",
      "odds_ratio": 2.0411634,
      "ci_low": 0.4372239,
      "ci_high": 9.5290947,
      "p_value": 0.364084,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Men vs women",
      "odds_ratio": 0.484527,
      "ci_low": 0.3584811,
      "ci_high": 0.654892,
      "p_value": 2.435352e-06,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Age 40–59 vs 18–39",
      "odds_ratio": 1.0193515,
      "ci_low": 0.7117915,
      "ci_high": 1.459806,
      "p_value": 0.9166926,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Age 60–80 vs 18–39",
      "odds_ratio": 0.8770642,
      "ci_low": 0.5756181,
      "ci_high": 1.3363749,
      "p_value": 0.5415384,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Urban vs rural",
      "odds_ratio": 0.7009964,
      "ci_low": 0.4574224,
      "ci_high": 1.0742718,
      "p_value": 0.1028826,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Lifestyle norms",
      "odds_ratio": 1.4217816,
      "ci_low": 1.0026624,
      "ci_high": 2.0160952,
      "p_value": 0.0482812,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Effort / inconvenience",
      "odds_ratio": 0.3666301,
      "ci_low": 0.2690665,
      "ci_high": 0.4995702,
      "p_value": 2.065623e-10,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Time constraints",
      "odds_ratio": 0.5345672,
      "ci_low": 0.3692401,
      "ci_high": 0.7739193,
      "p_value": 0.0009082,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Recycling availability",
      "odds_ratio": 0.7574521,
      "ci_low": 0.5021686,
      "ci_high": 1.142512,
      "p_value": 0.1852834,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Trust",
      "odds_ratio": 1.0296086,
      "ci_low": 0.5186995,
      "ci_high": 2.0437535,
      "p_value": 0.9335225,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Cost motivation",
      "odds_ratio": 1.9701176,
      "ci_low": 1.3890315,
      "ci_high": 2.7942947,
      "p_value": 0.0001431,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Ease / convenience",
      "odds_ratio": 2.3872973,
      "ci_low": 1.505605,
      "ci_high": 3.7853145,
      "p_value": 0.0002158,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Environmental motivation",
      "odds_ratio": 4.7783873,
      "ci_low": 3.4984485,
      "ci_high": 6.5266033,
      "p_value": 8.1635374e-23,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    },
    {
      "outcome": "recycle",
      "predictor": "Social motivation",
      "odds_ratio": 1.4204004,
      "ci_low": 0.4803936,
      "ci_high": 4.1997591,
      "p_value": 0.5257706,
      "model": "Survey-weighted binary logit; behaviour-specific barriers and enablers",
      "n": 994
    }
  ]
};
