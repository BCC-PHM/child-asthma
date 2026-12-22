/* -------------------------------------------------------------------------
   Identify patients who were admitted to hospital with asthma (ICD-10: J45)
   or Status asthmaticus (ICD-10: J46) during 2023-2025.

   Only including:
	 - Cases where J45 or J46 is the primary dignosis
	 - One count per admission
	 - Emergency admissions
---------------------------------------------------------------------------*/

WITH 
patient_list AS (
    SELECT	
        NHSNumber,
		COUNT(DISTINCT B.DominantEpisodeId) AS Hospital_Admissions
    FROM 
        [EAT_Reporting_BSOL].[SUS].[VwInpatientEpisodesDiagnosisRelational] AS A
    INNER JOIN 
        [EAT_Reporting_BSOL].[SUS].[VwInpatientEpisodes] AS B
        ON A.[EpisodeId] = B.[EpisodeId]
    WHERE 
        -- J45 (Asthma) and J46 (Status asthmaticus) and R06 (Wheezing)
        (
			A.[DiagnosisCode] LIKE 'J45%' 
			OR A.[DiagnosisCode] LIKE 'J46%' 
			OR A.[DiagnosisCode] LIKE  'R062%'
			) 
        -- First reason for admission
        AND A.[DiagnosisOrder] = 1
        -- 2023 to 2025
        AND B.[AdmissionDate] >= '2023-01-01'
        AND B.[AdmissionDate] < '2026-01-01'
		-- Emergency only
		AND AdmissionMethodCode LIKE '2%'
	GROUP BY NHSNumber
	),

/* -------------------------------------------------------------------------
   Create the child population denominator and append the admissions.

   Children without an eligible prescription remain in the population because
   this is a LEFT JOIN. Their Relief_Inhaler and Control_Inhaler values are NULL.
---------------------------------------------------------------------------*/

population AS (
	SELECT
		CASE
			WHEN ProxyAgeAtEOM <= 4 THEN '0 to 4'
			WHEN ProxyAgeAtEOM <= 9 THEN '5 to 9'
			WHEN ProxyAgeAtEOM <= 15 THEN '10 to 15'
			WHEN ProxyAgeAtEOM <= 19 THEN '16 to 19'
 	 		ELSE '20+'
		END AS Child_Age,
		LSOA_2021 AS LSOA21,
			CASE
				WHEN [Ethnic_Description_National] = 'British' THEN 'White British'
 	 			ELSE [Ethnic_Description_National]
			END AS Ethnicity,
		IMD_Decile,
		Hospital_Admissions
	FROM [EAT_Reporting_BSOL].[Demographic].[BSOL_Registered_Population]   
	LEFT JOIN patient_list
		ON NHSNumber = Pseudo_NHS_Number
	INNER JOIN [EAT_Reporting_BSOL].[Reference].[LSOA_2021_BSOL_Codes] AS C
		ON LSOA_2021 = LSOA21CD
	WHERE 
		LAD21NM = 'Birmingham'
)

/* -------------------------------------------------------------------------
   Aggregate the child population by geography and demographic characteristics.

   SUM() gives the number of children admitted to hospital for asthma.
   COUNT(*) gives the total child population in each group.
---------------------------------------------------------------------------*/

SELECT 
	Child_Age, 
	LSOA21, 
	Ethnicity, 
	IMD_Decile,
	COALESCE(SUM(Hospital_Admissions), 0) AS Hospital_Admissions,
	COUNT(*) AS TotalPopulation
FROM population
GROUP BY 
	Child_Age, 
	LSOA21, 
	Ethnicity, 
	IMD_Decile