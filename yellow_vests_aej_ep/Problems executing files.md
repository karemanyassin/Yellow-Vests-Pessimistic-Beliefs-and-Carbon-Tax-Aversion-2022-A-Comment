Problems executing files

preparation.R
- changed working directory at top of preparation.R
- installation of memisc package (packages_functions.R) not working. Do I require RTools?
    - I did install the *current* version of memisc.  Not the older version that this code suggests.
- line 1526 introduces the function prepare_s().  When I execute this function on the following line, I get an error:
>> Error in relevel.factor(s$Gilets_jaunes, "NSP") : 
>>   'ref' must be an existing level
>> In addition: Warning message:
>> In convert_s(only_finished) : NAs introduced by coercion
The same errors appears throughout.  Seems to be line 1022, which is in the convert_s() function
- I've looked at the data. The Gilets Jaunes variable is a multi-response radio button, where people can select more than one option (Q35 in the survey). For the NSP (Ne sais pas) option, there is code that converts the string to "NSP" --> line 832. Perhaps this isn't working right? (I checked and it seems to be ok...)
- It doesn't look like the 
- I've found the problem.  Line 1012 converts the multi-choice to numeric variable.  For people who say "NSP", they first code it as missing, and then try to relevel the "NSP" response, which generates an error.  For now, I've commented out this line (line 1022 in my version).
    - In doing this, they seem to ignore the fact that its possible to have multiple answers.  I am not sure how big of an issue this is, but I looked at the data and there certainly are people who select multiple radio buttons.

papier.R
- Line 109 gives an error (Table 2)
- Line 209 gives an error --> this is the RDD specification I'm interested in.
- RDD is of gagnant_feedback_categorie on simule_gagnant. The running variable is Simule_gain.  Note that gagnant_feedback_categorie has a lot of NAs. Why?
- Among the non-NAs, this variable takes on three levels: Gagnant, Perdant, and Non affecte.
- The RDD only looks at the Perdant threshold. It aggregates Gagant and Non affecte together. Are there other effects going on here as other thresholds are crossed, which we could exploit?
- There is no RDD plot.