# Machine Learning to Identify Patients at Risk of Developing Anxiety/Depression Symptoms After Adolescent Concussion: Findings from the PRiSM Concussion RIG

**Authors:** Mathew Wingerson,(1) Carson Keeter,(1) Patrick Carry,(1) Katherine Smulligan,(1) Julie Wilson,(1) Mark Halstead,(2) Shane Miller,(3) Jonathan Santana,(4) Tamara Valovich McLeod,(5) Tracy Zaslow,(6) Christina Master,(7) Matthew Grady,(7) Traci Snedden,(8) Matthew Fazekas,(9) Rachel Coel,(10) David Howell.(1)  

1. Children’s Hospital Colorado and University of Colorado School of Medicine, Aurora, CO.
2. St. Louis Children’s Hospital and Washington University School of Medicine, St. Louis, MO.
3. Scottish Rite for Children and UT Southwestern Medical Center, Dallas, TX.
4. Children's Hospital Los Angeles and Keck School of Medicine of USC, Los Angeles, CA.
5. A.T. Still University, Mesa, AZ.
6. Cedars Sinai Kerlan Jobe Institute, Los Angeles, CA.
7. Children’s Hospital of Philadelphia and University of Pennsylvania School of Medicine, Philadelphia, PA.
8. University of Wisconsin-Madison School of Nursing, Madison, WI.
9. Joe DiMaggio Children’s Hospital, Hollywood, FL.
10. Kapi’olani Medical Center for Women and Children, University of Hawai’i School of Medicine, Honolulu, HI.

## App:

https://wingersonmj.shinyapps.io/scope_app/ 

## Abstract:

**Background:** Anxiety and depressive symptoms are common after concussion and can become more pronounced throughout recovery.1 Predicting the presence of anxiety/depressive symptoms during concussion recovery is a clinical challenge.  

**Purpose:** To examine a random forests machine learning algorithm in predicting the presence of anxiety/depressive symptoms post-concussion.  

**Methods:** Adolescents 13-18 years old presented for concussion clinical care at seven pediatric sports medicine clinics and six athletic training facilities across the US between September 2018 and November 2021. Clinical data were collected at each visit: demographics, medical history, injury characteristics, functional test performance (Modified Balance Error Scoring System [mBESS]), and self-report surveys (Patient-Reported Outcomes Measurements Information System [PROMIS] Pediatric Global 25, pre/post-injury Post-Concussion Symptom Inventory [PCSI]; Concussion Learning Academics and Student Success [CLASS]).  Patients were followed as indicated clinically and classified as having elevated anxiety or depressive symptoms (PROMIS T-score >50) or not at their final visit.  

A supervised random forests machine learning algorithm was constructed. The primary outcome was the presence of anxiety/depressive symptoms at the final post-concussion visit: 44 (19.7%) had elevated anxiety/depressive symptoms and 179 (80.3%) did not.  

Data were split into 65% training and 35% testing sets. K-nearest neighbors imputed missing data points for the training and test sets separately. Recursive feature elimination removed variables with low importance, leaving 39 variables for the training (n=146) and test (n=77) data. Random forest models were constructed with up/down sampling and bootstrapping with replacement to address the imbalance in outcomes. Model performance was evaluated using overall classification accuracy, sensitivity, specificity, positive predictive value (PPV), and negative predictive value (NPV) when applied to the test data.  

**Results:** Among 223 adolescents with recent concussion (age 14.9±2.5 years, 64% female, 5.5±3.2 days post-concussion), the best model for predicting the presence of anxiety/depressive symptoms had an overall accuracy of 83.1% (sensitivity = 0.533, specificity = 0.903, kappa = 0.448, PPV = 57.1%, NPV = 88.9%). Important variables in the model included PROMIS anxiety and mobility scores, number of school days missed, and pre/post-injury symptom burden (Table).  

**Conclusions:** A random forests approach can predict anxiety/depressive symptom development in adolescents after concussion, but performance metrics indicate that, while the model is good at predicting those who would not develop symptoms it is less accurate at predicting those who would. This project shows promise for using such models in clinical prognostics for adolescent concussions,2 identifying several important pre/post-injury factors linked to post-concussion anxiety/depressive symptom presence.   

**References:**   
1.	Fish AM, Vanni J, Mohammed FN, et al. Comparison of Anxiety and Depression Symptoms in Concussed and Nonconcussed Adolescents. Sports Health. 2023;15(2):185-191. 
2.	Gonzalez R, Saha A, Campbell CJV, Nejat P, Lokker C, Norgan AP. Seeing the random forest through the decision trees. Supporting learning health systems from histopathology with machine learning models: Challenges and opportunities. J Pathol Inform. 2023;15:100347. Published 2023 Nov 4. 