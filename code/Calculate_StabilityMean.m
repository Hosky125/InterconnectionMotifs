% Calculate the average value of stabilitys obtained from 500 simulations for each empirical network, 
% and save the results in CSV format.
%-------------------------------------------------------------------------%
clc
clear

Resilience = [];
Resistance = [];
Reactivity = [];
for i = 1:87
    load(sprintf('PHP/AA_3Stability_500Result_Parallel_Empirical%02d.mat', i))

    Resilience = [Resilience;mean(StabilityResult{1,1})];
    Resistance = [Resistance;mean(StabilityResult{1,4})];
    Reactivity = [Reactivity;mean(StabilityResult{1,5})];
end
Stability = table(Resilience,Resistance,Reactivity);
Stability.Properties.VariableNames = {'Resilience','Resistance','Reactivity'};
writetable(Stability,'PHP/AA_StabilityMean_AllEmpirical.csv','WriteVariableNames',true)
%-------------------------------------------------------------------------%
clc
clear

Resilience = [];
Resistance = [];
Reactivity = [];
for i = 1:45
    load(sprintf('PPH/AM_3Stability_500Result_Parallel_Empirical%02d.mat', i))

    Resilience = [Resilience;mean(StabilityResult{1,1})];
    Resistance = [Resistance;mean(StabilityResult{1,4})];
    Reactivity = [Reactivity;mean(StabilityResult{1,5})];
end
Stability = table(Resilience,Resistance,Reactivity);
Stability.Properties.VariableNames = {'Resilience','Resistance','Reactivity'};
writetable(Stability,'PPH/AM_StabilityMean_AllEmpirical.csv','WriteVariableNames',true)
%-------------------------------------------------------------------------%