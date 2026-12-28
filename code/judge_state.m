% This function is used to determine whether the population density has reached a stable state, and the judgment is based on the study of Th¨¦bault etal.
% Reference: Th¨¦bault E, Fontaine C. Stability of ecological communities and the architecture of mutualistic and trophic networks[J]. Science, 2010, 329(5993): 853-856.
% This code was written by Haotian Zhang on October 10, 2025.
function Is_reached_equilibrium = judge_state(data)
last1000step = data(end-999:end,:);
variance = [];
for i = 1:size(last1000step,2)
    variance = [variance, var(last1000step(:,i))];
end

threshold = 1e-6;
if all(variance < threshold)
%     disp('All population densities have reached equilibrium dynamics.');
%     Is_reached_equilibrium = 'All population densities have reached equilibrium dynamics.';
    Is_reached_equilibrium = 1;
else
%     disp('Not all population densities have reached equilibrium dynamics.');
%     Is_reached_equilibrium = 'Not all population densities have reached equilibrium dynamics.';
    Is_reached_equilibrium = 0;
end

end