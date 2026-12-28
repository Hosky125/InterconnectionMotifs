% This code performs numerical simulations based on the number of species and connectance of each empirical network data, respectively.
% This code was written by Haotian Zhang on August 10, 2026.

clc
clear
%-------------------------------------------------------------------------%
% PHP:Plant-herbivore/host-parasitoid tripartite networks, antagonistic-antagonistic(AA)
% x-herbivore/host; y-plant ; z-parasitoid
Sign1 = 1;
Sign2 = -1;
Sign3 = -1;
Sign4 = 1;
xClasses = string('animal');
yClasses = string('plant');
zClasses = string('animal');
%-------------------------------------------------------------------------%
fileInfo = dir(fullfile("E:/Hosky's OneDrive/OneDrive/桌面/MATLAB/Hosky/2026-InterMotif/PHP","*.txt"));
fileNames = {fileInfo.name}';

StabilityResultAll = cell(1, size(fileInfo,1)/2);
%-------------------------------------------------------------------------%
for i = 1:size(fileInfo,1)/2
    i
    filePath1 = fullfile("E:/Hosky's OneDrive/OneDrive/桌面/MATLAB/Hosky/2026-InterMotif/PHP",fileNames{i+87});
    filePath2 = fullfile("E:/Hosky's OneDrive/OneDrive/桌面/MATLAB/Hosky/2026-InterMotif/PHP",fileNames{i});
    
    % herbivore/host-plant
    layer1data = importdata(filePath1);
    layer1data = layer1data.data;
    % herbivore/host-parasitoid
    layer2data = importdata(filePath2);
    layer2data = layer2data.data;

    iteration = 500;
    xN = size(layer1data,1);
    yN = size(layer1data,2);
    zN = size(layer2data,2);
    %---------------------------------------------------------------------%
    StabilityResult = cell(1, 5);

    Resilience = zeros(1,iteration);
    Persistence = cell(1,iteration);
    RarestSpecies = zeros(1,iteration);
    Resistance = zeros(1,iteration);% Resistance of total biomass to increase in mortality (RM)
    Reactivity = zeros(1,iteration);% Median reactivity
    %---------------------------------------------------------------------%
    tic
    p = parpool(60);
    parfor iter = 1:iteration
        % parameter settings
        %-----------------------------------------------------------------%
        % intrinsic growth rates for x. If x represents plants, the intrinsic growth rates are positive, negative otherwise.
        if string('plant')==xClasses
            x_r = unifrnd(0.3,0.35,xN,1);
        else
            x_r = unifrnd(-0.010,-0.005,xN,1);
        end
        % intrinsic growth rates for y. If y represents plants, the intrinsic growth rates are positive, negative otherwise.
        if string('plant')==yClasses
            y_r = unifrnd(0.3,0.35,yN,1);
        else
            y_r = unifrnd(-0.010,-0.005,yN,1);
        end
        % intrinsic growth rates for y. If y represents plants, the intrinsic growth rates are positive, negative otherwise.
        if string('plant')==zClasses
            z_r = unifrnd(0.3,0.35,zN,1);
        else
            z_r = unifrnd(-0.010,-0.005,zN,1);
        end

        r = [x_r; y_r; z_r];
        r0 = [x_r*(1+0.1); y_r*(1+0.1); z_r*(1+0.1)];
        %-----------------------------------------------------------------%
        % x-x subnetwork
        % intraguild interspecific competition is not considered, only negative density-dependent effect is considered
        Alpha_xx = zeros(xN,xN) + diag(unifrnd(1,1.2,xN,1));
        % y-y subnetwork
        % intraguild interspecific competition is not considered, only negative density-dependent effect is considered
        Alpha_yy = zeros(yN,yN) + diag(unifrnd(1,1.2,yN,1));
        % z-z subnetwork
        % intraguild interspecific competition is not considered, only negative density-dependent effect is considered
        Alpha_zz = zeros(zN,zN) + diag(unifrnd(1,1.2,zN,1));
        %-----------------------------------------------------------------%
        % xy subnetwork
        Alpha_xy = layer1data;
        Alpha_yx = Alpha_xy';
        indices = find (Alpha_xy==1);
        Alpha_xy(indices) = abs(normrnd(0,0.10,length(indices),1));
        indices = find (Alpha_yx==1);
        Alpha_yx(indices) = abs(normrnd(0,0.10,length(indices),1));
        % Alpha_xy = exchange_Alpha(Alpha_xy);

        % xz subnetwork
        Alpha_xz = layer2data;
        Alpha_zx = Alpha_xz';
        indices = find (Alpha_xz==1);
        Alpha_xz(indices) = abs(normrnd(0,0.10,length(indices),1));
        indices = find (Alpha_zx==1);
        Alpha_zx(indices) = abs(normrnd(0,0.10,length(indices),1));
        % Alpha_xz = exchange_Alpha(Alpha_xz);
        % Alpha_zx = exchange_Alpha(Alpha_zx);
        %-----------------------------------------------------------------%
        % initial population density
        x0 = unifrnd(0.05,0.1,xN,1);
        y0 = unifrnd(0.05,0.1,yN,1);
        z0 = unifrnd(0.05,0.1,zN,1);
%         x0 = 0.1 * ones(xN,1);
%         y0 = 0.1 * ones(yN,1);
%         z0 = 0.1 * ones(zN,1);
        n0 = [x0;y0;z0];
        tspan = 0:0.01:1000;
        %-----------------------------------------------------------------%
        persistence = [];
        lamda_max = [];
        rarest_species = [];
        RMG = [];
        MR0 = [];

        dynamics2 = @(t, y) xyz_ODE(t, y, r, xN, yN, zN, Alpha_xx, Alpha_yy, Alpha_zz, Alpha_xy, Alpha_yx, Alpha_xz, Alpha_zx, Sign1, Sign2, Sign3, Sign4);
        options = odeset('RelTol', 1e-6, 'AbsTol', 1e-9);
        [t, x2] = ode45(dynamics2, tspan, n0, options);

        dynamics2 = @(t, y) xyz_ODE(t, y, r0, xN, yN, zN, Alpha_xx, Alpha_yy, Alpha_zz, Alpha_xy, Alpha_yx, Alpha_xz, Alpha_zx, Sign1, Sign2, Sign3, Sign4);
        [t0, x20] = ode45(dynamics2, tspan, n0, options);

        if judge_state(x2)==1 & judge_state(x20)==1
            if all(x2(end,:)>0)==1 & all(x20(end,:)>0)==1
                Resistance_totalbiomass = -abs(sum(x2(end,:))-sum(x20(end,:)))/sum(x2(end,:));
                RMG = [RMG;Resistance_totalbiomass];
            end
        else
            disp('Not all population densities have reached equilibrium dynamics.');
        end

        % Judge whether the equilibrium state has been reached in the last 1000 steps
        if judge_state(x2)==1
            if all(x2(end,:)>0)==1
                Equilibrium = x2(end,:)';
                Jac_mat = get_jacmat(Equilibrium, xN, yN, zN, Alpha_xx, Alpha_yy, Alpha_zz, Alpha_xy, Alpha_xz, Alpha_yx, Alpha_zx, Sign1, Sign2, Sign3, Sign4);
                C_star = diag(Equilibrium.^2)/sum(Equilibrium.^2);%assume that the perturbation affecting the biomass of a given species is proportional to its equilibrium biomass.
                Median_reactivity = -trace(C_star * Jac_mat) / trace(C_star);
                MR0 = [MR0;Median_reactivity];
                rarest_species = [rarest_species;min(x2(end,:))];
                lamda_max = [lamda_max; max(real(eig(Jac_mat)))];
                persistence = [persistence; sum(x2(end,:)>1e-13)/size(x2,2),sum(x2(end,1:xN)>1e-13)/xN,sum(x2(end,(xN+1):(xN+yN))>1e-13)/yN,sum(x2(end,(xN+yN+1):(xN+yN+zN))>1e-13)/zN];
            end

        else
            disp('Not all population densities have reached equilibrium dynamics.');
        end
        %-------------------------------------------------------------%
        Resilience(:,iter) = lamda_max;
        Persistence{1,iter} = persistence;
        RarestSpecies(:,iter) = rarest_species;
        Resistance(:,iter) = RMG;
        Reactivity(:,iter) = MR0;
        %-----------------------------------------------------------------%
    end
    delete(p);
    toc

    StabilityResult{1,1} = Resilience;
    StabilityResult{1,2} = Persistence;
    StabilityResult{1,3} = RarestSpecies;
    StabilityResult{1,4} = Resistance;
    StabilityResult{1,5} = Reactivity;
    %---------------------------------------------------------------------%
    StabilityResultAll{1,i} = StabilityResult;

    save(sprintf('PHP/AA_3Stability_500Result_Parallel_Empirical%02d.mat', i), ...
        'StabilityResult');
    save('PHP/AA_3Stability_500Result_Parallel_AllEmpirical.mat', ...
        'StabilityResultAll');
    %---------------------------------------------------------------------%
end