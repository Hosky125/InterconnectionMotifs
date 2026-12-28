% This function is used to calculate the Jacobian matrix according to the derived formula.
% This code was written by Haotian Zhang on October 10, 2025.
function Jac_mat=get_jacmat(Equilibrium, xN, yN, zN, Alpha_xx, Alpha_yy, Alpha_zz, Alpha_xy, Alpha_xz, Alpha_yx, Alpha_zx, Sign1, Sign2, Sign3, Sign4)

%Equilibrium = y(end,:)';
x=Equilibrium(1:xN); % Population densities of x during system equilibrium
y=Equilibrium(xN+1:xN+yN); % Population densities of y during system equilibrium
z=Equilibrium(xN+yN+1:xN+yN+zN); % Population densities of z during system equilibrium

xx = -Alpha_xx.* x;
yy = -Alpha_yy.* y;
zz = -Alpha_zz.* z;
%等价于下述代码,矩阵运算或提取某个位置值后，一个值一个值算
% hh=zeros(zN,zN);
% for i=1:zN
%     for j=1:zN
%         hh(i,j)=-h(i)*Alpha_zz(i,j);
%     end
% end

xy = zeros(xN,yN);
for i=1:xN
    for j=1:yN
        xy(i,j)=Sign1*Alpha_xy(i,j)*x(i);
    end
end

xz = zeros(xN,zN);
for i=1:xN
    for j=1:zN
        xz(i,j)=Sign3*Alpha_xz(i,j)*x(i);
    end
end

yx = zeros(yN,xN);
for i=1:yN
    for j=1:xN
        yx(i,j)=Sign2*Alpha_yx(i,j)*y(i);
    end
end

yz = zeros(yN,zN);
for i=1:yN
    for j=1:zN
        yz(i,j)=0;
    end
end

zx = zeros(zN,xN);
for i=1:zN
    for j=1:xN
        zx(i,j)=Sign4*Alpha_zx(i,j)*z(i);
    end
end

zy = zeros(zN,yN);
for i=1:zN
    for j=1:yN
        zy(i,j)=0;
    end
end

Jac_mat = [xx,xy,xz;yx,yy,yz;zx,zy,zz]; %Jacobian matrix

end