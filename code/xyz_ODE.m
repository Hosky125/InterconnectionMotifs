function dynamics = xyz_ODE(t, y, r, xN, yN, zN, Alpha_xx, Alpha_yy, Alpha_zz, Alpha_xy, Alpha_yx, Alpha_xz, Alpha_zx, Sign1, Sign2, Sign3, Sign4)
    % Plant–herbivore/host–parasitoid (PHP) tripartite network
    % xN: herbivore/host的物种数
    % yN: Plant的物种数
    % zN: parasitoid的物种数
    
    % Alpha_xx: 相互作用矩阵 (xN×xN)，alpha_xx<0
    % Alpha_yy: 相互作用矩阵 (yN×yN),alpha_yy<0
    % Alpha_zz: 相互作用矩阵 (zN×zN),alpha_zz<0

    % Alpha_xy: 相互作用矩阵 (xN×yN),alpha_xy>0
    % Alpha_yx: 相互作用矩阵 (yN×xN),alpha_yx>0
    % Alpha_xz: 相互作用矩阵 (xN×zN),alpha_xz<0
    % Alpha_zx: 相互作用矩阵 (zN×xN),alpha_zx>0

    % Sign1:xy相互作用中对x的影响
    % Sign2:xy相互作用中对y的影响
    % Sign3:xz相互作用中对x的影响
    % Sign4:xz相互作用中对z的影响
    %---------------------------------------------------------------------%
    x_i=y(1:xN);
    y_j=y((xN+1):(xN+yN));
    z_k=y((xN+yN+1):(xN+yN+zN));

    r_x=r(1:xN);
    r_y=r((xN+1):(xN+yN));
    r_z=r((xN+yN+1):(xN+yN+zN));
    %---------------------------------------------------------------------%
    dx = x_i .* r_x - x_i .* (Alpha_xx * x_i) + Sign1 .* x_i .* (Alpha_xy * y_j) + Sign3 .* x_i .* (Alpha_xz * z_k);                                                           
    dy = y_j .* r_y - y_j .* (Alpha_yy * y_j) + Sign2 .* y_j .* (Alpha_yx * x_i) ;
    dz = z_k .* r_z - z_k .* (Alpha_zz * z_k) + Sign4 .* z_k .* (Alpha_zx * x_i) ;
    
    dynamics = [dx; dy; dz];
end