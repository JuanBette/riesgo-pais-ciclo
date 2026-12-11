% =====================================================================
% replicar_modelo.m
% Replica los resultados del modelo del paper (Cuadro 3 y Figura 4).
%
% Corre RBC_SOE_vol.mod con las dos calibraciones del proceso del riesgo pais:
%   VOL=2011 -> Fernandez-Villaverde et al. (2011)
%   VOL=2026 -> EMBI Argentina 2006-2026 (ver R/05_calibracion_riesgo_pais.R)
% y para cada una:
%   1) imprime el efecto maximo de cada variable ante un shock de volatilidad
%      (u_sig) y uno de nivel (u_m) de un desvio estandar (Cuadro 3);
%   2) exporta las IRF a irf_2011.csv e irf_2026.csv (las lee R/11_figura_irf_modelo.R);
%   3) guarda el Cuadro 3 en cuadro3_modelo.csv.
%
% Requisitos: MATLAB u Octave con Dynare 4.6 o posterior en el path, por ejemplo
%   addpath C:\dynare\4.6.4\matlab
% Uso: abrir este archivo y apretar Run, o escribir  replicar_modelo  en la consola.
% Tarda unos minutos: el modelo se resuelve a tercer orden con pruning y las
% IRF generalizadas se calculan con 30.000 simulaciones (semilla fija en el .mod).
% =====================================================================

if ~exist('dynare', 'file')
  error(['No se encuentra Dynare. Agregalo al path antes de correr, por ejemplo: ' ...
         'addpath C:\dynare\4.6.4\matlab']);
end

% Moverse a la carpeta de este script (asi funciona desde cualquier lugar)
carpeta_modelo = fileparts(mfilename('fullpath'));
cd(carpeta_modelo);

vars    = {'y_pct', 'c_pct', 'inv_pct', 'h_pct', 'tb_y', 'r'};
nombres = {'Producto (%)', 'Consumo (%)', 'Inversion (%)', 'Horas (%)', 'tb/y (pp)', 'Tasa (pp)'};
shocks_ = {'u_sig', 'u_m'};
calibs  = {'2011', '2026'};
cuadro3 = zeros(numel(vars), 2*numel(calibs));

for ic = 1:numel(calibs)
  cal = calibs{ic};
  eval(sprintf('dynare RBC_SOE_vol noclearall nolog nograph -DVOL=%s', cal));

  % Matriz de IRF: periodos x (variables x shocks)
  irf = zeros(options_.irf, numel(vars)*numel(shocks_));
  hdr = cell(1, numel(vars)*numel(shocks_));
  j = 0;
  for is = 1:numel(shocks_)
    for iv = 1:numel(vars)
      j = j + 1;
      campo = [vars{iv} '_' shocks_{is}];
      hdr{j} = campo;
      if isfield(oo_.irfs, campo)        % Dynare omite respuestas nulas
        irf(:, j) = oo_.irfs.(campo)(:);
      end
      x = irf(:, j);
      [~, t] = max(abs(x));
      efecto = x(t);
      if strcmp(vars{iv}, 'r'), efecto = 100*efecto; end   % tasa en puntos porcentuales
      cuadro3(iv, 2*(ic-1) + is) = efecto;
    end
  end

  % Exportar IRF
  f = fopen(fullfile(carpeta_modelo, ['irf_' cal '.csv']), 'w');
  fprintf(f, 'periodo'); fprintf(f, ',%s', hdr{:}); fprintf(f, '\n');
  for t = 1:size(irf, 1)
    fprintf(f, '%d', t); fprintf(f, ',%.6f', irf(t, :)); fprintf(f, '\n');
  end
  fclose(f);
end

% Imprimir Cuadro 3
fprintf('\n\nCUADRO 3. Efecto maximo ante un shock de un desvio estandar\n');
fprintf('%-16s %12s %12s %12s %12s\n', '', 'FV2011:vol', 'FV2011:nivel', 'EMBI26:vol', 'EMBI26:nivel');
for iv = 1:numel(vars)
  fprintf('%-16s %12.3f %12.3f %12.3f %12.3f\n', nombres{iv}, cuadro3(iv, :));
end

% Guardar Cuadro 3
f = fopen(fullfile(carpeta_modelo, 'cuadro3_modelo.csv'), 'w');
fprintf(f, 'variable,base_volatilidad,base_nivel,embi2026_volatilidad,embi2026_nivel\n');
for iv = 1:numel(vars)
  fprintf(f, '%s', vars{iv}); fprintf(f, ',%.4f', cuadro3(iv, :)); fprintf(f, '\n');
end
fclose(f);
fprintf('\nListo: irf_2011.csv, irf_2026.csv y cuadro3_modelo.csv guardados en %s\n', carpeta_modelo);
