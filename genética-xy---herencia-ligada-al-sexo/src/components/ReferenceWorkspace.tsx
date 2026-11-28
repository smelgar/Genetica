import React from 'react';
import { ArrowRight } from 'lucide-react';
import { WorkspaceTab } from './Header';

interface ReferenceWorkspaceProps {
  onNavigate: (tab: WorkspaceTab) => void;
}

export const ReferenceWorkspace: React.FC<ReferenceWorkspaceProps> = ({
  onNavigate,
}) => {
  return (
    <section className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-6 sm:py-8 space-y-8">
      {/* Encabezado */}
      <div className="max-w-3xl">
        <div className="text-xs text-slate-500">
          Guía visual de referencia rápida
        </div>
        <h1 className="font-display text-2xl sm:text-3xl font-semibold tracking-tight text-slate-900 mt-1">
          Principios de la Herencia Ligada al Sexo
        </h1>
        <p className="text-sm sm:text-base text-slate-600 mt-2 leading-relaxed">
          Los genes situados en los cromosomas sexuales (X e Y) no siguen las proporciones mendelianas clásicas independientes del sexo, debido a la asimetría entre machos heterogaméticos (XY) y hembras homogaméticas (XX).
        </p>
      </div>

      {/* Bloque 1: Anatomía de los cromosomas X e Y */}
      <div className="bg-white border border-slate-200 rounded-xl p-5 sm:p-7 grid grid-cols-1 lg:grid-cols-12 gap-6 items-center">
        <div className="lg:col-span-5 flex justify-center">
          <svg
            viewBox="0 0 320 220"
            className="w-full max-w-xs h-auto select-none"
            role="img"
            aria-label="Comparación estructural entre cromosoma X y cromosoma Y"
          >
            {/* Cromosoma X */}
            <rect x="64" y="20" width="32" height="175" rx="16" fill="#e0f2fe" stroke="#0284c7" strokeWidth="2.5" />
            {/* Región homóloga en X */}
            <rect x="65" y="21" width="30" height="32" rx="14" fill="#cbd5e1" opacity="0.65" />
            <line x1="64" y1="84" x2="96" y2="84" stroke="#0284c7" strokeWidth="2" />
            {/* Banda de genes ligados al X */}
            <rect x="66" y="108" width="28" height="10" rx="2" fill="#0284c7" />
            <rect x="66" y="132" width="28" height="10" rx="2" fill="#dc2626" />
            <text x="80" y="212" textAnchor="middle" className="fill-slate-900 font-display text-sm font-semibold">
              Cromosoma X
            </text>

            {/* Cromosoma Y */}
            <rect x="166" y="20" width="28" height="104" rx="14" fill="#f1f5f9" stroke="#475569" strokeWidth="2.5" />
            {/* Región homóloga en Y */}
            <rect x="167" y="21" width="26" height="32" rx="12" fill="#cbd5e1" opacity="0.65" />
            <line x1="166" y1="56" x2="194" y2="56" stroke="#475569" strokeWidth="2" />
            {/* Banda SRY / Holándrica */}
            <rect x="168" y="78" width="24" height="10" rx="2" fill="#d97706" />
            <text x="180" y="144" textAnchor="middle" className="fill-slate-900 font-display text-sm font-semibold">
              Cromosoma Y
            </text>

            {/* Anotaciones */}
            <line x1="100" y1="36" x2="162" y2="36" stroke="#64748b" strokeDasharray="3 3" />
            <text x="206" y="34" className="fill-slate-700 text-[11px] font-medium">
              Región pseudoautosómica
            </text>
            <text x="206" y="48" className="fill-slate-500 text-[10px]">
              (Homóloga · recombina)
            </text>

            <text x="206" y="86" className="fill-amber-800 text-[11px] font-medium">
              Región diferencial Y
            </text>
            <text x="206" y="100" className="fill-slate-500 text-[10px]">
              (Genes holándricos, SRY)
            </text>

            <text x="114" y="128" className="fill-sky-900 text-[11px] font-medium">
              Región diferencial X
            </text>
            <text x="114" y="142" className="fill-slate-500 text-[10px]">
              (Daltonismo, hemofilia)
            </text>
          </svg>
        </div>

        <div className="lg:col-span-7 space-y-4">
          <h2 className="font-display text-xl font-semibold text-slate-900">
            01. Región homóloga vs. región diferencial (hemicigosis)
          </h2>
          <div className="grid grid-cols-1 sm:grid-cols-2 gap-4 text-xs sm:text-sm text-slate-700 leading-relaxed">
            <div className="rounded-lg border border-slate-200 bg-slate-50/70 p-4">
              <div className="font-semibold text-slate-900 mb-1">
                Hemicigosis en varones (XY)
              </div>
              <p>
                Los genes de la región diferencial del X no tienen alelo equivalente en el Y. Por ello, cualquier alelo recesivo en el único X del varón se expresa inmediatamente en su fenotipo.
              </p>
            </div>
            <div className="rounded-lg border border-slate-200 bg-slate-50/70 p-4">
              <div className="font-semibold text-slate-900 mb-1">
                Compensación de dosis (Corpúsculo de Barr)
              </div>
              <p>
                En cada célula somática de una mujer (XX), uno de los dos cromosomas X se inactiva al azar en etapas embrionarias tempranas, generando un mosaico celular (ejemplo: pelaje carey en gatas).
              </p>
            </div>
          </div>
        </div>
      </div>

      {/* Bloque 2: Tabla comparativa de patrones */}
      <div className="bg-white border border-slate-200 rounded-xl p-5 sm:p-7">
        <h2 className="font-display text-xl font-semibold text-slate-900 mb-4">
          02. Tabla diagnóstica de los 4 patrones ligados al sexo
        </h2>

        <div className="overflow-x-auto">
          <table className="w-full text-left border-collapse min-w-[680px]">
            <thead>
              <tr className="border-b border-slate-200 text-xs font-semibold text-slate-600">
                <th className="py-3 pr-4">Patrón</th>
                <th className="py-3 px-4">Ejemplos clásicos</th>
                <th className="py-3 px-4">¿Padre afectado → Hijo varón?</th>
                <th className="py-3 px-4">¿Padre afectado → Hija mujer?</th>
                <th className="py-3 pl-4">Rasgo distintivo en pedigríes</th>
              </tr>
            </thead>
            <tbody className="divide-y divide-slate-100 text-xs sm:text-sm text-slate-700">
              <tr>
                <td className="py-3.5 pr-4 font-semibold text-slate-900">
                  Recesivo ligado al X
                </td>
                <td className="py-3.5 px-4">
                  Daltonismo, Hemofilia A, ojos blancos en Drosophila
                </td>
                <td className="py-3.5 px-4 font-mono text-rose-700 font-medium">
                  0 % (Nunca)
                </td>
                <td className="py-3.5 px-4 font-mono text-amber-700 font-medium">
                  100 % portadoras
                </td>
                <td className="py-3.5 pl-4">
                  Salta generaciones; mucho más frecuente en varones.
                </td>
              </tr>
              <tr>
                <td className="py-3.5 pr-4 font-semibold text-slate-900">
                  Dominante ligado al X
                </td>
                <td className="py-3.5 px-4">
                  Raquitismo hipofosfatémico
                </td>
                <td className="py-3.5 px-4 font-mono text-rose-700 font-medium">
                  0 % (Nunca)
                </td>
                <td className="py-3.5 px-4 font-mono text-sky-800 font-medium">
                  100 % afectadas
                </td>
                <td className="py-3.5 pl-4">
                  No salta generaciones; no existen portadores sanos.
                </td>
              </tr>
              <tr>
                <td className="py-3.5 pr-4 font-semibold text-slate-900">
                  Codominante ligado al X
                </td>
                <td className="py-3.5 px-4">
                  Pelaje carey / calicó en gatos
                </td>
                <td className="py-3.5 px-4 font-mono text-rose-700 font-medium">
                  0 % (Recibe Y)
                </td>
                <td className="py-3.5 px-4 font-mono text-slate-800 font-medium">
                  Hereda su alelo X
                </td>
                <td className="py-3.5 pl-4">
                  El fenotipo mosaico solo ocurre con dos X (hembras XX o machos XXY).
                </td>
              </tr>
              <tr>
                <td className="py-3.5 pr-4 font-semibold text-slate-900">
                  Holándrico (Ligado al Y)
                </td>
                <td className="py-3.5 px-4">
                  Factor SRY, hipertricosis auricular
                </td>
                <td className="py-3.5 px-4 font-mono text-emerald-700 font-medium">
                  100 % afectados
                </td>
                <td className="py-3.5 px-4 font-mono text-slate-500 font-medium">
                  0 % (No hereda Y)
                </td>
                <td className="py-3.5 pl-4">
                  Transmisión exclusiva padre → hijo varón; 0 mujeres afectadas.
                </td>
              </tr>
            </tbody>
          </table>
        </div>
      </div>

      {/* Bloque 3: Trampas típicas de examen */}
      <div className="bg-white border border-slate-200 rounded-xl p-5 sm:p-7">
        <h2 className="font-display text-xl font-semibold text-slate-900 mb-4">
          03. Cómo evitar la trampa clásica de probabilidad en exámenes
        </h2>
        <div className="grid grid-cols-1 md:grid-cols-2 gap-5">
          <div className="rounded-lg border border-slate-200 bg-slate-50/70 p-4">
            <div className="text-xs font-mono text-slate-500">Cruce ejemplo: XᴴXʰ × XᴴY</div>
            <div className="font-display text-base font-semibold text-slate-900 mt-1">
              «¿Probabilidad de tener un hijo varón con hemofilia?»
            </div>
            <p className="text-xs sm:text-sm text-slate-700 mt-2 leading-relaxed">
              Aquí no conocemos el sexo de antemano. De los 4 resultados equiprobables del cuadro de Punnett (<span className="font-mono">XᴴXᴴ, XᴴXʰ, XᴴY, XʰY</span>), solo 1 cumple ambas condiciones (ser varón y tener hemofilia): <strong className="font-mono text-slate-900">1/4 = 25 %</strong>.
            </p>
          </div>

          <div className="rounded-lg border border-slate-200 bg-slate-50/70 p-4">
            <div className="text-xs font-mono text-slate-500">Cruce ejemplo: XᴴXʰ × XᴴY</div>
            <div className="font-display text-base font-semibold text-slate-900 mt-1">
              «Sabiendo que el bebé es varón, ¿probabilidad de hemofilia?»
            </div>
            <p className="text-xs sm:text-sm text-slate-700 mt-2 leading-relaxed">
              El sexo ya está condicionado a los 2 resultados XY (<span className="font-mono">XᴴY, XʰY</span>). Solo depende de cuál de los dos óvulos maternos fecunde el espermatozoide Y: <strong className="font-mono text-slate-900">1/2 = 50 %</strong>.
            </p>
          </div>
        </div>

        <div className="mt-6 pt-5 border-t border-slate-100 flex flex-wrap items-center gap-3">
          <button
            type="button"
            onClick={() => onNavigate('simulator')}
            className="px-4 py-2 text-xs sm:text-sm font-medium rounded-lg bg-sky-700 hover:bg-sky-800 text-white transition-colors flex items-center gap-1.5"
          >
            Probar en el Simulador
            <ArrowRight className="w-4 h-4" aria-hidden="true" />
          </button>
          <button
            type="button"
            onClick={() => onNavigate('practice')}
            className="px-4 py-2 text-xs sm:text-sm font-medium rounded-lg border border-slate-300 bg-white hover:bg-slate-50 text-slate-900 transition-colors"
          >
            Ir a Ejercicios de Práctica
          </button>
        </div>
      </div>
    </section>
  );
};
