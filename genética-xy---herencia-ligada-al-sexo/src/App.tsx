import { useEffect, useState } from 'react';
import { Header, WorkspaceTab } from './components/Header';
import { SimulatorWorkspace } from './components/SimulatorWorkspace';
import { PracticeWorkspace } from './components/PracticeWorkspace';
import { PedigreeWorkspace } from './components/PedigreeWorkspace';
import { ReferenceWorkspace } from './components/ReferenceWorkspace';

const STORAGE_KEY = 'genetica_xy_solved_v1';

export default function App() {
  const [activeTab, setActiveTab] = useState<WorkspaceTab>('simulator');
  const [quickChallengeSeed, setQuickChallengeSeed] = useState<number>(0);
  const [solvedIds, setSolvedIds] = useState<string[]>(() => {
    try {
      const raw = localStorage.getItem(STORAGE_KEY);
      if (!raw) return [];
      const parsed = JSON.parse(raw);
      return Array.isArray(parsed) ? parsed : [];
    } catch {
      return [];
    }
  });

  useEffect(() => {
    try {
      localStorage.setItem(STORAGE_KEY, JSON.stringify(solvedIds));
    } catch {
      // Ignore storage quota errors
    }
  }, [solvedIds]);

  const handleMarkSolved = (id: string) => {
    setSolvedIds((prev) => (prev.includes(id) ? prev : [...prev, id]));
  };

  const handleResetProgress = () => {
    setSolvedIds([]);
  };

  const handleStartQuickChallenge = () => {
    setActiveTab('practice');
    setQuickChallengeSeed((s) => s + 1);
  };

  return (
    <div className="min-h-screen flex flex-col bg-slate-50 text-slate-900">
      <Header
        activeTab={activeTab}
        onSelectTab={setActiveTab}
        onStartQuickChallenge={handleStartQuickChallenge}
      />

      <main className="flex-1">
        {activeTab === 'simulator' && <SimulatorWorkspace />}
        {activeTab === 'practice' && (
          <PracticeWorkspace
            solvedIds={solvedIds}
            onMarkSolved={handleMarkSolved}
            onResetProgress={handleResetProgress}
            quickChallengeSeed={quickChallengeSeed}
          />
        )}
        {activeTab === 'pedigree' && <PedigreeWorkspace />}
        {activeTab === 'reference' && (
          <ReferenceWorkspace onNavigate={setActiveTab} />
        )}
      </main>

      <footer className="border-t border-slate-200 bg-white mt-12">
        <div className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-5 flex flex-col sm:flex-row items-center justify-between gap-3 text-xs text-slate-500">
          <span>Genética XY · Práctica de herencia ligada al sexo</span>
          <div className="flex items-center gap-4">
            <button
              type="button"
              onClick={() => setActiveTab('simulator')}
              className="hover:text-slate-800 transition-colors"
            >
              Simulador
            </button>
            <button
              type="button"
              onClick={() => setActiveTab('practice')}
              className="hover:text-slate-800 transition-colors"
            >
              Práctica
            </button>
            <button
              type="button"
              onClick={() => setActiveTab('pedigree')}
              className="hover:text-slate-800 transition-colors"
            >
              Pedigríes
            </button>
            <button
              type="button"
              onClick={() => setActiveTab('reference')}
              className="hover:text-slate-800 transition-colors"
            >
              Fundamentos
            </button>
          </div>
        </div>
      </footer>
    </div>
  );
}
