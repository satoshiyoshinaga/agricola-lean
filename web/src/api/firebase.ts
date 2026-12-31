import { initializeApp, getApps, type FirebaseApp, type FirebaseOptions } from "firebase/app";
import {
  getAuth,
  GoogleAuthProvider,
  onAuthStateChanged,
  signInAnonymously,
  signInWithPopup,
  signOut,
  type Auth,
  type User,
} from "firebase/auth";
import { doc, getFirestore, onSnapshot, type Firestore } from "firebase/firestore";
import type { PrivateHandView, PublicGameView, RoomPayload } from "../types/agricola";

let appInstance: FirebaseApp | null = null;
let authInstance: Auth | null = null;
let dbInstance: Firestore | null = null;

export function getEnvFirebaseConfig(): FirebaseOptions | null {
  const env = import.meta.env;
  if (!env.VITE_FIREBASE_API_KEY || !env.VITE_FIREBASE_PROJECT_ID) return null;
  return {
    apiKey: env.VITE_FIREBASE_API_KEY,
    authDomain: env.VITE_FIREBASE_AUTH_DOMAIN,
    projectId: env.VITE_FIREBASE_PROJECT_ID,
    appId: env.VITE_FIREBASE_APP_ID,
    storageBucket: env.VITE_FIREBASE_STORAGE_BUCKET,
    messagingSenderId: env.VITE_FIREBASE_MESSAGING_SENDER_ID,
  };
}

export function initFirebase(config: FirebaseOptions | null): boolean {
  const opts = config ?? getEnvFirebaseConfig();
  if (!opts || !opts.apiKey || !opts.projectId) return false;
  if (!appInstance) {
    appInstance = getApps()[0] ?? initializeApp(opts);
    authInstance = getAuth(appInstance);
    dbInstance = getFirestore(appInstance);
  }
  return true;
}

export function isFirebaseReady(): boolean {
  return authInstance !== null && dbInstance !== null;
}

export function getCurrentUser(): User | null {
  return authInstance?.currentUser ?? null;
}

export function onAuthState(cb: (user: User | null) => void): () => void {
  if (!authInstance) {
    cb(null);
    return () => {};
  }
  return onAuthStateChanged(authInstance, cb);
}

export async function getIdToken(): Promise<string | null> {
  const u = authInstance?.currentUser;
  if (!u) return null;
  return u.getIdToken();
}

export async function ensureAnonymousSignIn(): Promise<User> {
  if (!authInstance) throw new Error("Firebase is not initialized");
  if (authInstance.currentUser) return authInstance.currentUser;
  const cred = await signInAnonymously(authInstance);
  return cred.user;
}

export async function signInHostWithGoogle(): Promise<User> {
  if (!authInstance) throw new Error("Firebase is not initialized");
  const provider = new GoogleAuthProvider();
  provider.setCustomParameters({ prompt: "select_account" });
  const cred = await signInWithPopup(authInstance, provider);
  return cred.user;
}

export async function signOutAuth(): Promise<void> {
  if (!authInstance) return;
  await signOut(authInstance);
}

export interface FirestoreRoomUpdate {
  version: number;
  status: RoomPayload["status"];
  phaseKind: RoomPayload["phaseKind"];
  phaseValue: RoomPayload["phaseValue"];
  clocks: RoomPayload["clocks"];
  seatNames: string[];
  uidBySeat: (string | null)[];
  lobbySlots: RoomPayload["lobbySlots"];
  publicView: PublicGameView | null;
  serverTimeMs: number;
}

export interface FirestoreHandUpdate {
  seat: number;
  version: number;
  privateHand: PrivateHandView;
}

export function subscribeRoomFirestore(
  roomId: string,
  uid: string,
  onPublicChange: (data: FirestoreRoomUpdate) => void,
  onHandChange: (data: FirestoreHandUpdate) => void
): () => void {
  if (!dbInstance) return () => {};
  const unsubPub = onSnapshot(
    doc(dbInstance, "rooms", roomId),
    (snap) => {
      if (!snap.exists()) return;
      onPublicChange(snap.data() as FirestoreRoomUpdate);
    },
    () => {}
  );
  const unsubHand = onSnapshot(
    doc(dbInstance, "rooms", roomId, "hands", uid),
    (snap) => {
      if (!snap.exists()) return;
      onHandChange(snap.data() as FirestoreHandUpdate);
    },
    () => {}
  );
  return () => {
    unsubPub();
    unsubHand();
  };
}
